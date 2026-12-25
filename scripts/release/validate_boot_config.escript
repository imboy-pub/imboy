#!/usr/bin/env escript
%% -*- erlang -*-
%%
%% 启动级配置守卫 / Boot-critical configuration guard.
%% 只输出判定、键名与 Journal 数据目录，不输出任何配置值（含密钥）。
%% Emits verdicts, key names and the Journal data directory only — never config values.
%%
%% 用法 / Usage:
%%   escript scripts/release/validate_boot_config.escript <sys.config> [RequiredKey ...]
%%   escript scripts/release/validate_boot_config.escript [--journal-data-dir <dir> [--write <tmp>]]
%%       <sys.config> [RequiredKey ...]   （选项位置任意）
%%   escript scripts/release/validate_boot_config.escript --self-test
%%
%% --journal-data-dir：把 .env.deploy 指定的 Journal 目录写进配置里的
%% {imboy_journal, data_dir}（已有键则替换、块内无键则插入、整块缺失则追加标准块），
%% 并确保 {imboy, Env} 里有 Journal projector 拒启所缺的 projector_callback，
%% 再对写入后的结果做同一套判定。文本级修改，只动必须动的字节，不重排不回显；
%% --journal-lease-tenant <name>：把 .env.deploy 指定的租户绑定写成
%% {imboy, journal_lease_tenant, {dedicated, <<"name">>}（缺失才插入；已绑了别的租户
%% 是显式决定：不覆盖，以 journal_lease_tenant_mismatch 拒绝，不落盘）。
%% 两个写入选项可任给其一或同时给；判定通过且给了 --write 才落盘（<tmp> 须由调用方
%% 先以 0600 建好，由调用方原子 mv）；
%% --node-name <name@host>：候选节点的 node()。配置规则通过之后，只读地核对 Journal
%% 数据目录的落盘成员身份（ra/<uid>/config 与 identity/<cluster>.term）能否被这个节点名
%% 打开：库打开既有存储时逐项比对成员 id、选民集与保留策略，任一不同即拒启。不给则不判。
%%   给了 --node-name 时先判 rekey 事务状态：<data_dir>/rekey-txn/ 里存在任何
%%   state≠complete / 不可解析的 *.json 清单、任何 *.backup 或 lock 文件即
%%   BOOT_CONFIG=FAIL journal_rekey_txn_incomplete（凡未完成事务，启动路径必须拒绝）。
%% --rekey-pending：只在离线升级时序（api --offline）传入。落盘成员与候选名不同、但落盘
%%   身份本身完全一致合法（单成员、选民集、保留策略、旁证逐项按落盘节点名自洽）时，
%%   输出 BOOT_CONFIG=PASS + JOURNAL_STORE=REKEY_REQUIRED persisted=<old@host>
%%   candidate=<new@host>（换名由发布链在停旧节点之后原地重签）；变长名且目录里存在
%%   RASN *.dat 文件时不得 PASS（BOOT_CONFIG=FAIL journal_rekey_length_mismatch_with_rasn_files，
%%   确保在停旧节点之前拒绝）。不带该标志时对落盘身份的判定与既有行为完全一致（严格）。
%%
%% 输出契约 / Output contract（每项一行，调用方按前缀解析）：
%%   CONFIG_KEYS_OK | CONFIG_KEYS_FAIL missing=[..] empty_binary=[..] | CONFIG_KEYS_ERROR <reason>
%%   BOOT_CONFIG=PASS mode=<single|cluster>，随后一行 journal_data_dir=<dir>
%%   BOOT_CONFIG=FAIL <reason>（CONFIG_KEYS_* 未通过时不输出；journal_rekey_* 类失败
%%     另补一行 journal_data_dir=<dir> 供发布链 resume 定位）
%%   JOURNAL_STORE=NEW data_dir=<dir> | JOURNAL_STORE=BOUND node=<name@host>
%%     （仅给了 --node-name 且 BOOT_CONFIG=PASS 时输出；落盘身份不符归入 BOOT_CONFIG=FAIL）
%%   JOURNAL_STORE=REKEY_REQUIRED persisted=<old@host> candidate=<new@host>
%%     （仅 --rekey-pending 且候选≠落盘成员但落盘身份自洽时输出）
%%   journal_machine_version=release=<n|unknown|invalid|mismatch|override_unverified>
%%     on_disk=<n|none|unknown>（给了 --node-name 且进入存储判定时输出；部署链按该行
%%     判定是否需要升级前整库备份）
%%
%% B-31 机器版本守卫（fail-closed，2026-12-17 V5.2）：
%%   * release 侧：候选 release 的 imboy_journal_wal_machine.beam 缺失/加载失败/
%%     version() 非整数 ⇒ BOOT_CONFIG=FAIL journal_machine_version_release_unknown|
%%     _invalid；--release-machine-version 必须与实际加载值一致，否则
%%     journal_machine_version_override_mismatch；实际侧加载失败而只给声明值 ⇒
%%     journal_machine_version_override_unverified。
%%   * 落盘侧（已有成员目录/重签待定路径）：落盘机器版本 unknown（读取/解析失败）⇒
%%     journal_machine_version_on_disk_unknown；有成员目录但无任何版本信号（none）⇒
%%     journal_machine_version_on_disk_none；落盘 > release ⇒
%%     journal_machine_version_ahead_of_release；落盘 =< release 放行（<= 中 < 为升级
%%     路径，是否备份由部署链按 release>on_disk 决定）。
%%   * 持久化格式标记（.imboy_journal_storage_format / 旧 .imboy_journal_storage_engine）：
%%     既有成员目录标记缺失/非法/不可读 ⇒ journal_storage_format_* 拒绝；全新目录
%%     （store_new）无落盘版本可比，仅在调用方提供了 release 侧输入（--release-lib-dir
%%     推导/显式或 --release-machine-version）时核对 release 元数据。
%% 退出码：全部通过 0，否则 1。每行只含判定、键名与路径，单行可打印 ASCII。
%%
%% 背景（2026-12-14 alpha.86 停机事故）：#145 清理后 Journal 随 backend 无条件启动，
%% imboy_journal_boot:validate_journal_runtime_config/0 对缺省的相对 data_dir fail-fast 拒启；
%% 服务器 sys.pro.config（release sys.config 的 overlay 真源）没有 {imboy_journal, ...}
%% 块，而部署预检只认 {imboy, Env} 的键。离线升级在停旧节点、迁移之后才首次启动
%% 候选，拒启即停机且不回退。本守卫把「backend 启动期会拒绝的配置形状」前置到
%% 停机之前，供 check_prod_config.sh（对配置真源）与 blue_green_deploy.sh（对候选
%% 最终 sys.config）共用同一份判定。
%%
%% 维护纪律：新增「缺配即拒启」的启动级配置时，在 journal_rules/2 或 projector_rules/1
%% 同步追加规则，并与 imboy_app / msg_journal_projector 的 fail-fast 校验同判；
%% --self-test 须补对应形状。Journal 启动链上的校验不止 imboy_app 一处：
%% 2026-12-15 首版只覆盖 imboy_app，候选过了门禁才在 imboy_sup 启动 projector 时
%% 以 invalid_journal_projector_configuration 拒启。
%% 2026-12-15 第二次停机：配置全对的候选换了节点名，imboy_journal_cluster 以
%% ra_member_config_mismatch 拒启——落盘身份与 node() 绑定，故另设 --node-name 核对。

-mode(compile).
-export([main/1]).
-include_lib("kernel/include/file.hrl").

%% imboy_journal_cluster:machine_config/4 对保留策略三项的缺省值：落盘成员与候选
%% 配置比较时两边都按同一缺省补齐。
-define(RETENTION_KEYS, [required_consumers, max_pending_payload_bytes, snapshot_interval]).
-define(CONSUMERS_DEFAULT, [<<"pg_projector">>]).
-define(PENDING_BYTES_DEFAULT, 1073741824).
-define(SNAPSHOT_INTERVAL_DEFAULT, 1000).

%% backend projector 的缺省消费者身份（msg_journal_projector）。Journal 库自身的
%% app env 缺省是 pg_projector，二者不同：sys.config 不显式写 required_consumers
%% 时 projector 以 projector_not_required_consumer 拒启。
-define(CONSUMER_DEFAULT, <<"postgres-projector-v1">>).

%% {imboy, Env} 里 Journal projector 的回调模块与数值键（见 projector_rules/1）。
-define(PROJECTOR_CALLBACK, msg_journal_c2c_projector_callback).
-define(PROJECTOR_POS_INTEGERS,
    [projector_batch_size, projector_poll_interval_ms, projector_max_poll_interval_ms,
        projector_timeout_ms, projector_max_partitions_per_poll]).

%% --self-test 写入用例的目录与租户。
-define(APPLY_DIR, "/var/lib/imboy/journal").
-define(APPLY_TENANT, "pro").

main(["--self-test"]) ->
    self_test();
main(Args) ->
    case options(Args) of
        %% --write 只对「给了写入选项」有意义：没给写入选项而只给 --write，一律视为用法错误。
        {ok, Dir, Tenant, Node, Pending, OutPath, RelLib, RelMv, [Path | RequiredKeys]} when
            Dir =/= undefined; Tenant =/= undefined; Node =/= undefined; Pending =/= none; OutPath =:= undefined
        ->
            run(Path, [list_to_atom(K) || K <- RequiredKeys], Dir, Tenant, Node, Pending, OutPath,
                RelLib, RelMv);
        _ ->
            usage()
    end.

%% 选项可出现在任意位置（值缺失、重复或未知选项一律拒绝，不猜）；其余参数
%% 依次为 <sys.config> 与必需键。
options(Args) ->
    options(Args, undefined, undefined, undefined, none, undefined, undefined, undefined, []).

options(["--journal-data-dir", Value | Rest], undefined, Tenant, Node, Pending, OutPath, RelLib, RelMv, Acc) ->
    options(Rest, Value, Tenant, Node, Pending, OutPath, RelLib, RelMv, Acc);
options(["--journal-lease-tenant", Value | Rest], Dir, undefined, Node, Pending, OutPath, RelLib, RelMv, Acc) ->
    options(Rest, Dir, Value, Node, Pending, OutPath, RelLib, RelMv, Acc);
options(["--node-name", Value | Rest], Dir, Tenant, undefined, Pending, OutPath, RelLib, RelMv, Acc) ->
    options(Rest, Dir, Tenant, Value, Pending, OutPath, RelLib, RelMv, Acc);
options(["--rekey-pending" | Rest], Dir, Tenant, Node, none, OutPath, RelLib, RelMv, Acc) ->
    options(Rest, Dir, Tenant, Node, pending, OutPath, RelLib, RelMv, Acc);
options(["--write", Value | Rest], Dir, Tenant, Node, Pending, undefined, RelLib, RelMv, Acc) ->
    options(Rest, Dir, Tenant, Node, Pending, Value, RelLib, RelMv, Acc);
%% B-31 机器版本守卫的输入：候选 release 的 lib 目录（缺省从 sys.config 路径推出
%% <release>/releases/<vsn>/../lib），以及显式机器版本覆盖（仅作与实际加载 beam 的
%% 交叉核对；不一致/无法核对即拒绝，不能伪报版本号绕过）。
options(["--release-lib-dir", Value | Rest], Dir, Tenant, Node, Pending, OutPath, undefined, RelMv, Acc) ->
    options(Rest, Dir, Tenant, Node, Pending, OutPath, Value, RelMv, Acc);
options(["--release-machine-version", Value | Rest], Dir, Tenant, Node, Pending, OutPath, RelLib, undefined, Acc) ->
    case string:to_integer(Value) of
        {N, []} when N >= 1 ->
            options(Rest, Dir, Tenant, Node, Pending, OutPath, RelLib, N, Acc);
        _ ->
            error
    end;
options(["--" ++ _ | _], _Dir, _Tenant, _Node, _Pending, _OutPath, _RelLib, _RelMv, _Acc) ->
    error;
options([Arg | Rest], Dir, Tenant, Node, Pending, OutPath, RelLib, RelMv, Acc) ->
    options(Rest, Dir, Tenant, Node, Pending, OutPath, RelLib, RelMv, [Arg | Acc]);
options([], Dir, Tenant, Node, Pending, OutPath, RelLib, RelMv, Acc) ->
    {ok, Dir, Tenant, Node, Pending, OutPath, RelLib, RelMv, lists:reverse(Acc)}.

usage() ->
    io:format(
        standard_error,
        "usage: validate_boot_config.escript [--journal-data-dir <dir>] [--journal-lease-tenant <name>] "
        "[--node-name <name@host>] [--rekey-pending] [--release-lib-dir <dir>] "
        "[--release-machine-version <n>] [--write <tmp>] <sys.config> [RequiredKey ...] | --self-test~n",
        []
    ),
    halt(2).

run(Path, RequiredKeys, Dir, Tenant, Node, Pending, OutPath, RelLib0, RelMvOverride) ->
    %% B-31：候选 release 的 lib 目录缺省从 sys.config 路径推出（releases/<vsn>/../lib）；
    %% 推不出（如自测夹具）且未显式给 --release-lib-dir 时 release 版本按 unknown 处理。
    RelLib = case RelLib0 of
        undefined ->
            VsnDir = filename:dirname(Path),
            case filename:basename(filename:dirname(VsnDir)) of
                "releases" -> filename:join([filename:dirname(filename:dirname(VsnDir)), "lib"]);
                _ -> undefined
            end;
        Given ->
            Given
    end,
    %% 任何意外异常都不得把配置项带进崩溃报告：统一收敛为一行判定。
    %% 结果统一为 {{必需键判定, 启动判定}, 落盘身份判定}，不适用的一律是 skip。
    try
        Verdicts =
            case load(Path) of
                {ok, Bin, Terms} ->
                    case with_overrides(Bin, Terms, Dir, Tenant) of
                        {ok, FinalBin, FinalTerms} ->
                            {Verdict, Store} =
                                store_check(evaluate(FinalTerms, RequiredKeys), FinalTerms, Node, Pending,
                                            RelLib, RelMvOverride),
                            ok = maybe_write(Verdict, FinalBin, OutPath),
                            {Verdict, Store};
                        %% 写入阶段给出的明确判定（如租户不一致）：沿用原配置的必需键结论。
                        {error, {boot_fail, _} = Forced} ->
                            case evaluate(Terms, RequiredKeys) of
                                {keys_ok, _} -> {{keys_ok, Forced}, skip};
                                {OriginalKeys, _} -> {{OriginalKeys, skip}, skip}
                            end;
                        {error, Reason} ->
                            {{{keys_error, Reason}, skip}, skip}
                    end;
                {error, Reason} ->
                    {{{keys_error, consult_error(Reason)}, skip}, skip}
            end,
        {{KeysVerdict, BootVerdict}, StoreVerdict} = Verdicts,
        print(KeysVerdict),
        print(BootVerdict),
        print(StoreVerdict),
        case Verdicts of
            {{keys_ok, {boot_pass, _, _}}, _} -> halt(0);
            _ -> halt(1)
        end
    catch
        throw:{write_failed, WriteReason} ->
            io:format("CONFIG_KEYS_ERROR write_failed ~ts~n", [flat(WriteReason, " ")]),
            halt(1);
        _:_ ->
            io:format("CONFIG_KEYS_ERROR guard_crashed~n"),
            halt(1)
    end.

load(Path) ->
    case file:read_file(Path) of
        {ok, Bin} -> consult_binary(Bin);
        {error, Reason} -> {error, Reason}
    end.

%% 与 file:consult 等价（UTF-8、逐表达式求值），但输入是内存字节：写入后的结果
%% 与读取走同一条解析路径，校验无需把配置落到临时文件。
consult_binary(Bin) ->
    try
        {ok, Tokens, _} = erl_scan:string(unicode:characters_to_list(Bin, utf8)),
        {ok, Exprs} = erl_parse:parse_exprs(Tokens),
        %% 绑定传 none：只接受字面量，配置里的表达式调不到任何函数。
        %% 与 file:consult 一致：返回每个点号结尾表达式各自的值（sys.config 即 [Config]）。
        {ok, Bin, [
            begin
                {value, Term, _} = erl_eval:expr(E, [], none),
                Term
            end
         || E <- Exprs
        ]}
    catch
        error:{badmatch, {error, {Line, Module, _}}} ->
            {error, {Line, Module, ignored}};
        error:{badmatch, {error, {Line, Module, _}, _}} ->
            {error, {Line, Module, ignored}};
        _:_ ->
            {error, unknown}
    end.

%% 未给写入选项时原样判定；否则先写入再判定。
with_overrides(Bin, Terms, undefined, undefined) ->
    {ok, Bin, Terms};
with_overrides(Bin, _Terms, Dir, Tenant) ->
    try
        case Dir of
            undefined -> ok;
            _ -> ok = check_data_dir(Dir)
        end,
        case Tenant of
            undefined -> ok;
            _ -> ok = check_tenant(Tenant)
        end,
        {ok, FinalBin, FinalTerms} = apply_all(Bin, Dir, Tenant),
        {ok, FinalBin, FinalTerms}
    catch
        throw:{verdict, Verdict} ->
            {error, Verdict};
        _:_ when Dir =/= undefined ->
            {error, journal_data_dir_apply_failed};
        _:_ ->
            {error, journal_lease_tenant_apply_failed}
    end.

%% 租户名只接受部署标识字符：它会原样拼进配置文本。
check_tenant(Tenant) when is_list(Tenant), length(Tenant) >= 1, length(Tenant) =< 64 ->
    Allowed = fun(C) -> (C >= $a andalso C =< $z) orelse (C >= $A andalso C =< $Z) orelse
            (C >= $0 andalso C =< $9) orelse C =:= $. orelse C =:= $_ orelse C =:= $- end,
    case lists:all(Allowed, Tenant) of
        true -> ok;
        false -> throw(tenant_unsafe)
    end;
check_tenant(_) ->
    throw(tenant_unsafe).

%% 写入目录与租户绑定（给了哪个写哪个），并补齐 projector 回调：任一缺失，Journal
%% 都起不来，或起来之后消息路径即崩。
apply_all(Bin, Dir, Tenant) ->
    consult_each(apply_steps(Dir, Tenant), Bin).

apply_steps(Dir, Tenant) ->
    DirSteps =
        case Dir of
            undefined -> [];
            _ -> [fun(B) -> apply_data_dir(B, Dir) end]
        end,
    TenantSteps =
        case Tenant of
            undefined -> [];
            _ -> [fun(B) -> apply_lease_tenant(B, Tenant) end]
        end,
    DirSteps ++ TenantSteps ++ [fun apply_projector_callback/1].

%% 依次做文本级修改；每步之后都重新解析，解析不了即中止（不落盘）。
consult_each([], Bin) ->
    consult_binary(Bin);
consult_each([Step | Steps], Bin) ->
    {ok, Next, _} = consult_binary(Step(Bin)),
    consult_each(Steps, Next).

%% Journal 起来之后 imboy_sup 立即启动 projector，它缺 {imboy, projector_callback}
%% 即拒启。未配置时补上本仓库唯一的实现（插到 Env 列表开头，首者生效）；配了别的
%% 值是运维的显式决定，不去覆盖，交给判定阶段报错。
apply_projector_callback(Bin) ->
    {ok, _, Terms} = consult_binary(Bin),
    case app_env(imboy, lists:flatten(Terms)) of
        {ok, Env} ->
            case proplists:get_value(projector_callback, Env) of
                undefined ->
                    insert_env_first(Bin, "{projector_callback, msg_journal_c2c_projector_callback},");
                ?PROJECTOR_CALLBACK -> Bin;
                _Other -> Bin
            end;
        %% 没有 {imboy, ...} 块就无从插入：原样返回，判定阶段会以 missing_imboy_application_config 拒绝。
        error ->
            Bin
    end.

%% {imboy, journal_lease_tenant} 是 Journal 租约与 C2C/C2G 投递的必需键（读侧一律要求
%% {dedicated, Binary}）。2026-12-15 生产第三次发布：候选健康，切流前检查以
%% tenant_unavailable 拒绝切流——停机前的 release 与配置真源都从未有过这个键。
%% 未配置时插到 Env 列表开头；已绑了另一个租户是显式决定：不覆盖，也不替运维二选一。
apply_lease_tenant(Bin, Tenant) ->
    {ok, _, Terms} = consult_binary(Bin),
    case app_env(imboy, lists:flatten(Terms)) of
        {ok, Env} ->
            Want = unicode:characters_to_binary(Tenant),
            case proplists:get_value(journal_lease_tenant, Env) of
                undefined ->
                    insert_env_first(Bin, "{journal_lease_tenant, {dedicated, <<\"" ++ Tenant ++ "\">>}},");
                {dedicated, Want} ->
                    Bin;
                _Other ->
                    throw({verdict, {boot_fail, journal_lease_tenant_mismatch}})
            end;
        error ->
            Bin
    end.

%% 把一段文本插到 {imboy, Env} 列表开头。
insert_env_first(Bin, Text) ->
    case app_tuple(Bin, <<"imboy">>) of
        {ok, _Open, Comma, _Close} ->
            case next_sig(Bin, Comma + 1) of
                { $[, L } ->
                    insert_after_list_open(Bin, L, Text);
                _ ->
                    throw(imboy_env_not_a_list)
            end;
        none ->
            throw(imboy_block_missing)
    end.

%% 输出文件由调用方先用 mktemp 建好（0600）：这里只截断重写，配置内容不经过更宽的
%% 权限窗口，也不上 stdout。
maybe_write({keys_ok, {boot_pass, _, _}}, Bin, OutPath) when OutPath =/= undefined ->
    case file:read_file_info(OutPath) of
        {ok, #file_info{}} ->
            case file:write_file(OutPath, Bin) of
                ok -> ok;
                {error, Reason} -> throw({write_failed, Reason})
            end;
        _ ->
            throw({write_failed, write_target_missing})
    end;
maybe_write(_, _, _) ->
    ok.

%% {imboy, Env} 必需键判定 + 启动级规则判定；必需键未过时不评启动级规则。
evaluate(Terms, RequiredKeys) ->
    %% sys.pro.config 允许嵌套 list（[[...]]）：consult 后展平找各 application 块。
    Config = lists:flatten(Terms),
    case app_env(imboy, Config) of
        {ok, Env} ->
            case required_keys(Env, RequiredKeys) of
                {[], []} -> {keys_ok, boot(Config, Env)};
                {Missing, Empty} -> {{keys_fail, Missing, Empty}, skip}
            end;
        error ->
            {{keys_error, missing_imboy_application_config}, skip}
    end.

app_env(App, Config) ->
    case lists:keyfind(App, 1, Config) of
        {App, Env} when is_list(Env) -> {ok, Env};
        _ -> error
    end.

%% 值非空才放行：Env 键是 atom，binary 比对永不相等。
required_keys(Env, RequiredKeys) ->
    Missing = [K || K <- RequiredKeys, lists:keyfind(K, 1, Env) =:= false],
    Empty = [K || K <- RequiredKeys, proplists:get_value(K, Env) =:= <<>>],
    {Missing, Empty}.

boot(Config, Env) ->
    Consumer =
        case proplists:get_value(projector_consumer_id, Env) of
            C when is_binary(C), C =/= <<>> -> C;
            _ -> ?CONSUMER_DEFAULT
        end,
    Journal =
        case [J || {imboy_journal, J} <- Config] of
            [] ->
                case lists:keymember(imboy_journal, 1, Config) of
                    true -> invalid;
                    false -> missing
                end;
            [J] when is_list(J) -> {ok, J};
            [_] -> invalid;
            %% 同名块出现多次时首者生效，属于歧义：不去猜，拒绝。
            _ -> duplicated
        end,
    case journal_rules(Journal, Consumer) of
        {ok, Mode, DataDir} ->
            %% Journal 起来之后才轮到的校验，按启动顺序依次判，首错即报。
            case first_error([fun projector_rules/1, fun lease_tenant_rules/1], Env) of
                ok -> {boot_pass, Mode, DataDir};
                {error, Reason} -> {boot_fail, Reason}
            end;
        {error, Reason} ->
            {boot_fail, Reason}
    end.

first_error([], _Env) ->
    ok;
first_error([Rule | Rules], Env) ->
    case Rule(Env) of
        ok -> first_error(Rules, Env);
        {error, Reason} -> {error, Reason}
    end.

%% 与 msg_journal_projector:validate_config/0 同判（Journal 起来之后 imboy_sup 立即
%% 启动它，缺配同样拒启）：callback 无缺省，必须是导出 project_batch/3 的模块。
%% 守卫不加载 release 代码，只认本仓库唯一的实现；其余数值键缺省合法，配了则
%% 必须是正整数，且轮询上限不小于轮询间隔。
projector_rules(Env) ->
    try
        case proplists:get_value(projector_callback, Env) of
            ?PROJECTOR_CALLBACK -> ok;
            undefined -> throw(projector_callback_missing);
            C when is_atom(C) -> throw({projector_callback_unsupported, C});
            Other -> throw({projector_callback_invalid, type(Other)})
        end,
        [
            case proplists:get_value(K, Env) of
                undefined -> ok;
                V when is_integer(V), V > 0 -> ok;
                V -> throw({projector_setting_invalid, K, type(V)})
            end
         || K <- ?PROJECTOR_POS_INTEGERS
        ],
        Poll = proplists:get_value(projector_poll_interval_ms, Env, 1000),
        MaxPoll = proplists:get_value(projector_max_poll_interval_ms, Env, 30000),
        case MaxPoll >= Poll of
            true -> ok;
            false -> throw({projector_poll_interval_invalid, Poll, MaxPoll})
        end
    catch
        throw:Reason -> {error, Reason}
    end.

%% {imboy, journal_lease_tenant} 是 Journal 租约签发、C2C 投递、C2G 控制投影、频道 feed
%% 回放等 ~50 个模块的必需键：读侧一律要求 {dedicated, Binary}（1..128 字节），多处是
%% 硬匹配——缺了不是降级而是进程崩溃；部署的切流前检查（imboy_ctl db
%% pg30-pretraffic-check）也以 tenant_unavailable 拒绝切流。没有代码缺省，必须由部署给。
lease_tenant_rules(Env) ->
    case proplists:get_value(journal_lease_tenant, Env) of
        {dedicated, T} when is_binary(T), byte_size(T) >= 1, byte_size(T) =< 128 -> ok;
        undefined -> {error, journal_lease_tenant_missing};
        {dedicated, _} -> {error, journal_lease_tenant_invalid};
        _Other -> {error, journal_lease_tenant_not_dedicated}
    end.

%% 与 imboy_journal_boot:validate_journal_runtime_config/0 同判（data_dir 绝对路径、mode、
%% cluster 成员拓扑；node() 相关断言在此无法求值故省略），另加 release 构建下
%% projector 的消费者契约。
journal_rules(Journal, Consumer) ->
    try
        {ok, JEnv} =
            case Journal of
                {ok, _} = OK -> OK;
                missing -> throw(journal_block_missing);
                invalid -> throw(journal_block_invalid);
                duplicated -> throw(journal_block_duplicated)
            end,
        Mode = proplists:get_value(mode, JEnv, single),
        ok =
            case Mode of
                single -> ok;
                cluster -> check_members(JEnv);
                _ -> throw({journal_mode_invalid, Mode})
            end,
        DataDir = proplists:get_value(data_dir, JEnv),
        ok = check_data_dir(DataDir),
        ok =
            case proplists:get_value(required_consumers, JEnv) of
                undefined -> throw(journal_required_consumers_missing);
                L when is_list(L) ->
                    case lists:member(Consumer, L) of
                        true -> ok;
                        false -> throw({journal_consumer_not_required, Consumer})
                    end;
                _ -> throw(journal_required_consumers_invalid)
            end,
        {ok, Mode, DataDir}
    catch
        throw:Reason -> {error, Reason}
    end.

check_data_dir(undefined) -> throw(journal_data_dir_missing);
check_data_dir(Dir) when is_list(Dir), Dir =/= [] ->
    case filename:pathtype(Dir) of
        absolute -> ok;
        _ -> throw({journal_data_dir_not_absolute, Dir})
    end,
    %% 调用方把该路径拼进远端 shell：只放行不改变 shell 语义的字符与规范路径段。
    case safe_data_dir(Dir) of
        true -> ok;
        false -> throw({journal_data_dir_unsafe, Dir})
    end;
check_data_dir(Value) -> throw({journal_data_dir_invalid, type(Value)}).

safe_data_dir(Dir) ->
    case re:run(Dir, "^[A-Za-z0-9._/@+-]+$") of
        {match, _} ->
            Segments = filename:split(Dir),
            not lists:any(fun(S) -> S =:= ".." orelse S =:= "." end, Segments);
        nomatch ->
            false
    end.

check_members(JEnv) ->
    Members = proplists:get_value(cluster_members, JEnv, []),
    Seed = proplists:get_value(cluster_seed_node, JEnv, undefined),
    ValidNode =
        fun
            (N) when is_atom(N), N =/= nonode@nohost ->
                case string:split(atom_to_list(N), "@", all) of
                    [Name, Host] when Name =/= [], Host =/= [] -> true;
                    _ -> false
                end;
            (_) ->
                false
        end,
    case
        is_list(Members) andalso length(Members) =:= 3 andalso
            lists:all(ValidNode, Members) andalso length(lists:usort(Members)) =:= 3 andalso
            lists:member(Seed, Members)
    of
        true -> ok;
        false -> throw(journal_cluster_members_invalid)
    end.

%% ---------------------------------------------------------------------------
%% 落盘存储身份（只读）。Journal 的 Ra 成员配置把数据目录绑定到「节点名 + 选民集 +
%% 保留策略」：imboy_journal_cluster 打开既有存储时逐项比对 ra/<uid>/config 与
%% identity/<cluster>.term，任一不同即以 ra_member_config_mismatch 拒启。节点名随发布
%% 变化的蓝绿部署因此会在停掉旧节点之后才崩（2026-12-15 第二次停机）。这里不加载
%% release 代码、不开 DETS，只读两个普通文件，与库同一套判定，供发布在任何节点启停
%% 之前执行。
%% ---------------------------------------------------------------------------

%% 配置规则全过之后才看落盘存储；没给 --node-name 的调用方（对配置真源的预检）不判。
store_check({keys_ok, {boot_pass, _, DataDir}} = Passed, Terms, Node, Pending, RelLib, MvOverride)
    when Node =/= undefined ->
    {ok, JEnv} = app_env(imboy_journal, lists:flatten(Terms)),
    case store_rules(DataDir, JEnv, Node, Pending, RelLib, MvOverride) of
        {ok, Store} -> {Passed, Store};
        %% journal_rekey_* 类失败把数据目录一并回传（发布链 resume 要用）；其余保持 skip。
        {error, Reason} ->
            case is_rekey_fail(Reason) of
                true -> {{keys_ok, {boot_fail, Reason}}, {store_fail_dir, DataDir}};
                false -> {{keys_ok, {boot_fail, Reason}}, skip}
            end
    end;
store_check(Evaluation, _Terms, _Node, _Pending, _RelLib, _MvOverride) ->
    {Evaluation, skip}.

is_rekey_fail({journal_rekey_txn_incomplete, _}) -> true;
is_rekey_fail(journal_rekey_txn_incomplete) -> true;
is_rekey_fail({journal_rekey_length_mismatch_with_rasn_files, _, _, _, _}) -> true;
is_rekey_fail(_) -> false.

%% 落盘存储身份（只读）。Pending=pending（--rekey-pending）时：候选≠落盘成员但落盘身份
%% 自洽 → REKEY_REQUIRED（发布链停旧节点后原地重签）；变长且存在 RASN dat → 拒。
%% RelLib / MvOverride：B-31 机器版本守卫的输入（候选 release 的 lib 目录与显式版本覆盖）。
%% 既有落盘成员路径下 release 侧无法判定（含 undefined）一律拒绝（fail-closed）；全新目录
%% 仅在调用方提供了 release 侧输入时核对 release 元数据。
store_rules(DataDir, JEnv, Node, Pending, RelLib, MvOverride) ->
    try
        %% 未完成事务最先判（含严格模式）：凡判定未完成，启动路径必须拒绝。
        case txn_status(DataDir) of
            none -> ok;
            complete -> ok;
            {incomplete, Detail} -> throw({journal_rekey_txn_incomplete, Detail})
        end,
        Candidate = check_node(Node),
        System = proplists:get_value(ra_system, JEnv, imboy_journal),
        Cluster = proplists:get_value(cluster_name, JEnv, imboy_journal),
        Members =
            case proplists:get_value(mode, JEnv, single) of
                single -> [Candidate];
                cluster -> proplists:get_value(cluster_members, JEnv, [])
            end,
        ServerId = {Cluster, Candidate},
        Voters = lists:sort([{Cluster, N} || N <- Members]),
        RaDir = filename:join(DataDir, "ra"),
        SidecarFile = file:read_file(filename:join([DataDir, "identity", atom_to_list(Cluster) ++ ".term"])),
        case {member_dirs(RaDir), SidecarFile} of
            %% 从未成为成员的目录：候选以自己的节点名建库。全新目录没有落盘机器版本
            %% 需要比较（store_new 不受机器版本守卫影响）；持久化格式标记若存在仍需合法。
            {[], {error, enoent}} ->
                ok = check_storage_format(DataDir, fresh),
                %% 全新目录没有落盘版本可比；但若调用方给了 release 侧输入
                %% （--release-lib-dir 推导/显式或 --release-machine-version），
                %% release 版本元数据缺失/损坏/覆盖不一致仍必须拒绝（fail-closed）。
                ok = check_release_only(RelLib, MvOverride),
                {ok, {store_new, DataDir}};
            %% 有身份旁证却没有成员目录（库判 existing_store_missing_identity）：不是新库。
            {[], {ok, _}} ->
                {error, journal_store_identity_missing};
            {[Member], Sidecar} ->
                %% 既有成员目录必须带可识别的持久化格式（库启动时同判）；标记缺失/非法/
                %% 不可读一律拒绝，不能把无法证明格式的目录当兼容存储放行。
                ok = check_storage_format(DataDir, existing),
                case read_member_config(filename:join(RaDir, Member)) of
                    {ok, #{id := Id, uid := Uid, initial_members := Ids,
                           cluster_name := Cluster, machine := Machine}} ->
                        case Id of
                            ServerId ->
                                ok = verify_member_voters_retention(Id, Ids, Voters, Machine, JEnv, Sidecar, System, Cluster, Uid, Members),
                                ok = check_machine_version(RaDir, Uid, RelLib, MvOverride),
                                {ok, {store_bound, Node}};
                            %% 节点差异最先报：它的处置最明确（换回落盘成员的节点名）。
                            _ ->
                                PersistedNode = node_of(Id),
                                case
                                    Pending =:= pending
                                    andalso is_atom(PersistedNode)
                                of
                                    true ->
                                        %% 变长 + RASN：原地重签要求等长名，必须在停旧节点之前拒绝。
                                        case
                                            length(atom_to_list(PersistedNode)) =/= length(atom_to_list(Candidate))
                                            andalso rasn_dat_files(RaDir, Uid) =/= []
                                        of
                                            true ->
                                                throw({journal_rekey_length_mismatch_with_rasn_files,
                                                    persisted, PersistedNode, candidate, Candidate});
                                            false ->
                                                %% 以落盘节点名为期望重验选民集/保留策略/旁证：
                                                %% 只有落盘身份本身完全自洽才允许 REKEY_REQUIRED。
                                                ok = verify_member_voters_retention(
                                                    Id, Ids, [Id], Machine, JEnv,
                                                    Sidecar, System, Cluster, Uid, [PersistedNode]),
                                                ok = check_machine_version(RaDir, Uid, RelLib, MvOverride),
                                                %% candidate 用原始字符串形态（与 store_bound 同约定）。
                                                {ok, {store_rekey_pending, PersistedNode, Node, DataDir}}
                                        end;
                                    _ ->
                                        throw({journal_member_node_mismatch,
                                            persisted, PersistedNode, candidate, Candidate})
                                end
                        end;
                    %% 形状不认识：库一律拒启；带 id 时仍把节点差异报出来。
                    {ok, #{id := Id}} ->
                        Id =:= ServerId orelse throw({journal_member_node_mismatch, persisted, node_of(Id), candidate, Candidate}),
                        throw(journal_member_config_invalid);
                    {ok, _} ->
                        throw(journal_member_config_invalid);
                    {error, Reason} ->
                        throw({journal_member_config_unreadable, Reason})
                end;
            {_Many, _} ->
                {error, journal_member_ambiguous}
        end
    catch
        throw:Thrown -> {error, Thrown};
        _:_ -> {error, journal_store_check_failed}
    end.

%% 选民集、保留策略与身份旁证的逐项核对（严格与 rekey-pending 两条路径共用同一套判定，
%% 差别只在期望的 ServerId/Members 取谁）。
verify_member_voters_retention(Id, Ids, Voters, Machine, JEnv, Sidecar, System, Cluster, Uid, Members) ->
    lists:sort(Ids) =:= lists:sort(Voters) orelse throw(journal_member_voters_mismatch),
    Stored =
        case Machine of
            {module, imboy_journal_wal_machine, S} -> S;
            _ -> throw(journal_member_config_invalid)
        end,
    Wanted = retention_policy(candidate_machine_config(JEnv)),
    case retention_policy(Stored) =:= Wanted of
        true ->
            ok;
        false ->
            throw(
                {journal_member_retention_mismatch, [
                    K
                 || K <- ?RETENTION_KEYS,
                    maps:get(K, retention_policy(Stored), undefined) =/= maps:get(K, Wanted, undefined)
                ]}
            )
    end,
    ok = check_sidecar(Sidecar, System, Cluster, Id, Uid, Members),
    ok.

%% 重签工具的事务残留（<data_dir>/rekey-txn/，只读判定，语义与工具 status 同一合同）：
%%   目录不存在 ⇒ none；任何 *.json 清单不可解析/非 map/state≠complete ⇒ 未完成或损坏；
%%   任何 *.backup 条目 ⇒ 未完成；lock 文件 ⇒ 未完成（不管持有者是否存活）；
%%   仅剩 state=complete 的清单（无备份无锁）⇒ complete。
txn_status(DataDir) ->
    TxnDir = filename:join(DataDir, "rekey-txn"),
    case file:list_dir(TxnDir) of
        %% 仅 enoent ⇒ 无事务；其余（eacces/enotdir/…）一律未完成——目录读不出
        %% 就无法证明「无未完成事务」，放行即 fail-open（形态 18/19：chmod 000 目录
        %% 与 rekey-txn 为普通文件都会被误判为 none，停旧节点前的门禁误过）。
        {error, enoent} ->
            none;
        {error, R} ->
            {incomplete, {txn_dir_unreadable, R}};
        {ok, Entries} ->
            HasLock = lists:member("lock", Entries),
            HasBackup = lists:any(fun(E) -> filename:extension(E) =:= ".backup" end, Entries),
            Manifests = [E || E <- Entries, filename:extension(E) =:= ".json"],
            ManifestVerdict =
                case lists:foldl(fun(_, {incomplete, _} = Acc) -> Acc;
                                    (M, Acc) -> manifest_status(filename:join(TxnDir, M), Acc)
                                 end, none, Manifests)
                of
                    none when Manifests =/= [] -> complete;
                    Other -> Other
                end,
            if
                HasLock -> {incomplete, lock_present};
                HasBackup -> {incomplete, backup_present};
                ManifestVerdict =:= complete -> complete;
                ManifestVerdict =:= none -> none;
                true -> ManifestVerdict
            end
    end.

%% 单个清单：读不出/解析失败/非 map ⇒ 损坏；state≠complete ⇒ 未完成。
manifest_status(Path, Acc) ->
    Status =
        case file:read_file(Path) of
            {error, _} ->
                {incomplete, manifest_unreadable};
            {ok, Bin} ->
                try json:decode(Bin) of
                    M when is_map(M) ->
                        case maps:get(<<"state">>, M, undefined) of
                            <<"complete">> -> none;
                            _ -> {incomplete, manifest_state_not_complete}
                        end;
                    _ ->
                        {incomplete, manifest_not_a_map}
                catch
                    _:_ -> {incomplete, manifest_unparsable}
                end
        end,
    case {Acc, Status} of
        {none, Next} -> Next;
        {_, none} -> Acc;
        {Prev, _} -> Prev
    end.

%% RASN 文件（ra/<uid>/ 下任意 *.dat）存在性：变长名 + 有 RASN = 原地重签必拒。
rasn_dat_files(RaDir, Uid) ->
    filelib:wildcard(filename:join([RaDir, uid_to_list(Uid), "**", "*.dat"])).

uid_to_list(U) when is_binary(U) -> unicode:characters_to_list(U);
uid_to_list(U) when is_atom(U) -> atom_to_list(U);
uid_to_list(U) when is_list(U) -> U.

%% 节点名会进判定行，也用于构造 atom：只接受 name@host 形态的部署标识字符。
check_node(Node) when is_list(Node), length(Node) =< 128 ->
    case re:run(Node, "^[A-Za-z0-9_-]+@[A-Za-z0-9._-]+$") of
        {match, _} -> list_to_atom(Node);
        nomatch -> throw(journal_node_name_invalid)
    end;
check_node(_) ->
    throw(journal_node_name_invalid).

%% 判定行里只写节点名（name@host），不展开 {cluster, node}。
node_of({_, N}) when is_atom(N) -> N;
node_of(Other) -> Other.

%% 持久化格式标记（与 imboy_journal_cluster:ensure_storage_format_marker/2 同判）：
%% 现格式 <data_dir>/.imboy_journal_storage_format = <<"wal-v1">>；旧标记
%% .imboy_journal_storage_engine = <<"wal">> 由库启动时自动迁移，接受；既有成员目录
%% 两者皆无 = 未标记的存量存储（库拒启 unmarked_existing_store_requires_migration），
%% 标记内容不符/不可读同样拒绝。全新目录（fresh）允许两标记皆缺。
check_storage_format(DataDir, Fresh) ->
    Marker = filename:join(DataDir, ".imboy_journal_storage_format"),
    OldMarker = filename:join(DataDir, ".imboy_journal_storage_engine"),
    case file:read_file(Marker) of
        {ok, <<"wal-v1">>} ->
            ok;
        {ok, _Other} ->
            throw(journal_storage_format_invalid);
        {error, enoent} ->
            case file:read_file(OldMarker) of
                {ok, <<"wal">>} ->
                    ok;
                {ok, _Other} ->
                    throw(journal_storage_format_invalid);
                {error, enoent} when Fresh =:= fresh ->
                    ok;
                {error, enoent} ->
                    throw(journal_storage_format_missing);
                {error, Reason} ->
                    throw({journal_storage_format_unreadable, Reason})
            end;
        {error, Reason} ->
            throw({journal_storage_format_unreadable, Reason})
    end.

%% 与 imboy_journal_cluster:member_directory_present/1 同判：只有 ra/ 下除 wal 之外的
%% 子目录才算落盘成员；names.dets、meta.dets、wal/ 是从未成为成员的节点也会有的脚手架。
member_dirs(RaDir) ->
    case file:list_dir(RaDir) of
        {error, enoent} -> [];
        {ok, Entries} ->
            [E || E <- Entries, E =/= "wal", filelib:is_dir(filename:join(RaDir, E))];
        {error, Reason} ->
            throw({journal_store_unavailable, Reason})
    end.

%% 与 ra_lib:consult/1 同判：Ra 把成员配置以 ~p. 文本写在 <成员目录>/config。
read_member_config(MemberDir) ->
    case file:read_file(filename:join(MemberDir, "config")) of
        {ok, Bin} ->
            case erl_scan:string(erlang:binary_to_list(Bin)) of
                {ok, Tokens, _} ->
                    case erl_parse:parse_term(Tokens) of
                        {ok, Term} -> {ok, Term};
                        {error, _} -> {error, unparsable}
                    end;
                {error, _, _} ->
                    {error, unparsable}
            end;
        {error, Reason} ->
            {error, Reason}
    end.

%% 与 imboy_journal_cluster:machine_config/4 的保留策略三项同值（缺省也同）。
candidate_machine_config(JEnv) ->
    #{
        required_consumers => proplists:get_value(required_consumers, JEnv, ?CONSUMERS_DEFAULT),
        max_pending_payload_bytes =>
            proplists:get_value(max_pending_payload_bytes, JEnv, ?PENDING_BYTES_DEFAULT),
        snapshot_interval => proplists:get_value(snapshot_interval, JEnv, ?SNAPSHOT_INTERVAL_DEFAULT)
    }.

%% 与 imboy_journal_cluster:retention_policy/1 同判：消费者顺序无意义，集合有意义。
retention_policy(Config) ->
    Policy = maps:with(?RETENTION_KEYS, Config),
    Policy#{required_consumers => lists:usort(maps:get(required_consumers, Policy, []))}.

%% 与 imboy_journal_cluster:check_identity/2 同判：没有旁证的旧安装放行，有则除 members
%% 顺序外逐字段相等。
check_sidecar({error, enoent}, _System, _Cluster, _ServerId, _Uid, _Members) ->
    ok;
check_sidecar({ok, Bin}, System, Cluster, ServerId, Uid, Members) ->
    Expected =
        #{
            schema_version => 1,
            system => System,
            cluster => Cluster,
            server_id => ServerId,
            uid => Uid,
            members => Members
        },
    try binary_to_term(Bin, [safe]) of
            #{members := StoredMembers} = Stored when is_list(StoredMembers) ->
                Same =
                    maps:remove(members, Stored) =:= maps:remove(members, Expected) andalso
                        lists:sort(StoredMembers) =:= lists:sort(Members),
                case {Same, maps:get(server_id, Stored, undefined)} of
                    {true, _} -> ok;
                    {false, StoredId} when StoredId =/= ServerId ->
                        throw({journal_member_node_mismatch, persisted, node_of(StoredId), candidate, node_of(ServerId)});
                    {false, _} ->
                        throw(journal_member_identity_mismatch)
                end;
            #{server_id := StoredId} when StoredId =/= ServerId ->
                throw({journal_member_node_mismatch, persisted, node_of(StoredId), candidate, node_of(ServerId)});
            _ ->
                throw(journal_member_identity_mismatch)
    catch
        error:badarg -> throw(journal_member_identity_invalid)
    end;
check_sidecar({error, Reason}, _System, _Cluster, _ServerId, _Uid, _Members) ->
    throw({journal_identity_unreadable, Reason}).

%% ---------------------------------------------------------------------------
%% B-31 机器版本只升不降（fail-closed）：低版本 release 打开「已生效更高机器版本」
%% 的存储时，Ra 会把它的有效版本置为高位并停止应用之后的任何条目（状态冻结、
%% 写入只进日志、调用超时，见 imboy-journal 运维手册第 6 节）。这里在启动前只读
%% 判定：
%%   release 侧 = 候选 release 的 imboy_journal_wal_machine:version()（权威；
%%   从 RelLib 加载一个纯模块读常量，--release-machine-version 仅作交叉核对：
%%   声明值必须与实际加载值一致，实际侧加载失败时拒绝，禁止伪报版本号绕过）。
%%   落盘侧   = 与落盘身份同一套只读口径：成员目录下 RASN 文件（快照/恢复检查点/
%%   dat 段）meta 里的 machine_version 与 ra/wal/*.wal、成员目录 .segment 里的
%%   机器版本升级条目（ETF atom 字节特征 + 整数解码）的最大值。
%% 判定（fail-closed）：
%%   * release 缺失/损坏/beam 缺失/加载失败/版本非整数/覆盖声明不一致 → 拒绝；
%%   * 既有落盘版本 unknown（读不出/格式无法确定）或 none（有成员目录但无任何版本
%%     信号，无法证明兼容）→ 拒绝；
%%   * 两侧可比较且落盘 > release → journal_machine_version_ahead_of_release 拒绝；
%%   * 落盘 =< release → 放行（落盘 < release 是升级路径，升级前备份由部署链决定）；
%%   * 全新目录（store_new，无成员目录）不进入本判定。
%% ---------------------------------------------------------------------------
%% 全新目录（store_new）路径：没有落盘版本需要比较；只有调用方提供了 release 侧
%% 输入时才核对 release 版本元数据（未提供时兼容配置真源预检，不因缺少 release
%% 路径而拒绝首次安装）。
check_release_only(undefined, undefined) ->
    ok;
check_release_only(RelLib, MvOverride) ->
    Release = release_machine_version(RelLib, MvOverride),
    io:format("journal_machine_version=release=~s on_disk=none~n", [mv_label(Release)]),
    case release_verdict(Release) of
        {ok, _} -> ok;
        {error, Reason} -> throw(Reason)
    end.

check_machine_version(RaDir, Uid, RelLib, MvOverride) ->
    OnDisk = on_disk_machine_version(RaDir, Uid),
    Release = release_machine_version(RelLib, MvOverride),
    io:format("journal_machine_version=release=~s on_disk=~s~n",
        [mv_label(Release), mv_label(OnDisk)]),
    check_machine_version_verdict(OnDisk, Release).

check_machine_version_verdict(OnDisk, Release) ->
    case release_verdict(Release) of
        {ok, R} ->
            case OnDisk of
                {ok, D} when is_integer(D), D >= 0 ->
                    case D > R of
                        true ->
                            throw({journal_machine_version_ahead_of_release, persisted, D, release, R});
                        false ->
                            ok
                    end;
                none ->
                    throw({journal_machine_version_on_disk_none, member_present});
                {unknown, Reason} ->
                    throw({journal_machine_version_on_disk_unknown, Reason});
                _ ->
                    throw({journal_machine_version_on_disk_unknown, invalid_value})
            end;
        {error, Reason} ->
            throw(Reason)
    end.

release_verdict({ok, N}) when is_integer(N), N >= 0 ->
    {ok, N};
release_verdict({unknown, Reason}) ->
    {error, {journal_machine_version_release_unknown, Reason}};
release_verdict(unknown) ->
    {error, {journal_machine_version_release_unknown, no_release_lib}};
release_verdict({invalid, Detail}) ->
    {error, {journal_machine_version_release_invalid, Detail}};
release_verdict({mismatch, Declared, Actual}) ->
    {error, {journal_machine_version_override_mismatch, declared, Declared, actual, Actual}};
release_verdict({override_unverified, Declared}) ->
    {error, {journal_machine_version_override_unverified, declared, Declared}}.

mv_label({ok, N}) when is_integer(N) -> integer_to_list(N);
mv_label(none) -> <<"none">>;
mv_label(unknown) -> <<"unknown">>;
mv_label({unknown, _}) -> <<"unknown">>;
mv_label({invalid, _}) -> <<"invalid">>;
mv_label({mismatch, _, _}) -> <<"mismatch">>;
mv_label({override_unverified, _}) -> <<"override_unverified">>;
mv_label(_) -> <<"unknown">>.

%% release 侧：候选 release 自带 beam 里的版本常量。显式覆盖必须与实际加载值一致
%% （实际侧加载失败时不允许只凭声明值放行）。
release_machine_version(RelLib, Override) ->
    Actual = load_release_machine_version(RelLib),
    case {Override, Actual} of
        {undefined, _} ->
            Actual;
        {N, {ok, N}} when is_integer(N) ->
            {ok, N};
        {N, {ok, A}} when is_integer(N) ->
            {mismatch, N, A};
        {N, {unknown, _}} when is_integer(N) ->
            {override_unverified, N};
        {_N, Invalid} ->
            Invalid
    end.

load_release_machine_version(undefined) ->
    {unknown, no_release_lib};
load_release_machine_version(RelLib) ->
    try
        EbinDirs = lists:sort(filelib:wildcard(filename:join(RelLib, "imboy_journal-*/ebin"))),
        case EbinDirs of
            [] ->
                {unknown, release_lib_empty};
            _ ->
                EbinDir = lists:last(EbinDirs),
                Beam = filename:join(EbinDir, "imboy_journal_wal_machine.beam"),
                case filelib:is_file(Beam) of
                    false ->
                        {unknown, beam_missing};
                    true ->
                        unload_release_machine(),
                        _ = code:del_path(EbinDir),
                        _ = code:add_patha(EbinDir),
                        Res =
                            try {ok, imboy_journal_wal_machine:version()}
                            catch _:_ -> {unknown, beam_load_failed}
                            after
                                _ = code:del_path(EbinDir),
                                unload_release_machine()
                            end,
                        case Res of
                            {ok, N} when is_integer(N), N >= 0 -> {ok, N};
                            {ok, N} when is_integer(N) -> {invalid, negative};
                            {ok, _} -> {invalid, non_integer};
                            {unknown, _} = Unknown -> Unknown
                        end
                end
        end
    catch
        _:_ -> {unknown, release_lib_error}
    end.

unload_release_machine() ->
    _ = code:purge(imboy_journal_wal_machine),
    _ = code:delete(imboy_journal_wal_machine),
    _ = code:purge(imboy_journal_wal_machine),
    ok.

%% 落盘侧最大有效版本：成员目录全部 RASN 文件的 meta machine_version + 成员目录
%% .segment 与 ra/wal/*.wal 的升级条目，取最大；没有任何信号返回 none。
%% 任何读取/解析失败（目录/文件不可读、RASN 头或 meta 损坏、WAL 读错误、非常规文件）
%% 一律返回 {unknown, Reason}——无法证明兼容即拒绝，不降级为 none。
on_disk_machine_version(RaDir, Uid) ->
    MemberDir = filename:join(RaDir, uid_to_list(Uid)),
    case list_all_files(MemberDir) of
        {error, Reason} ->
            {unknown, {member_dir_unreadable, Reason}};
        {ok, Files} ->
            Rasn = [rasn_meta_machine_version(F) || F <- Files],
            Segments = [
                wal_scan_machine_versions(F)
             || F <- Files, filename:extension(F) =:= ".segment"
            ],
            case file:list_dir(filename:join(RaDir, "wal")) of
                {error, enoent} ->
                    combine_mv_results(Rasn ++ Segments);
                {error, Reason} ->
                    {unknown, {wal_dir_unreadable, Reason}};
                {ok, Entries} ->
                    WalFiles = [
                        filename:join([RaDir, "wal", E])
                     || E <- Entries, filename:extension(E) =:= ".wal"
                    ],
                    Wal = [wal_scan_machine_versions(F) || F <- WalFiles],
                    combine_mv_results(Rasn ++ Segments ++ Wal)
            end
    end.

combine_mv_results(Results) ->
    case [R || {unknown, _} = R <- Results] of
        [First | _] ->
            First;
        [] ->
            case fold_max([R || {ok, _} = R <- Results]) of
                {ok, N} -> {ok, N};
                none -> none
            end
    end.

fold_max(List) ->
    fold_max(List, none).
fold_max([], Acc) ->
    Acc;
fold_max([{ok, N} | Rest], none) ->
    fold_max(Rest, {ok, N});
fold_max([{ok, N} | Rest], {ok, Acc}) when N > Acc ->
    fold_max(Rest, {ok, N});
fold_max([_ | Rest], Acc) ->
    fold_max(Rest, Acc).

list_all_files(Root) ->
    case file:list_dir(Root) of
        {error, Reason} -> {error, Reason};
        {ok, Entries} -> list_all_files(Root, Entries, [])
    end.
list_all_files(_Root, [], Acc) ->
    {ok, Acc};
list_all_files(Root, [E | Rest], Acc0) ->
    Path = filename:join(Root, E),
    case file:read_link_info(Path) of
        {ok, #file_info{type = directory}} ->
            case list_all_files(Path) of
                {ok, Sub} -> list_all_files(Root, Rest, Acc0 ++ Sub);
                {error, Reason} -> {error, {subdir_unreadable, Reason}}
            end;
        {ok, #file_info{type = regular}} ->
            list_all_files(Root, Rest, [Path | Acc0]);
        {ok, _} ->
            {error, unsupported_file_type};
        {error, Reason} ->
            {error, {entry_unreadable, Reason}}
    end.

%% RASN 头：magic(4) + version(1) + crc(4) + metaLen(4)，meta 为 term_to_binary 的
%% map，含 machine_version（与 journal_node_rekey.escript dat_meta 同口径）。
%% 非 RASN 文件（config/dets/…) 返回 none；RASN 头/meta 异常返回 unknown。
rasn_meta_machine_version(Path) ->
    case file:open(Path, [read, binary, raw]) of
        {ok, Fd} ->
            try
                case file:pread(Fd, 0, 13) of
                    eof ->
                        none;
                    {ok, <<"RASN", _V:8, _Crc:32, MetaSize:32/unsigned>>}
                        when MetaSize > 0, MetaSize =< 1048576 ->
                        case file:pread(Fd, 13, MetaSize) of
                            {ok, MetaBin} when byte_size(MetaBin) =:= MetaSize ->
                                %% 与 journal_node_rekey.escript dat_meta 同口径：
                                %% 不带 [safe]（escript VM 未加载 ra 的 atom 表，
                                %% [safe] 会把合法 meta 误判为 corrupt）。
                                case try binary_to_term(MetaBin) catch _:_ -> corrupt end of
                                    #{machine_version := MV} when is_integer(MV), MV >= 0 ->
                                        {ok, MV};
                                    #{machine_version := _} ->
                                        {unknown, rasn_meta_invalid};
                                    Map when is_map(Map) ->
                                        none;
                                    _ ->
                                        {unknown, rasn_meta_corrupt}
                                end;
                            {ok, _} ->
                                {unknown, rasn_meta_truncated};
                            eof ->
                                {unknown, rasn_meta_truncated};
                            {error, Reason} ->
                                {unknown, {rasn_read_failed, Reason}}
                        end;
                    {ok, <<"RASN", _/binary>>} ->
                        {unknown, rasn_header_invalid};
                    {ok, _} ->
                        none;
                    {error, Reason} ->
                        {unknown, {rasn_read_failed, Reason}}
                end
            after
                ok = file:close(Fd)
            end;
        {error, Reason} ->
            {unknown, {file_open_failed, Reason}}
    end.

%% ra/wal/*.wal 与成员目录 .segment：条目体是 term_to_binary。ra 3.3 机器版本升级
%% 条目是 {noop, #{ts => T}, MacVer}（当选 leader 追加，MacVer = 代码版本；本仓
%% vendored ra c5a8934 v3.3.0 实证）。旧版 {machine_version, Old, New} 形态一并扫描
%% 兼容。读错误返回 unknown（fail-closed）；读得到但没有匹配特征按无信号 none。
wal_scan_machine_versions(Path) ->
    %% 分块读（4MB 块 + 128B 重叠）避免大日志/大段文件整读内存；条目跨越块边界
    %% 由重叠兜住（升级条目字节长度 < 128）。
    case file:open(Path, [read, binary, raw]) of
        {ok, Fd} ->
            try
                scan_chunks(Fd, <<>>, none)
            after
                ok = file:close(Fd)
            end;
        {error, Reason} ->
            {unknown, {file_open_failed, Reason}}
    end.

scan_chunks(Fd, Carry, Acc) ->
    case file:read(Fd, 4194304) of
        {ok, Chunk} ->
            Bin = <<Carry/binary, Chunk/binary>>,
            NextAcc = fold_bin_mvs(Bin, Acc),
            KeepLen = min(byte_size(Bin), 128),
            NextCarry = binary:part(Bin, byte_size(Bin) - KeepLen, KeepLen),
            scan_chunks(Fd, NextCarry, NextAcc);
        eof ->
            Acc;
        {error, Reason} ->
            {unknown, {wal_read_failed, Reason}}
    end.

fold_bin_mvs(Bin, Acc) ->
    MvPats = [<<119, 15, "machine_version">>, <<118, 0, 15, "machine_version">>],
    MvNew =
        [decode_upgrade_new(Bin, P + Len)
         || Pat <- MvPats, {P, Len} <- binary:matches(Bin, Pat)],
    NoopNew =
        [decode_noop_version(Bin, P + Len)
         || Pat <- [<<119, 4, "noop">>, <<118, 0, 4, "noop">>],
            {P, Len} <- binary:matches(Bin, Pat)],
    fold_max(MvNew ++ NoopNew ++ [Acc]).

decode_noop_version(Bin, P) ->
    case Bin of
        <<_:P/binary, 116, 0, 0, 0, 1, 119, 2, $t, $s, Rest/binary>> ->
            case decode_etf_int(Rest, 0) of
                {ok, _Ts, Off} ->
                    case decode_etf_int(Rest, Off) of
                        {ok, New, _} -> {ok, New};
                        _ -> none
                    end;
                _ ->
                    none
            end;
        _ ->
            none
    end.

decode_upgrade_new(Bin, P) ->
    case decode_etf_int(Bin, P) of
        {ok, _Old, P1} ->
            case decode_etf_int(Bin, P1) of
                {ok, New, _} when is_integer(New), New >= 0 -> {ok, New};
                _ -> none
            end;
        _ ->
            none
    end.

decode_etf_int(Bin, P) when P < byte_size(Bin) ->
    case Bin of
        <<_:P/binary, 97, I, _/binary>> ->
            {ok, I, P + 2};
        <<_:P/binary, 98, I:32/unsigned-integer, _/binary>> ->
            {ok, I, P + 5};
        <<_:P/binary, 110, N, 0, V:(N*8)/unsigned-little-integer, _/binary>> when N =< 8 ->
            {ok, V, P + 3 + N};
        _ ->
            none
    end;
decode_etf_int(_Bin, _P) ->
    none.

%% ---------------------------------------------------------------------------
%% 文本级写入 {imboy_journal, data_dir}：不重排、不回显配置，只改必须改的字节。
%% 扫描时跳过 %% 注释、字符串、带引号 atom 与 $x 字符字面量，所以注释或字符串里
%% 出现的括号、甚至同名的 {data_dir, ...} 字样都不会被误认。
%% ---------------------------------------------------------------------------
apply_data_dir(Bin, Dir) ->
    case app_tuple(Bin, <<"imboy_journal">>) of
        {ok, Open, Comma, Close} ->
            set_in_block(Bin, Open, Comma, Close, Dir);
        none ->
            insert_block(Bin, Dir)
    end.

%% 顶层列表里直接作为元素的 {Name, ...} application 元组：
%% {ok, 起始 { 的偏移, 其后逗号的偏移, 配对 } 的偏移}；没有则 none。
app_tuple(Bin, Name) ->
    case next_sig(Bin, 0) of
        { $[, Start0 } ->
            {Start, _Levels} = innermost(Bin, Start0, 0),
            scan_block(Bin, Start + 1, 1, Name);
        _ ->
            throw(not_a_list)
    end.

%% sys.config 允许 [[...]] 包装：下钻到最内层列表，Levels 记录包装层数。
innermost(B, P, Levels) ->
    case next_sig(B, P + 1) of
        { $[, P2 } -> innermost(B, P2, Levels + 1);
        _ -> {P, Levels}
    end.

%% 包装层在收尾 ] 之后必须逐层闭合：否则内层 [ 不是包装而是元素，拒绝猜测。
tail_ok(_B, _P, 0) ->
    ok;
tail_ok(B, P, Levels) ->
    case next_sig(B, P) of
        { $], P2 } -> tail_ok(B, P2 + 1, Levels - 1);
        _ -> throw(unsupported_layout)
    end.

scan_block(B, P, LD, Name) ->
    case next_sig(B, P) of
        eos ->
            none;
        { $], _ } when LD =:= 1 ->
            none;
        { $], P2 } ->
            scan_block(B, P2 + 1, LD - 1, Name);
        { $[, P2 } ->
            scan_block(B, P2 + 1, LD + 1, Name);
        { ${, P2 } when LD =:= 1 ->
            %% next_sig 返回 {字符, 偏移}；这里要的是 atom 首字母的偏移。
            {_, AtomStart} = next_sig(B, P2 + 1),
            case word_at(B, AtomStart, Name) of
                {ok, After} ->
                    case next_sig(B, After) of
                        { $,, Comma } -> {ok, P2, Comma, match_brace(B, P2)};
                        _ -> scan_block(B, After, LD, Name)
                    end;
                false ->
                    scan_block(B, P2 + 1, LD, Name)
            end;
        { _, P2 } ->
            scan_block(B, P2 + 1, LD, Name)
    end.

match_brace(B, Open) ->
    match_brace(B, Open + 1, 1).

match_brace(B, P, Depth) ->
    case next_sig(B, P) of
        { ${, P2 } -> match_brace(B, P2 + 1, Depth + 1);
        { $}, P2 } when Depth =:= 1 -> P2;
        { $}, P2 } -> match_brace(B, P2 + 1, Depth - 1);
        { _, P2 } -> match_brace(B, P2 + 1, Depth);
        eos -> throw(unterminated)
    end.

word_at(B, P, Word) when P >= 0, P + byte_size(Word) =< byte_size(B) ->
    case binary:part(B, P, byte_size(Word)) =:= Word of
        true ->
            %% 其后紧跟 atom 续字符（如 imboy_journal_x）不算命中；文件到此结束则算。
            Following = P + byte_size(Word) < byte_size(B) andalso atom_char(binary:at(B, P + byte_size(Word))),
            case Following of
                true -> false;
                false -> {ok, P + byte_size(Word)}
            end;
        false ->
            false
    end;
word_at(_, _, _) ->
    false.

atom_char(C) when C >= $a, C =< $z; C >= $A, C =< $Z; C >= $0, C =< $9; C =:= $_; C =:= $@ ->
    true;
atom_char(_) ->
    false.

set_in_block(B, Open, Comma, Close, Dir) ->
    case data_dir_tuples(B, Open + 1, Close, []) of
        [{ValueStart, ValueEnd}] ->
            Head = binary:part(B, 0, ValueStart),
            Tail = binary:part(B, ValueEnd, byte_size(B) - ValueEnd),
            iolist_to_binary([Head, $", Dir, $", Tail]);
        [] ->
            %% 块内尚无 data_dir：插到环境列表开头。
            case next_sig(B, Comma + 1) of
                { $[, L } ->
                    insert_after_list_open(B, L, ["{data_dir, \"", Dir, "\"},"]);
                _ ->
                    throw(journal_block_invalid)
            end;
        %% 已有多处 data_dir（首者生效）时不去猜该改哪个：拒绝写入，原文件不动。
        _ ->
            throw(journal_data_dir_duplicated)
    end.

%% 在列表起始 [ 之后插入 Text；单行块里逗号后不是空白时补一个空格，
%% 避免 `{...},{mode, ...}` 挤在一起。
insert_after_list_open(B, L, Text) ->
    Head = binary:part(B, 0, L + 1),
    Tail = binary:part(B, L + 1, byte_size(B) - L - 1),
    Gap =
        case binary:at(B, L + 1) of
            C when C =:= $\s; C =:= $\t; C =:= $\n; C =:= $\r -> "";
            _ -> " "
        end,
    iolist_to_binary([Head, Text, Gap, Tail]).

%% 块内各处 {data_dir, "..."} 的字符串字面量区间（含引号），按出现顺序。
data_dir_tuples(B, P, Limit, Acc) ->
    case next_sig(B, P) of
        eos ->
            lists:reverse(Acc);
        { ${, P2 } when P2 < Limit ->
            case word_at(B, P2 + 1, <<"data_dir">>) of
                {ok, After} ->
                    case next_sig(B, After) of
                        { $,, _ } ->
                            {S, E} = data_dir_value(B, After + 1),
                            data_dir_tuples(B, E, Limit, [{S, E} | Acc]);
                        _ ->
                            data_dir_tuples(B, After, Limit, Acc)
                    end;
                false ->
                    data_dir_tuples(B, P2 + 1, Limit, Acc)
            end;
        { _, P2 } when P2 < Limit ->
            data_dir_tuples(B, P2 + 1, Limit, Acc);
        _ ->
            lists:reverse(Acc)
    end.

data_dir_value(B, P) ->
    %% 值必须是字符串字面量。next_sig 会把整个字符串跳过去（拿不到起始引号），
    %% 所以这里只跳空白与注释。
    case next_loose(B, P) of
        { $", S } -> {S, skip_quoted(B, S + 1, $")};
        _ -> throw(not_a_string_literal)
    end.

next_loose(B, P) when P >= byte_size(B) ->
    eos;
next_loose(B, P) ->
    case binary:at(B, P) of
        C when C =:= $\s; C =:= $\t; C =:= $\n; C =:= $\r -> next_loose(B, P + 1);
        $% -> next_loose(B, skip_to_eol(B, P));
        C -> {C, P}
    end.

%% 整块缺失：在最内层列表收尾 ] 之前追加标准块，并给前一个元素补逗号。
%% Prev = 收尾 ] 之前最后一个有语义的字符：} 或 ]（补逗号）、,（尾随逗号，直接追加）、
%% none（空列表）。
insert_block(B, Dir) ->
    { $[, Start0 } = next_sig(B, 0),
    {Start, Levels} = innermost(B, Start0, 0),
    {Prev, Close} = list_close(B, Start),
    tail_ok(B, Close + 1, Levels),
    {CutAt, Insert} =
        case Prev of
            none ->
                {Close, ["\n    ", block_text(Dir), "\n    "]};
            { C, Pos } when C =:= $}; C =:= $] ->
                {Pos + 1, [",\n    ", block_text(Dir)]};
            { $,, Pos } ->
                {Pos + 1, ["\n    ", block_text(Dir)]};
            _ ->
                throw(unsupported_layout)
        end,
    <<Head:CutAt/binary, Tail/binary>> = B,
    iolist_to_binary([Head, Insert, Tail]).

%% 最内层列表的收尾：{最后一个有语义字符（含 ] 或 } 或 ,）的偏移|none, 收尾 ] 的偏移}。
list_close(B, P, Depth, Prev) ->
    case next_sig(B, P) of
        eos ->
            throw(unterminated);
        { $], P2 } when Depth =:= 1 ->
            {Prev, P2};
        { $], P2 } ->
            list_close(B, P2 + 1, Depth - 1, { $], P2 });
        { $[, P2 } ->
            list_close(B, P2 + 1, Depth + 1, { $[, P2 });
        { C, P2 } ->
            list_close(B, P2 + 1, Depth, { C, P2 })
    end.

list_close(B, Start) ->
    list_close(B, Start + 1, 1, none).

block_text(Dir) ->
    [
        "{imboy_journal, [\n",
        "        {mode, single},\n",
        "        {data_dir, \"",
        Dir,
        "\"},\n",
        "        {required_consumers, [<<\"postgres-projector-v1\">>]},\n",
        "        {max_pending_payload_bytes, 1073741824},\n",
        "        {snapshot_interval, 1000}\n",
        "    ]}"
    ].

%% 下一个有语义的字节：跳过空白、% 注释、字符串、带引号 atom 与 $x 字符字面量。
next_sig(B, P) when P >= byte_size(B) ->
    eos;
next_sig(B, P) ->
    case binary:at(B, P) of
        C when C =:= $\s; C =:= $\t; C =:= $\n; C =:= $\r ->
            next_sig(B, P + 1);
        $% ->
            next_sig(B, skip_to_eol(B, P));
        $" ->
            next_sig(B, skip_quoted(B, P + 1, $"));
        $' ->
            next_sig(B, skip_quoted(B, P + 1, $'));
        $$ ->
            next_sig(B, skip_char(B, P + 1));
        C ->
            {C, P}
    end.

skip_quoted(B, P, _Q) when P >= byte_size(B) ->
    P;
skip_quoted(B, P, Q) ->
    case binary:at(B, P) of
        $\\ when P + 1 < byte_size(B) -> skip_quoted(B, P + 2, Q);
        C when C =:= Q -> P + 1;
        _ -> skip_quoted(B, P + 1, Q)
    end.

skip_to_eol(B, P) when P >= byte_size(B) ->
    P;
skip_to_eol(B, P) ->
    case binary:at(B, P) of
        $\n -> P + 1;
        _ -> skip_to_eol(B, P + 1)
    end.

%% $x 字符字面量：转义形如 $\n $\s $\^A $\x41 $\123，其后一个字节不参与语法。
skip_char(B, P) when P >= byte_size(B) ->
    P;
skip_char(B, P) ->
    case binary:at(B, P) of
        $\\ when P + 1 < byte_size(B) ->
            case binary:at(B, P + 1) of
                $x -> skip_while(B, P + 2, fun(C) -> is_hex(C) end);
                $^ -> P + 3;
                C when C >= $0, C =< $7 -> skip_while(B, P + 1, fun(D) -> D >= $0 andalso D =< $7 end);
                _ -> P + 2
            end;
        _ ->
            P + 1
    end.

skip_while(B, P, Pred) ->
    case P < byte_size(B) andalso Pred(binary:at(B, P)) of
        true -> skip_while(B, P + 1, Pred);
        false -> P
    end.

is_hex(C) when C >= $0, C =< $9; C >= $a, C =< $f; C >= $A, C =< $F ->
    true;
is_hex(_) ->
    false.

%% 非字符串的 data_dir 只报类型，不回显值。
type(V) when is_binary(V) -> binary;
type(V) when is_atom(V) -> atom;
type(V) when is_integer(V) -> integer;
type(V) when is_map(V) -> map;
type(V) when is_tuple(V) -> tuple;
type(_) -> other.

%% consult 失败只归类原因：erl_scan/erl_parse 的错误项带着配置文件里的字面量。
consult_error({Line, Module, _}) when is_integer(Line), is_atom(Module) ->
    {consult_failed, {parse_error, Module, Line}};
consult_error(Reason) when is_atom(Reason) -> {consult_failed, Reason};
consult_error(_) -> consult_failed_unknown.

print(skip) ->
    ok;
print(Verdict) ->
    io:format("~s~n", [render(Verdict)]).

render(keys_ok) ->
    <<"CONFIG_KEYS_OK">>;
render({keys_fail, Missing, Empty}) ->
    [
        "CONFIG_KEYS_FAIL missing=[",
        flat(Missing, ","),
        "] empty_binary=[",
        flat(Empty, ","),
        $]
    ];
render({keys_error, Reason}) ->
    ["CONFIG_KEYS_ERROR ", flat(Reason, " ")];
render({boot_pass, Mode, DataDir}) ->
    ["BOOT_CONFIG=PASS mode=", flat(Mode, " "), $\n, "journal_data_dir=", DataDir];
render({boot_fail, Reason}) ->
    ["BOOT_CONFIG=FAIL ", flat(Reason, " ")];
render({store_fail_dir, DataDir}) ->
    ["journal_data_dir=", DataDir];
render({store_new, DataDir}) ->
    ["JOURNAL_STORE=NEW data_dir=", DataDir];
render({store_bound, Node}) ->
    ["JOURNAL_STORE=BOUND node=", Node];
render({store_rekey_pending, Persisted, Candidate, _DataDir}) ->
    ["JOURNAL_STORE=REKEY_REQUIRED persisted=", flat(Persisted, " "),
        " candidate=", printable(Candidate)].

%% 判定必须单行且只含可打印 ASCII：~p 会把长项折行，路径等自由文本不得破坏日志行。
flat(Term, _Sep) when is_tuple(Term); is_atom(Term); is_integer(Term); is_binary(Term) ->
    printable(flat_term(Term));
flat(Terms, Sep) when is_list(Terms) ->
    printable(join([flat_term(T) || T <- Terms], Sep)).

flat_term(T) when is_atom(T) -> atom_to_binary(T);
flat_term(T) when is_integer(T) -> integer_to_binary(T);
flat_term(T) when is_binary(T) -> T;
flat_term([C | _] = T) when is_integer(C) -> T;
flat_term(T) when is_list(T) -> join([flat_term(E) || E <- T], " ");
flat_term(T) when is_tuple(T) -> join([flat_term(E) || E <- tuple_to_list(T)], " ");
flat_term(_) -> <<"term">>.

join([], _Sep) -> [];
join([Part], _Sep) -> Part;
join([Part | Rest], Sep) -> [Part, Sep | join(Rest, Sep)].

printable(IoList) ->
    Text = iolist_to_binary(IoList),
    << <<(if 32 =< C andalso C =< 126 -> C; true -> $  end)>> || <<C>> <= Text >>.

%% ---------------------------------------------------------------------------
%% 自测：全部形状在进程内走 evaluate/2 与 render/1（与 CLI 同一条判定与输出路径）。
%% ---------------------------------------------------------------------------
%% 自测夹具：各用一个最小合法形状。
%% 最小可启动的 {imboy, Env}：必需键 + Journal projector 回调 + 租户绑定；Extra 排在前面（首者生效）。
st_app() ->
    st_app([]).

st_app(Extra) ->
    {imboy,
        Extra ++ [
            {journal_lease_tenant, {dedicated, <<"pro">>}},
            {cs_widget_subject_key, <<"k">>},
            {projector_callback, ?PROJECTOR_CALLBACK}
        ]}.

st_consumers() ->
    {required_consumers, [<<"postgres-projector-v1">>]}.

st_dir() ->
    {data_dir, "/var/lib/imboy/journal"}.

st_pass() ->
    {keys_ok, {boot_pass, single, "/var/lib/imboy/journal"}}.

%% 整块缺失（none）或给定 journal 块，搭配最小 {imboy, ...} 块。
st_good(none) ->
    [st_app()];
st_good(Journal) ->
    [st_app(), Journal].

st_single() ->
    {imboy_journal, [{mode, single}, st_dir(), st_consumers()]}.

st_members() ->
    ['imboy1@10.0.0.1', 'imboy2@10.0.0.2', 'imboy3@10.0.0.3'].

%% 自测用例表：{名称, sys.config 项列表, 期望判定}。
self_test_cases() ->
    journal_pass_cases() ++ journal_fail_cases() ++ projector_pass_cases() ++
        projector_fail_cases() ++ tenant_pass_cases() ++ tenant_fail_cases() ++
        required_key_cases().

journal_pass_cases() ->
    Pass = st_pass(),
    Dir = st_dir(),
    Consumers = st_consumers(),
    [
        {"single_ok", st_good(st_single()), Pass},
        {"mode_defaults_to_single", st_good({imboy_journal, [Dir, Consumers]}), Pass},
        {"nested_wrapper_[[...]]", [[st_good(st_single())]], Pass},
        {"custom_consumer_id",
            [
                st_app([{projector_consumer_id, <<"tenant-projector">>}]),
                {imboy_journal, [Dir, {required_consumers, [<<"tenant-projector">>]}]}
            ],
            Pass},
        {"cluster_ok",
            st_good({imboy_journal, [
                {mode, cluster},
                Dir,
                Consumers,
                {cluster_members, st_members()},
                {cluster_seed_node, 'imboy1@10.0.0.1'}
            ]}),
            {keys_ok, {boot_pass, cluster, "/var/lib/imboy/journal"}}}
    ].

journal_fail_cases() ->
    Good = fun st_good/1,
    Dir = st_dir(),
    Consumers = st_consumers(),
    Fail = fun(Reason) -> {keys_ok, {boot_fail, Reason}} end,
    [
        %% 2026-12-14 事故形状：服务器配置真源整块缺失 → 库缺省相对路径 → 拒启。
        {"incident_block_missing", Good(none), Fail(journal_block_missing)},
        {"block_not_a_list", Good({imboy_journal, #{}}), Fail(journal_block_invalid)},
        {"block_duplicated", [st_app(), st_single(), st_single()], Fail(journal_block_duplicated)},
        {"data_dir_library_default_relative",
            Good({imboy_journal, [{data_dir, "data/imboy_journal"}, Consumers]}),
            Fail({journal_data_dir_not_absolute, "data/imboy_journal"})},
        {"data_dir_missing", Good({imboy_journal, [Consumers]}), Fail(journal_data_dir_missing)},
        {"data_dir_not_a_string", Good({imboy_journal, [{data_dir, 42}, Consumers]}),
            Fail({journal_data_dir_invalid, integer})},
        {"data_dir_shell_unsafe",
            Good({imboy_journal, [{data_dir, "/var/lib/im boy/$JOURNAL"}, Consumers]}),
            Fail({journal_data_dir_unsafe, "/var/lib/im boy/$JOURNAL"})},
        {"data_dir_dotdot",
            Good({imboy_journal, [{data_dir, "/var/lib/../etc/imboy"}, Consumers]}),
            Fail({journal_data_dir_unsafe, "/var/lib/../etc/imboy"})},
        %% 库缺省 pg_projector ≠ backend 缺省：不显式配置 = projector 拒启。
        {"required_consumers_missing", Good({imboy_journal, [Dir]}),
            Fail(journal_required_consumers_missing)},
        {"consumer_not_required",
            Good({imboy_journal, [Dir, {required_consumers, [<<"pg_projector">>]}]}),
            Fail({journal_consumer_not_required, <<"postgres-projector-v1">>})},
        {"mode_unknown", Good({imboy_journal, [{mode, neither}, Dir, Consumers]}),
            Fail({journal_mode_invalid, neither})},
        {"cluster_members_invalid",
            Good({imboy_journal, [
                {mode, cluster},
                Dir,
                Consumers,
                {cluster_members, lists:sublist(st_members(), 2)},
                {cluster_seed_node, 'imboy1@10.0.0.1'}
            ]}),
            Fail(journal_cluster_members_invalid)}
    ].

projector_pass_cases() ->
    [
        {"projector_defaults_ok", st_good(st_single()), st_pass()},
        {"projector_custom_settings_ok",
            st_good(st_single()) ++
                [
                    {imboy, [
                        {cs_widget_subject_key, <<"k">>},
                        {projector_callback, ?PROJECTOR_CALLBACK},
                        {projector_poll_interval_ms, 250},
                        {projector_max_poll_interval_ms, 250},
                        {projector_timeout_ms, 9000},
                        {projector_batch_size, 50},
                        {projector_max_partitions_per_poll, 2}
                    ]}
                ],
            st_pass()}
    ].

%% Journal 起来之后 imboy_sup 立即启动 projector（msg_journal_projector:validate_config/0）：
%% 2026-12-15 生产第二次拒启就是这里——首版守卫只看 imboy_app 的校验，放行了缺回调的配置。
projector_fail_cases() ->
    Bare = {imboy, [{cs_widget_subject_key, <<"k">>}]},
    Fail = fun(Reason) -> {keys_ok, {boot_fail, Reason}} end,
    [
        {"projector_callback_missing", [Bare, st_single()], Fail(projector_callback_missing)},
        {"projector_callback_undefined",
            [st_app([{projector_callback, undefined}]), st_single()], Fail(projector_callback_missing)},
        {"projector_callback_unsupported",
            [st_app([{projector_callback, some_other_module}]), st_single()],
            Fail({projector_callback_unsupported, some_other_module})},
        {"projector_callback_invalid_type",
            [st_app([{projector_callback, <<"x">>}]), st_single()],
            Fail({projector_callback_invalid, binary})},
        {"projector_setting_not_positive",
            [st_app([{projector_batch_size, 0}]), st_single()],
            Fail({projector_setting_invalid, projector_batch_size, integer})},
        {"projector_setting_wrong_type",
            [st_app([{projector_timeout_ms, <<"5000">>}]), st_single()],
            Fail({projector_setting_invalid, projector_timeout_ms, binary})},
        {"projector_poll_exceeds_max",
            [
                st_app([{projector_poll_interval_ms, 5000}, {projector_max_poll_interval_ms, 1000}]),
                st_single()
            ],
            Fail({projector_poll_interval_invalid, 5000, 1000})}
    ].

tenant_pass_cases() ->
    %% 128 字节是读侧上限。
    Long = {journal_lease_tenant, {dedicated, binary:copy(<<"t">>, 128)}},
    [
        {"tenant_dedicated_ok", st_good(st_single()), st_pass()},
        {"tenant_max_length_ok", [st_app([Long]), st_single()], st_pass()}
    ].

%% {imboy, journal_lease_tenant} 读侧一律硬匹配 {dedicated, Binary}：2026-12-15 生产第三次
%% 发布，候选健康但切流前检查以 tenant_unavailable 拒绝——停机前的 release 与配置真源
%% 都没有这个键，没有任何安装形态渲染它。
tenant_fail_cases() ->
    Bare = {imboy, [{cs_widget_subject_key, <<"k">>}, {projector_callback, ?PROJECTOR_CALLBACK}]},
    Fail = fun(Reason) -> {keys_ok, {boot_fail, Reason}} end,
    Tenant = fun(V) -> st_app([{journal_lease_tenant, V}]) end,
    [
        {"tenant_missing", [Bare, st_single()], Fail(journal_lease_tenant_missing)},
        {"tenant_empty", [Tenant({dedicated, <<>>}), st_single()], Fail(journal_lease_tenant_invalid)},
        {"tenant_not_binary", [Tenant({dedicated, pro}), st_single()], Fail(journal_lease_tenant_invalid)},
        {"tenant_too_long",
            [Tenant({dedicated, binary:copy(<<"t">>, 129)}), st_single()],
            Fail(journal_lease_tenant_invalid)},
        {"tenant_not_dedicated",
            [Tenant({shared, <<"x">>}), st_single()], Fail(journal_lease_tenant_not_dedicated)},
        {"tenant_wrong_shape", [Tenant(<<"pro">>), st_single()], Fail(journal_lease_tenant_not_dedicated)}
    ].

required_key_cases() ->
    Key = cs_widget_subject_key,
    [
        {"required_key_missing", [{imboy, [{other_key, 1}]}, st_single()], {{keys_fail, [Key], []}, skip}},
        {"required_key_empty_binary", [{imboy, [{Key, <<>>}]}, st_single()], {{keys_fail, [], [Key]}, skip}},
        {"imboy_block_missing", [st_single()], {{keys_error, missing_imboy_application_config}, skip}}
    ].

self_test() ->
    Cases = self_test_cases(),
    Results = [{Name, evaluate(Terms, [cs_widget_subject_key]), Expected} || {Name, Terms, Expected} <- Cases],
    Failed = [Result || {_, Got, Expected} = Result <- Results, Got =/= Expected],
    %% 判定对了还不够：每个结果的实际输出必须行数确定、逐行可打印 ASCII
    %% （调用方按前缀逐行解析：boot_pass 固定 2 行，其余 1 行）。
    BadLines = lists:append([
        check_render(Name, Verdict)
     || {Name, Got, _} <- Results,
        Verdict <- tuple_to_list(Got),
        Verdict =/= skip
    ]),
    ApplyFailed = apply_self_test(),
    StoreFailed = store_self_test(),
    case {Failed, BadLines, ApplyFailed, StoreFailed} of
        {[], [], [], []} ->
            io:format("BOOT_CONFIG_SELF_TEST=PASS cases=~p~n", [
                length(Cases) + length(store_cases())
            ]);
        _ ->
            [
                io:format(standard_error, "BOOT_CONFIG_SELF_TEST=FAIL ~ts got=~w expected=~w~n", [
                    Name, Got, Expected
                ])
             || {Name, Got, Expected} <- Failed
            ] ++
                [
                    io:format(standard_error,
                        "BOOT_CONFIG_SELF_TEST=FAIL ~ts bad_output=~w~n",
                        [Name, Lines]
                    )
                 || {Name, Lines} <- BadLines
                ] ++
                [
                    io:format(standard_error, "BOOT_CONFIG_SELF_TEST=FAIL apply ~ts ~w~n", [Name, Detail])
                 || {Name, Detail} <- ApplyFailed
                ] ++
                [
                    io:format(standard_error, "BOOT_CONFIG_SELF_TEST=FAIL store ~ts ~w~n", [Name, Detail])
                 || {Name, Detail} <- StoreFailed
                ],
            halt(1)
    end.

%% 写入选项的文本写入：每种形状写入后必须可解析、判定通过、幂等，
%% 且只动该动的字节（注释、字符串、其他 application 块原样保留）。

apply_self_test() ->
    Pass = {keys_ok, {boot_pass, single, ?APPLY_DIR}},
    [
        {Name, Detail}
     || {Name, Text, Opts, Checks, Expect} <- apply_cases(),
        {error, Detail} <- [apply_case(Text, Opts, Checks, Expect)]
    ] ++
        apply_refusals() ++
        apply_rejections(Pass).

%% 夹具：{imboy, [...]} 块（注释与字符串里带假括号、假块名）、以传入路径生成标准
%% journal 块的函数、required_consumers 行、以 {imboy, [...]} 开头的文件头。
apply_fixtures() ->
    App =
        "    {imboy, [\n"
        "        %% 注释里的 {imboy_journal, [{data_dir, \"/commented\"}] 不算数\n"
        "        {note, \"brackets ]} %% and {imboy_journal, [ inside a string\"}\n"
        "    ]}",
    Block =
        fun(Path) ->
            "    {imboy_journal, [\n        {mode, single},\n        {data_dir, \"" ++ Path ++
                "\"},\n        {required_consumers, [<<\"postgres-projector-v1\">>]}\n    ]}"
        end,
    Consumers = "{required_consumers, [<<\"postgres-projector-v1\">>]}",
    AppFirst = "[\n" ++ App ++ ",\n",
    %% 已绑了另一个租户的 {imboy, [...]} 块。
    Bound =
        binary:replace(
            unicode:characters_to_binary(App),
            <<"{imboy, [\n">>,
            <<"{imboy, [\n        {journal_lease_tenant, {dedicated, <<\"acme\">>}},\n">>
        ),
    {App, AppFirst, Block, Consumers, Bound}.

apply_checks() ->
    Lit = <<"{data_dir, \"/var/lib/imboy/journal\"}">>,
    Consumers = "{required_consumers, [<<\"postgres-projector-v1\">>]}",
    TenantLine = "{journal_lease_tenant, {dedicated, <<\"pro\">>}},",
    fun
        (block_once) -> {"block once", once(Lit)};
        (old_gone) -> {"old path gone", none(<<"/old/path">>)};
        (app_untouched) ->
            {"app content kept", has("{note, \"brackets ]} %% and {imboy_journal, [ inside a string\"}")};
        (trailing_comment) -> {"trailing comment kept", has("尾部注释")};
        (commented) -> {"commented path kept", once(<<"/commented">>)};
        (wrapped) ->
            {"still wrapped", fun(B) -> binary:first(B) =:= $[ andalso last_nonspace(B) =:= $. end};
        (identity) -> {"identity comment kept", has("%% IMBOY_TSID_DEPLOY_IDENTITY 1 2 3")};
        (inserted) -> {"inserted once", once(<<"{data_dir, \"/var/lib/imboy/journal\"},">>)};
        (before_consumers) -> {"inserted before consumers", before(<<"{data_dir">>, Consumers)};
        (inline) ->
            {"inline insert", has(<<"[{data_dir, \"/var/lib/imboy/journal\"}, {mode, single}">>)};
        (callback_once) -> {"projector callback once", once("{projector_callback, msg_journal_c2c_projector_callback},")};
        (tenant_once) -> {"tenant once", once(TenantLine)};
        (tenant_bound_once) -> {"bound tenant kept", once("{journal_lease_tenant, {dedicated, <<\"acme\">>}},")};
        (tenant_first) -> {"tenant inserted at env start", before("{journal_lease_tenant", "{note,")}
    end.

%% {名称, 配置文本, 写入选项 {目录, 租户}, 写入结果须满足的检查, 期望判定}。
apply_cases() ->
    {App, AppFirst, Block, Consumers, Bound} = apply_fixtures(),
    C = apply_checks(),
    Pass = {keys_ok, {boot_pass, single, ?APPLY_DIR}},
    DirOnly = { ?APPLY_DIR, undefined },
    TenantOnly = {undefined, ?APPLY_TENANT},
    %% 已绑租户 acme 的文件头：只给目录的用例用它，才过得了租户规则。
    BoundFirst = "[\n" ++ binary_to_list(Bound) ++ ",\n",
    NoDataDir = "    {imboy_journal, [\n        {mode, single},\n        " ++ Consumers ++ "\n    ]}\n].\n",
    OneLine = "    {imboy_journal, [{mode, single}, " ++ Consumers ++ "]}\n].\n",
    [
        %% 目录与租户一起写：缺租户的 {imboy, [...]} 补上绑定。
        {"append_after_trailing_comment",
            "[\n" ++ App ++ "\n    %% 尾部注释，必须原样保留。\n].\n",
            { ?APPLY_DIR, ?APPLY_TENANT },
            [C(block_once), C(trailing_comment), C(app_untouched), C(commented), C(callback_once), C(tenant_once)],
            Pass},
        {"replace_existing_data_dir",
            AppFirst ++ Block("/old/path") ++ "\n].\n",
            { ?APPLY_DIR, ?APPLY_TENANT },
            [C(old_gone), C(block_once), C(app_untouched), C(tenant_first)],
            Pass},
        {"insert_into_block_without_data_dir", BoundFirst ++ NoDataDir, DirOnly, [C(inserted), C(before_consumers)], Pass},
        {"single_line_block", BoundFirst ++ OneLine, DirOnly, [C(inline)], Pass},
        {"nested_wrapper", "[[\n" ++ binary_to_list(Bound) ++ ",\n" ++ Block("/old/path") ++ "\n]].\n",
            DirOnly, [C(old_gone), C(wrapped)], Pass},
        {"trailing_comma_list", BoundFirst ++ "].\n", DirOnly, [C(block_once)], Pass},
        %% persist_tsid_identity 会在 ]. 之后追加身份注释行。
        {"identity_comment_after_list", BoundFirst ++ "].\n\n%% IMBOY_TSID_DEPLOY_IDENTITY 1 2 3\n",
            DirOnly, [C(block_once), C(identity)], Pass},
        %% 空列表没有 {imboy, ...} 块：只验证写入形状，判定必然是 keys_error。
        {"empty_list", "[].\n", DirOnly, [C(block_once)], {{keys_error, missing_imboy_application_config}, skip}},
        %% 只给租户：Journal 块齐全、只缺租户绑定的配置（2026-12-15 生产现状）。
        {"insert_missing_tenant", AppFirst ++ Block(?APPLY_DIR) ++ "\n].\n", TenantOnly,
            [C(tenant_once), C(tenant_first), C(app_untouched), C(callback_once)], Pass},
        %% 已绑同一个租户：原样返回。
        {"tenant_already_bound", BoundFirst ++ Block(?APPLY_DIR) ++ "\n].\n", {undefined, "acme"},
            [C(tenant_bound_once), C(app_untouched)], Pass}
    ].

%% 形状可疑时不得落盘：写入阶段抛错，或写入后判定不过（maybe_write 只在 PASS 时写）。
apply_refusals() ->
    {_App, AppFirst, Block, Consumers, Bound} = apply_fixtures(),
    Bare = AppFirst ++ "    {imboy_journal, [{mode, single}, {data_dir, \"/old/path\"}]\n    ]}\n].\n",
    Both = { ?APPLY_DIR, ?APPLY_TENANT },
    Refusals =
        [{Name, Text, Both} || {Name, Text} <- [
            {"block_duplicated",
                AppFirst ++ Block("/old/path") ++ ",\n" ++ Block("/other/path") ++ "\n].\n"},
            {"data_dir_duplicated_in_block",
                AppFirst ++
                    "    {imboy_journal, [{data_dir, \"/one\"}, {data_dir, \"/two\"}, " ++ Consumers ++ "]\n].\n"},
            {"data_dir_not_a_string",
                AppFirst ++ "    {imboy_journal, [{data_dir, undefined}, " ++ Consumers ++ "]\n].\n"},
            {"block_not_a_list", AppFirst ++ "    {imboy_journal, #{data_dir => \"/old/path\"}}\n].\n"},
            %% 回调配了别的值是显式决定：不覆盖，判定报错，不落盘。
            {"projector_callback_invalid_type",
             "[\n" ++ "{imboy, [\n        {projector_callback, \"not-a-module\"},\n        {note, 1}\n    ]},\n" ++
                 Block("/old/path") ++ "\n].\n"},
            %% apply 只负责 data_dir：块缺 required_consumers 时判定不过，不落盘。
            {"required_consumers_missing", Bare}
        ]] ++
            %% 已绑另一个租户而 --journal-lease-tenant 要写别的名字：不覆盖、不二选一，不落盘。
            [{"tenant_mismatch",
                "[\n" ++ binary_to_list(Bound) ++ ",\n" ++ Block("/old/path") ++ "\n].\n",
                { ?APPLY_DIR, ?APPLY_TENANT }}],
    [Refusal || {Name, Text, Opts} <- Refusals, Refusal <- refusal(Name, Text, Opts)].

%% 目录/租户不安全、--write 目标不存在：都必须被拒绝。
apply_rejections(Pass) ->
    BadDirs = [
        Dir0
     || Dir0 <- ["data/relative", "/var/lib/../etc", "/var/lib/im boy"],
        not is_error(with_overrides(<<"[].">>, [], Dir0, undefined))
    ],
    %% 租户名会原样拼进配置文本：只接受部署标识字符，1..64 位。
    BadTenants = [
        T0
     || T0 <- ["", "with space", "a/b", "x\"}", lists:duplicate(65, $a), "租户"],
        not is_error(with_overrides(<<"[].">>, [], undefined, T0))
    ],
    WriteRefused =
        try maybe_write(Pass, <<"[].">>, "/nonexistent/imboy-boot-config-selftest/target") of
            ok -> [{write_target_missing, accepted}]
        catch
            throw:{write_failed, write_target_missing} -> []
        end,
    [{invalid_dir_accepted, Dir0} || Dir0 <- BadDirs] ++
        [{invalid_tenant_accepted, T0} || T0 <- BadTenants] ++
        WriteRefused.

%% ---------------------------------------------------------------------------
%% --self-test：落盘存储身份。夹具是真实目录里的 ra/<uid>/config（~p. 文本）与
%% identity/<cluster>.term（term_to_binary），与库的落盘形态一致；每例跑完核对目录里
%% 的文件字节未变（守卫对落盘存储只读）。
%% ---------------------------------------------------------------------------

-define(STORE_SELFTEST_PREFIX, "imboy-boot-config-store-").

store_self_test() ->
    Root = filename:join([os:getenv("TMPDIR", "/tmp"), ?STORE_SELFTEST_PREFIX ++ os:getpid()]),
    %% 机器版本守卫的 release 侧夹具：真实编译出的 imboy_journal_wal_machine.beam
    %% 放在 <root>/lib/imboy_journal-*/ebin 下（与 release 布局一致，走同一加载路径）。
    Rels = #{
        58 => make_release_fixture(Root, "release-58", 58),
        60 => make_release_fixture(Root, "release-60", 60),
        61 => make_release_fixture(Root, "release-61", 61),
        invalid => make_release_fixture(Root, "release-invalid", {literal, <<"not_an_integer">>}),
        missing => filename:join(Root, "release-missing"),
        nobeam => make_release_nobeam(Root, "release-nobeam")
    },
    Rel60 = maps:get(60, Rels),
    NodeMismatch =
        {boot_fail,
            {journal_member_node_mismatch, persisted, 'prod_a833bb49f@127.0.0.1', candidate,
                'prod_1289b2f6d@127.0.0.1'}},
    %% 落盘身份的判定同样是调用方逐行解析的输出：固定一行、可打印 ASCII、文本确定。
    Rendered =
        [
            {render, {Want, iolist_to_binary(render(Got))}}
         || {Got, Want} <-
                [
                    {{store_new, "/var/lib/imboy/journal"}, <<"JOURNAL_STORE=NEW data_dir=/var/lib/imboy/journal">>},
                    {{store_bound, "prod_a@127.0.0.1"}, <<"JOURNAL_STORE=BOUND node=prod_a@127.0.0.1">>},
                    {{store_rekey_pending, 'prod_a833bb49f@127.0.0.1', "prod_1289b2f6d@127.0.0.1", "/d"},
                        <<"JOURNAL_STORE=REKEY_REQUIRED persisted=prod_a833bb49f@127.0.0.1 "
                          "candidate=prod_1289b2f6d@127.0.0.1">>},
                    {{store_fail_dir, "/var/lib/imboy/journal"},
                        <<"journal_data_dir=/var/lib/imboy/journal">>},
                    {NodeMismatch,
                        <<"BOOT_CONFIG=FAIL journal_member_node_mismatch persisted prod_a833bb49f@127.0.0.1 "
                          "candidate prod_1289b2f6d@127.0.0.1">>},
                    {{boot_fail, {journal_rekey_txn_incomplete, lock_present}},
                        <<"BOOT_CONFIG=FAIL journal_rekey_txn_incomplete lock_present">>},
                    {{boot_fail, {journal_rekey_length_mismatch_with_rasn_files,
                        persisted, 'prod_a833bb49f@127.0.0.1', candidate, "shorty@h"}},
                        <<"BOOT_CONFIG=FAIL journal_rekey_length_mismatch_with_rasn_files "
                          "persisted prod_a833bb49f@127.0.0.1 candidate shorty@h">>},
                    {{boot_fail, {journal_machine_version_ahead_of_release,
                        persisted, 60, release, 58}},
                        <<"BOOT_CONFIG=FAIL journal_machine_version_ahead_of_release "
                          "persisted 60 release 58">>}
                ],
            iolist_to_binary(render(Got)) =/= Want
        ] ++
            [{render, Lines} || Lines <- lists:append([check_render(store, V) || V <- [{store_new, "/d"}, NodeMismatch]])],
    Failed =
        [
            {Name, {got, Got, expected, Expect}}
         || {Name, Got, Expect} <- store_results(Root, Rel60) ++ store_pending_results(Root, Rel60)
                ++ mv_results(Root, Rels),
            Got =/= Expect
        ] ++
        Rendered,
    rm_rf(Root),
    Failed.

%% --rekey-pending 模式的落盘判定用例：候选≠落盘成员但身份自洽 → REKEY_REQUIRED；
%% 变长（含变长 + RASN、130..255 字符节点名）放行，交由离线重签工具处理；
%% 超过 255 字符 / 非法字符 / 混合身份 / 保留策略不符 / 未完成事务 一律照拒（不得放宽）。
store_pending_cases() ->
    {A, B, Member, Sidecar, Default, Single} = store_kit(),
    EqualLenCandidate = "prod_1289b2f6d@127.0.0.1",
    UnequalCandidate = "shorty@h",
    Node130 = lists:duplicate(120, $m) ++ "@127.0.0.1",
    Node255 = lists:duplicate(245, $n) ++ "@127.0.0.1",
    Node256 = lists:duplicate(246, $x) ++ "@127.0.0.1",
    [
        {"store_pending_bound_same_node", {members, [Member(A, [A], Default)], Sidecar(A, [A])},
            A, Single, {ok, {bound, A}}},
        {"store_pending_rekey_required", {members, [Member(A, [A], Default)], Sidecar(A, [A])},
            B, Single, {ok, {rekey_required, A, B}}},
        {"store_pending_rekey_required_no_sidecar", {members, [Member(A, [A], Default)], undefined},
            B, Single, {ok, {rekey_required, A, B}}},
        {"store_pending_varlen_with_rasn_ok",
            {both, {members, [Member(A, [A], Default)], Sidecar(A, [A])}, rasn_dat},
            UnequalCandidate, Single, {ok, {rekey_required, A, UnequalCandidate}}},
        {"store_pending_node_name_130_with_rasn_ok",
            {both, {members, [Member(A, [A], Default)], Sidecar(A, [A])}, rasn_dat},
            Node130, Single, {ok, {rekey_required, A, Node130}}},
        {"store_pending_node_name_255_with_rasn_ok",
            {both, {members, [Member(A, [A], Default)], Sidecar(A, [A])}, rasn_dat},
            Node255, Single, {ok, {rekey_required, A, Node255}}},
        {"store_pending_node_name_256_refused",
            {members, [Member(A, [A], Default)], Sidecar(A, [A])},
            Node256, Single, {error, journal_node_name_invalid}},
        {"store_pending_mixed_identity_refused",
            {members, [Member(A, [A], Default)], Sidecar(B, [B])},
            EqualLenCandidate, Single,
            {error, {journal_member_node_mismatch, persisted, list_to_atom(B), candidate, list_to_atom(A)}}},
        {"store_pending_retention_mismatch_refused",
            {members, [Member(A, [A], Default ++ [{max_pending_payload_bytes, 536870912}])], Sidecar(A, [A])},
            B, Single, {error, {journal_member_retention_mismatch, [max_pending_payload_bytes]}}},
        {"store_pending_txn_incomplete_refused",
            {both, {members, [Member(A, [A], Default)], Sidecar(A, [A])}, {txn, incomplete}},
            B, Single, {error, {journal_rekey_txn_incomplete, manifest_state_not_complete}}},
        {"store_pending_txn_corrupt_refused",
            {both, {members, [Member(A, [A], Default)], Sidecar(A, [A])}, {txn, corrupt}},
            B, Single, {error, {journal_rekey_txn_incomplete, manifest_unparsable}}},
        {"store_pending_txn_backup_refused",
            {both, {members, [Member(A, [A], Default)], Sidecar(A, [A])}, {txn, backup}},
            B, Single, {error, {journal_rekey_txn_incomplete, backup_present}}},
        %% 形态 19（主控三方差分）：rekey-txn 是普通文件（enotdir）——list_dir
        %% 非 enoent 错误一律按未完成拒绝，绝不 fail-open 判「无事务」。
        {"store_pending_txn_notdir_refused",
            {both, {members, [Member(A, [A], Default)], Sidecar(A, [A])}, {txn, notdir}},
            B, Single, {error, {journal_rekey_txn_incomplete, {txn_dir_unreadable, enotdir}}}},
        {"store_pending_txn_complete_ok",
            {both, {members, [Member(A, [A], Default)], Sidecar(A, [A])}, {txn, complete}},
            B, Single, {ok, {rekey_required, A, B}}}
    ].

store_pending_results(Root, RelLib) ->
    Cases =
        [
            begin
                Dir = filename:join(Root, Name),
                ok = store_fixture(Dir, Fixture),
                Before = snapshot(Dir),
                Got = {store_rules(Dir, EnvOf(Dir), Node, pending, RelLib, undefined),
                       snapshot(Dir) =:= Before},
                Expect =
                    case Expect0 of
                        {ok, {bound, Node}} -> {ok, {store_bound, Node}};
                        {ok, {rekey_required, P, C}} -> {ok, {store_rekey_pending, list_to_atom(P), C, Dir}};
                        {error, _} = Error -> Error
                    end,
                {Name, Got, {Expect, true}}
            end
         || {Name, Fixture, Node, EnvOf, Expect0} <- store_pending_cases()
        ],
    %% 严格模式对同一 REKEY 场景保持原判（不带标志行为完全不变）。
    {A, B, Member, Sidecar, Default, Single} = store_kit(),
    Dir = filename:join(Root, "store_strict_unchanged"),
    ok = store_fixture(Dir, {members, [Member(A, [A], Default)], Sidecar(A, [A])}),
    StrictExpect =
        {error, {journal_member_node_mismatch, persisted, list_to_atom(A), candidate, list_to_atom(B)}},
    %% 形态 18（chmod 000 目录，eacces）独立序列：先快照→降权→判定→恢复→再快照比对
    %% （root 下 chmod 不构成访问控制，该用例仅在非 root 环境有效；root 以形态 19 为准）。
    Unr = filename:join(Root, "store_pending_txn_dir_unreadable_refused"),
    ok = store_fixture(Unr, {members, [Member(A, [A], Default)], Sidecar(A, [A])}),
    ok = store_fixture(Unr, {txn, dir_unreadable_soft}),
    UnrBefore = snapshot(Unr),
    ok = file:change_mode(filename:join(Unr, "rekey-txn"), 0),
    UnrGot = {store_rules(Unr, Single(Unr), B, pending, RelLib, undefined), begin
                  ok = file:change_mode(filename:join(Unr, "rekey-txn"), 8#755),
                  snapshot(Unr) =:= UnrBefore
              end},
    %% 细节带 OS 原因（非 root macOS = eacces；判定出口只取外层 journal_rekey_txn_incomplete）。
    UnrExpect = {{error, {journal_rekey_txn_incomplete, {txn_dir_unreadable, eacces}}}, true},
    Cases ++ [{"store_strict_mode_unchanged",
        {store_rules(Dir, Single(Dir), B, none, RelLib, undefined), true}, {StrictExpect, true}},
        {"store_pending_txn_dir_unreadable_refused", UnrGot, UnrExpect}].

%% {落盘成员 A 的节点名, 换名后的候选 B, 成员配置, 身份旁证, 库缺省的保留策略}。
store_kit() ->
    A = "prod_a833bb49f@127.0.0.1",
    B = "prod_1289b2f6d@127.0.0.1",
    Consumers = [<<"postgres-projector-v1">>],
    Default = [
        {required_consumers, Consumers},
        {max_pending_payload_bytes, 1073741824},
        {snapshot_interval, 1000}
    ],
    Voter = fun(N) -> {imboy_journal, list_to_atom(N)} end,
    Member =
        fun(Id, Voters, Retention) ->
            #{
                id => Voter(Id),
                cluster_name => imboy_journal,
                uid => <<"UID1">>,
                initial_members => [Voter(V) || V <- Voters],
                machine =>
                    {module, imboy_journal_wal_machine,
                        maps:merge(
                            #{name => imboy_journal, max_events => 100000},
                            maps:from_list(Retention)
                        )}
            }
        end,
    Sidecar =
        fun(Id, Members) ->
            #{
                schema_version => 1,
                system => imboy_journal,
                cluster => imboy_journal,
                server_id => Voter(Id),
                uid => <<"UID1">>,
                members => [list_to_atom(M) || M <- Members]
            }
        end,
    %% 候选配置不写保留策略三项：两边都按库缺省补齐后比较。
    Single = fun(Dir) -> [{mode, single}, {data_dir, Dir}, {required_consumers, Consumers}] end,
    {A, B, Member, Sidecar, Default, Single}.

%% {名称, 夹具, 候选节点, 候选配置, 期望}。期望 new 表示由候选以自己的节点名建库。
store_cases() ->
    {A, B, Member, Sidecar, Default, Single} = store_kit(),
    Long255 = lists:duplicate(245, $a) ++ "@127.0.0.1",
    Cluster = ["imboy1@10.0.0.1", "imboy2@10.0.0.2", "imboy3@10.0.0.3"],
    ClusterEnv =
        fun(Dir) ->
            [
                {mode, cluster},
                {cluster_members, [list_to_atom(N) || N <- Cluster]},
                {cluster_seed_node, list_to_atom(hd(Cluster))},
                {data_dir, Dir},
                {required_consumers, [<<"postgres-projector-v1">>]}
            ]
        end,
    %% maps:from_list 同键后者生效：Default ++ [{K, V}] 即「只改 K」。
    NodeMismatch =
        {error, {journal_member_node_mismatch, persisted, list_to_atom(A), candidate, list_to_atom(B)}},
    [
        {"store_new_absent_dir", absent, B, Single, {ok, new}},
        {"store_new_scaffold_only", scaffold, B, Single, {ok, new}},
        {"store_bound_same_node", {members, [Member(A, [A], Default)], Sidecar(A, [A])}, A, Single, {ok, {bound, A}}},
        {"store_node_mismatch", {members, [Member(A, [A], Default)], Sidecar(A, [A])}, B, Single, NodeMismatch},
        {"store_bound_without_sidecar", {members, [Member(A, [A], Default)], undefined}, A, Single, {ok, {bound, A}}},
        {"store_retention_mismatch",
            {members, [Member(A, [A], Default ++ [{max_pending_payload_bytes, 536870912}])], Sidecar(A, [A])},
            A, Single,
            {error, {journal_member_retention_mismatch, [max_pending_payload_bytes]}}},
        {"store_retention_explicit_match",
            {members, [Member(A, [A], Default ++ [{snapshot_interval, 500}])], Sidecar(A, [A])},
            A, fun(Dir) -> [{snapshot_interval, 500} | Single(Dir)] end,
            {ok, {bound, A}}},
        {"store_consumers_order_irrelevant",
            {members,
                [
                    Member(A, [A], Default ++
                        [{required_consumers, [<<"zz">>, <<"postgres-projector-v1">>]}])
                ],
                Sidecar(A, [A])},
            A,
            fun(Dir) -> [{required_consumers, [<<"zz">>, <<"postgres-projector-v1">>]} | Single(Dir)] end,
            {ok, {bound, A}}},
        {"store_two_members", {members, [Member(A, [A], Default), Member(A, [A], Default)], Sidecar(A, [A])},
            A, Single, {error, journal_member_ambiguous}},
        {"store_config_unreadable", {raw, <<"#{this is not a term">>, Sidecar(A, [A])}, A, Single,
            {error, {journal_member_config_unreadable, unparsable}}},
        {"store_sidecar_without_member", {sidecar_only, Sidecar(A, [A])}, A, Single,
            {error, journal_store_identity_missing}},
        {"store_sidecar_node_mismatch", {members, [Member(A, [A], Default)], Sidecar(B, [B])}, A, Single,
            {error, {journal_member_node_mismatch, persisted, list_to_atom(B), candidate, list_to_atom(A)}}},
        {"store_cluster_voters_match", {members, [Member(hd(Cluster), Cluster, Default)], Sidecar(hd(Cluster), Cluster)},
            hd(Cluster), ClusterEnv, {ok, {bound, hd(Cluster)}}},
        {"store_cluster_voters_mismatch",
            {members, [Member(hd(Cluster), lists:sublist(Cluster, 2), Default)], Sidecar(hd(Cluster), Cluster)},
            hd(Cluster), ClusterEnv, {error, journal_member_voters_mismatch}},
        {"store_config_shape_unknown", {raw, <<"#{foo => bar}.">>, undefined}, A, Single,
            {error, journal_member_config_invalid}},
        {"store_config_id_only_node_mismatch",
            {raw, <<"#{id => {imboy_journal, 'prod_a833bb49f@127.0.0.1'}}.">>, undefined}, B, Single, NodeMismatch},
        {"store_node_name_invalid", {members, [Member(A, [A], Default)], Sidecar(A, [A])}, "bad node", Single,
            {error, journal_node_name_invalid}},
        {"store_node_name_255_bound_ok",
            {members, [Member(Long255, [Long255], Default)], Sidecar(Long255, [Long255])},
            Long255, Single, {ok, {bound, Long255}}}
    ].

store_results(Root, RelLib) ->
    {A, B, Member, Sidecar, Default, _Single} = store_kit(),
    Cases =
        [
            begin
                Dir = filename:join(Root, Name),
                ok = store_fixture(Dir, Fixture),
                Before = snapshot(Dir),
                Got = {store_rules(Dir, EnvOf(Dir), Node, none, RelLib, undefined),
                       snapshot(Dir) =:= Before},
                Expect =
                    case Expect0 of
                        {ok, new} -> {ok, {store_new, Dir}};
                        {ok, {bound, Node}} -> {ok, {store_bound, Node}};
                        {error, _} = Error -> Error
                    end,
                {Name, Got, {Expect, true}}
            end
         || {Name, Fixture, Node, EnvOf, Expect0} <- store_cases()
        ],
    %% store_check 的接线：配置规则没过就不看落盘；没给 --node-name 不判；给了则按判定改写启动结论。
    Bound = filename:join(Root, "store_check_bound"),
    ok = store_fixture(Bound, {members, [Member(A, [A], Default)], Sidecar(A, [A])}),
    Terms = [
        [
            {imboy, []},
            {imboy_journal, [
                {mode, single},
                {data_dir, Bound},
                {required_consumers, [<<"postgres-projector-v1">>]}
            ]}
        ]
    ],
    Passed = {keys_ok, {boot_pass, single, Bound}},
    Mismatch =
        {{keys_ok, {boot_fail, {journal_member_node_mismatch, persisted, list_to_atom(A), candidate, list_to_atom(B)}}}, skip},
    ConfigFailed = {{keys_error, missing_imboy_application_config}, skip},
    Cases ++
        [
            {"store_check_skipped_without_node",
                store_check(Passed, Terms, undefined, none, RelLib, undefined), {Passed, skip}},
            {"store_check_flips_pass_on_node_mismatch",
                store_check(Passed, Terms, B, none, RelLib, undefined), Mismatch},
            {"store_check_reports_bound_store",
                store_check(Passed, Terms, A, none, RelLib, undefined), {Passed, {store_bound, A}}},
            {"store_check_skipped_when_config_failed",
                store_check(ConfigFailed, Terms, B, none, RelLib, undefined), {ConfigFailed, skip}}
        ] ++
        %% --rekey-pending 接线：候选≠落盘成员但落盘身份自洽 → PASS + REKEY_REQUIRED 判定；
        %% 未完成事务一律翻成 boot_fail 并回传数据目录（发布链 resume 定位用）。
        begin
            %% store_check 的落盘目录取自 boot_pass 判定、JEnv 取自 Terms：两者必须同一目录。
            JournalTerms =
                fun(Dir) ->
                    [[{imboy, []},
                        {imboy_journal, [
                            {mode, single},
                            {data_dir, Dir},
                            {required_consumers, [<<"postgres-projector-v1">>]}
                        ]}]]
                end,
            PendingBound = filename:join(Root, "store_check_pending"),
            ok = store_fixture(PendingBound, {members, [Member(A, [A], Default)], Sidecar(A, [A])}),
            PassPending = {keys_ok, {boot_pass, single, PendingBound}},
            RekeyRequired =
                {{keys_ok, {boot_pass, single, PendingBound}},
                    {store_rekey_pending, list_to_atom(A), B, PendingBound}},
            TxnDir = filename:join(Root, "store_check_txn"),
            ok = store_fixture(TxnDir, {both, {members, [Member(A, [A], Default)], Sidecar(A, [A])}, {txn, lock}}),
            PassTxn = {keys_ok, {boot_pass, single, TxnDir}},
            TxnFail = {{keys_ok, {boot_fail, {journal_rekey_txn_incomplete, lock_present}}},
                {store_fail_dir, TxnDir}},
            [
                {"store_check_rekey_required_pass",
                    store_check(PassPending, JournalTerms(PendingBound), B, pending, RelLib, undefined),
                    RekeyRequired},
                {"store_check_txn_incomplete_fails_strict",
                    store_check(PassTxn, JournalTerms(TxnDir), A, none, RelLib, undefined), TxnFail},
                {"store_check_txn_incomplete_fails_pending",
                    store_check(PassTxn, JournalTerms(TxnDir), B, pending, RelLib, undefined), TxnFail}
            ]
        end.

%% 夹具落盘形态：成员目录 ra/UID<n>/config 写 ~p. 文本，旁证 identity/<cluster>.term 写
%% term_to_binary；scaffold 是从未成为成员的节点也会有的脚手架。
store_fixture(_Dir, absent) ->
    ok;
store_fixture(Dir, scaffold) ->
    %% wal/ 与 names.dets 是脚手架，不算成员目录。
    ok = filelib:ensure_dir(filename:join([Dir, "ra", "wal", "x"])),
    ok = file:write_file(filename:join([Dir, "ra", "names.dets"]), <<>>);
store_fixture(Dir, {members, Configs, SidecarTerm}) ->
    ok = write_member_fixture(Dir, Configs, SidecarTerm),
    %% 既有落盘成员总带持久化格式标记与机器版本信号（v58 基线升级条目）；
    %% 具体机器版本用例用 {both, Base, {mv_*, ...}} 追加/覆盖更高版本。
    ok = write_storage_marker(Dir, <<"wal-v1">>),
    store_fixture(Dir, {mv_wal_noop, 58});
store_fixture(Dir, {members_no_mv, Configs, SidecarTerm}) ->
    %% 有成员目录但无任何机器版本信号（用于验证 none + 成员 => 拒绝）。
    ok = write_member_fixture(Dir, Configs, SidecarTerm),
    write_storage_marker(Dir, <<"wal-v1">>);
store_fixture(Dir, {raw, Text, SidecarTerm}) ->
    ok = filelib:ensure_dir(filename:join([Dir, "ra", "UID1", "config"])),
    ok = file:write_file(filename:join([Dir, "ra", "UID1", "config"]), Text),
    ok = write_storage_marker(Dir, <<"wal-v1">>),
    store_sidecar(Dir, SidecarTerm);
store_fixture(Dir, {sidecar_only, SidecarTerm}) ->
    store_sidecar(Dir, SidecarTerm);
store_fixture(Dir, storage_format_missing) ->
    file:delete(filename:join(Dir, ".imboy_journal_storage_format"));
store_fixture(Dir, {storage_format, Value}) ->
    write_storage_marker(Dir, Value);
store_fixture(Dir, corrupt_rasn) ->
    %% RASN 头合法（metaLen=8）但 meta 不是合法 ETF：持久化格式无法确定 => unknown。
    P = filename:join([Dir, "ra", "UID1", "snapshots", "broken.rasn"]),
    ok = filelib:ensure_dir(P),
    ok = file:write_file(P, [<<"RASN", 1:8, 0:32, 8:32/integer>>, binary:copy(<<255>>, 8)]);
%% 组合夹具：成员目录 + 重签工具事务残留（rekey-txn/）或 RASN dat 文件。
store_fixture(Dir, {both, Base, Extra}) ->
    ok = store_fixture(Dir, Base),
    ok = store_fixture(Dir, Extra);
store_fixture(Dir, {txn, complete}) ->
    write_txn_manifest(Dir, <<"complete">>);
store_fixture(Dir, {txn, incomplete}) ->
    write_txn_manifest(Dir, <<"running">>);
store_fixture(Dir, {txn, corrupt}) ->
    P = filename:join([Dir, "rekey-txn", "broke.json"]),
    ok = filelib:ensure_dir(P),
    ok = file:write_file(P, <<"{not json">>);
%% 形态 18 准备：只建 started 清单，chmod 0 由用例独立序列施加（夹具内 chmod
%% 会卡住通用 snapshot；root 下 chmod 不构成访问控制，root 环境以形态 19 为准）。
store_fixture(Dir, {txn, dir_unreadable_soft}) ->
    P = filename:join([Dir, "rekey-txn"]),
    ok = filelib:ensure_dir(P),
    write_txn_manifest(Dir, <<"started">>);
%% 形态 19：rekey-txn 是普通文件（enotdir）。
store_fixture(Dir, {txn, notdir}) ->
    ok = file:write_file(filename:join(Dir, "rekey-txn"), <<"not a dir">>);
store_fixture(Dir, {txn, lock}) ->
    P = filename:join([Dir, "rekey-txn", "lock"]),
    ok = filelib:ensure_dir(P),
    ok = file:write_file(P, <<"pg30v5-selftest">>);
store_fixture(Dir, {txn, backup}) ->
    P = filename:join([Dir, "rekey-txn", "identity.term.backup"]),
    ok = filelib:ensure_dir(P),
    ok = file:write_file(P, <<"stale-backup">>);
store_fixture(Dir, rasn_dat) ->
    P = filename:join([Dir, "ra", "UID1", "wal", "1.dat"]),
    ok = filelib:ensure_dir(P),
    ok = file:write_file(P, <<"RASN", 1:8, 0:32, 0:32>>);
%% B-31 机器版本守卫夹具：快照 meta（RASN，machine_version=N）与 ra/wal 里带
%% {machine_version, Old, New} 升级条目的假 .wal（真实 ETF 字节，走同一扫描路径）。
store_fixture(Dir, {mv_snapshot, N}) ->
    Meta = term_to_binary(#{index => 1, term => 1, cluster => #{}, machine_version => N}),
    P = filename:join([Dir, "ra", "UID1", "snapshots", "1.rasn"]),
    ok = filelib:ensure_dir(P),
    ok = file:write_file(P, [<<"RASN", 1:8, 0:32, (byte_size(Meta)):32/integer>>, Meta]);
store_fixture(Dir, {mv_wal, Old, New}) ->
    Term = term_to_binary({batch_write, {machine_version, Old, New}}),
    P = filename:join([Dir, "ra", "wal", "0000000000000001.wal"]),
    ok = filelib:ensure_dir(P),
    ok = file:write_file(P, [<<"RAWA", 1:8, 0:32/integer>>, Term]);
%% ra 3.3 的升级条目形态：{noop, #{ts => T}, MacVer}（真实 term_to_binary 字节）。
store_fixture(Dir, {mv_wal_noop, New}) ->
    Term = term_to_binary({noop, #{ts => 1797426192000}, New}),
    P = filename:join([Dir, "ra", "wal", "0000000000000001.wal"]),
    ok = filelib:ensure_dir(P),
    ok = file:write_file(P, [<<"RAWA", 1:8, 0:32/integer>>, Term]);
%% 段文件（RASG）里的升级条目：ra 滚动/截断后升级 noop 条目会落在这里（实测
%% journal-b31 的 {noop, _, 60} 即在 0000000000000001.segment 内）。
store_fixture(Dir, {mv_segment_noop, New}) ->
    Term = term_to_binary({noop, #{ts => 1797426192000}, New}),
    P = filename:join([Dir, "ra", "UID1", "0000000000000001.segment"]),
    ok = filelib:ensure_dir(P),
    ok = file:write_file(P, [<<"RASG", 0:16>>, Term]).

%% B-31 用例：落盘有效机器版本 vs 候选 release 机器版本（fail-closed）：
%% release 不可判定/覆盖不一致/落盘 unknown/none/D>R 一律拒绝；D=<R 放行（D<R 升级路径）；
%% 全新目录（store_new）不受机器版本守卫影响。
mv_cases(Base, NoMvBase, Rels) ->
    {A, _B, _Member, _Sidecar, _Default, _Single} = store_kit(),
    Rel = fun(K) -> maps:get(K, Rels) end,
    Ahead = {error, {journal_machine_version_ahead_of_release, persisted, 60, release, 58}},
    [
        {"mv_snapshot_ahead_refused", {both, Base, {mv_snapshot, 60}}, A, undefined, Rel(58), Ahead},
        {"mv_snapshot_same_release_ok", {both, Base, {mv_snapshot, 60}}, A, undefined, Rel(60), {ok, bound}},
        {"mv_snapshot_higher_release_ok", {both, Base, {mv_snapshot, 60}}, A, undefined, Rel(61), {ok, bound}},
        {"mv_upgrade_lower_on_disk_ok", {both, Base, {mv_snapshot, 58}}, A, undefined, Rel(60), {ok, bound}},
        {"mv_wal_upgrade_entry_refused", {both, Base, {mv_wal, 58, 60}}, A, undefined, Rel(58), Ahead},
        {"mv_wal_old_entry_ok", {both, Base, {mv_wal, 23, 24}}, A, undefined, Rel(58), {ok, bound}},
        {"mv_wal_noop_upgrade_entry_refused", {both, Base, {mv_wal_noop, 60}}, A, undefined, Rel(58), Ahead},
        {"mv_wal_noop_same_release_ok", {both, Base, {mv_wal_noop, 58}}, A, undefined, Rel(58), {ok, bound}},
        {"mv_segment_noop_upgrade_refused", {both, Base, {mv_segment_noop, 60}}, A, undefined, Rel(58), Ahead},
        {"mv_max_wins_over_snapshot", {both, {both, Base, {mv_snapshot, 58}}, {mv_wal, 58, 60}},
            A, undefined, Rel(58), Ahead},
        {"mv_no_signal_refused", NoMvBase, A, undefined, Rel(60),
            {error, {journal_machine_version_on_disk_none, member_present}}},
        {"mv_release_lib_undefined_refused", {both, Base, {mv_snapshot, 60}}, A, undefined, undefined,
            {error, {journal_machine_version_release_unknown, no_release_lib}}},
        {"mv_release_lib_empty_refused", {both, Base, {mv_snapshot, 60}}, A, undefined, Rel(missing),
            {error, {journal_machine_version_release_unknown, release_lib_empty}}},
        {"mv_release_beam_missing_refused", {both, Base, {mv_snapshot, 60}}, A, undefined, Rel(nobeam),
            {error, {journal_machine_version_release_unknown, beam_missing}}},
        {"mv_release_non_integer_refused", {both, Base, {mv_snapshot, 60}}, A, undefined, Rel(invalid),
            {error, {journal_machine_version_release_invalid, non_integer}}},
        {"mv_override_matches_actual_ok", {both, Base, {mv_snapshot, 60}}, A, 60, Rel(60), {ok, bound}},
        {"mv_override_mismatch_refused", {both, Base, {mv_snapshot, 60}}, A, 60, Rel(58),
            {error, {journal_machine_version_override_mismatch, declared, 60, actual, 58}}},
        {"mv_override_unverified_refused", {both, Base, {mv_snapshot, 60}}, A, 60, Rel(missing),
            {error, {journal_machine_version_override_unverified, declared, 60}}},
        {"mv_on_disk_unknown_refused", {both, Base, corrupt_rasn}, A, undefined, Rel(60),
            {error, {journal_machine_version_on_disk_unknown, rasn_meta_corrupt}}},
        {"mv_format_missing_refused", {both, Base, storage_format_missing}, A, undefined, Rel(60),
            {error, journal_storage_format_missing}},
        {"mv_format_invalid_refused", {both, Base, {storage_format, <<"wal-v2">>}}, A, undefined, Rel(60),
            {error, journal_storage_format_invalid}},
        {"mv_fresh_release_lib_missing_refused", absent, A, undefined, Rel(missing),
            {error, {journal_machine_version_release_unknown, release_lib_empty}}},
        {"mv_fresh_override_mismatch_refused", absent, A, 61, Rel(60),
            {error, {journal_machine_version_override_mismatch, declared, 61, actual, 60}}},
        {"mv_fresh_override_unverified_refused", absent, A, 60, undefined,
            {error, {journal_machine_version_override_unverified, declared, 60}}}
    ].

mv_results(Root, Rels) ->
    {A, _B, Member, Sidecar, Default, Single} = store_kit(),
    Base = {members, [Member(A, [A], Default)], Sidecar(A, [A])},
    NoMvBase = {members_no_mv, [Member(A, [A], Default)], Sidecar(A, [A])},
    [
        begin
            Dir = filename:join(Root, Name),
            ok = store_fixture(Dir, Fixture),
            Before = snapshot(Dir),
            Got = {store_rules(Dir, Single(Dir), Node, none, RelLib, Override),
                   snapshot(Dir) =:= Before},
            Expect =
                case Expect0 of
                    {ok, bound} -> {ok, {store_bound, Node}};
                    {error, _} = Error -> Error
                end,
            {Name, Got, {Expect, true}}
        end
     || {Name, Fixture, Node, Override, RelLib, Expect0} <- mv_cases(Base, NoMvBase, Rels)
    ].

write_member_fixture(Dir, Configs, SidecarTerm) ->
    Ra = filename:join(Dir, "ra"),
    lists:foldl(
        fun(Config, N) ->
            Member = filename:join(Ra, "UID" ++ integer_to_list(N)),
            ok = filelib:ensure_dir(filename:join(Member, "config")),
            ok = file:write_file(filename:join(Member, "config"), io_lib:format("~p.", [Config])),
            N + 1
        end,
        1,
        Configs
    ),
    store_sidecar(Dir, SidecarTerm).

write_storage_marker(Dir, Value) ->
    ok = filelib:ensure_dir(filename:join(Dir, "ra")),
    file:write_file(filename:join(Dir, ".imboy_journal_storage_format"), Value).

%% 编译一个最小 imboy_journal_wal_machine 模块（真实 beam），放到 release 形态目录
%% <root>/<name>/lib/imboy_journal-1.0.0/ebin/ 下；版本由 Version 指定（整数或字面量）。
make_release_fixture(Root, Name, Version) ->
    ReleaseRoot = filename:join(Root, Name),
    Ebin = filename:join([ReleaseRoot, "lib", "imboy_journal-1.0.0", "ebin"]),
    ok = filelib:ensure_dir(filename:join(Ebin, "x")),
    SrcDir = filename:join([Root, "src", Name]),
    ok = filelib:ensure_dir(filename:join(SrcDir, "x")),
    Src = filename:join(SrcDir, "imboy_journal_wal_machine.erl"),
    VerExpr =
        case Version of
            {literal, Text} -> Text;
            N when is_integer(N) -> integer_to_binary(N)
        end,
    Body = [
        <<"-module(imboy_journal_wal_machine).\n-export([version/0]).\nversion() -> ">>,
        VerExpr,
        <<".\n">>
    ],
    ok = file:write_file(Src, Body),
    {ok, imboy_journal_wal_machine} = compile:file(Src, [{outdir, Ebin}, return_errors]),
    %% 与 CLI 的 RelLib 口径一致：<release>/lib（其下 imboy_journal-*/ebin）。
    filename:join(ReleaseRoot, "lib").

make_release_nobeam(Root, Name) ->
    ReleaseRoot = filename:join(Root, Name),
    Ebin = filename:join([ReleaseRoot, "lib", "imboy_journal-1.0.0", "ebin"]),
    ok = filelib:ensure_dir(filename:join(Ebin, "x")),
    filename:join(ReleaseRoot, "lib").

write_txn_manifest(Dir, State) ->
    P = filename:join([Dir, "rekey-txn", "txn-a1b2c3.json"]),
    ok = filelib:ensure_dir(P),
    Body = <<"{\"txn\":\"a1b2c3\",\"state\":\"", State/binary, "\"}">>,
    ok = file:write_file(P, Body).

store_sidecar(_Dir, undefined) ->
    ok;
store_sidecar(Dir, SidecarTerm) ->
    Path = filename:join([Dir, "identity", "imboy_journal.term"]),
    ok = filelib:ensure_dir(Path),
    file:write_file(Path, term_to_binary(SidecarTerm, [compressed])).

%% 目录下全部文件的相对路径与字节：守卫跑前跑后必须一致。
snapshot(Dir) ->
    lists:sort(snapshot(Dir, ".")).
snapshot(Dir, Rel) ->
    Path = filename:join(Dir, Rel),
    case file:read_file_info(Path, [{time, posix}]) of
        {ok, #file_info{type = directory}} ->
            lists:append([
                snapshot(Dir, filename:join(Rel, E))
             || E <- lists:sort(element(2, file:list_dir(Path)))
            ]);
        {ok, _} ->
            [{Rel, element(2, file:read_file(Path))}];
        _ ->
            []
    end.

%% 只清理自测自己的临时目录：目录名不带自测前缀时什么都不做。
rm_rf(Path) ->
    case filename:basename(Path) of
        ?STORE_SELFTEST_PREFIX ++ _ -> do_rm_rf(Path);
        _ -> ok
    end.

do_rm_rf(Path) ->
    case file:list_dir(Path) of
        {ok, Entries} ->
            [do_rm_rf(filename:join(Path, E)) || E <- Entries],
            file:del_dir(Path);
        _ ->
            file:delete(Path)
    end.

apply_case(Text, {Dir, Tenant}, Checks, Expect) ->
    {ok, Applied, _} = apply_all(unicode:characters_to_binary(Text), Dir, Tenant),
    {ok, Twice, _} = apply_all(Applied, Dir, Tenant),
    {ok, _, Terms} = consult_binary(Applied),
    Verdict = evaluate(Terms, []),
    FailedChecks = [Desc || {Desc, Fun} <- Checks, not Fun(Applied)],
    case {Twice =:= Applied, Verdict =:= Expect, FailedChecks} of
        {true, true, []} ->
            ok;
        _ ->
            {error, {idempotent, Twice =:= Applied, verdict, Verdict, checks, FailedChecks}}
    end.

%% 可疑形状只有一种可接受的结果：不会被写出去（写入阶段抛错或判定不过）。
refusal(Name, Text, {Dir, Tenant}) ->
    case with_overrides(unicode:characters_to_binary(Text), [], Dir, Tenant) of
        {error, _} ->
            [];
        {ok, _, Terms} ->
            case evaluate(Terms, []) of
                {keys_ok, {boot_pass, _, _}} -> [{suspicious_shape_accepted, Name}];
                _ -> []
            end
    end.

last_nonspace(B) ->
    last_nonspace(B, byte_size(B) - 1).

last_nonspace(_B, -1) ->
    0;
last_nonspace(B, P) ->
    case binary:at(B, P) of
        C when C =:= $\s; C =:= $\t; C =:= $\n; C =:= $\r -> last_nonspace(B, P - 1);
        C -> C
    end.

is_error({error, _}) -> true;
is_error(_) -> false.

count(Needle, Bin) ->
    length(binary:matches(Bin, unicode:characters_to_binary(Needle))).

once(Needle) -> fun(Bin) -> count(Needle, Bin) =:= 1 end.
none(Needle) -> fun(Bin) -> count(Needle, Bin) =:= 0 end.
has(Needle) -> fun(Bin) -> count(Needle, Bin) > 0 end.
before(A, B) ->
    fun(Bin) ->
        case {binary:match(Bin, unicode:characters_to_binary(A)), binary:match(Bin, unicode:characters_to_binary(B))} of
            {{PosA, _}, {PosB, _}} -> PosA < PosB;
            _ -> false
        end
    end.

check_render(Name, Verdict) ->
    Want =
        case Verdict of
            {boot_pass, _, _} -> 2;
            _ -> 1
        end,
    Lines = binary:split(iolist_to_binary([render(Verdict)]), <<"\n">>, [global, trim_all]),
    case length(Lines) =:= Want andalso lists:all(fun line_ok/1, Lines) of
        true -> [];
        false -> [{Name, Lines}]
    end.

line_ok(<<Line/binary>>) ->
    Line =/= <<>> andalso not lists:any(fun(C) -> C < 32 orelse C > 126 end, binary_to_list(Line)).
