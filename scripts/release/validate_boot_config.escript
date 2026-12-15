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
%%
%% 输出契约 / Output contract（每项一行，调用方按前缀解析）：
%%   CONFIG_KEYS_OK | CONFIG_KEYS_FAIL missing=[..] empty_binary=[..] | CONFIG_KEYS_ERROR <reason>
%%   BOOT_CONFIG=PASS mode=<single|cluster>，随后一行 journal_data_dir=<dir>
%%   BOOT_CONFIG=FAIL <reason>（CONFIG_KEYS_* 未通过时不输出）
%%   JOURNAL_STORE=NEW data_dir=<dir> | JOURNAL_STORE=BOUND node=<name@host>
%%     （仅给了 --node-name 且 BOOT_CONFIG=PASS 时输出；落盘身份不符归入 BOOT_CONFIG=FAIL）
%% 退出码：全部通过 0，否则 1。每行只含判定、键名与路径，单行可打印 ASCII。
%%
%% 背景（2026-12-14 alpha.86 停机事故）：#145 清理后 Journal 随 backend 无条件启动，
%% imboy_app:validate_journal_runtime_config/0 对缺省的相对 data_dir fail-fast 拒启；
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
        {ok, Dir, Tenant, Node, OutPath, [Path | RequiredKeys]} when
            Dir =/= undefined; Tenant =/= undefined; Node =/= undefined; OutPath =:= undefined
        ->
            run(Path, [list_to_atom(K) || K <- RequiredKeys], Dir, Tenant, Node, OutPath);
        _ ->
            usage()
    end.

%% 选项可出现在任意位置（值缺失、重复或未知选项一律拒绝，不猜）；其余参数
%% 依次为 <sys.config> 与必需键。
options(Args) ->
    options(Args, undefined, undefined, undefined, undefined, []).

options(["--journal-data-dir", Value | Rest], undefined, Tenant, Node, OutPath, Acc) ->
    options(Rest, Value, Tenant, Node, OutPath, Acc);
options(["--journal-lease-tenant", Value | Rest], Dir, undefined, Node, OutPath, Acc) ->
    options(Rest, Dir, Value, Node, OutPath, Acc);
options(["--node-name", Value | Rest], Dir, Tenant, undefined, OutPath, Acc) ->
    options(Rest, Dir, Tenant, Value, OutPath, Acc);
options(["--write", Value | Rest], Dir, Tenant, Node, undefined, Acc) ->
    options(Rest, Dir, Tenant, Node, Value, Acc);
options(["--" ++ _ | _], _Dir, _Tenant, _Node, _OutPath, _Acc) ->
    error;
options([Arg | Rest], Dir, Tenant, Node, OutPath, Acc) ->
    options(Rest, Dir, Tenant, Node, OutPath, [Arg | Acc]);
options([], Dir, Tenant, Node, OutPath, Acc) ->
    {ok, Dir, Tenant, Node, OutPath, lists:reverse(Acc)}.

usage() ->
    io:format(
        standard_error,
        "usage: validate_boot_config.escript [--journal-data-dir <dir>] [--journal-lease-tenant <name>] "
        "[--node-name <name@host>] [--write <tmp>] <sys.config> [RequiredKey ...] | --self-test~n",
        []
    ),
    halt(2).

run(Path, RequiredKeys, Dir, Tenant, Node, OutPath) ->
    %% 任何意外异常都不得把配置项带进崩溃报告：统一收敛为一行判定。
    %% 结果统一为 {{必需键判定, 启动判定}, 落盘身份判定}，不适用的一律是 skip。
    try
        Verdicts =
            case load(Path) of
                {ok, Bin, Terms} ->
                    case with_overrides(Bin, Terms, Dir, Tenant) of
                        {ok, FinalBin, FinalTerms} ->
                            {Verdict, Store} = store_check(evaluate(FinalTerms, RequiredKeys), FinalTerms, Node),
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

%% 与 imboy_app:validate_journal_runtime_config/0 同判（data_dir 绝对路径、mode、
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
store_check({keys_ok, {boot_pass, _, DataDir}} = Passed, Terms, Node) when Node =/= undefined ->
    {ok, JEnv} = app_env(imboy_journal, lists:flatten(Terms)),
    case store_rules(DataDir, JEnv, Node) of
        {ok, Store} -> {Passed, Store};
        {error, Reason} -> {{keys_ok, {boot_fail, Reason}}, skip}
    end;
store_check(Evaluation, _Terms, _Node) ->
    {Evaluation, skip}.

store_rules(DataDir, JEnv, Node) ->
    try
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
            %% 从未成为成员的目录：候选以自己的节点名建库。
            {[], {error, enoent}} ->
                {ok, {store_new, DataDir}};
            %% 有身份旁证却没有成员目录（库判 existing_store_missing_identity）：不是新库。
            {[], {ok, _}} ->
                {error, journal_store_identity_missing};
            {[Member], Sidecar} ->
                case read_member_config(filename:join(RaDir, Member)) of
                    {ok, #{id := Id, uid := Uid, initial_members := Ids,
                           cluster_name := Cluster, machine := Machine}} ->
                        %% 节点差异最先报：它的处置最明确（换回落盘成员的节点名）。
                        Id =:= ServerId orelse throw({journal_member_node_mismatch, persisted, node_of(Id), candidate, Candidate}),
                        lists:sort(Ids) =:= Voters orelse throw(journal_member_voters_mismatch),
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
                        ok = check_sidecar(Sidecar, System, Cluster, ServerId, Uid, Members),
                        {ok, {store_bound, Node}};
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
render({store_new, DataDir}) ->
    ["JOURNAL_STORE=NEW data_dir=", DataDir];
render({store_bound, Node}) ->
    ["JOURNAL_STORE=BOUND node=", Node].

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
                    {NodeMismatch,
                        <<"BOOT_CONFIG=FAIL journal_member_node_mismatch persisted prod_a833bb49f@127.0.0.1 "
                          "candidate prod_1289b2f6d@127.0.0.1">>}
                ],
            iolist_to_binary(render(Got)) =/= Want
        ] ++
            [{render, Lines} || Lines <- lists:append([check_render(store, V) || V <- [{store_new, "/d"}, NodeMismatch]])],
    Failed =
        [
            {Name, {got, Got, expected, Expect}}
         || {Name, Got, Expect} <- store_results(Root),
            Got =/= Expect
        ] ++
        Rendered,
    rm_rf(Root),
    Failed.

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
            {error, journal_node_name_invalid}}
    ].

store_results(Root) ->
    {A, B, Member, Sidecar, Default, _Single} = store_kit(),
    Cases =
        [
            begin
                Dir = filename:join(Root, Name),
                ok = store_fixture(Dir, Fixture),
                Before = snapshot(Dir),
                Got = {store_rules(Dir, EnvOf(Dir), Node), snapshot(Dir) =:= Before},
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
            {"store_check_skipped_without_node", store_check(Passed, Terms, undefined), {Passed, skip}},
            {"store_check_flips_pass_on_node_mismatch", store_check(Passed, Terms, B), Mismatch},
            {"store_check_reports_bound_store", store_check(Passed, Terms, A), {Passed, {store_bound, A}}},
            {"store_check_skipped_when_config_failed", store_check(ConfigFailed, Terms, B), {ConfigFailed, skip}}
        ].

%% 夹具落盘形态：成员目录 ra/UID<n>/config 写 ~p. 文本，旁证 identity/<cluster>.term 写
%% term_to_binary；scaffold 是从未成为成员的节点也会有的脚手架。
store_fixture(_Dir, absent) ->
    ok;
store_fixture(Dir, scaffold) ->
    %% wal/ 与 names.dets 是脚手架，不算成员目录。
    ok = filelib:ensure_dir(filename:join([Dir, "ra", "wal", "x"])),
    ok = file:write_file(filename:join([Dir, "ra", "names.dets"]), <<>>);
store_fixture(Dir, {members, Configs, SidecarTerm}) ->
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
    store_sidecar(Dir, SidecarTerm);
store_fixture(Dir, {raw, Text, SidecarTerm}) ->
    ok = filelib:ensure_dir(filename:join([Dir, "ra", "UID1", "config"])),
    ok = file:write_file(filename:join([Dir, "ra", "UID1", "config"]), Text),
    store_sidecar(Dir, SidecarTerm);
store_fixture(Dir, {sidecar_only, SidecarTerm}) ->
    store_sidecar(Dir, SidecarTerm).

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
