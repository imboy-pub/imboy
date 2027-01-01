-module(imboy_migrate_bridge).

%%% @doc 迁移缺口桥接 / Migration gap bridge (补缺 = 桥接).
%%%
%%% 背景：V5.3（7e3c2f07）与 RC（e8429c2a）两支历史上互缺一份原始 DDL：
%%%   * V5.3 库：历史含 413 缺 412 —— 升级到含 412 的树时
%%%     erlang_migrate strict up 报 {error,{out_of_order,[412]}}（当前 413，
%%%     文件 412 ≤ 413 且历史无 412，见 erlang_migrate.erl check_out_of_order/3）。
%%%   * RC 库：历史含 414 缺 413 —— 升级到含 413 的 fixed 树时同理报
%%%     {error,{out_of_order,[413]}}。
%%%
%%% 本模块在正式迁移入口（imboy_migrate:migrate/2 → erlang_migrate:up）
%%% 之前做一次可审查的状态判定（classify/5）：
%%%   * 历史集合 == 当前树文件集合 ∩ (≤Current)      → plain（无需桥接）；
%%%   * 恰好只缺白名单内的版本                        → bridge（按版本号升序，
%%%     在单个 PG 事务里逐字执行该版本**原始 up.sql** 并登记**真实应用记录**
%%%     （schema_migrations_history 插入一行），不改文件名/编号、不伪造历史；
%%%   * 其余一切状态（dirty / 历史含未知版本 / current 不在非空历史 /
%%%     current 不是历史最大值 / 缺口超出白名单 / 对象已存在而历史缺失）
%%%     一律 {refuse, Reason} 拒绝，库保持不变；
%%%   * 有 current 而历史为空 → plain（让位）：库方按 strict_bootstrap => fail
%%%     返回其文档化的 {strict_bootstrap_needed, Current}，桥接不覆盖该合同。
%%%
%%% 红线：本模块永不调用 force/2、不回填（backfill）、不降级（down）、
%%% 不改 strict。仅当 classify 判定为 bridge 时才写库，且写入 = 原始 DDL +
%%% 一条真实 history 记录，单事务原子提交（失败整体回滚）。
%%%
%%% 纯逻辑（classify/5）可 EUnit 直测，不依赖 PG。

-export([reconcile/2, classify/5, verify_semantic_objects/2]).
-ifdef(TEST).
-export([is_lock_timeout/1]).
-endif.

-include_lib("kernel/include/logger.hrl").

-define(TABLE, <<"schema_migrations">>).
%% RC v2.2 已知历史分叉：V5.3 系缺 412（billing_group_id）、RC 系缺 413
%% （projection_witness）。默认仅放行这两个版本；可用
%% {imboy, migration_bridge_allowlist} 覆盖（设为 [] 即完全关闭桥接，
%% 一切缺口按未知状态拒绝）。
-define(DEFAULT_ALLOWLIST, [412, 413]).

%% ===================================================================
%% API
%% ===================================================================

%% @doc 在 erlang_migrate:up 之前调用。返回：
%%   {ok, plain}            — 无缺口，继续正常 up；
%%   {ok, bridged, Gaps}    — 已按升序桥接 Gaps（含被并发进程抢先桥接的版本）；
%%   {refuse, Reason}       — 未知状态，库未被改动，调用方必须拒绝升级。
-spec reconcile(epgsql:connection(), file:filename_all()) ->
    {ok, plain} | {ok, bridged, [non_neg_integer()]} | {refuse, term()}.
reconcile(Conn, Dir) ->
    case erlang_migrate_source:scan(Dir) of
        {error, R} ->
            {refuse, {scan_failed, R}};
        {ok, []} ->
            %% 空迁移目录（部署残包/路径错配）会让 up 静默 no-op —— 必须拒绝。
            {refuse, {scan_empty, Dir}};
        {ok, All} ->
            FileVersions = [maps:get(version, M) || M <- All],
            Hist = hist_table(?TABLE),
            case applied_or_empty(Conn, Hist) of
                {error, R} ->
                    {refuse, {applied_versions_failed, R}};
                {ok, Applied} ->
                    case current_or_empty(Conn) of
                        {error, R} ->
                            {refuse, {current_version_failed, R}};
                        {ok, {Current, Dirty}} ->
                            case
                                classify(
                                    FileVersions,
                                    Applied,
                                    Current,
                                    Dirty,
                                    allowlist()
                                )
                            of
                                {refuse, _} = R ->
                                    R;
                                {ok, plain} ->
                                    {ok, plain};
                                {ok, bridge, Gaps} ->
                                    bridge_gaps(
                                        Conn,
                                        ?TABLE,
                                        All,
                                        Applied,
                                        Current,
                                        Gaps
                                    )
                            end
                    end
            end
    end.

%% 空库（登记表尚未建立）是合法起点：42P01(undefined_table) 归一为
%% Applied=[] / Current=undefined —— 交由 erlang_migrate:up 自建表并从零
%% 全量应用。其余查询错误原样上抛为 refuse（不做任何猜测）。
applied_or_empty(Conn, Hist) ->
    case erlang_migrate_pg:applied_versions(Conn, Hist) of
        {ok, _} = OK ->
            OK;
        {error, R} ->
            case is_undefined_table(R) of
                true -> {ok, []};
                false -> {error, R}
            end
    end.

current_or_empty(Conn) ->
    case erlang_migrate_pg:current_version(Conn, ?TABLE) of
        {ok, Current, Dirty} ->
            {ok, {Current, Dirty}};
        {error, R} ->
            case is_undefined_table(R) of
                true -> {ok, {undefined, false}};
                false -> {error, R}
            end
    end.

%% 错误项是否为「表不存在」（42P01 / undefined_table）。用扁平化字符串
%% 判定以兼容 epgsql 各版本的 #error{} 记录形状。
is_undefined_table(R) ->
    Flat = lists:flatten(io_lib:format("~p", [R])),
    string:find(Flat, <<"42P01">>) =/= nomatch andalso
        string:find(Flat, "undefined_table") =/= nomatch.

%% @doc 状态判定（纯函数，EUnit 直测）。
%% FileVersions：当前迁移树全部 up.sql 版本；Applied：schema_migrations_history
%% 版本集合；Current：schema_migrations 当前版本（undefined=空库）；Dirty；
%% Allowlist：允许桥接的版本白名单（fail-closed，默认仅 [412, 413]）。
-spec classify(
    [non_neg_integer()],
    [non_neg_integer()],
    non_neg_integer() | undefined,
    boolean(),
    [non_neg_integer()]
) ->
    {ok, plain} | {ok, bridge, [non_neg_integer()]} | {refuse, term()}.
classify(FileVersions, Applied, Current, Dirty, Allowlist) ->
    FS = lists:usort(FileVersions),
    Ap = lists:usort(Applied),
    case Dirty of
        true ->
            {refuse, {dirty_state, <<"runbook: 手册化恢复，禁止自动 force">>}};
        false ->
            case Ap -- FS of
                [_ | _] = Unknown ->
                    {refuse, {unknown_history_versions, Unknown}};
                [] ->
                    case Current of
                        undefined when Ap =:= [] ->
                            {ok, plain};
                        undefined ->
                            {refuse, {applied_without_current, Ap}};
                        _ when Ap =:= [] ->
                            %% 有当前版本而历史为空（含历史表尚未建立、被归一为空）：
                            %% 这是既有安装首次进入 strict 的状态，库方按
                            %% strict_bootstrap => fail 返回其文档化的
                            %% {strict_bootstrap_needed, Current}（见
                            %% docs/reference/engineering/migration-naming.md）。
                            %% 桥接在此让位：不以自己的拒绝词覆盖该既有合同，也不写库。
                            {ok, plain};
                        _ ->
                            classify_current(FS, Ap, Current, Allowlist)
                    end
            end
    end.

classify_current(FS, Ap, Current, Allowlist) ->
    case lists:member(Current, Ap) of
        false ->
            {refuse, {current_not_in_history, Current}};
        true ->
            Max = lists:max(Ap),
            case Max =:= Current of
                false ->
                    {refuse, {current_not_max, {current, Current}, {max_applied, Max}}};
                true ->
                    Below = [V || V <- FS, V =< Current],
                    Missing = Below -- Ap,
                    case Missing of
                        [] ->
                            {ok, plain};
                        _ ->
                            case Missing -- Allowlist of
                                [] ->
                                    {ok, bridge, Missing};
                                NotAllowed ->
                                    {refuse,
                                        {unknown_migration_state, {missing, Missing},
                                            {not_allowed, NotAllowed}}}
                            end
                    end
            end
    end.

%% @doc 升级完成后按 Current 校验三组语义对象真实存在（历史存在而对象缺失
%% = 历史被伪造/库被部分恢复 → 拒绝，不做任何写操作）。
-spec verify_semantic_objects(epgsql:connection(), integer() | undefined) -> ok.
verify_semantic_objects(Conn, Current) when is_integer(Current) ->
    Checks = [
        {412, <<"billing_group_id column on billing_subscription">>, <<
            "SELECT EXISTS (SELECT 1 FROM information_schema.columns "
            "WHERE table_schema='public' AND table_name='billing_subscription' "
            "AND column_name='billing_group_id')"
        >>},
        {413, <<"msg_journal_witness_root">>, <<
            "SELECT to_regclass('public.msg_journal_witness_root') "
            "IS NOT NULL"
        >>},
        {413, <<"msg_journal_projection_witness">>, <<
            "SELECT to_regclass('public.msg_journal_projection_witness') "
            "IS NOT NULL"
        >>},
        {414, <<"c2c_attachment_ref">>,
            <<"SELECT to_regclass('public.c2c_attachment_ref') IS NOT NULL">>}
    ],
    [
        begin
            case semantic_probe(Conn, Sql) of
                true ->
                    ok;
                false ->
                    erlang:error({migration_objects_missing, {current, Current}, {object, Name}});
                {error, R} ->
                    erlang:error({migration_objects_probe_failed, {object, Name}, R})
            end
        end
     || {Since, Name, Sql} <- Checks, Current >= Since
    ],
    ok;
verify_semantic_objects(_Conn, undefined) ->
    ok.

%% ===================================================================
%% Internal — IO orchestration
%% ===================================================================

bridge_gaps(Conn, Table, All, Applied, Current, Gaps) ->
    Res = [bridge_gap(Conn, Table, All, Applied, Current, V) || V <- Gaps],
    Bad = [R || R <- Res, R =/= applied, R =/= already_bridged],
    case Bad of
        [] ->
            {ok, bridged, Gaps};
        _ ->
            case
                lists:all(
                    fun
                        ({lock_timeout, _}) -> true;
                        (_) -> false
                    end,
                    Bad
                )
            of
                true ->
                    %% 全部为锁等待超时：可重试类别，库不变。
                    LockVersions = [V || {lock_timeout, V} <- Bad],
                    {refuse, {bridge_lock_timeout, lists:sort(LockVersions)}};
                false ->
                    {refuse, {bridge_failed, Bad}}
            end
    end.

bridge_gap(Conn, Table, All, Applied, Current, V) ->
    case [M || M <- All, maps:get(version, M) =:= V] of
        [M] ->
            UpFile = maps:get(up_file, M),
            case object_conflict(Conn, V) of
                none ->
                    bridge_one(Conn, Table, V, UpFile, Applied, Current);
                {yes, Name} ->
                    {object_conflict, V, Name};
                {error, R} ->
                    {probe_failed, V, R}
            end;
        [] ->
            {source_missing, V}
    end.

%% 单事务桥接：驱动（erlang_migrate_pg:exec_sql/2）提供 BEGIN…COMMIT 包裹，
%% 事务内依次：锁超时 → 事务级 advisory lock（与库 up 的会话锁同 key，互斥）
%% → 两张登记表 ACCESS EXCLUSIVE → 基线守卫（历史仍等于桥接前快照且
%% current 行未变、未 dirty）→ 逐字原始 up.sql → 登记真实应用记录。
bridge_one(Conn, Table, V, UpFile, AppliedPre, _Current) ->
    Hist = hist_table(Table),
    case erlang_migrate_source:read_sql(UpFile, up) of
        {error, R} ->
            {read_sql_failed, V, R};
        {ok, UpSql} ->
            Full = iolist_to_binary(
                [
                    <<"SET LOCAL lock_timeout = '15s'; ">>,
                    <<"SELECT pg_advisory_xact_lock(">>,
                    integer_to_binary(lock_id(Table)),
                    <<"); ">>,
                    <<"LOCK TABLE ">>,
                    table_ref(Table),
                    <<", ">>,
                    table_ref(Hist),
                    <<" IN ACCESS EXCLUSIVE MODE; ">>,
                    guard_sql(Table, Hist, AppliedPre),
                    UpSql,
                    <<"; ">>,

                    <<"INSERT INTO ">>,
                    table_ref(Hist),
                    <<" (version) VALUES (">>,
                    integer_to_binary(V),
                    <<");">>
                ]
            ),
            case erlang_migrate_pg:exec_sql(Conn, Full) of
                ok ->
                    ?LOG_INFO(
                        "[imboy_migrate_bridge] bridged migration ~b "
                        "with original DDL + real history record",
                        [V]
                    ),
                    applied;
                {error, R} ->
                    %% 原子回滚已由驱动完成。并发场景：另一进程可能已桥接
                    %% 同一版本 —— 先重读历史，仅当该版本已在历史中才判
                    %% already_bridged；否则区分锁等待超时（55P03，可重试）
                    %% 与真实失败（未知状态拒绝）。
                    case erlang_migrate_pg:applied_versions(Conn, Hist) of
                        {ok, Now} ->
                            case lists:member(V, Now) of
                                true -> already_bridged;
                                false -> lock_or_tx(V, R)
                            end;
                        {error, _} ->
                            lock_or_tx(V, R)
                    end
            end
    end.

%% 桥接事务失败归因：锁等待超时（55P03 lock_not_available，来自
%% SET LOCAL lock_timeout，落在 advisory lock 或 LOCK TABLE 两处）返回
%% {lock_timeout, V} —— 上层归入既有可重试类别（migration_failed,
%% lock_timeout），与无缺口库的锁竞争行为一致；其余 {tx_failed, V}。
lock_or_tx(V, R) ->
    case is_lock_timeout(R) of
        true -> {lock_timeout, V};
        false -> {tx_failed, V}
    end.

%% 纯函数：错误项是否为锁等待超时（SQLSTATE 55P03）。扁平化匹配仅认
%% 55P03，不放宽到其他 SQLSTATE。
is_lock_timeout(R) ->
    Flat = lists:flatten(io_lib:format("~p", [R])),
    string:find(Flat, "55P03") =/= nomatch.

%% 基线守卫：历史必须仍精确等于桥接前快照 AppliedPre（升序数组比较），
%% 且 schema_migrations 恰一行、未 dirty。任何并发写入都会使本守卫失败
%% → 整个事务回滚，库不变。
guard_sql(Table, Hist, AppliedPre) ->
    ArrBin =
        case AppliedPre of
            [] ->
                <<"">>;
            _ ->
                iolist_to_binary(
                    lists:join(
                        <<", ">>,
                        [
                            integer_to_binary(V)
                         || V <- lists:usort(AppliedPre)
                        ]
                    )
                )
        end,
    iolist_to_binary(
        [
            <<"DO $bridge$ BEGIN IF (SELECT count(*) FROM ">>,
            table_ref(Table),
            <<") <> 1 OR (SELECT count(*) FROM ">>,
            table_ref(Table),
            <<
                " WHERE NOT dirty) <> 1 OR (SELECT array_agg(version ORDER BY "
                "version) FROM "
            >>,
            table_ref(Hist),
            <<") IS DISTINCT FROM ARRAY[">>,
            ArrBin,
            <<
                "]::bigint[] THEN RAISE EXCEPTION 'bridge_baseline_mismatch'; "
                "END IF; END $bridge$; "
            >>
        ]
    ).

%% 注意：AppliedPre = [] 时守卫比较空数组（ARRAY[]::bigint[] 与
%% array_agg 空结果 IS DISTINCT FROM 为 false，即允许“历史必须为空”）。

%% 桥接前对象探针：对象已存在而历史缺失 = 未知状态（手工建过表/部分恢复），
%% 必须拒绝桥接（否则 CREATE TABLE 撞车或掩盖真实分叉）。
object_conflict(Conn, 412) ->
    probe_any(
        Conn,
        412,
        <<
            "SELECT EXISTS (SELECT 1 FROM information_schema.columns "
            "WHERE table_schema='public' AND table_name='billing_subscription' "
            "AND column_name='billing_group_id') "
            "OR to_regclass('public.idx_billing_sub_group') IS NOT NULL"
        >>
    );
object_conflict(Conn, 413) ->
    probe_any(
        Conn,
        413,
        <<
            "SELECT to_regclass('public.msg_journal_witness_root') "
            "IS NOT NULL OR to_regclass('public.msg_journal_projection_witness') "
            "IS NOT NULL"
        >>
    );
object_conflict(Conn, 414) ->
    probe_any(
        Conn,
        414,
        <<"SELECT to_regclass('public.c2c_attachment_ref') IS NOT NULL">>
    );
object_conflict(_Conn, V) ->
    %% 白名单外的版本在 classify 已拒绝；此处兜底视为不可探测的冲突。
    {yes, <<"version_not_probeable_", (integer_to_binary(V))/binary>>}.

probe_any(Conn, V, Sql) ->
    case epgsql:squery(Conn, binary_to_list(Sql)) of
        {ok, _, [{<<"t">>}]} -> {yes, probe_name(V)};
        {ok, _, [{<<"f">>}]} -> none;
        {ok, _, []} -> {error, probe_empty};
        {error, R} -> {error, R};
        Other -> {error, Other}
    end.

probe_name(412) -> <<"billing_group_id/idx_billing_sub_group">>;
probe_name(413) -> <<"msg_journal_witness_root/msg_journal_projection_witness">>;
probe_name(414) -> <<"c2c_attachment_ref">>.

semantic_probe(Conn, Sql) ->
    case epgsql:squery(Conn, binary_to_list(Sql)) of
        {ok, _, [{<<"t">>}]} -> true;
        {ok, _, [{<<"f">>}]} -> false;
        {error, R} -> {error, R};
        _ -> {error, unexpected_result}
    end.

allowlist() ->
    case
        application:get_env(
            imboy,
            migration_bridge_allowlist,
            ?DEFAULT_ALLOWLIST
        )
    of
        L when is_list(L) -> [V || V <- L, is_integer(V)];
        _ -> ?DEFAULT_ALLOWLIST
    end.

lock_id(Table) -> erlang:phash2(Table, 1 bsl 30).

hist_table(Table) ->
    %% 调用方只传 ?TABLE（binary）：历史表名 = 表名 + "_history"。
    Hist = <<Table/binary, "_history">>,
    case
        re:run(
            Hist,
            "^[a-zA-Z_][a-zA-Z0-9_]*(\\.[a-zA-Z_][a-zA-Z0-9_]*)?$",
            [{capture, none}]
        )
    of
        match -> Hist;
        nomatch -> error({invalid_table_name, Hist})
    end.

table_ref(Table) ->
    case
        re:run(
            Table,
            "^[a-zA-Z_][a-zA-Z0-9_]*(\\.[a-zA-Z_][a-zA-Z0-9_]*)?$",
            [{capture, none}]
        )
    of
        match -> Table;
        nomatch -> error({invalid_table_name, Table})
    end.
