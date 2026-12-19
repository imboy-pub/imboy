%% enterprise_full_api_pg_tests
%% FULL-02 — 完整 identity/directory/group/file/message API 真库集成测试
%% （plan-full §3.1 逐条 + §7 安全硬门；Gate INTERNAL_API_PASS）。
%%
%% 一次性 marker 库（inttest_marker_db 配方，env 前缀 FULL02_INTTEST；未设该
%% 环境变量时回落 eunit VM 的 pg_conf，与其余企业域套件同款）。setup 阶段
%% COMMIT 提交双 Org × 双 Workspace 基线夹具；业务用例每条 BEGIN ... ROLLBACK，
%% 不留数据。存储侧（Garage）一律 meck elib_oss——eunit VM 无真实对象存储。
%%
%% 覆盖（计划条目 → 用例）：
%%   ① external identity：revoke / rebind / 批量 resolve / **受限 cursor
%%      directory**；**无界导出负例**（page_size 超上限拒绝 + 仓储层硬闸
%%      clamp 实测 + 导出面机械断言 + 逐页遍历终止性）
%%   ② 企业群：detail/update/archive 生命周期、成员角色、Application
%%      membership（origin 归属）、同 org/workspace 强约束
%%   ③ 企业附件：内容策略（mime allowlist / size cap，只可收紧）、message
%%      原子绑定（未 confirm 引用被拒且 origin/audit/msg 三表皆无）、
%%      retention/hold/purge 不变量（应用层 + DB 层双证）
%%   ④ 企业托管消息：direct/group 双路径 origin 双痕迹（Application +
%%      Human）、非 E2EE
%%   ⑤ FULL-01 Grant 读取面接线：enterprise_internal_boundary:enforce/4
%%      逐 kind 行为 + 撤权/降权下一请求即失败 + 未知路由/畸形 ctx fail-closed
%%      + 冻结路由表机械对齐 + **handler 实际调用接线点**（beam 抽象码断言）
%%   ⑥ 聚合计量：usage 列集封闭（无正文/PII）+ metric 枚举 + 只增不减
-module(enterprise_full_api_pg_tests).
-export([attachment_contract_cases/0]).

-include_lib("eunit/include/eunit.hrl").
-include_lib("epgsql/include/epgsql.hrl").
-include("eunit_setup.hrl").

%% ---- 夹具（992 段独立 ID，与 987/988/989/991 段互不冲突） ----

-define(ORG_A, 992101).
-define(ORG_B, 992102).

-define(OWNER_A, 992001).
-define(OWNER_B, 992002).
-define(H_A1, 992011).
-define(H_A2, 992012).
-define(H_A3, 992013).
-define(H_A4, 992014).
-define(PRIN_A, 992015).
-define(H_A5, 992017).
-define(BOT_A, 992016).
-define(H_B1, 992021).

-define(WS_A1, 992201).
-define(WS_A2, 992202).
-define(WS_B1, 992211).

-define(EXT_A1, <<"f02-ext-a1">>).
-define(EXT_A2, <<"f02-ext-a2">>).
-define(EXT_A3, <<"f02-ext-a3">>).
-define(EXT_A4, <<"f02-ext-a4">>).
-define(EXT_B1, <<"f02-ext-b1">>).

-define(SYS_A, 992601).
-define(SYS_B, 992602).
-define(KEY_A, 992611).
-define(KEY_B, 992612).

-define(FAR_FUTURE, <<"2099-01-01T00:00:00Z">>).

%% CP-CON-01：INT-16/17 游标迁移 CURSOR-V2（§10.1）——真库链路的签名密钥。
-define(CURSOR_KEY_CFG, enterprise_internal_cursor_signing_key).
-define(CURSOR_SECRET, <<"full02_cursor_signing_key_0123456789abcdef">>).

%%%===================================================================
%%% Fixture
%%%===================================================================

setup_conn() ->
    try
        elib_tsid:init(#{dc_id => 1, node_id => 1, dc_bits => 3})
    catch
        _:_ -> ok
    end,
    {ok, _} = application:ensure_all_started(throttle),
    %% CP-CON-01：INT-16/17 游标走 CURSOR-V2 验签（§10.1）——套件级注入
    %% 签名密钥（与 enterprise_internal_read_pg_tests 同款配方）。
    ok = application:set_env(imboy, ?CURSOR_KEY_CFG, ?CURSOR_SECRET),
    State = attachment_fixture_database(fun() ->
        inttest_marker_db:provision(#{
            env_prefix => <<"FULL02_INTTEST">>,
            connect_extra => #{codecs => [{epgsql_codec_rfc3339_bin, []}]}
        })
    end),
    C = maps:get(conn, State),
    ok = exec(C, <<"BEGIN">>),
    %% 与 elib_pg:with_tx 同源：登记 commit-actions 上下文，产品侧
    %% after_commit（group_ds 快照 / retention 登记等）才能在测试事务内注册。
    put(elib_pg_commit_actions, {C, #{}}),
    try
        case
            {
                maps:get(owned_connection, State, false),
                one(C, <<"SELECT id FROM enterprise_integration_system WHERE id = $1">>, [?SYS_A])
            }
        of
            {true, #{<<"id">> := _}} -> ok;
            _ -> seed_matrix(C)
        end,
        ok = exec(C, <<"COMMIT">>),
        _ = erase(elib_pg_commit_actions)
    catch
        Class:Reason:Stack ->
            _ = erase(elib_pg_commit_actions),
            _ = exec_quiet(C, <<"ROLLBACK">>),
            application:unset_env(imboy, ?CURSOR_KEY_CFG),
            attachment_fixture_release(State),
            erlang:raise(Class, {fixture_seed_failed, Reason}, Stack)
    end,
    {AppA, AppB} = app_ids(C),
    %% T05：create_group_tx / add_members_tx 经 group_member_admission_ds 走
    %% workspace_guard:ensure_writable_tx 的 autocommit 归属解析（elib_pg:one →
    %% query_ro seam）；本套件直连 marker 连接、eunit VM 无 app PG 池（EPGZ03
    %% 同款）——套件级 mock resolver 恒等返回 {workspace, WsId} → {ok, WsId}
    %% （守卫的归档判定与行锁仍走真实 FOR UPDATE）。
    ok = meck:new(workspace_resolver, [passthrough, no_link]),
    ok = meck:expect(workspace_resolver, resolve_workspace, fun
        ({workspace, WsId}) -> {ok, WsId};
        (Target) -> meck:passthrough([Target])
    end),
    State#{conn => C, app_a => AppA, app_b => AppB}.

close_conn(State) ->
    catch meck:unload(workspace_resolver),
    application:unset_env(imboy, ?CURSOR_KEY_CFG),
    attachment_fixture_release(State),
    ok.

with_tx(C, TestFun) ->
    ?_test(begin
        ok = exec(C, <<"BEGIN">>),
        %% 与 elib_pg:with_tx 同源：登记 commit-actions 上下文，产品侧
        %% after_commit（group_ds 快照 / retention 登记等）才能在测试事务内注册。
        put(elib_pg_commit_actions, {C, #{}}),
        try
            TestFun(C),
            ok
        after
            erase(elib_pg_commit_actions),
            exec(C, <<"ROLLBACK">>)
        end
    end).

%% 期望失败的 DB 断言：独立事务包裹（失败即 ROLLBACK，不污染其他用例）。
with_tx_expect_error(C, Fun) ->
    ?_test(begin
        ok = exec(C, <<"BEGIN">>),
        %% 与 elib_pg:with_tx 同源：登记 commit-actions 上下文，产品侧
        %% after_commit（group_ds 快照 / retention 登记等）才能在测试事务内注册。
        put(elib_pg_commit_actions, {C, #{}}),
        try
            Fun(C)
        after
            erase(elib_pg_commit_actions),
            exec(C, <<"ROLLBACK">>)
        end
    end).

exec(C, IoData) ->
    Sql = iolist_to_binary(IoData),
    case elib_pg:query(C, Sql, []) of
        {ok, _} -> ok;
        {error, Reason} -> erlang:error({sql_error, Reason, Sql})
    end.

exec_params(C, Sql, Params) ->
    case elib_pg:query(C, Sql, Params) of
        {ok, _} -> ok;
        {error, Reason} -> erlang:error({sql_error, Reason, Sql})
    end.

%% 期望被 DB 拒绝的写：返回 error code（binary），未拒绝则 not_rejected。
%% 包 SAVEPOINT（见 in_savepoint/2），使同一用例可连续跑多条负例。
rejected_code(C, Sql, Params) ->
    in_savepoint(C, fun() ->
        case elib_pg:query(C, Sql, Params) of
            {ok, _} -> not_rejected;
            {error, #error{code = Code}} -> Code
        end
    end).

%% 期望失败的 DB 语句必须包在 SAVEPOINT 里：PG 中语句失败会让整个事务进入
%% aborted 状态（25P02），后续语句全部报 in_failed_sql_transaction。
%% ROLLBACK TO SAVEPOINT 恢复事务，使同一用例可连续断言多条 DB 负例。
in_savepoint(C, Fun) ->
    ok = exec(C, <<"SAVEPOINT full02_sp">>),
    try
        Fun()
    after
        _ = elib_pg:query(C, <<"ROLLBACK TO SAVEPOINT full02_sp">>, []),
        _ = elib_pg:query(C, <<"RELEASE SAVEPOINT full02_sp">>, [])
    end.

exec_quiet(C, IoData) ->
    _ = elib_pg:query(C, iolist_to_binary(IoData), []),
    ok.

one(C, Sql, Params) ->
    case elib_pg:query(C, Sql, Params) of
        {ok, [Row | _]} -> Row;
        {ok, []} -> #{};
        {error, Reason} -> erlang:error({sql_error, Reason, Sql})
    end.

scalar(C, Sql, Params) ->
    case elib_pg:query(C, Sql, Params) of
        {ok, [Row | _]} -> hd(maps:values(Row));
        {ok, []} -> undefined;
        {error, Reason} -> erlang:error({sql_error, Reason, Sql})
    end.

%% ---- 夹具矩阵 ----

seed_matrix(C) ->
    seed_user(C, ?OWNER_A, 0, 1),
    seed_user(C, ?OWNER_B, 0, 1),
    seed_user(C, ?H_A1, 0, 1),
    seed_user(C, ?H_A2, 0, 1),
    seed_user(C, ?H_A3, 0, 1),
    seed_user(C, ?H_A4, 0, 1),
    seed_user(C, ?H_A5, 0, 1),
    seed_user(C, ?PRIN_A, 0, 1),
    seed_user(C, ?BOT_A, 1, 1),
    seed_user(C, ?H_B1, 0, 1),
    seed_org(C, ?ORG_A, ?OWNER_A, <<"f02-org-a">>),
    seed_org(C, ?ORG_B, ?OWNER_B, <<"f02-org-b">>),
    %% org owner 的成员行由 trg_organization_owner_member_sync 随 organization
    %% INSERT 自动落库（migration 113），不得重复显式插入。
    seed_org_member(C, ?ORG_A, ?H_A1, <<"member">>, <<"active">>),
    seed_org_member(C, ?ORG_A, ?H_A2, <<"member">>, <<"active">>),
    seed_org_member(C, ?ORG_A, ?H_A3, <<"member">>, <<"active">>),
    seed_org_member(C, ?ORG_A, ?H_A4, <<"member">>, <<"active">>),
    seed_org_member(C, ?ORG_A, ?H_A5, <<"member">>, <<"active">>),
    seed_org_member(C, ?ORG_A, ?PRIN_A, <<"member">>, <<"active">>),
    seed_org_member(C, ?ORG_A, ?BOT_A, <<"member">>, <<"active">>),
    seed_org_member(C, ?ORG_B, ?H_B1, <<"member">>, <<"active">>),
    seed_workspace(C, ?WS_A1, ?ORG_A, ?OWNER_A, <<"active">>),
    seed_workspace(C, ?WS_A2, ?ORG_A, ?OWNER_A, <<"active">>),
    seed_workspace(C, ?WS_B1, ?ORG_B, ?OWNER_B, <<"active">>),
    seed_ws_member(C, ?WS_A1, ?H_A1, <<"member">>),
    seed_ws_member(C, ?WS_A1, ?H_A2, <<"member">>),
    seed_ws_member(C, ?WS_A2, ?H_A3, <<"member">>),
    seed_ws_member(C, ?WS_B1, ?H_B1, <<"member">>),
    {ok, AppA} = enterprise_internal_ops:create_application_tx(
        C, ?ORG_A, <<"f02-oa-a">>, <<"f02 org A oa"/utf8>>
    ),
    {ok, AppB} = enterprise_internal_ops:create_application_tx(
        C, ?ORG_B, <<"f02-oa-b">>, <<"f02 org B oa"/utf8>>
    ),
    _AppAId = maps:get(<<"id">>, AppA),
    _AppBId = maps:get(<<"id">>, AppB),
    ok = seed_system(C, ?SYS_A, <<"f02-sys-a">>, <<"f02 system A"/utf8>>),
    ok = seed_system(C, ?SYS_B, <<"f02-sys-b">>, <<"f02 system B"/utf8>>),
    ok = seed_access_key(C, ?KEY_A, ?SYS_A, <<"ibs_992611">>),
    ok = seed_access_key(C, ?KEY_B, ?SYS_B, <<"ibs_992612">>),
    ok = seed_binding(C, ?SYS_A, <<"f02-ext-org-a">>, ?ORG_A),
    ok = seed_binding(C, ?SYS_B, <<"f02-ext-org-b">>, ?ORG_B),
    ok = seed_mapping(C, ?ORG_A, ?SYS_A, ?EXT_A1, ?H_A1),
    ok = seed_mapping(C, ?ORG_A, ?SYS_A, ?EXT_A2, ?H_A2),
    ok = seed_mapping(C, ?ORG_A, ?SYS_A, ?EXT_A3, ?H_A3),
    ok = seed_mapping(C, ?ORG_A, ?SYS_A, ?EXT_A4, ?H_A4),
    ok = seed_mapping(C, ?ORG_B, ?SYS_B, ?EXT_B1, ?H_B1),
    ok.

seed_system(C, SysId, Name, DisplayName) ->
    exec(C, [
        <<"INSERT INTO enterprise_integration_system (id, name, display_name, status) VALUES (">>,
        integer_to_binary(SysId),
        ", '",
        Name,
        "', '",
        DisplayName,
        "', 'active')"
    ]).

seed_access_key(C, KeyId, SysId, Prefix) ->
    exec(C, [
        <<
            "INSERT INTO enterprise_integration_access_key"
            " (id, integration_system_id, credential_prefix, status, signing_secret_enc)"
            " VALUES ("
        >>,
        integer_to_binary(KeyId),
        ", ",
        integer_to_binary(SysId),
        ", '",
        Prefix,
        <<"', 'active', 'synthetic-dummy-enc'::bytea)">>
    ]).

seed_binding(C, SysId, ExternalOrgId, OrgId) ->
    exec(C, [
        <<
            "INSERT INTO enterprise_integration_org_binding"
            " (system_id, external_organization_id, organization_id, enabled) VALUES ("
        >>,
        integer_to_binary(SysId),
        ", '",
        ExternalOrgId,
        "', ",
        integer_to_binary(OrgId),
        ", true)"
    ]).

seed_user(C, Uid, AccountType, Status) ->
    exec(C, [
        <<"INSERT INTO \"user\" (id, password, account, account_type, status, reg_ip, reg_cosv) VALUES (">>,
        integer_to_binary(Uid),
        ", 'x', 't992_u",
        integer_to_binary(Uid),
        "', ",
        integer_to_binary(AccountType),
        ", ",
        integer_to_binary(Status),
        <<", '127.0.0.1', 'x')">>
    ]).

seed_org(C, OrgId, OwnerUid, Name) ->
    exec(C, [
        <<"INSERT INTO organization (id, name, owner_id, status, branding, settings, created_at, updated_at) VALUES (">>,
        integer_to_binary(OrgId),
        ", '",
        Name,
        "', ",
        integer_to_binary(OwnerUid),
        <<", 'active', '{}'::jsonb, '{}'::jsonb, CURRENT_TIMESTAMP, CURRENT_TIMESTAMP)">>
    ]).

seed_org_member(C, OrgId, Uid, Role, Status) ->
    exec(C, [
        <<"INSERT INTO organization_member (organization_id, user_id, role, status, joined_at, created_at, updated_at) VALUES (">>,
        integer_to_binary(OrgId),
        ", ",
        integer_to_binary(Uid),
        ", '",
        Role,
        "', '",
        Status,
        <<"', CURRENT_TIMESTAMP, CURRENT_TIMESTAMP, CURRENT_TIMESTAMP)">>
    ]).

seed_workspace(C, WsId, OrgId, OwnerUid, Status) ->
    exec(C, [
        <<"INSERT INTO workspace (id, name, owner_id, status, organization_id, created_at, updated_at) VALUES (">>,
        integer_to_binary(WsId),
        ", 't992_ws_",
        integer_to_binary(WsId),
        "', ",
        integer_to_binary(OwnerUid),
        ", '",
        Status,
        "', ",
        integer_to_binary(OrgId),
        <<", CURRENT_TIMESTAMP, CURRENT_TIMESTAMP)">>
    ]).

seed_ws_member(C, WsId, Uid, Role) ->
    exec(C, [
        <<"INSERT INTO workspace_member (workspace_id, user_id, role, status, joined_at, created_at, updated_at) VALUES (">>,
        integer_to_binary(WsId),
        ", ",
        integer_to_binary(Uid),
        ", '",
        Role,
        <<"', 'active', CURRENT_TIMESTAMP, CURRENT_TIMESTAMP, CURRENT_TIMESTAMP)">>
    ]).

seed_mapping(C, OrgId, SysId, Ext, Uid) ->
    case enterprise_external_identity_repo:bind_system_tx(C, OrgId, SysId, Ext, Uid) of
        {ok, _} -> ok;
        {error, Reason} -> erlang:error({seed_mapping_failed, Ext, Reason})
    end.

app_ids(C) ->
    A = one(C, <<"SELECT id FROM enterprise_application WHERE organization_id = $1">>, [?ORG_A]),
    B = one(C, <<"SELECT id FROM enterprise_application WHERE organization_id = $1">>, [?ORG_B]),
    {maps:get(<<"id">>, A), maps:get(<<"id">>, B)}.

%% ---- ctx 构造 ----

%% 受管 ctx：经**真链路** HMAC 认证（enterprise_hmac_test_support:context_tx）
%% 求值，与 handler 从认证链拿到的 ctx 同形状、同来源。

%% ---- 群/附件夹具（用例内构造，随事务回滚） ----

create_group(C, State, WsId, Members) ->
    {ok, Result} = enterprise_group_logic:create_group_tx(C, ctx(State), #{
        workspace_id => WsId,
        title => <<"f02 group"/utf8>>,
        members => Members,
        owner_external_user_id => hd(Members)
    }),
    maps:get(<<"group_id">>, Result).

insert_attachment_row(C, State, ObjectKey) ->
    insert_attachment_row_at(C, State, ObjectKey, elib_tsid:generate(attachment)).

insert_attachment_row_at(C, _State, ObjectKey, AttId) ->
    OrgId = ?ORG_A,
    ScopeRef = enterprise_asset_repo:scope_ref(integration_system, OrgId, ?SYS_A),
    %% locator 64-hex 小写必填：active 删除 job 与 gc 资格要求 digest 匹配
    %% ^[0-9a-f]{64}$（03）
    Locator = binary:encode_hex(crypto:hash(sha256, ObjectKey), lowercase),
    exec_params(
        C,
        <<
            "INSERT INTO attachment (id, file_hash256, mime_type, ext, name, path, url,"
            " size, info, referer_time, last_referer_user_id, last_referer_at,"
            " creator_user_id, scope, scope_ref, cipher, status, created_at, updated_at,"
            " storage_driver, storage_namespace, storage_container, storage_locator_sha256)"
            " VALUES ($1,'', 'application/pdf', '.pdf', 'a.pdf', $2, $2, 1024, '{}'::jsonb,"
            " 1, 0, NOW(), 0, 'enterprise', $3, null, 1, NOW(), NOW(),"
            " 'garage', 'ns1', 'c1', $4)"
        >>,
        [AttId, ObjectKey, ScopeRef, Locator]
    ),
    AttId.

with_oss(Expectations, Fun) ->
    meck:new(elib_oss, [passthrough, no_passthrough_cover]),
    try
        lists:foreach(
            fun({F, A, Impl}) -> meck:expect(elib_oss, F, A, Impl) end,
            Expectations
        ),
        Fun()
    after
        meck:unload(elib_oss)
    end.

%%%===================================================================
%%% Suite
%%%===================================================================

%% 钉名 gate env 在场判定：与 inttest_marker_db:bound_v5_database/1 的
%% 第一步输入对齐——只检查 gate 导出的 <PREFIX>_DB 是否设置且非空。
%% 专项 gate executor 一定成套导出 _DB；只有 _DB 而缺其余凭证的非法半配置
%% 不在此静默让位，继续走 provision 由 fail-closed 契约显式报 contract_conflict。
v5_gate_pinned(Prefix) when is_binary(Prefix) ->
    Env = binary_to_list(<<Prefix/binary, "_DB">>),
    case os:getenv(Env) of
        false -> false;
        "" -> false;
        _ -> true
    end.

enterprise_full_api_pg_test_() ->
    %% 受控让位（仓库先例：attachment_lifecycle_v5_pg_tests 的
    %% v5_gate_pinned，生成器返回空清单）。本套件 setup 依赖
    %% inttest_marker_db 钉名 env（FULL02_INTTEST_DB，fail-closed 契约）。
    %% nightly 全量 `make eunit-local-legacy` 不经专项 gate 裸跑，此时
    %% 生成器返回空清单静默让位（eunit 无 {skip, ...} 顶层描述符，返回
    %% 空清单才是等价机制，{skip,...} 会被计 cancel 使整轮失败）；gate
    %% 路径（钉名 env 在场）全语义执行，断言零删减。
    case v5_gate_pinned(<<"FULL02_INTTEST">>) of
        true ->
            enterprise_full_api_pg_suite();
        false ->
            io:format(user, "FULL02_EUNIT_YIELD missing_env=~p~n", ["FULL02_INTTEST_DB"]),
            []
    end.

%% gate 放行时的原套件描述符（原样执行，断言零删减）。
enterprise_full_api_pg_suite() ->
    {timeout, 900,
        {setup, fun setup_conn/0, fun close_conn/1, fun(State) ->
            C = maps:get(conn, State),
            [
                %% ① external identity：revoke / rebind / 受限 cursor directory
                {"identity_revoke_then_rebind_and_resolve",
                    with_tx(C, fun(C1) -> id_revoke_rebind(C1, State) end)},
                {"identity_revoke_negatives",
                    with_tx(C, fun(C1) -> id_revoke_negatives(C1, State) end)},
                {"directory_mappings_cursor_walk_bounded",
                    with_tx(C, fun(C1) -> dir_walk(C1, State) end)},
                {"directory_page_size_over_cap_rejected",
                    with_tx(C, fun(C1) -> dir_over_cap(C1, State) end)},
                {"directory_cursor_malformed_or_cross_family_rejected",
                    with_tx(C, fun(C1) -> dir_bad_cursor(C1, State) end)},
                {"directory_repo_hard_ceiling_no_unbounded_form",
                    with_tx(C, fun(C1) -> dir_repo_ceiling(C1, State) end)},
                {"directory_users_minimal_fields_and_ws_filter",
                    with_tx(C, fun(C1) -> dir_users(C1, State) end)},
                %% ② 企业群生命周期 / 成员角色 / Application membership
                {"group_create_records_application_origin",
                    with_tx(C, fun(C1) -> grp_origin(C1, State) end)},
                {"group_detail_update_lifecycle",
                    with_tx(C, fun(C1) -> grp_detail_update(C1, State) end)},
                {"group_member_roles_and_negatives",
                    with_tx(C, fun(C1) -> grp_roles(C1, State) end)},
                {"group_archive_terminal_and_ownership_bound",
                    with_tx(C, fun(C1) -> grp_archive(C1, State) end)},
                {"group_origin_db_invariants",
                    with_tx_expect_error(C, fun(C1) -> grp_origin_db(C1, State) end)},
                {"group_cross_org_and_workspace_constraints",
                    with_tx(C, fun(C1) -> grp_cross_org(C1, State) end)},
                %% ③ 企业附件：内容策略 / 原子绑定 / retention·hold·purge
                {"asset_policy_presign_and_confirm",
                    with_tx(C, fun(C1) -> asset_policy(C1, State) end)},
                {"asset_effective_limit_never_widens_global", asset_limit_test()},
                {"asset_retention_hold_purge_lifecycle",
                    with_tx(C, fun(C1) -> asset_retention(C1, State) end)},
                {"asset_retention_db_invariants",
                    with_tx_expect_error(C, fun(C1) -> asset_retention_db(C1, State) end)},
                {"asset_confirm_registers_retention_atomically",
                    with_tx(C, fun(C1) -> asset_confirm(C1, State) end)},
                {"message_file_binding_atomic_no_partial_state",
                    with_tx(C, fun(C1) -> msg_file_binding(C1, State) end)},
                %% ④ 企业托管消息：origin 双痕迹（direct/group）+ 非 E2EE
                {"message_origin_dual_trace_direct_and_group",
                    with_tx(C, fun(C1) -> msg_origin(C1, State) end)},
                {"message_origin_db_invariants",
                    with_tx_expect_error(C, fun(C1) -> msg_origin_db(C1, State) end)},
                %% ⑤ FULL-01 Grant 读取面接线（boundary）
                {"boundary_fail_closed_unknown_route_and_malformed_ctx",
                    with_tx(C, fun(C1) -> bnd_fail_closed(C1, State) end)},
                {"boundary_spec_aligns_with_frozen_route_table", bnd_spec_align_test()},
                {"boundary_handlers_actually_call_enforce", bnd_handler_wiring_test()},
                %% ⑥ 聚合计量
                {"usage_table_columns_closed_no_pii", usage_shape_test()},
                {"usage_aggregate_counters_only", with_tx(C, fun(C1) -> usage_meter(C1, State) end)}
            ]
        end}}.

%%%===================================================================
%%% ① external identity
%%%===================================================================

id_revoke_rebind(C, State) ->
    Ctx = ctx(State),
    %% revoke 后 resolve 立刻不再返回（active-only 读取面）
    {ok, #{<<"revoked">> := true, <<"status">> := <<"removed">>}} =
        enterprise_identity_logic:revoke_mapping_tx(C, Ctx, ?EXT_A2),
    {ok, [Mapped]} = enterprise_identity_logic:resolve_mappings_tx(C, Ctx, [?EXT_A1, ?EXT_A2]),
    ?assertEqual(?EXT_A1, maps:get(<<"external_user_id">>, Mapped)),
    %% 解除不会允许换绑；恢复只接受原账号。
    ?assertEqual(
        {error, {<<"resource_conflict">>, identity_already_mapped}},
        enterprise_identity_logic:bind_mapping_tx(C, Ctx, ?EXT_A2, ?H_A5)
    ),
    {ok, #{<<"status">> := <<"active">>}} =
        enterprise_identity_logic:bind_mapping_tx(C, Ctx, ?EXT_A2, ?H_A2),
    {ok, Found} = enterprise_identity_logic:resolve_mappings_tx(C, Ctx, [?EXT_A2]),
    ?assertEqual(?H_A2, maps:get(<<"user_id">>, hd(Found))),
    %% 撤销是软删：行仍在（status=removed）
    ?assertEqual(
        1,
        scalar(
            C,
            <<
                "SELECT COUNT(*) FROM enterprise_external_identity"
                " WHERE external_user_id = $1"
            >>,
            [?EXT_A2]
        )
    ),
    %% 撤销审计同事务落库（ibs_ 来源域以审计事件为准，不写 App 专属计量表）
    ?assertEqual(
        1,
        scalar(
            C,
            <<
                "SELECT COUNT(*) FROM enterprise_audit_event"
                " WHERE organization_id = $1 AND action = 'identity.mapping.revoked'"
                " AND detail->>'external_user_id' = $2"
            >>,
            [?ORG_A, ?EXT_A2]
        )
    ).

id_revoke_negatives(C, State) ->
    Ctx = ctx(State),
    %% 已撤销再撤（换 key）：不区分不存在/已撤销 -> resource_not_found
    {ok, _} = enterprise_identity_logic:revoke_mapping_tx(C, Ctx, ?EXT_A3),
    ?assertMatch(
        {error, {<<"resource_not_found">>, _}},
        enterprise_identity_logic:revoke_mapping_tx(C, Ctx, ?EXT_A3)
    ),
    ?assertMatch(
        {error, {<<"resource_not_found">>, _}},
        enterprise_identity_logic:revoke_mapping_tx(C, Ctx, <<"f02-ext-ghost">>)
    ),
    %% 参数矩阵
    ?assertMatch(
        {error, {<<"invalid_request">>, _}},
        enterprise_identity_logic:revoke_mapping_tx(C, Ctx, <<>>)
    ),
    ?assertMatch(
        {error, {<<"invalid_request">>, _}},
        enterprise_identity_logic:revoke_mapping_tx(C, Ctx, undefined)
    ),
    %% 跨 Org 的 external 不因撤销而泄露存在性（B 的映射在 A 视图不可见）
    ?assertMatch(
        {error, {<<"resource_not_found">>, _}},
        enterprise_identity_logic:revoke_mapping_tx(C, Ctx, ?EXT_B1)
    ).

%% @doc 受限 cursor directory：逐页遍历（page_size=2），终止性 + 无重复 +
%% 每页 <= page_size + 跨 App 不可见。
dir_walk(C, State) ->
    Ctx = ctx(State),
    {ok, P1} = enterprise_directory_logic:page_mappings_tx(C, Ctx, #{page_size => 2}),
    ?assertEqual(2, length(maps:get(<<"items">>, P1))),
    ?assertEqual(true, maps:get(<<"has_more">>, P1)),
    ?assertEqual(2, maps:get(<<"page_size">>, P1)),
    {Ids, Pages} =
        case maps:get(<<"next_cursor">>, P1) of
            null ->
                {[maps:get(<<"external_user_id">>, I) || I <- maps:get(<<"items">>, P1)], 1};
            Cur ->
                dir_walk_loop(
                    C,
                    Ctx,
                    Cur,
                    [
                        maps:get(<<"external_user_id">>, I)
                     || I <- maps:get(<<"items">>, P1)
                    ],
                    1
                )
        end,
    ?assert(length(Ids) >= 3),
    ?assert(Pages =< length(Ids)),
    %% 遍历结果与「本 (org, app) active 映射数」一致（不多不少、不重复）
    Expected = scalar(
        C,
        <<
            "SELECT COUNT(*) FROM enterprise_external_identity"
            " WHERE organization_id = $1 AND integration_system_id = $2 AND status = 'active'"
        >>,
        [?ORG_A, ?SYS_A]
    ),
    ?assertEqual(Expected, length(Ids)),
    ?assertEqual(Expected, length(lists:usort(Ids))).

dir_walk_loop(_C, _Ctx, null, Acc, Pages) ->
    {Acc, Pages};
dir_walk_loop(C, Ctx, Cursor, Acc, Pages) ->
    {ok, Page} = enterprise_directory_logic:page_mappings_tx(C, Ctx, #{
        cursor => Cursor, page_size => 2
    }),
    Items = maps:get(<<"items">>, Page),
    NewAcc = Acc ++ [maps:get(<<"external_user_id">>, I) || I <- Items],
    ?assert(lists:usort(NewAcc) =:= lists:sort(NewAcc)),
    case maps:get(<<"has_more">>, Page) of
        true -> dir_walk_loop(C, Ctx, maps:get(<<"next_cursor">>, Page), NewAcc, Pages + 1);
        false -> {NewAcc, Pages + 1}
    end.

%% @doc **无界导出负例**：page_size 超出上限一律拒绝（不静默截断、不 clamp 到上限）。
dir_over_cap(C, State) ->
    Ctx = ctx(State),
    Max = enterprise_directory_logic:max_page(),
    lists:foreach(
        fun(Bad) ->
            ?assertMatch(
                {error, {<<"invalid_request">>, _}},
                enterprise_directory_logic:page_mappings_tx(C, Ctx, #{page_size => Bad})
            ),
            ?assertMatch(
                {error, {<<"invalid_request">>, _}},
                enterprise_directory_logic:page_users_tx(C, Ctx, #{page_size => Bad})
            )
        end,
        [Max + 1, 1000, 100000, 0, -1]
    ),
    %% 边界值本身合法（上限内）
    ?assertMatch(
        {ok, #{<<"page_size">> := Max}},
        enterprise_directory_logic:page_mappings_tx(C, Ctx, #{page_size => Max})
    ),
    %% 缺省页大小恒有界
    {ok, Def} = enterprise_directory_logic:page_mappings_tx(C, Ctx, #{}),
    ?assertEqual(enterprise_directory_logic:default_page(), maps:get(<<"page_size">>, Def)),
    ?assert(length(maps:get(<<"items">>, Def)) =< enterprise_directory_logic:default_page()).

dir_bad_cursor(C, State) ->
    Ctx = ctx(State),
    lists:foreach(
        fun(Bad) ->
            ?assertMatch(
                {error, {<<"invalid_request">>, _}},
                enterprise_directory_logic:page_mappings_tx(C, Ctx, #{cursor => Bad})
            )
        end,
        [
            <<"not-base64!">>,
            <<"Zm9v">>,
            base64:encode(<<"mappings">>),
            base64:encode(<<"mappings:">>)
        ]
    ),
    %% 换页族复用：users 族游标喂给 mappings → 拒（游标不可跨族）
    {ok, Users} = enterprise_directory_logic:page_users_tx(C, Ctx, #{page_size => 1}),
    UserCursor =
        case maps:get(<<"next_cursor">>, Users) of
            null ->
                %% 成员不足一页时构造一个旧形态 users 游标（验签必拒，同样 400）
                base64:encode(<<"users:992011">>);
            Cur ->
                Cur
        end,
    ?assertMatch(
        {error, {<<"invalid_request">>, _}},
        enterprise_directory_logic:page_mappings_tx(C, Ctx, #{cursor => UserCursor})
    ),
    %% users 族游标里塞入非数字键 → 拒
    ?assertMatch(
        {error, {<<"invalid_request">>, _}},
        enterprise_directory_logic:page_users_tx(C, Ctx, #{
            cursor => base64:encode(<<"users:not-a-number">>)
        })
    ),
    %% ---- CP-CON-01：CURSOR-V2（§10.1）五类用例的真库侧增量 ----
    %% 真签 mappings 首页游标（fixture 有 4 条 active 映射，page_size=1 必 has_more）
    {ok, P1} = enterprise_directory_logic:page_mappings_tx(C, Ctx, #{page_size => 1}),
    RealCursor = maps:get(<<"next_cursor">>, P1),
    ?assert(is_binary(RealCursor), "has_more 页必须签发真签游标"),
    %% ② tampered：篡改 1 字节（payload 首字符——首字符 6 bit 恒为有效载荷位）
    [EncP, EncM] = binary:split(RealCursor, <<".">>, [global]),
    Tampered = <<(dir_flip_first(EncP))/binary, ".", EncM/binary>>,
    TamperedMac = <<EncP/binary, ".", (dir_flip_first(EncM))/binary>>,
    lists:foreach(
        fun(Bad) ->
            ?assertMatch(
                {error, {<<"invalid_request">>, _}},
                enterprise_directory_logic:page_mappings_tx(C, Ctx, #{cursor => Bad})
            )
        end,
        [Tampered, TamperedMac]
    ),
    %% ⑤ expired：issued_at 早于 24h 窗口的真签游标（同族同绑定，仅时间过期）
    Now = os:system_time(second),
    {ok, Key} = enterprise_cursor_v2:signing_key(),
    ExpiredPayload = #{
        <<"v">> => 2,
        <<"family">> => <<"identity_mappings">>,
        <<"organization_id">> => ?ORG_A,
        <<"source_kind">> => <<"integration_system">>,
        <<"source_id">> => ?SYS_A,
        <<"filter">> => #{},
        <<"sort_tuple">> => [<<"f02-ext-a1">>],
        <<"issued_at">> => Now - enterprise_cursor_v2:ttl_seconds() - 1
    },
    {ok, Expired} = enterprise_cursor_v2:sign(ExpiredPayload, Key),
    ?assertMatch(
        {error, {<<"invalid_request">>, _}},
        enterprise_directory_logic:page_mappings_tx(C, Ctx, #{cursor => Expired})
    ),
    %% ⑥ 旧 unsigned 形态（无 HMAC 段）：一律拒——无验签游标不得翻页。
    %%    （f02-ext-a1 是 fixture 里真实存在的 active 映射键，旧实现会放行。）
    lists:foreach(
        fun(Bad) ->
            ?assertMatch(
                {error, {<<"invalid_request">>, _}},
                enterprise_directory_logic:page_mappings_tx(C, Ctx, #{cursor => Bad})
            )
        end,
        [
            base64:encode(<<"mappings:f02-ext-a1">>),
            base64:encode(<<"users:992011">>)
        ]
    ),
    %% ⑦ 绑定：真签名但换 Org 的游标 → 拒（跨 Org 重放不构成越权）
    ForeignOrgPayload = #{
        <<"v">> => 2,
        <<"family">> => <<"identity_mappings">>,
        <<"organization_id">> => ?ORG_B,
        <<"source_kind">> => <<"integration_system">>,
        <<"source_id">> => ?SYS_A,
        <<"filter">> => #{},
        <<"sort_tuple">> => [<<"f02-ext-a1">>],
        <<"issued_at">> => Now
    },
    {ok, ForeignOrg} = enterprise_cursor_v2:sign(ForeignOrgPayload, Key),
    ?assertMatch(
        {error, {<<"invalid_request">>, _}},
        enterprise_directory_logic:page_mappings_tx(C, Ctx, #{cursor => ForeignOrg})
    ),
    %% ① valid 对照：真签真绑定的游标续页放行（真签游标链路非仅负例）
    ?assertMatch(
        {ok, #{<<"page_size">> := 1}},
        enterprise_directory_logic:page_mappings_tx(C, Ctx, #{
            cursor => RealCursor, page_size => 1
        })
    ).

%% 翻转 base64url 首字符（同 enterprise_cursor_v2_tests：避开尾字符低位
%% 填充比特可能无显著性的问题）。
dir_flip_first(Bin) ->
    Size = byte_size(Bin),
    Head = binary:part(Bin, 1, Size - 1),
    <<(dir_flip(binary:first(Bin))):8, Head/binary>>.

dir_flip(C) when C >= $a, C =< $y -> C + 1;
dir_flip($z) -> $a;
dir_flip(C) when C >= $A, C =< $Y -> C + 1;
dir_flip($Z) -> $A;
dir_flip(C) when C >= $0, C =< $8 -> C + 1;
dir_flip($9) -> $0;
dir_flip(C) -> C bxor 1.

%% @doc 仓储层硬闸（第二道防线）：即使调用方传 100000，也最多取 MAX_PAGE + 1 行
%% ——「无界导出」在任何调用路径上都不可能（LIMIT 恒生效）。
dir_repo_ceiling(C, State) ->
    OrgId = ?ORG_A,
    AppId = maps:get(app_a, State),
    {ok, HugeMapping} = enterprise_directory_repo:page_mappings_tx(
        C, OrgId, {integration_system, ?SYS_A}, undefined, 100000
    ),
    ?assert(length(HugeMapping) =< enterprise_directory_repo:max_page() + 1),
    {ok, HugeMembers} = enterprise_directory_repo:page_members_tx(
        C, OrgId, AppId, undefined, 100000
    ),
    ?assert(length(HugeMembers) =< enterprise_directory_repo:max_page() + 1),
    {ok, HugeWs} = enterprise_directory_repo:page_members_in_workspace_tx(
        C, OrgId, AppId, ?WS_A1, undefined, 100000
    ),
    ?assert(length(HugeWs) =< enterprise_directory_repo:max_page() + 1),
    %% 反证：库里确实有行（否则上面的「有界」可能只是空集造成的假绿）
    ?assert(length(HugeMembers) > 0),
    ?assert(length(HugeMapping) > 0).

dir_users(C, State) ->
    %% V2.1 D4：workspace 过滤走 require_workspace_tx（零 Grant 恒拒）——
    %% 先建 org 全域 Grant 再用真链路 ctx（与 handler 同形状）。
    Ctx = ctx(State),
    {ok, Page} = enterprise_directory_logic:page_users_tx(C, Ctx, #{page_size => 50}),
    Items = maps:get(<<"items">>, Page),
    ?assert(length(Items) > 0),
    %% 最小字段：恰好四个键，无 nickname/phone/email 等 PII
    lists:foreach(
        fun(I) ->
            ?assertEqual(
                [<<"external_user_id">>, <<"member_role">>, <<"member_status">>, <<"user_id">>],
                lists:sort(maps:keys(I))
            )
        end,
        Items
    ),
    %% 非 active Human（bot）不在目录里
    ?assertEqual(
        false,
        lists:member(?BOT_A, [maps:get(<<"user_id">>, I) || I <- Items])
    ),
    %% workspace 过滤：WS_A1 只含 H_A1/H_A2（H_A3 在 WS_A2）
    {ok, WsPage} = enterprise_directory_logic:page_users_tx(C, Ctx, #{
        page_size => 50, workspace_id => ?WS_A1
    }),
    WsUids = lists:sort([maps:get(<<"user_id">>, I) || I <- maps:get(<<"items">>, WsPage)]),
    ?assertEqual([?H_A1, ?H_A2], WsUids),
    %% mapping 命中：A1/A2 有 external（未映射成员返回 external_user_id=null）
    ?assertEqual(
        ?EXT_A1,
        proplists:get_value(
            ?H_A1,
            [
                {maps:get(<<"user_id">>, I), maps:get(<<"external_user_id">>, I)}
             || I <- maps:get(<<"items">>, WsPage)
            ]
        )
    ),
    %% 跨 Org workspace 过滤：V2.1 边界 fail-closed——require_workspace_tx 对
    %% 「W 不在本 Org 视图内」与「同 O 未覆盖」统一 organization_boundary_violation
    %% （与 bnd_ws_scope 对 WS_B1 的冻结断言同款；不回显目标是否存在）
    ?assertEqual(
        {error, {<<"organization_boundary_violation">>, resource_attribution}},
        enterprise_directory_logic:page_users_tx(C, Ctx, #{
            page_size => 50, workspace_id => ?WS_B1
        })
    ),
    %% workspace_id 非法
    ?assertMatch(
        {error, {<<"invalid_request">>, _}},
        enterprise_directory_logic:page_users_tx(C, Ctx, #{workspace_id => <<"nope">>})
    ).

%%%===================================================================
%%% ② 企业群
%%%===================================================================

grp_origin(C, State) ->
    Gid = create_group(C, State, ?WS_A1, [?EXT_A1, ?EXT_A2]),
    %% 系统来源不建 App 归属行（PRD §7.4）：origin 表零行，详情 origin=null。
    ?assertEqual(
        0,
        scalar(C, <<"SELECT COUNT(*) FROM enterprise_group_origin WHERE group_id = $1">>, [Gid])
    ),
    {ok, Detail} = enterprise_group_logic:group_detail_tx(C, ctx(State), Gid),
    ?assertEqual(null, maps:get(<<"origin">>, Detail)),
    ?assertEqual(2, maps:get(<<"member_count">>, Detail)),
    %% 建群审计带来源双键与业务摘要
    Audit = one(
        C,
        <<
            "SELECT detail::text AS detail FROM enterprise_audit_event"
            " WHERE action = 'group.created' AND resource_id = $1"
        >>,
        [Gid]
    ),
    ADetail = jsone:decode(maps:get(<<"detail">>, Audit)),
    ?assertEqual(<<"integration_system">>, maps:get(<<"source_kind">>, ADetail)),
    ?assertEqual(?SYS_A, maps:get(<<"source_id">>, ADetail)),
    ?assertEqual(?WS_A1, maps:get(<<"workspace_id">>, ADetail)),
    ?assertEqual(?H_A1, maps:get(<<"owner_user_id">>, ADetail)),
    ?assertEqual(2, maps:get(<<"member_count">>, ADetail)),
    %% 直接建群（无归属行）详情 origin=null；系统来源治理可归档（org 边界内）。
    Raw = ?WS_A1 + 90000,
    exec_params(
        C,
        <<
            "INSERT INTO \"group\" (id, type, join_limit, owner_uid, creator_uid, introduction,"
            " title, status, member_count, scope, workspace_id, created_at, updated_at)"
            " VALUES ($1, 2, 3, $2, $2, '', 'raw', 1, 1, 'workspace', $3, NOW(), NOW())"
        >>,
        [Raw, ?OWNER_A, ?WS_A1]
    ),
    {ok, RawDetail} = enterprise_group_logic:group_detail_tx(C, ctx(State), Raw),
    ?assertEqual(null, maps:get(<<"origin">>, RawDetail)),
    ?assertMatch(
        {ok, #{<<"archived">> := true}},
        enterprise_group_logic:archive_group_tx(C, ctx(State), Raw)
    ).

grp_detail_update(C, State) ->
    Ctx = ctx(State),
    Gid = create_group(C, State, ?WS_A1, [?EXT_A1, ?EXT_A2]),
    {ok, Detail} = enterprise_group_logic:group_detail_tx(C, Ctx, Gid),
    ?assertEqual(<<"f02 group"/utf8>>, maps:get(<<"title">>, Detail)),
    ?assertEqual(?H_A1, maps:get(<<"owner_user_id">>, Detail)),
    Members = maps:get(<<"members">>, Detail),
    ?assertEqual(2, length(Members)),
    ?assertEqual([?H_A1, ?H_A2], lists:sort([maps:get(<<"user_id">>, M) || M <- Members])),
    %% 部分更新：只给 title
    {ok, U1} = enterprise_group_logic:update_group_tx(C, Ctx, Gid, #{title => <<"renamed"/utf8>>}),
    ?assertEqual(<<"renamed"/utf8>>, maps:get(<<"title">>, U1)),
    ?assertEqual(<<>>, maps:get(<<"introduction">>, U1)),
    %% 只给 introduction
    {ok, U2} = enterprise_group_logic:update_group_tx(C, Ctx, Gid, #{
        introduction => <<"intro"/utf8>>
    }),
    ?assertEqual(<<"renamed"/utf8>>, maps:get(<<"title">>, U2)),
    ?assertEqual(<<"intro"/utf8>>, maps:get(<<"introduction">>, U2)),
    %% 空更新 / 非法 title
    ?assertMatch(
        {error, {<<"invalid_request">>, _}},
        enterprise_group_logic:update_group_tx(C, Ctx, Gid, #{})
    ),
    ?assertMatch(
        {error, {<<"invalid_request">>, _}},
        enterprise_group_logic:update_group_tx(C, Ctx, Gid, #{title => <<>>})
    ),
    %% 跨 Org / 不存在群：resource_not_found（不泄露存在性）
    ?assertMatch(
        {error, {<<"resource_not_found">>, _}},
        enterprise_group_logic:group_detail_tx(C, context_b(State), Gid)
    ),
    ?assertMatch(
        {error, {<<"resource_not_found">>, _}},
        enterprise_group_logic:update_group_tx(C, Ctx, 999999999, #{title => <<"x">>})
    ).

grp_roles(C, State) ->
    Ctx = ctx(State),
    Gid = create_group(C, State, ?WS_A1, [?EXT_A1, ?EXT_A2]),
    %% 合法角色：1 成员 / 2 嘉宾 / 3 管理员 / 5 副群主
    {ok, R} = enterprise_group_logic:set_member_roles_tx(C, Ctx, Gid, [
        #{external_user_id => ?EXT_A2, role => 3}
    ]),
    ?assertEqual(1, maps:get(<<"updated">>, R)),
    ?assertEqual(0, maps:get(<<"unchanged">>, R)),
    %% 幂等：同角色再设 -> unchanged
    {ok, R2} = enterprise_group_logic:set_member_roles_tx(C, Ctx, Gid, [
        #{external_user_id => ?EXT_A2, role => 3}
    ]),
    ?assertEqual(0, maps:get(<<"updated">>, R2)),
    ?assertEqual(1, maps:get(<<"unchanged">>, R2)),
    %% 负例：群主角色不可经 OA 分配（4）；0 未定义非法；表外值非法
    ?assertMatch(
        {error, {<<"invalid_request">>, _}},
        enterprise_group_logic:set_member_roles_tx(C, Ctx, Gid, [
            #{external_user_id => ?EXT_A2, role => 4}
        ])
    ),
    ?assertMatch(
        {error, {<<"invalid_request">>, _}},
        enterprise_group_logic:set_member_roles_tx(C, Ctx, Gid, [
            #{external_user_id => ?EXT_A2, role => 0}
        ])
    ),
    ?assertMatch(
        {error, {<<"invalid_request">>, _}},
        enterprise_group_logic:set_member_roles_tx(C, Ctx, Gid, [
            #{external_user_id => ?EXT_A2, role => 6}
        ])
    ),
    %% 不可改群主（owner_uid）的角色
    ?assertMatch(
        {error, {<<"invalid_request">>, _}},
        enterprise_group_logic:set_member_roles_tx(C, Ctx, Gid, [
            #{external_user_id => ?EXT_A1, role => 1}
        ])
    ),
    %% 未映射 / 非群成员
    ?assertMatch(
        {error, {<<"identity_not_mapped">>, _}},
        enterprise_group_logic:set_member_roles_tx(C, Ctx, Gid, [
            #{external_user_id => <<"f02-ext-ghost">>, role => 1}
        ])
    ),
    ?assertMatch(
        {error, {<<"invalid_request">>, _}},
        enterprise_group_logic:set_member_roles_tx(C, Ctx, Gid, [
            #{external_user_id => ?EXT_A4, role => 1}
        ])
    ),
    %% 形态非法
    ?assertMatch(
        {error, {<<"invalid_request">>, _}},
        enterprise_group_logic:set_member_roles_tx(C, Ctx, Gid, [])
    ),
    ?assertMatch(
        {error, {<<"invalid_request">>, _}},
        enterprise_group_logic:set_member_roles_tx(C, Ctx, Gid, [#{role => 1}])
    ).

grp_archive(C, State) ->
    Ctx = ctx(State),
    Gid = create_group(C, State, ?WS_A1, [?EXT_A1, ?EXT_A2]),
    {ok, A1} = enterprise_group_logic:archive_group_tx(C, Ctx, Gid),
    ?assertMatch(#{<<"archived">> := true, <<"already">> := false}, A1),
    %% 群状态 0（禁用）；系统来源不建归属行（无 origin 行可归档）
    ?assertEqual(0, scalar(C, <<"SELECT status FROM \"group\" WHERE id = $1">>, [Gid])),
    ?assertEqual(
        0,
        scalar(C, <<"SELECT COUNT(*) FROM enterprise_group_origin WHERE group_id = $1">>, [Gid])
    ),
    %% 归档后：详情/成员增删/角色/消息发送全部 fail-closed（resource_not_found）
    ?assertMatch(
        {error, {<<"resource_not_found">>, _}},
        enterprise_group_logic:group_detail_tx(C, Ctx, Gid)
    ),
    ?assertMatch(
        {error, {<<"resource_not_found">>, _}},
        enterprise_group_logic:add_members_tx(C, Ctx, Gid, [?EXT_A3])
    ),
    ?assertMatch(
        {error, {<<"resource_not_found">>, _}},
        enterprise_group_logic:set_member_roles_tx(C, Ctx, Gid, [
            #{external_user_id => ?EXT_A2, role => 3}
        ])
    ),
    %% 幂等重复归档
    {ok, A2} = enterprise_group_logic:archive_group_tx(C, Ctx, Gid),
    ?assertEqual(true, maps:get(<<"already">>, A2)),
    %% 跨 Org / 不存在
    ?assertMatch(
        {error, {<<"resource_not_found">>, _}},
        enterprise_group_logic:archive_group_tx(C, context_b(State), Gid)
    ),
    %% 他人归属：B 造一个群归属本 app 之外（用 B 的 app 建群于 WS_B1），
    %% A 视角不可见 -> resource_not_found（跨租户不泄露）
    GidB = create_group_b(C, State),
    ?assertMatch(
        {error, {<<"resource_not_found">>, _}},
        enterprise_group_logic:archive_group_tx(C, Ctx, GidB)
    ).

create_group_b(C, State) ->
    {ok, Result} = enterprise_group_logic:create_group_tx(C, context_b(State), #{
        workspace_id => ?WS_B1,
        title => <<"f02 group b"/utf8>>,
        members => [?EXT_B1],
        owner_external_user_id => ?EXT_B1
    }),
    maps:get(<<"group_id">>, Result).

%% @doc 归属/治理行的 DB 层不变量（绕过应用层直写）：DELETE 拒绝、归档单向、
%% 跨 Org 复合 FK 拒绝。
grp_origin_db(C, State) ->
    Gid = create_group(C, State, ?WS_A1, [?EXT_A1]),
    %% 历史 App 归属行直写（系统来源不建 origin 行）：测试 DB 层不变量本身。
    ok = exec_params(
        C,
        <<
            "INSERT INTO enterprise_group_origin"
            " (group_id, organization_id, application_id, workspace_id)"
            " VALUES ($1, $2, $3, $4)"
        >>,
        [Gid, ?ORG_A, maps:get(app_a, State), ?WS_A1]
    ),
    ?assertEqual(
        <<"23514">>,
        rejected_code(
            C,
            <<"DELETE FROM enterprise_group_origin WHERE group_id = $1">>,
            [Gid]
        )
    ),
    ?assertEqual(
        <<"23514">>,
        rejected_code(
            C,
            <<"UPDATE enterprise_group_origin SET organization_id = $2 WHERE group_id = $1">>,
            [Gid, ?ORG_B]
        )
    ),
    %% 归档后不可回退
    exec_params(
        C,
        <<
            "UPDATE enterprise_group_origin SET status = 'archived', archived_at = NOW()"
            " WHERE group_id = $1"
        >>,
        [Gid]
    ),
    ?assertEqual(
        <<"23514">>,
        rejected_code(
            C,
            <<
                "UPDATE enterprise_group_origin SET status = 'active', archived_at = NULL"
                " WHERE group_id = $1"
            >>,
            [Gid]
        )
    ),
    %% CHECK：status=archived 必须带 archived_at；缺一即拒
    ?assertEqual(
        <<"23514">>,
        rejected_code(
            C,
            <<
                "UPDATE enterprise_group_origin SET status = 'archived', archived_at = NULL"
                " WHERE group_id = $1"
            >>,
            [Gid]
        )
    ).

grp_cross_org(C, State) ->
    Ctx = ctx(State),
    %% 跨 Org workspace 建群 -> resource_not_found
    ?assertMatch(
        {error, {<<"resource_not_found">>, _}},
        enterprise_group_logic:create_group_tx(C, Ctx, #{
            workspace_id => ?WS_B1,
            title => <<"cross"/utf8>>,
            members => [?EXT_A1]
        })
    ),
    %% 个人群不可被 OA 管理（scope='' 的群）
    Personal = ?WS_A1 + 80000,
    exec_params(
        C,
        <<
            "INSERT INTO \"group\" (id, type, join_limit, owner_uid, creator_uid, introduction,"
            " title, status, member_count, scope, created_at, updated_at)"
            " VALUES ($1, 1, 1, $2, $2, '', 'personal', 1, 1, 'personal', NOW(), NOW())"
        >>,
        [Personal, ?OWNER_A]
    ),
    ?assertMatch(
        {error, {<<"resource_not_found">>, _}},
        enterprise_group_logic:add_members_tx(C, Ctx, Personal, [?EXT_A1])
    ),
    ?assertMatch(
        {error, {<<"resource_not_found">>, _}},
        enterprise_group_logic:group_detail_tx(C, Ctx, Personal)
    ),
    %% T05（合同 v1.4，AC-G1-1）：本 org 的 mapped human 不是该 workspace 成员时，
    %% 建群同事务自动补齐 workspace_member(role=member, status=active) 并创建成功
    %% ——不再拒 not_workspace_members；入群后「群成员 ⊆ 工作区成员」仍成立。
    {ok, #{<<"group_id">> := Ws2Gid, <<"workspace_id">> := ?WS_A2}} =
        enterprise_group_logic:create_group_tx(C, Ctx, #{
            workspace_id => ?WS_A2,
            title => <<"ws2"/utf8>>,
            members => [?EXT_A1]
        }),
    ?assert(is_integer(Ws2Gid) andalso Ws2Gid > 0),
    Backfilled = one(
        C,
        <<"SELECT role, status FROM workspace_member WHERE workspace_id = $1 AND user_id = $2">>,
        [?WS_A2, ?H_A1]
    ),
    ?assertEqual(<<"member">>, maps:get(<<"role">>, Backfilled)),
    ?assertEqual(<<"active">>, maps:get(<<"status">>, Backfilled)).

%%%===================================================================
%%% ③ 企业附件
%%%===================================================================

asset_policy(C, State) ->
    OrgId = ?ORG_A,
    AppId = maps:get(app_a, State),
    Ctx = ctx(State),
    %% 策略：只允许 pdf，且上限 = 全局的一半（严格收紧，可区分是策略拒绝
    %% 而非全局上限拒绝）
    Global = elib_oss:max_file_size(),
    AppCap = Global div 2,
    ?assert(AppCap > 1),
    ok = enterprise_application_repo:update_content_policy_tx(
        C, OrgId, AppId, [<<"application/pdf">>], AppCap
    ),
    %% R04 契约：ibs_ 系统 Ctx 不绑定 application 内容策略
    %% （content_policy_tx 对 integration_system 恒空策略）；应用策略行仍只
    %% 作用于 application 面。系统 presign 只受全局白名单/上限约束：
    %%   * pdf（全局白名单内）→ 通过，且 V5 会话不含 put_url；
    %%   * png（同样在全局白名单内）→ 不再被应用策略拒（证明策略不越域）；
    %%   * 超全局上限 → invalid_request（预检拒绝）。
    {ok, P1} = enterprise_asset_logic:presign_tx(C, Ctx, #{
        file_name => <<"a.pdf">>,
        mime_type => <<"application/pdf">>,
        size_bytes => 100,
        client_upload_id => <<"0f0e0d0c-0b0a-4978-8765-432109876510">>
    }),
    ?assertMatch(#{<<"object_key">> := _, <<"client_upload_id">> := _}, P1),
    ?assertNot(maps:is_key(<<"put_url">>, P1)),
    ?assert(is_binary(maps:get(<<"object_key">>, P1))),
    %% 应用策略对系统 presign 不生效（png 在全局白名单内 → 通过）
    ?assertMatch(
        {ok, #{<<"object_key">> := _}},
        enterprise_asset_logic:presign_tx(C, Ctx, #{
            file_name => <<"a.png">>,
            mime_type => <<"image/png">>,
            size_bytes => 100,
            client_upload_id => <<"0f0e0d0c-0b0a-4978-8765-432109876511">>
        })
    ),
    %% presign：超过全局上限拒（预检拒绝，证明全局硬上限仍生效）
    ?assert(AppCap + 1 =< Global),
    ?assertMatch(
        {error, {<<"invalid_request">>, _}},
        enterprise_asset_logic:presign_tx(C, Ctx, #{
            file_name => <<"a.pdf">>,
            mime_type => <<"application/pdf">>,
            size_bytes => Global + 1,
            client_upload_id => <<"0f0e0d0c-0b0a-4978-8765-432109876512">>
        })
    ),
    ?assertMatch(
        {ok, #{<<"object_key">> := _}},
        enterprise_asset_logic:presign_tx(C, Ctx, #{
            file_name => <<"a.pdf">>,
            mime_type => <<"application/pdf">>,
            size_bytes => Global,
            client_upload_id => <<"0f0e0d0c-0b0a-4978-8765-432109876513">>
        })
    ),
    %% 策略元素级守卫（DB）：通配/重复/形态非法/非法上限（各自 savepoint）
    lists:foreach(
        fun({Mimes, Max}) ->
            ?assertEqual(
                {error, invalid_policy},
                in_savepoint(C, fun() ->
                    enterprise_application_repo:update_content_policy_tx(
                        C, OrgId, AppId, Mimes, Max
                    )
                end)
            )
        end,
        [
            {[<<"*/*">>], undefined},
            {[<<"application/pdf">>, <<"application/pdf">>], undefined},
            {[<<"notamime">>], undefined},
            {[<<"application/pdf">>], 0}
        ]
    ),
    %% R04 契约：系统 Ctx 不读应用内容策略；legacy（非 V5）pending 行
    %% confirm 走 confirm_head 路径——HEAD 类型在全局白名单内即转正，
    %% 且全程不得触发对象删除（delete_object 零调用）。
    ObjectKey =
        enterprise_asset_repo:build_object_key(
            integration_system, ?ORG_A, maps:get(source_id, Ctx), <<"historical.pdf">>
        ),
    _ = enterprise_asset_repo:pending_add_tx(
        C, ObjectKey, elib_oss:get_bucket(<<"enterprise">>), <<"enterprise">>
    ),
    with_oss(
        [
            {head_object, 2, fun(_B, _K) ->
                {ok, #{size => 100, content_type => <<"image/gif">>}}
            end},
            {delete_object, 2, fun(_B, _K) -> ok end}
        ],
        fun() ->
            ?assertMatch(
                {ok, #{<<"file_id">> := _, <<"mime_type">> := <<"image/gif">>}},
                enterprise_asset_logic:confirm_tx(C, Ctx, #{object_key => ObjectKey})
            ),
            ?assertEqual(0, meck:num_calls(elib_oss, delete_object, 2)),
            ?assertEqual(
                0,
                scalar(
                    C,
                    <<"SELECT count(*) AS value FROM attachment_object_deletion WHERE path=$1">>,
                    [ObjectKey]
                )
            )
        end
    ),
    %% 策略读取：不存在的 app -> not_found（logic 层归一 fail-closed）
    ?assertEqual({error, not_found}, enterprise_application_repo:policy_tx(C, ?ORG_A, 999999999)),
    %% R04：系统 Ctx 内容策略为恒定空策略（不查应用行，应用行不存在也稳定）
    ?assertEqual(
        {ok, #{allowed_mime_types => [], max_file_size_bytes => undefined}},
        enterprise_asset_retention_logic:content_policy_tx(
            C,
            #{organization_id => ?ORG_A, source_kind => integration_system, source_id => 999999999},
            #{}
        )
    ),
    ok.

asset_limit_test() ->
    ?_test(begin
        Global = elib_oss:max_file_size(),
        %% 应用值小于全局：生效值 = 应用值（收紧）
        ?assertEqual(
            1024,
            enterprise_asset_retention_logic:effective_max_bytes(
                #{max_file_size_bytes => 1024}, undefined
            )
        ),
        %% 应用值大于全局：生效值 = 全局（**不放大**）
        ?assertEqual(
            Global,
            enterprise_asset_retention_logic:effective_max_bytes(
                #{max_file_size_bytes => Global * 10}, undefined
            )
        ),
        %% 未配置：生效值 = 全局
        ?assertEqual(
            Global,
            enterprise_asset_retention_logic:effective_max_bytes(
                #{max_file_size_bytes => undefined}, undefined
            )
        ),
        %% 空 allowlist = 沿用全局白名单；非空 = 逐字精确匹配（无通配）
        ?assert(
            enterprise_asset_retention_logic:mime_allowed(
                #{allowed_mime_types => []}, <<"image/png">>
            )
        ),
        ?assertNot(
            enterprise_asset_retention_logic:mime_allowed(
                #{allowed_mime_types => [<<"application/pdf">>]}, <<"image/png">>
            )
        ),
        ?assertNot(
            enterprise_asset_retention_logic:mime_allowed(
                #{allowed_mime_types => [<<"application/pdf">>]}, <<"application/pdf+x">>
            )
        )
    end).

asset_retention(C, State) ->
    OrgId = ?ORG_A,
    AppId = maps:get(app_a, State),
    Ctx = ctx(State),
    ObjectKey = <<"eoa/992101/1/20260922/file_full02/a.pdf">>,
    AttId = insert_attachment_row(C, State, ObjectKey),
    %% 治理行：默认留存登记（未到期）
    ok = enterprise_asset_retention_logic:register_retention_tx(
        C, {AttId, OrgId, integration_system, maps:get(source_id, ctx(State))}
    ),
    ?assertEqual(
        <<"live">>,
        scalar(
            C,
            <<"SELECT purge_state FROM enterprise_attachment_retention WHERE attachment_id = $1">>,
            [AttId]
        )
    ),
    ?assertEqual(
        false,
        element(2, enterprise_attachment_retention_repo:is_purgeable_tx(C, AttId))
    ),
    %% 法务 hold
    {ok, H} = enterprise_asset_retention_logic:governance_tx(C, Ctx, #{
        op => <<"hold">>, object_key => ObjectKey, reason => <<"litigation"/utf8>>
    }),
    ?assertEqual(true, maps:get(<<"held">>, H)),
    ?assertEqual(<<"held">>, maps:get(<<"hold_state">>, H)),
    %% ① hold 生效中 purge 被拒（DB 触发器，归一 invalid_request）
    ?assertMatch(
        {error, {<<"invalid_request">>, _}},
        enterprise_asset_retention_logic:governance_tx(C, Ctx, #{
            op => <<"purge">>, object_key => ObjectKey
        })
    ),
    %% ② 释放 hold 后：留存窗口未到 -> purge 仍拒
    {ok, _} = enterprise_asset_retention_logic:governance_tx(C, Ctx, #{
        op => <<"release_hold">>, object_key => ObjectKey
    }),
    ?assertMatch(
        {error, {<<"invalid_request">>, _}},
        enterprise_asset_retention_logic:governance_tx(C, Ctx, #{
            op => <<"purge">>, object_key => ObjectKey
        })
    ),
    %% 未持有时再 release 拒
    ?assertMatch(
        {error, {<<"invalid_request">>, _}},
        enterprise_asset_retention_logic:governance_tx(C, Ctx, #{
            op => <<"release_hold">>, object_key => ObjectKey
        })
    ),
    %% ③ 延长留存（合法延长）后仍不可 purge
    {ok, Ext} = enterprise_asset_retention_logic:governance_tx(C, Ctx, #{
        op => <<"set_retention">>, object_key => ObjectKey, retention_days => 400
    }),
    ?assertEqual(400, maps:get(<<"retention_days">>, Ext)),
    ?assertMatch(
        {error, {<<"invalid_request">>, _}},
        enterprise_asset_retention_logic:governance_tx(C, Ctx, #{
            op => <<"purge">>, object_key => ObjectKey
        })
    ),
    %% ④ 留存窗口参数校验（0 / 超上限一律拒）
    ?assertMatch(
        {error, {<<"invalid_request">>, _}},
        enterprise_asset_retention_logic:governance_tx(C, Ctx, #{
            op => <<"set_retention">>, object_key => ObjectKey, retention_days => 0
        })
    ),
    ?assertMatch(
        {error, {<<"invalid_request">>, _}},
        enterprise_asset_retention_logic:governance_tx(C, Ctx, #{
            op => <<"set_retention">>, object_key => ObjectKey, retention_days => 99999
        })
    ),
    %% ⑤ 第二个附件：留存已到期（直写治理行，避开「只可延长」守卫）-> purge 成功
    DueKey = <<"eoa/992101/1/20260922/file_full02_due/b.pdf">>,
    DueAtt = insert_attachment_row(C, State, DueKey),
    ok = exec_params(
        C,
        <<
            "INSERT INTO enterprise_attachment_retention"
            " (attachment_id, organization_id, application_id, retention_until)"
            " VALUES ($1, $2, $3, NOW() - interval '1 hour')"
        >>,
        [DueAtt, OrgId, AppId]
    ),
    ?assertEqual(true, element(2, enterprise_attachment_retention_repo:is_purgeable_tx(C, DueAtt))),
    %% W4-01 入口收口：purge 不再直接删字节——同事务置治理终态后发删除
    %% 意图（迁移 185：EAR purged 终态即资格权威），字节由 Worker 删
    {ok, Purged} = enterprise_asset_retention_logic:governance_tx(C, Ctx, #{
        op => <<"purge">>, object_key => DueKey
    }),
    ?assertEqual(true, maps:get(<<"purged">>, Purged)),
    ?assertEqual(
        1,
        scalar(
            C,
            <<
                "SELECT COUNT(*) FROM attachment_object_deletion"
                " WHERE path = $1 AND job_state = 'ready'"
            >>,
            [DueKey]
        )
    ),
    ?assertEqual(
        <<"delete_intent">>,
        scalar(
            C,
            <<"SELECT lifecycle_state FROM attachment WHERE id = $1">>,
            [DueAtt]
        )
    ),
    ?assertEqual(
        true,
        scalar(
            C,
            <<
                "SELECT purged_at IS NOT NULL FROM enterprise_attachment_retention"
                " WHERE attachment_id = $1"
            >>,
            [DueAtt]
        )
    ),
    %% ⑥ 重复 purge：already_purged；purged 终态上不可再 hold
    ?assertMatch(
        {error, {<<"invalid_request">>, _}},
        enterprise_asset_retention_logic:governance_tx(C, Ctx, #{
            op => <<"purge">>, object_key => DueKey
        })
    ),
    ?assertMatch(
        {error, {<<"invalid_request">>, _}},
        enterprise_asset_retention_logic:governance_tx(C, Ctx, #{
            op => <<"hold">>, object_key => DueKey, reason => <<"late"/utf8>>
        })
    ),
    %% ⑦ 跨 org/app 的 object_key 不可治理（不泄露存在性）
    ?assertMatch(
        {error, {<<"resource_not_found">>, _}},
        enterprise_asset_retention_logic:governance_tx(C, context_b(State), #{
            op => <<"hold">>, object_key => ObjectKey, reason => <<"x"/utf8>>
        })
    ),
    %% ⑧ op 非法 / 缺 object_key / hold 缺 reason
    ?assertMatch(
        {error, {<<"invalid_request">>, _}},
        enterprise_asset_retention_logic:governance_tx(C, Ctx, #{
            op => <<"bogus">>, object_key => ObjectKey
        })
    ),
    ?assertMatch(
        {error, {<<"invalid_request">>, _}},
        enterprise_asset_retention_logic:governance_tx(C, Ctx, #{op => <<"hold">>})
    ),
    ?assertMatch(
        {error, {<<"invalid_request">>, _}},
        enterprise_asset_retention_logic:governance_tx(C, Ctx, #{
            op => <<"hold">>, object_key => ObjectKey, reason => <<>>
        })
    ).

%% @doc retention/hold/purge 的 **DB 层**不变量（绕过应用层直写，证明不是
%% 「只有应用层说不行」）。
asset_retention_db(C, State) ->
    OrgId = ?ORG_A,
    AppId = maps:get(app_a, State),
    ObjectKey = <<"eoa/992101/1/20260922/file_full02_db/a.pdf">>,
    AttId = insert_attachment_row(C, State, ObjectKey),
    ok = exec_params(
        C,
        <<
            "INSERT INTO enterprise_attachment_retention"
            " (attachment_id, organization_id, application_id, retention_until, hold_state,"
            "  hold_reason, hold_set_at, purge_state)"
            " VALUES ($1, $2, $3, NOW() + interval '1 day', 'held', 'hold', NOW(), 'live')"
        >>,
        [AttId, OrgId, AppId]
    ),
    %% ① hold 生效中 purge -> 23514
    ?assertEqual(
        <<"23514">>,
        rejected_code(
            C,
            <<
                "UPDATE enterprise_attachment_retention SET purge_state = 'purged', purged_at = NOW()"
                " WHERE attachment_id = $1"
            >>,
            [AttId]
        )
    ),
    ok = exec_params(
        C,
        <<
            "UPDATE enterprise_attachment_retention SET hold_state = 'none', hold_reason = NULL,"
            " hold_set_at = NULL WHERE attachment_id = $1"
        >>,
        [AttId]
    ),
    %% ② 留存未到期 purge -> 23514
    ?assertEqual(
        <<"23514">>,
        rejected_code(
            C,
            <<
                "UPDATE enterprise_attachment_retention SET purge_state = 'purged', purged_at = NOW()"
                " WHERE attachment_id = $1"
            >>,
            [AttId]
        )
    ),
    %% ③ 留存只可延长 -> 缩短 23514
    ?assertEqual(
        <<"23514">>,
        rejected_code(
            C,
            <<
                "UPDATE enterprise_attachment_retention SET retention_until = NOW()"
                " WHERE attachment_id = $1"
            >>,
            [AttId]
        )
    ),
    %% ④ 治理行禁删
    ?assertEqual(
        <<"23514">>,
        rejected_code(
            C,
            <<"DELETE FROM enterprise_attachment_retention WHERE attachment_id = $1">>,
            [AttId]
        )
    ),
    %% ⑤ hold 一致性 CHECK（held 必须带 reason/时间）
    ?assertEqual(
        <<"23514">>,
        rejected_code(
            C,
            <<
                "UPDATE enterprise_attachment_retention SET hold_state = 'held'"
                " WHERE attachment_id = $1"
            >>,
            [AttId]
        )
    ),
    %% ⑥ 跨 Org 复合 FK（换一个「尚无治理行」的 attachment_id，避免先撞 PK）
    OtherAtt = AttId + 1,
    ?assertEqual(
        <<"23503">>,
        rejected_code(
            C,
            <<
                "INSERT INTO enterprise_attachment_retention"
                " (attachment_id, organization_id, application_id, retention_until)"
                " VALUES ($1, $2, $3, NOW())"
            >>,
            [OtherAtt, 999999, AppId]
        )
    ),
    %% ⑦ 到期后允许 purge（正例，证明前面的红不是恒红；另起一行——留存只可延长，
    %% 第一行不可再缩短，故用「登记即到期」的第二行做正例）
    DueAtt = OtherAtt + 1,
    DueKey = <<"eoa/992101/1/20260922/file_full02_db_due/b.pdf">>,
    DueKey = DueKey,
    _ = insert_attachment_row_at(C, State, DueKey, DueAtt),
    ok = exec_params(
        C,
        <<
            "INSERT INTO enterprise_attachment_retention"
            " (attachment_id, organization_id, application_id, retention_until)"
            " VALUES ($1, $2, $3, NOW() - interval '1 hour')"
        >>,
        [DueAtt, OrgId, AppId]
    ),
    ok = exec_params(
        C,
        <<
            "UPDATE enterprise_attachment_retention SET purge_state = 'purged', purged_at = NOW()"
            " WHERE attachment_id = $1"
        >>,
        [DueAtt]
    ),
    ?assertEqual(
        <<"purged">>,
        scalar(
            C,
            <<"SELECT purge_state FROM enterprise_attachment_retention WHERE attachment_id = $1">>,
            [DueAtt]
        )
    ),
    %% ⑧ purged 终态不可回退
    ?assertEqual(
        <<"23514">>,
        rejected_code(
            C,
            <<
                "UPDATE enterprise_attachment_retention SET purge_state = 'live', purged_at = NULL"
                " WHERE attachment_id = $1"
            >>,
            [DueAtt]
        )
    ).

%% @doc confirm 与留存登记同事务原子：attachment 行 + 治理行 + 计量同时落库。
asset_confirm(C, State) ->
    Ctx = ctx(State),
    FileName = <<"atomic.pdf">>,
    %% Historical confirmation fixture; real V5 two-driver confirmation has its own suite.
    ObjectKey = enterprise_asset_repo:build_object_key(
        integration_system,
        maps:get(organization_id, Ctx),
        maps:get(source_id, Ctx),
        FileName
    ),
    {ok, inserted} = enterprise_asset_repo:pending_add_tx(
        C,
        ObjectKey,
        elib_oss:get_bucket(<<"enterprise">>),
        <<"enterprise">>
    ),
    with_oss(
        [
            {head_object, 2, fun(_B, _K) ->
                {ok, #{size => 2048, content_type => <<"application/pdf">>}}
            end}
        ],
        fun() ->
            {ok, Confirmed} = enterprise_asset_logic:confirm_tx(C, Ctx, #{
                object_key => ObjectKey
            }),
            AttId = maps:get(<<"file_id">>, Confirmed),
            ?assertEqual(2048, maps:get(<<"size">>, Confirmed)),
            %% 治理行与附件行同时存在
            ?assertEqual(
                1,
                scalar(
                    C,
                    <<
                        "SELECT COUNT(*) FROM enterprise_attachment_retention"
                        " WHERE attachment_id = $1 AND purge_state = 'live'"
                    >>,
                    [AttId]
                )
            ),
            ?assertEqual(
                <<"enterprise">>,
                scalar(C, <<"SELECT scope FROM attachment WHERE id = $1">>, [AttId])
            ),
            %% 聚合计量 +1（不含正文）
            %% 确认审计同事务落库（ibs_ 来源域以审计事件为准，不写 App 专属计量表）
            ?assertEqual(
                1,
                scalar(
                    C,
                    <<
                        "SELECT COUNT(*) FROM enterprise_audit_event"
                        " WHERE organization_id = $1 AND action = 'file.confirmed'"
                        " AND resource_id = $2"
                    >>,
                    [?ORG_A, AttId]
                )
            )
        end
    ).

%% @doc message 与附件原子绑定：引用未 confirm 的对象 -> 全体回滚
%% （msg / origin / audit 三表皆无痕迹）。
msg_file_binding(C, State) ->
    Ctx = ctx(State),
    Input = #{
        sender_mode => <<"human">>,
        sender_user_id => ?EXT_A1,
        recipient_user_id => ?EXT_A2,
        msg_type => <<"file">>,
        object_key => <<"eoa/992101/1/20990101/never/file.pdf">>
    },
    ?assertMatch(
        {error, {<<"resource_not_found">>, _}},
        enterprise_message_logic:direct_tx(C, Ctx, Input)
    ),
    ?assertEqual(
        0,
        scalar(
            C,
            <<"SELECT COUNT(*) FROM enterprise_message_origin WHERE organization_id = $1">>,
            [?ORG_A]
        )
    ),
    %% 已 confirm 的文件：msg + origin + audit 同事务落库，且 payload.file 与
    %% attachment 行一致（原子绑定正例）。
    ObjectKey = <<"eoa/992101/1/20260922/file_full02_bind/b.pdf">>,
    AttId = insert_attachment_row(C, State, ObjectKey),
    ok = enterprise_asset_retention_logic:register_retention_tx(
        C, {AttId, ?ORG_A, integration_system, maps:get(source_id, ctx(State))}
    ),
    {ok, Result} = enterprise_message_logic:direct_tx(
        C, Ctx, Input#{object_key => ObjectKey}
    ),
    MsgId = maps:get(<<"msg_id">>, Result),
    Payload = jsone:decode(
        scalar(C, <<"SELECT payload FROM msg_c2c WHERE msg_id = $1">>, [MsgId])
    ),
    ?assertEqual(AttId, maps:get(<<"file_id">>, maps:get(<<"file">>, Payload))),
    ?assertEqual(
        1,
        scalar(
            C,
            <<"SELECT COUNT(*) FROM enterprise_message_origin WHERE msg_id = $1">>,
            [MsgId]
        )
    ).

%%%===================================================================
%%% ④ 企业托管消息 origin
%%%===================================================================

msg_origin(C, State) ->
    Ctx = ctx(State),
    %% direct + human sender
    {ok, D} = enterprise_message_logic:direct_tx(C, Ctx, #{
        sender_mode => <<"human">>,
        sender_user_id => ?EXT_A1,
        recipient_user_id => ?EXT_A2,
        msg_type => <<"text">>,
        content => <<"hi"/utf8>>
    }),
    MsgId = maps:get(<<"msg_id">>, D),
    Origin = one(
        C,
        <<
            "SELECT conversation_kind, organization_id, application_id, integration_system_id,"
            " origin_kind, sender_kind, sender_user_id, non_e2ee"
            " FROM enterprise_message_origin WHERE msg_id = $1"
        >>,
        [MsgId]
    ),
    %% 双痕迹：系统来源 origin（integration_system）+ Human sender 同时存在
    ?assertEqual(<<"direct">>, maps:get(<<"conversation_kind">>, Origin)),
    ?assertEqual(?ORG_A, maps:get(<<"organization_id">>, Origin)),
    ?assertEqual(null, maps:get(<<"application_id">>, Origin)),
    ?assertEqual(?SYS_A, maps:get(<<"integration_system_id">>, Origin)),
    ?assertEqual(<<"integration_system">>, maps:get(<<"origin_kind">>, Origin)),
    ?assertEqual(<<"human">>, maps:get(<<"sender_kind">>, Origin)),
    ?assertEqual(?H_A1, maps:get(<<"sender_user_id">>, Origin)),
    ?assertEqual(true, maps:get(<<"non_e2ee">>, Origin)),
    %% 消息主体非 E2EE + 审计 detail 来源归因
    ?assertEqual(
        null,
        scalar(C, <<"SELECT e2ee FROM msg_c2c WHERE msg_id = $1">>, [MsgId])
    ),
    AuditDetail = jsone:decode(
        scalar(
            C,
            <<
                "SELECT detail::text FROM enterprise_audit_event"
                " WHERE action = 'message.enterprise.accepted' AND detail->>'msg_id' = $1"
            >>,
            [MsgId]
        )
    ),
    ?assertEqual(<<"integration_system">>, maps:get(<<"origin_kind">>, AuditDetail)),
    ?assertEqual(null, maps:get(<<"origin_application_id">>, AuditDetail)),
    ?assertEqual(?SYS_A, maps:get(<<"integration_system_id">>, AuditDetail)),
    ?assertEqual(?H_A1, maps:get(<<"sender_user_id">>, AuditDetail)),
    ?assertEqual(<<"human">>, maps:get(<<"sender_kind">>, AuditDetail)),
    %% group + human sender
    Gid = create_group(C, State, ?WS_A1, [?EXT_A1, ?EXT_A2]),
    {ok, G} = enterprise_message_logic:group_tx(C, Ctx, Gid, #{
        sender_mode => <<"human">>,
        sender_user_id => ?EXT_A2,
        msg_type => <<"text">>,
        content => <<"group hi"/utf8>>
    }),
    GMsgId = maps:get(<<"msg_id">>, G),
    GOrigin = one(
        C,
        <<
            "SELECT conversation_kind, application_id, integration_system_id, origin_kind,"
            " sender_kind, sender_user_id FROM enterprise_message_origin WHERE msg_id = $1"
        >>,
        [GMsgId]
    ),
    ?assertEqual(<<"group">>, maps:get(<<"conversation_kind">>, GOrigin)),
    ?assertEqual(null, maps:get(<<"application_id">>, GOrigin)),
    ?assertEqual(?SYS_A, maps:get(<<"integration_system_id">>, GOrigin)),
    ?assertEqual(<<"integration_system">>, maps:get(<<"origin_kind">>, GOrigin)),
    ?assertEqual(<<"human">>, maps:get(<<"sender_kind">>, GOrigin)),
    ?assertEqual(?H_A2, maps:get(<<"sender_user_id">>, GOrigin)),
    ?assertEqual(
        null,
        scalar(C, <<"SELECT e2ee FROM msg_c2g WHERE msg_id = $1">>, [GMsgId])
    ),
    %% 审计：direct/group 双受理事件均带来源归因
    ?assertEqual(
        2,
        scalar(
            C,
            <<
                "SELECT COUNT(*) FROM enterprise_audit_event"
                " WHERE action = 'message.enterprise.accepted'"
                " AND organization_id = $1 AND detail->>'source_id' = $2"
            >>,
            [?ORG_A, integer_to_binary(?SYS_A)]
        )
    ).

%% @doc origin 账本的 DB 层不变量：application_id 非空、human 必带 sender、
%% non_e2ee 恒真、行禁删、跨 Org 复合 FK。
msg_origin_db(C, State) ->
    AppId = maps:get(app_a, State),
    %% application_id 恒非空（真实 Application origin 永不缺失）：307 起
    %% application_id 改由 ck_emo_origin_kind/application 链 CHECK 守卫，
    %% 显式 NULL 被 CHECK 先拒（23514）——语义同为「不可能只留 Human 痕迹」
    ?assertEqual(
        <<"23514">>,
        rejected_code(
            C,
            <<
                "INSERT INTO enterprise_message_origin"
                " (id, conversation_kind, origin_kind, organization_id, application_id, sender_kind,"
                "  msg_row_id, msg_id)"
                " VALUES (992900001, 'direct', 'enterprise_application', $1, NULL, 'application', 1, 'x')"
            >>,
            [?ORG_A]
        )
    ),
    ?assertEqual(
        <<"23514">>,
        rejected_code(
            C,
            <<
                "INSERT INTO enterprise_message_origin"
                " (id, conversation_kind, origin_kind, organization_id, application_id, sender_kind,"
                "  msg_row_id, msg_id) VALUES (992900002, 'direct', 'enterprise_application', $1, $2, 'human', 1, 'x')"
            >>,
            [
                ?ORG_A, AppId
            ]
        )
    ),
    ?assertEqual(
        <<"23514">>,
        rejected_code(
            C,
            <<
                "INSERT INTO enterprise_message_origin"
                " (id, conversation_kind, origin_kind, organization_id, application_id, sender_kind,"
                "  sender_user_id, non_e2ee, msg_row_id, msg_id)"
                " VALUES (992900003, 'group', 'enterprise_application', $1, $2, 'human', $3, false, 1, 'x')"
            >>,
            [
                ?ORG_A, AppId, ?H_A1
            ]
        )
    ),
    %% 'channel' 自 migration 00000241（V3-23 INT-50）起为合法取值（正向
    %% 用例见 enterprise_channel_message_v323_pg_tests:origin_channel）；
    %% 非法 kind 负例改用未注册值，CHECK 语义不变。
    ?assertEqual(
        <<"23514">>,
        rejected_code(
            C,
            <<
                "INSERT INTO enterprise_message_origin"
                " (id, conversation_kind, origin_kind, organization_id, application_id, sender_kind,"
                "  msg_row_id, msg_id)"
                " VALUES (992900004, 'bogus', 'enterprise_application', $1, $2, 'application', 1, 'x')"
            >>,
            [
                ?ORG_A, AppId
            ]
        )
    ),
    ?assertEqual(
        <<"23503">>,
        rejected_code(
            C,
            <<
                "INSERT INTO enterprise_message_origin"
                " (id, conversation_kind, origin_kind, organization_id, application_id, sender_kind,"
                "  msg_row_id, msg_id)"
                " VALUES (992900005, 'direct', 'enterprise_application', 999999, $1, 'application', 1, 'x')"
            >>,
            [
                AppId
            ]
        )
    ),
    %% 正例 + 禁删
    ok = exec_params(
        C,
        <<
            "INSERT INTO enterprise_message_origin"
            " (id, conversation_kind, origin_kind, organization_id, application_id, sender_kind,"
            "  sender_user_id, msg_row_id, msg_id)"
            " VALUES (992900006, 'group', 'enterprise_application', $1, $2, 'human', $3, 1, 'x')"
        >>,
        [?ORG_A, AppId, ?H_A2]
    ),
    ?assertEqual(
        <<"23514">>,
        rejected_code(C, <<"DELETE FROM enterprise_message_origin WHERE id = 992900006">>, [])
    ).

%%%===================================================================
%%% ⑤ FULL-01 资源边界接线
%%%===================================================================

%% @doc 机械对齐：边界 spec 覆盖**全部**冻结路由（少一条即红）；kind 与 manifest
%% 的 kind 语义逐条一致。当前合同包括 INT-01..44，逐项验证而非只比数量。
bnd_spec_align_test() ->
    ?_test(begin
        FrozenIds = lists:sort([maps:get(id, R) || R <- enterprise_internal_routes:routes()]),
        ?assertEqual(
            FrozenIds,
            lists:sort(enterprise_internal_boundary:frozen_ids())
        ),
        %% kind 与 manifest grant 语义逐条对照（冻结表内）
        Expected = [
            {<<"INT-01">>, none},
            {<<"INT-02">>, org},
            {<<"INT-03">>, org},
            {<<"INT-04">>, workspace},
            {<<"INT-05">>, workspace},
            {<<"INT-06">>, workspace},
            {<<"INT-07">>, org},
            {<<"INT-08">>, org},
            {<<"INT-09">>, org},
            {<<"INT-10">>, workspace},
            {<<"INT-11">>, org},
            %% FULL-02 新增（A0 接线后进冻结表）
            {<<"INT-15">>, org},
            {<<"INT-16">>, org},
            {<<"INT-17">>, org},
            {<<"INT-18">>, workspace},
            {<<"INT-19">>, workspace},
            {<<"INT-20">>, workspace},
            {<<"INT-21">>, workspace},
            {<<"INT-22">>, org},
            {<<"INT-12">>, none},
            {<<"INT-13">>, none},
            {<<"INT-14">>, none},
            {<<"INT-23">>, none},
            {<<"INT-24">>, list},
            {<<"INT-25">>, workspace},
            {<<"INT-26">>, list},
            {<<"INT-27">>, workspace},
            {<<"INT-28">>, workspace},
            {<<"INT-29">>, workspace},
            {<<"INT-30">>, workspace},
            {<<"INT-31">>, workspace},
            {<<"INT-32">>, none},
            {<<"INT-33">>, org},
            {<<"INT-34">>, org},
            {<<"INT-35">>, org},
            {<<"INT-36">>, org},
            {<<"INT-37">>, org},
            {<<"INT-38">>, workspace},
            {<<"INT-39">>, workspace},
            {<<"INT-40">>, workspace},
            {<<"INT-41">>, workspace},
            {<<"INT-42">>, workspace},
            {<<"INT-43">>, org},
            %% OA 登录票据签发属于 application 自属面；仍验证完整冻结表。
            %% OA ticket issue is application-owned, without org/workspace grant.
            {<<"INT-44">>, none},
            {<<"INT-45">>, list},
            {<<"INT-46">>, list},
            {<<"INT-47">>, list},
            {<<"INT-48">>, list},
            {<<"INT-49">>, list},
            %% V3-23 INT-50 企业频道消息代发（channel 所属 W 边界）
            {<<"INT-50">>, workspace},
            %% R04 之后新增路由（范围跟随冻结表，差集恒空）。
            {<<"INT-51">>, none},
            {<<"GI-31">>, none},
            {<<"INT-52">>, none},
            {<<"INT-53">>, none},
            {<<"INT-54">>, none},
            {<<"INT-55">>, none},
            {<<"INT-56">>, none},
            {<<"INT-57">>, none},
            {<<"INT-64">>, none},
            {<<"INT-65">>, workspace},
            {<<"INT-66">>, none},
            {<<"INT-67">>, none}
        ],
        lists:foreach(
            fun({Id, Kind}) ->
                {ok, Spec} = enterprise_internal_boundary:spec(Id),
                ?assertEqual({Id, Kind}, {Id, maps:get(kind, Spec)})
            end,
            Expected
        ),
        %% FULL-02 新增 id 已由 A0 在集成时登记进冻结表 + Router + manifest +
        %% 契约，因此边界 ids 与冻结表必须**完全相等**，不存在「待接线」差集；
        %% 若将来仍有未接线新增，此断言会立即变红（差集恒为空）。
        ?assertEqual([], lists:sort(enterprise_internal_boundary:ids()) -- FrozenIds),
        ?assertEqual(
            lists:sort([Id || {Id, _} <- Expected]),
            lists:sort(enterprise_internal_boundary:ids())
        )
    end).

%% @doc **接线点机械断言**：handler 模块的 beam 抽象码里必须真实存在对
%% enterprise_internal_boundary 的调用（不是文档承诺，而是编译产物事实）。
bnd_handler_wiring_test() ->
    ?_test(begin
        Handlers = [
            {enterprise_identity_handler, enforce},
            {enterprise_group_handler, enforce},
            {enterprise_asset_handler, enforce},
            {enterprise_message_handler, enforce},
            {enterprise_directory_handler, enforce}
        ],
        lists:foreach(
            fun({Mod, Fun}) ->
                Calls = boundary_calls(Mod),
                case lists:member(Fun, Calls) of
                    true -> ok;
                    false -> erlang:error({handler_not_wired, Mod, Fun, Calls})
                end
            end,
            Handlers
        )
    end).

boundary_calls(Mod) ->
    Remote = collect_remote(Mod),
    lists:usort([F || {enterprise_internal_boundary, F} <- Remote]).

collect_remote(Mod) ->
    Beam = code:which(Mod),
    ?assert(is_binary(Beam) orelse is_list(Beam)),
    case beam_lib:chunks(Beam, [abstract_code]) of
        {ok, {_, [{abstract_code, {raw_abstract_v1, Forms}}]}} ->
            lists:usort(collect_calls(Forms, []));
        {ok, {_, [{abstract_code, no_abstract_code}]}} ->
            erlang:error({no_debug_info, Mod})
    end.

collect_calls(Term, Acc) when is_tuple(Term) ->
    Acc1 =
        case Term of
            {call, _, {remote, _, {atom, _, M}, {atom, _, F}}, _Args} -> [{M, F} | Acc];
            _ -> Acc
        end,
    lists:foldl(fun collect_calls/2, Acc1, tuple_to_list(Term));
collect_calls(List, Acc) when is_list(List) ->
    lists:foldl(fun collect_calls/2, Acc, List);
collect_calls(_Other, Acc) ->
    Acc.

%%%===================================================================
%%% ⑥ 聚合计量
%%%===================================================================

usage_shape_test() ->
    ?_test(begin
        %% metric 枚举是固定集合（与 DB CHECK 同源）
        ?assertEqual(
            [
                <<"identity.bound">>,
                <<"identity.revoked">>,
                <<"directory.page">>,
                <<"file.confirmed">>,
                <<"message.accepted">>,
                <<"message.failed">>,
                <<"seat.read">>
            ],
            enterprise_application_usage_repo:metrics()
        ),
        %% 固定枚举里没有任何「正文/内容」类自由文本键
        lists:foreach(
            fun(M) ->
                ?assertEqual(
                    nomatch,
                    binary:match(M, [<<"content">>, <<"body">>, <<"text">>, <<"pii">>])
                )
            end,
            enterprise_application_usage_repo:metrics()
        )
    end).

usage_meter(C, State) ->
    OrgId = ?ORG_A,
    AppId = maps:get(app_a, State),
    %% 未知 metric 拒（不落自由文本）
    ?assertEqual(
        {error, invalid_metric},
        enterprise_application_usage_repo:bump_tx(C, OrgId, AppId, <<"freedom.text">>)
    ),
    %% 同月累计（幂等 upsert）
    ok = enterprise_application_usage_repo:bump_tx(C, OrgId, AppId, <<"message.accepted">>),
    ok = enterprise_application_usage_repo:bump_tx(C, OrgId, AppId, <<"message.accepted">>),
    ok = enterprise_application_usage_repo:bump_tx(C, OrgId, AppId, <<"message.accepted">>, 3),
    ?assertEqual(
        5,
        scalar(
            C,
            <<
                "SELECT counter FROM enterprise_application_usage"
                " WHERE organization_id = $1 AND application_id = $2"
                " AND metric = 'message.accepted'"
            >>,
            [OrgId, AppId]
        )
    ),
    %% 列集封闭（无正文/PII 列）+ 计量行禁删
    lists:foreach(
        fun(Metric) ->
            ?assertEqual(ok, enterprise_application_usage_repo:bump_tx(C, OrgId, AppId, Metric))
        end,
        enterprise_application_usage_repo:metrics()
    ),
    {ok, MetricRows} = elib_pg:query(
        C,
        <<"SELECT DISTINCT metric FROM enterprise_application_usage WHERE organization_id=$1 AND application_id=$2 ORDER BY metric">>,
        [OrgId, AppId]
    ),
    ?assertEqual(
        lists:sort(enterprise_application_usage_repo:metrics()),
        [maps:get(<<"metric">>, Row) || Row <- MetricRows]
    ),
    ?assertEqual(
        <<"23514">>,
        rejected_code(
            C,
            <<"INSERT INTO enterprise_application_usage(organization_id,application_id,metric,period_start,counter) VALUES($1,$2,'freedom.text',CURRENT_DATE,1)">>,
            [OrgId, AppId]
        )
    ),
    Cols = [
        maps:get(<<"column_name">>, R)
     || R <-
            element(
                2,
                elib_pg:query(
                    C,
                    <<
                        "SELECT column_name FROM information_schema.columns"
                        " WHERE table_name = 'enterprise_application_usage'"
                    >>,
                    []
                )
            )
    ],
    ?assertEqual(
        [
            <<"application_id">>,
            <<"counter">>,
            <<"metric">>,
            <<"organization_id">>,
            <<"period_start">>,
            <<"updated_at">>
        ],
        lists:sort(Cols)
    ),
    ?assertEqual(
        <<"23514">>,
        rejected_code(
            C,
            <<"DELETE FROM enterprise_application_usage WHERE organization_id = $1">>,
            [OrgId]
        )
    ).

%% Explicit owned mode never creates/drops databases or uses the default business database.
attachment_fixture_database(Default) ->
    Prior = application:get_env(imboy, attachment_storage_registry),
    Ns = <<"attachment-internal-fixture">>,
    Cfg = elib_oss:garage_config(),
    Endpoint = maps:get(endpoint, Cfg, <<"http://127.0.0.1:3900">>),
    Bucket = maps:get(bucket, Cfg, <<"imboy">>),
    application:set_env(imboy, attachment_storage_registry, #{
        version => 1,
        upload_namespaces => #{<<"enterprise">> => Ns},
        roots => #{
            Ns => #{
                driver => <<"garage">>,
                namespace => Ns,
                endpoint => Endpoint,
                container => Bucket
            }
        }
    }),
    State =
        case os:getenv("ATTV5_INTERNAL_OWNED_DB") of
            false ->
                Default();
            Name ->
                Db = list_to_binary(Name),
                <<"attv5_chain_", _/binary>> = Db,
                {ok, Pg} = application:get_env(imboy, pg_conf),
                {epgsql, connect, [Config]} = maps:get(start_mfa, Pg),
                {ok, C} = epgsql:connect(Config#{
                    database => Name, codecs => [{epgsql_codec_rfc3339_bin, []}]
                }),
                {ok, [#{<<"db">> := Db}]} = elib_pg:query(
                    C, <<"SELECT current_database() AS db">>, []
                ),
                #{conn => C, owned_connection => true}
        end,
    State#{prior_storage_registry => Prior}.
attachment_fixture_release(State) ->
    case maps:get(prior_storage_registry, State, undefined) of
        {ok, R} -> application:set_env(imboy, attachment_storage_registry, R);
        _ -> application:unset_env(imboy, attachment_storage_registry)
    end,
    case maps:get(owned_connection, State, false) of
        true -> epgsql:close(maps:get(conn, State));
        false -> inttest_marker_db:release(State)
    end.

attachment_contract_cases() ->
    %% 受控让位：与 enterprise_full_api_pg_test_/0 同一钉名 gate
    %% （FULL02_INTTEST_DB）；无钉名 env 裸跑时空清单静默让位。
    case v5_gate_pinned(<<"FULL02_INTTEST">>) of
        true ->
            attachment_contract_suite();
        false ->
            io:format(user, "FULL02_EUNIT_YIELD missing_env=~p~n", ["FULL02_INTTEST_DB"]),
            []
    end.

%% gate 放行时的原套件描述符（原样执行，断言零删减）。
attachment_contract_suite() ->
    {timeout, 120,
        {setup, fun setup_conn/0, fun close_conn/1, fun(State) ->
            C = maps:get(conn, State),
            [
                {Name, with_tx(C, fun(C1) -> F(C1, State) end)}
             || {Name, F} <- [
                    {"asset_policy", fun asset_policy/2}, {"asset_confirm", fun asset_confirm/2}
                ]
            ]
        end}}.

ctx(_State) ->
    sys_ctx(?ORG_A, ?SYS_A, ?KEY_A).
context_b(_State) ->
    sys_ctx(?ORG_B, ?SYS_B, ?KEY_B).

sys_ctx(OrgId, SysId, KeyId) ->
    #{
        authentication => hmac,
        source_kind => integration_system,
        source_id => SysId,
        integration_system_id => SysId,
        credential_id => KeyId,
        organization_id => OrgId,
        principal_user_id => null,
        correlation_id => <<"full02-corr">>
    }.

bnd_fail_closed(C, State) ->
    ?assertEqual(
        {error, security_gate_closed},
        enterprise_internal_boundary:enforce(C, ctx(State), <<"INT-UNKNOWN">>, undefined)
    ),
    ?assertEqual(
        {error, organization_boundary_violation},
        enterprise_internal_boundary:enforce(C, #{}, <<"INT-02">>, undefined)
    ).
