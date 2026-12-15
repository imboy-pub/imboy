%%% @doc BE06 (RUN IMBOY_APP_DECOUPLING_20261203_RUN01) 真库 focused 套件：
%%% 群/Workspace/频道操作与 App 归属解耦（FP-06-5/6/7 + N-3/N-5）。
%%%
%%% 覆盖（冻结合同逐条）：
%%%   ① App 域回归（ADR-10 零回归）：群创建（origin 归属行 + 响应
%%%      origin_application_id）/ 详情 origin.mine / 归档幂等 / INT-26 列表
%%%      / 游标签发-回放 wire（旧键 application_id 保留 + source 双键追加）
%%%   ② FP-06-6 系统来源归档 fail-closed：not_group_owner_application（App
%%%      归属群与人类自建群同判），群状态不变
%%%   ③ FP-06-5 系统来源群操作：创建/成员（INT-04/05/06/20 ibs_ 行
%%%      DEFERRED-BE05）恒 identity_not_mapped fail-closed 且零写行；
%%%      详情 origin=null（与人类自建群同形）；归属行零误建
%%%   ④ FP-06-7 游标来源绑定：同 org 双系统游标互不可重放、跨域
%%%      （App⇄ibs_）互不可重放、旧键-only 旧游标对新绑定失配；wire 不变
%%%   ⑤ N-3 审计归因：workspace/channel 写经 ibs_ Ctx 萂
%%%      actor_role='enterprise_integration_system' + detail 仅 source 双键
%%%      （无 application_id/origin 键，不伪造 null App 归属）；App 行保留
%%%      application_id 原键 + source 双键追加（历史行不改写）
%%%   ⑥ N-5：INT-26 系统侧行集=空集 fail-closed（同 org App 列表含归属群）
%%%
%%% 隔离：inttest_marker_db 一次性 marker 库（env 前缀 BE06_INTTEST，
%%% <PREFIX>_PG_* 指向 run01-sandbox-pg18@127.0.0.1:15432；禁触 dev
%%% 4323/5182）。数据用例一律 BEGIN/ROLLBACK 自清理。elib_tsid:init/1
%%% 直接初始化（无 app boot）。
-module(enterprise_group_source_decouple_pg_tests).

-include_lib("eunit/include/eunit.hrl").
-include_lib("epgsql/include/epgsql.hrl").

-define(PREFIX, <<"BE06_INTTEST">>).
-define(CURSOR_KEY_CFG, enterprise_internal_cursor_signing_key).
-define(CURSOR_SECRET, <<"be06_cursor_signing_key_0123456789abcdefgh">>).

%% 夹具 ID（984 段独立；marker 库一次性，段号仅防套件间阅读混淆）
-define(ORG_A, 984101).
-define(OWNER_A, 984001).
-define(H_A1, 984011).
-define(H_A2, 984012).
-define(H_A3, 984013).
-define(WS_A1, 984201).
-define(WS_A2, 984202).
-define(SYS_A, 984301).
-define(SYS_B, 984302).
-define(KEY_A, 984401).
-define(KEY_B, 984402).

-define(EXT_A1, <<"be06-ext-a1">>).
-define(EXT_A2, <<"be06-ext-a2">>).

%%%===================================================================
%%% Fixture
%%%===================================================================

group_source_decouple_pg_test_() ->
    case env_ready() of
        %% setup 内 inttest_marker_db:provision 全链迁移（约 10-15s+）——
        %% 外包 900s 防 EUnit 默认 5s 掐死 setup（marker_db 头注 + full_api
        %% {timeout, 900, {setup, ...}} 同款已验证配方）。
        true -> {timeout, 900, {setup, fun setup/0, fun cleanup/1, fun cases/1}};
        false -> []
    end.

env_ready() ->
    ready(os:getenv("BE06_INTTEST_PG_USER")) andalso
        ready(os:getenv("BE06_INTTEST_PG_PASSWORD")).

ready(V) when is_list(V) -> V =/= "";
ready(_) -> false.

setup() ->
    ok = elib_tsid:init(#{dc_id => 1, node_id => 6}),
    {ok, _} = application:ensure_all_started(throttle),
    ok = application:set_env(imboy, ?CURSOR_KEY_CFG, ?CURSOR_SECRET),
    %% 凭证 AEAD 签名密钥（enterprise_hmac_test_support 同款配方）：
    %% issue_credential_tx 加密 signing secret 需要 postgre_aes_key。
    case config_ds:env(postgre_aes_key, <<>>) of
        Key when is_binary(Key), byte_size(Key) > 0 -> ok;
        Key when is_list(Key), Key =/= [] -> ok;
        _ -> application:set_env(imboy, postgre_aes_key, crypto:strong_rand_bytes(32))
    end,
    %% T05：admit_batch_tx 经 workspace_guard:ensure_writable_tx 走 autocommit
    %% 归属解析（elib_pg:one → query_ro seam）；本套件直连 marker 连接、eunit
    %% VM 无 app PG 池（BE06 d01 同款）——套件级 mock resolver 恒等返回
    %% {workspace, WsId} → {ok, WsId}（归档判定与行锁仍走真实 FOR UPDATE）。
    ok = meck:new(workspace_resolver, [passthrough, no_link]),
    ok = meck:expect(workspace_resolver, resolve_workspace, fun
        ({workspace, WsId}) -> {ok, WsId};
        (Target) -> meck:passthrough([Target])
    end),
    State =
        inttest_marker_db:provision(#{
            env_prefix => ?PREFIX,
            connect_extra => #{codecs => [{epgsql_codec_rfc3339_bin, []}]}
        }),
    C = maps:get(conn, State),
    ok = exec(C, <<"BEGIN">>),
    try
        seed_matrix(C),
        ok = exec(C, <<"COMMIT">>),
        {AppId, CredId} = app_credential(C),
        State#{app_id => AppId, cred_id => CredId}
    catch
        Class:Reason:Stack ->
            _ = exec_quiet(C, <<"ROLLBACK">>),
            application:unset_env(imboy, ?CURSOR_KEY_CFG),
            inttest_marker_db:release(State),
            erlang:raise(Class, {fixture_seed_failed, Reason}, Stack)
    end.

cleanup(State) ->
    catch meck:unload(workspace_resolver),
    application:unset_env(imboy, ?CURSOR_KEY_CFG),
    inttest_marker_db:release(State),
    ok.

cases(State) ->
    [
        {"app_group_lifecycle_regression",
            with_tx(State, fun a01_app_group_lifecycle_regression/1)},
        {"app_int26_cursor_wire_regression",
            with_tx(State, fun a02_app_int26_cursor_wire_regression/1)},
        {"sys_group_create_fail_closed", with_tx(State, fun b01_sys_group_create_fail_closed/1)},
        {"sys_group_archive_fail_closed", with_tx(State, fun b02_sys_group_archive_fail_closed/1)},
        {"sys_group_detail_origin_null", with_tx(State, fun b03_sys_group_detail_origin_null/1)},
        {"sys_int26_lists_own_groups", with_tx(State, fun b04_sys_int26_lists_own_groups/1)},
        {"sys_member_ops_deferred_be05", with_tx(State, fun b05_sys_member_ops_deferred_be05/1)},
        {"t04_creator_row_written_ibs_only",
            with_tx(State, fun t04_creator_row_written_ibs_only/1)},
        {"t04_s2_cannot_operate_s1_group", with_tx(State, fun t04_s2_cannot_operate_s1_group/1)},
        {"t04_explicit_grant_enables_manage",
            with_tx(State, fun t04_explicit_grant_enables_manage/1)},
        {"t04_revoke_immediate_effect", with_tx(State, fun t04_revoke_immediate_effect/1)},
        {"t04_app_domain_status_quo_locked",
            with_tx(State, fun t04_app_domain_status_quo_locked/1)},
        {"cursor_cross_source_non_replay",
            with_tx(State, fun c01_cursor_cross_source_non_replay/1)},
        {"ws_channel_write_and_audit", with_tx(State, fun d01_ws_channel_write_and_audit/1)}
    ].

%% 延迟执行（full_api 同款 ?_test 包装）：cases/1 的返回值是 EUnit 测试描述
%% 清单，用例体在 EUnit 调度时才运行；直接执行会把用例跑进 fixture 装配期。
with_tx(State, TestFun) ->
    ?_test(begin
        C = conn(State),
        ok = exec(C, <<"BEGIN">>),
        try
            TestFun(State),
            ok
        after
            exec_quiet(C, <<"ROLLBACK">>)
        end
    end).

%%%===================================================================
%%% Seed（同 full_api/BE17 配方镜像）
%%%===================================================================

seed_matrix(C) ->
    seed_user(C, ?OWNER_A),
    seed_user(C, ?H_A1),
    seed_user(C, ?H_A2),
    seed_user(C, ?H_A3),
    seed_org(C, ?ORG_A, ?OWNER_A),
    %% org owner 成员行由 trg_organization_owner_member_sync 自动落库（113）。
    seed_org_member(C, ?ORG_A, ?H_A1),
    seed_org_member(C, ?ORG_A, ?H_A2),
    seed_org_member(C, ?ORG_A, ?H_A3),
    seed_workspace(C, ?WS_A1, ?ORG_A, ?OWNER_A),
    seed_workspace(C, ?WS_A2, ?ORG_A, ?OWNER_A),
    seed_ws_member(C, ?WS_A1, ?H_A1),
    seed_ws_member(C, ?WS_A1, ?H_A2),
    seed_ws_member(C, ?WS_A2, ?H_A3),
    seed_system(C, ?SYS_A, <<"be06-sys-a">>),
    seed_system(C, ?SYS_B, <<"be06-sys-b">>),
    seed_access_key(C, ?KEY_A, ?SYS_A, <<"ibs_984301">>),
    seed_access_key(C, ?KEY_B, ?SYS_B, <<"ibs_984302">>),
    %% 同 org 双系统绑定（BE17 F-2 放宽门：enabled + org 钉住即可）
    seed_binding(C, ?SYS_A, <<"be06-ext-org-a">>, ?ORG_A),
    seed_binding(C, ?SYS_B, <<"be06-ext-org-b">>, ?ORG_A),
    ok.

seed_user(C, Uid) ->
    exec_params(
        C,
        <<
            "INSERT INTO \"user\"(id,password,account,reg_ip,reg_cosv) "
            "VALUES ($1,'synthetic',$2,'127.0.0.1','synthetic') ON CONFLICT DO NOTHING"
        >>,
        [Uid, <<"t984_u", (integer_to_binary(Uid))/binary>>]
    ).

seed_org(C, OrgId, OwnerUid) ->
    exec_params(
        C,
        <<
            "INSERT INTO organization (id, name, owner_id, status, branding, settings, "
            "created_at, updated_at) VALUES ($1, 'be06-org', $2, 'active', '{}'::jsonb, "
            "'{}'::jsonb, CURRENT_TIMESTAMP, CURRENT_TIMESTAMP)"
        >>,
        [OrgId, OwnerUid]
    ).

seed_org_member(C, OrgId, Uid) ->
    exec_params(
        C,
        <<
            "INSERT INTO organization_member (organization_id, user_id, role, status, "
            "joined_at, created_at, updated_at) VALUES ($1, $2, 'member', 'active', "
            "CURRENT_TIMESTAMP, CURRENT_TIMESTAMP, CURRENT_TIMESTAMP)"
        >>,
        [OrgId, Uid]
    ).

seed_workspace(C, WsId, OrgId, OwnerUid) ->
    exec_params(
        C,
        <<
            "INSERT INTO workspace (id, name, owner_id, status, organization_id, "
            "created_at, updated_at) VALUES ($1, $2, $3, 'active', $4, "
            "CURRENT_TIMESTAMP, CURRENT_TIMESTAMP)"
        >>,
        [WsId, <<"be06-ws-", (integer_to_binary(WsId))/binary>>, OwnerUid, OrgId]
    ).

seed_ws_member(C, WsId, Uid) ->
    exec_params(
        C,
        <<
            "INSERT INTO workspace_member (workspace_id, user_id, role, status, "
            "joined_at, created_at, updated_at) VALUES ($1, $2, 'member', 'active', "
            "CURRENT_TIMESTAMP, CURRENT_TIMESTAMP, CURRENT_TIMESTAMP)"
        >>,
        [WsId, Uid]
    ).

seed_system(C, SysId, Name) ->
    exec_params(
        C,
        <<
            "INSERT INTO enterprise_integration_system (id,name,display_name,status) "
            "VALUES ($1,$2,$3,'active') ON CONFLICT (name) DO NOTHING"
        >>,
        [SysId, Name, Name]
    ).

seed_access_key(C, KeyId, SysId, Prefix) ->
    exec_params(
        C,
        <<
            "INSERT INTO enterprise_integration_access_key (id, integration_system_id, "
            "credential_prefix, status, signing_secret_enc) VALUES ($1,$2,$3,'active',$4)"
        >>,
        [KeyId, SysId, Prefix, crypto:strong_rand_bytes(48)]
    ).

seed_binding(C, SysId, ExtOrgId, OrgId) ->
    exec_params(
        C,
        <<
            "INSERT INTO enterprise_integration_org_binding (system_id, "
            "external_organization_id, organization_id, enabled) VALUES ($1,$2,$3,true)"
        >>,
        [SysId, ExtOrgId, OrgId]
    ).

seed_mapping(C, OrgId, AppId, Ext, Uid) ->
    case enterprise_external_identity_repo:bind_tx(C, OrgId, AppId, Ext, Uid) of
        {ok, _} -> ok;
        {error, Reason} -> erlang:error({seed_mapping_failed, Ext, Reason})
    end.

%% ibs_ 侧映射（source-scoped resolve_system_tx 的数据面）。
seed_system_mapping(C, OrgId, SysId, Ext, Uid) ->
    case enterprise_external_identity_repo:bind_system_tx(C, OrgId, SysId, Ext, Uid) of
        {ok, _} -> ok;
        {error, Reason} -> erlang:error({seed_system_mapping_failed, Ext, Reason})
    end.

%% S1 系统建群夹具：SYS_A 映射甲乙 + INT-04 建群（返回响应 map）。
%% 成员只含甲（owner）；乙（EXT_A2）留给 add 授权流用例。
sys_owned_group(C) ->
    ok = seed_system_mapping(C, ?ORG_A, ?SYS_A, ?EXT_A1, ?H_A1),
    ok = seed_system_mapping(C, ?ORG_A, ?SYS_A, ?EXT_A2, ?H_A2),
    enterprise_group_logic:create_group_tx(C, sys_ctx(?SYS_A, ?KEY_A), #{
        workspace_id => ?WS_A1,
        title => <<"t04-sys-group">>,
        members => [?EXT_A1]
    }).

%% grant 表行计数（任意过滤谓词直查，供行数不变断言）。
grant_count(C, Gid) ->
    {ok, _, [{N}]} =
        epgsql:equery(
            C,
            "SELECT count(*)::int FROM enterprise_group_source_grant WHERE group_id=$1",
            [Gid]
        ),
    N.

%% 人类自建群（无归属行）：直接落 "group" 行（scope='workspace'，不触 origin）。
seed_human_group(C, Gid, WsId, OwnerUid) ->
    exec_params(
        C,
        <<
            "INSERT INTO \"group\" (id, type, join_limit, owner_uid, creator_uid, "
            "introduction, title, status, member_count, scope, workspace_id, "
            "created_at, updated_at) VALUES ($1, 2, 3, $2, $2, '', 'be06-human', 1, 0, "
            "'workspace', $3, CURRENT_TIMESTAMP, CURRENT_TIMESTAMP)"
        >>,
        [Gid, OwnerUid, WsId]
    ).

%% App 夹具：application 行走 ops 真路径；凭证行直接落表（避免 eunit VM
%% 的 postgre_aes_key AEAD 依赖——organization_tx 只验 c.id/application_id/
%% status/expires_at 关系，不解密 signing_secret_enc）。
app_credential(C) ->
    {ok, App} = enterprise_internal_ops:create_application_tx(
        C, ?ORG_A, <<"be06-oa-a">>, <<"BE06 source decouple oa">>
    ),
    AppId = maps:get(<<"id">>, App),
    CredId = 984501,
    exec_params(
        C,
        <<
            "INSERT INTO enterprise_application_credential (id, organization_id, "
            "application_id, credential_prefix, secret_digest, signing_secret_enc) "
            "VALUES ($1, $2, $3, $4, $5, $6)"
        >>,
        [
            CredId,
            ?ORG_A,
            AppId,
            <<"ib_int_984501">>,
            binary:encode_hex(crypto:hash(sha256, <<"be06-synthetic">>)),
            <<"synthetic-be06-signing-secret">>
        ]
    ),
    {AppId, CredId}.

%%%===================================================================
%%% Ctx 构造（认证产物形态：enterprise_internal_auth finalize_* 镜像）
%%%===================================================================

app_ctx(State) ->
    #{
        authentication => hmac,
        organization_id => ?ORG_A,
        application_organization_id => ?ORG_A,
        application_id => maps:get(app_id, State),
        credential_id => maps:get(cred_id, State),
        principal_user_id => null,
        correlation_id => <<"be06-corr-app">>
    }.

sys_ctx(SystemId, KeyId) ->
    #{
        authentication => hmac,
        source_kind => integration_system,
        source_id => SystemId,
        credential_id => KeyId,
        principal_user_id => null,
        organization_id => ?ORG_A,
        correlation_id => <<"be06-corr-sys">>
    }.

sys_a_ctx(_State) -> sys_ctx(?SYS_A, ?KEY_A).
sys_b_ctx(_State) -> sys_ctx(?SYS_B, ?KEY_B).

%%%===================================================================
%%% ① App 域回归（ADR-10：既有行为逐字节兼容）
%%%===================================================================

a01_app_group_lifecycle_regression(State) ->
    C = conn(State),
    Ctx = app_ctx(State),
    ok = seed_mapping(C, ?ORG_A, maps:get(app_id, State), ?EXT_A1, ?H_A1),
    ok = seed_mapping(C, ?ORG_A, maps:get(app_id, State), ?EXT_A2, ?H_A2),
    %% 创建：响应 wire 含 origin_application_id（App 归属行同事务登记）
    {ok, Created} =
        enterprise_group_logic:create_group_tx(C, Ctx, #{
            workspace_id => ?WS_A1,
            title => <<"be06-app-group">>,
            members => [?EXT_A1, ?EXT_A2]
        }),
    Gid = maps:get(<<"group_id">>, Created),
    AppId = maps:get(app_id, State),
    ?assertEqual(AppId, maps:get(<<"origin_application_id">>, Created)),
    {ok, _, [{1}]} =
        epgsql:equery(
            C,
            "SELECT count(*)::int FROM enterprise_group_origin "
            "WHERE group_id=$1 AND application_id=$2 AND organization_id=$3 AND status='active'",
            [Gid, AppId, ?ORG_A]
        ),
    %% 详情：origin.mine=true（App 调用方形态逐字不变）
    {ok, Detail} = enterprise_group_logic:group_detail_tx(C, Ctx, Gid),
    Origin = maps:get(<<"origin">>, Detail),
    ?assertEqual(AppId, maps:get(<<"application_id">>, Origin)),
    ?assertEqual(true, maps:get(<<"mine">>, Origin)),
    %% 归档幂等：first=true → already=true；归档后 detail 不可见（fail-closed）
    {ok, A1} = enterprise_group_logic:archive_group_tx(C, Ctx, Gid),
    ?assertEqual(true, maps:get(<<"archived">>, A1)),
    ?assertEqual(false, maps:get(<<"already">>, A1)),
    {ok, A2} = enterprise_group_logic:archive_group_tx(C, Ctx, Gid),
    ?assertEqual(true, maps:get(<<"already">>, A2)),
    ?assertMatch(
        {error, {<<"resource_not_found">>, _}},
        enterprise_group_logic:group_detail_tx(C, Ctx, Gid)
    ),
    ok.

a02_app_int26_cursor_wire_regression(State) ->
    C = conn(State),
    Ctx = app_ctx(State),
    AppId = maps:get(app_id, State),
    ok = seed_mapping(C, ?ORG_A, AppId, ?EXT_A1, ?H_A1),
    ok = seed_mapping(C, ?ORG_A, AppId, ?EXT_A2, ?H_A2),
    {ok, G1} =
        enterprise_group_logic:create_group_tx(C, Ctx, #{
            workspace_id => ?WS_A1, title => <<"be06-page-1">>, members => [?EXT_A1]
        }),
    {ok, _G2} =
        enterprise_group_logic:create_group_tx(C, Ctx, #{
            workspace_id => ?WS_A1, title => <<"be06-page-2">>, members => [?EXT_A2]
        }),
    %% INT-26：limit=1 → has_more=true + next_cursor（wire 单字符串不变）
    {ok, P1} = enterprise_group_logic:list_groups_tx(C, Ctx, #{limit => 1}),
    ?assertEqual(1, length(maps:get(<<"items">>, P1))),
    ?assertEqual(true, maps:get(<<"has_more">>, P1)),
    Cursor = maps:get(<<"next_cursor">>, P1),
    ?assert(is_binary(Cursor)),
    ?assert(string:split(Cursor, <<".">>) =/= [Cursor]),
    %% wire 证据：payload 旧键 application_id 保留 + source 双键追加（同值冗余）
    Payload = cursor_payload(Cursor),
    ?assertEqual(AppId, maps:get(<<"application_id">>, Payload)),
    ?assertEqual(<<"application">>, maps:get(<<"source_kind">>, Payload)),
    ?assertEqual(AppId, maps:get(<<"source_id">>, Payload)),
    ?assertEqual(2, maps:get(<<"v">>, Payload)),
    %% 续页回放成功 + 终止性
    {ok, P2} =
        enterprise_group_logic:list_groups_tx(C, Ctx, #{
            limit => 1, cursor => Cursor
        }),
    Gid1 = maps:get(<<"group_id">>, G1),
    Gid2 = maps:get(<<"group_id">>, hd(maps:get(<<"items">>, P1))),
    ?assertEqual(
        true,
        lists:member(Gid1, [maps:get(<<"group_id">>, I) || I <- maps:get(<<"items">>, P2)]) orelse
            Gid2 =/= Gid1
    ),
    ?assertEqual(false, maps:get(<<"has_more">>, P2)),
    ok.

%%%===================================================================
%%% ②③ FP-06-5/6：系统来源群操作 fail-closed + origin NULL 表示
%%%===================================================================

b01_sys_group_create_fail_closed(State) ->
    C = conn(State),
    {ok, _, [{BeforeGroups}]} =
        epgsql:equery(C, "SELECT count(*)::int FROM \"group\" WHERE workspace_id=$1", [?WS_A1]),
    {ok, _, [{BeforeOrigin}]} =
        epgsql:equery(C, "SELECT count(*)::int FROM enterprise_group_origin", []),
    %% DEFERRED-BE05：系统来源建群在 source-scoped resolve 落地前恒
    %% identity_not_mapped（列全缺失名单），且零业务行零归属行。
    ?assertMatch(
        {error, {<<"identity_not_mapped">>, [?EXT_A1, ?EXT_A2]}},
        enterprise_group_logic:create_group_tx(C, sys_a_ctx(State), #{
            workspace_id => ?WS_A1,
            title => <<"be06-sys-group">>,
            members => [?EXT_A2, ?EXT_A1]
        })
    ),
    {ok, _, [{AfterGroups}]} =
        epgsql:equery(C, "SELECT count(*)::int FROM \"group\" WHERE workspace_id=$1", [?WS_A1]),
    {ok, _, [{AfterOrigin}]} =
        epgsql:equery(C, "SELECT count(*)::int FROM enterprise_group_origin", []),
    ?assertEqual(BeforeGroups, AfterGroups),
    ?assertEqual(BeforeOrigin, AfterOrigin),
    ok.

b02_sys_group_archive_fail_closed(State) ->
    C = conn(State),
    Ctx = app_ctx(State),
    AppId = maps:get(app_id, State),
    ok = seed_mapping(C, ?ORG_A, AppId, ?EXT_A1, ?H_A1),
    {ok, Created} =
        enterprise_group_logic:create_group_tx(C, Ctx, #{
            workspace_id => ?WS_A1, title => <<"be06-archive-target">>, members => [?EXT_A1]
        }),
    Gid = maps:get(<<"group_id">>, Created),
    %% FP-06-6：系统来源归档 App 归属群 → not_group_owner_application（fail-closed）
    ?assertMatch(
        {error, {<<"invalid_request">>, not_group_owner_application}},
        enterprise_group_logic:archive_group_tx(C, sys_a_ctx(State), Gid)
    ),
    {ok, _, [{1}]} =
        epgsql:equery(C, "SELECT count(*)::int FROM \"group\" WHERE id=$1 AND status=1", [Gid]),
    {ok, _, [{<<"active">>}]} =
        epgsql:equery(
            C,
            "SELECT status FROM enterprise_group_origin WHERE group_id=$1",
            [Gid]
        ),
    %% 人类自建群（无归属行）同判：稳定拒绝码一致
    HGid = 984801,
    seed_human_group(C, HGid, ?WS_A1, ?OWNER_A),
    ?assertMatch(
        {error, {<<"invalid_request">>, not_group_owner_application}},
        enterprise_group_logic:archive_group_tx(C, sys_b_ctx(State), HGid)
    ),
    {ok, _, [{1}]} =
        epgsql:equery(C, "SELECT count(*)::int FROM \"group\" WHERE id=$1 AND status=1", [HGid]),
    %% 归档终态无恢复端点=现状冻结：本套件不新增恢复路径（机械断言：路由表
    %% 面 group_logic 无 unarchive 导出）
    ?assertNot(lists:member({unarchive_group_tx, 3}, enterprise_group_logic:module_info(exports))),
    ok.

b03_sys_group_detail_origin_null(State) ->
    C = conn(State),
    Ctx = app_ctx(State),
    AppId = maps:get(app_id, State),
    ok = seed_mapping(C, ?ORG_A, AppId, ?EXT_A1, ?H_A1),
    {ok, Created} =
        enterprise_group_logic:create_group_tx(C, Ctx, #{
            workspace_id => ?WS_A1, title => <<"be06-origin-view">>, members => [?EXT_A1]
        }),
    Gid = maps:get(<<"group_id">>, Created),
    %% T06（ENTERPRISE_48H-RUN1，AC-I3-2）：无 creator|manage active 授权的
    %% 系统调用方读 App 建群 → resource_not_found/group_not_found（与不存在
    %% 同响应；原「无授权 200 直读」被来源读断言收紧——合同
    %% domain_behavior_matrix：跨来源一切 404）。
    ?assertMatch(
        {error, {<<"resource_not_found">>, group_not_found}},
        enterprise_group_logic:group_detail_tx(C, sys_a_ctx(State), Gid)
    ),
    %% 显式 manage 授权后：FP-06-5 §5 特性保持——系统调用方 origin=null
    %%（与人类自建群同形，不可区分性；读权限由 grant 表判定，不依赖 origin）
    {ok, created} =
        enterprise_group_source_grant_repo:grant_tx(
            C, Gid, ?ORG_A, ?WS_A1, <<"integration_system">>, ?SYS_A, <<"manage">>
        ),
    {ok, SysDetail} = enterprise_group_logic:group_detail_tx(C, sys_a_ctx(State), Gid),
    ?assertEqual(null, maps:get(<<"origin">>, SysDetail)),
    ?assertEqual(<<"be06-origin-view">>, maps:get(<<"title">>, SysDetail)),
    %% App 调用方同群 origin 视图逐字不变
    {ok, AppDetail} = enterprise_group_logic:group_detail_tx(C, Ctx, Gid),
    Origin = maps:get(<<"origin">>, AppDetail),
    ?assertEqual(AppId, maps:get(<<"application_id">>, Origin)),
    ?assertEqual(true, maps:get(<<"mine">>, Origin)),
    ok.

%% T06（ENTERPRISE_48H-RUN1，D-C-07）改写（原 b04_sys_int26_empty_fail_closed）：
%% N-5「系统侧恒空集 fail-closed」由真实来源授权行集替代——「无归属为空、
%% 有归属可见」。INT-26 行集=creator|manage active 现查（page_by_source_tx）：
%%   * S1 经 INT-04 建群 → S1 列表含己建群（item 追加 status 键=1）；
%%   * S2（同 org 第二系统）无归属 → 空集（语义由 SQL 自然保持）；
%%   * 显式 manage 授权 → S2 列表立即可见；revoke → 立即消失（现查无缓存）；
%%   * App origin 行集不变：App 列表仍不含 ibs_ 建群（存量行为零变化）。
b04_sys_int26_lists_own_groups(State) ->
    C = conn(State),
    {ok, Created} = sys_owned_group(C),
    Gid = maps:get(<<"group_id">>, Created),
    %% S1：己建群可见 + status 纯追加键（1=active）
    {ok, S1Page} = enterprise_group_logic:list_groups_tx(C, sys_a_ctx(State), #{limit => 10}),
    S1Items = maps:get(<<"items">>, S1Page),
    ?assertEqual(1, length(S1Items)),
    S1Item = hd(S1Items),
    ?assertEqual(Gid, maps:get(<<"group_id">>, S1Item)),
    ?assertEqual(1, maps:get(<<"status">>, S1Item)),
    ?assertEqual(false, maps:get(<<"has_more">>, S1Page)),
    %% S2：无归属 → 空集（同 org 第二系统不借 A 的任何可见性）
    ?assertMatch(
        {ok, #{<<"items">> := [], <<"has_more">> := false, <<"next_cursor">> := null}},
        enterprise_group_logic:list_groups_tx(C, sys_b_ctx(State), #{limit => 10})
    ),
    %% App origin 行集不变：App 列表不含 ibs_ 建群（系统群无 App 归属行）
    {ok, AppPage} =
        enterprise_group_logic:list_groups_tx(C, app_ctx(State), #{limit => 10}),
    ?assertEqual(
        false,
        lists:member(
            Gid, [maps:get(<<"group_id">>, I) || I <- maps:get(<<"items">>, AppPage)]
        )
    ),
    %% 显式 manage 授权 → S2 立即可见（现查 active）
    {ok, created} =
        enterprise_group_source_grant_repo:grant_tx(
            C, Gid, ?ORG_A, ?WS_A1, <<"integration_system">>, ?SYS_B, <<"manage">>
        ),
    {ok, S2Page} = enterprise_group_logic:list_groups_tx(C, sys_b_ctx(State), #{limit => 10}),
    S2Items = maps:get(<<"items">>, S2Page),
    ?assertEqual(1, length(S2Items)),
    ?assertEqual(Gid, maps:get(<<"group_id">>, hd(S2Items))),
    %% revoke → 立即从列表消失（现查 status='active'，无缓存通道）
    {ok, revoked} =
        enterprise_group_source_grant_repo:revoke_tx(
            C, Gid, <<"integration_system">>, ?SYS_B, <<"manage">>
        ),
    ?assertMatch(
        {ok, #{<<"items">> := []}},
        enterprise_group_logic:list_groups_tx(C, sys_b_ctx(State), #{limit => 10})
    ),
    ok.

%% T04（D-T04-1）转正（DESIGN §3.6 指示）：原 DEFERRED-BE05 占位断言
%%（ibs_ 成员操作 fail-closed identity_not_mapped）被来源管理权收紧取代——
%% S1/S2 对**非本系统来源群**（App 建群，无 ibs_ creator/manage 授权行）
%% 一律 resource_not_found/group_not_found（与不存在同响应，先于成员解析）；
%% ibs_ 对**自己建的群**（t04_creator_row_written_ibs_only 夹具）未映射
%% ext 的 identity_not_mapped 稳定码语义保持。
b05_sys_member_ops_deferred_be05(State) ->
    C = conn(State),
    Ctx = app_ctx(State),
    AppId = maps:get(app_id, State),
    ok = seed_mapping(C, ?ORG_A, AppId, ?EXT_A1, ?H_A1),
    {ok, Created} =
        enterprise_group_logic:create_group_tx(C, Ctx, #{
            workspace_id => ?WS_A1, title => <<"be06-members">>, members => [?EXT_A1]
        }),
    Gid = maps:get(<<"group_id">>, Created),
    %% INT-05：S1 对 App 建群无来源授权 → 404 同不存在（不泄露存在性）
    ?assertMatch(
        {error, {<<"resource_not_found">>, group_not_found}},
        enterprise_group_logic:add_members_tx(C, sys_a_ctx(State), Gid, [?EXT_A2])
    ),
    %% INT-20：S2 同判
    ?assertMatch(
        {error, {<<"resource_not_found">>, group_not_found}},
        enterprise_group_logic:set_member_roles_tx(
            C, sys_b_ctx(State), Gid, [#{external_user_id => ?EXT_A2, role => 2}]
        )
    ),
    {ok, _, [{1}]} =
        epgsql:equery(
            C,
            "SELECT count(*)::int FROM group_member WHERE group_id=$1 AND status=1",
            [Gid]
        ),
    ok.

%%%===================================================================
%%% T04 群来源归属（migration 00000380 + assert_source_manage_tx）
%%%===================================================================

%% ibs_ INT-04 建群写 creator 行（唯一 App-外归属载体）+ 响应 origin_source；
%% App 建群对照：不写 grant 行（D-T04-1：App 路径逐字不变，不写镜像行）。
t04_creator_row_written_ibs_only(State) ->
    C = conn(State),
    {ok, Created} = sys_owned_group(C),
    Gid = maps:get(<<"group_id">>, Created),
    ?assertEqual(null, maps:get(<<"origin_application_id">>, Created)),
    OriginSource = maps:get(<<"origin_source">>, Created),
    ?assertEqual(<<"integration_system">>, maps:get(<<"kind">>, OriginSource)),
    ?assertEqual(?SYS_A, maps:get(<<"id">>, OriginSource)),
    {ok, _, [{1}]} =
        epgsql:equery(
            C,
            "SELECT count(*)::int FROM enterprise_group_source_grant "
            "WHERE group_id=$1 AND organization_id=$2 AND workspace_id=$3 "
            "AND source_kind='integration_system' AND source_id=$4 "
            "AND grant_kind='creator' AND status='active' AND revoked_at IS NULL",
            [Gid, ?ORG_A, ?WS_A1, ?SYS_A]
        ),
    %% App 建群对照：origin_application_id=AppId 既有键保留、无 origin_source、
    %% grant 零行。
    AppId = maps:get(app_id, State),
    ok = seed_mapping(C, ?ORG_A, AppId, ?EXT_A1, ?H_A1),
    {ok, AppCreated} =
        enterprise_group_logic:create_group_tx(C, app_ctx(State), #{
            workspace_id => ?WS_A1, title => <<"t04-app-group">>, members => [?EXT_A1]
        }),
    AppGid = maps:get(<<"group_id">>, AppCreated),
    ?assertEqual(AppId, maps:get(<<"origin_application_id">>, AppCreated)),
    ?assertEqual(false, maps:is_key(<<"origin_source">>, AppCreated)),
    ?assertEqual(0, grant_count(C, AppGid)),
    ok.

%% S2 对 S1 群 add/remove/roles 三路由 404，且与不存在群同响应（不泄露存在性）。
t04_s2_cannot_operate_s1_group(State) ->
    C = conn(State),
    {ok, Created} = sys_owned_group(C),
    Gid = maps:get(<<"group_id">>, Created),
    GhostGid = 984998,
    B = sys_b_ctx(State),
    %% 三路由均 404 group_not_found
    ?assertMatch(
        {error, {<<"resource_not_found">>, group_not_found}},
        enterprise_group_logic:add_members_tx(C, B, Gid, [?EXT_A2])
    ),
    ?assertMatch(
        {error, {<<"resource_not_found">>, group_not_found}},
        enterprise_group_logic:remove_members_tx(C, B, Gid, [?EXT_A1])
    ),
    ?assertMatch(
        {error, {<<"resource_not_found">>, group_not_found}},
        enterprise_group_logic:set_member_roles_tx(
            C, B, Gid, [#{external_user_id => ?EXT_A1, role => 2}]
        )
    ),
    %% 与不存在群逐值同响应（Term 相等，不泄露存在性）
    ?assertEqual(
        enterprise_group_logic:add_members_tx(C, B, GhostGid, [?EXT_A2]),
        enterprise_group_logic:add_members_tx(C, B, Gid, [?EXT_A2])
    ),
    ?assertEqual(
        enterprise_group_logic:remove_members_tx(C, B, GhostGid, [?EXT_A1]),
        enterprise_group_logic:remove_members_tx(C, B, Gid, [?EXT_A1])
    ),
    ?assertEqual(
        enterprise_group_logic:set_member_roles_tx(
            C, B, GhostGid, [#{external_user_id => ?EXT_A1, role => 2}]
        ),
        enterprise_group_logic:set_member_roles_tx(
            C, B, Gid, [#{external_user_id => ?EXT_A1, role => 2}]
        )
    ),
    ok.

%% 显式 manage 授权后 S2 可操作 S1 群（grant_tx 幂等 upsert + can_manage/read）。
t04_explicit_grant_enables_manage(State) ->
    C = conn(State),
    {ok, Created} = sys_owned_group(C),
    Gid = maps:get(<<"group_id">>, Created),
    B = sys_b_ctx(State),
    %% S2 侧成员映射（resolve 走到时需要；404 断言先于解析）
    ok = seed_system_mapping(C, ?ORG_A, ?SYS_B, ?EXT_A2, ?H_A2),
    %% 授权前 S2 404
    ?assertMatch(
        {error, {<<"resource_not_found">>, group_not_found}},
        enterprise_group_logic:add_members_tx(C, B, Gid, [?EXT_A2])
    ),
    %% 显式 manage 授权（repo 原语；幂等首插 created）
    {ok, created} =
        enterprise_group_source_grant_repo:grant_tx(
            C, Gid, ?ORG_A, ?WS_A1, <<"integration_system">>, ?SYS_B, <<"manage">>
        ),
    {ok, true} =
        enterprise_group_source_grant_repo:can_manage_tx(
            C, Gid, ?ORG_A, <<"integration_system">>, ?SYS_B
        ),
    {ok, true} =
        enterprise_group_source_grant_repo:can_read_tx(
            C, Gid, ?ORG_A, <<"integration_system">>, ?SYS_B
        ),
    %% 授权后 S2 add 成功（EXT_A2→H_A2 是 WS_A1 active 成员，precheck 过）
    {ok, Added} = enterprise_group_logic:add_members_tx(C, B, Gid, [?EXT_A2]),
    ?assertEqual(1, maps:get(<<"added">>, Added)),
    %% 重复 grant 幂等（already_active；行数不增）
    {ok, already_active} =
        enterprise_group_source_grant_repo:grant_tx(
            C, Gid, ?ORG_A, ?WS_A1, <<"integration_system">>, ?SYS_B, <<"manage">>
        ),
    ?assertEqual(2, grant_count(C, Gid)),
    ok.

%% 撤权即时生效：revoke 提交后（同连接新查询）判定现查 status='active' → 404。
t04_revoke_immediate_effect(State) ->
    C = conn(State),
    {ok, Created} = sys_owned_group(C),
    Gid = maps:get(<<"group_id">>, Created),
    B = sys_b_ctx(State),
    %% S2 侧成员映射（resolve 走到时需要；404 断言先于解析）
    ok = seed_system_mapping(C, ?ORG_A, ?SYS_B, ?EXT_A2, ?H_A2),
    {ok, created} =
        enterprise_group_source_grant_repo:grant_tx(
            C, Gid, ?ORG_A, ?WS_A1, <<"integration_system">>, ?SYS_B, <<"manage">>
        ),
    {ok, Added} = enterprise_group_logic:add_members_tx(C, B, Gid, [?EXT_A2]),
    ?assertEqual(1, maps:get(<<"added">>, Added)),
    %% revoke（幂等：revoked → already_revoked 不改行）
    {ok, revoked} =
        enterprise_group_source_grant_repo:revoke_tx(
            C, Gid, <<"integration_system">>, ?SYS_B, <<"manage">>
        ),
    {ok, already_revoked} =
        enterprise_group_source_grant_repo:revoke_tx(
            C, Gid, <<"integration_system">>, ?SYS_B, <<"manage">>
        ),
    %% 撤权后操作立即 404（无缓存通道；roles 用已群内成员验证断言先于解析）
    ?assertMatch(
        {error, {<<"resource_not_found">>, group_not_found}},
        enterprise_group_logic:set_member_roles_tx(
            C, B, Gid, [#{external_user_id => ?EXT_A2, role => 1}]
        )
    ),
    {ok, false} =
        enterprise_group_source_grant_repo:can_manage_tx(
            C, Gid, ?ORG_A, <<"integration_system">>, ?SYS_B
        ),
    ok.

%% App 域现状锁定（D-T04-1：application 域不加来源断言、不写 grant 行）：
%% App 对 org 内自有群与人类自建群 add/roles/remove 全部保持既有放行行为。
t04_app_domain_status_quo_locked(State) ->
    C = conn(State),
    Ctx = app_ctx(State),
    AppId = maps:get(app_id, State),
    ok = seed_mapping(C, ?ORG_A, AppId, ?EXT_A1, ?H_A1),
    ok = seed_mapping(C, ?ORG_A, AppId, ?EXT_A2, ?H_A2),
    {ok, Created} =
        enterprise_group_logic:create_group_tx(C, Ctx, #{
            workspace_id => ?WS_A1, title => <<"t04-quo-app">>, members => [?EXT_A1]
        }),
    Gid = maps:get(<<"group_id">>, Created),
    %% App 对自有群：add → roles → remove 全成功（现状）
    {ok, Add1} = enterprise_group_logic:add_members_tx(C, Ctx, Gid, [?EXT_A2]),
    ?assertEqual(1, maps:get(<<"added">>, Add1)),
    {ok, Roles} =
        enterprise_group_logic:set_member_roles_tx(
            C, Ctx, Gid, [#{external_user_id => ?EXT_A2, role => 2}]
        ),
    ?assertEqual(1, maps:get(<<"updated">>, Roles)),
    {ok, Rm} = enterprise_group_logic:remove_members_tx(C, Ctx, Gid, [?EXT_A2]),
    ?assertEqual(1, maps:get(<<"removed">>, Rm)),
    %% App 建群不写 grant 行（零镜像）
    ?assertEqual(0, grant_count(C, Gid)),
    %% App 对人类自建群（无任何归属/授权行）add：org+ws 边界即现状管理边界
    HGid = 984802,
    seed_human_group(C, HGid, ?WS_A1, ?OWNER_A),
    {ok, Add2} = enterprise_group_logic:add_members_tx(C, Ctx, HGid, [?EXT_A1]),
    ?assertEqual(1, maps:get(<<"added">>, Add2)),
    ok.

%%%===================================================================
%%% ④ FP-06-7：游标来源绑定（跨来源互不可重放）
%%%===================================================================

c01_cursor_cross_source_non_replay(State) ->
    Family = <<"groups">>,
    Filter = #{},
    %% 同 org 双系统：A 签发 → A 回放成功；B 回放拒绝（source_id 失配）
    {ok, CursorA} = enterprise_internal_read_page:encode(
        sys_a_ctx(State), Family, Filter, {<<"2026-12-03T10:00:00Z">>, 984901}
    ),
    {ok, _Pivot} = enterprise_internal_read_page:resolve(
        CursorA, sys_a_ctx(State), Family, Filter
    ),
    ?assertEqual(
        {error, invalid_request},
        enterprise_internal_read_page:resolve(CursorA, sys_b_ctx(State), Family, Filter)
    ),
    %% ibs_ 游标 → App 请求：拒绝（payload application_id 缺省 + source 失配）
    ?assertEqual(
        {error, invalid_request},
        enterprise_internal_read_page:resolve(CursorA, app_ctx(State), Family, Filter)
    ),
    %% App 签发 → App 回放成功（旧键+双键全比对）；→ ibs_ 请求拒绝
    {ok, CursorApp} = enterprise_internal_read_page:encode(
        app_ctx(State), Family, Filter, {<<"2026-12-03T09:00:00Z">>, 984902}
    ),
    {ok, _} = enterprise_internal_read_page:resolve(CursorApp, app_ctx(State), Family, Filter),
    ?assertEqual(
        {error, invalid_request},
        enterprise_internal_read_page:resolve(CursorApp, sys_a_ctx(State), Family, Filter)
    ),
    PayloadApp = cursor_payload(CursorApp),
    ?assertEqual(maps:get(app_id, State), maps:get(<<"application_id">>, PayloadApp)),
    ?assertEqual(<<"application">>, maps:get(<<"source_kind">>, PayloadApp)),
    %% ibs_ 签发 payload：application_id 键缺省（无 App 归属可写，禁伪造 null）
    PayloadA = cursor_payload(CursorA),
    ?assertEqual(false, maps:is_key(<<"application_id">>, PayloadA)),
    ?assertEqual(<<"integration_system">>, maps:get(<<"source_kind">>, PayloadA)),
    ?assertEqual(?SYS_A, maps:get(<<"source_id">>, PayloadA)),
    %% family 漂移仍拒绝（既有绑定维度保留）
    ?assertEqual(
        {error, invalid_request},
        enterprise_internal_read_page:resolve(
            CursorA, sys_a_ctx(State), <<"group_members">>, #{<<"group_id">> => 1}
        )
    ),
    %% filter 漂移仍拒绝
    ?assertEqual(
        {error, invalid_request},
        enterprise_internal_read_page:resolve(
            CursorA, sys_a_ctx(State), Family, #{<<"workspace_id">> => ?WS_A1}
        )
    ),
    %% pre-BE06 旧游标（旧键-only payload）：对新绑定矩阵失配 → invalid_request
    {ok, Key} = enterprise_cursor_v2:signing_key(),
    LegacyPayload = enterprise_cursor_v2:build_payload(
        Family,
        ?ORG_A,
        maps:get(app_id, State),
        Filter,
        [<<"2026-12-03T08:00:00Z">>, 984903],
        os:system_time(second)
    ),
    {ok, LegacyCursor} = enterprise_cursor_v2:sign(LegacyPayload, Key),
    ?assertEqual(
        {error, invalid_request},
        enterprise_internal_read_page:resolve(LegacyCursor, app_ctx(State), Family, Filter)
    ),
    ok.

%%%===================================================================
%%% ⑤ N-3 + FP-06-5：workspace/channel 写与审计归因
%%%===================================================================

d01_ws_channel_write_and_audit(State) ->
    C = conn(State),
    %% 写路径在生产挂 elib_pg:with_tx 下运行（handler 契约）；template 链的
    %% after_commit 动作依赖进程内事务上下文——直调时补齐同形上下文（本套件
    %% 恒 ROLLBACK，提交后动作永不执行）。
    put(elib_pg_commit_actions, {C, #{}}),
    d01_body(State, C),
    erase(elib_pg_commit_actions),
    ok.

d01_body(State, C) ->
    %% ibs_ workspace create（原 :83 硬取点在 ibs_ Ctx 下 badarg=崩 500，现可用）
    SysCtx = sys_a_ctx(State),
    WsBody = #{<<"owner_user_id">> => ?OWNER_A, <<"name">> => <<"be06-sys-ws">>},
    {ok, 200, SysWsJson, []} = enterprise_workspace_write_logic:write_tx(
        C,
        SysCtx,
        create,
        <<"be06-ws-key-1">>,
        digest(<<"POST">>, <<"/api/internal/v1/workspaces">>, WsBody),
        0,
        WsBody
    ),
    SysWs = jsone:decode(SysWsJson),
    SysWsId = maps:get(<<"workspace_id">>, SysWs),
    %% N-3：integration 审计行 actor_role + detail 仅 source 双键
    {ok, _, [{SysRole, SysDetailRaw}]} =
        epgsql:equery(
            C,
            "SELECT actor_role, detail FROM enterprise_audit_event "
            "WHERE resource_type='workspace' AND resource_id=$1 AND action='workspace.create' "
            "ORDER BY id DESC LIMIT 1",
            [SysWsId]
        ),
    ?assertEqual(<<"enterprise_integration_system">>, SysRole),
    SysDetail = jsone:decode(SysDetailRaw),
    ?assertEqual(<<"integration_system">>, maps:get(<<"source_kind">>, SysDetail)),
    ?assertEqual(?SYS_A, maps:get(<<"source_id">>, SysDetail)),
    ?assertEqual(false, maps:is_key(<<"application_id">>, SysDetail)),
    ?assertEqual(false, maps:is_key(<<"origin_application_id">>, SysDetail)),
    %% App workspace create：detail 原键 application_id 保留 + source 双键追加
    AppCtx = app_ctx(State),
    AppWsBody = #{<<"owner_user_id">> => ?OWNER_A, <<"name">> => <<"be06-app-ws">>},
    {ok, 200, AppWsJson, []} = enterprise_workspace_write_logic:write_tx(
        C,
        AppCtx,
        create,
        <<"be06-ws-key-2">>,
        digest(<<"POST">>, <<"/api/internal/v1/workspaces">>, AppWsBody),
        0,
        AppWsBody
    ),
    AppWsId = maps:get(<<"workspace_id">>, jsone:decode(AppWsJson)),
    {ok, _, [{AppRole, AppDetailRaw}]} =
        epgsql:equery(
            C,
            "SELECT actor_role, detail FROM enterprise_audit_event "
            "WHERE resource_type='workspace' AND resource_id=$1 AND action='workspace.create' "
            "ORDER BY id DESC LIMIT 1",
            [AppWsId]
        ),
    ?assertEqual(<<"enterprise_application">>, AppRole),
    AppDetail = jsone:decode(AppDetailRaw),
    ?assertEqual(maps:get(app_id, State), maps:get(<<"application_id">>, AppDetail)),
    ?assertEqual(maps:get(app_id, State), maps:get(<<"origin_application_id">>, AppDetail)),
    ?assertEqual(<<"application">>, maps:get(<<"source_kind">>, AppDetail)),
    ?assertEqual(maps:get(app_id, State), maps:get(<<"source_id">>, AppDetail)),
    %% ibs_ channel create（creator 须为 ws active 成员）。eunit VM 无 app
    %% PG 池——workspace_guard 的 autocommit 归属解析（elib_pg:one → query_ro
    %% 连接池 seam）不可用；mock resolver 返回本 ws（守卫的 archived 判定
    %% 仍走真实 FOR UPDATE 查询，与 full_api meck elib_oss 同款套件级 mock）。
    %% T05 起 setup 已套件级 mock resolver（恒等返回 workspace 目标）；
    %% 本段沿用该 mock（若未装则自装并负责卸载），其余目标 passthrough 同款。
    OwnResolverMock =
        try
            ok = meck:new(workspace_resolver, [passthrough, no_link]),
            ok = meck:expect(workspace_resolver, resolve_workspace, fun
                ({workspace, WsId}) -> {ok, WsId};
                (Target) -> meck:passthrough([Target])
            end),
            true
        catch
            error:{already_started, _} ->
                false
        end,
    ChBody = #{
        <<"workspace_id">> => ?WS_A1,
        <<"creator_user_id">> => ?H_A1,
        <<"name">> => <<"be06-sys-ch">>
    },
    Res =
        try
            {
                enterprise_channel_write_logic:write_tx(
                    C,
                    SysCtx,
                    create,
                    <<"be06-ch-key-1">>,
                    digest(<<"POST">>, <<"/api/internal/v1/channels">>, ChBody),
                    0,
                    ChBody
                ),
                begin
                    AppChBody = #{
                        <<"workspace_id">> => ?WS_A1,
                        <<"creator_user_id">> => ?H_A1,
                        <<"name">> => <<"be06-app-ch">>
                    },
                    enterprise_channel_write_logic:write_tx(
                        C,
                        AppCtx,
                        create,
                        <<"be06-ch-key-2">>,
                        digest(<<"POST">>, <<"/api/internal/v1/channels">>, AppChBody),
                        0,
                        AppChBody
                    )
                end
            }
        after
            OwnResolverMock andalso meck:unload(workspace_resolver)
        end,
    {{ok, 200, SysChJson, []}, {ok, 200, AppChJson, []}} = Res,
    SysChId = maps:get(<<"channel_id">>, jsone:decode(SysChJson)),
    {ok, _, [{SysChRole, _}]} =
        epgsql:equery(
            C,
            "SELECT actor_role, detail FROM enterprise_audit_event "
            "WHERE resource_type='channel' AND resource_id=$1 AND action='channel.create' "
            "ORDER BY id DESC LIMIT 1",
            [SysChId]
        ),
    ?assertEqual(<<"enterprise_integration_system">>, SysChRole),
    %% App channel create：actor_role 保持 enterprise_application（回归）
    AppChId = maps:get(<<"channel_id">>, jsone:decode(AppChJson)),
    {ok, _, [{AppChRole, AppChDetailRaw}]} =
        epgsql:equery(
            C,
            "SELECT actor_role, detail FROM enterprise_audit_event "
            "WHERE resource_type='channel' AND resource_id=$1 AND action='channel.create' "
            "ORDER BY id DESC LIMIT 1",
            [AppChId]
        ),
    ?assertEqual(<<"enterprise_application">>, AppChRole),
    AppChDetail = jsone:decode(AppChDetailRaw),
    ?assertEqual(maps:get(app_id, State), maps:get(<<"application_id">>, AppChDetail)),
    ?assertEqual(<<"application">>, maps:get(<<"source_kind">>, AppChDetail)),
    ok.

%%%===================================================================
%%% Helpers
%%%===================================================================

conn(State) -> maps:get(conn, State).

digest(Method, Path, Body) ->
    {ok, Hash} = enterprise_internal_idempotency:request_digest(Method, Path, jsone:encode(Body)),
    Hash.

cursor_payload(Cursor) ->
    [EncPayload, _Mac] = binary:split(Cursor, <<".">>, [global]),
    PayloadBin = base64:decode(EncPayload, #{padding => false, mode => urlsafe}),
    jsone:decode(PayloadBin).

exec(C, IoData) ->
    Sql = iolist_to_binary(IoData),
    case epgsql:equery(C, Sql, []) of
        {ok, _, _} -> ok;
        {ok, _} -> ok;
        {error, Reason} -> erlang:error({sql_error, Reason, Sql})
    end.

exec_params(C, Sql, Params) ->
    case epgsql:equery(C, Sql, Params) of
        {ok, _, _} -> ok;
        {ok, _} -> ok;
        {error, Reason} -> erlang:error({sql_error, Reason, Sql})
    end.

exec_quiet(C, Sql) ->
    try
        exec(C, Sql)
    catch
        _:_ -> ok
    end.
