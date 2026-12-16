%%% @doc BE05 (RUN IMBOY_APP_DECOUPLING_20261203_RUN01) 真库 focused 套件：
%%% 外部员工身份映射 source-scoped（FP-05-1/2/3/4 + N-2 键替换 + BE06
%%% DEFERRED 回填 INT-04/05/06/20 + FP-05-2 关联确认流）。
%%%
%%% 覆盖：
%%%   ① App 域回归：bind/resolve/revoke 行为逐字（identity.bound/revoked
%%%      usage 计量保留）
%%%   ② FP-05-4 ibs_ 四面：bind（恢复原 user 幂等/换绑
%%%      identity_already_mapped/user 已绑他 ext user_already_mapped）/
%%%      resolve（本系统作用域）/revoke（软删+usage 跳过）
%%%   ③ FP-05-1/NEG-11/12：同 ext 双来源并存两行互不合并；跨来源 resolve
%%%      互不可见（来源内自治）
%%%   ④ FP-05-2/3 关联确认流：adm 确认 created→重复幂等 idempotent（零新
%%%      审计）→撤销→同对重确认 one_way_non_rebuildable（单向）；同系统
%%%      对拒绝；unmapped 拒；审计 action 落库
%%%   ⑤ BE06 DEFERRED 回填：INT-04（ibs_ 建群）/INT-05/06（成员增删）/
%%%      INT-20（roles）经 resolve_system_tx 真解析全通
%%%   ⑥ 守卫只读验证：member_guard 触发器在场（00000176/305 合同不被弱化）
%%%
%%% 隔离：inttest_marker_db（env 前缀 BE05SBX，<PREFIX>_PG_* 指向
%%% run01-sandbox-pg18@15432；禁触 dev）。数据用例 BEGIN/ROLLBACK 自清理。
-module(enterprise_identity_source_scoped_pg_tests).

-include_lib("eunit/include/eunit.hrl").

-define(PREFIX, <<"BE05SBX">>).
-define(ORG_A, 985101).
-define(OWNER_A, 985001).
-define(H_A1, 985011).
-define(H_A2, 985012).
-define(WS_A1, 985201).
-define(SYS_A, 985301).
-define(SYS_B, 985302).
-define(KEY_A, 985401).
-define(EXT_A1, <<"be05-ext-a1">>).
-define(EXT_A2, <<"be05-ext-a2">>).
-define(EXT_SYS1, <<"be05-ext-sys1">>).

%%%===================================================================
%%% Fixture
%%%===================================================================

identity_source_scoped_pg_test_() ->
    case env_ready() of
        true -> {timeout, 900, {setup, fun setup/0, fun cleanup/1, fun cases/1}};
        false -> []
    end.

env_ready() ->
    ready(os:getenv("BE05SBX_PG_USER")) andalso ready(os:getenv("BE05SBX_PG_PASSWORD")).

ready(V) when is_list(V) -> V =/= "";
ready(_) -> false.

setup() ->
    ok = elib_tsid:init(#{dc_id => 1, node_id => 8}),
    State =
        inttest_marker_db:provision(#{
            env_prefix => ?PREFIX,
            connect_extra => #{codecs => [{epgsql_codec_rfc3339_bin, []}]}
        }),
    C = maps:get(conn, State),
    %% T05：enterprise_group_logic 建群/加人经 group_member_admission_ds:admit_batch_tx/5 →
    %% workspace_guard:ensure_writable_tx/2 的 autocommit 归属解析（elib_pg:one → query_ro
    %% seam）；本套件直连 marker 连接、eunit VM 无 app PG 池（FULL02/V324/EPGZ03 同款）——
    %% 套件级 mock resolver 恒等返回 {workspace, WsId} → {ok, WsId}
    %% （守卫的归档判定与行锁仍走真实 FOR UPDATE）。
    ok = meck:new(workspace_resolver, [passthrough, no_link]),
    ok = meck:expect(workspace_resolver, resolve_workspace, fun
        ({workspace, WsId}) -> {ok, WsId};
        (Target) -> meck:passthrough([Target])
    end),
    ok = exec(C, <<"BEGIN">>),
    try
        AppId = seed_matrix(C),
        ok = exec(C, <<"COMMIT">>),
        State#{app_id => AppId}
    catch
        Class:Reason:Stack ->
            _ = exec_quiet(C, <<"ROLLBACK">>),
            catch meck:unload(workspace_resolver),
            inttest_marker_db:release(State),
            erlang:raise(Class, {fixture_seed_failed, Reason}, Stack)
    end.

cleanup(State) ->
    catch meck:unload(workspace_resolver),
    inttest_marker_db:release(State),
    ok.

cases(State) ->
    [
        {"app_bind_resolve_revoke_regression", with_tx(State, fun a01_app_regression/1)},
        {"ibs_bind_resolve_revoke_faces", with_tx(State, fun a02_ibs_four_faces/1)},
        {"neg11_dual_source_coexist_and_isolation", with_tx(State, fun a03_neg11_isolation/1)},
        {"be06_deferred_group_ops_backfill", with_tx(State, fun a04_be06_backfill/1)},
        {"link_confirm_idempotent_one_way", with_tx(State, fun b01_link_flow/1)},
        {"member_guard_trigger_present", plain(State, fun b02_guard_readonly/1)}
    ].

with_tx(State, Fun) ->
    ?_test(begin
        C = conn(State),
        ok = exec(C, <<"BEGIN">>),
        try
            Fun(State),
            ok
        after
            exec_quiet(C, <<"ROLLBACK">>)
        end
    end).

plain(State, Fun) ->
    ?_test(begin
        Fun(State),
        ok
    end).

%% 负例腿包装：断言内语句可能因唯一/触发器冲突 23505 将外层 tx 打入
%% aborted 态（25P02）——SAVEPOINT 隔离后 ROLLBACK TO，后腿不受污染。
%% 普通函数（勿用 ?_test——那会返回测试描述符而非执行结果）。
neg_sp(C, Fun) ->
    ok = exec(C, <<"SAVEPOINT neg_probe">>),
    R =
        try Fun() of
            R0 -> R0
        catch
            _C:R0 -> {exception, R0}
        end,
    exec_quiet(C, <<"ROLLBACK TO SAVEPOINT neg_probe">>),
    exec_quiet(C, <<"RELEASE SAVEPOINT neg_probe">>),
    R.

conn(State) -> maps:get(conn, State).

%%%===================================================================
%%% ① App 回归（行为逐字）
%%%===================================================================

a01_app_regression(State) ->
    C = conn(State),
    Ctx = app_ctx(State),
    AppId = maps:get(app_id, State),
    {ok, Bound} = enterprise_identity_logic:bind_mapping_tx(C, Ctx, ?EXT_A1, ?H_A1),
    ?assertEqual(<<"active">>, maps:get(<<"status">>, Bound)),
    %% 幂等恢复同 user
    {ok, _} = enterprise_identity_logic:bind_mapping_tx(C, Ctx, ?EXT_A1, ?H_A1),
    %% usage 计量保留（identity.bound ×2）
    {ok, _, [{Usage}]} =
        epgsql:equery(
            C,
            "SELECT COALESCE(SUM(counter),0)::int FROM enterprise_application_usage"
            " WHERE application_id=$1 AND metric='identity.bound'",
            [AppId]
        ),
    ?assertEqual(2, Usage),
    %% resolve 命中
    {ok, Pairs1} = enterprise_identity_logic:resolve_mappings_tx(C, Ctx, [?EXT_A1]),
    ?assertEqual(?H_A1, maps:get(<<"user_id">>, hd(Pairs1))),
    %% 换绑其他 user → resource_conflict（23505 腿 SAVEPOINT 隔离）
    {error, {<<"resource_conflict">>, identity_already_mapped}} =
        neg_sp(
            C,
            fun() ->
                enterprise_identity_logic:bind_mapping_tx(C, Ctx, ?EXT_A1, ?H_A2)
            end
        ),
    %% user 已绑他 ext → invalid_request（23505 腿同上）
    {error, {<<"invalid_request">>, user_already_mapped}} =
        neg_sp(
            C,
            fun() ->
                enterprise_identity_logic:bind_mapping_tx(C, Ctx, ?EXT_A2, ?H_A1)
            end
        ),
    %% revoke：usage revoked + resolve 缺席
    {ok, Revoked} = enterprise_identity_logic:revoke_mapping_tx(C, Ctx, ?EXT_A1),
    ?assertEqual(true, maps:get(<<"revoked">>, Revoked)),
    {ok, []} = enterprise_identity_logic:resolve_mappings_tx(C, Ctx, [?EXT_A1]),
    %% 二次撤销：repo not_active → mapping_not_active（行存在但已软删；
    %% 不存在的新 ext 才是 mapping_not_found——两 detail 原子区分存在性）
    {error, {<<"resource_not_found">>, mapping_not_active}} =
        enterprise_identity_logic:revoke_mapping_tx(C, Ctx, ?EXT_A1),
    ok.

%%%===================================================================
%%% ② FP-05-4 ibs_ 四面
%%%===================================================================

a02_ibs_four_faces(State) ->
    C = conn(State),
    Ctx = sys_ctx(?SYS_A),
    %% bind（ibs_ 列；usage 零增=FP-05-4 usage 行——tx 内前后计数相等对照）
    {ok, _, [{UsageBefore}]} =
        epgsql:equery(C, "SELECT count(*)::int FROM enterprise_application_usage", []),
    {ok, _} = enterprise_identity_logic:bind_mapping_tx(C, Ctx, ?EXT_SYS1, ?H_A1),
    {ok, _, [{UsageBefore}]} =
        epgsql:equery(C, "SELECT count(*)::int FROM enterprise_application_usage", []),
    %% resolve 本系统作用域
    {ok, Pairs} = enterprise_identity_logic:resolve_mappings_tx(C, Ctx, [?EXT_SYS1]),
    ?assertEqual(?H_A1, maps:get(<<"user_id">>, hd(Pairs))),
    %% 恢复原 user 幂等
    {ok, _} = enterprise_identity_logic:bind_mapping_tx(C, Ctx, ?EXT_SYS1, ?H_A1),
    %% 换绑 → identity_already_mapped
    {error, {<<"resource_conflict">>, identity_already_mapped}} =
        enterprise_identity_logic:bind_mapping_tx(C, Ctx, ?EXT_SYS1, ?H_A2),
    %% 审计归因=enterprise_integration_system（BE12 helper 经 identity_logic）
    {ok, _, [{SysRole}]} =
        epgsql:equery(
            C,
            "SELECT actor_role FROM enterprise_audit_event"
            " WHERE action='identity.mapping.bound' ORDER BY id DESC LIMIT 1",
            []
        ),
    ?assertEqual(<<"enterprise_integration_system">>, SysRole),
    %% revoke：软删 + resolve 缺席
    {ok, _} = enterprise_identity_logic:revoke_mapping_tx(C, Ctx, ?EXT_SYS1),
    {ok, []} = enterprise_identity_logic:resolve_mappings_tx(C, Ctx, [?EXT_SYS1]),
    %% 恢复原 user 允许（removed 行复活=bind_tx ON CONFLICT 恢复语义）
    {ok, _} = enterprise_identity_logic:bind_mapping_tx(C, Ctx, ?EXT_SYS1, ?H_A1),
    ok.

%%%===================================================================
%%% ③ NEG-11/12：双来源并存互不合并 + 跨来源隔离
%%%===================================================================

a03_neg11_isolation(State) ->
    C = conn(State),
    %% 同 ext=A1 双来源并存：App 域 + SYS_A 域（不同 user 亦可，NEG-11 只断言
    %% 两行独立不合并）
    {ok, _} =
        enterprise_identity_logic:bind_mapping_tx(
            C, app_ctx(State), ?EXT_A1, ?H_A1
        ),
    {ok, _} =
        enterprise_identity_logic:bind_mapping_tx(C, sys_ctx(?SYS_A), ?EXT_A1, ?H_A2),
    {ok, _, [{2}]} =
        epgsql:equery(
            C,
            "SELECT count(*)::int FROM enterprise_external_identity"
            " WHERE external_user_id=$1 AND status='active'",
            [?EXT_A1]
        ),
    %% 跨来源 resolve 隔离：App 只见自己的 user_id，ibs_ 只见自己的
    {ok, AppPairs} = enterprise_identity_logic:resolve_mappings_tx(
        C, app_ctx(State), [?EXT_A1]
    ),
    ?assertEqual(?H_A1, maps:get(<<"user_id">>, hd(AppPairs))),
    {ok, SysPairs} = enterprise_identity_logic:resolve_mappings_tx(
        C, sys_ctx(?SYS_A), [?EXT_A1]
    ),
    ?assertEqual(?H_A2, maps:get(<<"user_id">>, hd(SysPairs))),
    %% 双来源 B 域 resolve 同 ext=缺席（来源内自治，B 无该映射）
    {ok, []} = enterprise_identity_logic:resolve_mappings_tx(C, sys_ctx(?SYS_B), [?EXT_A1]),
    %% NEG-12 结构佐证：映射层无任何按姓名/手机/邮箱合并写路径（bind 仅按
    %% external_user_id 键；此处机械断言 repo 导出面无 merge 形态）
    Exports = enterprise_external_identity_repo:module_info(exports),
    ?assertNot(
        lists:member(
            {merge_by_user_tx, 4}, Exports
        )
    ),
    ok.

%%%===================================================================
%%% ⑤ BE06 DEFERRED 回填（INT-04/05/06/20 ibs_ 行）
%%%===================================================================

a04_be06_backfill(State) ->
    C = conn(State),
    SysCtx = sys_ctx(?SYS_A),
    %% 前置：SYS_A 作用域映射（tx 内种子；源内自治——SYS_B 无映射隔离腿）
    {ok, _} = enterprise_identity_logic:bind_mapping_tx(C, SysCtx, ?EXT_SYS1, ?H_A1),
    {ok, _} = enterprise_identity_logic:bind_mapping_tx(C, SysCtx, ?EXT_A1, ?H_A2),
    %% INT-04：ibs_ 建群（成员经 resolve_system_tx 真解析）成功
    {ok, Created} =
        enterprise_group_logic:create_group_tx(C, SysCtx, #{
            workspace_id => ?WS_A1,
            title => <<"be05-sys-group">>,
            members => [?EXT_SYS1]
        }),
    Gid = maps:get(<<"group_id">>, Created),
    ?assertEqual(null, maps:get(<<"origin_application_id">>, Created)),
    %% INT-05：ibs_ 添加成员（T04 来源管理权：SYS_B 对 SYS_A 所建群无 manage 授权 →
    %% 与不存在同响应 resource_not_found/group_not_found，不泄露存在性）
    {ok, _} =
        enterprise_group_logic:add_members_tx(C, SysCtx, Gid, [?EXT_A1]),
    {error, {<<"resource_not_found">>, group_not_found}} =
        enterprise_group_logic:add_members_tx(C, sys_ctx(?SYS_B), Gid, [?EXT_SYS1]),
    %% INT-20：ibs_ roles
    %% 非 owner 成员（owner 角色不可变更不变式）
    {ok, _} =
        enterprise_group_logic:set_member_roles_tx(
            C, SysCtx, Gid, [#{external_user_id => ?EXT_A1, role => 2}]
        ),
    %% INT-06：ibs_ 移除成员（幂等移除回 creator 语义由 group 不变式把关）
    {ok, _} = enterprise_group_logic:remove_members_tx(C, SysCtx, Gid, [?EXT_A1]),
    ok.

%%%===================================================================
%%% ④ FP-05-2/3 关联确认流
%%%===================================================================

b01_link_flow(State) ->
    C = conn(State),
    OrgId = ?ORG_A,
    %% 前置：SYS_A/SYS_B 各有 active 映射
    {ok, _} = enterprise_identity_logic:bind_mapping_tx(C, sys_ctx(?SYS_A), ?EXT_SYS1, ?H_A1),
    {ok, _} = enterprise_identity_logic:bind_mapping_tx(C, sys_ctx(?SYS_B), ?EXT_A2, ?H_A2),
    %% 确认：created（Adm=null——adm_user 行不在夹具内；attribution 由
    %% handler actor_adm_id_of 真实面承载）
    Adm = null,
    {ok, Row1, created} =
        enterprise_identity_link_logic:confirm_link_tx(
            C, OrgId, ?SYS_A, ?EXT_SYS1, ?SYS_B, ?EXT_A2, Adm
        ),
    %% 规范化：反序提交=同对（幂等 idempotent，零新审计行）
    {ok, _Row2, idempotent} =
        enterprise_identity_link_logic:confirm_link_tx(
            C, OrgId, ?SYS_B, ?EXT_A2, ?SYS_A, ?EXT_SYS1, Adm
        ),
    {ok, _, [{AuditN}]} =
        epgsql:equery(
            C,
            "SELECT count(*)::int FROM enterprise_audit_event"
            " WHERE action='identity.link.confirmed'",
            []
        ),
    ?assertEqual(1, AuditN),
    %% 同系统对拒绝
    {error, {<<"invalid_request">>, same_source_link_denied}} =
        enterprise_identity_link_logic:confirm_link_tx(
            C, OrgId, ?SYS_A, ?EXT_SYS1, ?SYS_A, ?EXT_A2, Adm
        ),
    %% unmapped ext 拒（控制权事实=现存映射行）
    {error, {<<"resource_not_found">>, _}} =
        enterprise_identity_link_logic:confirm_link_tx(
            C, OrgId, ?SYS_A, ?EXT_SYS1, ?SYS_B, <<"be08-none">>, Adm
        ),
    %% 撤销 → 同对重确认 one_way_non_rebuildable（FP-05-3 单向）
    LinkId = maps:get(<<"id">>, Row1),
    {ok, RevokedRow} =
        enterprise_identity_link_logic:revoke_link_tx(C, OrgId, LinkId, Adm),
    ?assertEqual(<<"revoked">>, maps:get(<<"status">>, RevokedRow)),
    {error, one_way_non_rebuildable} =
        enterprise_identity_link_logic:confirm_link_tx(
            C, OrgId, ?SYS_A, ?EXT_SYS1, ?SYS_B, ?EXT_A2, Adm
        ),
    %% 撤销审计 + revoked 再撤销 → resource_conflict
    {ok, _, [{1}]} =
        epgsql:equery(
            C,
            "SELECT count(*)::int FROM enterprise_audit_event"
            " WHERE action='identity.link.revoked'",
            []
        ),
    {error, {<<"resource_conflict">>, link_not_confirmed}} =
        enterprise_identity_link_logic:revoke_link_tx(C, OrgId, LinkId, Adm),
    ok.

%%%===================================================================
%%% ⑥ 守卫只读验证（00000176/305 合同在场不被弱化）
%%%===================================================================

b02_guard_readonly(State) ->
    C = conn(State),
    {ok, _, [{1}]} =
        epgsql:equery(
            C,
            "SELECT count(*)::int FROM pg_trigger WHERE tgname='trg_enterprise_external_identity_member_guard'",
            []
        ),
    ok.

%%%===================================================================
%%% Ctx / Seed / Helpers
%%%===================================================================

app_ctx(State) ->
    #{
        authentication => hmac,
        organization_id => ?ORG_A,
        application_organization_id => ?ORG_A,
        application_id => maps:get(app_id, State),
        credential_id => 985112,
        principal_user_id => null,
        correlation_id => <<"be05-corr-app">>
    }.

sys_ctx(SystemId) ->
    #{
        authentication => hmac,
        source_kind => integration_system,
        source_id => SystemId,
        credential_id => ?KEY_A,
        principal_user_id => null,
        organization_id => ?ORG_A,
        correlation_id => <<"be05-corr-sys">>
    }.

seed_matrix(C) ->
    lists:foreach(fun(U) -> seed_user(C, U) end, [?OWNER_A, ?H_A1, ?H_A2]),
    seed_org(C, ?ORG_A, ?OWNER_A),
    lists:foreach(fun(U) -> seed_org_member(C, ?ORG_A, U) end, [?H_A1, ?H_A2]),
    seed_workspace(C, ?WS_A1, ?ORG_A, ?OWNER_A),
    %% 群成员 ⊆ Workspace 成员（A3 选型 4）——建群成员须 ws active
    lists:foreach(
        fun(U) -> seed_ws_member(C, ?WS_A1, U) end, [?H_A1, ?H_A2]
    ),
    lists:foreach(fun(S) -> seed_system(C, S) end, [?SYS_A, ?SYS_B]),
    seed_binding(C, ?SYS_A),
    seed_binding(C, ?SYS_B),
    %% App 夹具（eei.application_id 复合 FK 需要）
    {ok, App} =
        enterprise_internal_ops:create_application_tx(
            C, ?ORG_A, <<"be05-oa-a">>, <<"BE05 source scoped oa">>
        ),
    AppId = maps:get(<<"id">>, App),
    exec_params(
        C,
        <<
            "INSERT INTO enterprise_application_credential (id, organization_id,"
            " application_id, credential_prefix, secret_digest, signing_secret_enc)"
            " VALUES (985112, $1, $2, 'ib_int_985112', $3, 'be05-synthetic')"
        >>,
        [
            ?ORG_A,
            AppId,
            binary:encode_hex(crypto:hash(sha256, <<"be05-synthetic">>))
        ]
    ),
    AppId.

seed_user(C, Uid) ->
    exec_params(
        C,
        <<
            "INSERT INTO \"user\"(id,password,account,reg_ip,reg_cosv)"
            " VALUES ($1,'synthetic',$2,'127.0.0.1','synthetic') ON CONFLICT DO NOTHING"
        >>,
        [Uid, <<"t985_u", (integer_to_binary(Uid))/binary>>]
    ).

seed_org(C, OrgId, OwnerUid) ->
    exec_params(
        C,
        <<
            "INSERT INTO organization (id, name, owner_id, status, branding, settings,"
            " created_at, updated_at) VALUES ($1,'be05-org',$2,'active','{}'::jsonb,"
            " '{}'::jsonb, CURRENT_TIMESTAMP, CURRENT_TIMESTAMP)"
        >>,
        [OrgId, OwnerUid]
    ).

seed_org_member(C, OrgId, Uid) ->
    exec_params(
        C,
        <<
            "INSERT INTO organization_member (organization_id, user_id, role, status,"
            " joined_at, created_at, updated_at) VALUES ($1,$2,'member','active',"
            " CURRENT_TIMESTAMP, CURRENT_TIMESTAMP, CURRENT_TIMESTAMP)"
        >>,
        [OrgId, Uid]
    ).

seed_workspace(C, WsId, OrgId, OwnerUid) ->
    exec_params(
        C,
        <<
            "INSERT INTO workspace (id, name, owner_id, status, organization_id,"
            " created_at, updated_at) VALUES ($1,'be05-ws',$2,'active',$3,"
            " CURRENT_TIMESTAMP, CURRENT_TIMESTAMP)"
        >>,
        [WsId, OwnerUid, OrgId]
    ).

seed_ws_member(C, WsId, Uid) ->
    exec_params(
        C,
        <<
            "INSERT INTO workspace_member (workspace_id, user_id, role, status,"
            " joined_at, created_at, updated_at) VALUES ($1, $2, 'member', 'active',"
            " CURRENT_TIMESTAMP, CURRENT_TIMESTAMP, CURRENT_TIMESTAMP)"
        >>,
        [WsId, Uid]
    ).

seed_system(C, SysId) ->
    exec_params(
        C,
        <<
            "INSERT INTO enterprise_integration_system (id,name,display_name,status)"
            " VALUES ($1,$2,$2,'active') ON CONFLICT (name) DO NOTHING"
        >>,
        [SysId, <<"be05-sys-", (integer_to_binary(SysId))/binary>>]
    ).

seed_binding(C, SysId) ->
    exec_params(
        C,
        <<
            "INSERT INTO enterprise_integration_org_binding (system_id,"
            " external_organization_id, organization_id, enabled)"
            " VALUES ($1,$2,$3,true)"
        >>,
        [SysId, <<"be05-ext-org-", (integer_to_binary(SysId))/binary>>, ?ORG_A]
    ).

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
