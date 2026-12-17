%%% @doc OA 免人工接入端到端真实 HTTP+PG 验收（RUN IMBOY-OA-ZERO-TOUCH-V2 / P05）。
%%%
%%% 全链：fresh ibs_ 系统（无 binding/无 source）→ INT-43 首同步自举
%%% （pending_claim 组织）→ INT-45/47 立即读回（G1/PR#230 锚）→ INT-57
%%% 批量开通（建号+claim+投影）→ Owner 边界（owner 恒 pending_claim，
%%% confirmed_owner 恒 NULL）→ **真实短信验证码登录闭环**（HTTP getcode→
%%% 库取码→HTTP login→同 user_id；sms 外发通道在 send_code 内 try/catch
%%% 容错不阻塞落库，不 Mock 查找/认证核心）。
%%%
%%% 执行：`IMBOYENV=test INTBE02_INTTEST_PG_HOST=127.0.0.1
%%% INTBE02_INTTEST_PG_PORT=15432 INTBE02_INTTEST_PG_USER=…
%%% INTBE02_INTTEST_PG_PASSWORD=… make eunit t=enterprise_oa_zero_touch_e2e_http_tests`。
-module(enterprise_oa_zero_touch_e2e_http_tests).

-include_lib("eunit/include/eunit.hrl").

-define(SYS_ID, 995911).
-define(KEY_PREFIX, <<"ibs_995912">>).
-define(KEY_SECRET, <<"e2e-zero-touch-signing-secret-0123456789">>).
-define(EXT_ORG, <<"e2e-org-1">>).
-define(SYNC_PATH, <<"/api/internal/v1/directory/sync">>).
-define(PROV_PATH, <<"/api/internal/v1/directory/persons/provision">>).
-define(ADMIN_EXT, <<"e2e-admin">>).
-define(ADMIN_MOB, <<"13811111111">>).
-define(USER_EXT, <<"e2e-user-1">>).
-define(USER_MOB, <<"13822222222">>).
-define(USER_CANON, <<"+86", ?USER_MOB/binary>>).

%%%===================================================================
%%% Suite
%%%===================================================================

oa_zero_touch_e2e_test_() ->
    {timeout, 900, {setup, fun setup/0, fun teardown/1, fun build_cases/1}}.

setup() ->
    State0 = intbe02_sso_support:setup_all(),
    %% 真实 getcode 链的防轰炸守卫（imboy_rate_limit:check(per_minute_once, …)）。
    %% throttle 作用域由 -config 的 throttle.rates 在 app boot 装配（1/分钟）；
    %% 本套件每个手机号只发一次码且键私有，保持节点原速率即可。作用域若
    %% 不存在（裸夹具场景）则按高配额补建——绝不降级成 meck。
    case throttle:setup(per_minute_once, 100000, per_minute) of
        ok -> ok;
        {error, {configuration_mismatch, per_minute_once}} -> ok;
        {error, Other} -> erlang:error({per_minute_once_setup_failed, Other})
    end,
    Conn = maps:get(conn, State0),
    %% fresh ibs_ 系统：无 binding、无 directory source（零触起点）
    {ok, _} =
        elib_pg:query(
            Conn,
            <<
                "INSERT INTO enterprise_integration_system"
                " (id, name, display_name, status)"
                " VALUES ($1, 'e2e-zero-sys', 'E2E Zero Touch', 'active')"
                " ON CONFLICT (id) DO NOTHING"
            >>,
            [?SYS_ID]
        ),
    {ok, Credential} =
        enterprise_integration_access_key_repo:create_tx(
            Conn, ?SYS_ID, ?KEY_PREFIX, ?KEY_SECRET, undefined, null
        ),
    State0#{e2e_cred_id => maps:get(<<"id">>, Credential)}.

teardown(State) ->
    intbe02_http_support:teardown_all(State).

build_cases(State) ->
    ok = intbe02_http_support:cover(<<"INT-43">>, State),
    ok = intbe02_http_support:cover(<<"INT-45">>, State),
    ok = intbe02_http_support:cover(<<"INT-47">>, State),
    ok = intbe02_http_support:cover(<<"INT-57">>, State),
    [
        {<<"E2E-01 bootstrap: first sync creates pending_claim org">>, fun() ->
            t_bootstrap(State)
        end},
        {<<"E2E-02 INT-45 organizations readable without owner confirmation">>, fun() ->
            t_read_orgs(State)
        end},
        {<<"E2E-03 INT-47 persons readable">>, fun() -> t_read_persons(State) end},
        {<<"E2E-04 INT-57 provision admin+user -> linked created + projected">>, fun() ->
            t_provision(State)
        end},
        {<<"E2E-05 owner boundary: owner_id null + confirmed_owner null">>, fun() ->
            t_owner_boundary(State)
        end},
        {<<"E2E-06 real SMS login closure: getcode->login -> same user_id">>, fun() ->
            t_login_closure(State)
        end},
        {<<"E2E-07 16-step zero-touch journey (A-M mapping, eight tables)">>, fun() ->
            t_journey_16(State)
        end}
    ].

%%%===================================================================
%%% Cases
%%%===================================================================

t_bootstrap(State) ->
    Body =
        #{
            <<"organization">> =>
                #{
                    <<"external_id">> => ?EXT_ORG,
                    <<"name">> => <<"E2E Zero Touch Co">>,
                    <<"version">> => 1,
                    <<"owner_external_user_id">> => ?ADMIN_EXT
                },
            <<"departments">> => [],
            <<"persons">> =>
                [
                    #{
                        <<"external_user_id">> => ?ADMIN_EXT,
                        <<"display_name">> => <<"E2E Admin">>,
                        <<"source_status">> => <<"active">>,
                        <<"source_version">> => 1,
                        <<"membership">> =>
                            #{
                                <<"version">> => 1,
                                <<"status">> => <<"active">>,
                                <<"department_external_ids">> => []
                            }
                    },
                    #{
                        <<"external_user_id">> => ?USER_EXT,
                        <<"display_name">> => <<"E2E User One">>,
                        <<"source_status">> => <<"active">>,
                        <<"source_version">> => 1,
                        <<"membership">> =>
                            #{
                                <<"version">> => 1,
                                <<"status">> => <<"active">>,
                                <<"department_external_ids">> => []
                            }
                    }
                ]
        },
    R = sys_post(State, ?SYNC_PATH, Body, <<"e2e-sync-1">>),
    ?assertEqual(200, maps:get(status, R), {r, R}),
    Json = json(R),
    ?assertEqual(true, maps:get(<<"synced">>, Json)),
    OrgId = maps:get(<<"organization_id">>, Json),
    ?assert(is_integer(OrgId)),
    Conn = conn(State),
    %% 00000306 的域拆分不变量：(status, owner_claim_status) 两列独立——
    %% 组织状态仍是 active（可被业务读取），Owner 认领态才是 pending_claim
    %% 且 owner_id 恒 NULL（ck_organization_owner_claim_status 同源约束）。
    {ok, [Org]} =
        elib_pg:query(
            Conn,
            <<"SELECT status, owner_claim_status, owner_id FROM organization WHERE id=$1">>,
            [OrgId]
        ),
    ?assertEqual(<<"active">>, maps:get(<<"status">>, Org), {org, Org}),
    ?assertEqual(<<"pending_claim">>, maps:get(<<"owner_claim_status">>, Org), {org, Org}),
    ?assertEqual(null, maps:get(<<"owner_id">>, Org), {org, Org}),
    ok.

t_read_orgs(State) ->
    R = sys_get(State, <<"/api/internal/v1/directory/organizations">>),
    ?assertEqual(200, maps:get(status, R), {r, R}),
    Items = maps:get(<<"items">>, json(R)),
    ?assert(
        lists:any(
            fun(#{<<"external_organization_id">> := Ext}) -> Ext =:= ?EXT_ORG end,
            Items
        ),
        {items, Items}
    ),
    ok.

t_read_persons(State) ->
    R =
        sys_get(
            State,
            <<"/api/internal/v1/directory/persons?external_organization_id=", ?EXT_ORG/binary>>
        ),
    ?assertEqual(200, maps:get(status, R), {r, R}),
    Items = maps:get(<<"items">>, json(R)),
    ?assertEqual(2, length(Items), {items, Items}),
    ok.

t_provision(State) ->
    Body =
        #{
            <<"persons">> => [
                #{<<"external_user_id">> => ?ADMIN_EXT, <<"mobile">> => ?ADMIN_MOB},
                #{<<"external_user_id">> => ?USER_EXT, <<"mobile">> => ?USER_MOB}
            ]
        },
    R = sys_post(State, ?PROV_PATH, Body, <<"e2e-prov-1">>),
    ?assertEqual(200, maps:get(status, R), {r, R}),
    Json = json(R),
    ?assertEqual(2, maps:get(<<"linked">>, Json), {json, Json}),
    Items = maps:get(<<"items">>, Json),
    lists:foreach(
        fun(Item) ->
            ?assertEqual(<<"linked">>, maps:get(<<"status">>, Item), {item, Item}),
            ?assertEqual(<<"created">>, maps:get(<<"outcome">>, Item))
        end,
        Items
    ),
    OrgId = org_id(State),
    UidU = user_id_of(?USER_EXT, Items),
    Conn = conn(State),
    {ok, [MemU]} =
        elib_pg:query(
            Conn,
            <<
                "SELECT status FROM organization_member"
                " WHERE organization_id=$1 AND user_id=$2"
            >>,
            [OrgId, UidU]
        ),
    ?assertEqual(<<"active">>, maps:get(<<"status">>, MemU)),
    ok.

t_owner_boundary(State) ->
    Conn = conn(State),
    {ok, [Binding]} =
        elib_pg:query(
            Conn,
            <<
                "SELECT confirmed_owner_user_id FROM enterprise_integration_org_binding"
                " WHERE system_id=$1 AND external_organization_id=$2"
            >>,
            [?SYS_ID, ?EXT_ORG]
        ),
    ?assertEqual(null, maps:get(<<"confirmed_owner_user_id">>, Binding)),
    {ok, [Org]} =
        elib_pg:query(
            Conn,
            <<
                "SELECT o.status, o.owner_claim_status, o.owner_id FROM organization o,"
                " enterprise_integration_org_binding b"
                " WHERE b.system_id=$1 AND b.organization_id=o.id"
            >>,
            [?SYS_ID]
        ),
    ?assertEqual(<<"active">>, maps:get(<<"status">>, Org), {org, Org}),
    ?assertEqual(<<"pending_claim">>, maps:get(<<"owner_claim_status">>, Org), {org, Org}),
    ?assertEqual(null, maps:get(<<"owner_id">>, Org), {org, Org}),
    ok.

t_login_closure(State) ->
    Conn = conn(State),
    {ok, [Person]} =
        elib_pg:query(
            Conn,
            <<
                "SELECT user_id FROM enterprise_source_person"
                " WHERE source_kind='integration_system' AND source_id=$1"
                " AND external_user_id=$2"
            >>,
            [?SYS_ID, ?USER_EXT]
        ),
    ExpectedUid = maps:get(<<"user_id">>, Person),
    ?assert(is_integer(ExpectedUid)),
    %% ①-③ 真实 passport 链：HTTP 发码 → 库取码 → HTTP 短信登录。
    LoginPayload = sms_login(State, ?USER_CANON),
    %% 登录成功 payload 的账号标识键是 uid/user_id（login_resp_with_tokens），
    %% 不是 id。
    ?assertEqual(
        ExpectedUid, maps:get(<<"user_id">>, LoginPayload), {login_payload, LoginPayload}
    ),
    ok.

%%%===================================================================
%%% E2E-07 — 16-step zero-touch journey（P09 验收主线）
%%%
%%% 步骤↔验收项 A-M 映射（A=域隔离/凭证；B=自举与可读；C=批量开通；
%%% D=幂等重放；E=同号幂等；F=异号拒绝；G=存量不接管；H=Owner 边界；
%%% I=本人短信登录；J=配对消费；K=八表投影；L=混合批隔离；
%%% M=审计/幂等/终态不变量）见 CHECKPOINT CP-8。
%%%===================================================================

t_journey_16(State) ->
    J0 = journey_ctx(),
    J1 = journey_steps_1_4(State, J0),
    J2 = journey_steps_5_8(State, J1),
    J3 = journey_steps_9_12(State, J2),
    ok = journey_steps_13_16(State, J3),
    ok.

journey_ctx() ->
    #{
        org => <<"e2e-journey-org">>,
        admin_ext => <<"e2e-j-admin">>,
        admin_mob => <<"13833330001">>,
        user_ext => <<"e2e-j-user">>,
        user_mob => <<"13833330002">>,
        legacy_ext => <<"e2e-j-legacy">>,
        legacy_mob => <<"13833330003">>,
        new_ext => <<"e2e-j-new">>,
        new_mob => <<"13833330004">>,
        ghost_ext => <<"e2e-j-ghost">>,
        bad_ext => <<"e2e-j-bad">>,
        legacy_uid => 995921
    }.

%% ①②③④：零触起点 → 自举 → 可读 → 域隔离。
journey_steps_1_4(State, J) ->
    Org = maps:get(org, J),
    AdminExt = maps:get(admin_ext, J),
    AdminMob = maps:get(admin_mob, J),
    %% ① (A) 零触起点：系统/密钥 active；该外部组织无 binding。
    ?assertEqual(
        <<"active">>,
        one_col(State, <<"SELECT status AS v FROM enterprise_integration_system WHERE id=$1">>, [
            ?SYS_ID
        ])
    ),
    ?assertEqual(
        <<"active">>,
        one_col(
            State,
            <<
                "SELECT status AS v FROM enterprise_integration_access_key"
                " WHERE integration_system_id=$1 ORDER BY id LIMIT 1"
            >>,
            [?SYS_ID]
        )
    ),
    ?assertEqual(
        0,
        one_col(
            State,
            <<
                "SELECT count(*)::int AS v FROM enterprise_integration_org_binding"
                " WHERE system_id=$1 AND external_organization_id=$2"
            >>,
            [?SYS_ID, Org]
        )
    ),
    %% ② (B) INT-43 首同步自举：4 人入目录，组织 pending_claim + owner NULL。
    SyncBody =
        journey_sync_body(Org, [
            {AdminExt, <<"J Admin">>},
            {maps:get(user_ext, J), <<"J User">>},
            {maps:get(legacy_ext, J), <<"J Legacy">>},
            {maps:get(new_ext, J), <<"J New">>}
        ]),
    RSync = sys_post_org(State, Org, ?SYNC_PATH, SyncBody, <<"e2e-j-sync-1">>),
    ?assertEqual(200, maps:get(status, RSync), {sync, RSync}),
    ?assertEqual(true, maps:get(<<"synced">>, json(RSync))),
    OrgId = org_id_of(State, Org),
    OrgRow = org_owner_row(State, OrgId),
    ?assertEqual(<<"active">>, maps:get(<<"status">>, OrgRow), {org, OrgRow}),
    ?assertEqual(<<"pending_claim">>, maps:get(<<"owner_claim_status">>, OrgRow), {org, OrgRow}),
    ?assertEqual(null, maps:get(<<"owner_id">>, OrgRow), {org, OrgRow}),
    %% ③ (B) 无 owner 确认即可读：INT-45 组织在列、INT-47 人员 4 行。
    ROrgs = sys_get_org(State, Org, <<"/api/internal/v1/directory/organizations">>),
    ?assertEqual(200, maps:get(status, ROrgs), {orgs, ROrgs}),
    ?assert(
        lists:any(
            fun(#{<<"external_organization_id">> := E}) -> E =:= Org end,
            maps:get(<<"items">>, json(ROrgs))
        )
    ),
    RPersons =
        sys_get_org(
            State,
            Org,
            <<"/api/internal/v1/directory/persons?external_organization_id=", Org/binary>>
        ),
    ?assertEqual(200, maps:get(status, RPersons), {persons, RPersons}),
    ?assertEqual(4, length(maps:get(<<"items">>, json(RPersons))), {r, RPersons}),
    %% ④ (A) 域隔离：ib_int_ 应用凭证已退役，parse 层即 invalid_credential(401)；
    %% 只有 ibs_ 系统凭证可开通（无兼容、无回退）。
    AppHeaders = maps:merge(
        intbe02_http_support:auth(maps:get(cred_a, State)),
        intbe02_http_support:idem(<<"e2e-j-app-1">>)
    ),
    RApp =
        intbe02_http_support:http(
            maps:get(port, State),
            <<"POST">>,
            ?PROV_PATH,
            persons_body([{AdminExt, AdminMob}]),
            AppHeaders
        ),
    ?assertEqual(401, maps:get(status, RApp), {app_domain, RApp}),
    ?assertEqual(
        <<"invalid_credential">>,
        maps:get(<<"code">>, maps:get(<<"error">>, json(RApp)))
    ),
    J#{org_id => OrgId}.

%% ⑤⑥⑦⑧：批量开通 → 幂等重放 → 同号幂等 → 异号拒绝。
journey_steps_5_8(State, J) ->
    Org = maps:get(org, J),
    OrgId = maps:get(org_id, J),
    AdminExt = maps:get(admin_ext, J),
    UserExt = maps:get(user_ext, J),
    UserMob = maps:get(user_mob, J),
    %% ⑤ (C) B 态建号 + claim + 投影：admin 与 user 两人。
    B5 = persons_body([
        {AdminExt, maps:get(admin_mob, J)},
        {UserExt, UserMob}
    ]),
    R5 = sys_post_org(State, Org, ?PROV_PATH, B5, <<"e2e-j-prov-1">>),
    ?assertEqual(200, maps:get(status, R5), {prov1, R5}),
    ?assertEqual(2, maps:get(<<"linked">>, json(R5)), {json, json(R5)}),
    UidAdmin = item_uid(R5, AdminExt),
    UidUser = item_uid(R5, UserExt),
    ?assert(UidAdmin =/= UidUser, {uids, UidAdmin, UidUser}),
    %% ⑥ (D) 同 key 同 body → 字节级 replay + 头；审计零新增。
    R6 = sys_post_org(State, Org, ?PROV_PATH, B5, <<"e2e-j-prov-1">>),
    ?assertEqual(200, maps:get(status, R6), {replay, R6}),
    ?assertEqual(maps:get(body, R5), maps:get(body, R6)),
    ?assert(
        maps:is_key(<<"idempotent-replayed">>, maps:get(headers, R6)),
        {hdr, maps:get(headers, R6)}
    ),
    ?assertEqual(1, provision_audit_count(State, OrgId)),
    %% ⑦ (E) 新 key 同号 → A 幂等，不建第二个账号。
    R7 =
        sys_post_org(State, Org, ?PROV_PATH, persons_body([{UserExt, UserMob}]), <<
            "e2e-j-prov-2"
        >>),
    ?assertEqual(200, maps:get(status, R7), {prov2, R7}),
    ?assertEqual(UidUser, item_uid(R7, UserExt)),
    ?assertEqual(<<"claimed_existing">>, item_outcome(R7, UserExt)),
    %% ⑧ (F) 已绑定异号 → mobile_mismatch，账号 mobile 不被修改。
    R8 =
        sys_post_org(State, Org, ?PROV_PATH, persons_body([{UserExt, <<"13933330002">>}]), <<
            "e2e-j-prov-3"
        >>),
    ?assertEqual(200, maps:get(status, R8), {prov3, R8}),
    ?assertEqual(<<"conflict">>, item_status(R8, UserExt)),
    ?assertEqual(<<"mobile_mismatch">>, item_code(R8, UserExt)),
    ?assertEqual(
        canon(UserMob),
        one_col(State, <<"SELECT mobile AS v FROM \"user\" WHERE id=$1">>, [UidUser])
    ),
    J#{uid_admin => UidAdmin, uid_user => UidUser}.

%% ⑨⑩⑪⑫：C 态备料 → Owner 边界 → 本人登录 → 配对消费。
journey_steps_9_12(State, J) ->
    Org = maps:get(org, J),
    OrgId = maps:get(org_id, J),
    LegacyExt = maps:get(legacy_ext, J),
    LegacyCanon = canon(maps:get(legacy_mob, J)),
    LegacyUid = maps:get(legacy_uid, J),
    %% ⑨ (G) 既有未关联账号 → link_required + 配对备料（零授权效力）。
    %% X-01：历史账号存裸 11 位；APP 登录发 +86，必须由
    %% user_ds:lookup_mobile_compat/2 回退命中后才能消费配对。
    seed_legacy_user(State, LegacyUid, maps:get(legacy_mob, J)),
    R9 =
        sys_post_org(
            State,
            Org,
            ?PROV_PATH,
            persons_body([
                {LegacyExt, maps:get(legacy_mob, J)}
            ]),
            <<"e2e-j-prov-4">>
        ),
    ?assertEqual(200, maps:get(status, R9), {prov4, R9}),
    ?assertEqual(<<"link_required">>, item_status(R9, LegacyExt)),
    ?assertEqual(LegacyUid, item_uid(R9, LegacyExt)),
    ?assertEqual(1, pending_active_count(State, LegacyExt)),
    %% ⑩ (H) Owner 边界：绑定未确认、组织 owner 恒 NULL。
    ?assertEqual(
        null,
        one_col(
            State,
            <<
                "SELECT confirmed_owner_user_id AS v FROM enterprise_integration_org_binding"
                " WHERE system_id=$1 AND external_organization_id=$2"
            >>,
            [?SYS_ID, Org]
        )
    ),
    OrgRow = org_owner_row(State, OrgId),
    ?assertEqual(<<"pending_claim">>, maps:get(<<"owner_claim_status">>, OrgRow), {org, OrgRow}),
    ?assertEqual(null, maps:get(<<"owner_id">>, OrgRow), {org, OrgRow}),
    %% ⑪ (I) 员工本人 APP 短信登录（+86 真值）→ 同 user_id 出 token。
    Payload = sms_login(State, LegacyCanon),
    ?assertEqual(LegacyUid, maps:get(<<"user_id">>, Payload), {payload, Payload}),
    %% SEC-10b：本次登录消费配对后，登录响应应带“已通过 X 企业关联”通知。
    Notices = maps:get(<<"enterprise_notices">>, Payload, []),
    ?assert(
        lists:any(
            fun
                (#{<<"kind">> := <<"enterprise_linked">>}) -> true;
                (_) -> false
            end,
            Notices
        ),
        {enterprise_notices, Notices}
    ),
    %% ⑫ (J) 登录收尾消费配对：claim + 投影 + 审计 + CAS 收尾。
    ?assertEqual(
        LegacyUid,
        one_col(
            State,
            <<
                "SELECT user_id AS v FROM enterprise_source_person"
                " WHERE source_kind='integration_system' AND source_id=$1"
                " AND external_user_id=$2"
            >>,
            [?SYS_ID, LegacyExt]
        )
    ),
    ?assertEqual(1, pending_consumed_count(State, LegacyExt)),
    ?assertEqual(0, pending_active_count(State, LegacyExt)),
    ?assertEqual(
        LegacyUid,
        one_col(
            State,
            <<
                "SELECT projected_user_id AS v FROM enterprise_directory_membership_source"
                " WHERE source_kind='integration_system' AND source_id=$1"
                " AND organization_id=$2 AND external_user_id=$3"
            >>,
            [?SYS_ID, OrgId, LegacyExt]
        )
    ),
    ?assertEqual(
        <<"active">>,
        one_col(
            State,
            <<"SELECT status AS v FROM organization_member WHERE organization_id=$1 AND user_id=$2">>,
            [OrgId, LegacyUid]
        )
    ),
    ?assertEqual(1, consumed_audit_count(State, OrgId)),
    J.

%% ⑬⑭⑮⑯：八表一致 → 混合批隔离 → 审计/幂等 → 终态不变量。
journey_steps_13_16(State, J) ->
    Org = maps:get(org, J),
    OrgId = maps:get(org_id, J),
    AdminExt = maps:get(admin_ext, J),
    UserExt = maps:get(user_ext, J),
    LegacyExt = maps:get(legacy_ext, J),
    NewExt = maps:get(new_ext, J),
    NewCanon = canon(maps:get(new_mob, J)),
    %% ⑬ (K) 八表一致性（混合批前）：user/claim/投影/成员 3；
    %% 部门两表 0；角色账本 0；配对 1 总 0 活跃（已消费）。
    ?assertEqual(
        1,
        one_col(State, <<"SELECT count(*)::int AS v FROM \"user\" WHERE mobile=$1">>, [
            canon(maps:get(admin_mob, J))
        ])
    ),
    ?assertEqual(
        1,
        one_col(State, <<"SELECT count(*)::int AS v FROM \"user\" WHERE mobile=$1">>, [
            canon(maps:get(user_mob, J))
        ])
    ),
    %% X-01：历史裸号保持原样，OA/登录链不得把它改写成 +86 形态。
    ?assertEqual(
        1,
        one_col(State, <<"SELECT count(*)::int AS v FROM \"user\" WHERE mobile=$1">>, [
            maps:get(legacy_mob, J)
        ])
    ),
    ?assertEqual(
        0,
        one_col(State, <<"SELECT count(*)::int AS v FROM \"user\" WHERE mobile=$1">>, [
            canon(maps:get(legacy_mob, J))
        ])
    ),
    ?assertEqual(
        3,
        one_col(
            State,
            <<
                "SELECT count(*)::int AS v FROM enterprise_source_person"
                " WHERE source_kind='integration_system' AND source_id=$1"
                " AND external_user_id IN ($2,$3,$4) AND user_id IS NOT NULL"
            >>,
            [?SYS_ID, AdminExt, UserExt, LegacyExt]
        )
    ),
    ?assertEqual(
        3,
        one_col(
            State,
            <<
                "SELECT count(*)::int AS v FROM enterprise_directory_membership_source"
                " WHERE source_kind='integration_system' AND source_id=$1"
                " AND organization_id=$2 AND projected_user_id IS NOT NULL"
            >>,
            [?SYS_ID, OrgId]
        )
    ),
    ?assertEqual(
        3,
        one_col(
            State,
            <<
                "SELECT count(*)::int AS v FROM organization_member"
                " WHERE organization_id=$1 AND status='active'"
            >>,
            [OrgId]
        )
    ),
    ?assertEqual(
        0,
        one_col(
            State,
            <<
                "SELECT count(*)::int AS v FROM organization_department_member"
                " WHERE organization_id=$1"
            >>,
            [OrgId]
        )
    ),
    ?assertEqual(
        0,
        one_col(
            State,
            <<
                "SELECT count(*)::int AS v FROM enterprise_directory_department_member_source"
                " WHERE source_kind='integration_system' AND source_id=$1 AND organization_id=$2"
            >>,
            [?SYS_ID, OrgId]
        )
    ),
    ?assertEqual(
        0,
        one_col(
            State,
            <<
                "SELECT count(*)::int AS v FROM organization_member_role_grant"
                " WHERE organization_id=$1"
            >>,
            [OrgId]
        )
    ),
    ?assertEqual(0, pending_active_count(State, LegacyExt)),
    ?assertEqual(1, pending_consumed_count(State, LegacyExt)),
    %% ⑭ (L) 混合批：新建 / 未同步 / 格式非法，逐人结局独立、整批 200。
    R14 =
        sys_post_org(
            State,
            Org,
            ?PROV_PATH,
            persons_body([
                {NewExt, maps:get(new_mob, J)},
                {maps:get(ghost_ext, J), <<"13833330005">>},
                {maps:get(bad_ext, J), <<"bad-mobile">>}
            ]),
            <<"e2e-j-mixed">>
        ),
    ?assertEqual(200, maps:get(status, R14), {mixed, R14}),
    ?assertEqual(1, maps:get(<<"linked">>, json(R14))),
    ?assertEqual(2, maps:get(<<"conflicts">>, json(R14))),
    ?assertEqual(<<"linked">>, item_status(R14, NewExt)),
    ?assertEqual(<<"not_synced">>, item_status(R14, maps:get(ghost_ext, J))),
    ?assertEqual(<<"invalid">>, item_status(R14, maps:get(bad_ext, J))),
    ?assert(is_integer(item_uid(R14, NewExt))),
    ?assertEqual(
        1,
        one_col(State, <<"SELECT count(*)::int AS v FROM \"user\" WHERE mobile=$1">>, [NewCanon])
    ),
    %% ⑮ (M) 审计与幂等台账：5 次 applied provision（replay 不审计）+ 1 消费。
    ?assertEqual(5, provision_audit_count(State, OrgId)),
    ?assertEqual(1, consumed_audit_count(State, OrgId)),
    ?assertEqual(
        5,
        one_col(
            State,
            <<
                "SELECT count(*)::int AS v FROM enterprise_internal_idempotency"
                " WHERE organization_id=$1 AND resource_type='directory_provision'"
            >>,
            [OrgId]
        )
    ),
    %% ⑯ (M) 终态不变量：无重复手机号账号、无 owner 成员、owner 边界不变。
    ?assertEqual(
        0,
        one_col(
            State,
            <<
                "SELECT count(*)::int AS v FROM ("
                " SELECT mobile FROM \"user\" WHERE mobile IN ($1,$2,$3,$4)"
                " GROUP BY mobile HAVING count(*) > 1) dup"
            >>,
            [
                canon(maps:get(admin_mob, J)),
                canon(maps:get(user_mob, J)),
                canon(maps:get(legacy_mob, J)),
                NewCanon
            ]
        )
    ),
    ?assertEqual(
        4,
        one_col(
            State,
            <<
                "SELECT count(*)::int AS v FROM organization_member"
                " WHERE organization_id=$1 AND status='active'"
            >>,
            [OrgId]
        )
    ),
    ?assertEqual(
        0,
        one_col(
            State,
            <<
                "SELECT count(*)::int AS v FROM organization_member"
                " WHERE organization_id=$1 AND role='owner'"
            >>,
            [OrgId]
        )
    ),
    ?assertEqual(
        null,
        one_col(
            State,
            <<
                "SELECT confirmed_owner_user_id AS v FROM enterprise_integration_org_binding"
                " WHERE system_id=$1 AND external_organization_id=$2"
            >>,
            [?SYS_ID, Org]
        )
    ),
    ?assertEqual(
        null,
        one_col(State, <<"SELECT owner_id AS v FROM organization WHERE id=$1">>, [OrgId])
    ),
    ok.

%%%===================================================================
%%% Helpers
%%%===================================================================

sys_post(State, Path, Body, Key) ->
    sys_post_org(State, ?EXT_ORG, Path, Body, Key).

sys_get(State, Path) ->
    sys_get_org(State, ?EXT_ORG, Path).

sys_post_org(State, Org, Path, Body, Key) ->
    Extra = maps:merge(
        intbe02_http_support:idem(Key),
        #{<<"x-imboy-organization">> => Org}
    ),
    intbe02_http_support:http(
        maps:get(port, State),
        <<"POST">>,
        Path,
        Body,
        maps:merge(Extra, #{signed_credential => full_credential()})
    ).

sys_get_org(State, Org, Path) ->
    intbe02_http_support:http(
        maps:get(port, State),
        <<"GET">>,
        Path,
        <<>>,
        maps:merge(
            #{<<"x-imboy-organization">> => Org},
            #{signed_credential => full_credential()}
        )
    ).

full_credential() ->
    <<?KEY_PREFIX/binary, ".", ?KEY_SECRET/binary>>.

org_id(State) ->
    org_id_of(State, ?EXT_ORG).

org_id_of(State, ExtOrg) ->
    {ok, [Row]} =
        elib_pg:query(
            conn(State),
            <<
                "SELECT organization_id FROM enterprise_integration_org_binding"
                " WHERE system_id=$1 AND external_organization_id=$2"
            >>,
            [?SYS_ID, ExtOrg]
        ),
    maps:get(<<"organization_id">>, Row).

org_owner_row(State, OrgId) ->
    {ok, [Row]} =
        elib_pg:query(
            conn(State),
            <<"SELECT status, owner_claim_status, owner_id FROM organization WHERE id=$1">>,
            [OrgId]
        ),
    Row.

%% 真实 passport 短信链：HTTP 发码 → 库取码 → HTTP 登录。sms 外发通道在
%% send_code 内 try/catch 容错不阻塞落库（不 Mock 查找/认证核心）。发码
%% type 对齐 Flutter 真值 `sms`（`mobile` 只是 login 的 type）。
sms_login(State, Account) ->
    GetCodeR =
        intbe02_http_support:http(
            maps:get(port, State),
            <<"POST">>,
            <<"/api/v1/passport/getcode">>,
            #{<<"account">> => Account, <<"type">> => <<"sms">>, <<"scene">> => <<"login">>},
            #{}
        ),
    ?assertEqual(200, maps:get(status, GetCodeR), {getcode, GetCodeR}),
    ?assertEqual(0, maps:get(<<"code">>, json(GetCodeR)), {getcode, GetCodeR}),
    {ok, [CodeRow]} =
        elib_pg:query(
            conn(State),
            <<
                "SELECT code FROM verification_code WHERE id=$1"
                " ORDER BY created_at DESC LIMIT 1"
            >>,
            [Account]
        ),
    Code = maps:get(<<"code">>, CodeRow),
    ?assert(is_binary(Code), {code, CodeRow}),
    LoginR =
        intbe02_http_support:http(
            maps:get(port, State),
            <<"POST">>,
            <<"/api/v1/passport/login">>,
            #{<<"type">> => <<"mobile">>, <<"account">> => Account, <<"code">> => Code},
            #{}
        ),
    ?assertEqual(200, maps:get(status, LoginR), {login, LoginR}),
    LoginJson = json(LoginR),
    ?assertEqual(0, maps:get(<<"code">>, LoginJson), {login_json, LoginJson}),
    maps:get(<<"payload">>, LoginJson).

journey_sync_body(Org, Persons) ->
    [{OwnerExt, _} | _] = Persons,
    #{
        <<"organization">> =>
            #{
                <<"external_id">> => Org,
                <<"name">> => <<"E2E Journey Co">>,
                <<"version">> => 1,
                <<"owner_external_user_id">> => OwnerExt
            },
        <<"departments">> => [],
        <<"persons">> => [
            #{
                <<"external_user_id">> => Ext,
                <<"display_name">> => Name,
                <<"source_status">> => <<"active">>,
                <<"source_version">> => 1,
                <<"membership">> =>
                    #{
                        <<"version">> => 1,
                        <<"status">> => <<"active">>,
                        <<"department_external_ids">> => []
                    }
            }
         || {Ext, Name} <- Persons
        ]
    }.

persons_body(Pairs) ->
    #{
        <<"persons">> => [
            #{<<"external_user_id">> => Ext, <<"mobile">> => Mobile}
         || {Ext, Mobile} <- Pairs
        ]
    }.

item_of(R, Ext) ->
    Items = maps:get(<<"items">>, json(R)),
    [Item] = [I || I <- Items, maps:get(<<"external_user_id">>, I) =:= Ext],
    Item.

item_status(R, Ext) ->
    maps:get(<<"status">>, item_of(R, Ext)).

item_code(R, Ext) ->
    maps:get(<<"code">>, item_of(R, Ext)).

item_uid(R, Ext) ->
    maps:get(<<"user_id">>, item_of(R, Ext)).

item_outcome(R, Ext) ->
    maps:get(<<"outcome">>, item_of(R, Ext)).

canon(Mob) ->
    <<"+86", Mob/binary>>.

%% 既有历史账号（无绑定）：account_type=0/status=1，供 C 态桥使用。
seed_legacy_user(State, Id, Mobile) ->
    {ok, _} =
        elib_pg:query(
            conn(State),
            <<
                "INSERT INTO \"user\" (id, password, account, mobile, account_type, status,"
                " reg_ip, reg_cosv)"
                " VALUES ($1, 'x', $2, $3, 0, 1, '', 'fixture')"
                " ON CONFLICT (id) DO NOTHING"
            >>,
            [Id, <<"fixture-", (integer_to_binary(Id))/binary>>, Mobile]
        ),
    ok.

pending_active_count(State, Ext) ->
    one_col(
        State,
        <<
            "SELECT count(*)::int AS v FROM enterprise_directory_pending_link"
            " WHERE source_kind='integration_system' AND source_id=$1"
            " AND external_user_id=$2 AND consumed_at IS NULL"
        >>,
        [?SYS_ID, Ext]
    ).

pending_consumed_count(State, Ext) ->
    one_col(
        State,
        <<
            "SELECT count(*)::int AS v FROM enterprise_directory_pending_link"
            " WHERE source_kind='integration_system' AND source_id=$1"
            " AND external_user_id=$2 AND consumed_at IS NOT NULL"
        >>,
        [?SYS_ID, Ext]
    ).

provision_audit_count(State, OrgId) ->
    one_col(
        State,
        <<
            "SELECT count(*)::int AS v FROM enterprise_audit_event"
            " WHERE action='directory.persons_provisioned'"
            " AND resource_type='directory_provision' AND resource_id=$1"
        >>,
        [OrgId]
    ).

consumed_audit_count(State, OrgId) ->
    one_col(
        State,
        <<
            "SELECT count(*)::int AS v FROM enterprise_audit_event"
            " WHERE action='directory.pending_link_consumed'"
            " AND resource_type='directory_pending_link' AND resource_id=$1"
        >>,
        [OrgId]
    ).

one_col(State, Sql, Params) ->
    {ok, [Row]} = elib_pg:query(conn(State), Sql, Params),
    maps:get(<<"v">>, Row).

user_id_of(Ext, Items) ->
    {Ext, Item} = lists:keyfind(Ext, 1, [{maps:get(<<"external_user_id">>, I), I} || I <- Items]),
    maps:get(<<"user_id">>, Item).

json(R) ->
    jsone:decode(maps:get(body, R)).

conn(State) ->
    maps:get(conn, State).
