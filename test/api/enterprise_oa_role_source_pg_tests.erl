%%% @doc P06 角色来源模型 + C 态 pending-link 域桥验收（RUN
%%% IMBOY-OA-ZERO-TOUCH-V2）：真实 HTTP（cowboy）+ 真实 PostgreSQL
%%% （disposable marker 库），不 mock 认证/查找核心。
%%%
%%% 覆盖（DECISIONS D-04/D-05/D-11/D-17）：
%%%  1. ibs_ INT-43 membership.role=admin → 授权账本 + 有效角色归属来源；
%%%     INT-57 投影随即 role-aware（member 行升 admin）。
%%%  2. role 回落 member（版本推进）→ 撤销本源 grant → member/NULL。
%%%  3. 本地优先/防复活：local 降级后 OA 再授 admin 不复活；OA 撤销不动 local。
%%%  4. 多来源转移：本源撤销 → 归属转移到最早活跃 grant；全撤 → member/NULL。
%%%  5. Owner 行豁免：grant/revoke 不动 owner。
%%%  6. App 域 role=admin → 400 invalid_request（不静默降级）；role=owner 两域
%%%     均 400。
%%%  7. C 态 pending-link：INT-57 写配对（link_required）→ 本人真实短信验证码
%%%     登录收尾旁路消费 → claim + 投影（role-aware）+ 审计 + 行终态。
%%%
%%% 执行：`IMBOYENV=test INTBE02_INTTEST_PG_HOST=127.0.0.1
%%% INTBE02_INTTEST_PG_PORT=15432 INTBE02_INTTEST_PG_USER=…
%%% INTBE02_INTTEST_PG_PASSWORD=… make eunit t=enterprise_oa_role_source_pg_tests`。
-module(enterprise_oa_role_source_pg_tests).

-include_lib("eunit/include/eunit.hrl").

-define(SYNC_PATH, <<"/api/internal/v1/directory/sync">>).
-define(PROV_PATH, <<"/api/internal/v1/directory/persons/provision">>).
-define(RR, organization_member_role_repo).

role_source_test_() ->
    {timeout, 900, {setup, fun setup/0, fun teardown/1, fun build_cases/1}}.

setup() ->
    State0 = intbe02_sso_support:setup_all(),
    %% getcode 真链守卫（per_minute_once）；已由 -config 装配时保持原速率。
    case throttle:setup(per_minute_once, 100000, per_minute) of
        ok -> ok;
        {error, {configuration_mismatch, per_minute_once}} -> ok;
        {error, Other} -> erlang:error({per_minute_once_setup_failed, Other})
    end,
    C = maps:get(conn, State0),
    State0#{
        s1 => mk_system(C, <<"role-org-1">>),
        s2 => mk_system(C, <<"role-org-2">>),
        s3 => mk_system(C, <<"role-org-3">>),
        s4 => mk_system(C, <<"role-org-4">>),
        s5 => mk_system(C, <<"role-org-5">>),
        s6 => mk_system(C, <<"role-org-6">>)
    }.

teardown(State) ->
    intbe02_http_support:teardown_all(State).

build_cases(State) ->
    ok = intbe02_http_support:cover(<<"INT-43">>, State),
    ok = intbe02_http_support:cover(<<"INT-57">>, State),
    [
        {<<"ROLE-01 ibs sync role=admin grants admin (ledger+attribution+projection)">>, fun() ->
            t_grant(State)
        end},
        {<<"ROLE-02 role drops to member -> grant revoked, member/NULL">>, fun() ->
            t_revoke(State)
        end},
        {<<"ROLE-03 local priority: OA cannot resurrect local demotion">>, fun() ->
            t_local_priority(State)
        end},
        {<<"ROLE-04 multi-source transfer ordering">>, fun() -> t_transfer(State) end},
        {<<"ROLE-05 owner rows exempt from grant/revoke">>, fun() -> t_owner_exempt(State) end},
        {<<"ROLE-06 retired app credential -> 401; ibs owner -> 400">>, fun() ->
            t_domain_guard(State)
        end},
        {<<"ROLE-07 C-state pending-link consumed by real SMS login">>, fun() ->
            t_pending_link(State)
        end},
        {<<"ROLE-08 cross-source C-state: user claimed in S1, S2 login claims per source">>,
            fun() -> t_cross_source(State) end},
        {<<"ROLE-09 owner transfer attribution: promote clears, demote writes local">>, fun() ->
            t_owner_attribution(State)
        end},
        {<<"ROLE-10 multi-source admin removal/restore does not 500">>, fun() ->
            t_multi_source_restore(State)
        end},
        {<<"ROLE-11 existing account OA admin -> notice/audit; optional C blocks">>, fun() ->
            t_existing_admin_notice(State)
        end}
    ].

%%%===================================================================
%%% Cases
%%%===================================================================

t_grant(#{conn := C, s1 := #{sys := Sys, cred := Cred, org := Org}} = S) ->
    R = sync(S, Cred, Org, <<"role-1-a">>, 1, [
        #{ext => <<"role-p1">>, name => <<"Role P1">>, role => <<"admin">>, mver => 1}
    ]),
    ?assertEqual(200, maps:get(status, R), {sync, R}),
    OrgId = org_id(C, Sys, Org),
    %% membership_source.role 持久化（D-11：版本推进时 digest 随 role 变化）
    {ok, [#{<<"role">> := <<"admin">>}]} =
        elib_pg:query(
            C,
            <<
                "SELECT role FROM enterprise_directory_membership_source"
                " WHERE source_kind='integration_system' AND source_id=$1"
                " AND external_user_id='role-p1'"
            >>,
            [Sys]
        ),
    %% B 态建号 + 投影：role-aware（admin + 来源归属 + 活跃 grant）
    P = provision(S, Cred, Org, <<"role-1-p">>, [
        #{ext => <<"role-p1">>, mobile => <<"13900010001">>}
    ]),
    ?assertEqual(200, maps:get(status, P), {prov, P}),
    Uid = person_uid(C, Sys, <<"role-p1">>),
    ?assert(is_integer(Uid)),
    %% A previous marker's cached batch can otherwise provision successfully
    %% here but make a later refill collide with this marker's own sequence.
    {ok, [#{<<"reserved_here">> := true}]} =
        elib_pg:query(
            C,
            <<
                "SELECT s.is_called AND u.account::bigint <= s.last_value AS reserved_here"
                " FROM public.imboy_account_id_seq s CROSS JOIN public.\"user\" u"
                " WHERE u.id=$1"
            >>,
            [Uid]
        ),
    {ok, #{
        <<"role">> := <<"admin">>,
        <<"role_source_kind">> := <<"integration_system">>,
        <<"role_source_id">> := Sys
    }} = ?RR:effective_tx(C, OrgId, Uid),
    {ok, [#{<<"source_kind">> := <<"integration_system">>, <<"source_id">> := Sys}]} =
        ?RR:active_grants_tx(C, OrgId, Uid),
    ok.

t_revoke(#{conn := C, s1 := #{sys := Sys, cred := Cred, org := Org}} = S) ->
    R = sync(S, Cred, Org, <<"role-2-a">>, 1, [
        #{ext => <<"role-p1">>, name => <<"Role P1">>, role => <<"member">>, mver => 2}
    ]),
    ?assertEqual(200, maps:get(status, R), {sync, R}),
    OrgId = org_id(C, Sys, Org),
    Uid = person_uid(C, Sys, <<"role-p1">>),
    {ok, #{<<"role">> := <<"member">>, <<"role_source_kind">> := null}} =
        ?RR:effective_tx(C, OrgId, Uid),
    {ok, []} = ?RR:active_grants_tx(C, OrgId, Uid),
    ok.

t_local_priority(#{conn := C, s1 := #{sys := Sys, cred := Cred, org := Org}} = S) ->
    OrgId = org_id(C, Sys, Org),
    Uid = person_uid(C, Sys, <<"role-p1">>),
    %% OA 再授 admin（版本 3）→ admin（来源归属）
    ok = sync_ok(S, Cred, Org, <<"role-3-a">>, 1, [
        #{ext => <<"role-p1">>, name => <<"Role P1">>, role => <<"admin">>, mver => 3}
    ]),
    {ok, #{<<"role">> := <<"admin">>}} = ?RR:effective_tx(C, OrgId, Uid),
    %% 本地降级：必须写 local 归属（防复活不变量）
    ok = tx(C, fun(Conn) ->
        ok = organization_member_repo:update_role_tx(Conn, OrgId, Uid, <<"member">>)
    end),
    {ok, #{<<"role">> := <<"member">>, <<"role_source_kind">> := <<"local">>}} =
        ?RR:effective_tx(C, OrgId, Uid),
    %% OA 再授 admin（版本 4）→ 本地优先：仍是 member/local
    ok = sync_ok(S, Cred, Org, <<"role-4-a">>, 1, [
        #{ext => <<"role-p1">>, name => <<"Role P1">>, role => <<"admin">>, mver => 4}
    ]),
    {ok, #{<<"role">> := <<"member">>, <<"role_source_kind">> := <<"local">>}} =
        ?RR:effective_tx(C, OrgId, Uid),
    %% OA 撤销（版本 5）→ 不动 local
    ok = sync_ok(S, Cred, Org, <<"role-5-a">>, 1, [
        #{ext => <<"role-p1">>, name => <<"Role P1">>, role => <<"member">>, mver => 5}
    ]),
    {ok, #{<<"role">> := <<"member">>, <<"role_source_kind">> := <<"local">>}} =
        ?RR:effective_tx(C, OrgId, Uid),
    {ok, []} = ?RR:active_grants_tx(C, OrgId, Uid),
    ok.

t_transfer(#{conn := C, s2 := #{sys := Sys, cred := Cred, org := Org}} = S) ->
    ok = sync_ok(S, Cred, Org, <<"role-6-a">>, 1, [
        #{ext => <<"role-p2a">>, name => <<"Role P2a">>, role => <<"member">>, mver => 1},
        #{ext => <<"role-p2b">>, name => <<"Role P2b">>, role => <<"admin">>, mver => 1}
    ]),
    P = provision(S, Cred, Org, <<"role-6-p">>, [
        #{ext => <<"role-p2b">>, mobile => <<"13900010002">>}
    ]),
    ?assertEqual(200, maps:get(status, P), {prov, P}),
    OrgId = org_id(C, Sys, Org),
    Uid = person_uid(C, Sys, <<"role-p2b">>),
    {ok, #{<<"role">> := <<"admin">>, <<"role_source_kind">> := <<"integration_system">>}} =
        ?RR:effective_tx(C, OrgId, Uid),
    %% 第二来源（application 域事实账本）：直接授予（测试用原语）。
    %% granted_at 晚于本源的首次授予 → 转移排序键确定。
    AppId = maps:get(app_a, S),
    ok = tx(C, fun(Conn) ->
        {ok, _} = ?RR:grant_tx(Conn, OrgId, Uid, <<"application">>, AppId, null),
        ok
    end),
    %% 撤销本源（ibs 同步 role=member）→ 归属转移到 application
    ok = sync_ok(S, Cred, Org, <<"role-7-a">>, 1, [
        #{ext => <<"role-p2a">>, name => <<"Role P2a">>, role => <<"member">>, mver => 1},
        #{ext => <<"role-p2b">>, name => <<"Role P2b">>, role => <<"member">>, mver => 2}
    ]),
    {ok, #{
        <<"role">> := <<"admin">>,
        <<"role_source_kind">> := <<"application">>,
        <<"role_source_id">> := AppId
    }} = ?RR:effective_tx(C, OrgId, Uid),
    %% 撤销第二来源 → member/NULL
    ok = tx(C, fun(Conn) ->
        {ok, demoted} = ?RR:revoke_tx(
            Conn, OrgId, Uid, <<"application">>, AppId, <<"test_revoke">>
        ),
        ok
    end),
    {ok, #{<<"role">> := <<"member">>, <<"role_source_kind">> := null}} =
        ?RR:effective_tx(C, OrgId, Uid),
    ok.

t_owner_exempt(#{conn := C, s3 := #{sys := Sys, cred := Cred, org := Org}} = S) ->
    %% 先自举出组织/绑定（空 persons 合法）
    ok = sync_ok(S, Cred, Org, <<"role-o-exempt">>, 1, []),
    OrgId = org_id(C, Sys, Org),
    Owner = 995001,
    ok = tx(C, fun(Conn) ->
        ok = intbe02_http_support:sql_exec(
            Conn,
            <<
                "INSERT INTO organization_member (organization_id,user_id,role,status,joined_at)"
                " VALUES ($1,$2,'owner','active',CURRENT_TIMESTAMP)"
            >>,
            [OrgId, Owner]
        )
    end),
    ok = tx(C, fun(Conn) ->
        {ok, _} = ?RR:grant_tx(Conn, OrgId, Owner, <<"integration_system">>, Sys, null),
        {ok, _} = ?RR:revoke_tx(
            Conn, OrgId, Owner, <<"integration_system">>, Sys, <<"test">>
        ),
        ok
    end),
    {ok, #{<<"role">> := <<"owner">>}} = ?RR:effective_tx(C, OrgId, Owner),
    ok.

t_domain_guard(#{conn := C, s4 := #{cred := IbsCred, org := IbsOrg}} = S) ->
    %% application 域：显式 directory source 行（org A）
    OrgId = 995101,
    Ext = <<"role-app-org">>,
    AppId = maps:get(app_a, S),
    ok = tx(C, fun(Conn) ->
        ok = intbe02_http_support:sql_exec(
            Conn,
            <<
                "INSERT INTO enterprise_directory_organization_source"
                " (application_id,external_organization_id,organization_id,enabled,"
                " authorization_expires_at)"
                " VALUES ($1,$2,$3,true,'2099-01-01T00:00:00Z')"
            >>,
            [AppId, Ext, OrgId]
        )
    end),
    %% R05b/Root cutover：旧应用域凭证整体退役，必须 401 invalid_credential
    %% （不再进入域校验/业务 400 分支）；directory source 行存在也不得恢复旧域。
    R1 = app_post(S, app_sync_body(Ext, <<"admin">>), <<"role-app-admin">>),
    ?assertEqual(401, maps:get(status, R1), {app_admin, R1}),
    ?assertEqual(
        <<"invalid_credential">>,
        maps:get(<<"code">>, maps:get(<<"error">>, json(R1))),
        {app_admin_body, R1}
    ),
    %% role=owner：ibs 域同样 400（validate 层拒绝）
    R2 = sync(S, IbsCred, IbsOrg, <<"role-owner-b">>, 1, [
        #{ext => <<"role-o1">>, name => <<"Role O1">>, role => <<"owner">>, mver => 1}
    ]),
    ?assertEqual(400, maps:get(status, R2), {ibs_owner, R2}),
    ok.

t_pending_link(#{conn := C, s5 := #{sys := Sys, cred := Cred, org := Org}} = S) ->
    Mobile = <<"13900010003">>,
    Canon = <<"+86", Mobile/binary>>,
    %% 存量 IMBoy 账号（模拟历史注册用户；+86 规范形）
    Uid = 995901,
    ok = tx(C, fun(Conn) ->
        ok = intbe02_http_support:sql_exec(
            Conn,
            <<
                "INSERT INTO \"user\" (id,password,account,account_type,status,mobile,nickname,"
                " reg_ip,reg_cosv)"
                " VALUES ($1,'x','role-hist-1',0,1,$2,'Hist One','127.0.0.1','x')"
            >>,
            [Uid, Canon]
        )
    end),
    %% 同步 person（role=admin）→ C 态 provision → link_required + 配对行
    ok = sync_ok(S, Cred, Org, <<"role-8-a">>, 1, [
        #{ext => <<"role-hist-p">>, name => <<"Hist P">>, role => <<"admin">>, mver => 1}
    ]),
    P = provision(S, Cred, Org, <<"role-8-p">>, [
        #{ext => <<"role-hist-p">>, mobile => Mobile}
    ]),
    ?assertEqual(200, maps:get(status, P), {prov, P}),
    #{<<"items">> := [#{<<"status">> := <<"link_required">>, <<"user_id">> := Uid}]} = json(P),
    OrgId = org_id(C, Sys, Org),
    Pid = pending_id(C, Sys, <<"role-hist-p">>),
    ?assert(is_integer(Pid)),
    ?assertEqual(null, person_uid(C, Sys, <<"role-hist-p">>)),
    %% 本人真实短信验证码登录 → 收尾旁路消费
    ?assertEqual(200, send_code(S, Canon)),
    Code = code_of(C, Canon),
    Login = login(S, Canon, Code),
    ?assertEqual(200, maps:get(status, Login), {login, Login}),
    ?assertEqual(0, maps:get(<<"code">>, json(Login))),
    ?assertEqual(Uid, maps:get(<<"user_id">>, maps:get(<<"payload">>, json(Login)))),
    %% 消费后：person 已 claim、配对行 consumed、投影 role-aware（admin/来源）
    ?assertEqual(Uid, person_uid(C, Sys, <<"role-hist-p">>)),
    {ok, [#{<<"consume_status">> := <<"consumed">>, <<"consumed_at">> := ConsumedAt}]} =
        elib_pg:query(
            C,
            <<
                "SELECT consume_status, consumed_at FROM enterprise_directory_pending_link"
                " WHERE id=$1"
            >>,
            [Pid]
        ),
    ?assertNotEqual(null, ConsumedAt),
    {ok, #{
        <<"role">> := <<"admin">>,
        <<"role_source_kind">> := <<"integration_system">>,
        <<"role_source_id">> := Sys
    }} = ?RR:effective_tx(C, OrgId, Uid),
    {ok, [#{<<"n">> := 1}]} =
        elib_pg:query(
            C,
            <<
                "SELECT count(*) AS n FROM enterprise_audit_event"
                " WHERE action='directory.pending_link_consumed'"
                " AND resource_type='directory_pending_link' AND organization_id=$1"
            >>,
            [OrgId]
        ),
    %% ROLE-07b（X-02）：Web 手机验证码登录同样消费 pending-link。
    WebMobile = <<"13900010009">>,
    WebCanon = <<"+86", WebMobile/binary>>,
    WebUid = 995902,
    ok = tx(C, fun(Conn) ->
        ok = intbe02_http_support:sql_exec(
            Conn,
            <<
                "INSERT INTO \"user\" (id,password,account,account_type,status,mobile,nickname,"
                " reg_ip,reg_cosv)"
                " VALUES ($1,'x','role-hist-2',0,1,$2,'Hist Two','127.0.0.1','x')"
            >>,
            [WebUid, WebCanon]
        )
    end),
    ok = sync_ok(S, Cred, Org, <<"role-web-sync">>, 2, [
        #{ext => <<"role-web-p">>, name => <<"Web P">>, role => <<"admin">>, mver => 1}
    ]),
    WebProv = provision(S, Cred, Org, <<"role-web-prov">>, [
        #{ext => <<"role-web-p">>, mobile => WebMobile}
    ]),
    #{<<"items">> := [#{<<"status">> := <<"link_required">>}]} = json(WebProv),
    WebPid = pending_id(C, Sys, <<"role-web-p">>),
    {ok, _} =
        enterprise_directory_pending_link_logic:consume_on_login(
            <<"mobile">>, {web_login, #{}}, {ok, #{<<"uid">> => WebUid}}
        ),
    ?assertEqual(WebUid, person_uid(C, Sys, <<"role-web-p">>)),
    {ok, [#{<<"consume_status">> := <<"consumed">>}]} =
        elib_pg:query(
            C,
            <<"SELECT consume_status FROM enterprise_directory_pending_link WHERE id=$1">>,
            [WebPid]
        ),
    {ok, #{
        <<"role">> := <<"admin">>,
        <<"role_source_kind">> := <<"integration_system">>
    }} = ?RR:effective_tx(C, OrgId, WebUid),
    ok.

%% ROLE-11（SEC-13 A+补偿 / 可选 C）：存量账号（非 directory_provision）
%% 被 OA 授予 admin 时写通知 + 审计；开启 C 后改为本地确认、不自动授权。
t_existing_admin_notice(
    #{conn := C, s6 := #{sys := Sys, cred := Cred, org := Org}} = S
) ->
    Ext = <<"role-existing-p">>,
    ok = sync_ok(S, Cred, Org, <<"role-e-a">>, 1, [
        #{ext => Ext, name => <<"Existing P">>, role => <<"member">>, mver => 1}
    ]),
    OrgId = org_id(C, Sys, Org),
    Uid = 995903,
    ok = tx(C, fun(Conn) ->
        ok = intbe02_http_support:sql_exec(
            Conn,
            <<
                "INSERT INTO \"user\" (id,password,account,account_type,status,mobile,nickname,"
                " source,reg_ip,reg_cosv)"
                " VALUES ($1,'x','role-existing-1',0,1,$2,'Existing One','app','127.0.0.1','x')"
            >>,
            [Uid, <<"+8613900010021">>]
        ),
        ok = intbe02_http_support:sql_exec(
            Conn,
            <<
                "INSERT INTO organization_member"
                " (organization_id,user_id,role,status) VALUES ($1,$2,'member','active')"
            >>,
            [OrgId, Uid]
        )
    end),
    ok = tx(C, fun(Conn) ->
        {ok, _} = enterprise_source_person_repo:claim_tx(
            Conn, {<<"integration_system">>, Sys}, Ext, Uid
        ),
        ok
    end),
    ok = sync_ok(S, Cred, Org, <<"role-e-b">>, 2, [
        #{ext => Ext, name => <<"Existing P">>, role => <<"admin">>, mver => 2}
    ]),
    {ok, #{
        <<"role">> := <<"admin">>,
        <<"role_source_kind">> := <<"integration_system">>
    }} = ?RR:effective_tx(C, OrgId, Uid),
    {ok, [#{<<"kind">> := <<"existing_account_admin_granted">>}]} =
        elib_pg:query(
            C,
            <<
                "SELECT kind FROM enterprise_user_notice"
                " WHERE user_id=$1 AND seen_at IS NULL ORDER BY id DESC LIMIT 1"
            >>,
            [Uid]
        ),
    {ok, [#{<<"n">> := 1}]} =
        elib_pg:query(
            C,
            <<
                "SELECT count(*)::int AS n FROM enterprise_audit_event"
                " WHERE action='directory.existing_account_admin_granted' AND organization_id=$1"
            >>,
            [OrgId]
        ),
    %% 可选 C：另一个存量账号 role=admin → 不自动授权，留 owner/审计。
    Ext2 = <<"role-existing-p2">>,
    Uid2 = 995904,
    ok = sync_ok(S, Cred, Org, <<"role-e-c">>, 3, [
        #{ext => Ext2, name => <<"Existing P2">>, role => <<"member">>, mver => 1}
    ]),
    ok = tx(C, fun(Conn2) ->
        ok = intbe02_http_support:sql_exec(
            Conn2,
            <<
                "INSERT INTO \"user\" (id,password,account,account_type,status,mobile,nickname,"
                " source,reg_ip,reg_cosv)"
                " VALUES ($1,'x','role-existing-2',0,1,$2,'Existing Two','app','127.0.0.1','x')"
            >>,
            [Uid2, <<"+8613900010022">>]
        ),
        ok = intbe02_http_support:sql_exec(
            Conn2,
            <<
                "INSERT INTO organization_member"
                " (organization_id,user_id,role,status) VALUES ($1,$2,'member','active')"
            >>,
            [OrgId, Uid2]
        )
    end),
    ok = tx(C, fun(Conn3) ->
        {ok, _} = enterprise_source_person_repo:claim_tx(
            Conn3, {<<"integration_system">>, Sys}, Ext2, Uid2
        ),
        ok
    end),
    application:set_env(imboy, enterprise_existing_account_admin_requires_approval, true),
    try
        ok = sync_ok(S, Cred, Org, <<"role-e-d">>, 4, [
            #{ext => Ext2, name => <<"Existing P2">>, role => <<"admin">>, mver => 2}
        ]),
        {ok, #{<<"role">> := <<"member">>}} = ?RR:effective_tx(C, OrgId, Uid2),
        {ok, [#{<<"n">> := 1}]} =
            elib_pg:query(
                C,
                <<
                    "SELECT count(*)::int AS n FROM enterprise_audit_event"
                    " WHERE action='directory.existing_account_admin_approval_required'"
                    " AND organization_id=$1"
                >>,
                [OrgId]
            )
    after
        application:unset_env(imboy, enterprise_existing_account_admin_requires_approval)
    end,
    ok.

%% ROLE-08（E2-R3 定义场景）：user 已被 S1 claim，S2 的 person 未 claim；
%% S2 provision 走 C 态，本人短信登录后按源独立 claim（uq_eesp_source_user
%% 是每源唯一，跨源 claim 合法）。
t_cross_source(
    #{conn := C, s1 := #{sys := Sys1}, s4 := #{sys := Sys4, cred := Cred4, org := Org4}} = S
) ->
    Uid = person_uid(C, Sys1, <<"role-p1">>),
    ?assert(is_integer(Uid)),
    Mobile = <<"13900010001">>,
    Canon = <<"+86", Mobile/binary>>,
    ok = sync_ok(S, Cred4, Org4, <<"role-x-a">>, 1, [
        #{ext => <<"role-x-p">>, name => <<"Cross P">>, role => <<"member">>, mver => 1}
    ]),
    P = provision(S, Cred4, Org4, <<"role-x-p">>, [
        #{ext => <<"role-x-p">>, mobile => Mobile}
    ]),
    ?assertEqual(200, maps:get(status, P), {prov, P}),
    #{<<"items">> := [#{<<"status">> := <<"link_required">>, <<"user_id">> := Uid}]} = json(P),
    ?assertEqual(null, person_uid(C, Sys4, <<"role-x-p">>)),
    ?assertEqual(200, send_code(S, Canon)),
    Code = code_of(C, Canon),
    Login = login(S, Canon, Code),
    ?assertEqual(200, maps:get(status, Login), {login, Login}),
    ?assertEqual(0, maps:get(<<"code">>, json(Login))),
    %% S2 源 claim 成功，且 S1 的 claim 不受影响（每源独立）。
    ?assertEqual(Uid, person_uid(C, Sys4, <<"role-x-p">>)),
    ?assertEqual(Uid, person_uid(C, Sys1, <<"role-p1">>)),
    ?assertEqual(1, pending_consumed(C, Sys4, <<"role-x-p">>)),
    ok.

%% ROLE-09（D-05 #9 / SEC-02）：owner 升降级的来源归属——升 owner 清空、
%% 降级写 local；此后 OA 同步 role=member 不得撤销本地 admin。
t_owner_attribution(#{conn := C, s4 := #{sys := Sys, cred := Cred, org := Org}} = S) ->
    ok = sync_ok(S, Cred, Org, <<"role-own-a">>, 1, [
        #{ext => <<"role-own-p">>, name => <<"Owner Attr P">>, role => <<"member">>, mver => 1}
    ]),
    P = provision(S, Cred, Org, <<"role-own-p">>, [
        #{ext => <<"role-own-p">>, mobile => <<"13900040001">>}
    ]),
    ?assertEqual(200, maps:get(status, P), {prov, P}),
    OrgId = org_id(C, Sys, Org),
    Uid = person_uid(C, Sys, <<"role-own-p">>),
    ok = tx(C, fun(Conn) ->
        {ok, granted} =
            ?RR:grant_tx(Conn, OrgId, Uid, <<"integration_system">>, Sys, null),
        ok = organization_owner_store:promote_target_tx(Conn, OrgId, Uid),
        {ok, #{
            <<"role">> := <<"owner">>,
            <<"role_source_kind">> := null,
            <<"role_source_id">> := null
        }} = ?RR:effective_tx(Conn, OrgId, Uid),
        ok = organization_owner_store:demote_previous_owner_tx(Conn, OrgId, Uid),
        {ok, #{<<"role">> := <<"admin">>, <<"role_source_kind">> := <<"local">>}} =
            ?RR:effective_tx(Conn, OrgId, Uid),
        ok
    end),
    ok = sync_ok(S, Cred, Org, <<"role-own-b">>, 2, [
        #{ext => <<"role-own-p">>, name => <<"Owner Attr P">>, role => <<"member">>, mver => 2}
    ]),
    {ok, #{
        <<"role">> := <<"admin">>,
        <<"role_source_kind">> := <<"local">>,
        <<"role_source_id">> := null
    }} = ?RR:effective_tx(C, OrgId, Uid),
    ok.

%% ROLE-10（SEC-08 / D-05 恢复任职）：S2 移除时另一来源的活跃 grant 把行
%% 保留为 admin/removed；S2 恢复 active 时不得 500（local_membership_conflict），
%% 应恢复行并由 apply_source_role + rederive 收敛。
t_multi_source_restore(#{conn := C, s2 := #{sys := Sys, cred := Cred, org := Org}} = S) ->
    %% 套件唯一前缀（ROLE-10 专用）：全局换池夹具下与跨套件 mobile/ext 池零重叠，
    %% 杜绝全量并发时未映射原子走 provision_error(_) 兜底 500（run22l 首曝）。
    Ext = <<"role10-restore-p">>,
    ok = sync_ok(S, Cred, Org, <<"role-r-a">>, 1, [
        #{ext => Ext, name => <<"Restore P">>, role => <<"admin">>, mver => 1}
    ]),
    P = provision(S, Cred, Org, <<"role-r-p">>, [
        #{ext => Ext, mobile => <<"13900100004">>}
    ]),
    ?assertEqual(200, maps:get(status, P), {prov, P}),
    OrgId = org_id(C, Sys, Org),
    Uid = person_uid(C, Sys, Ext),
    AppId = maps:get(app_a, S),
    ok = tx(C, fun(Conn) ->
        {ok, _} = ?RR:grant_tx(Conn, OrgId, Uid, <<"application">>, AppId, null),
        ok
    end),
    %% 模拟本地治理移除（admin 行的目录移除受「仅主 Owner 可管理 Admin」
    %% 门保护，来源不能直接移除；本地移除后的恢复才是 SEC-08 的状态机）。
    ok = tx(C, fun(Conn) ->
        {ok, _} = elib_pg:query(
            Conn,
            <<
                "UPDATE organization_member SET status='removed', updated_at=clock_timestamp()"
                " WHERE organization_id=$1 AND user_id=$2 AND role='admin'"
            >>,
            [OrgId, Uid]
        ),
        {ok, _} = elib_pg:query(
            Conn,
            <<
                "UPDATE enterprise_directory_membership_source s"
                " SET managed=true, status='removed', offboarding_member_updated_at=m.updated_at"
                " FROM organization_member m"
                " WHERE s.source_kind='integration_system' AND s.source_id=$1"
                " AND s.organization_id=$2 AND s.external_user_id=$3"
                " AND m.organization_id=$2 AND m.user_id=$4"
            >>,
            [Sys, OrgId, Ext, Uid]
        ),
        ok
    end),
    {ok, #{<<"role">> := <<"admin">>, <<"status">> := <<"removed">>}} =
        ?RR:effective_tx(C, OrgId, Uid),
    %% 本源恢复 active+admin：此前 500（local_membership_conflict）
    R = sync(S, Cred, Org, <<"role-r-c">>, 1, [
        #{ext => Ext, name => <<"Restore P">>, role => <<"admin">>, mver => 3}
    ]),
    ?assertEqual(200, maps:get(status, R), {sync, R}),
    {ok, #{<<"role">> := <<"admin">>, <<"status">> := <<"active">>}} =
        ?RR:effective_tx(C, OrgId, Uid),
    ok.

%%%===================================================================
%%% Helpers — systems / sync / provision
%%%===================================================================

mk_system(C, OrgExt) ->
    Name = <<"role-sys-", OrgExt/binary>>,
    {ok, #{<<"id">> := Sys}} = enterprise_integration_ops:create_system_tx(C, Name, Name, null),
    ok = enterprise_integration_ops:set_system_status_cas_tx(C, Sys, 1, <<"active">>),
    Secret = binary:encode_hex(crypto:strong_rand_bytes(32), lowercase),
    {ok, #{credential := Cred}} = enterprise_integration_ops:issue_key_tx(
        C, Sys, Secret, undefined, null
    ),
    #{sys => Sys, cred => Cred, org => OrgExt}.

sync_body(Org, Version, Persons) ->
    #{
        <<"organization">> => #{
            <<"external_id">> => Org,
            <<"name">> => <<"Role Org">>,
            <<"version">> => Version
        },
        <<"departments">> => [],
        <<"persons">> => [
            #{
                <<"external_user_id">> => maps:get(ext, P),
                <<"display_name">> => maps:get(name, P),
                <<"source_status">> => maps:get(status, P, <<"active">>),
                <<"source_version">> => maps:get(mver, P),
                <<"membership">> =>
                    #{
                        <<"version">> => maps:get(mver, P),
                        <<"status">> => maps:get(status, P, <<"active">>),
                        <<"department_external_ids">> => [],
                        <<"role">> => maps:get(role, P)
                    }
            }
         || P <- Persons
        ]
    }.

sync(S, Cred, Org, Key, Version, Persons) ->
    signed_post(S, ?SYNC_PATH, sync_body(Org, Version, Persons), Key, Cred, Org).

sync_ok(S, Cred, Org, Key, Version, Persons) ->
    R = sync(S, Cred, Org, Key, Version, Persons),
    ?assertEqual(200, maps:get(status, R), {sync, Key, R}),
    ok.

provision(S, Cred, Org, Key, Persons) ->
    signed_post(
        S,
        ?PROV_PATH,
        #{
            <<"persons">> => [
                #{
                    <<"external_user_id">> => maps:get(ext, P),
                    <<"mobile">> => maps:get(mobile, P)
                }
             || P <- Persons
            ]
        },
        Key,
        Cred,
        Org
    ).

app_sync_body(Ext, Role) ->
    #{
        <<"organization">> => #{
            <<"external_id">> => Ext,
            <<"name">> => <<"Role App Org">>,
            <<"version">> => 1
        },
        <<"departments">> => [],
        <<"persons">> => [
            #{
                <<"external_user_id">> => <<"role-app-p1">>,
                <<"display_name">> => <<"Role App P1">>,
                <<"source_status">> => <<"active">>,
                <<"source_version">> => 1,
                <<"membership">> =>
                    #{
                        <<"version">> => 1,
                        <<"status">> => <<"active">>,
                        <<"department_external_ids">> => [],
                        <<"role">> => Role
                    }
            }
        ]
    }.

%% application 域：不带 x-imboy-organization 头（Ctx 由应用凭证归属解析）。
app_post(#{port := Port, cred_a := Cred}, Body, Key) ->
    Extra = intbe02_http_support:idem(Key),
    intbe02_http_support:http(
        Port,
        <<"POST">>,
        ?SYNC_PATH,
        Body,
        Extra#{signed_credential => Cred}
    ).

%%%===================================================================
%%% Helpers — HTTP
%%%===================================================================

signed_post(S, Path, Body, Key, Cred, Org) ->
    Extra = maps:merge(
        intbe02_http_support:idem(Key),
        #{<<"x-imboy-organization">> => Org}
    ),
    intbe02_http_support:http(
        maps:get(port, S),
        <<"POST">>,
        Path,
        Body,
        maps:merge(Extra, #{signed_credential => Cred})
    ).

send_code(S, Account) ->
    R =
        intbe02_http_support:http(
            maps:get(port, S),
            <<"POST">>,
            <<"/api/v1/passport/getcode">>,
            #{<<"account">> => Account, <<"type">> => <<"sms">>, <<"scene">> => <<"login">>},
            #{}
        ),
    maps:get(status, R).

login(S, Account, Code) ->
    intbe02_http_support:http(
        maps:get(port, S),
        <<"POST">>,
        <<"/api/v1/passport/login">>,
        #{<<"type">> => <<"mobile">>, <<"account">> => Account, <<"code">> => Code},
        #{}
    ).

%%%===================================================================
%%% Helpers — SQL
%%%===================================================================

org_id(C, Sys, Ext) ->
    #{<<"organization_id">> := OrgId} =
        intbe02_http_support:one(
            C,
            <<
                "SELECT organization_id FROM enterprise_integration_org_binding"
                " WHERE system_id=$1 AND external_organization_id=$2"
            >>,
            [Sys, Ext]
        ),
    OrgId.

pending_consumed(C, Sys, Ext) ->
    #{<<"n">> := N} =
        intbe02_http_support:one(
            C,
            <<
                "SELECT count(*) AS n FROM enterprise_directory_pending_link"
                " WHERE source_kind='integration_system' AND source_id=$1"
                " AND external_user_id=$2 AND consumed_at IS NOT NULL"
            >>,
            [Sys, Ext]
        ),
    N.

person_uid(C, Sys, Ext) ->
    case
        elib_pg:query(
            C,
            <<
                "SELECT user_id FROM enterprise_source_person"
                " WHERE source_kind='integration_system' AND source_id=$1"
                " AND external_user_id=$2"
            >>,
            [Sys, Ext]
        )
    of
        {ok, [#{<<"user_id">> := Uid}]} -> Uid;
        _ -> null
    end.

pending_id(C, Sys, Ext) ->
    case
        elib_pg:query(
            C,
            <<
                "SELECT id FROM enterprise_directory_pending_link"
                " WHERE source_kind='integration_system' AND source_id=$1"
                " AND external_user_id=$2 ORDER BY id DESC LIMIT 1"
            >>,
            [Sys, Ext]
        )
    of
        {ok, [#{<<"id">> := Id}]} -> Id;
        _ -> null
    end.

code_of(C, Account) ->
    case
        elib_pg:query(
            C,
            <<
                "SELECT code FROM verification_code WHERE id=$1"
                " ORDER BY created_at DESC LIMIT 1"
            >>,
            [Account]
        )
    of
        {ok, [#{<<"code">> := Code}]} -> Code
    end.

tx(_C, Fun) ->
    case elib_pg:with_tx(Fun) of
        ok -> ok;
        {error, Reason} -> erlang:error({tx_error, Reason});
        {rollback, Reason} -> erlang:error({tx_rollback, Reason});
        Other -> erlang:error({tx_unexpected, Other})
    end.

json(R) ->
    jsone:decode(maps:get(body, R)).
