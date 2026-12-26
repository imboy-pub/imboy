%%% @doc R09：Webhook system 身份独立、游标绑定、幂等分区与审计（真实 HTTP+PG）。
%%%
%%% 覆盖 TASKS.json R09 work/acceptance：
%%%   * 身份独立 / 幂等分区独立：同 org 两个 integration system（A=995901 种子、
%%%     B=新建）各自配置、投递、重放、游标、幂等键完全隔离——同一 Idempotency-Key
%%%     在 A/B 各自独立落账（PK org+source_kind+source_id+key）；跨系统游标
%%%     400 invalid_request；跨系统 replay 404 resource_not_found。
%%%   * 游标绑定系统/目标/筛选条件：CURSOR-V2 游标绑定
%%%     (family, organization_id, integration_system_id, status filter)——
%%%     A 的游标用于 B 或换 status 过滤一律 400。
%%%   * 审计：webhook.configured / webhook.delivery.replayed / webhook.test_delivered
%%%     按 enterprise_integration_system actor_role + detail.source 双键落行；
%%%     两系统各自 source_id 可辨；无 origin_application_id。
%%%   * 签名密钥独立：webhook secret（whsec_…）独立于 ibs_ 入站凭证。
%%%   * 双路径族统一：INT-12/13/23/32 与 INT-52/53/54/55 共用同一 system 实现
%%%     （配置/列表/重放/测试投递结果形状一致）。
%%%
%%% 执行：`IMBOYENV=test EUNIT_CONFIG=config/sys.intapi-test.config
%%%         gmake eunit t=enterprise_webhook_system_isolation_http_tests`。
-module(enterprise_webhook_system_isolation_http_tests).

-include_lib("eunit/include/eunit.hrl").

-define(CB_A, <<"https://oa.customer.example.com/r09/a">>).
-define(CB_B, <<"https://oa.customer.example.com/r09/b">>).
-define(EVENTS, [<<"file.confirmed">>]).

%%%===================================================================
%%% Suite
%%%===================================================================

webhook_system_isolation_test_() ->
    {timeout, 600, {setup, fun setup/0, fun teardown/1, fun build_cases/1}}.

setup() ->
    S0 = intbe02_sso_support:setup_all(),
    S = seed_system_b(S0),
    maps:merge(S, seed_deliveries(S0, S)).

teardown(State) ->
    intbe02_sso_support:teardown_all(State).

build_cases(S) ->
    %% 每例显式 timeout（裸 fun 测试默认 5s，多请求用例重负载下会误判超时）。
    [
        {<<"R09-01 config + idempotency partition independent per system">>,
            {timeout, 120, fun() -> config_and_idempotency(S) end}},
        {<<"R09-02 cursor bound to system, target and status filter">>,
            {timeout, 120, fun() -> cursor_binding(S) end}},
        {<<"R09-03 delivery list/replay ownership isolated per system">>,
            {timeout, 120, fun() -> delivery_isolation(S) end}},
        {<<"R09-04 legacy and integration path families share one implementation">>,
            {timeout, 120, fun() -> path_family_parity(S) end}},
        {<<"R09-05 audit identity + signing secret independent of inbound credential">>,
            {timeout, 120, fun() -> audit_and_secret_identity(S) end}}
    ].

%%%===================================================================
%%% Cases
%%%===================================================================

config_and_idempotency(S) ->
    SharedKey = <<"r09-shared-key">>,
    BodyA = #{<<"url">> => ?CB_A, <<"events">> => ?EVENTS},
    BodyB = #{<<"url">> => ?CB_B, <<"events">> => ?EVENTS},
    RA1 = with_dns(fun() ->
        sys_a(S, <<"PUT">>, <<"/api/internal/v1/integration/webhook">>, BodyA, SharedKey)
    end),
    ?assertEqual(200, maps:get(status, RA1), {a_config, RA1}),
    ok = intbe02_http_support:cover(<<"INT-52">>, S),
    %% 同 org 的另一系统用同一个 Idempotency-Key 配置（不同 body）→ 独立分区
    RB1 = with_dns(fun() ->
        sys_b(S, <<"PUT">>, <<"/api/internal/v1/webhook">>, BodyB, SharedKey)
    end),
    ?assertEqual(200, maps:get(status, RB1), {b_config, RB1}),
    ok = intbe02_http_support:cover(<<"INT-12">>, S),
    JsonA = json(RA1),
    JsonB = json(RB1),
    ?assertEqual(?CB_A, maps:get(<<"url">>, JsonA)),
    ?assertEqual(?CB_B, maps:get(<<"url">>, JsonB)),
    SecretA = secret_of(JsonA),
    SecretB = secret_of(JsonB),
    ?assertMatch(<<"whsec_", _/binary>>, SecretA),
    ?assertNotEqual(SecretA, SecretB),
    %% 幂等分区：同一 key 在 A 重放 → A 自己的响应；在 A 改 body → 409
    RA2 = with_dns(fun() ->
        sys_a(S, <<"PUT">>, <<"/api/internal/v1/integration/webhook">>, BodyA, SharedKey)
    end),
    ?assertEqual(200, maps:get(status, RA2)),
    ?assertEqual(maps:get(body, RA1), maps:get(body, RA2)),
    RB2 = with_dns(fun() ->
        sys_b(S, <<"PUT">>, <<"/api/internal/v1/webhook">>, BodyB, SharedKey)
    end),
    ?assertEqual(200, maps:get(status, RB2)),
    ?assertEqual(maps:get(body, RB1), maps:get(body, RB2)),
    Conflict = with_dns(fun() ->
        sys_a(
            S,
            <<"PUT">>,
            <<"/api/internal/v1/integration/webhook">>,
            BodyA#{
                <<"events">> => [<<"message.enterprise.accepted">>]
            },
            SharedKey
        )
    end),
    ?assertEqual(409, maps:get(status, Conflict)),
    ?assertEqual(<<"idempotency_conflict">>, error_code(Conflict)),
    %% DB：两系统各一行活配置；幂等行按 source 独立两行
    {ok, ConfigRows} = elib_pg:query(
        maps:get(conn, S),
        <<
            "SELECT integration_system_id, url FROM enterprise_webhook_config"
            " WHERE organization_id = 995101 AND deleted_at IS NULL"
            " ORDER BY integration_system_id"
        >>,
        []
    ),
    ?assertEqual(2, length(ConfigRows)),
    ?assertEqual(
        lists:sort([
            {integer_to_binary(sys_a_id(S)), ?CB_A}, {integer_to_binary(sys_b_id(S)), ?CB_B}
        ]),
        lists:sort([
            {integer_to_binary(maps:get(<<"integration_system_id">>, R)), maps:get(<<"url">>, R)}
         || R <- ConfigRows
        ])
    ),
    {ok, IdemRows} = elib_pg:query(
        maps:get(conn, S),
        <<
            "SELECT source_kind, source_id FROM enterprise_internal_idempotency"
            " WHERE organization_id = 995101 AND idempotency_key = $1"
            " ORDER BY source_id"
        >>,
        [SharedKey]
    ),
    ?assertEqual(2, length(IdemRows)),
    ?assertEqual(
        [<<"integration_system">>, <<"integration_system">>],
        [maps:get(<<"source_kind">>, R) || R <- IdemRows]
    ),
    ?assertEqual(
        lists:sort([sys_a_id(S), sys_b_id(S)]),
        lists:sort([maps:get(<<"source_id">>, R) || R <- IdemRows])
    ),
    %% 跨系统 org 头冒充：A 用 B 的外域 org 头 → binding 决议空 → 403
    ForeignOrg = maps:merge(
        intbe02_sso_support:sys_headers(S),
        #{<<"x-imboy-organization">> => ext_b(S)}
    ),
    ForeignOrgReq = intbe02_http_support:http(
        maps:get(port, S),
        <<"GET">>,
        <<"/api/internal/v1/integration/webhook/deliveries">>,
        <<>>,
        maps:merge(ForeignOrg, intbe02_http_support:idem(<<"r09-foreign-org">>))
    ),
    ?assertEqual(403, maps:get(status, ForeignOrgReq)),
    ?assertEqual(<<"organization_boundary_violation">>, error_code(ForeignOrgReq)),
    ok.

cursor_binding(S) ->
    %% A 有两行 seed 投递（success）；page_size=1 首页签出游标
    P1 = sys_a(
        S,
        <<"GET">>,
        <<"/api/internal/v1/integration/webhook/deliveries?page_size=1">>,
        <<>>,
        undefined
    ),
    ?assertEqual(200, maps:get(status, P1), P1),
    ok = intbe02_http_support:cover(<<"INT-53">>, S),
    J1 = json(P1),
    ?assertEqual(true, maps:get(<<"has_more">>, J1)),
    CursorA = maps:get(<<"next_cursor">>, J1),
    ?assert(is_binary(CursorA)),
    %% A 续页成功
    NextA = sys_a(
        S,
        <<"GET">>,
        <<"/api/internal/v1/integration/webhook/deliveries?page_size=1&cursor=", CursorA/binary>>,
        <<>>,
        undefined
    ),
    ?assertEqual(200, maps:get(status, NextA), NextA),
    %% 跨系统游标（B 用 A 的游标）→ 400 invalid_request
    CrossSys = sys_b(
        S,
        <<"GET">>,
        <<"/api/internal/v1/webhook/deliveries?page_size=1&cursor=", CursorA/binary>>,
        <<>>,
        undefined
    ),
    ?assertEqual(400, maps:get(status, CrossSys), CrossSys),
    ?assertEqual(<<"invalid_request">>, error_code(CrossSys)),
    %% 同系统换筛选条件（status=success vs 首页无过滤）→ 400 invalid_request
    CrossFilter = sys_a(
        S,
        <<"GET">>,
        <<"/api/internal/v1/webhook/deliveries?page_size=1&status=success&cursor=",
            CursorA/binary>>,
        <<>>,
        undefined
    ),
    ?assertEqual(400, maps:get(status, CrossFilter), CrossFilter),
    ?assertEqual(<<"invalid_request">>, error_code(CrossFilter)),
    %% 非法 status 过滤 → 400 invalid_request（R09 严格枚举）
    BadStatus = sys_a(
        S, <<"GET">>, <<"/api/internal/v1/webhook/deliveries?status=bogus">>, <<>>, undefined
    ),
    ?assertEqual(400, maps:get(status, BadStatus)),
    ?assertEqual(<<"invalid_request">>, error_code(BadStatus)),
    %% 游标签名密钥缺失 → 503 security_gate_closed（不伪装末页/500）
    PrevKey = application:get_env(imboy, enterprise_internal_cursor_signing_key),
    application:unset_env(imboy, enterprise_internal_cursor_signing_key),
    try
        Gate = sys_a(
            S,
            <<"GET">>,
            <<"/api/internal/v1/integration/webhook/deliveries?page_size=1">>,
            <<>>,
            undefined
        ),
        ?assertEqual(503, maps:get(status, Gate), Gate),
        ?assertEqual(<<"security_gate_closed">>, error_code(Gate))
    after
        case PrevKey of
            {ok, KeyVal} ->
                application:set_env(imboy, enterprise_internal_cursor_signing_key, KeyVal);
            _ ->
                ok
        end
    end,
    %% 旧 offset 门在两族一致（INT-23/INT-53 均 400 cursor_required_v1）
    lists:foreach(
        fun(Path) ->
            Rr = sys_a(S, <<"GET">>, <<Path/binary, "?page=1">>, <<>>, undefined),
            ?assertEqual(400, maps:get(status, Rr), {Path, Rr}),
            ?assertEqual(<<"cursor_required_v1">>, error_code(Rr))
        end,
        [
            <<"/api/internal/v1/webhook/deliveries">>,
            <<"/api/internal/v1/integration/webhook/deliveries">>
        ]
    ),
    ok.

delivery_isolation(S) ->
    %% A/B 列表各只见本系统投递（行集按 (org, system) 过滤）
    AList = sys_a(
        S, <<"GET">>, <<"/api/internal/v1/webhook/deliveries?page_size=50">>, <<>>, undefined
    ),
    ?assertEqual(200, maps:get(status, AList)),
    AIds = item_ids(json(AList)),
    ?assert(
        lists:all(fun(Id) -> lists:member(Id, maps:get(deliveries_a, S)) end, AIds), {a_ids, AIds}
    ),
    BList = sys_b(
        S,
        <<"GET">>,
        <<"/api/internal/v1/integration/webhook/deliveries?page_size=50">>,
        <<>>,
        undefined
    ),
    ?assertEqual(200, maps:get(status, BList)),
    BIds = item_ids(json(BList)),
    ?assert(
        lists:all(fun(Id) -> lists:member(Id, maps:get(deliveries_b, S)) end, BIds), {b_ids, BIds}
    ),
    ?assertEqual([], [Id || Id <- AIds, lists:member(Id, BIds)]),
    %% 跨系统 replay → 404 resource_not_found（ownership 双证：列 + esys 前缀）
    [DlvB | _] = maps:get(deliveries_b, S),
    CrossReplay = with_dns(fun() ->
        sys_a(
            S,
            <<"POST">>,
            <<"/api/internal/v1/integration/webhook/deliveries/", DlvB/binary, "/replay">>,
            #{},
            <<"r09-cross-replay">>
        )
    end),
    ?assertEqual(404, maps:get(status, CrossReplay), CrossReplay),
    ?assertEqual(<<"resource_not_found">>, error_code(CrossReplay)),
    %% 本系统 replay（B 重放 B 的终结行）→ 200 + 新行归属 B
    ReplayB = with_dns(fun() ->
        sys_b(
            S,
            <<"POST">>,
            <<"/api/internal/v1/integration/webhook/deliveries/", DlvB/binary, "/replay">>,
            #{},
            <<"r09-replay-b">>
        )
    end),
    ?assertEqual(200, maps:get(status, ReplayB), ReplayB),
    ?assertEqual(#{<<"replayed">> => true}, json(ReplayB)),
    ok = intbe02_http_support:cover(<<"INT-54">>, S),
    {ok, [Row]} = elib_pg:query(
        maps:get(conn, S),
        <<
            "SELECT ewh_owner_integration_system_id AS sys, ewh_owner_application_id AS app"
            " FROM bot_delivery WHERE ewh_replay_of = $1"
        >>,
        [DlvB]
    ),
    ?assertEqual(sys_b_id(S), maps:get(<<"sys">>, Row)),
    ?assertEqual(null, maps:get(<<"app">>, Row)),
    %% 旧路径族 INT-13 replay 与 INT-54 同一实现（A 重放自己的种子行）
    [DlvA | _] = maps:get(deliveries_a, S),
    ReplayA = with_dns(fun() ->
        sys_a(
            S,
            <<"POST">>,
            <<"/api/internal/v1/webhook/deliveries/", DlvA/binary, "/replay">>,
            #{},
            <<"r09-replay-a">>
        )
    end),
    ?assertEqual(200, maps:get(status, ReplayA), ReplayA),
    ?assertEqual(#{<<"replayed">> => true}, json(ReplayA)),
    ok = intbe02_http_support:cover(<<"INT-13">>, S),
    ok.

path_family_parity(S) ->
    %% 同系统在两路径族上查询/列表形状一致（单一实现）
    LA = sys_a(
        S, <<"GET">>, <<"/api/internal/v1/webhook/deliveries?page_size=50">>, <<>>, undefined
    ),
    LB = sys_a(
        S,
        <<"GET">>,
        <<"/api/internal/v1/integration/webhook/deliveries?page_size=50">>,
        <<>>,
        undefined
    ),
    ?assertEqual(200, maps:get(status, LA)),
    ?assertEqual(200, maps:get(status, LB)),
    ok = intbe02_http_support:cover(<<"INT-23">>, S),
    JA = json(LA),
    JB = json(LB),
    ?assertEqual(
        lists:sort(maps:keys(JA)),
        lists:sort(maps:keys(JB))
    ),
    ?assertEqual(item_ids(JA), item_ids(JB)),
    %% 测试投递两族同形（INT-32 legacy / INT-55 integration）
    T32 = with_dns(fun() ->
        sys_a(S, <<"POST">>, <<"/api/internal/v1/webhook/test-delivery">>, #{}, <<"r09-ping-32">>)
    end),
    ?assertEqual(200, maps:get(status, T32), T32),
    ?assertEqual(<<"webhook.ping">>, maps:get(<<"event_type">>, json(T32))),
    ok = intbe02_http_support:cover(<<"INT-32">>, S),
    T55 = with_dns(fun() ->
        sys_a(
            S,
            <<"POST">>,
            <<"/api/internal/v1/integration/webhook/test-delivery">>,
            #{},
            <<"r09-ping-55">>
        )
    end),
    ?assertEqual(200, maps:get(status, T55), T55),
    ?assertEqual(<<"webhook.ping">>, maps:get(<<"event_type">>, json(T55))),
    ok = intbe02_http_support:cover(<<"INT-55">>, S),
    %% 两行 ping 投递均归属 A（esys:<A>）
    {ok, Rows} = elib_pg:query(
        maps:get(conn, S),
        <<
            "SELECT bot_id FROM bot_delivery WHERE delivery_id IN ($1,$2) ORDER BY delivery_id"
        >>,
        [maps:get(<<"delivery_id">>, json(T32)), maps:get(<<"delivery_id">>, json(T55))]
    ),
    ExpectedBot = <<"esys:", (integer_to_binary(sys_a_id(S)))/binary>>,
    ?assertEqual([ExpectedBot, ExpectedBot], [maps:get(<<"bot_id">>, R) || R <- Rows]),
    ok.

audit_and_secret_identity(S) ->
    %% 旋转 A 的 webhook secret（INT-52）→ 新 secret 独立于 ibs_ 凭证
    Rot = with_dns(fun() ->
        sys_a(
            S,
            <<"PUT">>,
            <<"/api/internal/v1/integration/webhook">>,
            #{<<"url">> => ?CB_A, <<"events">> => ?EVENTS, <<"rotate">> => true},
            <<"r09-rotate-a">>
        )
    end),
    ?assertEqual(200, maps:get(status, Rot), Rot),
    NewSecret = secret_of(json(Rot)),
    ?assertMatch(<<"whsec_", _/binary>>, NewSecret),
    InboundCred = intbe02_sso_support:full_credential(maps:get(sso, S)),
    [_, InboundSecret] = binary:split(InboundCred, <<".">>),
    ?assertNotEqual(InboundSecret, NewSecret),
    ?assertNotEqual(NewSecret, <<"whsec_", InboundSecret/binary>>),
    %% 审计：三动作按 source 双键落行；两系统 source_id 可辨；actor_role 系统
    assert_audit_rows(S, <<"webhook.configured">>, sys_a_id(S), 2),
    assert_audit_rows(S, <<"webhook.configured">>, sys_b_id(S), 1),
    assert_audit_rows(S, <<"webhook.delivery.replayed">>, sys_b_id(S), 1),
    assert_audit_rows(S, <<"webhook.test_delivered">>, sys_a_id(S), 2),
    ok.

%%%===================================================================
%%% Helpers
%%%===================================================================

sys_a(S, Method, Path, Body, Idem) ->
    Extra =
        case Idem of
            undefined -> #{};
            _ -> intbe02_http_support:idem(Idem)
        end,
    intbe02_sso_support:sys_http(S, Method, Path, Body, Extra).

sys_b(#{system_b := #{credential := Cred, ext_org := ExtOrg}} = S, Method, Path, Body, Idem) ->
    cred_http(S, Cred, ExtOrg, Method, Path, Body, Idem).

cred_http(#{port := Port}, Credential, ExtOrg, Method, Path, Body0, Idem) ->
    Body =
        case Body0 of
            B when is_binary(B) -> B;
            M when is_map(M) -> iolist_to_binary(jsone:encode(M))
        end,
    H0 = #{<<"content-type">> => <<"application/json">>, <<"x-imboy-organization">> => ExtOrg},
    H =
        case Idem of
            undefined -> H0;
            _ -> H0#{<<"idempotency-key">> => Idem}
        end,
    Wire = intbe02_http_support:signed_headers(Credential, Method, Path, Body, H, sha256),
    intbe02_http_support:http(Port, Method, Path, Body, Wire).

with_dns(Fun) ->
    intbe02_http_support:with_public_dns(Fun).

seed_system_b(S) ->
    C = maps:get(conn, S),
    Secret = binary:encode_hex(crypto:strong_rand_bytes(32), lowercase),
    {ok, #{<<"id">> := Sys2}} =
        enterprise_integration_ops:create_system_tx(C, <<"r09-sys-b">>, <<"r09-sys-b">>, null),
    ok = enterprise_integration_ops:set_system_status_cas_tx(C, Sys2, 1, <<"active">>),
    {ok, #{credential := Cred2}} =
        enterprise_integration_ops:issue_key_tx(C, Sys2, Secret, undefined, null),
    ExtB = <<"intapi-r09-org-b">>,
    OrgA = intbe02_http_support:fixture(org_a, x),
    ok = intbe02_http_support:sql_exec(
        C,
        <<
            "INSERT INTO enterprise_integration_org_binding"
            " (system_id, external_organization_id, organization_id, enabled)"
            " VALUES ($1, $2, $3, true)"
        >>,
        [Sys2, ExtB, OrgA]
    ),
    S#{system_b => #{system_id => Sys2, credential => Cred2, ext_org => ExtB}}.

seed_deliveries(_S, #{system_b := #{system_id := SysB}} = S) ->
    SysA = sys_a_id(S),
    A1 = <<"r09-seed-a-1">>,
    A2 = <<"r09-seed-a-2">>,
    B1 = <<"r09-seed-b-1">>,
    B2 = <<"r09-seed-b-2">>,
    lists:foreach(
        fun({Id, SysId}) -> seed_delivery(S, Id, SysId) end,
        [{A1, SysA}, {A2, SysA}, {B1, SysB}, {B2, SysB}]
    ),
    #{deliveries_a => [A1, A2], deliveries_b => [B1, B2]}.

seed_delivery(S, DeliveryId, SysId) ->
    C = maps:get(conn, S),
    OrgA = intbe02_http_support:fixture(org_a, x),
    ok = intbe02_http_support:sql_exec(
        C,
        <<
            "INSERT INTO bot_delivery"
            " (delivery_id, bot_id, event_type, payload, reply_context,"
            "  correlation_id, idempotency_key, webhook_url, webhook_host, pinned_ip,"
            "  status, ewh_owner_organization_id, ewh_owner_integration_system_id,"
            "  ewh_endpoint_generation)"
            " VALUES ($1,$2,'webhook.ping',$3::jsonb,'','corr-seed',$4,"
            "  'https://oa.customer.example.com/r09/a','oa.customer.example.com',"
            "  '93.184.216.34','pending',$5,$6,1)"
            " ON CONFLICT (idempotency_key) DO NOTHING"
        >>,
        [
            DeliveryId,
            <<"esys:", (integer_to_binary(SysId))/binary>>,
            <<"{\"delivery_id\":\"", DeliveryId/binary, "\"}">>,
            <<"idem-", DeliveryId/binary>>,
            OrgA,
            SysId
        ]
    ),
    ok = intbe02_http_support:sql_exec(
        C,
        <<"UPDATE bot_delivery SET status = 'success' WHERE delivery_id = $1">>,
        [DeliveryId]
    ),
    ok.

assert_audit_rows(S, Action, SysId, ExpectedCount) ->
    Row = intbe02_http_support:one(
        maps:get(conn, S),
        <<
            "SELECT count(*)::int AS n,"
            " bool_and(actor_role = 'enterprise_integration_system') AS role_ok,"
            " bool_and(detail->>'source_kind' = 'integration_system') AS kind_ok,"
            " bool_and(detail->>'source_id' = $3) AS source_ok,"
            " bool_and(NOT (detail ? 'origin_application_id')) AS no_app_ok"
            " FROM enterprise_audit_event"
            " WHERE action = $1 AND detail->>'source_id' = $2"
        >>,
        [Action, integer_to_binary(SysId), integer_to_binary(SysId)]
    ),
    N = maps:get(<<"n">>, Row),
    ?assertEqual(ExpectedCount, N, {audit_count, Action, SysId, Row}),
    ?assert(N > 0),
    ?assertEqual(true, maps:get(<<"role_ok">>, Row)),
    ?assertEqual(true, maps:get(<<"kind_ok">>, Row)),
    ?assertEqual(true, maps:get(<<"source_ok">>, Row)),
    ?assertEqual(true, maps:get(<<"no_app_ok">>, Row)).

secret_of(Json) ->
    maps:get(<<"secret">>, maps:get(<<"secret_once">>, Json)).

json(Reply) ->
    jsone:decode(maps:get(body, Reply)).

error_code(Reply) ->
    Error = maps:get(<<"error">>, json(Reply)),
    maps:get(<<"code">>, Error).

item_ids(Json) ->
    [maps:get(<<"delivery_id">>, I) || I <- maps:get(<<"items">>, Json)].

sys_a_id(S) ->
    maps:get(system_id, maps:get(sso, S)).

sys_b_id(#{system_b := #{system_id := Id}}) ->
    Id.

ext_b(#{system_b := #{ext_org := Ext}}) ->
    Ext.
