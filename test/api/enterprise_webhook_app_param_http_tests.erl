%%% @doc R09：INT-12 PUT /webhook + INT-13 POST /webhook/deliveries/{id}/replay
%%% 参数级真实 HTTP 集成测试（统一 system 语义腿）。
%%%
%%% 历史：本套件原为 P04h「INT-12/13 App 域」参数矩阵；R04 删 ib_int_ 域、
%%% R09 清理重复 webhook 配置语义后，/webhook 旧路径族与 /integration/webhook
%%% 新路径族共用 enterprise_webhook_system_handler 单一实现——配置落
%%% enterprise_webhook_config（(org, system) 唯一活行）、首建/rotate 响应
%%% 带 secret_once、空 events 400、replay 按 system ownership + 活跃配置判定。
%%%
%%% 断言基准 = 统一后的 handler/logic 实际行为：
%%%  * INT-12：valid 首配 → 200 + secret_once + config 行；缺 url/events、
%%%    空 events、未知事件、空 host、SSRF 主机、status 非枚举 → 400；
%%%    status=<<"enabled">> 合法 → 200（IDEFC-003 修复回归）；rotate=true →
%%%    200 新 secret_once + 代际/版本推进；同 key 同 body 重放=版本不 bump；
%%%    缺幂等键 400；配置/轮换审计 webhook.configured 落 enterprise_audit_event。
%%%  * INT-13：valid replay（DNS 窗重钉）→ 200 + bot_delivery 新行
%%%    ewh_replay_of=原 id + event_type 沿用；未知 id / 他属 / 停用配置 →
%%%    404 resource_not_found（no-oracle 统一）；同 key 重放=存证原样回放且
%%%    零新行；缺幂等键 400；审计 webhook.delivery.replayed。
%%%
%%% 夹具：setup 用 intbe02_sso_support（ibs_ system 域种子 995901/995902）；
%%% 系统投递种子 esys:<sysid> + ewh_owner_integration_system_id。
%%% 执行：`IMBOYENV=test EUNIT_CONFIG=config/sys.intapi-test.config
%%%         gmake eunit t=enterprise_webhook_app_param_http_tests`。
-module(enterprise_webhook_app_param_http_tests).

-include_lib("eunit/include/eunit.hrl").

-define(PATH_CONFIGURE, <<"/api/internal/v1/webhook">>).
-define(CB_URL, <<"https://oa.customer.example.com/webhook-cb">>).
-define(EVENT_OK, [<<"message.enterprise.accepted">>]).

%%%===================================================================
%%% Suite
%%%===================================================================

webhook_app_param_matrix_test_() ->
    {timeout, 900, {setup, fun setup/0, fun teardown/1, fun build_cases/1}}.

setup() ->
    intbe02_sso_support:setup_all().

teardown(State) ->
    intbe02_sso_support:teardown_all(State).

build_cases(State) ->
    ok = intbe02_http_support:cover(<<"INT-12">>, State),
    ok = intbe02_http_support:cover(<<"INT-13">>, State),
    [
        %% ---- INT-12 configure（统一 system 语义）----
        {<<"INT-12-PARAM-001 valid first configure -> 200 + secret_once + config row">>, fun() ->
            t12_valid(State)
        end},
        {<<"INT-12-PARAM-002 missing url -> 400 invalid_request">>, fun() ->
            t12_missing(State, <<"url">>)
        end},
        {<<"INT-12-PARAM-003 missing events -> 400 invalid_request">>, fun() ->
            t12_missing(State, <<"events">>)
        end},
        {<<"INT-12-PARAM-004 empty events array -> 400 (unified require-non-empty)">>, fun() ->
            t12_empty_events(State)
        end},
        {<<"INT-12-PARAM-005 unknown event -> 400 invalid_request">>, fun() ->
            t12_unknown_event(State)
        end},
        {<<"INT-12-PARAM-006 empty-host url -> 400 invalid_request">>, fun() ->
            t12_empty_host(State)
        end},
        {<<"INT-12-PARAM-007 SSRF host (127.0.0.1) -> 400 invalid_request (IDEFC-006)">>, fun() ->
            t12_ssrf(State)
        end},
        {<<"INT-12-PARAM-008 status invalid enum -> 400 invalid_request">>, fun() ->
            t12_bad_status(State)
        end},
        {<<"INT-12-PARAM-011 status=<<\"enabled\">> binary enum -> 200 (IDEFC-003)">>, fun() ->
            t12_status_enabled(State)
        end},
        {<<"INT-12-PARAM-009 rotate=true -> 200 new secret_once + generation bump">>, fun() ->
            t12_rotate(State)
        end},
        {<<"INT-12-PARAM-010 missing Idempotency-Key -> 400 invalid_request">>, fun() ->
            t12_no_idem(State)
        end},
        {<<"INT-12-IDEM-001 same key same body replay -> version/generation stable">>, fun() ->
            t12_idem_replay(State)
        end},

        %% ---- INT-13 replay（统一 system 语义）----
        {<<"INT-13-PARAM-001 valid replay own delivery -> 200 + new row replay_of">>, fun() ->
            t13_valid(State)
        end},
        {<<"INT-13-PARAM-002 unknown delivery id -> 404 resource_not_found">>, fun() ->
            t13_unknown(State)
        end},
        {<<"INT-13-PARAM-003 replay with disabled config -> 404 resource_not_found">>, fun() ->
            t13_disabled_config(State)
        end},
        {<<"INT-13-IDEM-001 same key replay -> stored response, row count stable">>, fun() ->
            t13_idem_replay(State)
        end}
    ].

%%%===================================================================
%%% INT-12
%%%===================================================================

t12_valid(State) ->
    R = configure(State, configure_body(), <<"intapi-t12-k1">>),
    ?assertEqual(200, maps:get(status, R), {case_id, <<"INT-12-PARAM-001">>, r, R}),
    Json = json(R),
    ?assertEqual(?CB_URL, maps:get(<<"url">>, Json)),
    ?assertEqual(?EVENT_OK, maps:get(<<"events">>, Json)),
    ?assertEqual(<<"enabled">>, maps:get(<<"status">>, Json)),
    ?assertEqual(1, maps:get(<<"configuration_version">>, Json)),
    SecretOnce = maps:get(<<"secret_once">>, Json),
    ?assertMatch(<<"whsec_", _/binary>>, maps:get(<<"secret">>, SecretOnce)),
    %% DB：统一配置行（(org, system) 唯一活行）
    {ok, [Row]} =
        elib_pg:query(
            maps:get(conn, State),
            <<
                "SELECT url, status, configuration_version, endpoint_generation"
                " FROM enterprise_webhook_config WHERE integration_system_id = $1"
            >>,
            [system_id(State)]
        ),
    ?assertEqual(?CB_URL, maps:get(<<"url">>, Row)),
    ?assertEqual(1, maps:get(<<"status">>, Row)),
    ?assertEqual(1, maps:get(<<"configuration_version">>, Row)),
    %% 审计：webhook.configured（REQUIRED）按系统来源落行
    assert_audit(State, <<"webhook.configured">>, 1, #{
        <<"actor_role">> => <<"enterprise_integration_system">>,
        <<"source_kind">> => <<"integration_system">>,
        <<"source_id">> => integer_to_binary(system_id(State))
    }),
    ok.

t12_missing(State, Key) ->
    R = configure(State, maps:remove(Key, configure_body()), <<"intapi-t12-k2">>),
    ?assertEqual(400, maps:get(status, R), {case_id, <<"INT-12-PARAM-002">>, key, Key, r, R}),
    ?assertEqual(<<"invalid_request">>, error_code(R)),
    ok.

t12_empty_events(State) ->
    %% R09 统一语义：空 events 与 INT-52 系统路径一致 → 400 invalid_request
    %% （旧 App 域「空列表=只停用」语义已随重复配置清理删除）。
    Body = (configure_body())#{<<"events">> => []},
    R = configure(State, Body, <<"intapi-t12-k3">>),
    ?assertEqual(400, maps:get(status, R), {case_id, <<"INT-12-PARAM-004">>, r, R}),
    ?assertEqual(<<"invalid_request">>, error_code(R)),
    ok.

t12_unknown_event(State) ->
    Body = (configure_body())#{<<"events">> => [<<"message.enterprise.unknown_evt">>]},
    R = configure(State, Body, <<"intapi-t12-k4">>),
    ?assertEqual(400, maps:get(status, R), {case_id, <<"INT-12-PARAM-005">>, r, R}),
    ?assertEqual(<<"invalid_request">>, error_code(R)),
    ok.

t12_empty_host(State) ->
    Body = (configure_body())#{<<"url">> => <<"https://">>},
    R = configure(State, Body, <<"intapi-t12-k5">>),
    ?assertEqual(400, maps:get(status, R), {case_id, <<"INT-12-PARAM-006">>, r, R}),
    ?assertEqual(<<"invalid_request">>, error_code(R)),
    ok.

t12_ssrf(State) ->
    %% IDEFC-006 修复回归：IP 字面量 host 不再 crash 500，按合同 400
    %% invalid_request {ssrf_or_invalid_url}。
    Body = (configure_body())#{<<"url">> => <<"https://127.0.0.1/hook">>},
    R = configure(State, Body, <<"intapi-t12-k6">>),
    ?assertEqual(400, maps:get(status, R), {case_id, <<"INT-12-PARAM-007">>, r, R}),
    ?assertEqual(<<"invalid_request">>, error_code(R)),
    ok.

t12_bad_status(State) ->
    Body = (configure_body())#{<<"status">> => <<"paused">>},
    R = configure(State, Body, <<"intapi-t12-k7">>),
    ?assertEqual(400, maps:get(status, R), {case_id, <<"INT-12-PARAM-008">>, r, R}),
    ?assertEqual(<<"invalid_request">>, error_code(R)),
    ok.

t12_status_enabled(State) ->
    %% IDEFC-003 修复回归：JSON binary 合法枚举 <<"enabled">> 被接受。
    Body = (configure_body())#{<<"status">> => <<"enabled">>},
    R = configure(State, Body, <<"intapi-t12-k8">>),
    ?assertEqual(200, maps:get(status, R), {case_id, <<"INT-12-PARAM-011">>, r, R}),
    ?assertEqual(<<"enabled">>, maps:get(<<"status">>, json(R))),
    ok.

t12_rotate(State) ->
    Before = json(configure(State, configure_body(), <<"intapi-t12-k9">>)),
    V0 = maps:get(<<"configuration_version">>, Before),
    G0 = maps:get(<<"endpoint_generation">>, Before),
    Enc0 = signing_enc(State),
    Body = (configure_body())#{<<"rotate">> => true},
    R = configure(State, Body, <<"intapi-t12-k10">>),
    ?assertEqual(200, maps:get(status, R), {case_id, <<"INT-12-PARAM-009">>, r, R}),
    Json = json(R),
    ?assertEqual(true, maps:get(<<"rotated">>, Json)),
    NewSecret = maps:get(<<"secret">>, maps:get(<<"secret_once">>, Json)),
    ?assertMatch(<<"whsec_", _/binary>>, NewSecret),
    ?assertNotEqual(Enc0, signing_enc(State)),
    %% 版本/代际推进（fresh row 语义）
    ?assert(maps:get(<<"configuration_version">>, Json) > V0),
    ?assert(maps:get(<<"endpoint_generation">>, Json) > G0),
    ok.

t12_no_idem(State) ->
    R = intbe02_http_support:with_public_dns(fun() ->
        intbe02_http_support:http(
            maps:get(port, State),
            <<"PUT">>,
            ?PATH_CONFIGURE,
            configure_body(),
            intbe02_sso_support:sys_headers(State)
        )
    end),
    ?assertEqual(400, maps:get(status, R), {case_id, <<"INT-12-PARAM-010">>, r, R}),
    ?assertEqual(<<"invalid_request">>, error_code(R)),
    ok.

t12_idem_replay(State) ->
    Key = <<"intapi-t12-k11">>,
    R1 = configure(State, configure_body(), Key),
    ?assertEqual(200, maps:get(status, R1), {first_call, R1}),
    Json1 = json(R1),
    R2 = configure(State, configure_body(), Key),
    ?assertEqual(200, maps:get(status, R2), {replay_status, R2}),
    ?assertEqual(
        Json1,
        json(R2),
        {replay_must_not_bump, maps:get(<<"configuration_version">>, Json1),
            maps:get(<<"configuration_version">>, json(R2))}
    ),
    ok.

%%%===================================================================
%%% INT-13
%%%===================================================================

t13_valid(State) ->
    SeedId = <<"intapi-t13-valid-", (integer_to_binary(erlang:unique_integer([positive])))/binary>>,
    ok = seed_delivery(State, SeedId),
    R = with_dns(fun() ->
        send(State, <<"POST">>, replay_path(SeedId), <<>>, <<"intapi-t13-k1">>)
    end),
    ?assertEqual(200, maps:get(status, R), {case_id, <<"INT-13-PARAM-001">>, r, R}),
    ?assertEqual(#{<<"replayed">> => true}, json(R)),
    %% DB：恰一条 replay 行，ewh_replay_of=原 id；event_type 沿用
    {ok, Rows} =
        elib_pg:query(
            maps:get(conn, State),
            <<"SELECT event_type FROM bot_delivery WHERE ewh_replay_of = $1">>,
            [SeedId]
        ),
    ?assertEqual(1, length(Rows), {replay_rows, Rows}),
    [#{<<"event_type">> := Et} | _] = Rows,
    ?assertEqual(<<"webhook.ping">>, Et),
    %% 审计：webhook.delivery.replayed（REQUIRED）
    assert_audit(State, <<"webhook.delivery.replayed">>, any, #{
        <<"actor_role">> => <<"enterprise_integration_system">>
    }),
    ok.

t13_unknown(State) ->
    R = send(
        State,
        <<"POST">>,
        replay_path(<<"intapi-t13-unknown-id">>),
        <<>>,
        <<"intapi-t13-k2">>
    ),
    ?assertEqual(404, maps:get(status, R), {case_id, <<"INT-13-PARAM-002">>, r, R}),
    ?assertEqual(<<"resource_not_found">>, error_code(R)),
    ok.

t13_disabled_config(State) ->
    %% R09 统一 system 语义：停用配置 → replay ownership 不成立 → 404
    %% resource_not_found（no-oracle：与不存在同响应，不再区分）。
    SeedId = <<"intapi-t13-dis-", (integer_to_binary(erlang:unique_integer([positive])))/binary>>,
    ok = seed_delivery(State, SeedId),
    ok = sql_exec(
        State,
        <<"UPDATE enterprise_webhook_config SET status = 0 WHERE integration_system_id = $1">>,
        [system_id(State)]
    ),
    try
        R = send(State, <<"POST">>, replay_path(SeedId), <<>>, <<"intapi-t13-k3">>),
        ?assertEqual(404, maps:get(status, R), {case_id, <<"INT-13-PARAM-003">>, r, R}),
        ?assertEqual(<<"resource_not_found">>, error_code(R))
    after
        ok = sql_exec(
            State,
            <<"UPDATE enterprise_webhook_config SET status = 1 WHERE integration_system_id = $1">>,
            [system_id(State)]
        )
    end,
    ok.

t13_idem_replay(State) ->
    %% 同 key 重放=存证原样回放；replay 行仍恰一
    SeedId = <<"intapi-t13-idem-", (integer_to_binary(erlang:unique_integer([positive])))/binary>>,
    ok = seed_delivery(State, SeedId),
    R1 = with_dns(fun() ->
        send(State, <<"POST">>, replay_path(SeedId), <<>>, <<"intapi-t13-k4">>)
    end),
    ?assertEqual(200, maps:get(status, R1), {first_call, R1}),
    Body1 = maps:get(body, R1),
    R2 = with_dns(fun() ->
        send(State, <<"POST">>, replay_path(SeedId), <<>>, <<"intapi-t13-k4">>)
    end),
    ?assertEqual(200, maps:get(status, R2), {replay_status, R2}),
    ?assertEqual(Body1, maps:get(body, R2), {replay_body_differs, R1, R2}),
    {ok, Rows} =
        elib_pg:query(
            maps:get(conn, State),
            <<"SELECT event_type FROM bot_delivery WHERE ewh_replay_of = $1">>,
            [SeedId]
        ),
    ?assertEqual(1, length(Rows), {replay_should_not_insert, Rows}),
    ok.

%%%===================================================================
%%% Helpers
%%%===================================================================

configure_body() ->
    #{
        <<"url">> => ?CB_URL,
        <<"events">> => ?EVENT_OK
    }.

configure(State, Body, IdemKey) ->
    with_dns(fun() ->
        send(State, <<"PUT">>, ?PATH_CONFIGURE, Body, IdemKey)
    end).

with_dns(Fun) ->
    intbe02_http_support:with_public_dns(Fun).

replay_path(Id) ->
    <<"/api/internal/v1/webhook/deliveries/", Id/binary, "/replay">>.

send(State, Method, Path, Body, IdemKey) ->
    Headers = maps:merge(
        intbe02_sso_support:sys_headers(State),
        intbe02_http_support:idem(IdemKey)
    ),
    intbe02_http_support:http(maps:get(port, State), Method, Path, Body, Headers).

sql_exec(State, Sql, Params) ->
    intbe02_http_support:sql_exec(maps:get(conn, State), Sql, Params).

%% system 域 delivery 种子（born 'pending'——trg_ewh_delivery_guard 强制；
%% esys:<sysid> + ewh_owner_integration_system_id 双证）。
seed_delivery(State, SeedId) ->
    OrgA = intbe02_http_support:fixture(org_a, x),
    SysId = system_id(State),
    ok = sql_exec(
        State,
        <<
            "INSERT INTO bot_delivery"
            " (delivery_id, bot_id, event_type, payload, reply_context,"
            "  correlation_id, idempotency_key, webhook_url, webhook_host, pinned_ip,"
            "  status, ewh_owner_organization_id, ewh_owner_integration_system_id,"
            "  ewh_endpoint_generation)"
            " VALUES ($1,$2,'webhook.ping',$3::jsonb,'','corr-seed',$4,"
            "  'https://oa.customer.example.com/webhook-cb','oa.customer.example.com',"
            "  '93.184.216.34','pending',$5,$6,1)"
            " ON CONFLICT (idempotency_key) DO NOTHING"
        >>,
        [
            SeedId,
            <<"esys:", (integer_to_binary(SysId))/binary>>,
            <<"{\"delivery_id\":\"", SeedId/binary, "\"}">>,
            <<"seed-idem-", (integer_to_binary(erlang:unique_integer([positive])))/binary>>,
            OrgA,
            SysId
        ]
    ),
    ok = sql_exec(
        State,
        <<"UPDATE bot_delivery SET status = 'success' WHERE delivery_id = $1">>,
        [SeedId]
    ),
    ok.

system_id(State) ->
    maps:get(system_id, maps:get(sso, State)).

signing_enc(State) ->
    #{<<"enc">> := Enc} = intbe02_http_support:one(
        maps:get(conn, State),
        <<
            "SELECT signing_secret_enc AS enc FROM enterprise_webhook_config"
            " WHERE integration_system_id = $1 AND deleted_at IS NULL"
        >>,
        [system_id(State)]
    ),
    Enc.

assert_audit(State, Action, ExpectedCount, Fields) ->
    Row = intbe02_http_support:one(
        maps:get(conn, State),
        <<
            "SELECT count(*)::int AS n FROM enterprise_audit_event"
            " WHERE action = $1 AND actor_role = $2"
            " AND detail->>'source_kind' = $3 AND detail->>'source_id' = $4"
        >>,
        [
            Action,
            maps:get(<<"actor_role">>, Fields),
            maps:get(<<"source_kind">>, Fields, <<"integration_system">>),
            maps:get(<<"source_id">>, Fields, integer_to_binary(system_id(State)))
        ]
    ),
    N = maps:get(<<"n">>, Row),
    case ExpectedCount of
        any -> ?assert(N >= 1, {audit_missing, Action, N});
        _ -> ?assertEqual(ExpectedCount, N, {audit_count, Action, N})
    end.

error_code(R) ->
    Error = maps:get(<<"error">>, jsone:decode(maps:get(body, R))),
    maps:get(<<"code">>, Error).

json(R) ->
    jsone:decode(maps:get(body, R)).
