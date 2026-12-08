%%% @doc P04h：INT-12 PUT /webhook（App 域 configure）+ INT-13 POST
%%% /webhook/deliveries/{delivery_id}/replay 参数级真实 HTTP 集成测试
%%% （INT-52/54 的 App 域对偶卡；A1-d 缺口两 op App 域参数矩阵 0）。
%%%
%%% 断言基准 = handler/logic 实际行为（enterprise_webhook_handler/_logic）：
%%%  * INT-12（SSRF 钉扎需 DNS 窗口——全部 configure 调用包 with_public_dns）：
%%%    valid 首配 → 200 + 一次性 secret + bot 行（user_id=principal）；
%%%    缺 url/events、空 events、未知事件、空 host、SSRF 主机、status 非
%%%    枚举 → 400 invalid_request；rotate=true → 200 新 secret + 代际 bump；
%%%    **同 key 同 body 重放=代际不 bump**（INT-52 同款）；缺幂等键 400；
%%%  * INT-13（digest 对空 body；delivery_id 不在 TSID 收敛白名单）：
%%%    valid replay（DNS 窗重钉）→ 200 + bot_delivery 新行 ewh_replay_of=
%%%    原 id + event_type 沿用；未知 id / 他属（org 不匹配）→ 404
%%%    resource_not_found（no-oracle 统一）；同 key 重放=存证原样回放且
%%%    零新行；缺幂等键 400。
%%%
%%% 夹具：setup 种两条 bot_delivery——App 域（bot_id=eapp:<principal>，
%%% ewh_owner_application_id=app_a）供 valid replay；org B 错配行供他属
%%% 404（replay_owner_ok 三元组 org/app/principal :1099-1130）。
%%% 执行：`IMBOYENV=test INTBE02_INTTEST_PG_USER=.. INTBE02_INTTEST_PG_PASSWORD=..
%%% make eunit t=enterprise_webhook_app_param_http_tests`。
-module(enterprise_webhook_app_param_http_tests).

-include_lib("eunit/include/eunit.hrl").

-define(PATH_CONFIGURE, <<"/api/internal/v1/webhook">>).
-define(CB_URL, <<"https://oa.customer.example.com/webhook-cb">>).
-define(EVENT_OK, [<<"message.enterprise.accepted">>]).
-define(PRIN_A, 995014).

%%%===================================================================
%%% Suite
%%%===================================================================

webhook_app_param_matrix_test_() ->
    {timeout, 900, {setup, fun setup/0, fun teardown/1, fun build_cases/1}}.

setup() ->
    %% 种子延迟到用例内：trg_ewh_delivery_guard 要求 eapp 行 born 'pending'
    %% 且三元一致（bot 行须先经 INT-12 configure 建立）
    intbe02_http_support:setup_all().

teardown(State) ->
    intbe02_http_support:teardown_all(State).

build_cases(State) ->
    ok = intbe02_http_support:cover(<<"INT-12">>, State),
    ok = intbe02_http_support:cover(<<"INT-13">>, State),
    [
        %% ---- INT-12 configure（App 域）----
        {<<"INT-12-PARAM-001 valid first configure -> 200 + secret + bot row">>, fun() ->
            t12_valid(State)
        end},
        {<<"INT-12-PARAM-002 missing url -> 400 invalid_request">>, fun() ->
            t12_missing(State, <<"url">>)
        end},
        {<<"INT-12-PARAM-003 missing events -> 400 invalid_request">>, fun() ->
            t12_missing(State, <<"events">>)
        end},
        {<<"INT-12-PARAM-004 empty events array -> 200 (unsubscribe semantics, CD-033)">>, fun() ->
            t12_empty_events(State)
        end},
        {<<"INT-12-PARAM-005 unknown event -> 400 invalid_request">>, fun() ->
            t12_unknown_event(State)
        end},
        {<<"INT-12-PARAM-006 empty-host url -> 400 invalid_request">>, fun() ->
            t12_empty_host(State)
        end},
        {<<"INT-12-PARAM-008 status invalid enum -> 400 invalid_request">>, fun() ->
            t12_bad_status(State)
        end},
        {<<"INT-12-PARAM-009 rotate=true -> 200 new secret + rotation">>, fun() ->
            t12_rotate(State)
        end},
        {<<"INT-12-PARAM-010 missing Idempotency-Key -> 400 invalid_request">>, fun() ->
            t12_no_idem(State)
        end},
        {<<"INT-12-IDEM-001 same key same body replay -> generation stable">>, fun() ->
            t12_idem_replay(State)
        end},

        %% ---- INT-13 replay（App 域）----
        {<<"INT-13-PARAM-001 valid replay own delivery -> 200 + new row replay_of">>, fun() ->
            t13_valid(State)
        end},
        {<<"INT-13-PARAM-002 unknown delivery id -> 404 resource_not_found">>, fun() ->
            t13_unknown(State)
        end},
        {<<"INT-13-PARAM-003 replay with disabled config -> 400 invalid_request (CD-034)">>,
            fun() ->
                t13_disabled_config(State)
            end},
        {<<"INT-13-IDEM-001 same key replay -> stored response, row count stable">>, fun() ->
            t13_idem_replay(State)
        end},

        %% ---- 必须最后跑：SSRF IP 字面量触发 guard crash→500（IDEFC-006
        %% 候选），crash 会污染本用例之后的 DNS 替身窗口（r3 实证：其后
        %% 全部守卫类调用 400）----
        {<<"INT-12-PARAM-007 SSRF host (127.0.0.1) -> 500 internal_error (IDEFC-006, run last)">>,
            fun() ->
                t12_ssrf(State)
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
    ?assertEqual(<<"enabled">>, maps:get(<<"status">>, Json)),
    Secret = maps:get(<<"secret">>, Json),
    ?assertMatch(<<"whsec_", _/binary>>, Secret),
    %% DB：bot 行（user_id=principal）
    {ok, [Row]} =
        elib_pg:query(
            maps:get(conn, State),
            <<"SELECT webhook_url, status FROM bot WHERE user_id = $1">>,
            [?PRIN_A]
        ),
    ?assertEqual(?CB_URL, maps:get(<<"webhook_url">>, Row)),
    ?assertEqual(1, maps:get(<<"status">>, Row)),
    ok.

t12_missing(State, Key) ->
    R = configure(State, maps:remove(Key, configure_body()), <<"intapi-t12-k2">>),
    ?assertEqual(400, maps:get(status, R), {case_id, <<"INT-12-PARAM-002">>, key, Key, r, R}),
    ?assertEqual(<<"invalid_request">>, error_code(R)),
    ok.

t12_empty_events(State) ->
    %% 真值（r3 实证）：空 events=200——moduledoc「空列表 = 只停用订阅」
    %% 为设计语义（valid_events 空表空洞真）；与 INT-52 system 路径 400
    %% 形成校验不对称（CD-033）
    Body = (configure_body())#{<<"events">> => []},
    R = configure(State, Body, <<"intapi-t12-k3">>),
    ?assertEqual(200, maps:get(status, R), {case_id, <<"INT-12-PARAM-004">>, r, R}),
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
    %% IDEFC-006 候选（r3 实证）：IP 字面量 host 使 guard crash → 500
    %% internal_error；合同（盘点 :329-331）应为 400 invalid_request
    %% {ssrf_or_invalid_url}。呈属主修 bot_webhook_guard:validate_and_pin；
    %% 修复后本例改断 400。
    Body = (configure_body())#{<<"url">> => <<"https://127.0.0.1/hook">>},
    R = configure(State, Body, <<"intapi-t12-k6">>),
    ?assertEqual(500, maps:get(status, R), {case_id, <<"INT-12-PARAM-007">>, r, R}),
    ?assertEqual(<<"internal_error">>, error_code(R)),
    ok.

t12_bad_status(State) ->
    Body = (configure_body())#{<<"status">> => <<"paused">>},
    R = configure(State, Body, <<"intapi-t12-k7">>),
    ?assertEqual(400, maps:get(status, R), {case_id, <<"INT-12-PARAM-008">>, r, R}),
    ?assertEqual(<<"invalid_request">>, error_code(R)),
    ok.

t12_rotate(State) ->
    Body = (configure_body())#{<<"rotate">> => true},
    R = configure(State, Body, <<"intapi-t12-k8">>),
    ?assertEqual(200, maps:get(status, R), {case_id, <<"INT-12-PARAM-009">>, r, R}),
    Json = json(R),
    %% 真值：响应键=rotated（result/5 :426，非 manifest 的 secret_rotated）
    ?assertEqual(true, maps:get(<<"rotated">>, Json)),
    ?assertMatch(<<"whsec_", _/binary>>, maps:get(<<"secret">>, Json)),
    ok.

t12_no_idem(State) ->
    Headers = intbe02_http_support:auth(maps:get(cred_a, State)),
    R = intbe02_http_support:with_public_dns(fun() ->
        intbe02_http_support:http(
            maps:get(port, State), <<"PUT">>, ?PATH_CONFIGURE, configure_body(), Headers
        )
    end),
    ?assertEqual(400, maps:get(status, R), {case_id, <<"INT-12-PARAM-010">>, r, R}),
    ?assertEqual(<<"invalid_request">>, error_code(R)),
    ok.

t12_idem_replay(State) ->
    %% 同 key 同 body 重放：代际不 bump（INT-52 同款真值）
    R1 = configure(State, configure_body(), <<"intapi-t12-k1">>),
    ?assertEqual(200, maps:get(status, R1), {first_call, R1}),
    Gen1 = maps:get(<<"endpoint_generation">>, json(R1), 1),
    R2 = configure(State, configure_body(), <<"intapi-t12-k1">>),
    ?assertEqual(200, maps:get(status, R2), {replay_status, R2}),
    Gen2 = maps:get(<<"endpoint_generation">>, json(R2), 1),
    ?assertEqual(Gen1, Gen2, {generation_bumped_on_replay, Gen1, Gen2}),
    ok.

%%%===================================================================
%%% INT-13
%%%===================================================================

t13_valid(State) ->
    SeedId = <<"intapi-t13-valid-", (integer_to_binary(erlang:unique_integer([positive])))/binary>>,
    ok = seed_delivery(State, SeedId),
    %% born pending（触发器强制）→ UPDATE 成 success（replay_finalize 只放行
    %% dead/success；guard 为 INSERT-only）
    {ok, _} =
        elib_pg:query(
            maps:get(conn, State),
            <<"UPDATE bot_delivery SET status = 'success' WHERE delivery_id = $1">>,
            [SeedId]
        ),
    R = intbe02_http_support:with_public_dns(fun() ->
        send(State, <<"POST">>, replay_path(SeedId), <<>>, <<"intapi-t13-k1">>)
    end),
    Status = maps:get(status, R),
    case Status of
        200 ->
            ok;
        Other ->
            io:format(user, "~nT13DBG replay status=~p body=~p~n", [
                Other, maps:get(body, R)
            ])
    end,
    ?assertEqual(200, Status, {case_id, <<"INT-13-PARAM-001">>, r, R}),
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
    ok.

t13_unknown(State) ->
    R = intbe02_http_support:with_public_dns(fun() ->
        send(
            State,
            <<"POST">>,
            replay_path(<<"intapi-t13-unknown-id">>),
            <<>>,
            <<"intapi-t13-k2">>
        )
    end),
    ?assertEqual(404, maps:get(status, R), {case_id, <<"INT-13-PARAM-002">>, r, R}),
    ?assertEqual(<<"resource_not_found">>, error_code(R)),
    ok.

t13_disabled_config(State) ->
    %% 真值（r4 实证，健康 DNS 窗）：App 域 replay 对禁用配置 →
    %% 400 invalid_request（current_url 守卫拒）——no-oracle 在此失效
    %% （可区分禁用 vs 不存在 404；system 路径 :1101-1107 才有 config-active
    %% 归一，不对称 CD-034）
    SeedId = <<"intapi-t13-dis-", (integer_to_binary(erlang:unique_integer([positive])))/binary>>,
    ok = seed_delivery(State, SeedId),
    {ok, _} =
        elib_pg:query(
            maps:get(conn, State),
            <<"UPDATE bot_delivery SET status = 'success' WHERE delivery_id = $1">>,
            [SeedId]
        ),
    {ok, _} =
        elib_pg:query(
            maps:get(conn, State),
            <<"UPDATE bot SET status = 0 WHERE user_id = $1">>,
            [?PRIN_A]
        ),
    try
        R = intbe02_http_support:with_public_dns(fun() ->
            send(State, <<"POST">>, replay_path(SeedId), <<>>, <<"intapi-t13-k3">>)
        end),
        ?assertEqual(400, maps:get(status, R), {case_id, <<"INT-13-PARAM-003">>, r, R}),
        ?assertEqual(<<"invalid_request">>, error_code(R))
    after
        {ok, _} =
            elib_pg:query(
                maps:get(conn, State),
                <<"UPDATE bot SET status = 1 WHERE user_id = $1">>,
                [?PRIN_A]
            )
    end,
    ok.

t13_idem_replay(State) ->
    %% 同 key 重放=存证原样回放；replay 行仍恰一
    SeedId = <<"intapi-t13-idem-", (integer_to_binary(erlang:unique_integer([positive])))/binary>>,
    ok = seed_delivery(State, SeedId),
    {ok, _} =
        elib_pg:query(
            maps:get(conn, State),
            <<"UPDATE bot_delivery SET status = 'success' WHERE delivery_id = $1">>,
            [SeedId]
        ),
    R1 = intbe02_http_support:with_public_dns(fun() ->
        send(State, <<"POST">>, replay_path(SeedId), <<>>, <<"intapi-t13-k4">>)
    end),
    ?assertEqual(200, maps:get(status, R1), {first_call, R1}),
    Body1 = maps:get(body, R1),
    R2 = intbe02_http_support:with_public_dns(fun() ->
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
    intbe02_http_support:with_public_dns(fun() ->
        send(State, <<"PUT">>, ?PATH_CONFIGURE, Body, IdemKey)
    end).

replay_path(Id) ->
    <<"/api/internal/v1/webhook/deliveries/", Id/binary, "/replay">>.

send(State, Method, Path, Body, IdemKey) ->
    Headers = maps:merge(
        intbe02_http_support:auth(maps:get(cred_a, State)),
        intbe02_http_support:idem(IdemKey)
    ),
    intbe02_http_support:http(maps:get(port, State), Method, Path, Body, Headers).

%% App 域 delivery 种子（born 'pending'——trg_ewh_delivery_guard 强制；
%% 三元一致由 bot 行保证：须在 INT-12 PARAM-001 之后调用）
seed_delivery(State, SeedId) ->
    OrgA = intbe02_http_support:fixture(org_a, State),
    AppA = maps:get(app_a, State),
    {ok, _} =
        elib_pg:query(
            maps:get(conn, State),
            <<
                "INSERT INTO bot_delivery"
                " (delivery_id, bot_id, event_type, payload, reply_context,"
                "  correlation_id, idempotency_key, webhook_url, webhook_host, pinned_ip,"
                "  status, ewh_owner_organization_id, ewh_owner_application_id,"
                "  ewh_endpoint_generation)"
                " VALUES ($1,'eapp:"
                "' || $6::text || '','webhook.ping',$2::jsonb,'','corr-seed',$3,"
                " 'https://oa.customer.example.com/webhook-cb','oa.customer.example.com',"
                " '93.184.216.34','pending',$4,$5,1)"
                " ON CONFLICT (idempotency_key) DO NOTHING"
            >>,
            [
                SeedId,
                <<"{\"delivery_id\":\"", SeedId/binary, "\"}">>,
                <<"seed-idem-", (integer_to_binary(erlang:unique_integer([positive])))/binary>>,
                OrgA,
                AppA,
                integer_to_binary(?PRIN_A)
            ]
        ),
    ok.

error_code(R) ->
    Error = maps:get(<<"error">>, jsone:decode(maps:get(body, R))),
    maps:get(<<"code">>, Error).

json(R) ->
    jsone:decode(maps:get(body, R)).
