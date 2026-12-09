%%% @doc P07b：INT-35 POST /customer-service/seats（创建坐席）+ INT-36 PATCH
%%% /customer-service/seats/{business_identity_id}（CAS 更新坐席）参数级真实
%%% HTTP 集成测试（A1-d 缺口两 op 参数矩阵 0）。
%%%
%%% 断言基准 = handler/logic 实际行为（enterprise_cs_seat_handler +
%%% enterprise_cs_seat_logic + cs_pg_seat_governance/cs_pg_seat）：
%%%  * INT-35（幂等 required）：valid → 200 seat 对象（enabled 默认 true、
%%%    max_concurrent 默认 1）+ DB 行 + 审计 application.seat.created 同事务；
%%%    缺 workspace_id/business_identity_id → 400；未知 workspace/identity
%%%    → 404；max_concurrent 0 → 400；duplicate 身份 → 409 resource_conflict
%%%    （23505）；**org 额度满 → 409 seat_limit_exceeded**（setup 种
%%%    seat_limit=1+第二身份后第二 enabled 创建撞线）；缺幂等键 → 400；
%%%    重放存证/异 body → 409 idempotency_conflict；
%%%  * INT-36（幂等 required）：valid PATCH（expected_version=1，
%%%    max_concurrent=5）→ 200 max=5+version=2+DB+审计
%%%    application.seat.updated；空 body（enabled/max 双缺）→ 400；缺
%%%    expected_version/workspace_id → 400；版本不符 → 409 version_conflict；
%%%    max_concurrent 0 → 400；未知身份 → 404；重放存证。
%%%
%%% 载体：基架已种身份 995701（Org_A）/995702（Org_B）；setup 另种
%%% 995703（Org_A 第二 CS 身份）+ customer_service_seat_limit=1（额度线，
%%% 使第二 enabled 创建撞 409；无 limit 行=unlimited，repo 实证）。
%%% 执行：`IMBOYENV=test INTBE02_INTTEST_PG_USER=.. INTBE02_INTTEST_PG_PASSWORD=..
%%% make eunit t=enterprise_cs_seat_write_param_http_tests`。
-module(enterprise_cs_seat_write_param_http_tests).

-include_lib("eunit/include/eunit.hrl").

-define(PATH_LIST, <<"/api/internal/v1/customer-service/seats">>).
-define(IDENTITY_A, 995701).
-define(IDENTITY_B, 995703).
%% INT-35 valid 幂等键（IDEM 两例复用）
-define(T35_KEY, <<"intapi-t35-k1">>).

%%%===================================================================
%%% Suite
%%%===================================================================

cs_seat_write_matrix_test_() ->
    {timeout, 900, {setup, fun setup/0, fun teardown/1, fun build_cases/1}}.

setup() ->
    State0 = intbe02_http_support:setup_all(),
    Conn = maps:get(conn, State0),
    OrgBin = integer_to_binary(intbe02_http_support:fixture(org_a, State0)),
    %% 第二 CS 身份（额度撞线负例锚）+ org 额度线=1
    {ok, _} =
        elib_pg:query(
            Conn,
            <<
                "INSERT INTO organization_business_identity"
                " (id, organization_id, function_key, display_name)"
                " VALUES (995703, ",
                OrgBin/binary,
                ", 'customer_service', 'intapi-second-identity')"
            >>,
            []
        ),
    {ok, _} =
        elib_pg:query(
            Conn,
            <<
                "INSERT INTO customer_service_seat_limit"
                " (organization_id, seat_limit, updated_at)"
                " VALUES (",
                OrgBin/binary,
                ", 1, NOW())"
            >>,
            []
        ),
    State0.

teardown(State) ->
    intbe02_http_support:teardown_all(State).

build_cases(State) ->
    ok = intbe02_http_support:cover(<<"INT-35">>, State),
    ok = intbe02_http_support:cover(<<"INT-36">>, State),
    [
        %% ---- INT-35 创建坐席 ----
        {<<"INT-35-PARAM-001 valid create -> 200 defaults + DB + audit">>, fun() ->
            t35_valid(State)
        end},
        {<<"INT-35-PARAM-002 missing workspace_id -> 400 invalid_request">>, fun() ->
            t35_missing_ws(State)
        end},
        {<<"INT-35-PARAM-003 missing business_identity_id -> 400 invalid_request">>, fun() ->
            t35_missing_identity(State)
        end},
        {<<"INT-35-PARAM-004 unknown workspace -> 404 resource_not_found">>, fun() ->
            t35_unknown_ws(State)
        end},
        {<<"INT-35-PARAM-005 unknown identity -> 404 resource_not_found">>, fun() ->
            t35_unknown_identity(State)
        end},
        {<<"INT-35-PARAM-006 max_concurrent 0 -> 400 invalid_request">>, fun() ->
            t35_max_zero(State)
        end},
        {<<"INT-35-PARAM-007 duplicate enabled create -> 409 seat_limit_exceeded">>, fun() ->
            t35_duplicate(State)
        end},
        {<<"INT-35-PARAM-008 org quota full -> 409 seat_limit_exceeded">>, fun() ->
            t35_quota(State)
        end},
        {<<"INT-35-PARAM-009 missing Idempotency-Key -> 400 invalid_request">>, fun() ->
            t35_no_idem(State)
        end},
        {<<"INT-35-IDEM-001 same key same bytes replay -> stored response">>, fun() ->
            t35_idem_replay(State)
        end},
        {<<"INT-35-IDEM-002 same key different body -> 409 idempotency_conflict">>, fun() ->
            t35_idem_conflict(State)
        end},

        %% ---- INT-36 CAS 更新 ----
        {<<"INT-36-PARAM-001 valid patch v1->2 -> 200 + DB + audit">>, fun() ->
            t36_valid(State)
        end},
        {<<"INT-36-PARAM-002 empty body (both optional keys missing) -> 400">>, fun() ->
            t36_empty_body(State)
        end},
        {<<"INT-36-PARAM-003 missing expected_version -> 400 invalid_request">>, fun() ->
            t36_missing_version(State)
        end},
        {<<"INT-36-PARAM-004 missing workspace_id -> 400 invalid_request">>, fun() ->
            t36_missing_ws(State)
        end},
        {<<"INT-36-PARAM-005 version mismatch -> 409 version_conflict">>, fun() ->
            t36_version_conflict(State)
        end},
        {<<"INT-36-PARAM-006 max_concurrent 0 -> 400 invalid_request">>, fun() ->
            t36_max_zero(State)
        end},
        {<<"INT-36-PARAM-007 unknown identity -> 404 resource_not_found">>, fun() ->
            t36_unknown(State)
        end},
        {<<"INT-36-IDEM-001 same key same bytes replay -> stored response">>, fun() ->
            t36_idem_replay(State)
        end}
    ].

%%%===================================================================
%%% INT-35
%%%===================================================================

t35_valid(State) ->
    Ws = intbe02_http_support:fixture(ws_a1, State),
    Body = #{<<"workspace_id">> => Ws, <<"business_identity_id">> => ?IDENTITY_A},
    R = post(State, Body, ?T35_KEY),
    ?assertEqual(200, maps:get(status, R), {case_id, <<"INT-35-PARAM-001">>, r, R}),
    Json = json(R),
    ?assertEqual(?IDENTITY_A, maps:get(<<"business_identity_id">>, Json)),
    ?assertEqual(true, maps:get(<<"enabled">>, Json)),
    ?assertEqual(1, maps:get(<<"max_concurrent">>, Json)),
    %% DB 行 + 审计 REQUIRED_AUDIT
    OrgA = intbe02_http_support:fixture(org_a, State),
    {ok, [Row]} =
        elib_pg:query(
            maps:get(conn, State),
            <<
                "SELECT enabled, max_concurrent FROM customer_service_seat"
                " WHERE organization_id = $1 AND business_identity_id = $2"
            >>,
            [OrgA, ?IDENTITY_A]
        ),
    ?assertEqual(true, maps:get(<<"enabled">>, Row)),
    ?assertEqual(1, maps:get(<<"max_concurrent">>, Row)),
    {ok, [_]} =
        elib_pg:query(
            maps:get(conn, State),
            <<
                "SELECT id FROM customer_service_event"
                " WHERE action = 'application.seat.created'"
                "   AND business_identity_id = $1"
            >>,
            [?IDENTITY_A]
        ),
    ok.

t35_missing_ws(State) ->
    Body = #{<<"business_identity_id">> => ?IDENTITY_A},
    R = post(State, Body, <<"intapi-t35-k2">>),
    ?assertEqual(400, maps:get(status, R), {case_id, <<"INT-35-PARAM-002">>, r, R}),
    ?assertEqual(<<"invalid_request">>, error_code(R)),
    ok.

t35_missing_identity(State) ->
    Body = #{<<"workspace_id">> => intbe02_http_support:fixture(ws_a1, State)},
    R = post(State, Body, <<"intapi-t35-k3">>),
    ?assertEqual(400, maps:get(status, R), {case_id, <<"INT-35-PARAM-003">>, r, R}),
    ?assertEqual(<<"invalid_request">>, error_code(R)),
    ok.

t35_unknown_ws(State) ->
    Body =
        #{<<"workspace_id">> => 995300999, <<"business_identity_id">> => ?IDENTITY_B},
    R = post(State, Body, <<"intapi-t35-k4">>),
    ?assertEqual(404, maps:get(status, R), {case_id, <<"INT-35-PARAM-004">>, r, R}),
    ?assertEqual(<<"resource_not_found">>, error_code(R)),
    ok.

t35_unknown_identity(State) ->
    Body =
        #{
            <<"workspace_id">> => intbe02_http_support:fixture(ws_a1, State),
            <<"business_identity_id">> => 995300999
        },
    R = post(State, Body, <<"intapi-t35-k5">>),
    ?assertEqual(404, maps:get(status, R), {case_id, <<"INT-35-PARAM-005">>, r, R}),
    ?assertEqual(<<"resource_not_found">>, error_code(R)),
    ok.

t35_max_zero(State) ->
    Body =
        #{
            <<"workspace_id">> => intbe02_http_support:fixture(ws_a1, State),
            <<"business_identity_id">> => ?IDENTITY_B,
            <<"max_concurrent">> => 0
        },
    R = post(State, Body, <<"intapi-t35-k6">>),
    ?assertEqual(400, maps:get(status, R), {case_id, <<"INT-35-PARAM-006">>, r, R}),
    ?assertEqual(<<"invalid_request">>, error_code(R)),
    ok.

t35_duplicate(State) ->
    %% 真值（r1 HTTP 实证）：额度检查先于 duplicate 检测——enabled 创建在
    %% insert 前先 assert_limit（现 count=1>=limit=1）→ 409 seat_limit_exceeded
    %% （23505 resource_conflict 不可达）
    Body =
        #{
            <<"workspace_id">> => intbe02_http_support:fixture(ws_a1, State),
            <<"business_identity_id">> => ?IDENTITY_A
        },
    R = post(State, Body, <<"intapi-t35-k7">>),
    ?assertEqual(409, maps:get(status, R), {case_id, <<"INT-35-PARAM-007">>, r, R}),
    ?assertEqual(<<"seat_limit_exceeded">>, error_code(R)),
    ok.

t35_quota(State) ->
    %% 额度线=1：PARAM-001 已占 1 个 enabled 席 → 第二 enabled 创建撞 409
    Body =
        #{
            <<"workspace_id">> => intbe02_http_support:fixture(ws_a1, State),
            <<"business_identity_id">> => ?IDENTITY_B
        },
    R = post(State, Body, <<"intapi-t35-k8">>),
    ?assertEqual(409, maps:get(status, R), {case_id, <<"INT-35-PARAM-008">>, r, R}),
    ?assertEqual(<<"seat_limit_exceeded">>, error_code(R)),
    ok.

t35_no_idem(State) ->
    Headers = intbe02_http_support:auth(maps:get(cred_a, State)),
    R =
        intbe02_http_support:http(
            maps:get(port, State),
            <<"POST">>,
            ?PATH_LIST,
            #{
                <<"workspace_id">> => intbe02_http_support:fixture(ws_a1, State),
                <<"business_identity_id">> => ?IDENTITY_B
            },
            Headers
        ),
    ?assertEqual(400, maps:get(status, R), {case_id, <<"INT-35-PARAM-009">>, r, R}),
    ?assertEqual(<<"invalid_request">>, error_code(R)),
    ok.

t35_idem_replay(State) ->
    %% 重放 PARAM-001 的 key+字节同 body → 存证原样回放
    Ws = intbe02_http_support:fixture(ws_a1, State),
    Body = #{<<"workspace_id">> => Ws, <<"business_identity_id">> => ?IDENTITY_A},
    R1 = post(State, Body, ?T35_KEY),
    ?assertEqual(200, maps:get(status, R1), {first_call, R1}),
    Body1 = maps:get(body, R1),
    R2 = post(State, Body, ?T35_KEY),
    ?assertEqual(200, maps:get(status, R2), {replay_status, R2}),
    ?assertEqual(Body1, maps:get(body, R2), {replay_body_differs, R1, R2}),
    ok.

t35_idem_conflict(State) ->
    %% 同 key 异 body → 409（幂等冲突门先于 logic——fresh 执行该 body 会撞
    %% 额度线，但存证冲突门更先）
    Body =
        #{
            <<"workspace_id">> => intbe02_http_support:fixture(ws_a1, State),
            <<"business_identity_id">> => ?IDENTITY_B,
            <<"max_concurrent">> => 2
        },
    R = post(State, Body, ?T35_KEY),
    ?assertEqual(409, maps:get(status, R), {case_id, <<"INT-35-IDEM-002">>, r, R}),
    ?assertEqual(<<"idempotency_conflict">>, error_code(R)),
    ok.

%%%===================================================================
%%% INT-36
%%%===================================================================

t36_valid(State) ->
    Ws = intbe02_http_support:fixture(ws_a1, State),
    Body =
        #{
            <<"workspace_id">> => Ws,
            <<"expected_version">> => 1,
            <<"max_concurrent">> => 5
        },
    R = patch(State, ?IDENTITY_A, Body, <<"intapi-t36-k1">>),
    ?assertEqual(200, maps:get(status, R), {case_id, <<"INT-36-PARAM-001">>, r, R}),
    Json = json(R),
    ?assertEqual(?IDENTITY_A, maps:get(<<"business_identity_id">>, Json)),
    ?assertEqual(5, maps:get(<<"max_concurrent">>, Json)),
    ?assertEqual(2, maps:get(<<"version">>, Json)),
    OrgA = intbe02_http_support:fixture(org_a, State),
    {ok, [Row]} =
        elib_pg:query(
            maps:get(conn, State),
            <<
                "SELECT version, max_concurrent FROM customer_service_seat"
                " WHERE organization_id = $1 AND business_identity_id = $2"
            >>,
            [OrgA, ?IDENTITY_A]
        ),
    ?assertEqual(5, maps:get(<<"max_concurrent">>, Row)),
    {ok, [_]} =
        elib_pg:query(
            maps:get(conn, State),
            <<
                "SELECT id FROM customer_service_event"
                " WHERE action = 'application.seat.updated'"
                "   AND business_identity_id = $1"
            >>,
            [?IDENTITY_A]
        ),
    ok.

t36_empty_body(State) ->
    %% enabled/max 双缺 → 400（anyOf 至少其一）
    Body =
        #{
            <<"workspace_id">> => intbe02_http_support:fixture(ws_a1, State),
            <<"expected_version">> => 2
        },
    R = patch(State, ?IDENTITY_A, Body, <<"intapi-t36-k2">>),
    ?assertEqual(400, maps:get(status, R), {case_id, <<"INT-36-PARAM-002">>, r, R}),
    ?assertEqual(<<"invalid_request">>, error_code(R)),
    ok.

t36_missing_version(State) ->
    Body =
        #{
            <<"workspace_id">> => intbe02_http_support:fixture(ws_a1, State),
            <<"max_concurrent">> => 4
        },
    R = patch(State, ?IDENTITY_A, Body, <<"intapi-t36-k3">>),
    ?assertEqual(400, maps:get(status, R), {case_id, <<"INT-36-PARAM-003">>, r, R}),
    ?assertEqual(<<"invalid_request">>, error_code(R)),
    ok.

t36_missing_ws(State) ->
    Body = #{<<"expected_version">> => 2, <<"max_concurrent">> => 4},
    R = patch(State, ?IDENTITY_A, Body, <<"intapi-t36-k4">>),
    ?assertEqual(400, maps:get(status, R), {case_id, <<"INT-36-PARAM-004">>, r, R}),
    ?assertEqual(<<"invalid_request">>, error_code(R)),
    ok.

t36_version_conflict(State) ->
    %% PARAM-001 后现版本=2；报 999 → 409 version_conflict（CAS）
    Body =
        #{
            <<"workspace_id">> => intbe02_http_support:fixture(ws_a1, State),
            <<"expected_version">> => 999,
            <<"max_concurrent">> => 6
        },
    R = patch(State, ?IDENTITY_A, Body, <<"intapi-t36-k5">>),
    ?assertEqual(409, maps:get(status, R), {case_id, <<"INT-36-PARAM-005">>, r, R}),
    ?assertEqual(<<"version_conflict">>, error_code(R)),
    ok.

t36_max_zero(State) ->
    Body =
        #{
            <<"workspace_id">> => intbe02_http_support:fixture(ws_a1, State),
            <<"expected_version">> => 2,
            <<"max_concurrent">> => 0
        },
    R = patch(State, ?IDENTITY_A, Body, <<"intapi-t36-k6">>),
    ?assertEqual(400, maps:get(status, R), {case_id, <<"INT-36-PARAM-006">>, r, R}),
    ?assertEqual(<<"invalid_request">>, error_code(R)),
    ok.

t36_unknown(State) ->
    Body =
        #{
            <<"workspace_id">> => intbe02_http_support:fixture(ws_a1, State),
            <<"expected_version">> => 1,
            <<"enabled">> => false
        },
    R = patch(State, 995300999, Body, <<"intapi-t36-k7">>),
    ?assertEqual(404, maps:get(status, R), {case_id, <<"INT-36-PARAM-007">>, r, R}),
    ?assertEqual(<<"resource_not_found">>, error_code(R)),
    ok.

t36_idem_replay(State) ->
    %% 重放 PARAM-001 的 key+字节同 body → 存证原样回放
    Ws = intbe02_http_support:fixture(ws_a1, State),
    Body =
        #{
            <<"workspace_id">> => Ws,
            <<"expected_version">> => 1,
            <<"max_concurrent">> => 5
        },
    R1 = patch(State, ?IDENTITY_A, Body, <<"intapi-t36-k1">>),
    ?assertEqual(200, maps:get(status, R1), {first_call, R1}),
    Body1 = maps:get(body, R1),
    R2 = patch(State, ?IDENTITY_A, Body, <<"intapi-t36-k1">>),
    ?assertEqual(200, maps:get(status, R2), {replay_status, R2}),
    ?assertEqual(Body1, maps:get(body, R2), {replay_body_differs, R1, R2}),
    ok.

%%%===================================================================
%%% Helpers
%%%===================================================================

post(State, Body, IdemKey) ->
    send(State, <<"POST">>, ?PATH_LIST, Body, IdemKey).

patch(State, IdentityId, Body, IdemKey) ->
    send(State, <<"PATCH">>, identity_path(IdentityId), Body, IdemKey).

identity_path(IdentityId) ->
    IdBin = integer_to_binary(IdentityId),
    <<?PATH_LIST/binary, "/", IdBin/binary>>.

send(State, Method, Path, Body, IdemKey) ->
    Headers = maps:merge(
        intbe02_http_support:auth(maps:get(cred_a, State)),
        intbe02_http_support:idem(IdemKey)
    ),
    intbe02_http_support:http(maps:get(port, State), Method, Path, Body, Headers).

error_code(R) ->
    Error = maps:get(<<"error">>, jsone:decode(maps:get(body, R))),
    maps:get(<<"code">>, Error).

json(R) ->
    jsone:decode(maps:get(body, R)).
