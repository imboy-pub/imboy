%%% @doc P07a：INT-33 GET /customer-service/seats（坐席列表）+ INT-34 GET
%%% /customer-service/seats/{business_identity_id}（坐席详情）参数级真实
%%% HTTP 集成测试（A1-d 缺口两 op 参数矩阵 0）。
%%%
%%% 断言基准 = handler/logic 实际行为（enterprise_cs_seat_handler +
%%% enterprise_cs_seat_logic + enterprise_internal_read_page 标准骨架）：
%%%  * INT-33（幂等 not_required）：valid 默认 → 200 {items,limit=50,...}
%%%    （item 五键 organization_id/business_identity_id/enabled/max_concurrent/
%%%    version）；limit=1 别名 → 200；page_size 0/101/与 limit 同传/垃圾
%%%    cursor → 400；**未知 query 键即 400**（handler :28 keys 差集——本族
%%%    独有方言）；**读也计数**：请求后 usage 行 seat.read 递增（DB 断言）；
%%%  * INT-34（幂等 not_required）：995701 详情 → 200 单 seat 对象
%%%    （enabled/max_concurrent 种子值断言）；未知身份 → 404；**org B 身份
%%%    995702 → 404**（org 域外 no-oracle）；非数字段 → 400；query 参数
%%%    被校验但被忽略（page_size=101 仍 400——"validated-then-ignored" 实证）。
%%%
%%% 载体：基架已种 CS 业务身份 995701（Org_A）/995702（Org_B）；setup 经
%%% SQL 种一 enabled 坐席行（customer_service_seat，整型列字面量拼接）。
%%% CS feature：include/generated/imboy_product_features.hrl 宏 true（beam
%%% 在编实证），路由/逻辑双门全通。
%%% 执行：`IMBOYENV=test INTBE02_INTTEST_PG_USER=.. INTBE02_INTTEST_PG_PASSWORD=..
%%% make eunit t=enterprise_cs_seat_read_param_http_tests`。
-module(enterprise_cs_seat_read_param_http_tests).

-include_lib("eunit/include/eunit.hrl").

-define(PATH_LIST, <<"/api/internal/v1/customer-service/seats">>).
-define(SEED_IDENTITY, 995701).
-define(FOREIGN_IDENTITY, 995702).

%%%===================================================================
%%% Suite
%%%===================================================================

cs_seat_read_matrix_test_() ->
    {timeout, 900, {setup, fun setup/0, fun teardown/1, fun build_cases/1}}.

setup() ->
    State0 = intbe02_http_support:setup_all(),
    %% 种 enabled 坐席（整型列字面量拼接，参数化整型撞 42P18）
    Conn = maps:get(conn, State0),
    OrgBin = integer_to_binary(intbe02_http_support:fixture(org_a, State0)),
    ByBin = integer_to_binary(intbe02_http_support:fixture(h_a1, State0)),
    {ok, _} =
        elib_pg:query(
            Conn,
            <<
                "INSERT INTO customer_service_seat"
                " (organization_id, business_identity_id, function_key, enabled,"
                "  max_concurrent, created_by_user_id)"
                " VALUES (",
                OrgBin/binary,
                ", 995701, 'customer_service', true, 3, ",
                ByBin/binary,
                ")"
            >>,
            []
        ),
    State0#{usage_before => usage_reads(State0)}.

teardown(State) ->
    intbe02_http_support:teardown_all(State).

build_cases(State) ->
    ok = intbe02_http_support:cover(<<"INT-33">>, State),
    ok = intbe02_http_support:cover(<<"INT-34">>, State),
    [
        %% ---- INT-33 坐席列表 ----
        {<<"INT-33-PARAM-001 valid defaults -> 200 limit=50 + seat row">>, fun() ->
            t33_valid(State)
        end},
        {<<"INT-33-PARAM-002 limit=1 alias -> 200">>, fun() ->
            t33_limit_alias(State)
        end},
        {<<"INT-33-PARAM-003 page_size 0 -> 400 invalid_request">>, fun() ->
            t33_ps_zero(State)
        end},
        {<<"INT-33-PARAM-004 page_size 101 -> 400 invalid_request">>, fun() ->
            t33_ps_over(State)
        end},
        {<<"INT-33-PARAM-005 page_size + limit together -> 400">>, fun() ->
            t33_alias_combo(State)
        end},
        {<<"INT-33-PARAM-006 garbage cursor -> 400 invalid_request">>, fun() ->
            t33_bad_cursor(State)
        end},
        {<<"INT-33-PARAM-007 unknown query key -> 400 invalid_request">>, fun() ->
            t33_unknown_qs(State)
        end},
        {<<"INT-33-PARAM-008 read counts usage seat.read">>, fun() ->
            t33_usage_bump(State)
        end},

        %% ---- INT-34 坐席详情 ----
        {<<"INT-34-PARAM-001 seeded seat detail -> 200 object">>, fun() ->
            t34_detail(State)
        end},
        {<<"INT-34-PARAM-002 unknown identity -> 404 resource_not_found">>, fun() ->
            t34_unknown(State)
        end},
        {<<"INT-34-PARAM-003 foreign org identity 995702 -> 404 no-oracle">>, fun() ->
            t34_foreign(State)
        end},
        {<<"INT-34-PARAM-004 non-numeric identity -> 400 invalid_request">>, fun() ->
            t34_non_numeric(State)
        end},
        {<<"INT-34-PARAM-005 query validated-then-ignored (page_size=101 -> 400)">>, fun() ->
            t34_qs_validated(State)
        end}
    ].

%%%===================================================================
%%% INT-33
%%%===================================================================

t33_valid(State) ->
    R = get_qs(State, <<"">>),
    ?assertEqual(200, maps:get(status, R), {case_id, <<"INT-33-PARAM-001">>, r, R}),
    Json = json(R),
    lists:foreach(
        fun(Key) -> ?assert(maps:is_key(Key, Json), {field_missing, Key}) end,
        [<<"items">>, <<"limit">>, <<"has_more">>, <<"next_cursor">>]
    ),
    ?assertEqual(50, maps:get(<<"limit">>, Json)),
    lists:foreach(
        fun(Item) ->
            lists:foreach(
                fun(Key) -> ?assert(maps:is_key(Key, Item), {item_field_missing, Key}) end,
                [
                    <<"organization_id">>,
                    <<"business_identity_id">>,
                    <<"enabled">>,
                    <<"max_concurrent">>,
                    <<"version">>
                ]
            )
        end,
        maps:get(<<"items">>, Json)
    ),
    true =
        lists:any(
            fun(Item) ->
                maps:get(<<"business_identity_id">>, Item) =:= ?SEED_IDENTITY
            end,
            maps:get(<<"items">>, Json)
        ),
    ok.

t33_limit_alias(State) ->
    R = get_qs(State, <<"?limit=1">>),
    ?assertEqual(200, maps:get(status, R), {case_id, <<"INT-33-PARAM-002">>, r, R}),
    Json = json(R),
    ?assertEqual(1, maps:get(<<"limit">>, Json)),
    ?assert(length(maps:get(<<"items">>, Json)) =< 1),
    ok.

t33_ps_zero(State) ->
    R = get_qs(State, <<"?page_size=0">>),
    ?assertEqual(400, maps:get(status, R), {case_id, <<"INT-33-PARAM-003">>, r, R}),
    ?assertEqual(<<"invalid_request">>, error_code(R)),
    ok.

t33_ps_over(State) ->
    R = get_qs(State, <<"?page_size=101">>),
    ?assertEqual(400, maps:get(status, R), {case_id, <<"INT-33-PARAM-004">>, r, R}),
    ?assertEqual(<<"invalid_request">>, error_code(R)),
    ok.

t33_alias_combo(State) ->
    R = get_qs(State, <<"?page_size=10&limit=20">>),
    ?assertEqual(400, maps:get(status, R), {case_id, <<"INT-33-PARAM-005">>, r, R}),
    ?assertEqual(<<"invalid_request">>, error_code(R)),
    ok.

t33_bad_cursor(State) ->
    R = get_qs(State, <<"?cursor=garbage-cursor-not-signed">>),
    ?assertEqual(400, maps:get(status, R), {case_id, <<"INT-33-PARAM-006">>, r, R}),
    ?assertEqual(<<"invalid_request">>, error_code(R)),
    ok.

t33_unknown_qs(State) ->
    %% 本族方言：未知 query 键即 400（handler keys 差集）
    R = get_qs(State, <<"?foo=1">>),
    ?assertEqual(400, maps:get(status, R), {case_id, <<"INT-33-PARAM-007">>, r, R}),
    ?assertEqual(<<"invalid_request">>, error_code(R)),
    ok.

t33_usage_bump(State) ->
    %% 读也计数：本例请求后 usage seat.read 总数较 setup 快照 +1
    Before = maps:get(usage_before, State),
    R = get_qs(State, <<"?limit=1">>),
    ?assertEqual(200, maps:get(status, R), {case_id, <<"INT-33-PARAM-008">>, r, R}),
    After = usage_reads(State),
    ?assert(After > Before, {usage_should_bump, Before, After}),
    ok.

%%%===================================================================
%%% INT-34
%%%===================================================================

t34_detail(State) ->
    R = get_detail(State, ?SEED_IDENTITY),
    ?assertEqual(200, maps:get(status, R), {case_id, <<"INT-34-PARAM-001">>, r, R}),
    Json = json(R),
    lists:foreach(
        fun(Key) -> ?assert(maps:is_key(Key, Json), {field_missing, Key}) end,
        [
            <<"organization_id">>,
            <<"business_identity_id">>,
            <<"enabled">>,
            <<"max_concurrent">>,
            <<"version">>
        ]
    ),
    ?assertEqual(?SEED_IDENTITY, maps:get(<<"business_identity_id">>, Json)),
    ?assertEqual(true, maps:get(<<"enabled">>, Json)),
    ?assertEqual(3, maps:get(<<"max_concurrent">>, Json)),
    ok.

t34_unknown(State) ->
    R = get_detail(State, 995300999),
    ?assertEqual(404, maps:get(status, R), {case_id, <<"INT-34-PARAM-002">>, r, R}),
    ?assertEqual(<<"resource_not_found">>, error_code(R)),
    ok.

t34_foreign(State) ->
    %% org 域外身份（995702 属 Org_B）→ org 内查无 → 404 no-oracle
    R = get_detail(State, ?FOREIGN_IDENTITY),
    ?assertEqual(404, maps:get(status, R), {case_id, <<"INT-34-PARAM-003">>, r, R}),
    ?assertEqual(<<"resource_not_found">>, error_code(R)),
    ok.

t34_non_numeric(State) ->
    Headers = intbe02_http_support:auth(maps:get(cred_a, State)),
    R =
        intbe02_http_support:http(
            maps:get(port, State),
            <<"GET">>,
            <<?PATH_LIST/binary, "/abc">>,
            #{},
            Headers
        ),
    ?assertEqual(400, maps:get(status, R), {case_id, <<"INT-34-PARAM-004">>, r, R}),
    ?assertEqual(<<"invalid_request">>, error_code(R)),
    ok.

t34_qs_validated(State) ->
    %% query 参数被校验但被忽略：page_size=101 仍走 read_page 校验 → 400
    R1 = get_qs(State, <<"?page_size=101">>),
    ?assertEqual(
        400,
        maps:get(status, R1),
        {case_id, <<"INT-34-PARAM-005">>, list_qs, R1}
    ),
    ok.

%%%===================================================================
%%% Helpers
%%%===================================================================

usage_reads(State) ->
    OrgA = intbe02_http_support:fixture(org_a, State),
    AppA = maps:get(app_a, State),
    {ok, Rows} =
        elib_pg:query(
            maps:get(conn, State),
            <<
                "SELECT counter FROM enterprise_application_usage"
                " WHERE organization_id = $1 AND application_id = $2"
                "   AND metric = 'seat.read'"
            >>,
            [OrgA, AppA]
        ),
    lists:sum([maps:get(<<"counter">>, Row) || Row <- Rows]).

get_qs(State, Qs) ->
    Headers = intbe02_http_support:auth(maps:get(cred_a, State)),
    intbe02_http_support:http(
        maps:get(port, State), <<"GET">>, <<?PATH_LIST/binary, Qs/binary>>, #{}, Headers
    ).

get_detail(State, IdentityId) ->
    Headers = intbe02_http_support:auth(maps:get(cred_a, State)),
    IdBin = integer_to_binary(IdentityId),
    intbe02_http_support:http(
        maps:get(port, State),
        <<"GET">>,
        <<?PATH_LIST/binary, "/", IdBin/binary>>,
        #{},
        Headers
    ).

error_code(R) ->
    Error = maps:get(<<"error">>, jsone:decode(maps:get(body, R))),
    maps:get(<<"code">>, Error).

json(R) ->
    jsone:decode(maps:get(body, R)).
