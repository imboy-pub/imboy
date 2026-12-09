%%% @doc P06c：INT-28 GET /projects（项目列表）+ INT-29 GET /projects/{id}
%%% （项目详情）参数级真实 HTTP 集成测试（A1-d 缺口两 op 参数矩阵 0）。
%%%
%%% 断言基准 = handler/logic 实际行为（enterprise_project_handler/_logic）：
%%%  * INT-28（幂等 not_required）：query workspace_id **必填**（缺失/非
%%%    整数 → 400）；status 枚举 active/done/all（默认 all；非法 → 400）；
%%%    valid ws_a1 → 200 envelope limit=50+item 五键+行集含 prj_a1；
%%%    status=done → 200 行集不含 active 的 prj_a1（filter 实证）；
%%%    foreign ws_b1 → 边界拒（kind=workspace W 取自 query，stable 码 r1
%%%    钉死）；page_size 0/101/与 limit 同传/垃圾 cursor → 400；
%%%  * INT-29（幂等 not_required）：prj_a1 详情 → 200 七键（含
%%%    workspace_id/description）；未知 → 404（locate join workspace active
%%%    deny-precedence）；非数字段 → 400。
%%%
%%% 载体：基架 prj_a1=995401（挂 ws_a1，owner=H_A1，status='active'）现成。
%%% 执行：`IMBOYENV=test INTBE02_INTTEST_PG_USER=.. INTBE02_INTTEST_PG_PASSWORD=..
%%% make eunit t=enterprise_project_read_param_http_tests`。
-module(enterprise_project_read_param_http_tests).

-include_lib("eunit/include/eunit.hrl").

-define(PATH_LIST, <<"/api/internal/v1/projects">>).

%%%===================================================================
%%% Suite
%%%===================================================================

project_read_matrix_test_() ->
    {timeout, 900, {setup, fun setup/0, fun teardown/1, fun build_cases/1}}.

setup() ->
    intbe02_http_support:setup_all().

teardown(State) ->
    intbe02_http_support:teardown_all(State).

build_cases(State) ->
    ok = intbe02_http_support:cover(<<"INT-28">>, State),
    ok = intbe02_http_support:cover(<<"INT-29">>, State),
    [
        %% ---- INT-28 项目列表 ----
        {<<"INT-28-PARAM-001 valid ws_a1 -> 200 limit=50 + items incl prj_a1">>, fun() ->
            t28_valid(State)
        end},
        {<<"INT-28-PARAM-002 missing workspace_id -> 400 invalid_request">>, fun() ->
            t28_missing_ws(State)
        end},
        {<<"INT-28-PARAM-003 workspace_id non-integer -> 400 invalid_request">>, fun() ->
            t28_bad_ws(State)
        end},
        {<<"INT-28-PARAM-004 status=active -> 200 + prj_a1 in items">>, fun() ->
            t28_status_active(State)
        end},
        {<<"INT-28-PARAM-005 status=done -> 200 without prj_a1">>, fun() ->
            t28_status_done(State)
        end},
        {<<"INT-28-PARAM-006 status invalid -> 400 invalid_request">>, fun() ->
            t28_status_invalid(State)
        end},
        {<<"INT-28-PARAM-007 foreign workspace -> boundary reject">>, fun() ->
            t28_foreign_ws(State)
        end},
        {<<"INT-28-PARAM-008 page_size 0 -> 400 invalid_request">>, fun() ->
            t28_ps_zero(State)
        end},
        {<<"INT-28-PARAM-009 page_size 101 -> 400 invalid_request">>, fun() ->
            t28_ps_over(State)
        end},
        {<<"INT-28-PARAM-010 page_size + limit together -> 400">>, fun() ->
            t28_alias_combo(State)
        end},
        {<<"INT-28-PARAM-011 garbage cursor -> 400 invalid_request">>, fun() ->
            t28_bad_cursor(State)
        end},

        %% ---- INT-29 项目详情 ----
        {<<"INT-29-PARAM-001 prj_a1 detail -> 200 seven-key view">>, fun() ->
            t29_detail(State)
        end},
        {<<"INT-29-PARAM-002 unknown project -> 404 resource_not_found">>, fun() ->
            t29_unknown(State)
        end},
        {<<"INT-29-PARAM-003 non-numeric project_id -> 400 invalid_request">>, fun() ->
            t29_non_numeric(State)
        end}
    ].

%%%===================================================================
%%% INT-28
%%%===================================================================

t28_valid(State) ->
    Ws = intbe02_http_support:fixture(ws_a1, State),
    WsBin = integer_to_binary(Ws),
    R = get_qs(State, <<"?workspace_id=", WsBin/binary>>),
    ?assertEqual(200, maps:get(status, R), {case_id, <<"INT-28-PARAM-001">>, r, R}),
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
                [<<"project_id">>, <<"name">>, <<"owner_id">>, <<"status">>, <<"created_at">>]
            )
        end,
        maps:get(<<"items">>, Json)
    ),
    Prj = intbe02_http_support:fixture(prj_a1, State),
    true =
        lists:any(
            fun(Item) -> maps:get(<<"project_id">>, Item) =:= Prj end,
            maps:get(<<"items">>, Json)
        ),
    ok.

t28_missing_ws(State) ->
    R = get_qs(State, <<"">>),
    ?assertEqual(400, maps:get(status, R), {case_id, <<"INT-28-PARAM-002">>, r, R}),
    ?assertEqual(<<"invalid_request">>, error_code(R)),
    ok.

t28_bad_ws(State) ->
    R = get_qs(State, <<"?workspace_id=abc">>),
    ?assertEqual(400, maps:get(status, R), {case_id, <<"INT-28-PARAM-003">>, r, R}),
    ?assertEqual(<<"invalid_request">>, error_code(R)),
    ok.

t28_status_active(State) ->
    WsBin = integer_to_binary(intbe02_http_support:fixture(ws_a1, State)),
    R = get_qs(State, <<"?workspace_id=", WsBin/binary, "&status=active">>),
    ?assertEqual(200, maps:get(status, R), {case_id, <<"INT-28-PARAM-004">>, r, R}),
    Prj = intbe02_http_support:fixture(prj_a1, State),
    Ids = [maps:get(<<"project_id">>, I) || I <- maps:get(<<"items">>, json(R))],
    ?assert(lists:member(Prj, Ids), {prj_missing, Ids}),
    ok.

t28_status_done(State) ->
    %% prj_a1 status='active' → done 过滤后不在行集（filter 实证）
    WsBin = integer_to_binary(intbe02_http_support:fixture(ws_a1, State)),
    R = get_qs(State, <<"?workspace_id=", WsBin/binary, "&status=done">>),
    ?assertEqual(200, maps:get(status, R), {case_id, <<"INT-28-PARAM-005">>, r, R}),
    Prj = intbe02_http_support:fixture(prj_a1, State),
    Ids = [maps:get(<<"project_id">>, I) || I <- maps:get(<<"items">>, json(R))],
    ?assertNot(lists:member(Prj, Ids), {active_prj_leaked_into_done, Ids}),
    ok.

t28_status_invalid(State) ->
    WsBin = integer_to_binary(intbe02_http_support:fixture(ws_a1, State)),
    R = get_qs(State, <<"?workspace_id=", WsBin/binary, "&status=bogus">>),
    ?assertEqual(400, maps:get(status, R), {case_id, <<"INT-28-PARAM-006">>, r, R}),
    ?assertEqual(<<"invalid_request">>, error_code(R)),
    ok.

t28_foreign_ws(State) ->
    %% 真值（r1 HTTP 实证+代码链钉死，与 INT-17 同链）：kind=workspace，
    %% W 取自必填 query → workspace_tx 跨 org → organization_boundary_violation
    %% → reply 403（无 locate 前置，404 分支本 op 不可达）
    WsB = intbe02_http_support:fixture(ws_b1, State),
    WsBin = integer_to_binary(WsB),
    R = get_qs(State, <<"?workspace_id=", WsBin/binary>>),
    ?assertEqual(403, maps:get(status, R), {case_id, <<"INT-28-PARAM-007">>, r, R}),
    ?assertEqual(<<"organization_boundary_violation">>, error_code(R)),
    ok.

t28_ps_zero(State) ->
    WsBin = integer_to_binary(intbe02_http_support:fixture(ws_a1, State)),
    R = get_qs(State, <<"?workspace_id=", WsBin/binary, "&page_size=0">>),
    ?assertEqual(400, maps:get(status, R), {case_id, <<"INT-28-PARAM-008">>, r, R}),
    ?assertEqual(<<"invalid_request">>, error_code(R)),
    ok.

t28_ps_over(State) ->
    WsBin = integer_to_binary(intbe02_http_support:fixture(ws_a1, State)),
    R = get_qs(State, <<"?workspace_id=", WsBin/binary, "&page_size=101">>),
    ?assertEqual(400, maps:get(status, R), {case_id, <<"INT-28-PARAM-009">>, r, R}),
    ?assertEqual(<<"invalid_request">>, error_code(R)),
    ok.

t28_alias_combo(State) ->
    WsBin = integer_to_binary(intbe02_http_support:fixture(ws_a1, State)),
    R = get_qs(State, <<"?workspace_id=", WsBin/binary, "&page_size=10&limit=20">>),
    ?assertEqual(400, maps:get(status, R), {case_id, <<"INT-28-PARAM-010">>, r, R}),
    ?assertEqual(<<"invalid_request">>, error_code(R)),
    ok.

t28_bad_cursor(State) ->
    WsBin = integer_to_binary(intbe02_http_support:fixture(ws_a1, State)),
    R =
        get_qs(
            State,
            <<"?workspace_id=", WsBin/binary, "&cursor=garbage-cursor-not-signed">>
        ),
    ?assertEqual(400, maps:get(status, R), {case_id, <<"INT-28-PARAM-011">>, r, R}),
    ?assertEqual(<<"invalid_request">>, error_code(R)),
    ok.

%%%===================================================================
%%% INT-29
%%%===================================================================

t29_detail(State) ->
    Prj = intbe02_http_support:fixture(prj_a1, State),
    R = get_detail(State, Prj),
    ?assertEqual(200, maps:get(status, R), {case_id, <<"INT-29-PARAM-001">>, r, R}),
    Json = json(R),
    lists:foreach(
        fun(Key) -> ?assert(maps:is_key(Key, Json), {field_missing, Key}) end,
        [
            <<"project_id">>,
            <<"name">>,
            <<"owner_id">>,
            <<"status">>,
            <<"created_at">>,
            <<"workspace_id">>,
            <<"description">>
        ]
    ),
    ?assertEqual(Prj, maps:get(<<"project_id">>, Json)),
    ?assertEqual(
        intbe02_http_support:fixture(ws_a1, State), maps:get(<<"workspace_id">>, Json)
    ),
    ?assertEqual(<<"active">>, maps:get(<<"status">>, Json)),
    ok.

t29_unknown(State) ->
    R = get_detail(State, 995300999),
    ?assertEqual(404, maps:get(status, R), {case_id, <<"INT-29-PARAM-002">>, r, R}),
    ?assertEqual(<<"resource_not_found">>, error_code(R)),
    ok.

t29_non_numeric(State) ->
    Headers = intbe02_http_support:auth(maps:get(cred_a, State)),
    R =
        intbe02_http_support:http(
            maps:get(port, State),
            <<"GET">>,
            <<?PATH_LIST/binary, "/abc">>,
            #{},
            Headers
        ),
    ?assertEqual(400, maps:get(status, R), {case_id, <<"INT-29-PARAM-003">>, r, R}),
    ?assertEqual(<<"invalid_request">>, error_code(R)),
    ok.

%%%===================================================================
%%% Helpers
%%%===================================================================

get_qs(State, Qs) ->
    Headers = intbe02_http_support:auth(maps:get(cred_a, State)),
    intbe02_http_support:http(
        maps:get(port, State), <<"GET">>, <<?PATH_LIST/binary, Qs/binary>>, #{}, Headers
    ).

get_detail(State, PrjId) ->
    Headers = intbe02_http_support:auth(maps:get(cred_a, State)),
    PrjBin = integer_to_binary(PrjId),
    intbe02_http_support:http(
        maps:get(port, State),
        <<"GET">>,
        <<?PATH_LIST/binary, "/", PrjBin/binary>>,
        #{},
        Headers
    ).

error_code(R) ->
    Error = maps:get(<<"error">>, jsone:decode(maps:get(body, R))),
    maps:get(<<"code">>, Error).

error_code_safe(R) ->
    try
        {ok, error_code(R)}
    catch
        _:_ -> error
    end.

json(R) ->
    jsone:decode(maps:get(body, R)).
