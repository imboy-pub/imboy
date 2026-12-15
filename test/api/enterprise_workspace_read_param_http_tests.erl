%%% @doc P06：INT-24 GET /workspaces（列表）+ INT-25 GET /workspaces/{id}
%%% （详情）参数级真实 HTTP 集成测试（A1-d 缺口两 op 参数矩阵 0）。
%%%
%%% 断言基准 = handler/logic 实际行为（enterprise_workspace_handler/_logic +
%%% enterprise_internal_read_page 标准骨架）：
%%%  * INT-24（幂等 not_required）：valid 默认 → 200 {items,limit=50,
%%%    has_more,next_cursor}（item 键 workspace_id/name/owner_id/version/
%%%    created_at；已归档不可见）；page_size 0/101 → 400 不截断；page_size
%%%    与 limit 同传 → 400（不比较值，v1 兼容别名禁组合）；垃圾 cursor →
%%%    400；limit 单传 → 200（别名回显）；kind=list org 边界；
%%%  * INT-25（幂等 not_required）：ws_a1/ws_a2 详情 → 200 五键（deny
%%%    precedence：locate_active_tx org+active 先行，跨 org/不存在/已归档
%%%    同码 404——foreign ws_b1 真值 r1 容忍 403/404 后钉死）；未知 → 404；
%%%    非数字段 → 400 middleware 白名单。
%%%
%%% 载体：基架种子 ws_a1/ws_a2（Org_A active）/ws_b1（Org_B）现成。
%%% 执行：`IMBOYENV=test INTBE02_INTTEST_PG_USER=.. INTBE02_INTTEST_PG_PASSWORD=..
%%% make eunit t=enterprise_workspace_read_param_http_tests`。
-module(enterprise_workspace_read_param_http_tests).

-include_lib("eunit/include/eunit.hrl").

-define(PATH_LIST, <<"/api/internal/v1/workspaces">>).

%%%===================================================================
%%% Suite
%%%===================================================================

workspace_read_matrix_test_() ->
    {timeout, 900, {setup, fun setup/0, fun teardown/1, fun build_cases/1}}.

setup() ->
    %% T02（ENT48H-RUN1）：ibs_ 域用例需真签名 sys 腿——sso_support:setup_all
    %% 内含 http_support 基座 + ibs_ 系统/绑定/凭证种子（P10 同款）
    intbe02_sso_support:setup_all().

teardown(State) ->
    intbe02_http_support:teardown_all(State).

build_cases(State) ->
    ok = intbe02_http_support:cover(<<"INT-24">>, State),
    ok = intbe02_http_support:cover(<<"INT-25">>, State),
    [
        %% ---- INT-24 列表 ----
        {<<"INT-24-PARAM-001 valid defaults -> 200 limit=50 + page shape">>, fun() ->
            t24_valid(State)
        end},
        {<<"INT-24-PARAM-002 page_size 0 -> 400 invalid_request">>, fun() ->
            t24_ps_zero(State)
        end},
        {<<"INT-24-PARAM-003 page_size 101 -> 400 invalid_request">>, fun() ->
            t24_ps_over(State)
        end},
        {<<"INT-24-PARAM-004 page_size + limit together -> 400 (alias combo banned)">>, fun() ->
            t24_alias_combo(State)
        end},
        {<<"INT-24-PARAM-005 garbage cursor -> 400 invalid_request">>, fun() ->
            t24_bad_cursor(State)
        end},
        {<<"INT-24-PARAM-006 limit alone (deprecated alias) -> 200">>, fun() ->
            t24_limit_alias(State)
        end},
        {<<"INT-24-PARAM-007 ibs_ sys list -> 200 + status/is_default item keys">>, fun() ->
            t24_ibs_keys(State)
        end},

        %% ---- INT-25 详情 ----
        {<<"INT-25-PARAM-001 ws_a1 detail -> 200 five-key view">>, fun() ->
            t25_detail(State, ws_a1)
        end},
        {<<"INT-25-PARAM-002 ws_a2 detail -> 200 five-key view">>, fun() ->
            t25_detail(State, ws_a2)
        end},
        {<<"INT-25-PARAM-003 unknown workspace -> 404 resource_not_found">>, fun() ->
            t25_unknown(State)
        end},
        {<<"INT-25-PARAM-004 non-numeric workspace_id -> 400 invalid_request">>, fun() ->
            t25_non_numeric(State)
        end},
        {<<"INT-25-PARAM-005 foreign org workspace (ws_b1) -> boundary reject">>, fun() ->
            t25_foreign(State)
        end},
        {<<"INT-25-PARAM-006 ibs_ sys detail -> 200 + status/is_default keys">>, fun() ->
            t25_ibs_keys(State)
        end}
    ].

%%%===================================================================
%%% INT-24
%%%===================================================================

t24_valid(State) ->
    R = get_qs(State, <<"">>),
    ?assertEqual(200, maps:get(status, R), {case_id, <<"INT-24-PARAM-001">>, r, R}),
    Json = json(R),
    lists:foreach(
        fun(Key) -> ?assert(maps:is_key(Key, Json), {field_missing, Key}) end,
        [<<"items">>, <<"limit">>, <<"has_more">>, <<"next_cursor">>]
    ),
    ?assertEqual(50, maps:get(<<"limit">>, Json)),
    lists:foreach(
        fun(Item) ->
            lists:foreach(
                fun(Key) ->
                    ?assert(maps:is_key(Key, Item), {item_field_missing, Key})
                end,
                [
                    <<"workspace_id">>,
                    <<"name">>,
                    <<"owner_id">>,
                    <<"version">>,
                    <<"created_at">>
                ]
            )
        end,
        maps:get(<<"items">>, Json)
    ),
    %% 列表含 Org_A 夹具 ws_a1（org 边界内行集）
    Ws1 = intbe02_http_support:fixture(ws_a1, State),
    true =
        lists:any(
            fun(Item) -> maps:get(<<"workspace_id">>, Item) =:= Ws1 end,
            maps:get(<<"items">>, Json)
        ),
    ok.

t24_ps_zero(State) ->
    R = get_qs(State, <<"?page_size=0">>),
    ?assertEqual(400, maps:get(status, R), {case_id, <<"INT-24-PARAM-002">>, r, R}),
    ?assertEqual(<<"invalid_request">>, error_code(R)),
    ok.

t24_ps_over(State) ->
    R = get_qs(State, <<"?page_size=101">>),
    ?assertEqual(400, maps:get(status, R), {case_id, <<"INT-24-PARAM-003">>, r, R}),
    ?assertEqual(<<"invalid_request">>, error_code(R)),
    ok.

t24_alias_combo(State) ->
    %% page_size 与 limit 同传 → 400（不比较值；v1 别名禁组合）
    R = get_qs(State, <<"?page_size=10&limit=20">>),
    ?assertEqual(400, maps:get(status, R), {case_id, <<"INT-24-PARAM-004">>, r, R}),
    ?assertEqual(<<"invalid_request">>, error_code(R)),
    ok.

t24_bad_cursor(State) ->
    R = get_qs(State, <<"?cursor=garbage-cursor-not-signed">>),
    ?assertEqual(400, maps:get(status, R), {case_id, <<"INT-24-PARAM-005">>, r, R}),
    ?assertEqual(<<"invalid_request">>, error_code(R)),
    ok.

t24_limit_alias(State) ->
    %% limit 单传（v1 兼容别名）→ 200（信封键=limit 回显）
    R = get_qs(State, <<"?limit=1">>),
    ?assertEqual(200, maps:get(status, R), {case_id, <<"INT-24-PARAM-006">>, r, R}),
    Json = json(R),
    ?assertEqual(1, maps:get(<<"limit">>, Json)),
    ?assert(length(maps:get(<<"items">>, Json)) =< 1),
    ok.

t24_ibs_keys(State) ->
    %% T02（ENT48H-RUN1）：ibs_ 真签名（sys 腿 + x-imboy-organization 外部
    %% org id → SD-01 绑定解析）域门放行 → 200；item 纯追加 status/is_default
    %% 键存在断言（is_key 型，既有键断言不动）
    R = intbe02_sso_support:sys_http(State, <<"GET">>, ?PATH_LIST, <<>>, #{}),
    ?assertEqual(200, maps:get(status, R), {case_id, <<"INT-24-PARAM-007">>, r, R}),
    Json = json(R),
    ?assertEqual(50, maps:get(<<"limit">>, Json)),
    Items = maps:get(<<"items">>, Json),
    ?assert(Items =/= [], {case_id, <<"INT-24-PARAM-007">>, empty_items}),
    lists:foreach(
        fun(Item) ->
            lists:foreach(
                fun(Key) ->
                    ?assert(maps:is_key(Key, Item), {item_field_missing, Key})
                end,
                [
                    <<"workspace_id">>,
                    <<"name">>,
                    <<"owner_id">>,
                    <<"version">>,
                    <<"created_at">>,
                    <<"status">>,
                    <<"is_default">>
                ]
            )
        end,
        Items
    ),
    ok.

%%%===================================================================
%%% INT-25
%%%===================================================================

t25_detail(State, WsKey) ->
    Ws = intbe02_http_support:fixture(WsKey, State),
    R = get_detail(State, Ws),
    ?assertEqual(
        200,
        maps:get(status, R),
        {case_id, <<"INT-25-PARAM-001">>, ws, WsKey, r, R}
    ),
    Json = json(R),
    lists:foreach(
        fun(Key) -> ?assert(maps:is_key(Key, Json), {field_missing, Key}) end,
        [<<"workspace_id">>, <<"name">>, <<"owner_id">>, <<"version">>, <<"created_at">>]
    ),
    ?assertEqual(Ws, maps:get(<<"workspace_id">>, Json)),
    ok.

t25_unknown(State) ->
    R = get_detail(State, 995300999),
    ?assertEqual(404, maps:get(status, R), {case_id, <<"INT-25-PARAM-003">>, r, R}),
    ?assertEqual(<<"resource_not_found">>, error_code(R)),
    ok.

t25_non_numeric(State) ->
    Headers = intbe02_http_support:auth(maps:get(cred_a, State)),
    R =
        intbe02_http_support:http(
            maps:get(port, State),
            <<"GET">>,
            <<?PATH_LIST/binary, "/abc">>,
            #{},
            Headers
        ),
    ?assertEqual(400, maps:get(status, R), {case_id, <<"INT-25-PARAM-004">>, r, R}),
    ?assertEqual(<<"invalid_request">>, error_code(R)),
    ok.

t25_foreign(State) ->
    %% 真值（r1 HTTP 实证+代码链钉死）：locate SQL
    %% `WHERE id=$1 AND organization_id=$2 AND status='active'`（deny
    %% precedence）→ ws_b1（Org_B）在 Org_A 内查无 → 404 no-oracle，
    %% 到不了 workspace 边界层（403 分支对本 op 不可达）
    WsB = intbe02_http_support:fixture(ws_b1, State),
    R = get_detail(State, WsB),
    ?assertEqual(404, maps:get(status, R), {case_id, <<"INT-25-PARAM-005">>, r, R}),
    ?assertEqual(<<"resource_not_found">>, error_code(R)),
    ok.

t25_ibs_keys(State) ->
    %% T02（ENT48H-RUN1）：ibs_ 真签名详情 → 200；纯追加 status/is_default
    %% 键存在断言（既有键断言不动，向后兼容）
    WsA = intbe02_http_support:fixture(ws_a1, State),
    Path = <<?PATH_LIST/binary, "/", (integer_to_binary(WsA))/binary>>,
    R = intbe02_sso_support:sys_http(State, <<"GET">>, Path, <<>>, #{}),
    ?assertEqual(200, maps:get(status, R), {case_id, <<"INT-25-PARAM-006">>, r, R}),
    Json = json(R),
    lists:foreach(
        fun(Key) -> ?assert(maps:is_key(Key, Json), {field_missing, Key}) end,
        [
            <<"workspace_id">>,
            <<"name">>,
            <<"owner_id">>,
            <<"version">>,
            <<"created_at">>,
            <<"status">>,
            <<"is_default">>
        ]
    ),
    ?assertEqual(WsA, maps:get(<<"workspace_id">>, Json)),
    ok.

%%%===================================================================
%%% Helpers
%%%===================================================================

get_qs(State, Qs) ->
    Headers = intbe02_http_support:auth(maps:get(cred_a, State)),
    intbe02_http_support:http(
        maps:get(port, State), <<"GET">>, <<?PATH_LIST/binary, Qs/binary>>, #{}, Headers
    ).

get_detail(State, WsId) ->
    Headers = intbe02_http_support:auth(maps:get(cred_a, State)),
    WsBin = integer_to_binary(WsId),
    intbe02_http_support:http(
        maps:get(port, State),
        <<"GET">>,
        <<?PATH_LIST/binary, "/", WsBin/binary>>,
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
