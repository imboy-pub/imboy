%%% @doc INT-03 POST /api/internal/v1/identity-mappings/resolve 参数级真实
%%% HTTP 集成测试（A1-d 缺口 #7：INT-03 HTTP 参数负例 0）。
%%%
%%% 断言基准 = handler/logic 实际行为（enterprise_identity_handler:resolve/3
%%% + enterprise_identity_logic:resolve_mappings_tx/validate_resolve_batch）：
%%%  * external_user_ids 非 list → 400 invalid_request（external_ids_not_list）；
%%%  * 空数组 → 400（empty_external_ids）；>100 → 400（batch_too_large）；
%%%  * 元素非 binary/超 256B → 400（validate_each_external）；
%%%  * 未映射 id 静默缺席（resolve 只回命中对，200）——read-only 无 DUPLICATE
%%%    场景（NOT_APPLICABLE：无副作用可重复）。
%%%
%%% 载体：intbe02_sso_support（R07 腿迁移：sso 系统腿；sso 种子 EXT_H1↔PRIN_A）。
%%% 执行：`IMBOYENV=test INTBE02_INTTEST_PG_USER=.. INTBE02_INTTEST_PG_PASSWORD=..
%%% make eunit t=enterprise_identity_resolve_param_http_tests`。
-module(enterprise_identity_resolve_param_http_tests).

-include_lib("eunit/include/eunit.hrl").

-define(PATH, <<"/api/internal/v1/identity-mappings/resolve">>).

%%%===================================================================
%%% Suite
%%%===================================================================

resolve_param_matrix_test_() ->
    {timeout, 900, {setup, fun setup/0, fun teardown/1, fun build_cases/1}}.

setup() ->
    %% R07 腿迁移（IMBOY_Internal_API_ROOT）：App 凭证腿已删 → sso 系统腿
    intbe02_sso_support:setup_all().

teardown(State) ->
    intbe02_http_support:teardown_all(State).

build_cases(State) ->
    [
        {<<"INT-03-PARAM-001 missing external_user_ids -> 400 invalid_request">>, fun() ->
            t_missing(State)
        end},
        {<<"INT-03-PARAM-002 external_user_ids non-list (binary) -> 400">>, fun() ->
            t_wrong_type(State)
        end},
        {<<"INT-03-PARAM-003 empty array -> 400 (empty_external_ids)"/utf8>>, fun() ->
            t_empty(State)
        end},
        {<<"INT-03-PARAM-004 batch of 101 (ABOVE_MAX) -> 400 (batch_too_large)"/utf8>>, fun() ->
            t_too_large(State)
        end},
        {<<"INT-03-PARAM-005 element non-binary (integer) -> 400">>, fun() ->
            t_bad_element_type(State)
        end},
        {<<"INT-03-PARAM-006 element >256B -> 400">>, fun() -> t_element_too_long(State) end},
        {<<"INT-03-PARAM-007 valid batch: known id resolved, unknown id silently absent"/utf8>>,
            fun() -> t_valid_partial(State) end}
    ].

%%%===================================================================
%%% Cases
%%%===================================================================

t_missing(State) ->
    R = post(State, #{}, <<"intapi-t03-k1">>),
    ?assertEqual(400, maps:get(status, R), {case_id, <<"INT-03-PARAM-001">>, r, R}),
    ?assertEqual(<<"invalid_request">>, error_code(R)),
    ok.

t_wrong_type(State) ->
    R = post(State, #{<<"external_user_ids">> => <<"not-a-list">>}, <<"intapi-t03-k2">>),
    ?assertEqual(400, maps:get(status, R), {case_id, <<"INT-03-PARAM-002">>, r, R}),
    ?assertEqual(<<"invalid_request">>, error_code(R)),
    ok.

t_empty(State) ->
    R = post(State, #{<<"external_user_ids">> => []}, <<"intapi-t03-k3">>),
    ?assertEqual(400, maps:get(status, R), {case_id, <<"INT-03-PARAM-003">>, r, R}),
    ?assertEqual(<<"invalid_request">>, error_code(R)),
    ok.

t_too_large(State) ->
    Ids = [<<"id-", (integer_to_binary(N))/binary>> || N <- lists:seq(1, 101)],
    R = post(State, #{<<"external_user_ids">> => Ids}, <<"intapi-t03-k4">>),
    ?assertEqual(400, maps:get(status, R), {case_id, <<"INT-03-PARAM-004">>, r, R}),
    ?assertEqual(<<"invalid_request">>, error_code(R)),
    ok.

t_bad_element_type(State) ->
    R = post(State, #{<<"external_user_ids">> => [123]}, <<"intapi-t03-k5">>),
    ?assertEqual(400, maps:get(status, R), {case_id, <<"INT-03-PARAM-005">>, r, R}),
    ?assertEqual(<<"invalid_request">>, error_code(R)),
    ok.

t_element_too_long(State) ->
    R = post(
        State,
        #{<<"external_user_ids">> => [binary:copy(<<"x">>, 257)]},
        <<"intapi-t03-k6">>
    ),
    ?assertEqual(400, maps:get(status, R), {case_id, <<"INT-03-PARAM-006">>, r, R}),
    ?assertEqual(<<"invalid_request">>, error_code(R)),
    ok.

t_valid_partial(State) ->
    Known = intbe02_http_support:fixture(ext_h1, State),
    R = post(
        State,
        #{<<"external_user_ids">> => [Known, <<"definitely-unmapped-id">>]},
        <<"intapi-t03-k7">>
    ),
    Status = maps:get(status, R),
    case Status of
        200 -> ok;
        Other -> io:format(user, "~nT03DBG status=~p body=~p~n", [Other, maps:get(body, R)])
    end,
    ?assertEqual(200, Status, {case_id, <<"INT-03-PARAM-007">>, r, R}),
    Json = jsone:decode(maps:get(body, R)),
    Mappings = maps:get(<<"mappings">>, Json),
    %% 命中对含 ext_h1；未映射 id 静默缺席（只回命中）
    Pairs = [
        {maps:get(<<"external_user_id">>, M), maps:get(<<"user_id">>, M)}
     || M <- Mappings
    ],
    %% R07：sso 种子 ext_h1→PRIN_A（App 时代 ext_h1↔H_A1 映射已不可见）
    ?assert(
        lists:member({Known, intbe02_http_support:fixture(prin_a, State)}, Pairs),
        {known_pair_missing, Pairs}
    ),
    false = lists:keymember(<<"definitely-unmapped-id">>, 1, Pairs),
    ok.

%%%===================================================================
%%% Helpers
%%%===================================================================

post(State, Body, IdemKey) ->
    Port = maps:get(port, State),
    Headers = maps:merge(
        intbe02_sso_support:sys_headers(State), intbe02_http_support:idem(IdemKey)
    ),
    intbe02_http_support:http(Port, <<"POST">>, ?PATH, Body, Headers).

error_code(R) ->
    Error = maps:get(<<"error">>, jsone:decode(maps:get(body, R))),
    maps:get(<<"code">>, Error).
