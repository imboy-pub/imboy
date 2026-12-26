-module(user_denylist_handler_tests).
-include_lib("eunit/include/eunit.hrl").
-include("eunit_setup.hrl").

%% Run the unchanged unit body in an isolated peer; the parent app is untouched.
-define(LOCAL_MOCKS(Configs, Test),
    {timeout, 45, fun() ->
        pure_mock_fixture:run(fun() -> pure_mock_fixture:with_mocks(Configs, Test) end)
    end}
).
-define(LOCAL_MOCK(Module, Expectations, Test),
    ?LOCAL_MOCKS([{Module, Expectations}], Test)
).

mock_request() ->
    #{method => <<"POST">>, path => <<"/api/v1/user/denylist">>}.

init_false_action_passthrough_test_() ->
    ?TEST_SIMPLE(fun() ->
        Req = mock_request(),
        {ok, RespReq, State} = user_denylist_handler:init(Req, #{
            action => false, current_uid => 12345
        }),
        ?assertEqual(Req, RespReq),
        ?assertEqual(#{current_uid => 12345}, State)
    end).

init_add_success_test_() ->
    ?LOCAL_MOCKS(
        [
            {elib_param, [
                {'post', 1, fun(_Req) ->
                    #{<<"denied_user_id">> => <<"67890">>}
                end}
            ]},
            {user_denylist_logic, [
                {'add', 2, fun(12345, 67890) ->
                    {ok, <<"2026-03-16T00:00:00Z">>}
                end}
            ]},
            {elib_response, [
                {'success', 2, fun(Req, Payload) ->
                    Req#{response_status => 200, payload => Payload}
                end}
            ]}
        ],
        fun() ->
            Req = mock_request(),
            {ok, RespReq, _State} = user_denylist_handler:init(Req, #{
                action => add, current_uid => 12345
            }),
            Payload = maps:get(payload, RespReq),
            ?assertEqual(200, maps:get(response_status, RespReq)),
            ?assertEqual(12345, maps:get(<<"user_id">>, Payload)),
            ?assertEqual(67890, maps:get(<<"denied_user_id">>, Payload))
        end
    ).

init_remove_success_test_() ->
    ?LOCAL_MOCKS(
        [
            {elib_param, [
                {'post', 1, fun(_Req) ->
                    #{<<"denied_user_id">> => <<"67890">>}
                end}
            ]},
            {user_denylist_logic, [
                {'remove', 2, fun(12345, 67890) ->
                    ok
                end}
            ]},
            {elib_response, [
                {'success', 1, fun(Req) ->
                    Req#{response_status => 200}
                end}
            ]}
        ],
        fun() ->
            Req = mock_request(),
            {ok, RespReq, _State} = user_denylist_handler:init(Req, #{
                action => remove, current_uid => 12345
            }),
            ?assertEqual(200, maps:get(response_status, RespReq))
        end
    ).

init_page_success_test_() ->
    ?LOCAL_MOCKS(
        [
            {elib_param, [
                {'page', 1, fun(_Req) ->
                    {1, 20}
                end}
            ]},
            {user_denylist_logic, [
                {'page', 3, fun(12345, 1, 20) ->
                    #{total => 1, page => 1, size => 20, list => [#{<<"denied_user_id">> => 67890}]}
                end}
            ]},
            {elib_response, [
                {'success', 2, fun(Req, Payload) ->
                    Req#{response_status => 200, payload => Payload}
                end}
            ]}
        ],
        fun() ->
            Req = mock_request(),
            {ok, RespReq, _State} = user_denylist_handler:init(Req, #{
                action => page, current_uid => 12345
            }),
            Payload = maps:get(payload, RespReq),
            ?assertEqual(200, maps:get(response_status, RespReq)),
            ?assertEqual(1, maps:get(total, Payload))
        end
    ).
