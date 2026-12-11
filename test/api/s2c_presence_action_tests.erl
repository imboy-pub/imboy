-module(s2c_presence_action_tests).
-include_lib("eunit/include/eunit.hrl").

presence_uses_only_documented_actions_test() ->
    Modules = [auth_ds, elib_param, user_logic, user_server, elib_response],
    lists:foreach(fun(M) -> meck:new(M, [non_strict, no_link]) end, Modules),
    try
        meck:expect(auth_ds, current_uid, fun(_) -> 42 end),
        meck:expect(elib_param, post, fun(B) -> B end),
        meck:expect(user_logic, change_chat_state, fun(_, _) -> ok end),
        meck:expect(user_server, cast_notice_friend, fun(_, _) -> ok end),
        meck:expect(elib_response, success, fun(_, _, _) -> accepted end),
        meck:expect(elib_response, error_with_status, fun(_, S, _, _) -> {error, S} end),
        lists:foreach(
            fun(Value) ->
                ?assertEqual(
                    {error, 400},
                    user_handler:handle_action(
                        change_state, #{<<"state">> => Value}, #{}
                    )
                )
            end,
            [<<"unregistered_presence">>, <<>>, null]
        ),
        ?assertEqual(0, meck:num_calls(user_server, cast_notice_friend, 2)),
        ?assertEqual(0, meck:num_calls(user_logic, change_chat_state, 2)),
        lists:foreach(
            fun(Value) ->
                ?assertEqual(
                    accepted, user_handler:handle_action(change_state, #{<<"state">> => Value}, #{})
                ),
                ?assertEqual(1, meck:num_calls(user_server, cast_notice_friend, [42, Value]))
            end,
            [<<"online">>, <<"hide">>, <<"busy">>, <<"away">>]
        )
    after
        lists:foreach(fun meck:unload/1, Modules)
    end.
