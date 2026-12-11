-module(s2c_ack_device_tests).
-include_lib("eunit/include/eunit.hrl").

%% Keep the actual REST handler in the test. Only the request/response adapters
%% and durable ACK operation are replaced, so its device selection is observable.
native_ack_uses_authenticated_device_test() ->
    Modules = [auth_ds, elib_param, elib_response, messaging_logic],
    lists:foreach(fun(M) -> meck:new(M, [non_strict, no_link]) end, Modules),
    try
        meck:expect(auth_ds, current_uid, fun(#{current_uid := Uid}) -> Uid end),
        meck:expect(elib_param, post, fun(Body) -> Body end),
        meck:expect(elib_response, success, fun(_, Payload) -> {accepted, Payload} end),
        meck:expect(elib_response, error_with_status, fun(_, Status, _, _) -> {error, Status} end),
        meck:expect(messaging_logic, offline_ack, fun(17, <<"s2c">>, [<<"msg">>], D) -> {ok, D} end),
        Body = #{<<"type">> => <<"S2C">>, <<"msg_ids">> => [<<"msg">>]},
        State = #{current_uid => 17, current_did => <<"phone">>},
        ?assertEqual({accepted, <<"phone">>}, msg_handler:offline_ack(Body, State)),
        ?assertEqual(
            {accepted, <<"phone">>}, msg_handler:offline_ack(Body#{<<"did">> => <<"phone">>}, State)
        ),
        lists:foreach(
            fun(D) ->
                ?assertEqual({error, 400}, msg_handler:offline_ack(Body#{<<"did">> => D}, State))
            end,
            [<<"tablet">>, <<>>, null, 17]
        ),
        ?assertEqual({error, 400}, msg_handler:offline_ack(Body, maps:remove(current_did, State))),
        ?assertEqual(2, meck:num_calls(messaging_logic, offline_ack, 4))
    after
        lists:foreach(fun meck:unload/1, Modules)
    end.

native_pull_rejects_another_device_before_read_test() ->
    Modules = [cowboy_req, elib_param, msg_offline_cursor, elib_response, messaging_logic],
    lists:foreach(fun(M) -> meck:new(M, [non_strict, no_link]) end, Modules),
    try
        meck:expect(cowboy_req, parse_qs, fun(R) -> maps:get(qs, R, [{<<"did">>, <<"tablet">>}]) end),
        meck:expect(elib_param, int, fun(_, _, Default) -> {ok, Default} end),
        meck:expect(msg_offline_cursor, decode, fun(_) -> {ok, undefined} end),
        meck:expect(messaging_logic, offline, fun(_, _, _, _, _, D, _) -> D end),
        meck:expect(elib_response, success, fun(_, D) -> {read, D} end),
        meck:expect(elib_response, error_with_status, fun(_, Status, _, _) -> {error, Status} end),
        State = #{current_uid => 17, current_did => <<"phone">>},
        ?assertEqual({error, 400}, msg_handler:offline(#{}, State)),
        ?assertEqual({error, 400}, msg_handler:offline(#{}, maps:remove(current_did, State))),
        ?assertEqual(0, meck:num_calls(messaging_logic, offline, 7)),
        ?assertEqual({read, <<"phone">>}, msg_handler:offline(#{qs => []}, State)),
        ?assertEqual(
            {read, <<>>}, msg_handler:offline(#{qs => []}, maps:remove(current_did, State))
        )
    after
        lists:foreach(fun meck:unload/1, Modules)
    end.
