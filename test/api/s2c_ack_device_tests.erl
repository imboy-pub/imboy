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

s2c_ack_storage_failure_retries_only_the_bound_device_test() ->
    pure_mock_fixture:run(fun() ->
        pure_mock_fixture:with_mocks(
            [
                {elib_param, [{post, 1, fun(Body) -> Body end}]},
                {messaging_logic, [
                    {offline_ack, 4, fun(17, <<"s2c">>, [<<"msg">>], <<"phone">>) ->
                        {error, <<"ack_persistence_failed">>}
                    end}
                ]},
                {imboy_syn, [
                    {list_by_uid, 1, fun(17) ->
                        [
                            {self(), {<<"android">>, <<"phone">>}},
                            {self(), {<<"android">>, <<"tablet">>}}
                        ]
                    end}
                ]},
                {elib_response, [
                    {error_with_status, 4, fun(_, Status, _, Code) -> {Status, Code} end}
                ]}
            ],
            fun() ->
                State = #{current_uid => 17, current_did => <<"phone">>},
                Body = #{<<"type">> => <<"S2C">>, <<"msg_ids">> => [<<"msg">>]},
                ?assertEqual({503, 503}, msg_handler:offline_ack(Body, State)),
                receive
                    {schedule_offline_pull_retry, 17, <<"phone">>} -> ok
                after 1000 -> error(missing_retry)
                end,
                receive
                    {schedule_offline_pull_retry, 17, <<"tablet">>} -> error(wrong_device)
                after 0 -> ok
                end
            end
        )
    end).

wal_delete_ack_uses_bound_http_and_websocket_device_test() ->
    assert_wal_ack_uses_bound_device(<<"s2cdel:">>).

wal_notice_ack_uses_bound_http_and_websocket_device_test() ->
    assert_wal_ack_uses_bound_device(<<"s2cnotice:">>).

assert_wal_ack_uses_bound_device(Prefix) ->
    pure_mock_fixture:run(fun() ->
        Id = <<Prefix/binary, (binary:copy(<<"A">>, 64))/binary>>,
        Auth = #{current_uid => 17, auth_did => <<"phone">>, journal_session_lease => fixture},
        State = Auth#{
            current_did => <<"phone">>,
            journal_http_auth => Auth,
            did => <<"phone">>,
            journal_restricted => true,
            protocol => json
        },
        Body = #{<<"type">> => <<"S2C">>, <<"msg_ids">> => [Id, Id]},
        pure_mock_fixture:with_mocks(
            [
                {elib_param, [{post, 1, fun(Req) -> Req end}]},
                {elib_response, [{success, 2, fun(_, Payload) -> {accepted, Payload} end}]},
                {msg_journal_ws_session, [
                    {proof, 1, fun(#{auth_did := <<"phone">>}) ->
                        {ok, #{actor => 17, device => <<"phone">>}}
                    end}
                ]},
                {imboy_journal, [
                    {append_s2c_device_ack, 3, fun(AckId, Proof, Timeout) ->
                        ?assertEqual(Id, AckId),
                        ?assertMatch(#{actor := 17, device := <<"phone">>}, Proof),
                        ?assert(Timeout > 0),
                        {ok, {ok, duplicate, <<"ack">>, <<"s2cack:0">>, 1}, leader}
                    end}
                ]},
                {websocket_logic, [{cancel_timer, 3, fun(17, <<"phone">>, _) -> ok end}]}
            ],
            fun() ->
                ?assertMatch(
                    {accepted, #{<<"processed_count">> := 1, <<"msg_ids_count">> := 2}},
                    msg_handler:offline_ack(Body, State)
                ),
                Wire = <<"CLIENT_ACK,S2C,", Id/binary, ",phone">>,
                {reply, {text, Encoded}, _, hibernate} =
                    websocket_handler:websocket_handle({text, Wire}, State),
                ?assertMatch(
                    #{<<"type">> := <<"CLIENT_ACK_CONFIRM">>, <<"id">> := Id},
                    jsone:decode(Encoded, [{object_format, map}])
                ),
                ?assertEqual(2, meck:num_calls(imboy_journal, append_s2c_device_ack, 3))
            end
        )
    end).

wal_delete_ack_unavailable_never_falls_back_to_pg_test() ->
    pure_mock_fixture:run(fun() ->
        Id = <<"s2cdel:", (binary:copy(<<"B">>, 64))/binary>>,
        Auth = #{current_uid => 17, auth_did => <<"phone">>, journal_session_lease => fixture},
        State = Auth#{
            current_did => <<"phone">>,
            journal_http_auth => Auth,
            did => <<"phone">>,
            journal_restricted => true,
            protocol => json
        },
        Body = #{<<"type">> => <<"S2C">>, <<"msg_ids">> => [Id, <<"older-pg-notice">>]},
        pure_mock_fixture:with_mocks(
            [
                {elib_param, [{post, 1, fun(Req) -> Req end}]},
                {elib_response, [{error_with_status, 4, fun(_, Status, _, _) -> Status end}]},
                {imboy_syn, [{list_by_uid, 1, fun(17) -> [] end}]},
                {msg_journal_ws_session, [
                    {proof, 1, fun(_) ->
                        {ok, #{actor => 17, device => <<"phone">>}}
                    end}
                ]},
                {imboy_journal, [
                    {append_s2c_device_ack, 3, fun(_, _, _) -> {error, unavailable} end}
                ]},
                {messaging_logic, [
                    {offline_ack, 4, fun(_, _, _, _) ->
                        error(unexpected_pg_fallback)
                    end}
                ]}
            ],
            fun() ->
                ?assertEqual(503, msg_handler:offline_ack(Body, State)),
                Wire = <<"CLIENT_ACK,S2C,", Id/binary, ",phone">>,
                {reply, {text, Encoded}, _, hibernate} =
                    websocket_handler:websocket_handle({text, Wire}, State),
                ?assertMatch(
                    #{<<"type">> := <<"service_unavailable">>, <<"id">> := Id},
                    jsone:decode(Encoded, [{object_format, map}])
                ),
                ?assertEqual(0, meck:num_calls(messaging_logic, offline_ack, 4))
            end
        )
    end).
