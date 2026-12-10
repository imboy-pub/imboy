-module(client_ack_persistence_tests).
-include_lib("eunit/include/eunit.hrl").
-include("eunit_setup.hrl").

storage_failure_preserves_retry_and_correlated_error_test_() ->
    [
        ws_case(Mode, Result)
     || Mode <- [text, v2, protobuf],
        Result <- [{error, <<"ack_persistence_failed">>}, raised]
    ].

ws_case(Mode, Result) ->
    ?WITH_MECKS(
        [
            {auth_ds, [{current_uid, 1, fun(_) -> 123 end}]},
            {elib_log, [
                {internal_log, 4, fun(_, _, _, _) -> ok end},
                {internal_log, 5, fun(_, _, _, _, _) -> ok end}
            ]},
            {websocket_logic, [{cancel_timer, 3, fun(_, _, _) -> error(cancelled_on_failure) end}]},
            {msg_c2c_logic, [
                {c2c_client_ack, 3, fun(_, _, _) ->
                    case Result of
                        raised -> error(storage_unavailable);
                        _ -> Result
                    end
                end}
            ]}
        ],
        fun() ->
            State0 = #{did => <<"did">>, current_uid => 123},
            State =
                case Mode of
                    text -> State0;
                    v2 -> State0#{framing => v2, protocol => protobuf};
                    protobuf -> State0#{protocol => protobuf}
                end,
            {reply, {_Kind, Bin}, _, hibernate} = websocket_handler:websocket_handle(
                input(Mode), State
            ),
            Json =
                case Mode of
                    v2 ->
                        {ok, Frame} = imboy_codec:unwrap_v2_frame(Bin),
                        imboy_frame:payload(Frame);
                    _ ->
                        Bin
                end,
            Msg = jsone:decode(Json),
            ?assertEqual(<<"CLIENT_ACK_ERROR">>, maps:get(<<"type">>, Msg)),
            ?assertEqual(<<"mid">>, maps:get(<<"id">>, Msg)),
            ?assertEqual(<<"mid">>, maps:get(<<"in_reply_to">>, Msg)),
            ?assertEqual(<<"ack_persistence_failed">>, maps:get(<<"reason">>, Msg)),
            ?assertEqual(
                1,
                meck:num_calls(msg_c2c_logic, c2c_client_ack, [<<"mid">>, 123, <<"did">>])
            ),
            ?assertEqual(0, meck:num_calls(websocket_logic, cancel_timer, 3))
        end
    ).

journal_ack_binds_wire_delivery_to_device_test_() ->
    [
        journal_ws_case(Mode, Outcome)
     || Mode <- [text, v2, protobuf], Outcome <- [committed, ambiguous, transient]
    ].

journal_ws_case(Mode, Outcome) ->
    Proof = #{actor => 123, device => <<"did">>},
    journal_ack_case(
        [
            {auth_ds, [{current_uid, 1, fun(_) -> 123 end}]},
            {elib_log, [
                {internal_log, 4, fun(_, _, _, _) -> ok end},
                {internal_log, 5, fun(_, _, _, _, _) -> ok end}
            ]},
            {msg_journal_ws_session, [
                {proof, 1, fun(#{current_uid := 123, auth_did := <<"did">>}) -> {ok, Proof} end}
            ]},
            {imboy_journal, [
                {append_c2c_message_ack, 3, fun(<<"mid">>, P, Timeout) when
                    P =:= Proof, Timeout > 0
                ->
                    case Outcome of
                        committed ->
                            {ok, {ok, committed, <<"receipt">>, <<"c2cack:1">>, 1}, leader};
                        ambiguous ->
                            {ok, {error, ambiguous_c2c_ack_target}, leader};
                        transient ->
                            {timeout, leader}
                    end
                end}
            ]},
            {msg_c2c_logic, [{c2c_client_ack, 3, fun(_, _, _) -> error(unexpected_pg_ack) end}]},
            {websocket_logic, [{cancel_timer, 3, fun(_, _, _) -> ok end}]}
        ],
        fun() ->
            State0 = #{
                did => <<"did">>,
                auth_did => <<"did">>,
                current_uid => 123,
                journal_session_lease => lease,
                journal_restricted => true
            },
            State =
                case Mode of
                    text -> State0#{protocol => json};
                    v2 -> State0#{framing => v2, protocol => protobuf};
                    protobuf -> maps:remove(journal_restricted, State0#{protocol => protobuf})
                end,
            {reply, {_Kind, Bin}, _, hibernate} = websocket_handler:websocket_handle(
                input(Mode), State
            ),
            Json =
                case Mode of
                    v2 ->
                        {ok, Frame} = imboy_codec:unwrap_v2_frame(Bin),
                        imboy_frame:payload(Frame);
                    _ ->
                        Bin
                end,
            Expected =
                case Outcome of
                    committed -> <<"CLIENT_ACK_CONFIRM">>;
                    ambiguous -> <<"CLIENT_ACK_ERROR">>;
                    transient -> <<"service_unavailable">>
                end,
            ?assertMatch(#{<<"type">> := Expected, <<"id">> := <<"mid">>}, jsone:decode(Json)),
            ?assertEqual(0, meck:num_calls(msg_c2c_logic, c2c_client_ack, 3)),
            ?assertEqual(1, meck:num_calls(imboy_journal, append_c2c_message_ack, 3)),
            ExpectedCancels =
                case Outcome of
                    committed -> 1;
                    _ -> 0
                end,
            ?assertEqual(ExpectedCancels, meck:num_calls(websocket_logic, cancel_timer, 3))
        end
    ).

journal_http_ack_bound_batch_test_() ->
    Auth = #{current_uid => 123, auth_did => <<"did">>, journal_session_lease => lease},
    journal_ack_case(
        [
            {auth_ds, [{current_uid, 1, fun(_) -> 123 end}]},
            {elib_param, [{post, 1, fun(Req) -> maps:get(body, Req) end}]},
            {elib_response, [
                {success, 2, fun(Req, Data) -> Req#{payload => Data} end},
                {error_with_status, 4, fun(Req, Status, _, _) -> Req#{status => Status} end}
            ]},
            {cowboy_req, [{reply, 2, fun(Status, Req) -> Req#{status => Status} end}]},
            {msg_journal_ws_session, [{proof, 1, fun(A) when A =:= Auth -> {ok, proof} end}]},
            {imboy_journal, [
                {append_c2c_message_ack, 3, fun
                    (<<"mid">>, proof, _) ->
                        {ok, {ok, duplicate, <<"receipt">>, <<"c2cack:1">>, 1}, leader};
                    (<<"ambiguous">>, proof, _) ->
                        {ok, {error, ambiguous_c2c_ack_target}, leader}
                end}
            ]},
            {messaging_logic, [{offline_ack, 4, fun(_, _, _, _) -> error(unexpected_pg_ack) end}]}
        ],
        fun() ->
            State = #{current_uid => 123, current_did => <<"did">>, journal_http_auth => Auth},
            Body = #{
                <<"type">> => <<"c2c">>,
                <<"did">> => <<"did">>,
                <<"msg_ids">> => [<<"mid">>, <<"mid">>]
            },
            ?assertMatch(
                #{payload := #{<<"processed_count">> := 1, <<"msg_ids_count">> := 2}},
                msg_handler:offline_ack(#{body => Body}, State)
            ),
            ?assertMatch(
                #{status := 400},
                msg_handler:offline_ack(#{body => Body#{<<"did">> := <<"other">>}}, State)
            ),
            ?assertMatch(
                #{status := 503},
                msg_handler:offline_ack(#{body => Body#{<<"msg_ids">> := [<<"ambiguous">>]}}, State)
            ),
            ?assertEqual(0, meck:num_calls(messaging_logic, offline_ack, 4)),
            ?assertEqual(2, meck:num_calls(imboy_journal, append_c2c_message_ack, 3))
        end
    ).

journal_ack_case(Mocks, Test) ->
    ?_test(pure_mock_fixture:run(fun() -> pure_mock_fixture:with_mocks(Mocks, Test) end)).

input(text) ->
    {text, <<"CLIENT_ACK,C2C,mid,did">>};
input(v2) ->
    {binary, imboy_codec:wrap_v2_frame(16#22, 0, <<"CLIENT_ACK,C2C,mid,did">>)};
input(protobuf) ->
    Payload = imboy_pb:encode_msg(
        #{
            msg_direction => 'C2C',
            msg_id => <<"mid">>,
            did => <<"did">>
        },
        'PayloadClientAck'
    ),
    %% CLIENT_ACK names the envelope direction; PayloadClientAck is not a ContentType.
    Frame = imboy_codec:encode(protobuf, #{
        <<"id">> => <<"mid">>,
        <<"type">> => <<"CLIENT_ACK">>,
        <<"payload">> => Payload
    }),
    ?assert(byte_size(Frame) > 0),
    {binary, Frame}.

logic_failure_has_no_success_metric_test_() ->
    [
        logic_case(Type, Fun)
     || {Type, Fun} <-
            [{<<"c2c">>, ack_c2c_msg}, {<<"s2c">>, ack_s2c_msg}]
    ].

logic_case(Type, Fun) ->
    ?WITH_MECKS(
        [
            {msg_operation_ds, [
                {Fun, 3, fun(_, _, _) -> {error, <<"ack_persistence_failed">>} end}
            ]},
            {elib_metric, [{increment, 1, fun(_) -> error(success_metric_on_failure) end}]}
        ],
        fun() ->
            ?assertEqual(
                {error, <<"ack_persistence_failed">>},
                msg_ack_logic:client_ack(Type, <<"mid">>, 123, <<"did">>)
            ),
            ?assertEqual(0, meck:num_calls(elib_metric, increment, 1))
        end
    ).

offline_failure_is_not_reported_as_processed_test_() ->
    [
        offline_case(Type, Fun)
     || {Type, Fun} <-
            [{<<"c2c">>, ack_c2c_batch}, {<<"s2c">>, ack_s2c_batch}]
    ].

offline_case(Type, Fun) ->
    ?WITH_MECK(
        msg_operation_ds,
        [{Fun, 3, fun(_, _, _) -> {error, <<"ack_persistence_failed">>} end}],
        fun() ->
            ?assertEqual(
                {error, <<"ack_persistence_failed">>},
                messaging_logic:offline_ack(123, Type, [<<"mid">>], <<"did">>)
            )
        end
    ).
