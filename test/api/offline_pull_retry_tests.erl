-module(offline_pull_retry_tests).
-include_lib("eunit/include/eunit.hrl").

storage_failure_nudges_only_authenticated_device_test_() ->
    [
        fun() -> check_http_schedule(QueryDid, Expected) end
     || {QueryDid, Expected} <- [{<<"device-a">>, true}, {<<"other">>, false}, {<<>>, false}]
    ].

check_http_schedule(QueryDid, Expected) ->
    pure_mock_fixture:run(fun() ->
        pure_mock_fixture:with_mocks(
            [
                {messaging_logic, [
                    {offline, 7, fun(_, _, _, _, _, _, _) ->
                        error({offline_read_failed, c2c_query})
                    end}
                ]},
                {imboy_syn, [
                    {list_by_uid, 1, fun(71002) ->
                        [{self(), {<<"android">>, <<"device-a">>}}]
                    end}
                ]}
            ],
            fun() ->
                Req = #{
                    pid => self(),
                    streamid => 1,
                    method => <<"GET">>,
                    qs => <<"did=", QueryDid/binary>>,
                    headers => #{}
                },
                _ = msg_handler:offline(Req, #{current_uid => 71002, current_did => <<"device-a">>}),
                receive
                    {{_, 1}, {response, 503, _, _}} -> ok
                after 1000 -> error(missing_retryable_response)
                end,
                Notified =
                    receive
                        {schedule_offline_pull_retry, 71002, <<"device-a">>} -> true
                    after 0 -> false
                    end,
                ?assertEqual(Expected, Notified)
            end
        )
    end).

retry_coalesces_and_emits_only_current_timer_test() ->
    pure_mock_fixture:run(fun() ->
        pure_mock_fixture:with_mocks(
            [{elib_id, [{gen, 1, <<"retry-notice">>}]}],
            fun() ->
                State = #{current_uid => 71002, did => <<"device-a">>},
                ?assertEqual(
                    {ok, State, hibernate},
                    websocket_handler:websocket_info(
                        {schedule_offline_pull_retry, 71002, <<"other">>}, State
                    )
                ),
                Request = {schedule_offline_pull_retry, 71002, <<"device-a">>},
                {ok, #{offline_pull_retry_timer := Timer} = Waiting, hibernate} =
                    websocket_handler:websocket_info(Request, State),
                timer:sleep(20),
                {ok, #{offline_pull_retry_timer := Latest} = Rescheduled, hibernate} =
                    websocket_handler:websocket_info(Request, Waiting),
                ?assertNotEqual(Timer, Latest),
                ?assertEqual(false, erlang:read_timer(Timer)),
                ?assert(erlang:cancel_timer(Latest) > 30000),
                ?assertEqual(
                    {ok, Rescheduled, hibernate},
                    websocket_handler:websocket_info(
                        {timeout, Timer, offline_pull_retry}, Rescheduled
                    )
                ),
                {reply, {text, Json}, State, hibernate} =
                    websocket_handler:websocket_info(
                        {timeout, Latest, offline_pull_retry}, Rescheduled
                    ),
                ?assertMatch(
                    #{<<"action">> := <<"pull_offline_msg">>},
                    jsone:decode(Json)
                )
            end
        )
    end).

restricted_session_schedules_nudge_after_recovery_test() ->
    pure_mock_fixture:run(fun() ->
        pure_mock_fixture:with_mocks(
            [
                {msg_journal_ws_session, [
                    {renew_heartbeat, 1, fun(State) ->
                        {active, maps:remove(journal_restricted, State)}
                    end}
                ]}
            ],
            fun() ->
                State = #{current_uid => 71002, did => <<"device-a">>, journal_restricted => true},
                {reply, {text, <<"PONG">>}, #{offline_pull_retry_timer := Timer}, hibernate} =
                    websocket_handler:websocket_handle({text, <<"PING">>}, State),
                ?assert(erlang:cancel_timer(Timer) > 30000)
            end
        )
    end).

projected_pull_targets_backpressured_connection_once_per_timer_test() ->
    pure_mock_fixture:run(fun() ->
        Father = self(),
        Pid = spawn(fun() ->
            Relay = fun Receive() ->
                receive
                    stop ->
                        ok;
                    Msg ->
                        Father ! Msg,
                        Receive()
                end
            end,
            Relay()
        end),
        Uid = 71002,
        Did = <<"slow-device">>,
        Trigger = {schedule_offline_pull_retry, Uid, Did},
        try
            ok = imboy_syn:notify_projected_c2c(Pid, Uid, Did),
            receive
                Trigger -> error(unnecessary_projected_pull)
            after 10 -> ok
            end,
            ok = imboy_syn:defer_delivery(Pid, Uid),
            ok = imboy_syn:notify_projected_c2c(Pid, Uid, Did),
            ok = imboy_syn:notify_projected_c2c(Pid, Uid, Did),
            receive
                Trigger -> ok
            after 1000 -> error(missing_projected_pull)
            end,
            receive
                Trigger -> error(duplicate_projected_pull)
            after 10 -> ok
            end,
            ok = imboy_syn:clear_projected_pull(Pid),
            ok = imboy_syn:notify_projected_c2c(Pid, Uid, Did),
            receive
                Trigger -> ok
            after 1000 -> error(missing_late_projected_pull)
            end,
            ok = imboy_syn:drop_delivery_budget(Pid),
            ok = imboy_syn:notify_projected_c2c(Pid, Uid, Did),
            receive
                Trigger -> error(trigger_after_disconnect)
            after 10 -> ok
            end
        after
            Pid ! stop
        end
    end).
