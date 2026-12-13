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
                Status =
                    case Expected of
                        true -> 503;
                        false -> 400
                    end,
                receive
                    {{_, 1}, {response, Status, _, _}} -> ok
                after 1000 -> error({missing_expected_response, Status})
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

web_outage_pull_preserves_each_device_bound_wal_page_test() ->
    pure_mock_fixture:run(fun() ->
        Auth = #{
            surface => web_human,
            jwt_purpose => web_human,
            journal_restricted => true,
            current_uid => 71002,
            current_did => <<"device-a">>,
            auth_did => <<"device-a">>,
            action => offline
        },
        Page = #{<<"list">> => [], <<"has_more">> => true, <<"next_cursor">> => <<"wal:5">>},
        GroupPage = Page#{<<"next_cursor">> => <<"wal:611:5">>},
        pure_mock_fixture:with_mocks(
            [
                {msg_journal_c2c_offline, [
                    {page, 3, fun(State, <<"wal:start">>, 7) when
                        State =:= Auth
                    ->
                        {ok, Page}
                    end}
                ]},
                {msg_journal_c2g_offline, [
                    {page, 3, fun
                        (State, <<>>, 7) when State =:= Auth -> {error, unavailable};
                        (State, <<"wal:611:4">>, 7) when State =:= Auth -> {ok, GroupPage}
                    end}
                ]}
            ],
            fun() ->
                Req = #{pid => self(), streamid => 1, method => <<"GET">>, headers => #{}},
                _ = msg_handler:init(
                    Req#{qs => <<"did=device-a&limit=7&c2c_cursor=wal:start">>}, Auth
                ),
                receive
                    {{_, 1}, {response, 200, _, Body}} ->
                        #{<<"payload">> := Data} = jsone:decode(iolist_to_binary(Body)),
                        ?assertEqual(Page, maps:get(<<"c2c">>, Data)),
                        ?assert(lists:member(<<"c2g">>, maps:get(<<"unavailable_types">>, Data)))
                after 1000 -> error(missing_web_wal_page)
                end,
                _ = msg_handler:init(
                    Req#{
                        qs =>
                            <<"did=device-a&limit=7&c2c_cursor=wal:start&c2g_cursor=wal:611:4">>
                    },
                    Auth
                ),
                receive
                    {{_, 1}, {response, 200, _, GroupBody}} ->
                        #{<<"payload">> := GroupData} = jsone:decode(iolist_to_binary(GroupBody)),
                        ?assertEqual(GroupPage, maps:get(<<"c2g">>, GroupData))
                after 1000 -> error(missing_web_c2g_wal_page)
                end,
                _ = msg_handler:offline(Req#{qs => <<"did=other">>}, Auth),
                receive
                    {{_, 1}, {response, 400, _, _}} -> ok
                after 1000 -> error(missing_web_device_rejection)
                end,
                ?assertEqual(2, meck:num_calls(msg_journal_c2c_offline, page, '_')),
                ?assertEqual(2, meck:num_calls(msg_journal_c2g_offline, page, '_'))
            end
        )
    end).

web_outage_c2g_ack_uses_the_same_device_lease_test() ->
    pure_mock_fixture:run(fun() ->
        Auth = #{
            surface => web_human,
            jwt_purpose => web_human,
            journal_restricted => true,
            current_uid => 71002,
            current_did => <<"device-a">>,
            auth_did => <<"device-a">>,
            action => offline_ack
        },
        Msg = <<"group-message">>,
        pure_mock_fixture:with_mocks(
            [
                {elib_param, [
                    {post, 1, fun(#{fixture_did := Did}) ->
                        #{<<"type">> => <<"c2g">>, <<"msg_ids">> => [Msg], <<"did">> => Did}
                    end}
                ]},
                {msg_journal_c2g_device_ack, [
                    {batch_ack, 2, fun(Ids, State) when
                        Ids =:= [Msg], State =:= Auth
                    ->
                        {ok, 1}
                    end}
                ]}
            ],
            fun() ->
                Req = #{pid => self(), streamid => 1, method => <<"POST">>, headers => #{}},
                _ = msg_handler:init(Req#{fixture_did => <<"device-a">>}, Auth),
                receive
                    {{_, 1}, {response, 200, _, _}} -> ok
                after 1000 -> error(missing_web_c2g_ack)
                end,
                _ = msg_handler:init(Req#{fixture_did => <<"foreign-device">>}, Auth),
                receive
                    {{_, 1}, {response, 400, _, _}} -> ok
                after 1000 -> error(missing_web_c2g_ack_device_rejection)
                end,
                ?assertEqual(1, meck:num_calls(msg_journal_c2g_device_ack, batch_ack, '_'))
            end
        )
    end).

web_outage_pages_and_acks_only_wal_s2c_test() ->
    pure_mock_fixture:run(fun() ->
        Auth = #{
            surface => web_human,
            jwt_purpose => web_human,
            journal_restricted => true,
            current_uid => 71002,
            current_did => <<"device-a">>,
            auth_did => <<"device-a">>
        },
        Page = #{<<"list">> => [], <<"has_more">> => false, <<"next_cursor">> => <<"wal:start">>},
        Id = <<"s2cdel:", (binary:copy(<<"A">>, 64))/binary>>,
        pure_mock_fixture:with_mocks(
            [
                {msg_journal_c2c_offline, [{page, 3, {ok, Page}}]},
                {msg_journal_c2g_offline, [{page, 3, {ok, Page}}]},
                {msg_journal_s2c_delete_offline, [
                    {page, 4, fun(#{action := offline}, <<"wal:start">>, 7, false) ->
                        {ok, Page}
                    end},
                    {c2c_mutations, 3, fun(#{action := offline}, <<"wal:start">>, 7) ->
                        {ok, Page}
                    end}
                ]},
                {elib_param, [
                    {int, 3, fun(limit, _, 1000) -> {ok, 7} end},
                    {post, 1, fun(#{fixture_ids := Ids}) ->
                        #{
                            <<"type">> => <<"s2c">>,
                            <<"msg_ids">> => Ids,
                            <<"did">> => <<"device-a">>
                        }
                    end}
                ]},
                {msg_journal_s2c_device_ack, [
                    {reserved, 1, fun(Value) -> Value =:= Id end},
                    {batch_ack, 2, fun(Ids, #{action := offline_ack}) when
                        Ids =:= [Id]
                    ->
                        {ok, 1}
                    end}
                ]},
                {imboy_syn, [{list_by_uid, 1, []}]}
            ],
            fun() ->
                Req = #{pid => self(), streamid => 1, headers => #{}},
                _ = msg_handler:init(
                    Req#{
                        method => <<"GET">>,
                        qs =>
                            <<"limit=7&s2c_delete_cursor=wal:start&c2c_mutation_cursor=wal:start">>
                    },
                    Auth#{action => offline}
                ),
                receive
                    {{_, 1}, {response, 200, _, Body}} ->
                        #{<<"payload">> := Data} = jsone:decode(iolist_to_binary(Body)),
                        ?assertEqual(Page, maps:get(<<"s2c_delete">>, Data)),
                        ?assertEqual(Page, maps:get(<<"c2c_mutation">>, Data)),
                        ?assertEqual([<<"s2c">>], maps:get(<<"unavailable_types">>, Data))
                after 1000 -> error(missing_web_s2c_wal_pages)
                end,
                AckReq = Req#{method => <<"POST">>},
                _ = msg_handler:init(AckReq#{fixture_ids => [Id]}, Auth#{action => offline_ack}),
                receive
                    {{_, 1}, {response, 200, _, _}} -> ok
                after 1000 -> error(missing_web_s2c_wal_ack)
                end,
                _ = msg_handler:init(
                    AckReq#{fixture_ids => [Id, <<"old-pg-id">>]},
                    Auth#{action => offline_ack}
                ),
                receive
                    {{_, 1}, {response, 503, _, _}} -> ok
                after 1000 -> error(missing_mixed_batch_rejection)
                end,
                ?assertEqual(1, meck:num_calls(msg_journal_s2c_device_ack, batch_ack, '_'))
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

wal_notice_does_not_postpone_under_load_test() ->
    pure_mock_fixture:run(fun() ->
        pure_mock_fixture:with_mocks(
            [{elib_id, [{gen, 1, <<"wal-notice">>}]}],
            fun() ->
                State = #{current_uid => 71002, did => <<"phone">>},
                Request = {notify_wal_offline_pull, 71002, <<"phone">>},
                {ok, #{wal_offline_pull_timer := Timer} = Waiting, hibernate} =
                    websocket_handler:websocket_info(Request, State),
                ?assertEqual(
                    {ok, Waiting, hibernate}, websocket_handler:websocket_info(Request, Waiting)
                ),
                ?assertEqual(
                    {ok, State, hibernate},
                    websocket_handler:websocket_info(
                        {notify_wal_offline_pull, 71002, <<"other">>}, State
                    )
                ),
                _ = erlang:cancel_timer(Timer),
                {reply, {text, Json}, State, hibernate} =
                    websocket_handler:websocket_info({timeout, Timer, wal_offline_pull}, Waiting),
                ?assertMatch(
                    #{
                        <<"action">> := <<"pull_offline_msg">>,
                        <<"payload">> := #{<<"wal_committed">> := true}
                    },
                    jsone:decode(Json)
                )
            end
        )
    end).
