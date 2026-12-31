-module(msg_journal_c2g_receipt_filter_tests).
-include_lib("eunit/include/eunit.hrl").

pending_test_() -> pure_mock_fixture:isolated(fun check_pending/0).

check_pending() ->
    A = #{<<"to_id">> => 7, <<"msg_id">> => <<"a">>},
    B = A#{<<"msg_id">> := <<"b">>},
    Other = A#{<<"to_id">> := 8},
    Page = [A, B, Other],
    Event = msg_journal_c2g_device_ack:message_event_id(<<"a">>),
    meck:new(elib_pg, [non_strict, no_link]),
    try
        meck:expect(elib_pg, query, fun
            (_, [10, <<"one">>, Ids, [7, 8]]) ->
                true = lists:member(Event, Ids),
                {ok, [#{<<"group_id">> => 7, <<"target_event_id">> => Event}]};
            (_, [10, <<"two">>, _, _]) -> {ok, []};
            (_, _) -> {error, unavailable}
        end),
        ?assertEqual([B, Other], pending(<<"one">>, Page)),
        ?assertEqual(Page, pending(<<"two">>, Page)),
        ?assertEqual(Page, pending(<<"failed">>, Page)),
        ?assertEqual(Page, pending(<<>>, Page)),
        ?assertEqual([], pending(<<"one">>, [])),
        ?assertEqual(3, meck:num_calls(elib_pg, query, 2))
    after
        meck:unload(elib_pg)
    end.

pending(Did, Page) ->
    msg_journal_c2g_device_receipt:pending(10, Did, Page).

notification_test_() ->
    pure_mock_fixture:isolated(fun check_notification/0).

check_notification() ->
    application:set_env(imboy, offline_msg_threshold, 1),
    Row = #{<<"to_id">> => 7, <<"msg_id">> => <<"a">>},
    Event = msg_journal_c2g_device_ack:message_event_id(<<"a">>),
    Read = fun
        (1, 2, undefined) -> [Row];
        (2, 2, undefined) -> [Row, Row];
        (3, 2, undefined) -> [Row#{<<"offline_edit">> => true}];
        (4, 2, undefined) -> [Row#{<<"offline_terminal">> => <<"revoke">>}]
    end,
    Query = fun(_, [1, <<"one">>, [Id], [7]]) when Id =:= Event ->
        {ok, [#{<<"group_id">> => 7, <<"target_event_id">> => Id}]}
    end,
    Empty = fun(_, _, _, _) -> [] end,
    pure_mock_fixture:with_mocks([
        {msg_c2c_ds, [{read_msg_for_device, 4, Empty}]},
        {msg_c2g_ds, [{read_msg, 3, Read}]},
        {msg_s2c_ds, [{read_msg_for_device, 4, Empty}]},
        {elib_pg, [{query, 2, Query}]},
        {elib_id, [{gen, 1, fun("pull_offline") -> <<"pull">> end}]},
        {elib_retry_config, [{intervals, 1, fun(<<"pull">>) -> [] end}]}
    ], fun() ->
        [ok = message_ds:check_and_notify_offline_msgs(U, <<"one">>) || U <- [1,2,3,4]],
        ?assertEqual(1, meck:num_calls(elib_pg, query, 2)),
        ?assertEqual(3, meck:num_calls(elib_id, gen, 1))
    end).
