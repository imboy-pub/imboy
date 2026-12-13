-module(channel_logic_notify_tests).
-include_lib("eunit/include/eunit.hrl").
-include("eunit_setup.hrl").

notify_channel_subscribed_succeeds_when_send_ok_test_() ->
    ?WITH_MECKS(
        [
            {msg_s2c_ds, [
                {'send', 7, fun(0, [1001], <<"channel_subscribed">>, <<>>, null, Payload, no_save) ->
                    ?assertEqual(11, maps:get(<<"channel_id">>, Payload)),
                    ok
                end}
            ]}
        ],
        fun() ->
            Result = channel_logic_notify:notify_channel_subscribed(11, 1001),
            ?assertEqual(ok, Result),
            ?assertEqual(1, meck:num_calls(msg_s2c_ds, send, 7))
        end
    ).

notify_channel_unread_count_sends_expected_payload_test_() ->
    ?WITH_MECKS(
        [
            {msg_s2c_ds, [
                {'send', 7, fun(
                    0, [1001], <<"channel_unread_count">>, <<>>, null, Payload, no_save
                ) ->
                    ?assertEqual(11, maps:get(<<"channel_id">>, Payload)),
                    ?assertEqual(8, maps:get(<<"unread_count">>, Payload)),
                    ok
                end}
            ]}
        ],
        fun() ->
            Result = channel_logic_notify:notify_channel_unread_count(11, 1001, 8),
            ?assertEqual(ok, Result),
            ?assertEqual(1, meck:num_calls(msg_s2c_ds, send, 7))
        end
    ).

notify_channel_update_uses_subscribers_and_handles_unexpected_return_test_() ->
    Channel = #{<<"id">> => 11, <<"name">> => <<"channel-x">>},
    ?WITH_MECKS(
        [
            {channel_ds, [
                {'subscriber_uids', 1, fun(11) -> [1001, 2002] end}
            ]},
            {msg_s2c_ds, [
                {'send', 7, fun(
                    0, [1001, 2002], <<"channel_updated">>, <<>>, null, Payload, no_save
                ) ->
                    ?assertEqual(11, maps:get(<<"channel_id">>, Payload)),
                    ?assertEqual(Channel, maps:get(<<"channel">>, Payload)),
                    unexpected_return
                end}
            ]}
        ],
        fun() ->
            Result = channel_logic_notify:notify_channel_update(11, Channel),
            ?assertEqual(ok, Result),
            ?assertEqual(1, meck:num_calls(channel_ds, subscriber_uids, 1)),
            ?assertEqual(1, meck:num_calls(msg_s2c_ds, send, 7))
        end
    ).

notify_channel_update_still_returns_ok_when_subscribers_invalid_test_() ->
    Channel = #{<<"id">> => 11, <<"name">> => <<"channel-x">>},
    ?WITH_MECKS(
        [
            {channel_ds, [
                {'subscriber_uids', 1, fun(11) -> {error, db_down} end}
            ]},
            {msg_s2c_ds, [
                {'send', 7, fun(_, _, _, _, _, _, _) ->
                    erlang:error(should_not_send_when_subscribers_invalid)
                end}
            ]}
        ],
        fun() ->
            Result = channel_logic_notify:notify_channel_update(11, Channel),
            ?assertEqual(ok, Result),
            ?assertEqual(0, meck:num_calls(msg_s2c_ds, send, 7))
        end
    ).

notify_channel_update_still_returns_ok_when_subscriber_lookup_crashes_test_() ->
    Channel = #{<<"id">> => 11, <<"name">> => <<"channel-x">>},
    ?WITH_MECKS(
        [
            {channel_ds, [
                {'subscriber_uids', 1, fun(11) -> erlang:error(db_down) end}
            ]},
            {msg_s2c_ds, [
                {'send', 7, fun(_, _, _, _, _, _, _) ->
                    erlang:error(should_not_send_when_subscriber_lookup_crashes)
                end}
            ]}
        ],
        fun() ->
            Result = channel_logic_notify:notify_channel_update(11, Channel),
            ?assertEqual(ok, Result),
            ?assertEqual(0, meck:num_calls(msg_s2c_ds, send, 7))
        end
    ).

notify_channel_unsubscribed_still_returns_ok_when_send_failed_test_() ->
    ?WITH_MECKS(
        [
            {msg_s2c_ds, [
                {'send', 7, fun(
                    0, [1001], <<"channel_unsubscribed">>, <<>>, null, Payload, no_save
                ) ->
                    ?assertEqual(11, maps:get(<<"channel_id">>, Payload)),
                    {error, notify_failed}
                end}
            ]}
        ],
        fun() ->
            Result = channel_logic_notify:notify_channel_unsubscribed(11, 1001),
            ?assertEqual(ok, Result),
            ?assertEqual(1, meck:num_calls(msg_s2c_ds, send, 7))
        end
    ).

channel_invitation_wal_notice_requires_exact_recipient_test() ->
    Action = <<"channel_invitation_created">>,
    Bound = #{
        <<"channel_id">> => <<"11">>,
        <<"invitation_id">> => <<"501">>,
        <<"invitation_notice_recipient">> => 2002
    },
    ?assert(msg_journal_s2c_notice:uses_wal(Action, Bound)),
    ?assertNot(msg_journal_s2c_notice:uses_wal(Action, #{<<"channel_id">> => 11})),
    ?assertEqual(
        {ok, #{<<"channel_id">> => <<"11">>, <<"invitation_id">> => <<"501">>}},
        msg_journal_s2c_notice:delivery_payload(Action, Bound, 2002)
    ),
    ?assertEqual({ok, false}, msg_journal_s2c_notice:delivery_payload(Action, Bound, 2003)).
