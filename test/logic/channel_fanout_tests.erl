-module(channel_fanout_tests).
-include_lib("eunit/include/eunit.hrl").

publication_stages_a_recipient_bound_reference_test() ->
    pure_mock_fixture:run(fun() ->
        Action = <<"channel_message">>,
        Body = #{<<"channel_id">> => 11, <<"message_id">> => 50},
        Recipient = #{<<"channel_edit_recipient">> => 27, <<"channel_edit_generation">> => 3},
        Key = <<"channel-message-publish:50">>,
        Message = #{<<"id">> => 50, <<"channel_id">> => 11, <<"content">> => <<"current">>},
        pure_mock_fixture:with_mocks(
            [
                {msg_journal_channel_cutover, [
                    {ownership_precondition, 1, fun(11) -> {error, channel_feed_not_owned} end}
                ]},
                {channel_subscription_repo, [
                    {list_by_channel_tx, 2, fun(tx, 11) ->
                        {ok, [#{<<"user_id">> => 27, <<"activation_version">> => 3}]}
                    end},
                    {publish_recipient_message, 4, fun(11, 50, 27, 3) -> {ok, Message} end}
                ]},
                {msg_s2c_ds, [
                    {send_tx, 6, fun(tx, 0, [{27, Fields}], A, P, K) when
                        A =:= Action, P =:= Body, Fields =:= Recipient, K =:= Key
                    ->
                        ok
                    end}
                ]}
            ],
            fun() ->
                ?assertEqual(ok, channel_message_ds:stage_publish_notice(tx, 11, 50)),
                Staged = maps:merge(Body, Recipient),
                ?assert(msg_journal_s2c_notice:uses_wal(Action, Staged)),
                ?assertNot(msg_journal_s2c_notice:uses_wal(Action, Message)),
                ?assertEqual(
                    {ok, false}, msg_journal_s2c_notice:delivery_payload(Action, Staged, 28)
                ),
                ?assertEqual(
                    {ok, Message#{<<"type">> => <<"CHANNEL">>}},
                    msg_journal_s2c_notice:delivery_payload(Action, Staged, 27)
                ),
                ?assertEqual(
                    {error, channel_feed_not_owned},
                    msg_journal_s2c_notice:channel_publication_payload(Staged, 27, false)
                ),
                ?assertEqual(
                    1, meck:num_calls(channel_subscription_repo, publish_recipient_message, '_')
                )
            end
        )
    end).

owned_publication_revalidates_recipient_and_uses_wal_test() ->
    pure_mock_fixture:run(fun() ->
        Owner = {<<"owner">>, 1, <<"owned">>},
        Status = {<<"status">>, 2, <<"active:personal">>},
        Audience = {<<"audience">>, 3, <<"digest">>},
        Row = #{<<"user_id">> => 27, <<"activation_version">> => 3, <<"valid_until_ms">> => null},
        Body = #{
            <<"domain">> => <<"channel_feed">>,
            <<"kind">> => <<"publish">>,
            <<"channel_id">> => 11,
            <<"message_id">> => 50,
            <<"actor_id">> => 9,
            <<"recipients">> => [Row],
            <<"content">> => <<"durable">>,
            <<"msg_type">> => <<"channel_text">>,
            <<"message_payload">> => #{},
            <<"author_name">> => <<"author">>,
            <<"author_avatar">> => <<>>
        },
        Event = #{
            partition_key => <<"partition">>,
            partition_seq => 1,
            payload => iolist_to_binary(json:encode(Body)),
            event_type => <<"event.fenced.v1">>,
            schema_version => 1,
            producer_id => <<"9">>,
            accepted_at_ms => 1000
        },
        States = maps:from_list([{K, {resolved, R, V}} || {K, R, V} <- [Owner, Status, Audience]]),
        ok = application:set_env(imboy, journal_lease_tenant, {dedicated, <<"test">>}),
        try
            pure_mock_fixture:with_mocks(
                [
                    {msg_journal_channel_cutover, [
                        {ownership_precondition, 1, fun(11) -> {ok, Owner} end},
                        {status_precondition, 1, fun(11) -> {ok, Status} end},
                        {audience_for_write, 1, fun(11) -> {ok, Audience, [Row]} end},
                        {publication_info, 1, fun(11) ->
                            #{
                                <<"id">> => <<"11">>,
                                <<"creator_id">> => <<"9">>,
                                <<"name">> => <<"Channel fixture">>
                            }
                        end}
                    ]},
                    {imboy_journal, [
                        {fenced_event_partition, 2, fun(<<"test">>, <<"channel:11">>) ->
                            <<"partition">>
                        end},
                        {partition_head, 2, fun(<<"partition">>, _) ->
                            {ok, {{0, 0}, 1}, node()}
                        end},
                        {read_partition_page, 4, fun(<<"partition">>, 1, 1, _) ->
                            {ok, {ok, [Event]}, node()}
                        end},
                        {verify_fenced_event, 2, fun(_, _) -> {ok, ok, node()} end}
                    ]},
                    {imboy_cache, [
                        {get, 1, fun(_) -> undefined end},
                        {set, 3, fun(_, _, _) -> ok end}
                    ]},
                    {journal_revision_guard, [{read_states, 1, fun(_) -> {ok, States} end}]}
                ],
                fun() ->
                    ?assertEqual(
                        {ok, false},
                        msg_journal_channel_message_origin:delivery_message(11, 50, 27, 2)
                    ),
                    ?assertMatch(
                        {ok, #{
                            <<"id">> := 50,
                            <<"content">> := <<"durable">>,
                            <<"channel_publication_info">> := #{
                                <<"id">> := <<"11">>, <<"creator_id">> := <<"9">>
                            }
                        }},
                        msg_journal_channel_message_origin:delivery_message(11, 50, 27, 3, false)
                    )
                end
            )
        after
            application:unset_env(imboy, journal_lease_tenant)
        end
    end).
