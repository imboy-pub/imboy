-module(msg_journal_channel_message_origin_tests).
-include_lib("eunit/include/eunit.hrl").

committed_origin_is_channel_scoped_test() ->
    pure_mock_fixture:run(fun() ->
        Key = {local_cache, journal_channel_message_origin, 11, 51},
        Origin = #{
            author => 17, created_at_ms => 500000, state => active, position => 3, publish_seq => 3
        },
        Partition = <<"fenced:11">>,
        Previous = application:get_env(imboy, journal_lease_tenant),
        ok = application:set_env(imboy, journal_lease_tenant, {dedicated, <<"test">>}),
        Body = #{
            <<"domain">> => <<"channel_feed">>,
            <<"kind">> => <<"publish">>,
            <<"channel_id">> => 11,
            <<"message_id">> => 51,
            <<"actor_id">> => 17
        },
        try
            pure_mock_fixture:with_mocks(
                [
                    {imboy_cache, [
                        {set, 3, fun(K, Value, _) when K =:= Key ->
                            put(cached_origin, Value),
                            ok
                        end},
                        {get, 1, fun
                            (K) when K =:= Key -> {ok, get(cached_origin)};
                            (_) -> undefined
                        end}
                    ]},
                    {imboy_journal, [
                        {fenced_event_partition, 2, fun(<<"test">>, _) -> Partition end},
                        {read_partition_page, 4, fun(P, 4, 2, _) when P =:= Partition ->
                            Page = [
                                #{
                                    partition_key => Partition,
                                    partition_seq => 4,
                                    payload => jsone:encode(
                                        Body#{<<"kind">> := <<"delete">>, <<"message_id">> := 99}
                                    )
                                },
                                #{
                                    partition_key => Partition,
                                    partition_seq => 5,
                                    payload => jsone:encode(Body#{<<"kind">> := <<"revoke">>})
                                }
                            ],
                            {ok, {ok, Page}, leader}
                        end}
                    ]},
                    {channel_message_repo, [
                        {feed_message_origin, 4, fun(12, 51, _, _) ->
                            {error, channel_feed_message_origin_missing}
                        end}
                    ]}
                ],
                fun() ->
                    ok = msg_journal_channel_message_origin:remember_committed_publish(#{
                        accepted_at_ms => 500000, partition_seq => 3, payload => jsone:encode(Body)
                    }),
                    ?assertEqual({ok, Origin}, msg_journal_channel_message_origin:get(11, 51)),
                    ?assertMatch(
                        {ok, #{author := 17, state := revoked, position := 5}},
                        msg_journal_channel_message_origin:current(11, 51, 5, 1000)
                    ),
                    ?assertEqual(
                        {error, channel_feed_head_changed},
                        msg_journal_channel_message_origin:current(11, 51, 4, 1000)
                    ),
                    ?assertEqual(0, meck:num_calls(channel_message_repo, feed_message_origin, 4)),
                    ?assertEqual(
                        {error, channel_feed_message_origin_missing},
                        msg_journal_channel_message_origin:get(12, 51)
                    )
                end
            )
        after
            case Previous of
                {ok, Value} -> application:set_env(imboy, journal_lease_tenant, Value);
                undefined -> application:unset_env(imboy, journal_lease_tenant)
            end
        end
    end).
