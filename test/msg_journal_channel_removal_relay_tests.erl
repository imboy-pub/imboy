-module(msg_journal_channel_removal_relay_tests).
-include_lib("eunit/include/eunit.hrl").

retry_before_advancing_test() ->
    pure_mock_fixture:run(fun check_retry/0).

check_retry() ->
    Previous = application:get_env(imboy, journal_lease_tenant),
    application:set_env(imboy, journal_lease_tenant, {dedicated, <<"tenant">>}),
    Partition = <<"fenced:channel-test">>,
    Body = #{
        <<"domain">> => <<"channel_feed">>,
        <<"kind">> => <<"delete">>,
        <<"channel_id">> => 11,
        <<"message_id">> => 51,
        <<"actor_id">> => 17,
        <<"recipients">> => [
            #{<<"user_id">> => 42, <<"activation_version">> => 2, <<"valid_until_ms">> => null},
            #{<<"user_id">> => 43, <<"activation_version">> => 3, <<"valid_until_ms">> => null}
        ]
    },
    Event = #{
        partition_key => Partition,
        partition_seq => 2,
        event_type => <<"event.fenced.v1">>,
        schema_version => 1,
        producer_id => <<"17">>,
        accepted_at_ms => 500000,
        payload => jsone:encode(Body)
    },
    try
        pure_mock_fixture:with_mocks(
            [
                {imboy_journal, [
                    {list_partitions, 0, fun() -> {ok, [{Partition, 2}], leader} end},
                    {checkpoint_position, 2, fun(<<"pg">>, P) when P =:= Partition ->
                        {ok, 1, leader}
                    end},
                    {read_partition_page, 4, fun(P, 2, 8, _) when P =:= Partition ->
                        {ok, {ok, [Event]}, leader}
                    end},
                    {fenced_event_partition, 2, fun(<<"tenant">>, <<"channel:11">>) ->
                        Partition
                    end},
                    {verify_fenced_event, 2, fun(E, _) when E =:= Event -> {ok, ok, leader} end}
                ]},
                {msg_journal_s2c_notice, [
                    {append_staged, 2, fun
                        (#{<<"to_id">> := 42}, _) ->
                            {ok, <<"first-recipient">>};
                        (#{<<"to_id">> := 43}, _) ->
                            case get(test_relay_failed) of
                                true ->
                                    {ok, <<"second-recipient">>};
                                _ ->
                                    put(test_relay_failed, true),
                                    {error, unavailable}
                            end
                    end}
                ]}
            ],
            fun() ->
                Starting = #{partition => undefined, positions => #{}},
                Failed = msg_journal_channel_removal_relay:poll(<<"pg">>, Starting),
                ?assertMatch(
                    #{positions := #{Partition := 1}, pending := #{Partition := {2, 1}}}, Failed
                ),
                ?assertMatch(
                    #{positions := #{Partition := 2}, pending := #{}},
                    msg_journal_channel_removal_relay:poll(<<"pg">>, Failed)
                ),
                ?assertEqual(3, meck:num_calls(msg_journal_s2c_notice, append_staged, 2))
            end
        )
    after
        case Previous of
            {ok, Value} -> application:set_env(imboy, journal_lease_tenant, Value);
            undefined -> application:unset_env(imboy, journal_lease_tenant)
        end
    end.
