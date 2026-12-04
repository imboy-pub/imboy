-module(msg_journal_writer_tests).
-include_lib("eunit/include/eunit.hrl").


c2c_partition_key_is_symmetric_test() ->
    ?assertEqual(
        msg_journal_writer:c2c_partition_key(10, 20),
        msg_journal_writer:c2c_partition_key(20, 10)
    ).

c2c_idempotency_key_is_stable_and_device_scoped_test() ->
    Key = msg_journal_writer:c2c_idempotency_key(10, <<"device-a">>, <<"msg-1">>),
    ?assertEqual(Key, msg_journal_writer:c2c_idempotency_key(10, <<"device-a">>, <<"msg-1">>)),
    ?assertNotEqual(Key, msg_journal_writer:c2c_idempotency_key(10, <<"device-b">>, <<"msg-1">>)).

invalid_event_is_rejected_without_journal_call_test() ->
    ?assertEqual({error, invalid_c2c_journal_event}, msg_journal_writer:append(#{})).

committed_event_returns_partition_sequence_test() ->
    with_journal_mock(
        {ok, {ok, committed, <<"m-1">>, <<"c2c:10:20">>, 7}, node_a},
        fun() ->
            ?assertEqual(
                {ok, new, <<"c2c:10:20">>, 7},
                msg_journal_writer:append(valid_event())
            )
        end
    ).

duplicate_event_returns_original_partition_sequence_test() ->
    with_journal_mock(
        {ok, {ok, duplicate, <<"m-1">>, <<"c2c:10:20">>, 7}, node_a},
        fun() ->
            ?assertEqual(
                {ok, duplicate, <<"c2c:10:20">>, 7},
                msg_journal_writer:append(valid_event())
            )
        end
    ).

unknown_outcome_must_not_be_reported_as_rejection_test() ->
    with_journal_mock(
        {timeout, {imboy_journal, node_a}},
        fun() ->
            ?assertEqual({error, outcome_unknown}, msg_journal_writer:append(valid_event()))
        end
    ).

with_journal_mock(Result, Fun) ->
    meck:new(imboy_journal, [non_strict]),
    meck:expect(imboy_journal, append, fun(_Event) -> Result end),
    try Fun()
    after meck:unload(imboy_journal)
    end.

valid_event() ->
    #{
        event_id => <<"m-1">>,
        idempotency_key => <<"sender-10:device-a:m-1">>,
        partition_key => <<"c2c:10:20">>,
        payload => <<"{\"msg_type\":\"text\",\"payload\":\"ciphertext\"}">>,
        producer_id => <<"10">>,
        schema_version => 1
    }.

append_context_encodes_v1_before_journal_append_test() ->
    meck:new(imboy_journal, [non_strict]),
    meck:expect(imboy_journal, append, fun(Event) ->
        ?assertMatch(<<"c2c:10:", _/binary>>, maps:get(event_id, Event)),
        ?assertEqual(1, maps:get(schema_version, Event)),
        {ok, {ok, committed, <<"client-msg-1">>, maps:get(partition_key, Event), 3}, node_a}
    end),
    try
        ?assertMatch(
            {ok, new, _Partition, 3},
            msg_journal_writer:append_context(valid_context())
        )
    after
        meck:unload(imboy_journal)
    end.

append_context_rejects_missing_trusted_timestamp_test() ->
    ?assertEqual(
        {error, missing_c2c_event_field},
        msg_journal_writer:append_context(maps:remove(accepted_at, valid_context()))
    ).

valid_context() ->
    #{
        msg_id => <<"client-msg-1">>,
        from_id => 10,
        to_id => 20,
        msg_type => <<"text">>,
        action => <<"message">>,
        e2ee => null,
        payload_json => <<"{\"ciphertext\":\"opaque\"}">>,
        sender_did => <<"device-a">>,
        created_at => <<"2026-12-04T10:00:00.000Z">>,
        server_ts => <<"2026-12-04T10:00:00.100Z">>,
        accepted_at => <<"2026-12-04T10:00:00.100Z">>,
        expire_at => null,
        reply_to_msg_id => null,
        reply_to_from_id => null,
        reply_snippet => null
    }.
