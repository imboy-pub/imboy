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
