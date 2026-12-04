-module(msg_journal_projector_tests).
-include_lib("eunit/include/eunit.hrl").

missing_callback_fails_closed_test() ->
    ok = application:set_env(imboy, projector_callback, undefined),
    ?assertMatch({error, invalid_journal_projector_configuration},
                 msg_journal_projector:start_link()).

non_exporting_callback_fails_closed_test() ->
    ok = application:set_env(imboy, projector_callback, lists),
    ?assertMatch({error, invalid_journal_projector_configuration},
                 msg_journal_projector:start_link()).

invalid_batch_size_fails_closed_test() ->
    ok = application:set_env(imboy, projector_callback, msg_journal_projector_test_callback),
    ok = application:set_env(imboy, batch_size, 0),
    ?assertMatch({error, invalid_journal_projector_configuration},
                 msg_journal_projector:start_link()),
    application:unset_env(imboy, batch_size).

timeout_override_is_bounded_test() ->
    ok = application:set_env(imboy, timeout_ms, 250),
    ?assertEqual(1250, msg_journal_projector:call_timeout_ms()),
    application:unset_env(imboy, timeout_ms).

wal_nested_page_result_test() ->
    Events = [#{partition_seq => 1}],
    ?assertEqual({ok, Events},
                 msg_journal_projector:normalize_page_result({ok, {ok, Events}, node_a})).

legacy_page_result_test() ->
    Events = [#{partition_seq => 2}],
    ?assertEqual({ok, Events},
                 msg_journal_projector:normalize_page_result({ok, Events, node_a})).

unexpected_page_result_fails_closed_test() ->
    ?assertMatch({error, {unexpected_journal_page_result, _}},
                 msg_journal_projector:normalize_page_result({ok, read_accepted, node_a})).




valid_contiguous_page_is_accepted_test() ->
    Events = [
        #{partition_key => <<"conv-1">>, partition_seq => 7},
        #{partition_key => <<"conv-1">>, partition_seq => 8}
    ],
    ?assertEqual(ok, msg_journal_projector:validate_event_page(<<"conv-1">>, 7, Events)).

page_with_sequence_gap_is_rejected_test() ->
    Events = [
        #{partition_key => <<"conv-1">>, partition_seq => 7},
        #{partition_key => <<"conv-1">>, partition_seq => 9}
    ],
    ?assertMatch({error, {sequence_or_partition_mismatch, 8, _, 9}},
                 msg_journal_projector:validate_event_page(<<"conv-1">>, 7, Events)).

page_from_wrong_partition_is_rejected_test() ->
    Events = [#{partition_key => <<"conv-2">>, partition_seq => 7}],
    ?assertMatch({error, {sequence_or_partition_mismatch, 7, <<"conv-2">>, 7}},
                 msg_journal_projector:validate_event_page(<<"conv-1">>, 7, Events)).

malformed_event_in_page_is_rejected_test() ->
    ?assertMatch({error, {invalid_event, 7}},
                 msg_journal_projector:validate_event_page(<<"conv-1">>, 7, [not_a_map])).

default_projector_consumer_matches_required_consumer_test() ->
    application:unset_env(imboy_journal, required_consumers),
    ?assertEqual(
        ok,
        msg_journal_projector:validate_journal_contract(wal, <<"postgres-projector-v1">>)
    ).

wal_required_consumer_is_accepted_test() ->
    ok = application:set_env(imboy_journal, required_consumers, [<<"pg_projector">>]),
    ?assertEqual(ok, msg_journal_projector:validate_journal_contract(wal, <<"pg_projector">>)).

legacy_engine_is_rejected_test() ->
    ?assertEqual({error, projector_requires_wal_storage_engine},
                 msg_journal_projector:validate_journal_contract(legacy, <<"pg_projector">>)).

unregistered_consumer_is_rejected_test() ->
    ok = application:set_env(imboy_journal, required_consumers, [<<"pg_projector">>]),
    ?assertEqual({error, {projector_not_required_consumer, <<"other">>}},
                 msg_journal_projector:validate_journal_contract(wal, <<"other">>)).

empty_consumer_is_rejected_test() ->
    ?assertEqual({error, invalid_projector_consumer_id},
                 msg_journal_projector:validate_journal_contract(wal, <<>>)).
