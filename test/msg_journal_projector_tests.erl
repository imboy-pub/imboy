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
