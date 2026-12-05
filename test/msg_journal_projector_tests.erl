-module(msg_journal_projector_tests).
-include_lib("eunit/include/eunit.hrl").

missing_callback_fails_closed_test() ->
    ok = application:set_env(imboy, projector_callback, undefined),
    assert_invalid_configuration().

non_exporting_callback_fails_closed_test() ->
    ok = application:set_env(imboy, projector_callback, lists),
    assert_invalid_configuration().

invalid_batch_size_fails_closed_test() ->
    ok = application:set_env(imboy, projector_callback, msg_journal_projector_test_callback),
    ok = application:set_env(imboy, projector_batch_size, 0),
    assert_invalid_configuration(),
    application:unset_env(imboy, projector_batch_size).

%% A rejecting OTP start_link can signal its linked caller as well as
%% returning the startup error. Keep the EUnit process outside that link.
assert_invalid_configuration() ->
    {Pid, Ref} = spawn_monitor(fun() ->
        process_flag(trap_exit, true),
        exit({start_result, msg_journal_projector:start_link()})
    end),
    receive
        {'DOWN', Ref, process, Pid, Result} ->
            ?assertEqual({start_result, {error, invalid_journal_projector_configuration}}, Result)
    after 1000 -> error(projector_start_timeout)
    end.

timeout_override_is_bounded_test() ->
    ok = application:set_env(imboy, projector_timeout_ms, 250),
    ?assertEqual(1250, msg_journal_projector:call_timeout_ms()),
    application:unset_env(imboy, projector_timeout_ms).

partition_retry_state_is_independent_test() ->
    {Retries1, Delay1} = msg_journal_projector:partition_retry(<<"p1">>, #{}, 1000, 30000),
    ?assert(Delay1 >= 1000),
    ?assert(Delay1 =< 1250),
    {Retries2, Delay2} = msg_journal_projector:partition_retry(<<"p2">>, Retries1, 1000, 30000),
    ?assert(Delay2 >= 1000),
    ?assert(Delay2 =< 1250),
    ?assertEqual(1, maps:get(failures, maps:get(<<"p1">>, Retries2))),
    ?assertEqual(1, maps:get(failures, maps:get(<<"p2">>, Retries2))).

partition_retry_due_is_scoped_to_partition_test() ->
    Retries = #{<<"p1">> => #{failures => 2, retry_after_ms => 5000}},
    ?assertEqual(false, msg_journal_projector:partition_retry_due(<<"p1">>, Retries, 4999)),
    ?assertEqual(true, msg_journal_projector:partition_retry_due(<<"p1">>, Retries, 5000)),
    ?assertEqual(true, msg_journal_projector:partition_retry_due(<<"p2">>, Retries, 1)).

select_partition_batch_is_bounded_test() ->
    Partitions = [{<<"p1">>, 1}, {<<"p2">>, 2}, {<<"p3">>, 3}, {<<"p4">>, 4}],
    ?assertEqual(
        {[{<<"p1">>, 1}, {<<"p2">>, 2}], <<"p2">>},
        msg_journal_projector:select_partition_batch(Partitions, undefined, 2)
    ).

select_partition_batch_rotates_without_starvation_test() ->
    Partitions = [{<<"p1">>, 1}, {<<"p2">>, 2}, {<<"p3">>, 3}, {<<"p4">>, 4}],
    {First, Cursor1} = msg_journal_projector:select_partition_batch(Partitions, undefined, 2),
    {Second, Cursor2} = msg_journal_projector:select_partition_batch(Partitions, Cursor1, 2),
    ?assertEqual([<<"p1">>, <<"p2">>], [P || {P, _} <- First]),
    ?assertEqual([<<"p3">>, <<"p4">>], [P || {P, _} <- Second]),
    ?assertEqual(<<"p4">>, Cursor2).

select_partition_batch_wraps_around_test() ->
    Partitions = [{<<"p1">>, 1}, {<<"p2">>, 2}, {<<"p3">>, 3}],
    {Selected, Cursor} = msg_journal_projector:select_partition_batch(Partitions, <<"p3">>, 2),
    ?assertEqual([<<"p1">>, <<"p2">>], [P || {P, _} <- Selected]),
    ?assertEqual(<<"p2">>, Cursor).

retry_delay_starts_at_poll_interval_with_bounded_jitter_test() ->
    {1, Delay} = msg_journal_projector:retry_delay(1000, 30000, 0),
    ?assert(Delay >= 1000),
    ?assert(Delay =< 1250).

retry_delay_exponentially_increases_test() ->
    {2, Delay} = msg_journal_projector:retry_delay(1000, 30000, 1),
    ?assert(Delay >= 2000),
    ?assert(Delay =< 2500).

retry_delay_is_capped_test() ->
    {16, Delay} = msg_journal_projector:retry_delay(1000, 30000, 15),
    ?assert(Delay >= 30000),
    ?assert(Delay =< 30000).

retry_delay_caps_failure_counter_test() ->
    {16, _Delay} = msg_journal_projector:retry_delay(1000, 30000, 100).

wal_nested_page_result_test() ->
    Events = [#{partition_seq => 1}],
    ?assertEqual(
        {ok, Events},
        msg_journal_projector:normalize_page_result({ok, {ok, Events}, node_a})
    ).

legacy_page_result_test() ->
    Events = [#{partition_seq => 2}],
    ?assertEqual(
        {ok, Events},
        msg_journal_projector:normalize_page_result({ok, Events, node_a})
    ).

unexpected_page_result_fails_closed_test() ->
    ?assertMatch(
        {error, {unexpected_journal_page_result, _}},
        msg_journal_projector:normalize_page_result({ok, read_accepted, node_a})
    ).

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
    ?assertMatch(
        {error, {sequence_or_partition_mismatch, 8, _, 9}},
        msg_journal_projector:validate_event_page(<<"conv-1">>, 7, Events)
    ).

page_from_wrong_partition_is_rejected_test() ->
    Events = [#{partition_key => <<"conv-2">>, partition_seq => 7}],
    ?assertMatch(
        {error, {sequence_or_partition_mismatch, 7, <<"conv-2">>, 7}},
        msg_journal_projector:validate_event_page(<<"conv-1">>, 7, Events)
    ).

malformed_event_in_page_is_rejected_test() ->
    ?assertMatch(
        {error, {invalid_event, 7}},
        msg_journal_projector:validate_event_page(<<"conv-1">>, 7, [not_a_map])
    ).

default_projector_consumer_matches_required_consumer_test() ->
    application:unset_env(imboy_journal, required_consumers),
    %% Journal main (4c2c07fd6e) is WAL-only: the engine precondition moved
    %% into the journal itself, the projector only guards required consumers.
    ?assertEqual(
        ok,
        msg_journal_projector:validate_journal_contract(<<"postgres-projector-v1">>)
    ).

required_consumer_is_accepted_test() ->
    ok = application:set_env(imboy_journal, required_consumers, [<<"postgres-projector-v1">>]),
    ?assertEqual(ok, msg_journal_projector:validate_journal_contract(<<"postgres-projector-v1">>)).

unregistered_consumer_is_rejected_test() ->
    ok = application:set_env(imboy_journal, required_consumers, [<<"postgres-projector-v1">>]),
    ?assertEqual(
        {error, {projector_not_required_consumer, <<"other">>}},
        msg_journal_projector:validate_journal_contract(<<"other">>)
    ).

empty_consumer_is_rejected_test() ->
    ?assertEqual(
        {error, invalid_projector_consumer_id},
        msg_journal_projector:validate_journal_contract(<<>>)
    ).

%% A fresh VM keeps Ra's node-global applications and directories isolated.
wal_replay_and_checkpoint_test_() ->
    {timeout, 30, fun() ->
        Dir = filename:join(
            os:getenv("TMPDIR", "/tmp"),
            "imboy-projector-" ++ binary_to_list(binary:encode_hex(crypto:strong_rand_bytes(16)))
        ),
        ok = file:make_dir(Dir),
        try
            pure_mock_fixture:run(fun() -> wal_replay_and_checkpoint(Dir) end)
        after
            file:del_dir_r(Dir)
        end
    end}.

wal_replay_and_checkpoint(Dir) ->
    ok = file:set_cwd(Dir),
    Consumer = <<"postgres-projector-v1">>,
    Partition = <<"c2c:1:2">>,
    ok = application:load(imboy_journal),
    ok = application:set_env(imboy_journal, data_dir, filename:join(Dir, "journal")),
    ok = application:set_env(imboy_journal, storage_engine, wal),
    ok = application:set_env(imboy_journal, required_consumers, [Consumer]),
    {ok, _} = application:ensure_all_started(imboy_journal),
    ok = application:set_env(imboy, projector_consumer_id, Consumer),
    ok = application:set_env(imboy, projector_poll_interval_ms, 60000),
    ok = application:set_env(imboy, projector_max_poll_interval_ms, 60000),
    ok = application:set_env(imboy, projector_callback, msg_journal_projector_test_callback),
    Owner = self(),
    ok = meck:new(msg_journal_projector_test_callback, [no_link]),
    Event = #{
        event_id => <<"alice-1">>,
        idempotency_key => <<"phone-1">>,
        partition_key => Partition,
        schema_version => 1,
        event_type => <<"message.c2c.accepted">>,
        payload => <<0, 255, 127>>
    },
    ExpectedPage = [Event#{partition_seq => 1}],
    {ok, {ok, committed, _, Partition, 1}, _} = imboy_journal:append(Event),
    meck:expect(
        msg_journal_projector_test_callback,
        project_batch,
        fun(C, P, Page) ->
            Owner ! {attempted, C, P, Page},
            {error, pg_unavailable}
        end
    ),
    {ok, Pid1} = msg_journal_projector:start_link(),
    ?assertMatch(
        #{
            projected_batches := 0,
            last_error := {partition_projection, Partition, {projection_failed, pg_unavailable}}
        },
        msg_journal_projector:status()
    ),
    ?assertEqual({attempted, Consumer, Partition, ExpectedPage}, next_projection_attempt()),
    ?assertMatch({ok, {_, 0}, _}, imboy_journal:checkpoint_position(Consumer, Partition)),
    ok = gen_server:stop(Pid1),
    meck:expect(
        msg_journal_projector_test_callback,
        project_batch,
        fun(C, P, Page) ->
            Owner ! {replayed, C, P, Page},
            ok
        end
    ),
    {ok, Pid2} = msg_journal_projector:start_link(),
    ?assertMatch(
        #{projected_batches := 1, last_error := undefined},
        msg_journal_projector:status()
    ),
    ?assertEqual({replayed, Consumer, Partition, ExpectedPage}, next_projection_attempt()),
    {ok, {Position, 1}, _} = imboy_journal:checkpoint_position(Consumer, Partition),
    Pid2 ! poll,
    ?assertMatch(#{projected_batches := 1}, msg_journal_projector:status()),
    %% Completed partitions don't submit an empty read command on every poll.
    ?assertMatch({ok, {Position, 1}, _}, imboy_journal:checkpoint_position(Consumer, Partition)),
    ok = gen_server:stop(Pid2).

checkpoint_requires_exact_machine_ack_test_() ->
    {timeout, 30, fun() -> pure_mock_fixture:run(fun checkpoint_requires_exact_machine_ack/0) end}.

checkpoint_requires_exact_machine_ack() ->
    Consumer = <<"postgres-projector-v1">>,
    Partition = <<"c2c:1:2">>,
    Page = [#{partition_key => Partition, partition_seq => 1}],
    ok = meck:new(imboy_journal, [no_link]),
    %% storage_engine/0 no longer exists on the WAL-only journal facade.
    meck:expect(imboy_journal, list_partitions, 0, {ok, [], node()}),
    meck:expect(imboy_journal, checkpoint_position, 2, {ok, 0}),
    meck:expect(imboy_journal, read_partition_page, 4, {ok, {ok, Page}, node()}),
    ok = application:set_env(imboy_journal, required_consumers, [Consumer]),
    ok = application:set_env(imboy, projector_consumer_id, Consumer),
    ok = application:set_env(imboy, projector_callback, msg_journal_projector_test_callback),
    {ok, Pid} = msg_journal_projector:start_link(),
    lists:foreach(
        fun(MachineReply) ->
            Reply = {ok, MachineReply, node()},
            meck:expect(imboy_journal, checkpoint, 4, Reply),
            ?assertEqual(
                {error, {journal_checkpoint_failed, Reply}},
                msg_journal_projector:run_partition_once(Partition)
            ),
            ?assertMatch(
                #{projected_batches := 0, last_error := {journal_checkpoint, Reply}},
                msg_journal_projector:status()
            )
        end,
        [{error, unknown_consumer}, {ok, checkpointed, 2}]
    ),
    ok = gen_server:stop(Pid).

next_projection_attempt() ->
    receive
        Message -> Message
    after 1000 -> timeout
    end.
