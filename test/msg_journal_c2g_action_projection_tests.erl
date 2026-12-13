-module(msg_journal_c2g_action_projection_tests).
-include_lib("eunit/include/eunit.hrl").

%% The drain verdict is the bound that keeps a read action from wedging the
%% `c2gact:` partition at a held checkpoint. head <= checkpoint proves no
%% committed message event can still materialize the target.
drain_decision_drained_test() ->
    ?assertEqual(drained, msg_journal_c2g_action_projection:drain_decision(0, 0)),
    ?assertEqual(drained, msg_journal_c2g_action_projection:drain_decision(0, 7)),
    ?assertEqual(drained, msg_journal_c2g_action_projection:drain_decision(5, 5)).

%% head > checkpoint: the message lane still owes work, so the target may yet
%% land — the batch must be retried, never skipped.
drain_decision_pending_test() ->
    ?assertEqual(pending, msg_journal_c2g_action_projection:drain_decision(6, 5)),
    ?assertEqual(pending, msg_journal_c2g_action_projection:drain_decision(1, 0)).

%% Undecidable input degrades to the retry, never to the skip: a malformed
%% reading must not be able to drop a live action.
drain_decision_undecidable_test() ->
    ?assertEqual(pending, msg_journal_c2g_action_projection:drain_decision(-1, 0)),
    ?assertEqual(pending, msg_journal_c2g_action_projection:drain_decision(0, -1)),
    ?assertEqual(pending, msg_journal_c2g_action_projection:drain_decision(undefined, 0)),
    ?assertEqual(pending, msg_journal_c2g_action_projection:drain_decision(3, <<"3">>)).

%% Both read-model predicates compare `original.conv_seq < accepted_seq`, and
%% the machine refuses an action before its target is committed, so the fact's
%% witness must be strictly greater than the target's conversation position.
revoke_accepted_seq_is_strictly_after_target_test() ->
    lists:foreach(
        fun(Seq) ->
            Accepted = msg_journal_c2g_action_projection:action_accepted_seq(Seq),
            ?assert(Accepted > Seq),
            ?assert(Accepted > 0)
        end,
        [1, 2, 7, 4096]
    ).

%% Machine version 28 gives the action its own conversation position, and the
%% fact must then carry THAT position: it is the exact acceptance order, and the
%% client's archive replay only applies an edit whose fact sequence equals the
%% action row's `conv_seq`.
edit_accepted_seq_uses_the_action_position_test() ->
    ?assertEqual(9, msg_journal_c2g_action_projection:action_accepted_seq(9, 4)),
    ?assertEqual(4711, msg_journal_c2g_action_projection:action_accepted_seq(4711, 4711)),
    ?assertEqual(9, msg_journal_c2g_action_projection:action_accepted_seq(9, 999)).

%% A pre-v28 action has no position of its own, so the witness falls back to the
%% strictly-greater bound rather than pretending to be the row's sequence.
edit_accepted_seq_falls_back_without_a_position_test() ->
    ?assertEqual(5, msg_journal_c2g_action_projection:action_accepted_seq(undefined, 4)),
    ?assertEqual(5, msg_journal_c2g_action_projection:action_accepted_seq(0, 4)),
    ?assertEqual(5, msg_journal_c2g_action_projection:action_accepted_seq(not_an_integer, 4)).

read_v2_projects_exact_batch_only_after_generation_test() ->
    Modules = [elib_pg, group_repo, msg_journal_enterprise_read_stage, imboy_journal],
    lists:foreach(fun(M) -> meck:new(M, [passthrough, no_link]) end, Modules),
    Group = 71,
    Ids = [<<"first">>, <<"last">>],
    Request = #{
        id => <<"request">>,
        kind => read,
        target => msg_journal_c2g_action:target_event_id(<<"last">>),
        target_msg_id => <<"last">>,
        content => <<>>,
        window_ms => 0,
        read_msg_ids => Ids,
        member_version => 3
    },
    {ok, Event} = imboy_journal_group_auth:action_event(Group, 1, Request, #{actor => 102}),
    #{event_id := WalId, partition_key := Partition} = Event,
    Project = fun(E) -> msg_journal_c2g_action_projection:project(conn, Partition, 1, E) end,
    try
        ok = meck:expect(elib_pg, execute, fun(conn, _, _) -> {ok, 1} end),
        ok = meck:expect(imboy_journal, list_partitions, fun() ->
            {ok, [{<<"c2g:71">>, 10}], leader}
        end),
        ok = meck:expect(elib_pg, query, fun
            (conn, _, [71, Batch]) when Batch =:= Ids -> {ok, [#{<<"found">> => 1}]};
            (conn, _, [_, <<"c2g:71">>]) -> {ok, [#{<<"last_partition_seq">> => 9}]}
        end),
        ?assertThrow(
            {rollback, {c2g_action_target_pending, <<"last">>}}, Project(Event#{conv_seq => 12})
        ),
        ?assertEqual(0, meck:num_calls(msg_journal_enterprise_read_stage, stage_group_read_tx, 6)),
        ok = meck:expect(elib_pg, query, fun
            (conn, _, [71, Batch]) when Batch =:= Ids -> {ok, [#{<<"found">> => 2}]};
            (conn, _, [71, 1, 102, 3]) -> {ok, []}
        end),
        ?assertThrow(
            {rollback, c2g_read_generation_not_projected}, Project(Event#{conv_seq => 12})
        ),
        ?assertEqual(0, meck:num_calls(msg_journal_enterprise_read_stage, stage_group_read_tx, 6)),
        ok = meck:expect(elib_pg, query, fun
            (conn, _, [71, Batch]) when Batch =:= Ids -> {ok, [#{<<"found">> => 2}]};
            (conn, _, [71, 1, 102, 3]) -> {ok, [#{}]}
        end),
        ok = meck:expect(
            msg_journal_enterprise_read_stage,
            stage_group_read_tx,
            fun(conn, Wal, Targets, 71, 102, 12) when Wal =:= WalId, Targets =:= Ids ->
                {error, storage_unavailable}
            end
        ),
        ?assertThrow(
            {rollback, {c2g_read_webhook_stage_failed, storage_unavailable}},
            Project(Event#{conv_seq => 12})
        ),
        ?assertEqual(0, meck:num_calls(group_repo, mark_group_read_tx, 6)),
        ok = meck:expect(
            msg_journal_enterprise_read_stage,
            stage_group_read_tx,
            fun(conn, Wal, Targets, 71, 102, 12) when Wal =:= WalId, Targets =:= Ids -> ok end
        ),
        ok = meck:expect(
            group_repo,
            mark_group_read_tx,
            fun(conn, 102, 71, Targets, 1, 3) when Targets =:= Ids -> {ok, []} end
        ),
        ?assertEqual(ok, Project(Event#{conv_seq => 12})),
        ?assertThrow(
            {rollback, invalid_group_action_event},
            Project(Event#{schema_version := 1, conv_seq => 12})
        )
    after
        lists:foreach(fun meck:unload/1, Modules)
    end.
