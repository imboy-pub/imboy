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
