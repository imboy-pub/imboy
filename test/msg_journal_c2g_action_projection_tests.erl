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
