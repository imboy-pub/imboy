-module(msg_journal_c2g_cutover_repo_tests).
-include_lib("eunit/include/eunit.hrl").

%% The repo only reads the committed fence; classifying it and activating the
%% Journal baseline is covered by msg_journal_c2g_cutover_logic_tests.
committed_fence_reads_the_committed_baseline_row_test_() ->
    {timeout, 35, fun() ->
        pure_mock_fixture:run(fun committed_fence_reads_the_committed_baseline_row/0)
    end}.

committed_fence_reads_the_committed_baseline_row() ->
    pure_mock_fixture:with_mocks(
        [
            {elib_pg, [
                {one, 2, fun(Sql, [19]) ->
                    ?assertNotEqual(
                        nomatch, binary:match(Sql, <<"public.msg_journal_c2g_cutover">>)
                    ),
                    {error, connection_lost}
                end}
            ]}
        ],
        fun() ->
            %% A failed read is returned as-is: the caller must not mistake it
            %% for an unprepared group.
            ?assertEqual(
                {error, connection_lost}, msg_journal_c2g_cutover_repo:committed_fence(19)
            ),
            ?assertEqual(1, meck:num_calls(elib_pg, one, 2))
        end
    ).

decode_baseline_restores_frozen_members_test() ->
    ?assertEqual(
        #{
            101 => #{version => 1, status => active, muted_until_ms => 17},
            102 => #{version => 1, status => active, muted_until_ms => 0}
        },
        msg_journal_c2g_cutover_repo:decode_baseline(
            <<"{\"101\":{\"muted_until_ms\":17},\"102\":{\"muted_until_ms\":0}}">>
        )
    ),
    ?assertEqual(#{}, msg_journal_c2g_cutover_repo:decode_baseline(<<"{}">>)).

decode_baseline_non_object_fails_closed_test() ->
    ?assertError({badmap, []}, msg_journal_c2g_cutover_repo:decode_baseline(<<"[]">>)).
