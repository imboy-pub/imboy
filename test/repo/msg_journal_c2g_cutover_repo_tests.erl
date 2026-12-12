-module(msg_journal_c2g_cutover_repo_tests).
-include_lib("eunit/include/eunit.hrl").

activate_reads_committed_fence_test() ->
    pure_mock_fixture:run(fun() ->
        Mapping = #{partition_key => <<"c2g:19">>, conv_start_seq => 43},
        TestPid = self(),
        with_activation(
            {ok, #{
                <<"cutover_epoch">> => 2,
                <<"pg_high_water_seq">> => 42,
                <<"member_baseline">> => <<"{\"101\":{\"muted_until_ms\":17}}">>
            }},
            fun(
                19,
                <<"tenant">>,
                2,
                42,
                #{101 := #{version := 1, status := active, muted_until_ms := 17}},
                5000
            ) ->
                TestPid ! activated,
                {ok, {ok, Mapping}, leader}
            end,
            fun() ->
                ?assertEqual({ok, Mapping}, msg_journal_c2g_cutover_repo:activate(19, 2, 5000)),
                receive
                    activated -> ok
                after 1000 -> ?assert(false)
                end
            end
        )
    end).

activate_rejects_missing_or_mismatched_fence_test() ->
    pure_mock_fixture:run(fun() ->
        lists:foreach(
            fun({Row, Expected}) ->
                with_activation(
                    {ok, Row},
                    fun(_, _, _, _, _, _) -> error(unexpected_activation) end,
                    fun() ->
                        ?assertEqual(
                            {error, Expected}, msg_journal_c2g_cutover_repo:activate(19, 2, 5000)
                        )
                    end
                )
            end,
            [{#{}, group_cutover_not_prepared}, {#{<<"cutover_epoch">> => 1}, cutover_epoch_conflict}]
        )
    end).

with_activation(ReadResult, Activate, Test) ->
    pure_mock_fixture:with_mocks(
        [
            {imboy_app, [{journal_enabled, 0, fun() -> true end}]},
            {elib_pg, [{one, 2, fun(_Sql, [19]) -> ReadResult end}]},
            {imboy_journal, [{activate_group_baseline, 6, Activate}]}
        ],
        fun() ->
            application:set_env(imboy, journal_lease_tenant, {dedicated, <<"tenant">>}),
            Test()
        end
    ).
