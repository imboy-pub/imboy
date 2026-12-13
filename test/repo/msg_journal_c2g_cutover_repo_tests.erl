-module(msg_journal_c2g_cutover_repo_tests).
-include_lib("eunit/include/eunit.hrl").

activate_reads_committed_fence_test() ->
    Mapping = #{partition_key => <<"c2g:19">>, conv_start_seq => 43},
    TestPid = self(),
    with_activation(
        {ok, #{
            <<"personal_scope">> => true,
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
            ?assertEqual(1, meck:num_calls(imboy_journal, record_personal_group_scope, 4)),
            ?assertEqual(1, meck:num_calls(imboy_journal, bind_group_moderation_roles, 5)),
            receive
                activated -> ok
            after 1000 -> ?assert(false)
            end
        end
    ).

activate_does_not_register_workspace_scope_test() ->
    Mapping = #{partition_key => <<"c2g:19">>},
    with_activation(
        {ok, #{
            <<"personal_scope">> => false,
            <<"cutover_epoch">> => 2,
            <<"pg_high_water_seq">> => 42,
            <<"member_baseline">> => <<"{\"101\":{\"muted_until_ms\":17}}">>
        }},
        fun(19, <<"tenant">>, 2, 42, _, 5000) -> {ok, {ok, Mapping}, leader} end,
        fun() ->
            ?assertEqual({ok, Mapping}, msg_journal_c2g_cutover_repo:activate(19, 2, 5000)),
            ?assertEqual(0, meck:num_calls(imboy_journal, record_personal_group_scope, 4)),
            ?assertEqual(0, meck:num_calls(imboy_journal, bind_group_moderation_roles, 5))
        end
    ).

activate_rejects_missing_or_mismatched_fence_test() ->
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
    ).

with_activation(ReadResult, Activate, Test) ->
    pure_mock_fixture:with_mocks(
        [
            {imboy_app, [{journal_enabled, 0, fun() -> true end}]},
            {elib_pg, [
                {one, 2, fun(_Sql, [19]) -> ReadResult end},
                {query, 2, fun(_, [19, 2]) ->
                    {ok, [#{<<"user_id">> => 101, <<"role">> => 4, <<"version">> => 1}]}
                end}
            ]},
            {imboy_journal, [
                {activate_group_baseline, 6, Activate},
                {record_personal_group_scope, 4, fun(<<"tenant">>, 19, 2, 5000) ->
                    {ok, ok, leader}
                end},
                {bind_group_moderation_roles, 5, fun(<<"tenant">>, 19, 2, #{101 := {1, 5}}, 5000) ->
                    {ok, ok, leader}
                end}
            ]}
        ],
        fun() ->
            application:set_env(imboy, journal_lease_tenant, {dedicated, <<"tenant">>}),
            Test()
        end
    ).
