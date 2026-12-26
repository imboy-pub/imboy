-module(workspace_journal_departure_logic_tests).
-include_lib("eunit/include/eunit.hrl").

projected_groups_complete_in_one_parent_transaction_test_() ->
    {timeout, 35, fun() ->
        pure_mock_fixture:run(fun projected_groups_complete_in_one_parent_transaction/0)
    end}.

projected_groups_complete_in_one_parent_transaction() ->
    projected_groups_complete([12, 2, 1]).

already_self_revoked_group_still_stages_parent_snapshot_test_() ->
    {timeout, 35, fun() ->
        pure_mock_fixture:run(fun already_self_revoked_group_still_stages_parent_snapshot/0)
    end}.

already_self_revoked_group_still_stages_parent_snapshot() ->
    projected_groups_complete([12, 2, 2, 42]).

projected_groups_complete(SecondTarget) ->
    Token = <<"workspace-departure-27">>,
    Targets = [[11, 1, 3], SecondTarget],
    Plan = #{
        token => Token,
        joined_at => <<"2026-12-11 00:00:00+00">>,
        completed => false,
        targets => Targets
    },
    ParentResult = #{
        workspace_id => 27,
        user_id => 8,
        status => <<"removed">>,
        affected_channels => [],
        affected_groups => []
    },
    Previous = application:get_env(imboy, journal_lease_tenant),
    application:set_env(imboy, journal_lease_tenant, {dedicated, <<"fixture">>}),
    try
        pure_mock_fixture:with_mocks(
            [
                {elib_pg, [
                    {with_tx, 1, fun(F) ->
                        try
                            F(conn)
                        catch
                            throw:{abort_tx, Reason} -> {error, Reason}
                        end
                    end}
                ]},
                {workspace_ds, [
                    {ensure_removal_dependencies_tx, 3, fun(conn, 27, 8) -> ok end},
                    {remove_member_tx, 3, fun(conn, 27, 8) ->
                        self() ! parent_removed,
                        ParentResult
                    end}
                ]},
                {workspace_journal_departure_repo, [
                    {reserve_tx, 4, fun(conn, 27, 8, _) -> {ok, Plan} end},
                    {lock_current_tx, 4, fun(conn, 27, 8, Joined) ->
                        ?assertEqual(maps:get(joined_at, Plan), Joined),
                        {ok, Plan}
                    end},
                    {bind_operation_tx, 2, fun(conn, K) when K =:= Token ->
                        self() ! token_bound,
                        ok
                    end},
                    {complete_tx, 4, fun(conn, 27, 8, _) ->
                        self() ! completed,
                        ok
                    end}
                ]},
                {imboy_journal, [
                    {group_parent_departure_ready, 5, fun(<<"fixture">>, _, _, K, _) when
                        K =:= Token
                    ->
                        {ok, {ok, true}, leader}
                    end}
                ]},
                {group_parent_authority_logic, [
                    {prepare_departure, 7, fun(<<"fixture">>, Group, Epoch, 8, V, K, _) when
                        K =:= Token
                    ->
                        ?assert(Group =:= 11 orelse SecondTarget =:= [12, 2, 1]),
                        {ok, {Group, Epoch, 8, V + 1, Group, 1, K, #{}}}
                    end},
                    {prepare_revoked_departure, 8, fun(<<"fixture">>, 12, 2, 8, 2, 42, K, _) when
                        K =:= Token
                    ->
                        ?assertEqual([12, 2, 2, 42], SecondTarget),
                        {ok, {12, 2, 8, 2, 42, 1, K, #{}}}
                    end},
                    {lock_departure_tx, 2, fun(conn, {Group, _, _, _, _, _, _, _}) ->
                        self() ! {locked, Group},
                        ok
                    end},
                    {stage_departure_tx, 2, fun(conn, {Group, _, _, _, _, _, _, _}) ->
                        self() ! {staged, Group},
                        ok
                    end}
                ]}
            ],
            fun() ->
                ?assertEqual(
                    ParentResult#{affected_groups := [#{group_id => 11}, #{group_id => 12}]},
                    workspace_journal_departure_logic:remove_member(27, 8)
                ),
                lists:foreach(
                    fun(Expected) ->
                        ?assertEqual(
                            Expected,
                            receive
                                Value -> Value
                            after 100 -> missing
                            end
                        )
                    end,
                    [
                        {locked, 11},
                        {locked, 12},
                        token_bound,
                        parent_removed,
                        {staged, 11},
                        {staged, 12},
                        completed
                    ]
                )
            end
        )
    after
        case Previous of
            undefined -> application:unset_env(imboy, journal_lease_tenant);
            {ok, Value} -> application:set_env(imboy, journal_lease_tenant, Value)
        end
    end.

uninitialized_group_prevents_any_child_revocation_test_() ->
    {timeout, 35, fun() ->
        pure_mock_fixture:run(fun uninitialized_group_prevents_any_child_revocation/0)
    end}.

uninitialized_group_prevents_any_child_revocation() ->
    Plan = #{
        token => <<"workspace-departure-27">>,
        completed => false,
        targets => [[11, 1, 3], [12, 2, 1]]
    },
    Previous = application:get_env(imboy, journal_lease_tenant),
    application:set_env(imboy, journal_lease_tenant, {dedicated, <<"fixture">>}),
    try
        pure_mock_fixture:with_mocks(
            [
                {elib_pg, [{with_tx, 1, fun(F) -> F(conn) end}]},
                {workspace_ds, [{ensure_removal_dependencies_tx, 3, fun(conn, 27, 8) -> ok end}]},
                {workspace_journal_departure_repo, [
                    {reserve_tx, 4, fun(conn, 27, 8, _) -> {ok, Plan} end}
                ]},
                {imboy_journal, [
                    {group_parent_departure_ready, 5, fun(<<"fixture">>, Group, _, _, _) ->
                        {ok, {ok, Group =:= 11}, leader}
                    end}
                ]},
                {group_parent_authority_logic, [
                    {prepare_departure, 7, fun(_, _, _, _, _, _, _) ->
                        error(unexpected_partial_revocation)
                    end}
                ]}
            ],
            fun() ->
                ?assertEqual(
                    {error, workspace_journal_departure_pending},
                    workspace_journal_departure_logic:remove_member(27, 8)
                ),
                ?assertEqual(0, meck:num_calls(group_parent_authority_logic, prepare_departure, 7))
            end
        )
    after
        case Previous of
            undefined -> application:unset_env(imboy, journal_lease_tenant);
            {ok, Value} -> application:set_env(imboy, journal_lease_tenant, Value)
        end
    end.
