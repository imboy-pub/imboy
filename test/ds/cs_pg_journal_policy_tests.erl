-module(cs_pg_journal_policy_tests).
-include_lib("eunit/include/eunit.hrl").

-define(KEY, <<"cs-retention:11:22">>).
-define(VALUE, <<1, 77:64, 2:32, 60:32>>).

policy_insert_test_() ->
    [
        ?_test(check_insert(Mode, InsertResult, Expected, Prepares, Reconciles))
     || {Mode, InsertResult, Expected, Prepares, Reconciles} <- [
            {old_schema, ok, ok, 0, 0},
            {unowned, ok, ok, 0, 0},
            {owned, ok, ok, 1, 0},
            {owned, {error, no_row}, {error, no_row}, 1, 1},
            {ra_down, not_called, {error, timeout}, 1, 1}
        ]
    ].

check_insert(Mode, InsertResult, Expected, Prepares, Reconciles) ->
    pure_mock_fixture:run(fun() ->
        pure_mock_fixture:with_mocks(
            [
                {elib_pg, [
                    {with_tx, 1, fun(Work) ->
                        put(in_policy_tx, true),
                        try
                            Work(conn)
                        catch
                            throw:{rollback, _} = Rollback -> Rollback
                        after
                            erase(in_policy_tx)
                        end
                    end},
                    {query, 3, fun(conn, Sql, Args) -> query(Sql, Args, Mode) end}
                ]},
                {journal_revision_repo, [
                    {lock_tx, 2, fun(conn, ?KEY) ->
                        put(workspace_locked, true),
                        ok
                    end}
                ]},
                {journal_revision_guard, [
                    {prepare_tx, 3, fun(conn, ?KEY, Snapshot) ->
                        ?assert(get(in_policy_tx)),
                        ?assert(get(workspace_locked)),
                        ?assertEqual({ok, ?VALUE}, Snapshot(conn)),
                        case Mode of
                            ra_down ->
                                throw({abort_tx, timeout});
                            owned ->
                                put(prepared, true),
                                9
                        end
                    end},
                    {reconcile, 2, fun(?KEY, Snapshot) ->
                        ?assertEqual(undefined, get(in_policy_tx)),
                        ?assertEqual({ok, ?VALUE}, Snapshot(conn)),
                        ok
                    end}
                ]},
                {enterprise_business_facade, [
                    {latest_policy_in, 2, fun(
                        11,
                        #{
                            connection := conn,
                            workspace_id := 22,
                            data_class := <<"enterprise_message">>
                        }
                    ) ->
                        {ok, #{id => 77, version => 2, retention_days => 60}}
                    end}
                ]}
            ],
            fun() ->
                Insert = fun(conn) ->
                    ?assert(get(in_policy_tx)),
                    ?assertEqual(Mode =:= owned, get(policy_marked) =:= true),
                    ?assertNotEqual(not_called, InsertResult),
                    InsertResult
                end,
                ?assertEqual(
                    Expected, cs_pg_journal_policy:with_policy_insert(11, 22, 78, 3, 30, Insert)
                ),
                ?assertEqual(Prepares, meck:num_calls(journal_revision_guard, prepare_tx, 3)),
                ?assertEqual(Reconciles, meck:num_calls(journal_revision_guard, reconcile, 2))
            end
        )
    end).

query(<<"SELECT EXISTS", _/binary>>, [], Mode) ->
    ?assert(get(workspace_locked)),
    {ok, [#{<<"installed">> => Mode =/= old_schema}]};
query(<<"SELECT journal_cs_policy_guarded", _/binary>>, [11, 22], Mode) when Mode =/= old_schema ->
    ?assert(get(workspace_locked)),
    {ok, [#{<<"journal_cs_policy_guarded">> => Mode =/= unowned}]};
query(<<"SELECT set_config", _/binary>>, [<<"11:22:78:3:30">>], owned) ->
    ?assert(get(prepared)),
    put(policy_marked, true),
    {ok, [#{}]}.

pending_policy_blocks_sends_test() ->
    pure_mock_fixture:run(fun() ->
        pure_mock_fixture:with_mocks(
            [
                {journal_revision_guard, [
                    {read_states, 1, fun([?KEY]) -> {ok, #{?KEY => {pending, 10}}} end}
                ]}
            ],
            fun() ->
                ?assertEqual(
                    {error, cs_retention_policy_unavailable},
                    cs_pg_journal_policy:precondition(11, 22)
                )
            end
        )
    end).
