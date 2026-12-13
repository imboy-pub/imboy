-module(cs_pg_journal_workspace_tests).
-include_lib("eunit/include/eunit.hrl").

-define(KEY, <<"cs-workspace:11:22">>).

prepare_change_test_() ->
    [
        ?_test(check_transition(Mode, Seen, Target, Calls))
     || {Mode, Seen, Target, Calls} <- [
            {old_schema, <<"active">>, <<"archived">>, 0},
            {unowned, <<"active">>, <<"archived">>, 0},
            {owned, <<"active">>, <<"archived">>, 1},
            {owned, <<"archived">>, <<"active">>, 1},
            {owned, <<"archived">>, <<"archived">>, 0}
        ]
    ].

check_transition(Mode, Seen, Target, Calls) ->
    pure_mock_fixture:run(fun() ->
        pure_mock_fixture:with_mocks(
            [
                {elib_pg, [
                    {query, 3, fun(conn, Sql, Args) -> query(Sql, Args, Mode, Seen, Target) end}
                ]},
                {journal_revision_guard, [
                    {prepare_tx, 3, fun(conn, ?KEY, Snapshot) ->
                        ?assert(get(workspace_locked)),
                        ?assertEqual({ok, Seen}, Snapshot(conn)),
                        put(prepared, true),
                        10
                    end}
                ]}
            ],
            fun() ->
                ?assertEqual(ok, cs_pg_journal_workspace:prepare_change_tx(conn, 22, Target)),
                ?assertEqual(Calls, meck:num_calls(journal_revision_guard, prepare_tx, 3)),
                ?assertEqual(Calls =:= 1, get(marked) =:= true)
            end
        )
    end).

query(
    <<"SELECT EXISTS (SELECT 1 FROM pg_catalog.pg_attribute WHERE attrelid=to_regclass(",
        _/binary>>,
    [],
    _,
    _,
    _
) ->
    {ok, [#{<<"installed">> => false}]};
query(<<"SELECT EXISTS", _/binary>>, [], Mode, _, _) ->
    {ok, [#{<<"installed">> => Mode =/= old_schema}]};
query(<<"SELECT w.organization_id", _/binary>>, [22], Mode, Seen, _) ->
    put(workspace_locked, true),
    {ok, [#{<<"organization_id">> => 11, <<"status">> => Seen, <<"guarded">> => Mode =:= owned}]};
query(<<"SELECT status", _/binary>>, [11, 22], owned, Seen, _) ->
    {ok, [#{<<"status">> => Seen}]};
query(<<"SELECT set_config", _/binary>>, [<<"11:22:", Actual/binary>>], owned, _, Target) when
    Actual =:= Target
->
    ?assert(get(prepared)),
    put(marked, true),
    {ok, [#{}]}.

data_plane_pending_does_not_reconcile_test() ->
    pure_mock_fixture:run(fun() ->
        pure_mock_fixture:with_mocks(
            [
                {journal_revision_guard, [
                    {read_states, 1, fun([?KEY]) -> {ok, #{?KEY => {pending, 10}}} end}
                ]}
            ],
            fun() ->
                ?assertEqual(
                    {error, cs_workspace_status_unavailable},
                    cs_pg_journal_workspace:precondition(11, 22)
                ),
                ?assertEqual(0, meck:num_calls(elib_pg, query, 2)),
                ?assertEqual(0, meck:num_calls(elib_pg, query, 3))
            end
        )
    end).

archive_rollback_reconciles_outside_transaction_test() ->
    pure_mock_fixture:run(fun() ->
        pure_mock_fixture:with_mocks(
            [
                {elib_pg, [
                    {with_tx, 1, fun(_Work) ->
                        put(rollback_done, true),
                        {rollback, duplicate_test_conflict}
                    end},
                    {query, 2, fun(<<"SELECT organization_id", _/binary>>, [22]) ->
                        ?assert(get(rollback_done)),
                        {ok, [#{<<"organization_id">> => 11}]}
                    end}
                ]},
                {journal_revision_guard, [
                    {read_states, 1, fun([?KEY]) -> {ok, #{?KEY => {pending, 11}}} end},
                    {reconcile, 2, fun(?KEY, Snapshot) when is_function(Snapshot, 1) ->
                        ?assert(get(rollback_done)),
                        ok
                    end}
                ]}
            ],
            fun() ->
                ?assertEqual(
                    {rollback, duplicate_test_conflict},
                    workspace_journal_lifecycle:change(22, archive, fun(_) ->
                        error(unexpected_mutation)
                    end)
                ),
                ?assertEqual(1, meck:num_calls(journal_revision_guard, reconcile, 2))
            end
        )
    end).

tracked_outer_transaction_recovery_test_() ->
    [
        ?_test(check_tracked_outer_rollback(Mode, Expected, Keys))
     || {Mode, Expected, Keys} <- [
            {admin_abort, {error, audit_failed}, [
                <<"cs-workspace:11:22">>, <<"cs-workspace:12:23">>
            ]},
            {app_rollback, {rollback, {internal_error_code, <<"audit_failed">>}}, [
                <<"cs-workspace:11:22">>, <<"cs-workspace:12:23">>
            ]},
            {unknown_commit, {error, {commit_not_confirmed, connection_lost}}, []},
            {after_commit, {error, {after_commit_failed, ok, [fixture]}}, []}
        ]
    ].

check_tracked_outer_rollback(Mode, Expected, Keys) ->
    pure_mock_fixture:run(fun() ->
        pure_mock_fixture:with_mocks(
            [
                {elib_pg, [
                    {with_tx, 1, fun(Work) ->
                        put(in_tx, true),
                        try Work(conn) of
                            ok when Mode =:= after_commit ->
                                {error, {after_commit_failed, ok, [fixture]}};
                            ok ->
                                {error, {commit_not_confirmed, connection_lost}}
                        catch
                            throw:{abort_tx, Reason} -> {error, Reason};
                            throw:{rollback, Reason} -> {rollback, Reason}
                        after
                            erase(in_tx)
                        end
                    end},
                    {query, 3, fun(conn, Sql, Args) -> tracked_query(Sql, Args) end}
                ]},
                {journal_revision_guard, [
                    {prepare_tx, 3, fun(conn, Key, _) when
                        Key =:= <<"cs-workspace:11:22">>;
                        Key =:= <<"cs-workspace:12:23">>
                    ->
                        ?assert(get(in_tx)),
                        15
                    end},
                    {read_states, 1, fun([Key]) -> {ok, #{Key => {pending, 15}}} end},
                    {reconcile, 2, fun(Key, _Snapshot) ->
                        ?assertEqual(undefined, get(in_tx)),
                        put(recovered, [Key | get(recovered)]),
                        {error, ra_unavailable}
                    end}
                ]}
            ],
            fun() ->
                put(recovered, []),
                Tx = fun(conn) ->
                    lists:foreach(
                        fun(Workspace) ->
                            ok = cs_pg_journal_workspace:prepare_change_tx(
                                conn, Workspace, <<"archived">>
                            )
                        end,
                        [22, 23, 22, 24]
                    ),
                    case Mode of
                        admin_abort ->
                            throw({abort_tx, audit_failed});
                        app_rollback ->
                            throw({rollback, {internal_error_code, <<"audit_failed">>}});
                        _ ->
                            ok
                    end
                end,
                ?assertEqual(Expected, cs_pg_journal_workspace:with_change_tx(Tx)),
                ?assertEqual(Keys, lists:reverse(get(recovered))),
                ?assertEqual(undefined, get(cs_journal_workspace_rollback_context))
            end
        )
    end).

tracked_query(
    <<"SELECT EXISTS (SELECT 1 FROM pg_catalog.pg_attribute WHERE attrelid=to_regclass(",
        _/binary>>,
    []
) ->
    {ok, [#{<<"installed">> => false}]};
tracked_query(<<"SELECT EXISTS", _/binary>>, []) ->
    {ok, [#{<<"installed">> => true}]};
tracked_query(<<"SELECT w.organization_id", _/binary>>, [Workspace]) ->
    Org =
        case Workspace of
            22 -> 11;
            23 -> 12;
            24 -> 13
        end,
    {ok, [
        #{
            <<"organization_id">> => Org,
            <<"status">> => <<"active">>,
            <<"guarded">> => Workspace =/= 24
        }
    ]};
tracked_query(<<"SELECT set_config", _/binary>>, [Scope]) ->
    ?assert(lists:member(Scope, [<<"11:22:archived">>, <<"12:23:archived">>])),
    {ok, [#{}]}.

widget_default_tracked_rollback_test() ->
    pure_mock_fixture:run(fun() ->
        WidgetKey = <<"cs-widget-default-workspace:11">>,
        pure_mock_fixture:with_mocks(
            [
                {elib_pg, [
                    {with_tx, 1, fun(Work) ->
                        put(in_widget_tx, true),
                        try
                            Work(conn)
                        catch
                            throw:{abort_tx, Reason} -> {error, Reason}
                        after
                            erase(in_widget_tx)
                        end
                    end},
                    {query, 3, fun
                        (
                            conn,
                            <<"SELECT EXISTS (SELECT 1 FROM pg_catalog.pg_attribute", _/binary>>,
                            []
                        ) ->
                            {ok, [#{<<"installed">> => true}]};
                        (conn, <<"SELECT w.organization_id", _/binary>>, [22]) ->
                            {ok, [
                                #{
                                    <<"organization_id">> => 11,
                                    <<"status">> => <<"active">>,
                                    <<"guarded">> => false
                                }
                            ]};
                        (
                            conn,
                            <<"SELECT EXISTS (SELECT 1 FROM public.customer_service_widget_installation",
                                _/binary>>,
                            [11]
                        ) ->
                            {ok, [#{<<"owned">> => true}]};
                        (conn, <<"SELECT min(id)", _/binary>>, [11]) ->
                            {ok, [#{<<"workspace">> => 22}]};
                        (
                            conn,
                            <<"SELECT set_config", _/binary>>,
                            [<<"imboy.cs_widget_default_prepared_11">>]
                        ) ->
                            ?assert(get(widget_prepared)),
                            {ok, [#{}]}
                    end}
                ]},
                {journal_revision_repo, [
                    {lock_tx, 2, fun(conn, Key) ->
                        ?assertEqual(WidgetKey, Key),
                        ok
                    end}
                ]},
                {journal_revision_guard, [
                    {prepare_tx, 3, fun(conn, Key, Snapshot) ->
                        ?assertEqual(WidgetKey, Key),
                        ?assert(get(in_widget_tx)),
                        ?assertEqual({ok, cs_pg_journal_widget_default:value(22)}, Snapshot(conn)),
                        put(widget_prepared, true),
                        2
                    end},
                    {reconcile, 2, fun(Key, _Snapshot) ->
                        ?assertEqual(WidgetKey, Key),
                        ?assertEqual(undefined, get(in_widget_tx)),
                        ok
                    end}
                ]}
            ],
            fun() ->
                Result = cs_pg_journal_workspace:with_change_tx(fun(Conn) ->
                    ok = cs_pg_journal_workspace:prepare_change_tx(Conn, 22, <<"archived">>),
                    throw({abort_tx, widget_after_prepare_failure})
                end),
                ?assertEqual({error, widget_after_prepare_failure}, Result),
                ?assertEqual(1, meck:num_calls(journal_revision_guard, prepare_tx, 3)),
                ?assertEqual(1, meck:num_calls(journal_revision_guard, reconcile, 2))
            end
        )
    end).
