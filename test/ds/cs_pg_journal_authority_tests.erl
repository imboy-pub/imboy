-module(cs_pg_journal_authority_tests).
-include_lib("eunit/include/eunit.hrl").

-define(SCOPE, {11, 22, 33}).
-define(KEY, <<"cs-conversation:11:22:33">>).
-define(PARTITION, <<"fenced:0123456789abcdef0123456789abcdef0123456789abcdef0123456789abcdef">>).

prepare_session_test_() ->
    [
        ?_test(check(Owned, Result, Expected, PrepareCalls, MarkerCalls))
     || {Owned, Result, Expected, PrepareCalls, MarkerCalls} <- [
            {before_migration, unused, ok, 0, 0},
            {bad_catalog, unused, {rollback, {error, cs_journal_ownership_unavailable}}, 0, 0},
            {false, unused, ok, 0, 0},
            {missing, unused, {rollback, {error, cs_journal_ownership_unavailable}}, 0, 0},
            {true, caught_up, ok, 1, 1},
            {true, lag, {rollback, {cs_journal_barrier, ?SCOPE, {cs_journal_projection_lag, 4, 3}}},
                1, 0},
            {true, unknown_consumer,
                {rollback,
                    {cs_journal_barrier, ?SCOPE,
                        {cs_journal_projection_unavailable, unknown_consumer}}},
                1, 0},
            {true, malformed,
                {rollback,
                    {cs_journal_barrier, ?SCOPE,
                        {cs_journal_projection_unavailable, invalid_progress_reply}}},
                1, 0},
            {true, timeout,
                {rollback,
                    {cs_journal_change, ?SCOPE,
                        {return, {error, {cs_journal_authority_unavailable, timeout}}}}},
                1, 0}
        ]
    ].

check(Owned, Result, Expected, PrepareCalls, MarkerCalls) ->
    pure_mock_fixture:run(fun() ->
        with_config(fun() ->
            Conn = self(),
            pure_mock_fixture:with_mocks(
                [
                    {elib_pg, [
                        {query, 3, fun(C, Sql, Params) when C =:= Conn ->
                            query(Sql, Params, Owned)
                        end}
                    ]},
                    {msg_journal_cs_conversation_revision, [
                        {lock_tx, 2, fun(C, ?SCOPE) when C =:= Conn ->
                            put(cs_authority_locked, true),
                            ok
                        end},
                        {prepare_tx, 3, fun(C, ?SCOPE, Snapshot) when C =:= Conn ->
                            ?assert(get(cs_authority_locked)),
                            ?assertEqual({ok, {active, 55, 66}}, Snapshot(Conn, ?SCOPE)),
                            case Result of
                                timeout ->
                                    throw({abort_tx, timeout});
                                _ ->
                                    put(cs_authority_prepared, true),
                                    9
                            end
                        end},
                        {scope_key, 1, fun(?SCOPE) -> ?KEY end}
                    ]},
                    {imboy_journal, [
                        {fenced_event_partition, 2, fun(<<"tenant">>, ?KEY) -> ?PARTITION end},
                        {fenced_partition_progress, 3, fun(<<"consumer">>, ?PARTITION, _) ->
                            ?assert(get(cs_authority_prepared)),
                            ?assertEqual(undefined, get(cs_authority_marked)),
                            reply(Result)
                        end}
                    ]}
                ],
                fun() ->
                    Actual =
                        try
                            cs_pg_journal_authority:with_session_change_tx(
                                Conn, 11, 22, 44, fun() -> ok end
                            )
                        catch
                            throw:{rollback, _} = Error -> Error
                        end,
                    ?assertEqual(Expected, Actual),
                    ?assertEqual(
                        PrepareCalls,
                        meck:num_calls(msg_journal_cs_conversation_revision, prepare_tx, 3)
                    ),
                    ?assertEqual(
                        MarkerCalls,
                        case get(cs_authority_marked) of
                            true -> 1;
                            _ -> 0
                        end
                    )
                end
            )
        end)
    end).

with_config(Run) ->
    OldTenant = application:get_env(imboy, journal_lease_tenant),
    OldConsumer = application:get_env(imboy, projector_consumer_id),
    application:set_env(imboy, journal_lease_tenant, {dedicated, <<"tenant">>}),
    application:set_env(imboy, projector_consumer_id, <<"consumer">>),
    try
        Run()
    after
        restore(journal_lease_tenant, OldTenant),
        restore(projector_consumer_id, OldConsumer)
    end.

restore(Key, {ok, Value}) -> application:set_env(imboy, Key, Value);
restore(Key, undefined) -> application:unset_env(imboy, Key).

reply(caught_up) -> {ok, #{head => 4, checkpoint => 4}, leader};
reply(lag) -> {ok, #{head => 4, checkpoint => 3}, leader};
reply(unknown_consumer) -> {ok, {error, unknown_consumer}, leader};
reply(malformed) -> {ok, #{head => 3, checkpoint => 4}, leader}.

barrier_rollback_reconciles_test_() ->
    [
        ?_test(
            pure_mock_fixture:run(fun() ->
                pure_mock_fixture:with_mocks(
                    [
                        {msg_journal_cs_conversation_revision, [
                            {reconcile, 2, fun(?SCOPE, Snapshot) when is_function(Snapshot, 2) ->
                                Reconciled
                            end}
                        ]}
                    ],
                    fun() ->
                        Failure = {cs_journal_projection_lag, 4, 3},
                        ?assertEqual(
                            Expected,
                            cs_pg_journal_authority:finish_change(
                                {rollback, {cs_journal_barrier, ?SCOPE, Failure}}
                            )
                        ),
                        ?assertEqual(
                            1, meck:num_calls(msg_journal_cs_conversation_revision, reconcile, 2)
                        ),
                        ?assertEqual(503, cs_http:status(element(2, Expected)))
                    end
                )
            end)
        )
     || {Reconciled, Expected} <- [
            {ok, {error, {cs_journal_projection_lag, 4, 3}}},
            {{error, timeout}, {error, {cs_journal_authority_unavailable, timeout}}}
        ]
    ].

close_failure_releases_transaction_before_reconciling_test_() ->
    [
        ?_test(check_close_failure(Progress, Calls, Expected))
     || {Progress, Calls, Expected} <- [
            {lag, 0, {error, {cs_journal_projection_lag, 4, 3}}},
            {caught_up, 1, {error, conflict}}
        ]
    ].

check_close_failure(Progress, ExpectedCalls, Expected) ->
    pure_mock_fixture:run(fun() ->
        pure_mock_fixture:with_mocks(
            [
                {elib_pg, [
                    {with_tx, 1, fun(Work) ->
                        put(cs_in_tx, true),
                        try
                            Work(self())
                        catch
                            throw:{rollback, _} = Rollback -> Rollback
                        after
                            erase(cs_in_tx)
                        end
                    end},
                    {query, 3, fun(_, Sql, Params) -> query(Sql, Params, true) end},
                    {execute, 3, fun(_, <<"UPDATE customer_service_session", _/binary>>, _) ->
                        ?assert(get(cs_in_tx)),
                        ?assert(get(cs_authority_marked)),
                        {ok, 0}
                    end}
                ]},
                {msg_journal_cs_conversation_revision, [
                    {scope_key, 1, fun(?SCOPE) -> ?KEY end},
                    {lock_tx, 2, fun(_, ?SCOPE) ->
                        put(cs_authority_locked, true),
                        ok
                    end},
                    {prepare_tx, 3, fun(_, ?SCOPE, _) ->
                        ?assert(get(cs_in_tx)),
                        put(cs_authority_prepared, true),
                        9
                    end},
                    {reconcile, 2, fun(?SCOPE, _) ->
                        ?assertEqual(undefined, get(cs_in_tx)),
                        ok
                    end}
                ]},
                {imboy_journal, [
                    {fenced_event_partition, 2, fun(<<"tenant">>, ?KEY) -> ?PARTITION end},
                    {fenced_partition_progress, 3, fun(<<"consumer">>, ?PARTITION, _) ->
                        reply(Progress)
                    end}
                ]}
            ],
            fun() ->
                with_config(fun() ->
                    ?assertEqual(
                        Expected,
                        cs_pg_session:close_session(11, 22, 44, undefined, 1, 1, #{})
                    ),
                    ?assertEqual(ExpectedCalls, meck:num_calls(elib_pg, execute, 3)),
                    ?assertEqual(
                        1, meck:num_calls(msg_journal_cs_conversation_revision, reconcile, 2)
                    )
                end)
            end
        )
    end).

query(<<"SELECT contact_id,status,", _/binary>>, [11, 22, 33, 44], true) ->
    {ok, [#{<<"widget_owned">> => false}]};
query(<<"SELECT conversation_id", _/binary>>, [11, 22, 44], _) ->
    {ok, [#{<<"conversation_id">> => 33}]};
query(<<"SELECT EXISTS", _/binary>>, [], Owned) ->
    ?assert(get(cs_authority_locked)),
    case Owned of
        before_migration -> {ok, [#{<<"installed">> => false}]};
        bad_catalog -> {ok, []};
        _ -> {ok, [#{<<"installed">> => true}]}
    end;
query(<<"SELECT journal_cs_owned", _/binary>>, [11, 22, 33], Owned) when
    Owned =/= before_migration, Owned =/= bad_catalog
->
    ?assert(get(cs_authority_locked)),
    case Owned of
        missing -> {ok, []};
        _ -> {ok, [#{<<"journal_cs_owned">> => Owned}]}
    end;
query(<<"SELECT a.user_id", _/binary>>, [11, 22, 33], true) ->
    {ok, [#{<<"actor">> => 55, <<"identity">> => 66}]};
query(<<"SELECT set_config", _/binary>>, [<<"11:22:33">>], true) ->
    ?assert(get(cs_authority_prepared)),
    put(cs_authority_marked, true),
    {ok, [#{}]}.

widget_prepare_precedes_human_projection_barrier_test() ->
    pure_mock_fixture:run(fun() ->
        with_config(fun() ->
            Conn = self(),
            WidgetKey = <<"cs-widget-session:44">>,
            Scope = ?SCOPE,
            pure_mock_fixture:with_mocks(
                [
                    {elib_pg, [
                        {query, 3, fun(C, Sql, Params) when C =:= Conn ->
                            case {Sql, Params} of
                                {<<"SELECT contact_id,status,", _/binary>>, [11, 22, 33, 44]} ->
                                    {ok, [
                                        #{
                                            <<"widget_owned">> => true,
                                            <<"contact_id">> => 88,
                                            <<"status">> => <<"active">>
                                        }
                                    ]};
                                {<<"SELECT set_config('imboy.cs_widget_session", _/binary>>, [
                                    <<"11:22:33:44">>
                                ]} ->
                                    ?assert(get(widget_prepared)),
                                    {ok, [#{}]};
                                _ ->
                                    query(Sql, Params, true)
                            end
                        end}
                    ]},
                    {journal_revision_guard, [
                        {prepare_tx, 3, fun(C, K, Snapshot) ->
                            ?assertEqual(WidgetKey, K),
                            ?assertEqual(
                                {ok,
                                    msg_journal_cs_widget_authority:session_value(
                                        11,
                                        22,
                                        33,
                                        #{contact_id => 88, status => active}
                                    )},
                                Snapshot(C)
                            ),
                            put(widget_prepared, true),
                            17
                        end},
                        {reconcile, 2, fun(K, _) ->
                            ?assertEqual(WidgetKey, K),
                            ?assert(get(transaction_finished)),
                            put(widget_reconciled, true),
                            ok
                        end}
                    ]},
                    {msg_journal_cs_conversation_revision, [
                        {lock_tx, 2, fun(C, S) when C =:= Conn, S =:= Scope ->
                            put(cs_authority_locked, true),
                            ok
                        end},
                        {prepare_tx, 3, fun(C, S, _) when C =:= Conn, S =:= Scope ->
                            ?assert(get(widget_prepared)),
                            18
                        end},
                        {scope_key, 1, fun(S) when S =:= Scope -> ?KEY end},
                        {reconcile, 2, fun(S, _) when S =:= Scope ->
                            ?assert(get(transaction_finished)),
                            ?assert(get(widget_reconciled)),
                            ok
                        end}
                    ]},
                    {imboy_journal, [
                        {fenced_event_partition, 2, fun(<<"tenant">>, ?KEY) -> ?PARTITION end},
                        {fenced_partition_progress, 3, fun(<<"consumer">>, ?PARTITION, _) ->
                            ?assert(get(widget_prepared)),
                            reply(lag)
                        end}
                    ]}
                ],
                fun() ->
                    Change = fun() -> error(widget_barrier_failed_to_prevent_mutation) end,
                    Rollback =
                        try
                            cs_pg_journal_authority:with_session_change_tx(Conn, 11, 22, 44, Change)
                        catch
                            throw:{rollback, _} = Error -> Error
                        end,
                    put(transaction_finished, true),
                    ?assertEqual(
                        {error, {cs_journal_projection_lag, 4, 3}},
                        cs_pg_journal_authority:finish_change(Rollback)
                    ),
                    ?assertEqual(1, meck:num_calls(journal_revision_guard, reconcile, 2))
                end
            )
        end)
    end).
