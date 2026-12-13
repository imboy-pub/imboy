-module(cs_pg_journal_response_baseline_tests).
-include_lib("eunit/include/eunit.hrl").

-define(SCOPE, {11, 22, 33}).
-define(KEY, <<"cs-conversation:11:22:33">>).
-define(OWNER, <<"cs-conversation-owner:11:22:33">>).
-define(STAGE, <<"cs-response-enrollment:11:22:33">>).
-define(CUTOVER, <<1:256>>).
-define(PARTITION, <<"fenced:0123456789abcdef0123456789abcdef0123456789abcdef0123456789abcdef">>).

capture_only_authoritative_facts_test_() ->
    [
        ?_test(check(Facts, Tx, Head, Expected, ProgressCalls))
     || {Facts, Tx, Head, Expected, ProgressCalls} <- [
            {
                #{<<"response_measurement_version">> => 0},
                <<"10">>,
                0,
                {ok, #{head => 0, state => measurement_disabled}},
                1
            },
            {
                facts(null, null, null, null),
                <<"10">>,
                0,
                {ok, #{head => 0, state => no_visitor}},
                1
            },
            {
                facts(88, 1000, null, null),
                <<"10">>,
                0,
                {ok, #{head => 0, state => {awaiting_first_human, 88, 1000}}},
                1
            },
            {facts(88, 1000, 89, 1001), <<"10">>, 0, {ok, #{head => 0, state => completed}}, 1},
            {facts(88, 1000, 89, 999), <<"10">>, 0, {error, invalid_cs_response_baseline}, 0},
            {facts(88, null, null, null), <<"10">>, 0, {error, invalid_cs_response_baseline}, 0},
            {
                facts(null, null, null, null),
                <<"11">>,
                0,
                {error, cs_response_transaction_changed},
                0
            },
            {
                facts(null, null, null, null),
                <<"10">>,
                1,
                {error, cs_response_baseline_wal_not_empty},
                1
            },
            {missing, <<"10">>, 0, {error, cs_response_enrolled_session_unavailable}, 0}
        ]
    ].

facts(Visitor, VisitorAt, Human, HumanAt) ->
    #{
        <<"response_measurement_version">> => 1,
        <<"first_visitor_message_id">> => Visitor,
        <<"first_visitor_at">> => VisitorAt,
        <<"first_human_reply_id">> => Human,
        <<"first_human_at">> => HumanAt
    }.

check(Facts, Tx, Head, Expected, ProgressCalls) ->
    fixture(Facts, Tx, Head, normal, fun() ->
        Result = cs_pg_journal_response_baseline:capture_tx(conn, ?SCOPE, 66, 1000),
        case Expected of
            {ok, Baseline} ->
                ?assertMatch(
                    {ok, #{
                        scope := ?SCOPE,
                        cutover_id := ?CUTOVER,
                        frozen_count := 4,
                        session_id := 66,
                        closed_fence := {?KEY, 17, <<1, 0>>},
                        nonce := <<_:256>>,
                        baseline := Baseline
                    }},
                    Result
                );
            _ ->
                ?assertEqual(Expected, Result)
        end,
        ?assertEqual(ProgressCalls, meck:num_calls(imboy_journal, fenced_partition_progress, 3))
    end).

stage_preserves_nonce_under_closed_enrollment_test() ->
    fixture(facts(88, 1000, null, null), <<"10">>, 0, normal, fun() ->
        {ok, #{status := prepared, revision := 20, handoff := Handoff}} =
            cs_pg_journal_response_baseline:prepare_stage_tx(conn, ?SCOPE, 66, 1000),
        #{nonce := Nonce} = Handoff,
        ExpectedValue = <<1, ?CUTOVER/binary, 66:64, Nonce/binary, 1, 88:64, 1000:64>>,
        ?assertEqual(
            {ok, {?STAGE, ExpectedValue}}, cs_pg_journal_response_baseline:stage_fence(Handoff)
        ),
        {ok, {?STAGE, 20, ExpectedValue} = Stage} = cs_pg_journal_response_baseline:reconcile_stage(
            Handoff, 1000
        ),
        ?assertEqual(
            {ok, #{
                cutover_id => ?CUTOVER,
                session_id => 66,
                stage_nonce => Nonce,
                consumer => <<"consumer">>,
                state => {awaiting_first_human, 88, 1000},
                expected_revisions => [{?KEY, 17, <<1, 0>>}, Stage]
            }},
            cs_pg_journal_response_baseline:seed_request(Handoff, Stage)
        ),
        ?assertEqual(
            {error, invalid_cs_response_handoff},
            cs_pg_journal_response_baseline:reconcile_stage(Handoff#{nonce := <<0:256>>}, 1000)
        ),
        put(second_closed_revision, true),
        ?assertEqual(
            {error, cs_response_handoff_mismatch},
            cs_pg_journal_response_baseline:reconcile_tx(conn, Handoff, 1000)
        ),
        ?assertEqual(
            {error, cs_response_handoff_mismatch},
            cs_pg_journal_response_baseline:reconcile_stage(Handoff, 1000)
        )
    end).

stage_does_not_overwrite_pending_test() ->
    fixture(facts(null, null, null, null), <<"10">>, 0, pending, fun() ->
        ?assertEqual(
            {error, {cs_response_stage_pending, 19}},
            cs_pg_journal_response_baseline:prepare_stage_tx(conn, ?SCOPE, 66, 1000)
        ),
        ?assertEqual(0, meck:num_calls(journal_revision_guard, prepare_tx, 3))
    end).

owner_or_inventory_mismatch_stays_closed_test_() ->
    [
        ?_test(
            fixture(facts(null, null, null, null), <<"10">>, 0, Mode, fun() ->
                ?assertEqual(
                    {error, Expected},
                    cs_pg_journal_response_baseline:capture_tx(conn, ?SCOPE, 66, 1000)
                ),
                ?assertEqual(0, meck:num_calls(imboy_journal, fenced_partition_progress, 3))
            end)
        )
     || {Mode, Expected} <- [
            {ra_owned, cs_response_closed_stage_unavailable},
            {inventory_mismatch, cs_response_frozen_inventory_mismatch}
        ]
    ].

fixture(Facts, Tx, Head, Mode, Work) ->
    pure_mock_fixture:run(fun() ->
        pure_mock_fixture:with_mocks(
            [
                {elib_pg, [
                    {with_tx, 1, fun(WorkIn) -> WorkIn(conn) end},
                    {query, 3, fun(conn, Sql, Args) -> query(Sql, Args, Facts, Tx) end}
                ]},
                {msg_journal_cs_conversation_revision, [
                    {lock_tx, 2, fun(conn, ?SCOPE) ->
                        put(locked, true),
                        ok
                    end},
                    {scope_key, 1, fun(?SCOPE) -> ?KEY end}
                ]},
                {journal_revision_repo, [
                    {lock_tx, 2, fun(conn, ?STAGE) ->
                        put(stage_locked, true),
                        ok
                    end}
                ]},
                {journal_revision_guard, [
                    {read_states, 1, fun(Keys) -> states(Keys, Mode) end},
                    {prepare_tx, 3, fun(conn, ?STAGE, Snapshot) ->
                        ?assert(get(stage_locked)),
                        put(stage_callback, Snapshot),
                        20
                    end},
                    {reconcile, 2, fun(?STAGE, Snapshot) ->
                        case get(resolved_stage) of
                            undefined ->
                                {ok, Value} = Snapshot(conn),
                                put(resolved_stage, Value);
                            _ ->
                                ok
                        end,
                        ok
                    end}
                ]},
                {imboy_journal, [
                    {cs_legacy_reservation, 4, fun(<<"tenant">>, ?KEY, status, Timeout) when
                        Timeout > 0
                    ->
                        Count =
                            case Mode of
                                inventory_mismatch -> 3;
                                _ -> 4
                            end,
                        {ok,
                            #{
                                phase => ready,
                                cutover_id => ?CUTOVER,
                                expected_count => Count,
                                reserved_count => Count
                            },
                            leader}
                    end},
                    {fenced_event_partition, 2, fun(<<"tenant">>, ?KEY) -> ?PARTITION end},
                    {fenced_partition_progress, 3, fun(<<"consumer">>, ?PARTITION, Timeout) when
                        Timeout > 0
                    ->
                        ?assert(get(verified_tx)),
                        {ok, #{head => Head, checkpoint => 0}, leader}
                    end}
                ]}
            ],
            fun() ->
                ok = application:set_env(imboy, journal_lease_tenant, {dedicated, <<"tenant">>}),
                ok = application:set_env(imboy, projector_consumer_id, <<"consumer">>),
                Work()
            end
        )
    end).

states([?KEY, ?OWNER], Mode) ->
    Revision =
        case get(second_closed_revision) of
            true -> 18;
            _ -> 17
        end,
    Owner =
        case Mode of
            ra_owned -> {resolved, 1, <<"owned">>};
            _ -> missing
        end,
    {ok, #{?KEY => {resolved, Revision, <<1, 0>>}, ?OWNER => Owner}};
states([?STAGE], pending) ->
    {ok, #{?STAGE => {pending, 19}}};
states([?STAGE], _) ->
    case get(resolved_stage) of
        undefined -> {ok, #{?STAGE => missing}};
        Value -> {ok, #{?STAGE => {resolved, 20, Value}}}
    end.

query(<<"SELECT pg_current_xact_id()", _/binary>>, [], _, _) ->
    {ok, [#{<<"transaction_id">> => <<"10">>, <<"isolation">> => <<"read committed">>}]};
query(<<"SELECT c.journal_cs_enrollment_id", _/binary>> = Sql, [11, 22, 33, 66], Facts, _) ->
    ?assert(get(locked)),
    ?assertNotEqual(nomatch, binary:match(Sql, <<"NOT c.journal_cs_owned">>)),
    ?assertNotEqual(nomatch, binary:match(Sql, <<"FOR UPDATE OF c,s NOWAIT">>)),
    case Facts of
        missing ->
            {ok, []};
        _ ->
            {ok, [
                Facts#{
                    <<"cutover_id">> => ?CUTOVER, <<"frozen_count">> => 4, <<"session_id">> => 66
                }
            ]}
    end;
query(<<"SELECT pg_current_xact_id_if_assigned", _/binary>>, [], _, Tx) ->
    put(verified_tx, true),
    {ok, [#{<<"transaction_id">> => Tx}]}.
