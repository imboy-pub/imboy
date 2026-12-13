-module(msg_journal_enterprise_external_receipt_tests).
-include_lib("eunit/include/eunit.hrl").

settlement_requires_durable_commit_or_pg_rollback_test() ->
    with_services(fun() ->
        Claim = (scope())#{
            epoch => 5, primary => <<"original">>, transaction_id => 9, generation => 11
        },
        meck:expect(
            enterprise_receipt_transaction_repo,
            committed_expiry,
            [conn, Claim],
            meck:seq([{error, security_gate_closed}, {error, security_gate_closed}, {ok, 1000}])
        ),
        meck:expect(
            enterprise_receipt_transaction_repo,
            transaction_state,
            [conn, Claim],
            meck:seq([{ok, committed}, {ok, rolled_back}])
        ),
        meck:expect(
            imboy_journal,
            settle_external_enterprise_receipt,
            fun(
                <<"tenant">>,
                5,
                #{
                    primary := <<"original">>,
                    generation := 11,
                    transaction_id := 9,
                    outcome := Outcome
                },
                _
            ) ->
                ?assert(Outcome =:= rolled_back orelse Outcome =:= {committed, 1000}),
                {ok, ok, node_a}
            end
        ),
        ?assertEqual(pending, msg_journal_enterprise_external_receipt:settle(conn, Claim, 5000)),
        ?assertEqual([], meck:history(imboy_journal)),
        ?assertEqual(ok, msg_journal_enterprise_external_receipt:settle(conn, Claim, 5000)),
        ?assertEqual(ok, msg_journal_enterprise_external_receipt:settle(conn, Claim, 5000)),
        ?assertEqual(2, length(meck:history(imboy_journal)))
    end).

admission_does_not_adopt_other_primary_or_transaction_test() ->
    with_services(fun() ->
        meck:expect(
            enterprise_receipt_transaction_repo,
            claim_origin,
            fun(conn, 5) -> {ok, #{epoch => 5, primary => <<"original">>, transaction_id => 9}} end
        ),
        meck:expect(enterprise_receipt_transaction_repo, committed_expiry, fun(conn, _) ->
            {error, security_gate_closed}
        end),
        meck:expect(enterprise_receipt_transaction_repo, transaction_state, fun(conn, _) ->
            {error, security_gate_closed}
        end),
        meck:expect(
            enterprise_receipt_transaction_repo,
            authorize_tx,
            fun(conn, #{generation := 11, transaction_id := 9, primary := <<"original">>}) -> ok end
        ),
        meck:expect(
            imboy_journal,
            claim_external_enterprise_receipt,
            [<<"tenant">>, 5, '_', '_'],
            meck:seq([
                {ok, {ok, pending, 11, 9, <<"other">>}, node_a},
                {ok, {ok, pending, 11, 8, <<"original">>}, node_a},
                {ok, {ok, pending, 11, 9, <<"original">>}, node_a}
            ])
        ),
        ?assertEqual(
            {error, receipt_pending},
            msg_journal_enterprise_external_receipt:admit_tx(conn, 5, scope(), 5000)
        ),
        ?assertEqual(
            {error, receipt_pending},
            msg_journal_enterprise_external_receipt:admit_tx(conn, 5, scope(), 5000)
        ),
        ?assertMatch(
            {ok, claimed, #{generation := 11}},
            msg_journal_enterprise_external_receipt:admit_tx(conn, 5, scope(), 5000)
        ),
        ?assertEqual(1, meck:num_calls(enterprise_receipt_transaction_repo, authorize_tx, '_'))
    end).

retry_recovers_committed_prior_claim_as_existing_test() ->
    with_services(fun() ->
        meck:expect(
            enterprise_receipt_transaction_repo,
            claim_origin,
            fun(conn, 5) -> {ok, #{epoch => 5, primary => <<"original">>, transaction_id => 10}} end
        ),
        meck:expect(
            imboy_journal,
            claim_external_enterprise_receipt,
            [<<"tenant">>, 5, '_', '_'],
            meck:seq([
                {ok, {ok, pending, 11, 9, <<"original">>}, node_a},
                {ok, {ok, existing, 12345}, node_a}
            ])
        ),
        meck:expect(
            enterprise_receipt_transaction_repo,
            committed_expiry,
            fun(conn, #{generation := 11, transaction_id := 9}) -> {ok, 12345} end
        ),
        meck:expect(
            imboy_journal,
            settle_external_enterprise_receipt,
            fun(
                <<"tenant">>,
                5,
                #{
                    generation := 11,
                    transaction_id := 9,
                    outcome := {committed, 12345}
                },
                _
            ) ->
                {ok, ok, node_a}
            end
        ),
        ?assertEqual(
            {ok, existing, 12345},
            msg_journal_enterprise_external_receipt:admit_tx(conn, 5, scope(), 5000)
        ),
        ?assertEqual(0, meck:num_calls(enterprise_receipt_transaction_repo, authorize_tx, '_'))
    end).

scope() ->
    #{
        organization_id => 1,
        source_kind => application,
        source_id => 7,
        idempotency_key => <<"key">>,
        digest => <<3:256>>
    }.

with_services(Test) ->
    Saved = application:get_env(imboy, journal_lease_tenant),
    ok = application:set_env(imboy, journal_lease_tenant, {dedicated, <<"tenant">>}),
    meck:new([enterprise_receipt_transaction_repo, imboy_journal], [non_strict]),
    try
        Test()
    after
        meck:unload([enterprise_receipt_transaction_repo, imboy_journal]),
        case Saved of
            undefined -> application:unset_env(imboy, journal_lease_tenant);
            {ok, Original} -> application:set_env(imboy, journal_lease_tenant, Original)
        end
    end.
