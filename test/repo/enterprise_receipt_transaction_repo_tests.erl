-module(enterprise_receipt_transaction_repo_tests).
-include_lib("eunit/include/eunit.hrl").

transaction_state_distinguishes_pending_from_unknown_test() ->
    Origin = #{epoch => 5, primary => <<"fixture">>, transaction_id => 7},
    meck:new(elib_pg, [non_strict]),
    try
        meck:expect(elib_pg, query, fun(conn, _, [5]) ->
            {ok, [#{<<"primary_identity">> => <<"fixture">>, <<"transaction_id">> => 7}]}
        end),
        ?assertEqual({ok, Origin}, enterprise_receipt_transaction_repo:claim_origin(conn, 5)),
        Replies = [<<"in progress">>, <<"committed">>, <<"aborted">>, null],
        meck:expect(
            elib_pg,
            query,
            [conn, '_', [5, <<"fixture">>, 7]],
            meck:seq([{ok, [#{<<"state">> => State}]} || State <- Replies])
        ),
        lists:foreach(
            fun(Expected) ->
                ?assertEqual(
                    Expected, enterprise_receipt_transaction_repo:transaction_state(conn, Origin)
                )
            end,
            [{ok, in_progress}, {ok, committed}, {ok, rolled_back}, {error, security_gate_closed}]
        ),
        ?assertEqual(
            {error, security_gate_closed},
            enterprise_receipt_transaction_repo:transaction_state(
                conn, Origin#{transaction_id := 5}
            )
        )
    after
        meck:unload(elib_pg)
    end.

committed_expiry_requires_exact_claim_and_visible_proof_test() ->
    Digest = <<5:256>>,
    Claim = #{
        epoch => 5,
        primary => <<"fixture">>,
        transaction_id => 7,
        generation => 10,
        organization_id => 12,
        source_kind => integration_system,
        source_id => 14,
        idempotency_key => <<"request">>,
        digest => Digest
    },
    Params = [
        5,
        <<"fixture">>,
        10,
        7,
        12,
        <<"integration_system">>,
        14,
        <<"request">>,
        binary:encode_hex(Digest, lowercase)
    ],
    meck:new(elib_pg, [non_strict]),
    try
        meck:expect(
            elib_pg,
            query,
            [conn, '_', Params],
            meck:seq([
                {ok, [#{<<"recorded">> => true}]},
                {ok, [#{<<"expires_at_ms">> => null}]},
                {ok, [#{<<"expires_at_ms">> => 123456}]}
            ])
        ),
        ?assertEqual(ok, enterprise_receipt_transaction_repo:record_commit_tx(conn, Claim)),
        ?assertEqual(
            {error, security_gate_closed},
            enterprise_receipt_transaction_repo:committed_expiry(conn, Claim)
        ),
        ?assertEqual(
            {ok, 123456}, enterprise_receipt_transaction_repo:committed_expiry(conn, Claim)
        ),
        ?assertEqual(
            {error, security_gate_closed},
            enterprise_receipt_transaction_repo:committed_expiry(
                conn, maps:remove(generation, Claim)
            )
        )
    after
        meck:unload(elib_pg)
    end.
