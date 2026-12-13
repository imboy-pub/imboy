-module(enterprise_application_directory_revision_tests).
-include_lib("eunit/include/eunit.hrl").

directory_write_marker_requires_authoritative_ra_prepare_test() ->
    Modules = [
        enterprise_internal_signature_repo,
        msg_journal_enterprise_nonce,
        journal_revision_guard,
        elib_pg
    ],
    meck:new(Modules, [non_strict]),
    try
        meck:expect(
            enterprise_internal_signature_repo,
            authority_for_revocation_tx,
            [conn],
            meck:seq([{ok, pg}, {ok, {ra, 7}}, {ok, {ra, 7}}])
        ),
        meck:expect(
            msg_journal_enterprise_nonce,
            check_ready_epoch,
            [7, '_'],
            meck:seq([{error, security_gate_closed}, ok])
        ),
        Key = enterprise_application_directory_revision:key(12),
        meck:expect(
            journal_revision_guard,
            prepare_tx,
            fun(conn, Candidate, Snapshot) when Candidate =:= Key ->
                ?assertEqual({ok, <<"mapping-v1">>}, Snapshot(conn)),
                put(directory_prepared, true),
                8
            end
        ),
        meck:expect(elib_pg, query, fun(conn, _, [<<"12">>]) ->
            ?assertEqual(true, get(directory_prepared)),
            {ok, [#{}]}
        end),
        ?assertEqual(ok, enterprise_application_directory_revision:prepare_tx(conn, 12)),
        ?assertEqual(
            {error, security_gate_closed},
            enterprise_application_directory_revision:prepare_tx(conn, 12)
        ),
        ?assertEqual(ok, enterprise_application_directory_revision:prepare_tx(conn, 12)),
        ?assertEqual(1, meck:num_calls(journal_revision_guard, prepare_tx, '_')),
        ?assertEqual(1, meck:num_calls(elib_pg, query, '_')),
        ?assertNotEqual(Key, enterprise_application_directory_revision:key(13))
    after
        erase(directory_prepared),
        meck:unload(Modules)
    end.

application_target_rechecks_expiry_and_disallows_ambiguous_fallback_test() ->
    Modules = [enterprise_internal_access_repo, journal_revision_guard, elib_pg, elib_tsid],
    meck:new(Modules, [non_strict]),
    Context = #{
        source_kind => application,
        source_id => 7,
        application_id => 7,
        organization_id => 20,
        application_organization_id => null
    },
    try
        meck:expect(enterprise_internal_access_repo, organization_tx, fun(conn, _) ->
            put(application_rows_locked, true),
            ok
        end),
        meck:expect(journal_revision_guard, verified_revision_tx, fun(conn, _, Snapshot) ->
            ?assertEqual(true, get(application_rows_locked)),
            {ok, Value} = Snapshot(conn),
            {ok, 9, Value}
        end),
        meck:expect(elib_tsid, from_binary, fun(<<"org">>) -> {ok, 20} end),
        meck:expect(elib_pg, query, fun
            (conn, _, [7, 20, true]) -> {ok, [#{<<"expiry_ms">> => null}]};
            (conn, _, [7, 20, false]) -> {ok, [#{<<"expiry_ms">> => 4000}]}
        end),
        ?assertEqual(
            {error, organization_boundary_violation},
            enterprise_application_directory_revision:verified_target_tx(conn, Context, undefined)
        ),
        ?assertEqual(
            {ok, 9, 4000, 0},
            enterprise_application_directory_revision:verified_target_tx(conn, Context, <<"org">>)
        ),
        ?assertEqual(
            {ok, 9, null, 0},
            enterprise_application_directory_revision:verified_target_tx(
                conn, Context#{application_organization_id := 20}, undefined
            )
        )
    after
        erase(application_rows_locked),
        meck:unload(Modules)
    end.
