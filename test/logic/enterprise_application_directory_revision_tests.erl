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
