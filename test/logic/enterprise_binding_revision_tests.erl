-module(enterprise_binding_revision_tests).
-include_lib("eunit/include/eunit.hrl").

organization_and_expiry_are_bound_to_scoped_key_test() ->
    Alias = <<"org-alias">>,
    Key = enterprise_binding_revision:key(7, Alias),
    ?assertNotEqual(Key, enterprise_binding_revision:key(8, Alias)),
    ?assertNotEqual(Key, enterprise_binding_revision:key(7, <<"other">>)),
    Expiry = erlang:system_time(millisecond) + 60000,
    meck:new([elib_pg, journal_revision_guard], [non_strict]),
    try
        meck:expect(elib_pg, query, fun(conn, _, [7, AliasArg]) when AliasArg =:= Alias ->
            {ok, [#{<<"organization_id">> => 20, <<"expiry_ms">> => Expiry}]}
        end),
        meck:expect(
            journal_revision_guard,
            verified_revision_tx,
            fun(conn, Arg, Snapshot) when Arg =:= Key ->
                {ok, Value} = Snapshot(conn),
                {ok, 9, Value}
            end
        ),
        ?assertEqual(
            {ok, {Key, 9, <<1, 20:64, Expiry:64>>}, 20, Expiry},
            enterprise_binding_revision:verified_tx(conn, 7, Alias)
        ),
        meck:expect(elib_pg, query, fun(conn, _, [7, _]) -> {ok, []} end),
        ?assertEqual(
            {error, security_gate_closed}, enterprise_binding_revision:verified_tx(conn, 7, Alias)
        ),
        meck:expect(elib_pg, query, fun(conn, _, [7, _]) ->
            {ok, [#{<<"organization_id">> => 20, <<"expiry_ms">> => 1}]}
        end),
        ?assertEqual(
            {error, security_gate_closed}, enterprise_binding_revision:verified_tx(conn, 7, Alias)
        ),
        meck:expect(elib_pg, query, fun(conn, _, [7, _]) ->
            {ok, [#{<<"organization_id">> => 20, <<"expiry_ms">> => 0}]}
        end),
        ?assertEqual(
            {error, security_gate_closed}, enterprise_binding_revision:verified_tx(conn, 7, Alias)
        ),
        meck:expect(elib_pg, query, fun(conn, _, [7, _]) ->
            {ok, [#{<<"organization_id">> => 20, <<"expiry_ms">> => null}]}
        end),
        ?assertEqual(
            {ok, {Key, 9, <<1, 20:64, 0:64>>}, 20, null},
            enterprise_binding_revision:verified_tx(conn, 7, Alias)
        )
    after
        meck:unload([elib_pg, journal_revision_guard])
    end.

binding_prepare_requires_exact_ready_nonce_epoch_test() ->
    Modules = [
        enterprise_internal_signature_repo, msg_journal_enterprise_nonce, journal_revision_guard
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
        Key = enterprise_binding_revision:key(2, <<"alias">>),
        meck:expect(journal_revision_guard, prepare_tx, fun(conn, K, _Snapshot) when K =:= Key -> 3
        end),
        ?assertEqual(ok, enterprise_binding_revision:prepare_tx(conn, 2, <<"alias">>)),
        ?assertEqual(
            {error, security_gate_closed},
            enterprise_binding_revision:prepare_tx(conn, 2, <<"alias">>)
        ),
        ?assertEqual(ok, enterprise_binding_revision:prepare_tx(conn, 2, <<"alias">>)),
        ?assertEqual(1, meck:num_calls(journal_revision_guard, prepare_tx, '_'))
    after
        meck:unload(Modules)
    end.
