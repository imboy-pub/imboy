-module(enterprise_binding_revision_tests).
-include_lib("eunit/include/eunit.hrl").

organization_mapping_is_bound_to_scoped_key_and_expiry_is_not_a_gate_test() ->
    Alias = <<"org-alias">>,
    Key = enterprise_binding_revision:key(7, Alias),
    ?assertNotEqual(Key, enterprise_binding_revision:key(8, Alias)),
    ?assertNotEqual(Key, enterprise_binding_revision:key(7, <<"other">>)),
    meck:new([elib_pg, journal_revision_guard], [non_strict]),
    try
        meck:expect(elib_pg, query, fun(conn, _, [7, AliasArg]) when AliasArg =:= Alias ->
            {ok, [#{<<"organization_id">> => 20}]}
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
            {ok, {Key, 9, <<1, 20:64, 0:64>>}, 20, null},
            enterprise_binding_revision:verified_tx(conn, 7, Alias)
        ),
        meck:expect(elib_pg, query, fun(conn, _, [7, _]) -> {ok, []} end),
        ?assertEqual(
            {error, security_gate_closed}, enterprise_binding_revision:verified_tx(conn, 7, Alias)
        ),
        %% 第二轮契约：authorization_expires_at 不再参与 Root 访问门；
        %% 同一组织映射无论 expiry 取何值都生成同一 revision 值。
        meck:expect(elib_pg, query, fun(conn, _, [7, _]) ->
            {ok, [
                #{<<"organization_id">> => 20, <<"authorization_expires_at">> => <<"2000-01-01">>}
            ]}
        end),
        ?assertEqual(
            {ok, {Key, 9, <<1, 20:64, 0:64>>}, 20, null},
            enterprise_binding_revision:verified_tx(conn, 7, Alias)
        )
    after
        meck:unload([elib_pg, journal_revision_guard])
    end.

binding_revision_key_is_utf8_safe_test() ->
    lists:foreach(
        fun(Alias) ->
            Key = enterprise_binding_revision:key(7, Alias),
            ?assert(is_binary(unicode:characters_to_binary(Key)))
        end,
        [<<"FINAL-UPGRADE-EXT">>, <<"org-alias">>, <<"合成-外部组织"/utf8>>]
    ).

binding_prepare_requires_exact_ready_nonce_epoch_test() ->
    Modules = [
        enterprise_internal_signature_repo, msg_journal_enterprise_nonce, journal_revision_guard, elib_pg
    ],
    meck:new(Modules, [non_strict]),
    try
        meck:expect(
            enterprise_internal_signature_repo,
            authority_for_revocation_tx,
            [conn],
            meck:seq([{ok, pg}, {ok, pg}, {ok, pg}, {ok, {ra, 7}}, {ok, {ra, 7}}])
        ),
        meck:expect(
            msg_journal_enterprise_nonce,
            check_ready_epoch,
            [7, '_'],
            meck:seq([{error, security_gate_closed}, ok])
        ),
        Key = enterprise_binding_revision:key(2, <<"alias">>),
        PendingSql = <<
            "SELECT EXISTS(SELECT 1 FROM public.enterprise_group_system_mutation_intent"
            " i WHERE i.settled_at IS NULL AND binding_revision_key=$1) AS pending"
        >>,
        meck:expect(elib_pg, query, [conn, PendingSql, [Key]], meck:seq([
            {ok, [#{<<"pending">> => false}]},
            {error, simulated_lookup_unavailable},
            {ok, [#{<<"pending">> => true}]}
        ])),
        meck:expect(journal_revision_guard, prepare_tx, fun(conn, K, _Snapshot) when K =:= Key -> 3
        end),
        ?assertEqual(ok, enterprise_binding_revision:prepare_tx(conn, 2, <<"alias">>)),
        ?assertEqual(0, meck:num_calls(journal_revision_guard, prepare_tx, '_')),
        ?assertEqual(
            {error, security_gate_closed},
            enterprise_binding_revision:prepare_tx(conn, 2, <<"alias">>)
        ),
        ?assertEqual(0, meck:num_calls(journal_revision_guard, prepare_tx, '_')),
        ?assertEqual(ok, enterprise_binding_revision:prepare_tx(conn, 2, <<"alias">>)),
        ?assertEqual(1, meck:num_calls(journal_revision_guard, prepare_tx, '_')),
        ?assertEqual(0, meck:num_calls(msg_journal_enterprise_nonce, check_ready_epoch, '_')),
        ?assertEqual(3, meck:num_calls(elib_pg, query, [conn, PendingSql, [Key]])),
        ?assertEqual(
            {error, security_gate_closed},
            enterprise_binding_revision:prepare_tx(conn, 2, <<"alias">>)
        ),
        ?assertEqual(ok, enterprise_binding_revision:prepare_tx(conn, 2, <<"alias">>)),
        ?assertEqual(2, meck:num_calls(journal_revision_guard, prepare_tx, '_'))
    after
        meck:unload(Modules)
    end.
