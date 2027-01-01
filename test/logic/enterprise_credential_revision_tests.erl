-module(enterprise_credential_revision_tests).
-include_lib("eunit/include/eunit.hrl").

locked_revoke_and_rotation_test() ->
    App = enterprise_application_repo,
    AppCred = enterprise_application_credential_repo,
    System = enterprise_integration_system_repo,
    SystemKey = enterprise_integration_access_key_repo,
    Nonce = enterprise_internal_signature_repo,
    Guard = journal_revision_guard,
    Modules = [
        App, AppCred, System, SystemKey, Nonce, Guard, msg_journal_enterprise_nonce, elib_pg
    ],
    [ok = meck:new(Module, [non_strict, no_link]) || Module <- Modules],
    try
        AppRow = #{
            <<"application_id">> => 18,
            <<"organization_id">> => 28,
            <<"status">> => <<"active">>
        },
        ok = meck:expect(AppCred, find_by_id_tx, fun(conn, 41) ->
            {ok, AppRow#{<<"status">> := get(application_status)}}
        end),
        ok = meck:expect(App, lock_tx, fun(conn, 28, 18) -> {ok, #{}} end),
        ok = meck:expect(AppCred, lock_tx, fun(conn, 28, 41) ->
            put(locked, application),
            {ok, AppRow}
        end),
        ok = meck:expect(System, lock_tx, fun(conn, 38) -> {ok, #{}} end),
        ok = meck:expect(SystemKey, lock_tx, fun(conn, 41) ->
            put(locked, integration_system),
            {ok, #{
                <<"integration_system_id">> => 38,
                <<"status">> => <<"active">>,
                <<"credential_prefix">> => <<"ibs_141">>
            }}
        end),
        ok = meck:expect(Nonce, authority_for_revocation_tx, fun(conn) -> get(authority) end),
        ok = meck:expect(msg_journal_enterprise_nonce, check_ready_epoch, fun(Epoch, _) ->
            case get(ready_epoch) of
                Epoch -> ok;
                _ -> {error, security_gate_closed}
            end
        end),
        ok = meck:expect(SystemKey, find_by_id_tx, fun(conn, 41) ->
            {ok, #{<<"status">> => get(integration_system_status)}}
        end),
        ok = meck:expect(Guard, prepare_tx, fun(conn, Key, Snapshot) ->
            Domain = get(locked),
            ?assertEqual(enterprise_credential_revision:key(Domain, 41), Key),
            ?assertEqual({ok, <<1>>}, Snapshot(conn)),
            case get(fence_available) of
                true ->
                    put(fence, {Domain, Snapshot}),
                    100;
                false ->
                    throw({abort_tx, simulated_unavailable})
            end
        end),
        ok = meck:expect(SystemKey, revoke_tx, fun(conn, 41) ->
            simulate_revocation(integration_system)
        end),
        ok = meck:expect(elib_pg, query, fun
            (conn,
             <<"SELECT EXISTS(SELECT 1 FROM public.enterprise_group_system_mutation_intent"
               " i WHERE i.settled_at IS NULL AND credential_id=$1) AS pending">>,
             [41]) ->
                ?assertEqual(integration_system, get(locked)),
                get(pending_lookup);
            (conn, Sql, _Params) ->
            case binary:match(Sql, <<"UPDATE enterprise_application_credential">>) of
                {_, _} ->
                    simulate_revocation(application),
                    {ok, [#{<<"id">> => 41}]};
                nomatch ->
                    case binary:match(Sql, <<"INSERT INTO enterprise_application_credential">>) of
                        {_, _} -> {ok, [#{<<"id">> => 51}]};
                        nomatch -> {ok, []}
                    end
            end
        end),
        ok = meck:expect(AppCred, next_id, fun() -> 151 end),
        ok = meck:expect(SystemKey, next_id, fun() -> 161 end),
        ok = meck:expect(SystemKey, create_tx, fun(conn, 38, <<"ibs_161">>, _, undefined, _, null) ->
            {ok, #{<<"id">> => 61}}
        end),
        ?assertNotEqual(
            enterprise_credential_revision:key(application, 41),
            enterprise_credential_revision:key(integration_system, 41)
        ),
        put(authority, {ok, pg}),
        put(pending_lookup, {ok, [#{<<"pending">> => false}]}),
        ?assertEqual(ok, legacy_app_credential_fixture:revoke_row_tx(conn, 28, 41)),
        ?assertEqual(ok, enterprise_integration_ops:revoke_key_tx(conn, 38, 41)),
        ?assertEqual(0, meck:num_calls(Guard, prepare_tx, 3)),
        ?assertEqual(0, meck:num_calls(msg_journal_enterprise_nonce, check_ready_epoch, 2)),
        put(authority, {ok, {ra, 1}}),
        put(application_status, <<"active">>),
        put(integration_system_status, <<"active">>),
        put(ready_epoch, 2),
        ?assertEqual(
            {error, security_gate_closed},
            legacy_app_credential_fixture:revoke_row_tx(conn, 28, 41)
        ),
        ?assertEqual(
            {error, security_gate_closed},
            enterprise_integration_ops:revoke_key_tx(conn, 38, 41)
        ),
        ?assertEqual(0, meck:num_calls(Guard, prepare_tx, 3)),
        put(ready_epoch, 1),
        put(fence_available, true),
        ?assertMatch(
            {ok, #{credential_id := 51}},
            legacy_app_credential_fixture:rotate_row_tx(conn, 28, 41)
        ),
        erase(fence),
        ?assertMatch(
            {ok, #{key_id := 61}},
            enterprise_integration_ops:rotate_key_tx(conn, 38, 41, undefined, null)
        ),
        put(fence_available, false),
        put(application_status, <<"active">>),
        put(integration_system_status, <<"active">>),
        ?assertEqual(
            {error, security_gate_closed},
            legacy_app_credential_fixture:revoke_row_tx(conn, 28, 41)
        ),
        ?assertEqual(
            {error, security_gate_closed},
            enterprise_integration_ops:revoke_key_tx(conn, 38, 41)
        ),
        ?assertThrow(
            {rollback, security_gate_closed},
            legacy_app_credential_fixture:rotate_row_tx(conn, 28, 41)
        ),
        ?assertThrow(
            {rollback, security_gate_closed},
            enterprise_integration_ops:rotate_key_tx(conn, 38, 41, undefined, null)
        ),
        ?assertEqual(2, meck:num_calls(SystemKey, revoke_tx, 2)),
        %% PG-only mode still fences an exact pending typed OA credential.
        erase(fence),
        put(authority, {ok, pg}),
        put(integration_system_status, <<"active">>),
        CallsBeforePending = meck:num_calls(Guard, prepare_tx, 3),
        put(pending_lookup, {error, simulated_lookup_unavailable}),
        ?assertEqual({error, security_gate_closed}, enterprise_integration_ops:revoke_key_tx(conn, 38, 41)),
        ?assertEqual(<<"active">>, get(integration_system_status)),
        ?assertEqual(CallsBeforePending, meck:num_calls(Guard, prepare_tx, 3)),
        ?assertEqual(2, meck:num_calls(SystemKey, revoke_tx, 2)),
        put(pending_lookup, {ok, [#{<<"pending">> => true}]}),
        put(fence_available, true),
        ?assertEqual(ok, enterprise_integration_ops:revoke_key_tx(conn, 38, 41)),
        ?assertEqual(CallsBeforePending + 1, meck:num_calls(Guard, prepare_tx, 3)),
        ?assertEqual(3, meck:num_calls(SystemKey, revoke_tx, 2))
    after
        [
            erase(Key)
         || Key <- [
                locked,
                authority,
                ready_epoch,
                fence,
                fence_available,
                application_status,
                integration_system_status,
                pending_lookup
            ]
        ],
        meck:unload(Modules)
    end.

simulate_revocation(Domain) ->
    StatusKey =
        case Domain of
            application -> application_status;
            integration_system -> integration_system_status
        end,
    put(StatusKey, <<"revoked">>),
    case get(authority) of
        {ok, pg} ->
            case {Domain, get(pending_lookup)} of
                {integration_system, {ok, [#{<<"pending">> := true}]}} ->
                    {Domain, Snapshot} = get(fence),
                    ?assertEqual({ok, <<0>>}, Snapshot(conn));
                _ -> ?assertEqual(undefined, get(fence))
            end;
        {ok, {ra, _}} ->
            {Domain, Snapshot} = get(fence),
            ?assertEqual({ok, <<0>>}, Snapshot(conn))
    end,
    ok.

pending_fence_survives_deferred_reconcile_test() ->
    Modules = [
        enterprise_internal_signature_repo,
        enterprise_application_credential_repo,
        elib_pg,
        journal_revision_repo,
        imboy_journal,
        msg_journal_enterprise_nonce
    ],
    [ok = meck:new(Module, [non_strict, no_link]) || Module <- Modules],
    Key = enterprise_credential_revision:key(application, 41),
    Tenant = <<"credential-revoke-qa">>,
    OldTenant = application:get_env(imboy, journal_lease_tenant),
    try
        ok = application:set_env(imboy, journal_lease_tenant, {dedicated, Tenant}),
        put(ra_value, {resolved, 99, <<1>>}),
        ok = meck:expect(
            enterprise_internal_signature_repo,
            authority_for_revocation_tx,
            fun(conn) -> {ok, {ra, 1}} end
        ),
        ok = meck:expect(
            msg_journal_enterprise_nonce,
            check_ready_epoch,
            fun(1, _) -> ok end
        ),
        ok = meck:expect(
            enterprise_application_credential_repo,
            find_by_id_tx,
            fun(conn, 41) -> {ok, #{<<"status">> => <<"revoked">>}} end
        ),
        ok = meck:expect(
            journal_revision_repo,
            lock_tx,
            fun(conn, ActualKey) ->
                ?assertEqual(Key, ActualKey),
                ok
            end
        ),
        ok = meck:expect(journal_revision_repo, next_tx, fun(conn) -> {ok, 100} end),
        ok = meck:expect(elib_pg, after_commit, fun(conn, {journal_revision_guard, ActualKey}, Fun) ->
            ?assertEqual(Key, ActualKey),
            put(commit_hook, Fun),
            ok
        end),
        ok = meck:expect(elib_pg, with_tx, fun(Fun) ->
            try
                Fun(conn)
            catch
                throw:{abort_tx, Reason} -> {error, Reason}
            end
        end),
        ok = meck:expect(imboy_journal, revision_fence, fun
            (T, {read, K}, 2000) when T =:= Tenant, K =:= Key ->
                {ok, get(ra_value), qa_leader};
            (T, {read_many, [K]}, 2000) when T =:= Tenant, K =:= Key ->
                {ok, {ok, #{Key => get(ra_value)}}, qa_leader};
            (T, {prepare, K, 100, <<>>}, 2000) when T =:= Tenant, K =:= Key ->
                put(ra_value, {pending, 100}),
                {ok, ok, qa_leader};
            (T, {resolve, K, 100, <<0>>}, 2000) when T =:= Tenant, K =:= Key ->
                case erase(defer_resolution) of
                    true ->
                        {timeout, qa_leader};
                    _ ->
                        put(ra_value, {resolved, 100, <<0>>}),
                        {ok, ok, qa_leader}
                end
        end),
        ?assertEqual(ok, enterprise_credential_revision:prepare_revoke_tx(conn, application, 41)),
        ?assertEqual({ok, #{Key => {pending, 100}}}, journal_revision_guard:read_states([Key])),
        put(defer_resolution, true),
        Reconcile = get(commit_hook),
        ?assertEqual({error, revision_fence_timeout}, Reconcile()),
        ?assertEqual({ok, #{Key => {pending, 100}}}, journal_revision_guard:read_states([Key])),
        ?assertEqual(ok, Reconcile()),
        ?assertEqual(
            {ok, #{Key => {resolved, 100, <<0>>}}}, journal_revision_guard:read_states([Key])
        )
    after
        [erase(Name) || Name <- [ra_value, commit_hook, defer_resolution]],
        case OldTenant of
            undefined -> application:unset_env(imboy, journal_lease_tenant);
            {ok, Value} -> application:set_env(imboy, journal_lease_tenant, Value)
        end,
        meck:unload(Modules)
    end.
