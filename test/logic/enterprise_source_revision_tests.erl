-module(enterprise_source_revision_tests).
-include_lib("eunit/include/eunit.hrl").

source_status_fence_test() ->
    Modules = [
        enterprise_application_repo,
        enterprise_integration_system_repo,
        enterprise_internal_signature_repo,
        msg_journal_enterprise_nonce,
        journal_revision_guard,
        elib_pg
    ],
    [ok = meck:new(Module, [non_strict, no_link]) || Module <- Modules],
    try
        mock_sources(),
        mock_fence(),
        [exercise_status_fence(Domain) || Domain <- [application, integration_system]]
    after
        erase(pending_lookup),
        meck:unload(Modules)
    end.

mock_sources() ->
    App = enterprise_application_repo,
    System = enterprise_integration_system_repo,
    meck:expect(App, lock_tx, fun(conn, 28, 41) -> lock(application, <<"version">>) end),
    meck:expect(System, lock_tx, fun(conn, 41) ->
        lock(integration_system, <<"configuration_version">>)
    end),
    meck:expect(App, find_by_id_tx, fun(conn, 41) -> source(application) end),
    meck:expect(System, find_by_id_tx, fun(conn, 41) -> source(integration_system) end),
    meck:expect(App, update_status_cas_tx, fun(conn, 28, 41, 1, Status) ->
        update(application, Status)
    end),
    meck:expect(App, update_status_tx, fun(conn, 28, 41, Status) ->
        update(application, Status)
    end),
    meck:expect(System, update_status_cas_tx, fun(conn, 41, 1, Status) ->
        update(integration_system, Status)
    end).

mock_fence() ->
    meck:expect(elib_pg, query, fun(
        conn,
        <<"SELECT EXISTS(SELECT 1 FROM public.enterprise_group_system_mutation_intent"
          " i WHERE i.settled_at IS NULL AND source_id=$1) AS pending">>,
        [41]
    ) ->
        ?assertEqual(integration_system, get(locked)),
        get(pending_lookup)
    end),
    meck:expect(enterprise_internal_signature_repo, authority_for_revocation_tx, fun(conn) ->
        ?assert(lists:member(get(locked), [application, integration_system])),
        get(authority)
    end),
    meck:expect(msg_journal_enterprise_nonce, check_ready_epoch, fun(Epoch, _) ->
        case get(ready_epoch) of
            Epoch -> ok;
            _ -> {error, security_gate_closed}
        end
    end),
    meck:expect(journal_revision_guard, prepare_tx, fun(conn, Key, Snapshot) ->
        Domain = get(locked),
        ?assertEqual(enterprise_source_revision:key(Domain, 41), Key),
        case get(fence_available) of
            true ->
                put(pending, {Domain, Snapshot}),
                100;
            false ->
                throw({abort_tx, simulated_unavailable})
        end
    end).

exercise_status_fence(Domain) ->
    put(Domain, <<"active">>),
    put(authority, {ok, pg}),
    put(pending_lookup, {ok, [#{<<"pending">> => false}]}),
    ?assertEqual(ok, set_status(Domain, 1, <<"disabled">>)),
    ?assertEqual(ok, set_status(Domain, 1, <<"active">>)),
    ?assertEqual(undefined, get(pending)),
    case Domain of
        application ->
            ?assertEqual(0, meck:num_calls(elib_pg, query, 3));
        integration_system ->
            CallsBeforePending = meck:num_calls(journal_revision_guard, prepare_tx, 3),
            put(pending_lookup, {error, simulated_lookup_unavailable}),
            ?assertEqual({error, security_gate_closed}, set_status(Domain, 1, <<"disabled">>)),
            ?assertEqual(<<"active">>, get(Domain)),
            ?assertEqual(CallsBeforePending, meck:num_calls(journal_revision_guard, prepare_tx, 3)),
            put(pending_lookup, {ok, [#{<<"pending">> => true}]}),
            put(fence_available, true),
            ?assertEqual(ok, set_status(Domain, 1, <<"disabled">>)),
            ?assertEqual({ok, <<0>>}, resolve_snapshot(Domain)),
            ?assertEqual(ok, set_status(Domain, 1, <<"active">>)),
            ?assertEqual({ok, <<1>>}, resolve_snapshot(Domain)),
            put(pending_lookup, {ok, [#{<<"pending">> => false}]})
    end,
    put(authority, {ok, {ra, 3}}),
    put(ready_epoch, 2),
    Authority = enterprise_internal_signature_repo,
    CallsBefore = meck:num_calls(Authority, authority_for_revocation_tx, [conn]),
    ?assertEqual({error, invalid_status}, set_status(Domain, 1, <<"invalid">>)),
    ?assertEqual({error, version_conflict}, set_status(Domain, 2, <<"disabled">>)),
    ?assertEqual(CallsBefore, meck:num_calls(Authority, authority_for_revocation_tx, [conn])),
    ?assertEqual({error, security_gate_closed}, set_status(Domain, 1, <<"disabled">>)),
    put(ready_epoch, 3),
    put(fence_available, false),
    ?assertEqual({error, security_gate_closed}, set_status(Domain, 1, <<"disabled">>)),
    ?assertEqual(<<"active">>, get(Domain)),
    put(fence_available, true),
    ?assertEqual(ok, set_status(Domain, 1, <<"disabled">>)),
    ?assertEqual({ok, <<0>>}, resolve_snapshot(Domain)),
    ?assertEqual(ok, enable(Domain)),
    ?assertEqual({ok, <<1>>}, resolve_snapshot(Domain)).

lock(Domain, VersionKey) ->
    put(locked, Domain),
    {ok, #{VersionKey => 1}}.

source(Domain) ->
    {ok, #{<<"status">> => get(Domain)}}.

update(Domain, Status) ->
    ?assertEqual(Domain, get(locked)),
    case get(authority) of
        {ok, pg} ->
            case {Domain, get(pending_lookup)} of
                {integration_system, {ok, [#{<<"pending">> := true}]}} ->
                    ?assertMatch({Domain, _}, get(pending));
                _ -> ?assertEqual(undefined, get(pending))
            end;
        {ok, {ra, _}} -> ?assertMatch({Domain, _}, get(pending))
    end,
    put(Domain, Status),
    ok.

resolve_snapshot(Domain) ->
    {Domain, Snapshot} = erase(pending),
    Snapshot(conn).

set_status(application, Version, Status) ->
    enterprise_internal_ops:set_application_status_cas_tx(conn, 28, 41, Version, Status);
set_status(integration_system, Version, Status) ->
    enterprise_integration_ops:set_system_status_cas_tx(conn, 41, Version, Status).

enable(application) ->
    enterprise_internal_ops:set_application_status_tx(conn, 28, 41, <<"active">>);
enable(integration_system) ->
    set_status(integration_system, 1, <<"active">>).
