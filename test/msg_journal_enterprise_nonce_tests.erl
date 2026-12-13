-module(msg_journal_enterprise_nonce_tests).
-include_lib("eunit/include/eunit.hrl").

nonce_scope_and_unknown_outcome_test() ->
    ok = meck:new(imboy_journal, [non_strict, no_link]),
    Previous = application:get_env(imboy, journal_lease_tenant),
    try
        application:set_env(imboy, journal_lease_tenant, {dedicated, <<"qa">>}),
        put(?MODULE, #{}),
        ok = meck:expect(imboy_journal, reserve_enterprise_nonce, fun simulate_ra/4),
        Now = erlang:system_time(second),
        Nonce = <<"signed-nonce-qafixture">>,
        Reserve = fun(Domain, Id) ->
            msg_journal_enterprise_nonce:reserve(Domain, Id, Nonce, Now, 5000)
        end,
        ?assertEqual(ok, Reserve(application, 42)),
        ?assertEqual({error, nonce_replayed}, Reserve(application, 42)),
        ?assertEqual(ok, Reserve(integration_system, 42)),
        ?assertEqual(ok, Reserve(application, 43)),
        application:unset_env(imboy, journal_lease_tenant),
        ?assertEqual({error, security_gate_closed}, Reserve(application, 42)),
        application:set_env(imboy, journal_lease_tenant, {dedicated, <<"qa">>}),
        ok = meck:expect(imboy_journal, reserve_enterprise_nonce, fun(
            Tenant, Key, SignedAt, Timeout
        ) ->
            {ok, ok, _} = simulate_ra(Tenant, Key, SignedAt, Timeout),
            {timeout, qa_leader}
        end),
        ?assertEqual({error, security_gate_closed}, Reserve(application, 44)),
        ok = meck:expect(imboy_journal, reserve_enterprise_nonce, fun simulate_ra/4),
        ?assertEqual({error, nonce_replayed}, Reserve(application, 44))
    after
        case Previous of
            undefined -> application:unset_env(imboy, journal_lease_tenant);
            {ok, Value} -> application:set_env(imboy, journal_lease_tenant, Value)
        end,
        erase(?MODULE),
        ok = meck:unload(imboy_journal)
    end.

reject_invalid_scope_or_timestamp_test() ->
    Now = erlang:system_time(second),
    Nonce = <<"signed-nonce-qafixture">>,
    ?assertEqual(
        {error, invalid_credential},
        msg_journal_enterprise_nonce:reserve(application, 42, Nonce, Now - 301, 5000)
    ),
    ?assertEqual(
        {error, invalid_credential},
        msg_journal_enterprise_nonce:reserve(application, 42, Nonce, Now + 301, 5000)
    ),
    ?assertEqual(
        {error, invalid_credential},
        msg_journal_enterprise_nonce:reserve(unknown, 42, Nonce, Now, 5000)
    ),
    ?assertEqual(
        {error, invalid_credential},
        msg_journal_enterprise_nonce:reserve(application, 42, <<"short">>, Now, 5000)
    ).

cutover_resumes_after_committed_batch_reply_timeout_test() ->
    Modules = [enterprise_internal_signature_repo, imboy_journal],
    [ok = meck:new(Module, [non_strict, no_link]) || Module <- Modules],
    Previous = application:get_env(imboy, journal_lease_tenant),
    Tenant = <<"qa-frozen-nonces">>,
    Now = erlang:system_time(second),
    Nonce = fun(Id) -> <<"signed-import-nonce-", (integer_to_binary(Id))/binary>> end,
    Rows = [{application, Id, Nonce(Id), (Now + 301) * 1000} || Id <- lists:seq(1, 129)],
    try
        ok = application:set_env(imboy, journal_lease_tenant, {dedicated, Tenant}),
        put(ra_cutover_test, #{}),
        ok = meck:expect(
            enterprise_internal_signature_repo,
            snapshot_state_tx,
            fun(conn) -> {ok, pg} end
        ),
        ?assertEqual(
            {error, pg_nonce_not_frozen},
            msg_journal_enterprise_nonce:resume_from_frozen_pg(conn, 5000)
        ),
        ?assertEqual(0, meck:num_calls(imboy_journal, enterprise_nonce_cutover, 3)),
        ok = meck:expect(
            enterprise_internal_signature_repo,
            snapshot_state_tx,
            fun(conn) -> {ok, #{epoch => 7, total => length(Rows)}} end
        ),
        ok = meck:expect(
            enterprise_internal_signature_repo,
            snapshot_page_tx,
            fun(conn, 7, Cursor, Limit) ->
                Offset =
                    case Cursor of
                        start -> 0;
                        {application, Id, _} -> Id
                    end,
                {ok, lists:sublist(lists:nthtail(Offset, Rows), Limit)}
            end
        ),
        put(timeout_import_reply, true),
        ok = meck:expect(imboy_journal, enterprise_nonce_cutover, fun(T, Command, _) ->
            {Next, Answer} = imboy_journal_expiring_grant:nonce_cutover(
                T, Command, erlang:system_time(millisecond), get(ra_cutover_test)
            ),
            put(ra_cutover_test, Next),
            case Command of
                {import, 7, 0, _} ->
                    case erase(timeout_import_reply) of
                        true -> {timeout, qa_leader};
                        _ -> {ok, Answer, qa_leader}
                    end;
                _ ->
                    {ok, Answer, qa_leader}
            end
        end),
        ?assertEqual(
            {error, security_gate_closed},
            msg_journal_enterprise_nonce:resume_from_frozen_pg(conn, 5000)
        ),
        ?assertMatch(
            {_, {importing, 7, 129, 128}},
            imboy_journal_expiring_grant:nonce_cutover(
                Tenant, status, erlang:system_time(millisecond), get(ra_cutover_test)
            )
        ),
        ?assertEqual(ok, msg_journal_enterprise_nonce:resume_from_frozen_pg(conn, 5000)),
        ?assertEqual(ok, msg_journal_enterprise_nonce:resume_from_frozen_pg(conn, 5000)),
        ok = meck:expect(imboy_journal, reserve_enterprise_nonce, fun(T, Key, SignedAt, _) ->
            {Next, Answer} = imboy_journal_expiring_grant:reserve_enterprise_nonce(
                T, Key, SignedAt, erlang:system_time(millisecond), get(ra_cutover_test)
            ),
            put(ra_cutover_test, Next),
            {ok, Answer, qa_leader}
        end),
        ?assertEqual(
            {error, nonce_replayed},
            msg_journal_enterprise_nonce:reserve(application, 1, Nonce(1), Now, 5000)
        ),
        ?assertEqual(
            {error, nonce_replayed},
            msg_journal_enterprise_nonce:reserve(application, 129, Nonce(129), Now, 5000)
        ),
        ?assertEqual(
            ok,
            msg_journal_enterprise_nonce:reserve(application, 130, Nonce(130), Now, 5000)
        )
    after
        erase(ra_cutover_test),
        erase(timeout_import_reply),
        case Previous of
            undefined -> application:unset_env(imboy, journal_lease_tenant);
            {ok, Value} -> application:set_env(imboy, journal_lease_tenant, Value)
        end,
        [meck:unload(Module) || Module <- Modules]
    end.

simulate_ra(Tenant, Key, SignedAt, Timeout) ->
    ?assertMatch(<<"enterprise-nonce:v1:", _:32/binary>>, Key),
    ?assertEqual(5000, Timeout),
    ?assert(abs(erlang:system_time(millisecond) - SignedAt) < 2000),
    Slot = {Tenant, Key},
    State = get(?MODULE),
    case maps:is_key(Slot, State) of
        true ->
            {ok, {error, nonce_replayed}, qa_leader};
        false ->
            put(?MODULE, State#{Slot => true}),
            {ok, ok, qa_leader}
    end.
