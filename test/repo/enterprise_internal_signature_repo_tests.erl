-module(enterprise_internal_signature_repo_tests).
-include_lib("eunit/include/eunit.hrl").

-define(NONCE, <<"qa_fixture_nonce_001">>).

dispatch_test_() ->
    {foreach, fun setup/0, fun cleanup/1, [
        fun(_) -> ?_test(pg_authority_uses_existing_reservation()) end,
        fun(_) -> ?_test(ra_authority_never_falls_back()) end,
        fun(_) -> ?_test(unknown_authority_never_writes()) end,
        fun(_) -> ?_test(revocation_uses_locking_reader()) end
    ]}.

setup() ->
    Modules = [epgsql, elib_pg, imboy_journal, msg_journal_enterprise_nonce],
    ok = meck:new(Modules -- [msg_journal_enterprise_nonce], [non_strict, no_link]),
    ok = meck:new(msg_journal_enterprise_nonce, [passthrough, no_link]),
    OldTenant = application:get_env(imboy, journal_lease_tenant),
    OldTimeout = application:get_env(imboy_journal, default_timeout),
    application:set_env(imboy, journal_lease_tenant, {dedicated, <<"nonce-dispatch-test">>}),
    application:set_env(imboy_journal, default_timeout, 5000),
    {Modules, OldTenant, OldTimeout}.

cleanup({Modules, OldTenant, OldTimeout}) ->
    restore_env(imboy, journal_lease_tenant, OldTenant),
    restore_env(imboy_journal, default_timeout, OldTimeout),
    meck:unload(Modules).

restore_env(App, Key, {ok, Value}) -> application:set_env(App, Key, Value);
restore_env(App, Key, undefined) -> application:unset_env(App, Key).

pg_authority_uses_existing_reservation() ->
    mock_authority({ok, [], [{0}]}),
    meck:expect(elib_pg, execute, fun(conn, <<"DELETE", _/binary>>, []) -> {ok, 0} end),
    meck:expect(elib_pg, query, fun(conn, <<"INSERT", _/binary>>, Params) ->
        ?assertMatch([<<"application">>, 42, ?NONCE, _], Params),
        {ok, [#{<<"credential_id">> => 42}]}
    end),
    ?assertEqual(ok, reserve()),
    ?assertEqual(0, meck:num_calls(imboy_journal, enterprise_nonce_cutover, 3)),
    ?assertEqual(0, meck:num_calls(msg_journal_enterprise_nonce, reserve, 5)).

ra_authority_never_falls_back() ->
    mock_authority({ok, [], [{9}]}),
    meck:expect(imboy_journal, enterprise_nonce_cutover, fun(
        <<"nonce-dispatch-test">>, status, 5000
    ) ->
        {ok, {ready, 9}, leader}
    end),
    meck:expect(msg_journal_enterprise_nonce, reserve, fun(application, 42, ?NONCE, _, Left) ->
        ?assert(Left > 0 andalso Left =< 5000),
        {error, nonce_replayed}
    end),
    ?assertEqual({error, invalid_credential}, reserve()),
    meck:expect(msg_journal_enterprise_nonce, reserve, 5, {error, security_gate_closed}),
    ?assertEqual({error, security_gate_closed}, reserve()),
    meck:expect(imboy_journal, enterprise_nonce_cutover, 3, {ok, {ready, 8}, leader}),
    ?assertEqual({error, security_gate_closed}, reserve()),
    meck:expect(imboy_journal, enterprise_nonce_cutover, 3, {ok, {importing, 9, 2, 1}, leader}),
    ?assertEqual({error, security_gate_closed}, reserve()),
    ?assertEqual(2, meck:num_calls(msg_journal_enterprise_nonce, reserve, 5)),
    ?assertEqual(0, meck:num_calls(elib_pg, execute, 3)),
    ?assertEqual(0, meck:num_calls(elib_pg, query, 3)).

unknown_authority_never_writes() ->
    mock_authority({ok, [], [{null}]}),
    ?assertEqual({error, security_gate_closed}, reserve()),
    mock_authority({error, unavailable}),
    ?assertEqual({error, security_gate_closed}, reserve()),
    ?assertEqual(0, meck:num_calls(msg_journal_enterprise_nonce, reserve, 5)),
    ?assertEqual(0, meck:num_calls(elib_pg, execute, 3)),
    ?assertEqual(0, meck:num_calls(elib_pg, query, 3)).

revocation_uses_locking_reader() ->
    meck:expect(epgsql, equery, fun(
        conn, <<"SELECT public.fn_enterprise_nonce_authority_for_revocation()">>, []
    ) ->
        {ok, [], [{13}]}
    end),
    ?assertEqual(
        {ok, {ra, 13}}, enterprise_internal_signature_repo:authority_for_revocation_tx(conn)
    ).

mock_authority(Result) ->
    meck:expect(epgsql, equery, fun(conn, <<"SELECT public.fn_enterprise_nonce_authority()">>, []) ->
        Result
    end).

reserve() ->
    enterprise_internal_signature_repo:reserve_tx(
        conn, application, 42, ?NONCE, erlang:system_time(second)
    ).
