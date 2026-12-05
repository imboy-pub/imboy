-module(msg_journal_auth_lease_tests).
-include_lib("eunit/include/eunit.hrl").

clock_bounds_test() ->
    Claims = #{
        proof => #{issued_at_ms => 1000, expires_at_ms => 2000},
        access_expires_at => 2,
        until_mono => -100
    },
    ?assertEqual(ok, msg_journal_auth_lease:check_time(Claims, 1000, -1000)),
    ?assertThrow({deny, expired}, msg_journal_auth_lease:check_time(Claims, 999, -1000)),
    ?assertThrow({deny, expired}, msg_journal_auth_lease:check_time(Claims, 2000, -500)),
    %% Even a wall clock rolled back to the very first valid millisecond cannot extend it.
    ?assertThrow({deny, expired}, msg_journal_auth_lease:check_time(Claims, 1000, -100)).

version_and_signature_test_() ->
    {timeout, 30, fun() -> pure_mock_fixture:run(fun version_and_signature/0) end}.

version_and_signature() ->
    V = #{actor => 1, device => 2, session => 3},
    P = ordinary_session,
    Mocks = [
        {msg_journal_lease_repo, [
            {read, 5, fun(_, _, _, _, _) ->
                {ok, #{now_ms => erlang:system_time(millisecond)}}
            end}
        ]},
        {imboy_journal, [
            {check_session_lease, 2, fun
                (#{versions := VV}, _) when VV =:= V -> {ok, ok, leader};
                (_, _) -> {ok, {error, lease_fence_mismatch}, leader}
            end},
            {current_lease_versions, 3, fun(session, #{actor := 17}, _) ->
                {ok, {ok, V}, leader}
            end}
        ]}
    ],
    pure_mock_fixture:with_mocks(Mocks, fun() ->
        State = #{
            current_uid => 17,
            auth_did => <<"did">>,
            journal_session_id => binary:copy(<<"a">>, 64),
            token_type => <<"tk">>,
            session_epoch => 2,
            token_expire_at => erlang:system_time(second) + 60
        },
        application:set_env(imboy, jwt_key, crypto:strong_rand_bytes(32)),
        application:unset_env(imboy, journal_lease_tenant),
        ?assertEqual(
            {error, tenant_unavailable},
            msg_journal_auth_lease:issue(State#{tenant => <<"forged">>}, P, 30, 5000)
        ),
        application:set_env(imboy, journal_lease_tenant, {dedicated, <<"T">>}),
        {ok, L = {Claims, Mac}} = msg_journal_auth_lease:issue(State, P, 1800, 5000),
        {ok, Proof} = msg_journal_auth_lease:verify(L, State, P),
        ?assertEqual(maps:get(token_expire_at, State) * 1000, maps:get(expires_at_ms, Proof)),
        ?assertEqual(V, maps:get(versions, Proof)),
        ?assertMatch(
            {error, _}, msg_journal_auth_lease:verify(L, State, {ordinary_c2c_text, 18})
        ),
        ?assertMatch(
            {error, _}, msg_journal_auth_lease:verify(L, State#{session_epoch => 3}, P)
        ),
        ?assertMatch(
            {error, _}, msg_journal_auth_lease:issue(State, P, V#{device => 4}, 1800, 5000)
        ),
        ?assertEqual(
            {error, invalid_signature},
            msg_journal_auth_lease:verify({Claims#{until_mono => 0}, Mac}, State, P)
        ),
        meck:expect(msg_journal_lease_repo, read, 5, {error, unavailable}),
        ?assertEqual({error, lease_storage_unavailable}, msg_journal_auth_lease:issue(State, P, 30, 5000)),
        meck:expect(msg_journal_lease_repo, read, 5, {error, denied}),
        ?assertEqual({error, denied}, msg_journal_auth_lease:issue(State, P, 30, 5000)),
        application:set_env(imboy, journal_lease_tenant, {dedicated, <<"other">>}),
        ?assertMatch({error, _}, msg_journal_auth_lease:verify(L, State, P))
    end).
