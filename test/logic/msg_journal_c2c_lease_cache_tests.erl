-module(msg_journal_c2c_lease_cache_tests).
-include_lib("eunit/include/eunit.hrl").

invalid_request_fails_closed_test() ->
    ?assertEqual({error, invalid_request}, msg_journal_c2c_lease_cache:prepare(#{}, 0, 100)),
    ?assertEqual({error, invalid_request}, msg_journal_c2c_lease_cache:get(#{}, 0, 100)).

same_peer_reuses_verified_lease_test() ->
    State = #{current_uid => 11, auth_did => <<"did-11">>},
    Peer = 22,
    Lease = {#{proof => #{}}, <<0:256>>},
    Proof = #{actor => 11, subject => 22, expires_at_ms => 9999999999999},
    application:set_env(imboy, journal_lease_ttl_seconds, 1800),
    meck:new(msg_journal_auth_lease, [non_strict]),
    meck:expect(msg_journal_auth_lease, issue, 4,
        fun(State0, {ordinary_c2c_text, 22}, 1800, 1000) when State0 =:= State ->
            {ok, Lease}
        end),
    meck:expect(msg_journal_auth_lease, verify, 3,
        fun(Lease0, State0, {ordinary_c2c_text, 22})
                when Lease0 =:= Lease, State0 =:= State ->
            {ok, Proof}
        end),
    try
        msg_journal_c2c_lease_cache:clear(),
        ?assertEqual({ok, Lease, Proof}, msg_journal_c2c_lease_cache:prepare(State, Peer, 1000)),
        ?assertEqual({ok, Lease, Proof}, msg_journal_c2c_lease_cache:get(State, Peer, 1000)),
        ?assertEqual(1, meck:num_calls(msg_journal_auth_lease, issue, 4))
    after
        msg_journal_c2c_lease_cache:clear(),
        meck:unload(msg_journal_auth_lease),
        application:unset_env(imboy, journal_lease_ttl_seconds)
    end.
