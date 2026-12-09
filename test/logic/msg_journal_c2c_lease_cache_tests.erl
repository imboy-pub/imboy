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
    meck:expect(
        msg_journal_auth_lease,
        issue,
        4,
        fun(State0, {ordinary_c2c_text, 22}, 1800, 1000) when State0 =:= State ->
            {ok, Lease}
        end
    ),
    meck:expect(
        msg_journal_auth_lease,
        verify,
        3,
        fun(Lease0, State0, {ordinary_c2c_text, 22}) when
            Lease0 =:= Lease, State0 =:= State
        ->
            {ok, Proof}
        end
    ),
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

%% A mid-outage reconnect replaces the socket process. The fresh process has
%% an empty L1, and PostgreSQL is down, so recovery can only come from the
%% node-level L2 entry scoped by the journal session id.
reconnect_recovers_node_level_lease_test_() ->
    {timeout, 30, fun() -> pure_mock_fixture:run(fun reconnect_recovers_node_level_lease/0) end}.

reconnect_recovers_node_level_lease() ->
    Sid = binary:copy(<<"s">>, 64),
    State = #{current_uid => 11, auth_did => <<"did-11">>, journal_session_id => Sid},
    Peer = 22,
    Lease = {#{proof => #{}}, <<0:256>>},
    Proof = #{actor => 11, subject => 22, expires_at_ms => 9999999999999},
    application:set_env(imboy, journal_lease_ttl_seconds, 1800),
    ets:new(c2c_lease_cache_test_store, [named_table, public, set]),
    meck:new(msg_journal_auth_lease, [non_strict]),
    meck:new(imboy_cache, [non_strict]),
    meck:expect(
        msg_journal_auth_lease,
        issue,
        4,
        fun(_State0, {ordinary_c2c_text, 22}, _Ttl, _Timeout) ->
            [{_, N}] = ets:lookup(c2c_lease_cache_test_store, issue_calls),
            case N of
                0 ->
                    ets:insert(c2c_lease_cache_test_store, {issue_calls, 1}),
                    {ok, Lease};
                _ ->
                    %% PostgreSQL is down: no fresh authoritative issue.
                    {error, lease_storage_unavailable}
            end
        end
    ),
    meck:expect(
        msg_journal_auth_lease,
        verify,
        3,
        fun
            (Lease0, State0, {ordinary_c2c_text, 22}) when
                Lease0 =:= Lease, State0 =:= State
            ->
                {ok, Proof};
            (_, _, _) ->
                {error, invalid_lease}
        end
    ),
    meck:expect(imboy_cache, set, fun(K, V, _Ttl) ->
        ets:insert(c2c_lease_cache_test_store, {K, V}),
        ok
    end),
    meck:expect(imboy_cache, get, fun(K) ->
        case ets:lookup(c2c_lease_cache_test_store, K) of
            [{_, V}] -> {ok, V};
            [] -> undefined
        end
    end),
    meck:expect(imboy_cache, delete, fun(K) ->
        ets:delete(c2c_lease_cache_test_store, K),
        ok
    end),
    try
        ets:insert(c2c_lease_cache_test_store, {issue_calls, 0}),
        msg_journal_c2c_lease_cache:clear(),
        ?assertEqual(
            {ok, Lease, Proof}, msg_journal_c2c_lease_cache:prepare(State, Peer, 1000)
        ),
        Parent = self(),
        spawn(fun() ->
            R = msg_journal_c2c_lease_cache:get(State, Peer, 1000),
            Calls = meck:num_calls(msg_journal_auth_lease, issue, 4),
            Parent ! {reconnect_get, R, Calls}
        end),
        receive
            {reconnect_get, {ok, Lease, Proof}, Calls} ->
                %% Only the initial prepare ever called issue: the fresh
                %% process recovered the signed lease without PostgreSQL.
                ?assertEqual(1, Calls);
            {reconnect_get, Other, Calls} ->
                erlang:error({reconnect_get_failed, Other, Calls})
        after 5000 ->
            erlang:error(reconnect_get_timeout)
        end,
        %% clear/2 purges both levels: with PG still down the next send fails
        %% closed instead of silently trusting a revoked grant.
        ok = msg_journal_c2c_lease_cache:clear(State, Peer),
        spawn(fun() ->
            R = msg_journal_c2c_lease_cache:get(State, Peer, 1000),
            Parent ! {post_clear_get, R}
        end),
        receive
            {post_clear_get, {error, lease_storage_unavailable}} -> ok;
            {post_clear_get, Other2} -> erlang:error({post_clear_expected_closed, Other2})
        after 5000 ->
            erlang:error(post_clear_get_timeout)
        end
    after
        msg_journal_c2c_lease_cache:clear(),
        meck:unload(msg_journal_auth_lease),
        meck:unload(imboy_cache),
        ets:delete(c2c_lease_cache_test_store),
        application:unset_env(imboy, journal_lease_ttl_seconds)
    end.
