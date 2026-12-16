-module(organization_direct_conversation_lease_tests).
-moduledoc """
Unit tests for the organization direct conversation lease cache.

The cache must bind every lease to its conversation and peer, re-verify on
every hit, never reuse a lease issued for another conversation, and re-anchor
an expiring lease when the heartbeat pass runs.
""".

-include_lib("eunit/include/eunit.hrl").

-define(LEASE_DS, organization_direct_conversation_lease_ds).
-define(SENDER, 11).
-define(PEER, 22).
-define(CONV_A, 501).
-define(CONV_B, 502).

invalid_request_fails_closed_test() ->
    ?assertEqual({error, invalid_request}, ?LEASE_DS:prepare(#{}, 0, ?PEER, 100)),
    ?assertEqual({error, invalid_request}, ?LEASE_DS:prepare(#{}, ?CONV_A, 0, 100)),
    ?assertEqual({error, invalid_request}, ?LEASE_DS:get(#{}, 0, ?PEER, 100)),
    ?assertEqual({error, invalid_request}, ?LEASE_DS:get(#{}, ?CONV_A, 0, 100)).

purpose_is_bound_to_conversation_and_peer_test() ->
    State = state(),
    Lease = {#{proof => #{}}, <<0:256>>},
    Proof = #{actor => ?SENDER, subject => ?PEER, aud => c2c_send},
    _ = code:ensure_loaded(msg_journal_auth_lease),
    meck:new(msg_journal_auth_lease, [non_strict, no_link]),
    put(issues, []),
    put(verifies, []),
    meck:expect(msg_journal_auth_lease, issue, fun(_State, Purpose, _Ttl, _Timeout) ->
        put(issues, [Purpose | get(issues)]),
        {ok, Lease}
    end),
    meck:expect(msg_journal_auth_lease, verify, fun(_Lease, _State, Purpose) ->
        put(verifies, [Purpose | get(verifies)]),
        {ok, Proof}
    end),
    try
        ?LEASE_DS:clear(),
        put(issues, []),
        put(verifies, []),
        ?assertEqual(
            {ok, Lease, Proof}, ?LEASE_DS:prepare(State, ?CONV_A, ?PEER, 1000)
        ),
        ?assertEqual(
            [{organization_direct_text, ?CONV_A, ?PEER}], lists:reverse(get(issues))
        ),
        ?assertEqual(
            [{organization_direct_text, ?CONV_A, ?PEER}], lists:reverse(get(verifies))
        ),
        ?assertEqual({ok, Lease, Proof}, ?LEASE_DS:get(State, ?CONV_A, ?PEER, 1000)),
        ?assertEqual(1, length(get(issues))),
        ?assertEqual(
            {ok, Lease, Proof}, ?LEASE_DS:get(State, ?CONV_B, ?PEER, 1000)
        ),
        ?assertEqual(
            [
                {organization_direct_text, ?CONV_A, ?PEER},
                {organization_direct_text, ?CONV_B, ?PEER}
            ],
            lists:reverse(get(issues))
        ),
        ok = ?LEASE_DS:clear(State, ?CONV_A, ?PEER),
        ?assertEqual({ok, Lease, Proof}, ?LEASE_DS:get(State, ?CONV_A, ?PEER, 1000)),
        ?assertEqual(3, length(get(issues)))
    after
        ?LEASE_DS:clear(),
        catch meck:unload(msg_journal_auth_lease),
        erase(issues),
        erase(verifies)
    end.

reanchor_renews_expiring_cached_lease_test() ->
    State = state(),
    Lease = {#{until_mono => erlang:monotonic_time(millisecond) + 500}, <<0:256>>},
    Proof = #{actor => ?SENDER, subject => ?PEER, aud => c2c_send},
    _ = code:ensure_loaded(msg_journal_auth_lease),
    _ = code:ensure_loaded(imboy_cache),
    meck:new(msg_journal_auth_lease, [non_strict, no_link]),
    meck:new(imboy_cache, [non_strict, no_link]),
    put(issues, 0),
    meck:expect(msg_journal_auth_lease, issue, fun(_State, _Purpose, _Ttl, _Timeout) ->
        put(issues, get(issues) + 1),
        {ok, Lease}
    end),
    meck:expect(msg_journal_auth_lease, verify, fun(_Lease, _State, _Purpose) ->
        {ok, Proof}
    end),
    meck:expect(imboy_cache, set, fun(Key, Value, _Ttl) ->
        put({cache, Key}, Value),
        ok
    end),
    meck:expect(imboy_cache, get, fun(Key) ->
        case get({cache, Key}) of
            undefined -> undefined;
            Value -> {ok, Value}
        end
    end),
    meck:expect(imboy_cache, delete, fun(Key) ->
        erase({cache, Key}),
        ok
    end),
    try
        ?LEASE_DS:clear(),
        put(issues, 0),
        {ok, Lease, Proof} = ?LEASE_DS:prepare(State, ?CONV_A, ?PEER, 1000),
        ?assertEqual(1, get(issues)),
        ok = ?LEASE_DS:reanchor(State, 2040, 1000),
        ?assertEqual(2, get(issues)),
        ?assertEqual({ok, Lease, Proof}, ?LEASE_DS:get(State, ?CONV_A, ?PEER, 1000))
    after
        ?LEASE_DS:clear(),
        catch meck:unload(imboy_cache),
        catch meck:unload(msg_journal_auth_lease),
        erase(issues),
        lists:foreach(
            fun({Key, _}) ->
                case Key of
                    {cache, _} -> erase(Key);
                    _ -> ok
                end
            end,
            get()
        )
    end.

state() ->
    #{
        current_uid => ?SENDER,
        auth_did => <<"did-11">>,
        journal_session_id => binary:copy(<<"s">>, 64)
    }.
