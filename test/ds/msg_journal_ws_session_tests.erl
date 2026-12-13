-module(msg_journal_ws_session_tests).
-include_lib("eunit/include/eunit.hrl").

native_session_without_tenant_keeps_legacy_auth_test() ->
    PreviousTenant = application:get_env(imboy, journal_lease_tenant),
    application:unset_env(imboy, journal_lease_tenant),
    try
        State = #{auth_did => <<"test-device">>},
        ?assertEqual({ok, State}, msg_journal_ws_session:attach(State)),
        ?assertEqual({active, State}, msg_journal_ws_session:heartbeat(active, State)),
        ?assertEqual(unavailable, msg_journal_ws_session:heartbeat(unavailable, State))
    after
        restore_tenant(PreviousTenant)
    end.

web_human_session_does_not_use_journal_test() ->
    PreviousTenant = application:get_env(imboy, journal_lease_tenant),
    application:set_env(imboy, journal_lease_tenant, {dedicated, <<"tenant-test">>}),
    try
        State = #{surface => web_human, auth_did => <<"test-device">>},
        ?assertEqual({ok, State}, msg_journal_ws_session:attach(State)),
        ?assertEqual({active, State}, msg_journal_ws_session:heartbeat(active, State)),
        ?assertEqual(unavailable, msg_journal_ws_session:heartbeat(unavailable, State)),
        ?assertEqual(revoked, msg_journal_ws_session:heartbeat(revoked, State))
    after
        restore_tenant(PreviousTenant)
    end.

web_session_attach_issues_receive_lease_for_bound_websocket_test() ->
    Tenant = application:get_env(imboy, journal_lease_tenant),
    application:set_env(imboy, journal_lease_tenant, {dedicated, <<"test-tenant">>}),
    meck:new(msg_journal_auth_lease, [non_strict]),
    try
        State = #{
            surface => web_human,
            jwt_purpose => web_human,
            web_auth => ws,
            current_uid => 123,
            auth_did => <<"test-device">>,
            current_did => <<"test-device">>,
            device_session_id => 456,
            journal_session_id => binary:copy(<<"0">>, 64)
        },
        meck:expect(msg_journal_auth_lease, issue, fun(S, web_c2c_receive, _, _) when S =:= State ->
            {ok, test_lease}
        end),
        ?assertEqual(
            {ok, State#{journal_session_lease => test_lease}},
            msg_journal_ws_session:attach(State)
        ),
        ?assertEqual(1, meck:num_calls(msg_journal_auth_lease, issue, '_')),
        WrongSurface = State#{web_auth => access},
        ?assertEqual({ok, WrongSurface}, msg_journal_ws_session:attach(WrongSurface)),
        ?assertEqual(1, meck:num_calls(msg_journal_auth_lease, issue, '_'))
    after
        meck:unload(msg_journal_auth_lease),
        restore_tenant(Tenant)
    end.

native_session_lease_rejects_unsigned_fallback_test() ->
    PreviousTenant = application:get_env(imboy, journal_lease_tenant),
    application:set_env(imboy, journal_lease_tenant, {dedicated, <<"tenant-test">>}),
    meck:new(msg_journal_auth_lease, [non_strict]),
    try
        meck:expect(msg_journal_auth_lease, issue, 4, {error, fence_rejected}),
        State = #{current_uid => 123},
        ?assertEqual({error, unavailable}, msg_journal_ws_session:attach(State)),
        ?assertEqual(unavailable, msg_journal_ws_session:heartbeat(active, State))
    after
        meck:unload(msg_journal_auth_lease),
        restore_tenant(PreviousTenant)
    end.

lease_expiring_during_quorum_check_does_not_keep_socket_test() ->
    PreviousTenant = application:get_env(imboy, journal_lease_tenant),
    application:set_env(imboy, journal_lease_tenant, {dedicated, <<"tenant-test">>}),
    meck:new(msg_journal_auth_lease, [non_strict]),
    meck:new(imboy_journal, [non_strict]),
    try
        State = #{
            auth_did => <<"test-device">>,
            token_type => <<"tk">>,
            journal_session_id => <<"server-bound-session">>,
            journal_session_lease => test_handle
        },
        Proof = #{expires_at_ms => erlang:system_time(millisecond) + 5000},
        meck:expect(msg_journal_auth_lease, verify, 3, meck:seq([{ok, Proof}, {error, expired}])),
        meck:expect(imboy_journal, check_session_lease, fun(_, _) -> {ok, ok, member} end),
        ?assertEqual(unavailable, msg_journal_ws_session:heartbeat(unavailable, State)),
        ?assertEqual(
            2,
            meck:num_calls(msg_journal_auth_lease, verify, [test_handle, State, ordinary_session])
        ),
        ?assertEqual(1, meck:num_calls(imboy_journal, check_session_lease, [Proof, '_'])),
        NextWindow = Proof#{expires_at_ms => maps:get(expires_at_ms, Proof) + 5000},
        meck:expect(msg_journal_auth_lease, verify, 3, meck:seq([{ok, Proof}, {ok, NextWindow}])),
        ?assertEqual(
            {active, State#{journal_restricted => true}},
            msg_journal_ws_session:heartbeat(unavailable, State)
        ),
        ChangedFence = NextWindow#{versions => #{device => 2}},
        meck:expect(msg_journal_auth_lease, verify, 3, meck:seq([{ok, Proof}, {ok, ChangedFence}])),
        ?assertEqual(unavailable, msg_journal_ws_session:heartbeat(unavailable, State))
    after
        meck:unload(imboy_journal),
        meck:unload(msg_journal_auth_lease),
        restore_tenant(PreviousTenant)
    end.

postgres_failure_during_renewal_keeps_only_verified_restricted_session_test() ->
    PreviousTenant = application:get_env(imboy, journal_lease_tenant),
    application:set_env(imboy, journal_lease_tenant, {dedicated, <<"tenant-test">>}),
    meck:new(msg_journal_auth_lease, [non_strict]),
    meck:new(imboy_journal, [non_strict]),
    try
        State = #{journal_session_lease => existing_lease},
        Proof = #{expires_at_ms => erlang:system_time(millisecond) + 5000},
        meck:expect(msg_journal_auth_lease, issue, 4, {error, lease_storage_unavailable}),
        meck:expect(msg_journal_auth_lease, verify, 3, {ok, Proof}),
        meck:expect(imboy_journal, check_session_lease, 2, {ok, ok, member}),
        ?assertEqual(
            {active, State#{journal_restricted => true}},
            msg_journal_ws_session:heartbeat(active, State)
        ),
        ?assertEqual(unavailable, msg_journal_ws_session:heartbeat(active, #{})),
        meck:expect(
            imboy_journal, check_session_lease, 2, {ok, {error, lease_fence_mismatch}, member}
        ),
        ?assertEqual(unavailable, msg_journal_ws_session:heartbeat(active, State)),
        meck:expect(msg_journal_auth_lease, issue, 4, {error, denied}),
        meck:expect(msg_journal_auth_lease, issue_heartbeat, 3, {error, denied}),
        meck:expect(imboy_journal, check_session_lease, 2, {ok, ok, member}),
        ?assertEqual(unavailable, msg_journal_ws_session:heartbeat(active, State)),
        ?assertEqual(2, meck:num_calls(imboy_journal, check_session_lease, [Proof, '_'])),
        ?assertEqual(revoked, msg_journal_ws_session:renew_heartbeat(State)),
        meck:expect(msg_journal_auth_lease, issue_heartbeat, 3, {error, lease_storage_unavailable}),
        ?assertEqual(
            {active, State#{journal_restricted => true}},
            msg_journal_ws_session:renew_heartbeat(State)
        ),
        meck:expect(msg_journal_auth_lease, verify, 3, {error, expired}),
        ?assertEqual(unavailable, msg_journal_ws_session:renew_heartbeat(State))
    after
        meck:unload(imboy_journal),
        meck:unload(msg_journal_auth_lease),
        restore_tenant(PreviousTenant)
    end.

http_reconnect_distinguishes_confirmed_revocation_from_unavailability_test() ->
    PreviousTenant = application:get_env(imboy, journal_lease_tenant),
    application:set_env(imboy, journal_lease_tenant, {dedicated, <<"tenant-test">>}),
    Modules = [imboy_cache, msg_journal_auth_lease, imboy_journal],
    lists:foreach(fun(Module) -> meck:new(Module, [non_strict]) end, Modules),
    try
        Identity = #{journal_session_id => <<"test-session">>},
        Cached = Identity#{journal_session_lease => cached_lease},
        Proof = #{expires_at_ms => erlang:system_time(millisecond) + 15000},
        meck:expect(imboy_cache, get, 1, {ok, cached_lease}),
        meck:expect(msg_journal_auth_lease, verify, 3, {ok, Proof}),
        meck:expect(imboy_journal, check_session_lease, 2, {ok, ok, member}),
        ?assertEqual(
            {ok, Cached#{journal_restricted => true}},
            msg_journal_ws_session:reconnect_http(Identity)
        ),
        ?assertEqual({ok, Cached}, msg_journal_ws_session:authorize_http(Identity)),
        meck:expect(
            imboy_journal, check_session_lease, 2, {ok, {error, lease_fence_mismatch}, member}
        ),
        ?assertEqual({error, revoked}, msg_journal_ws_session:reconnect_http(Identity)),
        ?assertEqual({error, revoked}, msg_journal_ws_session:authorize_http(Identity)),
        ?assertEqual({error, unavailable}, msg_journal_ws_session:reconnect(Identity)),
        meck:expect(imboy_journal, check_session_lease, 2, {timeout, member}),
        ?assertEqual({error, unavailable}, msg_journal_ws_session:reconnect_http(Identity))
    after
        lists:foreach(fun meck:unload/1, Modules),
        restore_tenant(PreviousTenant)
    end.

restore_tenant(undefined) -> application:unset_env(imboy, journal_lease_tenant);
restore_tenant({ok, Value}) -> application:set_env(imboy, journal_lease_tenant, Value).

restricted_connection_drops_unchecked_delivery_test() ->
    State = #{journal_restricted => true, current_uid => 123},
    ?assertEqual(
        {ok, State, hibernate},
        websocket_handler:websocket_info({reply, #{<<"id">> => <<"unverified">>}}, State)
    ),
    ?assertEqual(
        {ok, State, hibernate},
        websocket_handler:websocket_info({timeout, make_ref(), <<"unverified">>}, State)
    ),
    ?assertEqual({stop, State}, websocket_handler:websocket_info(stop, State)).
