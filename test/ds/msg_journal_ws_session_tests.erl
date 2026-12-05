-module(msg_journal_ws_session_tests).
-include_lib("eunit/include/eunit.hrl").

default_session_is_not_enrolled_test() ->
    Previous = application:get_env(imboy, journal_native_session_enabled),
    try
        application:set_env(imboy, journal_native_session_enabled, false),
        State = #{auth_did => <<"test-device">>, token_type => <<"tk">>, journal_session_id => <<"test-session">>},
        ?assertEqual({ok, State}, msg_journal_ws_session:attach(State)),
        ?assertEqual({active, State}, msg_journal_ws_session:heartbeat(active, State)),
        ?assertEqual(unavailable, msg_journal_ws_session:heartbeat(unavailable, State)),
        ?assertEqual(revoked, msg_journal_ws_session:heartbeat(revoked, State))
    after
        restore_setting(Previous)
    end.

enrolled_mode_has_no_unsigned_fallback_test() ->
    Previous = application:get_env(imboy, journal_native_session_enabled),
    meck:new(msg_journal_auth_lease, [non_strict]),
    try
        application:set_env(imboy, journal_native_session_enabled, true),
        meck:expect(msg_journal_auth_lease, issue, 4, {error, fence_rejected}),
        State = #{current_uid => 123},
        ?assertEqual({error, unavailable}, msg_journal_ws_session:attach(State)),
        ?assertEqual(unavailable, msg_journal_ws_session:heartbeat(active, State))
    after
        meck:unload(msg_journal_auth_lease),
        restore_setting(Previous)
    end.

lease_expiring_during_quorum_check_does_not_keep_socket_test() ->
    Previous = application:get_env(imboy, journal_native_session_enabled),
    meck:new(msg_journal_auth_lease, [non_strict]),
    meck:new(imboy_journal, [non_strict]),
    try
        application:set_env(imboy, journal_native_session_enabled, true),
        State = #{auth_did => <<"test-device">>, token_type => <<"tk">>,
                  journal_session_id => <<"server-bound-session">>, journal_session_lease => test_handle},
        Proof = #{expires_at_ms => erlang:system_time(millisecond) + 5000},
        meck:expect(msg_journal_auth_lease, verify, 3, meck:seq([{ok, Proof}, {error, expired}])),
        meck:expect(imboy_journal, check_session_lease, fun(_, _) -> {ok, ok, member} end),
        ?assertEqual(unavailable, msg_journal_ws_session:heartbeat(unavailable, State)),
        ?assertEqual(2, meck:num_calls(msg_journal_auth_lease, verify, [test_handle, State, ordinary_session])),
        ?assertEqual(1, meck:num_calls(imboy_journal, check_session_lease, [Proof, '_']))
    after
        meck:unload(imboy_journal),
        meck:unload(msg_journal_auth_lease),
        restore_setting(Previous)
    end.

postgres_failure_during_renewal_keeps_only_verified_restricted_session_test() ->
    Previous = application:get_env(imboy, journal_native_session_enabled),
    meck:new(msg_journal_auth_lease, [non_strict]),
    meck:new(imboy_journal, [non_strict]),
    try
        application:set_env(imboy, journal_native_session_enabled, true),
        State = #{journal_session_lease => existing_lease},
        Proof = #{expires_at_ms => erlang:system_time(millisecond) + 5000},
        meck:expect(msg_journal_auth_lease, issue, 4, {error, lease_storage_unavailable}),
        meck:expect(msg_journal_auth_lease, verify, 3, {ok, Proof}),
        meck:expect(imboy_journal, check_session_lease, 2, {ok, ok, member}),
        ?assertEqual({active, State#{journal_restricted => true}},
                     msg_journal_ws_session:heartbeat(active, State)),
        ?assertEqual(unavailable, msg_journal_ws_session:heartbeat(active, #{})),
        meck:expect(imboy_journal, check_session_lease, 2, {ok, {error, lease_fence_mismatch}, member}),
        ?assertEqual(unavailable, msg_journal_ws_session:heartbeat(active, State)),
        meck:expect(msg_journal_auth_lease, issue, 4, {error, denied}),
        meck:expect(imboy_journal, check_session_lease, 2, {ok, ok, member}),
        ?assertEqual(unavailable, msg_journal_ws_session:heartbeat(active, State)),
        ?assertEqual(2, meck:num_calls(imboy_journal, check_session_lease, [Proof, '_']))
    after
        meck:unload(imboy_journal),
        meck:unload(msg_journal_auth_lease),
        restore_setting(Previous)
    end.

restricted_connection_drops_unchecked_delivery_test() ->
    State = #{journal_restricted => true, current_uid => 123},
    ?assertEqual({ok, State, hibernate}, websocket_handler:websocket_info({reply, #{<<"id">> => <<"unverified">>}}, State)),
    ?assertEqual({ok, State, hibernate}, websocket_handler:websocket_info({timeout, make_ref(), <<"unverified">>}, State)),
    ?assertEqual({stop, State}, websocket_handler:websocket_info(stop, State)).

restore_setting(undefined) -> application:unset_env(imboy, journal_native_session_enabled);
restore_setting({ok, Value}) -> application:set_env(imboy, journal_native_session_enabled, Value).
