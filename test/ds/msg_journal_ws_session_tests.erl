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

send_side_proof_renews_only_an_expired_local_lease_from_pg_facts_test() ->
    PreviousTenant = application:get_env(imboy, journal_lease_tenant),
    application:set_env(imboy, journal_lease_tenant, {dedicated, <<"tenant-test">>}),
    meck:new(msg_journal_auth_lease, [non_strict]),
    try
        Stored = {#{proof => #{stored => true}}, <<0:256>>},
        Renewed = {#{proof => #{renewed => true}}, <<1:256>>},
        State = #{journal_session_lease => Stored},
        Issued = fun() -> meck:num_calls(msg_journal_auth_lease, issue_heartbeat, '_') end,
        %% A lease that still verifies is used as is: a valid send adds no PG read.
        meck:expect(msg_journal_auth_lease, verify, 3, {ok, stored_proof}),
        ?assertEqual({ok, stored_proof}, msg_journal_ws_session:group_text_proof(State)),
        ?assertEqual({ok, stored_proof}, msg_journal_ws_session:send_proof(State)),
        ?assertEqual({ok, stored_proof}, msg_journal_ws_session:proof(State)),
        ?assertEqual(0, Issued()),
        %% Expired: renew exactly as a heartbeat would (same State, TTL, timeout),
        %% then verify the renewed lease for the requested purpose.
        Verify = fun
            (Lease, _, Purpose) when
                Lease =:= Stored, Purpose =:= ordinary_group_text;
                Lease =:= Stored, Purpose =:= ordinary_session
            ->
                {error, expired};
            (Lease, #{journal_session_lease := Lease}, _) ->
                {ok, renewed_proof}
        end,
        meck:expect(msg_journal_auth_lease, verify, Verify),
        Ttl = application:get_env(imboy, journal_lease_ttl_seconds, 2040),
        Timeout = application:get_env(imboy_journal, default_timeout, 5000),
        meck:expect(msg_journal_auth_lease, issue_heartbeat, fun(S, T, S_) when
            S =:= State, T =:= Ttl, S_ =:= Timeout
        ->
            {ok, Renewed}
        end),
        ?assertEqual({ok, renewed_proof}, msg_journal_ws_session:group_text_proof(State)),
        ?assertEqual({ok, renewed_proof}, msg_journal_ws_session:send_proof(State)),
        ?assertEqual(2, Issued()),
        %% The handler keeps its own copy: the stored lease is never replaced here.
        ?assertEqual(Stored, maps:get(journal_session_lease, State)),
        %% PostgreSQL still unreadable, or the session revoked there: no proof,
        %% and never a fallback to the expired lease.
        meck:expect(msg_journal_auth_lease, issue_heartbeat, 3, {error, lease_storage_unavailable}),
        ?assertEqual(
            {error, lease_storage_unavailable},
            msg_journal_ws_session:group_text_proof(State)
        ),
        meck:expect(msg_journal_auth_lease, issue_heartbeat, 3, {error, denied}),
        ?assertEqual({error, denied}, msg_journal_ws_session:send_proof(State)),
        ?assertEqual(4, Issued()),
        %% Any other verification failure is final: it is not retried by issuance.
        meck:expect(msg_journal_auth_lease, verify, 3, {error, invalid_lease}),
        ?assertEqual({error, invalid_lease}, msg_journal_ws_session:group_text_proof(State)),
        ?assertEqual(4, Issued()),
        %% The receive-side proof re-verifies the stored lease and never renews.
        meck:expect(msg_journal_auth_lease, verify, 3, {error, expired}),
        ?assertEqual({error, expired}, msg_journal_ws_session:proof(State)),
        ?assertEqual(4, Issued()),
        %% Neither does an issuer-bound lease on this node.
        ?assertEqual(
            {error, unavailable},
            msg_journal_ws_session:group_text_proof(State#{
                journal_session_lease => {lease_issuer, other}
            })
        ),
        ?assertEqual(4, Issued())
    after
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

heartbeat_and_attach_reanchor_cached_peers_only_when_pg_issuance_succeeds_test() ->
    PreviousTenant = application:get_env(imboy, journal_lease_tenant),
    application:set_env(imboy, journal_lease_tenant, {dedicated, <<"tenant-test">>}),
    meck:new(msg_journal_auth_lease, [non_strict]),
    meck:new(msg_journal_c2c_lease_cache, [non_strict]),
    try
        Sid = binary:copy(<<"s">>, 64),
        State = #{
            current_uid => 123,
            auth_did => <<"did">>,
            journal_session_id => Sid,
            journal_session_lease => old_lease
        },
        NewLease = {#{until_mono => erlang:monotonic_time(millisecond) + 2040000}, <<0:256>>},
        meck:expect(msg_journal_c2c_lease_cache, reanchor, 3, fun(_, _, _) -> ok end),
        meck:expect(msg_journal_auth_lease, issue_heartbeat, fun(S, 2040, _) when S =:= State ->
            {ok, NewLease}
        end),
        meck:expect(msg_journal_auth_lease, issue, fun(S, ordinary_session, 2040, _) when
            S =:= State
        ->
            {ok, NewLease}
        end),
        Reanchors = fun() -> meck:num_calls(msg_journal_c2c_lease_cache, reanchor, 3) end,
        %% Successful heartbeat issuance re-anchors cached peer leases.
        ?assertMatch({active, _}, msg_journal_ws_session:renew_heartbeat(State)),
        ?assertEqual(1, Reanchors()),
        [{_, {msg_journal_c2c_lease_cache, reanchor, [ReanchorState, Ttl, Budget]}, _}] =
            meck:history(msg_journal_c2c_lease_cache),
        ?assertEqual(Sid, maps:get(journal_session_id, ReanchorState)),
        ?assertEqual(2040, Ttl),
        ?assertEqual(1000, Budget),
        %% Successful attach does the same.
        ?assertMatch({ok, _}, msg_journal_ws_session:attach(State)),
        ?assertEqual(2, Reanchors()),
        %% Outage: issuance fails, so no peer re-anchor is attempted.
        meck:expect(msg_journal_auth_lease, issue_heartbeat, 3, {error, lease_storage_unavailable}),
        meck:expect(msg_journal_auth_lease, issue, 4, {error, lease_storage_unavailable}),
        meck:expect(msg_journal_auth_lease, verify, 3, {error, expired}),
        ?assertEqual(unavailable, msg_journal_ws_session:renew_heartbeat(State)),
        ?assertEqual({error, unavailable}, msg_journal_ws_session:attach(State)),
        ?assertEqual(2, Reanchors())
    after
        meck:unload(msg_journal_c2c_lease_cache),
        meck:unload(msg_journal_auth_lease),
        restore_tenant(PreviousTenant)
    end.

%% PG30 W-1：冷节点（缓存/peer 都无证明）+ PG 不可用的重连，凭 Journal(Ra) 已记录的
%% active fence 受限重签 → 以「受限会话」准入（与缓存租约分支同形），不是全功能会话。
%% 撤权 fence / 全新会话被 Ra 拒绝；温会话路径（attach/1、heartbeat(active, _)）
%% 不走降级，保持上面两条既有契约。
cold_node_reconnect_degrades_to_restricted_session_from_ra_fences_test() ->
    PreviousTenant = application:get_env(imboy, journal_lease_tenant),
    application:set_env(imboy, journal_lease_tenant, {dedicated, <<"tenant-test">>}),
    Modules = [imboy_cache, imboy_cluster, msg_journal_auth_lease, imboy_journal],
    lists:foreach(fun(Module) -> meck:new(Module, [non_strict]) end, Modules),
    try
        Identity = #{
            current_uid => 123,
            auth_did => <<"did">>,
            journal_session_id => binary:copy(<<"s">>, 64)
        },
        Proof = #{expires_at_ms => erlang:system_time(millisecond) + 15000},
        meck:expect(imboy_cache, get, 1, undefined),
        meck:expect(imboy_cache, set, fun(_, _, _) -> ok end),
        meck:expect(imboy_cluster, get_cluster_nodes_from_config, fun() -> [] end),
        meck:expect(msg_journal_auth_lease, issue, 4, {error, lease_storage_unavailable}),
        meck:expect(msg_journal_auth_lease, issue_restricted_offline, 3, {ok, degraded_lease}),
        meck:expect(msg_journal_auth_lease, verify, 3, {ok, Proof}),
        meck:expect(imboy_journal, check_session_lease, 2, {ok, ok, member}),
        Restricted = Identity#{journal_session_lease => degraded_lease, journal_restricted => true},
        Degraded = fun() ->
            meck:num_calls(msg_journal_auth_lease, issue_restricted_offline, '_')
        end,
        ?assertEqual({ok, Restricted}, msg_journal_ws_session:reconnect_http(Identity)),
        ?assertEqual(1, Degraded()),
        ?assertEqual({ok, Restricted}, msg_journal_ws_session:reconnect(Identity)),
        %% 受限会话的 attach 只做 Ra 复核，不再向 PG 重签，也不降级重签
        ?assertEqual({ok, Restricted}, msg_journal_ws_session:attach(Restricted)),
        ?assertEqual(2, Degraded()),
        %% HTTP 面复用同一降级租约（经 reconnect_http，去掉受限标记）
        ?assertEqual(
            {ok, maps:remove(journal_restricted, Restricted)},
            msg_journal_ws_session:authorize_http(Identity)
        ),
        %% 无 fence（全新会话）或撤权 fence：Ra 不给版本 → 拒绝（fail-closed）
        meck:expect(msg_journal_auth_lease, issue_restricted_offline, 3, {error, denied}),
        ?assertEqual({error, unavailable}, msg_journal_ws_session:reconnect_http(Identity)),
        %% Ra 复核判撤权：revoked
        meck:expect(msg_journal_auth_lease, issue_restricted_offline, 3, {ok, revoked_fence_lease}),
        meck:expect(
            imboy_journal, check_session_lease, 2, {ok, {error, lease_fence_mismatch}, member}
        ),
        ?assertEqual({error, revoked}, msg_journal_ws_session:reconnect_http(Identity)),
        ?assertEqual({error, unavailable}, msg_journal_ws_session:reconnect(Identity))
    after
        lists:foreach(fun meck:unload/1, Modules),
        restore_tenant(PreviousTenant)
    end.

group_send_renews_stale_policy_snapshot_once_test() ->
    PreviousTenant = application:get_env(imboy, journal_lease_tenant),
    application:set_env(imboy, journal_lease_tenant, {dedicated, <<"tenant-test">>}),
    Stored = {#{proof => #{stored => true}}, <<0:256>>},
    Renewed = {#{proof => #{renewed => true}}, <<1:256>>},
    State = #{journal_session_lease => Stored},
    meck:new(msg_journal_auth_lease, [non_strict]),
    try
        meck:expect(msg_journal_auth_lease, issue_heartbeat, 3, {ok, Renewed}),
        lists:foreach(
            fun({Attempt, Expected}) ->
                meck:expect(msg_journal_auth_lease, verify, fun
                    (Lease, _, ordinary_group_text) when Lease =:= Stored ->
                        {error, plaintext_policy_unavailable};
                    (Lease, #{journal_session_lease := Lease}, ordinary_group_text) when
                        Lease =:= Renewed
                    ->
                        Expected
                end),
                ?assertEqual(Expected, msg_journal_ws_session:group_text_proof(State)),
                ?assertEqual(Attempt, meck:num_calls(msg_journal_auth_lease, issue_heartbeat, '_'))
            end,
            [{1, {ok, renewed_proof}}, {2, {error, plaintext_policy_unavailable}}]
        )
    after
        meck:unload(msg_journal_auth_lease),
        restore_tenant(PreviousTenant)
    end.
