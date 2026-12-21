-module(msg_journal_m07_ws_session_drill_tests).
-include_lib("eunit/include/eunit.hrl").
-include("imboy_frame.hrl").
-export([ws_session_drill/1]).

%% M07: WebSocket Session Lease — real-Cowboy-handler drill against the real
%% single-node Ra journal with PostgreSQL absent entirely. The periphery PG
%% seams (lease facts read, device liveness) are mocked at their exact
%% boundaries, so every journal-side call below (issue/verify/check/ensure/
%% fence publish) is a real replicated Ra command — including across a real
%% journal application restart (WAL recovery of lease fences).
%%
%% Covers the M07 checklist legs that the mock-level suite
%% (test/ds/msg_journal_ws_session_tests.erl) and the Cowboy CT flow suite
%% (websocket_connection_flow_SUITE) leave open: attach/renewal/quorum
%% liveness/revocation propagation/expiration/journal-restart recovery on the
%% real journal, plus v1/v2 restricted-heartbeat parity at handler level.
%% Handshake/admission/reconnection/legacy-compat transport evidence stays in
%% websocket_connection_flow_SUITE (cited in the M07 receipt).

ws_session_drill_test_() ->
    {timeout, 120, fun() ->
        Paths = [filename:absname(P) || P <- code:get_path(), filelib:is_dir(P)],
        Opts = #{connection => standard_io, args => ["+S", "2", "-pa" | lists:reverse(Paths)]},
        Dir = filename:join(
            imboy_eunit_tmp:root(),
            "imboy-m07-" ++ os:getpid() ++ "-" ++
                integer_to_list(erlang:unique_integer([positive]))
        ),
        ok = file:make_dir(Dir),
        try
            {ok, Peer, _} = peer:start_link(Opts),
            try
                ok = peer:call(Peer, ?MODULE, ws_session_drill, [Dir], 110000)
            after
                peer:stop(Peer)
            end
        after
            ok = file:del_dir_r(Dir)
        end
    end}.

ws_session_drill(Dir) ->
    ok = file:set_cwd(Dir),
    ok = application:load(imboy_journal),
    ok = application:set_env(imboy_journal, data_dir, filename:join(Dir, "journal")),
    {ok, _} = application:ensure_all_started(imboy_journal),
    Tenant = <<"m07">>,
    ok = application:set_env(imboy, journal_lease_tenant, {dedicated, Tenant}),
    ok = application:set_env(imboy, jwt_key, crypto:strong_rand_bytes(32)),
    PrevTtl = application:get_env(imboy, journal_lease_ttl_seconds),

    %% PG seams only: the journal facts read (healthy at issue time) and the
    %% device liveness query. The latter always raises, which is exactly the
    %% "PG down" signal websocket_ds:heartbeat_status/1 propagates as
    %% `unavailable` (user_device_ds:native_status/2 catch-all) — never as
    %% `revoked`, the anti-requirement under test.
    ok = meck:new(msg_journal_lease_repo, [non_strict, no_link]),
    ok = meck:new(user_device_repo, [non_strict, no_link]),
    meck:expect(msg_journal_lease_repo, read, 5, fun(_, _, _, _, _) ->
        {ok, #{now_ms => erlang:system_time(millisecond), profile => [], capabilities => []}}
    end),
    meck:expect(user_device_repo, is_active_native, 2, fun(_, _) ->
        erlang:error(pg_down_simulated)
    end),

    State = state(7701, <<"m07-device">>),

    %% --- L1 Session Attach: real lease issued against real Ra -------------
    {ok, St1} = msg_journal_ws_session:attach(State),
    true = is_map_key(journal_session_lease, St1),
    false = is_map_key(journal_restricted, St1),

    %% --- L2 PG-down liveness: restricted heartbeat survives on the quorum -
    {active, St2} = msg_journal_ws_session:heartbeat(unavailable, St1),
    true = maps:get(journal_restricted, St2, false),

    %% --- L3 handler v1 heartbeats under PG-down liveness -----------------
    %% 2026-12-07（f6e97c5ad）起 heartbeat_reply → renew_heartbeat/1 的续租
    %% 走 PG-backed lease-facts 事实门（read_authorization 在 writable
    %% primary 复验 user/device/session/relation），续租成功即解除受限；
    %% 真正全库停机时该事实门失败 → lease_storage_unavailable →
    %% heartbeat(unavailable) 保持受限（受限续命由 mock 级套件覆盖）。
    %% 本夹具的 PG-down 只打 liveness seam，lease-facts seam 健康，
    %% 故 handler 心跳续租成功 → 受限解除。受限态业务帧 fail-closed
    %% 覆盖移到 L3b：先以 heartbeat(unavailable) 重新进入受限态。
    {reply, {text, <<"PONG">>}, St3a, hibernate} =
        websocket_handler:websocket_handle({text, <<"PING">>}, St2),
    {reply, {text, <<"pong">>}, St3b, hibernate} =
        websocket_handler:websocket_handle({text, <<"ping">>}, St3a),
    false = is_map_key(journal_restricted, St3b),

    %% --- L3b restricted business frame is refused (fail-closed) ----------
    {active, St3r} = msg_journal_ws_session:heartbeat(unavailable, St3b),
    true = maps:get(journal_restricted, St3r, false),
    {reply, {text, Refusal}, _St3c, hibernate} =
        websocket_handler:websocket_handle({text, <<"{\"action\":\"im\"}">>}, St3r),
    true = binary:match(Refusal, <<"service_unavailable">>) =/= nomatch,

    %% --- L4 handler v2 heartbeat parity (same lease/quorum path) ----------
    V2State = St3r#{framing => v2},
    {reply, {binary, PongBin}, St4, hibernate} =
        websocket_handler:websocket_handle({binary, imboy_frame:heartbeat_ping(16#05AA)}, V2State),
    {ok, #imboy_frame{type = ?FRAME_TYPE_HEARTBEAT_PONG, payload = <<16#05AA:16/big-unsigned>>}} =
        imboy_codec:unwrap_v2_frame(PongBin),
    false = is_map_key(journal_restricted, St4),

    %% --- L5 Lease Renewal: active heartbeat re-issues a fresh lease -------
    {_, Sig2} = maps:get(journal_session_lease, St2),
    timer:sleep(2),
    {active, St5} = msg_journal_ws_session:heartbeat(active, St4),
    false = is_map_key(journal_restricted, St5),
    {_, Sig5} = maps:get(journal_session_lease, St5),
    true = Sig5 =/= Sig2,

    %% --- L6 Revocation propagation (real two-phase fence rotation) -------
    ok = msg_journal_lease_revoke:rotate_key_sync({user, 7701}, 8000),
    %% The pre-rotation lease must now fail closed on the PG-down path
    %% (handler closes 1013). The active path is unreachable for a revoked
    %% session in production: websocket_ds:heartbeat_status/1 reads the PG
    %% epoch/device state, which reports revoked (4001) after the same
    %% revocation entries that publish the fence. What the active path does
    %% prove here is renewal semantics: issue always lands on the CURRENT
    %% fence versions, never on the stale proof.
    unavailable = msg_journal_ws_session:heartbeat(unavailable, St5),
    {active, St5x} = msg_journal_ws_session:heartbeat(active, St5),
    {ok, _Proof5x} = msg_journal_auth_lease:verify(
        maps:get(journal_session_lease, St5x), St5x, ordinary_session
    ),
    {active, _} = msg_journal_ws_session:heartbeat(unavailable, St5x),
    %% Re-authentication after the rotation lands a fresh lease.
    {ok, St6} = msg_journal_ws_session:attach(State),
    {active, St6r} = msg_journal_ws_session:heartbeat(unavailable, St6),
    true = maps:get(journal_restricted, St6r, false),

    %% --- L7 Expiration: 1s TTL lease dies on the replicated clock --------
    ok = application:set_env(imboy, journal_lease_ttl_seconds, 1),
    {ok, St7} = msg_journal_ws_session:attach(State),
    timer:sleep(1100),
    unavailable = msg_journal_ws_session:heartbeat(unavailable, St7),
    restore_ttl(PrevTtl),

    %% --- L8 Quorum unavailable: journal down = fail-closed everywhere ----
    ok = application:stop(imboy_journal),
    unavailable = msg_journal_ws_session:heartbeat(unavailable, St6),
    {error, unavailable} = msg_journal_ws_session:attach(State),

    %% --- L9 Backend/journal restart recovery (WAL-persisted fences) ------
    {ok, _} = application:ensure_all_started(imboy_journal),
    {ok, St9} = msg_journal_ws_session:attach(State),
    {active, St9r} = msg_journal_ws_session:heartbeat(unavailable, St9),
    true = maps:get(journal_restricted, St9r, false),

    %% --- L10 Old-client compatibility: no tenant = untouched legacy path -
    PrevTenant = application:get_env(imboy, journal_lease_tenant),
    application:unset_env(imboy, journal_lease_tenant),
    try
        Legacy = #{auth_did => <<"m07-legacy">>, current_uid => 7702},
        {ok, Legacy} = msg_journal_ws_session:attach(Legacy),
        {active, Legacy} = msg_journal_ws_session:heartbeat(active, Legacy),
        %% PG down without a lease: unavailable (1013), never silently active.
        unavailable = msg_journal_ws_session:heartbeat(unavailable, Legacy)
    after
        restore_tenant(PrevTenant)
    end,

    ok = meck:unload(user_device_repo),
    ok = meck:unload(msg_journal_lease_repo),
    restore_ttl(PrevTtl),
    ok.

state(Uid, Did) ->
    #{
        current_uid => Uid,
        auth_did => Did,
        token_type => <<"tk">>,
        session_epoch => 1,
        journal_session_id => binary:copy(<<"m">>, 64),
        token_expire_at => erlang:system_time(second) + 3600
    }.

restore_tenant(undefined) -> application:unset_env(imboy, journal_lease_tenant);
restore_tenant({ok, Value}) -> application:set_env(imboy, journal_lease_tenant, Value).

restore_ttl(undefined) -> application:unset_env(imboy, journal_lease_ttl_seconds);
restore_ttl({ok, Value}) -> application:set_env(imboy, journal_lease_ttl_seconds, Value).
