-module(msg_journal_ws_session).
-moduledoc """
WebSocket session liveness during a PostgreSQL interruption.
Only a server-issued local handle and a fresh majority decision can keep the
connection alive while the ordinary authentication check is unavailable.
The handler restricts this state to heartbeats and separately authorized
Journal notifications. A heartbeat does not grant permission to send a message.
A send renews an expired lease only from PG-backed facts, as a heartbeat does.
A successful attach or heartbeat also re-anchors cached per-peer C2C leases
from the same PG-backed facts so they span a 30 min outage.
A cold node admits a reconnecting session restricted by re-issuing its handle
from the Journal's own active fences; a revoked or unknown fence is refused.
""".
-define(C2C_REANCHOR_BUDGET_MS, 1000).
-export([
    attach/1,
    heartbeat/2,
    renew_heartbeat/1,
    authorize_http/1,
    reconnect/1,
    reconnect_http/1,
    issuer_proof/2,
    lease_peers/0,
    peer_identity/1,
    proof/1,
    send_proof/1,
    group_text_proof/1,
    same_authority/2
]).

-spec attach(map()) -> {ok, map()} | {error, unavailable}.
attach(#{journal_restricted := true} = State) ->
    case check_offline(State) of
        {active, Verified} -> {ok, Verified};
        unavailable -> {error, unavailable}
    end;
attach(State) ->
    case attach_session(State) of
        {ok, Next} = Result ->
            reanchor_peer_leases(Next),
            Result;
        {error, _} ->
            {error, unavailable}
    end.

attach_session(State) ->
    case enabled(State) of
        true ->
            case issue(State) of
                {ok, Lease} ->
                    remember_http_lease(State, Lease),
                    {ok, maps:remove(journal_restricted, State#{journal_session_lease => Lease})};
                {error, _} = Error ->
                    Error
            end;
        false when is_map_key(journal_session_lease, State) -> {error, unavailable};
        false ->
            {ok, State}
    end.

-spec heartbeat(active | revoked | unavailable, map()) ->
    {active, map()} | revoked | unavailable.
heartbeat(revoked, _State) ->
    revoked;
heartbeat(active, State) ->
    %% A lease-capable native session does not fall back to a bare PG-authenticated
    %% session when its ordered controls are missing or revoked.
    case attach_session(State) of
        {ok, NextState} ->
            reanchor_peer_leases(NextState),
            {active, NextState};
        %% PostgreSQL can fail between the liveness query and lease renewal.
        {error, lease_storage_unavailable} ->
            heartbeat(unavailable, State);
        {error, _} ->
            unavailable
    end;
heartbeat(unavailable, #{journal_session_lease := _} = State) ->
    case enabled(State) of
        true -> check_offline(State);
        false -> unavailable
    end;
heartbeat(unavailable, _) ->
    unavailable.

%% The issuing query already checks the device and auth epoch together on the
%% writable primary. Avoid the generic PostgreSQL retry chain on every ping.
-spec renew_heartbeat(map()) -> {active, map()} | revoked | unavailable.
renew_heartbeat(#{journal_session_lease := _} = State) ->
    case enabled(State) of
        true ->
            Ttl = application:get_env(imboy, journal_lease_ttl_seconds, 2040),
            case msg_journal_auth_lease:issue_heartbeat(State, Ttl, timeout()) of
                {ok, Lease} ->
                    remember_http_lease(State, Lease),
                    Next = maps:remove(journal_restricted, State#{journal_session_lease => Lease}),
                    reanchor_peer_leases(Next),
                    {active, Next};
                {error, denied} ->
                    revoked;
                {error, lease_storage_unavailable} ->
                    heartbeat(unavailable, State);
                {error, _} ->
                    unavailable
            end;
        false ->
            unavailable
    end;
renew_heartbeat(State) ->
    heartbeat(websocket_ds:heartbeat_status(State), State).

%% The JWT identity is re-parsed by HTTP middleware. Cached grants stay on
%% their issuing node, and are checked against the live Ra fences on each use.
-spec authorize_http(map()) -> {ok, map()} | {error, revoked | unavailable}.
authorize_http(#{journal_session_id := Sid} = Identity) ->
    case imboy_cache:get(http_lease_key(Sid)) of
        {ok, Lease} ->
            Cached = Identity#{journal_session_lease => Lease},
            case proof(Cached) of
                {ok, _} -> confirm_http_lease(Cached);
                _ -> issue_http_lease(Identity)
            end;
        undefined ->
            issue_http_lease(Identity)
    end;
authorize_http(_) ->
    {error, unavailable}.

%% Only the issuing node interprets the grant's signed monotonic deadline.
%% The destination still checks Ra before it admits a restricted session.
-spec reconnect(map()) -> {ok, map()} | {error, unavailable}.
reconnect(Identity) ->
    case reconnect_http(Identity) of
        {error, revoked} -> {error, unavailable};
        Result -> Result
    end.

-spec reconnect_http(map()) -> {ok, map()} | {error, revoked | unavailable}.
reconnect_http(Identity) ->
    case reconnect_lease(Identity) of
        {ok, State} ->
            restricted_or_error(State);
        {error, unavailable} ->
            %% W-1 冷节点（PG30 验收）：缓存与 peer 都没有证明 → 先按常规向 PG 重签发；
            %% PG 事实门不可用时凭 Journal（Ra）已为该会话记录的 active fence 受限重签
            %% ——那正是它曾在 PG 校验通过并签发过的机器状态证明。撤权 fence 或全新
            %% 会话（无 fence）被 Ra 拒绝，fail-closed 不变；温会话心跳不在此列
            %% （PG 失败只进受限态，见 heartbeat/2）。
            %% 不经 issue_http_lease：那会在 Journal 也宕机时与 reconnect_http
            %% 互相递归（issue_http_lease 对 lease_storage_unavailable 又调回
            %% reconnect_http）。
            case attach_session(Identity) of
                {ok, State} ->
                    confirm_http_lease(State);
                {error, lease_storage_unavailable} ->
                    case issue_restricted_offline(Identity) of
                        {ok, State} -> restricted_or_error(State);
                        _ -> {error, unavailable}
                    end;
                _ ->
                    {error, unavailable}
            end
        %% reconnect_lease/1 的成功类型只有 {ok, _} | {error, unavailable}，不保留
        %% 不可达的 {error, _} 兜底子句（dialyzer can-never-match，同
        %% imboy_app:stop_listener/1 先例）：出现新错误形态时应显式扩其返回类型。
    end.

%% 受限会话 = 租约仍有效且 Ra 多数派确认 fence active；Ra 判撤权即 revoked。
restricted_or_error(State) ->
    case check_lease_authority(State) of
        {active, Verified} -> {ok, Verified};
        Reason -> {error, Reason}
    end.

issue_restricted_offline(State) ->
    Ttl = application:get_env(imboy, journal_lease_ttl_seconds, 2040),
    case msg_journal_auth_lease:issue_restricted_offline(State, Ttl, timeout()) of
        {ok, Lease} ->
            remember_http_lease(State, Lease),
            {ok, State#{journal_session_lease => Lease}};
        _ ->
            {error, unavailable}
    end.

reconnect_lease(#{journal_session_id := Sid} = Identity) ->
    case imboy_cache:get(http_lease_key(Sid)) of
        {ok, Lease} -> {ok, Identity#{journal_session_lease => Lease}};
        undefined -> reconnect_peer(Identity)
    end;
reconnect_lease(_) ->
    {error, unavailable}.

reconnect_peer(Identity) ->
    Claim = peer_identity(Identity),
    Peers = lease_peers(),
    Results = erpc:multicall(Peers, ?MODULE, issuer_proof, [Claim, session_purpose(Identity)], 750),
    case [Peer || {Peer, {ok, {ok, _}}} <- lists:zip(Peers, Results)] of
        [Issuer | _] ->
            {ok, Identity#{journal_session_lease => {lease_issuer, Issuer}}};
        [] ->
            {error, unavailable}
    end.

%% This endpoint is internal to already-connected, configured Backend peers.
%% It accepts no grant from the caller and never redirects to another issuer.
-spec issuer_proof(map(), ordinary_session | ordinary_group_text | web_c2c_receive) ->
    {ok, map()} | {error, atom()}.
issuer_proof(#{journal_session_id := Sid} = Identity, Purpose) when
    Purpose =:= ordinary_session; Purpose =:= ordinary_group_text; Purpose =:= web_c2c_receive
->
    case imboy_cache:get(http_lease_key(Sid)) of
        {ok, Lease} -> msg_journal_auth_lease:verify(Lease, Identity, Purpose);
        undefined -> {error, unavailable}
    end;
issuer_proof(_, _) ->
    {error, unavailable}.

lease_peers() ->
    [
        Peer
     || Peer <- lists:usort(imboy_cluster:get_cluster_nodes_from_config()),
        Peer =/= node(),
        lists:member(Peer, nodes())
    ].

peer_identity(State) ->
    maps:with(
        [
            current_uid,
            auth_did,
            token_type,
            session_epoch,
            journal_session_id,
            token_expire_at,
            surface,
            jwt_purpose,
            web_auth,
            action,
            current_did,
            device_session_id
        ],
        State
    ).

issue_http_lease(Identity) ->
    case attach_session(Identity) of
        {ok, State} ->
            confirm_http_lease(State);
        {error, lease_storage_unavailable} ->
            case reconnect_http(Identity) of
                {ok, State} -> {ok, maps:remove(journal_restricted, State)};
                Error -> Error
            end;
        {error, _} ->
            {error, unavailable}
    end.

confirm_http_lease(#{journal_session_lease := _} = State) ->
    case check_lease_authority(State) of
        {active, Verified} -> {ok, maps:remove(journal_restricted, Verified)};
        revoked -> {error, revoked};
        unavailable -> {error, unavailable}
    end;
confirm_http_lease(_) ->
    {error, unavailable}.

remember_http_lease(#{surface := web_human, web_auth := access}, _Lease) ->
    ok;
remember_http_lease(#{journal_session_id := Sid}, Lease) ->
    Ttl = application:get_env(imboy, journal_lease_ttl_seconds, 2040),
    try imboy_cache:set(http_lease_key(Sid), Lease, Ttl) of
        _ -> ok
    catch
        _:_ -> ok
    end;
remember_http_lease(_, _) ->
    ok.

http_lease_key(Sid) ->
    {local_cache, {journal_native_http_session, Sid}}.

%% Only the handler's authenticated State may be supplied here. The caller
%% must pass the proof to the ordered Ra operation that authorizes its action.
-spec proof(map()) -> {ok, map()} | {error, atom()}.
proof(State) ->
    verify_proof(State, session_purpose(State)).

%% Send-side session proof (group deletes). See renewing_proof/2.
-spec send_proof(map()) -> {ok, map()} | {error, atom()}.
send_proof(State) ->
    renewing_proof(State, session_purpose(State)).

-spec group_text_proof(map()) -> {ok, map()} | {error, atom()}.
group_text_proof(State) ->
    renewing_proof(State, ordinary_group_text).

%% A send can be the first frame after PostgreSQL returned. The stored lease
%% then outlived its grant because no heartbeat renewed it meanwhile, and a
%% client that never heartbeats would stay refused until it reconnects. Renew
%% such a lease once from PG-backed facts, exactly as a heartbeat does; this
%% mirrors the per-peer C2C lease. Issuance never revives a revoked fence and
%% the caller still runs its ordered Journal check on the returned proof. The
%% stored lease is left to the handler. Receive paths keep proof/1: they
%% re-verify one unchanged lease around a quorum wait and must not mint one.
%%
%% OBS-001（v2.1 RELEASE-02）：租约 claims 里的 policy 是**签发时刻**的 PG 快照
%% （msg_journal_auth_lease:verify 校验 check_policy(Purpose, claims.policy)）。
%% 处女库首启时 msg_journal_c2g_policy_fence.frozen 尚为 false（迁移 317 种子），
%% 首个 cutover prepare 经触发器才翻 true——此窗口前 attach 的会话租约永远缺
%% group_policy_frozen=true，群文本首发被拒 plaintext_policy_unavailable，且
%% 同 boot 内不会自愈（二连 boot 全绿即此因）。该错误类与 expired 同属「租约
%% 快照落后于 PG 现值」，同走单次心跳续租：issue_heartbeat 从 PG 现值重签
%% （fence 已翻 true 则新 claims 带上 frozen），重验一次；fence 仍 false 则
%% 续租后同样拒绝，fail-closed 语义不变、无副作用、不循环。
renewing_proof(#{journal_session_lease := {#{}, _}} = State, Purpose) ->
    case verify_proof(State, Purpose) of
        {error, expired} ->
            renew_from_pg_facts(State, Purpose);
        {error, plaintext_policy_unavailable} ->
            renew_from_pg_facts(State, Purpose);
        Result ->
            Result
    end;
renewing_proof(State, Purpose) ->
    verify_proof(State, Purpose).

renew_from_pg_facts(State, Purpose) ->
    Ttl = application:get_env(imboy, journal_lease_ttl_seconds, 2040),
    case msg_journal_auth_lease:issue_heartbeat(State, Ttl, timeout()) of
        {ok, Renewed} -> verify_proof(State#{journal_session_lease => Renewed}, Purpose);
        {error, _} = Error -> Error
    end.

%% A successful issuance proves PostgreSQL is readable right now, so the same
%% facts keep cached per-peer C2C leases fresh inside their lead window
%% (GAPS G10). Failures are swallowed: the heartbeat result never depends on
%% peer renewal, and a failed session issuance never reaches this call.
reanchor_peer_leases(#{journal_session_id := _} = State) ->
    Ttl = application:get_env(imboy, journal_lease_ttl_seconds, 2040),
    ok = msg_journal_c2c_lease_cache:reanchor(State, Ttl, ?C2C_REANCHOR_BUDGET_MS);
reanchor_peer_leases(_) ->
    ok.

verify_proof(#{journal_session_lease := {lease_issuer, Issuer}} = State, Purpose) when
    Purpose =:= ordinary_session; Purpose =:= ordinary_group_text; Purpose =:= web_c2c_receive
->
    case enabled(State) andalso lists:member(Issuer, lease_peers()) of
        true ->
            try
                erpc:call(Issuer, ?MODULE, issuer_proof, [peer_identity(State), Purpose], 750)
            catch
                _:_ -> {error, unavailable}
            end;
        false ->
            {error, unavailable}
    end;
verify_proof(#{journal_session_lease := Lease} = State, Purpose) ->
    case enabled(State) of
        true -> msg_journal_auth_lease:verify(Lease, State, Purpose);
        false -> {error, unavailable}
    end;
verify_proof(_, _) ->
    {error, unavailable}.

check_offline(State) ->
    case check_lease_authority(State) of
        revoked -> unavailable;
        Result -> Result
    end.

check_lease_authority(State) ->
    try
        {ok, #{expires_at_ms := Expires} = Proof} = proof(State),
        Timeout = min(timeout(), Expires - erlang:system_time(millisecond)),
        true = Timeout > 0,
        case msg_journal_route_ops:check_session_lease(Proof, Timeout) of
            {ok, ok, _Leader} ->
                %% Include the quorum wait in the local absolute/monotonic expiry.
                {ok, CurrentProof} = proof(State),
                true = same_authority(Proof, CurrentProof),
                {active, State#{journal_restricted => true}};
            {ok, {error, lease_fence_mismatch}, _Leader} ->
                revoked;
            _ ->
                unavailable
        end
    catch
        Class:Reason ->
            logger:warning("Journal session lease check failed: ~p:~p", [Class, Reason]),
            unavailable
    end.

%% Reverification can slide the Ra time window while retaining the same fences.
-spec same_authority(map(), map()) -> boolean().
same_authority(First, Current) ->
    TimeFields = [issued_at_ms, expires_at_ms],
    maps:without(TimeFields, First) =:= maps:without(TimeFields, Current).

enabled(State) ->
    surface_enabled(State) andalso
        case application:get_env(imboy, journal_lease_tenant) of
            {ok, {dedicated, Tenant}} when
                is_binary(Tenant),
                byte_size(Tenant) > 0,
                byte_size(Tenant) =< 128
            ->
                true;
            _ ->
                false
        end.

surface_enabled(
    #{
        surface := web_human,
        jwt_purpose := web_human,
        web_auth := AuthMode,
        auth_did := Did,
        current_did := Did,
        device_session_id := Row,
        journal_session_id := Sid
    } = State
) when
    is_binary(Did),
    Did =/= <<>>,
    is_integer(Row),
    Row > 0,
    is_binary(Sid),
    byte_size(Sid) =:= 64,
    (AuthMode =:= ws orelse
        (AuthMode =:= access andalso
            (map_get(action, State) =:= offline orelse map_get(action, State) =:= offline_ack)))
->
    true;
surface_enabled(#{surface := web_human}) ->
    false;
surface_enabled(_) ->
    true.

session_purpose(#{surface := web_human}) -> web_c2c_receive;
session_purpose(_) -> ordinary_session.

issue(State) ->
    issue(State, timeout()).

issue(State, Timeout) ->
    Ttl = application:get_env(imboy, journal_lease_ttl_seconds, 2040),
    msg_journal_auth_lease:issue(State, session_purpose(State), Ttl, Timeout).

timeout() ->
    case application:get_env(imboy_journal, default_timeout, 5000) of
        Millis when is_integer(Millis), Millis > 0 -> Millis;
        _ -> 5000
    end.
