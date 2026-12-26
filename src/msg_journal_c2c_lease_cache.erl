-module(msg_journal_c2c_lease_cache).
-moduledoc """
Two-level cache of server-issued per-peer C2C authorization leases.

L1 is the socket process dictionary. L2 is a node-local imboy_cache entry
scoped by the journal session id and peer, mirroring the session lease's own
reconnect locality (msg_journal_ws_session:remember_http_lease/2): a
mid-outage reconnect replaces the socket process, and an L1-only cache used
to drop the still-valid signed lease so every later send tried to re-issue
from the very PostgreSQL that is down.

Entries are scoped by the signed proof to the authenticated
user/device/session and peer, and every read re-verifies the lease, so a
stored entry can never outlive its signature, binding or window. Expiry
still triggers a fresh authoritative issue attempt; stale cache is never
renewed during a PostgreSQL outage. A successful attach/heartbeat (which
just proved PostgreSQL readable) re-anchors cached per-peer leases that
are inside their lead window, so the 30 min outage stays within the lease
lifetime; see reanchor/3.
""".
-export([prepare/3, get/3, cached/2, clear/0, clear/2, issuer_proof/2, reanchor/3]).
-export([remember_rtc/5, recover_rtc/3, verify_rtc/3, issuer_rtc_proof/3]).

%% A cached per-peer lease is renewed when its remaining lifetime enters this
%% lead window (one client heartbeat interval). With the 2040 s ceiling and
%% 60 s heartbeats each active peer is re-issued about once per heartbeat,
%% keeping at least 1800 s + 3 x 60 s remaining at every moment (GAPS G10).
-define(REANCHOR_LEAD_SECONDS, 60).
-define(REANCHOR_TIMEOUT_MS, 1000).

remember_rtc(State, Peer, Call, Lease, Ttl) ->
    case rtc_key(State, Peer, Call) of
        undefined -> ok;
        Key -> remember_node(Key, Lease, Ttl)
    end.

recover_rtc(State, Peer, Call) ->
    case issuer_rtc_proof(State, Peer, Call) of
        {ok, _} ->
            {ok, {lease_issuer, node()}};
        {error, _} ->
            Peers = msg_journal_ws_session:lease_peers(),
            Claim = msg_journal_ws_session:peer_identity(State),
            Results = erpc:multicall(Peers, ?MODULE, issuer_rtc_proof, [Claim, Peer, Call], 750),
            case [Node || {Node, {ok, {ok, _}}} <- lists:zip(Peers, Results)] of
                [Issuer | _] -> {ok, {lease_issuer, Issuer}};
                [] -> {error, unavailable}
            end
    end.

verify_rtc({lease_issuer, Issuer}, State, {webrtc, Peer, Call}) ->
    case Issuer of
        Local when Local =:= node() -> issuer_rtc_proof(State, Peer, Call);
        _ ->
            case lists:member(Issuer, msg_journal_ws_session:lease_peers()) of
                true ->
                    Claim = msg_journal_ws_session:peer_identity(State),
                    try
                        erpc:call(Issuer, ?MODULE, issuer_rtc_proof, [Claim, Peer, Call], 750)
                    catch
                        _:_ -> {error, unavailable}
                    end;
                false ->
                    {error, unavailable}
            end
    end;
verify_rtc(Lease, State, Purpose) ->
    msg_journal_auth_lease:verify(Lease, State, Purpose).

issuer_rtc_proof(State, Peer, Call) ->
    case node_get(rtc_key(State, Peer, Call)) of
        undefined -> {error, unavailable};
        Lease -> msg_journal_auth_lease:verify(Lease, State, {webrtc, Peer, Call})
    end.

rtc_key(#{journal_session_id := Sid}, Peer, Call) when
    is_binary(Sid),
    byte_size(Sid) =:= 64,
    is_integer(Peer),
    Peer > 0,
    is_binary(Call),
    byte_size(Call) > 0,
    byte_size(Call) =< 128
->
    {local_cache, {?MODULE, rtc_call_lease, Sid, Peer, Call}};
rtc_key(_, _, _) ->
    undefined.

-spec prepare(map(), pos_integer(), pos_integer()) ->
    {ok, msg_journal_auth_lease:lease(), map()} | {error, term()}.
prepare(State, Peer, Timeout) when
    is_map(State),
    is_integer(Peer),
    Peer > 0,
    is_integer(Timeout),
    Timeout > 0
->
    Ttl = application:get_env(imboy, journal_lease_ttl_seconds, 2040),
    case msg_journal_auth_lease:issue(State, {ordinary_c2c_text, Peer}, Ttl, Timeout) of
        {ok, Lease} ->
            case msg_journal_auth_lease:verify(Lease, State, {ordinary_c2c_text, Peer}) of
                {ok, Proof} ->
                    remember(State, Peer, Lease, Ttl),
                    {ok, Lease, Proof};
                {error, Reason} ->
                    {error, Reason}
            end;
        {error, _} = Error ->
            Error
    end;
prepare(_, _, _) ->
    {error, invalid_request}.

-spec get(map(), pos_integer(), pos_integer()) ->
    {ok, msg_journal_auth_lease:lease() | {lease_issuer, node()}, map()} | {error, term()}.
get(State, Peer, Timeout) when
    is_map(State),
    is_integer(Peer),
    Peer > 0,
    is_integer(Timeout),
    Timeout > 0
->
    case lookup(State, Peer) of
        {ok, _Lease, _Proof} = Ok -> Ok;
        {error, _} -> recover_or_prepare(State, Peer, Timeout)
    end;
get(_, _, _) ->
    {error, invalid_request}.

%% A cross-node reconnect carries a session issuer handle. Verify a saved
%% peer grant on a configured issuer in its original boot/clock domain.
%% The caller still submits the proof to the ordered Ra authorization check.
recover_or_prepare(#{journal_restricted := true} = State, Peer, Timeout) ->
    recover_peer_grant(State, Peer, Timeout);
recover_or_prepare(#{journal_session_lease := {lease_issuer, _}} = State, Peer, Timeout) ->
    recover_peer_grant(State, Peer, Timeout);
recover_or_prepare(State, Peer, Timeout) ->
    prepare(State, Peer, Timeout).

recover_peer_grant(
    #{journal_session_id := Sid, current_uid := Actor, auth_did := Did} = State, Peer, Timeout
) ->
    Peers = msg_journal_ws_session:lease_peers(),
    Claim = maps:merge(msg_journal_ws_session:peer_identity(State), maps:with([surface], State)),
    Budget = min(Timeout, 750),
    Deadline = erlang:monotonic_time(millisecond) + Timeout,
    Results = erpc:multicall(Peers, ?MODULE, issuer_proof, [Claim, Peer], Budget),
    Candidates = [
        {Node, Proof}
     || {Node,
            {ok,
                {ok,
                    #{
                        actor := A,
                        device := D,
                        session := S,
                        subject := P,
                        aud := c2c_send
                    } = Proof}}} <- lists:zip(Peers, Results),
        A =:= Actor,
        D =:= Did,
        S =:= Sid,
        P =:= Peer
    ],
    case check_candidates(Candidates, Deadline) of
        {ok, _, _} = Verified ->
            Verified;
        {error, _} ->
            case Deadline - erlang:monotonic_time(millisecond) of
                Left when Left > 0 -> prepare(State, Peer, Left);
                _ -> {error, lease_storage_unavailable}
            end
    end;
recover_peer_grant(State, Peer, Timeout) ->
    prepare(State, Peer, Timeout).

check_candidates([], _Deadline) ->
    {error, unavailable};
check_candidates([{Issuer, Proof} | Rest], Deadline) ->
    case Deadline - erlang:monotonic_time(millisecond) of
        Left when Left > 0 ->
            case msg_journal_route_ops:check_c2c_lease(Proof, min(Left, 750)) of
                {ok, ok, _} -> {ok, {lease_issuer, Issuer}, Proof};
                _ -> check_candidates(Rest, Deadline)
            end;
        _ ->
            {error, unavailable}
    end.

-spec issuer_proof(map(), pos_integer()) -> {ok, map()} | {error, term()}.
issuer_proof(#{journal_session_id := Sid} = Claim, Peer) when
    is_binary(Sid), byte_size(Sid) =:= 64, is_integer(Peer), Peer > 0
->
    case node_get(node_key(Claim, Peer)) of
        undefined -> {error, unavailable};
        Lease -> msg_journal_auth_lease:verify(Lease, Claim, {ordinary_c2c_text, Peer})
    end;
issuer_proof(_, _) ->
    {error, unavailable}.

%% An outage-restricted connection can only reuse a previously issued peer lease.
-spec cached(map(), pos_integer()) -> {ok, msg_journal_auth_lease:lease(), map()} | {error, term()}.
cached(State, Peer) ->
    case get(cache_key(Peer)) of
        undefined ->
            {error, missing};
        Lease ->
            case msg_journal_auth_lease:verify(Lease, State, {ordinary_c2c_text, Peer}) of
                {ok, Proof} ->
                    {ok, Lease, Proof};
                {error, _} = Error ->
                    erase(cache_key(Peer)),
                    Error
            end
    end.

%% Re-issue cached per-peer leases that are close to expiry using the same
%% authoritative PostgreSQL facts a fresh prepare/3 reads. The caller runs
%% this only after a successful session attach/heartbeat issuance, i.e. while
%% PostgreSQL is demonstrably readable: during an outage the session issuance
%% fails first and no extra peer reads are attempted. Issuance checks the
%% replicated fences, so a revoked peer is never revived; a failed renewal
%% keeps the already valid cached lease. The pass stops at BudgetMs; peers
%% left over are retried on the next heartbeat.
-spec reanchor(map(), pos_integer(), non_neg_integer()) -> ok.
reanchor(#{journal_session_id := Sid} = State, Ttl, BudgetMs) when
    is_binary(Sid),
    byte_size(Sid) =:= 64,
    is_integer(Ttl),
    Ttl > 0,
    is_integer(BudgetMs),
    BudgetMs >= 0
->
    try
        ThresholdMs = reanchor_threshold_ms(Ttl),
        Deadline = erlang:monotonic_time(millisecond) + BudgetMs,
        reanchor_peers(reanchor_candidates(State), State, Ttl, ThresholdMs, Deadline),
        ok
    catch
        _:_ -> ok
    end;
reanchor(_, _, _) ->
    ok.

reanchor_peers([], _State, _Ttl, _ThresholdMs, _Deadline) ->
    ok;
reanchor_peers([Peer | Rest], State, Ttl, ThresholdMs, Deadline) ->
    case Deadline - erlang:monotonic_time(millisecond) of
        Left when Left > 0 ->
            maybe_reanchor(State, Peer, Ttl, ThresholdMs, Left),
            reanchor_peers(Rest, State, Ttl, ThresholdMs, Deadline);
        _ ->
            ok
    end.

reanchor_candidates(State) ->
    Peers =
        case node_peers(State) of
            List when is_list(List) -> List;
            _ -> []
        end,
    lists:sort(
        fun(A, B) -> remaining_or_infinity(State, A) =< remaining_or_infinity(State, B) end,
        Peers
    ).

remaining_or_infinity(State, Peer) ->
    case node_get(node_key(State, Peer)) of
        undefined ->
            16#7fffffffffffffff;
        Lease ->
            case lease_remaining_ms(Lease) of
                Remaining when is_integer(Remaining) -> Remaining;
                _ -> 16#7fffffffffffffff
            end
    end.

maybe_reanchor(State, Peer, Ttl, ThresholdMs, RemainingBudget) ->
    case node_get(node_key(State, Peer)) of
        undefined ->
            ok;
        Lease ->
            case lease_remaining_ms(Lease) of
                Remaining when is_integer(Remaining), Remaining =< ThresholdMs ->
                    renew_peer(State, Peer, Ttl, RemainingBudget);
                _ ->
                    ok
            end
    end.

renew_peer(State, Peer, Ttl, RemainingBudget) ->
    Budget = max(1, min(RemainingBudget, ?REANCHOR_TIMEOUT_MS)),
    case msg_journal_auth_lease:issue(State, {ordinary_c2c_text, Peer}, Ttl, Budget) of
        {ok, Lease} ->
            case msg_journal_auth_lease:verify(Lease, State, {ordinary_c2c_text, Peer}) of
                {ok, _Proof} -> remember(State, Peer, Lease, Ttl);
                {error, _} -> ok
            end;
        {error, _} ->
            ok
    end.

lease_remaining_ms({Claims, _Sig}) when is_map(Claims) ->
    case maps:find(until_mono, Claims) of
        {ok, Until} when is_integer(Until) -> Until - erlang:monotonic_time(millisecond);
        _ -> undefined
    end;
lease_remaining_ms(_) ->
    undefined.

reanchor_threshold_ms(Ttl) ->
    LeadMs = min(?REANCHOR_LEAD_SECONDS * 1000, (Ttl * 1000) div 4),
    max(0, Ttl * 1000 - LeadMs).

-spec clear() -> ok.
clear() ->
    lists:foreach(
        fun({Key, _}) ->
            case Key of
                {?MODULE, c2c_peer_lease, _} -> erlang:erase(Key);
                _ -> ok
            end
        end,
        erlang:get()
    ),
    ok.

%% Purge one session's per-peer entry at both levels. Used after a lease
%% fence mismatch, where a fresh authoritative issue must not be skipped
%% by any remembered grant.
-spec clear(map(), pos_integer()) -> ok.
clear(State, Peer) when is_map(State), is_integer(Peer), Peer > 0 ->
    clear(),
    node_forget(node_key(State, Peer)),
    forget_peer(State, Peer);
clear(_, _) ->
    ok.

%% L1 first, then the node-level L2. Every hit is re-verified before it is
%% trusted, and every stale entry is evicted from its own level.
lookup(State, Peer) ->
    L1Key = cache_key(Peer),
    case
        hit(erlang:get(L1Key), State, Peer, fun() ->
            erlang:erase(L1Key),
            ok
        end)
    of
        {ok, _, _} = Verified ->
            Verified;
        {error, _} ->
            %% L1 miss or stale process-dict entry: the same signed lease may
            %% still be alive at node level after a reconnect.
            L2Key = node_key(State, Peer),
            case hit(node_get(L2Key), State, Peer, fun() -> node_forget(L2Key) end) of
                {ok, Lease, Proof} ->
                    erlang:put(L1Key, Lease),
                    {ok, Lease, Proof};
                {error, Reason} ->
                    {error, Reason}
            end
    end.

hit(undefined, _State, _Peer, _Evict) ->
    {error, miss};
hit(Lease, State, Peer, Evict) ->
    case msg_journal_auth_lease:verify(Lease, State, {ordinary_c2c_text, Peer}) of
        {ok, Proof} ->
            {ok, Lease, Proof};
        {error, _} = Error ->
            Evict(),
            Error
    end.

remember(State, Peer, Lease, Ttl) ->
    erlang:put(cache_key(Peer), Lease),
    node_remember(State, Peer, Lease, Ttl).

node_remember(#{journal_session_id := Sid} = State, Peer, Lease, Ttl) ->
    %% verify/3 gates every read, so a small eviction margin only avoids a
    %% needless authoritative re-issue while the signed window is still open.
    remember_node(node_key(State, Peer), Lease, Ttl),
    remember_peer(Sid, Peer, Ttl);
node_remember(_, _, _, _) ->
    ok.

%% Per-session peer index so attach/heartbeat can re-anchor cached leases.
remember_peer(Sid, Peer, Ttl) ->
    Key = peers_key(Sid),
    Peers =
        case node_get(Key) of
            Existing when is_list(Existing) -> Existing;
            _ -> []
        end,
    remember_node(Key, lists:usort([Peer | Peers]), Ttl).

forget_peer(#{journal_session_id := Sid}, Peer) ->
    Key = peers_key(Sid),
    case node_get(Key) of
        Peers when is_list(Peers) ->
            case lists:delete(Peer, Peers) of
                [] ->
                    node_forget(Key);
                Rest ->
                    Ttl = application:get_env(imboy, journal_lease_ttl_seconds, 2040),
                    remember_node(Key, Rest, Ttl)
            end;
        _ ->
            ok
    end;
forget_peer(_, _) ->
    ok.

node_peers(#{journal_session_id := Sid}) ->
    node_get(peers_key(Sid)).

peers_key(Sid) ->
    {local_cache, {?MODULE, c2c_peer_index, Sid}}.

remember_node(Key, Lease, Ttl) ->
    try imboy_cache:set(Key, Lease, Ttl + 60) of
        _ -> ok
    catch
        _:_ -> ok
    end.

node_key(#{journal_session_id := Sid}, Peer) ->
    {local_cache, {?MODULE, c2c_peer_lease, Sid, Peer}};
node_key(_, _) ->
    undefined.

node_get(undefined) ->
    undefined;
node_get(Key) ->
    try imboy_cache:get(Key) of
        {ok, Lease} -> Lease;
        _ -> undefined
    catch
        %% The cache stack is optional at read time: L2 is best-effort and
        %% a degraded VM simply falls through to the authoritative issue.
        _:_ -> undefined
    end.

node_forget(undefined) ->
    ok;
node_forget(Key) ->
    try imboy_cache:delete(Key) of
        _ -> ok
    catch
        _:_ -> ok
    end.

cache_key(Peer) -> {?MODULE, c2c_peer_lease, Peer}.
