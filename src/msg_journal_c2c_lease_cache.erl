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
renewed during a PostgreSQL outage.
""".
-export([prepare/3, get/3, cached/2, clear/0, clear/2]).

-spec prepare(map(), pos_integer(), pos_integer()) -> {ok, map(), map()} | {error, term()}.
prepare(State, Peer, Timeout) when
    is_map(State),
    is_integer(Peer),
    Peer > 0,
    is_integer(Timeout),
    Timeout > 0
->
    Ttl = application:get_env(imboy, journal_lease_ttl_seconds, 1800),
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

-spec get(map(), pos_integer(), pos_integer()) -> {ok, map(), map()} | {error, term()}.
get(State, Peer, Timeout) when
    is_map(State),
    is_integer(Peer),
    Peer > 0,
    is_integer(Timeout),
    Timeout > 0
->
    case lookup(State, Peer) of
        {ok, _Lease, _Proof} = Ok -> Ok;
        {error, _} -> prepare(State, Peer, Timeout)
    end;
get(_, _, _) ->
    {error, invalid_request}.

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
    node_forget(node_key(State, Peer));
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

node_remember(#{journal_session_id := _Sid} = State, Peer, Lease, Ttl) ->
    %% verify/3 gates every read, so a small eviction margin only avoids a
    %% needless authoritative re-issue while the signed window is still open.
    try imboy_cache:set(node_key(State, Peer), Lease, Ttl + 60) of
        _ -> ok
    catch
        _:_ -> ok
    end;
node_remember(_, _, _, _) ->
    ok.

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
