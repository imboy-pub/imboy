-module(organization_direct_conversation_lease_ds).
-moduledoc """
Two-level cache of server-issued organization direct conversation leases.

The lease purpose is `{organization_direct_text, ConversationId, Peer}`: the
same `c2c_send` fence scope as an ordinary C2C text lease, but bound to one
conversation and one peer. Entries are keyed by the conversation and peer at
both levels so a lease for one organization conversation can never authorize
another. Every cache hit is re-verified, and expiry always asks the
authoritative issuer again.
""".

-export([prepare/4, get/4, clear/0, clear/3, reanchor/3]).
-export([issuer_proof/3]).

-define(REANCHOR_LEAD_SECONDS, 60).
-define(REANCHOR_TIMEOUT_MS, 1000).

-spec prepare(map(), pos_integer(), pos_integer(), pos_integer()) ->
    {ok, msg_journal_auth_lease:lease(), map()} | {error, term()}.
prepare(State, Conv, Peer, Timeout) when
    is_map(State),
    is_integer(Conv),
    Conv > 0,
    is_integer(Peer),
    Peer > 0,
    is_integer(Timeout),
    Timeout > 0
->
    Ttl = application:get_env(imboy, journal_lease_ttl_seconds, 2040),
    Purpose = {organization_direct_text, Conv, Peer},
    case msg_journal_auth_lease:issue(State, Purpose, Ttl, Timeout) of
        {ok, Lease} ->
            case msg_journal_auth_lease:verify(Lease, State, Purpose) of
                {ok, Proof} ->
                    remember(State, Conv, Peer, Lease, Ttl),
                    {ok, Lease, Proof};
                {error, Reason} ->
                    {error, Reason}
            end;
        {error, _} = Error ->
            Error
    end;
prepare(_, _, _, _) ->
    {error, invalid_request}.

-spec get(map(), pos_integer(), pos_integer(), pos_integer()) ->
    {ok, msg_journal_auth_lease:lease() | {lease_issuer, node()}, map()} | {error, term()}.
get(State, Conv, Peer, Timeout) when
    is_map(State),
    is_integer(Conv),
    Conv > 0,
    is_integer(Peer),
    Peer > 0,
    is_integer(Timeout),
    Timeout > 0
->
    case lookup(State, Conv, Peer) of
        {ok, _Lease, _Proof} = Ok -> Ok;
        {error, _} -> recover_or_prepare(State, Conv, Peer, Timeout)
    end;
get(_, _, _, _) ->
    {error, invalid_request}.

recover_or_prepare(#{journal_restricted := true} = State, Conv, Peer, Timeout) ->
    recover_peer_grant(State, Conv, Peer, Timeout);
recover_or_prepare(#{journal_session_lease := {lease_issuer, _}} = State, Conv, Peer, Timeout) ->
    recover_peer_grant(State, Conv, Peer, Timeout);
recover_or_prepare(State, Conv, Peer, Timeout) ->
    prepare(State, Conv, Peer, Timeout).

recover_peer_grant(
    #{journal_session_id := Sid, current_uid := Actor, auth_did := Did} = State,
    Conv,
    Peer,
    Timeout
) ->
    Peers = msg_journal_ws_session:lease_peers(),
    Claim = maps:merge(msg_journal_ws_session:peer_identity(State), maps:with([surface], State)),
    Budget = min(Timeout, 750),
    Deadline = erlang:monotonic_time(millisecond) + Timeout,
    Results = erpc:multicall(Peers, ?MODULE, issuer_proof, [Claim, Conv, Peer], Budget),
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
                Left when Left > 0 -> prepare(State, Conv, Peer, Left);
                _ -> {error, lease_storage_unavailable}
            end
    end;
recover_peer_grant(State, Conv, Peer, Timeout) ->
    prepare(State, Conv, Peer, Timeout).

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

-spec issuer_proof(map(), pos_integer(), pos_integer()) -> {ok, map()} | {error, term()}.
issuer_proof(#{journal_session_id := Sid} = Claim, Conv, Peer) when
    is_binary(Sid),
    byte_size(Sid) =:= 64,
    is_integer(Conv),
    Conv > 0,
    is_integer(Peer),
    Peer > 0
->
    case node_get(node_key(Claim, Conv, Peer)) of
        undefined ->
            {error, unavailable};
        Lease ->
            msg_journal_auth_lease:verify(
                Lease, Claim, {organization_direct_text, Conv, Peer}
            )
    end;
issuer_proof(_, _, _) ->
    {error, unavailable}.

-spec clear() -> ok.
clear() ->
    lists:foreach(
        fun({Key, _}) ->
            case Key of
                {?MODULE, org_direct_lease, _, _} -> erlang:erase(Key);
                _ -> ok
            end
        end,
        erlang:get()
    ),
    ok.

-spec clear(map(), pos_integer(), pos_integer()) -> ok.
clear(State, Conv, Peer) when is_map(State), is_integer(Conv), is_integer(Peer) ->
    erlang:erase(cache_key(Conv, Peer)),
    node_forget(node_key(State, Conv, Peer)),
    forget_peer(State, Conv, Peer);
clear(_, _, _) ->
    ok.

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
reanchor_peers([{Conv, Peer} | Rest], State, Ttl, ThresholdMs, Deadline) ->
    case Deadline - erlang:monotonic_time(millisecond) of
        Left when Left > 0 ->
            maybe_reanchor(State, Conv, Peer, Ttl, ThresholdMs, Left),
            reanchor_peers(Rest, State, Ttl, ThresholdMs, Deadline);
        _ ->
            ok
    end.

reanchor_candidates(State) ->
    Pairs =
        case node_peers(State) of
            List when is_list(List) -> List;
            _ -> []
        end,
    lists:sort(
        fun(A, B) -> remaining_or_infinity(State, A) =< remaining_or_infinity(State, B) end,
        Pairs
    ).

remaining_or_infinity(State, {Conv, Peer}) ->
    case node_get(node_key(State, Conv, Peer)) of
        undefined ->
            16#7fffffffffffffff;
        Lease ->
            case lease_remaining_ms(Lease) of
                Remaining when is_integer(Remaining) -> Remaining;
                _ -> 16#7fffffffffffffff
            end
    end;
remaining_or_infinity(_State, _) ->
    16#7fffffffffffffff.

maybe_reanchor(State, Conv, Peer, Ttl, ThresholdMs, RemainingBudget) ->
    case node_get(node_key(State, Conv, Peer)) of
        undefined ->
            ok;
        Lease ->
            case lease_remaining_ms(Lease) of
                Remaining when is_integer(Remaining), Remaining =< ThresholdMs ->
                    renew(State, Conv, Peer, Ttl, RemainingBudget);
                _ ->
                    ok
            end
    end.

renew(State, Conv, Peer, Ttl, RemainingBudget) ->
    Budget = max(1, min(RemainingBudget, ?REANCHOR_TIMEOUT_MS)),
    Purpose = {organization_direct_text, Conv, Peer},
    case msg_journal_auth_lease:issue(State, Purpose, Ttl, Budget) of
        {ok, Lease} ->
            case msg_journal_auth_lease:verify(Lease, State, Purpose) of
                {ok, _Proof} -> remember(State, Conv, Peer, Lease, Ttl);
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

lookup(State, Conv, Peer) ->
    L1Key = cache_key(Conv, Peer),
    case
        hit(erlang:get(L1Key), State, Conv, Peer, fun() ->
            erlang:erase(L1Key),
            ok
        end)
    of
        {ok, _, _} = Verified ->
            Verified;
        {error, _} ->
            L2Key = node_key(State, Conv, Peer),
            case hit(node_get(L2Key), State, Conv, Peer, fun() -> node_forget(L2Key) end) of
                {ok, Lease, Proof} ->
                    erlang:put(L1Key, Lease),
                    {ok, Lease, Proof};
                {error, Reason} ->
                    {error, Reason}
            end
    end.

hit(undefined, _State, _Conv, _Peer, _Evict) ->
    {error, miss};
hit(Lease, State, Conv, Peer, Evict) ->
    case msg_journal_auth_lease:verify(Lease, State, {organization_direct_text, Conv, Peer}) of
        {ok, Proof} ->
            {ok, Lease, Proof};
        {error, _} = Error ->
            Evict(),
            Error
    end.

remember(State, Conv, Peer, Lease, Ttl) ->
    erlang:put(cache_key(Conv, Peer), Lease),
    node_remember(State, Conv, Peer, Lease, Ttl).

node_remember(#{journal_session_id := Sid} = State, Conv, Peer, Lease, Ttl) ->
    remember_node(node_key(State, Conv, Peer), Lease, Ttl),
    remember_peer(Sid, {Conv, Peer}, Ttl);
node_remember(_, _, _, _, _) ->
    ok.

remember_peer(Sid, Pair, Ttl) ->
    Key = peers_key(Sid),
    Pairs =
        case node_get(Key) of
            Existing when is_list(Existing) -> Existing;
            _ -> []
        end,
    remember_node(Key, lists:usort([Pair | Pairs]), Ttl).

forget_peer(#{journal_session_id := Sid}, Conv, Peer) ->
    Key = peers_key(Sid),
    case node_get(Key) of
        Pairs when is_list(Pairs) ->
            case lists:delete({Conv, Peer}, Pairs) of
                [] ->
                    node_forget(Key);
                Rest ->
                    Ttl = application:get_env(imboy, journal_lease_ttl_seconds, 2040),
                    remember_node(Key, Rest, Ttl)
            end;
        _ ->
            ok
    end;
forget_peer(_, _, _) ->
    ok.

node_peers(#{journal_session_id := Sid}) ->
    node_get(peers_key(Sid)).

peers_key(Sid) ->
    {local_cache, {?MODULE, org_direct_index, Sid}}.

remember_node(Key, Value, Ttl) ->
    try imboy_cache:set(Key, Value, Ttl + 60) of
        _ -> ok
    catch
        _:_ -> ok
    end.

node_key(#{journal_session_id := Sid}, Conv, Peer) ->
    {local_cache, {?MODULE, org_direct_lease, Sid, Conv, Peer}};
node_key(_, _, _) ->
    undefined.

node_get(undefined) ->
    undefined;
node_get(Key) ->
    try imboy_cache:get(Key) of
        {ok, Value} -> Value;
        _ -> undefined
    catch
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

cache_key(Conv, Peer) -> {?MODULE, org_direct_lease, Conv, Peer}.
