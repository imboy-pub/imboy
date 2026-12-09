-module(msg_journal_c2c_lease_cache).
-moduledoc """
Process-local cache of server-issued per-peer C2C authorization leases.
Entries are scoped by the signed proof to the authenticated user/device/session
and peer. Expiry triggers a fresh authoritative issue attempt; stale cache is
never renewed during a PostgreSQL outage.
""".
-export([prepare/3, get/3, cached/2, clear/0]).

-spec prepare(map(), pos_integer(), pos_integer()) -> {ok, msg_journal_auth_lease:lease(), map()} | {error, term()}.
prepare(State, Peer, Timeout) when is_map(State), is_integer(Peer), Peer > 0,
                                   is_integer(Timeout), Timeout > 0 ->
    Ttl = application:get_env(imboy, journal_lease_ttl_seconds, 1800),
    case msg_journal_auth_lease:issue(State, {ordinary_c2c_text, Peer}, Ttl, Timeout) of
        {ok, Lease} ->
            case msg_journal_auth_lease:verify(Lease, State, {ordinary_c2c_text, Peer}) of
                {ok, Proof} ->
                    put(cache_key(Peer), Lease),
                    {ok, Lease, Proof};
                {error, Reason} -> {error, Reason}
            end;
        {error, _} = Error -> Error
    end;
prepare(_, _, _) ->
    {error, invalid_request}.

-spec get(map(), pos_integer(), pos_integer()) -> {ok, msg_journal_auth_lease:lease(), map()} | {error, term()}.
get(State, Peer, Timeout) when is_map(State), is_integer(Peer), Peer > 0,
                               is_integer(Timeout), Timeout > 0 ->
    case cached(State, Peer) of
        {error, missing} -> prepare(State, Peer, Timeout);
        {error, expired} -> prepare(State, Peer, Timeout);
        Result -> Result
    end;
get(_, _, _) ->
    {error, invalid_request}.

%% An outage-restricted connection can only reuse a previously issued peer lease.
-spec cached(map(), pos_integer()) -> {ok, msg_journal_auth_lease:lease(), map()} | {error, term()}.
cached(State, Peer) ->
    case get(cache_key(Peer)) of
        undefined -> {error, missing};
        Lease ->
            case msg_journal_auth_lease:verify(Lease, State, {ordinary_c2c_text, Peer}) of
                {ok, Proof} -> {ok, Lease, Proof};
                {error, _} = Error ->
                    erase(cache_key(Peer)),
                    Error
            end
    end.

-spec clear() -> ok.
clear() ->
    lists:foreach(fun({Key, _}) ->
        case Key of {?MODULE, c2c_peer_lease, _} -> erase(Key); _ -> ok end
    end, get()),
    ok.

cache_key(Peer) -> {?MODULE, c2c_peer_lease, Peer}.
