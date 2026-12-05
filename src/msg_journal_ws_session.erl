-module(msg_journal_ws_session).
-moduledoc """
Native WebSocket session liveness during a PostgreSQL interruption.
Only a server-issued local handle and a fresh majority decision can keep the
connection alive while the ordinary authentication check is unavailable.
The handler restricts this state to heartbeats and separately authorized
Journal notifications. A heartbeat does not grant permission to send a message.
""".
-export([attach/1, heartbeat/2]).

-spec attach(map()) -> {ok, map()} | {error, unavailable}.
attach(State) ->
    case attach_session(State) of
        {ok, _} = Result -> Result;
        {error, _} -> {error, unavailable}
    end.

attach_session(State) ->
    case enabled(State) of
        true ->
            case issue(State) of
                {ok, Lease} ->
                    {ok, maps:remove(journal_restricted, State#{journal_session_lease => Lease})};
                {error, _} = Error -> Error
            end;
        false when is_map_key(journal_session_lease, State) -> {error, unavailable};
        false -> {ok, State}
    end.

-spec heartbeat(active | revoked | unavailable, map()) ->
    {active, map()} | revoked | unavailable.
heartbeat(revoked, _State) ->
    revoked;
heartbeat(active, State) ->
    %% A lease-capable native session does not fall back to a bare PG-authenticated
    %% session when its ordered controls are missing or revoked.
    case attach_session(State) of
        {ok, NextState} -> {active, NextState};
        %% PostgreSQL can fail between the liveness query and lease renewal.
        {error, lease_storage_unavailable} -> heartbeat(unavailable, State);
        {error, _} -> unavailable
    end;
heartbeat(unavailable, #{journal_session_lease := Lease} = State) ->
    case enabled(State) of
        true -> check_offline(State, Lease);
        false -> unavailable
    end;
heartbeat(unavailable, _State) ->
    unavailable.

check_offline(State, Lease) ->
    try
        {ok, Proof} = msg_journal_auth_lease:verify(Lease, State, ordinary_session),
        #{expires_at_ms := Expires} = Proof,
        Timeout = min(timeout(), Expires - erlang:system_time(millisecond)),
        true = Timeout > 0,
        case imboy_journal:check_session_lease(Proof, Timeout) of
            {ok, ok, _Leader} ->
                %% Include the quorum wait in the local absolute/monotonic expiry.
                {ok, Proof} = msg_journal_auth_lease:verify(Lease, State, ordinary_session),
                {active, State#{journal_restricted => true}};
            _ -> unavailable
        end
    catch Class:Reason ->
        logger:warning("Journal session lease check failed: ~p:~p", [Class, Reason]),
        unavailable
    end.

enabled(State) ->
    maps:get(surface, State, native) =/= web_human andalso
        case application:get_env(imboy, journal_lease_tenant) of
            {ok, {dedicated, Tenant}} when is_binary(Tenant), byte_size(Tenant) > 0,
                                           byte_size(Tenant) =< 128 ->
                true;
            _ ->
                false
        end.


issue(State) ->
    Ttl = application:get_env(imboy, journal_lease_ttl_seconds, 1800),
    msg_journal_auth_lease:issue(State, ordinary_session, Ttl, timeout()).

timeout() ->
    case application:get_env(imboy_journal, default_timeout, 5000) of
        Millis when is_integer(Millis), Millis > 0 -> Millis;
        _ -> 5000
    end.
