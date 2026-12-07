-module(msg_journal_ws_session).
-moduledoc """
WebSocket session liveness during a PostgreSQL interruption.
Only a server-issued local handle and a fresh majority decision can keep the
connection alive while the ordinary authentication check is unavailable.
The handler restricts this state to heartbeats and separately authorized
Journal notifications. A heartbeat does not grant permission to send a message.
""".
-export([attach/1, heartbeat/2, renew_heartbeat/1, proof/1, group_text_proof/1]).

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
        {ok, NextState} -> {active, NextState};
        %% PostgreSQL can fail between the liveness query and lease renewal.
        {error, lease_storage_unavailable} -> heartbeat(unavailable, State);
        {error, _} -> unavailable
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
            Ttl = application:get_env(imboy, journal_lease_ttl_seconds, 1800),
            case msg_journal_auth_lease:issue_heartbeat(State, Ttl, timeout()) of
                {ok, Lease} ->
                    {active,
                        maps:remove(journal_restricted, State#{journal_session_lease => Lease})};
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

%% Only the handler's authenticated State may be supplied here. The caller
%% must pass the proof to the ordered Ra operation that authorizes its action.
-spec proof(map()) -> {ok, map()} | {error, atom()}.
proof(State) ->
    verify_proof(State, session_purpose(State)).

-spec group_text_proof(map()) -> {ok, map()} | {error, atom()}.
group_text_proof(State) ->
    verify_proof(State, ordinary_group_text).

verify_proof(#{journal_session_lease := Lease} = State, Purpose) ->
    case enabled(State) of
        true -> msg_journal_auth_lease:verify(Lease, State, Purpose);
        false -> {error, unavailable}
    end;
verify_proof(_, _) ->
    {error, unavailable}.

check_offline(State) ->
    try
        {ok, #{expires_at_ms := Expires} = Proof} = proof(State),
        Timeout = min(timeout(), Expires - erlang:system_time(millisecond)),
        true = Timeout > 0,
        case imboy_journal:check_session_lease(Proof, Timeout) of
            {ok, ok, _Leader} ->
                %% Include the quorum wait in the local absolute/monotonic expiry.
                {ok, Proof} = proof(State),
                {active, State#{journal_restricted => true}};
            _ ->
                unavailable
        end
    catch
        Class:Reason ->
            logger:warning("Journal session lease check failed: ~p:~p", [Class, Reason]),
            unavailable
    end.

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

surface_enabled(#{
    surface := web_human,
    jwt_purpose := web_human,
    web_auth := ws,
    auth_did := Did,
    current_did := Did,
    device_session_id := Row,
    journal_session_id := Sid
}) when
    is_binary(Did), Did =/= <<>>, is_integer(Row), Row > 0, is_binary(Sid), byte_size(Sid) =:= 64
->
    application:get_env(imboy, journal_web_c2c_receive_enabled, false) =:= true;
surface_enabled(#{surface := web_human}) ->
    false;
surface_enabled(_) ->
    true.

session_purpose(#{surface := web_human}) -> web_c2c_receive;
session_purpose(_) -> ordinary_session.

issue(State) ->
    issue(State, timeout()).

issue(State, Timeout) ->
    Ttl = application:get_env(imboy, journal_lease_ttl_seconds, 1800),
    msg_journal_auth_lease:issue(State, session_purpose(State), Ttl, Timeout).

timeout() ->
    case application:get_env(imboy_journal, default_timeout, 5000) of
        Millis when is_integer(Millis), Millis > 0 -> Millis;
        _ -> 5000
    end.
