-module(msg_journal_bot_lease).
-moduledoc "Issue and recover peer-scoped Bot authorizations through Journal Ra.".

-export([authorize/3, device/0, rotate_device/2, rotate_block_pair_tx/4]).

-define(MAX_INT, 16#7fffffffffffffff).
-define(MAX_TTL, 36000).

-spec device() -> binary().
device() -> <<"bot-http:v1">>.

%% The caller holds the same Bot row lock used for issuance.
-spec rotate_device(pos_integer(), pos_integer()) -> ok | {error, unavailable}.
rotate_device(Actor, Timeout) when
    is_integer(Actor),
    Actor > 0,
    Actor =< ?MAX_INT,
    is_integer(Timeout),
    Timeout > 0
->
    Deadline = erlang:monotonic_time(millisecond) + Timeout,
    try
        Tenant = tenant(),
        Identity = #{
            tenant => Tenant,
            actor => Actor,
            device => device(),
            session => <<"bot-http:rotation:v1">>
        },
        rotate_device_fence(Identity, #{deadline => Deadline})
    catch
        throw:unavailable -> {error, unavailable}
    end;
rotate_device(_, _) ->
    {error, unavailable}.

rotate_device_fence(#{tenant := Tenant, actor := Actor, device := Device} = Identity, Context) ->
    advance_fence(session, Identity, device, {device, Tenant, Actor, Device}, Context).

%% Caller already holds the pair lock from prepare_deny_tx/3. Every C2C
%% proof covers both directional keys, so advancing one invalidates both.
-spec rotate_block_pair_tx(pid(), integer(), integer(), pos_integer()) ->
    {ok, bot | ordinary} | {error, unavailable}.
rotate_block_pair_tx(_, A, A, _) ->
    {ok, ordinary};
rotate_block_pair_tx(Conn, A, B, Timeout) ->
    Sql = <<"SELECT user_id FROM public.bot WHERE user_id IN ($1, $2) ORDER BY user_id LIMIT 1">>,
    case epgsql:equery(Conn, Sql, [A, B]) of
        {ok, _, []} -> {ok, ordinary};
        {ok, _, [{A}]} -> rotate_block_pair(A, B, Timeout);
        {ok, _, [{B}]} -> rotate_block_pair(B, A, Timeout);
        _ -> {error, unavailable}
    end.

rotate_block_pair(Actor, Peer, Timeout) ->
    try
        Tenant = tenant(),
        Context = #{deadline => erlang:monotonic_time(millisecond) + Timeout},
        Identity = #{
            tenant => Tenant,
            actor => Actor,
            subject => Peer,
            device => device(),
            session => <<"bot-http:rotation:v1">>
        },
        case advance_fence(c2c_send, Identity, forward, {relation, Tenant, Actor, Peer}, Context) of
            ok -> {ok, bot};
            {error, _} = Error -> Error
        end
    catch
        throw:unavailable -> {error, unavailable}
    end.

advance_fence(Audience, Identity, VersionName, Key, Context) ->
    case msg_journal_route_ops:ensure_lease_versions(Audience, Identity, remaining(Context)) of
        {ok, {ok, #{VersionName := Version}}, _} when
            is_integer(Version), Version > 0, Version < ?MAX_INT
        ->
            case
                msg_journal_route_lease:set_lease_fence(
                    Key, Version + 1, active, remaining(Context)
                )
            of
                {ok, ok, _} -> ok;
                _ -> {error, unavailable}
            end;
        _ ->
            {error, unavailable}
    end.

-spec authorize(binary(), pos_integer(), pos_integer()) ->
    {ok, pos_integer(), map()} | {error, denied | unavailable}.
authorize(Token, Peer, Timeout) when
    is_binary(Token),
    byte_size(Token) > 0,
    byte_size(Token) =< 128,
    is_integer(Peer),
    Peer > 0,
    Peer =< ?MAX_INT,
    is_integer(Timeout),
    Timeout > 0
->
    Deadline = erlang:monotonic_time(millisecond) + Timeout,
    try
        Context = context(Token, Peer, Deadline),
        case grant(Context, read(Context)) of
            missing ->
                issue(Token, Context);
            stale ->
                case issue(Token, Context) of
                    {error, unavailable} -> {error, denied};
                    Renewed -> Renewed
                end;
            Result ->
                Result
        end
    catch
        throw:unavailable -> {error, unavailable}
    end;
authorize(_, _, _) ->
    {error, denied}.

tenant() ->
    case application:get_env(imboy, journal_lease_tenant) of
        {ok, {dedicated, Tenant}} when
            is_binary(Tenant), byte_size(Tenant) > 0, byte_size(Tenant) =< 128
        ->
            Tenant;
        _ ->
            throw(unavailable)
    end.

context(Token, Peer, Deadline) ->
    Tenant = tenant(),
    case config_ds:env(jwt_key, undefined) of
        Root when is_binary(Root), byte_size(Root) >= 32 ->
            Key = mac(Root, <<"imboy:bot-direct-grant:v1">>),
            Credential = mac(Key, <<"credential:", Token/binary>>),
            PeerKey = mac(Key, <<"peer:", Credential/binary, Peer:64>>),
            #{
                tenant => Tenant,
                subject => Peer,
                session => <<"bot-http:session:v1">>,
                key => <<"bot-direct:", PeerKey/binary>>,
                secret => Key,
                deadline => Deadline
            };
        _ ->
            throw(unavailable)
    end.

read(#{key := Key} = Context) ->
    request_grant(Context, {read, Key}).

request_grant(#{tenant := Tenant} = Context, Command) ->
    case msg_journal_route_lease:expiring_grant(Tenant, Command, remaining(Context)) of
        {ok, Reply, _} -> Reply;
        _ -> throw(unavailable)
    end.

grant(_, missing) ->
    missing;
grant(Context, {grant, End, Value}) ->
    case decode(Context, Value) of
        {ok, #{issued_at_ms := Start, expires_at_ms := End} = Proof} ->
            Now = erlang:system_time(millisecond),
            if
                Now >= End -> missing;
                Now >= Start -> check(Context, Proof, Now);
                true -> {error, denied}
            end;
        _ ->
            {error, unavailable}
    end;
grant(_, _) ->
    {error, unavailable}.

issue(Token, #{subject := Peer} = Context) ->
    Result = elib_pg:with_tx(fun(Conn) ->
        case bot_repo:authorize_direct_tx(Conn, Token, Peer) of
            {ok, Actor} ->
                case moment_notice_revision:lock_deny_pair_tx(Conn, Actor, Peer) of
                    ok -> issue_locked(Conn, Token, Actor, Context);
                    {error, _} -> {error, unavailable}
                end;
            Error ->
                Error
        end
    end),
    case Result of
        {ok, _, _} -> Result;
        stale -> {error, denied};
        {error, denied} -> Result;
        _ -> {error, unavailable}
    end.

issue_locked(Conn, Token, Actor, #{subject := Peer} = Context) ->
    Record = read(Context),
    case grant(Context, Record) of
        State when State =:= missing; State =:= stale ->
            Identity = scope(Context, Actor),
            case
                msg_journal_route_ops:ensure_lease_versions(c2c_send, Identity, remaining(Context))
            of
                {ok, {ok, Versions}, _} ->
                    case bot_repo:authorize_direct_tx(Conn, Token, Peer) of
                        {ok, Actor} -> publish(Context, Record, Identity, Versions);
                        {error, _} = Error -> Error;
                        _ -> {error, denied}
                    end;
                {ok, {error, lease_fence_mismatch}, _} ->
                    {error, denied};
                _ ->
                    {error, unavailable}
            end;
        {ok, Actor, _} = Existing ->
            Existing;
        {ok, _, _} ->
            {error, denied};
        Error ->
            Error
    end.

scope(#{tenant := Tenant, subject := Peer, session := Session}, Actor) ->
    #{tenant => Tenant, subject => Peer, session => Session, actor => Actor, device => device()}.

publish(#{key := Key} = Context, Record, Identity, Versions) ->
    Ttl = application:get_env(imboy, journal_lease_ttl_seconds, 2040),
    case is_integer(Ttl) andalso Ttl > 0 andalso Ttl =< ?MAX_TTL of
        true ->
            Now = erlang:system_time(millisecond),
            Proof = Identity#{
                aud => c2c_send,
                versions => Versions,
                issued_at_ms => Now,
                expires_at_ms => Now + Ttl * 1000
            },
            publish_checked(Context, Key, Record, Proof, Now);
        false ->
            {error, unavailable}
    end.

publish_checked(Context, Key, Record, #{expires_at_ms := End} = Proof, Now) ->
    case check(Context, Proof, Now) of
        {ok, _, _} ->
            Value = encode(Context, Proof),
            case request_grant(Context, {put, Key, Record, End, Value}) of
                ok -> check(Context, Proof, erlang:system_time(millisecond));
                _ -> {error, unavailable}
            end;
        Error ->
            Error
    end.

encode(Context, #{
    actor := Actor,
    issued_at_ms := Start,
    expires_at_ms := End,
    versions := #{actor := A, device := D, session := S, subject := P, forward := F, reverse := R}
}) ->
    Data = <<Actor:64, Start:64, End:64, A:64, D:64, S:64, P:64, F:64, R:64>>,
    <<Data/binary, (signature(Context, Data))/binary>>.

decode(Context, <<Data:72/binary, Sig:32/binary>>) ->
    case crypto:hash_equals(signature(Context, Data), Sig) of
        true ->
            <<Actor:64, Start:64, End:64, A:64, D:64, S:64, P:64, F:64, R:64>> = Data,
            Proof = (scope(Context, Actor))#{
                aud => c2c_send,
                issued_at_ms => Start,
                expires_at_ms => End,
                versions => #{
                    actor => A, device => D, session => S, subject => P, forward => F, reverse => R
                }
            },
            {ok, Proof};
        false ->
            error
    end;
decode(_, _) ->
    error.

signature(#{secret := Secret, key := Key, tenant := Tenant}, Data) ->
    mac(Secret, term_to_binary({Tenant, Key, Data}, [deterministic])).

mac(Secret, Data) -> crypto:mac(hmac, sha256, Secret, Data).

check(Context, #{actor := Actor, expires_at_ms := End} = Grant, Now) when Now < End ->
    Proof = msg_journal_auth_lease:ra_proof(Grant, Now),
    case msg_journal_route_ops:check_c2c_lease(Proof, remaining(Context)) of
        {ok, ok, _} -> {ok, Actor, Proof};
        {ok, {error, lease_fence_mismatch}, _} -> stale;
        {ok, {error, _}, _} -> {error, denied};
        _ -> {error, unavailable}
    end;
check(_, _, _) ->
    {error, denied}.

remaining(#{deadline := Deadline}) ->
    case Deadline - erlang:monotonic_time(millisecond) of
        N when N > 0 -> N;
        _ -> throw(unavailable)
    end.
