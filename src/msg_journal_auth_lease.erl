-module(msg_journal_auth_lease).
-moduledoc """
Internal native-session and ordinary human C2C-text authorization leases.
Verify authenticates a proof. The consumer must perform its ordered Journal
check (or append) before acting. Issuance never registers or revives a fence.
""".
-export([issue/4, issue/5, verify/3]).
-on_load(init/0).

-ifdef(TEST).
-export([check_time/3]).
-endif.

-define(MAX_INT, 16#7fffffffffffffff).
-define(MAX_SKEW_MS, 5000).
-define(PURPOSE, <<"imboy/internal/native-chat-lease/v1">>).
-type purpose() :: ordinary_session | {ordinary_c2c_text, pos_integer()}.
-opaque lease() :: {map(), binary()}.
-export_type([lease/0, purpose/0]).

init() ->
    %% A VM restart invalidates local deadlines in Erlang monotonic time.
    Key = {?MODULE, boot},
    case persistent_term:get(Key, undefined) of
        %% This also runs during embedded boot, before the crypto application.
        %% Uniqueness identifies the VM time domain. The HMAC key is separate.
        undefined ->
            persistent_term:put(Key, {erlang:system_time(nanosecond), make_ref()});
        _ -> ok
    end,
    ok.

%% Resolve active versions from Ra. Normal issuance never creates a scope.
-spec issue(map(), purpose(), pos_integer(), pos_integer()) -> {ok, lease()} | {error, atom()}.
issue(State, Purpose, Ttl, Timeout) ->
    issue(State, Purpose, current, Ttl, Timeout).

-spec issue(map(), purpose(), map() | current, pos_integer(), pos_integer()) ->
    {ok, lease()} | {error, atom()}.
issue(State, Purpose, WantedVersions, Ttl, Timeout) when
    is_integer(Ttl),
    Ttl > 0,
    Ttl =< 1800,
    is_integer(Timeout),
    Timeout > 0
->
    try
        Mono = erlang:monotonic_time(millisecond),
        Deadline = Mono + Timeout,
        Wall = erlang:system_time(millisecond),
        {Scope, Ep, TkExp, Peer} = identity(State, Purpose),
        Key = signing_key(),
        #{actor := Uid, device := Did} = Scope,
        case msg_journal_lease_repo:read(Uid, Did, Ep, Peer, Deadline) of
            {ok, #{now_ms := DbWall} = Facts} ->
                require(abs(DbWall - Wall) =< ?MAX_SKEW_MS, clock_uncertain),
                Modes = policy(Purpose, Facts),
                ok = check_policy(Purpose, Modes),
                %% Only seed missing fences after the authoritative writable-PG
                %% snapshot has confirmed the user/device/session/relationship.
                %% Existing revoked fences are never revived by ordinary issuance.
                Versions = versions(Scope, WantedVersions, Deadline),
                validate_versions(Scope, Versions),
                Iat = min(Wall, DbWall),
                Exp = min(Iat + Ttl * 1000, TkExp * 1000),
                Proof = Scope#{versions => Versions, issued_at_ms => Iat, expires_at_ms => Exp},
                Claims = #{
                    proof => Proof,
                    policy => Modes,
                    session_epoch => Ep,
                    access_expires_at => TkExp,
                    boot => persistent_term:get({?MODULE, boot}),
                    until_mono => Mono + Exp - max(Wall, DbWall)
                },
                ok = check_time(Claims),
                Remaining = Deadline - erlang:monotonic_time(millisecond),
                require(Remaining > 0, unavailable),
                ok = active(Proof, Remaining),
                require(erlang:monotonic_time(millisecond) < Deadline, unavailable),
                ok = check_time(Claims),
                {ok, {Claims, signature(Claims, Key)}};
            {error, unavailable} ->
                {error, lease_storage_unavailable};
            {error, Reason} ->
                {error, Reason}
        end
    catch
        error:{deny, Why} -> {error, Why};
        _:_ -> {error, unavailable}
    end;
issue(_, _, _, _, _) ->
    {error, invalid_request}.

-spec verify(lease(), map(), purpose()) -> {ok, map()} | {error, atom()}.
verify(
    {
        #{proof := Proof, session_epoch := Ep, access_expires_at := TkExp, boot := Boot} = Claims,
        Sig
    },
    State,
    Purpose
) when
    is_binary(Sig), byte_size(Sig) =:= 32
->
    try
        {Scope, Ep, TkExp, _} = identity(State, Purpose),
        require(Boot =:= persistent_term:get({?MODULE, boot}), foreign_lease),
        require(crypto:hash_equals(Sig, signature(Claims, signing_key())), invalid_signature),
        Scope = maps:without([versions, issued_at_ms, expires_at_ms], Proof),
        ok = check_policy(Purpose, maps:get(policy, Claims)),
        ok = check_time(Claims),
        {ok, Proof}
    catch
        error:{deny, Why} -> {error, Why};
        _:_ -> {error, invalid_lease}
    end;
verify(_, _, _) ->
    {error, invalid_lease}.

identity(
    #{
        auth_did := Did,
        current_uid := Uid,
        token_type := <<"tk">>,
        session_epoch := Ep,
        journal_session_id := Sid,
        token_expire_at := TkExp
    } = State,
    Purpose
) ->
    require(
        maps:get(surface, State, native) =/= web_human andalso
            is_binary(Did) andalso byte_size(Did) > 0 andalso byte_size(Did) =< 256 andalso
            is_binary(Sid) andalso byte_size(Sid) =:= 64 andalso
            positive(Uid) andalso positive(Ep) andalso positive(TkExp),
        invalid_session
    ),
    Tenant =
        case application:get_env(imboy, journal_lease_tenant) of
            {ok, {dedicated, T}} when is_binary(T), byte_size(T) > 0, byte_size(T) =< 128 -> T;
            _ -> error({deny, tenant_unavailable})
        end,
    Base = #{tenant => Tenant, actor => Uid, device => Did, session => Sid},
    case Purpose of
        ordinary_session ->
            {Base#{aud => session}, Ep, TkExp, 0};
        {ordinary_c2c_text, Peer} ->
            require(positive(Peer) andalso Peer =/= Uid, invalid_scope),
            {Base#{aud => c2c_send, subject => Peer}, Ep, TkExp, Peer};
        _ ->
            error({deny, invalid_scope})
    end;
identity(_, _) ->
    error({deny, invalid_session}).

versions(#{aud := Aud} = Scope, current, Deadline) ->
    Remaining = Deadline - erlang:monotonic_time(millisecond),
    require(Remaining > 0, unavailable),
    case imboy_journal:ensure_lease_versions(Aud, maps:remove(aud, Scope), Remaining) of
        {ok, {ok, V}, _} -> V;
        {ok, {error, _}, _} -> error({deny, fence_rejected});
        _ -> error({deny, unavailable})
    end;
versions(_, V, _) ->
    V.

validate_versions(#{aud := Aud}, Versions) when is_map(Versions) ->
    Keys =
        case Aud of
            session -> [actor, device, session];
            c2c_send -> [actor, device, session, subject, forward, reverse]
        end,
    require(
        map_size(Versions) =:= length(Keys) andalso
            lists:all(fun(K) -> positive(maps:get(K, Versions, undefined)) end, Keys),
        invalid_versions
    );
validate_versions(_, _) ->
    error({deny, invalid_versions}).

policy(ordinary_session, _) ->
    undefined;
policy({ordinary_c2c_text, _}, #{profile := P, capabilities := C}) ->
    imboy_policy:lease_encryption_modes(
        setting(P, product_profile, standard), setting(C, capabilities, #{})
    ).

check_policy(ordinary_session, undefined) ->
    ok;
check_policy({ordinary_c2c_text, _}, Modes) ->
    require(imboy_policy:lease_allows_plaintext(Modes), plaintext_forbidden).

setting([], Key, Default) -> application:get_env(imboy, Key, Default);
setting([Bin], _, _) when is_binary(Bin) -> jsone:decode(Bin, [{object_format, map}]).

check_time(Claims) ->
    check_time(Claims, erlang:system_time(millisecond), erlang:monotonic_time(millisecond)).

check_time(
    #{
        proof := #{issued_at_ms := I, expires_at_ms := E},
        access_expires_at := TkExp,
        until_mono := M
    },
    Wall,
    Mono
) ->
    require(
        I > 0 andalso E > I andalso E - I =< 1800000 andalso E =< TkExp * 1000 andalso
            Wall >= I andalso Wall < E andalso Mono < M,
        expired
    ).

active(#{aud := Aud} = Proof, Timeout) ->
    Result =
        case Aud of
            session -> imboy_journal:check_session_lease(Proof, Timeout);
            c2c_send -> imboy_journal:check_c2c_lease(Proof, Timeout)
        end,
    case Result of
        {ok, ok, _} -> ok;
        {ok, {error, _}, _} -> error({deny, fence_rejected});
        _ -> error({deny, unavailable})
    end.

signing_key() ->
    case config_ds:env(jwt_key, undefined) of
        K when is_binary(K), byte_size(K) >= 32 -> crypto:mac(hmac, sha256, K, ?PURPOSE);
        _ -> error({deny, signing_key_unavailable})
    end.

signature(Claims, Key) ->
    crypto:mac(hmac, sha256, Key, term_to_binary({?PURPOSE, Claims}, [deterministic])).
positive(I) -> is_integer(I) andalso I > 0 andalso I =< ?MAX_INT.
require(true, _) -> ok;
require(false, R) -> error({deny, R}).
