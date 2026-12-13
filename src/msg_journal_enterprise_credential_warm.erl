-module(msg_journal_enterprise_credential_warm).
-moduledoc """
Pre-admit a signed enterprise credential while PG is available.
The signed warming request consumes its own nonce. Use a new signed
request for a subsequent business send.
""".

-export([warm_tx/7]).

-spec warm_tx(epgsql:connection(), binary(), binary(), binary(), binary(), map(), pos_integer()) ->
    ok | {error, term()}.
warm_tx(Conn, <<"POST">> = Method, Path, Query, Body, Signed, Timeout) when
    is_binary(Path),
    is_binary(Query),
    is_binary(Body),
    is_map(Signed),
    is_integer(Timeout),
    Timeout > 0
->
    case enterprise_internal_routes:match(Method, Path) of
        {ok, #{id := Route}} when
            Route =:= <<"INT-09">>; Route =:= <<"INT-10">>; Route =:= <<"INT-50">>
        ->
            Deadline = erlang:monotonic_time(millisecond) + Timeout,
            enterprise_internal_auth:with_signed_authority_tx(
                Conn,
                Method,
                Path,
                Query,
                Body,
                Signed,
                fun(Ctx, Secret, CredentialExpires) ->
                    warm_verified(Conn, Ctx, Secret, CredentialExpires, Signed, Deadline)
                end
            );
        _ ->
            {error, invalid_credential}
    end;
warm_tx(_, _, _, _, _, _, _) ->
    {error, invalid_credential}.

warm_verified(
    Conn,
    #{
        source_kind := Domain,
        source_id := Source,
        credential_id := Credential,
        organization_id := Org
    } = Ctx,
    Secret,
    CredentialExpires,
    Signed,
    Deadline
) ->
    try
        Tenant = tenant(),
        Epoch = nonce_epoch(Conn, Deadline),
        {BoundCtx, BindingExpires} = bind_organization(Conn, Ctx, Signed),
        {ok, CredentialRevision, <<1>>} = active_revision(
            Conn,
            enterprise_credential_revision:key(Domain, Credential),
            fun(C) -> enterprise_credential_revision:snapshot_tx(C, Domain, Credential) end
        ),
        {ok, SourceRevision, <<1>>} = active_revision(
            Conn,
            enterprise_source_revision:key(Domain, Source),
            fun(C) -> enterprise_source_revision:snapshot_tx(C, Domain, Source) end
        ),
        OrgRevision =
            case msg_journal_organization_lifecycle_revision:verified_tx(Conn, Org) of
                {ok, Verified} -> Verified;
                _ -> throw(security_gate_closed)
            end,
        publish(
            Tenant,
            BoundCtx#{organization_revision => OrgRevision},
            Secret,
            {CredentialExpires, BindingExpires},
            Signed,
            Epoch,
            CredentialRevision,
            SourceRevision,
            Deadline
        )
    catch
        throw:security_gate_closed -> {error, security_gate_closed};
        error:undef -> {error, security_gate_closed}
    end;
warm_verified(_, _, _, _, _, _) ->
    {error, security_gate_closed}.

bind_organization(Conn, #{source_kind := application} = Ctx, #{headers := Headers}) ->
    Target = maps:get(<<"x-imboy-organization">>, Headers, undefined),
    case enterprise_application_directory_revision:verified_target_tx(Conn, Ctx, Target) of
        {ok, Revision, Expires, SelectionRevision} ->
            WireExpiry =
                case Expires of
                    null -> 0;
                    _ -> Expires
                end,
            {
                Ctx#{
                    organization_binding => {Revision, WireExpiry},
                    organization_selection_revision => SelectionRevision
                },
                Expires
            };
        _ ->
            throw(security_gate_closed)
    end;
bind_organization(
    Conn,
    #{source_kind := integration_system, source_id := Source, organization_id := Org} = Ctx,
    Signed
) ->
    case enterprise_internal_auth:organization_target(Signed) of
        {ok, Alias} ->
            case enterprise_binding_revision:verified_tx(Conn, Source, Alias) of
                {ok, {_, Revision, <<1, Org:64, Expiry:64>>}, Org, Expires} ->
                    {Ctx#{organization_binding => {Revision, Expiry}}, Expires};
                _ ->
                    throw(security_gate_closed)
            end;
        _ ->
            throw(security_gate_closed)
    end.

active_revision(Conn, Key, Snapshot) ->
    case journal_revision_guard:verified_revision_tx(Conn, Key, Snapshot) of
        {ok, _, <<1>>} = Active -> Active;
        _ -> throw(security_gate_closed)
    end.

nonce_epoch(Conn, Deadline) ->
    case enterprise_internal_signature_repo:authority_tx(Conn) of
        {ok, {ra, Epoch}} ->
            case msg_journal_enterprise_nonce:check_ready_epoch(Epoch, remaining(Deadline)) of
                ok -> Epoch;
                _ -> throw(security_gate_closed)
            end;
        _ ->
            throw(security_gate_closed)
    end.

publish(
    Tenant,
    Ctx,
    Secret,
    CredentialExpires,
    Signed,
    Epoch,
    CredentialRevision,
    SourceRevision,
    Deadline
) ->
    Now = erlang:system_time(millisecond),
    Expires = grant_expiry(Now, CredentialExpires),
    case
        {
            msg_journal_enterprise_credential:wire_key(Signed),
            msg_journal_enterprise_credential:seal_wire(
                Signed, Ctx, Secret, Expires, Now, Epoch, CredentialRevision, SourceRevision
            )
        }
    of
        {{ok, Key}, {ok, Value}} ->
            case imboy_journal:expiring_grant(Tenant, {read, Key}, remaining(Deadline)) of
                {ok, Prior, _} ->
                    case
                        imboy_journal:expiring_grant(
                            Tenant, {put, Key, Prior, Expires, Value}, remaining(Deadline)
                        )
                    of
                        {ok, ok, _} -> ok;
                        _ -> {error, security_gate_closed}
                    end;
                _ ->
                    {error, security_gate_closed}
            end;
        _ ->
            {error, security_gate_closed}
    end.

grant_expiry(Now, {CredentialExpires, BindingExpires}) ->
    Ttl = application:get_env(imboy, journal_lease_ttl_seconds, 1800),
    case is_integer(Ttl) andalso Ttl > 0 andalso Ttl =< 36000 of
        true ->
            min(
                Now + Ttl * 1000,
                min(credential_expiry(CredentialExpires), binding_expiry(BindingExpires))
            );
        false ->
            throw(security_gate_closed)
    end.

binding_expiry(null) -> 16#7fffffffffffffff;
binding_expiry(Expires) -> Expires.

credential_expiry(null) ->
    16#7fffffffffffffff;
credential_expiry(Expiry) when is_binary(Expiry) ->
    try elib_dt:rfc3339_to(Expiry, millisecond) of
        Timestamp when is_integer(Timestamp), Timestamp > 0 -> Timestamp;
        _ -> throw(security_gate_closed)
    catch
        _:_ -> throw(security_gate_closed)
    end;
credential_expiry(_) ->
    throw(security_gate_closed).

tenant() ->
    case application:get_env(imboy, journal_lease_tenant) of
        {ok, {dedicated, Key}} when is_binary(Key), byte_size(Key) > 0, byte_size(Key) =< 128 ->
            Key;
        _ ->
            throw(security_gate_closed)
    end.

remaining(Deadline) ->
    case Deadline - erlang:monotonic_time(millisecond) of
        Left when Left > 0 -> Left;
        _ -> throw(security_gate_closed)
    end.
