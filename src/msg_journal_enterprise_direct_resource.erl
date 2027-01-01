-module(msg_journal_enterprise_direct_resource).
-moduledoc "Replicated reusable resource authority for signed enterprise direct requests.".
-export([warm/2, warm_for_send/3, publish_committed/4, read/3, provision_group_route/2,
    classify_group_context_error/6]).

-define(MAX_VALUE, 1024).
-define(MAX_LEASE_MS, 36000000).

%% Prewarm uses its own fresh nonce. A subsequent send signs a new request.
-spec warm(map(), pos_integer()) -> ok | {error, term()}.
warm(#{method := <<"POST">> = Method, path := Path} = Request, Timeout) when
    is_binary(Path), is_integer(Timeout), Timeout > 0
->
    case enterprise_internal_routes:match(Method, Path) of
        {ok, #{id := Route}} when
            Route =:= <<"INT-09">>; Route =:= <<"INT-10">>; Route =:= <<"INT-50">>
        ->
            warm_signed(Request, Route, Timeout);
        _ ->
            {error, invalid_credential}
    end;
warm(_, _) ->
    {error, invalid_credential}.

warm_signed(
    #{method := Method, path := Path, query := Query, body := Body, headers := Headers} = Request,
    Route,
    Timeout
) when is_binary(Query), is_binary(Body), is_map(Headers) ->
    Deadline = erlang:monotonic_time(millisecond) + Timeout,
    case
        {
            msg_journal_enterprise_credential_reader:read_verified(Request, Timeout),
            enterprise_internal_signature:parse(Headers, erlang:system_time(second))
        }
    of
        {{ok, Witness}, {ok, Signed}} ->
            Result = elib_pg:with_tx(fun(Conn) ->
                enterprise_internal_auth:with_signed_authority_tx(
                    Conn,
                    Method,
                    Path,
                    Query,
                    Body,
                    Signed#{headers => Headers},
                    fun(Ctx, _, _) ->
                        prepare_warm_grant(Conn, Ctx, Request, Witness, Route)
                    end
                )
            end),
            publish_after_commit(Result, Request, Witness, Deadline);
        {{error, Closed}, _} when
            Closed =:= security_gate_closed; Closed =:= credential_grant_missing
        ->
            {error, Closed};
        _ ->
            {error, invalid_credential}
    end;
warm_signed(_, _, _) ->
    {error, invalid_credential}.

prepare_warm_grant(Conn, Ctx, Request, Witness, <<"INT-09">>) ->
    msg_journal_enterprise_direct_intent:prepare_grant_tx(Conn, Ctx, Request, Witness);
prepare_warm_grant(Conn, Ctx, Request, Witness, _) ->
    msg_journal_enterprise_direct_intent:prepare_target_grant_tx(Conn, Ctx, Request, Witness).

%% Cold provisioning runs only after the live credential and HTTP rate gate.
-spec warm_for_send(map(), map(), pos_integer()) -> ok | {error, term()}.
warm_for_send(Request, #{nonce_epoch := Epoch} = Witness, Timeout) when
    is_integer(Timeout), Timeout > 0
->
    Deadline = erlang:monotonic_time(millisecond) + Timeout,
    case request_resource_key(Request, Witness) of
        {ok, _, _, Scope} ->
            Result = elib_pg:with_tx(fun(Conn) ->
                enterprise_internal_auth:with_direct_wal_authority_tx(Conn, Request, Epoch, fun(
                    Ctx
                ) ->
                    prepare_scoped_grant(Conn, Ctx, Request, Witness, Scope)
                end)
            end),
            publish_after_commit(Result, Request, Witness, Deadline);
        Error ->
            Error
    end;
warm_for_send(_, _, _) ->
    {error, invalid_credential}.

prepare_scoped_grant(Conn, Ctx, Request, Witness, {_, _, {Kind, _}, inline}) when
    Kind =:= group; Kind =:= channel
->
    msg_journal_enterprise_direct_intent:prepare_target_grant_tx(Conn, Ctx, Request, Witness);
prepare_scoped_grant(Conn, Ctx, Request, Witness, _) ->
    msg_journal_enterprise_direct_intent:prepare_grant_tx(Conn, Ctx, Request, Witness).

publish_after_commit(
    {ok, #{resource_scope := {_, _, _, inline}} = Resource}, Request, Witness, Deadline
) ->
    case Deadline > erlang:monotonic_time(millisecond) of
        true ->
            case provision_scoped_route(Resource, Deadline) of
                {ok, Provisioned} ->
                    publish_committed(Request, Witness, Provisioned, time_left(Deadline));
                Error ->
                    Error
            end;
        false ->
            {error, security_gate_closed}
    end;
publish_after_commit({ok, #{resource_scope := {_, _, _, {asset, _}}}}, _, _, _) ->
    {error, enterprise_attachment_authority_unavailable};
publish_after_commit({error, _} = Error, _, _, _) ->
    Error;
publish_after_commit({rollback, Reason}, _, _, _) ->
    {error, Reason};
publish_after_commit(_, _, _, _) ->
    {error, security_gate_closed}.

provision_scoped_route(#{resource_scope := {_, _, {group, _}, inline}} = Resource, Deadline) ->
    provision_group_route(Resource, time_left(Deadline));
provision_scoped_route(
    #{
        resource_scope := {_, _, {channel, Channel}, inline},
        sender_uid := Sender,
        expires_at_ms := Expiry,
        organization_id := Org,
        workspace_id := Workspace
    } = Resource,
    Deadline
) ->
    case {configured_tenant(), msg_journal_channel_cutover:ownership_precondition(Channel)} of
        {{ok, Tenant}, {ok, _}} ->
            case msg_journal_channel_cutover:status_precondition(Channel) of
                {ok, {_, _, <<"active:workspace:organization:", Org:64, Workspace:64>>}} ->
                    case
                        msg_journal_channel_cutover:replicate_audience(Channel, time_left(Deadline))
                    of
                        ok ->
                            issue_lease(
                                Resource,
                                session,
                                lease_identity(Resource, Tenant, Sender),
                                channel,
                                Expiry,
                                Deadline
                            );
                        {error, _} = Error ->
                            Error
                    end;
                _ ->
                    {error, channel_owner_unavailable}
            end;
        _ ->
            {error, channel_owner_unavailable}
    end;
provision_scoped_route(Resource, Deadline) ->
    provision_route(Resource, Deadline).

provision_route(
    #{sender_uid := Sender, recipient_uid := Recipient, expires_at_ms := Expiry} = Resource,
    Deadline
) ->
    case configured_tenant() of
        {ok, Tenant} ->
            case
                msg_journal_route_enterprise:enterprise_receipt_cutover(
                    Tenant, status, time_left(Deadline)
                )
            of
                {ok, {ready, _, _, _}, _} ->
                    case msg_journal_c2c_cutover:ensure(Sender, Recipient, time_left(Deadline)) of
                        {ok, #{cutover_epoch := Epoch}} ->
                            issue_route_lease(
                                Resource, Tenant, Sender, Recipient, Epoch, Expiry, Deadline
                            );
                        {error, _} = Error ->
                            Error;
                        _ ->
                            {error, security_gate_closed}
                    end;
                _ ->
                    {error, enterprise_receipt_not_ready}
            end;
        Error ->
            Error
    end.

-spec provision_group_route(map(), pos_integer()) -> {ok, map()} | {error, term()}.
provision_group_route(
    #{
        sender_kind := SenderKind,
        sender_uid := Sender,
        group_id := Group,
        expires_at_ms := Expiry,
        credential_binding := #{
            credential_domain := Domain,
            credential_id := Credential,
            organization_id := Org
        }
    } = Resource,
    Timeout
) when
    ((SenderKind =:= <<"human">> andalso (Domain =:= application orelse Domain =:= integration_system)) orelse
        (SenderKind =:= <<"system">> andalso Domain =:= integration_system)),
    is_integer(Credential),
    Credential > 0,
    is_integer(Org),
    Org > 0,
    is_integer(Expiry),
    is_integer(Sender),
    Sender > 0,
    is_integer(Group),
    Group > 0,
    is_integer(Timeout),
    Timeout > 0
->
    Deadline = erlang:monotonic_time(millisecond) + Timeout,
    case configured_tenant() of
        {ok, Tenant} -> provision_owned_group(Resource, Tenant, Sender, Group, Expiry, Deadline);
        Error -> Error
    end;
provision_group_route(_, _) ->
    {error, invalid_enterprise_resource}.

provision_owned_group(Resource, Tenant, Sender, Group, Expiry, Deadline) ->
    Partition = <<"c2g:", (integer_to_binary(Group))/binary>>,
    case msg_journal_route_lease:partition_cutover(Partition, time_left(Deadline)) of
        {ok, {ok, #{tenant := Tenant, cutover_epoch := Epoch}}, _} ->
            Identity = lease_identity(Resource, Tenant, Sender),
            case issue_lease(Resource, session, Identity, Epoch, Expiry, Deadline) of
                {ok, #{sender_kind := <<"system">>} = Provisioned} ->
                    %% Fresh signed system context is rechecked in submit_group.
                    {ok, Provisioned};
                {ok, #{route := {Epoch, Lease}} = Provisioned} ->
                    case
                        msg_journal_route_enterprise:enterprise_group_send_context(
                            Group, Epoch, Lease, time_left(Deadline)
                        )
                    of
                        {ok, {ok, _}, _} -> {ok, Provisioned};
                        {ok, {error, Reason}, _} ->
                            classify_group_context_error(Reason, Resource, Group, Epoch, Lease, Deadline);
                        _ -> {error, security_gate_closed}
                    end;
                Error ->
                    Error
            end;
        _ ->
            {error, group_owner_unavailable}
    end.

%% The parent's generic deny also covers stale/expired grants. Do not
%% turn it into a permanent membership denial unless the current owned
%% Journal group proves the very same signed human actor is absent/revoked.
%% This is a bounded read after explicit pre-append rejection, never retry.
-spec classify_group_context_error(term(), map(), pos_integer(), pos_integer(), map(), integer()) ->
    {error, term()}.
classify_group_context_error(group_parent_denied,
    #{sender_kind := <<"human">>, sender_uid := Actor, group_id := Group},
    Group, Epoch, #{tenant := Tenant, actor := Actor}, Deadline)
    when is_binary(Tenant), byte_size(Tenant) > 0, is_integer(Group), Group > 0,
         is_integer(Epoch), Epoch > 0, is_integer(Actor), Actor > 0, is_integer(Deadline) ->
    case Deadline - erlang:monotonic_time(millisecond) of
        Remaining when Remaining > 0 ->
            Status = try
                msg_journal_route_group_read:group_member_status(Group, Tenant, Epoch, Actor, Remaining)
            catch
                Class:_ ->
                    logger:warning("Enterprise group member status classification unavailable class=~p", [Class]),
                    unavailable
            end,
            case Deadline > erlang:monotonic_time(millisecond) of
                true -> classify_confirmed_membership(Status);
                false -> {error, group_parent_denied}
            end;
        _ -> {error, group_parent_denied}
    end;
classify_group_context_error(Reason, _, _, _, _, _) -> {error, Reason}.

classify_confirmed_membership({ok, {ok, revoked, Version}, _})
    when is_integer(Version), Version > 0, Version =< 16#7fffffffffffffff ->
    {error, {<<"organization_boundary_violation">>, sender_not_group_member}};
classify_confirmed_membership({ok, {ok, absent}, _}) ->
    {error, {<<"organization_boundary_violation">>, sender_not_group_member}};
classify_confirmed_membership(_) -> {error, group_parent_denied}.

issue_route_lease(Resource, Tenant, Sender, Recipient, Epoch, Expiry, Deadline) ->
    Identity = lease_identity(Resource, Tenant, Sender),
    issue_lease(Resource, c2c_send, Identity#{subject => Recipient}, Epoch, Expiry, Deadline).

lease_identity(
    #{
        credential_binding := #{
            credential_domain := Domain,
            credential_id := Credential,
            organization_id := Org
        }
    },
    Tenant,
    Sender
) ->
    Session = crypto:hash(
        sha256, term_to_binary({enterprise_http_v1, Domain, Org, Credential}, [deterministic])
    ),
    #{tenant => Tenant, actor => Sender, session => Session, device => <<"enterprise-http:v1">>}.

issue_lease(Resource, Audience, Identity, Epoch, Expiry, Deadline) ->
    Now = erlang:system_time(millisecond),
    case application:get_env(imboy, journal_lease_ttl_seconds, 2040) of
        Ttl when is_integer(Ttl), Ttl > 0, Ttl * 1000 =< ?MAX_LEASE_MS, Expiry > Now ->
            %% Use the clock of the same replicated command as the fence
            %% versions. Producer time may differ by a scheduler tick; it
            %% remains an upper-bound input, never the lease issuance time.
            Upper = min(Expiry, Now + Ttl * 1000),
            case
                msg_journal_route_ops:ensure_enterprise_lease_versions_at(
                    Audience, Identity, time_left(Deadline)
                )
            of
                {ok, {ok, Versions, Issued}, _}
                    when is_map(Versions), is_integer(Issued), Issued > 0,
                         Issued < Upper, Issued =< 16#7fffffffffffffff ->
                    EffectiveExpiry = min(Upper, Issued + Ttl * 1000),
                    Lease = Identity#{
                        aud => Audience,
                        versions => Versions,
                        issued_at_ms => Issued,
                        expires_at_ms => EffectiveExpiry
                    },
                    case valid_enterprise_lease(Audience, Lease)
                        andalso EffectiveExpiry > erlang:system_time(millisecond)
                    of
                        true ->
                            {ok, Resource#{route => {Epoch, Lease}, expires_at_ms := EffectiveExpiry}};
                        false -> {error, security_gate_closed}
                    end;
                {ok, {error, Reason}, _} ->
                    {error, Reason};
                _ ->
                    {error, security_gate_closed}
            end;
        _ ->
            {error, security_gate_closed}
    end.

%% Reuse Journal's exact public proof shape and max-duration checks.
valid_enterprise_lease(session, Lease) ->
    imboy_journal_lease:valid_enterprise_group_proof(Lease);
valid_enterprise_lease(c2c_send, Lease) ->
    imboy_journal_lease:valid_enterprise_proof(Lease).

time_left(Deadline) -> max(1, Deadline - erlang:monotonic_time(millisecond)).

%% Only call with resource facts prepared during a successfully committed PG transaction.
-spec publish_committed(map(), map(), map(), pos_integer()) -> ok | {error, term()}.
publish_committed(
    Request,
    #{grant := #{source_id := Source, expires_at_ms := CredentialExpiry}} = Witness,
    #{source_id := Source, expires_at_ms := ResourceExpiry} = Resource,
    Timeout
) when
    is_integer(CredentialExpiry),
    is_integer(ResourceExpiry),
    ResourceExpiry =< CredentialExpiry,
    is_integer(Timeout),
    Timeout > 0
->
    case request_resource_key(Request, Witness) of
        {ok, Key, Binding, Scope} -> publish(Key, Binding, Scope, Witness, Resource, Timeout);
        Error -> Error
    end;
publish_committed(_, _, _, _) ->
    {error, enterprise_resource_stale}.

-spec read(map(), map(), pos_integer()) -> {ok, map()} | {error, term()}.
read(Request, Witness, Timeout) ->
    case request_resource_key(Request, Witness) of
        {ok, Key, Binding, Scope} ->
            case ra_call({read, Key}, Timeout) of
                {ok, {grant, Expiry, Sealed}, _} ->
                    case open(Key, Binding, Scope, Expiry, Sealed) of
                        {ok, Resource} -> reuse_scoped_grant(Request, Witness, Resource);
                        Error -> Error
                    end;
                {ok, missing, _} ->
                    {error, enterprise_resource_cache_miss};
                _ ->
                    {error, security_gate_closed}
            end;
        Error ->
            Error
    end.

reuse_scoped_grant(Request, Witness, #{resource_scope := {_, _, {Kind, _}, inline}} = Resource) when
    Kind =:= group; Kind =:= channel
->
    msg_journal_enterprise_direct_intent:reuse_target_grant({Request, Witness}, Resource);
reuse_scoped_grant(Request, Witness, Resource) ->
    msg_journal_enterprise_direct_intent:reuse_grant({Request, Witness}, Resource).

request_resource_key(#{path := Path, body := Body} = Request, #{
    binding := Binding,
    grant := #{source_id := Source},
    message_fingerprint := Fingerprint,
    authority_revisions := Revisions
}) when
    is_binary(Body), is_integer(Source), Source > 0, is_list(Revisions), Revisions =/= []
->
    Params = enterprise_internal_request:params(#{enterprise_internal_body => Body}),
    Input = enterprise_internal_request:message_input(Params),
    case
        {
            enterprise_internal_request:signed_message_fingerprint(Request),
            request_scope(Path, Input)
        }
    of
        {{ok, Fingerprint}, {ok, {_, _, _, inline} = Scope}} ->
            Identity = {Binding, Source, Scope, lists:sort(Revisions)},
            Hash = crypto:hash(
                sha256, term_to_binary(Identity, [deterministic, {minor_version, 2}])
            ),
            {ok, <<"enterprise-direct-reuse:v1:", Hash/binary>>, Binding, Scope};
        {{ok, Fingerprint}, {ok, {_, _, _, {asset, _}}}} ->
            {error, enterprise_attachment_authority_unavailable};
        {{ok, Fingerprint}, {error, invalid_request}} ->
            {error, invalid_request};
        _ ->
            {error, invalid_credential}
    end;
request_resource_key(_, _) ->
    {error, invalid_credential}.

request_scope(<<"/api/internal/v1/messages/direct">>, Input) ->
    enterprise_message_logic:direct_resource_scope(Input);
request_scope(Path, Input) ->
    msg_journal_enterprise_direct_intent:target_scope(Path, Input).

publish(
    Key,
    Binding,
    {<<"human">>, _, {channel, Channel}, inline} = Scope,
    Witness,
    #{
        credential_binding := Binding,
        resource_scope := Scope,
        channel_id := Channel,
        sender_uid := Sender,
        source_id := Source,
        resource_revisions := Rules,
        expires_at_ms := Expiry,
        route := Route
    },
    Timeout
) ->
    publish_sealed(
        Key, Expiry, {channel, Source, Sender, Channel, Rules, Route}, Rules, Witness, Timeout
    );
publish(
    Key,
    Binding,
    {<<"human">>, _, {group, Group}, inline} = Scope,
    Witness,
    #{
        credential_binding := Binding,
        resource_scope := Scope,
        group_id := Group,
        sender_uid := Sender,
        source_id := Source,
        resource_revisions := Rules,
        expires_at_ms := Expiry,
        route := Route
    },
    Timeout
) ->
    publish_sealed(
        Key, Expiry, {group, Source, Sender, Group, Rules, Route}, Rules, Witness, Timeout
    );
publish(
    Key, Binding, {<<"system">>, undefined, {group, Group}, inline} = Scope, Witness,
    #{credential_binding := Binding, resource_scope := Scope, group_id := Group,
        sender_kind := <<"system">>, sender_uid := Sender, source_id := Source,
        origin_extra := #{integration_system_id := Source, display_name := Display},
        resource_revisions := Rules, expires_at_ms := Expiry, route := Route}, Timeout
) ->
    publish_sealed(Key, Expiry, {system_group, Source, Sender, Group, Display, Rules, Route},
        Rules, Witness, Timeout);
publish(
    Key,
    Binding,
    Scope,
    Witness,
    #{
        credential_binding := Binding,
        resource_scope := Scope,
        expires_at_ms := Expiry,
        sender_uid := Sender,
        recipient_uid := Recipient,
        origin_extra := Extra,
        resource_revisions := Rules,
        source_id := Source
    } = Resource,
    Timeout
) ->
    Route = maps:get(route, Resource, undefined),
    publish_sealed(
        Key, Expiry, {Source, Sender, Recipient, Extra, Rules, Route}, Rules, Witness, Timeout
    );
publish(_, _, _, _, _, _) ->
    {error, enterprise_resource_stale}.

publish_sealed(Key, Expiry, Plain, Rules, Witness, Timeout) ->
    case seal(Key, Expiry, erlang:system_time(millisecond), Plain) of
        {ok, Sealed} ->
            Authority = maps:with(
                [nonce_epoch, grant_key, grant_digest, authority_revisions], Witness
            ),
            compare_and_publish(
                #{
                    key => Key,
                    expires_at_ms => Expiry,
                    value => Sealed,
                    resource_revisions => Rules,
                    authority => Authority
                },
                Timeout
            );
        Error ->
            Error
    end.

compare_and_publish(#{key := Key} = Publication, Timeout) ->
    Deadline = erlang:monotonic_time(millisecond) + Timeout,
    case ra_call({read, Key}, Timeout) of
        {ok, Expected, _} ->
            Remaining = max(1, Deadline - erlang:monotonic_time(millisecond)),
            case ra_publish(Publication#{expected => Expected}, Remaining) of
                {ok, ok, _} -> ok;
                {ok, {error, Reason}, _} -> {error, Reason};
                _ -> {error, security_gate_closed}
            end;
        _ ->
            {error, security_gate_closed}
    end.

seal(Key, Expiry, Now, Plain) ->
    with_key(Key, Expiry, Now, fun(Derived) ->
        case
            elib_cipher:aes_gcm_encrypt(term_to_binary(Plain, [deterministic, compressed]), Derived)
        of
            {ok, Value} when byte_size(Value) =< ?MAX_VALUE -> {ok, Value};
            _ -> {error, security_gate_closed}
        end
    end).

open(
    Key,
    #{credential_domain := Domain, organization_id := Org} = Binding,
    {Kind, _, _, _} = Scope,
    Expiry,
    Sealed
) when
    is_binary(Sealed), byte_size(Sealed) =< ?MAX_VALUE
->
    with_key(Key, Expiry, erlang:system_time(millisecond), fun(Derived) ->
        case elib_cipher:aes_gcm_decrypt(Sealed, Derived) of
            {ok, Plain} ->
                try binary_to_term(Plain, [safe]) of
                    {TargetKind, Source, Sender, Target, Rules, Route} when
                        is_integer(Source),
                        Source > 0,
                        is_integer(Sender),
                        Sender > 0,
                        is_integer(Target),
                        Target > 0,
                        (TargetKind =:= group orelse TargetKind =:= channel),
                        is_list(Rules),
                        Rules =/= [],
                        length(Rules) =< 16,
                        element(3, Scope) =:= {TargetKind, Target},
                        Kind =:= <<"human">>
                    ->
                        Field =
                            case TargetKind of
                                group -> group_id;
                                channel -> channel_id
                            end,
                        {ok, #{
                            credential_binding => Binding,
                            resource_scope => Scope,
                            sender_kind => Kind,
                            source_id => Source,
                            organization_id => Org,
                            source_kind => Domain,
                            sender_uid => Sender,
                            Field => Target,
                            resource_revisions => Rules,
                            expires_at_ms => Expiry,
                            route => Route
                        }};
                    {system_group, Source, Sender, Target, Display, Rules, Route} when
                        is_integer(Source), Source > 0, is_integer(Sender), Sender > 0,
                        is_integer(Target), Target > 0, is_binary(Display),
                        byte_size(Display) > 0, byte_size(Display) =< 256,
                        is_list(Rules), Rules =/= [], length(Rules) =< 16,
                        Scope =:= {<<"system">>, undefined, {group, Target}, inline},
                        Domain =:= integration_system ->
                        {ok, #{credential_binding => Binding, resource_scope => Scope,
                            sender_kind => Kind, source_id => Source, organization_id => Org,
                            source_kind => Domain, sender_uid => Sender, group_id => Target,
                            origin_extra => #{integration_system_id => Source, display_name => Display},
                            resource_revisions => Rules, expires_at_ms => Expiry, route => Route}};
                    {Source, Sender, Recipient, Extra, Rules, Route} when
                        is_integer(Source),
                        Source > 0,
                        is_integer(Sender),
                        Sender > 0,
                        is_integer(Recipient),
                        Recipient > 0,
                        Sender =/= Recipient,
                        is_binary(element(3, Scope)),
                        is_list(Rules),
                        Rules =/= [],
                        length(Rules) =< 16
                    ->
                        {ok, #{
                            credential_binding => Binding,
                            resource_scope => Scope,
                            sender_kind => Kind,
                            source_id => Source,
                            organization_id => Org,
                            source_kind => Domain,
                            sender_uid => Sender,
                            recipient_uid => Recipient,
                            origin_extra => Extra,
                            resource_revisions => Rules,
                            expires_at_ms => Expiry,
                            route => Route
                        }};
                    _ ->
                        {error, security_gate_closed}
                catch
                    error:badarg -> {error, security_gate_closed}
                end;
            _ ->
                {error, security_gate_closed}
        end
    end);
open(_, _, _, _, _) ->
    {error, security_gate_closed}.

with_key(Key, Expiry, Now, Fun) when
    is_integer(Expiry), Expiry > Now, Expiry =< 16#7fffffffffffffff, Expiry - Now =< ?MAX_LEASE_MS
->
    case {configured_tenant(), config_ds:env(postgre_aes_key, <<>>)} of
        {{ok, Tenant}, Root} when is_binary(Root), byte_size(Root) >= 32 ->
            Scope = term_to_binary({enterprise_direct_reuse_v1, Tenant, Expiry, Key}, [
                deterministic
            ]),
            Derived = crypto:mac(hmac, sha256, Root, Scope),
            Fun(Derived);
        _ ->
            {error, security_gate_closed}
    end;
with_key(_, _, _, _) ->
    {error, enterprise_resource_stale}.

ra_call(Command, Timeout) ->
    case configured_tenant() of
        {ok, Tenant} -> msg_journal_route_lease:expiring_grant(Tenant, Command, Timeout);
        Error -> Error
    end.

ra_publish(Publication, Timeout) ->
    case configured_tenant() of
        {ok, Tenant} ->
            msg_journal_route_enterprise:publish_enterprise_resource(Tenant, Publication, Timeout);
        Error ->
            Error
    end.

configured_tenant() ->
    case application:get_env(imboy, journal_lease_tenant) of
        {ok, {dedicated, Tenant}} when
            is_binary(Tenant), byte_size(Tenant) > 0, byte_size(Tenant) =< 128
        ->
            {ok, Tenant};
        _ ->
            {error, security_gate_closed}
    end.
