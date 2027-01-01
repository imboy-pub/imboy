-module(msg_journal_enterprise_direct_intent).
-moduledoc """
Prepare an enterprise direct message using its exact signed HTTP request
and the existing PostgreSQL sender, recipient and resource policy.
An intent is input to resource leasing, not a WAL append authorization.
""".

-export([
    prepare_tx/4,
    prepare_grant_tx/4,
    prepare_target_grant_tx/4,
    target_scope/2,
    reuse_target_grant/2,
    reuse_grant/2,
    wal_context/4
]).

-define(PATH, <<"/api/internal/v1/messages/direct">>).

-spec prepare_tx(epgsql:connection(), map(), map(), map()) -> {ok, map()} | {error, term()}.
prepare_tx(
    Conn,
    Ctx,
    #{method := <<"POST">>, path := ?PATH, body := Body, headers := Headers} = Request,
    #{
        message_fingerprint := Fingerprint,
        binding := Binding,
        grant := #{expires_at_ms := Expires} = Grant
    }
) when
    is_binary(Body), is_map(Headers), is_integer(Expires)
->
    Current = Expires > erlang:system_time(millisecond) andalso same_authority(Ctx, Binding, Grant),
    case {Current, enterprise_internal_request:signed_message_fingerprint(Request)} of
        {true, {ok, Fingerprint}} ->
            Idempotency = maps:get(<<"idempotency-key">>, Headers, undefined),
            case
                msg_journal_enterprise_idempotency:prepare(
                    Ctx, Idempotency, <<"POST">>, ?PATH, Body
                )
            of
                {ok, Receipt} -> prepare_authorized(Conn, Ctx, Body, Fingerprint, Receipt, Grant);
                Error -> Error
            end;
        _ ->
            {error, invalid_credential}
    end;
prepare_tx(_, _, _, _) ->
    {error, invalid_credential}.

%% Keep the transaction open through publication of the resulting grant.
-spec prepare_grant_tx(epgsql:connection(), map(), map(), map()) -> {ok, map()} | {error, term()}.
prepare_grant_tx(
    Conn,
    #{organization_id := Org, source_kind := Domain, source_id := Source} = Ctx,
    #{body := Body} = Request,
    Witness
) ->
    case prepare_tx(Conn, Ctx, Request, Witness) of
        {ok, #{sender_kind := Kind, sender_uid := Sender, recipient_uid := Recipient} = Intent} ->
            Params = enterprise_internal_request:params(#{enterprise_internal_body => Body}),
            Humans = human_references(Kind, Sender, Recipient, Params),
            AccountTypes = [{Recipient, <<"active:0">>}, {Sender, sender_account_type(Kind)}],
            case resource_revisions(Conn, Org, Domain, Source, AccountTypes, Humans) of
                {ok, Rules} ->
                    case
                        enterprise_message_logic:direct_resource_scope(
                            enterprise_internal_request:message_input(Params)
                        )
                    of
                        {ok, Scope} ->
                            {ok, Intent#{
                                resource_revisions => Rules,
                                resource_scope => Scope,
                                credential_binding => maps:get(binding, Witness)
                            }};
                        Error ->
                            Error
                    end;
                Error ->
                    Error
            end;
        Error ->
            Error
    end;
prepare_grant_tx(_, _, _, _) ->
    {error, invalid_credential}.

%% Prepare a Human text grant with the same scoped policy as the group HTTP handler.
-spec prepare_target_grant_tx(epgsql:connection(), map(), map(), map()) ->
    {ok, map()} | {error, term()}.
prepare_target_grant_tx(
    Conn,
    #{organization_id := Org, source_kind := Domain, source_id := Source} = Ctx,
    #{method := <<"POST">>, path := Path, body := Body, headers := Headers} = Request,
    #{
        binding := Binding,
        message_fingerprint := Fingerprint,
        grant := #{expires_at_ms := Expiry} = Grant
    }
) when is_integer(Expiry), is_binary(Body), is_map(Headers) ->
    case Expiry > erlang:system_time(millisecond) andalso same_authority(Ctx, Binding, Grant) of
        true ->
            Input = enterprise_internal_request:message_input(
                enterprise_internal_request:params(#{enterprise_internal_body => Body})
            ),
            case
                {
                    enterprise_internal_request:signed_message_fingerprint(Request),
                    target_scope(Path, Input)
                }
            of
                {{ok, Fingerprint}, {ok, {SenderKind, External, {Kind, Target}, inline} = Scope}}
                    when SenderKind =:= <<"human">>; SenderKind =:= <<"system">> ->
                    Key = maps:get(<<"idempotency-key">>, Headers, undefined),
                    case
                        msg_journal_enterprise_idempotency:prepare(Ctx, Key, <<"POST">>, Path, Body)
                    of
                        {ok, Receipt} ->
                            case prepare_authorized_target(Conn, Ctx, Kind, Target, Input) of
                                {ok, #{sender_uid := Sender} = Prepared} when SenderKind =:= <<"human">>; map_get(sender_kind, Prepared) =:= SenderKind ->
                                    case
                                        target_resource_revisions(
                                            Conn, Org, Domain, Source, Kind, Target,
                                            SenderKind, Sender, External, Prepared
                                        )
                                    of
                                        {ok, Rules} ->
                                            {ok, Prepared#{
                                                source_id => Source,
                                                source_kind => Domain,
                                                organization_id => Org,
                                                resource_revisions => Rules,
                                                resource_scope => Scope,
                                                message_fingerprint => Fingerprint,
                                                receipt => Receipt,
                                                correlation_id => Key,
                                                expires_at_ms => Expiry,
                                                credential_binding => Binding
                                            }};
                                        Error ->
                                            Error
                                    end;
                                Error ->
                                    Error
                            end;
                        Error ->
                            Error
                    end;
                _ ->
                    {error, invalid_request}
            end;
        false ->
            {error, invalid_credential}
    end;
prepare_target_grant_tx(_, _, _, _) ->
    {error, invalid_credential}.

target_scope(<<"/api/internal/v1/groups/", Rest/binary>>, Input) ->
    target_scope(group, Rest, Input);
target_scope(<<"/api/internal/v1/channels/", Rest/binary>>, Input) ->
    target_scope(channel, Rest, Input);
target_scope(_, _) ->
    {error, invalid_request}.

target_scope(group, Rest, #{sender_mode := <<"system">>} = Input) ->
    case enterprise_message_logic:system_group_resource_scope(Input) of
        true -> target_scope_id(group, Rest, <<"system">>, undefined);
        false -> {error, invalid_request}
    end;
target_scope(Kind, Rest, #{
    sender_mode := <<"human">>, sender_user_id := External, msg_type := <<"text">>
}) when
    is_binary(External), byte_size(External) > 0
->
    target_scope_id(Kind, Rest, <<"human">>, External);
target_scope(_, _, _) ->
    {error, invalid_request}.

target_scope_id(Kind, Rest, SenderKind, External) ->
    case binary:split(Rest, <<"/">>) of
        [GroupBin, <<"messages">>] when byte_size(GroupBin) > 0, byte_size(GroupBin) =< 19 ->
            try binary_to_integer(GroupBin) of
                Group when Group > 0, Group =< 16#7fffffffffffffff ->
                    case integer_to_binary(Group) of
                        GroupBin -> {ok, {SenderKind, External, {Kind, Group}, inline}};
                        _ -> {error, invalid_request}
                    end;
                _ ->
                    {error, invalid_request}
            catch
                error:badarg -> {error, invalid_request}
            end;
        _ ->
            {error, invalid_request}
    end.

target_resource_revisions(Conn, Org, Domain, Source, _, _, <<"human">>, Sender, External, _) ->
    resource_revisions(Conn, Org, Domain, Source, [{Sender, <<"active:0">>}], [{Sender, External}]);
target_resource_revisions(Conn, Org, integration_system, Source, group, Group, <<"system">>, Sender,
        undefined, #{origin_extra := #{integration_system_id := Source, display_name := Display}}) ->
    case resource_revisions(Conn, Org, integration_system, Source, [{Sender, <<"active:3">>}], []) of
        {ok, Rules} ->
            case enterprise_announcement_group_revision:verified_tx(Conn, Org, Source, Group,
                    #{shadow_uid => Sender, display_name => Display}) of
                {ok, Rule} -> {ok, [Rule | Rules]};
                {error, _} = Error -> Error
            end;
        {error, _} = Error -> Error
    end;
target_resource_revisions(_,_,_,_,_,_,_,_,_,_) -> {error, invalid_enterprise_resource}.

-spec reuse_target_grant({map(), map()}, map()) -> {ok, map()} | {error, term()}.
reuse_target_grant(
    {#{method := <<"POST">>, path := Path, body := Body, headers := Headers} = Request, #{
        binding := #{credential_domain := Domain, organization_id := Org} = Binding,
        message_fingerprint := Fingerprint,
        grant := #{source_id := Source, expires_at_ms := CredentialExpiry}
    }},
    #{
        credential_binding := Binding,
        resource_scope := {SenderKind, _, {Kind, _}, inline} = Scope,
        sender_kind := SenderKind,
        sender_uid := Sender,
        source_id := Source,
        source_kind := Domain,
        organization_id := Org,
        expires_at_ms := Expiry
    } = Resource
) when
    is_integer(Expiry), is_integer(CredentialExpiry),
    ((SenderKind =:= <<"human">> andalso (Kind =:= group orelse Kind =:= channel)) orelse
        (SenderKind =:= <<"system">> andalso Kind =:= group andalso Domain =:= integration_system))
->
    Current = min(Expiry, CredentialExpiry) > erlang:system_time(millisecond),
    Input = enterprise_internal_request:message_input(
        enterprise_internal_request:params(#{enterprise_internal_body => Body})
    ),
    case
        {Current, enterprise_internal_request:signed_message_fingerprint(Request),
            target_scope(Path, Input)}
    of
        {true, {ok, Fingerprint}, {ok, Scope}} ->
            Ctx = #{
                organization_id => Org,
                source_kind => Domain,
                source_id => Source,
                application_id => Source
            },
            case
                msg_journal_enterprise_idempotency:prepare(
                    Ctx,
                    maps:get(<<"idempotency-key">>, Headers, undefined),
                    <<"POST">>,
                    Path,
                    Body
                )
            of
                {ok, Receipt} ->
                    case
                        enterprise_message_logic:build_payload(
                            undefined, Ctx, Input, SenderKind, Sender, maps:get(origin_extra, Resource, undefined)
                        )
                    of
                        {ok, <<"text">>, Payload} ->
                            {ok, Resource#{
                                msg_type => <<"text">>,
                                payload => Payload,
                                receipt => Receipt,
                                correlation_id => maps:get(<<"idempotency-key">>, Headers),
                                message_fingerprint => Fingerprint,
                                expires_at_ms := min(Expiry, CredentialExpiry)
                            }};
                        Error ->
                            Error
                    end;
                Error ->
                    Error
            end;
        _ ->
            {error, enterprise_resource_stale}
    end;
reuse_target_grant(_, _) ->
    {error, enterprise_resource_stale}.

prepare_authorized_target(Conn, Ctx, group, Group, Input) ->
    case enterprise_group_logic:boundary_workspace_tx(Conn, Ctx, Group) of
        {ok, Workspace} ->
            case enterprise_internal_boundary:enforce(Conn, Ctx, <<"INT-10">>, Workspace) of
                ok ->
                    case enterprise_message_logic:prepare_group_tx(Conn, Ctx, Group, Input) of
                        {ok, #{workspace_id := Workspace} = Prepared} -> {ok, Prepared};
                        {ok, _} -> {error, enterprise_resource_stale};
                        Error -> Error
                    end;
                {error, Code} ->
                    {error, {enterprise_internal_boundary:error_code(Code), resource_attribution}}
            end;
        Error ->
            Error
    end;
prepare_authorized_target(Conn, Ctx, channel, Channel, Input) ->
    case enterprise_channel_logic:locate_tx(Conn, Ctx, Channel) of
        {ok, #{<<"workspace_id">> := Workspace}} ->
            case enterprise_internal_boundary:enforce(Conn, Ctx, <<"INT-50">>, Workspace) of
                ok ->
                    case
                        enterprise_channel_message_logic:prepare_channel_tx(
                            Conn, Ctx, Channel, Input
                        )
                    of
                        {ok, #{workspace_id := Workspace} = Prepared} -> {ok, Prepared};
                        {ok, _} -> {error, enterprise_resource_stale};
                        Error -> Error
                    end;
                {error, Code} ->
                    {error, {enterprise_internal_boundary:error_code(Code), resource_attribution}}
            end;
        Error ->
            Error
    end.

%% Scope is from a trusted prewarmed resource grant, Witness from the fresh
%% signed request. The result still requires all current Ra revisions and lease.
-spec reuse_grant({map(), map()}, map()) -> {ok, map()} | {error, term()}.
reuse_grant(
    {#{method := <<"POST">>, path := ?PATH, body := Body, headers := Headers} = Request, #{
        binding := #{credential_domain := Domain, organization_id := Org} = Binding,
        message_fingerprint := Fingerprint,
        grant := #{source_id := Source, expires_at_ms := CredentialExpiry}
    }},
    #{
        credential_binding := Binding,
        resource_scope := {Kind, _, _, inline} = Scope,
        sender_kind := Kind,
        sender_uid := Sender,
        origin_extra := Extra,
        source_id := Source,
        source_kind := Domain,
        organization_id := Org,
        expires_at_ms := Expiry
    } = Resource
) when
    is_integer(Expiry), is_integer(CredentialExpiry)
->
    Current = min(Expiry, CredentialExpiry) > erlang:system_time(millisecond),
    Input = enterprise_internal_request:message_input(
        enterprise_internal_request:params(#{enterprise_internal_body => Body})
    ),
    case
        {Current, enterprise_internal_request:signed_message_fingerprint(Request),
            enterprise_message_logic:direct_resource_scope(Input)}
    of
        {true, {ok, Fingerprint}, {ok, Scope}} ->
            Ctx = #{
                organization_id => Org,
                source_kind => Domain,
                source_id => Source,
                application_id => Source
            },
            case
                msg_journal_enterprise_idempotency:prepare(
                    Ctx,
                    maps:get(<<"idempotency-key">>, Headers, undefined),
                    <<"POST">>,
                    ?PATH,
                    Body
                )
            of
                {ok, Receipt} ->
                    case
                        enterprise_message_logic:build_payload(
                            undefined, Ctx, Input, Kind, Sender, Extra
                        )
                    of
                        {ok, Type, Payload} ->
                            {ok, Resource#{
                                msg_type => Type,
                                payload => Payload,
                                receipt => Receipt,
                                message_fingerprint => Fingerprint,
                                expires_at_ms => min(Expiry, CredentialExpiry)
                            }};
                        Error ->
                            Error
                    end;
                Error ->
                    Error
            end;
        _ ->
            {error, enterprise_resource_stale}
    end;
reuse_grant(_, _) ->
    {error, enterprise_resource_stale}.

%% Build the existing C2C envelope from the prepared server payload.
%% The caller supplies one acceptance timestamp and message ID for the attempt.
-spec wal_context(map(), binary(), pos_integer(), pos_integer()) -> {ok, map()} | {error, term()}.
wal_context(
    #{
        sender_uid := Sender,
        recipient_uid := Recipient,
        msg_type := Type,
        sender_kind := Kind,
        organization_id := Org,
        source_kind := SourceKind,
        source_id := Source,
        payload := #{<<"origin">> := Origin} = Payload
    },
    MsgId,
    AcceptedMs,
    RowId
) when
    is_integer(Sender),
    Sender > 0,
    is_integer(Recipient),
    Recipient > 0,
    Sender =/= Recipient,
    is_binary(Type),
    byte_size(Type) > 0,
    is_binary(MsgId),
    byte_size(MsgId) > 0,
    is_integer(AcceptedMs),
    AcceptedMs > 0,
    is_integer(RowId),
    RowId > 0,
    is_map(Origin),
    (SourceKind =:= application orelse SourceKind =:= integration_system)
->
    Timestamp = elib_dt:to_rfc3339(AcceptedMs, millisecond),
    Attribution = #{
        <<"organization_id">> => Org,
        <<"source_kind">> => atom_to_binary(SourceKind, utf8),
        <<"source_id">> => Source,
        <<"sender_kind">> => Kind,
        <<"row_id">> => RowId
    },
    {ok, #{
        from_id => Sender,
        to_id => Recipient,
        msg_id => MsgId,
        msg_type => Type,
        action => <<>>,
        payload_json => jsone:encode(Payload),
        created_at => Timestamp,
        server_ts => Timestamp,
        accepted_at => Timestamp,
        sender_did => <<>>,
        enterprise_attribution => Attribution
    }};
wal_context(_, _, _, _) ->
    {error, invalid_enterprise_event_context}.

human_references(<<"human">>, Sender, Recipient, Params) ->
    [
        {Sender, maps:get(<<"sender_user_id">>, Params)},
        {Recipient, maps:get(<<"recipient_user_id">>, Params)}
    ];
human_references(_, _, Recipient, Params) ->
    [{Recipient, maps:get(<<"recipient_user_id">>, Params)}].

sender_account_type(<<"human">>) -> <<"active:0">>;
sender_account_type(<<"system">>) -> <<"active:3">>;
sender_account_type(<<"application">>) -> any_active.

resource_revisions(Conn, Org, Domain, Source, AccountTypes, Humans) ->
    try
        Accounts = [
            account_rule(Conn, Uid, AccountTypes)
         || Uid <- lists:usort([Id || {Id, _} <- AccountTypes])
        ],
        {ok, Mapping} = require_result(
            msg_journal_enterprise_identity_revision:verified_tx(Conn, Org, Domain, Source)
        ),
        Members = [
            require_rule(msg_journal_organization_member_revision:verified_tx(Conn, Org, Uid))
         || Uid <- lists:usort([Id || {Id, _} <- Humans])
        ],
        lists:foreach(
            fun({Uid, External}) ->
                case
                    enterprise_external_identity_repo:active_human_snapshot_tx(
                        Conn, Org, Domain, Source, External
                    )
                of
                    {ok, Uid} -> ok;
                    {ok, _} -> throw({resource_authority, identity_not_mapped});
                    {error, Reason} -> throw({resource_authority, Reason})
                end
            end,
            Humans
        ),
        {ok, [Mapping | Accounts ++ Members]}
    catch
        throw:{resource_authority, Error} -> {error, Error}
    end.

account_rule(Conn, Uid, AccountTypes) ->
    {_, _, Value} =
        Rule = require_rule(msg_journal_enterprise_account_revision:verified_tx(Conn, Uid)),
    case
        lists:all(
            fun(Expected) -> Expected =:= any_active orelse Expected =:= Value end,
            [Type || {Id, Type} <- AccountTypes, Id =:= Uid]
        )
    of
        true -> Rule;
        false -> throw({resource_authority, invalid_account_type})
    end.

require_rule(Result) ->
    {ok, Rule} = require_result(Result),
    Rule.

require_result({ok, _} = Result) -> Result;
require_result({error, Reason}) -> throw({resource_authority, Reason}).

same_authority(
    #{
        authentication := hmac,
        source_kind := integration_system,
        source_id := Source,
        credential_id := Credential,
        organization_id := Org
    },
    #{credential_domain := integration_system, credential_id := Credential, organization_id := Org},
    #{source_id := Source}
) ->
    true;
same_authority(_, _, _) ->
    false.

prepare_authorized(
    Conn,
    Ctx,
    Body,
    Fingerprint,
    Receipt,
    #{expires_at_ms := Expires} = Grant
) ->
    case enterprise_internal_boundary:enforce(Conn, Ctx, <<"INT-09">>, undefined) of
        ok ->
            case resolve_principal(Conn, Ctx, Grant) of
                {ok, SenderCtx} ->
                    prepare_message(Conn, SenderCtx, Body, Fingerprint, Receipt, Expires);
                Error ->
                    Error
            end;
        {error, Code} ->
            {error, {enterprise_internal_boundary:error_code(Code), resource_attribution}}
    end.

resolve_principal(_, #{source_kind := integration_system} = Ctx, #{principal_user_id := null}) ->
    {ok, maps:remove(principal_user_id, Ctx)};
resolve_principal(_, _, _) ->
    {error, invalid_credential}.

prepare_message(Conn, Ctx, Body, Fingerprint, Receipt, Expires) ->
    Params = enterprise_internal_request:params(#{enterprise_internal_body => Body}),
    Input = enterprise_internal_request:message_input(Params),
    case enterprise_message_logic:prepare_direct_tx(Conn, Ctx, Input) of
        {ok, Prepared} ->
            Scope = maps:with([organization_id, source_kind, source_id], Ctx),
            {ok,
                maps:merge(
                    Prepared#{
                        message_fingerprint => Fingerprint,
                        receipt => Receipt,
                        expires_at_ms => Expires
                    },
                    Scope
                )};
        Error ->
            Error
    end.
