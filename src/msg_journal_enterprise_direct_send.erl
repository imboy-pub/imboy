-module(msg_journal_enterprise_direct_send).
-moduledoc "Submit provisioned enterprise message routes through Journal only.".
-export([send/2, send/4, submit_group/3, submit_channel/3]).

-define(EVENT_GRANT_TTL_MS, 30000).

%% Callers use the lease and epoch issued during prewarming. The credential
%% grant itself is admitted lazily on the first Journal read that needs it.
-spec send(map(), pos_integer()) ->
    {ok, new, map(), tuple()} | {ok, duplicate, map()} | {error, term()}.
send(#{method := Method, path := Path, headers := Headers} = Request, Timeout) when
    is_integer(Timeout), Timeout > 0
->
    Deadline = erlang:monotonic_time(millisecond) + Timeout,
    Auth = fun() ->
        case msg_journal_enterprise_credential_warm:read_admitted(Request, remaining(Deadline)) of
            {ok, Witness} -> {ok, rate_context(Witness)};
            Error -> Error
        end
    end,
    case enterprise_internal_auth:decide(Method, Path, Headers, Auth) of
        {ok, #{verified_witness := Witness}} -> send_prepared(Request, Witness, Deadline);
        {error, _} = Error -> Error
    end;
send(_, _) ->
    {error, invalid_enterprise_resource}.

send_prepared(Request, Witness, Deadline) ->
    case send_with_route(Request, Witness, Deadline) of
        {error, enterprise_resource_stale} ->
            %% A revision pinned by the cached route moved (an identity mapping
            %% write is the common case) or the route lease ran out. The route
            %% was refused before any append, so the same signed request can be
            %% retried once after provisioning it again from PostgreSQL.
            case
                msg_journal_enterprise_direct_resource:warm_for_send(
                    Request, Witness, remaining(Deadline)
                )
            of
                ok -> send_with_route(Request, Witness, Deadline);
                Error -> Error
            end;
        Result ->
            Result
    end.

rate_context(
    #{
        binding := #{
            credential_domain := Domain, organization_id := Org, credential_id := Credential
        },
        grant := #{source_id := Source}
    } = Witness
) ->
    Ctx = #{
        source_kind => Domain,
        source_id => Source,
        organization_id => Org,
        credential_id => Credential,
        authentication => hmac,
        verified_witness => Witness
    },
    Ctx#{integration_system_id => Source}.

send_with_route(Request, Witness, Deadline) ->
    case read_or_prepare_route(Request, Witness, Deadline) of
        {ok, #{channel_id := _} = Resource} ->
            submit_channel(Resource, Witness, remaining(Deadline));
        {ok, #{group_id := _} = Resource} ->
            submit_group(Resource, Witness, remaining(Deadline));
        {ok, #{route := {Epoch, #{tenant := Tenant} = Lease}} = Resource} ->
            case application:get_env(imboy, journal_lease_tenant) of
                {ok, {dedicated, Tenant}} -> submit(Resource, Witness, Epoch, Lease, Deadline);
                _ -> {error, security_gate_closed}
            end;
        {ok, _} ->
            {error, enterprise_resource_stale};
        Error ->
            Error
    end.

read_or_prepare_route(Request, Witness, Deadline) ->
    case msg_journal_enterprise_direct_resource:read(Request, Witness, remaining(Deadline)) of
        {error, enterprise_resource_cache_miss} ->
            case
                msg_journal_enterprise_direct_resource:warm_for_send(
                    Request, Witness, remaining(Deadline)
                )
            of
                ok ->
                    msg_journal_enterprise_direct_resource:read(
                        Request, Witness, remaining(Deadline)
                    );
                Error ->
                    Error
            end;
        Result ->
            Result
    end.

%% The caller supplies the current provisioned conversation epoch and lease.
%% This entry point never consults PostgreSQL or writes a second store.
-spec send(map(), pos_integer(), map(), pos_integer()) ->
    {ok, new, map(), tuple()}
    | {ok, duplicate, map()}
    | {error, term()}.
send(Request, Epoch, #{tenant := Tenant} = Lease, Timeout) when
    is_integer(Epoch), Epoch > 0, is_integer(Timeout), Timeout > 0
->
    Deadline = erlang:monotonic_time(millisecond) + Timeout,
    case application:get_env(imboy, journal_lease_tenant) of
        {ok, {dedicated, Tenant}} -> verify_and_send(Request, Epoch, Lease, Deadline);
        _ -> {error, security_gate_closed}
    end;
send(_, _, _, _) ->
    {error, invalid_enterprise_resource}.

verify_and_send(Request, Epoch, Lease, Deadline) ->
    case msg_journal_enterprise_credential_reader:read_verified(Request, remaining(Deadline)) of
        {ok, Witness} ->
            case
                msg_journal_enterprise_direct_resource:read(Request, Witness, remaining(Deadline))
            of
                {ok, Resource} -> submit(Resource, Witness, Epoch, Lease, Deadline);
                Error -> Error
            end;
        %% No PostgreSQL on this entry: a grant that needs admission or a
        %% refresh keeps the closed-gate / invalid-credential reply it had.
        {error, credential_grant_missing} ->
            {error, security_gate_closed};
        {error, credential_grant_stale} ->
            {error, invalid_credential};
        Error ->
            Error
    end.

submit(
    #{sender_uid := Sender, recipient_uid := Recipient, expires_at_ms := Expiry} = Resource,
    Witness,
    Epoch,
    #{
        tenant := Tenant,
        actor := Sender,
        subject := Recipient,
        expires_at_ms := LeaseExpiry
    } = Lease,
    Deadline
) when
    is_integer(Expiry), is_integer(LeaseExpiry)
->
    Now = erlang:system_time(millisecond),
    GrantExpiry = min(min(Expiry, LeaseExpiry), Now + ?EVENT_GRANT_TTL_MS),
    case
        {
            GrantExpiry > Now,
            msg_journal_route_enterprise:enterprise_receipt_cutover(
                Tenant, status, remaining(Deadline)
            )
        }
    of
        {true, {ok, {ready, ReceiptEpoch, _, _}, _}} ->
            encode_and_append(
                Resource, Witness, Epoch, Lease, ReceiptEpoch, Now, GrantExpiry, Deadline
            );
        {true, _} ->
            {error, enterprise_receipt_not_ready};
        {false, _} ->
            {error, enterprise_resource_stale}
    end;
submit(_, _, _, _, _) ->
    {error, invalid_enterprise_resource}.

encode_and_append(
    Resource,
    Witness,
    Epoch,
    #{tenant := Tenant} = Lease,
    ReceiptEpoch,
    Now,
    Expiry,
    Deadline
) ->
    MsgId = elib_uuid:gen_v7(),
    RowId = elib_tsid:generate(msg_c2c),
    case msg_journal_enterprise_direct_intent:wal_context(Resource, MsgId, Now, RowId) of
        {ok, Context} ->
            #{receipt := Receipt, resource_revisions := Rules, message_fingerprint := Fingerprint} =
                Resource,
            Response = #{
                resource_id => RowId,
                response_code => 200,
                response_body => jsone:encode(response_body(Resource, MsgId, RowId, Now))
            },
            Authority = (msg_journal_enterprise_machine_authority:from_witness(Witness))#{
                receipt => Receipt#{response => Response},
                receipt_epoch => ReceiptEpoch,
                resource_revisions => Rules,
                message_fingerprint => Fingerprint
            },
            case publish_event_grant(Tenant, Context, Authority, Expiry, Deadline) of
                {ok, Key} ->
                    Result = msg_journal_writer:append_enterprise_c2c(
                        Context,
                        Epoch,
                        Lease,
                        Authority#{resource_grant_key => Key},
                        remaining(Deadline)
                    ),
                    notify_recipient(Tenant, Resource, Result);
                Error ->
                    Error
            end;
        Error ->
            Error
    end.

%% 每一种发送方归属都走同一条在线投递/唤醒链。应用与系统身份的消息此前只落
%% WAL，端上要重进会话才出现（PG30 bot/企业应用收口实测）；投递面对归属与
%% 正文 origin 的一致性复核在 msg_journal_c2c_delivery，这里不再按归属分叉。
notify_recipient(
    Tenant,
    #{recipient_uid := Recipient},
    {ok, new, _, Position} = Result
) ->
    _ = elib_async:async(fun() ->
        case
            try
                msg_journal_c2c_delivery:after_enterprise_append(Tenant, Position)
            catch
                Class:Failure -> {error, {Class, Failure}}
            end
        of
            {error, Reason} ->
                logger:warning("Enterprise C2C online delivery failed: ~p", [Reason]),
                case imboy_syn:notify_offline_pull(Recipient, notify_wal_offline_pull) of
                    ok ->
                        ok;
                    {error, WakeFailure} ->
                        logger:warning("Enterprise C2C WAL pull wakeup failed: ~p", [WakeFailure])
                end;
            _ ->
                ok
        end
    end),
    Result;
notify_recipient(_, _, Result) ->
    Result.

publish_event_grant(Tenant, Context, Authority, Expiry, Deadline) ->
    case msg_journal_writer:encode_enterprise_c2c(Context) of
        {ok, Event} -> publish_exact_event_grant(Tenant, Event, Authority, Expiry, Deadline);
        Error -> Error
    end.

publish_exact_event_grant(Tenant, Event, Authority, Expiry, Deadline) ->
    case imboy_journal_expiring_grant:enterprise_resource_binding(Authority, Event) of
        {ok, Key, Digest} ->
            case
                msg_journal_route_lease:expiring_grant(
                    Tenant, {put, Key, missing, Expiry, Digest}, remaining(Deadline)
                )
            of
                {ok, ok, _} -> {ok, Key};
                {ok, {error, Reason}, _} -> {error, Reason};
                _ -> {error, security_gate_closed}
            end;
        Error ->
            Error
    end.

%% Internal entry point after signed enterprise group scope and resource verification.
-spec submit_group(map(), map(), pos_integer()) ->
    {ok, new, map(), tuple()}
    | {ok, duplicate, map()}
    | {error, term()}.
submit_group(
    #{
        sender_kind := SenderKind,
        sender_uid := Actor,
        group_id := Group,
        msg_type := <<"text">>,
        payload := #{<<"content">> := Text},
        expires_at_ms := Expiry,
        receipt := Receipt,
        resource_revisions := Rules,
        message_fingerprint := <<_:32/binary>>,
        source_kind := Domain,
        source_id := Source,
        organization_id := Org,
        route := {Epoch, #{tenant := Tenant, actor := Actor, expires_at_ms := LeaseExpiry} = Lease}
    } = Resource,
    Witness,
    Timeout
) when
    is_integer(Timeout),
    Timeout > 0,
    is_integer(Expiry),
    is_integer(LeaseExpiry),
    is_binary(Text),
    byte_size(Text) > 0,
    byte_size(Text) =< 4000,
    is_map(Witness),
    is_map(Receipt),
    is_list(Rules),
    Rules =/= [],
    Domain =:= integration_system,
    (SenderKind =:= <<"human">> orelse SenderKind =:= <<"system">>),
    is_integer(Source),
    Source > 0,
    is_integer(Org),
    Org > 0,
    is_integer(Group),
    Group > 0,
    is_integer(Actor),
    Actor > 0,
    is_integer(Epoch),
    Epoch > 0
->
    Now = erlang:system_time(millisecond),
    GrantExpiry = min(min(Expiry, LeaseExpiry), Now + ?EVENT_GRANT_TTL_MS),
    case {GrantExpiry > Now, application:get_env(imboy, journal_lease_tenant)} of
        {true, {ok, {dedicated, Tenant}}} ->
            Deadline = erlang:monotonic_time(millisecond) + Timeout,
            submit_group_snapshot(
                Group, Epoch, Lease, Resource, Witness, Now, GrantExpiry, Deadline
            );
        _ ->
            {error, enterprise_resource_stale}
    end;
submit_group(_, _, _) ->
    {error, invalid_enterprise_resource}.

submit_group_snapshot(
    Group, Epoch, #{tenant := Tenant} = Lease, Resource, Witness, Now, Expiry, Deadline
) ->
    case
        msg_journal_route_enterprise:enterprise_receipt_cutover(Tenant, status, remaining(Deadline))
    of
        {ok, {ready, ReceiptEpoch, _, _}, _} ->
            case
                group_send_context(Resource, Witness, Group, Epoch, Lease, remaining(Deadline))
            of
                {ok, {ok, #{member_version := Version, recipient_uids := Uids}}, _}
                    when map_get(sender_kind, Resource) =:= <<"human">> ->
                    append_group(
                        Resource,
                        Witness,
                        Epoch,
                        Lease,
                        ReceiptEpoch,
                        Version,
                        Uids,
                        Now,
                        Expiry,
                        Deadline
                    );
                {ok, {ok, #{recipient_uids := Uids}}, _}
                    when map_get(sender_kind, Resource) =:= <<"system">> ->
                    append_group(Resource, Witness, Epoch, Lease, ReceiptEpoch, system, Uids,
                        Now, Expiry, Deadline);
                {ok, {error, Reason}, _} ->
                    msg_journal_enterprise_direct_resource:classify_group_context_error(
                        Reason, Resource, Group, Epoch, Lease, Deadline
                    );
                {error, _} = Error -> Error;
                _ ->
                    {error, security_gate_closed}
            end;
        _ ->
            {error, enterprise_receipt_not_ready}
    end.

group_send_context(#{sender_kind := <<"human">>}, _, Group, Epoch, Lease, Timeout) ->
    msg_journal_route_enterprise:enterprise_group_send_context(Group, Epoch, Lease, Timeout);
group_send_context(#{sender_kind := <<"system">>, source_id := Source,
        origin_extra := #{integration_system_id := Source, display_name := Display},
        resource_revisions := Rules}, Witness, Group, Epoch, Lease, Timeout) ->
    msg_journal_route_enterprise:enterprise_system_group_send_context(Group, Epoch, Lease,
        Source, Display, (msg_journal_enterprise_machine_authority:from_witness(Witness))#{
            resource_revisions => Rules}, Timeout);
group_send_context(_,_,_,_,_,_) -> {error, invalid_enterprise_resource}.

append_group(
    #{
        group_id := Group,
        receipt := Receipt,
        resource_revisions := Rules,
        message_fingerprint := Fingerprint
    } = Resource,
    Witness,
    Epoch,
    #{tenant := Tenant} = Lease,
    ReceiptEpoch,
    Version,
    Uids,
    Now,
    Expiry,
    Deadline
) ->
    MsgId = elib_uuid:gen_v7(),
    RowId = elib_tsid:generate(msg_c2g),
    Event = group_event(Resource, MsgId, RowId, Uids, Now),
    Response = #{
        resource_id => RowId,
        response_code => 200,
        response_body => jsone:encode(response_body(Resource, MsgId, RowId, Now))
    },
    Authority = (msg_journal_enterprise_machine_authority:from_witness(Witness))#{
        receipt => Receipt#{response => Response},
        receipt_epoch => ReceiptEpoch,
        resource_revisions => Rules,
        message_fingerprint => Fingerprint
    },
    case publish_exact_event_grant(Tenant, Event, Authority, Expiry, Deadline) of
        {ok, Key} ->
            Result = case Version of
                system -> msg_journal_route_enterprise:append_enterprise_system_group(
                    Event, Group, Epoch, Lease, Authority#{resource_grant_key => Key}, remaining(Deadline));
                _ -> msg_journal_route_enterprise:append_enterprise_group(
                    Event, Group, Epoch, Version, Lease, Authority#{resource_grant_key => Key}, remaining(Deadline))
            end,
            group_result(Result, Group, Epoch);
        Error ->
            Error
    end.

group_event(
    #{sender_kind := <<"system">>, group_id := Group, sender_uid := Sender,
      source_kind := integration_system, source_id := Source, organization_id := Org,
      origin_extra := #{integration_system_id := Source, display_name := Display},
      correlation_id := Correlation, payload := #{<<"content">> := Text}},
    MsgId, RowId, Uids, Now
) ->
    Id = msg_journal_c2g_device_ack:message_event_id(MsgId),
    Body = #{<<"group_id">> => Group, <<"from_id">> => Sender,
        <<"sender_did">> => <<"enterprise-http:v1">>, <<"msg_id">> => MsgId,
        <<"created_at">> => Now, <<"text">> => Text,
        <<"enterprise_attribution">> => #{<<"organization_id">> => Org,
            <<"source_kind">> => <<"integration_system">>, <<"source_id">> => Source,
            <<"sender_kind">> => <<"system">>, <<"row_id">> => RowId,
            <<"display_name">> => Display, <<"correlation_id">> => Correlation}},
    #{event_id => Id, idempotency_key => Id, partition_key => <<"c2g:", (integer_to_binary(Group))/binary>>,
        event_type => <<"message.c2g.accepted">>, producer_id => integer_to_binary(Sender),
        schema_version => 5, accepted_at_ms => Now, recipient_uids => Uids, payload => jsone:encode(Body)};
group_event(
    #{
        sender_kind := <<"human">>,
        group_id := Group,
        sender_uid := Sender,
        source_kind := Domain,
        source_id := Source,
        organization_id := Org,
        payload := #{<<"content">> := Text}
    },
    MsgId,
    RowId,
    Uids,
    Now
) ->
    Id = msg_journal_c2g_device_ack:message_event_id(MsgId),
    Body = #{
        <<"group_id">> => Group,
        <<"from_id">> => Sender,
        <<"sender_did">> => <<"enterprise-http:v1">>,
        <<"msg_id">> => MsgId,
        <<"created_at">> => Now,
        <<"text">> => Text,
        <<"enterprise_attribution">> => #{
            <<"organization_id">> => Org,
            <<"source_kind">> => atom_to_binary(Domain),
            <<"source_id">> => Source,
            <<"sender_kind">> => <<"human">>,
            <<"row_id">> => RowId
        }
    },
    #{
        event_id => Id,
        idempotency_key => Id,
        partition_key => <<"c2g:", (integer_to_binary(Group))/binary>>,
        event_type => <<"message.c2g.accepted">>,
        producer_id => integer_to_binary(Sender),
        schema_version => 1,
        accepted_at_ms => Now,
        recipient_uids => Uids,
        payload => jsone:encode(Body)
    }.

group_result({ok, {ok, committed, Response, {Id, _, _, _} = Position}, _}, Group, Epoch) ->
    Timeout = application:get_env(imboy_journal, default_timeout, 5000),
    ok = msg_journal_c2g_send:notify(new, Group, Epoch, Id, Timeout),
    {ok, new, Response, Position};
group_result({ok, {ok, duplicate, Response}, _}, _, _) ->
    {ok, duplicate, Response};
group_result({ok, {error, Reason}, _}, _, _) ->
    {error, Reason};
group_result({error, _} = Error, _, _) ->
    Error;
group_result({timeout, _}, _, _) ->
    {error, outcome_unknown};
group_result(_, _, _) ->
    {error, security_gate_closed}.

-spec submit_channel(map(), map(), pos_integer()) ->
    {ok, new, map(), tuple()}
    | {ok, duplicate, map()}
    | {error, term()}.
submit_channel(
    #{
        channel_id := Channel,
        sender_kind := <<"human">>,
        sender_uid := Actor,
        msg_type := <<"text">>,
        payload := #{<<"content">> := Text} = Payload,
        expires_at_ms := Expiry,
        receipt := Receipt,
        resource_revisions := Rules,
        message_fingerprint := <<_:32/binary>> = Fingerprint,
        source_kind := Domain,
        source_id := Source,
        organization_id := Org,
        route :=
            {channel, #{tenant := Tenant, actor := Actor, expires_at_ms := LeaseExpiry} = Lease}
    } = Resource,
    Witness,
    Timeout
) when
    is_integer(Timeout),
    Timeout > 0,
    is_integer(Expiry),
    is_integer(LeaseExpiry),
    is_integer(Channel),
    Channel > 0,
    is_integer(Actor),
    Actor > 0,
    is_integer(Org),
    Org > 0,
    is_integer(Source),
    Source > 0,
    Domain =:= integration_system,
    is_map(Receipt),
    is_map(Witness),
    is_list(Rules),
    Rules =/= [],
    is_binary(Text),
    byte_size(Text) > 0,
    byte_size(Text) =< 4000
->
    Now = erlang:system_time(millisecond),
    GrantExpiry = min(min(Expiry, LeaseExpiry), Now + ?EVENT_GRANT_TTL_MS),
    case application:get_env(imboy, journal_lease_tenant) of
        {ok, {dedicated, Tenant}} when GrantExpiry > Now ->
            Deadline = erlang:monotonic_time(millisecond) + Timeout,
            case
                msg_journal_route_enterprise:enterprise_receipt_cutover(
                    Tenant, status, remaining(Deadline)
                )
            of
                {ok, {ready, ReceiptEpoch, _, _}, _} ->
                    MsgId = elib_uuid:gen_v7(),
                    RowId = elib_tsid:generate(channel_message),
                    Body = #{
                        <<"kind">> => <<"publish">>,
                        <<"actor_id">> => Actor,
                        <<"message_id">> => RowId,
                        <<"msg_type">> => <<"text">>,
                        <<"content">> => Text,
                        <<"message_payload">> => Payload,
                        <<"author_name">> => <<>>,
                        <<"author_avatar">> => <<>>,
                        <<"created_at_ms">> => Now,
                        <<"enterprise_attribution">> => #{
                            <<"organization_id">> => Org,
                            <<"source_kind">> => atom_to_binary(Domain),
                            <<"source_id">> => Source,
                            <<"sender_kind">> => <<"human">>,
                            <<"msg_id">> => MsgId
                        }
                    },
                    Response = #{
                        resource_id => RowId,
                        response_code => 200,
                        response_body => jsone:encode(response_body(Resource, MsgId, RowId, Now))
                    },
                    Authority = (msg_journal_enterprise_machine_authority:from_witness(Witness))#{
                        receipt => Receipt#{response => Response},
                        receipt_epoch => ReceiptEpoch,
                        resource_revisions => Rules,
                        message_fingerprint => Fingerprint
                    },
                    append_channel(Channel, MsgId, Body, Lease, Authority, GrantExpiry, Deadline);
                _ ->
                    {error, enterprise_receipt_not_ready}
            end;
        _ ->
            {error, enterprise_resource_stale}
    end;
submit_channel(_, _, _) ->
    {error, invalid_enterprise_resource}.

append_channel(
    Channel, MsgId, Body, #{tenant := Tenant, actor := Actor} = Lease, Authority, Expiry, Deadline
) ->
    case
        msg_journal_channel_feed_writer:enterprise_publish_request(
            Channel, MsgId, Body, Lease, remaining(Deadline)
        )
    of
        {ok, Request} ->
            {ok, Event} = imboy_journal_fenced_append:event(Request, #{
                tenant => Tenant, actor => Actor
            }),
            case publish_exact_event_grant(Tenant, Event, Authority, Expiry, Deadline) of
                {ok, Key} ->
                    channel_result(
                        msg_journal_route_enterprise:append_enterprise_channel(
                            Request,
                            Lease,
                            Authority#{resource_grant_key => Key},
                            remaining(Deadline)
                        )
                    );
                Error ->
                    Error
            end;
        Error ->
            Error
    end.

channel_result({ok, {ok, committed, Response, Position}, _}) -> {ok, new, Response, Position};
channel_result({ok, {ok, duplicate, Response}, _}) -> {ok, duplicate, Response};
channel_result({ok, {error, Reason}, _}) -> {error, Reason};
channel_result({error, _} = Error) -> Error;
channel_result({timeout, _}) -> {error, outcome_unknown};
channel_result(_) -> {error, security_gate_closed}.

response_body(
    #{sender_kind := Kind, sender_uid := Sender, source_id := Source},
    MsgId,
    RowId,
    Now
) ->
    SenderId =
        case Kind of
            <<"system">> -> null;
            _ -> Sender
        end,
    Body = #{
        <<"msg_id">> => MsgId,
        <<"webhook_resource_id">> => RowId,
        <<"sender_kind">> => Kind,
        <<"sender_user_id">> => SenderId,
        <<"accepted_at">> => Now
    },
    Body#{
        <<"origin_kind">> => <<"integration_system">>,
        <<"origin_application_id">> => null,
        <<"integration_system_id">> => Source
    }.

remaining(Deadline) -> max(1, Deadline - erlang:monotonic_time(millisecond)).
