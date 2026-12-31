-module(organization_direct_conversation_message_logic).
-moduledoc """
Admission and reliable write for organization direct conversation messages.

The frame selects its conversation with the optional `conversation_kind` /
`conversation_id` pair (both or neither; personal frames carry neither). The
server derives the organization from the immutable conversation row, checks
membership through the ordered member revision fence, applies the deployment
encryption policy and reuses the existing Journal C2C partition, sequence
mapping, ACK and delivery pipeline with the organization lease purpose.
""".

-export([owns_frame/1, selection/1, send/5]).

-define(KIND, <<"organization_direct">>).
-define(MAX_ID, 16#7fffffffffffffff).

%% @doc A frame selects this path when either conversation key is present.
%% A malformed selection is rejected on the organization path, never downgraded
%% to a personal message.
-spec owns_frame(term()) -> boolean().
owns_frame(Data) when is_map(Data) ->
    maps:is_key(<<"conversation_kind">>, Data) orelse
        maps:is_key(<<"conversation_id">>, Data);
owns_frame(_) ->
    false.

-spec selection(map()) -> {ok, pos_integer()} | {error, invalid_conversation_selection}.
selection(Data) when is_map(Data) ->
    case {maps:find(<<"conversation_kind">>, Data), maps:find(<<"conversation_id">>, Data)} of
        {{ok, ?KIND}, {ok, RawId}} ->
            case positive_id(RawId) of
                {ok, Id} -> {ok, Id};
                error -> {error, invalid_conversation_selection}
            end;
        _ ->
            {error, invalid_conversation_selection}
    end;
selection(_) ->
    {error, invalid_conversation_selection}.

-spec send(binary(), integer(), binary() | integer(), integer(), map()) ->
    ok | {reply, map()}.
send(MsgId, CurrentUid, To, ToId, Data) when
    is_binary(MsgId),
    byte_size(MsgId) > 0,
    is_integer(CurrentUid),
    CurrentUid > 0,
    is_integer(ToId),
    ToId > 0,
    ToId =/= CurrentUid
->
    case selection(Data) of
        {ok, Conv} ->
            case admit(Conv, CurrentUid, ToId) of
                {ok, Org} ->
                    send_admitted(MsgId, CurrentUid, To, ToId, Conv, Org, Data);
                {error, boundary, Org} ->
                    _ = elib_async:async(fun() ->
                        _ = organization_direct_conversation_audit:record(
                            Org,
                            Conv,
                            <<"message.send">>,
                            CurrentUid,
                            ToId,
                            denied,
                            <<"organization_boundary_violation">>,
                            #{<<"msg_id">> => MsgId}
                        ),
                        ok
                    end),
                    boundary_denied_reply(MsgId, To);
                {error, unavailable} ->
                    unavailable(MsgId, To)
            end;
        {error, _} ->
            unavailable(MsgId, To)
    end;
send(MsgId, _CurrentUid, To, _ToId, _Data) ->
    unavailable(MsgId, To).

send_admitted(MsgId, Uid, To, ToId, Conv, Org, Data) ->
    case message_context(MsgId, Uid, ToId, Conv, Org, Data) of
        {ok, Context, Event} ->
            deliver_to_journal(MsgId, Uid, To, ToId, Conv, Org, Context, Event, Data);
        {error, encrypted_message_required} ->
            _ = elib_async:async(fun() ->
                _ = organization_direct_conversation_audit:record(
                    Org,
                    Conv,
                    <<"message.send">>,
                    Uid,
                    ToId,
                    denied,
                    <<"encrypted_message_required">>,
                    #{<<"msg_id">> => MsgId}
                ),
                ok
            end),
            policy_violation_reply(MsgId, <<"encrypted_message_required">>);
        {error, e2ee_disabled} ->
            policy_violation_reply(MsgId, <<"e2ee_disabled">>);
        {error, invalid_encrypted_message} ->
            _ = elib_async:async(fun() ->
                _ = organization_direct_conversation_audit:record(
                    Org,
                    Conv,
                    <<"message.send">>,
                    Uid,
                    ToId,
                    denied,
                    <<"invalid_e2ee_envelope">>,
                    #{<<"msg_id">> => MsgId}
                ),
                ok
            end),
            policy_violation_reply(MsgId, <<"invalid_e2ee_envelope">>);
        {error, _} ->
            unavailable(MsgId, To)
    end.

admit(Conv, Uid, Peer) ->
    Low = min(Uid, Peer),
    High = max(Uid, Peer),
    case organization_direct_conversation_access_ds:conversation_org(Conv, Low, High) of
        {ok, Org} ->
            case organization_direct_conversation_access_ds:admit(Org, Uid, Peer) of
                {ok, _} ->
                    {ok, Org};
                {error, revoked} ->
                    {error, boundary, Org};
                {error, organization_inactive} ->
                    {error, boundary, Org};
                %% `not_visible` is produced only by deliver/3 (visibility
                %% window), never by admit/3; no clause is needed here.
                {error, _} ->
                    {error, unavailable}
            end;
        not_found ->
            {error, boundary, undefined};
        {error, _} ->
            {error, unavailable}
    end.

message_context(MsgId, Uid, ToId, Conv, Org, Data) ->
    MsgType = maps:get(<<"msg_type">>, Data, <<>>),
    Action = maps:get(<<"action">>, Data, <<>>),
    E2EE = maps:get(<<"e2ee">>, Data, null),
    case imboy_policy:validate_e2ee_frame(MsgType, Action, E2EE) of
        {error, <<"e2ee_disabled">>} ->
            {error, e2ee_disabled};
        ok when E2EE =:= null ->
            %% The hard-off storage mode is not the inverse of a required
            %% encryption policy. Ordinary archived+disabled deployments
            %% can send plain content; an explicitly forced policy must not
            %% become plaintext just because the feature is unavailable.
            case imboy_policy:cached_configured_encryption_required() of
                {ok, true} -> {error, encrypted_message_required};
                {ok, false} -> plaintext_context(MsgId, Uid, ToId, Conv, Org, Data);
                {error, _} -> {error, policy_unavailable}
            end;
        ok when is_map(E2EE) ->
            encrypted_context(MsgId, Uid, ToId, Conv, Data, E2EE);
        _ ->
            {error, invalid_encrypted_message}
    end.

plaintext_context(MsgId, Uid, ToId, Conv, Org, Data) ->
    Data1 = Data#{<<"conversation_kind">> => ?KIND, <<"conversation_id">> => Conv},
    Result =
        case maps:get(<<"msg_type">>, Data1, <<>>) of
            Type when Type =:= <<"image">>; Type =:= <<"file">> ->
                case
                    organization_direct_conversation_attachment_logic:admit(
                        Org, Conv, Uid, ToId, Data1
                    )
                of
                    {ok, Guards} ->
                        case
                            msg_c2c_logic:journal_org_attachment_context(MsgId, Uid, ToId, Data1)
                        of
                            {ok, Context, Event} ->
                                {ok, Context#{organization_revision_preconditions => Guards},
                                    msg_journal_writer:guarded_delivery_event(Event, Guards)};
                            {error, _} = Error ->
                                Error
                        end;
                    false ->
                        {error, attachment_not_confirmed}
                end;
            _ ->
                msg_c2c_logic:journal_text_context(MsgId, Uid, ToId, Data1)
        end,
    case Result of
        {ok, _, _} = Ok -> Ok;
        {error, _} -> {error, invalid_plaintext_message}
    end.

encrypted_context(MsgId, Uid, ToId, Conv, Data, E2EE) ->
    MsgType = maps:get(<<"msg_type">>, Data, <<>>),
    Action = maps:get(<<"action">>, Data, <<>>),
    Payload = maps:get(<<"payload">>, Data, <<>>),
    PayloadBin = payload_binary(Payload),
    SenderDid = maps:get(<<"sender_did">>, Data, <<>>),
    ReplyTo = maps:get(<<"reply_to">>, Data, undefined),
    ExpireSecs = maps:get(<<"expire_secs">>, Data, undefined),
    ValidShape =
        valid_encrypted_message_type(MsgType, E2EE, PayloadBin) andalso
            Action =:= <<>> andalso
            is_binary(SenderDid) andalso byte_size(SenderDid) > 0 andalso
            (ReplyTo =:= undefined orelse ReplyTo =:= null) andalso
            (ExpireSecs =:= undefined orelse ExpireSecs =:= null) andalso
            imboy_policy:encrypted_message_body(MsgType, E2EE, PayloadBin),
    case ValidShape of
        true ->
            NowTs = elib_dt:now(),
            AcceptedAt = elib_dt:to_rfc3339(elib_dt:millisecond(), millisecond, "Z"),
            CreatedAtRaw = maps:get(<<"created_at">>, Data, elib_dt:now()),
            CreatedAt = elib_dt:to_rfc3339(CreatedAtRaw),
            Context = #{
                msg_id => MsgId,
                from_id => Uid,
                to_id => ToId,
                msg_type => MsgType,
                action => <<>>,
                e2ee => E2EE,
                payload_json => PayloadBin,
                sender_did => SenderDid,
                created_at => CreatedAt,
                server_ts => NowTs,
                accepted_at => AcceptedAt,
                expire_at => null,
                reply_to_msg_id => null,
                reply_to_from_id => null,
                reply_snippet => null,
                conversation_kind => ?KIND,
                conversation_id => Conv
            },
            case msg_journal_c2c_event:encode(Context) of
                {ok, Event} -> {ok, Context, Event};
                {error, _} -> {error, invalid_encrypted_message}
            end;
        false ->
            {error, invalid_encrypted_message}
    end.

valid_encrypted_message_type(<<"text">>, _E2EE, _Payload) ->
    true;
valid_encrypted_message_type(<<"quote">>, _E2EE, _Payload) ->
    true;
valid_encrypted_message_type(Type, #{<<"meta_version">> := 3}, <<>>) ->
    Type =:= <<"file">> orelse Type =:= <<"image">>;
valid_encrypted_message_type(_, _, _) ->
    false.

deliver_to_journal(MsgId, Uid, To, ToId, Conv, Org, Context, Event, Data) ->
    Auth = maps:get(journal_auth_context, Data, #{}),
    Timeout = journal_timeout(),
    case cutover_mapping(Uid, ToId, Data, Timeout) of
        {ok, Mapping} ->
            case organization_direct_conversation_lease_ds:get(Auth, Conv, ToId, Timeout) of
                {ok, _Lease, Proof} ->
                    append_journal(
                        MsgId, To, Auth, Conv, Org, ToId, Context, Event, Mapping, Proof, Timeout
                    );
                {error, Reason} ->
                    logger:warning("Organization direct lease unavailable: ~p", [Reason]),
                    unavailable(MsgId, To)
            end;
        {error, _} ->
            unavailable(MsgId, To)
    end.

cutover_mapping(Uid, ToId, Data, Timeout) ->
    case msg_c2c_logic:journal_cutover_route(Uid, ToId) of
        {journal, Mapping} ->
            {ok, Mapping};
        unowned ->
            case maps:get(journal_only, Data, false) of
                true ->
                    {error, unavailable};
                false ->
                    msg_journal_c2c_cutover:ensure(Uid, ToId, Timeout)
            end;
        unavailable ->
            {error, unavailable}
    end.

append_journal(MsgId, To, Auth, Conv, Org, Peer, Context, Event, Mapping, Proof, Timeout) ->
    Epoch = maps:get(cutover_epoch, Mapping),
    Result =
        case Context of
            #{
                msg_type := Type,
                e2ee := null,
                organization_revision_preconditions := [_ | _] = Guards
            } when
                Type =:= <<"file">>; Type =:= <<"image">>
            ->
                msg_journal_writer:append_context_with_lease_and_revisions(
                    Context, Epoch, Proof, Guards, Timeout
                );
            #{msg_type := Type, e2ee := null} when Type =:= <<"file">>; Type =:= <<"image">> ->
                {error, missing_organization_attachment_preconditions};
            _ ->
                msg_journal_writer:append_context_with_lease(Context, Epoch, Proof, Timeout)
        end,
    case Result of
        {ok, Kind, Partition, JournalSeq} when Kind =:= new; Kind =:= duplicate ->
            committed(Kind, MsgId, To, Partition, JournalSeq, Event, Mapping, Context, Org, Conv);
        {error, lease_fence_mismatch} = Mismatch ->
            organization_direct_conversation_lease_ds:clear(Auth, Conv, Peer),
            logger:warning("Organization direct append fence mismatch: ~p", [Mismatch]),
            unavailable(MsgId, To);
        {error, Reason} ->
            logger:warning("Organization direct append rejected: ~p", [Reason]),
            unavailable(MsgId, To)
    end.

committed(Kind, MsgId, To, Partition, JournalSeq, Event, Mapping, Context, Org, Conv) ->
    case
        msg_journal_c2c_sequence:map(
            JournalSeq,
            maps:get(journal_start_seq, Mapping),
            maps:get(conv_start_seq, Mapping)
        )
    of
        {ok, ConvSeq} ->
            self() !
                {journal_commit_ack, (message_policy:build_server_ack(
                    MsgId, elib_dt:millisecond()
                ))#{
                    <<"conv_seq">> => ConvSeq
                }},
            _ =
                case Kind of
                    new ->
                        _ = billing_meter:meter(<<"messages_sent">>, 1),
                        DeliveryMapping = #{
                            <<"partition_key">> => Partition,
                            <<"cutover_epoch">> => maps:get(cutover_epoch, Mapping),
                            <<"journal_start_seq">> => maps:get(journal_start_seq, Mapping),
                            <<"conv_start_seq">> => maps:get(conv_start_seq, Mapping)
                        },
                        _ = elib_async:async(fun() ->
                            _ = organization_direct_conversation_audit:record(
                                Org,
                                Conv,
                                <<"message.send">>,
                                maps:get(from_id, Context),
                                maps:get(to_id, Context),
                                accepted,
                                null,
                                #{<<"msg_id">> => MsgId}
                            ),
                            try
                                push_notification_logic:notify_organization_direct(
                                    maps:get(to_id, Context),
                                    Org,
                                    Conv,
                                    MsgId,
                                    maps:get(from_id, Context),
                                    calendar:rfc3339_to_system_time(
                                        binary_to_list(maps:get(accepted_at, Context)), [
                                            {unit, millisecond}
                                        ]
                                    )
                                )
                            catch
                                _:_ -> ok
                            end,
                            Result = msg_journal_c2c_delivery:after_append(
                                {ok, new, Partition, JournalSeq}, Event, DeliveryMapping
                            ),
                            log_delivery_result(Result)
                        end);
                    duplicate ->
                        _ = elib_async:async(fun() ->
                            _ = organization_direct_conversation_audit:record(
                                Org,
                                Conv,
                                <<"message.send">>,
                                maps:get(from_id, Context),
                                maps:get(to_id, Context),
                                duplicate,
                                null,
                                #{<<"msg_id">> => MsgId}
                            ),
                            ok
                        end)
                end,
            ok;
        {error, Reason} ->
            logger:error("Committed Journal organization direct sequence mapping failed: ~p", [
                Reason
            ]),
            unavailable(MsgId, To)
    end.

log_delivery_result({error, Reason}) ->
    logger:warning("Journal organization direct online delivery failed: ~p", [Reason]);
log_delivery_result(_) ->
    ok.

unavailable(MsgId, To) ->
    {reply, message_ds:assemble_s2c(MsgId, <<"service_unavailable">>, reply_target(To))}.

boundary_denied_reply(MsgId, To) ->
    {reply,
        message_ds:assemble_s2c(MsgId, <<"organization_boundary_violation">>, reply_target(To))}.

policy_violation_reply(MsgId, Reason) ->
    {reply, #{
        <<"id">> => MsgId,
        <<"type">> => <<"S2C">>,
        <<"action">> => <<"policy_violation">>,
        <<"payload">> => #{<<"reason">> => Reason},
        <<"server_ts">> => elib_dt:millisecond()
    }}.

reply_target(To) when is_binary(To); is_integer(To) -> To;
reply_target(_) -> <<>>.

payload_binary(P) when is_binary(P) -> P;
payload_binary(P) when is_map(P) -> jsone:encode(P, [native_utf8]);
payload_binary(_) -> <<>>.

positive_id(Id) when is_integer(Id), Id > 0, Id =< ?MAX_ID ->
    {ok, Id};
positive_id(Id) when is_binary(Id), byte_size(Id) > 0, byte_size(Id) =< 19 ->
    case re:run(Id, <<"^[0-9]{1,19}$">>, [{capture, none}]) of
        match ->
            case binary_to_integer(Id) of
                N when N > 0, N =< ?MAX_ID -> {ok, N};
                _ -> error
            end;
        nomatch ->
            error
    end;
positive_id(_) ->
    error.

journal_timeout() ->
    case application:get_env(imboy_journal, default_timeout, 5000) of
        N when is_integer(N), N > 0 -> N;
        _ -> 5000
    end.
