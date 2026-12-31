-module(msg_journal_writer).
-moduledoc """
Durable C2C and C2G acceptance adapter for IMBoy Journal.

This module deliberately does not perform authorization, payload normalization,
reply validation, expiry calculation, or delivery side effects. Callers must
complete those checks and construct the immutable event before calling append/1.
A successful result means the Ra quorum committed the event; it is the only
result that may be used as the durable SERVER_ACK boundary.
""".

-export([
    append/1,
    append_context/1,
    append_context_with_lease/4,
    append_context_with_lease_and_revisions/5,
    guarded_delivery_event/2,
    append_enterprise_c2c/5,
    encode_enterprise_c2c/1,
    append_group_text/4,
    append_group_attachment/4,
    c2c_partition_key/2,
    c2c_idempotency_key/3
]).
-export_type([event/0]).
%% 窄传输客户端的线还原结果须经同一归一入口（含 {timeout,_} → outcome_unknown），
%% 契约测试据此锁定 remote 与 embedded 模式的 SERVER_ACK 边界逐字一致。
-ifdef(TEST).
-export([normalize_append_result/3]).
-endif.

-type event() :: #{
    event_id := binary(),
    idempotency_key := binary(),
    partition_key := binary(),
    payload := binary(),
    producer_id := binary(),
    schema_version := pos_integer()
}.

%% Build the versioned canonical envelope from server-validated context.
-spec append_context(map()) -> {ok, new | duplicate, binary(), pos_integer()} | {error, term()}.
append_context(Context) ->
    Timeout = default_timeout(),
    append_encoded_context(Context, Timeout, fun append/2).

%% Journal-owned C2C uses one Ra command for owner epoch + lease fence + append.
-spec append_context_with_lease(map(), pos_integer(), map(), pos_integer()) ->
    {ok, new | duplicate, binary(), pos_integer()} | {error, term()}.
append_context_with_lease(Context, Epoch, Proof, Timeout) when
    is_integer(Epoch), Epoch > 0, is_map(Proof), is_integer(Timeout), Timeout > 0
->
    append_encoded_context(
        Context,
        Timeout,
        fun(Event, T) -> append_owned(Event, Epoch, Proof, T) end
    );
append_context_with_lease(_, _, _, _) ->
    {error, invalid_owner_lease_append}.

%% Existing attachment admission requires exact current revision facts. The
%% Journal applies these guards in its single ordered owner+lease append.
%% No old-server fallback is permitted; ordinary text retains its old path.
-spec append_context_with_lease_and_revisions(map(), pos_integer(), map(), list(), pos_integer()) ->
    {ok, new | duplicate, binary(), pos_integer()} | {error, term()}.
append_context_with_lease_and_revisions(
    #{enterprise_attribution := _}, _, _, _, _
) ->
    {error, enterprise_append_required};
append_context_with_lease_and_revisions(Context, Epoch, Proof, [_ | _] = Expected, Timeout) when
    is_integer(Epoch), Epoch > 0, is_map(Proof), is_integer(Timeout), Timeout > 0
->
    case msg_journal_c2c_event:encode(Context) of
        {ok, Encoded} ->
            Event = Encoded#{
                event_type => <<"message.c2c.accepted">>,
                revision_preconditions_required => true
            },
            Deadline = erlang:monotonic_time(millisecond) + Timeout,
            Append = fun(E, T) -> append_guarded(E, Epoch, Proof, Expected, T) end,
            case Append(Event, Timeout) of
                {error, idempotency_conflict} ->
                    guarded_retry(Event, Append, Expected, Deadline);
                Result ->
                    Result
            end;
        {error, _} = Error ->
            Error
    end;
append_context_with_lease_and_revisions(_, _, _, _, _) ->
    {error, invalid_owner_lease_append}.

append_guarded(
    #{event_id := EventId, partition_key := Partition} = Event, Epoch, Proof, Expected, Timeout
) ->
    normalize_append_result(
        msg_journal_route_lease:append_if_owner_and_revisions(
            Event, Epoch, Proof, Expected, Timeout
        ),
        EventId,
        Partition
    ).

%% A client retry receives a fresh server timestamp, so recover the old bytes
%% only for the same immutable request. The guarded command must re-evaluate
%% identical Expected/digest itself: a read receipt alone cannot authorize a
%% duplicate across a changed organization tenure.
guarded_retry(#{event_id := EventId, payload := NewPayload} = Event, Append, Expected, Deadline) ->
    Timeout = (Deadline - erlang:monotonic_time(millisecond)) div 2,
    case Timeout > 0 of
        false ->
            {error, outcome_unknown};
        true ->
            case msg_journal_route_ops:get_event(EventId, Timeout) of
                {ok,
                    {ok,
                        #{
                            payload := StoredPayload,
                            partition_seq := Seq,
                            revision_precondition_digest := Digest
                        } = Stored},
                    _} when
                    is_integer(Seq), Seq > 0, is_binary(Digest)
                ->
                    Original = maps:without([partition_seq, revision_precondition_digest], Stored),
                    ExpectedDigest = revision_precondition_digest(Expected),
                    case
                        Digest =:= ExpectedDigest andalso
                            maps:remove(payload, Original) =:= maps:remove(payload, Event) andalso
                            msg_journal_c2c_event:same_request(NewPayload, StoredPayload)
                    of
                        true ->
                            case Deadline - erlang:monotonic_time(millisecond) of
                                Left when Left > 0 ->
                                    case Append(Original, Left) of
                                        {ok, duplicate, _, Seq} = Duplicate -> Duplicate;
                                        {ok, _, _, _} -> {error, unexpected_guarded_retry_commit};
                                        Other -> Other
                                    end;
                                _ ->
                                    {error, outcome_unknown}
                            end;
                        false ->
                            {error, idempotency_conflict}
                    end;
                _ ->
                    {error, outcome_unknown}
            end
    end.

%% Local expected readback only. The wire command never accepts a caller's
%% digest: Journal derives the same digest itself from the ordered guards.
-spec guarded_delivery_event(map(), list()) -> map().
guarded_delivery_event(Event, [_ | _] = Expected) ->
    Event#{
        revision_preconditions_required => true,
        revision_precondition_digest => revision_precondition_digest(Expected)
    }.

revision_precondition_digest(Expected) ->
    crypto:hash(
        sha256,
        term_to_binary(lists:sort(Expected), [deterministic, {minor_version, 2}])
    ).

%% The enterprise request must bring its own current resource proof and
%% stable HTTP identity. A conflict never falls through to another writer.
-spec append_enterprise_c2c(map(), pos_integer(), map(), map(), pos_integer()) ->
    {ok, new, map(), {binary(), binary(), pos_integer()}}
    | {ok, duplicate, map()}
    | {error, term()}.
append_enterprise_c2c(Context, Epoch, Lease, Authority, Timeout) when
    is_integer(Epoch), Epoch > 0, is_map(Lease), is_map(Authority), is_integer(Timeout), Timeout > 0
->
    case encode_enterprise_c2c(Context) of
        {ok, Event} ->
            Result = msg_journal_route_enterprise:append_enterprise_c2c(
                Event, Epoch, Lease, Authority, Timeout
            ),
            normalize_enterprise_append_result(Result);
        {error, _} = Error ->
            Error
    end;
append_enterprise_c2c(_, _, _, _, _) ->
    {error, invalid_owner_lease_append}.

%% Use the same canonical event bytes when binding a grant and when appending.
-spec encode_enterprise_c2c(map()) -> {ok, map()} | {error, term()}.
encode_enterprise_c2c(Context) ->
    case msg_journal_c2c_event:encode(Context) of
        {ok, Event} -> {ok, Event#{event_type => <<"message.c2c.accepted">>}};
        Error -> Error
    end.

normalize_enterprise_append_result({ok, {ok, committed, Response, Position}, _}) ->
    {ok, new, Response, Position};
normalize_enterprise_append_result({ok, {ok, duplicate, Response}, _}) ->
    {ok, duplicate, Response};
normalize_enterprise_append_result({ok, {error, Reason}, _}) ->
    {error, Reason};
normalize_enterprise_append_result({error, _} = Error) ->
    Error;
normalize_enterprise_append_result({timeout, _}) ->
    {error, outcome_unknown};
normalize_enterprise_append_result(Other) ->
    {error, {unexpected_journal_append_result, Other}}.

append_encoded_context(#{enterprise_attribution := _}, _, _) ->
    {error, enterprise_append_required};
append_encoded_context(Context, Timeout, AppendFun) ->
    case msg_journal_c2c_event:encode(Context) of
        {ok, Event} ->
            Deadline = erlang:monotonic_time(millisecond) + Timeout,
            case AppendFun(Event, Timeout) of
                {error, idempotency_conflict} -> recover_retry(Event, Deadline);
                Result -> Result
            end;
        {error, _} = Error ->
            Error
    end.

append_owned(#{event_id := EventId, partition_key := Partition} = Encoded, Epoch, Proof, Timeout) ->
    %% The canonical encoder leaves event_type out (delivery/投影侧各自补形),
    %% but the Journal machine requires it for acceptance AND derives the C2C
    %% partition identity binding from "message.c2c.accepted" (machine:158,722).
    %% Mirror append/2's JournalEvent here so the single-command lease append
    %% passes the same validation.
    Event = Encoded#{event_type => <<"message.c2c.accepted">>},
    normalize_append_result(
        msg_journal_route_lease:append_if_owner_and_lease(Event, Epoch, Proof, Timeout),
        EventId,
        Partition
    ).

%% The body contains immutable client input. The server acceptance timestamp
%% lives in the envelope, and a retry recovers the original envelope.
%% Replays re-use the original recipient snapshot if membership has changed.
%% PG30 quote/burn 白名单扩展：body 可选携带受理侧已校验的 expire_secs
%% （自毁时长秒数）与 reply_to（引用元数据 msg_id/from_id）；业务校验按本
%% 模块契约由调用方（msg_journal_c2g_send）完成，这里只做编码形态守卫并
%% 原样入 WAL body。无该键时 body 与既有形态逐位一致（additive optional
%% keys，旧 decoder 天然兼容）。
-spec append_group_text(map(), map(), map(), pos_integer()) ->
    {ok, new | duplicate, pos_integer(), map()} | {error, term()}.
append_group_text(
    #{
        group_id := Group,
        from_id := Actor,
        sender_did := Device,
        msg_id := Id,
        text := Text,
        created_at := Created
    } = Request,
    #{cutover_epoch := _, journal_start_seq := _, conv_start_seq := _} = Mapping,
    #{actor := Actor, device := Device} = Proof,
    Timeout
) when
    is_integer(Group),
    Group > 0,
    is_integer(Actor),
    Actor > 0,
    is_binary(Device),
    byte_size(Device) > 0,
    byte_size(Device) =< 256,
    is_binary(Id),
    byte_size(Id) > 0,
    byte_size(Id) =< 40,
    is_binary(Text),
    byte_size(Text) > 0,
    is_integer(Created),
    Created > 0,
    is_integer(Timeout),
    Timeout > 0
->
    ExpireSecs = maps:get(expire_secs, Request, undefined),
    ReplyTo = maps:get(reply_to, Request, undefined),
    Envelope = maps:get(encrypted_meta, Request, undefined),
    ValidMeta =
        (Envelope =:= undefined orelse
            (is_binary(Envelope) andalso byte_size(Envelope) > 0 andalso byte_size(Envelope) =< 256 andalso
                Created < 1 bsl 63 andalso ExpireSecs =:= undefined andalso
                ReplyTo =:= undefined andalso not is_map_key(agent_task_card, Request))) andalso
            (ExpireSecs =:= undefined orelse is_integer(ExpireSecs)) andalso
            (ReplyTo =:= undefined orelse is_map(ReplyTo)),
    case ValidMeta of
        true ->
            Base = group_text_body(Group, Actor, Device, Id, Text, Created, ExpireSecs, ReplyTo),
            Body =
                case Request of
                    #{encrypted_meta := Meta} when is_binary(Meta), byte_size(Meta) =< 256 ->
                        <<"C2GE", Group:64, Actor:64, (byte_size(Meta)):16, Meta/binary,
                            (byte_size(Device)):16, Device/binary, (byte_size(Id)):8, Id/binary,
                            Created:64, 1:8, Text/binary>>;
                    #{agent_task_card := Card} when is_map(Card) -> Base#{<<"agent_task">> => Card};
                    _ ->
                        Base
                end,
            append_group_text_with_meta(Group, Actor, Id, Body, Mapping, Proof, Timeout);
        false ->
            {error, invalid_group_text}
    end;
append_group_text(_, _, _, _) ->
    {error, invalid_group_text}.

%% Typed ordinary attachment reference: a new reader contract, never text masquerading.
-spec append_group_attachment(map(), map(), map(), pos_integer()) ->
    {ok, new | duplicate, pos_integer(), map()} | {error, term()}.
append_group_attachment(
    #{
        group_id := Group,
        from_id := Actor,
        sender_did := Device,
        msg_id := Id,
        created_at := Created,
        msg_type := Type,
        payload := Payload
    } = Body,
    #{cutover_epoch := _, journal_start_seq := _, conv_start_seq := _} = Mapping,
    #{actor := Actor, device := Device} = Proof,
    Timeout
) when
    map_size(Body) =:= 7,
    is_integer(Group),
    Group > 0,
    is_integer(Actor),
    Actor > 0,
    is_binary(Device),
    byte_size(Device) > 0,
    byte_size(Device) =< 256,
    is_binary(Id),
    byte_size(Id) > 0,
    byte_size(Id) =< 40,
    is_integer(Created),
    Created > 0,
    is_integer(Timeout),
    Timeout > 0,
    is_map(Payload)
->
    case
        msg_c2g_attachment_logic:valid_body(Type, Payload, Actor, Group, Device) andalso
            msg_journal_c2g_schema_gate:attachments_enabled()
    of
        true ->
            Encoded = #{
                <<"group_id">> => Group,
                <<"from_id">> => Actor,
                <<"sender_did">> => Device,
                <<"msg_id">> => Id,
                <<"created_at">> => Created,
                <<"msg_type">> => Type,
                <<"payload">> => Payload
            },
            append_group_event(Group, Actor, Id, 4, jsone:encode(Encoded), Mapping, Proof, Timeout);
        false ->
            {error, {not_appended, invalid_group_attachment}}
    end;
append_group_attachment(_, _, _, _) ->
    {error, {not_appended, invalid_group_attachment}}.

append_group_text_with_meta(
    Group,
    Actor,
    Id,
    Body,
    #{cutover_epoch := Epoch},
    Proof,
    Timeout
) ->
    {Schema, Payload} =
        case is_binary(Body) of
            true -> {3, Body};
            false -> {1, jsone:encode(Body)}
        end,
    append_group_event(
        Group, Actor, Id, Schema, Payload, #{cutover_epoch => Epoch}, Proof, Timeout
    ).

append_group_event(Group, Actor, Id, Schema, Payload, #{cutover_epoch := Epoch}, Proof, Timeout) ->
    Partition = msg_archive_repo:conv_key(<<"c2g">>, Actor, Group),
    %% One global C2G message-ID namespace; retries bind the full event body.
    EventId = msg_journal_c2g_device_ack:message_event_id(Id),
    Event = #{
        event_id => EventId,
        idempotency_key => EventId,
        partition_key => Partition,
        event_type => <<"message.c2g.accepted">>,
        producer_id => integer_to_binary(Actor),
        schema_version => Schema,
        accepted_at_ms => erlang:system_time(millisecond),
        payload => Payload
    },
    Deadline = erlang:monotonic_time(millisecond) + Timeout,
    case msg_journal_route_group_read:group_send_context(Group, Epoch, Proof, Timeout) of
        {ok, {ok, #{member_version := Version, recipient_uids := Uids}}, _} ->
            Append = fun(Request, Budget) ->
                Result = msg_journal_route_group_write:append_group_with_sequence(
                    Request, Group, Epoch, Version, Proof, Budget
                ),
                normalize_group_append_schema(Schema, Result, EventId, Partition)
            end,
            case group_append(Event#{recipient_uids => Uids}, Append, Deadline) of
                {ok, Kind, Partition, ConvSeq, Committed} -> {ok, Kind, ConvSeq, Committed};
                Error -> Error
            end;
        _Other when Schema =:= 4 ->
            %% This attempt has not reached an append command; earlier uncertain
            %% attempts are protected independently by reservation state.
            {error, {not_appended, group_send_context_unavailable}};
        Other ->
            normalize_append_result(Other, EventId, Partition)
    end.

normalize_group_append_schema(4, {ok, {error, Reason}, _}, _, _) when
    Reason =:= encrypted_message_required;
    Reason =:= group_event_identity_mismatch;
    Reason =:= invalid_group_append
->
    %% These exact ordered Ra rejection branches cannot append an event.
    {error, {not_appended, Reason}};
normalize_group_append_schema(_, Result, EventId, Partition) ->
    normalize_group_append_result(Result, EventId, Partition).

normalize_group_append_result({ok, {ok, committed, Id, Partition, _, Seq}, _}, Id, Partition) when
    is_integer(Seq), Seq > 0
->
    {ok, new, Partition, Seq};
normalize_group_append_result({ok, {ok, duplicate, Id, Partition, _, Seq}, _}, Id, Partition) when
    is_integer(Seq), Seq > 0
->
    {ok, duplicate, Partition, Seq};
normalize_group_append_result({ok, {ok, _, _, _, _}, _}, _, _) ->
    {error, group_conversation_sequence_unavailable};
normalize_group_append_result(Result, Id, Partition) ->
    normalize_append_result(Result, Id, Partition).

group_text_body(Group, Actor, Device, Id, Text, Created, ExpireSecs, ReplyTo) ->
    Base = #{
        <<"group_id">> => Group,
        <<"from_id">> => Actor,
        <<"sender_did">> => Device,
        <<"msg_id">> => Id,
        <<"text">> => Text,
        <<"created_at">> => Created
    },
    WithSecs =
        case ExpireSecs of
            undefined -> Base;
            Secs -> Base#{<<"expire_secs">> => Secs}
        end,
    case ReplyTo of
        undefined -> WithSecs;
        _ -> WithSecs#{<<"reply_to">> => ReplyTo}
    end.

group_append(Event, Append, Deadline) ->
    case Deadline - erlang:monotonic_time(millisecond) of
        Remaining when Remaining > 0 ->
            case Append(Event, Remaining) of
                {ok, Kind, Partition, Seq} -> {ok, Kind, Partition, Seq, Event};
                {error, idempotency_conflict} -> group_retry(Event, Append, Deadline);
                Error -> Error
            end;
        _ ->
            {error, outcome_unknown}
    end.

group_retry(#{event_id := EventId} = Event, Append, Deadline) ->
    ReadBudget = (Deadline - erlang:monotonic_time(millisecond)) div 3,
    case ReadBudget > 0 of
        true ->
            case msg_journal_route_ops:get_event(EventId, ReadBudget) of
                {ok,
                    {ok,
                        #{recipient_uids := OriginalUids, accepted_at_ms := OriginalTime} = Stored},
                    _} ->
                    Original = maps:remove(partition_seq, Stored),
                    case
                        Original =:=
                            Event#{recipient_uids => OriginalUids, accepted_at_ms => OriginalTime}
                    of
                        true -> retry_group_append(Original, Append, Deadline);
                        false -> {error, idempotency_conflict}
                    end;
                _ ->
                    {error, outcome_unknown}
            end;
        false ->
            {error, outcome_unknown}
    end.

retry_group_append(Original, Append, Deadline) ->
    case Deadline - erlang:monotonic_time(millisecond) of
        Remaining when Remaining > 0 ->
            case Append(Original, Remaining) of
                {ok, duplicate, Partition, Seq} -> {ok, duplicate, Partition, Seq, Original};
                {error, _} = Error -> Error;
                {ok, new, _, _} -> {error, unexpected_group_retry_commit}
            end;
        _ ->
            {error, outcome_unknown}
    end.

default_timeout() ->
    case application:get_env(imboy_journal, default_timeout, 5000) of
        Millis when is_integer(Millis), Millis > 0 -> Millis;
        _ -> 5000
    end.

%% The WAL deduplicates byte-identical commands. A retried WS frame is stamped
%% with a new server time. Consult the retained committed event only on conflict.
recover_retry(#{event_id := EventId} = Event, Deadline) ->
    %% get_event has two waits (Ra command and WAL reply), each with this timeout.
    Timeout = (Deadline - erlang:monotonic_time(millisecond)) div 2,
    case Timeout > 0 of
        false ->
            {error, outcome_unknown};
        true ->
            case msg_journal_route_ops:get_event(EventId, Timeout) of
                {ok, {ok, Stored}, _Leader} -> match_committed_retry(Event, Stored);
                _ -> {error, outcome_unknown}
            end
    end.

match_committed_retry(Event, #{partition_seq := Seq, payload := Payload} = Stored) when
    is_integer(Seq), Seq > 0
->
    Header = (maps:remove(payload, Event))#{event_type => <<"message.c2c.accepted">>},
    case
        Header =:= maps:without([partition_seq, payload], Stored) andalso
            msg_journal_c2c_event:same_request(maps:get(payload, Event), Payload)
    of
        true -> {ok, duplicate, maps:get(partition_key, Event), Seq};
        false -> {error, idempotency_conflict}
    end;
match_committed_retry(_Event, _Stored) ->
    {error, outcome_unknown}.

-spec append(event()) ->
    {ok, new, binary(), pos_integer()}
    | {ok, duplicate, binary(), pos_integer()}
    | {error, term()}.
append(Event) ->
    append(Event, application:get_env(imboy_journal, default_timeout, 5000)).

append(
    #{
        event_id := EventId,
        idempotency_key := IdempotencyKey,
        partition_key := Partition,
        payload := Payload,
        producer_id := ProducerId,
        schema_version := SchemaVersion
    },
    Timeout
) when
    is_binary(EventId),
    byte_size(EventId) > 0,
    is_binary(IdempotencyKey),
    byte_size(IdempotencyKey) > 0,
    is_binary(Partition),
    byte_size(Partition) > 0,
    is_binary(Payload),
    is_binary(ProducerId),
    is_integer(SchemaVersion),
    SchemaVersion > 0
->
    JournalEvent = #{
        event_id => EventId,
        idempotency_key => IdempotencyKey,
        partition_key => Partition,
        schema_version => SchemaVersion,
        event_type => <<"message.c2c.accepted">>,
        producer_id => ProducerId,
        payload => Payload
    },
    normalize_append_result(
        msg_journal_route_ops:append(JournalEvent, Timeout), EventId, Partition
    );
append(_Event, _Timeout) ->
    {error, invalid_c2c_journal_event}.

normalize_append_result(
    {ok, {ok, committed, EventId, Partition, Seq}, _Leader}, EventId, Partition
) when is_integer(Seq), Seq > 0 ->
    {ok, new, Partition, Seq};
normalize_append_result(
    {ok, {ok, duplicate, EventId, Partition, Seq}, _Leader}, EventId, Partition
) when is_integer(Seq), Seq > 0 ->
    {ok, duplicate, Partition, Seq};
normalize_append_result({ok, {error, Reason}, _Leader}, _EventId, _Partition) ->
    {error, Reason};
normalize_append_result({timeout, _ServerId}, _EventId, _Partition) ->
    {error, outcome_unknown};
normalize_append_result({error, _} = Error, _EventId, _Partition) ->
    Error;
normalize_append_result(Other, _EventId, _Partition) ->
    {error, {unexpected_journal_append_result, Other}}.

%% Canonical symmetric conversation partition. Reuse the same key function
%% used by historical message archive/history queries; never partition by sender.
-spec c2c_partition_key(integer(), integer()) -> binary().
c2c_partition_key(FromUid, ToUid) when
    is_integer(FromUid),
    FromUid > 0,
    is_integer(ToUid),
    ToUid > 0,
    FromUid =/= ToUid
->
    msg_archive_ds:conv_key_c2c(FromUid, ToUid).

%% Stable producer-scoped retry identity. Sender device is included so two
%% authenticated devices cannot accidentally share a client message namespace.
-spec c2c_idempotency_key(integer(), binary(), binary()) -> binary().
c2c_idempotency_key(FromUid, SenderDid, MsgId) when
    is_integer(FromUid),
    FromUid > 0,
    is_binary(SenderDid),
    is_binary(MsgId),
    byte_size(MsgId) > 0
->
    iolist_to_binary([
        integer_to_binary(FromUid),
        <<":">>,
        integer_to_binary(byte_size(SenderDid)),
        <<":">>,
        SenderDid,
        <<":">>,
        integer_to_binary(byte_size(MsgId)),
        <<":">>,
        MsgId
    ]).
