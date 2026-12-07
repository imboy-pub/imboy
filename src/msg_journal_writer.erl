-module(msg_journal_writer).
-moduledoc """
Durable C2C acceptance adapter for IMBoy Journal.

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
    c2c_partition_key/2,
    c2c_idempotency_key/3,
    enabled/0
]).
-export_type([event/0]).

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
        imboy_journal:append_if_owner_and_lease(Event, Epoch, Proof, Timeout),
        EventId,
        Partition
    ).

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
            case imboy_journal:get_event(EventId, Timeout) of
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
    normalize_append_result(imboy_journal:append(JournalEvent, Timeout), EventId, Partition);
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

%% #145 全链唯一使能开关（与 imboy_app:journal_enabled/0 同源判定）：关闭时
%% cutover 路由直落 legacy，不得触碰 journal 任何入口——cluster gen_server
%% 未启动即 noproc。开启但集群未就绪仍走 fail-closed（unavailable）。
-spec enabled() -> boolean().
enabled() ->
    application:get_env(imboy_journal, enabled, false).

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
