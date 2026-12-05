-module(msg_journal_writer).
-moduledoc """
Durable C2C acceptance adapter for IMBoy Journal.

This module deliberately does not perform authorization, payload normalization,
reply validation, expiry calculation, or delivery side effects. Callers must
complete those checks and construct the immutable event before calling append/1.
A successful result means the Ra quorum committed the event; it is the only
result that may be used as the durable SERVER_ACK boundary.
""".

-export([append/1, append_context/1, append_context/3, c2c_partition_key/2, c2c_idempotency_key/3]).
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
    case msg_journal_c2c_event:encode(Context) of
        {ok, Event} ->
            Timeout = case application:get_env(imboy_journal, default_timeout, 5000) of
                Millis when is_integer(Millis), Millis > 0 -> Millis;
                _ -> 5000
            end,
            Deadline = erlang:monotonic_time(millisecond) + Timeout,
            case append(Event, Timeout) of
                {error, idempotency_conflict} -> recover_retry(Event, Deadline);
                Result -> Result
            end;
        {error, _} = Error -> Error
    end.

%% Journal-owned C2C writes carry the signed authorization proof and owner
%% epoch into one Ra command. Do not split this into check_lease + append.
-spec append_context(map(), pos_integer(), map()) ->
    {ok, new | duplicate, binary(), pos_integer()} | {error, term()}.
append_context(Context, OwnerEpoch, Proof)
    when is_integer(OwnerEpoch), OwnerEpoch > 0, is_map(Proof) ->
    case msg_journal_c2c_event:encode(Context) of
        {ok, Encoded} ->
            Event = Encoded#{event_type => <<"message.c2c.accepted">>},
            Timeout = case application:get_env(imboy_journal, default_timeout, 5000) of
                Millis when is_integer(Millis), Millis > 0 -> Millis;
                _ -> 5000
            end,
            Deadline = erlang:monotonic_time(millisecond) + Timeout,
            case imboy_journal:append_if_owner_and_lease(Event, OwnerEpoch, Proof, Timeout) of
                {ok, {ok, committed, _EventId, Partition, Sequence}, _Leader}
                    when is_integer(Sequence), Sequence > 0 ->
                    {ok, new, Partition, Sequence};
                {ok, {ok, duplicate, _EventId, Partition, Sequence}, _Leader}
                    when is_integer(Sequence), Sequence > 0 ->
                    {ok, duplicate, Partition, Sequence};
                {ok, {error, idempotency_conflict}, _Leader} ->
                    recover_retry(Event, Deadline);
                {ok, {error, Reason}, _Leader} ->
                    {error, Reason};
                {timeout, _ServerId} ->
                    {error, outcome_unknown};
                {error, _} = Error ->
                    Error;
                Other ->
                    {error, {unexpected_journal_append_result, Other}}
            end;
        {error, _} = Error ->
            Error
    end;
append_context(_, _, _) ->
    {error, invalid_journal_c2c_authorization}.

%% The WAL deduplicates byte-identical commands. A retried WS frame is stamped
%% with a new server time. Consult the retained committed event only on conflict.
recover_retry(#{event_id := EventId} = Event, Deadline) ->
    %% get_event has two waits (Ra command and WAL reply), each with this timeout.
    Timeout = (Deadline - erlang:monotonic_time(millisecond)) div 2,
    case Timeout > 0 of
        false -> {error, outcome_unknown};
        true ->
            case imboy_journal:get_event(EventId, Timeout) of
                {ok, {ok, Stored}, _Leader} -> match_committed_retry(Event, Stored);
                _ -> {error, outcome_unknown}
            end
    end.

match_committed_retry(Event, #{partition_seq := Seq, payload := Payload} = Stored)
    when is_integer(Seq), Seq > 0 ->
    Header = (maps:remove(payload, Event))#{event_type => <<"message.c2c.accepted">>},
    case Header =:= maps:without([partition_seq, payload], Stored) andalso
         msg_journal_c2c_event:same_request(maps:get(payload, Event), Payload) of
        true -> {ok, duplicate, maps:get(partition_key, Event), Seq};
        false -> {error, idempotency_conflict}
    end;
match_committed_retry(_Event, _Stored) ->
    {error, outcome_unknown}.

-spec append(event()) ->
    {ok, new, binary(), pos_integer()} |
    {ok, duplicate, binary(), pos_integer()} |
    {error, term()}.
append(Event) ->
    append(Event, application:get_env(imboy_journal, default_timeout, 5000)).

append(#{event_id := EventId,
         idempotency_key := IdempotencyKey,
         partition_key := Partition,
         payload := Payload,
         producer_id := ProducerId,
         schema_version := SchemaVersion}, Timeout)
    when is_binary(EventId), byte_size(EventId) > 0,
         is_binary(IdempotencyKey), byte_size(IdempotencyKey) > 0,
         is_binary(Partition), byte_size(Partition) > 0,
         is_binary(Payload), is_binary(ProducerId),
         is_integer(SchemaVersion), SchemaVersion > 0 ->
    JournalEvent = #{
        event_id => EventId,
        idempotency_key => IdempotencyKey,
        partition_key => Partition,
        schema_version => SchemaVersion,
        event_type => <<"message.c2c.accepted">>,
        producer_id => ProducerId,
        payload => Payload
    },
    case imboy_journal:append(JournalEvent, Timeout) of
        {ok, {ok, committed, EventId, Partition, Sequence}, _Leader}
            when is_integer(Sequence), Sequence > 0 ->
            {ok, new, Partition, Sequence};
        {ok, {ok, duplicate, EventId, Partition, Sequence}, _Leader}
            when is_integer(Sequence), Sequence > 0 ->
            {ok, duplicate, Partition, Sequence};
        {ok, {error, Reason}, _Leader} ->
            {error, Reason};
        {timeout, _ServerId} ->
            {error, outcome_unknown};
        {error, _} = Error ->
            Error;
        Other ->
            {error, {unexpected_journal_append_result, Other}}
    end;
append(_Event, _Timeout) ->
    {error, invalid_c2c_journal_event}.

%% Canonical symmetric conversation partition. Reuse the same key function
%% used by historical message archive/history queries; never partition by sender.
-spec c2c_partition_key(integer(), integer()) -> binary().
c2c_partition_key(FromUid, ToUid)
    when is_integer(FromUid), FromUid > 0, is_integer(ToUid), ToUid > 0,
         FromUid =/= ToUid ->
    msg_archive_ds:conv_key_c2c(FromUid, ToUid).

%% Stable producer-scoped retry identity. Sender device is included so two
%% authenticated devices cannot accidentally share a client message namespace.
-spec c2c_idempotency_key(integer(), binary(), binary()) -> binary().
c2c_idempotency_key(FromUid, SenderDid, MsgId)
    when is_integer(FromUid), FromUid > 0, is_binary(SenderDid),
         is_binary(MsgId), byte_size(MsgId) > 0 ->
    iolist_to_binary([
        integer_to_binary(FromUid), <<":">>,
        integer_to_binary(byte_size(SenderDid)), <<":">>, SenderDid, <<":">>,
        integer_to_binary(byte_size(MsgId)), <<":">>, MsgId
    ]).

