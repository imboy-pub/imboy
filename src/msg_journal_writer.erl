-module(msg_journal_writer).
-moduledoc """
Durable C2C acceptance adapter for IMBoy Journal.

This module deliberately does not perform authorization, payload normalization,
reply validation, expiry calculation, or delivery side effects. Callers must
complete those checks and construct the immutable event before calling append/1.
A successful result means the Ra quorum committed the event; it is the only
result that may be used as the durable SERVER_ACK boundary.
""".

-export([append/1]).

-type event() :: #{
    event_id := binary(),
    idempotency_key := binary(),
    partition_key := binary(),
    payload := binary(),
    producer_id := binary(),
    schema_version := pos_integer()
}.

-spec append(event()) ->
    {ok, new, binary(), pos_integer()} |
    {ok, duplicate, binary(), pos_integer()} |
    {error, term()}.
append(#{event_id := EventId,
         idempotency_key := IdempotencyKey,
         partition_key := Partition,
         payload := Payload,
         producer_id := ProducerId,
         schema_version := SchemaVersion} = Event)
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
    case imboy_journal:append(JournalEvent) of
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
append(_Event) ->
    {error, invalid_c2c_journal_event}.
