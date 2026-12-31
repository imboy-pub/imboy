-module(msg_journal_c2c_action_projection).
-moduledoc """
C2C action (`act:` partition) projection callback (PG30-ACTIONS-24H freeze v1).

A legacy page commits one event and its contiguous position per transaction.
It checks that the partition is still unregistered while holding the same
checkpoint row as registration. A failure preserves the already committed
prefix; replay skips that prefix. Registered projections use apply_owned_tx/5
only after the caller admits the exact event on the same connection.

Read cursor, offline notice, per-device ACK and revoke/edit receipt writes
use the caller's connection. Malformed legacy payloads keep their established
WARN-and-skip policy. Owned events additionally require a matching envelope.
""".

-export([project_batch/3, apply_owned_tx/5]).

-spec project_batch(binary(), binary(), [map()]) -> ok | {error, term()}.
project_batch(Consumer, <<"act:", _/binary>> = Partition, Events) when
    is_binary(Consumer), byte_size(Consumer) > 0, is_list(Events), Events =/= []
->
    Deadline = erlang:monotonic_time(millisecond) + msg_journal_projector:timeout_ms(),
    fold(Consumer, Partition, Events, sets:new([{version, 2}]), Deadline, 0);
project_batch(_, _, []) ->
    ok;
project_batch(_, _, _) ->
    {error, invalid_projector_batch}.

fold(_, _, [], _, _, _) ->
    ok;
fold(Consumer, Partition, [Event | Rest], Seen, Deadline, Prefix) when is_map(Event) ->
    case event_position(Event, Partition) of
        {ok, Seq} when Seq =< Prefix ->
            %% This page already observed a committed prefix under the row lock.
            %% Never use that observation to authorize a new write.
            fold(
                Consumer, Partition, Rest, sets:add_element(event_id(Event), Seen), Deadline, Prefix
            );
        {ok, Seq} ->
            Id = event_id(Event),
            Duplicate = Id =/= <<>> andalso sets:is_element(Id, Seen),
            Result = elib_pg:with_tx(fun(Conn) ->
                Remaining = Deadline - erlang:monotonic_time(millisecond),
                msg_journal_c2c_projector_callback:set_batch_deadline(Conn, Remaining),
                ensure_checkpoint(Conn, Consumer, Partition),
                P = lock_checkpoint(Conn, Consumer, Partition),
                require_unregistered(Conn, Consumer, Partition),
                case Seq of
                    _ when Seq =< P -> {committed, P};
                    _ when Seq =:= P + 1 ->
                        apply_legacy_once(Duplicate, Conn, Consumer, Partition, Seq, Event),
                        ok = advance(Conn, Consumer, Partition, P, Seq),
                        {committed, Seq};
                    _ ->
                        elib_pg:abort({rollback, {pg_projector_sequence_gap, P, Seq}})
                end
            end),
            case Result of
                {committed, Position} ->
                    fold(Consumer, Partition, Rest, sets:add_element(Id, Seen), Deadline, Position);
                {rollback, {pg_projector_sequence_gap, _, _} = Gap} ->
                    {error, Gap};
                {rollback, Why} ->
                    {error, {act_projection_failed, Id, Why}};
                {error, _} = Error ->
                    Error;
                Other ->
                    {error, {unexpected_projector_transaction_result, Other}}
            end;
        Error ->
            Error
    end;
fold(_, _, _, _, _, _) ->
    {error, invalid_journal_event}.

require_unregistered(Conn, Consumer, Partition) ->
    Sql = <<"SELECT phase FROM public.fn_msg_journal_owner_status($1::text,$2::text)">>,
    case elib_pg:query(Conn, Sql, [Consumer, Partition]) of
        {ok, [#{<<"phase">> := <<"UNREGISTERED">>}]} -> ok;
        {error, Why} -> elib_pg:abort({rollback, Why});
        _ -> elib_pg:abort({rollback, projection_owner_required})
    end.

apply_legacy_once(true, _, _, _, _, _) ->
    ok;
apply_legacy_once(false, Conn, Consumer, Partition, Seq, Event) ->
    apply_event(Conn, Consumer, Partition, Seq, Event, legacy).

%% Shared position guard (same contract as the c2c/devack lanes): the event
%% must belong to the partition being projected and carry a positive integer
%% journal seq.
event_position(Event, Partition) ->
    EventPartition = maps:get(partition_key, Event, undefined),
    JournalSeq = maps:get(partition_seq, Event, undefined),
    case EventPartition =:= Partition andalso is_integer(JournalSeq) andalso JournalSeq > 0 of
        true -> {ok, JournalSeq};
        false -> {error, invalid_journal_event_position}
    end.

event_id(Event) ->
    case maps:get(event_id, Event, undefined) of
        Id when is_binary(Id) -> Id;
        _ -> <<>>
    end.

apply_owned_tx(
    Conn,
    Consumer,
    <<"act:", _/binary>> = Partition,
    Seq,
    #{
        partition_key := Partition,
        partition_seq := Seq,
        schema_version := 1,
        event_id := Id,
        idempotency_key := Id,
        event_type := <<"message.c2c.action.v1">>,
        producer_id := Producer
    } = Event
) when is_integer(Seq), Seq > 0, is_binary(Id), byte_size(Id) > 0 ->
    apply_event(Conn, Consumer, Partition, Seq, Event, {owned, Producer, Id});
apply_owned_tx(_, _, _, _, _) ->
    elib_pg:abort({rollback, invalid_owned_action}).

apply_event(Conn, Consumer, Partition, Seq, Event, Mode) ->
    Payload = maps:get(payload, Event, undefined),
    case msg_journal_c2c_action:decode_event(Payload) of
        {ok, #{<<"partition_key">> := Partition} = Action} ->
            check_identity(Mode, Action),
            apply_read_model_tx(Conn, Action);
        {ok, _} ->
            elib_pg:abort({rollback, action_partition_mismatch});
        {error, _} ->
            check_mutation(Mode, Partition, Payload),
            msg_journal_c2c_action_revoke_edit_projection:apply_event_tx(
                Consumer, Conn, Partition, Seq, Event
            )
    end.

check_identity(legacy, _) ->
    ok;
check_identity({owned, <<"c2c_action_service">>, Id}, #{
    <<"uid">> := Uid, <<"peer">> := Peer, <<"action">> := Kind, <<"msg_ids">> := Targets
}) ->
    require_identity(msg_journal_c2c_action:action_event_id(Uid, Peer, Kind, Targets) =:= Id);
check_identity(_, _) ->
    invalid_owned_action().

check_mutation(legacy, _, _) ->
    ok;
check_mutation({owned, <<"c2c_action_revoke_edit_service">>, Id}, Partition, Payload) ->
    case msg_journal_c2c_action_revoke_edit:decode_event(Payload) of
        {ok, #{
            <<"uid">> := Uid,
            <<"peer">> := Peer,
            <<"action">> := Kind,
            <<"target_msg_id">> := Target
        }} ->
            require_identity(
                msg_journal_c2c_action_revoke_edit:partition_key(Uid, Peer) =:= Partition andalso
                    msg_journal_c2c_action_revoke_edit:event_id(Uid, Peer, Kind, Target) =:= Id
            );
        _ ->
            invalid_owned_action()
    end;
check_mutation(_, _, _) ->
    invalid_owned_action().

require_identity(true) -> ok;
require_identity(false) -> invalid_owned_action().

-spec invalid_owned_action() -> no_return().
invalid_owned_action() -> elib_pg:abort({rollback, invalid_owned_action}).

apply_read_model_tx(Conn, #{
    <<"action">> := <<"read">>,
    <<"uid">> := Uid,
    <<"peer">> := Peer,
    <<"did">> := Did,
    <<"msg_ids">> := Targets,
    <<"read_at">> := At
}) ->
    ReadAt = elib_dt:to_rfc3339(At),
    case msg_read_repo:save_read_batch_tx(Conn, Targets, Peer, Uid, Did, ReadAt) of
        ok ->
            lists:foreach(
                fun(Target) ->
                    ok = msg_c2c_repo:project_read_notice_tx(Conn, Target, Peer, Uid, ReadAt)
                end,
                Targets
            );
        {error, Why} ->
            elib_pg:abort({rollback, Why})
    end;
apply_read_model_tx(Conn, #{
    <<"action">> := <<"ack">>,
    <<"uid">> := Uid,
    <<"did">> := Did,
    <<"msg_ids">> := Targets
}) ->
    Days = application:get_env(imboy, msg_delivery_active_days, 30),
    %% mark_acked_batch_tx 失败时直接中止事务，不再清理投递记录。
    {ok, _} = msg_delivery_repo:mark_acked_batch_tx(Conn, <<"c2c">>, Targets, Uid, Did),
    ok = msg_delivery_repo:delete_delivered_batch(Conn, <<"c2c">>, Targets, Uid, Days).

ensure_checkpoint(Conn, Consumer, Partition) ->
    Sql =
        <<"INSERT INTO public.msg_journal_projector_checkpoint ",
            "(consumer_id,partition_key,last_partition_seq) VALUES ($1,$2,0) ",
            "ON CONFLICT (consumer_id,partition_key) DO NOTHING">>,
    case elib_pg:execute(Conn, Sql, [Consumer, Partition]) of
        {ok, _} -> ok;
        {error, Reason} -> elib_pg:abort({rollback, Reason})
    end.

lock_checkpoint(Conn, Consumer, Partition) ->
    Sql =
        <<"SELECT last_partition_seq FROM public.msg_journal_projector_checkpoint ",
            "WHERE consumer_id=$1 AND partition_key=$2 FOR UPDATE">>,
    case elib_pg:query(Conn, Sql, [Consumer, Partition]) of
        {ok, [#{<<"last_partition_seq">> := Seq}]} when is_integer(Seq), Seq >= 0 -> Seq;
        {ok, Other} -> elib_pg:abort({rollback, {invalid_projector_checkpoint, Other}});
        {error, Reason} -> elib_pg:abort({rollback, Reason})
    end.

advance(Conn, Consumer, Partition, P, Seq) ->
    Sql =
        <<"UPDATE public.msg_journal_projector_checkpoint ",
            "SET last_partition_seq=$4,updated_at=clock_timestamp() ",
            "WHERE consumer_id=$1 AND partition_key=$2 AND last_partition_seq=$3">>,
    case elib_pg:execute(Conn, Sql, [Consumer, Partition, P, Seq]) of
        {ok, 1} -> ok;
        {error, Why} -> elib_pg:abort({rollback, Why});
        _ -> elib_pg:abort({rollback, projector_checkpoint_not_advanced})
    end.
