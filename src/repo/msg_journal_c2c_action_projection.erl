-module(msg_journal_c2c_action_projection).
-moduledoc """
C2C action (`act:` partition) projection callback (PG30-ACTIONS-24H freeze v1).

Folds `message.c2c.action.v1` events into the existing PG read models by
replaying the live-path DS functions (contract item 3/7: reuse, no new wire or
storage contract):

  - `<<"read">>`  → `msg_read_ds:save_read/5` (read cursor / unread driver) and
    `msg_c2c_ds:read_offline_msg/5` (multi-device read-sync notice row) —
    exactly the offline branch of `msg_c2c_logic:c2c_read/3`;
  - `<<"ack">>`   → `msg_operation_ds:ack_c2c_msg/3` (per-device delivery mark,
    `msg_ack_logic:client_ack` c2c path).

Monotonic idempotency: every read-model write above is deduplicating by its
own key (WHERE NOT EXISTS / write_msg_if_absent / per-device mark), so a
replayed batch (crash between DS apply and checkpoint commit, or a zeroed
checkpoint rebuild) is a no-op. A duplicate deterministic event id inside one
fold is applied once and skipped afterwards (logged).

Isolation: an undecodable action event is poison for this lane only — WARN +
skip + checkpoint advance (devack-lane precedent), never a halt of the shared
consumer. A DS-level storage failure fails the whole batch ({error, ...}) so
msg_journal_projector retries the partition: at-least-once is preserved and
the idempotent replay makes it safe.

Transaction shape: DS writes run first on their own pool connections (the DS
functions own their connection lifecycle and must be reused unchanged), then
the PG checkpoint row is advanced in one short transaction with a monotonic
guard. This differs from the c2c/devack lanes (fold inside the locked
checkpoint transaction) by design — the read-model logic is reused as-is, so
the fold cannot hold the checkpoint lock; concurrent projectors converge
because the checkpoint update only ever moves forward.
""".

-export([project_batch/3]).

-spec project_batch(binary(), binary(), [map()]) -> ok | {error, term()}.
project_batch(ConsumerId, <<"act:", _/binary>> = Partition, Events) when
    is_binary(ConsumerId), byte_size(ConsumerId) > 0, is_list(Events), Events =/= []
->
    %% The projector feeds pages from journal_checkpoint+1; the fold baseline
    %% is the durable PG checkpoint so contiguous-seq enforcement spans batches
    %% (same contract as the c2c/devack folds that start from lock_checkpoint).
    %% Read without FOR UPDATE — the final checkpoint tx re-locks and only
    %% moves forward, so a concurrently advanced checkpoint converges.
    case read_checkpoint(ConsumerId, Partition) of
        {ok, Baseline} ->
            case apply_events(ConsumerId, Partition, Events, Baseline) of
                {ok, LastProjected} ->
                    advance_checkpoint(ConsumerId, Partition, LastProjected);
                {error, _} = Error ->
                    Error
            end;
        {error, _} = Error ->
            Error
    end;
project_batch(_ConsumerId, _Partition, []) ->
    ok;
project_batch(_, _, _) ->
    {error, invalid_projector_batch}.

%% ===================================================================
%% Event fold (no outer tx: DS functions own their connections)
%% ===================================================================

apply_events(ConsumerId, Partition, Events, Baseline) ->
    fold(ConsumerId, Partition, Events, Baseline, sets:new([{version, 2}])).

fold(_ConsumerId, _Partition, [], LastSeq, _SeenIds) ->
    {ok, LastSeq};
fold(ConsumerId, Partition, [Event | Rest], LastSeq, SeenIds) when is_map(Event) ->
    case event_position(Event, Partition) of
        {ok, JournalSeq} when JournalSeq > LastSeq + 1 ->
            {error, {pg_projector_sequence_gap, LastSeq, JournalSeq}};
        {ok, JournalSeq} ->
            EventId = event_id(Event),
            case sets:is_element(EventId, SeenIds) of
                true ->
                    %% Deterministic id already applied in this fold — skip
                    %% (monotonic idempotency, freeze v1 item 6).
                    ok = logger:info(
                        "[msg_journal_c2c_action_projection] skip duplicate action event "
                        "partition=~ts seq=~p event_id=~ts",
                        [Partition, JournalSeq, EventId]
                    ),
                    fold(ConsumerId, Partition, Rest, JournalSeq, SeenIds);
                false ->
                    case apply_one(ConsumerId, EventId, Partition, JournalSeq, Event) of
                        ok ->
                            fold(
                                ConsumerId,
                                Partition,
                                Rest,
                                JournalSeq,
                                sets:add_element(EventId, SeenIds)
                            );
                        {skip, Reason} ->
                            ok = logger:warning(
                                "[msg_journal_c2c_action_projection] skip undecodable "
                                "action event partition=~ts seq=~p reason=~p",
                                [Partition, JournalSeq, Reason]
                            ),
                            fold(ConsumerId, Partition, Rest, JournalSeq, SeenIds);
                        {error, _} = Error ->
                            Error
                    end
            end;
        {error, _} = Error ->
            Error
    end;
fold(_ConsumerId, _Partition, [_ | _], _LastSeq, _SeenIds) ->
    {error, invalid_journal_event}.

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

apply_one(ConsumerId, EventId, Partition, JournalSeq, Event) ->
    case msg_journal_c2c_action:decode_event(maps:get(payload, Event, undefined)) of
        {ok, Action} ->
            case apply_read_model(Action) of
                {ok, Applied} ->
                    ok = logger:info(
                        "[msg_journal_c2c_action_projection] applied action event "
                        "partition=~ts seq=~p event_id=~ts applied=~p",
                        [Partition, JournalSeq, EventId, Applied]
                    ),
                    ok;
                {error, Reason} ->
                    {error, {act_projection_failed, EventId, Reason}}
            end;
        {error, _TbReason} ->
            %% Unified act: lane (PG30-ACTIONS-24H integration): own decode
            %% failed — fall through to the revoke/edit decode+apply inside one
            %% short tx (business rollback -> batch retry; both idempotent).
            case
                elib_pg:with_tx(fun(Conn) ->
                    msg_journal_c2c_action_revoke_edit_projection:apply_event_tx(
                        ConsumerId, Conn, Partition, JournalSeq, Event
                    )
                end)
            of
                ok ->
                    ok = logger:warning(
                        "[msg_journal_c2c_action_projection] applied revoke/edit event "
                        "via fallback tx partition=~ts seq=~p event_id=~ts",
                        [Partition, JournalSeq, EventId]
                    ),
                    ok;
                {rollback, RbReason} ->
                    {error, {act_projection_failed, EventId, RbReason}};
                {error, RbError} ->
                    {error, {act_projection_failed, EventId, RbError}};
                Other ->
                    {error, {act_projection_failed, EventId, Other}}
            end
    end.

%% Replay the admission-time-judged action into the PG read models. Any
%% storage failure fails the batch; the projector retries the partition and
%% the idempotent replay makes re-application safe.
apply_read_model(#{<<"action">> := <<"read">>} = Action) ->
    Uid = maps:get(<<"uid">>, Action),
    Peer = maps:get(<<"peer">>, Action),
    Did = maps:get(<<"did">>, Action),
    ReadAtRfc = elib_dt:to_rfc3339(maps:get(<<"read_at">>, Action)),
    Targets = maps:get(<<"msg_ids">>, Action),
    Cursors = [msg_read_ds:save_read(Target, Peer, Uid, Did, ReadAtRfc) || Target <- Targets],
    Notices = [read_offline_notice(Target, Peer, Uid, ReadAtRfc) || Target <- Targets],
    outcomes(Cursors ++ Notices);
apply_read_model(#{<<"action">> := <<"ack">>} = Action) ->
    Uid = maps:get(<<"uid">>, Action),
    Did = maps:get(<<"did">>, Action),
    Targets = maps:get(<<"msg_ids">>, Action),
    outcomes([msg_operation_ds:ack_c2c_msg(Target, Uid, Did) || Target <- Targets]);
apply_read_model(_) ->
    {error, invalid_action_event_payload}.

%% The offline read-sync notice row is a best-effort legacy artifact: deduped
%% no-op whenever the original (msg_id,to_id) row already exists, and no
%% server-side reader — the client consumes it via pull. Under an ACTIVE
%% journal cutover the formal allocator refuses it BY DESIGN
%% ({journal_owns_c2c_conversation, Epoch}: the journal is the seq authority
%% and legacy allocation must fail closed). That refusal is therefore the
%% sanctioned skip signal — the read CURSOR (save_read above, guard-free) is
%% the durable read-state. Every other error still fails the batch.
read_offline_notice(Target, Peer, Uid, ReadAtRfc) ->
    case msg_c2c_ds:read_offline_msg(Target, Peer, Uid, ReadAtRfc, <<"message_read">>) of
        {error, {journal_owns_c2c_conversation, _Epoch}} = GuardError ->
            ok = logger:warning(
                "[msg_journal_c2c_action_projection] read notice sanctioned-skip "
                "(journal owns conversation; read cursor is the authority) target=~ts",
                [Target]
            ),
            GuardError;
        Other ->
            Other
    end.

%% DS success shapes: ok (save_read / read_offline_msg), {ok, N} with
%% N >= 0 (ack_c2c_msg marks; 0 = duplicate ack = idempotent no-op), and
%% {error, conflict_no_insert} (read_offline_msg notice row already present —
%% the same idempotent no-op signal msg_store_worker accepts on staging drain).
outcomes(Results) ->
    case [R || R <- Results, is_failure(R)] of
        [] -> {ok, length(Results)};
        Failures -> {error, Failures}
    end.

is_failure({error, conflict_no_insert}) -> false;
%% Ownership-guard refusal on the notice leg: sanctioned skip (see
%% read_offline_notice/4) — the guard error IS the journal-owns signal.
is_failure({error, {journal_owns_c2c_conversation, _}}) -> false;
is_failure({error, _}) -> true;
is_failure(_) -> false.

%% ===================================================================
%% PG checkpoint (short tx; monotonic guard)
%% ===================================================================

advance_checkpoint(ConsumerId, Partition, LastSeq) ->
    tx_result(
        elib_pg:with_tx(fun(Conn) ->
            ensure_checkpoint(Conn, ConsumerId, Partition),
            Current = lock_checkpoint(Conn, ConsumerId, Partition),
            case LastSeq >= Current of
                true ->
                    update_checkpoint_monotonic(Conn, ConsumerId, Partition, LastSeq);
                false ->
                    %% Another projector already advanced past this fold; the
                    %% DS writes were idempotent no-ops — converge quietly.
                    ok
            end,
            ok
        end)
    ).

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

%% Non-locking fold baseline. A missing checkpoint row (first batch for this
%% partition) baselines at 0 — ensure_checkpoint in the final tx materializes
%% the row.
read_checkpoint(ConsumerId, Partition) ->
    Sql =
        <<"SELECT last_partition_seq FROM public.msg_journal_projector_checkpoint ",
            "WHERE consumer_id=$1 AND partition_key=$2">>,
    case elib_pg:query(Sql, [ConsumerId, Partition]) of
        {ok, [#{<<"last_partition_seq">> := Seq}]} when is_integer(Seq), Seq >= 0 ->
            {ok, Seq};
        {ok, []} ->
            {ok, 0};
        {ok, _Other} ->
            {error, invalid_projector_checkpoint};
        {error, Reason} ->
            {error, Reason}
    end.

%% Monotonic guard: only move forward. 0 rows means another projector already
%% committed a higher seq for this partition — that is convergence, not an
%% error (differs from the c2c/devack update_checkpoint which aborts on 0).
update_checkpoint_monotonic(Conn, Consumer, Partition, LastSeq) ->
    Sql =
        <<"UPDATE public.msg_journal_projector_checkpoint ",
            "SET last_partition_seq=$3,updated_at=clock_timestamp() ",
            "WHERE consumer_id=$1 AND partition_key=$2 AND last_partition_seq < $3">>,
    case elib_pg:execute(Conn, Sql, [Consumer, Partition, LastSeq]) of
        {ok, _} -> ok;
        {error, Reason} -> elib_pg:abort({rollback, Reason})
    end.

tx_result(ok) -> ok;
tx_result({rollback, Reason}) -> {error, Reason};
tx_result({error, Reason}) -> {error, Reason};
tx_result(Other) -> {error, {unexpected_projector_transaction_result, Other}}.
