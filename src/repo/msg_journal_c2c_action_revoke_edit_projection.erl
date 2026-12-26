-module(msg_journal_c2c_action_revoke_edit_projection).
-moduledoc """
Projection of `message.c2c.action.v1` events from `act:{uid}:{peer}` Journal
partitions into PostgreSQL (PG30-ACTIONS-24H T-C, freeze v1).

Contract wiring: msg_journal_projector's consumption domain keeps `act:`
partitions and routes them here (additive clause in
msg_journal_c2c_projector_callback, both tracks add the same line — the merge
master takes the union). One PG transaction per batch folds the events and the
durable checkpoint together; the Journal checkpoint advances only after this
callback commits (at-least-once, so every write here must be idempotent by the
deterministic event id).

Per event (freeze v1 §3 — trust the acceptance-time judgment, verify with
authoritative time):
  1. decode (`msg_journal_c2c_action_revoke_edit:decode_event/1`); a corrupt
     event is isolated (WARN + skip + advance) and never halts the consumer;
  2. window re-check FUSED into the effect (PG30-ACTIONS-24H wedge fix, round
     2): project_action_tx/8 anchors the PG-side window guard at the event's
     frozen `judged_at` (server clock at acceptance, taken while BEAM was
     running — including across a PG outage) against the PG-authoritative
     target time (resolve_accepted_ms: trusted accepted_at > server_ts >
     created_at). A client that forged a fresh `target_created_at` claim to
     widen the window fails here ({rollback, {expired, Anchor}} →
     window_violation_authoritative refusal, no PG write, checkpoint still
     advances). No separate target lookup precedes the effect — one row read
     serves window, ownership, ambiguity, expiry and the terminal-state
     guards together;
  3. replay-safe execution through the existing PG action logic:
     `c2c_action_receipt_repo:commit_action_tx/8` inside this same
     transaction (the tx-participant form — never a nested with_tx). The
     receipt request_id is the client frame id carried by the event
     (`request_msg_id`, the existing c2c_action_receipt wire shape — the
     receipt column is varchar(50) and cannot hold two TSIDs), so a re-fold
     of the same event lands on the duplicate receipt path (0 new effects).
     The PG-side window guard is passed as `WindowMs = 0` (existing
     "unlimited" semantics) because step 2 already re-verified the window
     authoritatively against the frozen acceptance clock;
  4. best-effort refusals (`revoked` terminal state beats an edit, receipt
     `conflict`, target vanished) are WARN + skip + advance — one refused
     action never wedges the partition. Cross-partition ordering is the one
     retryable case: an action whose target message has not been projected
     yet (act: partitions carry no ordering guarantee against the `c2c:`
     message partition) aborts the batch with `act_target_pending` so the
     projector's per-partition retry re-reads it after the target lands.
     The pending wait is bounded by journal state, not by hope
     (PG30-ACTIONS-24H wedge fix): when the conversation's `c2c:` message
     partition is drained (journal partition head <= projector checkpoint)
     and the target is still absent, no committed message event can ever
     materialize it — the action is refused (`target_not_found_drained`,
     WARN + skip + advance). Without this bound a single missing target
     wedged the whole act: partition at a held checkpoint forever
     (live-proven during the 319s acceptance window). The verdict lives at
     the SINGLE not_found exit — the effect path's own target lookup (the
     only remaining lookup in this lane after the separate window re-check
     was fused into the effect). Admission-side journal verification
     (handler) means only targets proven to exist in the journal enter the
     WAL, so a permanent miss here is limited to post-admission retention
     purge — the drained refusal is the belt-and-suspenders exit. A drain
     verdict that cannot be evaluated (journal unreachable, unexpected
     rows) degrades to the retry, never to the refusal.
""".

-export([
    project_batch/3,
    apply_event_tx/4,
    apply_event_tx/5,
    apply_guarded_event_tx/5,
    is_action_partition/1,
    drain_decision/2,
    window_ms/1
]).

-define(ACTION_REVOKE, <<"revoke">>).
-define(ACTION_EDIT, <<"edit">>).

%% ===================================================================
%% Batch entry (msg_journal_projector callback contract)
%% ===================================================================

-spec project_batch(binary(), binary(), [map()]) -> ok | {error, term()}.
project_batch(ConsumerId, Partition, Events) when
    is_binary(ConsumerId),
    byte_size(ConsumerId) > 0,
    is_binary(Partition),
    byte_size(Partition) > 0,
    is_list(Events),
    Events =/= []
->
    case is_action_partition(Partition) of
        true ->
            Deadline = erlang:monotonic_time(millisecond) + msg_journal_projector:timeout_ms(),
            tx_result(
                elib_pg:with_tx(fun(Conn) ->
                    set_batch_deadline(Conn, Deadline - erlang:monotonic_time(millisecond)),
                    ensure_checkpoint(Conn, ConsumerId, Partition),
                    LastCommitted = lock_checkpoint(Conn, ConsumerId, Partition),
                    LastProjected = project_events(
                        Conn, ConsumerId, Partition, Events, LastCommitted
                    ),
                    update_checkpoint(Conn, ConsumerId, Partition, LastProjected),
                    ok
                end)
            );
        false ->
            {error, {invalid_action_partition, Partition}}
    end;
project_batch(_ConsumerId, _Partition, []) ->
    ok;
project_batch(_, _, _) ->
    {error, invalid_projector_batch}.

-spec is_action_partition(binary()) -> boolean().
is_action_partition(<<"act:", _/binary>>) -> true;
is_action_partition(_) -> false.

%% Contiguous fold (c2g/devack shape): each event must carry seq = previous+1;
%% isolated skips still advance the fold cursor so a bad event cannot wedge
%% the partition (skip + checkpoint beats permanent replay failure).
project_events(_Conn, _ConsumerId, _Partition, [], LastSeq) ->
    LastSeq;
project_events(Conn, ConsumerId, Partition, [Event | Rest], LastSeq) when is_map(Event) ->
    JournalSeq = validate_event_position(Event, Partition),
    case JournalSeq of
        _ when JournalSeq =< LastSeq ->
            %% Already-projected position (checkpoint replay): verify-free skip,
            %% every write below is idempotent by the receipt request_id.
            project_events(Conn, ConsumerId, Partition, Rest, LastSeq);
        _ when JournalSeq =:= LastSeq + 1 ->
            project_one(ConsumerId, Conn, Partition, JournalSeq, Event),
            project_events(Conn, ConsumerId, Partition, Rest, JournalSeq);
        _ ->
            elib_pg:abort({rollback, {pg_projector_sequence_gap, LastSeq, JournalSeq}})
    end;
project_events(_Conn, _ConsumerId, _Partition, [_ | _], _LastSeq) ->
    elib_pg:abort({rollback, invalid_journal_event}).

validate_event_position(Event, Partition) ->
    EventPartition = maps:get(partition_key, Event, undefined),
    JournalSeq = maps:get(partition_seq, Event, undefined),
    case EventPartition =:= Partition andalso is_integer(JournalSeq) andalso JournalSeq > 0 of
        false -> elib_pg:abort({rollback, invalid_journal_event_position});
        true -> ok
    end,
    JournalSeq.

%% Unified act: lane entry (PG30-ACTIONS-24H integration): validate position and
%% project ONE revoke/edit action event inside the CALLER'S transaction. Decode
%% failures return ok (skip + advance, caller folds); business rejections abort
%% the caller's tx via elib_pg:abort (per receipt request_id idempotency).
%%
%% arity/4 is the pre-wedge-fix compatibility shim: it resolves the projector
%% consumer id from the app env (same default as msg_journal_projector) and
%% delegates to arity/5, which the unified act: fold calls with its own
%% consumer id.
apply_event_tx(Conn, Partition, JournalSeq, Event) ->
    Consumer = application:get_env(imboy, projector_consumer_id, <<"postgres-projector-v1">>),
    apply_event_tx(Consumer, Conn, Partition, JournalSeq, Event).

apply_event_tx(ConsumerId, Conn, Partition, JournalSeq, Event) when is_binary(ConsumerId) ->
    validate_event_position(Event, Partition),
    project_one(ConsumerId, Conn, Partition, JournalSeq, Event),
    ok.

apply_guarded_event_tx(ConsumerId, Conn, Partition, JournalSeq, Event) ->
    JournalSeq = validate_event_position(Event, Partition),
    case
        msg_journal_route:request(verify_c2c_mutation, [Event, msg_journal_projector:timeout_ms()])
    of
        {ok, ok, _} ->
            project_guarded(ConsumerId, Conn, Partition, JournalSeq, Event);
        {ok, {error, untrusted_c2c_mutation}, _} ->
            logger:warning("skip untrusted C2C mutation partition=~ts seq=~B", [
                Partition, JournalSeq
            ]);
        Other ->
            elib_pg:abort({rollback, {c2c_mutation_verification_failed, Other}})
    end.

project_guarded(
    Consumer,
    Conn,
    Partition,
    Seq,
    #{
        event_id := <<"c2cmut:", Hex/binary>> = EventId,
        payload := Payload,
        accepted_at_ms := AcceptedAt
    } = Event
) ->
    case binary_to_term(Payload, [safe]) of
        {{_Tenant, _Epoch, Uid, Peer, read, Targets, _RequestId}, Device} ->
            project_read(Consumer, Conn, Event, EventId, Uid, Peer, Device, Targets, AcceptedAt);
        {{_Tenant, _Epoch, Uid, Peer, Kind, Target, _RequestId}, Content} ->
            Action = guarded_action(Hex, Uid, Peer, Kind, Target, Content, AcceptedAt),
            apply_action(Consumer, Conn, Partition, Seq, Action, 0)
    end.

project_read(Consumer, Conn, Event, EventId, Uid, Peer, Device, Targets, AcceptedAt) ->
    ReadAt = elib_dt:to_rfc3339(AcceptedAt),
    case msg_read_repo:save_read_batch_tx(Conn, Targets, Peer, Uid, Device, ReadAt) of
        ok ->
            Disposition = fun(MsgId) ->
                read_target_disposition(Consumer, Conn, Event, Uid, Peer, MsgId)
            end,
            case
                msg_journal_enterprise_read_stage:stage_read_tx(
                    Conn, EventId, Targets, Peer, Uid, Disposition
                )
            of
                ok ->
                    ok;
                {error, Reason} ->
                    elib_pg:abort({rollback, {c2c_read_webhook_stage_failed, Reason}})
            end;
        {error, Reason} ->
            elib_pg:abort({rollback, {c2c_read_projection_failed, Reason}})
    end.

read_target_disposition(Consumer, Conn, Event, Uid, Peer, MsgId) ->
    Source = msg_journal_writer:c2c_partition_key(Uid, Peer),
    case
        msg_journal_route:request(c2c_projected_read_source_positions, [
            Event, msg_journal_projector:timeout_ms()
        ])
    of
        {ok, {ok, Source, Positions}, _} ->
            case lists:keyfind(MsgId, 1, Positions) of
                {MsgId, Seq} when is_integer(Seq), Seq > 0 ->
                    case c2c_checkpoint_seq(Conn, Consumer, Source) of
                        {ok, Checkpoint} -> drain_decision(Seq, Checkpoint);
                        _ -> pending
                    end;
                _ ->
                    pending
            end;
        _ ->
            pending
    end.

guarded_action(Hex, Uid, Peer, Kind, Target, Content, AcceptedAt) ->
    Action =
        case Kind of
            edit -> <<"edit">>;
            revoke -> <<"revoke">>
        end,
    %% The legacy PG receipt key is globally unique and limited to 50 bytes.
    Encoded = base64:encode(binary:decode_hex(Hex), #{mode => urlsafe, padding => false}),
    ReceiptKey = <<"c2m:", Encoded/binary>>,
    #{
        <<"uid">> => Uid,
        <<"peer">> => Peer,
        <<"action">> => Action,
        <<"target_msg_id">> => Target,
        <<"request_msg_id">> => ReceiptKey,
        <<"judged_at">> => AcceptedAt,
        <<"content">> => Content
    }.

project_one(ConsumerId, Conn, Partition, JournalSeq, Event) ->
    case msg_journal_c2c_action_revoke_edit:decode_event(maps:get(payload, Event, undefined)) of
        {ok, Action} ->
            apply_action(ConsumerId, Conn, Partition, JournalSeq, Action);
        {error, Reason} ->
            %% 分型隔离（devack 同构）：坏动作事件不回滚、不 halt——留痕后跳过，
            %% checkpoint 照常推进越过该位。
            ok = logger:warning(
                "[msg_journal_c2c_action_revoke_edit_projection] skip undecodable action event "
                "partition=~ts seq=~p reason=~p",
                [Partition, JournalSeq, Reason]
            ),
            ok
    end.

%% ===================================================================
%% Journal-drain verdict for a missing action target (wedge fix)
%% ===================================================================

%% Compare the journal partition head of the conversation's `c2c:` message
%% partition (same builder the writer used when appending the message) with
%% this consumer's PG checkpoint for the same partition: head <= checkpoint
%% means every committed message event is already projected, so the absent
%% target can never appear and waiting is a wedge, not a retry. Anything
%% undecidable (journal unreachable, unexpected rows) degrades to `pending`:
%% the verdict may only ever turn a retry into a refusal, never the reverse.
-spec target_landing_verdict(pid(), binary(), integer(), integer()) -> drained | pending.
target_landing_verdict(Conn, ConsumerId, Uid, Peer) when
    is_integer(Uid), is_integer(Peer), Uid =/= Peer
->
    C2cPartition = msg_journal_writer:c2c_partition_key(Uid, Peer),
    case
        {journal_partition_head(C2cPartition), c2c_checkpoint_seq(Conn, ConsumerId, C2cPartition)}
    of
        {{ok, Head}, {ok, Ckpt}} -> drain_decision(Head, Ckpt);
        _ -> pending
    end;
%% Degenerate conversation coordinates (non-integer or uid == peer): the
%% canonical message partition is unbuildable, so no committed event can ever
%% carry the target — refuse.
target_landing_verdict(_Conn, _ConsumerId, _Uid, _Peer) ->
    drained.

%% Pure decision core (exported for tests).
-spec drain_decision(non_neg_integer(), non_neg_integer()) -> drained | pending.
drain_decision(Head, Ckpt) when
    is_integer(Head), Head >= 0, is_integer(Ckpt), Ckpt >= 0
->
    case Head =< Ckpt of
        true -> drained;
        false -> pending
    end;
drain_decision(_, _) ->
    pending.

journal_partition_head(Partition) ->
    %% LIVE WIRE SHAPE (live-node verified 2026-12-08): the raw ra return is a
    %% 3-tuple {ok, {ClusterMeta, [{Partition, HighSeq}]}, Leader}; tolerate
    %% every wrapper arity so the verdict never degrades on shape alone.
    try msg_journal_route:list_partitions() of
        {ok, {_Meta, Partitions}, _Leader} when is_list(Partitions) ->
            journal_head_from(Partitions, Partition);
        {ok, {_, Partitions}} when is_list(Partitions) ->
            journal_head_from(Partitions, Partition);
        {ok, Partitions, _Leader} when is_list(Partitions) ->
            journal_head_from(Partitions, Partition);
        {ok, Partitions} when is_list(Partitions) ->
            journal_head_from(Partitions, Partition);
        _ ->
            {error, list_partitions_unavailable}
    catch
        _:_ ->
            {error, list_partitions_unavailable}
    end.

journal_head_from(Partitions, Partition) ->
    case lists:keyfind(Partition, 1, Partitions) of
        {Partition, HighSeq} when is_integer(HighSeq), HighSeq >= 0 ->
            {ok, HighSeq};
        {Partition, _Malformed} ->
            {error, {unexpected_partition_entry, Partition}};
        false ->
            %% No journal entry for this partition: no message event was ever
            %% appended (or the partition was reclaimed after projection) —
            %% either way nothing is left in flight. Head 0 = drained against
            %% any checkpoint.
            {ok, 0}
    end.

%% Non-locking read (same MVCC posture as the unified act: fold baseline): a
%% snapshot lagging a concurrent c2c: checkpoint advance reads LOWER, which
%% degrades toward `pending` — the safe direction.
c2c_checkpoint_seq(Conn, ConsumerId, Partition) ->
    Sql =
        <<"SELECT last_partition_seq FROM public.msg_journal_projector_checkpoint ",
            "WHERE consumer_id=$1 AND partition_key=$2">>,
    case elib_pg:query(Conn, Sql, [ConsumerId, Partition]) of
        {ok, [#{<<"last_partition_seq">> := Seq}]} when is_integer(Seq), Seq >= 0 ->
            {ok, Seq};
        {ok, []} ->
            {ok, 0};
        _ ->
            {error, invalid_projector_checkpoint}
    end.

apply_action(ConsumerId, Conn, Partition, JournalSeq, #{<<"action">> := Kind} = Action) ->
    apply_action(ConsumerId, Conn, Partition, JournalSeq, Action, window_ms(Kind)).

%% For guarded mutations, Ra has already checked the ordered source time.
%% Retain the PG effect's ownership, terminal-state and idempotency checks.
apply_action(ConsumerId, Conn, Partition, JournalSeq, Action, WindowMs) ->
    #{
        <<"uid">> := Uid,
        <<"peer">> := Peer,
        <<"action">> := ActionKind,
        <<"target_msg_id">> := Target,
        <<"request_msg_id">> := RequestMsgId,
        <<"judged_at">> := JudgedAt,
        <<"content">> := Content
    } = Action,
    %% Fused single-lookup effect (wedge-fix round 2): NO separate target
    %% lookup precedes project_action_tx/8 — window (judged_at anchor vs the
    %% PG-authoritative row time), ownership, ambiguity, expiry and
    %% terminal-state are all judged inside that one call; its only not_found
    %% exit carries the journal-drain verdict (in-flight retry vs permanent
    %% refusal).
    %% Same-transaction replay-safe execution (tx-participant form; never a
    %% nested with_tx). The client frame id is the receipt request_id (existing
    %% c2c_action_receipt wire shape), so a journal-path acceptance and a
    %% legacy-path commit of the same client request land on one receipt row;
    %% the deterministic journal event id stays the Journal-side identity.
    %%
    %% FUSED GUARD (wedge-fix round 2): the REAL window (120s/24h) anchored at
    %% JudgedAt is enforced inside project_action_tx against the
    %% PG-authoritative row time (trusted accepted_at) — the anti-forgery
    %% backstop for the client-claimed target_created_at, without any separate
    %% lookup.
    %%
    %% c2c_action_receipt_repo signals business-level refusals with
    %% throw({rollback, Refusal}) — those are best-effort skips here (one
    %% refused action never wedges the partition). Infrastructure failures
    %% keep propagating so the projector retries the partition.
    try
        c2c_action_receipt_repo:project_action_tx(
            Conn,
            RequestMsgId,
            Target,
            Uid,
            Peer,
            ActionKind,
            #{window_ms => WindowMs, judged_at => JudgedAt},
            Content
        )
    of
        {ok, new, _Payload} ->
            ok;
        {ok, duplicate, _Payload} ->
            ok;
        {error, conflict} ->
            skip_refused(Partition, JournalSeq, ActionKind, Target, receipt_conflict);
        {error, Reason} ->
            %% Contract breach (e.g. invalid_action): fail loudly, retry the
            %% partition — never silently drop an unclassifiable refusal.
            elib_pg:abort({rollback, {act_commit_refused, Reason}})
    catch
        throw:{rollback, revoked} ->
            skip_refused(Partition, JournalSeq, ActionKind, Target, revoke_terminal_state);
        throw:{rollback, stale} ->
            skip_refused(Partition, JournalSeq, ActionKind, Target, stale_action_request);
        throw:{rollback, conflict} ->
            skip_refused(Partition, JournalSeq, ActionKind, Target, receipt_conflict);
        throw:{rollback, ambiguous_action_target} ->
            skip_refused(Partition, JournalSeq, ActionKind, Target, ambiguous_action_target);
        throw:{rollback, not_found} ->
            %% THE single not_found exit of this lane. Two faces: (a) the
            %% target message is still in flight in the `c2c:` message
            %% partition — abort so the projector retries after it lands
            %% (every earlier application is idempotent on the receipt
            %% request_id); (b) permanent miss — nothing committed can ever
            %% materialize the target, and blind retry wedges the partition
            %% (live-proven during the 319s acceptance window). The
            %% journal-drain verdict decides; an undecidable verdict
            %% degrades to the retry, never the refusal.
            case target_landing_verdict(Conn, ConsumerId, Uid, Peer) of
                drained ->
                    ok = logger:warning(
                        "[msg_journal_c2c_action_revoke_edit_projection] action refused "
                        "partition=~ts seq=~p action=~ts target=~ts uid=~p peer=~p "
                        "reason=target_not_found_drained "
                        "(c2c message partition drained; target can never land)",
                        [Partition, JournalSeq, ActionKind, Target, Uid, Peer]
                    ),
                    ok;
                pending ->
                    elib_pg:abort({rollback, {act_target_pending, Target}})
            end;
        throw:{rollback, encrypted_target} ->
            %% Latent wedge #2 (found during the fusion): editing an E2EE
            %% target threw a business rollback that no catch clause owned →
            %% generic act_commit_failed abort → infinite batch retry. Best-
            %% effort refusal like every other business refusal (E2EE-in-WAL
            %% stays an owner-marked TODO).
            skip_refused(Partition, JournalSeq, ActionKind, Target, encrypted_edit_unsupported);
        throw:{rollback, replayed} ->
            %% Concurrent committer won the receipt CAS; retrying lands on the
            %% duplicate path, skipping keeps this fold moving.
            skip_refused(Partition, JournalSeq, ActionKind, Target, concurrent_replay);
        throw:{rollback, {expired, _AnchorMs}} ->
            %% FUSED anti-forgery guard: judged_at − PG-authoritative target
            %% time > window — a forged fresh target_created_at claim (or a
            %% genuinely stale retry) refused with no PG write; checkpoint
            %% still advances.
            ok = logger:warning(
                "[msg_journal_c2c_action_revoke_edit_projection] window_violation "
                "partition=~ts seq=~p action=~ts target=~ts judged_at=~p window_ms=~p "
                "reason=window_violation_authoritative",
                [Partition, JournalSeq, ActionKind, Target, JudgedAt, window_ms(ActionKind)]
            ),
            ok;
        throw:{rollback, no_time_source} ->
            skip_refused(Partition, JournalSeq, ActionKind, Target, no_time_source);
        throw:{rollback, Reason} ->
            elib_pg:abort({rollback, {act_commit_failed, Reason}})
    end.

skip_refused(Partition, JournalSeq, ActionKind, Target, Reason) ->
    ok = logger:warning(
        "[msg_journal_c2c_action_revoke_edit_projection] action refused "
        "partition=~ts seq=~p action=~ts target=~ts reason=~ts",
        [Partition, JournalSeq, ActionKind, Target, atom_to_binary(Reason, utf8)]
    ),
    ok.

%% ===================================================================
%% Window basis + journal-drain verdict helpers
%% ===================================================================

%% The REAL window (120s/24h) passed into the fused project_action_tx/8 guard.
-spec window_ms(binary()) -> pos_integer().
window_ms(ActionKind) ->
    msg_journal_c2c_action_revoke_edit:window_ms(ActionKind).

%% ===================================================================
%% PG transaction helpers (self-contained per-track copy of the
%% msg_journal_c2c_projector_callback checkpoint contract)
%% ===================================================================

set_batch_deadline(_Conn, Remaining) when Remaining =< 0 ->
    elib_pg:abort({rollback, projector_deadline_exceeded});
set_batch_deadline(Conn, Remaining) ->
    Timeout = min(Remaining, 2147483647),
    LockTimeout = max(1, Timeout div 2),
    Sql = <<
        "SELECT set_config(name,least(nullif(setting::integer,0),ms)::text,true) "
        "FROM pg_catalog.pg_settings JOIN (VALUES ('transaction_timeout',$1::integer),"
        "('lock_timeout',$2::integer)) AS limits(name,ms) USING (name)"
    >>,
    case query(Conn, Sql, [Timeout, LockTimeout]) of
        [_, _] -> ok;
        _ -> elib_pg:abort({rollback, projector_timeouts_unavailable})
    end.

ensure_checkpoint(Conn, Consumer, Partition) ->
    Sql =
        <<"INSERT INTO public.msg_journal_projector_checkpoint ",
            "(consumer_id,partition_key,last_partition_seq) VALUES ($1,$2,0) ",
            "ON CONFLICT (consumer_id,partition_key) DO NOTHING">>,
    execute(Conn, Sql, [Consumer, Partition]).

lock_checkpoint(Conn, Consumer, Partition) ->
    Sql =
        <<"SELECT last_partition_seq FROM public.msg_journal_projector_checkpoint ",
            "WHERE consumer_id=$1 AND partition_key=$2 FOR UPDATE">>,
    case query(Conn, Sql, [Consumer, Partition]) of
        [#{<<"last_partition_seq">> := Seq}] when is_integer(Seq), Seq >= 0 -> Seq;
        Other -> elib_pg:abort({rollback, {invalid_projector_checkpoint, Other}})
    end.

update_checkpoint(Conn, Consumer, Partition, LastSeq) ->
    Sql =
        <<"UPDATE public.msg_journal_projector_checkpoint ",
            "SET last_partition_seq=$3,updated_at=clock_timestamp() ",
            "WHERE consumer_id=$1 AND partition_key=$2 AND last_partition_seq <= $3">>,
    case elib_pg:execute(Conn, Sql, [Consumer, Partition, LastSeq]) of
        {ok, 1} -> ok;
        {ok, 0} -> elib_pg:abort({rollback, projector_checkpoint_not_advanced});
        {ok, Count} -> elib_pg:abort({rollback, {unexpected_projector_checkpoint_update, Count}});
        {error, Reason} -> elib_pg:abort({rollback, Reason})
    end.

query(Conn, Sql, Params) ->
    case elib_pg:query(Conn, Sql, Params) of
        {ok, Rows} -> Rows;
        {error, Reason} -> elib_pg:abort({rollback, Reason})
    end.

execute(Conn, Sql, Params) ->
    case elib_pg:execute(Conn, Sql, Params) of
        {ok, _} -> ok;
        {error, Reason} -> elib_pg:abort({rollback, Reason})
    end.

tx_result(ok) -> ok;
tx_result({rollback, Reason}) -> {error, Reason};
tx_result({error, Reason}) -> {error, Reason};
tx_result(Other) -> {error, {unexpected_projector_transaction_result, Other}}.
