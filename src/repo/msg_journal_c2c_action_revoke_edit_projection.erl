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
  2. authoritative re-check of the acceptance-time window: the event's frozen
     `judged_at` (server clock at acceptance, taken while BEAM was running —
     including across a PG outage) versus the **PG authoritative created_at**
     of the target, with the same window/boundary semantics as acceptance. A
     client that forged a fresh `target_created_at` to widen the window fails
     here: `window_violation` is logged and the action is refused (no PG
     write), the checkpoint still advances. Using `judged_at` (not the
     current clock) keeps a legitimately accepted action from being
     spuriously expired by recovery lag;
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
""".

-export([
    project_batch/3,
    apply_event_tx/4,
    is_action_partition/1,
    authoritative_window_decision/3,
    window_ms/1,
    created_at_to_ms/1
]).

-define(ACTION_REVOKE, <<"revoke">>).
-define(ACTION_EDIT, <<"edit">>).
%% The projection's own window re-check (step 2) already judged the action
%% against the frozen acceptance clock; commit_action_tx's PG-side guard uses
%% the current clock, which would spuriously expire actions accepted before a
%% PG outage once they are projected after recovery. 0 = unlimited (existing
%% c2c_action_receipt_repo semantics).
-define(PROJECTION_COMMIT_WINDOW_MS, 0).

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
                    LastProjected = project_events(Conn, Partition, Events, LastCommitted),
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
project_events(_Conn, _Partition, [], LastSeq) ->
    LastSeq;
project_events(Conn, Partition, [Event | Rest], LastSeq) when is_map(Event) ->
    JournalSeq = validate_event_position(Event, Partition),
    case JournalSeq of
        _ when JournalSeq =< LastSeq ->
            %% Already-projected position (checkpoint replay): verify-free skip,
            %% every write below is idempotent by the receipt request_id.
            project_events(Conn, Partition, Rest, LastSeq);
        _ when JournalSeq =:= LastSeq + 1 ->
            project_one(Conn, Partition, JournalSeq, Event),
            project_events(Conn, Partition, Rest, JournalSeq);
        _ ->
            elib_pg:abort({rollback, {pg_projector_sequence_gap, LastSeq, JournalSeq}})
    end;
project_events(_Conn, _Partition, [_ | _], _LastSeq) ->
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
apply_event_tx(Conn, Partition, JournalSeq, Event) ->
    validate_event_position(Event, Partition),
    project_one(Conn, Partition, JournalSeq, Event),
    ok.

project_one(Conn, Partition, JournalSeq, Event) ->
    case msg_journal_c2c_action_revoke_edit:decode_event(maps:get(payload, Event, undefined)) of
        {ok, Action} ->
            apply_action(Conn, Partition, JournalSeq, Action);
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

apply_action(Conn, Partition, JournalSeq, Action) ->
    #{
        <<"uid">> := Uid,
        <<"peer">> := Peer,
        <<"action">> := ActionKind,
        <<"target_msg_id">> := Target,
        <<"request_msg_id">> := RequestMsgId,
        <<"target_created_at">> := Claimed,
        <<"judged_at">> := JudgedAt,
        <<"content">> := Content
    } = Action,
    case authoritative_target(Conn, Target, Uid, Peer) of
        {ok, CreatedAtMs} ->
            apply_window_checked(
                Conn,
                Partition,
                JournalSeq,
                ActionKind,
                Target,
                Uid,
                Peer,
                RequestMsgId,
                Claimed,
                JudgedAt,
                Content,
                CreatedAtMs
            );
        {error, not_found} ->
            %% Cross-partition ordering: the target message may still be in the
            %% c2c: partition (act: carries no ordering guarantee). Abort so the
            %% projector's per-partition retry re-reads this batch after the
            %% target lands; every earlier application in this batch is
            %% idempotent (receipt request_id reuse on the duplicate path).
            elib_pg:abort({rollback, {act_target_pending, Target}});
        {error, ambiguous_action_target} = Ambiguous ->
            %% Data anomaly: the same msg_id exists in more than one source
            %% table. Best-effort: refuse the action (commit_action_tx would
            %% refuse it too), keep the partition moving.
            ok = logger:warning(
                "[msg_journal_c2c_action_revoke_edit_projection] action refused "
                "partition=~ts seq=~p action=~ts target=~ts reason=~p",
                [Partition, JournalSeq, ActionKind, Target, Ambiguous]
            ),
            ok;
        {error, Reason} ->
            %% Query-level failure: abort the tx so the partition retries.
            elib_pg:abort({rollback, {act_target_lookup_failed, Reason}})
    end.

apply_window_checked(
    Conn,
    Partition,
    JournalSeq,
    ActionKind,
    Target,
    Uid,
    Peer,
    RequestMsgId,
    Claimed,
    JudgedAt,
    Content,
    CreatedAtMs
) ->
    case authoritative_window_decision(JudgedAt, CreatedAtMs, window_ms(ActionKind)) of
        ok ->
            commit_action(
                Conn,
                Partition,
                JournalSeq,
                ActionKind,
                Target,
                Uid,
                Peer,
                RequestMsgId,
                Content
            );
        {violation, Detail} ->
            %% 防伪造放宽：受理时点的 provisional 判定用的是客户端自报
            %% target_created_at；投影用 PG 权威 created_at + 冻结 judged_at
            %% 复核同一窗口。谎报新 created_at 抬宽窗口的动作在这里被拒绝，
            %% 落库与否以权威复核为准（拒绝 = 不写 PG，checkpoint 照常推进）。
            ok = logger:warning(
                "[msg_journal_c2c_action_revoke_edit_projection] window_violation "
                "partition=~ts seq=~p action=~ts target=~ts judged_at=~p "
                "authoritative_created_at=~p claimed_created_at=~p window_ms=~p delta_ms=~p",
                [
                    Partition,
                    JournalSeq,
                    ActionKind,
                    Target,
                    JudgedAt,
                    CreatedAtMs,
                    Claimed,
                    maps:get(window_ms, Detail),
                    maps:get(delta_ms, Detail)
                ]
            ),
            ok;
        {error, no_authoritative_time} ->
            ok = logger:warning(
                "[msg_journal_c2c_action_revoke_edit_projection] window_unverifiable "
                "partition=~ts seq=~p action=~ts target=~ts judged_at=~p "
                "reason=no_authoritative_time_source",
                [Partition, JournalSeq, ActionKind, Target, JudgedAt]
            ),
            ok
    end.

commit_action(Conn, Partition, JournalSeq, ActionKind, Target, Uid, Peer, RequestMsgId, Content) ->
    %% Same-transaction replay-safe execution (tx-participant form; never a
    %% nested with_tx). The client frame id is the receipt request_id (existing
    %% c2c_action_receipt wire shape), so a journal-path acceptance and a
    %% legacy-path commit of the same client request land on one receipt row;
    %% the deterministic journal event id stays the Journal-side identity.
    %%
    %% c2c_action_receipt_repo signals business-level refusals with
    %% throw({rollback, Refusal}) — those are best-effort skips here (one
    %% refused action never wedges the partition). Infrastructure failures
    %% keep propagating so the projector retries the partition.
    try
        c2c_action_receipt_repo:commit_action_tx(
            Conn, RequestMsgId, Target, Uid, Peer, ActionKind, ?PROJECTION_COMMIT_WINDOW_MS, Content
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
            skip_refused(Partition, JournalSeq, ActionKind, Target, target_vanished);
        throw:{rollback, replayed} ->
            %% Concurrent committer won the receipt CAS; retrying lands on the
            %% duplicate path, skipping keeps this fold moving.
            skip_refused(Partition, JournalSeq, ActionKind, Target, concurrent_replay);
        throw:{rollback, {expired, _}} ->
            %% Unreachable with the projection window disabled; kept defensive.
            skip_refused(Partition, JournalSeq, ActionKind, Target, window_guard_fired);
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
%% Authoritative window re-check (freeze v1 §3)
%% ===================================================================

%% Pure decision core. The acceptance-time judgment is trusted as to *when*
%% (judged_at is frozen in the event), but the window is re-validated against
%% the PG authoritative created_at: boundary semantics mirror
%% msg_c2c_logic:trusted_window_decision (> window expires, == stays inside).
-spec authoritative_window_decision(integer(), integer(), pos_integer()) ->
    ok
    | {violation, #{window_ms := pos_integer(), delta_ms := integer()}}
    | {error, no_authoritative_time}.
authoritative_window_decision(JudgedAtMs, CreatedAtMs, WindowMs) when
    is_integer(JudgedAtMs),
    JudgedAtMs > 0,
    is_integer(CreatedAtMs),
    CreatedAtMs > 0,
    is_integer(WindowMs),
    WindowMs > 0
->
    Delta = JudgedAtMs - CreatedAtMs,
    case Delta > WindowMs of
        true -> {violation, #{window_ms => WindowMs, delta_ms => Delta}};
        false -> ok
    end;
authoritative_window_decision(_JudgedAtMs, _CreatedAtMs, _WindowMs) ->
    {error, no_authoritative_time}.

-spec window_ms(binary()) -> pos_integer().
window_ms(ActionKind) ->
    msg_journal_c2c_action_revoke_edit:window_ms(ActionKind).

%% created_at arrives from epgsql (rfc3339_bin codecs) as an RFC3339 binary;
%% integer forms are accepted leniently. Anything else has no authoritative
%% time source (fail closed).
-spec created_at_to_ms(term()) -> {ok, integer()} | {error, no_authoritative_time}.
created_at_to_ms(Ms) when is_integer(Ms), Ms > 0 ->
    {ok, Ms};
created_at_to_ms(Bin) when is_binary(Bin) ->
    try
        {ok, elib_dt:rfc3339_to(Bin, millisecond)}
    catch
        _:_ -> {error, no_authoritative_time}
    end;
created_at_to_ms(_) ->
    {error, no_authoritative_time}.

%% Authoritative target lookup: same source priority as
%% c2c_action_receipt_repo:live_action_target (msg_store > msg_c2c >
%% unprocessed staging), ownership-guarded (from_id/to_id), expiry-guarded,
%% exactly-one-source guard. Returns the authoritative created_at as ms.
-spec authoritative_target(pid(), binary(), integer(), integer()) ->
    {ok, integer()} | {error, not_found | ambiguous_action_target | term()}.
authoritative_target(Conn, Target, Uid, Peer) ->
    Key = msg_archive_repo:conv_key(<<"c2c">>, Uid, Peer),
    Sql = <<
        "SELECT created_at,source_count FROM ("
        "SELECT *,count(*) OVER (PARTITION BY priority) AS source_count FROM ("
        "SELECT created_at,expire_at,0 AS priority FROM public.msg_store "
        "WHERE chat_type='c2c' AND conv_key=$4 AND msg_id=$1 AND from_id=$2 AND to_id=$3 "
        "UNION ALL SELECT created_at,expire_at,1 FROM public.msg_c2c "
        "WHERE msg_id=$1 AND from_id=$2 AND to_id=$3 "
        "UNION ALL SELECT created_at,expire_at,2 FROM public.msg_store_staging "
        "WHERE type='c2c' AND msg_id=$1 AND from_id=$2 AND to_id=$3 AND processed_at IS NULL"
        ") candidates ORDER BY priority LIMIT 1"
        ") target WHERE expire_at IS NULL OR expire_at > statement_timestamp()"
    >>,
    case query(Conn, Sql, [Target, Uid, Peer, Key]) of
        [#{<<"source_count">> := 1, <<"created_at">> := CreatedAt}] ->
            case created_at_to_ms(CreatedAt) of
                {ok, Ms} -> {ok, Ms};
                {error, _} = NoTime -> NoTime
            end;
        [_] ->
            {error, ambiguous_action_target};
        [] ->
            {error, not_found}
    end.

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
