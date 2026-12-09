-module(msg_journal_c2g_action_projection).
-moduledoc """
Project a committed C2G action (`message.c2g.action.v1`) from `c2gact:{gid}`
into PostgreSQL.

Two layers inside the SAME PG transaction as the checkpoint (at-least-once, so
every write here is idempotent on the deterministic event identity):

  1. **ledger** — every admitted action lands in `c2g_action_journal` with its
     envelope sequence, cutover epoch, actor, request id and target event id.
     This was the only layer before the PG30-C2G-ACTION-BUSINESS extension; it
     stays the audit trail and replay source.

  2. **business projection** — a `read` action advances the per-generation group
     read cursor (`workspace_group_read_cursor`) through exactly the SQL that
     `group_ds:mark_read/3` uses (`group_repo:mark_group_read_tx/4`), so the WAL
     lane and the legacy lane converge on one read model and one monotonic
     (`GREATEST`) cursor. Only the cursor position is carried by the event
     (admission keeps the last element of `payload.msg_ids`), which is what the
     monotonic cursor needs.

Cross-partition ordering (plan b: bounded retry, never a wedge). `c2gact:{gid}`
carries its own sequence, independent of the `c2g:{gid}` message partition, so a
read action can reach the projector before its target message row exists. The
case is observable: the cursor SQL joins `msg_c2g_timeline` on the target id, so
an unprojected target yields `{ok, []}` (nothing observed). The verdict then
compares the `c2g:{gid}` Journal partition head with this consumer's PG
checkpoint for the same partition:

  * `pending` (head > checkpoint) — a committed message event may still land and
    materialize the target: abort the batch (`c2g_action_target_pending`) so the
    projector's per-partition exponential backoff re-reads it. The abort rolls
    the whole batch back, ledger row included, so the retry replays a clean
    state.
  * `drained` (head =< checkpoint) — every committed message event of the group
    is already projected, so the absent target can never appear. Waiting would
    wedge the partition at a held checkpoint forever (the failure mode the C2C
    `act:` lane hit live during the 319 s acceptance window): WARN and advance.
  * undecidable (Journal unreachable, unexpected rows) degrades to `pending` —
    the verdict may only ever turn a retry into a skip, never the reverse.

  3. **revoke** — the same two writes the legacy lane performs in
     `msg_store_repo:persist_c2g_revoke_fact/7`: the `c2g_revoke_fact` control
     row (PK `group_id+original_msg_id`, UNIQUE `action_msg_id`, so replay is a
     no-op) and the body tombstone. The tombstone is applied to every table that
     may hold the body — `msg_c2g` (the hypertable the WAL message lane writes)
     and `msg_store` (the archived row the legacy lane tombstones) — because
     after cutover the body lives in `msg_c2g`, which the legacy statement never
     touched.

`edit` still writes the ledger only, and this is NOT an oversight: the client's
archive replay requires the edit row to carry `action = message_edit_ack` and,
per `msg_c2g_ds:project_offline_edit_payload/3`, a `conv_seq` that EQUALS the
edit fact's `accepted_seq`. That row lives in `msg_store` / `msg_store_staging`,
whose conversation sequence is the `msg_store_seq` counter, while this lane's
messages take `pg_high_water_seq + <c2g:{gid}> partition seq` — two allocators
over one space. Writing a `c2gact:` number into that column would collide with
the next message; allocating from `msg_store_seq` would collide whenever a
message follows. Assigning an action its conversation sequence is a Journal
change (a decision about the machine's sequence model, not a projection detail),
so the ledger row stays the audit trail and the business effect stays pending
rather than half-applied.
""".

-export([project/4, drain_decision/2, action_accepted_seq/1]).

-define(DEFAULT_CONSUMER_ID, <<"postgres-projector-v1">>).
-define(KIND_READ, <<"read">>).
-define(KIND_REVOKE, <<"revoke">>).

-spec project(pid(), binary(), pos_integer(), map()) -> ok.
project(Conn, Partition, Seq, #{
    event_type := <<"message.c2g.action.v1">>,
    schema_version := 1,
    event_id := Id,
    idempotency_key := Id,
    producer_id := Producer,
    payload := Payload
}) ->
    case decode(Partition, Id, Producer, Payload) of
        {ok, Action} ->
            ok = insert_ledger(Conn, [
                maps:get(group, Action),
                Seq,
                Id,
                maps:get(epoch, Action),
                maps:get(actor, Action),
                maps:get(request_id, Action),
                maps:get(target_event_id, Action),
                maps:get(kind, Action),
                Payload
            ]),
            apply_business(Conn, Partition, Seq, Action);
        error ->
            elib_pg:abort({rollback, invalid_group_action_event})
    end;
project(_, _, _, _) ->
    elib_pg:abort({rollback, invalid_group_action_event}).

%% ===================================================================
%% Business projection
%% ===================================================================

apply_business(Conn, Partition, Seq, #{kind := ?KIND_READ} = Action) ->
    Group = maps:get(group, Action),
    Actor = maps:get(actor, Action),
    Target = maps:get(target_msg_id, Action),
    case group_repo:mark_group_read_tx(Conn, Actor, Group, [Target]) of
        {ok, [#{<<"read_seq">> := _} | _]} ->
            %% Cursor advanced (GREATEST keeps it monotonic on replay).
            ok;
        {ok, []} ->
            %% No timeline row observed for this target: the message lane may
            %% still project it, or it never will.
            case target_landing_verdict(Conn, Group) of
                drained ->
                    ok = logger:warning(
                        "[msg_journal_c2g_action_projection] read cursor not advanced "
                        "partition=~ts seq=~p group=~p actor=~p target=~ts "
                        "reason=target_not_found_drained "
                        "(c2g message partition drained; target can never land)",
                        [Partition, Seq, Group, Actor, Target]
                    ),
                    ok;
                pending ->
                    elib_pg:abort({rollback, {c2g_action_target_pending, Target}})
            end;
        {error, Reason} ->
            elib_pg:abort({rollback, {c2g_read_projection_failed, Reason}})
    end;
apply_business(Conn, Partition, Seq, #{kind := ?KIND_REVOKE} = Action) ->
    revoke(Conn, Partition, Seq, Action);
apply_business(_Conn, _Partition, _Seq, _Action) ->
    %% edit: ledger only, see the moduledoc. Never aborts — a business layer
    %% that cannot be applied faithfully must not wedge the action lane.
    ok.

%% ===================================================================
%% Revoke projection (facts + tombstone, legacy parity)
%% ===================================================================

%% The machine only admits a revoke whose target carries trusted WAL metadata
%% (`group_action_target/6` answers `group_action_target_unavailable`
%% otherwise), so the target is always a message this lane projected and always
%% has a recipient snapshot — the snapshot is the single row that yields both
%% the authorship check and the conversation position.
revoke(Conn, Partition, Seq, #{
    group := Group,
    actor := Actor,
    request_id := ActionMsgId,
    target_msg_id := Target
}) ->
    case target_snapshot(Conn, Group, Actor, Target) of
        {ok, TargetSeq} ->
            ok = insert_revoke_fact(
                Conn, Group, Target, ActionMsgId, Actor, action_accepted_seq(TargetSeq)
            ),
            ok = tombstone(Conn, Group, Target);
        {error, not_found} ->
            case target_landing_verdict(Conn, Group) of
                drained ->
                    ok = logger:warning(
                        "[msg_journal_c2g_action_projection] revoke not projected "
                        "partition=~ts seq=~p group=~p actor=~p target=~ts "
                        "reason=target_not_found_drained",
                        [Partition, Seq, Group, Actor, Target]
                    ),
                    ok;
                pending ->
                    elib_pg:abort({rollback, {c2g_action_target_pending, Target}})
            end;
        {error, author_mismatch} ->
            %% The machine proves actor == producer before it appends, so this is
            %% a model violation rather than a race. Keep the lane moving (the
            %% ledger row stays as the audit trail) but never write the fact.
            ok = logger:warning(
                "[msg_journal_c2g_action_projection] revoke refused "
                "partition=~ts seq=~p group=~p actor=~p target=~ts "
                "reason=actor_denied",
                [Partition, Seq, Group, Actor, Target]
            ),
            ok;
        {error, Reason} ->
            elib_pg:abort({rollback, {c2g_revoke_projection_failed, Reason}})
    end.

target_snapshot(Conn, Group, Actor, Target) ->
    Sql =
        <<"SELECT conv_seq, from_id, to_gid FROM public.msg_c2g_recipient_snapshot ",
            "WHERE msg_id=$1 LIMIT 1">>,
    case query(Conn, Sql, [Target]) of
        [#{<<"conv_seq">> := Seq} = Row] when is_integer(Seq), Seq > 0 ->
            case
                {maps:get(<<"to_gid">>, Row, undefined), maps:get(<<"from_id">>, Row, undefined)}
            of
                {Group, Actor} -> {ok, Seq};
                _ -> {error, author_mismatch}
            end;
        [] ->
            {error, not_found};
        _ ->
            {error, invalid_target_snapshot}
    end.

%% The fact's `accepted_seq` is a lower bound witness of "accepted after the
%% target": both read-model predicates compare `original.conv_seq <
%% accepted_seq`, and the machine refuses any action whose target has not been
%% committed yet, so target + 1 is the minimal faithful value. (Unlike an edit,
%% nothing requires a revoke fact's `accepted_seq` to equal a row's `conv_seq`.)
-spec action_accepted_seq(pos_integer()) -> pos_integer().
action_accepted_seq(TargetSeq) when is_integer(TargetSeq), TargetSeq >= 1 ->
    TargetSeq + 1.

insert_revoke_fact(Conn, Group, Original, ActionMsgId, Actor, AcceptedSeq) ->
    Sql =
        <<"INSERT INTO public.c2g_revoke_fact ",
            "(group_id,original_msg_id,action_msg_id,actor_uid,accepted_seq) ",
            "VALUES ($1,$2,$3,$4,$5) ON CONFLICT (group_id,original_msg_id) DO NOTHING">>,
    case elib_pg:execute(Conn, Sql, [Group, Original, ActionMsgId, Actor, AcceptedSeq]) of
        {ok, _} -> ok;
        {error, Reason} -> elib_pg:abort({rollback, {revoke_fact_failed, Reason}})
    end.

%% Legacy tombstones only `msg_store`; after cutover the body lives in the
%% `msg_c2g` hypertable that the WAL message lane writes, so both are rewritten
%% (idempotent: same payload, and `server_ts` only moves forward on display).
tombstone(Conn, Group, Target) ->
    Payload =
        jsone:encode(
            #{
                <<"action">> => <<"message_revoke_ack">>,
                <<"original_msg_id">> => Target,
                <<"content">> => <<>>
            },
            [native_utf8]
        ),
    ok = exec_tombstone(
        Conn,
        <<"UPDATE public.msg_c2g SET payload=$1::jsonb,server_ts=clock_timestamp() ",
            "WHERE to_id=$2 AND msg_id=$3">>,
        [Payload, Group, Target]
    ),
    ok = exec_tombstone(
        Conn,
        <<"UPDATE public.msg_store SET payload=$1::jsonb,server_ts=clock_timestamp() ",
            "WHERE chat_type='c2g' AND group_id=$2 AND msg_id=$3">>,
        [Payload, Group, Target]
    ).

exec_tombstone(Conn, Sql, Params) ->
    case elib_pg:execute(Conn, Sql, Params) of
        {ok, _} -> ok;
        {error, Reason} -> elib_pg:abort({rollback, {revoke_tombstone_failed, Reason}})
    end.

%% ===================================================================
%% Journal-drain verdict (same shape as the C2C act: lane wedge fix)
%% ===================================================================

%% head <= checkpoint means every committed message event of the group is
%% already projected, so the absent target can never appear. Anything
%% undecidable degrades to `pending` (retry), never to the skip.
-spec target_landing_verdict(pid(), integer()) -> drained | pending.
target_landing_verdict(Conn, Group) when is_integer(Group), Group > 0 ->
    MessagePartition = <<"c2g:", (integer_to_binary(Group))/binary>>,
    case {journal_partition_head(MessagePartition), checkpoint_seq(Conn, MessagePartition)} of
        {{ok, Head}, {ok, Ckpt}} -> drain_decision(Head, Ckpt);
        _ -> pending
    end;
target_landing_verdict(_Conn, _Group) ->
    pending.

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
    %% The raw ra return is a 3-tuple {ok, {ClusterMeta, [{Partition, HighSeq}]},
    %% Leader}; tolerate every wrapper arity so the verdict never degrades on
    %% shape alone.
    try imboy_journal:list_partitions() of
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
            %% appended (or it was reclaimed after projection) — nothing is in
            %% flight, head 0 is drained against any checkpoint.
            {ok, 0}
    end.

%% Non-locking read: a snapshot lagging a concurrent checkpoint advance reads
%% LOWER, which degrades toward `pending` — the safe direction.
checkpoint_seq(Conn, Partition) ->
    Sql =
        <<"SELECT last_partition_seq FROM public.msg_journal_projector_checkpoint ",
            "WHERE consumer_id=$1 AND partition_key=$2">>,
    case query(Conn, Sql, [consumer_id(), Partition]) of
        [#{<<"last_partition_seq">> := Seq}] when is_integer(Seq), Seq >= 0 ->
            {ok, Seq};
        [] ->
            {ok, 0};
        _ ->
            {error, invalid_projector_checkpoint}
    end.

consumer_id() ->
    case application:get_env(imboy, projector_consumer_id, ?DEFAULT_CONSUMER_ID) of
        Id when is_binary(Id), byte_size(Id) > 0 -> Id;
        _ -> ?DEFAULT_CONSUMER_ID
    end.

%% ===================================================================
%% Ledger
%% ===================================================================

insert_ledger(Conn, Params) ->
    Sql =
        <<"INSERT INTO public.c2g_action_journal ",
            "(group_id,partition_seq,event_id,cutover_epoch,actor_id,request_id,target_event_id,action_kind,action_payload) ",
            "VALUES ($1,$2,$3,$4,$5,$6,$7,$8,$9) ",
            "ON CONFLICT (group_id,partition_seq) DO NOTHING">>,
    case elib_pg:execute(Conn, Sql, Params) of
        {ok, 1} -> ok;
        %% Already ledgered at this position (idempotent replay).
        {ok, 0} -> ok;
        {error, Reason} -> elib_pg:abort({rollback, Reason})
    end.

%% ===================================================================
%% Decoding
%% ===================================================================

decode(Partition, Id, Producer, Payload) when is_binary(Payload), byte_size(Payload) =< 66560 ->
    try binary_to_term(Payload, [safe, used]) of
        {
            {Group, Epoch, Actor, #{kind := Kind, id := RequestId, target := Target} = Request},
            Used
        } when
            Used =:= byte_size(Payload),
            (Kind =:= read orelse Kind =:= edit orelse Kind =:= revoke)
        ->
            case imboy_journal_group_auth:action_event(Group, Epoch, Request, #{actor => Actor}) of
                {ok, #{
                    partition_key := Partition,
                    event_id := Id,
                    producer_id := Producer,
                    payload := Payload
                }} ->
                    {ok, #{
                        group => Group,
                        epoch => Epoch,
                        actor => Actor,
                        request_id => RequestId,
                        kind => atom_to_binary(Kind, utf8),
                        target_event_id => Target,
                        target_msg_id => maps:get(target_msg_id, Request, <<>>)
                    }};
                _ ->
                    error
            end;
        _ ->
            error
    catch
        error:badarg -> error
    end;
decode(_, _, _, _) ->
    error.

%% ===================================================================
%% PG helpers
%% ===================================================================

query(Conn, Sql, Params) ->
    case elib_pg:query(Conn, Sql, Params) of
        {ok, Rows} -> Rows;
        {error, Reason} -> elib_pg:abort({rollback, Reason})
    end.
