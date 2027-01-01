-module(msg_journal_c2c_projector_callback).
-moduledoc """
C2C Journal projection callback.

All staging writes and the PG-side contiguous checkpoint are committed in one
PostgreSQL transaction. The Journal checkpoint is advanced by msg_journal_projector
only after this callback returns ok.

M08 event-type routing: `c2c:` partitions keep the message staging projection
(fail-closed on corruption); `devack:{uid}:{did}` partitions fold
`sync.device_ack.v1` events into public.device_sync_cursor with a monotonic
CAS UPSERT. Decode failures on the devack lane are isolated (WARN + skip) and
never halt the message projection lane sharing this consumer.
The `c2cack:` lane projects exact per-device receipts in the checkpoint
transaction. A malformed receipt aborts the batch.
PG30-ACTIONS-24H: `act:{uid}:{peer}` partitions (message.c2c.action.v1)
dispatch to msg_journal_c2c_action_projection, which folds read/ack actions
into the existing PG read models (idempotent DS replay) with the same
WARN+skip isolation for undecodable events.
""".
-export([project_batch/3, project_owned/4, check_legacy_prefix/3, set_batch_deadline/2]).

-spec project_batch(binary(), binary(), [map()]) -> ok | {error, term()}.
project_batch(ConsumerId, Partition, Events) when
    is_binary(ConsumerId),
    byte_size(ConsumerId) > 0,
    is_binary(Partition),
    byte_size(Partition) > 0,
    is_list(Events),
    Events =/= []
->
    dispatch(ConsumerId, Partition, Events, legacy);
project_batch(_ConsumerId, _Partition, []) ->
    ok;
project_batch(_, _, _) ->
    {error, invalid_projector_batch}.

%% Independent primary read before projection and again after commit. The
%% observation is never forwarded as authorization or as a Ra proof.
check_legacy_prefix(Consumer, Partition, Minimum) ->
    Sql = <<
        "SELECT phase, committed_p, generation, lease_valid "
        "FROM public.fn_msg_journal_owner_status($1::text,$2::text)"
    >>,
    try elib_pg:query(Sql, [Consumer, Partition]) of
        {ok, [
            #{
                <<"phase">> := <<"UNREGISTERED">>,
                <<"committed_p">> := P,
                <<"generation">> := 0,
                <<"lease_valid">> := false
            }
        ]} when
            is_integer(P), P >= Minimum
        ->
            ok;
        {ok, [#{<<"committed_p">> := P}]} when is_integer(P), P < Minimum ->
            {error, pg_prefix_behind};
        {ok, [#{<<"generation">> := G}]} when is_integer(G), G > 0 ->
            {error, projection_owner_required};
        _ ->
            {error, projection_authority_unavailable}
    catch
        _:_ -> {error, projection_authority_unavailable}
    end.

%% One committed position per admission. This PG transaction result cannot
%% authorize a Journal checkpoint.
project_owned(
    Consumer,
    Partition,
    #{partition_key := Partition, partition_seq := Seq, event_id := EventId} = Event,
    #{
        instance := Instance,
        epoch := Epoch,
        handoff := Handoff,
        capability := Cap,
        authority := {{D, T, L} = Domain, <<_:256>>}
    }
) when
    is_binary(Consumer),
    byte_size(Consumer) > 0,
    is_binary(Partition),
    byte_size(Partition) > 0,
    is_integer(Seq),
    Seq > 0,
    Seq < 1 bsl 63,
    is_binary(Instance),
    byte_size(Instance) > 0,
    is_integer(Epoch),
    Epoch > 0,
    Epoch < 1 bsl 63,
    is_binary(Handoff),
    byte_size(Handoff) > 0,
    is_binary(D),
    byte_size(D) > 0,
    is_binary(T),
    byte_size(T) > 0,
    is_binary(L),
    byte_size(L) > 0,
    is_binary(Cap),
    byte_size(Cap) >= 32
->
    case
        is_binary(EventId) andalso byte_size(EventId) >= 1 andalso byte_size(EventId) =< 1024 andalso
            binary:match(EventId, <<0>>) =:= nomatch andalso
            unicode:characters_to_binary(EventId) =:= EventId
    of
        true ->
            dispatch(
                Consumer, Partition, [Event], {Instance, Epoch, Handoff, Seq, Cap, EventId, Domain}
            );
        false ->
            {error, invalid_projection_authority}
    end;
project_owned(_, _, _, _) ->
    {error, invalid_projection_authority}.

dispatch(ConsumerId, Partition, Events, Auth) ->
    case Partition of
        <<"c2g:", _/binary>> ->
            project_ordered_batch(
                Auth,
                ConsumerId,
                Partition,
                Events,
                fun msg_journal_c2g_projection:project/4
            );
        <<"c2cack:", _/binary>> ->
            project_ordered_batch(
                Auth,
                ConsumerId,
                Partition,
                Events,
                fun msg_journal_c2c_device_receipt:project/4
            );
        <<"fenced:", _/binary>> ->
            project_ordered_batch(
                Auth,
                ConsumerId,
                Partition,
                Events,
                fun project_fenced_event/4
            );
        <<"s2cnotice:", _/binary>> ->
            project_ordered_batch(
                Auth,
                ConsumerId,
                Partition,
                Events,
                fun msg_journal_s2c_notice_projection:project/4
            );
        <<"s2cack:", _/binary>> ->
            project_ordered_batch(
                Auth,
                ConsumerId,
                Partition,
                Events,
                fun msg_journal_s2c_device_receipt:project/4,
                reapply
            );
        <<"csack:", _/binary>> ->
            project_ordered_batch(
                Auth,
                ConsumerId,
                Partition,
                Events,
                fun msg_journal_cs_device_ack_projection:project/4
            );
        <<"c2gack:", _/binary>> ->
            project_ordered_batch(
                Auth,
                ConsumerId,
                Partition,
                Events,
                fun msg_journal_c2g_device_receipt:project/4
            );
        <<"c2gact:", _/binary>> ->
            project_ordered_batch(
                Auth,
                ConsumerId,
                Partition,
                Events,
                fun msg_journal_c2g_action_projection:project/4
            );
        <<"c2gctl:", _/binary>> ->
            project_group_control_runs(Auth, ConsumerId, Partition, Events);
        %% PG30-ACTIONS-24H（freeze v1 §6 统一）：act:{uid}:{peer} 分区承载
        %% read/ack（T-B）与 revoke/edit（T-C）两类动作事件——统一折叠入口
        %% msg_journal_c2c_action_projection 内部按 decode 回落分派
        %% （read/ack 直落读模型；revoke/edit 短事务走
        %% msg_journal_c2c_action_revoke_edit_projection:apply_event_tx/4）。
        <<"c2cmut:", _/binary>> ->
            project_ordered_batch(
                Auth,
                ConsumerId,
                Partition,
                Events,
                fun(Conn, P, Seq, Event) ->
                    msg_journal_c2c_action_revoke_edit_projection:apply_guarded_event_tx(
                        ConsumerId, Conn, P, Seq, Event
                    )
                end
            );
        <<"act:", _/binary>> when Auth =/= legacy ->
            project_ordered_batch(
                Auth,
                ConsumerId,
                Partition,
                Events,
                fun(Conn, P, Seq, Event) ->
                    msg_journal_c2c_action_projection:apply_owned_tx(
                        Conn, ConsumerId, P, Seq, Event
                    )
                end
            );
        <<"act:", _/binary>> ->
            msg_journal_c2c_action_projection:project_batch(
                ConsumerId, Partition, Events
            );
        %% PG30-S2C-DELETE：受控删除意图在投影事务内删掉业务行并写入历史
        %% 读模型墓碑（msg_s2c_delete_tombstone），与 checkpoint 同批提交——
        %% 批次确认前被删的行必须已经不存在，且历史读取不再看到它。
        %% 必须走 msg_s2c_delete_projection：它先校验 Ra 受控删除回执与事件
        %% 指纹，再用 source_ready_tx 解析源会话序号、apply_tx 写墓碑并做
        %% 正式删除；只删 legacy msg_c2c 的旧路径会让 journal 落点(msg_store)
        %% 的正文继续可见（2026-12-10 停库验收 P0）。
        <<"s2cdel:", _/binary>> ->
            project_ordered_batch(
                Auth,
                ConsumerId,
                Partition,
                Events,
                fun(Conn, P, Seq, Event) ->
                    msg_s2c_delete_projection:project(Conn, ConsumerId, P, Seq, Event)
                end
            );
        _ ->
            case is_devack_partition(Partition) of
                true -> project_devack_batch(Auth, ConsumerId, Partition, Events);
                false -> project_c2c_batch(Auth, ConsumerId, Partition, Events)
            end
    end.

project_fenced_event(Conn, Partition, Seq, Event) ->
    case msg_journal_cs_accepted_event:is_payload(maps:get(payload, Event, undefined)) of
        true -> msg_journal_cs_projection:project(Conn, Partition, Seq, Event);
        false -> msg_journal_channel_projection:project(Conn, Partition, Seq, Event)
    end.

%% M08 / C-04 方案A §5 分型路由：`message.c2c.accepted` → 既有消息投影路径；
%% `sync.device_ack.v1` → device_sync_cursor CAS UPSERT（同一 PG 事务）。
%% 未登记分区隔离要求：devack 事件 decode 失败 → WARN+skip 计数，绝不 halt
%% 消息投影；c2c 分区内事件损坏仍走既有 fail-closed halt 语义（F-M09-02）。
project_c2c_batch(Auth, ConsumerId, Partition, Events) ->
    Deadline = erlang:monotonic_time(millisecond) + msg_journal_projector:timeout_ms(),
    tx_result(
        elib_pg:with_tx(fun(Conn) ->
            set_batch_deadline(Conn, Deadline - erlang:monotonic_time(millisecond)),
            LastCommitted = admit(Conn, ConsumerId, Partition, Auth),
            {LastProjected, _Mapping} = project_events(
                Conn, Partition, Events, LastCommitted, undefined
            ),
            update_checkpoint(Conn, ConsumerId, Partition, LastProjected),
            ok
        end)
    ).

%% A mixed page keeps one ordered checkpoint. The role connection owns only
%% its run and checkpoint transaction; other controls keep their existing ACL.
project_group_control_runs(_, _, _, []) ->
    ok;
project_group_control_runs(Auth, Consumer, Partition, [First | _] = Events) ->
    Role = is_group_role_event(First),
    {Run, Rest} = lists:splitwith(fun(Event) -> is_group_role_event(Event) =:= Role end, Events),
    Tx =
        case Role of
            true -> fun elib_pg_journal_role:with_journal_role_projection_tx/1;
            false -> fun elib_pg:with_tx/1
        end,
    case
        project_ordered_batch(
            Auth,
            Consumer,
            Partition,
            Run,
            fun msg_journal_c2g_control_projection:project/4,
            skip,
            Tx
        )
    of
        ok -> project_group_control_runs(Auth, Consumer, Partition, Rest);
        {error, _} = Error -> Error
    end.

is_group_role_event(#{event_type := <<"group.encryption.enabled">>}) -> true;
is_group_role_event(#{event_type := <<"group.member.role.changed">>}) -> true;
is_group_role_event(#{event_type := <<"group.member.system.batch.v1">>}) -> true;
is_group_role_event(#{event_type := <<"group.member.system.item.v1">>}) -> true;
is_group_role_event(_) -> false.

project_ordered_batch(Auth, ConsumerId, Partition, Events, Project) ->
    project_ordered_batch(Auth, ConsumerId, Partition, Events, Project, skip).

project_ordered_batch(Auth, ConsumerId, Partition, Events, Project, Replay) ->
    project_ordered_batch(
        Auth, ConsumerId, Partition, Events, Project, Replay, fun elib_pg:with_tx/1
    ).

project_ordered_batch(Auth, ConsumerId, Partition, Events, Project, Replay, Tx) ->
    Deadline = erlang:monotonic_time(millisecond) + msg_journal_projector:timeout_ms(),
    tx_result(
        Tx(fun(Conn) ->
            set_batch_deadline(Conn, Deadline - erlang:monotonic_time(millisecond)),
            Last = admit(Conn, ConsumerId, Partition, Auth),
            LastProjected = lists:foldl(
                fun(Event, Previous) ->
                    Seq = validate_event_position(Event, Partition),
                    case Seq of
                        _ when Seq =< Previous, Replay =:= reapply ->
                            %% A position alone cannot prove this exact receipt exists.
                            %% This callback verifies Ra provenance and UPSERTs idempotently.
                            ok = Project(Conn, Partition, Seq, Event),
                            Previous;
                        _ when Seq =< Previous -> Previous;
                        _ when Seq =:= Previous + 1 ->
                            ok = Project(Conn, Partition, Seq, Event),
                            Seq;
                        _ ->
                            elib_pg:abort({rollback, {pg_projector_sequence_gap, Previous, Seq}})
                    end
                end,
                Last,
                Events
            ),
            update_checkpoint(Conn, ConsumerId, Partition, LastProjected),
            ok
        end)
    ).

%% Device ACK cursor projection: one CAS UPSERT per event, checkpoint written
%% in the same transaction with the existing (consumer, devack partition) key.
%% The device cursor table is NOT a checkpoint (ADR-4 / C-02): this branch only
%% folds the devack event stream into it deterministically. Decode failures are
%% isolated (WARN + skip + advance) so a corrupt ack event can never stop the
%% message projection lane sharing this consumer loop.
project_devack_batch(Auth, ConsumerId, Partition, Events) ->
    Deadline = erlang:monotonic_time(millisecond) + msg_journal_projector:timeout_ms(),
    tx_result(
        elib_pg:with_tx(fun(Conn) ->
            set_batch_deadline(Conn, Deadline - erlang:monotonic_time(millisecond)),
            LastCommitted = admit(Conn, ConsumerId, Partition, Auth),
            LastProjected = project_devack_events(Conn, Partition, Events, LastCommitted, Auth),
            update_checkpoint(Conn, ConsumerId, Partition, LastProjected),
            ok
        end)
    ).

is_devack_partition(<<"devack:", _/binary>>) -> true;
is_devack_partition(_) -> false.

%% Shared position guard for both projector lanes (c2c / devack): the event
%% must belong to the partition being projected and carry a positive
%% integer journal seq. Returns the validated JournalSeq; aborts otherwise.
validate_event_position(Event, Partition) ->
    EventPartition = maps:get(partition_key, Event, undefined),
    JournalSeq = maps:get(partition_seq, Event, undefined),
    case EventPartition =:= Partition andalso is_integer(JournalSeq) andalso JournalSeq > 0 of
        false -> elib_pg:abort({rollback, invalid_journal_event_position});
        true -> ok
    end,
    JournalSeq.

%% Deterministic fold over the devack partition: the final cursor state depends
%% only on the event set (CAS guard makes re-application a 0-row no-op), so a
%% replay from a zeroed checkpoint rebuilds the same table contents.
project_devack_events(_Conn, _Partition, [], LastSeq, _) ->
    LastSeq;
project_devack_events(Conn, Partition, [Event | Rest], LastSeq, Auth) when is_map(Event) ->
    JournalSeq = validate_event_position(Event, Partition),
    case JournalSeq > LastSeq + 1 of
        true -> elib_pg:abort({rollback, {pg_projector_sequence_gap, LastSeq, JournalSeq}});
        false -> ok
    end,
    case msg_journal_device_ack:decode_event(maps:get(payload, Event, undefined)) of
        {ok, Ack} ->
            validate_owned_ack(Auth, Partition, Ack),
            upsert_device_cursor(Conn, Ack),
            project_devack_events(Conn, Partition, Rest, JournalSeq, Auth);
        {error, Reason} when Auth =/= legacy ->
            elib_pg:abort({rollback, Reason});
        {error, Reason} ->
            %% 分型隔离（冻结稿 §5）：坏 ack 事件不回滚、不 halt——留痕后跳过，
            %% checkpoint 照常推进越过该位（否则同一页会永久重放失败）。
            ok = logger:warning(
                "[msg_journal_c2c_projector_callback] skip undecodable devack event "
                "partition=~ts seq=~p reason=~p",
                [Partition, JournalSeq, Reason]
            ),
            project_devack_events(Conn, Partition, Rest, JournalSeq, Auth)
    end;
project_devack_events(_Conn, _Partition, [_ | _], _LastSeq, _) ->
    elib_pg:abort({rollback, invalid_journal_event}).

%% A managed decision must identify the device and cursor actually written.
validate_owned_ack(legacy, _, _) ->
    ok;
validate_owned_ack(
    {_, _, _, _, _, Id, _},
    Partition,
    #{
        <<"uid">> := Uid,
        <<"did">> := Did,
        <<"partition_key">> := Key,
        <<"applied_seq">> := Seq
    }
) ->
    case
        msg_journal_device_ack:devack_partition_key(Uid, Did) =:= Partition andalso
            msg_journal_device_ack:devack_event_id(Uid, Did, Key, Seq) =:= Id
    of
        true -> ok;
        false -> elib_pg:abort({rollback, devack_identity_mismatch})
    end.

%% Frozen CAS UPSERT (C-04 方案A §5): monotonic guard `acked_seq < applied_seq`
%% in the WHERE clause makes replayed/stale ack events 0-row no-ops.
%% NOTE: the frozen snippet wrote `WHERE ... < EXCLUDED.applied_seq`, but the
%% proposed row carries the column `acked_seq` (no `applied_seq` column exists),
%% so the guard is bound as a statement parameter with identical semantics.
upsert_device_cursor(Conn, Ack) ->
    Sql =
        <<"INSERT INTO public.device_sync_cursor ",
            "(env,uid,did,partition_key,acked_seq,last_event_id,protocol_version) ",
            "VALUES ($1,$2,$3,$4,$5,$6,$7) ", "ON CONFLICT (env,uid,did,partition_key) DO UPDATE ",
            "SET acked_seq=EXCLUDED.acked_seq, last_event_id=EXCLUDED.last_event_id, ",
            "protocol_version=EXCLUDED.protocol_version, updated_at=clock_timestamp() ",
            "WHERE device_sync_cursor.acked_seq < $8">>,
    case
        elib_pg:execute(Conn, Sql, [
            maps:get(<<"env">>, Ack),
            maps:get(<<"uid">>, Ack),
            maps:get(<<"did">>, Ack),
            maps:get(<<"partition_key">>, Ack),
            maps:get(<<"applied_seq">>, Ack),
            maps:get(<<"last_event_id">>, Ack),
            maps:get(<<"protocol_version">>, Ack),
            maps:get(<<"applied_seq">>, Ack)
        ])
    of
        {ok, _RowCount} -> ok;
        {error, Reason} -> elib_pg:abort({rollback, {device_cursor_projection_failed, Reason}})
    end.

%% A lock waiter can normally roll back on the same pool member. PostgreSQL's
%% transaction timeout also bounds a whole batch of otherwise short statements.
%% Both settings are transaction-local and preserve stricter database settings.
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

admit(Conn, Consumer, Partition, legacy) ->
    ensure_checkpoint(Conn, Consumer, Partition),
    lock_checkpoint(Conn, Consumer, Partition);
admit(Conn, Consumer, Partition, {Instance, Epoch, Handoff, Seq, Cap, EventId, {D, T, L}}) ->
    %% Avoid elib_pg query tracing of the capability. Never propagate driver
    %% errors containing bound parameters to projector status or logs.
    Sql = <<
        "SELECT public.fn_msg_journal_owner_admit("
        "$1::text,$2::text,$3::text,$4::bigint,$5::text,$6::bigint,$7::bigint,$8::text,$9::text,"
        "$10::text,$11::text,$12::text)"
    >>,
    Previous = Seq - 1,
    Args = [Consumer, Partition, Instance, Epoch, Handoff, Previous, Seq, Cap, EventId, D, T, L],
    Result =
        try
            epgsql:equery(Conn, Sql, Args)
        catch
            _:_ -> unavailable
        end,
    case Result of
        {ok, _, [{Previous}]} -> Previous;
        _ -> elib_pg:abort({rollback, projection_admission_failed})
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

project_events(_Conn, _Partition, [], LastSeq, Mapping) ->
    {LastSeq, Mapping};
project_events(Conn, Partition, [Event | Rest], LastSeq, Mapping0) when is_map(Event) ->
    JournalSeq = validate_event_position(Event, Partition),
    case msg_journal_c2c_event:decode(maps:get(payload, Event, undefined)) of
        {ok, Payload} ->
            ok = verify_enterprise_admission(Event, Payload),
            case
                msg_archive_repo:conv_key(
                    <<"c2c">>,
                    maps:get(<<"from_id">>, Payload),
                    maps:get(<<"to_id">>, Payload)
                )
            of
                Partition -> ok;
                _ -> elib_pg:abort({rollback, c2c_event_conversation_mismatch})
            end,
            Mapping =
                case Mapping0 of
                    undefined -> load_active_mapping(Conn, Partition);
                    Existing -> Existing
                end,
            ConvStart = maps:get(<<"conv_start_seq">>, Mapping),
            JournalStart = maps:get(<<"journal_start_seq">>, Mapping),
            {ok, ConvSeq} =
                case
                    msg_journal_c2c_sequence:map(
                        JournalSeq, JournalStart, ConvStart
                    )
                of
                    {ok, Value} -> {ok, Value};
                    {error, Reason} -> elib_pg:abort({rollback, Reason})
                end,
            case JournalSeq =< LastSeq of
                true ->
                    verify_existing_projection(Conn, Payload, ConvSeq),
                    project_events(Conn, Partition, Rest, LastSeq, Mapping);
                false when JournalSeq =:= LastSeq + 1 ->
                    project_one(Conn, Payload, ConvSeq),
                    project_events(Conn, Partition, Rest, JournalSeq, Mapping);
                false ->
                    elib_pg:abort({rollback, {pg_projector_sequence_gap, LastSeq, JournalSeq}})
            end;
        {error, Reason} ->
            elib_pg:abort({rollback, {invalid_c2c_event_payload, Reason}})
    end;
project_events(_Conn, _Partition, [_ | _], _LastSeq, _Mapping) ->
    elib_pg:abort({rollback, invalid_journal_event}).

verify_enterprise_admission(#{enterprise_admitted := true}, _) ->
    ok;
verify_enterprise_admission(_, #{<<"enterprise_attribution">> := _}) ->
    elib_pg:abort({rollback, untrusted_enterprise_attribution});
verify_enterprise_admission(_, _) ->
    ok.

load_active_mapping(Conn, Partition) ->
    Sql =
        <<"SELECT journal_start_seq,conv_start_seq,cutover_epoch ",
            "FROM public.msg_journal_c2c_cutover ",
            "WHERE partition_key=$1 AND state='active' FOR SHARE">>,
    case query(Conn, Sql, [Partition]) of
        [
            #{
                <<"journal_start_seq">> := JStart,
                <<"conv_start_seq">> := CStart,
                <<"cutover_epoch">> := Epoch
            }
        ] when
            is_integer(JStart),
            JStart > 0,
            is_integer(CStart),
            CStart > 0,
            is_integer(Epoch),
            Epoch > 0
        ->
            #{
                <<"journal_start_seq">> => JStart,
                <<"conv_start_seq">> => CStart,
                <<"cutover_epoch">> => Epoch
            };
        [] ->
            elib_pg:abort({rollback, no_active_cutover});
        Other ->
            elib_pg:abort({rollback, {invalid_active_cutover, Other}})
    end.

project_one(Conn, Payload, ConvSeq) ->
    MsgId = maps:get(<<"msg_id">>, Payload),
    case find_existing(Conn, MsgId) of
        [] ->
            ok = insert_staging(Conn, Payload, ConvSeq),
            project_enterprise_origin(Conn, Payload, insert);
        Rows ->
            %% An existing formal/archive row cannot prove the submitted action.
            %% Before this sequence has a PG checkpoint, require staging evidence.
            case lists:any(fun(Row) -> maps:get(<<"is_staging">>, Row) end, Rows) of
                true ->
                    ok = verify_identity_rows(Rows, Payload, ConvSeq),
                    project_enterprise_origin(Conn, Payload, verify);
                false ->
                    elib_pg:abort({rollback, {c2c_projection_identity_unproven, MsgId}})
            end
    end.

verify_existing_projection(Conn, Payload, ConvSeq) ->
    MsgId = maps:get(<<"msg_id">>, Payload),
    case find_existing(Conn, MsgId) of
        [] ->
            elib_pg:abort({rollback, {pg_checkpoint_ahead_of_projection, MsgId, ConvSeq}});
        Rows ->
            ok = verify_identity_rows(Rows, Payload, ConvSeq),
            project_enterprise_origin(Conn, Payload, verify)
    end.

project_enterprise_origin(Conn, Payload, Mode) ->
    case enterprise_message_origin_repo:project_c2c_tx(Conn, Payload, Mode) of
        ok -> ok;
        {error, Reason} -> elib_pg:abort({rollback, {enterprise_origin_projection_failed, Reason}})
    end.

find_existing(Conn, MsgId) ->
    Sql =
        <<"SELECT true AS is_staging,id,from_id,to_id,conv_seq,msg_type,action,payload::text AS payload,",
            "e2ee::text AS e2ee,sender_did,conversation_kind,conversation_id FROM public.msg_store_staging ",
            "WHERE type='c2c' AND msg_id=$1 ",
            "UNION ALL SELECT false,id,from_id,to_id,conv_seq,msg_type,NULL::varchar,payload::text AS payload,",
            "e2ee::text AS e2ee,sender_did,conversation_kind,conversation_id FROM public.msg_c2c WHERE msg_id=$1 ",
            "UNION ALL SELECT false,id,from_id,to_id,conv_seq,msg_type,NULL::varchar,payload::text AS payload,",
            "e2ee::text AS e2ee,sender_did,conversation_kind,conversation_id FROM public.msg_store ",
            "WHERE chat_type='c2c' AND msg_id=$1">>,
    query(Conn, Sql, [MsgId]).

verify_identity_rows(Rows, Payload, ConvSeq) ->
    %% G-3（M06-B 修复）：期望侧必须先过 jsonb_value —— 与 insert_staging 的
    %% 存储归一化同形（JSON 数字形密文如 <<"1e00">> 入库为 JSON 字符串），
    %% 再 json_term 回读比对。此前期望侧直接 json_term 二次解析，<<"1e00">>
    %% 被解析为数字 1.0，与存储的不透明字符串形态失配 → 误报
    %% c2c_projection_identity_conflict（worker_pg 套件预存失败实证）。
    ExpectedPayload = json_term(jsonb_value(maps:get(<<"payload_json">>, Payload))),
    ExpectedE2EE = json_term(jsonb_value(maps:get(<<"e2ee">>, Payload, null))),
    ExpectedFrom = maps:get(<<"from_id">>, Payload),
    ExpectedTo = maps:get(<<"to_id">>, Payload),
    ExpectedType = maps:get(<<"msg_type">>, Payload),
    ExpectedAction = maps:get(<<"action">>, Payload),
    ExpectedDid = maps:get(<<"sender_did">>, Payload, <<>>),
    ExpectedKind = maps:get(<<"conversation_kind">>, Payload, null),
    ExpectedConvId = maps:get(<<"conversation_id">>, Payload, null),
    Matches = lists:all(
        fun(Row) ->
            staging_row_id_matches(Row, Payload) andalso
                maps:get(<<"from_id">>, Row) =:= ExpectedFrom andalso
                maps:get(<<"to_id">>, Row) =:= ExpectedTo andalso
                maps:get(<<"conv_seq">>, Row) =:= ConvSeq andalso
                maps:get(<<"msg_type">>, Row) =:= ExpectedType andalso
                (not maps:get(<<"is_staging">>, Row) orelse
                    maps:get(<<"action">>, Row) =:= ExpectedAction) andalso
                json_term(maps:get(<<"payload">>, Row)) =:= ExpectedPayload andalso
                json_term(maps:get(<<"e2ee">>, Row, null)) =:= ExpectedE2EE andalso
                normalize_did(maps:get(<<"sender_did">>, Row, null)) =:= ExpectedDid andalso
                maps:get(<<"conversation_kind">>, Row, null) =:= ExpectedKind andalso
                maps:get(<<"conversation_id">>, Row, null) =:= ExpectedConvId
        end,
        Rows
    ),
    case Matches of
        true -> ok;
        false -> elib_pg:abort({rollback, {c2c_projection_identity_conflict, Rows}})
    end.

normalize_did(null) -> <<>>;
normalize_did(Did) -> Did.

json_term(null) ->
    null;
json_term(Value) when is_map(Value) -> Value;
json_term(Value) when is_binary(Value) ->
    try
        jsone:decode(Value, [{object_format, map}])
        %% Formal rows store opaque ciphertext as raw text.
    catch
        error:_ -> Value
    end;
json_term(Value) ->
    Value.

staging_row_id_matches(
    #{<<"is_staging">> := true} = Row,
    #{<<"enterprise_attribution">> := #{<<"row_id">> := RowId}}
) ->
    maps:get(<<"id">>, Row, undefined) =:= RowId;
staging_row_id_matches(_, _) ->
    true.

staging_row_id(#{<<"enterprise_attribution">> := #{<<"row_id">> := RowId}}) -> RowId;
staging_row_id(_) -> elib_tsid:generate(msg_store).

insert_staging(Conn, Payload, ConvSeq) ->
    From = maps:get(<<"from_id">>, Payload),
    To = maps:get(<<"to_id">>, Payload),
    MsgId = maps:get(<<"msg_id">>, Payload),
    Row0 = #{
        id => staging_row_id(Payload),
        type => <<"c2c">>,
        msg_id => MsgId,
        msg_type => maps:get(<<"msg_type">>, Payload),
        action => maps:get(<<"action">>, Payload),
        e2ee => jsonb_value(maps:get(<<"e2ee">>, Payload, null)),
        payload => jsonb_value(maps:get(<<"payload_json">>, Payload)),
        from_id => From,
        to_id => To,
        created_at => maps:get(<<"created_at">>, Payload),
        server_ts => maps:get(<<"server_ts">>, Payload),
        accepted_at => maps:get(<<"accepted_at">>, Payload),
        retry_count => 0,
        conv_seq => ConvSeq
    },
    Row1 = optional_row_field(<<"sender_did">>, sender_did, Payload, Row0),
    Row2 = optional_row_field(<<"expire_at">>, expire_at, Payload, Row1),
    Row3 = optional_row_field(<<"reply_to_msg_id">>, reply_to_msg_id, Payload, Row2),
    Row4 = optional_row_field(<<"reply_to_from_id">>, reply_to_from_id, Payload, Row3),
    Row5 = optional_row_field(<<"reply_snippet">>, reply_snippet, Payload, Row4),
    Row6 = optional_row_field(<<"conversation_kind">>, conversation_kind, Payload, Row5),
    Row = optional_row_field(<<"conversation_id">>, conversation_id, Payload, Row6),
    {Sql, Params} = elib_pg_sql:insert(<<"public.msg_store_staging">>, Row),
    case elib_pg:execute(Conn, Sql, Params) of
        {ok, _} -> ok;
        {error, Reason} -> elib_pg:abort({rollback, {c2c_staging_projection_failed, Reason}})
    end.

optional_row_field(JsonKey, RowKey, Payload, Row) ->
    case maps:get(JsonKey, Payload, null) of
        null -> Row;
        Value -> Row#{RowKey => Value}
    end.

jsonb_value(null) ->
    null;
jsonb_value(Value) when is_map(Value) -> jsone:encode(Value, [native_utf8]);
jsonb_value(Value) when is_binary(Value) ->
    try jsone:decode(Value, [{object_format, map}]) of
        Decoded when is_map(Decoded); is_list(Decoded); is_binary(Decoded) ->
            Value;
        null ->
            Value;
        true ->
            Value;
        false ->
            Value;
        _NumberOrScalar ->
            %% A ciphertext such as <<"1e00">> is valid JSON numeric syntax.
            %% Store it as a JSON string so jsonb does not normalize its bytes.
            jsone:encode(Value, [native_utf8])
    catch
        _:_ -> jsone:encode(Value, [native_utf8])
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
