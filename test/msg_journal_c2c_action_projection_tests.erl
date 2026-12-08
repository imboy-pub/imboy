-module(msg_journal_c2c_action_projection_tests).

-moduledoc """
PG30-ACTIONS-24H freeze v1 C2C action PG projection suite.

Real PostgreSQL (one-shot eunit DB): read actions fold into the existing
msg_read cursor rows + msg_c2c offline read-sync notice rows, ack actions mark
per-device delivery, replayed/rebuilt batches are idempotent no-ops, the
checkpoint only moves forward, and an undecodable action event is WARN+skipped
without halting the lane (分型隔离). Everything goes through the real consumer
entry msg_journal_c2c_projector_callback:project_batch/3.
""".

-include_lib("eunit/include/eunit.hrl").

-define(CONSUMER, <<"postgres-projector-v1">>).

projection_suite_test_() ->
    {setup, fun eunit_runner:eunit_setup_with_db/0,
        fun({ok, Conn}) -> eunit_runner:eunit_cleanup_db(Conn) end, fun({ok, Conn}) ->
            {timeout, 120, fun() -> run_suite(Conn) end}
        end}.

run_suite(Conn) ->
    Uid = elib_tsid:generate(user),
    Peer = elib_tsid:generate(user),
    Did = <<"act-projection-device">>,
    Partition = iolist_to_binary([
        <<"act:">>, integer_to_binary(Uid), <<":">>, integer_to_binary(Peer)
    ]),
    %% Wire targets are decimal-string msg ids (handler canonical form).
    Target1 = integer_to_binary(elib_tsid:generate(msg_store)),
    Target2 = integer_to_binary(elib_tsid:generate(msg_store)),
    Target3 = integer_to_binary(elib_tsid:generate(msg_store)),
    %% Mixed-batch section targets (bound before try so cleanup sees them).
    TRevoke = <<"act-mixed-rev-", (integer_to_binary(Uid))/binary>>,
    TPending = <<"act-mixed-pend-", (integer_to_binary(Uid))/binary>>,
    TRead1 = integer_to_binary(elib_tsid:generate(msg_store)),
    TRead2 = integer_to_binary(elib_tsid:generate(msg_store)),
    TRead3 = integer_to_binary(elib_tsid:generate(msg_store)),
    try
        %% --- read action folds into the existing read models (seq 1) -------
        ReadBatch = [
            action_event(Partition, 1, read_event(Uid, Peer, Did, [Target1, Target2]))
        ],
        ?assertEqual(ok, project_batch(Partition, ReadBatch)),
        {ok, CursorRows} = read_rows(Conn, Target1, Uid),
        ?assertMatch(
            [#{<<"from_uid">> := Peer, <<"to_uid">> := Uid, <<"to_did">> := Did}],
            CursorRows
        ),
        ?assertMatch(
            {ok, [_]},
            read_rows(Conn, Target2, Uid)
        ),
        ?assertMatch({ok, [_]}, notice_rows(Conn, Target1, Uid)),
        ?assertMatch({ok, [#{<<"last_partition_seq">> := 1}]}, checkpoint_row(Conn, Partition)),

        %% --- Replay of the same batch: idempotent no-op --------------------
        ?assertEqual(ok, project_batch(Partition, ReadBatch)),
        ?assertEqual({ok, 1}, read_row_count(Conn, Target1, Uid)),
        ?assertEqual({ok, 1}, notice_row_count(Conn, Target1, Uid)),
        ?assertMatch({ok, [#{<<"last_partition_seq">> := 1}]}, checkpoint_row(Conn, Partition)),

        %% --- ack action marks per-device delivery (seq 2) ------------------
        ?assertEqual(
            ok,
            project_batch(Partition, [
                action_event(Partition, 2, ack_event(Uid, Peer, Did, [Target3]))
            ])
        ),
        ?assertMatch(
            {ok, [#{<<"to_did">> := Did}]},
            delivery_rows(Conn, Target3, Uid)
        ),
        ?assertMatch({ok, [#{<<"last_partition_seq">> := 2}]}, checkpoint_row(Conn, Partition)),

        %% --- Duplicate deterministic event id inside one fold: skip --------
        Dup = action_event(Partition, 3, read_event(Uid, Peer, Did, [Target1, Target2])),
        SameId = fun(Event) -> Event#{event_id => maps:get(event_id, Dup)} end,
        ?assertEqual(
            ok,
            project_batch(Partition, [
                Dup,
                SameId(action_event(Partition, 4, read_event(Uid, Peer, Did, [Target1, Target2])))
            ])
        ),
        ?assertEqual({ok, 1}, read_row_count(Conn, Target1, Uid)),
        ?assertMatch({ok, [#{<<"last_partition_seq">> := 4}]}, checkpoint_row(Conn, Partition)),

        %% --- Deterministic rebuild: zero checkpoint + full re-fold ---------
        {ok, _} = elib_pg:execute(
            Conn,
            <<"DELETE FROM public.msg_read WHERE msg_id IN ($1,$2,$3)">>,
            [Target1, Target2, Target3]
        ),
        {ok, _} = elib_pg:execute(
            Conn,
            <<"UPDATE public.msg_journal_projector_checkpoint SET last_partition_seq=0 ",
                "WHERE consumer_id=$1 AND partition_key=$2">>,
            [?CONSUMER, Partition]
        ),
        ?assertEqual(
            ok,
            project_batch(Partition, [
                action_event(Partition, 1, read_event(Uid, Peer, Did, [Target1, Target2])),
                action_event(Partition, 2, ack_event(Uid, Peer, Did, [Target3]))
            ])
        ),
        ?assertEqual({ok, 1}, read_row_count(Conn, Target1, Uid)),
        ?assertEqual({ok, 1}, delivery_row_count(Conn, Target3, Uid)),
        ?assertMatch({ok, [#{<<"last_partition_seq">> := 2}]}, checkpoint_row(Conn, Partition)),

        %% --- 分型隔离: undecodable action event is WARN+skipped ------------
        Corrupt = (action_event(Partition, 3, read_event(Uid, Peer, Did, [Target1])))#{
            payload => <<"{not json">>
        },
        Good4 = action_event(Partition, 4, read_event(Uid, Peer, Did, [Target2])),
        ?assertEqual(ok, project_batch(Partition, [Corrupt, Good4])),
        ?assertEqual({ok, 1}, read_row_count(Conn, Target2, Uid)),
        ?assertMatch({ok, [#{<<"last_partition_seq">> := 4}]}, checkpoint_row(Conn, Partition)),

        %% --- PG30-ACTIONS-24H 整合: mixed read+revoke batch -----------------
        %% 统一折叠的关键契约：read（T-B，DS 直落）与 revoke（T-C，decode
        %% 回落短事务）在同一 act: 分区页内交错时——(a) 混批一次成功，共享
        %% 检查点推进到页尾；(b) revoke 目标未落库时整批 {error, ...} 重试，
        %% PG 检查点停住（不跳过任何一方的动作），read 的 DS 写已在重试前
        %% 生效（at-least-once），目标落库后重放收敛、检查点推进到页尾。
        NowMs = elib_dt:millisecond(),
        %% Receipt request ids are globally unique (c2c_action_receipt dedup
        %% key) — scope them per run with the fresh uid.
        Req1 = <<"mixed-rev-1-", (integer_to_binary(Uid))/binary>>,
        Req2 = <<"mixed-rev-2-", (integer_to_binary(Uid))/binary>>,
        %% Staging conv_seq must sit above the conversation head: the read
        %% notice rows allocate head+1 (personal_message_order_repo formal_tx),
        %% so a static seq would collide with a later allocation.
        Head0 = conversation_head(Conn, Uid, Peer),
        ok = insert_target(Conn, TRevoke, Uid, Peer, Head0 + 1, NowMs - 60000),
        MixedBatch = [
            action_event(Partition, 5, read_event(Uid, Peer, Did, [TRead1])),
            revoke_event(Partition, 6, TRevoke, Req1, NowMs - 60000, NowMs),
            action_event(Partition, 7, read_event(Uid, Peer, Did, [TRead2]))
        ],
        ?assertEqual(ok, project_batch(Partition, MixedBatch)),
        ?assertEqual({ok, 1}, read_row_count(Conn, TRead1, Uid)),
        ?assertEqual({ok, 1}, read_row_count(Conn, TRead2, Uid)),
        ?assertMatch({ok, [_]}, receipt_row(Conn, Req1)),
        ?assertMatch({ok, [#{<<"last_partition_seq">> := 7}]}, checkpoint_row(Conn, Partition)),

        %% --- 混批 + 目标未落库: 整批重试不丢动作，检查点停住 ---------------
        PendingMixed = [
            action_event(Partition, 8, read_event(Uid, Peer, Did, [TRead3])),
            revoke_event(Partition, 9, TPending, Req2, NowMs - 60000, NowMs)
        ],
        ?assertMatch(
            {error, {act_projection_failed, _, {act_target_pending, TPending}}},
            project_batch(Partition, PendingMixed)
        ),
        %% 检查点停在上一成功页尾（9 未越、8 未记）——重试从 7 重放。
        ?assertMatch({ok, [#{<<"last_partition_seq">> := 7}]}, checkpoint_row(Conn, Partition)),
        %% read 的 DS 写即时生效（at-least-once；重试侧幂等重放）。
        ?assertEqual({ok, 1}, read_row_count(Conn, TRead3, Uid)),
        %% 目标落库后同一批重放收敛：revoke 走 duplicate receipt 幂等路径。
        Head1 = conversation_head(Conn, Uid, Peer),
        ok = insert_target(Conn, TPending, Uid, Peer, Head1 + 1, NowMs - 60000),
        ?assertEqual(ok, project_batch(Partition, PendingMixed)),
        ?assertMatch({ok, [_]}, receipt_row(Conn, Req2)),
        ?assertEqual({ok, 1}, read_row_count(Conn, TRead3, Uid)),
        ?assertMatch({ok, [#{<<"last_partition_seq">> := 9}]}, checkpoint_row(Conn, Partition))
    after
        cleanup_rows(Conn, Uid, Peer, Did, Partition, [
            Target1, Target2, Target3, TRead1, TRead2, TRead3
        ])
    end.

project_batch(Partition, Events) ->
    msg_journal_c2c_projector_callback:project_batch(?CONSUMER, Partition, Events).

%% ===================================================================
%% Event builders (same shapes the handler module freezes)
%% ===================================================================

action_event(Partition, Seq, #{<<"event_id">> := EventId} = ActionPayload) ->
    #{
        partition_key => Partition,
        partition_seq => Seq,
        event_type => <<"message.c2c.action.v1">>,
        event_id => EventId,
        producer_id => <<"c2c_action_service">>,
        payload => jsone:encode(ActionPayload, [native_utf8])
    }.

read_event(Uid, Peer, Did, MsgIds) ->
    #{
        <<"env">> => <<"pro">>,
        <<"uid">> => Uid,
        <<"peer">> => Peer,
        <<"did">> => Did,
        <<"action">> => <<"read">>,
        <<"partition_key">> => partition_key(Uid, Peer),
        <<"msg_ids">> => MsgIds,
        <<"read_at">> => 1700000000000,
        <<"judged_at">> => 1700000000001,
        <<"correlation">> => <<"proj-corr">>,
        <<"event_id">> => msg_journal_c2c_action:action_event_id(Uid, Peer, <<"read">>, MsgIds)
    }.

ack_event(Uid, Peer, Did, MsgIds) ->
    #{
        <<"env">> => <<"pro">>,
        <<"uid">> => Uid,
        <<"peer">> => Peer,
        <<"did">> => Did,
        <<"action">> => <<"ack">>,
        <<"partition_key">> => partition_key(Uid, Peer),
        <<"msg_ids">> => MsgIds,
        <<"read_at">> => 1700000000000,
        <<"judged_at">> => 1700000000001,
        <<"correlation">> => <<"proj-corr">>,
        <<"event_id">> => msg_journal_c2c_action:action_event_id(Uid, Peer, <<"ack">>, MsgIds)
    }.

%% T-C revoke payload (message.c2c.action.v1, revoke semantics) — decode falls
%% through the unified fold's read/ack decoder into the revoke/edit short tx.
revoke_payload(Uid, Peer, Did, Target, RequestMsgId, ClaimedCreatedAt, JudgedAt) ->
    #{
        <<"env">> => <<"pro">>,
        <<"uid">> => Uid,
        <<"peer">> => Peer,
        <<"did">> => Did,
        <<"action">> => <<"revoke">>,
        <<"target_msg_id">> => Target,
        <<"request_msg_id">> => RequestMsgId,
        <<"target_created_at">> => ClaimedCreatedAt,
        <<"content">> => <<>>,
        <<"judged_at">> => JudgedAt,
        <<"protocol_version">> => 1,
        <<"event_id">> => <<"act-mixed-", RequestMsgId/binary>>
    }.

revoke_event(Partition, Seq, Target, RequestMsgId, ClaimedCreatedAt, JudgedAt) ->
    Uid = uid_from_partition(Partition),
    Peer = peer_from_partition(Partition),
    Payload = revoke_payload(
        Uid, Peer, <<"act-projection-device">>, Target, RequestMsgId, ClaimedCreatedAt, JudgedAt
    ),
    #{
        partition_key => Partition,
        partition_seq => Seq,
        event_type => <<"message.c2c.action.v1">>,
        event_id => <<"act-mixed-", RequestMsgId/binary>>,
        producer_id => <<"c2c_action_revoke_edit_service">>,
        payload => jsone:encode(Payload, [native_utf8])
    }.

uid_from_partition(Partition) ->
    [_, UidBin, _PeerBin] = binary:split(Partition, <<":">>, [global]),
    binary_to_integer(UidBin).

peer_from_partition(Partition) ->
    [_, _UidBin, PeerBin] = binary:split(Partition, <<":">>, [global]),
    binary_to_integer(PeerBin).

%% One unprocessed staging row per revoke target — the authoritative lookup the
%% projection re-checks the window against (same as the T-C projection suite).
insert_target(Conn, MsgId, Uid, Peer, ConvSeq, CreatedAtMs) ->
    {ok, _} =
        elib_pg:execute(
            Conn,
            <<
                "INSERT INTO public.msg_store_staging "
                "(id,type,msg_id,msg_type,payload,from_id,to_id,conv_seq,created_at,server_ts) "
                "VALUES ($1,'c2c',$2,'text','{}'::jsonb,$3,$4,$5,$6,$7)"
            >>,
            [
                elib_tsid:generate(msg_store),
                MsgId,
                Uid,
                Peer,
                ConvSeq,
                elib_dt:to_rfc3339(CreatedAtMs),
                elib_dt:to_rfc3339(CreatedAtMs)
            ]
        ),
    ok.

receipt_row(Conn, RequestId) ->
    elib_pg:query(
        Conn,
        <<"SELECT consumed_at FROM public.c2c_action_receipt WHERE request_id=$1">>,
        [RequestId]
    ).

%% Same greatest-of head the c2c order guard / formal allocator read, so the
%% staging targets inserted here never collide with a later allocation.
conversation_head(Conn, Uid, Peer) ->
    Key = msg_archive_repo:conv_key(<<"c2c">>, Uid, Peer),
    {ok, [#{<<"head">> := Head}]} =
        elib_pg:query(
            Conn,
            <<
                "SELECT greatest("
                " COALESCE((SELECT seq FROM public.msg_store_seq "
                "   WHERE conv_key=$3::text),0),"
                " COALESCE((SELECT max(conv_seq) FROM public.msg_store "
                "   WHERE chat_type='c2c' AND conv_key=$3::text),0),"
                " COALESCE((SELECT max(conv_seq) FROM public.msg_store_staging "
                "   WHERE type='c2c' "
                "   AND least(from_id,to_id)=least($1::bigint,$2::bigint) "
                "   AND greatest(from_id,to_id)=greatest($1::bigint,$2::bigint)),0),"
                " COALESCE((SELECT max(conv_seq) FROM public.msg_c2c "
                "   WHERE least(from_id,to_id)=least($1::bigint,$2::bigint) "
                "   AND greatest(from_id,to_id)=greatest($1::bigint,$2::bigint)),0)"
                ") AS head"
            >>,
            [Uid, Peer, Key]
        ),
    Head.

partition_key(Uid, Peer) ->
    <<"act:", (integer_to_binary(Uid))/binary, ":", (integer_to_binary(Peer))/binary>>.

%% ===================================================================
%% Read model probes
%% ===================================================================

read_rows(Conn, MsgId, Uid) ->
    elib_pg:query(
        Conn,
        <<"SELECT from_uid,to_uid,to_did FROM public.msg_read WHERE msg_id=$1 AND to_uid=$2">>,
        [MsgId, Uid]
    ).

read_row_count(Conn, MsgId, Uid) ->
    case read_rows(Conn, MsgId, Uid) of
        {ok, Rows} -> {ok, length(Rows)};
        Other -> Other
    end.

notice_rows(Conn, MsgId, Uid) ->
    elib_pg:query(
        Conn,
        <<"SELECT from_id,to_id,payload FROM public.msg_c2c WHERE msg_id=$1 AND to_id=$2">>,
        [MsgId, Uid]
    ).

notice_row_count(Conn, MsgId, Uid) ->
    case notice_rows(Conn, MsgId, Uid) of
        {ok, Rows} -> {ok, length(Rows)};
        Other -> Other
    end.

delivery_rows(Conn, MsgId, Uid) ->
    elib_pg:query(
        Conn,
        <<"SELECT msg_kind,to_uid,to_did FROM public.msg_delivery WHERE msg_id=$1 AND to_uid=$2">>,
        [MsgId, Uid]
    ).

delivery_row_count(Conn, MsgId, Uid) ->
    case delivery_rows(Conn, MsgId, Uid) of
        {ok, Rows} -> {ok, length(Rows)};
        Other -> Other
    end.

checkpoint_row(Conn, Partition) ->
    elib_pg:query(
        Conn,
        <<
            "SELECT last_partition_seq FROM public.msg_journal_projector_checkpoint "
            "WHERE consumer_id=$1 AND partition_key=$2"
        >>,
        [?CONSUMER, Partition]
    ).

cleanup_rows(Conn, Uid, Peer, _Did, Partition, MsgIds) ->
    {ok, _} = elib_pg:execute(
        Conn,
        <<"DELETE FROM public.msg_read WHERE to_uid=$1 AND msg_id = ANY($2::varchar[])">>,
        [Uid, MsgIds]
    ),
    {ok, _} = elib_pg:execute(
        Conn,
        <<"DELETE FROM public.msg_c2c WHERE to_id=$1 AND msg_id = ANY($2::varchar[])">>,
        [Uid, MsgIds]
    ),
    {ok, _} = elib_pg:execute(
        Conn,
        <<"DELETE FROM public.msg_delivery WHERE to_uid=$1 AND msg_id = ANY($2::varchar[])">>,
        [Uid, MsgIds]
    ),
    {ok, _} = elib_pg:execute(
        Conn,
        <<"DELETE FROM public.msg_store_staging WHERE type='c2c' AND from_id=$1 AND to_id=$2">>,
        [Uid, Peer]
    ),
    {ok, _} = elib_pg:execute(
        Conn,
        <<"DELETE FROM public.c2c_action_receipt WHERE actor_uid=$1 AND peer_uid=$2">>,
        [Uid, Peer]
    ),
    {ok, _} = elib_pg:execute(
        Conn,
        <<"DELETE FROM public.msg_journal_projector_checkpoint WHERE partition_key=$1">>,
        [Partition]
    ),
    ok.
