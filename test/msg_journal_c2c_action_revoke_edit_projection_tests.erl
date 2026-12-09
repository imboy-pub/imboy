-module(msg_journal_c2c_action_revoke_edit_projection_tests).

-moduledoc """
PG30-ACTIONS-24H T-C projection suite (freeze v1 §3).

Real PostgreSQL (closeout eunit DB): proves the recovery-side contract of the
revoke/edit action channel —
  - an honest accepted action replays into the existing PG action logic
    (c2c_action_receipt consumed row) and the `act:` checkpoint advances;
  - re-projection / deterministic rebuild is replay-safe (duplicate receipt
    path, zero new effects);
  - a forged widened window (fresh `target_created_at` claim over an old PG
    target time) is refused by the FUSED guard (project_action_tx/8, judged_at
    anchor): no receipt row, checkpoint still advances (refuse the action,
    never wedge the partition);
  - a revoke terminal state beats a later edit (best-effort refusal);
  - a corrupt action event is isolated (WARN + skip + advance);
  - a target not yet projected is retryable (`act_target_pending`, checkpoint
    holds) and resolves once the target lands;
  - a permanently absent target is refused once the conversation's `c2c:`
    message partition is drained (journal head <= checkpoint): skip + advance,
    never a wedge; while the journal head is ahead of the checkpoint the
    target is still retryable (act_target_pending).
""".

-include_lib("eunit/include/eunit.hrl").

-define(CONSUMER, <<"act-revoke-edit-eunit-consumer">>).

projection_suite_test_() ->
    {setup, fun eunit_runner:eunit_setup_with_db/0,
        fun({ok, Conn}) -> eunit_runner:eunit_cleanup_db(Conn) end, fun({ok, Conn}) ->
            {timeout, 120, fun() -> run_suite(Conn) end}
        end}.

pure_suite_test_() ->
    [
        %% Boundary semantics live in the admission suite (window_decision);
        %% the projection's fused guard is exercised end-to-end by the lie leg
        %% (window_violation_authoritative refusal) in run_suite below.
        %% Journal-drain verdict (wedge fix): drained iff head <= checkpoint;
        %% a head ahead of the checkpoint keeps the retry (target in flight).
        ?_assertEqual(drained, drain_decision(0, 0)),
        ?_assertEqual(drained, drain_decision(3, 5)),
        ?_assertEqual(drained, drain_decision(5, 5)),
        ?_assertEqual(pending, drain_decision(6, 5)),
        %% The REAL windows passed into the fused project_action_tx/8 guard
        %% mirror the acceptance-time freeze v1 §3 windows.
        ?_assertEqual(120000, window_ms(<<"revoke">>)),
        ?_assertEqual(86400000, window_ms(<<"edit">>))
    ].

run_suite(Conn) ->
    Uid = elib_tsid:generate(user),
    Peer = elib_tsid:generate(user),
    Partition = <<"act:", (integer_to_binary(Uid))/binary, ":", (integer_to_binary(Peer))/binary>>,
    Now = elib_dt:millisecond(),
    try
        %% --- 1. Honest revoke replays into the PG action logic -------------
        T1 = <<"act-p-t1-", (integer_to_binary(Uid))/binary>>,
        ok = insert_target(Conn, T1, Uid, Peer, 1, Now - 60000),
        Batch1 = [event(Partition, 1, T1, <<"rev-req-1">>, <<"revoke">>, <<>>, Now - 60000, Now)],
        ?assertEqual(ok, project_batch(Partition, Batch1)),
        {ok, [#{<<"consumed_at">> := Consumed1}]} = receipt_row(Conn, <<"rev-req-1">>),
        ?assertMatch({ok, [#{<<"last_partition_seq">> := 1}]}, checkpoint_row(Conn, Partition)),

        %% --- 2. Replay-safe: duplicate receipt path, zero new effects -----
        ?assertEqual(ok, project_batch(Partition, Batch1)),
        {ok, [#{<<"consumed_at">> := Consumed1}]} = receipt_row(Conn, <<"rev-req-1">>),
        %% Deterministic rebuild: zeroed checkpoint + full re-fold converges.
        {ok, _} = elib_pg:execute(
            Conn,
            <<
                "UPDATE public.msg_journal_projector_checkpoint SET last_partition_seq=0 "
                "WHERE consumer_id=$1 AND partition_key=$2"
            >>,
            [?CONSUMER, Partition]
        ),
        ?assertEqual(ok, project_batch(Partition, Batch1)),
        {ok, [#{<<"consumed_at">> := Consumed1}]} = receipt_row(Conn, <<"rev-req-1">>),
        ?assertMatch({ok, [#{<<"last_partition_seq">> := 1}]}, checkpoint_row(Conn, Partition)),

        %% --- 3. Forged widened window -> window_violation, refused --------
        %% PG says the target is 10 minutes old; the client claimed a fresh
        %% created_at to squeeze a stale revoke through the acceptance gate.
        T2 = <<"act-p-t2-", (integer_to_binary(Uid))/binary>>,
        ok = insert_target(Conn, T2, Uid, Peer, 2, Now - 600000),
        LyingBatch = [
            event(Partition, 2, T2, <<"lie-req-1">>, <<"revoke">>, <<>>, Now - 60000, Now)
        ],
        ?assertEqual(ok, project_batch(Partition, LyingBatch)),
        ?assertEqual({ok, []}, receipt_row(Conn, <<"lie-req-1">>)),
        %% Refused, but the partition keeps moving (checkpoint advances).
        ?assertMatch({ok, [#{<<"last_partition_seq">> := 2}]}, checkpoint_row(Conn, Partition)),

        %% --- 4. Revoke terminal state beats a later edit ------------------
        T3 = <<"act-p-t3-", (integer_to_binary(Uid))/binary>>,
        ok = insert_target(Conn, T3, Uid, Peer, 3, Now - 60000),
        RevokeThenEdit = [
            event(Partition, 3, T3, <<"term-rev-1">>, <<"revoke">>, <<>>, Now - 60000, Now),
            event(
                Partition,
                4,
                T3,
                <<"term-edit-1">>,
                <<"edit">>,
                <<"new text">>,
                Now - 60000,
                Now + 1
            )
        ],
        ?assertEqual(ok, project_batch(Partition, RevokeThenEdit)),
        {ok, [_]} = receipt_row(Conn, <<"term-rev-1">>),
        %% The edit after the revoke terminal state is refused (best effort).
        ?assertEqual({ok, []}, receipt_row(Conn, <<"term-edit-1">>)),
        ?assertMatch({ok, [#{<<"last_partition_seq">> := 4}]}, checkpoint_row(Conn, Partition)),

        %% --- 5. Honest edit applies through the same PG action logic ------
        T4 = <<"act-p-t4-", (integer_to_binary(Uid))/binary>>,
        ok = insert_target(Conn, T4, Uid, Peer, 4, Now - 3600000),
        EditBatch = [
            event(
                Partition,
                5,
                T4,
                <<"ok-edit-1">>,
                <<"edit">>,
                <<"edited body">>,
                Now - 3600000,
                Now + 2
            )
        ],
        ?assertEqual(ok, project_batch(Partition, EditBatch)),
        {ok, [#{<<"result_payload">> := Result}]} = receipt_row(Conn, <<"ok-edit-1">>),
        Payload = jsone:decode(Result, [{object_format, map}]),
        ?assertEqual(<<"edited body">>, maps:get(<<"content">>, Payload)),
        ?assertMatch({ok, [#{<<"last_partition_seq">> := 5}]}, checkpoint_row(Conn, Partition)),

        %% --- 6. Corrupt event isolated; siblings still project ------------
        T5 = <<"act-p-t5-", (integer_to_binary(Uid))/binary>>,
        ok = insert_target(Conn, T5, Uid, Peer, 5, Now - 1000),
        Corrupt = (event(
            Partition, 6, T5, <<"bad-req-1">>, <<"revoke">>, <<>>, Now - 1000, Now + 3
        ))#{
            payload => <<"{not json">>
        },
        Good7 = event(Partition, 7, T5, <<"ok-rev-2">>, <<"revoke">>, <<>>, Now - 1000, Now + 3),
        ?assertEqual(ok, project_batch(Partition, [Corrupt, Good7])),
        {ok, [_]} = receipt_row(Conn, <<"ok-rev-2">>),
        ?assertEqual({ok, []}, receipt_row(Conn, <<"bad-req-1">>)),
        ?assertMatch({ok, [#{<<"last_partition_seq">> := 7}]}, checkpoint_row(Conn, Partition)),

        %% --- 7. Target pending: retryable abort, checkpoint holds ---------
        %% The drain verdict must be undecidable here so a not_found target
        %% degrades to the retry. Pin it explicitly: the eunit environment
        %% boots a live single-mode journal whose empty c2c partition would
        %% answer drained (head 0 <= checkpoint 0) and turn this leg into a
        %% refusal on a fast read.
        ok = meck:new(imboy_journal, [no_link, passthrough]),
        meck:expect(imboy_journal, list_partitions, fun() ->
            {error, journal_unavailable}
        end),
        T6 = <<"act-p-t6-", (integer_to_binary(Uid))/binary>>,
        PendingBatch = [
            event(Partition, 8, T6, <<"pend-req-1">>, <<"revoke">>, <<>>, Now - 1000, Now + 4)
        ],
        ?assertMatch(
            {error, {act_target_pending, T6}}, project_batch(Partition, PendingBatch)
        ),
        ?assertMatch({ok, [#{<<"last_partition_seq">> := 7}]}, checkpoint_row(Conn, Partition)),
        %% The retry resolves once the target lands (cross-partition ordering);
        %% the landed row short-circuits the journal verdict entirely.
        ok = insert_target(Conn, T6, Uid, Peer, 6, Now - 1000),
        ?assertEqual(ok, project_batch(Partition, PendingBatch)),
        {ok, [_]} = receipt_row(Conn, <<"pend-req-1">>),
        ?assertMatch({ok, [#{<<"last_partition_seq">> := 8}]}, checkpoint_row(Conn, Partition)),
        ok = meck:unload(imboy_journal),

        %% --- 8. Drained message partition: a permanently absent target is
        %%        refused (skip + advance), never a wedge. Leg 7 above doubles
        %%        as the degraded-verdict regression: with no journal node the
        %%        drain verdict is undecidable and degrades to the retry. -----
        T7 = <<"act-p-t7-", (integer_to_binary(Uid))/binary>>,
        C2cPartition = msg_journal_writer:c2c_partition_key(Uid, Peer),
        ok = meck:new(imboy_journal, [no_link, passthrough]),
        meck:expect(imboy_journal, list_partitions, fun() ->
            {ok, {{1875, 3}, [{C2cPartition, 0}]}, leader}
        end),
        MissingBatch = [
            event(Partition, 9, T7, <<"miss-req-1">>, <<"revoke">>, <<>>, Now - 1000, Now + 4)
        ],
        ?assertEqual(ok, project_batch(Partition, MissingBatch)),
        ?assertEqual({ok, []}, receipt_row(Conn, <<"miss-req-1">>)),
        ?assertMatch({ok, [#{<<"last_partition_seq">> := 9}]}, checkpoint_row(Conn, Partition)),

        %% --- 9. Head ahead of checkpoint: the target may still land, so the
        %%        batch aborts retryable and the checkpoint holds -------------
        meck:expect(imboy_journal, list_partitions, fun() ->
            {ok, {{1875, 3}, [{C2cPartition, 42}]}, leader}
        end),
        StillPending = [
            event(Partition, 10, T7, <<"miss-req-2">>, <<"revoke">>, <<>>, Now - 1000, Now + 4)
        ],
        ?assertMatch(
            {error, {act_target_pending, T7}}, project_batch(Partition, StillPending)
        ),
        ?assertMatch({ok, [#{<<"last_partition_seq">> := 9}]}, checkpoint_row(Conn, Partition)),
        ok = meck:unload(imboy_journal)
    after
        catch meck:unload(imboy_journal),
        cleanup_rows(Conn, Uid, Peer, Partition)
    end.

%% ===================================================================
%% Helpers
%% ===================================================================

project_batch(Partition, Events) ->
    msg_journal_c2c_action_revoke_edit_projection:project_batch(?CONSUMER, Partition, Events).

window_ms(ActionKind) ->
    msg_journal_c2c_action_revoke_edit_projection:window_ms(ActionKind).

drain_decision(Head, Ckpt) ->
    msg_journal_c2c_action_revoke_edit_projection:drain_decision(Head, Ckpt).

%% One staging target per case; created_at is the authoritative basis the
%% projector re-checks the window against.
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

event(Partition, Seq, Target, RequestMsgId, Action, Content, ClaimedCreatedAt, JudgedAt) ->
    Uid = uid_from_partition(Partition),
    Peer = peer_from_partition(Partition),
    #{
        partition_key => Partition,
        partition_seq => Seq,
        event_type => <<"message.c2c.action.v1">>,
        payload =>
            jsone:encode(
                #{
                    <<"env">> => <<"pro">>,
                    <<"uid">> => Uid,
                    <<"did">> => <<"projection-test-device">>,
                    <<"peer">> => Peer,
                    <<"action">> => Action,
                    <<"target_msg_id">> => Target,
                    <<"request_msg_id">> => RequestMsgId,
                    <<"target_created_at">> => ClaimedCreatedAt,
                    <<"content">> => Content,
                    <<"judged_at">> => JudgedAt,
                    <<"protocol_version">> => 1
                }
            )
    }.

uid_from_partition(Partition) ->
    [_, UidBin, _PeerBin] = binary:split(Partition, <<":">>, [global]),
    binary_to_integer(UidBin).

peer_from_partition(Partition) ->
    [_, _UidBin, PeerBin] = binary:split(Partition, <<":">>, [global]),
    binary_to_integer(PeerBin).

receipt_row(Conn, RequestId) ->
    elib_pg:query(
        Conn,
        <<"SELECT consumed_at,result_payload FROM public.c2c_action_receipt WHERE request_id=$1">>,
        [RequestId]
    ).

checkpoint_row(Conn, Partition) ->
    elib_pg:query(
        Conn,
        <<
            "SELECT last_partition_seq FROM public.msg_journal_projector_checkpoint "
            "WHERE consumer_id=$1 AND partition_key=$2"
        >>,
        [?CONSUMER, Partition]
    ).

cleanup_rows(Conn, Uid, Peer, Partition) ->
    {ok, _} = elib_pg:execute(
        Conn,
        <<"DELETE FROM public.msg_store_staging WHERE from_id=$1 AND to_id=$2 AND type='c2c'">>,
        [Uid, Peer]
    ),
    {ok, _} = elib_pg:execute(
        Conn,
        <<"DELETE FROM public.c2c_action_receipt WHERE actor_uid=$1 AND peer_uid=$2">>,
        [Uid, Peer]
    ),
    {ok, _} = elib_pg:execute(
        Conn,
        <<
            "DELETE FROM public.msg_journal_projector_checkpoint WHERE consumer_id=$1 "
            "AND partition_key=$2"
        >>,
        [?CONSUMER, Partition]
    ),
    %% personal_history_archive tombstones (revoke accept path) — gated by
    %% personal_history_authorization rows that the test users never have, so
    %% nothing was written; assert defensively instead of blind-deleting.
    {ok, []} = elib_pg:query(
        Conn,
        <<"SELECT 1 FROM public.personal_history_archive WHERE account_id=$1 LIMIT 1">>,
        [Uid]
    ),
    ok.
