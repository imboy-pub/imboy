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
        ?assertMatch({ok, [#{<<"last_partition_seq">> := 4}]}, checkpoint_row(Conn, Partition))
    after
        cleanup_rows(Conn, Uid, Peer, Did, Partition, [Target1, Target2, Target3])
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

cleanup_rows(Conn, Uid, _Peer, _Did, Partition, MsgIds) ->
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
        <<"DELETE FROM public.msg_journal_projector_checkpoint WHERE partition_key=$1">>,
        [Partition]
    ),
    ok.
