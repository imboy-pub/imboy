-module(msg_journal_device_cursor_projection_tests).

-moduledoc """
M08 / C-04 方案A device ACK PG projection suite (freeze §4/§5).

Real PostgreSQL (one-shot eunit DB, migration 316): the CAS UPSERT monotonicity,
0-row idempotency of stale/replayed ack events, the deterministic rebuild fold
(checkpoint zero + clear + full re-projection), and the devack-vs-c2c typing
isolation — an undecodable ack event is WARN+skipped while the message
projection lane keeps its fail-closed halt.
""".

-include_lib("eunit/include/eunit.hrl").

-define(CONSUMER, <<"postgres-projector-v1">>).

projection_suite_test_() ->
    {setup, fun eunit_runner:eunit_setup_with_db/0,
        fun({ok, Conn}) -> eunit_runner:eunit_cleanup_db(Conn) end, fun({ok, Conn}) ->
            {timeout, 120, fun() -> run_suite(Conn) end}
        end}.

run_suite(Conn) ->
    assert_migration_316_shape(Conn),
    Uid = elib_tsid:generate(user),
    Did = <<"devack-projection-device">>,
    DevackPartition = iolist_to_binary([
        <<"devack:">>, integer_to_binary(Uid), <<":">>, Did
    ]),
    CursorKey = <<"c2c:11:22">>,
    try
        %% --- CAS UPSERT monotonic across one batch (seq 1,2) ---
        Batch1 = [
            devack_event(DevackPartition, 1, CursorKey, 1, <<"le-a">>),
            devack_event(DevackPartition, 2, CursorKey, 5, <<"le-b">>)
        ],
        ?assertEqual(ok, project_batch(DevackPartition, Batch1)),
        ?assertMatch(
            {ok, [#{<<"acked_seq">> := 5, <<"last_event_id">> := <<"le-b">>}]},
            cursor_row(Conn, Uid, Did, CursorKey)
        ),
        ?assertMatch(
            {ok, [#{<<"last_partition_seq">> := 2}]},
            checkpoint_row(Conn, DevackPartition)
        ),

        %% --- Replay of the same batch: CAS stale guards make it a no-op ---
        ?assertEqual(ok, project_batch(DevackPartition, Batch1)),
        ?assertMatch(
            {ok, [#{<<"acked_seq">> := 5, <<"last_event_id">> := <<"le-b">>}]},
            cursor_row(Conn, Uid, Did, CursorKey)
        ),

        %% --- Stale applied_seq on a fresh partition_seq: 0-row update ---
        ?assertEqual(
            ok,
            project_batch(DevackPartition, [
                devack_event(DevackPartition, 3, CursorKey, 2, <<"le-stale">>)
            ])
        ),
        ?assertMatch(
            {ok, [#{<<"acked_seq">> := 5, <<"last_event_id">> := <<"le-b">>}]},
            cursor_row(Conn, Uid, Did, CursorKey)
        ),
        ?assertMatch(
            {ok, [#{<<"last_partition_seq">> := 3}]},
            checkpoint_row(Conn, DevackPartition)
        ),

        %% --- Deterministic rebuild: checkpoint zero + clear + full re-fold ---
        {ok, _} = elib_pg:execute(
            Conn,
            <<"DELETE FROM public.device_sync_cursor WHERE uid=$1 AND did=$2">>,
            [Uid, Did]
        ),
        {ok, _} = elib_pg:execute(
            Conn,
            <<
                "UPDATE public.msg_journal_projector_checkpoint SET last_partition_seq=0 "
                "WHERE consumer_id=$1 AND partition_key=$2"
            >>,
            [?CONSUMER, DevackPartition]
        ),
        ?assertEqual(ok, project_batch(DevackPartition, Batch1)),
        ?assertMatch(
            {ok, [
                #{
                    <<"acked_seq">> := 5,
                    <<"last_event_id">> := <<"le-b">>,
                    <<"protocol_version">> := 1,
                    <<"env">> := <<"pro">>
                }
            ]},
            cursor_row(Conn, Uid, Did, CursorKey)
        ),

        %% --- 分型隔离: undecodable devack event is skipped, siblings project ---
        %% (checkpoint is at 2 after the rebuild fold; seq 3 is corrupt -> WARN
        %% + skip + checkpoint advances past it, seq 4 still CAS-projects.)
        Corrupt = (devack_event(DevackPartition, 3, CursorKey, 9, <<"le-c">>))#{
            payload => <<"{not json">>
        },
        Good4 = devack_event(DevackPartition, 4, CursorKey, 12, <<"le-d">>),
        ?assertEqual(
            ok,
            project_batch(DevackPartition, [Corrupt, Good4])
        ),
        ?assertMatch(
            {ok, [#{<<"acked_seq">> := 12, <<"last_event_id">> := <<"le-d">>}]},
            cursor_row(Conn, Uid, Did, CursorKey)
        ),
        ?assertMatch(
            {ok, [#{<<"last_partition_seq">> := 4}]},
            checkpoint_row(Conn, DevackPartition)
        ),

        %% --- Contrast: the c2c message lane stays fail-closed on corruption ---
        C2cPartition = <<"c2c:projection-corrupt-check">>,
        BadMessageEvent = #{
            partition_key => C2cPartition,
            partition_seq => 1,
            event_type => <<"message.c2c.accepted">>,
            payload => <<"{not json">>
        },
        ?assertMatch(
            {error, {invalid_c2c_event_payload, _}},
            project_batch(C2cPartition, [BadMessageEvent])
        )
    after
        cleanup_rows(Conn, Uid, Did, DevackPartition, <<"c2c:projection-corrupt-check">>)
    end.

project_batch(Partition, Events) ->
    msg_journal_c2c_projector_callback:project_batch(?CONSUMER, Partition, Events).

devack_event(DevackPartition, Seq, CursorKey, Applied, LastEventId) ->
    Uid = uid_from_partition(DevackPartition),
    #{
        partition_key => DevackPartition,
        partition_seq => Seq,
        event_type => <<"sync.device_ack.v1">>,
        producer_id => <<"device_ack_service">>,
        payload => jsone:encode(#{
            <<"env">> => <<"pro">>,
            <<"uid">> => Uid,
            <<"did">> => did_from_partition(DevackPartition),
            <<"partition_key">> => CursorKey,
            <<"applied_seq">> => Applied,
            <<"last_event_id">> => LastEventId,
            <<"protocol_version">> => 1,
            <<"committed_observed">> => 99
        })
    }.

uid_from_partition(Partition) ->
    [_, UidBin, _Did] = binary:split(Partition, <<":">>, [global]),
    binary_to_integer(UidBin).

did_from_partition(Partition) ->
    [_U, _Uid, Did] = binary:split(Partition, <<":">>, [global]),
    Did.

cursor_row(Conn, Uid, Did, CursorKey) ->
    elib_pg:query(
        Conn,
        <<
            "SELECT acked_seq,last_event_id,protocol_version,env FROM public.device_sync_cursor "
            "WHERE uid=$1 AND did=$2 AND partition_key=$3"
        >>,
        [Uid, Did, CursorKey]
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

assert_migration_316_shape(Conn) ->
    {ok, Rows} = elib_pg:query(
        Conn,
        <<
            "SELECT column_name FROM information_schema.columns "
            "WHERE table_name='device_sync_cursor' ORDER BY ordinal_position"
        >>,
        []
    ),
    Columns = [maps:get(<<"column_name">>, R) || R <- Rows],
    ?assertEqual(
        [
            <<"env">>,
            <<"uid">>,
            <<"did">>,
            <<"partition_key">>,
            <<"acked_seq">>,
            <<"last_event_id">>,
            <<"protocol_version">>,
            <<"updated_at">>
        ],
        Columns
    ),
    %% Frozen owner/grant convention (aligned with 314/315).
    {ok, [#{<<"granted">> := true}]} = elib_pg:query(
        Conn,
        <<
            "SELECT has_table_privilege('v5_app_runtime','device_sync_cursor',"
            "'INSERT,SELECT,UPDATE') AS granted"
        >>,
        []
    ),
    {ok, [#{<<"v">> := Latest}]} = elib_pg:query(
        Conn, <<"SELECT max(version)::text AS v FROM public.schema_migrations">>, []
    ),
    %% 316 is the floor this suite depends on (device_sync_cursor shape + ACL
    %% above); later migrations extend the same DB, so pin the floor, not the
    %% global max.
    ?assert(binary_to_integer(Latest) >= 316).

cleanup_rows(Conn, Uid, Did, DevackPartition, C2cPartition) ->
    {ok, _} = elib_pg:execute(
        Conn,
        <<"DELETE FROM public.device_sync_cursor WHERE uid=$1 AND did=$2">>,
        [Uid, Did]
    ),
    {ok, _} = elib_pg:execute(
        Conn,
        <<"DELETE FROM public.msg_journal_projector_checkpoint WHERE partition_key IN ($1,$2)">>,
        [DevackPartition, C2cPartition]
    ),
    ok.
