-module(msg_journal_c2c_worker_pg_tests).
-include_lib("eunit/include/eunit.hrl").
-include_lib("epgsql/include/epgsql.hrl").

-define(CONSUMER, <<"postgres-projector-v1">>).

journal_worker_archive_replay_test_() ->
    {setup, fun eunit_runner:eunit_setup_with_db/0,
        fun({ok, Conn}) -> eunit_runner:eunit_cleanup_db(Conn) end,
        fun({ok, Conn}) ->
            {timeout, 45, fun() -> projected_message_reaches_archive(Conn) end}
        end}.

projected_message_reaches_archive(Conn) ->
    ?assertEqual({ok, inttest_marker_db:migration_head(), false},
                 erlang_migrate:version(#{conn => Conn, dir => "priv/migrations"})),
    From = elib_tsid:generate(user),
    To = elib_tsid:generate(user),
    Partition = msg_archive_repo:conv_key(<<"c2c">>, From, To),
    MsgId = <<"jrnl-", (integer_to_binary(From))/binary>>,
    Epoch = erlang:unique_integer([positive]),
    %% Valid JSON number syntax must remain opaque ciphertext bytes in jsonb.\n    Cipher = <<"1e00">>,
    Meta = #{<<"meta_version">> => 3},
    Ts = elib_dt:now(),
    {ok, Encoded} = msg_journal_c2c_event:encode(#{
        from_id => From, to_id => To, msg_id => MsgId, msg_type => <<"text">>,
        action => <<"message">>, payload_json => Cipher, e2ee => Meta,
        sender_did => <<"journal-device">>, created_at => Ts, server_ts => Ts,
        accepted_at => Ts, expire_at => <<"2099-01-01T00:00:00Z">>,
        reply_to_msg_id => <<"original">>, reply_to_from_id => To, reply_snippet => <<"quote">>
    }),
    Events = [Encoded#{partition_seq => 1}],
    ArchiveSetting = application:get_env(imboy, msg_archive_enabled),
    try
        ok = application:set_env(imboy, msg_archive_enabled, true),
        {ok, 1} = elib_pg:execute(Conn,
            <<"INSERT INTO public.msg_store_seq (conv_key,seq) VALUES ($1,14)">>, [Partition]),
        {ok, #{<<"conv_start_seq">> := 15}} = msg_journal_c2c_cutover_repo:prepare(From, To, Epoch, 1),
        ok = msg_journal_c2c_cutover_repo:activate(From, To, Epoch),
        checkpoint_lock_timeout(Conn, Partition, MsgId, Events),
        ok = msg_journal_c2c_projector_callback:project_batch(?CONSUMER, Partition, Events),
        ?assert(is_pid(whereis(msg_store_worker))),
        gen_statem:cast(msg_store_worker, kick),
        await_worker(Conn, MsgId, erlang:monotonic_time(millisecond) + 15000),
        %% The normal worker claimed and renewed its lease, wrote the offline copy,
        %% archived it, then completed the staging row with its current lease.
        ?assertMatch({ok, [#{<<"valid">> := true}]}, elib_pg:query(Conn,
            <<"SELECT s.available_at > s.processed_at AND s.retry_count=0 AND s.error_msg IS NULL "
              "AND s.conv_seq=15 AND f.conv_seq=s.conv_seq AND a.conv_seq=s.conv_seq "
              "AND f.payload=$2 AND (s.payload #>> '{}')=$2 AND a.payload=s.payload::text "
              "AND f.sender_did=$3 AND a.sender_did=$3 AND f.e2ee=$4::jsonb AND a.e2ee=$4::jsonb "
              "AND f.accepted_at=$5::text::timestamptz AND a.accepted_at=f.accepted_at "
              "AND f.expire_at='2099-01-01T00:00:00Z'::timestamptz AND a.expire_at=f.expire_at "
              "AND f.reply_to_msg_id='original' AND a.reply_to_msg_id=f.reply_to_msg_id "
              "AND f.reply_to_from_id=$6 AND a.reply_to_from_id=f.reply_to_from_id "
              "AND f.reply_snippet='quote' AND a.reply_snippet=f.reply_snippet AS valid "
              "FROM public.msg_store_staging s JOIN public.msg_c2c f USING (msg_id) "
              "JOIN public.msg_store a USING (msg_id) WHERE s.type='c2c' AND a.chat_type='c2c' AND s.msg_id=$1">>,
            [MsgId, Cipher, <<"journal-device">>, jsone:encode(Meta), Ts, To])),
        {ok, 1} = elib_pg:execute(Conn,
            <<"DELETE FROM public.msg_store_staging WHERE type='c2c' AND msg_id=$1">>, [MsgId]),
        {ok, 1} = elib_pg:execute(Conn, <<"DELETE FROM public.msg_c2c WHERE msg_id=$1">>, [MsgId]),
        %% A lost Journal checkpoint can replay after both transient copies were cleaned.
        ok = msg_journal_c2c_projector_callback:project_batch(?CONSUMER, Partition, Events),
        ?assertMatch({ok, [#{<<"staged">> := 0, <<"formal">> := 0, <<"archived">> := 1,
                            <<"seq">> := 15, <<"last_partition_seq">> := 1}]},
            elib_pg:query(Conn,
                <<"SELECT (SELECT count(*) FROM public.msg_store_staging WHERE type='c2c' AND msg_id=$1) AS staged,"
                  "(SELECT count(*) FROM public.msg_c2c WHERE msg_id=$1) AS formal,"
                  "(SELECT count(*) FROM public.msg_store WHERE chat_type='c2c' AND msg_id=$1) AS archived,"
                  "(SELECT seq FROM public.msg_store_seq WHERE conv_key=$2) AS seq,last_partition_seq "
                  "FROM public.msg_journal_projector_checkpoint WHERE partition_key=$2 AND consumer_id=$3">>,
                [MsgId, Partition, ?CONSUMER]))
    after
        case ArchiveSetting of
            {ok, Old} -> application:set_env(imboy, msg_archive_enabled, Old);
            undefined -> application:unset_env(imboy, msg_archive_enabled)
        end,
        {ok, _} = elib_pg:execute(Conn,
            <<"UPDATE public.msg_journal_c2c_cutover SET state='retired' "
              "WHERE partition_key=$1 AND cutover_epoch=$2 AND state='active'">>, [Partition, Epoch]),
        lists:foreach(fun(Table) ->
            {ok, _} = elib_pg:execute(Conn, <<"DELETE FROM public.", Table/binary, " WHERE msg_id=$1">>, [MsgId])
        end, [<<"msg_store_staging">>, <<"msg_c2c">>, <<"msg_store">>]),
        {ok, _} = elib_pg:execute(Conn, <<"DELETE FROM public.msg_store_seq WHERE conv_key=$1">>, [Partition]),
        {ok, _} = elib_pg:execute(Conn,
            <<"DELETE FROM public.msg_journal_projector_checkpoint WHERE consumer_id=$1 AND partition_key=$2">>,
            [?CONSUMER, Partition])
    end.

checkpoint_lock_timeout(Conn, Partition, MsgId, Events) ->
    Params = [?CONSUMER, Partition],
    {ok, 1} = elib_pg:execute(Conn,
        <<"INSERT INTO public.msg_journal_projector_checkpoint "
          "(consumer_id,partition_key,last_partition_seq) VALUES ($1,$2,0)">>, Params),
    Previous = application:get_env(imboy, projector_timeout_ms),
    {ok, _} = elib_pg:execute(Conn, <<"BEGIN">>, []),
    try
        {ok, [_]} = elib_pg:query(Conn,
            <<"SELECT last_partition_seq FROM public.msg_journal_projector_checkpoint "
              "WHERE consumer_id=$1 AND partition_key=$2 FOR UPDATE">>, Params),
        ok = application:set_env(imboy, projector_timeout_ms, 500),
        Start = erlang:monotonic_time(millisecond),
        ?assertMatch({error, #error{code = <<"55P03">>}},
            msg_journal_c2c_projector_callback:project_batch(?CONSUMER, Partition, Events)),
        ?assert(erlang:monotonic_time(millisecond) - Start < 2000),
        ?assertMatch({ok, [#{<<"last_partition_seq">> := 0, <<"staged">> := 0}]},
            elib_pg:query(Conn,
                <<"SELECT last_partition_seq, (SELECT count(*) FROM public.msg_store_staging "
                  "WHERE type='c2c' AND msg_id=$3) AS staged FROM public.msg_journal_projector_checkpoint "
                  "WHERE consumer_id=$1 AND partition_key=$2">>, [?CONSUMER, Partition, MsgId]))
    after
        case Previous of
            {ok, Value} -> application:set_env(imboy, projector_timeout_ms, Value);
            undefined -> application:unset_env(imboy, projector_timeout_ms)
        end,
        {ok, _} = elib_pg:execute(Conn, <<"ROLLBACK">>, [])
    end.

await_worker(Conn, MsgId, Deadline) ->
    {ok, [Row]} = elib_pg:query(Conn,
        <<"SELECT processed_at IS NOT NULL AS done,error_msg FROM public.msg_store_staging "
          "WHERE type='c2c' AND msg_id=$1">>, [MsgId]),
    case Row of
        #{<<"done">> := true, <<"error_msg">> := null} -> ok;
        #{<<"error_msg">> := Error} when Error =/= null -> error({journal_worker_failed, Error});
        _ ->
            ?assert(erlang:monotonic_time(millisecond) < Deadline),
            timer:sleep(20),
            await_worker(Conn, MsgId, Deadline)
    end.
