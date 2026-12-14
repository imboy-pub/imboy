-module(msg_s2c_delete_pg_checks).
-export([run/1]).
-include_lib("eunit/include/eunit.hrl").

%% Run in a disposable loopback database. Connections share a fresh, private
%% database so a surviving observer can verify the killed worker rolled back.
run(Port) when is_integer(Port) ->
    Opts = #{
        host => "127.0.0.1",
        port => Port,
        database => "postgres",
        username => "test",
        codecs => [{epgsql_codec_rfc3339_bin, []}]
    },
    {ok, Admin} = epgsql:connect(Opts),
    Database = "s223_test_" ++ integer_to_list(erlang:unique_integer([positive])),
    ddl(Admin, "CREATE DATABASE " ++ Database),
    DataOpts = Opts#{database => Database},
    {ok, C} = epgsql:connect(DataOpts),
    Schema = "public",
    Modules = [
        pooler,
        config_ds,
        imboy_journal,
        imboy_dependency_guard,
        elib_log,
        msg_store_ds,
        message_ds,
        micro_community_access_repo,
        organization_resource_access_repo,
        msg_journal_c2g_cutover_repo,
        msg_history_projection_repo
    ],
    [meck:new(M, [no_link, non_strict]) || M <- Modules],
    try
        meck:expect(config_ds, env, fun(sql_driver) -> s2c_fixture end),
        meck:expect(imboy_dependency_guard, run, fun(pgsql, F, _) -> F(infinity) end),
        meck:expect(pooler, take_member, fun(_) ->
            case get(s223_worker_connection) of
                undefined -> C;
                WorkerC -> WorkerC
            end
        end),
        meck:expect(pooler, return_member, fun(_, _) -> ok end),
        meck:expect(pooler, return_member, fun(_, _, _) -> ok end),
        meck:expect(elib_log, internal_log, fun(_, _, _, _) -> ok end),
        meck:expect(elib_log, internal_log, fun(_, _, _, _, _) -> ok end),
        meck:expect(msg_store_ds, enqueue, fun(_, _, _) -> ok end),
        meck:expect(message_ds, assemble_msg, fun(_, _, _, P, I, _, A, _) ->
            P#{<<"id">> => I, <<"action">> => A}
        end),
        meck:expect(message_ds, assemble_s2c, fun(I, A, _) ->
            #{<<"id">> => I, <<"action">> => A}
        end),
        meck:expect(message_ds, send_next, fun(_, _, _, _) -> ok end),
        meck:expect(imboy_journal, verify_s2c_delete, fun(_, _) -> {ok, ok, fixture} end),
        meck:expect(imboy_journal, checkpoint_position, fun(_, _) -> {ok, {{1, 1}, 10}, fixture} end),
        ok = elib_tsid:init(#{dc_id => 0, node_id => 1}),
        ddl(
            C,
            "CREATE TABLE msg_c2c(msg_id text PRIMARY KEY,from_id bigint,to_id bigint,conv_seq bigint)"
        ),
        ddl(C, "CREATE TABLE msg_c2g(msg_id varchar(40) PRIMARY KEY,from_id bigint,to_id bigint)"),
        ddl(
            C,
            "CREATE TABLE msg_c2g_timeline(to_uid bigint,to_gid bigint,msg_id text,conv_seq bigint)"
        ),
        ddl(
            C,
            "CREATE TABLE msg_store_staging(id bigint PRIMARY KEY,type text,msg_id text,"
            "msg_type text,action text,e2ee jsonb,payload jsonb,from_id bigint,to_id bigint,"
            "created_at timestamptz,server_ts timestamptz,accepted_at timestamptz,retry_count int,"
            "processed_at timestamptz,conv_seq bigint,UNIQUE(type,msg_id),"
            "CONSTRAINT reject_member CHECK(type <> 's2c' OR "
            "(action <> 'C2C_DEL_EVERYONE' OR to_id <> 4) AND "
            "(action <> 'C2G_DEL_EVERYONE' OR to_id <> 3)))"
        ),
        ddl(
            C,
            "CREATE TABLE msg_journal_projector_checkpoint(consumer_id text,partition_key text,"
            "last_partition_seq bigint,updated_at timestamptz,PRIMARY KEY(consumer_id,partition_key))"
        ),
        ddl(
            C,
            "CREATE TABLE msg_journal_c2c_cutover(partition_key text,cutover_epoch bigint,"
            "conv_start_seq bigint,journal_start_seq bigint,state text)"
        ),
        ddl(
            C,
            "CREATE TABLE msg_journal_c2g_cutover(group_id bigint,cutover_epoch bigint,pg_high_water_seq bigint)"
        ),
        %% C2G 源定位经 recipient snapshot 取 conv_seq（msg_s2c_delete_repo:source_sequence/6）。
        ddl(
            C,
            "CREATE TABLE msg_c2g_recipient_snapshot(msg_id varchar(40),from_id bigint,"
            "to_gid bigint,conv_seq bigint,recipient_uids bigint[],created_at timestamptz,"
            "PRIMARY KEY(msg_id,to_gid))"
        ),
        {ok, Sql} = file:read_file("priv/migrations/00000322_s2c_delete_tombstone.up.sql"),
        %% Fresh disposable cluster has no deployment roles.
        ddl(C, "CREATE ROLE v5_fn_owner"),
        ddl(C, "CREATE ROLE v5_app_runtime"),
        Results = epgsql:squery(C, Sql),
        true = lists:all(
            fun
                ({ok, _, _}) -> true;
                (_) -> false
            end,
            Results
        ),
        {ok, 1} = epgsql:squery(C, "INSERT INTO msg_c2c VALUES('old-c',1,4,10)"),
        {ok, 1} = epgsql:squery(C, "INSERT INTO msg_c2g VALUES('old-g',1,2)"),
        {ok, 3} = epgsql:squery(
            C, "INSERT INTO msg_c2g_timeline VALUES(1,2,'mine',11),(5,2,'mine',11),(4,2,'old-g',10)"
        ),
        {ok, 1} = epgsql:squery(
            C, "INSERT INTO msg_journal_c2c_cutover VALUES('c2c:1:4',1,10,1,'active')"
        ),
        {ok, 1} = epgsql:squery(C, "INSERT INTO msg_journal_c2g_cutover VALUES(2,1,9)"),
        %% c2g 历史窗口 start_seq = GREATEST(gmg.start_seq, pg_high_water+rejoin_pos+1)。
        ddl(
            C,
            "CREATE TABLE msg_journal_c2g_member_rejoin(group_id bigint,user_id bigint,"
            "cutover_epoch bigint,member_version bigint,journal_position bigint,"
            "PRIMARY KEY(group_id,user_id,cutover_epoch,member_version))"
        ),
        {ok, 2} = epgsql:squery(
            C,
            "INSERT INTO msg_journal_c2g_member_rejoin VALUES(2,1,1,1,0),(2,5,1,1,0)"
        ),
        {ok, 2} = epgsql:squery(
            C,
            "INSERT INTO msg_c2g_recipient_snapshot VALUES"
            "('old-g',1,2,10,'{1,3,4,5}',NOW()),('mine',1,2,11,'{1,5}',NOW())"
        ),
        Direct = event(<<"C2C_DEL_EVERYONE">>, 4, <<"old-c">>, [1, 4], <<"c2c:1:4">>, 1, 1),
        Group = event(<<"C2G_DEL_EVERYONE">>, 2, <<"old-g">>, [1, 3, 4, 5], <<"c2g:2">>, 1, 1),
        Mine = event(<<"C2G_DEL_FOR_ME">>, 2, <<"mine">>, [1], <<"c2g:2">>, 2, 2),
        meck:expect(imboy_journal, checkpoint_position, fun(_, _) -> {ok, 0, fixture} end),
        ?assertEqual({error, s2c_source_checkpoint_pending}, project(Direct)),
        meck:expect(imboy_journal, checkpoint_position, fun(_, _) -> {ok, {{1, 1}, 10}, fixture} end),
        ?assertEqual({error, s2c_source_projection_pending}, project(Direct)),
        {ok, 2} = epgsql:squery(
            C,
            "INSERT INTO msg_journal_projector_checkpoint VALUES"
            "('test','c2c:1:4',3,NOW()),('test','c2g:2',2,NOW())"
        ),
        {ok, 1} = epgsql:squery(
            C, "INSERT INTO msg_store_staging(id,msg_id,type,conv_seq) VALUES(1,'old-c','c2c',10)"
        ),
        ?assertEqual({error, s2c_source_staging_pending}, project(Direct)),
        {ok, 1} = epgsql:squery(C, "UPDATE msg_store_staging SET processed_at=NOW()"),
        [
            begin
                ?assertMatch(
                    {error, {delete_notice_stage, {error, _, <<"23514">>, _, _, _}}}, project(E)
                ),
                ?assertEqual([{<<"1">>, <<"1">>, <<"0">>, <<"0">>}], state(C)),
                ?assertNot(meck:called(message_ds, send_next, '_')),
                io:format(
                    "PG_PROJECT_ABORT case=~p sqlstate=23514 originals=2 notices=0 checkpoint=0~n",
                    [A]
                )
            end
         || {A, E} <- [{c2c, Direct}, {c2g_second_member, Group}]
        ],
        ddl(C, "ALTER TABLE msg_store_staging DROP CONSTRAINT reject_member"),
        crash_before_commit(
            DataOpts,
            Schema,
            fun(Tx) ->
                msg_s2c_delete_projection:project(
                    Tx, <<"test">>, maps:get(partition_key, Group), 1, Group
                )
            end,
            C
        ),
        ok = project(Group),
        %% A committed group delete must leave the direct-message row intact.
        ?assertEqual([{<<"1">>, <<"0">>, <<"4">>, <<"1">>}], state(C)),
        ok = project(Direct),
        ?assertEqual([{<<"0">>, <<"0">>, <<"6">>, <<"2">>}], state(C)),
        ok = project(Group),
        ok = project(Direct),
        ok = project(Mine),
        ok = project(Mine),
        %% WAL deletes fan out at Ra commit (wal_delivers/2 gates this lane off):
        %% the PG projection must stage rows for late devices but never
        %% double-deliver under the PG id.
        ?assertNot(meck:called(message_ds, send_next, '_')),
        {ok, _, [{1, <<"4">>}, {4, <<"4">>}]} = epgsql:equery(
            C,
            "SELECT to_id,payload->>'peer_id' FROM msg_store_staging "
            "WHERE action='C2C_DEL_EVERYONE' ORDER BY to_id"
        ),
        {ok, _, [{1, <<"2">>, <<"2">>}]} = epgsql:equery(
            C,
            "SELECT to_id,payload->>'gid',payload->>'to' FROM msg_store_staging WHERE action='C2G_DEL_FOR_ME'"
        ),
        {ok, _, [{5}]} = epgsql:equery(C, "SELECT to_uid FROM msg_c2g_timeline"),
        {ok, _, GroupRows} = epgsql:equery(
            C,
            "SELECT to_id,msg_id FROM msg_store_staging "
            "WHERE action='C2G_DEL_EVERYONE' ORDER BY to_id"
        ),
        ?assertEqual(
            [
                {U, msg_s2c_ds:deterministic_msg_id(maps:get(event_id, Group), U)}
             || U <- [1, 3, 4, 5]
            ],
            GroupRows
        ),
        test_history(C),
        test_recipient_status(C),
        %% An ACK-cleaned original still has its authenticated source witness
        %% and projected source checkpoint, even when archive is disabled.
        Cleared = event(<<"C2C_DEL_EVERYONE">>, 4, <<"gone">>, [1, 4], <<"c2c:1:4">>, 3, 2),
        ok = project(Cleared),
        ok = project(Cleared),
        ?assertNot(meck:called(message_ds, send_next, '_')),
        io:format(
            "PG_PROJECT_COMMIT direct=2 group=4 private=1 archive_cleaned=2; actor_included=true peer_scope=verified; duplicate_sends=0; group=~p~n",
            [GroupRows]
        ),
        ok
    after
        [meck:unload(M) || M <- Modules],
        epgsql:close(C),
        ddl(Admin, "DROP DATABASE " ++ Database),
        epgsql:close(Admin)
    end.

event(Action, Scope, Target, Audience, Source, SourceSeq, Seq) ->
    Id = imboy_journal_s2c_delete:event_id(<<"test">>, 1, Action, 1, Scope, Target),
    Body = #{
        action => Action,
        actor => 1,
        scope => Scope,
        target => Target,
        recipients => Audience,
        source_partition => Source,
        source_seq => SourceSeq,
        source_epoch => 1,
        source_index => 17,
        tenant => <<"test">>
    },
    #{
        event_type => <<"message.s2c.delete.v1">>,
        schema_version => 1,
        event_id => Id,
        idempotency_key => Id,
        partition_key => <<"s2cdel:", Source/binary>>,
        partition_seq => Seq,
        producer_id => <<"1">>,
        payload => term_to_binary(Body, [deterministic, {minor_version, 2}])
    }.

project(Event) ->
    msg_journal_c2c_projector_callback:project_batch(<<"test">>, maps:get(partition_key, Event), [
        Event
    ]).

test_history(C) ->
    ddl(
        C,
        "CREATE TABLE msg_store(conv_key text,msg_id text,conv_seq bigint,chat_type varchar(3),"
        "msg_type text,from_id bigint,to_id bigint,group_id bigint,e2ee jsonb,sender_did text,"
        "payload text,created_at timestamptz,server_ts timestamptz,accepted_at timestamptz,expire_at timestamptz)"
    ),
    {ok, 4} = epgsql:squery(
        C,
        "INSERT INTO msg_store(conv_key,msg_id,conv_seq,chat_type) VALUES"
        "('c2c:1:4','old-c',10,'c2c'),('c2g:2','old-g',10,'c2g'),"
        "('c2g:2','mine',11,'c2g'),('c2g:2','unrelated',12,'c2g')"
    ),
    ddl(
        C,
        "CREATE TABLE group_member_generation(group_id bigint,user_id bigint,generation_no bigint,start_seq bigint,end_seq bigint)"
    ),
    ddl(C, "CREATE TABLE group_member(group_id bigint,user_id bigint,status int)"),
    ddl(C, "CREATE TABLE public.\"group\"(id bigint,status int)"),
    {ok, 1} = epgsql:squery(C, "INSERT INTO public.\"group\" VALUES(2,1)"),
    {ok, 2} = epgsql:squery(C, "INSERT INTO group_member VALUES(2,1,1),(2,5,1)"),
    {ok, 2} = epgsql:squery(
        C, "INSERT INTO group_member_generation VALUES(2,1,1,1,NULL),(2,5,1,1,NULL)"
    ),
    %% Focus on the actual SELECTs, limits, cursors and transaction paths.
    %% Independent ACL predicates and edit/revoke postprocessing are fixtures.
    meck:expect(micro_community_access_repo, predicate_sql, fun(_, _) -> <<"true">> end),
    meck:expect(msg_journal_c2g_cutover_repo, active_member_sql, fun(_, _) -> <<"true">> end),
    %% c2g 历史窗口经 history_window_sql() 组装 current_member_sql/2 谓词；
    %% 独立 ACL 谓词按本套件约定以夹具替代。
    meck:expect(msg_journal_c2g_cutover_repo, current_member_sql, fun(_, _) -> <<"true">> end),
    meck:expect(msg_journal_c2g_cutover_repo, epoch_sql, fun(_) -> <<"1::bigint">> end),
    meck:expect(msg_journal_c2g_cutover_repo, current_member, fun(2, _, 1) -> ok end),
    meck:expect(msg_journal_c2g_cutover_repo, current_member, fun(2, _, 1, _) -> ok end),
    meck:expect(msg_history_projection_repo, project_history_result, fun(R) -> R end),
    meck:expect(msg_history_projection_repo, project_history_rows, fun(_, Rows, _) -> Rows end),
    {ok, []} = msg_archive_repo:get_history(<<"c2c:1:4">>, 0, 10),
    {ok, []} = msg_archive_repo:history_context(<<"c2g:2">>, <<"mine">>, 3, <<"c2g">>, 1, 2, 1),
    [
        begin
            Key = <<"c2g:2">>,
            {ok, Rows, 12, []} = msg_archive_repo:safe_history(
                Key, 0, 10, <<"c2g">>, 2, {group_reader, Uid, 10}
            ),
            ?assertEqual(Expected, ids(Rows)),
            {ok, Rows, 12, false} = msg_archive_repo:backfill(
                Key, 0, 10, <<"c2g">>, 2, {group_reader, Uid, 10}
            ),
            {ok, Batch} = msg_archive_repo:get_history_batch(
                [{Key, 0, {group_reader, Uid, 2}}], 10
            ),
            ?assertEqual(Expected, ids(Batch)),
            {ok, Context} = msg_archive_repo:history_context(
                Key, <<"unrelated">>, 3, <<"c2g">>, Uid, 2, 10
            ),
            ?assertEqual(Expected, ids(Context))
        end
     || {Uid, Expected} <- [{1, [<<"unrelated">>]}, {5, [<<"mine">>, <<"unrelated">>]}]
    ],
    io:format(
        "PG_READ_FILTER get_history=pass context=pass safe_history=pass backfill=pass batch=pass private_actor=denied private_peer=visible~n"
    ).

ids(Rows) -> [maps:get(<<"msg_id">>, R) || R <- Rows].

test_recipient_status(C) ->
    meck:expect(organization_resource_access_repo, group_predicate_sql, fun(_, _) -> <<"true">> end),
    ?assertEqual({ok, true}, msg_s2c_delete_repo:recipient_allowed(2, 1)),
    {ok, 1} = epgsql:squery(C, "UPDATE group_member SET status=0 WHERE user_id=1"),
    ?assertEqual({ok, false}, msg_s2c_delete_repo:recipient_allowed(2, 1)),
    {ok, 1} = epgsql:squery(C, "UPDATE group_member SET status=1 WHERE user_id=1"),
    {ok, 1} = epgsql:squery(C, "UPDATE public.\"group\" SET status=0 WHERE id=2"),
    ?assertEqual({ok, false}, msg_s2c_delete_repo:recipient_allowed(2, 1)),
    {ok, 1} = epgsql:squery(C, "UPDATE public.\"group\" SET status=1 WHERE id=2"),
    ddl(C, "ALTER TABLE group_member RENAME TO unavailable_members"),
    ?assertMatch({error, _}, msg_s2c_delete_repo:recipient_allowed(2, 1)),
    ddl(C, "ALTER TABLE unavailable_members RENAME TO group_member"),
    ?assertEqual({ok, true}, msg_s2c_delete_repo:recipient_allowed(2, 1)),
    io:format(
        "PG_DELIVERY_AUTH active=allow removed_member=deny dissolved_group=deny db_failure=error recovered=allow~n"
    ).

%% Kill after staging the last recipient and before the checkpoint/COMMIT.
%% Its linked epgsql connection dies. A second connection observes durable state.
crash_before_commit(Opts, Schema, Group, Observer) ->
    Parent = self(),
    {Worker, Monitor} = spawn_monitor(fun() ->
        {ok, WorkerConn} = epgsql:connect(Opts),
        true = link(WorkerConn),
        ddl(WorkerConn, "SET search_path TO " ++ Schema),
        put(s223_worker_connection, WorkerConn),
        elib_pg:with_tx(fun(Tx) ->
            ok = Group(Tx),
            Parent ! {ready_to_commit, self(), WorkerConn},
            receive
                proceed -> error(unexpected_commit)
            end
        end)
    end),
    Conn =
        receive
            {ready_to_commit, Worker, WC} -> WC;
            {'DOWN', Monitor, process, Worker, Early} -> error({worker_before_commit, Early})
        after 3000 -> error(worker_not_ready)
        end,
    Ref = monitor(process, Conn),
    exit(Worker, kill),
    receive
        {'DOWN', Monitor, process, Worker, killed} -> ok
    after 3000 -> error(worker_alive)
    end,
    receive
        {'DOWN', Ref, process, Conn, _} -> ok
    after 3000 -> error(connection_alive)
    end,
    ?assertEqual([{<<"1">>, <<"1">>, <<"0">>, <<"0">>}], state(Observer)),
    ?assertNot(meck:called(message_ds, send_next, '_')),
    io:format("PG_BEAM_CRASH_BEFORE_COMMIT originals=2 notices=0 checkpoint=0 sends=0~n").

ddl(C, Sql) ->
    {ok, _, _} = epgsql:squery(C, Sql),
    ok.

state(C) ->
    {ok, _, Rows} = epgsql:squery(
        C,
        "SELECT (SELECT count(*) FROM msg_c2c),"
        "(SELECT count(*) FROM msg_c2g),(SELECT count(*) FROM msg_store_staging WHERE type='s2c'),"
        "(SELECT coalesce(sum(last_partition_seq),0) FROM public.msg_journal_projector_checkpoint "
        "WHERE partition_key LIKE 's2cdel:%')"
    ),
    Rows.
