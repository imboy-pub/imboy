%% Migration 108/109, group attachment/action ACL, and room-key member snapshot
%% PostgreSQL integration coverage.
%% The harness provisions a one-shot marker database (inttest_marker_db recipe,
%% env prefix IMBOY_INTTEST, full migration chain to current head); any
%% provisioning failure fails the suite explicitly — no silent skip.

-module(group_attachment_acl_integration_tests).

-include_lib("eunit/include/eunit.hrl").
-include_lib("epgsql/include/epgsql.hrl").
-export([projection_hint_matrix/1]).

-define(USER_CURRENT, 91080101).
-define(USER_NEW, 91080102).
-define(GROUP_A, 91080201).
-define(GROUP_B, 91080202).
-define(KEY_CALLER, 91081101).
-define(KEY_OTHER, 91081102).
-define(KEY_GROUP, 91081201).
-define(KEY_MEMBER_LIMIT_GROUP, 91081202).
-define(KEY_DEVICE_LIMIT_GROUP, 91081203).
-define(KEY_PROBE_LIMIT, 4097).

group_attachment_acl_postgres_test_() ->
    {timeout, 240, {setup, fun setup/0, fun cleanup/1, fun run/1}}.

setup() ->
    %% 一次性 marker 库（inttest_marker_db 配方）：env 覆盖（<= imboy.pg_conf
    %% 回退）→ 建库 → 12 扩展 → erlang_migrate:up 全链；任一失败显式 error。
    inttest_marker_db:provision(#{env_prefix => <<"IMBOY_INTTEST">>}).

cleanup(State) ->
    inttest_marker_db:release(State).

run(State) ->
    Conn = maps:get(conn, State),
    [
        {timeout, 240,
            ?_test(begin
                c2g_boundary_migration_matrix(Conn),
                group_session_attestation_migration_matrix(Conn),
                historical_migration_roundtrip(),
                authorization_matrix(Conn),
                legacy_anchor_fallback_matrix(Conn),
                action_recipient_matrix(Conn),
                member_public_keys_matrix(Conn),
                projection_hint_matrix(State)
            end)}
    ].

group_session_attestation_migration_matrix(Conn) ->
    Up = read_migration("priv/migrations/00000112_e2ee_group_session_attestation.up.sql"),
    Down = read_migration("priv/migrations/00000112_e2ee_group_session_attestation.down.sql"),
    ok = squery(Conn, Down),
    ?assert(table_exists(Conn, <<"e2ee_group_session_attestation">>)),
    ?assert(table_exists(Conn, <<"e2ee_group_session_member">>)),
    ok = squery(Conn, Up),
    ok = squery(Conn, Up),
    ?assert(table_exists(Conn, <<"e2ee_group_session_attestation">>)),
    ?assert(table_exists(Conn, <<"e2ee_group_session_member">>)).

c2g_boundary_migration_matrix(Conn) ->
    Up = read_migration("priv/migrations/00000111_c2g_request_recipient_boundary.up.sql"),
    Down = read_migration("priv/migrations/00000111_c2g_request_recipient_boundary.down.sql"),

    ok = squery(Conn, Down),
    ?assert(table_column_exists(Conn, <<"msg_c2g_timeline">>, <<"conv_seq">>)),
    ?assert(table_exists(Conn, <<"msg_c2g_request_ledger">>)),
    ?assert(table_exists(Conn, <<"msg_c2g_recipient_snapshot">>)),
    seed_legacy_c2g_staging(Conn),

    ok = squery(Conn, Up),
    ?assert(table_column_exists(Conn, <<"msg_c2g_timeline">>, <<"conv_seq">>)),
    ?assertEqual(
        ?GROUP_A,
        scalar(Conn, <<"SELECT to_id FROM msg_store_staging WHERE msg_id='ga-legacy-c2g'">>)
    ),
    ?assertEqual(
        1,
        scalar(Conn, <<"SELECT conv_seq FROM msg_store_staging WHERE msg_id='ga-legacy-c2g'">>)
    ),
    ?assertEqual(
        [?USER_CURRENT, ?USER_NEW],
        scalar(
            Conn,
            <<"SELECT recipient_uids FROM msg_c2g_recipient_snapshot ",
                "WHERE msg_id='ga-legacy-c2g'">>
        )
    ),
    Hash = ledger_hash(Conn),

    ok = squery(Conn, <<
        "UPDATE msg_store_staging SET "
        "payload=jsonb_set(jsonb_set(payload,'{server_ts}','\"new-top\"'::jsonb),"
        "'{payload,server_ts}','\"new-nested\"'::jsonb), "
        "server_ts='2026-09-11T01:00:00Z' WHERE msg_id='ga-legacy-c2g'"
    >>),
    ok = squery(Conn, Up),
    ?assertEqual(Hash, ledger_hash(Conn)),

    assert_migration_rejects_change(
        Conn,
        Up,
        <<"UPDATE msg_store_staging SET action='message_edit_ack' ",
            "WHERE msg_id='ga-legacy-c2g'">>,
        <<"UPDATE msg_store_staging SET action='' WHERE msg_id='ga-legacy-c2g'">>
    ),
    assert_migration_rejects_change(
        Conn,
        Up,
        <<"UPDATE msg_store_staging SET payload=jsonb_set(payload,'{body}','\"changed\"'::jsonb) ",
            "WHERE msg_id='ga-legacy-c2g'">>,
        <<"UPDATE msg_store_staging SET payload=jsonb_set(payload,'{body}','\"same\"'::jsonb) ",
            "WHERE msg_id='ga-legacy-c2g'">>
    ),
    assert_migration_rejects_change(
        Conn,
        Up,
        <<"UPDATE msg_store_staging SET e2ee='{\"alg\":\"changed\"}'::jsonb ",
            "WHERE msg_id='ga-legacy-c2g'">>,
        <<"UPDATE msg_store_staging SET e2ee=NULL WHERE msg_id='ga-legacy-c2g'">>
    ),
    assert_migration_rejects_change(
        Conn,
        Up,
        <<"UPDATE msg_store_staging SET sender_did='did-changed' ",
            "WHERE msg_id='ga-legacy-c2g'">>,
        <<"UPDATE msg_store_staging SET sender_did='did-legacy' ", "WHERE msg_id='ga-legacy-c2g'">>
    ),
    assert_migration_rejects_change(
        Conn,
        Up,
        <<"UPDATE msg_store_staging SET payload=payload-'to' WHERE msg_id='ga-legacy-c2g'">>,
        <<"UPDATE msg_store_staging SET payload=jsonb_set(payload,'{to}','\"91080201\"'::jsonb) ",
            "WHERE msg_id='ga-legacy-c2g'">>
    ),
    assert_migration_rejects_change(
        Conn,
        Up,
        <<"UPDATE msg_store_staging SET to_id=91080202 WHERE msg_id='ga-legacy-c2g'">>,
        <<"UPDATE msg_store_staging SET to_id=91080201 WHERE msg_id='ga-legacy-c2g'">>
    ),
    assert_formal_staging_conflict_is_rejected(Conn, Up),
    ok = squery(Conn, Up),

    ok = squery(Conn, Down),
    ?assert(table_column_exists(Conn, <<"msg_c2g_timeline">>, <<"conv_seq">>)),
    ?assertEqual(Hash, ledger_hash(Conn)),
    ?assert(table_exists(Conn, <<"msg_c2g_recipient_snapshot">>)),
    ok = squery(Conn, Up),
    ?assertEqual(Hash, ledger_hash(Conn)).

seed_legacy_c2g_staging(Conn) ->
    %% legacy 行模拟的是迁移 111 之前（conv_seq 尚不存在）的世界；迁移
    %% 255/256 的 forward source capture 触发器后于该世界，会以 23514
    %% 拒绝 NULL conv_seq 的 legacy 插入。种子期间临时停用用户触发器，
    %% 插入后恢复（111 自身的触发器在 Up 时新创建，不受影响）。
    squery(Conn, <<
        "CREATE TABLE IF NOT EXISTS msg_store_staging ("
        "id bigint PRIMARY KEY,type varchar(10) NOT NULL,msg_id varchar(50) NOT NULL,"
        "msg_type varchar(50),action varchar(50),e2ee jsonb,sender_did varchar(128),"
        "conv_seq bigint,payload jsonb NOT NULL,from_id bigint NOT NULL,to_id bigint,"
        "to_id_list bigint[],created_at timestamptz NOT NULL,server_ts timestamptz NOT NULL,"
        "retry_count integer NOT NULL DEFAULT 0,processed_at timestamptz,"
        "available_at timestamptz NOT NULL DEFAULT now(),error_msg text,"
        "UNIQUE(type,msg_id));"
        "ALTER TABLE msg_store_staging DISABLE TRIGGER USER;"
        "INSERT INTO msg_store_staging "
        "(id,type,msg_id,msg_type,action,e2ee,sender_did,conv_seq,payload,from_id,to_id,"
        "to_id_list,created_at,server_ts) VALUES "
        "(91080601,'c2g','ga-legacy-c2g','text','',NULL,'did-legacy',NULL,"
        "'{\"to\":\"91080201\",\"body\":\"same\",\"server_ts\":\"old-top\","
        "\"payload\":{\"server_ts\":\"old-nested\"}}'::jsonb,"
        "91080101,NULL,ARRAY[91080101,91080102]::bigint[],"
        "'2026-09-11T00:00:00Z','2026-09-11T00:00:00Z');"
        "ALTER TABLE msg_store_staging ENABLE TRIGGER USER;"
    >>).

ledger_hash(Conn) ->
    scalar(
        Conn,
        <<"SELECT encode(request_hash,'hex') FROM msg_c2g_request_ledger ",
            "WHERE msg_id='ga-legacy-c2g'">>
    ).

assert_migration_rejects_change(Conn, Up, ChangeSql, RestoreSql) ->
    ok = squery(Conn, ChangeSql),
    ?assert(migration_fails(Conn, Up)),
    ok = squery(Conn, RestoreSql).

assert_formal_staging_conflict_is_rejected(Conn, Up) ->
    ok = squery(Conn, <<
        "INSERT INTO msg_c2g "
        "(id,topic_id,from_id,to_id,msg_id,msg_type,e2ee,payload,created_at,sender_did) VALUES "
        "(91080701,0,91080101,91080201,'ga-formal-conflict','text',NULL,"
        "'{\"to\":\"91080201\",\"body\":\"same\"}'::jsonb,"
        "'2026-09-11T02:00:00Z','did-formal');"
        "INSERT INTO msg_store_staging "
        "(id,type,msg_id,msg_type,action,e2ee,sender_did,conv_seq,payload,from_id,to_id,"
        "to_id_list,created_at,server_ts) VALUES "
        "(91080702,'c2g','ga-formal-conflict','text','',NULL,'did-formal',2,"
        "'{\"to\":\"91080201\",\"body\":\"same\"}'::jsonb,"
        "91080102,91080201,ARRAY[91080101,91080102]::bigint[],"
        "'2026-09-11T02:00:00Z','2026-09-11T02:00:00Z')"
    >>),
    ?assert(migration_fails(Conn, Up)),
    ok = squery(Conn, <<
        "DELETE FROM msg_store_staging WHERE msg_id='ga-formal-conflict';"
        "DELETE FROM msg_c2g WHERE msg_id='ga-formal-conflict'"
    >>).

migration_fails(Conn, Sql) ->
    case epgsql:squery(Conn, Sql) of
        {error, _} ->
            true;
        Results when is_list(Results) ->
            lists:any(
                fun
                    ({error, _}) -> true;
                    (_) -> false
                end,
                Results
            );
        _ ->
            false
    end.

historical_migration_roundtrip() ->
    %% 108 回滚必须独立于 head 的 V5 依赖；ACL 业务仍在原 head 库验证。
    %% Isolate 108's rollback from later V5 dependencies and the head ACL fixture.
    State = inttest_marker_db:provision(#{
        env_prefix => <<"IMBOY_INTTEST">>, migration_target => 108
    }),
    Conn = maps:get(conn, State),
    try
        migration_roundtrip_and_backfill(Conn),
        MigConfig = #{conn => Conn, dir => "priv/migrations", strict => true},
        ok = erlang_migrate:up(MigConfig),
        ?assertEqual(
            {ok, inttest_marker_db:migration_head(), false},
            erlang_migrate:version(MigConfig)
        ),
        assert_migration_objects(Conn),
        ?assertEqual(
            91080401,
            scalar(Conn, <<"SELECT group_file_id FROM attachment WHERE id = 91080501">>)
        ),
        ?assertEqual(
            1,
            scalar(Conn, <<"SELECT anchor_conv_seq FROM attachment WHERE id = 91080502">>)
        )
    after
        inttest_marker_db:release(State)
    end.

migration_roundtrip_and_backfill(Conn) ->
    MigConfig = #{conn => Conn, dir => "priv/migrations", strict => true},
    ?assertEqual({ok, 108, false}, erlang_migrate:version(MigConfig)),
    ok = erlang_migrate:goto(MigConfig, 107),
    ?assertEqual({ok, 107, false}, erlang_migrate:version(MigConfig)),
    ?assertNot(column_exists(Conn, <<"anchor_msg_id">>)),
    ?assertNot(column_exists(Conn, <<"anchor_conv_seq">>)),
    ?assertNot(column_exists(Conn, <<"group_file_id">>)),

    seed_legacy_backfill_rows(Conn),
    ok = erlang_migrate:goto(MigConfig, 108),
    ?assertEqual({ok, 108, false}, erlang_migrate:version(MigConfig)),
    assert_migration_objects(Conn),
    ?assertEqual(
        91080401,
        scalar(Conn, <<
            "SELECT group_file_id FROM attachment WHERE id = 91080501"
        >>)
    ),
    ?assertEqual(
        1,
        scalar(Conn, <<
            "SELECT anchor_conv_seq FROM attachment WHERE id = 91080502"
        >>)
    ),

    ok = erlang_migrate:goto(MigConfig, 107),
    ?assertEqual({ok, 107, false}, erlang_migrate:version(MigConfig)),
    ?assertNot(column_exists(Conn, <<"anchor_msg_id">>)),
    ok = erlang_migrate:goto(MigConfig, 108),
    ?assertEqual({ok, 108, false}, erlang_migrate:version(MigConfig)),
    assert_migration_objects(Conn),
    assert_constraints_reject_invalid_rows(Conn).

assert_constraints_reject_invalid_rows(Conn) ->
    ?assertMatch(
        {error, #error{code = <<"23514">>}},
        epgsql:equery(
            Conn,
            <<"UPDATE attachment SET anchor_conv_seq = 0 WHERE id = 91080502">>
        )
    ),
    ?assertMatch(
        {error, #error{code = <<"23514">>}},
        epgsql:equery(
            Conn,
            <<"UPDATE attachment SET group_file_id = 91080401 WHERE id = 91080502">>
        )
    ).

seed_legacy_backfill_rows(Conn) ->
    ok = squery(Conn, <<
        "INSERT INTO \"user\" (id,password,account,reg_ip,reg_cosv) VALUES "
        "(91080191,'x','ga_migration_owner','127.0.0.1','x') ON CONFLICT DO NOTHING;"
        "INSERT INTO \"group\" (id,owner_uid,creator_uid,title,status) VALUES "
        "(91080291,91080191,91080191,'ga-migration',1) ON CONFLICT DO NOTHING;"
        "INSERT INTO group_file "
        "(id,group_id,file_id,file_name,file_size,file_type,file_category,file_url,uploader_id,status) "
        "VALUES (91080401,91080291,'legacy-prefix','legacy.png',1,'image/png','image',"
        "'legacy-prefix/legacy.png',91080191,0) ON CONFLICT DO NOTHING;"
        "INSERT INTO attachment "
        "(id,file_hash256,path,url,mime_type,creator_user_id,scope,scope_ref,status) VALUES "
        "(91080501,'ga-hash-501','legacy-prefix/legacy.png','legacy-prefix/legacy.png',"
        "'image/png',91080191,'group','91080291',1),"
        "(91080502,'ga-hash-502','legacy-prefix/not-legacy.png','legacy-prefix/not-legacy.png',"
        "'image/png',91080191,'group','91080291',1) ON CONFLICT DO NOTHING;"
    >>).

assert_migration_objects(Conn) ->
    ?assert(column_exists(Conn, <<"anchor_msg_id">>)),
    ?assert(column_exists(Conn, <<"anchor_conv_seq">>)),
    ?assert(column_exists(Conn, <<"group_file_id">>)),
    ?assert(constraint_exists(Conn, <<"ck_attachment_anchor_conv_seq">>)),
    ?assert(constraint_exists(Conn, <<"ck_attachment_group_anchor_kind">>)),
    ?assert(index_exists(Conn, <<"idx_attachment_group_anchor_pending">>)),
    ?assert(index_exists(Conn, <<"idx_gmg_group_text_user_open">>)).

authorization_matrix(Conn) ->
    ok = squery(Conn, <<"BEGIN">>),
    try
        seed_acl_rows(Conn),
        assert_active_generation(Conn),
        assert_leave_and_rejoin(Conn),
        assert_dissolved_group(Conn)
    after
        ok = squery(Conn, <<"ROLLBACK">>)
    end.

%% Exact production group view SQL, real current schema and runtime role.
%% The synthetic writer deliberately holds the materialized facts uncommitted
%% while a separate reader proves no early ACL grant. The real definer binds
%% the exact message/recipient snapshot/archive; normal ACL remains definitive.
projection_hint_matrix(#{conn := Conn} = State) ->
    Control = maps:get(control_conn, State, Conn),
    seed_acl_rows(Control),
    ok = squery(Control, <<
        "INSERT INTO msg_journal_c2g_cutover "
        "(group_id,cutover_epoch,pg_high_water_seq,member_baseline) "
        "VALUES(91080201,1,0,'{}');"
        "INSERT INTO c2g_attachment_reservation "
        "(attachment_id,msg_id,creator_user_id,group_id,object_key,request_hash) VALUES "
        "(91080513,'msg-ga/chat-null',91080101,91080201,'ga/chat-null',repeat('a',64)),"
        "(91080519,'msg-ga/unbound',91080101,91080201,'ga/unbound',repeat('b',64))"
    >>),
    verify_projection_roles(Control, Conn),
    Key = <<"ga/chat-null">>,
    ?assertEqual([{91080201, 1, 1, <<"pending">>}], projection_hint(
        Conn, Key, ?USER_CURRENT, 91080513, <<"91080201">>
    )),
    ?assertNot(allowed(Conn, Key, ?USER_CURRENT)),
    ?assertEqual([], projection_hint(Conn, Key, 999999, 91080513, <<"91080201">>)),
    ?assertEqual([], projection_hint(Conn, Key, ?USER_CURRENT, 91080519, <<"91080201">>)),
    ?assertEqual([], projection_hint(Conn, Key, ?USER_CURRENT, 91080513, <<"91080202">>)),
    ?assertEqual([], projection_hint(
        Conn, <<"ga/absent">>, ?USER_CURRENT, 91080513, <<"91080201">>
    )),
    ?assertNot(allowed(Conn, <<"ga/unbound">>, ?USER_CURRENT)),
    projection_writer_window(State, Key, 91080513, 91080777, 10, $a, false),
    ?assertEqual([{91080201, 1, 1, <<"committed">>}], projection_hint(
        Conn, Key, ?USER_CURRENT, 91080513, <<"91080201">>
    )),
    ?assert(allowed(Conn, Key, ?USER_CURRENT)),
    ?assertEqual([], projection_hint(Conn, Key, ?USER_NEW, 91080513, <<"91080201">>)),
    ?assertNot(allowed(Conn, Key, ?USER_NEW)),
    %% Both anchor and revocation become visible together in the second
    %% window. A valid earlier pending hint cannot authorize after revoke.
    projection_writer_window(State, <<"ga/unbound">>, 91080519, 91080778, 30, $b, true),
    ?assertEqual([], projection_hint(
        Conn, <<"ga/unbound">>, ?USER_CURRENT, 91080519, <<"91080201">>
    )),
    ?assertNot(allowed(Conn, <<"ga/unbound">>, ?USER_CURRENT)),
    ?assertNot(allowed(Conn, Key, ?USER_CURRENT)).

%% The attachment capability role is deliberately not the ordinary table
%% owner. The product's runtime login owns ordinary tables and inherits this
%% capability role after migration; SET ROLE to the bare role drops ownership.
verify_projection_roles(Control, Reader) ->
    ok = squery(Control, <<"SET ROLE v5_app_runtime">>),
    try
        ?assertMatch({ok, _, [{<<"v5_app_runtime">>}]}, epgsql:equery(
            Control, <<"SELECT current_role::text">>, []
        )),
        ?assertMatch({ok, _, [{91080513, <<"pending">>}]}, epgsql:equery(
            Control, <<"SELECT attachment_id,state FROM c2g_attachment_reservation WHERE attachment_id=91080513">>, []
        )),
        ?assertMatch({error, #error{code = <<"42501">>}}, epgsql:equery(
            Control, <<"SELECT object_key FROM c2g_attachment_reservation">>, []
        )),
        ?assertMatch({error, #error{code = <<"42501">>}}, epgsql:equery(
            Control, attachment_repo:group_access_sql(<<"public.attachment">>),
            [<<"ga/chat-null">>, ?USER_CURRENT]
        )),
        ?assertMatch({error, #error{code = <<"42501">>}}, epgsql:equery(
            Control, attachment_repo:group_view_projection_sql(<<"public.attachment">>),
            [<<"ga/chat-null">>, ?USER_CURRENT, 91080513, <<"91080201">>]
        ))
    after
        ok = squery(Control, <<"RESET ROLE">>)
    end,
    %% The normal marker suite can use its bootstrap owner. The dedicated
    %% target additionally supplies a separate real non-superuser login.
    case Reader =:= Control of
        true -> ok;
        false ->
            ?assertMatch({ok, _, [{true, true, true, true, true, false}]}, epgsql:equery(
                Reader, <<
                    "SELECT NOT (rolsuper OR rolcreatedb OR rolcreaterole OR rolreplication OR rolbypassrls),"
                    "pg_has_role(current_user,'v5_app_runtime','USAGE'),"
                    "has_table_privilege('public.group_member_generation','SELECT'),"
                    "has_column_privilege('public.c2g_attachment_reservation','attachment_id','SELECT'),"
                    "has_column_privilege('public.c2g_attachment_reservation','state','SELECT'),"
                    "has_column_privilege('public.c2g_attachment_reservation','object_key','SELECT') "
                    "FROM pg_roles WHERE rolname=current_user"
                >>, []
            )),
            io:format("GROUP_VIEW_REAL_NON_SUPER_RUNTIME_INHERITANCE_OK~n")
    end.

projection_writer_window(#{conn := Reader, server := Server, db := Db} = State, Key, Id, Row, Seq, Hex, Revoke) ->
    %% Fixture materialization uses the control writer, not the ordinary archive
    %% connection: the read target is intentionally independent of archive DDL
    %% permissions. The actual binding function executes under its runtime role.
    WriterOpts = maps:get(projection_writer_opts, State, inttest_marker_db:connect_opts(Server, Db)),
    Parent = self(),
    Token = make_ref(),
    {Pid, Mon} = spawn_monitor(fun() ->
        {ok, Writer} = inttest_marker_db:safe_connect(WriterOpts),
        try
            ok = squery(Writer, <<"BEGIN">>),
            Msg = <<"msg-", Key/binary>>,
            ok = equery(Writer, <<
                "INSERT INTO msg_c2g(id,topic_id,from_id,to_id,msg_id,msg_type,e2ee,payload,created_at,sender_did) "
                "VALUES($1,0,91080101,91080201,$2,'file',NULL,jsonb_build_object('uri',$3::text),now(),'qa-projection')"
            >>, [Row, Msg, Key]),
            ok = equery(Writer, <<
                "INSERT INTO msg_store(id,chat_type,conv_key,conv_seq,msg_id,msg_type,from_id,group_id,payload,created_at,server_ts) "
                "VALUES($1,'c2g','c2g:91080201',$2,$3,'file',91080101,91080201,"
                "jsonb_build_object('uri',$4::text)::text,now(),now())"
            >>, [Row, Seq, Msg, Key]),
            ok = equery(Writer, <<
                "INSERT INTO msg_c2g_recipient_snapshot(msg_id,from_id,to_gid,conv_seq,recipient_uids,created_at) "
                "VALUES($1,91080101,91080201,$2,ARRAY[91080101]::bigint[],now())"
            >>, [Msg, Seq]),
            ok = squery(Writer, <<"SET LOCAL ROLE v5_app_runtime">>),
            ?assertMatch({ok, _, [{<<"v5_app_runtime">>}]}, epgsql:equery(
                Writer, <<"SELECT current_role::text">>, []
            )),
            ?assertMatch({ok, _, [{Id, true}]}, epgsql:equery(Writer, <<
                "SELECT * FROM public.fn_c2g_attachment_project($1,91080101,91080201,$2,$3,$4)"
            >>, [Msg, Seq, Key, binary:copy(<<Hex>>, 64)])),
            case Revoke of
                true ->
                    ok = squery(Writer, <<
                        "INSERT INTO msg_journal_c2g_member_revocation "
                        "(group_id,cutover_epoch,user_id,member_version,partition_seq) "
                        "VALUES(91080201,1,91080101,2,31)"
                    >>);
                false -> ok
            end,
            Parent ! {Token, uncommitted},
            receive
                {Token, commit} -> timer:sleep(250)
            after 5000 -> error(projection_fixture_commit_not_requested)
            end,
            ok = squery(Writer, <<"COMMIT">>),
            Parent ! {Token, committed}
        after
            epgsql:close(Writer)
        end
    end),
    try
        receive
            {Token, uncommitted} -> ok;
            {'DOWN', Mon, process, Pid, Reason} -> error({projection_fixture_writer, Reason})
        after 5000 -> error(projection_fixture_not_ready)
        end,
        ?assertEqual([{91080201, 1, 1, <<"pending">>}], projection_hint(
            Reader, Key, ?USER_CURRENT, Id, <<"91080201">>
        )),
        ?assertNot(allowed(Reader, Key, ?USER_CURRENT)),
        Pid ! {Token, commit},
        receive
            {Token, committed} -> ok;
            {'DOWN', Mon, process, Pid, Reason2} -> error({projection_fixture_writer, Reason2})
        after 5000 -> error(projection_fixture_not_committed)
        end,
        receive
            {'DOWN', Mon, process, Pid, normal} -> ok;
            {'DOWN', Mon, process, Pid, Reason3} -> error({projection_fixture_writer, Reason3})
        after 5000 -> error(projection_fixture_not_closed)
        end
    after
        case is_process_alive(Pid) of
            true -> exit(Pid, kill);
            false -> ok
        end,
        erlang:demonitor(Mon, [flush])
    end.

projection_hint(Conn, Key, Uid, Id, Scope) ->
    {ok, _, Rows} = epgsql:equery(
        Conn, attachment_repo:group_view_projection_sql(<<"public.attachment">>),
        [Key, Uid, Id, Scope]
    ),
    Rows.

%% 旧客户端兜底绑定（purpose="attachment" 旧合同不落 anchor_msg_id）：
%% bind_group_attachment_anchors/6 在 anchor_msg_id 零命中时按 payload
%% object_key 补绑；绑定后群成员 ACL 放行（世代边界 start_seq 仍生效）。
legacy_anchor_fallback_matrix(Conn) ->
    %% 纯函数面：payload 形状提取
    ?assertEqual(
        [<<"k1">>],
        msg_store_repo:payload_object_keys(#{
            <<"object_key">> => <<"k1">>, <<"name">> => <<"x.png">>
        })
    ),
    ?assertEqual(
        [<<"a">>, <<"b">>],
        msg_store_repo:payload_object_keys(#{
            <<"images">> => [#{<<"object_key">> => <<"a">>}, #{<<"object_key">> => <<"b">>}]
        })
    ),
    ?assertEqual(
        [],
        msg_store_repo:payload_object_keys(#{<<"text">> => <<"plain">>})
    ),
    ?assertEqual([], msg_store_repo:payload_object_keys(<<"raw-bin">>)),
    ok = squery(Conn, <<"BEGIN">>),
    try
        Path = <<"u91080101/g91080203/20261202/legacy.png">>,
        ok = squery(Conn, <<
            "INSERT INTO \"group\" (id,owner_uid,creator_uid,title,status) VALUES "
            "(91080203,91080101,91080101,'ga-fallback',1);"
            "INSERT INTO group_member (id,group_id,user_id,role,is_join,status) VALUES "
            "(91080303,91080203,91080101,2,true,1),"
            "(91080304,91080203,91080102,1,true,1);"
            "INSERT INTO group_member_generation "
            "(group_id,user_id,generation_no,start_seq,end_seq) VALUES "
            "(91080203,91080101,1,10,NULL),"
            "(91080203,91080102,1,10,NULL);"
            "INSERT INTO attachment (id,creator_user_id,path,file_hash256,mime_type,name,"
            "size,scope,scope_ref,status) VALUES "
            "(91080501,91080101,'u91080101/g91080203/20261202/legacy.png',"
            "'0000000000000000000000000000000000000000000000000000000000000000',"
            "'image/png','legacy.png',69,'group','91080203',1);"
        >>),
        %% 未绑定（旧客户端发送后）：即便群成员也 fail-closed
        ?assert(not allowed(Conn, Path, ?USER_CURRENT)),
        ?assert(not allowed(Conn, Path, ?USER_NEW)),
        %% 真实兜底路径：anchor_msg_id 零命中 + payload object_key 补绑
        ok = msg_store_repo:bind_group_attachment_anchors(
            Conn,
            <<"legacy-msg-1">>,
            ?USER_CURRENT,
            91080203,
            25,
            [Path]
        ),
        SeqRow = scalar(
            Conn,
            <<"SELECT anchor_conv_seq FROM attachment WHERE path = 'u91080101/g91080203/20261202/legacy.png'">>
        ),
        ?assertEqual(25, SeqRow),
        %% 绑定后：世代边界内成员放行（start_seq=10 <= 25）
        ?assert(allowed(Conn, Path, ?USER_CURRENT)),
        ?assert(allowed(Conn, Path, ?USER_NEW)),
        %% 幂等保护：已锚行不被二次改写（anchor_conv_seq IS NULL 条件）
        ok = msg_store_repo:bind_group_attachment_anchors(
            Conn,
            <<"legacy-msg-2">>,
            ?USER_CURRENT,
            91080203,
            99,
            [Path]
        ),
        SeqRow2 = scalar(
            Conn,
            <<"SELECT anchor_conv_seq FROM attachment WHERE path = 'u91080101/g91080203/20261202/legacy.png'">>
        ),
        ?assertEqual(25, SeqRow2)
    after
        ok = squery(Conn, <<"ROLLBACK">>)
    end.

seed_acl_rows(Conn) ->
    ok = squery(Conn, <<
        "INSERT INTO \"user\" (id,password,account,reg_ip,reg_cosv) VALUES "
        "(91080101,'x','ga_current','127.0.0.1','x'),"
        "(91080102,'x','ga_new','127.0.0.1','x');"
        "INSERT INTO \"group\" (id,owner_uid,creator_uid,title,status) VALUES "
        "(91080201,91080101,91080101,'ga-a',1),"
        "(91080202,91080101,91080101,'ga-b',1);"
        "INSERT INTO group_member (id,group_id,user_id,role,is_join,status) VALUES "
        "(91080301,91080201,91080101,1,true,1),"
        "(91080302,91080201,91080102,1,true,1);"
        "INSERT INTO group_member_generation "
        "(group_id,user_id,generation_no,start_seq,end_seq) VALUES "
        "(91080201,91080101,1,10,NULL),"
        "(91080201,91080102,1,20,NULL);"
        "INSERT INTO group_file "
        "(id,group_id,file_id,file_name,file_size,file_type,file_category,file_url,uploader_id,status) "
        "VALUES (91080411,91080201,'ga-active','active.pdf',1,'application/pdf','document',"
        "'ga-active/active.pdf',91080101,1),"
        "(91080412,91080201,'ga-deleted','deleted.pdf',1,'application/pdf','document',"
        "'ga-deleted/deleted.pdf',91080101,0),"
        "(91080413,91080202,'ga-cross','cross.pdf',1,'application/pdf','document',"
        "'ga-cross/cross.pdf',91080101,1);"
    >>),
    insert_attachment(Conn, 91080511, <<"ga/chat-before">>, <<"91080201">>, 9, null),
    insert_attachment(Conn, 91080512, <<"ga/chat-at-start">>, <<"91080201">>, 10, null),
    insert_attachment(Conn, 91080513, <<"ga/chat-null">>, <<"91080201">>, null, null),
    insert_attachment(Conn, 91080514, <<"ga/chat-new-generation">>, <<"91080201">>, 30, null),
    insert_attachment(Conn, 91080515, <<"ga/invalid-ref">>, <<"not-a-group">>, 1, null),
    insert_attachment(Conn, 91080516, <<"ga/file-active">>, <<"91080201">>, null, 91080411),
    insert_attachment(Conn, 91080517, <<"ga/file-deleted">>, <<"91080201">>, null, 91080412),
    insert_attachment(Conn, 91080518, <<"ga/file-cross">>, <<"91080201">>, null, 91080413),
    insert_attachment(Conn, 91080519, <<"ga/unbound">>, <<"91080201">>, null, null).

insert_attachment(Conn, Id, Path, ScopeRef, ConvSeq, GroupFileId) ->
    Sql = <<
        "INSERT INTO attachment "
        "(id,file_hash256,path,url,mime_type,creator_user_id,scope,scope_ref,status,"
        "anchor_msg_id,anchor_conv_seq,group_file_id) "
        "VALUES ($1,$2,$3,$3,'application/octet-stream',$4,'group',$5,1,$6,$7,$8)"
    >>,
    AnchorMsgId =
        case GroupFileId of
            null -> <<"msg-", Path/binary>>;
            _ -> null
        end,
    ok = equery(Conn, Sql, [
        Id,
        <<"hash-", Path/binary>>,
        Path,
        ?USER_CURRENT,
        ScopeRef,
        AnchorMsgId,
        ConvSeq,
        GroupFileId
    ]).

assert_active_generation(Conn) ->
    ?assertNot(allowed(Conn, <<"ga/chat-before">>, ?USER_CURRENT)),
    ?assert(allowed(Conn, <<"ga/chat-at-start">>, ?USER_CURRENT)),
    ?assertNot(allowed(Conn, <<"ga/chat-null">>, ?USER_CURRENT)),
    ?assertNot(allowed(Conn, <<"ga/invalid-ref">>, ?USER_CURRENT)),
    ?assert(allowed(Conn, <<"ga/file-active">>, ?USER_CURRENT)),
    ?assertNot(allowed(Conn, <<"ga/file-deleted">>, ?USER_CURRENT)),
    ?assertNot(allowed(Conn, <<"ga/file-cross">>, ?USER_CURRENT)),
    ?assertNot(allowed(Conn, <<"ga/unbound">>, ?USER_CURRENT)),
    ?assertNot(allowed(Conn, <<"ga/chat-at-start">>, ?USER_NEW)),
    ?assertNot(allowed(Conn, <<"ga/file-active">>, 91080999)).

assert_leave_and_rejoin(Conn) ->
    ok = equery(
        Conn,
        <<
            "UPDATE group_member_generation SET end_seq=19 WHERE group_id=$1 AND user_id=$2 "
            "AND generation_no=1"
        >>,
        [?GROUP_A, ?USER_CURRENT]
    ),
    ok = equery(
        Conn,
        <<
            "UPDATE group_member SET status=0 WHERE group_id=$1 AND user_id=$2"
        >>,
        [?GROUP_A, ?USER_CURRENT]
    ),
    ?assertNot(allowed(Conn, <<"ga/chat-at-start">>, ?USER_CURRENT)),
    ?assertNot(allowed(Conn, <<"ga/file-active">>, ?USER_CURRENT)),

    ok = equery(
        Conn,
        <<
            "UPDATE group_member SET status=1 WHERE group_id=$1 AND user_id=$2"
        >>,
        [?GROUP_A, ?USER_CURRENT]
    ),
    ok = equery(
        Conn,
        <<
            "INSERT INTO group_member_generation "
            "(group_id,user_id,generation_no,start_seq,end_seq) VALUES ($1,$2,2,30,NULL)"
        >>,
        [?GROUP_A, ?USER_CURRENT]
    ),
    ?assertNot(allowed(Conn, <<"ga/chat-at-start">>, ?USER_CURRENT)),
    ?assert(allowed(Conn, <<"ga/chat-new-generation">>, ?USER_CURRENT)),
    ?assert(allowed(Conn, <<"ga/file-active">>, ?USER_CURRENT)).

assert_dissolved_group(Conn) ->
    ok = equery(Conn, <<"UPDATE \"group\" SET status=0 WHERE id=$1">>, [?GROUP_A]),
    ?assertNot(allowed(Conn, <<"ga/chat-new-generation">>, ?USER_CURRENT)),
    ?assertNot(allowed(Conn, <<"ga/file-active">>, ?USER_CURRENT)).

action_recipient_matrix(Conn) ->
    ok = squery(Conn, <<"BEGIN">>),
    try
        seed_acl_rows(Conn),
        seed_action_rows(Conn),
        ?assertEqual(
            lists:sort([?USER_CURRENT, ?USER_NEW]),
            lists:sort(action_recipients(Conn, <<"ga-original">>))
        ),
        %% REST offline_ack 删除 timeline 不能改变不可变的原始收件人快照。
        ok = equery(
            Conn,
            <<"DELETE FROM msg_c2g_timeline WHERE msg_id=$1 AND to_uid=$2">>,
            [<<"ga-original">>, ?USER_NEW]
        ),
        ?assertEqual(
            lists:sort([?USER_CURRENT, ?USER_NEW]),
            lists:sort(action_recipients(Conn, <<"ga-original">>))
        ),
        close_current_generation(Conn),
        %% 原发送者离群后不能再编辑/撤回旧消息。
        ?assertEqual([], action_recipients(Conn, <<"ga-original">>)),
        reopen_current_generation(Conn),
        %% 重入开启新世代，也不能恢复旧世代消息的操作权。
        ?assertEqual([], action_recipients(Conn, <<"ga-original">>)),
        seed_second_snapshot_target(Conn),
        ?assertEqual(
            lists:sort([?USER_CURRENT, ?USER_NEW]),
            lists:sort(action_recipients(Conn, <<"ga-second-original">>))
        )
    after
        ok = squery(Conn, <<"ROLLBACK">>)
    end.

seed_action_rows(Conn) ->
    squery(Conn, <<
        "INSERT INTO msg_c2g_recipient_snapshot "
        "(msg_id,from_id,to_gid,conv_seq,recipient_uids,created_at) VALUES "
        "('ga-original',91080101,91080201,20,ARRAY[91080101,91080102]::bigint[],now());"
        "INSERT INTO msg_c2g_timeline "
        "(msg_id,to_uid,to_gid,client_ack,created_at,conv_seq) VALUES "
        "('ga-original',91080101,91080201,false,now(),20),"
        "('ga-original',91080102,91080201,false,now(),20);"
    >>).

close_current_generation(Conn) ->
    ok = equery(
        Conn,
        <<
            "UPDATE group_member_generation SET end_seq=19 "
            "WHERE group_id=$1 AND user_id=$2 AND generation_no=1"
        >>,
        [?GROUP_A, ?USER_CURRENT]
    ),
    equery(
        Conn,
        <<"UPDATE group_member SET status=0 WHERE group_id=$1 AND user_id=$2">>,
        [?GROUP_A, ?USER_CURRENT]
    ).

reopen_current_generation(Conn) ->
    ok = equery(
        Conn,
        <<"UPDATE group_member SET status=1 WHERE group_id=$1 AND user_id=$2">>,
        [?GROUP_A, ?USER_CURRENT]
    ),
    equery(
        Conn,
        <<
            "INSERT INTO group_member_generation "
            "(group_id,user_id,generation_no,start_seq,end_seq) VALUES ($1,$2,2,30,NULL)"
        >>,
        [?GROUP_A, ?USER_CURRENT]
    ).

seed_second_snapshot_target(Conn) ->
    equery(
        Conn,
        <<
            "INSERT INTO msg_c2g_recipient_snapshot "
            "(msg_id,from_id,to_gid,conv_seq,recipient_uids,created_at) "
            "VALUES ('ga-second-original',$1,$2,30,$3,now())"
        >>,
        [?USER_CURRENT, ?GROUP_A, [?USER_CURRENT, ?USER_NEW]]
    ).

action_recipients(Conn, OriginalMsgId) ->
    Sql = msg_store_repo:action_recipient_sql(),
    case elib_pg:query(Conn, Sql, [?GROUP_A, ?USER_CURRENT, 1, OriginalMsgId, 5001]) of
        {ok, Rows} -> [Uid || #{<<"user_id">> := Uid} <- Rows];
        Other -> erlang:error({unexpected_action_recipient_result, Other})
    end.

member_public_keys_matrix(Conn) ->
    ok = squery(Conn, <<"BEGIN">>),
    try
        seed_member_public_keys_rows(Conn),
        assert_member_public_keys_authorization(Conn),
        assert_member_limit_sentinel(Conn),
        assert_device_limit_sentinel(Conn)
    after
        ok = squery(Conn, <<"ROLLBACK">>)
    end.

seed_member_public_keys_rows(Conn) ->
    squery(Conn, <<
        "INSERT INTO \"group\" (id,owner_uid,creator_uid,title,status) VALUES "
        "(91081201,91081101,91081101,'ga-key-auth',1),"
        "(91081202,91081101,91081101,'ga-key-members',1),"
        "(91081203,91081101,91081101,'ga-key-devices',1);"
        "INSERT INTO group_member (id,group_id,user_id,role,is_join,status) VALUES "
        "(91081301,91081201,91081101,1,true,1),"
        "(91081302,91081201,91081102,1,true,1),"
        "(91081305,91081201,91081103,1,true,0),"
        "(91081303,91081202,91081101,1,true,1),"
        "(91081304,91081203,91081101,1,true,1);"
        "INSERT INTO user_device "
        "(id,user_id,device_type,device_id,status,public_key,key_id) VALUES "
        "(91081401,91081101,'android','key-active-a',1,'pk-active-a','kid-active-a'),"
        "(91081402,91081101,'ios','key-inactive',0,'pk-inactive','kid-inactive'),"
        "(91081403,91081101,'web','key-empty',1,'','kid-empty'),"
        "(91081404,91081102,'ios','key-active-b',1,'pk-active-b','kid-active-b'),"
        "(91081405,91081103,'android','key-inactive-member',1,"
        "'pk-inactive-member','kid-inactive-member')"
    >>).

assert_member_public_keys_authorization(Conn) ->
    ?assertEqual([], member_public_key_rows(Conn, ?KEY_GROUP, 91081999)),
    Rows = member_public_key_rows(Conn, ?KEY_GROUP, ?KEY_CALLER),
    ?assertEqual(
        [
            {?KEY_CALLER, <<"key-active-a">>, <<"kid-active-a">>},
            {?KEY_OTHER, <<"key-active-b">>, <<"kid-active-b">>}
        ],
        lists:sort([
            {Uid, DeviceId, KeyId}
         || #{
                <<"user_id">> := Uid,
                <<"device_id">> := DeviceId,
                <<"key_id">> := KeyId,
                <<"member_overflow">> := false
            } <- Rows
        ])
    ),
    ok = equery(
        Conn,
        <<"UPDATE group_member SET status=0 WHERE group_id=$1 AND user_id=$2">>,
        [?KEY_GROUP, ?KEY_OTHER]
    ),
    ?assertMatch(
        [#{<<"user_id">> := ?KEY_CALLER, <<"device_id">> := <<"key-active-a">>}],
        member_public_key_rows(Conn, ?KEY_GROUP, ?KEY_CALLER)
    ),
    ok = equery(
        Conn,
        <<"UPDATE group_member SET status=1 WHERE group_id=$1 AND user_id=$2">>,
        [?KEY_GROUP, ?KEY_OTHER]
    ),
    ok = equery(
        Conn,
        <<"UPDATE group_member SET status=0 WHERE group_id=$1 AND user_id=$2">>,
        [?KEY_GROUP, ?KEY_CALLER]
    ),
    ?assertEqual([], member_public_key_rows(Conn, ?KEY_GROUP, ?KEY_CALLER)),
    ok = equery(
        Conn,
        <<"UPDATE group_member SET status=1 WHERE group_id=$1 AND user_id=$2">>,
        [?KEY_GROUP, ?KEY_CALLER]
    ),
    ok = equery(Conn, <<"UPDATE \"group\" SET status=0 WHERE id=$1">>, [?KEY_GROUP]),
    ?assertEqual([], member_public_key_rows(Conn, ?KEY_GROUP, ?KEY_CALLER)),
    ok = equery(Conn, <<"UPDATE \"group\" SET status=1 WHERE id=$1">>, [?KEY_GROUP]),
    ok = equery(
        Conn,
        <<"UPDATE user_device SET status=0 WHERE user_id IN ($1,$2)">>,
        [?KEY_CALLER, ?KEY_OTHER]
    ),
    ?assertMatch(
        [#{<<"member_overflow">> := false, <<"user_id">> := null}],
        member_public_key_rows(Conn, ?KEY_GROUP, ?KEY_CALLER)
    ).

assert_member_limit_sentinel(Conn) ->
    ok = equery(
        Conn,
        <<
            "INSERT INTO group_member (id,group_id,user_id,role,is_join,status) "
            "SELECT 92000000+n,$1,93000000+n,1,true,1 FROM generate_series(1,4095) n"
        >>,
        [?KEY_MEMBER_LIMIT_GROUP]
    ),
    ?assertMatch(
        [#{<<"member_overflow">> := false, <<"user_id">> := null}],
        member_public_key_rows(Conn, ?KEY_MEMBER_LIMIT_GROUP, ?KEY_CALLER)
    ),
    ok = equery(
        Conn,
        <<
            "INSERT INTO group_member (id,group_id,user_id,role,is_join,status) "
            "VALUES (92004096,$1,93004096,1,true,1)"
        >>,
        [?KEY_MEMBER_LIMIT_GROUP]
    ),
    ?assertMatch(
        [#{<<"member_overflow">> := true, <<"user_id">> := null}],
        member_public_key_rows(Conn, ?KEY_MEMBER_LIMIT_GROUP, ?KEY_CALLER)
    ).

assert_device_limit_sentinel(Conn) ->
    ok = equery(
        Conn,
        <<
            "INSERT INTO user_device "
            "(id,user_id,device_type,device_id,status,public_key,key_id) "
            "SELECT 94000000+n,$1,'android','dev-'||n,1,'pk-'||n,'kid-'||n "
            "FROM generate_series(1,4096) n"
        >>,
        [?KEY_CALLER]
    ),
    ?assertEqual(
        4096,
        length(member_public_key_rows(Conn, ?KEY_DEVICE_LIMIT_GROUP, ?KEY_CALLER))
    ),
    ok = equery(
        Conn,
        <<
            "INSERT INTO user_device "
            "(id,user_id,device_type,device_id,status,public_key,key_id) "
            "VALUES (94004097,$1,'android','dev-4097',1,'pk-4097','kid-4097')"
        >>,
        [?KEY_CALLER]
    ),
    ?assertEqual(
        ?KEY_PROBE_LIMIT,
        length(member_public_key_rows(Conn, ?KEY_DEVICE_LIMIT_GROUP, ?KEY_CALLER))
    ).

member_public_key_rows(Conn, Gid, CurrentUid) ->
    Sql = group_member_repo:authorized_public_keys_sql(),
    case elib_pg:query(Conn, Sql, [Gid, CurrentUid, ?KEY_PROBE_LIMIT]) of
        {ok, Rows} -> Rows;
        Other -> erlang:error({unexpected_member_public_keys_result, Other})
    end.

allowed(Conn, Path, Uid) ->
    Sql = attachment_repo:group_access_sql(<<"public.attachment">>),
    case elib_pg:query(Conn, Sql, [Path, Uid]) of
        {ok, [#{<<"allowed">> := Value}]} -> Value;
        Other -> erlang:error({unexpected_acl_result, Other})
    end.

column_exists(Conn, Column) ->
    table_column_exists(Conn, <<"attachment">>, Column).

table_column_exists(Conn, Table, Column) ->
    scalar(
        Conn,
        <<
            "SELECT EXISTS (SELECT 1 FROM information_schema.columns "
            "WHERE table_schema='public' AND table_name=$1 AND column_name=$2)"
        >>,
        [Table, Column]
    ).

table_exists(Conn, Table) ->
    scalar(
        Conn,
        <<
            "SELECT EXISTS (SELECT 1 FROM information_schema.tables "
            "WHERE table_schema='public' AND table_name=$1)"
        >>,
        [Table]
    ).

constraint_exists(Conn, Name) ->
    scalar(
        Conn,
        <<
            "SELECT EXISTS (SELECT 1 FROM pg_constraint WHERE conname=$1)"
        >>,
        [Name]
    ).

index_exists(Conn, Name) ->
    scalar(
        Conn,
        <<
            "SELECT EXISTS (SELECT 1 FROM pg_indexes WHERE schemaname='public' AND indexname=$1)"
        >>,
        [Name]
    ).

scalar(Conn, Sql) ->
    scalar(Conn, Sql, []).

scalar(Conn, Sql, Params) ->
    case epgsql:equery(Conn, Sql, Params) of
        {ok, _Columns, [{Value}]} -> Value;
        Other -> erlang:error({unexpected_scalar_result, Other})
    end.

equery(Conn, Sql, Params) ->
    case epgsql:equery(Conn, Sql, Params) of
        {ok, _Count} -> ok;
        {ok, _Count, _Columns, _Rows} -> ok;
        Other -> erlang:error({sql_failed, Other})
    end.

squery(Conn, Sql) ->
    case epgsql:squery(Conn, Sql) of
        Results when is_list(Results) ->
            case [Error || Error = {error, _} <- Results] of
                [] -> ok;
                Errors -> erlang:error({sql_failed, Errors})
            end;
        {ok, _} ->
            ok;
        {ok, _, _} ->
            ok;
        Other ->
            erlang:error({sql_failed, Other})
    end.

read_migration(RelativePath) ->
    {ok, Cwd} = file:get_cwd(),
    {ok, Sql} = file:read_file(filename:join(Cwd, RelativePath)),
    Sql.
