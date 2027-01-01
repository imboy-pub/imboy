-module(c2c_attachment_chunk_capture_pg_tests).
-moduledoc "Migration 420: new Timescale chunks under the supported ordinary login.".
-include_lib("eunit/include/eunit.hrl").
-include_lib("epgsql/include/epgsql.hrl").

chunk_capture_test_() ->
    %% A timeout on the two-case group does not replace EUnit's separate
    %% default 5s leaf timer; both fresh strict migration scenarios do I/O.
    {timeout, 900, {inorder, [
        {"fresh_420_unprivileged_chunk_capture", {timeout, 120, ?_test(with_db(420, fun fresh/3))}},
        {"upgrade_419_420_and_down_acl", {timeout, 120, ?_test(with_db(419, fun upgrade/3))}}
    ]}}.

with_db(Target, Scenario) ->
    %% The admin installs extensions before the non-superuser owns the database,
    %% as in the native installer. Do not make the runtime extension owner.
    S = inttest_marker_db:provision(#{env_prefix => <<"CAPTURE420">>, migration_target => Target}),
    C = maps:get(conn, S),
    Role = <<"capture420_", (binary:encode_hex(crypto:strong_rand_bytes(10), lowercase))/binary>>,
    Password = binary:encode_hex(crypto:strong_rand_bytes(24), lowercase),
    Db = maps:get(db, S),
    try
        exec(C, <<"CREATE ROLE ", Role/binary,
            " LOGIN INHERIT NOSUPERUSER NOCREATEDB NOCREATEROLE NOREPLICATION NOBYPASSRLS PASSWORD '",
            Password/binary, "'">>),
        exec(C, <<"GRANT v5_app_runtime TO ", Role/binary>>),
        exec(C, <<"ALTER DATABASE ", Db/binary, " OWNER TO ", Role/binary>>),
        lists:foreach(fun(T) -> exec(C, <<"ALTER TABLE public.", T/binary,
            " OWNER TO ", Role/binary>>) end,
            [<<"msg_store">>, <<"msg_c2c">>, <<"msg_store_staging">>, <<"msg_store_seq">>]),
        exec(C, <<"INSERT INTO public.attachment(id,path,scope,scope_ref,creator_user_id)"
            " VALUES(42001,'capture420/source.png','c2c','c2c:42011:42012',42011)">>),
        Opts = inttest_marker_db:connect_opts(maps:get(server, S), Db),
        {ok,R} = inttest_marker_db:safe_connect(Opts#{username => Role, password => Password}),
        try
            ?assertEqual(Role, scalar(R, <<"SELECT current_user::text">>)),
            ?assertEqual(true, scalar(R, <<"SELECT NOT (rolsuper OR rolcreatedb OR rolcreaterole OR "
                "rolreplication OR rolbypassrls) AND pg_has_role(current_user,'v5_app_runtime','USAGE') "
                "AND NOT pg_has_role(current_user,'v5_fn_owner','MEMBER') FROM pg_roles WHERE rolname=current_user">>)),
            assert_catalog(C,R),
            Config = #{conn => C, dir => imboy_migrate:get_scripts_path(), strict => true},
            ?assertEqual({ok, Target, false}, erlang_migrate:version(Config)),
            Scenario(C, R, Config)
        after
            epgsql:close(R)
        end
    after
        inttest_marker_db:release(S),
        %% A cluster role is not removed by dropping its marker database.
        Srv = maps:get(server, S),
        {ok,M} = inttest_marker_db:safe_connect(
            inttest_marker_db:connect_opts(Srv, maps:get(maint_db, Srv))),
        try exec(M, <<"DROP ROLE IF EXISTS ", Role/binary>>) after epgsql:close(M) end
    end.

assert_catalog(C,R) ->
    ?assertEqual(true, scalar(R, <<"SELECT NOT EXISTS (SELECT 1 FROM pg_class c"
        " JOIN pg_namespace n ON n.oid=c.relnamespace CROSS JOIN pg_roles r"
        " WHERE c.oid IN ('_timescaledb_catalog.hypertable'::regclass,'_timescaledb_catalog.chunk'::regclass)"
        " AND (r.rolname=current_user OR pg_has_role(current_user::regrole::oid,r.oid,'SET'))"
        " AND (r.rolsuper OR pg_has_role(r.oid,c.relowner,'MEMBER')"
        " OR pg_has_role(r.oid,n.nspowner,'MEMBER') OR has_schema_privilege(r.oid,n.oid,'CREATE')"
        " OR has_table_privilege(r.oid,c.oid,'INSERT,UPDATE,DELETE,TRUNCATE,TRIGGER')"
        " OR has_any_column_privilege(r.oid,c.oid,'INSERT,UPDATE')))">>)),
    exec(C, <<"SET ROLE v5_fn_owner">>),
    try
        ?assertEqual(true,scalar(C, <<"SELECT has_table_privilege(current_user,'_timescaledb_catalog.hypertable','SELECT')"
            " AND has_table_privilege(current_user,'_timescaledb_catalog.chunk','SELECT')">>)),
        ?assertEqual(true,scalar(C, <<"SELECT count(*)>=0 FROM _timescaledb_catalog.hypertable"
            " CROSS JOIN _timescaledb_catalog.chunk">>))
    after exec(C, <<"RESET ROLE">>) end,
    ?assertMatch({error,#error{code = <<"42501">>}}, epgsql:squery(R,
        <<"UPDATE _timescaledb_catalog.chunk SET status=status WHERE false">>)),
    ?assertEqual(false, scalar(R, <<"SELECT has_table_privilege(current_user,'public.c2c_attachment_ref','INSERT,UPDATE,DELETE,TRUNCATE')">>)).

fresh(C, R, _) ->
    ?assertEqual(true, granted(R)),
    positive(C,R),
    negative(C,R).

upgrade(C,R,Config) ->
    ?assertEqual(false, granted(R)),
    OldDef = definition(C),
    ?assertMatch({error,#error{code = <<"42501">>}}, archive_group(R, 42010, "2037-01-01")),
    ?assertEqual(0, scalar(C, <<"SELECT count(*) FROM msg_store WHERE id=42010">>)),
    ok = erlang_migrate:up(Config,1),
    ?assertEqual({ok,420,false}, erlang_migrate:version(Config)),
    ?assertEqual(true, granted(R)),
    positive(C,R),
    negative(C,R),
    ok = erlang_migrate:down(Config,1),
    ?assertEqual({ok,419,false}, erlang_migrate:version(Config)),
    ?assertEqual(OldDef, definition(C)),
    ?assertEqual(false, granted(R)),
    ?assertEqual(4, count_refs(C)),
    ?assertMatch({error,#error{code = <<"42501">>}}, archive_group(R,42019,"2038-01-01")),
    ok = erlang_migrate:up(Config,1),
    ok = returned(archive_group(R,42019,"2038-01-01")),
    ?assertEqual(4,count_refs(C)).

positive(C,R) ->
    %% First C2G row creates archive chunk even though WHEN is false; a second
    %% row exercises its existing chunk. C2C creates a separate month's chunk.
    ok = returned(archive_group(R,42010,"2037-01-01")),
    ok = returned(archive_group(R,42012,"2037-01-01")),
    ok = returned(archive_c2c(R,42020,1,"2037-04-01")),
    ok = returned(archive_c2c(R,42021,2,"2037-04-01")),
    ok = returned(deliver_c2c(R,42022,3,"2037-04-01")),
    %% Same accepted identity delivered and archived must remain one reference.
    ok = returned(deliver_c2c(R,42020,1,"2037-04-01")),
    ?assertEqual(3,count_refs(C)),
    ok = returned(epgsql:squery(R, <<"INSERT INTO public.msg_store_staging(id,type,msg_id,msg_type,conv_seq,payload,from_id,to_id)"
        " VALUES(42023,'c2c','capture420-42023','image',4,'{\"uri\":\"capture420/source.png\"}'::jsonb,42011,42012)">>)),
    ?assertEqual(4,count_refs(C)),
    ?assertEqual(4,scalar(C, <<"SELECT count(*) FROM c2c_attachment_ref WHERE attachment_id=42001"
        " AND recipient_id=42012 AND conv_key='c2c:42011:42012'">>)).

negative(C,R) ->
    %% A column-level catalog write grant is enough to invalidate trust, even
    %% if whole-table UPDATE is absent; reject before capture.
    Role = scalar(R, <<"SELECT current_user::text">>),
    exec(C, <<"GRANT UPDATE (status) ON _timescaledb_catalog.chunk TO ",Role/binary>>),
    try
        ?assertMatch({error,#error{code = <<"42501">>}}, archive_c2c(R,42098,98,"2037-04-01"))
    after exec(C, <<"REVOKE UPDATE (status) ON _timescaledb_catalog.chunk FROM ",Role/binary>>) end,
    %% Matching payload on a non-message relation must not mint a reference.
    exec(R, <<"CREATE SCHEMA capture420_forged">>),
    exec(R, <<"CREATE TABLE capture420_forged.msg_store (LIKE public.msg_store INCLUDING DEFAULTS)">>),
    Forged = <<"INSERT INTO capture420_forged.msg_store(id,chat_type,conv_key,conv_seq,msg_id,msg_type,from_id,to_id,payload,created_at,server_ts)"
        " VALUES(42099,'c2c','c2c:42011:42012',99,'capture420-forged','image',42011,42012,"
        "'{\"uri\":\"capture420/source.png\"}',now(),now())">>,
    %% Prove the exact synthetic tuple is valid before installing the trigger.
    exec(R, Forged),
    ?assertEqual(1, scalar(R, <<"SELECT count(*) FROM capture420_forged.msg_store">>)),
    exec(R, <<"DELETE FROM capture420_forged.msg_store WHERE id=42099">>),
    exec(R, <<"CREATE TRIGGER trg_c2c_attachment_capture AFTER INSERT ON capture420_forged.msg_store"
        " FOR EACH ROW EXECUTE FUNCTION public.fn_c2c_attachment_capture('archive')">>),
    ?assertMatch({error,#error{code = <<"42501">>}}, epgsql:squery(R,Forged)),
    ?assertEqual(0,scalar(R, <<"SELECT count(*) FROM capture420_forged.msg_store">>)),
    ?assertEqual(4,count_refs(C)),
    ?assertMatch({error,#error{}},epgsql:squery(R,<<"SELECT public.fn_c2c_attachment_capture()">>)),
    exec(R, <<"DROP SCHEMA capture420_forged CASCADE">>).

granted(R) -> scalar(R, <<"SELECT has_function_privilege(current_user,'public.fn_c2c_attachment_capture()','EXECUTE')">>).
definition(C) -> scalar(C, <<"SELECT pg_get_functiondef('public.fn_c2c_attachment_capture()'::regprocedure)">>).
count_refs(C) -> scalar(C, <<"SELECT count(*) FROM public.c2c_attachment_ref">>).

archive_group(R,Id,Date) ->
    epgsql:equery(R, <<"INSERT INTO public.msg_store(id,chat_type,conv_key,conv_seq,msg_id,msg_type,from_id,group_id,payload,created_at)"
        " VALUES($1,'c2g','c2g:42031',$1,$2,'text',42011,42031,'{\"uri\":\"capture420/source.png\"}',$3::text::timestamptz)">>,
        [Id, id(Id),list_to_binary(Date)]).
archive_c2c(R,Id,Seq,Date) ->
    epgsql:equery(R, <<"INSERT INTO public.msg_store(id,chat_type,conv_key,conv_seq,msg_id,msg_type,from_id,to_id,payload,created_at)"
        " VALUES($1,'c2c','c2c:42011:42012',$2,$3,'image',42011,42012,'{\"uri\":\"capture420/source.png\"}',$4::text::timestamptz)">>,
        [Id,Seq,id(Id),list_to_binary(Date)]).
deliver_c2c(R,Id,Seq,Date) ->
    epgsql:equery(R, <<"INSERT INTO public.msg_c2c(id,conv_seq,msg_id,msg_type,from_id,to_id,payload,created_at)"
        " VALUES($1,$2,$3,'image',42011,42012,'{\"uri\":\"capture420/source.png\"}',$4::text::timestamptz)">>,
        [Id,Seq,id(Id),list_to_binary(Date)]).

id(Id) -> <<"capture420-",(integer_to_binary(Id))/binary>>.
scalar(C,Sql) ->
    {ok,_,[{Value}]} = epgsql:equery(C,Sql,[]), Value.
exec(C,SQL) -> returned(epgsql:squery(C,SQL)).
returned({ok,_,[]}) -> ok;
returned({ok,_}) -> ok;
returned(R) -> erlang:error({unexpected_sql_result,R}).
