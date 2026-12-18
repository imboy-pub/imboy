-module(s2c_device_pg_tests).
-include_lib("eunit/include/eunit.hrl").

%% The connection adapter is injected to use session-local temporary tables.
%% Receipt insertion, cleanup, locking, per-device filter and SQL all come
%% from the candidate Backend modules.
device_replay_test_() ->
    [
        {binary_to_list(A), fun() -> check(A) end}
     || A <- [<<"C2C_DEL_EVERYONE">>, <<"C2G_DEL_EVERYONE">>, <<"C2G_DEL_FOR_ME">>]
    ].

check(Action) ->
    {ok, C} = epgsql:connect(connect_opts()),
    meck:new(config_ds, [non_strict, no_link]),
    meck:new(elib_log, [non_strict, no_link]),
    meck:new(elib_pg, [passthrough, no_link]),
    try
        meck:expect(config_ds, env, fun(sql_driver) -> test_temp_tables end),
        meck:expect(elib_log, internal_log, fun(_, _, _, _, _) -> ok end),
        meck:expect(elib_log, internal_log, fun(_, _, _, _) -> ok end),
        meck:expect(elib_pg, with_tx, fun(F) -> epgsql:with_transaction(C, F) end),
        %% Duplicate table names are safe because these relations live only in
        %% the connection's pg_temp schema.
        ddl(C, "CREATE TEMP TABLE msg_s2c(msg_id varchar,to_id bigint,action varchar)"),
        ddl(
            C,
            "CREATE TEMP TABLE msg_store_staging(type varchar,msg_id varchar,to_id bigint,"
            "action varchar,processed_at timestamptz,error_msg varchar)"
        ),
        ddl(
            C,
            "CREATE TEMP TABLE user_device(user_id bigint,device_id varchar,status int,"
            "last_active_at timestamptz default now())"
        ),
        ddl(
            C,
            "CREATE TEMP TABLE msg_delivery(msg_kind varchar,msg_id varchar,to_uid bigint,"
            "to_did varchar,primary key(msg_kind,msg_id,to_uid,to_did))"
        ),
        ddl(
            C,
            "INSERT INTO user_device(user_id,device_id,status) VALUES(17,'phone',1),(17,'tablet',1)"
        ),
        Id = <<"notification-1">>,
        {ok, 1} = epgsql:equery(C, "INSERT INTO msg_s2c VALUES($1,17,$2)", [Id, Action]),
        {ok, 1} = epgsql:equery(
            C, "INSERT INTO msg_store_staging VALUES('s2c',$1,17,$2,now(),NULL)", [Id, Action]
        ),
        Same = [{Id, Action}],
        ?assertEqual(Same, pending(C, 17, <<"phone">>)),
        %% Drop ACK after the first read; login again with the same DID.
        ?assertEqual(Same, pending(C, 17, <<"phone">>)),
        ?assertEqual([], pending(C, 18, <<"other">>)),
        ?assertEqual({ok, 1}, msg_operation_ds:ack_s2c_msg(Id, 17, <<"phone">>)),
        ?assertEqual({ok, 0}, msg_operation_ds:ack_s2c_msg(Id, 17, <<"phone">>)),
        ?assertEqual([], pending(C, 17, <<"phone">>)),
        ?assertEqual(Same, pending(C, 17, <<"tablet">>)),
        ?assertEqual({ok, 1}, msg_operation_ds:ack_s2c_batch([Id], 17, <<"tablet">>)),
        ?assertEqual({ok, 0}, msg_operation_ds:ack_s2c_batch([Id], 17, <<"tablet">>)),
        ?assertEqual([], pending(C, 17, <<"tablet">>)),
        {ok, _, [{<<"0">>}]} = epgsql:squery(C, "SELECT count(*) FROM msg_s2c")
    after
        lists:foreach(fun meck:unload/1, [elib_pg, elib_log, config_ds]),
        epgsql:close(C)
    end.

%% Dedicated run.sh supplies a disposable trust-auth PostgreSQL. The default
%% full-EUnit runner has no TEST_PG_PORT; use the owned test database config
%% so the suite executes there too (temp tables need no schema setup).
connect_opts() ->
    case os:getenv("TEST_PG_PORT") of
        false ->
            ok = ensure_app_loaded(),
            Cfg = test_config:get_test_db_config(),
            #{
                host => maps:get(host, Cfg),
                username => maps:get(username, Cfg),
                password => maps:get(password, Cfg),
                database => maps:get(database, Cfg),
                port => maps:get(port, Cfg)
            };
        Port ->
            #{
                host => "127.0.0.1",
                username => "test",
                database => "postgres",
                port => list_to_integer(Port)
            }
    end.

ensure_app_loaded() ->
    case application:load(imboy) of
        ok -> ok;
        {error, {already_loaded, imboy}} -> ok
    end.

ddl(C, Sql) ->
    case epgsql:squery(C, Sql) of
        {ok, _, _} -> ok;
        {ok, _} -> ok;
        E -> error(E)
    end.
pending(C, Uid, Did) ->
    Filter = msg_delivery_repo:pending_filter(<<"s2c">>, 1, 2),
    {ok, _, Rows} = epgsql:equery(
        C,
        <<"SELECT msg_id,action FROM msg_s2c WHERE to_id=$1 ", Filter/binary>>,
        [Uid, Did]
    ),
    Rows.
