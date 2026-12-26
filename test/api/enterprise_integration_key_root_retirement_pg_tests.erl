%%% FIX-02（IMBOY_Internal_API_ROOT 第二轮）：迁移 00000394 真库验证。
%%%
%%%   ① 从 393 旧库升级到 394：所有历史 active ibs_ 访问密钥一次性转为
%%%      终态 revoked；既有 revoked 行的时间逐字保留；expired 行不动；
%%%      系统实体/绑定/审计事实不被改写（本用例只种系统与密钥）。
%%%   ② 394 之后新签发的 ibs_ 密钥不受影响，可继续 active。
%%%   ③ down 不复活任何旧密钥（回滚=重新签发新 key）；再次 up 幂等。
%%% 一次性 marker 库（inttest_marker_db），合成数据，不触共享/生产库。
-module(enterprise_integration_key_root_retirement_pg_tests).

-include_lib("eunit/include/eunit.hrl").

-define(SYS, 394001).
-define(OLD_ACTIVE_KEY, 394101).
-define(OLD_REVOKED_KEY, 394102).
-define(OLD_EXPIRED_KEY, 394103).
-define(NEW_ACTIVE_KEY, 394201).
-define(OLD_REVOKED_AT, <<"2026-01-02T03:04:05+00:00">>).

upgrade_393_to_394_retires_legacy_active_keys_test_() ->
    {timeout, 900,
        ?_test(begin
            State = inttest_marker_db:provision(#{
                env_prefix => <<"R2_KEY_RETIRE_INTTEST">>, migration_target => 393
            }),
            Conn = maps:get(conn, State),
            Config = #{conn => Conn, dir => imboy_migrate:get_scripts_path(), strict => true},
            try
                ?assertEqual({ok, 393, false}, erlang_migrate:version(Config)),
                seed_legacy_keys(Conn),
                ?assertEqual(
                    1,
                    scalar(
                        Conn,
                        <<"SELECT count(*) FROM enterprise_integration_access_key WHERE status='active'">>
                    )
                ),
                ok = erlang_migrate:up(Config, 1),
                ?assertEqual({ok, 394, false}, erlang_migrate:version(Config)),
                assert_retired(Conn),
                seed_new_key(Conn),
                ok = erlang_migrate:down(Config, 1),
                ?assertEqual({ok, 393, false}, erlang_migrate:version(Config)),
                assert_retired(Conn),
                assert_new_key_active(Conn),
                ok = erlang_migrate:up(Config, 1),
                ?assertEqual({ok, 394, false}, erlang_migrate:version(Config)),
                assert_retired(Conn),
                assert_new_key_active(Conn),
                ?assertEqual(
                    1,
                    scalar(
                        Conn,
                        <<"SELECT count(*) FROM enterprise_integration_access_key WHERE status='active'">>
                    )
                )
            after
                inttest_marker_db:release(State)
            end
        end)}.

seed_legacy_keys(Conn) ->
    ok = sql(
        Conn,
        <<"INSERT INTO enterprise_integration_system(id,name,display_name,status) VALUES(",
            (integer_to_binary(?SYS))/binary, ",'r2_legacy_system','R2 legacy system','active')">>
    ),
    ok = sql(
        Conn,
        <<"INSERT INTO enterprise_integration_access_key(id,integration_system_id,credential_prefix,status,signing_secret_enc,revoked_at) VALUES(",
            (integer_to_binary(?OLD_ACTIVE_KEY))/binary, ",", (integer_to_binary(?SYS))/binary,
            ",'ibs_394101','active','\\x00'::bytea,NULL),(",
            (integer_to_binary(?OLD_REVOKED_KEY))/binary, ",", (integer_to_binary(?SYS))/binary,
            ",'ibs_394102','revoked','\\x00'::bytea,'", ?OLD_REVOKED_AT/binary, "'::timestamptz),(",
            (integer_to_binary(?OLD_EXPIRED_KEY))/binary, ",", (integer_to_binary(?SYS))/binary,
            ",'ibs_394103','expired','\\x00'::bytea,NULL)">>
    ).

seed_new_key(Conn) ->
    ok = sql(
        Conn,
        <<"INSERT INTO enterprise_integration_access_key(id,integration_system_id,credential_prefix,status,signing_secret_enc) VALUES(",
            (integer_to_binary(?NEW_ACTIVE_KEY))/binary, ",", (integer_to_binary(?SYS))/binary,
            ",'ibs_394201','active','\\x00'::bytea)">>
    ).

assert_retired(Conn) ->
    Active = one(
        Conn,
        <<"SELECT status, revoked_at IS NOT NULL AS revoked_at_set FROM enterprise_integration_access_key WHERE id=",
            (integer_to_binary(?OLD_ACTIVE_KEY))/binary>>
    ),
    ?assertEqual(<<"revoked">>, maps:get(<<"status">>, Active)),
    ?assertEqual(true, maps:get(<<"revoked_at_set">>, Active)),
    Kept = one(
        Conn,
        <<"SELECT status, revoked_at = '", ?OLD_REVOKED_AT/binary,
            "'::timestamptz AS kept FROM enterprise_integration_access_key WHERE id=",
            (integer_to_binary(?OLD_REVOKED_KEY))/binary>>
    ),
    ?assertEqual(<<"revoked">>, maps:get(<<"status">>, Kept)),
    ?assertEqual(true, maps:get(<<"kept">>, Kept)),
    Expired = one(
        Conn,
        <<"SELECT status, revoked_at IS NULL AS no_revoked_at FROM enterprise_integration_access_key WHERE id=",
            (integer_to_binary(?OLD_EXPIRED_KEY))/binary>>
    ),
    ?assertEqual(<<"expired">>, maps:get(<<"status">>, Expired)),
    ?assertEqual(true, maps:get(<<"no_revoked_at">>, Expired)).

assert_new_key_active(Conn) ->
    NewRow = one(
        Conn,
        <<"SELECT status FROM enterprise_integration_access_key WHERE id=",
            (integer_to_binary(?NEW_ACTIVE_KEY))/binary>>
    ),
    ?assertEqual(<<"active">>, maps:get(<<"status">>, NewRow)).

sql(Conn, Sql) ->
    case elib_pg:query(Conn, Sql, []) of
        {ok, _} -> ok;
        {error, Reason} -> erlang:error({sql_error, Reason, Sql})
    end.

one(Conn, Sql) ->
    case elib_pg:query(Conn, Sql, []) of
        {ok, [Row | _]} -> Row;
        {ok, []} -> erlang:error({sql_empty, Sql});
        {error, Reason} -> erlang:error({sql_error, Reason, Sql})
    end.

scalar(Conn, Sql) ->
    Row = one(Conn, Sql),
    case maps:values(Row) of
        [V | _] -> V;
        [] -> undefined
    end.
