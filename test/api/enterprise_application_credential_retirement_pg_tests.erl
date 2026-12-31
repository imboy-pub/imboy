%%% R10（IMBOY_Internal_API_ROOT）迁移 00000393 真库验证：
%%%   ① 空库全链迁移到 head 后可回滚 393 并重放；
%%%   ② 从 392 旧库升级：历史 active 应用凭据行转为 revoked（revoked_at
%%%      仅补空），既有 revoked 行时间不变；历史票据 FK、审计事件、凭证
%%%      归属与唯一键均保留；down 不复活 active；再次 up 幂等。
%%% 一次性 marker 库（inttest_marker_db），合成数据，不触共享/生产库。
-module(enterprise_application_credential_retirement_pg_tests).

-include_lib("eunit/include/eunit.hrl").

-define(SUP, intbe02_http_support).
-define(OLD_OWNER, 393001).
-define(OLD_ORG, 393101).
-define(OLD_APP, 393201).
-define(OLD_ACTIVE_CRED, 393301).
-define(OLD_REVOKED_CRED, 393302).
-define(OLD_TICKET_DIGEST, <<"legacy-ticket-r10">>).
-define(OLD_AUDIT_ID, 393401).
-define(OLD_REVOKED_AT, <<"2026-01-02T03:04:05+00:00">>).

%% 397 → 410 存在版本空档，按目标版本迁移，不能用版本号之差作为步数。
empty_db_full_up_and_393_roundtrip_test_() ->
    {timeout, 900,
        ?_test(begin
            State = inttest_marker_db:provision(#{env_prefix => <<"R10_EMPTY_INTTEST">>}),
            Conn = maps:get(conn, State),
            Config = #{conn => Conn, dir => imboy_migrate:get_scripts_path(), strict => true},
            try
                {ok, Head, false} = erlang_migrate:version(Config),
                ?assertEqual(inttest_marker_db:migration_head(), Head),
                ?assert(Head >= 393),
                ?assertEqual(
                    0,
                    scalar(
                        Conn,
                        <<"SELECT count(*) FROM enterprise_application_credential">>,
                        []
                    )
                ),
                ok = erlang_migrate:goto(Config, 392),
                ?assertEqual({ok, 392, false}, erlang_migrate:version(Config)),
                ok = erlang_migrate:goto(Config, Head),
                ?assertEqual({ok, Head, false}, erlang_migrate:version(Config)),
                ?assertEqual(
                    true,
                    binary:match(
                        table_comment(Conn),
                        <<"退役"/utf8>>
                    ) =/= nomatch
                )
            after
                inttest_marker_db:release(State)
            end
        end)}.

legacy_upgrade_replay_393_test_() ->
    {timeout, 900,
        ?_test(begin
            State = inttest_marker_db:provision(#{
                env_prefix => <<"R10_UPGRADE_INTTEST">>, migration_target => 392
            }),
            Conn = maps:get(conn, State),
            Config = #{conn => Conn, dir => imboy_migrate:get_scripts_path(), strict => true},
            try
                ?assertEqual({ok, 392, false}, erlang_migrate:version(Config)),
                seed_legacy_rows(Conn),
                Head = inttest_marker_db:migration_head(),
                ok = erlang_migrate:goto(Config, Head),
                ?assertEqual({ok, Head, false}, erlang_migrate:version(Config)),
                assert_retired(Conn),
                ok = erlang_migrate:goto(Config, 392),
                ?assertEqual({ok, 392, false}, erlang_migrate:version(Config)),
                %% 回滚边界：旧 active 行不得被恢复为 active，既有时间不改写
                assert_retired(Conn),
                ok = erlang_migrate:goto(Config, Head),
                ?assertEqual({ok, Head, false}, erlang_migrate:version(Config)),
                assert_retired(Conn)
            after
                inttest_marker_db:release(State)
            end
        end)}.

seed_legacy_rows(Conn) ->
    ok = ?SUP:sql_exec(
        Conn,
        <<
            "INSERT INTO \"user\"(id,password,account,reg_ip,reg_cosv)"
            " VALUES(",
            (integer_to_binary(?OLD_OWNER))/binary,
            ",'synthetic','r10-legacy-owner','127.0.0.1','synthetic')"
        >>
    ),
    ok = ?SUP:sql_exec(
        Conn,
        <<
            "INSERT INTO organization(id,name,owner_id,status)"
            " VALUES(",
            (integer_to_binary(?OLD_ORG))/binary,
            ",'r10 legacy org',",
            (integer_to_binary(?OLD_OWNER))/binary,
            ",'active')"
        >>
    ),
    ok = ?SUP:sql_exec(
        Conn,
        <<
            "INSERT INTO enterprise_application(id,organization_id,principal_user_id,"
            "application_key,name) VALUES(",
            (integer_to_binary(?OLD_APP))/binary,
            ",",
            (integer_to_binary(?OLD_ORG))/binary,
            ",",
            (integer_to_binary(?OLD_OWNER))/binary,
            ",'r10-legacy-app','r10 legacy app')"
        >>
    ),
    %% 历史 active 行（升级清理对象）
    ok = ?SUP:sql_exec(
        Conn,
        <<
            "INSERT INTO enterprise_application_credential(id,organization_id,"
            "application_id,credential_prefix,secret_digest,status,revoked_at) VALUES(",
            (integer_to_binary(?OLD_ACTIVE_CRED))/binary,
            ",",
            (integer_to_binary(?OLD_ORG))/binary,
            ",",
            (integer_to_binary(?OLD_APP))/binary,
            ",'r10legacy_r10_legacy_1','",
            (binary:copy(<<"a">>, 64))/binary,
            "','active',NULL)"
        >>
    ),
    %% 既已 revoked 行（时间必须逐字保留）
    ok = ?SUP:sql_exec(
        Conn,
        <<
            "INSERT INTO enterprise_application_credential(id,organization_id,"
            "application_id,credential_prefix,secret_digest,status,revoked_at) VALUES(",
            (integer_to_binary(?OLD_REVOKED_CRED))/binary,
            ",",
            (integer_to_binary(?OLD_ORG))/binary,
            ",",
            (integer_to_binary(?OLD_APP))/binary,
            ",'r10legacy_r10_legacy_2','",
            (binary:copy(<<"b">>, 64))/binary,
            "','revoked','",
            ?OLD_REVOKED_AT/binary,
            "')"
        >>
    ),
    %% 历史票据（FK 引用 active 被退役的凭证行）
    ok = ?SUP:sql_exec(
        Conn,
        <<
            "INSERT INTO enterprise_oa_login_ticket(digest,application_id,"
            "credential_id,external_user_id,intent,challenge,stage) VALUES("
            "digest('",
            ?OLD_TICKET_DIGEST/binary,
            "','sha256'),",
            (integer_to_binary(?OLD_APP))/binary,
            ",",
            (integer_to_binary(?OLD_ACTIVE_CRED))/binary,
            ",'legacy-external-user','login','aaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaa','issued')"
        >>
    ),
    %% 历史审计事件
    ok = ?SUP:sql_exec(
        Conn,
        <<
            "INSERT INTO enterprise_audit_event(id,organization_id,resource_type,"
            "resource_id,action,actor_role,detail) VALUES(",
            (integer_to_binary(?OLD_AUDIT_ID))/binary,
            ",",
            (integer_to_binary(?OLD_ORG))/binary,
            ",'enterprise_application',",
            (integer_to_binary(?OLD_APP))/binary,
            ",'r10.legacy.audit','platform_admin','{\"legacy\":true}'::jsonb)"
        >>
    ),
    ok.

assert_retired(Conn) ->
    ?assertEqual(
        0,
        scalar(
            Conn,
            <<"SELECT count(*) FROM enterprise_application_credential WHERE status='active'">>,
            []
        )
    ),
    ?assertEqual(2, scalar(Conn, <<"SELECT count(*) FROM enterprise_application_credential">>, [])),
    Row1 = one(Conn, <<
        "SELECT status, revoked_at IS NOT NULL AS has_revoked_at, secret_digest, credential_prefix"
        " FROM enterprise_application_credential WHERE id=",
        (integer_to_binary(?OLD_ACTIVE_CRED))/binary
    >>),
    ?assertEqual(<<"revoked">>, maps:get(<<"status">>, Row1)),
    ?assertEqual(true, maps:get(<<"has_revoked_at">>, Row1)),
    ?assertEqual(binary:copy(<<"a">>, 64), maps:get(<<"secret_digest">>, Row1)),
    ?assertEqual(<<"r10legacy_r10_legacy_1">>, maps:get(<<"credential_prefix">>, Row1)),
    Row2 = one(Conn, <<
        "SELECT status, revoked_at = '",
        ?OLD_REVOKED_AT/binary,
        "'::timestamptz AS kept_at, credential_prefix"
        " FROM enterprise_application_credential WHERE id=",
        (integer_to_binary(?OLD_REVOKED_CRED))/binary
    >>),
    ?assertEqual(<<"revoked">>, maps:get(<<"status">>, Row2)),
    ?assertEqual(true, maps:get(<<"kept_at">>, Row2)),
    ?assertEqual(<<"r10legacy_r10_legacy_2">>, maps:get(<<"credential_prefix">>, Row2)),
    Ticket = one(Conn, <<
        "SELECT application_id, credential_id, external_user_id"
        " FROM enterprise_oa_login_ticket WHERE digest=digest('",
        ?OLD_TICKET_DIGEST/binary,
        "','sha256')"
    >>),
    ?assertEqual(?OLD_APP, maps:get(<<"application_id">>, Ticket)),
    ?assertEqual(?OLD_ACTIVE_CRED, maps:get(<<"credential_id">>, Ticket)),
    ?assertEqual(<<"legacy-external-user">>, maps:get(<<"external_user_id">>, Ticket)),
    Audit = one(Conn, <<
        "SELECT organization_id, resource_id, action, detail FROM enterprise_audit_event WHERE id=",
        (integer_to_binary(?OLD_AUDIT_ID))/binary
    >>),
    ?assertEqual(?OLD_ORG, maps:get(<<"organization_id">>, Audit)),
    ?assertEqual(?OLD_APP, maps:get(<<"resource_id">>, Audit)),
    ?assertEqual(<<"r10.legacy.audit">>, maps:get(<<"action">>, Audit)),
    Detail = maps:get(<<"detail">>, Audit),
    Decoded =
        case is_binary(Detail) of
            true -> jsone:decode(Detail);
            false -> Detail
        end,
    ?assertEqual(#{<<"legacy">> => true}, Decoded).

table_comment(Conn) ->
    maps:get(
        <<"obj_description">>,
        one(
            Conn,
            <<"SELECT obj_description('public.enterprise_application_credential'::regclass, 'pg_class') AS obj_description">>
        )
    ).

one(Conn, Sql) ->
    case elib_pg:query(Conn, Sql, []) of
        {ok, [Row | _]} -> Row;
        {ok, []} -> #{};
        {error, Reason} -> erlang:error({sql_error, Reason, Sql})
    end.

scalar(Conn, Sql, Params) ->
    Row = one(Conn, Sql, Params),
    case maps:values(Row) of
        [V | _] -> V;
        [] -> undefined
    end.

one(Conn, Sql, Params) ->
    case elib_pg:query(Conn, Sql, Params) of
        {ok, [Row | _]} -> Row;
        {ok, []} -> #{};
        {error, Reason} -> erlang:error({sql_error, Reason, Sql})
    end.
