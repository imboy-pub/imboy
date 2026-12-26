-module(oa_direct_cloud_retention_pg_tests).
-include_lib("eunit/include/eunit.hrl").
-define(H, intbe02_http_support).

retention_test_() ->
    %% 受控让位（仓库先例：attachment_lifecycle_v5_pg_tests 的 r20_test_/
    %% v5_gate_pinned：eunit 无 {skip, ...} 顶层描述符，生成器返回空清单
    %% 才是等价的静默让位机制）。本套件是"需显式钉库 env 才有意义"的
    %% 专属专项套件（见 msg_accepted_at_pg_tests 头注）：OA_CLOUD_MARKER_PORT
    %% 是其 marker 端口钉库合同——scripts/quality.escript 与
    %% scripts/ci/native-eunit-run.sh 显式导出该 env 指向本 run 的隔离 PG；
    %% nightly 全量 legacy 裸跑（make eunit-local-legacy）不导出，setup_
    %% owned 的端口断言（默认 4337 phase1 容器）必然 badmatch（CI
    %% run 41393644512 实证 expected 4337 vs 实际 4323）。缺合同 env 时在
    %% 生成器入口让位，不进 setup；env 在场时端口断言原样保留（守卫语义
    %% 不变，防误连共享库）。
    case os:getenv("OA_CLOUD_MARKER_PORT") of
        V when is_list(V), V =/= "" ->
            retention_units();
        _ ->
            io:format(user, "OA_CLOUD_EUNIT_YIELD missing_env=\"OA_CLOUD_MARKER_PORT\"~n", []),
            []
    end.

retention_units() ->
    {timeout, 900,
        {setup, fun setup/0, fun close/1, fun(S) ->
            {inorder, [
                {"human_http_all_device_ack_keeps_cloud_body", fun() ->
                    ack_retention(S, <<"human">>)
                end},
                {"system_http_all_device_ack_keeps_cloud_body", fun() ->
                    ack_retention(S, <<"system">>)
                end},
                {"archive_fault_rolls_back_acceptance_and_idempotency_then_retries", fun() ->
                    archive_fault(S)
                end},
                {"caller_archive_replay_is_strict_and_cross_partition_safe", fun() -> replay(S) end},
                {"two_archive_waiters_keep_original_sequence_and_single_body", fun() ->
                    waiters(S)
                end},
                {"late_audit_failure_rolls_back_archive_and_retries", fun() -> audit_fault(S) end},
                {"compressed_body_and_runtime_jobs_preserve_authorized_http_read", fun() ->
                    compressed(S)
                end}
            ]}
        end}}.
setup() ->
    Base = intbe02_sso_support:setup_all(),
    S = Base#{
        previous_jwt => application:get_env(imboy, jwt_key),
        previous_archive => application:get_env(imboy, msg_archive_enabled),
        previous_super => application:get_env(imboy, super_account),
        previous_pool => application:get_env(imboy, pg_conf)
    },
    try
        setup_owned(S)
    catch
        Class:Reason:Stack ->
            try
                close(S)
            catch
                CleanupClass:CleanupReason:CleanupStack ->
                    erlang:raise(
                        Class,
                        {setup_cleanup_failed, Reason, {CleanupClass, CleanupReason, CleanupStack}},
                        Stack
                    )
            end,
            erlang:raise(Class, Reason, Stack)
    end.

setup_owned(S) ->
    %% marker server 端口断言：默认沿用 phase1 的 4337 隔离容器；后续 run 经
    %% OA_CLOUD_MARKER_PORT 显式覆盖到自己的隔离 PG（如 relay 端口），防止
    %% 误连共享库的守卫语义不变。
    ExpectedMarkerPort = list_to_integer(os:getenv("OA_CLOUD_MARKER_PORT", "4337")),
    #{port := ExpectedMarkerPort} = maps:get(server, S),
    C = maps:get(conn, S),
    PreviousSuper = maps:get(previous_super, S),
    PreviousPool = maps:get(previous_pool, S),
    {ok, SourceOpts} = PreviousSuper,
    OwnOpts = SourceOpts#{database => maps:get(db, S)},
    application:set_env(imboy, super_account, OwnOpts),
    {ok, Pool} = PreviousPool,
    application:set_env(imboy, pg_conf, Pool#{start_mfa => {epgsql, connect, [OwnOpts]}}),
    ?assertEqual(
        {ok, inttest_marker_db:migration_head(), false},
        erlang_migrate:version(#{conn => C, dir => "priv/migrations"})
    ),
    ?assertEqual(0, count(C, <<"config">>)),
    io:format(user, "OWN_MARKER ~s PORT~B SCHEMA169 CONFIG0~n", [
        maps:get(db, S), ExpectedMarkerPort
    ]),
    application:set_env(imboy, msg_archive_enabled, false),
    lists:foreach(
        fun(D) ->
            ok = ?H:sql_exec(
                C,
                <<"INSERT INTO user_device(id,user_id,device_id,status,last_active_at) VALUES($1,995012,$2,1,NOW())">>,
                [elib_tsid:generate(user_device), D]
            )
        end,
        [<<"oa-cloud-device-a">>, <<"oa-cloud-device-b">>]
    ),
    ok = app_version_ds:set_sign_key(
        <<"synthetic">>,
        <<"oa-cloud">>,
        <<"synthetic.oa-cloud">>,
        <<"synthetic-oa-cloud-device-key">>
    ),
    S.
close(S) ->
    Operations = [
        fun() -> restore_env(jwt_key, maps:get(previous_jwt, S)) end,
        fun() -> restore_env(msg_archive_enabled, maps:get(previous_archive, S)) end,
        fun() -> restore_env(super_account, maps:get(previous_super, S)) end,
        fun() -> restore_env(pg_conf, maps:get(previous_pool, S)) end,
        fun() -> intbe02_sso_support:teardown_all(S) end,
        fun() -> inttest_marker_db:release(S) end
    ],
    Errors = lists:filtermap(
        fun(F) ->
            try F() of
                ok -> false;
                Other -> {true, {unexpected_cleanup_result, Other}}
            catch
                Class:Reason:Stack -> {true, {Class, Reason, Stack}}
            end
        end,
        Operations
    ),
    case Errors of
        [] -> ok;
        _ -> error({oa_fixture_cleanup_failed, Errors})
    end.

body(S, Mode) ->
    B = #{
        <<"sender_mode">> => Mode,
        <<"recipient_user_id">> => <<"intbe02-ext-h2">>,
        <<"msg_type">> => <<"text">>,
        <<"content">> => <<"synthetic durable OA body">>
    },
    case Mode of
        <<"human">> ->
            #{ext_sub := ExternalSender} = maps:get(sso, S),
            B#{<<"sender_user_id">> => ExternalSender};
        _ ->
            B
    end.
key() -> <<"oa-cloud-", (integer_to_binary(elib_tsid:generate(msg_store)))/binary>>.
send(S, Mode, Key) ->
    intbe02_sso_support:sys_http(
        S, <<"POST">>, <<"/api/internal/v1/messages/direct">>, body(S, Mode), ?H:idem(Key)
    ).
accepted(R) ->
    ?assertEqual(200, maps:get(status, R)),
    maps:get(<<"msg_id">>, jsone:decode(maps:get(body, R))).
row(C, M) ->
    (?H:one(C, <<"SELECT *,payload::text AS payload FROM msg_c2c WHERE msg_id=$1">>, [M]))#{
        <<"type">> => <<"c2c">>
    }.
ack_retention(#{conn := C} = S, Mode) ->
    K = key(),
    R = send(S, Mode, K),
    M = accepted(R),
    Original = row(C, M),
    ok = msg_ack_logic:client_ack(<<"c2c">>, M, 995012, <<"oa-cloud-device-a">>),
    ?assertEqual(1, count_msg(C, <<"msg_c2c">>, M)),
    ok = msg_ack_logic:client_ack(<<"c2c">>, M, 995012, <<"oa-cloud-device-b">>),
    ?assertEqual(0, count_msg(C, <<"msg_c2c">>, M)),
    ?assertEqual(1, count_msg(C, <<"enterprise_message_origin">>, M)),
    ?assertEqual(1, count_msg(C, <<"msg_store">>, M)),
    [Archived] = rows(C, <<"SELECT * FROM msg_store WHERE msg_id=$1">>, [M]),
    ?assertEqual(maps:get(<<"conv_seq">>, Original), maps:get(<<"conv_seq">>, Archived)),
    ?assertEqual(
        jsone:decode(maps:get(<<"payload">>, Original)),
        jsone:decode(maps:get(<<"payload">>, Archived))
    ),
    ?assertEqual(null, maps:get(<<"e2ee">>, Archived)),
    ?assertEqual(maps:get(body, R), maps:get(body, send(S, Mode, K))),
    ?assertEqual(1, count_msg(C, <<"msg_store">>, M)),
    {ok, History} = messaging_logic:history(
        995012, <<"c2c">>, integer_to_binary(maps:get(<<"from_id">>, Original)), 0, 100
    ),
    ?assert(
        lists:any(fun(H) -> maps:get(<<"msg_id">>, H) =:= M end, maps:get(<<"messages">>, History))
    ),
    {ok, Other} = messaging_logic:history(
        995013, <<"c2c">>, integer_to_binary(maps:get(<<"from_id">>, Original)), 0, 100
    ),
    ?assertNot(
        lists:any(fun(H) -> maps:get(<<"msg_id">>, H) =:= M end, maps:get(<<"messages">>, Other))
    ).
archive_fault(#{conn := C} = S) ->
    K = key(),
    Before = snapshot(C),
    ok = ?H:sql_exec(
        C,
        <<"CREATE FUNCTION oa_cloud_fault() RETURNS trigger LANGUAGE plpgsql AS $$ BEGIN RAISE EXCEPTION 'synthetic archive fault' USING ERRCODE='23505'; END $$">>
    ),
    ok = ?H:sql_exec(
        C,
        <<"CREATE TRIGGER oa_cloud_fault BEFORE INSERT ON msg_store FOR EACH ROW EXECUTE FUNCTION oa_cloud_fault()">>
    ),
    try
        R = send(S, <<"human">>, K),
        ?assertEqual(500, maps:get(status, R)),
        ?assertEqual(Before, snapshot(C))
    after
        ok = ?H:sql_exec(C, <<"DROP TRIGGER oa_cloud_fault ON msg_store">>),
        ok = ?H:sql_exec(C, <<"DROP FUNCTION oa_cloud_fault()">>)
    end,
    M = accepted(send(S, <<"human">>, K)),
    ?assertEqual(1, count_msg(C, <<"msg_store">>, M)).
replay(#{conn := C} = S) ->
    M = accepted(send(S, <<"human">>, key())),
    Row = row(C, M),
    ?assertEqual(ok, elib_pg:with_tx(fun(Tx) -> msg_archive_repo:archive_tx(Tx, Row) end)),
    Decoded = jsone:decode(maps:get(<<"payload">>, Row)),
    ?assertEqual(
        ok,
        elib_pg:with_tx(fun(Tx) ->
            msg_archive_repo:archive_tx(Tx, Row#{<<"payload">> => Decoded})
        end)
    ),
    ?assertMatch(
        {rollback, _},
        elib_pg:with_tx(fun(Tx) ->
            msg_archive_repo:archive_tx(Tx, Row#{<<"payload">> => <<"{\"content\":\"different\"}">>})
        end)
    ),
    ?assertMatch(
        {rollback, _},
        elib_pg:with_tx(fun(Tx) ->
            msg_archive_repo:archive_tx(Tx, Row#{<<"created_at">> => <<"2024-01-01T00:00:00Z">>})
        end)
    ),
    lists:foreach(
        fun({K, V}) ->
            ?assertMatch(
                {rollback, _},
                elib_pg:with_tx(fun(Tx) ->
                    msg_archive_repo:archive_tx(Tx, Row#{K => V})
                end)
            )
        end,
        [
            {<<"from_id">>, 995013},
            {<<"to_id">>, 995013},
            {<<"conv_seq">>, 999},
            {<<"server_ts">>, <<"2024-01-01T00:00:00Z">>},
            {<<"expire_at">>, <<"2027-01-01T00:00:00Z">>},
            {<<"sender_did">>, <<"different-device">>},
            {<<"e2ee">>, #{<<"ciphertext">> => <<"different">>}},
            {<<"msg_type">>, <<"file">>}
        ]
    ),
    ?assertEqual(1, count_msg(C, <<"msg_store">>, M)).
waiters(#{conn := C} = S) ->
    M = accepted(send(S, <<"human">>, key())),
    Row = row(C, M),
    Before = ?H:one(
        C,
        <<"SELECT seq FROM msg_store_seq WHERE conv_key=$1">>,
        [msg_archive_repo:conv_key(<<"c2c">>, 995011, 995012)]
    ),
    {ok, Opts} = application:get_env(imboy, super_account),
    {ok, Lock} = inttest_marker_db:safe_connect(Opts),
    Parent = self(),
    Ref = make_ref(),
    try
        ok = ?H:sql_exec(Lock, <<"BEGIN">>),
        #{<<"pid">> := Pid} = ?H:one(Lock, <<"SELECT pg_backend_pid() AS pid">>),
        _ = rows(Lock, <<"SELECT pg_advisory_xact_lock(hashtextextended('msg_c2c:'||$1,0))">>, [M]),
        lists:foreach(
            fun(_) ->
                spawn(fun() ->
                    Parent !
                        {Ref, elib_pg:with_tx(fun(Tx) -> msg_archive_repo:archive_tx(Tx, Row) end)}
                end)
            end,
            [1, 2]
        ),
        wait_two(C, Pid, 150),
        ok = ?H:sql_exec(Lock, <<"COMMIT">>),
        lists:foreach(
            fun(_) ->
                receive
                    {Ref, R} -> ?assertEqual(ok, R)
                after 3000 -> error(archive_waiter_timeout)
                end
            end,
            [1, 2]
        ),
        ?assertEqual(1, count_msg(C, <<"msg_store">>, M)),
        ?assertEqual(
            Before,
            ?H:one(
                C,
                <<"SELECT seq FROM msg_store_seq WHERE conv_key=$1">>,
                [msg_archive_repo:conv_key(<<"c2c">>, 995011, 995012)]
            )
        )
    after
        ?H:sql_exec(Lock, <<"ROLLBACK">>),
        epgsql:close(Lock)
    end.
wait_two(_, _, 0) ->
    error(two_real_archive_waiters_missing);
wait_two(C, Pid, N) ->
    #{<<"n">> := Count} = ?H:one(
        C,
        <<"SELECT count(*) AS n FROM pg_stat_activity WHERE datname=current_database() AND wait_event_type='Lock' AND $1=ANY(pg_blocking_pids(pid))">>,
        [Pid]
    ),
    case Count >= 2 of
        true ->
            ok;
        false ->
            timer:sleep(10),
            wait_two(C, Pid, N - 1)
    end.
audit_fault(#{conn := C} = S) ->
    K = key(),
    Before = snapshot(C),
    ok = ?H:sql_exec(
        C,
        <<"CREATE FUNCTION oa_audit_fault() RETURNS trigger LANGUAGE plpgsql AS $$ BEGIN RAISE EXCEPTION 'synthetic late audit fault'; END $$">>
    ),
    ok = ?H:sql_exec(
        C,
        <<"CREATE TRIGGER oa_audit_fault BEFORE INSERT ON enterprise_audit_event FOR EACH ROW EXECUTE FUNCTION oa_audit_fault()">>
    ),
    try
        ?assertEqual(500, maps:get(status, send(S, <<"human">>, K))),
        ?assertEqual(Before, snapshot(C))
    after
        ok = ?H:sql_exec(C, <<"DROP TRIGGER oa_audit_fault ON enterprise_audit_event">>),
        ok = ?H:sql_exec(C, <<"DROP FUNCTION oa_audit_fault()">>)
    end,
    M = accepted(send(S, <<"human">>, K)),
    ?assertEqual(1, count_msg(C, <<"msg_store">>, M)).
compressed(#{conn := C} = S) ->
    R = send(S, <<"human">>, key()),
    M = accepted(R),
    ok = msg_ack_logic:client_ack(<<"c2c">>, M, 995012, <<"oa-cloud-device-a">>),
    ok = msg_ack_logic:client_ack(<<"c2c">>, M, 995012, <<"oa-cloud-device-b">>),
    ?assertEqual(0, count_msg(C, <<"msg_c2c">>, M)),
    ?assertMatch(
        [_ | _],
        rows(
            C,
            <<"SELECT job_id FROM timescaledb_information.jobs WHERE hypertable_name='msg_store' AND proc_name='policy_compression' AND (config->>'compress_after')::interval=INTERVAL '3 days'">>,
            []
        )
    ),
    ?assertEqual(
        [],
        rows(
            C,
            <<"SELECT job_id FROM timescaledb_information.jobs WHERE hypertable_name='msg_store' AND proc_name='policy_retention'">>,
            []
        )
    ),
    ?assertMatch(
        [_ | _],
        rows(
            C,
            <<"SELECT compress_chunk(c,if_not_compressed=>true) FROM show_chunks('msg_store') c">>,
            []
        )
    ),
    ?assertMatch(
        [_ | _],
        rows(
            C,
            <<"SELECT chunk_name FROM timescaledb_information.chunks WHERE hypertable_name='msg_store' AND is_compressed">>,
            []
        )
    ),
    H = history_http(S, 995012),
    ?assert(lists:any(fun(X) -> maps:get(<<"msg_id">>, X) =:= M end, H)),
    ?assertNot(lists:any(fun(X) -> maps:get(<<"msg_id">>, X) =:= M end, history_http(S, 995013))).
history_http(S, Uid) ->
    application:set_env(imboy, jwt_key, <<"synthetic-oa-cloud-jwt-only-key">>),
    Did = <<"oa-cloud-device-a">>,
    Token = token_ds:encrypt_token(Uid),
    Sign = elib_hasher:hmac_sha256(
        <<Did/binary, "|oa-cloud|synthetic|synthetic.oa-cloud">>,
        <<"synthetic-oa-cloud-device-key">>
    ),
    Headers = #{
        <<"authorization">> => <<"Bearer ", Token/binary>>,
        <<"did">> => Did,
        <<"vsn">> => <<"oa-cloud">>,
        <<"cos">> => <<"synthetic">>,
        <<"pkg">> => <<"synthetic.oa-cloud">>,
        <<"sign">> => Sign,
        <<"method">> => <<"sha256">>
    },
    R = ?H:http(
        maps:get(port, S),
        <<"GET">>,
        <<"/api/v1/msg/history?chat_type=c2c&peer_id=995011&after_seq=0&limit=100">>,
        <<>>,
        Headers
    ),
    ?assertEqual(200, maps:get(status, R)),
    #{<<"code">> := 0, <<"payload">> := #{<<"messages">> := Messages}} = jsone:decode(
        maps:get(body, R)
    ),
    Messages.
restore_env(K, {ok, V}) -> application:set_env(imboy, K, V);
restore_env(K, undefined) -> application:unset_env(imboy, K).
rows(C, Sql, P) ->
    {ok, R} = elib_pg:query(C, Sql, P),
    R.
count(C, T) -> maps:get(<<"n">>, ?H:one(C, [<<"SELECT count(*) AS n FROM ">>, T])).
count_msg(C, T, M) ->
    maps:get(
        <<"n">>, ?H:one(C, [<<"SELECT count(*) AS n FROM ">>, T, <<" WHERE msg_id=$1">>], [M])
    ).
snapshot(C) ->
    [
        maps:get(
            <<"v">>,
            ?H:one(C, [
                <<"SELECT COALESCE(jsonb_agg(to_jsonb(t) ORDER BY to_jsonb(t)::text),'[]'::jsonb)::text AS v FROM ">>,
                T,
                <<" t">>
            ])
        )
     || T <-
            [
                <<"msg_c2c">>,
                <<"msg_store">>,
                <<"msg_store_seq">>,
                <<"enterprise_message_origin">>,
                <<"enterprise_audit_event">>,
                <<"enterprise_internal_idempotency">>
            ]
    ].
