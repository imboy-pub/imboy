-module(imboy_migrate_tests).
-include_lib("eunit/include/eunit.hrl").
-include("eunit_setup.hrl").

get_scripts_path_from_string_config_test_() ->
    ?WITH_MECK(
        config_ds,
        [
            {'env', 1, fun(scripts_path) -> "/path/to/migrations" end}
        ],
        fun() ->
            ?assertEqual("/path/to/migrations", imboy_migrate:get_scripts_path())
        end
    ).

get_scripts_path_from_binary_config_test_() ->
    ?WITH_MECK(
        config_ds,
        [
            {'env', 1, fun(scripts_path) -> <<"/binary/path/migrations">> end}
        ],
        fun() ->
            ?assertEqual("/binary/path/migrations", imboy_migrate:get_scripts_path())
        end
    ).

get_scripts_path_expands_project_dir_placeholder_test_() ->
    ?WITH_MECK(
        config_ds,
        [
            {'env', 1, fun(scripts_path) -> "$PROJECT_DIR/migrations" end}
        ],
        fun() ->
            ?assertEqual(
                filename:join(code:priv_dir(imboy), "migrations"),
                imboy_migrate:get_scripts_path()
            )
        end
    ).

get_scripts_path_falls_back_to_priv_dir_test_() ->
    ?WITH_MECK(
        config_ds,
        [
            {'env', 1, fun(scripts_path) -> undefined end}
        ],
        fun() ->
            ?assertEqual(
                filename:join(code:priv_dir(imboy), "migrations"),
                imboy_migrate:get_scripts_path()
            )
        end
    ).

%% 历史一次性 msg_v2 迁移入口及其私有 SQL 文件执行 helper 已移除；
%% 防止旧 API 被误恢复（全仓无调用方，依赖的 2023 年 SQL 文件已不存在）。
legacy_msg_v2_migration_removed_test() ->
    ?assertNot(
        lists:member({migrate_to_msg_v2, 0}, imboy_migrate:module_info(exports))
    ).

set_max_id_seq_counts_successes_and_failures_test_() ->
    ScriptsPath = filename:join(code:priv_dir(imboy), "migrations"),
    ?WITH_MECKS(
        [
            {config_ds, [
                {'env', 1, fun
                    (super_account) -> #{host => "localhost", database => "test"};
                    (scripts_path) -> ScriptsPath
                end}
            ]},
            {file, [
                {'read_file', 1, fun(_File) ->
                    {ok, <<"-- comment\nSELECT 1;\nINVALID SQL;">>}
                end}
            ]},
            {epgsql, [
                {'connect', 1, fun(_Conf) -> {ok, self()} end},
                {'squery', 2, fun(_Conn, Sql) ->
                    case Sql of
                        "SELECT 1;" -> {ok, [], []};
                        _ -> {error, syntax_error}
                    end
                end},
                {'close', 1, fun(_Conn) -> ok end}
            ]}
        ],
        fun() ->
            ?assertEqual(
                #{success => 1, fail => 1},
                imboy_migrate:set_max_id_seq()
            )
        end
    ).

set_max_id_seq_ignores_comments_and_empty_lines_test_() ->
    ScriptsPath = filename:join(code:priv_dir(imboy), "migrations"),
    ?WITH_MECKS(
        [
            {config_ds, [
                {'env', 1, fun
                    (super_account) -> #{host => "localhost"};
                    (scripts_path) -> ScriptsPath
                end}
            ]},
            {file, [
                {'read_file', 1, fun(_File) ->
                    {ok, <<"# shell comment\n-- sql comment\n\nSELECT 1;">>}
                end}
            ]},
            {epgsql, [
                {'connect', 1, fun(_Conf) -> {ok, self()} end},
                {'squery', 2, fun(_Conn, "SELECT 1;") -> {ok, [], []} end},
                {'close', 1, fun(_Conn) -> ok end}
            ]}
        ],
        fun() ->
            ?assertEqual(
                #{success => 1, fail => 0},
                imboy_migrate:set_max_id_seq()
            )
        end
    ).

migrate_msg_payload_plaintext_aggregates_per_table_results_test_() ->
    ?WITH_MECKS(
        [
            {config_ds, [
                {'env', 1, fun(postgre_aes_key) -> <<"test_key">> end}
            ]},
            {msg_c2c_repo, [
                {'tablename', 0, fun() -> <<"msg_c2c">> end}
            ]},
            {msg_c2g_repo, [
                {'tablename', 0, fun() -> <<"msg_c2g">> end}
            ]},
            {msg_c2s_repo, [
                {'tablename', 0, fun() -> <<"msg_c2s">> end}
            ]},
            {msg_s2c_repo, [
                {'tablename', 0, fun() -> <<"msg_s2c">> end}
            ]},
            {msg_store_repo, [
                {'tablename', 0, fun() -> <<"msg_store">> end}
            ]},
            {elib_pg, [
                {'execute', 2, fun(_Sql, [<<"test_key">>]) -> {ok, 5} end}
            ]}
        ],
        fun() ->
            Result = imboy_migrate:migrate_msg_payload_plaintext(),
            ?assertEqual({ok, 5}, maps:get(<<"msg_c2c">>, Result)),
            ?assertEqual({ok, 5}, maps:get(<<"msg_c2g">>, Result)),
            ?assertEqual({ok, 5}, maps:get(<<"msg_c2s">>, Result)),
            ?assertEqual({ok, 5}, maps:get(<<"msg_s2c">>, Result)),
            ?assertEqual({ok, 5}, maps:get(<<"msg_store">>, Result))
        end
    ).

%% PG30 W-1（IMBOY-PG30-RELEASE-REKEY-20261215）回归：迁移失败形态三分——
%% {migration_pg_unavailable, _}（PG 此刻不可达，boot 可降级为后台延迟迁移）/
%% {migration_connect_failed, _}（凭据等配置故障，必须 fail-fast 拒启）/ schema
%% 故障原样 raise；迁移中途断连不得被误记为 schema 故障。
migrate_pg_unavailable_distinguished_test_() ->
    {timeout, 60, fun() -> pure_mock_fixture:run(fun migrate_failure_classification_case/0) end}.

migrate_failure_classification_case() ->
    WithConnectError = fun(Reason, Tag) ->
        pure_mock_fixture:with_mocks(
            [
                migrate_env_mock(),
                {epgsql, [{connect, 1, {error, Reason}}]}
            ],
            fun() -> ?assertError({Tag, Reason}, imboy_migrate:migrate()) end
        )
    end,
    %% PG 此刻不可达：网络层白名单 + 服务器瞬时 SQLSTATE 类（epgsql #error{} 形态）
    [
        WithConnectError(R, migration_pg_unavailable)
     || R <- [
            econnrefused,
            timeout,
            nxdomain,
            %% 崩溃/重启后仍在恢复期（57P03）、恢复期连接数打满（53300）
            {error, error, <<"57P03">>, cannot_connect_now, <<"starting up">>, []},
            {error, error, <<"53300">>, too_many_connections, <<"sorry">>, []}
        ]
    ],
    %% 配置故障：凭据/库名/权限 + 未预期形态一律 fail-fast，不得降级
    [
        WithConnectError(R, migration_connect_failed)
     || R <- [
            invalid_password,
            invalid_authorization_specification,
            {error, error, <<"3D000">>, invalid_catalog_name, <<"no db">>, []},
            {error, error, <<"42501">>, insufficient_privilege, <<"denied">>, []},
            {unsupported_auth_method, <<"x">>},
            some_unanticipated_reason
        ]
    ],
    %% 连接成功后的迁移中途断连：按 PG 不可达处理（延迟 worker 继续重试）
    WithConn = fun(Squery, Check) ->
        pure_mock_fixture:with_mocks(
            [
                migrate_env_mock(),
                {epgsql, [
                    {connect, 1, {ok, mig_conn}},
                    {squery, 2, Squery},
                    {close, 1, ok}
                ]}
            ],
            Check
        )
    end,
    WithConn(
        fun(_Conn, _Sql) -> {error, closed} end,
        fun() ->
            ?assertError(
                {migration_pg_unavailable,
                    {connection_lost, {migration_lineage_check_failed, closed}}},
                imboy_migrate:migrate()
            )
        end
    ),
    WithConn(
        fun(_Conn, _Sql) -> exit(noproc) end,
        fun() ->
            ?assertError(
                {migration_pg_unavailable, {connection_lost, noproc}}, imboy_migrate:migrate()
            )
        end
    ),
    %% 连接仍存活的 schema 故障：原样 raise（拒绝启动 / 停止重试）
    WithConn(
        fun
            (_Conn, <<"SELECT 1">>) -> {ok, [], [{<<"1">>}]};
            (_Conn, _Sql) -> {ok, [], [{<<"t">>}]}
        end,
        fun() -> ?assertError({migration_lineage_conflict, 321}, imboy_migrate:migrate()) end
    ),
    %% 静默探测：端口未监听 → false；可连 → true；host/port 缺失 → true（无从探测，
    %% 交给真实连接分类，绝不因探测误判而永不等）
    pure_mock_fixture:with_mocks(
        [migrate_env_mock()],
        fun() -> ?assertNot(imboy_migrate:pg_listening()) end
    ),
    pure_mock_fixture:with_mocks(
        [
            {config_ds, [
                {env, 1, fun
                    (super_account) -> #{username => "x", password => "y"};
                    (scripts_path) -> "/tmp/imboy_migrate_tests_nonexistent"
                end},
                {env, 2, fun(_Attr, Default) -> Default end}
            ]}
        ],
        fun() -> ?assert(imboy_migrate:pg_listening()) end
    ),
    {ok, ListenSock} = gen_tcp:listen(0, [{ip, {127, 0, 0, 1}}]),
    {ok, ListenPort} = inet:port(ListenSock),
    try
        pure_mock_fixture:with_mocks(
            [
                {config_ds, [
                    {env, 1, fun
                        (super_account) ->
                            #{
                                host => <<"127.0.0.1">>,
                                port => ListenPort,
                                username => "x",
                                password => "y"
                            };
                        (scripts_path) ->
                            "/tmp/imboy_migrate_tests_nonexistent"
                    end},
                    {env, 2, fun(_Attr, Default) -> Default end}
                ]}
            ],
            fun() -> ?assert(imboy_migrate:pg_listening()) end
        )
    after
        gen_tcp:close(ListenSock)
    end.

%% 回归锚（review 实证缺陷）：epgsql:connect/1 把连接进程 link 到调用方，连接失败时
%% 该进程以非 normal 原因退出——不 trap_exit 的调用方必须仍拿到分类错误而不是被
%% 这条 link 杀死（延迟迁移 worker 曾因此在第一次重试就静默死亡）。真实 epgsql，不 mock。
migrate_caller_survives_real_connect_failure_test_() ->
    {timeout, 60, fun() -> pure_mock_fixture:run(fun migrate_real_connect_failure_case/0) end}.

migrate_real_connect_failure_case() ->
    %% 真实连接失败会让 epgsql 的连接进程异常退出并刷 SASL 崩溃报告：测试期间静音
    Primary = logger:get_primary_config(),
    ok = logger:set_primary_config(Primary#{level => none}),
    try
        pure_mock_fixture:with_mocks(
            [migrate_env_mock()], fun migrate_real_connect_failure_worker/0
        )
    after
        ok = logger:set_primary_config(Primary)
    end.

%% 调用方与真实延迟 worker 同构：spawn 出来的普通进程（不 trap_exit），父进程只
%% monitor。连接进程的 EXIT 信号是异步的：worker 失败后必须像真实 worker 那样进入
%% 下一轮等待（timer:sleep），kill 才会在那里生效——否则短命的 worker 跑完就正常
%% 退出，缺陷被掩盖。被 link 杀死 → DOWN（缺陷形态）；修复后 worker 熬过等待，亲自
%% 送回重试判定，且探测与真实连接对同一端口判定一致。
migrate_real_connect_failure_worker() ->
    Parent = self(),
    Ref = make_ref(),
    Worker =
        spawn(fun() ->
            _ = process_flag(trap_exit, false),
            Outcome = imboy_migrate:retry_outcome(fun imboy_migrate:migrate/0),
            Probe = imboy_migrate:pg_listening(),
            timer:sleep(200),
            Parent ! {Ref, Outcome, Probe}
        end),
    _ = erlang:monitor(process, Worker),
    receive
        {Ref, retry, false} ->
            ok;
        {Ref, Outcome, Probe} ->
            erlang:error({unexpected_worker_result, Outcome, Probe});
        {'DOWN', _, process, Worker, Reason} ->
            erlang:error({worker_killed_by_connect, Reason})
    after 30000 ->
        erlang:error(worker_timeout)
    end.

migrate_env_mock() ->
    {config_ds, [
        {env, 1, fun
            (super_account) ->
                #{
                    host => "127.0.0.1",
                    port => 1,
                    username => "mig_test",
                    database => "mig_test_db",
                    password => "mig_test_pw"
                };
            (scripts_path) ->
                "/tmp/imboy_migrate_tests_nonexistent"
        end},
        {env, 2, fun(_Attr, Default) -> Default end}
    ]}.

%% PG30：端口探测成功后、PG 真正接受启动报文前，连接可能只返回 sock_closed。
%% 延迟 worker 的特例不能放宽初次启动，也不能让重复断连无限循环。
deferred_socket_close_budget_test() ->
    Failure = {migration_connect_failed, sock_closed},
    Closed = fun() -> error(Failure) end,
    ?assertError(Failure, imboy_migrate:migrate_or_defer(Closed)),
    ?assertEqual({permanent, error, Failure}, imboy_migrate:retry_outcome(Closed)),
    ?assertEqual({retry, 0}, imboy_migrate:deferred_outcome(Closed, 1)),
    ?assertEqual(done, imboy_migrate:deferred_outcome(fun() -> ok end, 0)),
    lists:foreach(
        fun(Budget) ->
            lists:foreach(
                fun(Reason) ->
                    ?assertEqual(
                        {retry, Budget},
                        imboy_migrate:deferred_outcome(fun() -> error(Reason) end, Budget)
                    )
                end,
                [{migration_pg_unavailable, econnrefused}, {migration_failed, lock_timeout}]
            )
        end,
        [0, 1]
    ),
    ?assertEqual({permanent, error, Failure}, imboy_migrate:deferred_outcome(Closed, 0)).

deferred_socket_close_scope_test() ->
    lists:foreach(
        fun(Reason) ->
            ?assertEqual(
                {permanent, error, Reason},
                imboy_migrate:deferred_outcome(fun() -> error(Reason) end, 1)
            )
        end,
        [
            {migration_connect_failed, invalid_password},
            {migration_connect_failed,
                {error, error, <<"42501">>, insufficient_privilege, <<>>, []}},
            {migration_dirty, <<"dirty schema">>},
            {migration_failed, sock_closed},
            {migration_timeout, 50},
            sock_closed
        ]
    ),
    ?assertEqual(
        {permanent, exit, sock_closed},
        imboy_migrate:deferred_outcome(fun() -> exit(sock_closed) end, 1)
    ).

%% 延迟重试判定：PG 不可达/迁移锁超时继续重试；schema 故障、配置故障与未预期异常类
%% （exit/throw）永久失败并上报——worker 永不静默致死。纯函数直测（TEST 宏导出）。
deferred_retry_outcome_test() ->
    ?assertEqual(done, imboy_migrate:retry_outcome(fun() -> ok end)),
    ?assertEqual(
        retry,
        imboy_migrate:retry_outcome(fun() -> error({migration_pg_unavailable, econnrefused}) end)
    ),
    ?assertEqual(
        retry,
        imboy_migrate:retry_outcome(fun() ->
            error({migration_pg_unavailable, {connection_lost, noproc}})
        end)
    ),
    ?assertEqual(
        retry, imboy_migrate:retry_outcome(fun() -> error({migration_failed, lock_timeout}) end)
    ),
    ?assertEqual(
        {permanent, error, {migration_dirty, <<"hint">>}},
        imboy_migrate:retry_outcome(fun() -> error({migration_dirty, <<"hint">>}) end)
    ),
    ?assertEqual(
        {permanent, error, {migration_connect_failed, invalid_password}},
        imboy_migrate:retry_outcome(fun() -> error({migration_connect_failed, invalid_password}) end)
    ),
    ?assertEqual({permanent, exit, noproc}, imboy_migrate:retry_outcome(fun() -> exit(noproc) end)),
    ?assertEqual({permanent, throw, oops}, imboy_migrate:retry_outcome(fun() -> throw(oops) end)).

%% 延迟迁移状态：readiness/0 只在 done 时报告 ready；deferred_retry 一启动即置
%% pending（PG 恢复前的窗口保持 degraded），deferred_reset 清回 done。
deferred_status_lifecycle_test() ->
    ok = imboy_migrate:deferred_reset(),
    ?assertEqual(done, imboy_migrate:deferred_status()),
    Pid = imboy_migrate:deferred_retry(),
    try
        ?assertEqual(pending, imboy_migrate:deferred_status())
    after
        exit(Pid, kill),
        ok = imboy_migrate:deferred_reset()
    end,
    ?assertEqual(done, imboy_migrate:deferred_status()).

%% 启动期入口 migrate_or_defer/1（imboy_migrate:maybe_migrate/0 的 true 分支）：成功 → ok
%% 且不进入延迟态；PG 此刻不可达 → ok 并降级为后台延迟重试（状态置 pending）；
%% 其余失败原样 raise（拒绝启动）。
migrate_or_defer_test() ->
    ok = imboy_migrate:deferred_reset(),
    ?assertEqual(ok, imboy_migrate:migrate_or_defer(fun() -> ok end)),
    ?assertEqual(done, imboy_migrate:deferred_status()),
    try
        ?assertEqual(
            ok,
            imboy_migrate:migrate_or_defer(
                fun() -> error({migration_pg_unavailable, econnrefused}) end
            )
        ),
        ?assertEqual(pending, imboy_migrate:deferred_status())
    after
        %% 延迟 worker 只监视本测试进程，用例进程退出即随之退出；全局状态在此复位。
        ok = imboy_migrate:deferred_reset()
    end,
    ?assertEqual(done, imboy_migrate:deferred_status()),
    ?assertError(
        {migration_connect_failed, invalid_password},
        imboy_migrate:migrate_or_defer(
            fun() -> error({migration_connect_failed, invalid_password}) end
        )
    ),
    ?assertError(
        {migration_dirty, <<"hint">>},
        imboy_migrate:migrate_or_defer(fun() -> error({migration_dirty, <<"hint">>}) end)
    ),
    ?assertEqual(done, imboy_migrate:deferred_status()).

%% migrate/1 兜底超时：迁移 helper 卡死（连接永不返回）→ 到点 raise
%% migration_timeout 并 kill helper，调用方不再无限挂住；非法超时配置 fail-fast。
migrate_call_timeout_test_() ->
    {timeout, 30, fun() -> pure_mock_fixture:run(fun migrate_call_timeout_case/0) end}.

migrate_call_timeout_case() ->
    Previous = application:get_env(imboy, migrate_call_timeout_ms),
    try
        ok = application:set_env(imboy, migrate_call_timeout_ms, 50),
        pure_mock_fixture:with_mocks(
            [
                migrate_env_mock(),
                %% helper 卡在连接阶段：epgsql:connect 永不返回（模拟迁移卡死）。
                {epgsql, [
                    {connect, 1, fun(_Conf) ->
                        receive
                            stop -> {ok, stuck}
                        end
                    end}
                ]}
            ],
            fun() ->
                ?assertEqual(
                    {permanent, error, {migration_timeout, 50}},
                    imboy_migrate:retry_outcome(fun imboy_migrate:migrate/0)
                )
            end
        ),
        ok = application:set_env(imboy, migrate_call_timeout_ms, 0),
        ?assertError(
            {invalid_config, migrate_call_timeout_ms, 0},
            imboy_migrate:migrate()
        )
    after
        restore_migrate_env(Previous)
    end.

restore_migrate_env(undefined) ->
    application:unset_env(imboy, migrate_call_timeout_ms);
restore_migrate_env({ok, Value}) ->
    application:set_env(imboy, migrate_call_timeout_ms, Value).

%% 启动编排入口 maybe_migrate/0（自 imboy_app 迁入，2026-12-16）：auto_migrate
%% 三态。经 config_ds 打桩而非 meck 本模块（passthrough 自调用不走 mock 的
%% 项目已知坑）：disabled 时 epgsql.connect 零调用证明跳过迁移。
maybe_migrate_gate_test_() ->
    {timeout, 60, fun() -> pure_mock_fixture:run(fun maybe_migrate_gate_case/0) end}.

maybe_migrate_gate_case() ->
    ok = imboy_migrate:deferred_reset(),
    Disabled =
        {config_ds, [
            {env, 1, fun(_) -> #{} end},
            {env, 2, fun(_Attr, _Default) -> false end}
        ]},
    pure_mock_fixture:with_mocks(
        [Disabled, {epgsql, [{connect, 1, {error, econnrefused}}]}],
        fun() ->
            ?assertEqual(ok, imboy_migrate:maybe_migrate()),
            ?assertEqual(0, meck:num_calls(epgsql, connect, ['_']))
        end
    ),
    Invalid =
        {config_ds, [
            {env, 1, fun(_) -> #{} end},
            {env, 2, fun
                (auto_migrate, _Default) -> enabled;
                (_Attr, Default) -> Default
            end}
        ]},
    pure_mock_fixture:with_mocks(
        [Invalid],
        fun() ->
            ?assertError(
                {invalid_config, auto_migrate, enabled}, imboy_migrate:maybe_migrate()
            )
        end
    ),
    EnabledPgDown =
        {config_ds, [
            {env, 1, fun
                (super_account) -> #{host => "127.0.0.1", port => 1};
                (_) -> #{}
            end},
            {env, 2, fun(_Attr, Default) -> Default end}
        ]},
    pure_mock_fixture:with_mocks(
        [
            EnabledPgDown,
            {epgsql, [{connect, 1, {error, econnrefused}}]}
        ],
        fun() ->
            ?assertEqual(ok, imboy_migrate:maybe_migrate()),
            ?assertEqual(pending, imboy_migrate:deferred_status())
        end
    ),
    ok = imboy_migrate:deferred_reset().
