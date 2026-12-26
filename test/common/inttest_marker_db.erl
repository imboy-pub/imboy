-module(inttest_marker_db).

%% 真库集成测试的一次性 marker 库供给助手（test/common）。
%%
%% 由 ORG-BACKEND-TESTFIX-B（organization_member_repo_integration_tests，
%% 提交 3e9a011c）验证过的配方泛化而来：
%%   * fresh/prebuilt 仍用 <PREFIX>_PG_HOST/_PG_PORT/_PG_USER/_PG_PASSWORD
%%     (/_MAINT_DB) 覆盖 eunit VM 应用配置。显式 opt-in 的 clone 只从本
%%     worker 的 -config 文件解析维护连接，与控制器建模板的配置来源一致。
%%   * 每次运行建一次性 marker 库 inttest_<prefix>_<微秒>_<rand>：
%%     建库 → 预置 clean-deploy 前置的 12 个 PG 扩展 → erlang_migrate:up
%%     全链（strict，与生产/演练同口径）→ 调用方自持事务（BEGIN/ROLLBACK
%%     或自带 SAVEPOINT 方案）→ release/1 时 DROP DATABASE。
%%   * 无 skip 语义：环境/配置/建库/扩展/迁移任一失败都显式 error（带原因
%%     与 env 变量名），调用方不得 catch 成 skip。
%%   * 两个实操注意（TESTFIX-D 六套件实证）：① eunit 单测默认 5 秒超时会
%%     掐死全链迁移（130 迁移约 10-15 秒）——用例必须外包 {timeout, N≥900}；
%%     ② provision 中途进程被杀（超时杀/VM 崩溃）时 catch 清理不会执行，
%%     marker 库会残留并仅打 WARNING——调用方保证 {timeout,...} 防杀，
%%     残留库可按名称（inttest_ 前缀）人工 DROP。
%%
%% 用法（测试套件内）：
%%   setup_conn() ->
%%       inttest_marker_db:provision(
%%           #{env_prefix => <<"IMBOY_INTTEST">>,
%%             connect_extra => #{codecs => [{epgsql_codec_rfc3339_bin, []}]}}).
%%   close_conn(State) -> inttest_marker_db:release(State).
%%   %% State 内 conn 字段为已连接 epgsql pid；测试体自行 BEGIN/ROLLBACK。
%%   %% 可选 migration_target => 正整数：fresh 库 goto 指定版本；不得与 reuse 联用。

-export([provision/1, release/1, safe_connect/1, migration_head/0, schema_mode/1, connect_opts/2]).
-ifdef(TEST).
-export([await_connect/4, v5_tls_extra/2, template_plan/2, clone_server/3]).
-export([resolve_plan_server/5]).
-export([worker_config_file/2]).
-endif.

-define(EXTENSIONS, [
    <<"pgcrypto">>,
    <<"pg_jieba">>,
    <<"timescaledb">>,
    <<"vector">>,
    <<"postgis">>,
    <<"pg_trgm">>,
    <<"btree_gin">>,
    <<"btree_gist">>,
    <<"citext">>,
    <<"unaccent">>,
    <<"intarray">>,
    <<"pg_stat_statements">>
]).

-spec provision(map()) ->
    #{conn := pid(), maint_conn := pid(), db := binary(), server := map()}.
provision(Opts) when is_map(Opts) ->
    _ = schema_mode(Opts),
    ok = validate_connect_extra(maps:get(connect_extra, Opts, #{})),
    ok = require_authorized_marker_fixture(maps:get(env_prefix, Opts, <<"INTTEST">>)),
    case {maps:get(reuse, Opts, false), maps:find(migration_target, Opts)} of
        {true, {ok, _}} ->
            erlang:error(marker_db_migration_target_cannot_reuse);
        {_, {ok, Target}} when not is_integer(Target); Target =< 0 ->
            erlang:error({marker_db_invalid_migration_target, Target});
        {true, error} ->
            provision_shared(Opts);
        {false, _} ->
            provision_fresh(Opts)
    end.

%% V5 random marker databases are outside the receipt; bind identity and slot first.
require_authorized_marker_fixture(<<"V5_INTTEST", _/binary>> = Prefix) ->
    case native_v5_fixture:enabled() of
        true -> ok = native_v5_fixture:configure(Prefix);
        false -> ok
    end,
    case bound_v5_database(Prefix) of
        {ok, _Db} -> ok;
        error -> error({contract_conflict, marker_db_identity_and_slot_unverified})
    end;
require_authorized_marker_fixture(_) ->
    case os:getenv("V5_RUN_DIR") of
        false -> ok;
        "" -> ok;
        _ -> error({contract_conflict, marker_db_identity_and_slot_unverified})
    end.

%% A V5 fixture database is "bound" when the gate executor pins its exact
%% receipt-shaped name via <PREFIX>_DB and the name belongs to this slot's
%% authorization. Random marker names stay outside the receipt and are
%% refused by the guard clause above.
bound_v5_database(Prefix) ->
    case env_or(<<Prefix/binary, "_DB">>, undefined) of
        undefined ->
            error;
        Name0 when is_list(Name0) ->
            bound_named_database(unicode:characters_to_binary(Name0));
        Name0 when is_binary(Name0) ->
            bound_named_database(Name0);
        _ ->
            error
    end.

bound_named_database(Name) ->
    case bound_slot_name(Name) of
        ok -> {ok, Name};
        error -> error
    end.

bound_slot_name(<<"attv5_", _/binary>> = Name) ->
    case os:getenv("V5_RUN_DIR") of
        Env when Env =/= false andalso Env =/= "" ->
            case os:getenv("V5_SLOT") of
                false ->
                    error;
                Slot when is_list(Slot) ->
                    Pattern = "^attv5_" ++ Slot ++ "_[a-z0-9_]+$",
                    case re:run(Name, Pattern, [{capture, none}]) of
                        match -> ok;
                        _ -> error
                    end;
                _ ->
                    error
            end;
        _ ->
            error
    end;
bound_slot_name(_) ->
    error.

validate_connect_extra(Extra) when is_map(Extra) ->
    case
        lists:sort([K || K <- [host, port, username, password, database], maps:is_key(K, Extra)])
    of
        [] -> ok;
        Keys -> error({marker_db_forbidden_connect_override, Keys})
    end;
validate_connect_extra(_) ->
    error(marker_db_invalid_connect_extra).

%% Explicit empty schema is only for fixtures applying their own reviewed DDL.
%% Normal callers retain the strict complete migration chain. Empty still installs
%% the standard extensions, but the caller must apply its own schema explicitly.
schema_mode(Opts) ->
    case maps:get(schema_mode, Opts, full) of
        full ->
            full;
        empty ->
            case {maps:get(reuse, Opts, false), maps:is_key(migration_target, Opts)} of
                {false, false} -> empty;
                _ -> error(marker_db_empty_schema_cannot_reuse_or_target)
            end;
        Other ->
            error({marker_db_invalid_schema_mode, Other})
    end.

provision_fresh(Opts) when is_map(Opts) ->
    Prefix = maps:get(env_prefix, Opts, <<"INTTEST">>),
    ConnectExtra = maps:get(connect_extra, Opts, #{}),
    {ok, _} = application:ensure_all_started(epgsql),
    _ = code:add_patha("deps/erlang_migrate/ebin"),
    {DbName, Prebuilt} =
        case bound_v5_database(Prefix) of
            {ok, Bound} -> {Bound, true};
            error -> {marker_db_name(Prefix), false}
        end,
    Plan =
        try
            case Prebuilt of
                true -> prebuilt;
                false -> template_plan(Opts, os:getenv("IMBOY_EUNIT_MARKER_TEMPLATE"))
            end
        catch
            PlanClass:PlanReason:PlanStack ->
                erlang:raise(
                    PlanClass, {marker_db_provision_failed, DbName, PlanReason}, PlanStack
                )
        end,
    {Plan1, Server} = resolve_plan_server(
        Plan,
        Prefix,
        ConnectExtra,
        init:get_argument(config),
        os:getenv("IMBOY_TEST_CONFIG")
    ),
    MaintConn = connect_server(Server, maps:get(maint_db, Server)),
    %% A rejected binding or failed CREATE never authorizes DROP.
    try
        case Plan1 of
            prebuilt ->
                ok;
            _ ->
                Clause = template_clause(Plan1, MaintConn, Server),
                ok = create_db_retry(MaintConn, DbName, Clause, 3, 1000)
        end
    catch
        Kind:Why:Trace ->
            close_quiet(MaintConn),
            erlang:raise(Kind, {marker_db_provision_failed, DbName, Why}, Trace)
    end,
    try
        case Plan1 of
            prebuilt -> ok;
            fresh -> ok = ensure_extensions(Server, DbName);
            {clone, _, _} -> ok = verify_clone(Server, DbName, Plan1)
        end,
        case {Prebuilt, schema_mode(Opts)} of
            %% Also run the strict migration check on every clone.
            {false, full} -> ok = migrate_result(migrate_fresh_db(Server, DbName, Opts));
            _ -> ok
        end,
        %% A1c：marker 库自身连接同样走重试（原先裸 safe_connect 一次失败即
        %% 整个 provision 报废），与 connect_server 同预算。
        Conn = connect_retry(Server, DbName),
        #{conn => Conn, maint_conn => MaintConn, db => DbName, server => Server}
    catch
        Class:Reason:Stack ->
            close_quiet(MaintConn),
            case Prebuilt of
                true -> ok;
                false -> try_drop_db(Server, DbName)
            end,
            erlang:raise(Class, {marker_db_provision_failed, DbName, Reason}, Stack)
    end.

-spec release(map()) -> ok.
release(#{reuse_key := Key}) ->
    release_shared(Key);
release(#{conn := Conn, maint_conn := MaintConn, db := DbName, server := Server}) ->
    release_fresh(#{conn => Conn, maint_conn => MaintConn, db => DbName, server => Server}).

release_fresh(#{conn := Conn, maint_conn := MaintConn, db := DbName, server := Server}) ->
    close_quiet(Conn),
    close_quiet(MaintConn),
    case DbName of
        <<"inttest_", _/binary>> ->
            try_drop_db(Server, DbName);
        _ ->
            %% Receipt-shaped (gate-owned) databases are never dropped here.
            ok
    end.

%% ===================================================================
%% VM 级 marker 库复用（A1c，provision/1 传 reuse => true 时启用）
%%
%% 背景（evidence/CP-TD-A02 full_run1/run2 实证）：全量 eunit 长跑中，
%% 本 VM 对 127.0.0.1:<port> 的新建 TCP 连接会被 macOS Docker 端口转发层
%% 持续 econnrefused（同刻 pg_isready / 全新 erl VM 直连均成功、容器与
%% postmaster 全程健康——按进程拒绝，非全局窗口）。历史 worker 测试
%% 每用例独立 provision（18 次/全量），一次被拒即整组 cancel。
%%
%% 复用语义：同 env_prefix 的 provision 共享同一 marker 库与同一条连接
%% （引用计数），最后一个 release 负责关连接 + DROP DATABASE。仅适用于
%% 「调用方自持事务（BEGIN/ROLLBACK）、用例串行」的套件（marker-db 配方
%% 的标准约定）。setup 自身失败时 eunit 不会跑 cleanup——引用计数可能
%% 泄漏导致库残留，与模块头「残留库按 inttest_ 前缀人工 DROP」同口径。
%% 首次 provision 失败缓存 60s（TTL 内后续 acquire 秒败不重复烧重试预算）。
%% ===================================================================

-define(REUSE_SRV, inttest_marker_db_reuse).
-define(REUSE_FAIL_TTL_MS, 60000).

provision_shared(Opts) ->
    Key = reuse_key(Opts),
    Srv = ensure_reuse_server(),
    Srv ! {self(), reuse_acquire, Key, Opts},
    receive
        {reuse_acquired, Srv, {ok, State}} -> State#{reuse_key => Key};
        {reuse_acquired, Srv, {error, Class, Reason, Stack}} -> erlang:raise(Class, Reason, Stack)
    after 2400000 ->
        erlang:error({marker_db_reuse_acquire_timeout, Key})
    end.

release_shared(Key) ->
    case whereis(?REUSE_SRV) of
        undefined ->
            ok;
        Srv ->
            Srv ! {self(), reuse_release, Key},
            receive
                {reuse_released, Srv, ok} -> ok
            after 120000 -> ok
            end
    end.

reuse_key(Opts) ->
    {reuse, maps:get(env_prefix, Opts, <<"INTTEST">>)}.

ensure_reuse_server() ->
    case whereis(?REUSE_SRV) of
        undefined ->
            Pid = spawn(fun reuse_loop/0),
            try erlang:register(?REUSE_SRV, Pid) of
                true -> Pid
            catch
                _:_ ->
                    exit(Pid, kill),
                    whereis(?REUSE_SRV)
            end;
        Pid ->
            Pid
    end.

reuse_loop() ->
    receive
        {From, reuse_acquire, Key, Opts} ->
            case get({reuse_state, Key}) of
                undefined ->
                    Now = os:system_time(millisecond),
                    case get({reuse_fail, Key}) of
                        {FailAt, Class, Reason, Stack} when Now - FailAt < ?REUSE_FAIL_TTL_MS ->
                            From ! {reuse_acquired, self(), {error, Class, Reason, Stack}};
                        _ ->
                            try provision_fresh(Opts) of
                                State ->
                                    put({reuse_state, Key}, State),
                                    put({reuse_count, Key}, 1),
                                    erase({reuse_fail, Key}),
                                    From ! {reuse_acquired, self(), {ok, State}}
                            catch
                                C:R:S ->
                                    put(
                                        {reuse_fail, Key},
                                        {os:system_time(millisecond), C, R, S}
                                    ),
                                    From ! {reuse_acquired, self(), {error, C, R, S}}
                            end
                    end;
                State ->
                    put({reuse_count, Key}, get({reuse_count, Key}) + 1),
                    From ! {reuse_acquired, self(), {ok, State}}
            end;
        {From, reuse_release, Key} ->
            case get({reuse_count, Key}) of
                1 ->
                    try
                        release_fresh(get({reuse_state, Key}))
                    catch
                        _C:_R:_S ->
                            %% 释放失败不阻断计数清理；库残留走 WARNING 口径
                            ok
                    end,
                    erase({reuse_state, Key}),
                    erase({reuse_count, Key}),
                    From ! {reuse_released, self(), ok};
                N when is_integer(N), N > 1 ->
                    put({reuse_count, Key}, N - 1),
                    From ! {reuse_released, self(), ok};
                _ ->
                    From ! {reuse_released, self(), ok}
            end
    end,
    reuse_loop().

%% ------------------------------------------------------------------
%% Internal
%% ------------------------------------------------------------------

resolve_server(Prefix, ConnectExtra) ->
    Defaults = config_pg_conn(),
    SecuredExtra =
        case Prefix of
            <<"V5_INTTEST", _/binary>> -> v5_tls_extra(Defaults, ConnectExtra);
            _ -> ConnectExtra
        end,
    User = env_or(<<Prefix/binary, "_PG_USER">>, maps:get(username, Defaults, undefined)),
    Pass = env_or(<<Prefix/binary, "_PG_PASSWORD">>, maps:get(password, Defaults, undefined)),
    case {User, Pass} of
        {undefined, _} ->
            erlang:error({marker_db_missing_pg_user, env_name(Prefix, "PG_USER")});
        {_, undefined} ->
            erlang:error({marker_db_missing_pg_password, env_name(Prefix, "PG_PASSWORD")});
        _ ->
            ok
    end,
    Host = env_or(<<Prefix/binary, "_PG_HOST">>, maps:get(host, Defaults, "127.0.0.1")),
    Port = normalize_port(env_or(<<Prefix/binary, "_PG_PORT">>, maps:get(port, Defaults, 5432))),
    %% engineering-guardrails §7：共享 dev PG（4323/15432）未显式放行时在
    %% 连接前拒绝，而不是连上去再被迁移守卫兜底（2026-12-16 共享卷事故）。
    ok = test_pg_guard:refuse_shared_pg(Host, Port),
    #{
        host => Host,
        port => Port,
        username => User,
        password => Pass,
        maint_db => maint_db(Prefix),
        connect_extra => SecuredExtra
    }.

%% The controller and its worker must resolve the same scratch server. Read
%% the file also named by -config and IMBOY_TEST_CONFIG, not a prior suite's
%% application env or per-prefix overrides. The controller uses postgres as
%% its maintenance DB; the worker's application database is only a clone.
clone_server({ok, [[ConfigArg]]}, EnvPath, ConnectExtra) ->
    case worker_config_file(ConfigArg, EnvPath) of
        {ok, File} ->
            clone_server_from_config(File, ConnectExtra);
        error ->
            error(candidate_template_worker_config_required)
    end;
clone_server(_, _, _) ->
    error(candidate_template_worker_config_required).

%% A clone binding is an optimization hint. Callers that did not supply a matching
%% worker -config / IMBOY_TEST_CONFIG pair (e.g. bare `make eunit` without exported
%% IMBOY_TEST_CONFIG, or manual run/0 invocations without -config) must still run
%% against fresh provisioning instead of failing with worker_config_required.
%% Only candidate_template_worker_config_required falls back; invalid or non-loopback
%% clone configs stay fail-closed.
resolve_plan_server(Plan, Prefix, ConnectExtra, ConfigArg, EnvPath) ->
    case Plan of
        {clone, _, _} ->
            case try_clone_server(ConfigArg, EnvPath, ConnectExtra) of
                {ok, Server} -> {Plan, Server};
                error -> {fresh, resolve_server(Prefix, ConnectExtra)}
            end;
        _ ->
            {Plan, resolve_server(Prefix, ConnectExtra)}
    end.

try_clone_server(ConfigArg, EnvPath, ConnectExtra) ->
    try
        {ok, clone_server(ConfigArg, EnvPath, ConnectExtra)}
    catch
        error:candidate_template_worker_config_required -> error
    end.

%% -config and IMBOY_TEST_CONFIG must still prove they name the same regular
%% file, but Makefiles pass `-config` without `.config` (patsubst %.config,%) and
%% eunit-local passes a repo-relative path. Canonicalize both before comparing.
worker_config_file(ConfigArg, EnvPath) when
    is_list(ConfigArg), ConfigArg =/= [], is_list(EnvPath), EnvPath =/= []
->
    case {canonical_config_path(ConfigArg), canonical_config_path(EnvPath)} of
        {Path, Path} ->
            case filelib:is_regular(Path) of
                true -> {ok, Path};
                false -> error
            end;
        _ ->
            error
    end;
worker_config_file(_, _) ->
    error.

canonical_config_path(Path) ->
    Abs = filename:absname(Path),
    case filename:extension(Abs) of
        ".config" -> Abs;
        _ -> Abs ++ ".config"
    end.

clone_server_from_config(Path, Extra) ->
    Args =
        try imboy_quality_fixture:pg_args_from_config(Path) of
            Value -> Value
        catch
            error:_ -> error(invalid_candidate_template_worker_config)
        end,
    case Args of
        #{host := Host, port := Port0, username := User, password := Pass} when
            (Host =:= "127.0.0.1" orelse Host =:= <<"127.0.0.1">>),
            is_integer(Port0),
            Port0 > 0,
            Port0 =< 65535,
            (is_list(User) orelse is_binary(User)),
            (is_list(Pass) orelse is_binary(Pass))
        ->
            ok = test_pg_guard:refuse_shared_pg(Host, Port0),
            %% The fresh path loads imboy through config_pg_conn/0, merging the
            %% -config application env (sql_driver, pg_conf, ...). Clone must
            %% do the same before any fixture uses elib_pg/pooler.
            ok = ensure_imboy_loaded(),
            #{
                host => Host,
                port => Port0,
                username => User,
                password => Pass,
                maint_db => <<"postgres">>,
                connect_extra => Extra
            };
        _ ->
            error(invalid_candidate_template_worker_config)
    end.

%% Preserve only explicitly supplied CA bytes and construct the verification
%% policy ourselves. This is not resource authorization; safe_connect still
%% refuses V5 until its peer and slot identities are bound to the connection.
%% The transport follows the run-owned connection config (imboy.pg_conf from
%% the gate-generated isolated config): callers may neither weaken a declared
%% TLS policy nor inject one into a plaintext config. Plaintext is the
%% transport this run's PostgreSQL receipt attests (loopback-only scratch
%% container, pg_config.escript emits ssl => false); a required policy is
%% honored only with a fully verified peer-verification option set.
v5_tls_extra(Defaults, Extra) when is_map(Defaults), is_map(Extra) ->
    case [K || K <- [ssl, ssl_opts], maps:is_key(K, Extra)] of
        [] -> ok;
        Keys -> error({marker_db_forbidden_tls_override, Keys})
    end,
    case maps:get(ssl, Defaults, undefined) of
        false -> Extra;
        required -> verified_tls_extra(Defaults, Extra);
        _ -> error({contract_conflict, marker_db_tls_config_unverified})
    end;
v5_tls_extra(_, _) ->
    error({contract_conflict, marker_db_tls_config_unverified}).

verified_tls_extra(Defaults, Extra) ->
    SslOpts = maps:get(ssl_opts, Defaults, []),
    case
        {
            proplists:get_all_values(verify, SslOpts),
            proplists:get_all_values(cacerts, SslOpts),
            proplists:get_all_values(server_name_indication, SslOpts)
        }
    of
        {[verify_peer], [[Der]], ["localhost"]} when is_binary(Der), byte_size(Der) > 0 ->
            Extra#{
                ssl => required,
                ssl_opts => [
                    {verify, verify_peer},
                    {cacerts, [Der]},
                    {server_name_indication, "localhost"},
                    {customize_hostname_check, [
                        {match_fun, public_key:pkix_verify_hostname_match_fun(https)}
                    ]}
                ]
            };
        _ ->
            error({contract_conflict, marker_db_tls_config_unverified})
    end.

env_name(Prefix, Suffix) -> <<Prefix/binary, "_", (list_to_binary(Suffix))/binary>>.

config_pg_conn() ->
    %% -config 注入的应用环境在应用 load 时才合并；测试进程先 load（零进程副作用）。
    ok = ensure_imboy_loaded(),
    case application:get_env(imboy, pg_conf) of
        {ok, #{start_mfa := {epgsql, connect, [Opts]}}} when is_map(Opts) -> Opts;
        {ok, Other} -> erlang:error({marker_db_pg_conf_shape, Other});
        undefined -> erlang:error({marker_db_pg_conf_missing, 'imboy.pg_conf'})
    end.

ensure_imboy_loaded() ->
    case application:load(imboy) of
        ok -> ok;
        {error, {already_loaded, imboy}} -> ok;
        {error, LoadReason} -> erlang:error({marker_db_app_load_failed, LoadReason})
    end.

env_or(Key, Default) when is_binary(Key) ->
    case os:getenv(binary_to_list(Key)) of
        false -> Default;
        "" -> Default;
        Value -> Value
    end.

normalize_port(Port) when is_integer(Port) -> Port;
normalize_port(Str) when is_list(Str) -> list_to_integer(Str).

maint_db(Prefix) ->
    case env_or(<<Prefix/binary, "_MAINT_DB">>, undefined) of
        undefined -> <<"postgres">>;
        Name -> list_to_binary(Name)
    end.

marker_db_name(Prefix) ->
    Stem = re:replace(
        string:lowercase(binary_to_list(Prefix)),
        "[^a-z0-9]+",
        "_",
        [global, {return, binary}]
    ),
    Ts = os:system_time(microsecond),
    Rand = rand:uniform(16#FFFFFFFF),
    <<"inttest_", Stem/binary, "_", (integer_to_binary(Ts))/binary, "_",
        (integer_to_binary(Rand))/binary>>.

%% @doc server map（resolve_server 产物）+ 库名 → epgsql connect opts。
%% 供不经由 provision 主连接的调用方（pooler start_mfa、套件内额外直连）
%% 复用同一连接目标语义；connect_extra 由调用方按需自行附加。
-spec connect_opts(map(), binary()) -> map().
connect_opts(Server, Db) when is_map(Server), is_binary(Db) ->
    conn_opts(Server, Db).

conn_opts(#{host := Host, port := Port, username := User, password := Pass} = Server, Db) ->
    %% 调用方附加连接参数（如 timestamptz rfc3339 binary codec）最后合并，
    %% 仅用于 codec/超时类微调，不得改变连接目标语义。
    maps:merge(
        #{
            host => Host,
            port => Port,
            username => User,
            password => Pass,
            database => Db,
            timeout => 10000
        },
        maps:get(connect_extra, Server, #{})
    ).

connect_server(Server, Db) ->
    %% 整树全量下 Docker 端口转发在高 I/O（每次供给一轮全链迁移触发重
    %% checkpoint）时会瞬态 econnrefused（容器内 postmaster 存活）——
    %% 对连接做退避重试；持续失败仍显式 error，不弱化 no-skip 语义。
    %% A1c：重试预算可经 env 调大（gate 场景需穿过 macOS Docker Desktop
    %% com.docker.backend 端口转发 1-2 分钟瞬态窗口）。默认 4 次 × 3s 间隔，
    %% 总等待 ~9s，与原 1.5+3+4.5s 梯度预算等价——默认行为不变。
    connect_retry(Server, Db).

connect_retry(Server, Db) ->
    Attempts = env_int("INTTEST_CONNECT_RETRIES", 4),
    SleepMs = env_int("INTTEST_CONNECT_SLEEP_MS", 3000),
    CapMs = env_int("INTTEST_CONNECT_BACKOFF_CAP_MS", 15000),
    case {Attempts, SleepMs, CapMs} of
        {4, 3000, 15000} ->
            ok;
        _ ->
            io:format(
                "~n[inttest_marker_db] retry budget override: ~p attempts x ~pms (cap ~pms)~n",
                [Attempts, SleepMs, CapMs]
            )
    end,
    connect_retry(Server, Db, Attempts, SleepMs, CapMs, none, 0).

%% A1c：LastReason 取证——预算耗尽时把最后一次连接失败原因带进 error，
%% 供 eunit 日志区分「端口转发瞬态拒绝(econnrefused)」与其它原因。
%% 退避：base × 2^k，封顶可调（evidence/CP-TD-A02 full_run1/2/3 实证：
%% 拒绝窗口可达 30min+ 且重连越勤越久——gate 用长静默间隔（45-90s/次）
%% 桥接；默认 4 次 3s 起步 15s 封顶（36s 总预算），默认行为只增不减。
connect_retry(_Server, _Db, 0, _SleepMs, _CapMs, LastReason, _Idx) ->
    erlang:error({marker_db_connect_failed, retry_exhausted, last_reason, LastReason});
connect_retry(Server, Db, Attempts, SleepMs, CapMs, _LastReason, Idx) ->
    %% Marker proves the opts were built by this module from the gate-exported
    %% environment; safe_connect strips it before epgsql sees the map.
    Opts = (conn_opts(Server, Db))#{marker_db_provisioned => true},
    case safe_connect(Opts) of
        {ok, Conn} ->
            Conn;
        {error, Reason} when
            Reason =:= econnrefused; Reason =:= etimedout; Reason =:= ehosunreach
        ->
            timer:sleep(min(SleepMs * (1 bsl min(Idx, 4)), CapMs)),
            connect_retry(Server, Db, Attempts - 1, SleepMs, CapMs, Reason, Idx + 1);
        %% PG 53300（连接槽瞬时耗尽）与 econnrefused 同类的瞬态资源拒绝：全量并发
        %% 窗口内 marker provision / boot 迁移争抢 max_connections（门十七/十八
        %% 实证 40+72 处）。epgsql fatal 元组形态 {error,Sev,Code,Name,Msg,Pos}，
        %% 纳入同一条退避预算（默认 4 次 3s 起步 15s 封顶）。
        {error, {error, _, <<"53300">>, _, _, _}} ->
            timer:sleep(min(SleepMs * (1 bsl min(Idx, 4)), CapMs)),
            connect_retry(
                Server,
                Db,
                Attempts - 1,
                SleepMs,
                CapMs,
                too_many_connections,
                Idx + 1
            );
        {error, Reason} ->
            erlang:error({marker_db_connect_failed, Db, Reason})
    end.

env_int(Name, Default) ->
    case os:getenv(Name) of
        false ->
            Default;
        "" ->
            Default;
        Str ->
            case string:to_integer(string:trim(Str)) of
                {N, []} when N >= 0 -> N;
                _ -> Default
            end
    end.

%% ===================================================================
%% epgsql 连接的 EXIT 信号隔离（CP-TD-A02）
%%
%% epgsql:connect/1,4 内部 epgsql_sock:start_link/0（gen_server:start_link）
%% 把连接进程 link 到调用者；连接失败（如全量高并发下瞬态 econnrefused，
%% 见 connect_server/2 注释）时 sock 进程以裸原因（econnrefused 等）stop：
%% 调用者即使正常拿到 {error, Reason} 返回值，仍会被紧随其后的
%% {'EXIT', Sock, econnrefused} 信号杀死（非 trap_exit 进程收到非 normal
%% exit 信号即死）。在 eunit 全量里所有用例内联运行在 eunit Runner 进程，
%% 该信号杀掉 Runner → 顶层组 cancel（"*unexpected termination of test
%% process* ::econnrefused"），剩余用例全部取消、make exit 2——且失败点
%% 跨套件随机漂移（取决于哪个套件恰好在做 DB 连接）。
%%
%% safe_connect/1 把 epgsql:connect 放进一次性 worker 进程执行：sock 永远
%% 只 link 到 worker（worker 自身 trap_exit 并吸收 sock 的 EXIT 后才向
%% 调用者回传结果），调用者从头到尾与 sock 零 link——连接失败确定性还原
%% 为普通 {error, Reason}，不存在"信号迟到补刀"的竞态窗口。成功路径下
%% 连接进程在 worker 退出时收到的是 normal exit 信号（gen_server 不 trap
%% 时对 normal 信号免疫），连接存活、由调用方 close，语义与直连一致。
%% ===================================================================
-spec safe_connect(map()) -> {ok, epgsql:connection()} | {error, term()}.
safe_connect(Opts) ->
    %% V5 connections must not bypass the unbound fixture through this public
    %% entry: receipt-shaped and V5 marker targets are legal only when bound
    %% to this slot's fixture inside a run; inside a V5 run every other target
    %% except the maintenance database is refused too.
    DbIdentity =
        case maps:find(database, Opts) of
            error -> maps:get(username, Opts, undefined);
            {ok, Db} -> Db
        end,
    %% The provisioned marker travels only on opts this module built from the
    %% gate-exported environment (connect_retry); raw callers cannot carry it
    %% past this extraction, which strips it before epgsql sees the map.
    Plain = maps:without([marker_db_provisioned], Opts),
    %% Same shared-PG refusal as resolve_server: raw callers through this
    %% public entry get the connection refused before epgsql sees the map.
    ok = test_pg_guard:refuse_shared_pg(
        maps:get(host, Opts, "127.0.0.1"),
        maps:get(port, Opts, 0)
    ),
    ok = authorize_connection_target(DbIdentity),
    ok = require_connection_identity(DbIdentity, Opts),
    Parent = self(),
    {Worker, Monitor} =
        spawn_monitor(fun() ->
            process_flag(trap_exit, true),
            Result =
                try epgsql:connect(Plain) of
                    {ok, _Conn} = Ok ->
                        Ok;
                    {error, _Reason} = Err ->
                        %% sock 已 stop；trap 下其 EXIT 已成消息，吸收之
                        flush_sock_exit(),
                        Err
                catch
                    Class:R:S ->
                        flush_sock_exit(),
                        {safe_connect_raise, Class, R, S}
                end,
            Parent ! {safe_connect_result, self(), Result}
        end),
    await_connect(Worker, Monitor, 120000, maps:get(host, Opts, undefined)).

%% A slot-shaped name and a local receipt are insufficient to authorize the
%% actual connection. attv5_ targets need the live slot binding
%% (bound_slot_name: V5_RUN_DIR + V5_SLOT + name pattern) plus either the
%% provisioned marker proving the opts came from this module's env-bound
%% resolve path, or a connection tuple identical to the gate-exported slot
%% endpoint (V5_INTTEST_PG_HOST/PORT/USER — the same tuple ensure_pg audits
%% and exports for every prefix). Inside a run context every other target
%% except provisioned maintenance connections is refused too.
require_connection_identity(Db, Opts) when is_list(Db) ->
    require_connection_identity(unicode:characters_to_binary(Db), Opts);
require_connection_identity(Db, Opts) when is_binary(Db) ->
    Provisioned = maps:get(marker_db_provisioned, Opts, false),
    case Db of
        <<"attv5_", _/binary>> ->
            case {bound_slot_name(Db), Provisioned orelse env_bound_connection(Opts)} of
                {ok, true} -> ok;
                _ -> error({contract_conflict, marker_db_identity_and_slot_unverified})
            end;
        <<"inttest_v5_inttest", _/binary>> ->
            error({contract_conflict, marker_db_identity_and_slot_unverified});
        _ ->
            RunDir = os:getenv("V5_RUN_DIR"),
            case {RunDir =/= false andalso RunDir =/= "", Provisioned} of
                {true, false} ->
                    error({contract_conflict, marker_db_identity_and_slot_unverified});
                _ ->
                    ok
            end
    end.

env_bound_connection(Opts) ->
    case
        {
            os:getenv("V5_INTTEST_PG_USER"),
            os:getenv("V5_INTTEST_PG_HOST"),
            os:getenv("V5_INTTEST_PG_PORT")
        }
    of
        {RefUser, RefHost, RefPort} when
            is_list(RefUser),
            RefUser =/= "",
            is_list(RefHost),
            is_list(RefPort)
        ->
            same_text(RefUser, maps:get(username, Opts, undefined)) andalso
                same_text(RefHost, maps:get(host, Opts, undefined)) andalso
                same_port(RefPort, maps:get(port, Opts, undefined));
        _ ->
            false
    end.

same_text(Ref, Value) when is_list(Ref), is_binary(Value) ->
    Value =:= list_to_binary(Ref);
same_text(Ref, Value) when is_list(Ref) ->
    Value =:= Ref;
same_text(_, _) ->
    false.

same_port(Ref, Port) when is_list(Ref), is_integer(Port) ->
    Port =:= list_to_integer(Ref);
same_port(_, _) ->
    false.

await_connect(Worker, Monitor, Timeout, Host) ->
    receive
        {safe_connect_result, Worker, {safe_connect_raise, Class, R, S}} ->
            erlang:demonitor(Monitor, [flush]),
            erlang:raise(Class, R, S);
        {safe_connect_result, Worker, Result} ->
            erlang:demonitor(Monitor, [flush]),
            Result;
        {'DOWN', Monitor, process, Worker, Reason} ->
            {error, {safe_connect_worker_down, Reason}}
    after Timeout ->
        exit(Worker, kill),
        receive
            {'DOWN', Monitor, process, Worker, _} -> ok
        end,
        %% A successful connection racing the timeout must not be orphaned.
        receive
            {safe_connect_result, Worker, {ok, Conn}} -> close_quiet(Conn);
            {safe_connect_result, Worker, _} -> ok
        after 0 -> ok
        end,
        erlang:error({safe_connect_worker_timeout, Host})
    end.

authorize_connection_target(Db) when is_list(Db) ->
    authorize_connection_target(unicode:characters_to_binary(Db));
authorize_connection_target(<<"attv5_", _/binary>> = Name) ->
    case native_v5_fixture:enabled() of
        true -> ok = native_v5_fixture:assert_database(Name);
        false -> ok
    end,
    case bound_slot_name(Name) of
        ok -> ok;
        error -> error({contract_conflict, marker_db_identity_and_slot_unverified})
    end;
authorize_connection_target(<<"inttest_v5_inttest", _/binary>>) ->
    error({contract_conflict, marker_db_identity_and_slot_unverified});
authorize_connection_target(<<"postgres">>) ->
    %% Maintenance database used by provisioning connections only.
    ok;
authorize_connection_target(_) ->
    case os:getenv("V5_RUN_DIR") of
        false -> ok;
        "" -> ok;
        _ -> error({contract_conflict, marker_db_identity_and_slot_unverified})
    end.

flush_sock_exit() ->
    receive
        {'EXIT', _Pid, _Why} ->
            ok
    after 5000 ->
        %% 信号序保证必达；超时仅防极端调度下的挂死
        ok
    end.

%% Only explicitly reviewed business fixtures may derive their own disposable
%% DB from the controller's sealed template. Never clone for migration tests.
template_plan(_, false) ->
    fresh;
template_plan(#{env_prefix := <<"V5_INTTEST", _/binary>>}, _) ->
    fresh;
template_plan(#{candidate_template := true} = Opts, Binding) ->
    case {schema_mode(Opts), maps:is_key(migration_target, Opts), maps:get(reuse, Opts, false)} of
        {full, false, false} ->
            case
                re:run(Binding, "^([0-9]{1,20}):([a-f0-9]{12})\\z", [
                    {capture, all_but_first, binary}
                ])
            of
                {match, [Id, Digest]} -> {clone, Id, Digest};
                nomatch -> error(invalid_candidate_template_binding)
            end;
        _ ->
            fresh
    end;
template_plan(_, _) ->
    fresh.

template_clause(fresh, _, _) ->
    <<>>;
template_clause({clone, Id, Digest}, C, #{host := Host}) ->
    true = lists:member(Host, ["127.0.0.1", <<"127.0.0.1">>]),
    Name = <<"imboy_quality_tpl_", Digest/binary>>,
    Comment = <<"IMBOY_ERLANG_QUALITY:template:", Digest/binary>>,
    {ok, _, [{Id, Comment}]} = epgsql:equery(
        C,
        "SELECT system_identifier::text, shobj_description(d.oid, 'pg_database') "
        "FROM pg_database d CROSS JOIN pg_control_system() "
        "WHERE datname=$1 AND datistemplate AND NOT datallowconn AND datdba=current_user::regrole::oid",
        [Name]
    ),
    <<" TEMPLATE ", Name/binary>>.

verify_clone(Server, DbName, {clone, Id, Digest}) ->
    C = connect_server(Server, DbName),
    try
        Id = list_to_binary(imboy_quality_fixture:system_identifier(C)),
        Head = migration_head(),
        {ok, _, [{DbName, Digest, Head}]} = epgsql:equery(
            C,
            "SELECT current_database()::text, digest, head FROM imboy_quality_meta.imboy_quality_template",
            []
        ),
        {ok, Head, false} = erlang_migrate:version(#{conn => C, dir => "priv/migrations"}),
        Environment = imboy_quality_resources:actual_template_environment(C),
        Digest = list_to_binary(imboy_quality_resources:template_digest(".", Environment)),
        ok
    after
        close_quiet(C)
    end.

%% 共享测试容器上多会话并发建/删库时，CREATE DATABASE 可能瞬态 58P02
%% duplicate_file（新库 OID 目录与并发事务的文件分配撞车；2026-10-01 run10
%% 实证，事后核查 base/ 无孤儿目录，属纯瞬态）。与 connect_retry 同一韧性
%% 口径：小预算退避重试，耗尽后仍原样抛错（fail-closed 不变）。
create_db_retry(_Conn, DbName, _Clause, 0, _SleepMs) ->
    erlang:error({marker_db_create_failed, DbName, retry_exhausted});
create_db_retry(Conn, DbName, Clause, Attempts, SleepMs) ->
    case epgsql:squery(Conn, <<"CREATE DATABASE ", DbName/binary, Clause/binary>>) of
        {ok, _, _} ->
            ok;
        {error, {error, _, <<"58P02">>, duplicate_file, _}} when Attempts > 1 ->
            timer:sleep(SleepMs),
            create_db_retry(Conn, DbName, Clause, Attempts - 1, SleepMs);
        {error, Reason} ->
            erlang:error({marker_db_create_failed, DbName, Reason})
    end.

ensure_extensions(Server, DbName) ->
    Conn = connect_server(Server, DbName),
    try
        lists:foreach(
            fun(Ext) ->
                Sql = <<"CREATE EXTENSION IF NOT EXISTS ", Ext/binary>>,
                case epgsql:squery(Conn, Sql) of
                    {ok, _, _} -> ok;
                    {error, Reason} -> erlang:error({marker_db_extension_failed, Ext, Reason})
                end
            end,
            ?EXTENSIONS
        )
    after
        close_quiet(Conn)
    end.

migrate_fresh_db(Server, DbName, Opts) ->
    MigConn = connect_server(Server, DbName),
    try
        Config = #{conn => MigConn, dir => "priv/migrations", strict => true},
        case maps:find(migration_target, Opts) of
            error -> erlang_migrate:up(Config);
            {ok, Target} -> erlang_migrate:goto(Config, Target)
        end
    after
        close_quiet(MigConn)
    end.

migrate_result(ok) -> ok;
migrate_result({ok, _Applied}) -> ok;
migrate_result({error, Reason}) -> erlang:error({marker_db_migrate_failed, Reason}).

%% priv/migrations 内最大 up 版本。迁移头随新迁移前移，套件断言
%% marker 库版本时不得硬编码数字，应引用本函数。
migration_head() ->
    {ok, Files} = file:list_dir("priv/migrations"),
    Versions = [
        list_to_integer(Ver)
     || F <- Files,
        {match, [Ver]} <- [re:run(F, "^(\\d{8})_.*\\.up\\.sql$", [{capture, all_but_first, list}])]
    ],
    case Versions of
        [] -> erlang:error(no_migration_files_found);
        _ -> lists:max(Versions)
    end.

try_drop_db(Server, DbName) ->
    case connect_maint_quiet(Server) of
        {ok, C} ->
            Drop =
                try epgsql:squery(C, <<"DROP DATABASE ", DbName/binary>>) of
                    {ok, _, _} -> ok;
                    Other -> {left_behind, Other}
                catch
                    _:_ -> {left_behind, drop_crashed}
                end,
            case Drop of
                ok ->
                    ok;
                {left_behind, Why} ->
                    io:format("~nWARNING: marker db not dropped (~0p): ~ts~n", [Why, DbName])
            end,
            close_quiet(C);
        error ->
            io:format("~nWARNING: maint reconnect failed, marker db ~ts left behind~n", [DbName])
    end.

connect_maint_quiet(Server) ->
    try
        {ok, _} = safe_connect(conn_opts(Server, maps:get(maint_db, Server, <<"postgres">>)))
    catch
        _:_ -> error
    end.

close_quiet(Conn) ->
    try
        epgsql:close(Conn)
    catch
        _:_ -> ok
    end.
