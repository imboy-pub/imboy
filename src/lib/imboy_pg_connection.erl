-module(imboy_pg_connection).

-moduledoc "PostgreSQL 连接建立封装 —— epgsql:connect 后统一设置 statement_timeout.\n"
"\n"
"R6（2026-12-16，IMBOY-PG30-RELEASE-REKEY-REVIEW-FIX-20261216）：连接建立前先做静默\n"
"TCP 探测；PG 端口未监听时不拉起 epgsql 连接进程，带指数退避返回 `{error,\n"
"{pg_unreachable, Host, Port}}'。此前停库期间 pooler 成员监督者经本模块立即重试，\n"
"epgsql 连接进程以 econnrefused 异常退出刷出 ~700 份/分钟的 `=CRASH REPORT' 洪流\n"
"（PG30_REVIEW_FIXES_20261216.md §3 N1）。故障期保留有价值观测：状态切换（恢复/转不可\n"
"达）各记一条，期间每 30 次连续失败汇总一条；不做全局静音、不吞异常。".

-export([connect/1, connect_role_projector/1, role_projector_ready/0]).

-include_lib("epgsql/include/epgsql.hrl").

-define(DEFAULT_STATEMENT_TIMEOUT_MS, 15000).
%% 探测/退避参数（成员监督者串行执行 start MFA；有界 sleep 需留在 pooler_starter
%% supervisor:start_child 的 gen_server:call 默认 5s 超时之内：0.4s 探测 + 2s 上限）。
-define(PG_PROBE_TIMEOUT_MS, 400).
-define(PG_BACKOFF_BASE_MS, 250).
-define(PG_BACKOFF_CAP_MS, 2000).
-define(PG_DOWN_LOG_EVERY, 30).

-spec connect(map()) -> {ok, pid()} | {error, term()}.
connect(Options) ->
    case pg_endpoint(Options) of
        {ok, Host, Port} ->
            case probe_gate(Host, Port) of
                proceed -> probe_and_connect(Options, Host, Port);
                skip -> {error, {pg_unreachable, Host, Port}}
            end;
        undefined ->
            %% 端点不可解析（既有调用方/测试夹具形状）时保持既有行为：
            %% 直接走 epgsql:connect，由其报错。
            connect_with_timeout(Options)
    end.

%% Validate the dedicated database capability when a pool member starts.
%% Keep the successful observation through a PostgreSQL outage on this VM.
connect_role_projector(#{username := Username} = Options) ->
    Pool = whereis(pgsql_journal_role),
    case connect(Options) of
        {ok, Conn} -> verify_role_projector(Conn, {Username, Pool});
        {error, _} = Error -> Error
    end.

role_projector_ready() ->
    case application:get_env(imboy, journal_role_pg_conf) of
        {ok, #{username := Username}} ->
            case whereis(pgsql_journal_role) of
                Pool when is_pid(Pool) -> role_projector_ready(Username, Pool);
                _ -> false
            end;
        _ ->
            false
    end.

role_projector_ready(Username, Pool) ->
    Key = {?MODULE, role_projector},
    case persistent_term:get(Key, undefined) =:= {Username, Pool} of
        true ->
            true;
        false ->
            %% A pool that booted while PG was down may only refill on checkout.
            _ = elib_pg_journal_role:with_journal_role_projection_tx(fun(_) -> ok end),
            persistent_term:get(Key, undefined) =:= {Username, Pool}
    end.

%% ===================================================================
%% R6: 静默端口探测 + 有界退避（详见 moduledoc）
%% ===================================================================

probe_and_connect(Options, Host, Port) ->
    case tcp_listening(Host, Port) of
        true ->
            note_pg_up(Host, Port),
            connect_with_timeout(Options);
        false ->
            note_pg_down_and_backoff(Host, Port),
            {error, {pg_unreachable, Host, Port}}
    end.

%% 退避期内（上一个探测方标记的到期时刻之前）直接快速失败：不再探测、
%% 不拉起 epgsql 进程、不再记日志。成员监督者串行启动时此分支消化排队重试。
probe_gate(Host, Port) ->
    Now = erlang:monotonic_time(millisecond),
    case persistent_term:get(probe_key(Host, Port), undefined) of
        {false, _Interval, _Streak, Due} when Now < Due -> skip;
        _ -> proceed
    end.

tcp_listening(Host, Port) ->
    case
        gen_tcp:connect(
            Host,
            Port,
            [binary, {active, false}, {nodelay, true}],
            ?PG_PROBE_TIMEOUT_MS
        )
    of
        {ok, Socket} ->
            gen_tcp:close(Socket),
            true;
        _ ->
            false
    end.

note_pg_up(Host, Port) ->
    case persistent_term:get(probe_key(Host, Port), undefined) of
        {false, _Interval, Streak, _Due} when Streak > 0 ->
            logger:info(
                "pg_endpoint ~ts reachable again after ~p unreachable probe(s); "
                "pool member starts resume normal path",
                [endpoint_str(Host, Port), Streak]
            );
        _ ->
            ok
    end,
    persistent_term:put(probe_key(Host, Port), {true, ?PG_BACKOFF_BASE_MS, 0, 0}),
    ok.

note_pg_down_and_backoff(Host, Port) ->
    Prev = persistent_term:get(probe_key(Host, Port), {true, ?PG_BACKOFF_BASE_MS, 0, 0}),
    {WasUp, PrevInterval, PrevStreak} =
        case Prev of
            {PUp, PInterval, PStreak, _PDue} -> {PUp, PInterval, PStreak};
            _ -> {true, ?PG_BACKOFF_BASE_MS, 0}
        end,
    Interval =
        case WasUp of
            true -> ?PG_BACKOFF_BASE_MS;
            false -> min(PrevInterval * 2, ?PG_BACKOFF_CAP_MS)
        end,
    Streak = PrevStreak + 1,
    log_pg_down(Host, Port, WasUp, Streak, Interval),
    %% 有界退避 sleep：成员监督者串行执行 start MFA，此处给紧重试一个节拍；
    %% 到期时刻在 sleep 之后登记，随后的排队重试经 probe_gate 快速失败（零探测零日志）。
    timer:sleep(Interval),
    Due = erlang:monotonic_time(millisecond) + Interval,
    persistent_term:put(
        probe_key(Host, Port),
        {false, Interval, Streak, Due}
    ),
    ok.

log_pg_down(Host, Port, WasUp, Streak, Interval) ->
    Endpoint = endpoint_str(Host, Port),
    %% 首次失败必记一条；其后每 ?PG_DOWN_LOG_EVERY 次连续失败汇总一条（日志节律）。
    case {WasUp, Streak rem ?PG_DOWN_LOG_EVERY} of
        {true, _} ->
            logger:warning(
                "pg_endpoint ~ts not listening; pool member start backs off "
                "(base interval ~pms; summary every ~p consecutive failures)",
                [Endpoint, Interval, ?PG_DOWN_LOG_EVERY]
            );
        {_, 0} ->
            logger:warning(
                "pg_endpoint ~ts still not listening (~p consecutive failed probes, "
                "backoff ~pms); crash-free degraded mode",
                [Endpoint, Streak, Interval]
            );
        _ ->
            ok
    end.

probe_key(Host, Port) -> {?MODULE, pg_probe_state, Host, Port}.

pg_endpoint(Options) when is_map(Options) ->
    resolve_endpoint(maps:get(host, Options, undefined), maps:get(port, Options, undefined));
pg_endpoint(Options) when is_list(Options) ->
    resolve_endpoint(proplists:get_value(host, Options), proplists:get_value(port, Options));
pg_endpoint(_) ->
    undefined.

resolve_endpoint(Host, Port) when is_integer(Port), Port > 0 ->
    case normalize_host(Host) of
        undefined -> undefined;
        Normalized -> {ok, Normalized, Port}
    end;
resolve_endpoint(_Host, _Port) ->
    undefined.

normalize_host(Host) when is_binary(Host) -> binary_to_list(Host);
normalize_host(Host) when is_atom(Host), Host =/= undefined -> atom_to_list(Host);
normalize_host(Host) when is_list(Host) -> Host;
normalize_host(Host) when is_tuple(Host) -> Host;
normalize_host(_) -> undefined.

endpoint_str(Host, Port) when is_tuple(Host) ->
    io_lib:format("~ts:~p", [inet:ntoa(Host), Port]);
endpoint_str(Host, Port) ->
    io_lib:format("~ts:~p", [Host, Port]).

%% ===================================================================
%% epgsql 连接与初始化（原路径，语义不变）
%% ===================================================================

connect_with_timeout(Options) ->
    case epgsql:connect(Options) of
        {ok, Conn} ->
            Timeout = statement_timeout_ms(),
            Sql = [<<"SET statement_timeout TO ">>, integer_to_binary(Timeout)],
            case epgsql:squery(Conn, Sql) of
                {ok, _, _} ->
                    warm_search_dictionary(Conn);
                {error, Reason} ->
                    ok = epgsql:close(Conn),
                    {error, {statement_timeout_setup_failed, Reason}}
            end;
        Error ->
            Error
    end.

verify_role_projector(Conn, Capability) ->
    Sql =
        <<"SELECT pg_has_role(current_user, 'imboy_journal_role_projector', 'USAGE') ",
            "AND NOT rolsuper AND NOT rolcreaterole ", "AND has_function_privilege(current_user, ",
            "'public.fn_msg_journal_c2g_project_member_role(bigint,bigint,bigint,bigint,bigint,bigint,text,integer)', 'EXECUTE') ",
            "AND has_table_privilege(current_user, 'public.msg_journal_projector_checkpoint', 'SELECT') ",
            "AND has_table_privilege(current_user, 'public.msg_journal_projector_checkpoint', 'INSERT') ",
            "AND has_table_privilege(current_user, 'public.msg_journal_projector_checkpoint', 'UPDATE') ",
            "AND NOT has_column_privilege(current_user, 'public.group', 'owner_uid', 'UPDATE') ",
            "AND NOT has_column_privilege(current_user, 'public.group_member', 'role', 'UPDATE') ",
            "FROM pg_catalog.pg_roles WHERE rolname=current_user">>,
    try epgsql:squery(Conn, Sql) of
        {ok, _, [{<<"t">>}]} ->
            persistent_term:put({?MODULE, role_projector}, Capability),
            {ok, Conn};
        {ok, _, _} ->
            close_invalid_role_projector(
                Conn, Capability, journal_role_projection_privilege_mismatch
            );
        {error, Reason} ->
            case imboy_dependency_guard:postgres_failure({error, Reason}) of
                true ->
                    close_role_projector(Conn, journal_role_projection_connection_lost);
                false ->
                    close_invalid_role_projector(
                        Conn, Capability, journal_role_projection_privilege_check_failed
                    )
            end
    catch
        exit:_ -> close_role_projector(Conn, journal_role_projection_connection_lost)
    end.

close_invalid_role_projector(Conn, Capability, Reason) ->
    Key = {?MODULE, role_projector},
    case persistent_term:get(Key, undefined) of
        Capability -> persistent_term:erase(Key);
        _ -> ok
    end,
    close_role_projector(Conn, Reason).

close_role_projector(Conn, Reason) ->
    try
        epgsql:close(Conn)
    catch
        exit:_ -> ok
    end,
    {error, Reason}.

%% Initialise Jieba in this PostgreSQL backend before a message holds its
%% acceptance locks. The catalog lookup returns no row if Jieba is absent.
warm_search_dictionary(Conn) ->
    Sql =
        <<"SELECT pg_catalog.to_tsvector(c.oid::pg_catalog.regconfig, '消息搜索初始化') "/utf8,
            "FROM pg_catalog.pg_ts_config AS c JOIN pg_catalog.pg_namespace AS n ",
            "ON n.oid = c.cfgnamespace WHERE n.nspname = 'public' AND c.cfgname = 'jiebacfg'">>,
    try epgsql:squery(Conn, Sql) of
        {ok, _, _} ->
            connected(Conn);
        {error, #error{code = <<"08", _/binary>>} = Reason} ->
            warmup_connection_failed(Conn, Reason);
        {error, #error{severity = error}} ->
            %% An optional warm-up can time out under the configured statement
            %% limit. The standalone statement leaves a live session usable.
            connected(Conn);
        {error, Reason} ->
            warmup_connection_failed(Conn, Reason)
    catch
        exit:Reason -> warmup_connection_failed(Conn, Reason)
    end.

connected(Conn) ->
    case is_process_alive(Conn) of
        true -> {ok, Conn};
        false -> {error, {search_warmup_connection_failed, closed}}
    end.

warmup_connection_failed(Conn, Reason) ->
    _ = epgsql:close(Conn),
    {error, {search_warmup_connection_failed, Reason}}.

statement_timeout_ms() ->
    case config_ds:env(statement_timeout_ms, ?DEFAULT_STATEMENT_TIMEOUT_MS) of
        Value when is_integer(Value), Value >= 100, Value =< 300000 -> Value;
        _ -> ?DEFAULT_STATEMENT_TIMEOUT_MS
    end.
