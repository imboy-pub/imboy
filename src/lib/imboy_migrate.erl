-module(imboy_migrate).

%%% @doc 数据库迁移模块
%%% 负责执行数据库结构升级和序列重置

-export([migrate/0]).
-export([migrate/1]).
-export([migrate/2]).
-export([migrate_or_defer/1]).
-export([deferred_retry/0]).
-export([deferred_status/0]).
-export([deferred_reset/0]).
-export([migrate_to_msg_v2/0]).
-export([set_max_id_seq/0]).
-export([migrate_msg_payload_plaintext/0]).

-export([get_scripts_path/0]).

-ifdef(TEST).
%% 延迟重试判定为纯函数，PG 探测只做 TCP connect，EUnit 直测（见 imboy_migrate_tests）。
-export([retry_outcome/1, pg_listening/0]).
-endif.

%% W-1 延迟迁移 worker 的重试间隔与「仍在等待」日志节律（每 20 次 ≈ 5 分钟一条）。
-define(DEFERRED_RETRY_MS, 15000).
-define(DEFERRED_RETRY_LOG_EVERY, 20).
-define(PG_PROBE_TIMEOUT_MS, 2000).
%% 延迟迁移状态（imboy_app:readiness/0 据此在补齐完成前保持 degraded）：
%% done | pending | failed；默认 done（非延迟启动路径）。
-define(DEFERRED_STATUS_KEY, {?MODULE, deferred_status}).
%% migrate/1 等待迁移 helper 的兜底上限；可用 {imboy, migrate_call_timeout_ms} 覆盖。
-define(MIGRATE_CALL_TIMEOUT_MS, 600000).

-ifdef(EUNIT).
-include_lib("eunit/include/eunit.hrl").
-endif.
-include_lib("kernel/include/logger.hrl").
-include("log.hrl").

%% ===================================================================
%% API
%% ===================================================================

% imboy_migrate:migrate_to_msg_v2().
migrate_to_msg_v2() ->
    ?LOG_INFO("开始迁移到消息表 v2.0 格式..."),
    ?LOG_INFO("警告：此操作将删除所有消息数据，不可恢复！"),
    elib_pg:with_tx(fun(Conn) ->
        %% 删除旧表
        % elib_pg:query("DROP TABLE IF EXISTS msg_c2c CASCADE"),
        % elib_pg:query("DROP TABLE IF EXISTS msg_c2g CASCADE"),
        % elib_pg:query("DROP TABLE IF EXISTS msg_c2s CASCADE"),
        % elib_pg:query("DROP TABLE IF EXISTS msg_s2c CASCADE"),
        %% 步骤 1: 删除旧表（分别执行，因为 prepared statement 不支持多条语句）
        Tables = [
            <<"public.\"msg_c2c\"">>,
            <<"public.\"msg_c2g\"">>,
            <<"public.\"msg_c2s\"">>,
            <<"public.\"msg_s2c\"">>
        ],
        ?LOG_INFO("正在删除旧表..."),
        lists:foreach(
            fun(Table) ->
                Sql = <<"DROP TABLE IF EXISTS ", Table/binary>>,
                case epgsql:squery(Conn, Sql) of
                    {ok, _, _} ->
                        ?LOG_INFO("  表已删除: ~s", [Table]);
                    {ok, _} ->
                        ?LOG_INFO("  表已删除: ~s", [Table]);
                    {error, Reason} ->
                        ?LOG_ERROR("删除表失败 ~s: ~p", [Table, Reason]),
                        throw({drop_table_failed, Table, Reason})
                end
            end,
            Tables
        ),

        %% 步骤 2: 读取并执行 4 个 SQL 文件
        MigrationsPath = get_scripts_path(),
        SqlFiles = [
            filename:join(MigrationsPath, "20230211000000_msg_c2c.up.sql"),
            filename:join(MigrationsPath, "20230212000000_msg_c2g.up.sql"),
            filename:join(MigrationsPath, "20230214000000_msg_c2s.up.sql"),
            filename:join(MigrationsPath, "20230215000000_msg_s2c.up.sql")
        ],

        ?LOG_INFO("正在执行 SQL 迁移文件..."),
        ?LOG_INFO("迁移文件路径: ~s", [MigrationsPath]),
        execute_sql_files(Conn, SqlFiles)
    end).

%% @doc 执行数据库迁移
%% 读取 SQL 脚本并按顺序升级数据库结构
%% @returns ok | {error, Reason}
%% @example
%% imboy_migrate:migrate().
%% @note 迁移文件用 8 位零填充顺序编号命名（00000001–99999999，取当前最大值 +1），
%%       strict 模式按 schema_migrations_history 检测乱序，见 docs/reference/engineering/migration-naming.md
-spec migrate() -> ok.
migrate() ->
    migrate(get_scripts_path()).

%% @doc 从指定目录执行迁移（如部署脚本 --local 模式上传的 staging 目录）；
%% 不传路径时同 migrate/0（读 scripts_path 配置，即 release 内 priv/migrations）。
-spec migrate(file:filename_all()) -> ok.
migrate(Path) ->
    %% epgsql:connect/1 把连接进程 link 到调用方，而连接失败时该进程以非 normal 原因
    %% 退出：不 trap_exit 的调用方（延迟 worker、rpc 执行进程）会被这条 link 直接
    %% 杀死，分类结果根本传不回去——延迟迁移 worker 因此在第一次重试就静默死亡
    %% （boot 路径只是因为 application master 自带 trap_exit 才侥幸存活）。故
    %% 「连接 + 迁移」整体在独立进程里执行，调用方只 monitor 不 link，异常原样重抛。
    Timeout = migrate_call_timeout(),
    Caller = self(),
    Ref = erlang:make_ref(),
    Helper = spawn(fun() -> migrate_isolated(Caller, Ref, Path) end),
    Monitor = erlang:monitor(process, Helper),
    receive
        {Ref, Result} ->
            erlang:demonitor(Monitor, [flush]),
            case Result of
                ok -> ok;
                {crash, Class, Reason, Stack} -> erlang:raise(Class, Reason, Stack)
            end;
        {'DOWN', Monitor, process, Helper, Reason} ->
            erlang:error({migration_worker_died, Reason})
    after Timeout ->
        %% 仅作兜底：连接、迁移锁、每条语句各有自己的超时（epgsql 默认 5s、迁移锁
        %% 15s），正常迁移远早于此返回。到点仍未返回即视为迁移卡死，按失败处理，
        %% 不无限挂住调用方（启动期 application master / 部署脚本的 db migrate）。
        erlang:demonitor(Monitor, [flush]),
        exit(Helper, kill),
        erlang:error({migration_timeout, Timeout})
    end.

%% 兜底超时取值：正整数毫秒；非法值 fail-fast（与其它启动期配置校验同款）。
migrate_call_timeout() ->
    case application:get_env(imboy, migrate_call_timeout_ms, ?MIGRATE_CALL_TIMEOUT_MS) of
        Ms when is_integer(Ms), Ms > 0 -> Ms;
        Other -> erlang:error({invalid_config, migrate_call_timeout_ms, Other})
    end.

migrate_isolated(Caller, Ref, Path) ->
    process_flag(trap_exit, true),
    Result =
        try
            migrate_connected(Path)
        catch
            Class:Reason:Stack -> {crash, Class, Reason, Stack}
        end,
    Caller ! {Ref, Result}.

migrate_connected(Path) ->
    Conf = config_ds:env(super_account),
    %% PG 不可达与 schema/配置故障必须可区分：PG 不可达 raise migration_pg_unavailable，
    %% 由调用方（imboy_app W-1 停库冷启动）选择降级；凭据/库名/权限等配置故障 raise
    %% migration_connect_failed 拒绝启动；schema 类故障仍走 migration_failed/dirty。
    case epgsql:connect(Conf) of
        {ok, Conn} ->
            try
                migrate(Conn, Path)
            catch
                Class:Reason:Stack ->
                    %% 连上后迁移中途断连（PG 抖动/重启）与连接失败同类：连接已死即按
                    %% PG 不可达处理，让延迟 worker 继续重试；连接仍存活才是真实
                    %% schema/lineage 故障，原样 raise（拒绝启动 / 停止重试）。
                    case connection_alive(Conn) of
                        true -> erlang:raise(Class, Reason, Stack);
                        false -> erlang:error({migration_pg_unavailable, {connection_lost, Reason}})
                    end
            after
                epgsql:close(Conn)
            end;
        {error, ConnectReason} ->
            connect_error(ConnectReason)
    end.

%% 连接失败分类：只有「PG 此刻不可达」才允许 W-1 降级为延迟迁移。凭据/库名/权限类
%% 故障是配置错误，必须保持 fail-fast 拒启——否则节点会带着未迁移 schema 静默服务。
connect_error(Reason) ->
    case pg_unreachable(Reason) of
        true -> erlang:error({migration_pg_unavailable, Reason});
        false -> erlang:error({migration_connect_failed, Reason})
    end.

%% 网络层原因白名单，加服务器 ErrorResponse 中瞬时 SQLSTATE 类。ErrorResponse 即
%% epgsql 的 #error{} 记录（按位置匹配：{error, Severity, Code, Codename, Msg, Extra}）：
%% 08 连接异常 / 53 资源不足（含 53300 连接数打满）/ 57 管理员干预（57P01/57P02/
%% 57P03——PG 崩溃或重启后仍在恢复期即此形态）。认证 28*、库不存在 3D000、权限
%% 42501 等不在列 → 配置故障。
%% 用 lists:member 判定而非逐原子子句：epgsql:connect/1 的规格把错误类型写窄成
%% 认证类，网络层原因（econnrefused 等）运行时确实返回（W3/T7 实证），逐原子
%% 模式会被 dialyzer 误判为 can never match。
pg_unreachable(Reason) ->
    lists:member(Reason, [
        econnrefused,
        econnreset,
        econnaborted,
        enetunreach,
        ehostunreach,
        ehostdown,
        enetdown,
        enotconn,
        epipe,
        closed,
        timeout,
        nxdomain,
        eaddrnotavail,
        enoent
    ]) orelse
        transient_sqlstate(Reason).

transient_sqlstate({error, _, <<Class:2/binary, _/binary>>, _, _, _}) ->
    Class =:= <<"08">> orelse Class =:= <<"53">> orelse Class =:= <<"57">>;
transient_sqlstate(_) ->
    false.

%% 迁移失败后连接是否仍可用：进程已死或探针查询非 {ok,_,_} 均视为断连。
connection_alive(Conn) ->
    (not is_pid(Conn) orelse is_process_alive(Conn)) andalso
        try epgsql:squery(Conn, <<"SELECT 1">>) of
            {ok, _, _} -> true;
            _ -> false
        catch
            _:_ -> false
        end.

%% @doc 当前延迟迁移状态（done | pending | failed）。readiness/0 只在 done 时报告
%% ready：PG 恢复后、补齐完成前节点保持 degraded；永久失败后同样保持 degraded（有
%% error 日志），不会以未迁移 schema 对外宣称 ready。
-spec deferred_status() -> done | pending | failed.
deferred_status() ->
    persistent_term:get(?DEFERRED_STATUS_KEY, done).

%% @doc 新一轮启动开始时清掉上一轮遗留的延迟状态（默认 done）。
-spec deferred_reset() -> ok.
deferred_reset() ->
    persistent_term:erase(?DEFERRED_STATUS_KEY),
    ok.

%% @doc PG30 W-1 停库冷启动：boot 时 PG 不可达的延迟迁移 worker。
%% 每 15s 重试一次直到成功；只有「PG 不可达 / 迁移锁被占」继续重试，其余任何失败
%% （schema 故障、凭据错误、未预期的 exit/throw）都停止重试并留 error 日志——worker
%% 永不静默退出。worker 监视启动它的进程（application master）：应用停止或重启时
%% 自动退出，不会变成孤儿或被重启后重复拉起。
-spec deferred_retry() -> pid().
deferred_retry() ->
    persistent_term:put(?DEFERRED_STATUS_KEY, pending),
    Parent = self(),
    spawn(fun() ->
        Ref = erlang:monitor(process, Parent),
        deferred_retry_loop(fun migrate/0, 1, Ref)
    end).

%% @doc PG30 W-1 停库冷启动的启动期入口：Attempt 成功 → ok；PG 此刻不可达 → 降级为
%% 后台延迟重试并返回 ok（停库窗内节点照常起 listener/Journal 会话面，PG 恢复后
%% 自动补齐）；其余失败（schema 故障、凭据/配置故障）原样 raise，拒绝启动。
%% Attempt 以参数传入而非直接调 migrate/0：调用方给的是 `fun imboy_migrate:migrate/0`
%% 这种外部函数字面量，测试对 migrate/0 打桩（meck passthrough）时才拦得到。
-spec migrate_or_defer(fun(() -> ok)) -> ok.
migrate_or_defer(Attempt) ->
    try Attempt() of
        ok -> ok
    catch
        error:{migration_pg_unavailable, PgReason} ->
            ?LOG_WARNING(
                "[imboy_migrate] PG unavailable at boot (~p); deferring migration "
                "to background retry (W-1 cold start)",
                [PgReason]
            ),
            _ = deferred_retry(),
            ok
    end.

%% 等待下一轮，同时响应父进程（application master）退出。
wait_next_retry(Ref) ->
    receive
        {'DOWN', Ref, process, _, _} -> parent_down
    after ?DEFERRED_RETRY_MS -> ok
    end.

deferred_retry_loop(Attempt, N, Ref) ->
    case wait_next_retry(Ref) of
        parent_down ->
            ok;
        ok ->
            case pg_listening() of
                false ->
                    %% PG 端口未监听：直接续等，不拉起 epgsql 连接进程（每次连接失败都会
                    %% 让 epgsql 的连接进程异常退出并刷出一份 SASL 崩溃报告，30 分钟停库窗
                    %% 内每 15s 一轮会淹没日志）。
                    maybe_log_still_waiting(N),
                    deferred_retry_loop(Attempt, N + 1, Ref);
                true ->
                    case retry_outcome(Attempt) of
                        done ->
                            persistent_term:put(?DEFERRED_STATUS_KEY, done),
                            ?LOG_INFO(
                                "[imboy_migrate] deferred migration succeeded after PG recovery"
                            ),
                            ok;
                        retry ->
                            maybe_log_still_waiting(N),
                            deferred_retry_loop(Attempt, N + 1, Ref);
                        {permanent, Class, Reason} ->
                            persistent_term:put(?DEFERRED_STATUS_KEY, failed),
                            ?LOG_ERROR(
                                "[imboy_migrate] deferred migration failed permanently (~p:~p); "
                                "stop retrying, node stays degraded until fixed and restarted",
                                [Class, Reason]
                            )
                    end
            end
    end.

%% 静默探测 super_account 的 PG 端口是否可连（只做 TCP connect，立即关闭）：只用于
%% 延迟 worker 决定「值不值得发起真正的迁移连接」。host/port 缺失或探测本身异常时
%% 返回 true——无从探测就按可达处理，交给真实连接去分类，绝不因探测误判而永不等。
-spec pg_listening() -> boolean().
pg_listening() ->
    try
        case config_ds:env(super_account) of
            #{host := Host0, port := Port} when is_integer(Port) ->
                Host =
                    case Host0 of
                        H when is_binary(H) -> binary_to_list(H);
                        H when is_list(H) -> H
                    end,
                case gen_tcp:connect(Host, Port, [], ?PG_PROBE_TIMEOUT_MS) of
                    {ok, Socket} ->
                        gen_tcp:close(Socket),
                        true;
                    _ ->
                        false
                end;
            _ ->
                true
        end
    catch
        _:_ -> true
    end.

maybe_log_still_waiting(N) when N rem ?DEFERRED_RETRY_LOG_EVERY =:= 0 ->
    ?LOG_WARNING("[imboy_migrate] PG still unavailable; deferred migration retry #~p", [N]);
maybe_log_still_waiting(_) ->
    ok.

%% 延迟重试判定（纯函数）：ok=完成；PG 不可达与迁移锁超时（他人正在迁移，如运维
%% 手工 db migrate）可重试；其余 Class:Reason 一律永久失败。
-spec retry_outcome(fun(() -> ok)) -> done | retry | {permanent, atom(), term()}.
retry_outcome(Attempt) ->
    try Attempt() of
        ok -> done
    catch
        error:{migration_pg_unavailable, _} -> retry;
        error:{migration_failed, lock_timeout} -> retry;
        Class:Reason -> {permanent, Class, Reason}
    end.

-spec migrate(epgsql:connection(), file:filename_all()) -> ok.
migrate(Conn, Path) ->
    ?LOG_INFO("[imboy_migrate] running migrations from ~s", [Path]),
    %% strict: 顺序编号下检测乱序迁移（后合并的低编号文件会报
    %% {out_of_order, Versions} 而非被静默跳过），需 erlang_migrate >= 0.3.0
    ok = verify_oa_migration_lineage(Conn),
    Config = #{conn => Conn, dir => Path, strict => true, strict_bootstrap => fail},
    case erlang_migrate:up(Config) of
        ok ->
            ok = verify_c2c_order_guards(Conn),
            ?LOG_INFO("[imboy_migrate] all migrations applied"),
            ok;
        {error, {dirty_state, Hint}} ->
            ?LOG_ERROR("[imboy_migrate] dirty state — run force/2 to recover: ~s", [Hint]),
            erlang:error({migration_dirty, Hint});
        {error, Reason} ->
            ?LOG_ERROR("[imboy_migrate] migration failed: ~w", [Reason]),
            erlang:error({migration_failed, Reason})
    end.

%% The historical PG30 candidate assigned 321 to c2g_device_receipt.
%% The numeric ledger cannot distinguish that schema from the OA baseline.
verify_oa_migration_lineage(Conn) ->
    Sql = <<
        "SELECT to_regclass('public.c2g_device_receipt') IS NOT NULL "
        "AND to_regclass('public.enterprise_user_notice') IS NULL"
    >>,
    case epgsql:squery(Conn, Sql) of
        {ok, _, [{<<"f">>}]} -> ok;
        {ok, _, [{<<"t">>}]} -> erlang:error({migration_lineage_conflict, 321});
        {error, Reason} -> erlang:error({migration_lineage_check_failed, Reason})
    end.

%% A restored ledger is not proof that its protective triggers were restored.
verify_c2c_order_guards(Conn) ->
    Sql = <<
        "SELECT count(*) FROM pg_trigger WHERE NOT tgisinternal "
        "AND tgname='trg_00_c2c_order_guard' AND tgenabled IN ('O','A') "
        "AND tgrelid IN ('public.msg_store_staging'::regclass, "
        "'public.msg_c2c'::regclass,'public.msg_store'::regclass) "
        "AND tgfoid=to_regprocedure('public.fn_c2c_order_write_guard()')"
    >>,
    case epgsql:squery(Conn, Sql) of
        {ok, _, [{<<"3">>}]} -> ok;
        {ok, _, [{Count}]} -> erlang:error({c2c_order_guards_missing, binary_to_integer(Count)});
        {error, Reason} -> erlang:error({c2c_order_guards_check_failed, Reason})
    end.

migrate_msg_payload_plaintext() ->
    Key = config_ds:env(postgre_aes_key),
    Tables = [
        msg_c2c_repo:tablename(),
        msg_c2g_repo:tablename(),
        msg_c2s_repo:tablename(),
        msg_s2c_repo:tablename(),
        msg_store_repo:tablename()
    ],
    lists:foldl(
        fun(Tb, Acc) ->
            maps:put(Tb, migrate_msg_payload_plaintext(Tb, Key), Acc)
        end,
        #{},
        Tables
    ).

migrate_msg_payload_plaintext(Tb, Key) ->
    Sql =
        <<"UPDATE ", Tb/binary,
            " SET payload = convert_from(decode(encode(decrypt(decode(replace(payload,'aes_cbc_',''),'base64'),"
            " $1::text, 'aes-cbc/pad:pkcs') , 'escape'), 'base64'), 'UTF8')",
            " WHERE payload IS NOT NULL AND payload <> '' AND payload ~ '^(aes_cbc_)?[A-Za-z0-9+/=]+$'">>,
    elib_pg:execute(Sql, [Key]).

%% @doc 设置序列的最大值
%% 执行 set_max_id_seq.sql 脚本重置所有表的自增序列
%% @returns #{success => SuccessCount, fail => FailCount}
%% @example
%% imboy_migrate:set_max_id_seq().
-spec set_max_id_seq() -> #{success := non_neg_integer(), fail := non_neg_integer()}.
set_max_id_seq() ->
    Conf = config_ds:env(super_account),
    Path = get_scripts_path(),
    {ok, Conn} = epgsql:connect(Conf),

    % Get the parent directory of Path
    ParentDir = filename:dirname(Path),
    File = filename:join(ParentDir, "set_max_id_seq.sql"),

    % Read the file content
    {ok, FileContent} = file:read_file(File),

    % Split into individual SQL statements and filter out comments/empty lines
    SqlStatements = lists:filtermap(
        fun(Stmt) ->
            case binary_to_list(Stmt) of
                "" ->
                    false;
                [First | _] = Line ->
                    case First of
                        % Skip shell-style comments
                        $# -> false;
                        % Skip SQL comments
                        $- when length(Line) > 1, hd(tl(Line)) =:= $- -> false;
                        _ -> {true, Line}
                    end
            end
        end,
        binary:split(FileContent, <<"\n">>, [global, trim])
    ),

    % Execute each statement and collect results
    {SuccessCount, FailCount} =
        lists:foldl(
            fun(Sql, {S, F}) ->
                logger:info("Executing: ~s~n", [Sql]),
                case epgsql:squery(Conn, Sql) of
                    {ok, _, _} = Success ->
                        logger:info("Success: ~p~n", [Success]),
                        {S + 1, F};
                    {error, Error} ->
                        logger:error("Error: ~p~n", [Error]),
                        {S, F + 1};
                    Other ->
                        logger:warning("Unexpected result: ~p~n", [Other]),
                        {S, F + 1}
                end
            end,
            {0, 0},
            SqlStatements
        ),

    ok = epgsql:close(Conn),
    #{success => SuccessCount, fail => FailCount}.

%% ===================================================================
%% Internal Function Definitions
%% ===================================================================

% 获取处理后的脚本绝对路径
-spec get_scripts_path() -> string().
get_scripts_path() ->
    % 从配置获取路径，支持 $PROJECT_DIR 占位符
    RawPath = config_ds:env(scripts_path),
    % 展开 $PROJECT_DIR 为实际路径
    case is_list(RawPath) of
        true ->
            expand_project_dir(RawPath);
        false when is_binary(RawPath) ->
            expand_project_dir(binary_to_list(RawPath));
        _ ->
            % 如果配置无效，使用默认路径
            filename:join(code:priv_dir(imboy), "migrations")
    end.

%% @doc 展开 $PROJECT_DIR 占位符为实际项目路径
%% @param Path 包含 $PROJECT_DIR 的路径字符串
%% @returns 展开后的绝对路径
-spec expand_project_dir(string()) -> string().
expand_project_dir(Path) ->
    case string:split(Path, "$PROJECT_DIR") of
        [_, ""] ->
            % 只有 $PROJECT_DIR，替换为 priv_dir
            code:priv_dir(imboy);
        [_, Relative] ->
            % $PROJECT_DIR/相对路径
            % 去掉前导斜杠，避免 filename:join 将其视为绝对路径
            Trimmed =
                case Relative of
                    % Unix 风格
                    [$/ | Rest] -> Rest;
                    % Windows 风格
                    [$\\ | Rest] -> Rest;
                    _ -> Relative
                end,
            filename:join(code:priv_dir(imboy), Trimmed);
        _ ->
            % 没有 $PROJECT_DIR，直接返回
            Path
    end.

%% @private 执行多个 SQL 文件
%% 读取并逐个执行 SQL 文件，如果任何一个失败则回滚事务
%% @param Conn 数据库连接
%% @param SqlFiles SQL 文件路径列表
%% @returns ok | {error, Reason}
-spec execute_sql_files(pid(), list(string())) -> ok | {error, term()}.
execute_sql_files(_Conn, []) ->
    ok;
execute_sql_files(Conn, [FilePath | Rest]) ->
    ?LOG_INFO("  执行 SQL 文件: ~s", [FilePath]),
    case read_sql_file(FilePath) of
        {ok, SqlContent} ->
            %% 将 SQL 文件内容按分号分割成多条语句
            Statements = split_sql_statements(SqlContent),
            ?LOG_INFO("  SQL 文件包含 ~p 条语句", [length(Statements)]),
            case execute_sql_statements(Conn, Statements) of
                ok ->
                    ?LOG_INFO("  SQL 文件执行成功: ~s", [FilePath]),
                    execute_sql_files(Conn, Rest);
                {error, Reason} ->
                    ?LOG_ERROR("  SQL 文件执行失败: ~s, 错误: ~p", [FilePath, Reason]),
                    {error, {sql_file_failed, FilePath, Reason}}
            end;
        {error, Reason} ->
            ?LOG_ERROR("  读取 SQL 文件失败: ~s, 错误: ~p", [FilePath, Reason]),
            {error, {read_file_failed, FilePath, Reason}}
    end.

%% @private 读取 SQL 文件内容
%% @param FilePath 文件路径
%% @returns {ok, Content} | {error, Reason}
-spec read_sql_file(string()) -> {ok, binary()} | {error, term()}.
read_sql_file(FilePath) ->
    case file:read_file(FilePath) of
        {ok, Content} ->
            {ok, Content};
        {error, Reason} ->
            {error, {file_read_error, FilePath, Reason}}
    end.

%% @private 分割 SQL 语句
%% 将 SQL 文件内容按分号分割成多条语句，过滤掉注释和空行
%% @param SqlContent SQL 文件内容
%% @returns SQL 语句列表
-spec split_sql_statements(binary()) -> [binary()].
split_sql_statements(SqlContent) ->
    %% 先移除单行注释（以 -- 开头到行尾的内容）
    DoubleDash = <<"-">>,
    Pattern = <<DoubleDash/binary, DoubleDash/binary, "[^\\n]*">>,
    NoSingleLineComments = re:replace(SqlContent, Pattern, <<>>, [global, {return, binary}]),
    %% 按分号分割
    RawStatements = binary:split(NoSingleLineComments, <<";">>, [global]),
    %% 过滤掉空语句
    lists:filtermap(
        fun(Stmt) ->
            %% 去除两端空白
            Trimmed = trim_sql_whitespace(Stmt),
            case Trimmed of
                <<>> -> false;
                _ when byte_size(Trimmed) > 0 -> {true, Trimmed}
            end
        end,
        RawStatements
    ).

%% @private 去除 SQL 语句两端的空白字符
%% @param Sql SQL 语句
%% @returns 去除空白后的 SQL 语句
-spec trim_sql_whitespace(binary()) -> binary().
trim_sql_whitespace(Sql) ->
    %% 去除前导空白（空格、制表符、换行）
    Trimmed = re:replace(Sql, <<"^[\\s\\n\\r]+">>, <<>>, [{return, binary}]),
    %% 去除尾部空白
    re:replace(Trimmed, <<"[\\s\\n\\r]+$">>, <<>>, [{return, binary}]).

%% @private 执行 SQL 语句列表
%% 逐个执行 SQL 语句，如果任何一个失败则返回错误
%% @param Conn 数据库连接
%% @param Statements SQL 语句列表
%% @returns ok | {error, Reason}
-spec execute_sql_statements(pid(), [binary()]) -> ok | {error, term()}.
execute_sql_statements(_Conn, []) ->
    ok;
execute_sql_statements(Conn, [Stmt | Rest]) ->
    ?LOG_INFO("    执行: ~s", [Stmt]),
    case epgsql:squery(Conn, Stmt) of
        %% 成功情况：单个结果
        {ok, [], []} ->
            ?LOG_INFO("      成功"),
            execute_sql_statements(Conn, Rest);
        {ok, _Count} ->
            ?LOG_INFO("      成功"),
            execute_sql_statements(Conn, Rest);
        {ok, _Cols, _Rows} ->
            ?LOG_INFO("      成功"),
            execute_sql_statements(Conn, Rest);
        {ok, _Count, _Cols, _Rows} ->
            ?LOG_INFO("      成功"),
            execute_sql_statements(Conn, Rest);
        %% 错误情况：单个错误元组
        {error, _Reason} = Error ->
            ?LOG_ERROR("      失败: ~p~n", [Error]),
            ?LOG_ERROR("      SQL: ~s", [Stmt]),
            {error, {statement_failed, Stmt, Error}};
        %% 成功情况：结果列表
        [{ok, _, _} | _] ->
            ?LOG_INFO("      成功"),
            execute_sql_statements(Conn, Rest);
        [{ok, _, _, _} | _] ->
            ?LOG_INFO("      成功"),
            execute_sql_statements(Conn, Rest);
        [{ok, _} | _] ->
            ?LOG_INFO("      成功"),
            execute_sql_statements(Conn, Rest);
        %% 错误情况：列表中包含错误
        [{error, _} | _] = Error ->
            ?LOG_ERROR("      失败: ~p~n", [Error]),
            ?LOG_ERROR("      SQL: ~s", [Stmt]),
            {error, {statement_failed, Stmt, Error}};
        %% 其他情况
        Other ->
            ?LOG_ERROR("      未知返回: ~p~n", [Other]),
            {error, {unexpected_result, Stmt, Other}}
    end.
