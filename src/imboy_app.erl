-module(imboy_app).
-behaviour(application).

-export([start/2]).
-export([prep_stop/1, stop/1, accepting_requests/0, readiness/0]).
-export([maybe_migrate/0, start_journal/0]).

%% 导出供守护测试直调（e2ee_throttle_scope_config_tests：RT-P3-02 兜底注册）
-export([init_throttle_rates/0]).
%% 导出供启动装配校验测试直调（throttle_middleware_tests：C.8 旧配置拒绝 ready）
-export([validate_limiter_ip_migration/0]).
%% T02：导出供 drain 配置校验测试直调（负数/非数/超上界启动即拒）。
-export([validate_drain_config/0]).
%% 导出供测试直调（registry 启动校验：strict 拒启/豁免/一致性）。
-export([validate_attachment_registry/0]).
%% 导出供纯 HTTP 链套件复刻启动语义（enterprise_mobile_bootstrap_http_tests
%% 等不起 imboy app 的 marker DB 套件需显式准备 RSA env）；幂等，纯 env/文件操作
-export([ensure_rsa_keys/0]).

-ifdef(TEST).
-export([start_clear/2, start_tls/2, start_runtime/2, validate_journal_runtime_config/0]).
-export([guard_journal_rekey_txn/0, journal_rekey_hits/2]).
-endif.

% -include("log.hrl").
-include_lib("public_key/include/public_key.hrl").
%% BE-W01：特性裁剪宏（eb_keyring_file 跨裁剪调用的 -ifdef 保护，F-EB10-1 同款）
-include("generated/imboy_product_features.hrl").

%% @doc 启动 application 回调
-spec start(term(), term()) -> {ok, pid()} | {ok, pid(), term()} | {error, term()}.
start(_Type, _Args) ->
    ok = application:set_env(imboy, lifecycle, starting),
    _ = inets:start(),
    ok = imboy_env:override_from_env(),
    %% BE-W01 A02：企业密钥环 _FILE 装载（IMBOY_EB_ENTERPRISE_KEYRING_FILE，
    %% 0600 + fail-fast）。eb_keyring_file 属 enterprise_business 特性模块，
    %% 未选中档被 ERLC_EXCLUDE 物理排除——函数级 -ifdef 保护（F-EB10-1
    %% 同款），未选中档调用整条省略。
    ok = maybe_load_keyring_env_file(),
    %% 确保 os:cmd 能找到 homebrew/系统工具（captcha 依赖 ImageMagick convert）
    ok = ensure_tool_path(),
    %% prime IMBOYENV 缓存：所有运行时模块统一走 imboy_env:current/0
    _ = imboy_env:current(),
    ok = validate_runtime_config(),
    %% T02：drain 预算非法（负数/非整数/超上界）必须启动即拒——带非法停机
    %% 预算进入运行态，会在下次停机时才爆炸（prep_stop 崩溃），故障被推迟
    %% 到最不适合排查的时刻。
    ok = validate_drain_config(),
    %% R0（P1-1/D1）：WS 准入预算非法值拒启（不静默回退为无限制），
    %% validate_drain_config 同款 fail-fast 语义
    ok = ws_admission:validate_config(),
    ok = validate_probe_budgets(),
    ok = validate_attachment_registry(),
    %% OTP 28 原生 json 在启动期一次性校验术语映射；请求期从
    %% persistent_term 只读，业务权限、路由和状态机不依赖这些展示词。
    ok = product_terminology:init(),
    ok = ensure_solidified_keys(),
    ok = ensure_jwt_key(),
    ok = ensure_password_salt(),
    ok = ensure_postgre_aes_key(),
    %% LT-06：为仍缺失的三类核心 secret 派生 node-local dev 值
    %% （strict profile 已在上面 fail-fast，不会走到这里；实际仅补 adm_cookie_secret）
    ok = imboy_secret_policy:ensure_dev_defaults(),
    ok = ensure_rsa_keys(),
    ok = ensure_alipay_keys(),
    %% IMBOY-PG30-V5（A4，与 A2 重签工具落盘契约一致）：Journal 打开前的只读守卫——
    %% 数据目录下 rekey-txn/ 存在未完成/损坏的重签事务时拒绝启动，防止节点带着
    %% 半迁移身份打开 Journal。只读，不创建、不写、不清理任何文件。放在 maybe_migrate
    %% 之前：拒绝启动时不先改动数据库 schema。
    ok = guard_journal_rekey_txn(),
    ok = maybe_migrate(),
    %% Journal is a normal OTP application; startup validates its persistent topology and data directory.
    ok = start_journal(),
    %% OpenTelemetry 遥测（Uptrace 对接）：未配 IMBOY_UPTRACE_DSN 则完全跳过，
    %% 内部异常自吞，不阻断主启动链
    ok = imboy_telemetry:init(),
    _ = imboy_syn:init(),
    %% TSID 在 imboy_sup 初始化；核心监督树完成后才开放监听器。
    % 初始化集群管理
    _ = imboy_cluster:init(),
    % 初始化验证码 ETS 表
    _ = simple_captcha_ets:init(),
    % 初始化消息频率限流 ETS 表 + 每分钟清零定时器（接进 C2C/C2G 发送主路径）
    % 无此步则 check_and_record 靠 ensure_tables 惰性建表但无清零定时器，
    % 计数只增不减 → 用户发满阈值后被永久禁言，故必须在此显式挂载。
    ok = msg_rate_logic:init_table(),
    % 初始化 Agent/LLM 触发限流 ETS 表（金钱 DoS 闸门）。必须在此由长驻的
    % application master 进程建表持有；否则表被首个惰性建表的短命 WS 连接进程
    % 随断线销毁 → 全局限流计数清零 → 攻击者反复连接/断开即可绕过双维上限。
    ok = agent_rate_limiter:init_table(),
    %% 初始化 ACK 重试专用并发 ETS。必须由长驻 application master 建表，避免表由
    %% 短命 WebSocket 进程持有并在断线时连同所有 timer/ACK 标志一起销毁。
    ok = ack_retry_cache:init_table(),
    %% R0（P1-1/D0+D5）：WS 准入表 + 清道夫定时器。必须由长驻 application
    %% master 进程建表持有（同 ack_retry_cache 惯用法），否则表随首个短命
    %% WS 连接进程销毁 → 名额计数清零，正在线的连接失去预算约束。
    ok = ws_admission:init_table(),
    % 初始化 OIDC 一次性凭据（state/otc）ETS 表 + 过期清扫定时器。
    % 同上：必须由长驻的 application master 建表持有，否则表被首个惰性建表的
    % 短命 HTTP 请求进程随请求结束销毁 → 所有在途 state/otc 丢失 → 登录中断。
    ok = auth_oidc_logic:init_table(),
    % 初始化 OIDC JWKS 缓存 ETS 表（SEC-01 id_token 验签）。同上：必须由
    % 长驻 application master 建表持有，否则被首个短命请求进程随请求结束
    % 销毁 -> JWKS 缓存反复失效 -> 验签退化为每次外呼 IdP。
    ok = auth_oidc_jwks:init_table(),
    % 显式初始化 throttle 限流规则，防止 sys.config 加载时序问题导致 rate_not_set
    ok = init_throttle_rates(),
    % khepri:start(),
    % begin handler
    Routes = imboy_router:get_routes(),
    % cowboy_router:dispatch_rules()
    Dispatch = cowboy_router:compile(Routes),
    start_runtime(Dispatch, config_ds:env(start_mode, http)).

-spec start_journal() -> ok.
start_journal() ->
    case application:load(imboy_journal) of
        ok -> ok;
        {error, {already_loaded, imboy_journal}} -> ok;
        {error, LoadReason} -> erlang:error({journal_load_failed, LoadReason})
    end,
    ok = validate_journal_runtime_config(),
    case application:ensure_all_started(imboy_journal) of
        {ok, _Started} -> ok;
        {error, Reason} -> erlang:error({journal_start_failed, Reason})
    end.

validate_journal_runtime_config() ->
    %% WAL-only 唯一架构（#145 清理 Legacy 残留）：storage_engine 双引擎选择词
    %% 已随 Journal main 删除，Backend 不再校验该键（配置里写它也无效果）。
    case application:get_env(imboy_journal, mode, single) of
        single -> ok;
        cluster -> validate_journal_members();
        OtherMode -> erlang:error({invalid_config, journal_mode, OtherMode})
    end,
    DataDir = application:get_env(imboy_journal, data_dir, "data/imboy_journal"),
    case filename:pathtype(DataDir) of
        absolute -> ok;
        _ -> erlang:error({invalid_config, journal_data_dir_must_be_absolute, DataDir})
    end.

%% ===================================================================
%% IMBOY-PG30-V5（A4）：Journal 打开前的 rekey-txn 只读启动守卫
%% ===================================================================

%% @doc <journal_data_dir>/rekey-txn/ 的只读启动守卫（与 A2 的重签工具
%% scripts/release/journal_node_rekey.escript 及 imboy-journal/tools 副本对
%% 「未完成事务」的结构性判定同义，三处实现必须一致）：
%%   * 目录不存在 → 无事务（含「Journal 尚未初始化」的正常首启路径）；
%%   * 存在任何不可解析 / 非 map / `state` ≠ `complete` 的 *.json → 未完成或损坏；
%%   * 存在任何 `*.backup` 条目 → 未完成；
%%   * 存在 `lock` → 未完成（不论持有者）。
%% 命中即拒绝启动并打出目录、命中文件与处置提示；目录不可读等异常按
%% fail-closed 处理。守卫只读：不创建、不写、不清理任何文件。
-spec guard_journal_rekey_txn() -> ok.
guard_journal_rekey_txn() ->
    %% 先加载 imboy_journal：OTP 只在应用加载时把 sys.config 的 env 应用到
    %% application:get_env；未加载就读 env 会拿到缺省相对路径，守卫会检查错目录。
    ok = ensure_journal_loaded_for_guard(),
    DataDir = application:get_env(imboy_journal, data_dir, "data/imboy_journal"),
    TxnDir = filename:join(DataDir, "rekey-txn"),
    case file:list_dir(TxnDir) of
        {error, enoent} ->
            %% 无事务目录：Journal 未初始化或没有进行中的重签——正常路径。
            ok;
        {error, ListReason} ->
            refuse_journal_rekey_txn(
                TxnDir,
                DataDir,
                {txn_dir_unreadable, ListReason},
                "cannot prove the absence of an unfinished journal rekey transaction"
            ),
            erlang:error({journal_rekey_txn_guard, {txn_dir_unreadable, TxnDir, ListReason}});
        {ok, Entries} ->
            case journal_rekey_hits(TxnDir, Entries) of
                [] ->
                    ok;
                Hits ->
                    refuse_journal_rekey_txn(
                        TxnDir,
                        DataDir,
                        {unfinished_txn, Hits},
                        "opening the Journal with an unfinished rekey could fork or "
                        "corrupt the transaction"
                    ),
                    erlang:error({journal_rekey_txn_guard, {unfinished_txn, TxnDir, Hits}})
            end
    end.

%% 纯判定：条目列表 → 未完成事务命中清单（导出供测试直调；重签工具同义实现）。
journal_rekey_hits(TxnDir, Entries) ->
    LockHits = [{lock_found, E} || E <- Entries, is_lock_entry(E)],
    BackupHits = [{backup_found, E} || E <- Entries, is_backup_entry(E)],
    LockHits ++ BackupHits ++
        lists:filtermap(fun(E) -> maybe_incomplete_txn_json(TxnDir, E) end, Entries).

is_lock_entry(E) -> E =:= "lock".
is_backup_entry(E) -> lists:suffix(".backup", E).

maybe_incomplete_txn_json(TxnDir, E) ->
    case lists:suffix(".json", E) of
        false ->
            false;
        true ->
            case txn_json_verdict(TxnDir, E) of
                none -> false;
                Hit -> {true, Hit}
            end
    end.

txn_json_verdict(TxnDir, E) ->
    case file:read_file(filename:join(TxnDir, E)) of
        {ok, Bin} ->
            try json:decode(Bin) of
                #{<<"state">> := <<"complete">>} -> none;
                #{<<"state">> := OtherState} -> {txn_state, E, OtherState};
                Map when is_map(Map) -> {txn_missing_state, E};
                _NotMap -> {txn_not_map, E}
            catch
                _Class:_Reason -> {txn_unparseable, E}
            end;
        {error, Reason} ->
            {txn_unreadable, E, Reason}
    end.

ensure_journal_loaded_for_guard() ->
    case application:load(imboy_journal) of
        ok -> ok;
        {error, {already_loaded, imboy_journal}} -> ok;
        %% 加载失败由随后的 start_journal/0 报 journal_load_failed；守卫只负责
        %% 在能读到的配置上做 fail-closed 检查，不掩盖真实加载错误。
        {error, _} -> ok
    end.

refuse_journal_rekey_txn(TxnDir, DataDir, Detail, Why) ->
    logger:error(
        "[imboy] journal rekey guard refused startup: ~tp in ~ts (~ts). "
        "Resume or inspect the transaction with: "
        "escript scripts/release/journal_node_rekey.escript resume ~ts",
        [Detail, TxnDir, Why, DataDir]
    ).

%% Match the pinned Journal's three-member topology before starting the Ra app.
validate_journal_members() ->
    Members = application:get_env(imboy_journal, cluster_members, []),
    Seed = application:get_env(imboy_journal, cluster_seed_node, undefined),
    ValidNode = fun
        (N) when is_atom(N), N =/= nonode@nohost ->
            case string:split(atom_to_list(N), "@", all) of
                [Name, Host] when Name =/= [], Host =/= [] -> true;
                _ -> false
            end;
        (_) ->
            false
    end,
    case
        is_list(Members) andalso length(Members) =:= 3 andalso
            lists:all(ValidNode, Members) andalso length(lists:usort(Members)) =:= 3 andalso
            lists:member(node(), Members) andalso lists:member(Seed, Members)
    of
        true -> ok;
        false -> erlang:error({invalid_config, journal_cluster_members, Members, Seed})
    end.

start_listener(Dispatch, StartMode) ->
    ListenerResult =
        case true of
            _ when StartMode == quic ->
                start_quic(Dispatch);
            _ ->
                ProtoOpts = #{
                    env => #{dispatch => Dispatch},
                    middlewares => [
                        % 必须是第一个元素
                        cowboy_router,
                        % CORS 中间件，处理跨域请求
                        cors_middleware,
                        % 安全响应头中间件
                        security_headers_middleware,
                        lifecycle_middleware,
                        % 认证中间件
                        auth_middleware,
                        % 构建上限内的运行时功能只允许继续关闭
                        feature_gate_middleware,
                        % 限流中间件
                        throttle_middleware,
                        cowboy_handler
                    ],
                    %% B-26：imboy_http_requests_total{method,status} 的产出点。
                    %% 用 cowboy 自带的 metrics_callback 而不是自己在中间件里数 ——
                    %% 中间件拿不到最终响应状态码，而 5xx 错误率告警正是按 status 过滤的。
                    %% cowboy_metrics_h 必须排在 cowboy_stream_h **之前**。
                    metrics_callback => fun imboy_http_metrics:observe/1,
                    stream_handlers => [
                        cowboy_metrics_h,
                        cowboy_compress_h,
                        cowboy_stream_h
                    ],
                    tcp_opts => [
                        % 【关键修复】禁用 Nagle 算法，消除小消息延迟
                        {nodelay, true}
                    ]
                },
                Port =
                    case os:getenv("HTTP_PORT") of
                        P when is_list(P) ->
                            list_to_integer(P);
                        false ->
                            config_ds:env(http_port)
                    end,
                case StartMode of
                    tls ->
                        start_tls(ProtoOpts, Port);
                    _ ->
                        start_clear(ProtoOpts, Port)
                end
        end,
    %% 监听器绑定失败必须阻断启动：此前 `_ =` 吞掉 start_clear/tls 的
    %% {error,...}，端口被占/证书缺失时节点会以"无监听器的僵尸"状态上线。
    ensure_listener_started(ListenerResult, StartMode).

start_runtime(Dispatch, StartMode) ->
    ok = application:set_env(imboy, lifecycle, starting),
    case imboy_sup:start_link() of
        {ok, Sup} ->
            try
                ok = maybe_activate_limiter(),
                ok = await_group_subscription(erlang:monotonic_time(millisecond) + 5000),
                _ = enterprise_oa_bootstrap:maybe_seed(),
                _ = warm_cs_policy_values(),
                ok = start_listener(Dispatch, StartMode),
                ok = application:set_env(imboy, lifecycle, ready),
                {ok, Sup}
            catch
                Class:Reason:Stack ->
                    %% 仅关闭本次创建的监督树；绑定失败不能停止别人的监听器。
                    %% Sup 若已被重启风暴带走，stop 抛 noproc——不得覆盖
                    %% 原始启动异常（R2 review P3）。
                    unlink(Sup),
                    try
                        gen_server:stop(Sup, shutdown, infinity)
                    catch
                        _:_ -> ok
                    end,
                    erlang:raise(Class, Reason, Stack)
            end;
        Other ->
            Other
    end.

await_group_subscription(Deadline) ->
    case group_event_handler:attach() of
        ok ->
            ok;
        {error, not_ready} ->
            case erlang:monotonic_time(millisecond) < Deadline of
                true ->
                    timer:sleep(25),
                    await_group_subscription(Deadline);
                false ->
                    error(group_subscription_not_ready)
            end;
        {error, Reason} ->
            error({group_subscription_failed, Reason})
    end.

%% 独立协议测试未启动 application；真实启动始终先显式写 starting。
-spec accepting_requests() -> boolean().
accepting_requests() ->
    application:get_env(imboy, lifecycle, ready) =:= ready.

-spec readiness() -> ready | starting | draining | degraded.
readiness() ->
    case application:get_env(imboy, lifecycle, starting) of
        ready ->
            Required = [
                imboy_sup,
                imboy_cache,
                imboy_cache_sync,
                login_attempt_ds,
                user_server,
                msg_store_sup,
                msg_store_ds,
                msg_store_worker,
                imboy_domain_event,
                group_event_subscription
            ],
            Available = lists:all(fun(Name) -> is_pid(whereis(Name)) end, Required),
            case
                Available andalso imboy_cache_sync:status() =:= ready andalso limiter_ready() andalso
                    group_event_subscription:ready() andalso journal_ready() andalso
                    imboy_migrate:deferred_status() =:= done
            of
                true -> ready;
                false -> degraded
            end;
        draining ->
            draining;
        _ ->
            starting
    end.

journal_ready() ->
    case imboy_journal:health() of
        {ok, Members, Leader} when is_list(Members), Leader =/= undefined ->
            true;
        _ ->
            false
    end.

limiter_ready() ->
    try gen_server:call(login_attempt_ds, ready, 100) of
        true -> true;
        _ -> false
    catch
        _:_ -> false
    end.

%% 缺配置时默认空态批准：限流器未激活会让认证链路 fail-closed 全量 503，
%% 缺一个可选键不得拖垮登录。显式 false 仅供受控关闭/切换演练；非法值 fail-fast。
maybe_activate_limiter() ->
    case application:get_env(imboy, limiter_allow_empty_start, true) of
        true -> login_attempt_ds:activate_empty(whereis(login_attempt_ds));
        false -> ok;
        Other -> erlang:error({invalid_config, limiter_allow_empty_start, Other})
    end.

%% @doc 按启动配置决定是否自动迁移。
%% 蓝绿部署必须关闭自动迁移，由部署脚本在切流后显式调用 db migrate；
%% 默认 true 保留本地开发、首次安装及既有手工启动行为。
-spec maybe_migrate() -> ok.
maybe_migrate() ->
    ok = imboy_migrate:deferred_reset(),
    case config_ds:env(auto_migrate, true) of
        true ->
            %% migrate/1 失败以 raise（migration_failed/dirty）拒绝启动：半迁移
            %% schema 继续服务会把故障推迟到更难排查的运行期。
            try imboy_migrate:migrate() of
                ok -> ok
            catch
                error:{migration_pg_unavailable, PgReason} ->
                    %% PG30 W-1（停库冷启动验收）：PG 不可达 ≠ schema 故障——
                    %% 停库窗内节点必须能起 listener/Journal 会话面，迁移降级为
                    %% 后台延迟重试，PG 恢复后自动补齐；其余迁移失败仍拒绝启动。
                    logger:warning(
                        "[imboy_app] PG unavailable at boot (~p); deferring migration "
                        "to background retry (W-1 cold start)",
                        [PgReason]
                    ),
                    _ = imboy_migrate:deferred_retry(),
                    ok
            end;
        false ->
            logger:warning(
                "[imboy_app] automatic migrations disabled; waiting for explicit db migrate"
            ),
            ok;
        Other ->
            erlang:error({invalid_config, auto_migrate, Other})
    end.

% do_metrics_callback() ->
%    fun(Metrics) ->
%       error_logger:error_msg("@@ metrics~n~p~n", [Metrics]),
%       ok
%    end.

%% @doc 停止 application 回调
-spec prep_stop(term()) -> term().
prep_stop(State) ->
    ok = application:set_env(imboy, lifecycle, draining),
    Names = listener_names(),
    %% T02：逐个挂起监听器拒新连接（drain 第一步）。ranch:suspend_listener/1
    %% 返回 ok | {error, not_found} | {error, simple_one_for_one}：失败仅
    %% already_suspended（重复 drain，幂等无害）或监听器形态不适用两类，
    %% 均不影响停机正确性 —— 显式 `_ =` 丢弃返回值；裸 list comprehension
    %% 会让 dialyzer -Wunmatched_returns 报 ['ok'|{'error',...}] unmatched。
    %% 后续 stop_listener/1 仍会兜底真正关闭。
    lists:foreach(
        fun(Name) -> _ = ranch:suspend_listener(Name) end,
        [Name || Name <- Names, listener_exists(Name)]
    ),
    %% 启动期已 fail-fast 校验；此处复验防御运行期被注入非法值
    %% （热升级/测试脚本直接 set_env），非法即崩——drain 预算不可知时
    %% 盲目等待比立即失败更危险。
    ok = validate_drain_config(),
    ok = validate_probe_budgets(),
    Timeout = application:get_env(imboy, drain_timeout_ms, 5000),
    ok = wait_for_connections(Names, erlang:monotonic_time(millisecond) + Timeout),
    ok = stop(State),
    State.

%% @doc T02：drain 配置启动期校验。drain_timeout_ms 必须是
%% 0..60000 的整数（毫秒）。上界 60000 与停机预算的部署总预算对齐：
%% drain 只是停机的第一段，其后还有监督树逆序关闭；超过 60s 的 drain
%% 等于把整台机器的停止 deadline 全部吃掉。非法值 fail-fast 拒启，
%% 报错信息带合法范围，避免带病进入运行态（计划 §4.2.4）。
-spec validate_drain_config() -> ok.
validate_drain_config() ->
    case application:get_env(imboy, drain_timeout_ms, 5000) of
        N when is_integer(N), N >= 0, N =< 60000 ->
            ok;
        Bad ->
            logger:error(
                "[imboy] invalid {imboy, drain_timeout_ms} = ~p: expected an integer "
                "in 0..60000 (milliseconds). Refusing to start with an unusable "
                "drain budget.",
                [Bad]
            ),
            erlang:error({invalid_config, drain_timeout_ms, Bad})
    end.

%% @doc T02（R2 review）：/readyz 探针预算键启动期校验。两键为
%% 0..600000 的整数（毫秒）；负数会让 pooler:take_member 的
%% non_neg_integer guard function_clause、被探针 catch 吞成恒 503
%% 且零日志（LB 无差别摘节点）。fail-fast 拒启，与 drain 校验同款。
-spec validate_probe_budgets() -> ok.
validate_probe_budgets() ->
    Keys = [readyz_take_conn_timeout_ms, readyz_query_timeout_ms],
    lists:foreach(
        fun(Key) ->
            case application:get_env(imboy, Key) of
                undefined ->
                    ok;
                {ok, N} when is_integer(N), N >= 0, N =< 600000 ->
                    ok;
                {ok, Bad} ->
                    logger:error(
                        "[imboy] invalid {imboy, ~p} = ~p: expected an integer "
                        "in 0..600000 (milliseconds). Refusing to start with an "
                        "unusable probe budget.",
                        [Key, Bad]
                    ),
                    erlang:error({invalid_config, Key, Bad})
            end
        end,
        Keys
    ).

listener_exists(Name) ->
    try ranch:info(Name) of
        Info when is_map(Info) -> true
    catch
        error:badarg -> false
    end.

wait_for_connections(Names, Deadline) ->
    Active = lists:any(
        fun(Name) ->
            try
                maps:get(all_connections, ranch:info(Name)) > 0
            catch
                error:badarg -> false
            end
        end,
        Names
    ),
    Remaining = Deadline - erlang:monotonic_time(millisecond),
    case Active andalso Remaining > 0 of
        true ->
            timer:sleep(min(25, Remaining)),
            wait_for_connections(Names, Deadline);
        false ->
            ok
    end.

-spec stop(term()) -> ok.
stop(_State) ->
    lists:foreach(fun stop_listener/1, listener_names()),
    ok.

listener_names() ->
    case config_ds:env(start_mode, http) of
        http_tls -> [imboy_listener, imboy_listener_tls];
        tls -> [imboy_listener_tls];
        _ -> [imboy_listener]
    end.

%% @doc cowboy:stop_listener/1 的 success typing 是 ok | {error, not_found}
%% （ranch 侧监听器不存在即 not_found，如 http 模式从未启动 tls 监听器）——
%% 两者都视为已停止：stop/1 是幂等尾部清理（计划 §4.2.4），此时监督树已在
%% 关闭，raise 只会把正常停机变成崩溃退出。不再保留 {error, Reason} 兜底
%% 分支：该形态在 cowboy 2.19 中不可达（dialyzer -Wunmatched_returns 判定
%% "can never match"），真正的新错误形态出现时应显式扩类型而非静默吞掉。
-spec stop_listener(atom()) -> ok.
stop_listener(Name) ->
    case cowboy:stop_listener(Name) of
        ok ->
            ok;
        {error, not_found} ->
            ok
    end.

%% @doc code:priv_dir/1 返回 string() | {error, bad_name}；
%% 本应用运行期必然已加载，bad_name 视为致命配置错误而非可恢复分支。
-spec priv_dir() -> string().
priv_dir() ->
    case code:priv_dir(imboy) of
        Dir when is_list(Dir) -> Dir;
        {error, bad_name} -> erlang:error({badarg, imboy_priv_dir_unavailable})
    end.

%% ===================================================================
%% TSID 命名生成器配置
%% ===================================================================

%% ===================================================================
%% Internal Function Definitions
%% ===================================================================
-spec start_quic(cowboy_router:dispatch_rules()) -> {ok, pid()} | {error, any()}.
start_quic(_Dispatch) ->
    {error, <<"调整中的功能"/utf8>>}.
% PrivDir = code:priv_dir(imboy),
% cowboy:start_quic(#{socket_opts => [
%                                     % {cert, "deps/quicer/test/quicer_SUITE_data/cert.pem"},
%                                     % {key, "deps/quicer/test/quicer_SUITE_data/key.pem"}
%                                     {cert, PrivDir ++ config_ds:env(certfile)},
%                                     {key, PrivDir ++ config_ds:env(keyfile)}]},
%                   #{env => #{dispatch => Dispatch}}).

-spec start_tls(map(), integer()) -> {ok, pid()} | {error, any()}.
start_tls(ProtoOpts, Port) ->
    PrivDir = priv_dir(),
    Base = listener_socket_opts(Port),
    %% TLS 证书属 socket 层选项：必须进 socket_opts（ranch 只把该键的值
    %% 传给 ssl:listen；map 顶层的未知键会被 validate_transport_opts 拒绝）
    SocketOpts =
        maps:get(socket_opts, Base) ++
            [
                {cacertfile, PrivDir ++ config_ds:env(cacertfile)},
                {certfile, PrivDir ++ config_ds:env(certfile)},
                {keyfile, PrivDir ++ config_ds:env(keyfile)}
            ],
    cowboy:start_tls(
        imboy_listener_tls,
        Base#{socket_opts := SocketOpts},
        ProtoOpts
    ).

warm_cs_policy_values() ->
    case imboy_feature:compiled(customer_service) of
        true -> config_ds:warm_policy_values();
        false -> ok
    end.

-spec start_clear(map(), integer()) -> {ok, pid()} | {error, any()}.
start_clear(ProtoOpts, Port) ->
    cowboy:start_clear(
        imboy_listener,
        listener_socket_opts(Port),
        ProtoOpts
    ).

-spec listener_socket_opts(integer()) -> map().
listener_socket_opts(Port) ->
    %% R0/D4（H-A）：显式钉住 ranch 2.3 的隐式缺省值（max_connections 缺省
    %% 1024/conns_sup、num_conns_sups 缺省 = num_acceptors = 10，即 HTTP 阶段
    %% 预算 10,240/listener）——行为不变，仅让预算可见、可测、可断言。
    %% 注意：该预算只约束 HTTP 阶段（握手中的连接 + 普通 API 请求）；已升级
    %% 的 WS 被 cowboy 从 ranch 计数移除（cowboy_websocket:takeover/7 调
    %% ranch:remove_connection/1），由 ws_admission 应用层准入管控（D0/D1）。
    %% 键必须放 map 顶层：ranch normalize_opts/1 只把 list 形态当作
    %% socket_opts，ranch 级键混进 list 会被误传给 gen_tcp/ssl。
    #{
        socket_opts => base_socket_opts(Port),
        max_connections => 1024,
        num_conns_sups => 10
    }.

-spec base_socket_opts(integer()) -> list().
base_socket_opts(Port) ->
    case config_ds:env(listen_ip, undefined) of
        undefined ->
            [{port, Port}];
        Ip ->
            case inet:is_ip_address(Ip) of
                true -> [{ip, Ip}, {port, Port}];
                false -> erlang:error({invalid_config, listen_ip, Ip})
            end
    end.

%% @doc 校验 HTTP/HTTPS 监听器启动结果；失败即崩溃阻断 app 启动。
%% application master 会把崩溃转为 start/2 的 {error, {'EXIT', ...}}，
%% 让启动方（含 eunit 引导）明确看到监听器起不来，而不是静默无监听。
-spec ensure_listener_started({ok, pid()} | {error, term()}, term()) -> ok.
ensure_listener_started({ok, _ListenerPid}, _StartMode) ->
    ok;
ensure_listener_started({error, Reason}, StartMode) ->
    error_logger:error_report({imboy_listener_start_failed, start_mode, StartMode, reason, Reason}),
    erlang:error({listener_start_failed, StartMode, Reason}).

%% @doc 显式初始化 API throttle 限流规则
%% throttle 库通过 sys.config 的 {rates, [...]} 自动 setup，但在某些启动时序下
%% 可能在 Cowboy 中间件就绪前未完成初始化，导致 throttle:check/2 返回 rate_not_set。
%% 此处显式 setup 剩余规则作为保障。
%% 上限优先读取 {throttle, [{rates, [{Key, N, per_minute}, ...]}]} 应用配置，
%% 读不到时回落到硬编码默认值——本地/e2e 环境可通过 sys.local.config 放宽限流，
%% 否则管理后台一轮自动化测试（每页十余个请求）很容易打满限流被踢回登录页。
%% limiter-v1 L3（C.8）：passport_per_ip / api_per_ip 两只 IP scope 的权威
%% owner 是 login_attempt_ds（读 {imboy, limiter_ip_rates}），不再由本函数
%% setup；且若 {throttle, rates} 仍含它们（旧配置残留）→ 启动校验拒绝
%% ready（报迁移缺项），不允许旧 throttle worker 与新 owner 双权威混跑。
-spec init_throttle_rates() -> ok.
init_throttle_rates() ->
    ok = validate_limiter_ip_migration(),
    Rates = throttle_rates(),
    RateFor = fun(Key, Default, Period) ->
        case lists:keyfind(Key, 1, Rates) of
            {Key, N, Period} when is_integer(N), N > 0 -> N;
            _ -> Default
        end
    end,
    %% 每用户每分钟 API 调用上限（与 sys.config 保持一致）
    ok = throttle:setup(api_per_user, RateFor(api_per_user, 90000, per_minute), per_minute),
    %% 每用户每秒 API 突发上限（与 sys.config 保持一致）：与分钟桶串联，
    %% 挡住固定分钟窗口边界处的请求突刺（throttle 分钟桶是整点清零的固定窗口）
    BurstN = RateFor(api_per_user_burst, 9000, per_second),
    ok = throttle:setup(api_per_user_burst, BurstN, per_second),
    ok = throttle:setup(
        throttle_ws_second, RateFor(throttle_ws_second, 60, per_second), per_second
    ),
    ok = throttle:setup(
        throttle_ws_minute, RateFor(throttle_ws_minute, 300, per_minute), per_minute
    ),
    %% CSB-03：widget 接入面每 IP 每分钟限流（bootstrap/消息/SSE 共享；访客无
    %% UID 恒按 IP）。代码级缺省与 sys.config.example 同值，配置仅用于覆写。
    ok = throttle:setup(cs_widget_per_ip, RateFor(cs_widget_per_ip, 300, per_minute), per_minute),
    %% webrtc_* 信令独立高限额桶：ICE trickle 一次通话可发 8~20 条 candidate，
    %% 与普通消息共用额度可能丢弃 candidate 致公网通话间歇性失败
    ok = throttle:setup(webrtc_per_user, RateFor(webrtc_per_user, 1920, per_minute), per_minute),
    %% RT-P3-02（2026-08-27）：OTK claim 双层限流 scope 启动期兜底注册。
    %% 此前它们只存在于 sys.config——漏配即 rate_not_set 静默放行（scoped ERROR
    %% 日志是唯一信号），配置漂移会让 E2EE-062 抗耗尽门无声消失。给与
    %% sys.config.example 相同数值的代码级默认后，两个 scope 不可能未注册，
    %% 配置仅用于覆写速率。改动须同步 e2ee_throttle_scope_config_tests。
    ok = throttle:setup(olm_claim, RateFor(olm_claim, 60, per_minute), per_minute),
    ok = throttle:setup(olm_claim_target, RateFor(olm_claim_target, 120, per_minute), per_minute),
    %% P17（2026-12-06）：WS 业务消息限流 scope 启动期兜底注册（RT-P3-02 同款）。
    %% 此前只存在于 sys.config——演练/裁剪配置漏掉该键即 rate_not_set：
    %% v2 业务帧路径静默放行（限流失效），legacy text/protobuf 路径回
    %% service_unavailable 全拒。给与 sys.config.example 相同数值（1200/min）
    %% 的代码级默认后，scope 不可能未注册，配置仅用于覆写速率。
    %% 改动须同步 e2ee_throttle_scope_config_tests。
    ok = throttle:setup(msg_per_user, RateFor(msg_per_user, 1200, per_minute), per_minute),
    ok = throttle:setup(
        device_ack_per_user, RateFor(device_ack_per_user, 4800, per_minute), per_minute
    ),
    %% BE11 三桶（internal_read/write/sso）启动期装配：#119 把 internal 限流
    %% 改成「请求只检查现有 scope、缺桶不在请求中重建」，但 boot 半边漏落 —
    %% fresh 节点首请求即 rate_not_configured（503）且无自愈。配置在的桶
    %% 逐个注册；配置缺失的桶保持缺省不可用（请求路径照旧 fail-closed）。
    ok = enterprise_internal_rate:boot_install(),
    ok.

%% @doc limiter-v1 L3 装配校验（C.8 唯一装配）：{throttle, rates} 不得再含
%% passport_per_ip / api_per_ip —— 两只 HTTP IP scope 已迁至
%% {imboy, limiter_ip_rates}（owner login_attempt_ds）。旧配置仍含任一项即
%% 「旧 throttle worker + 新 owner」双权威混跑（重复装配不幂等、旧 reset
%% timer 清新额度，AC-14 缺陷形态），ERROR 日志报迁移缺项并以 error 拒绝
%% 启动（fail-fast 先例：validate_runtime_config 系列）。
%% 导出供测试直调（throttle_middleware_tests）。
-spec validate_limiter_ip_migration() -> ok.
validate_limiter_ip_migration() ->
    Rates = throttle_rates(),
    Stale = [
        S
     || S <- [passport_per_ip, api_per_ip], lists:keymember(S, 1, Rates)
    ],
    case Stale of
        [] ->
            ok;
        _ ->
            logger:error(
                "[imboy] limiter migration incomplete: {throttle, rates} still contains "
                "~p. These IP scopes are owned by login_attempt_ds via {imboy, "
                "limiter_ip_rates} since limiter-v1 L3 — remove them from throttle "
                "rates (old/new dual authority is not allowed).",
                [Stale]
            ),
            erlang:error({limiter_migration_incomplete, Stale})
    end.

%% @private Shared source of throttle rate overrides for startup and migration checks.
-spec throttle_rates() -> list().
throttle_rates() ->
    case application:get_env(throttle, rates) of
        {ok, Rates} when is_list(Rates) -> Rates;
        _ -> []
    end.

%% @doc BE-W01 A02：特性可选的企业密钥环 _FILE 装载守卫。
%% eb_keyring_file 随 enterprise_business 裁剪（ERLC_EXCLUDE）不参与
%% 未选中档编译；远程调用是运行期解析的——按 F-EB10-1 函数级 -ifdef
%% 保护（check_feature_prune_calls 门禁口径）：未选中档调用整条省略。
-spec maybe_load_keyring_env_file() -> ok.
-ifdef(IMBOY_FEATURE_ENTERPRISE_BUSINESS).
maybe_load_keyring_env_file() ->
    eb_keyring_file:load_env_file().
-else.
maybe_load_keyring_env_file() ->
    ok.
-endif.

%% 附件存储注册表启动校验（prod 2026-10-20 事故加固）：
%%   1. roots 为空 —— strict（生产）环境拒启：空 registry 意味着所有新上传
%%      被拒（503 upload_root_unavailable），该故障此前仅打日志、静默上线，
%%      直到用户上传失败才暴露。显式豁免：{imboy, attachment_registry_optional,
%%      true}（确无附件需求的部署）。dev/test 维持告警不阻断（F13 原义）。
%%   2. roots 非空但 garage 根 endpoint 与 {imboy, garage} 不一致 —— strict
%%      拒启：运行时冻结校验（attachment_storage snapshot）本就强制一致，
%%      不一致的 registry 等价于「历史附件全部 location_changed + 新上传
%%      选根失败」，必须在启动时暴露而非运行期逐请求失败。
%%   3. 校验通过时打印生效 registry 摘要（无凭据，可安全输出）：运维
%%      「一眼可见」最终生效的根/桶配置。
-spec validate_attachment_registry() -> ok.
validate_attachment_registry() ->
    Registry = attachment_storage:registry(),
    Roots = maps:get(roots, Registry, #{}),
    Strict = is_strict_env(runtime_env()),
    %% V3-20 退役：disk driver 已删除——任何显式 disk root 配置一律拒绝启动
    %% （不区分 strict/non-strict：disk 根在 S3-only 合同下永远不可执行）。
    DiskRoots = [Id || {Id, R} <- maps:to_list(Roots), maps:get(driver, R, <<>>) =:= <<"disk">>],
    case DiskRoots of
        [] -> ok;
        [_ | _] -> erlang:error({disk_driver_retired, DiskRoots})
    end,
    case map_size(Roots) =:= 0 of
        true ->
            Msg =
                "[imboy] attachment_storage_registry has no roots: every new upload "
                "will be rejected with 503 upload_root_unavailable. Register roots "
                "via IMBOY_ATTACHMENT_REGISTRY (JSON env var, survives releases) or "
                "sys.config (see config/sys.config.example) or set "
                "IMBOY_ATTACHMENT_REGISTRY_FROM_GARAGE=true for the single-Garage "
                "container deployment.",
            strict_or_warn(Strict, Msg, [], attachment_registry_empty);
        false ->
            ok = validate_registry_endpoint_consistency(Roots, Strict),
            ok = validate_registry_executable(Roots, Strict),
            log_registry_summary(Registry),
            ok
    end.

%% namespace_contract：alias 归 canonical、同一物理 locator 只有一个锁域、
%% driver 必须已实现。未证明分离的 registry 不能进入可执行状态（strict 拒启，
%% 非 strict 记录原因并让新上传按既有 fail-closed 路径拒绝）。
validate_registry_executable(_Roots, Strict) ->
    case attachment_storage:validate_registry() of
        ok ->
            ok;
        {error, empty_roots} ->
            ok;
        {error, Reason} ->
            strict_or_warn(
                Strict,
                "attachment_storage_registry is not executable (~p): a namespace/"
                "alias is declared twice, two roots share one physical locator, a "
                "root is incomplete or its driver is not implemented.",
                [Reason],
                {attachment_registry_not_executable, Reason}
            )
    end.

%% 显式豁免：确无附件需求的部署（attachment_registry_optional=true）空根可启动。
strict_or_warn(Strict, Msg, Args, Reason) ->
    Optional = application:get_env(imboy, attachment_registry_optional, false),
    strict_or_warn(Strict, Optional, Msg, Args, Reason).

strict_or_warn(true, true = _OptionalExplicit, Msg, Args, _Reason) ->
    logger:warning(
        "[imboy] optional attachment registry: " ++ Msg ++
            " (deployment "
            "explicitly opted out via attachment_registry_optional=true)",
        Args
    ),
    ok;
strict_or_warn(true, false, Msg, Args, Reason) ->
    logger:error("[imboy] " ++ Msg ++ " Refusing to start (strict env).", Args),
    erlang:error(Reason);
strict_or_warn(false, _Optional, Msg, Args, _Reason) ->
    logger:error("[imboy] " ++ Msg, Args),
    ok.

%% garage 根 endpoint 必须等于 {imboy, garage}.endpoint：与运行时
%% attachment_storage:snapshot 的冻结校验同口径（多 Garage 各自凭据的
%% 形态当前实现不支持，所有 garage 根共享全局 endpoint/凭据）。
validate_registry_endpoint_consistency(Roots, Strict) ->
    GarageEp = maps:get(endpoint, application:get_env(imboy, garage, #{}), undefined),
    Mismatched = [
        Id
     || {Id, R} <- maps:to_list(Roots),
        maps:get(driver, R, undefined) =:= <<"garage">>,
        maps:get(endpoint, R, undefined) =/= GarageEp
    ],
    case Mismatched of
        [] ->
            ok;
        _ ->
            strict_or_warn(
                Strict,
                "attachment_storage_registry garage roots ~p have endpoints that "
                "differ from {imboy, garage} endpoint (~p): historical attachments "
                "will fail with location_changed and new uploads cannot select a "
                "root. Registry and garage config must declare the same endpoint.",
                [Mismatched, GarageEp],
                {attachment_registry_endpoint_mismatch, Mismatched}
            )
    end.

log_registry_summary(Registry) ->
    Roots = maps:get(roots, Registry, #{}),
    RootLines = [
        {Id, maps:get(namespace, R, <<>>), maps:get(container, R, <<>>)}
     || {Id, R} <- maps:to_list(Roots)
    ],
    NS = maps:size(maps:get(upload_namespaces, Registry, #{})),
    logger:info(
        "[imboy] attachment_storage_registry active: version=~p roots=~p "
        "upload_namespaces=~p (env IMBOY_ATTACHMENT_REGISTRY > sys.config > "
        "FROM_GARAGE derive)",
        [maps:get(version, Registry, undefined), RootLines, NS]
    ).

-spec validate_runtime_config() -> ok.
validate_runtime_config() ->
    case is_strict_env(runtime_env()) of
        true ->
            %% 生产环境必须配置的敏感项
            %% LT-06：jwt_key / postgre_aes_key / adm_cookie_secret 三类核心
            %% secret 由 imboy_secret_policy 统一校验（存在 + 最小长度 + 两两互异）
            case imboy_secret_policy:validate_strict() of
                ok -> ok;
                {error, Reason} -> erlang:error(Reason)
            end,
            ok = ensure_required_secret(solidified_key),
            ok = ensure_required_secret(solidified_key_iv),
            ok = ensure_required_secret(password_salt),
            ok = ensure_required_file(login_rsa_pub_key_file),
            ok = ensure_required_file(login_rsa_priv_key_file),
            %% API 签名验证开关在生产环境必须显式开启
            ok = ensure_api_auth_switch_on(),
            %% 若启用了推送通知，则极光凭据不可为空
            ok = ensure_jpush_if_push_enabled(),
            %% 若启用了短信，则平台凭据不可为空
            ok = ensure_sms_if_enabled(),
            %% 验证数据库密码不是默认值（pg_conf + super_account 同步检查）
            ok = ensure_pg_password_not_default(),
            ok = ensure_super_account_password_not_default(),
            %% 外部支付网关未启用时，整段网关校验不适用 —— 端点已在 handler
            %% 层返回 ?ERR_FEATURE_DISABLED，不存在"零验签通道"可言。
            %% 此前无条件校验，导致没有真实商户凭据的部署方**根本装不起来**：
            %% sandbox 在 strict 环境 fail-fast，live 又缺凭据 fail-fast。
            ok = ensure_payment_gateway_config(),
            %% SEC-02（审计 #44）：商务版（product_profile=enterprise）强制
            %% 插件可信签名 —— 强制档位下没有有效可信公钥属于不完备部署
            %% （install 必然全部 no_trusted_keys 拒绝），启动即拒。
            %% community 默认宽松（lifecycle 默认关闭，不受影响）。
            ok = ensure_plugin_signature_config(),
            ok;
        false ->
            ok
    end.

%% @doc 强制签名档位（商务版 / 显式 plugin_signature_required=true）下，
%% 必须至少配置一个有效可信公钥，否则启动 fail-fast。
%% 判定与加载全部收敛在 imboy_plugin_signature（与 install 时同一套口径）。
-spec ensure_plugin_signature_config() -> ok.
ensure_plugin_signature_config() ->
    case imboy_plugin_signature:validate_config() of
        ok ->
            ok;
        {error, Reason} ->
            erlang:error({invalid_plugin_signature_config, Reason})
    end.

%% @doc 若开启了 push.enabled = true，则 jpush_app_key/jpush_master_secret 必须配置
-spec ensure_jpush_if_push_enabled() -> ok.
ensure_jpush_if_push_enabled() ->
    case config_ds:env([push, enabled], false) of
        true ->
            ok = ensure_required_secret(jpush_app_key),
            ok = ensure_required_secret(jpush_master_secret),
            ok;
        _ ->
            ok
    end.

%% @doc 若开启了 sms.switch = <<"on">>，则平台凭据必须配置
-spec ensure_sms_if_enabled() -> ok.
ensure_sms_if_enabled() ->
    case config_ds:env([sms, switch], <<"off">>) of
        <<"on">> ->
            Platform = config_ds:env([sms, platform], <<>>),
            ensure_sms_platform_credentials(Platform);
        _ ->
            ok
    end.

ensure_sms_platform_credentials(<<"yjsms">>) ->
    ok = ensure_required_secret(yjsms_account),
    ok = ensure_required_secret(yjsms_secret),
    ok = ensure_required_secret(yjsms_url);
ensure_sms_platform_credentials(<<"jsms">>) ->
    ok = ensure_required_secret(jpush_app_key),
    ok = ensure_required_secret(jpush_master_secret),
    ok = ensure_required_secret(jsms_temp_id),
    ok = ensure_required_secret(jsms_sign_id);
ensure_sms_platform_credentials(_) ->
    %% 未知平台或留空：sms.switch=on 的前提下视为配置错误
    erlang:error({missing_required_config, {sms, platform}}).

%% @doc 同步校验 super_account 密码不是常见弱密码
-spec ensure_super_account_password_not_default() -> ok.
ensure_super_account_password_not_default() ->
    case application:get_env(imboy, super_account) of
        {ok, #{password := Pwd}} ->
            BlockedPasswords = ["123456", "password", "abc54321", ""],
            case lists:member(Pwd, BlockedPasswords) of
                true ->
                    erlang:error(
                        {insecure_super_account_password,
                            "Production super_account password is too weak or is a known default"}
                    );
                false ->
                    ok
            end;
        _ ->
            ok
    end.

%% @doc 生产环境（is_strict_env）禁止 payment_mode = sandbox。
%%
%% payment_sign:sandbox_verify/3 无条件返回 {ok, #{}}，即完全跳过验签；而
%% /api/v1/payment/callback/:gateway 免 JWT。生产上一旦是 sandbox，任何人
%% POST 一条自造回调即可凭空充值。此前该值默认就是 sandbox，且没有任何
%% 启动期检查——"忘了改配置"与"被人套现"之间没有任何护栏。
%%
%% 本函数只在 validate_runtime_config/0 的 strict 分支被调用，
%% 因此 dev/local/test 仍可显式使用 sandbox，不影响开发与测试。
%% @doc 支付网关启用时才做网关相关的启动校验。
%%
%% 关闭（默认）时不校验，因为此时 wallet_handler / payment_callback_handler
%% 会把网关端点全部拒掉 —— 没有可被伪造的回调入口，原校验保护的东西不存在。
%% 启用时一字不改地沿用原有两条强约束。
-spec ensure_payment_gateway_config() -> ok.
ensure_payment_gateway_config() ->
    case payment_gateway:enabled() of
        false ->
            ok;
        true ->
            %% 生产环境禁止支付 sandbox 直通（sandbox_verify/3 不做任何验签）
            ok = ensure_payment_mode_safe(),
            %% live 支付模式必须配置至少一个网关的完整凭据
            ok = ensure_payment_live_credentials_if_live(),
            ok
    end.

-spec ensure_payment_mode_safe() -> ok.
ensure_payment_mode_safe() ->
    case application:get_env(imboy, payment_mode, live) of
        sandbox ->
            erlang:error(
                {insecure_payment_mode,
                    "payment_mode=sandbox is not allowed in a strict environment: "
                    "callback signature verification is bypassed entirely, which lets "
                    "anyone forge a payment callback. Set IMBOY_PAYMENT_MODE=live."}
            );
        _ ->
            ok
    end.

%% @doc live 支付模式下，至少一个网关必须配置完整凭据，否则 fail-fast。
%% sandbox 模式直通，无需检查，不影响开发和测试。
-spec ensure_payment_live_credentials_if_live() -> ok.
ensure_payment_live_credentials_if_live() ->
    case application:get_env(imboy, payment_mode, sandbox) of
        live ->
            AlipayOk = payment_gateway_has_credentials(alipay),
            WechatOk = payment_gateway_has_credentials(wechat),
            StripeOk = payment_gateway_has_credentials(stripe),
            case AlipayOk orelse WechatOk orelse StripeOk of
                true ->
                    ok;
                false ->
                    erlang:error(
                        {missing_required_config,
                            "IMBOY_PAYMENT_MODE=live but no payment gateway has complete credentials. "
                            "Configure at least one of: "
                            "IMBOY_ALIPAY_APP_ID+IMBOY_ALIPAY_PRIVATE_KEY+IMBOY_ALIPAY_PUBLIC_KEY, "
                            "IMBOY_WECHAT_MCH_ID+IMBOY_WECHAT_API_V3_KEY+IMBOY_WECHAT_PLATFORM_PUBLIC_KEY, "
                            "IMBOY_STRIPE_SECRET_KEY+IMBOY_STRIPE_WEBHOOK_SECRET"}
                    )
            end;
        _ ->
            ok
    end.

-spec payment_gateway_has_credentials(alipay | wechat | stripe) -> boolean().
payment_gateway_has_credentials(alipay) ->
    not is_blank_cfg(alipay_app_id) andalso
        not is_blank_cfg(alipay_private_key) andalso
        not is_blank_cfg(alipay_public_key);
payment_gateway_has_credentials(wechat) ->
    not is_blank_cfg(wechat_mch_id) andalso
        not is_blank_cfg(wechat_api_v3_key) andalso
        not is_blank_cfg(wechat_platform_public_key);
payment_gateway_has_credentials(stripe) ->
    not is_blank_cfg(stripe_secret_key) andalso
        not is_blank_cfg(stripe_webhook_secret).

-spec is_blank_cfg(atom()) -> boolean().
is_blank_cfg(Key) ->
    case application:get_env(imboy, Key, <<>>) of
        <<>> -> true;
        "" -> true;
        undefined -> true;
        _ -> false
    end.

%% @doc 生产环境要求 api_auth_switch 显式设置为 <<"on">>
-spec ensure_api_auth_switch_on() -> ok.
ensure_api_auth_switch_on() ->
    case config_ds:env(api_auth_switch, <<"off">>) of
        <<"on">> ->
            ok;
        _ ->
            erlang:error(
                {insecure_config,
                    "Production requires api_auth_switch = <<\"on\">>. "
                    "Set {api_auth_switch, <<\"on\">>} in sys.config or "
                    "export IMBOY_API_AUTH_SWITCH=on"}
            )
    end.

%% @doc 确保 solidified_key / solidified_key_iv 已就绪
%% 生产环境：validate_runtime_config 已 fail-fast，此处无需处理。
%% 非生产环境：未配置则基于节点名哈希派生稳定 dev key（重启不变，节点间不同）。
-spec ensure_solidified_keys() -> ok.
ensure_solidified_keys() ->
    case normalize_secret(config_ds:env(solidified_key, <<>>)) of
        <<>> ->
            Seed = erlang:phash2(node()),
            DevKey = base64:encode(crypto:hash(sha256, integer_to_binary(Seed))),
            DevIV = binary:part(DevKey, 0, 16),
            ok = application:set_env(imboy, solidified_key, DevKey),
            ok = application:set_env(imboy, solidified_key_iv, DevIV),
            logger:warning(
                "[imboy] solidified_key not set — generated node-local dev key. "
                "MUST set IMBOY_SOLIDIFIED_KEY in production."
            ),
            ok;
        _ ->
            %% key 已配置；若 iv 单独缺失也补全
            case normalize_secret(config_ds:env(solidified_key_iv, <<>>)) of
                <<>> ->
                    Seed = erlang:phash2(node()),
                    DevKey = base64:encode(crypto:hash(sha256, integer_to_binary(Seed))),
                    DevIV = binary:part(DevKey, 0, 16),
                    ok = application:set_env(imboy, solidified_key_iv, DevIV),
                    logger:warning("[imboy] solidified_key_iv not set — using derived dev iv."),
                    ok;
                _ ->
                    ok
            end
    end.

%% @doc 确保 jwt_key 已就绪
%% 生产环境：validate_runtime_config 已 fail-fast，此处无需处理。
%% 非生产环境：未配置则基于节点名哈希派生稳定 dev key（重启不变，节点间不同），
%% 与 ensure_solidified_keys 同模式。空串占位（sys.runtime.config）也视为未配置。
-spec ensure_jwt_key() -> ok.
ensure_jwt_key() ->
    case normalize_secret(config_ds:env(jwt_key, <<>>)) of
        <<>> ->
            Seed = erlang:phash2(node()),
            DevKey = base64:encode(crypto:hash(sha256, integer_to_binary(Seed))),
            ok = application:set_env(imboy, jwt_key, DevKey),
            logger:warning(
                "[imboy] jwt_key not set — generated node-local dev key. "
                "MUST set IMBOY_JWT_KEY in production."
            ),
            ok;
        _ ->
            ok
    end.

%% @doc 确保 password_salt 已就绪
%% 生产环境：validate_runtime_config 已 fail-fast。非生产环境空串时派生稳定 dev salt
%% （MD5 回退路径用；新格式 HMAC-SHA512 每条记录独立盐不受影响）。
-spec ensure_password_salt() -> ok.
ensure_password_salt() ->
    case normalize_secret(config_ds:env(password_salt, <<>>)) of
        <<>> ->
            Seed = erlang:phash2(node()),
            DevSalt = base64:encode(crypto:hash(sha256, integer_to_binary(Seed))),
            ok = application:set_env(imboy, password_salt, DevSalt),
            logger:warning(
                "[imboy] password_salt not set — generated node-local dev salt. "
                "MUST set IMBOY_PASSWORD_SALT in production."
            ),
            ok;
        _ ->
            ok
    end.

%% @doc 确保 postgre_aes_key 已就绪
%% 生产环境：validate_runtime_config 已 fail-fast。非生产环境空串时派生稳定
%% dev key（精确 32 字节，满足 elib_hasher:aes_key/0 的长度校验；PG encrypt/decrypt
%% 的 AES-256 要求 32 字节 key）。用 raw SHA256 bytes 而非 base64（后者 44 字节）。
%% 注意：已有 aes_cbc_ 前缀的加密 config 数据用旧 key 加密，换 key 后解密会返回
%% 默认值——非生产环境可接受（config_ds:get/2 有 Default 兜底）。
-spec ensure_postgre_aes_key() -> ok.
ensure_postgre_aes_key() ->
    case normalize_secret(config_ds:env(postgre_aes_key, <<>>)) of
        <<>> ->
            Seed = erlang:phash2(node()),
            DevKey = crypto:hash(sha256, integer_to_binary(Seed)),
            ok = application:set_env(imboy, postgre_aes_key, DevKey),
            logger:warning(
                "[imboy] postgre_aes_key not set — generated node-local dev key. "
                "MUST set IMBOY_POSTGRE_AES_KEY in production."
            ),
            ok;
        _ ->
            ok
    end.

%% @doc 确保生产环境数据库密码不是常见弱密码
-spec ensure_pg_password_not_default() -> ok.
ensure_pg_password_not_default() ->
    case application:get_env(imboy, pg_conf) of
        {ok, #{start_mfa := {_, _, [#{password := Pwd}]}}} ->
            BlockedPasswords = ["123456", "password", "abc54321", ""],
            case lists:member(Pwd, BlockedPasswords) of
                true ->
                    erlang:error(
                        {insecure_pg_password,
                            "Production database password is too weak or is a known default"}
                    );
                false ->
                    ok
            end;
        _ ->
            ok
    end.

%% @doc 确保 RSA 公私钥已就绪（PEM 二进制写入 application env）
%% 生产环境：配置文件路径，启动时读取；validate_runtime_config 已 fail-fast
%% 非生产环境：未配置则使用/生成 priv/dev_keys/login_rsa_{pub,priv}.pem
%%   - 首次启动自动生成并落盘；后续启动复用，保证客户端缓存的公钥有效
%%   - 仅 `make rel` 重建 release 时会丢失（release 目录整体重建）
%%   - 需要跨 release 稳定：显式配置 login_rsa_*_key_file 指向 release 外路径
-spec ensure_rsa_keys() -> ok.
ensure_rsa_keys() ->
    PubFile = normalize_secret(config_ds:env(login_rsa_pub_key_file, "")),
    PrivFile = normalize_secret(config_ds:env(login_rsa_priv_key_file, "")),
    case {PubFile, PrivFile} of
        {<<>>, _} ->
            %% 未配置文件路径 → 走 dev_keys 持久化默认路径
            {PubPem, PrivPem} = ensure_dev_rsa_keypair(),
            ok = application:set_env(imboy, login_rsa_pub_key, PubPem),
            ok = application:set_env(imboy, login_rsa_priv_key, PrivPem),
            %% jverification 共用 login 私钥（开发环境）
            ok = application:set_env(imboy, jverification_rsa_priv_key, PrivPem);
        {PubF, PrivF} ->
            {ok, PubPem} = file:read_file(binary_to_list(PubF)),
            {ok, PrivPem} = file:read_file(binary_to_list(PrivF)),
            ok = application:set_env(imboy, login_rsa_pub_key, PubPem),
            ok = application:set_env(imboy, login_rsa_priv_key, PrivPem),
            ok = application:set_env(
                imboy, jverification_rsa_priv_key, resolve_jverification_priv_key(PrivPem)
            )
    end,
    ok.

%% @doc 解析极光认证（一键登录）私钥 —— 可选能力，绝不阻断启动。
%% - 未配置（空）      → 复用 login 私钥
%% - 已配置且可读      → 使用独立私钥
%% - 已配置但不可读    → 告警 + 回退 login 私钥
%% N-5：旧实现对该键做裸 `{ok,P}=file:read_file`，当配置 login_rsa_*_key_file 后
%% 仍残留 jverification 默认路径（如 /etc/imboy/keys/login_rsa_priv.pem）时，
%% 文件缺失即 badmatch 拖垮**整个节点**；而该私钥仅被
%% imboy_sms:decrypt_jverification_phone/1 使用，运行期本就有 try/catch 降级，
%% 不应在 boot 期拿到生杀权。
-spec resolve_jverification_priv_key(binary()) -> binary().
resolve_jverification_priv_key(LoginPrivPem) ->
    case normalize_secret(config_ds:env(jverification_rsa_priv_key_file, "")) of
        <<>> ->
            LoginPrivPem;
        JvF ->
            case file:read_file(binary_to_list(JvF)) of
                {ok, Pem} ->
                    Pem;
                {error, Reason} ->
                    logger:warning(
                        "[imboy] jverification_rsa_priv_key_file=~ts unreadable (~p) — "
                        "falling back to login private key. Mount the file, set "
                        "IMBOY_JVERIFICATION_RSA_PRIV_KEY_FILE, or blank the key.",
                        [JvF, Reason]
                    ),
                    LoginPrivPem
            end
    end.

%% @doc 支付宝密钥支持文件路径形态（与 login_rsa_*_key_file 同思路）
%% alipay_private_key/alipay_public_key 的值以 <<"/">> 开头时视为 PEM 文件路径，
%% 启动时读取文件内容回填 application env；PEM 内联值（-----BEGIN 开头）不受影响。
%% 业务代码（payment_alipay_gateway / payment_sign / passport_logic）始终读 env 内容，
%% 无需感知配置形态。
-spec ensure_alipay_keys() -> ok.
ensure_alipay_keys() ->
    case payment_gateway:enabled() of
        false ->
            %% 社区版关闭外部支付网关时，默认模板中的支付证书路径不应成为
            %% 启动依赖；相关端点已在 handler 层拒绝。
            ok;
        true ->
            ok = resolve_secret_file(alipay_private_key),
            ok = resolve_secret_file(alipay_public_key)
    end.

-spec resolve_secret_file(atom()) -> ok.
resolve_secret_file(Key) ->
    case normalize_secret(config_ds:env(Key, <<>>)) of
        <<"/", _/binary>> = Path ->
            {ok, Pem} = file:read_file(binary_to_list(Path)),
            ok = application:set_env(imboy, Key, Pem);
        _ ->
            ok
    end.

%% @doc dev/local 环境 RSA 密钥对持久化逻辑
%% 优先读取 priv/dev_keys/login_rsa_{pub,priv}.pem
%% 若缺失则生成并落盘，保证重启后客户端缓存的公钥继续可用
-spec ensure_dev_rsa_keypair() -> {binary(), binary()}.
ensure_dev_rsa_keypair() ->
    PrivDir = priv_dir(),
    DevDir = filename:join(PrivDir, "dev_keys"),
    PubPath = filename:join(DevDir, "login_rsa_pub.pem"),
    PrivPath = filename:join(DevDir, "login_rsa_priv.pem"),
    case {file:read_file(PubPath), file:read_file(PrivPath)} of
        {{ok, PubPem}, {ok, PrivPem}} ->
            %% Reject old PKCS#1 (BEGIN RSA PUBLIC KEY) keys — Web Crypto API needs PKCS#8.
            case binary:match(PubPem, <<"-----BEGIN PUBLIC KEY-----">>) of
                nomatch ->
                    logger:warning(
                        "[imboy] dev_keys: old PKCS#1 public key detected, regenerating."
                    ),
                    regen_dev_rsa_keypair(DevDir, PubPath, PrivPath);
                _ ->
                    {PubPem, PrivPem}
            end;
        _ ->
            regen_dev_rsa_keypair(DevDir, PubPath, PrivPath)
    end.

-spec regen_dev_rsa_keypair(string(), string(), string()) -> {binary(), binary()}.
regen_dev_rsa_keypair(DevDir, PubPath, PrivPath) ->
    ok = filelib:ensure_dir(filename:join(DevDir, ".keep")),
    {PubPem, PrivPem} = generate_rsa_keypair(),
    ok = file:write_file(PubPath, PubPem),
    ok = file:write_file(PrivPath, PrivPem),
    logger:warning(
        "[imboy] login_rsa_*_key_file not configured — "
        "generated stable dev RSA-2048 keypair (SubjectPublicKeyInfo) at ~ts. "
        "Set IMBOY_LOGIN_RSA_PUB_KEY_FILE / IMBOY_LOGIN_RSA_PRIV_KEY_FILE "
        "in production (fail-fast rejects blank values).",
        [DevDir]
    ),
    {PubPem, PrivPem}.

%% @doc 生成 RSA-2048 密钥对，返回 {PubPem, PrivPem}
-spec generate_rsa_keypair() -> {binary(), binary()}.
generate_rsa_keypair() ->
    PrivKey = public_key:generate_key({rsa, 2048, 65537}),
    #'RSAPrivateKey'{modulus = Mod, publicExponent = Exp} = PrivKey,
    PubKey = #'RSAPublicKey'{modulus = Mod, publicExponent = Exp},
    PrivPem = public_key:pem_encode([public_key:pem_entry_encode('RSAPrivateKey', PrivKey)]),
    %% Use SubjectPublicKeyInfo (BEGIN PUBLIC KEY) for Web Crypto API 'spki' format compatibility.
    %% PKCS#1 (BEGIN RSA PUBLIC KEY) is NOT accepted by subtle.importKey('spki', ...).
    PubPem = public_key:pem_encode([public_key:pem_entry_encode('SubjectPublicKeyInfo', PubKey)]),
    {PubPem, PrivPem}.

%% @doc 生产环境：确保指定的文件路径配置项非空
-spec ensure_required_file(atom()) -> ok.
ensure_required_file(Key) ->
    case normalize_secret(config_ds:env(Key, "")) of
        <<>> ->
            erlang:error({missing_required_config, Key});
        _ ->
            ok
    end.

-spec ensure_required_secret(atom()) -> ok.
ensure_required_secret(Key) ->
    case normalize_secret(config_ds:env(Key, <<>>)) of
        <<>> ->
            erlang:error({missing_required_config, Key});
        _ ->
            ok
    end.

-spec runtime_env() -> binary().
runtime_env() ->
    %% 薄封装到 imboy_env:current/0，保留旧名以避免外部调用方破坏
    imboy_env:current().

-spec is_strict_env(binary()) -> boolean().
%% 默认严格：仅显式的 dev/local/test 宽松；空或未知 env 一律按生产严格对待，
%% 与 current/0 的文档约定一致，避免漏设环境标识时静默跳过 fail-fast 校验。
is_strict_env(Env) ->
    not lists:member(Env, [<<"dev">>, <<"local">>, <<"test">>]).

-spec normalize_secret(term()) -> binary().
normalize_secret(undefined) ->
    <<>>;
normalize_secret(false) ->
    <<>>;
normalize_secret(Value) when is_binary(Value) ->
    Value;
normalize_secret(Value) when is_list(Value) ->
    %% sys.config 中的密钥按 UTF-8 字符串配置；非法 chardata 走 latin1 字节兜底
    %% （与 ec_cnv:to_binary 同语义，坏配置在 iolist_to_binary 处 fail-fast）
    case unicode:characters_to_binary(Value) of
        Bin when is_binary(Bin) -> Bin;
        {error, _, _} -> erlang:iolist_to_binary(Value);
        {incomplete, _, _} -> erlang:iolist_to_binary(Value)
    end;
normalize_secret(Value) when is_atom(Value) ->
    atom_to_binary(Value, utf8);
normalize_secret(Value) ->
    ec_cnv:to_binary(Value).

-spec ensure_tool_path() -> ok.
ensure_tool_path() ->
    case os:type() of
        {unix, darwin} ->
            CurrentPath = os:getenv("PATH", ""),
            NewPath = "/opt/homebrew/bin:/usr/local/bin:" ++ CurrentPath,
            os:putenv("PATH", NewPath);
        _ ->
            ok
    end,
    ok.
