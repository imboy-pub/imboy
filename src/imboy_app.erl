-module(imboy_app).
-behaviour(application).

-export([start/2]).
-export([prep_stop/1, stop/1, accepting_requests/0, readiness/0]).
-export([maybe_migrate/0, start_journal/0]).

%% 导出供守护测试直调（e2ee_throttle_scope_config_tests：RT-P3-02 兜底注册）
-export([init_throttle_rates/0]).
%% 导出供启动装配校验测试直调（throttle_middleware_tests：C.8 旧配置拒绝 ready）
-export([validate_limiter_ip_migration/0]).
%% 导出供测试直调（registry 启动校验：strict 拒启/豁免/一致性）。
-export([validate_attachment_registry/0]).
%% 导出供纯 HTTP 链套件复刻启动语义（enterprise_mobile_bootstrap_http_tests
%% 等不起 imboy app 的 marker DB 套件需显式准备 RSA env）；幂等，纯 env/文件操作。
%% F 拆分（2026-12-16）：实现在 imboy_secret_policy:ensure_rsa_keys/0。

-ifdef(TEST).
-export([start_clear/2, start_tls/2, start_runtime/2, validate_journal_runtime_config/0]).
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
    ok = imboy_secret_policy:ensure_tool_path(),
    %% prime IMBOYENV 缓存：所有运行时模块统一走 imboy_env:current/0
    _ = imboy_env:current(),
    ok = imboy_boot_config:validate_runtime_config(),
    %% T02：drain 预算非法（负数/非整数/超上界）必须启动即拒——带非法停机
    %% 预算进入运行态，会在下次停机时才爆炸（prep_stop 崩溃），故障被推迟
    %% 到最不适合排查的时刻。
    ok = imboy_boot_config:validate_drain_config(),
    %% R0（P1-1/D1）：WS 准入预算非法值拒启（不静默回退为无限制），
    %% validate_drain_config 同款 fail-fast 语义
    ok = ws_admission:validate_config(),
    ok = imboy_boot_config:validate_probe_budgets(),
    ok = validate_attachment_registry(),
    %% OTP 28 原生 json 在启动期一次性校验术语映射；请求期从
    %% persistent_term 只读，业务权限、路由和状态机不依赖这些展示词。
    ok = product_terminology:init(),
    ok = imboy_secret_policy:ensure_solidified_keys(),
    ok = imboy_secret_policy:ensure_jwt_key(),
    ok = imboy_secret_policy:ensure_password_salt(),
    ok = imboy_secret_policy:ensure_postgre_aes_key(),
    %% LT-06：为仍缺失的三类核心 secret 派生 node-local dev 值
    %% （strict profile 已在上面 fail-fast，不会走到这里；实际仅补 adm_cookie_secret）
    ok = imboy_secret_policy:ensure_dev_defaults(),
    ok = imboy_secret_policy:ensure_rsa_keys(),
    ok = imboy_secret_policy:ensure_alipay_keys(),
    %% PG30-V5 A4：rekey-txn 只读启动守卫，须先于 maybe_migrate（拒启时不先改动 schema）。
    ok = imboy_journal_rekey_guard:guard(),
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
            %% schema 继续服务会把故障推迟到更难排查的运行期。PG 此刻不可达由
            %% imboy_migrate 降级为后台延迟重试（W-1 停库冷启动）。
            ok = imboy_migrate:migrate_or_defer(fun imboy_migrate:migrate/0);
        false ->
            logger:warning(
                "[imboy_app] automatic migrations disabled; waiting for explicit db migrate"
            ),
            ok;
        Other ->
            erlang:error({invalid_config, auto_migrate, Other})
    end.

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
    ok = imboy_boot_config:validate_drain_config(),
    ok = imboy_boot_config:validate_probe_budgets(),
    Timeout = application:get_env(imboy, drain_timeout_ms, 5000),
    ok = wait_for_connections(Names, erlang:monotonic_time(millisecond) + Timeout),
    ok = stop(State),
    State.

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
%% F 拆分（2026-12-16）：实现在 imboy_secret_policy:priv_dir/0。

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
    PrivDir = imboy_secret_policy:priv_dir(),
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
%% 启动（fail-fast 先例：imboy_boot_config:validate_runtime_config 系列）。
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

%% BE-W01 A02：特性可选的企业密钥环 _FILE 装载守卫（留在本模块：铁律5 禁止
%% Core→Feature 反向依赖，-ifdef 引用 eb_keyring_file 不能下沉 src/lib）。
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
    Strict = imboy_secret_policy:is_strict_env(imboy_secret_policy:runtime_env()),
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
