-module(imboy_rate_limit).
-moduledoc "节点内限流门面：启动期装配，业务请求不创建或重置 scope。".

-export([init/0, configured_rates/0, check/2, check_all/2, retry_after_seconds/1]).
%% imboy_app:start/2 启动链调用（C 步拆分，2026-12-16）。
-export([init_throttle_rates/0, apply_api_user_override/1]).
-export([validate_limiter_ip_migration/0]).
-export([maybe_activate_limiter/0]).

%% Called after IMBOY_* overrides, before listeners are made ready.
%% login_attempt_ds remains the sole owner of the three IP/auth scopes.
init() ->
    Rates = configured_rates(),
    ok = throttle:validate_rates(Rates),
    lists:foreach(
        fun({Scope, Limit, Period}) ->
            ok = install(Scope, Limit, Period)
        end,
        Rates
    ),
    %% Missing internal-API configuration keeps that capability unavailable.
    %% BE11 三桶的启动装配在本模块 init_throttle_rates/0（真 boot 路径，
    %% 调 enterprise_internal_rate:boot_install/0）；本函数当前无 boot 调用方，
    %% 校验语义保留供测试直调。
    case enterprise_internal_rate:ensure_configured() of
        ok -> ok;
        {error, {bucket_missing, _}} -> ok
    end.

configured_rates() ->
    Rates = application:get_env(throttle, rates, []),
    ok = throttle:validate_rates(Rates),
    Forbidden = [passport_per_ip, api_per_ip, oidc_request],
    case [S || {S, _, _} <- Rates, lists:member(S, Forbidden)] of
        [] -> ok;
        Conflicts -> error({duplicate_limiter_owner, Conflicts})
    end,
    %% Existing code-level defaults; configured values keep precedence.
    %% 2026-12-13 PG30（属主指令）API/WS/msg 限流整体放宽约 2x；
    %% cs_widget_per_ip 代码缺省与 sys.config.example 的 300 收敛同值。
    %% 配置优先级不变：{throttle, rates} 仍可覆写。
    Defaults = [
        {throttle_ws_second, 60, per_second},
        {throttle_ws_minute, 300, per_minute},
        {api_per_user, 90000, per_minute},
        {api_per_user_burst, 9000, per_second},
        {cs_widget_per_ip, 300, per_minute},
        {webrtc_per_user, 1920, per_minute},
        %% P17（2026-12-06）：WS 业务消息桶兜底（RT-P3-02 同款）——漏配即
        %% rate_not_set，v2 路径静默放行/legacy 路径 503 全拒；与
        %% sys.config.example 同值，配置仅用于覆写。
        {msg_per_user, 1200, per_minute},
        {device_ack_per_user, 4800, per_minute},
        {olm_claim, 60, per_minute},
        {olm_claim_target, 120, per_minute}
    ],
    Rates ++ [R || R = {Scope, _, _} <- Defaults, not lists:keymember(Scope, 1, Rates)].

install(Scope, Limit, Period) ->
    case throttle:setup(Scope, Limit, Period) of
        ok -> ok;
        {error, {configuration_mismatch, Scope}} -> throttle:configure(Scope, Limit, Period);
        Error -> error({throttle_initialization_failed, Scope, Error})
    end.

%% Keep the dependency's successful result shape; infrastructure failure has
%% its own result and must never be mistaken for quota exhaustion or success.
%% WS 信令/收据路径以带标签元组描述 scope（{webrtc_per_user, <<>>}、
%% {device_ack_per_user, Id} 等，见 websocket_handler:ws_throttle_scope/1），
%% 但 throttle 库以 scope 项本身（boot 期 setup 的 atom）注册与查表——
%% 元组不拆包即恒 rate_not_set：786e2e674 之后所有 WS 业务文本帧
%% （含 webrtc_* 信令与 C2C 文本）都被误判为 unavailable → 503
%% service_unavailable。这里在门面统一拆标签，语义与配置表对齐。
check({Scope, _Tag}, Key) when is_atom(Scope) ->
    check(Scope, Key);
check(Scope, Key) ->
    try throttle:check(Scope, Key) of
        {ok, Remaining, RetryAfter} when
            is_integer(Remaining),
            Remaining >= 0,
            is_integer(RetryAfter)
        ->
            {ok, Remaining, max(0, RetryAfter)};
        {limit_exceeded, Remaining, RetryAfter} when
            is_integer(Remaining),
            Remaining >= 0,
            is_integer(RetryAfter)
        ->
            {limit_exceeded, Remaining, max(0, RetryAfter)};
        _ ->
            {error, unavailable}
    catch
        _:_ -> {error, unavailable}
    end.

check_all(refreshtoken, Key) ->
    check_all([refreshtoken_second, refreshtoken_minute], Key);
check_all(throttle_ws, Key) ->
    check_all([throttle_ws_second, throttle_ws_minute], Key);
check_all([], _Key) ->
    {ok, 0, 0};
check_all([Scope | Rest], Key) ->
    case check(Scope, Key) of
        {ok, _, _} = Allowed ->
            case Rest of
                [] -> Allowed;
                _ -> check_all(Rest, Key)
            end;
        Rejected ->
            Rejected
    end.

retry_after_seconds(Ms) when is_integer(Ms) -> max(1, (max(0, Ms) + 999) div 1000).

%% ===================================================================
%% Boot 期装配（imboy_app 拆出）
%% ===================================================================

%% 缺配置时默认空态批准：限流器未激活会让认证链路 fail-closed 全量 503，
%% 缺一个可选键不得拖垮登录。显式 false 仅供受控关闭/切换演练；非法值 fail-fast。
maybe_activate_limiter() ->
    case application:get_env(imboy, limiter_allow_empty_start, true) of
        true ->
            case whereis(login_attempt_ds) of
                Owner when is_pid(Owner) -> login_attempt_ds:activate_empty(Owner);
                _ -> {error, unavailable}
            end;
        false ->
            ok;
        Other ->
            erlang:error({invalid_config, limiter_allow_empty_start, Other})
    end.

%% The throttle dependency starts before imboy, so its active scope may still
%% hold the sys.config rate. Only an explicit environment override uses this
%% path; configure/3 preserves the current window and consumed quota.
-spec apply_api_user_override(pos_integer()) -> ok.
apply_api_user_override(Limit) when is_integer(Limit), Limit > 0 ->
    Rates = application:get_env(throttle, rates, []),
    ok = throttle:validate_rates(Rates),
    ok =
        case [R || R = {api_per_user, _, _} <- Rates] of
            [] -> ok;
            [{api_per_user, _, per_minute}] -> ok;
            _ -> erlang:error({invalid_config, api_per_user_period})
        end,
    ok =
        case throttle:configuration(api_per_user) of
            rate_not_set ->
                ok;
            {ok, Limit, 60000, _} ->
                ok;
            {ok, _Other, 60000, _} ->
                throttle:configure(api_per_user, Limit, per_minute);
            {ok, _, _, _} ->
                erlang:error({invalid_config, api_per_user_period})
        end,
    Updated = lists:keystore(api_per_user, 1, Rates, {api_per_user, Limit, per_minute}),
    application:set_env(throttle, rates, Updated).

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
