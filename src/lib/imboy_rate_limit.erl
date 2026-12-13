-module(imboy_rate_limit).
-moduledoc "节点内限流门面：启动期装配，业务请求不创建或重置 scope。".

-export([init/0, configured_rates/0, check/2, check_all/2, retry_after_seconds/1]).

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
    %% BE11 三桶的启动装配在 imboy_app:init_throttle_rates/0（真 boot 路径，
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
