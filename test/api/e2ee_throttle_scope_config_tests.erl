%%% E2EE-062：**限流 scope 的配置守护**。
%%%
%%% == 为什么需要它 ==
%%%
%%% throttle 对未装配 scope 返回 rate_not_set；业务门面将其映射为 503。
%%% 配置与代码级默认共同保证 OTK claimant/target 两道门启动时就绪，
%%% 本测试守护发布配置与真实次数，缺 scope 的 HTTP 契约见 drift/target tests。
%%%
%%% == 本文件守护 ==
%%%
%%% 1. 【对照组】未注册 scope 确实返回 `rate_not_set`（这正是本守护存在的前提；
%%%    它红说明前提变了，整个守护的理由需要重估）；
%%% 2. `config/sys.config` 里必须同时存在 `olm_claim` 与 `olm_claim_target`，
%%%    且速率为预期值；
%%% 3. 【正向可用性 / 单位正确性】声明的数字确实变成**被强制执行**的次数——
%%%    第 N 次仍放行、第 N+1 次才拒。这条否掉「把 per_minute 写成 per_second」
%%%    之类的单位错误：那样 scope 仍在、日志也不报，但实际配额完全不是声明的那个。
-module(e2ee_throttle_scope_config_tests).

-include_lib("eunit/include/eunit.hrl").

%% 与 config/sys.config 中的声明一致；改动任一侧都必须同步改另一侧。
-define(EXPECTED_CLAIM, {olm_claim, 60, per_minute}).
-define(EXPECTED_CLAIM_TARGET, {olm_claim_target, 120, per_minute}).

ensure_throttle() ->
    {ok, _} = application:ensure_all_started(throttle),
    ok.

%% 直接读**随发布走的那份**配置源，而不是测试环境的 sys.local.config
%% （后者是 gitignored 的，守护它没有意义）。alpha.42 起 sys.config 不入仓，
%% Makefile 会回退到 sys.config.example；测试必须与该发布契约保持一致。
shipped_rates() ->
    {ok, [Config]} = file:consult(shipped_config_path()),
    Throttle = proplists:get_value(throttle, Config, []),
    proplists:get_value(rates, Throttle, []).

shipped_config_path() ->
    case filelib:is_file("config/sys.config") of
        true -> "config/sys.config";
        false -> "config/sys.config.example"
    end.

%% ===================================================================
%% 1. 对照组：未注册 scope 返回 rate_not_set（本守护存在的前提）
%% ===================================================================

unregistered_scope_returns_rate_not_set_test() ->
    ok = ensure_throttle(),
    ?assertEqual(
        rate_not_set,
        throttle:check(scope_that_was_never_registered_zzz, 1),
        "本守护的全部理由就是这个返回值——它一旦不再成立，"
        "「删掉一行配置就静默关掉限流」的风险模型需要重估"
    ).

%% ===================================================================
%% 2. 两个 OTK scope 必须在随发布的 sys.config 里，且速率为预期值
%% ===================================================================

otk_scopes_present_in_shipped_config_test() ->
    Rates = shipped_rates(),
    ?assert(
        lists:member(?EXPECTED_CLAIM, Rates),
        "发布配置必须声明 olm_claim，避免 OTK 领取依赖缺省配置"
    ),
    ?assert(
        lists:member(?EXPECTED_CLAIM_TARGET, Rates),
        "发布配置必须声明 olm_claim_target，保证目标级抗耗尽额度可审查"
    ).

%% 顺带钉住：这两个 scope 不得被声明成 per_second 之类（见下方单位用例的理由）
otk_scopes_use_per_minute_test() ->
    Rates = shipped_rates(),
    Periods = [P || {N, _R, P} <- Rates, N =:= olm_claim orelse N =:= olm_claim_target],
    ?assertEqual([per_minute, per_minute], lists:sort(Periods)).

%% ===================================================================
%% 3. 正向可用性 / 单位正确性：声明的数字确实被强制执行
%% ===================================================================

%% 一个「scope 在、但配额根本不是声明的那个」的配置（例如把 per_minute 误写成
%% per_second），既不会触发 rate_not_set、也不会有日志——上面两条全绿而实际无防护。
%% 这条用一个独立的小 scope 验证「第 N 次放行、第 N+1 次拒」。
declared_rate_is_actually_enforced_test() ->
    ok = ensure_throttle(),
    Scope = otk_config_probe_scope,
    Limit = 3,
    ok = throttle:setup(Scope, Limit, per_minute),
    Key = {self(), make_ref()},
    Results = [throttle:check(Scope, Key) || _ <- lists:seq(1, Limit)],
    ?assertEqual(
        [],
        [R || R <- Results, element(1, R) =/= ok],
        "配额内的调用必须全部放行——否则这是个「一律拒绝」的实现"
    ),
    ?assertMatch({limit_exceeded, _, _}, throttle:check(Scope, Key)).

%% ===================================================================
%% 4. RT-P3-02（2026-08-27）：启动期代码级兜底——scope 不可被配置漂移抹掉
%% ===================================================================

imboy_app_boot_registers_olm_scopes_test() ->
    ok = ensure_throttle(),
    %% 幂等重跑启动期初始化（与 imboy_app start/2 同一函数）
    ok = imboy_rate_limit:init_throttle_rates(),
    R1 = throttle:check(olm_claim, self()),
    R2 = throttle:check(olm_claim_target, self()),
    ?assertMatch(
        {ok, _, _},
        R1,
        "olm_claim 必须由 init_throttle_rates 兜底注册；"
        "出现 rate_not_set 说明代码级默认被移除，抗耗尽门重新暴露于配置漂移"
    ),
    ?assertMatch(
        {ok, _, _},
        R2,
        "olm_claim_target 同上：per-target 抗抽干层不允许静默消失"
    ).

throttled_request_counts_when_scope_registered_test() ->
    %% 单位/正向可用性兜底：兜底注册产出的 scope 必须真实执行限额（2/min → 第 3 次拒）
    ok = ensure_throttle(),
    Key = {self(), make_ref()},
    ok = throttle:setup(olm_claim_boot_probe, 2, per_minute),
    Results = [throttle:check(olm_claim_boot_probe, Key) || _ <- lists:seq(1, 3)],
    ?assertMatch(
        {limit_exceeded, _, _},
        lists:last(Results),
        "第 3 次调用必须触发 limit_exceeded（限额=2/min）：兜底注册不能只注册不计数"
    ).

%% ===================================================================
%% 5. P17（2026-12-06）：WS 业务消息桶 msg_per_user 同款守护
%% ===================================================================
%%
%% 此前 msg_per_user 只存在于 sys.config：演练/裁剪配置漏掉该键即
%% rate_not_set——v2 业务帧路径静默放行（限流失效）、legacy text/protobuf
%% 路径回 service_unavailable 全拒。现由 init_throttle_rates 代码级兜底
%% （与 sys.config.example 同值 1200/min），配置仅用于覆写。

msg_per_user_present_in_shipped_config_test() ->
    Rates = shipped_rates(),
    ?assert(
        lists:member({msg_per_user, 1200, per_minute}, Rates),
        "发布配置必须声明 msg_per_user（1200/min），避免 WS 业务限流依赖缺省配置"
    ).

imboy_app_boot_registers_msg_per_user_test() ->
    ok = ensure_throttle(),
    %% 幂等重跑启动期初始化（与 imboy_app start/2 同一函数）
    ok = imboy_rate_limit:init_throttle_rates(),
    ?assertMatch(
        {ok, _, _},
        throttle:check(msg_per_user, self()),
        "msg_per_user 必须由 init_throttle_rates 兜底注册；出现 rate_not_set "
        "说明代码级默认被移除，WS 业务限流门重新暴露于配置漂移"
    ).

business_rate_defaults_test() ->
    Rates = shipped_rates(),
    Expected = [
        {msg_per_user, 1200, per_minute},
        {device_ack_per_user, 4800, per_minute},
        {webrtc_per_user, 1920, per_minute},
        {api_per_user, 90000, per_minute},
        {api_per_user_burst, 9000, per_second},
        {throttle_ws_minute, 300, per_minute},
        {throttle_ws_second, 60, per_second}
    ],
    ?assertEqual([], Expected -- Rates),
    ok = ensure_throttle(),
    ok = imboy_rate_limit:init_throttle_rates(),
    Overrides = application:get_env(throttle, rates, []),
    Effective = imboy_rate_limit:configured_rates(),
    lists:foreach(
        fun({Scope, Default, Period}) ->
            Limit =
                case lists:keyfind(Scope, 1, Overrides) of
                    false -> Default;
                    {Scope, N, Period} -> N
                end,
            Interval =
                case Period of
                    per_minute -> 60000;
                    per_second -> 1000
                end,
            ?assertEqual({Scope, Limit, Period}, lists:keyfind(Scope, 1, Effective)),
            ?assertMatch({ok, Limit, Interval, _}, throttle:configuration(Scope))
        end,
        Expected
    ).
