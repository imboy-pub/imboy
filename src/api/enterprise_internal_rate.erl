-module(enterprise_internal_rate).

-moduledoc "internal API 专用限流（EPGZ-02）—— 对应 manifest rate_buckets / plan-gz §4.1 INV-9。".
%%%
% enterprise_internal_rate 是 internal API 专用限流（EPGZ-02，
% manifest rate_buckets / plan-gz §4.1 INV-9）。
%
% 冻结桶键：internal_read / internal_write / internal_sso（与 manifest 一致，
% 不新增、不改名）。数值从 {imboy, enterprise_internal_rate_limits} 配置
% （map：Bucket => 每分钟正整数），语义为**每 application 每分钟**，
% 以认证产物的 application_id 为 key。
%
% fail-closed（INV-9）：配置缺失 / 部分缺失 / 非正数值 / throttle scope
% 未注册 —— 一律 {error, rate_not_configured}，上层映射
% security_gate_closed（503）拒绝请求；绝不 fail-open。
%
% 启动期显式装配 scope；请求只检查现有 scope。配置数值变化时更新
% 已有 worker 并保留本窗口计数；缺 scope 不在请求中重建，避免状态丢失
% 变成额度重发。运行期删除配置立即回到 fail-closed。
%%%

-export([buckets/0, limit/1, check/2, ensure_configured/0, boot_install/0]).

-define(RATE_ENV_KEY, enterprise_internal_rate_limits).

%%%===================================================================
%%% API
%%%===================================================================

%% @doc 冻结桶键（manifest rate_buckets 逐字）。
-spec buckets() -> [internal_read | internal_write | internal_sso, ...].
buckets() ->
    [internal_read, internal_write, internal_sso].

%% @doc 启动期显式装配（#119 语义「缺 scope 不在请求中重建」的配套半边）：
%% 配置在的桶逐个 throttle:setup（per_minute，imboy_rate_limit:init_throttle_rates/0
%% 期调用）；配置缺失的桶保持缺省不可用（运行期 limit/1 继续把守
%% fail-closed）。simple_one_for_one 同参子进程已在时 setup 以 badmatch 崩
%%（78cfbee2a 实证契约），语义等同成功。
-spec boot_install() -> ok.
boot_install() ->
    lists:foreach(
        fun(Bucket) ->
            case limit(Bucket) of
                {ok, N} ->
                    try throttle:setup(Bucket, N, per_minute) of
                        ok ->
                            ok;
                        %% scope 已在但限速参数漂移：对齐既有 worker（保留
                        %% 本窗口计数，与请求路径 ensure_existing 同语义）。
                        {error, {configuration_mismatch, _}} ->
                            ok = throttle:configure(Bucket, N, per_minute)
                    catch
                        error:{badmatch, {error, {already_started, _Pid}}} -> ok
                    end;
                {error, rate_not_configured} ->
                    ok
            end
        end,
        buckets()
    ).

%% @doc 读取桶的每分钟限额。配置缺失/非正整数 → {error, rate_not_configured}。
-spec limit(internal_read | internal_write | internal_sso) ->
    {ok, pos_integer()} | {error, rate_not_configured}.
limit(Bucket) when is_atom(Bucket) ->
    case config_ds:env(imboy, ?RATE_ENV_KEY, undefined) of
        Rates when is_map(Rates) ->
            case maps:get(Bucket, Rates, undefined) of
                N when is_integer(N), N > 0 ->
                    {ok, N};
                _ ->
                    {error, rate_not_configured}
            end;
        _ ->
            {error, rate_not_configured}
    end.

%% @doc 消费一次配额（key = application_id）。返回：
%%   {ok, Remaining}           —— 放行；
%%   {limited, RetryAfterMs}   —— 超限（上层 rate_limited 429）；
%%   {error, rate_not_configured} —— fail-closed（上层 security_gate_closed 503）。
-spec check(internal_read | internal_write | internal_sso, term()) ->
    {ok, non_neg_integer()} | {limited, non_neg_integer()} | {error, rate_not_configured}.
check(Bucket, Key) ->
    case limit(Bucket) of
        {error, rate_not_configured} = Err ->
            Err;
        {ok, N} ->
            case ensure_existing(Bucket, N) of
                ok ->
                    case imboy_rate_limit:check(Bucket, Key) of
                        {ok, Remaining, _} -> {ok, Remaining};
                        {limit_exceeded, _, RetryAfter} -> {limited, RetryAfter};
                        {error, unavailable} -> {error, rate_not_configured}
                    end;
                _ ->
                    {error, rate_not_configured}
            end
    end.

%% @doc 启动期配置校验（W4 接线可在 boot 时调用以"拒绝启动"）：
%% 三桶配置齐全且为正整数才 ok。
-spec ensure_configured() -> ok | {error, {bucket_missing, [atom()]}}.
ensure_configured() ->
    Missing = [B || B <- buckets(), limit(B) =:= {error, rate_not_configured}],
    case Missing of
        [] ->
            lists:foldl(
                fun
                    (B, ok) ->
                        {ok, N} = limit(B),
                        case throttle:setup(B, N, per_minute) of
                            ok ->
                                ok;
                            {error, {configuration_mismatch, B}} ->
                                throttle:configure(B, N, per_minute);
                            _ ->
                                {error, {bucket_missing, [B]}}
                        end;
                    (_, Error) ->
                        Error
                end,
                ok,
                buckets()
            );
        _ ->
            {error, {bucket_missing, Missing}}
    end.

%%%===================================================================
%%% Internal
%%%===================================================================

%% Configuration updates cannot create a missing scope. That is boot work.
ensure_existing(Bucket, N) ->
    case throttle:configuration(Bucket) of
        {ok, N, 60000, _} -> ok;
        {ok, _, _, _} -> throttle:configure(Bucket, N, per_minute);
        _ -> {error, rate_not_configured}
    end.
