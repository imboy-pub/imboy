-module(billing_meter).

-moduledoc "用量软计量埋点（金钱相邻，消息热路径 fire-and-forget）。".
%%%===================================================================
%%% @doc billing_meter — 用量软计量埋点（金钱相邻，消息热路径 fire-and-forget）
%%%
%%% meter/2 在消息发送成功路径被旁路调用：解析默认分组 (billing_group_id=0) 活跃订阅
%%% id（imboy_cache 缓存 5 分钟，避免每条消息查库），再裸累加用量。
%%%
%%% ⚠️ 金钱红线：绝不调用 billing_logic:report_usage —— 它超配额会返回
%%%   {error, quota_exceeded}，在消息热路径用它会「拒发消息」＝生产事故。
%%%   本模块只做「软计量」纯累加（billing_usage_ds:incr），超配额也不拦截消息；
%%%   配额硬限由计费/运营侧离线核对，不进消息热路径。
%%%
%%% 失败只 WARN，绝不抛错影响主投递（外层 meter/2 已 fire-and-forget）。
%%%
%%% 消息用量只计入默认计费分组。
%%% @end
%%%===================================================================

-export([meter/2]).
%% 供测试：同步计量核心（绕过 meter/2 的 async spawn）
-export([do_meter/2]).

-include("log.hrl").

%% 默认计费分组
-define(BILLING_GROUP_ID, 0).
%% 活跃订阅 id 缓存键与 TTL（秒）：避免每条消息查库
-define(SUB_CACHE_KEY, {billing_meter, active_sub, ?BILLING_GROUP_ID}).
-define(SUB_CACHE_TTL, 300).

%% @doc 计量一次用量（fire-and-forget）：异步累加，绝不阻塞主返回。
-spec meter(binary(), non_neg_integer()) -> ok.
meter(Metric, Delta) ->
    _ = elib_async:async(fun() -> do_meter(Metric, Delta) end),
    ok.

%%%===================================================================
%%% Internal
%%%===================================================================

%% @doc 同步计量核心：解析活跃订阅 → 裸累加。无订阅 no-op；任何异常只 WARN。
-spec do_meter(binary(), non_neg_integer()) -> ok.
do_meter(Metric, Delta) ->
    try
        case active_sub_id() of
            undefined ->
                %% 无生效订阅（社区版/未订阅）：no-op
                ok;
            SubId ->
                Period = current_period(),
                case billing_usage_ds:incr(SubId, Metric, Period, Delta) of
                    {ok, _Used} ->
                        ok;
                    {error, Reason} ->
                        ok = ?WARN_LOG(
                            "[billing_meter] incr failed metric=~ts reason=~p", [Metric, Reason]
                        ),
                        ok
                end
        end
    catch
        Class:Rsn ->
            ok = ?WARN_LOG("[billing_meter] guard ~p:~p", [Class, Rsn]),
            ok
    end.

%% @doc 解析默认分组活跃订阅 id，正结果缓存 5 分钟；未知/无订阅不驻留。
-spec active_sub_id() -> integer() | undefined.
active_sub_id() ->
    Fun = fun() ->
        case lookup_active_sub_id() of
            undefined -> imboy_cache:uncached(undefined);
            Id -> Id
        end
    end,
    imboy_cache:memo(Fun, ?SUB_CACHE_KEY, ?SUB_CACHE_TTL).

-spec lookup_active_sub_id() -> integer() | undefined.
lookup_active_sub_id() ->
    Sub = billing_subscription_ds:find_active_by_billing_group(?BILLING_GROUP_ID),
    case maps:get(<<"id">>, Sub, undefined) of
        Id when is_integer(Id) -> Id;
        _ -> undefined
    end.

%% @doc 当前计费周期 <<"YYYY-MM">>（UTC），与 billing_logic:resolve_period 同格式。
-spec current_period() -> binary().
current_period() ->
    {{Y, M, _D}, _} = calendar:universal_time(),
    YB = integer_to_binary(Y),
    MB =
        case M < 10 of
            true -> <<"0", (integer_to_binary(M))/binary>>;
            false -> integer_to_binary(M)
        end,
    <<YB/binary, "-", MB/binary>>.
