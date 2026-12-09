-module(channel_logic_order_pay_tests).
-include_lib("eunit/include/eunit.hrl").

%%%===================================================================
%%% @doc channel_logic_order:pay_order/2 统一支付信封契约测试。
%%%
%%% 验证 S4 缺口修复：pay_order 把网关返回的支付参数透传为统一信封
%%%   #{<<"payment_method">>, <<"payment_no">>, <<"pay_params">>, <<"status">>}（binary key）。
%%%   - wallet/mock：pay_params 为空 map（即时入账，无第三方拉起），status=1。
%%%   - alipay：pay_params 含 #{<<"order_str">>}，status=0。
%%%
%%% 并验证 B-01：第三方网关的 pay/3 只创建**支付意图**，此时用户尚未付款，
%%%   pay_order 不得标记订单已支付、不得订阅频道（否则等于零元购）。
%%%   发货由 payment_callback_logic 收到回调后完成。
%%%
%%% 手法：meck 所有 DS/Logic 边界（channel_order_ds / channel_ds /
%%%   channel_logic_notify）+ payment_gateway，绝不触真实 PG。
%%% @end
%%%===================================================================

-define(UID, 2002).
-define(CID, 11).

setup() ->
    %% 测试显式固定为 local；imboy_env 未配置时按 production fail-closed，
    %% 不能依赖宿主机环境偶然放行 mock。
    meck:new(imboy_env, [no_link, passthrough]),
    meck:new(channel_order_ds, [no_link, passthrough]),
    meck:new(channel_ds, [no_link, passthrough]),
    meck:new(channel_logic_notify, [no_link, passthrough]),
    meck:new(payment_gateway, [no_link, passthrough]),
    %% 默认：订单存在、归属当前用户、待支付（status=0）
    meck:expect(channel_order_ds, find_by_order_no, fun(OrderNo) ->
        {ok, #{
            <<"order_no">> => OrderNo,
            <<"channel_id">> => ?CID,
            <<"user_id">> => ?UID,
            <<"amount">> => 9.90,
            <<"status">> => 0
        }}
    end),
    meck:expect(channel_order_ds, pay, fun(_OrderNo, _PaymentData) -> ok end),
    meck:expect(channel_order_ds, set_gateway_params, fun(_, _, _) -> ok end),
    meck:expect(channel_ds, subscribe, fun(_ChannelId, _Uid) -> ok end),
    meck:expect(channel_logic_notify, notify_order_paid, fun(_ChannelId, _Uid) -> ok end),
    meck:expect(imboy_env, current, fun() -> <<"local">> end),
    meck:expect(payment_gateway, enabled, fun() -> true end),
    ok.

cleanup(_) ->
    meck:unload(imboy_env),
    meck:unload(payment_gateway),
    meck:unload(channel_logic_notify),
    meck:unload(channel_ds),
    meck:unload(channel_order_ds),
    ok.

pay_order_envelope_test_() ->
    {foreach, fun setup/0, fun cleanup/1, [
        fun mock_method_returns_envelope_with_empty_pay_params/0,
        fun thirdparty_method_returns_envelope_with_pay_params/0,
        fun gateway_error_propagated/0,
        fun thirdparty_does_not_ship_before_callback/0,
        fun wallet_ships_immediately/0,
        fun pay_order_already_paid_returns_directly/0,
        fun pay_order_reuses_existing_gateway_params/0,
        fun pay_order_reuses_gateway_params_from_jsonb_binary_extra_data/0
    ]}.

%% mock 网关（无第三元组）→ 信封 pay_params 为空 map
mock_method_returns_envelope_with_empty_pay_params() ->
    meck:expect(channel_order_ds, find_by_order_no, fun(OrderNo) ->
        {ok, #{
            <<"order_no">> => OrderNo,
            <<"channel_id">> => ?CID,
            <<"user_id">> => ?UID,
            <<"amount">> => 9.90,
            <<"status">> => 0,
            <<"payment_method">> => <<"mock">>
        }}
    end),
    meck:expect(payment_gateway, pay, fun(<<"mock">>, OrderNo, _Opts) ->
        {ok, <<"MOCK_", OrderNo/binary>>}
    end),
    Result = channel_logic_order:pay_order(?UID, <<"ORD_M1">>),
    ?assertEqual(
        {ok, #{
            <<"payment_method">> => <<"mock">>,
            <<"payment_no">> => <<"MOCK_ORD_M1">>,
            <<"pay_params">> => #{},
            <<"status">> => 1
        }},
        Result
    ).

%% 第三方网关（三元组 Extra）→ 信封 pay_params 透传网关支付参数
thirdparty_method_returns_envelope_with_pay_params() ->
    meck:expect(channel_order_ds, find_by_order_no, fun(OrderNo) ->
        {ok, #{
            <<"order_no">> => OrderNo,
            <<"channel_id">> => ?CID,
            <<"user_id">> => ?UID,
            <<"amount">> => 9.90,
            <<"status">> => 0,
            <<"payment_method">> => <<"alipay">>
        }}
    end),
    meck:expect(payment_gateway, pay, fun(<<"alipay">>, OrderNo, Opts) ->
        %% channel 第三方网关期望「分」：9.90 元 → 990 分
        ?assertEqual(990, maps:get(amount, Opts)),
        {ok, <<"ALIPAY_", OrderNo/binary>>, #{<<"order_str">> => <<"orderstr_xyz">>}}
    end),
    Result = channel_logic_order:pay_order(?UID, <<"ORD_T1">>),
    ?assertEqual(
        {ok, #{
            <<"payment_method">> => <<"alipay">>,
            <<"payment_no">> => <<"ALIPAY_ORD_T1">>,
            <<"pay_params">> => #{<<"order_str">> => <<"orderstr_xyz">>},
            <<"status">> => 0
        }},
        Result
    ).

%% 网关失败 → 原样透传 error，不产生信封
gateway_error_propagated() ->
    meck:expect(channel_order_ds, find_by_order_no, fun(OrderNo) ->
        {ok, #{
            <<"order_no">> => OrderNo,
            <<"channel_id">> => ?CID,
            <<"user_id">> => ?UID,
            <<"amount">> => 9.90,
            <<"status">> => 0,
            <<"payment_method">> => <<"alipay">>
        }}
    end),
    meck:expect(payment_gateway, pay, fun(<<"alipay">>, _OrderNo, _Opts) ->
        {error, <<"支付网关未配置真实凭据"/utf8>>}
    end),
    ?assertEqual(
        {error, <<"支付网关未配置真实凭据"/utf8>>},
        channel_logic_order:pay_order(?UID, <<"ORD_T2">>)
    ).

%% B-01 核心断言：第三方网关下单后订单仍待支付、频道不可见。
%% 支付意图 ≠ 已付款；发货必须由回调触发，否则调 /order/pay 即白拿频道。
thirdparty_does_not_ship_before_callback() ->
    meck:expect(channel_order_ds, find_by_order_no, fun(OrderNo) ->
        {ok, #{
            <<"order_no">> => OrderNo,
            <<"channel_id">> => ?CID,
            <<"user_id">> => ?UID,
            <<"amount">> => 9.90,
            <<"status">> => 0,
            <<"payment_method">> => <<"wechat">>
        }}
    end),
    meck:expect(payment_gateway, pay, fun(<<"wechat">>, OrderNo, _Opts) ->
        {ok, <<"WX_", OrderNo/binary>>, #{<<"prepay_id">> => <<"pp_1">>}}
    end),
    {ok, Envelope} = channel_logic_order:pay_order(?UID, <<"ORD_T3">>),
    ?assertEqual(0, maps:get(<<"status">>, Envelope)),
    %% 三个发货动作一个都不许发生
    ?assertNot(meck:called(channel_order_ds, pay, '_')),
    ?assertNot(meck:called(channel_ds, subscribe, '_')),
    ?assertNot(meck:called(channel_logic_notify, notify_order_paid, '_')).

%% 反向对照：钱包余额是同步扣走的，必须就地发货，不能等一个永远不会来的回调。
wallet_ships_immediately() ->
    meck:expect(channel_order_ds, find_by_order_no, fun(OrderNo) ->
        {ok, #{
            <<"order_no">> => OrderNo,
            <<"channel_id">> => ?CID,
            <<"user_id">> => ?UID,
            <<"amount">> => 9.90,
            <<"status">> => 0,
            <<"payment_method">> => <<"wallet">>
        }}
    end),
    meck:expect(payment_gateway, pay, fun(<<"wallet">>, OrderNo, _Opts) ->
        {ok, <<"WPY_", OrderNo/binary>>}
    end),
    {ok, Envelope} = channel_logic_order:pay_order(?UID, <<"ORD_W1">>),
    ?assertEqual(1, maps:get(<<"status">>, Envelope)),
    ?assert(meck:called(channel_order_ds, pay, '_')),
    ?assert(meck:called(channel_ds, subscribe, [?CID, ?UID])).

%% 已支付订单 → 直接返回 paid 信封，不调 payment_gateway:pay
pay_order_already_paid_returns_directly() ->
    meck:expect(channel_order_ds, find_by_order_no, fun(OrderNo) ->
        {ok, #{
            <<"order_no">> => OrderNo,
            <<"channel_id">> => ?CID,
            <<"user_id">> => ?UID,
            <<"amount">> => 9.90,
            <<"status">> => 1,
            <<"payment_method">> => <<"wallet">>,
            <<"payment_no">> => <<"WPY_ORD_AP">>
        }}
    end),
    Result = channel_logic_order:pay_order(?UID, <<"ORD_AP">>),
    ?assertEqual(
        {ok, #{
            <<"payment_method">> => <<"wallet">>,
            <<"payment_no">> => <<"WPY_ORD_AP">>,
            <<"pay_params">> => #{},
            <<"status">> => 1
        }},
        Result
    ),
    %% payment_gateway:pay 不得被调用
    ?assertNot(meck:called(payment_gateway, pay, '_')),
    %% 已支付订单不知从 gateway 调起，因此也不得调 settle 路径
    ?assertNot(meck:called(channel_order_ds, pay, '_')).

%% 待支付订单已有 gateway_pay_no → 复用，不调 payment_gateway:pay
pay_order_reuses_existing_gateway_params() ->
    meck:expect(channel_order_ds, find_by_order_no, fun(OrderNo) ->
        {ok, #{
            <<"order_no">> => OrderNo,
            <<"channel_id">> => ?CID,
            <<"user_id">> => ?UID,
            <<"amount">> => 9.90,
            <<"status">> => 0,
            <<"payment_method">> => <<"alipay">>,
            <<"extra_data">> => #{
                <<"gateway_pay_no">> => <<"ALIPAY_ORD_RE">>,
                <<"gateway_extra">> => #{<<"order_str">> => <<"cached_order_str">>}
            }
        }}
    end),
    Result = channel_logic_order:pay_order(?UID, <<"ORD_RE">>),
    ?assertEqual(
        {ok, #{
            <<"payment_method">> => <<"alipay">>,
            <<"payment_no">> => <<"ALIPAY_ORD_RE">>,
            <<"pay_params">> => #{<<"order_str">> => <<"cached_order_str">>},
            <<"status">> => 0
        }},
        Result
    ),
    %% 复用路径不得调 payment_gateway:pay
    ?assertNot(meck:called(payment_gateway, pay, '_')),
    %% 复用路径不得调 set_gateway_params（第二次调用没必要再存）
    ?assertNot(meck:called(channel_order_ds, set_gateway_params, '_')).

%% 回归（DF-13）：jsonb 列经 repo 读回是 JSON 字符串而非 map，
%% 复用路径曾对 binary 直接 maps:find → {badmap,...} → order/pay 恒 500。
pay_order_reuses_gateway_params_from_jsonb_binary_extra_data() ->
    meck:expect(channel_order_ds, find_by_order_no, fun(OrderNo) ->
        {ok, #{
            <<"order_no">> => OrderNo,
            <<"channel_id">> => ?CID,
            <<"user_id">> => ?UID,
            <<"amount">> => 9.90,
            <<"status">> => 0,
            <<"payment_method">> => <<"alipay">>,
            <<"extra_data">> =>
                <<
                    "{\"gateway_pay_no\": \"ALIPAY_ORD_RE\", "
                    "\"gateway_extra\": {\"order_str\": \"cached_order_str\"}}"
                >>
        }}
    end),
    Result = channel_logic_order:pay_order(?UID, <<"ORD_REJ">>),
    ?assertEqual(
        {ok, #{
            <<"payment_method">> => <<"alipay">>,
            <<"payment_no">> => <<"ALIPAY_ORD_RE">>,
            <<"pay_params">> => #{<<"order_str">> => <<"cached_order_str">>},
            <<"status">> => 0
        }},
        Result
    ),
    ?assertNot(meck:called(payment_gateway, pay, '_')),
    ?assertNot(meck:called(channel_order_ds, set_gateway_params, '_')).

%%%===================================================================
%%% C-2 回归（2026-08-28 发布审查）：包月/包年订阅时长必须从 jsonb binary
%%% extra_data 归一读取。order_subscription_type 曾对 binary 直接 is_map
%%% 匹配失败 → 恒落 1（一次性购买），subscription_end_at 被写成 null
%%% （null = 永久权益）——付 30 天的钱拿终身访问。
%%%===================================================================

subscription_expiry_test_() ->
    {foreach, fun setup/0, fun cleanup/1, [
        fun wallet_monthly_order_gets_30d_expiry_from_jsonb_binary/0
    ]}.

wallet_monthly_order_gets_30d_expiry_from_jsonb_binary() ->
    meck:expect(channel_order_ds, find_by_order_no, fun(OrderNo) ->
        {ok, #{
            <<"order_no">> => OrderNo,
            <<"channel_id">> => ?CID,
            <<"user_id">> => ?UID,
            <<"amount">> => 9.90,
            <<"status">> => 0,
            <<"payment_method">> => <<"wallet">>,
            %% 关键：jsonb 列经 repo 读回是 JSON 字符串而非 map
            <<"extra_data">> => <<"{\"subscription_type\": 2}">>
        }}
    end),
    meck:expect(payment_gateway, pay, fun(<<"wallet">>, OrderNo, _Opts) ->
        {ok, <<"WPY_", OrderNo/binary>>}
    end),
    Pid = self(),
    meck:expect(channel_order_ds, pay, fun(_OrderNo, PaymentData) ->
        Pid ! {pay_called, PaymentData},
        ok
    end),
    {ok, Envelope} = channel_logic_order:pay_order(?UID, <<"ORD_SUB2">>),
    ?assertEqual(1, maps:get(<<"status">>, Envelope)),
    PaymentData =
        receive
            {pay_called, PD} -> PD
        after 3000 -> erlang:error(channel_order_ds_pay_not_called)
        end,
    %% 月付：end = start + 30 天；绝不允许 null（null = 永久权益）
    Start = maps:get(subscription_start_at, PaymentData),
    ?assertEqual(Start + 30 * 24 * 60 * 60 * 1000, maps:get(subscription_end_at, PaymentData)).

%%%===================================================================
%%% G-C05：pay_order 对已支付(PAID)订单必须做幂等订阅补偿 + order_paid 通知。
%%% 对照回调路径 payment_callback_logic:credit_channel_order（status=1 时
%%% ensure_subscribed 幂等补偿）；顶层 pay_order 的 PAID 早退分支此前
%%% 只返回信封，既不补订阅也不发通知——客户端重试 pay 时权益可能缺失。
%%% 断言：subscribe 与 notify_order_paid 均发生；信封内容不变；重复调用幂等。
%%%===================================================================

paid_order_compensation_test_() ->
    {foreach, fun setup/0, fun cleanup/1, [
        fun paid_order_compensates_subscription_and_notify/0,
        fun paid_order_compensation_is_idempotent_on_repeat/0
    ]}.

stub_paid_order() ->
    meck:expect(channel_order_ds, find_by_order_no, fun(OrderNo) ->
        {ok, #{
            <<"order_no">> => OrderNo,
            <<"channel_id">> => ?CID,
            <<"user_id">> => ?UID,
            <<"amount">> => 9.90,
            <<"status">> => 1,
            <<"payment_method">> => <<"wallet">>,
            <<"payment_no">> => <<"WPY_ORD_GC05">>
        }}
    end).

paid_order_compensates_subscription_and_notify() ->
    stub_paid_order(),
    Result = channel_logic_order:pay_order(?UID, <<"ORD_GC05">>),
    %% 信封不变（对齐既有 paid_envelope 契约）
    ?assertEqual(
        {ok, #{
            <<"payment_method">> => <<"wallet">>,
            <<"payment_no">> => <<"WPY_ORD_GC05">>,
            <<"pay_params">> => #{},
            <<"status">> => 1
        }},
        Result
    ),
    %% 幂等订阅补偿 + order_paid 通知均发生（对齐回调路径语义）
    ?assert(meck:called(channel_ds, subscribe, [?CID, ?UID])),
    ?assert(meck:called(channel_logic_notify, notify_order_paid, [?CID, ?UID])),
    %% 不走 settle 路径：不得重复入账
    ?assertNot(meck:called(channel_order_ds, pay, '_')),
    ?assertNot(meck:called(payment_gateway, pay, '_')).

paid_order_compensation_is_idempotent_on_repeat() ->
    stub_paid_order(),
    {ok, Envelope1} = channel_logic_order:pay_order(?UID, <<"ORD_GC05R">>),
    {ok, Envelope2} = channel_logic_order:pay_order(?UID, <<"ORD_GC05R">>),
    ?assertEqual(Envelope1, Envelope2),
    ?assertEqual(2, meck:num_calls(channel_ds, subscribe, '_')),
    ?assertEqual(2, meck:num_calls(channel_logic_notify, notify_order_paid, '_')).

%%%===================================================================
%%% B-03：超时未支付订单在**查询时**显示为已过期(4)。
%%% 不写库 —— 迟到的回调仍要能按 B-08 补单。
%%%===================================================================

order_expiry_view_test_() ->
    {foreach, fun setup/0, fun cleanup/1, [
        fun expired_pending_order_reads_as_expired/0,
        fun unexpired_pending_order_keeps_pending/0,
        fun paid_order_never_marked_expired/0,
        fun missing_expires_at_keeps_pending/0
    ]}.

%% 构造一个 status/expires_at 可控的订单
stub_order(Status, ExpiresAt) ->
    meck:expect(channel_order_ds, find_by_order_no, fun(OrderNo) ->
        {ok, #{
            <<"order_no">> => OrderNo,
            <<"channel_id">> => ?CID,
            <<"user_id">> => ?UID,
            <<"amount">> => 9.90,
            <<"status">> => Status,
            <<"expires_at">> => ExpiresAt
        }}
    end).

%% PG timestamptz 经 epgsql 回来是 {{Y,M,D},{H,Mi,S}}（UTC）
utc_datetime(OffsetMs) ->
    Secs = (elib_dt:millisecond() + OffsetMs) div 1000,
    calendar:gregorian_seconds_to_datetime(Secs + 62167219200).

expired_pending_order_reads_as_expired() ->
    stub_order(0, utc_datetime(-60 * 1000)),
    {ok, Order} = channel_logic_order:get_order(?UID, <<"ORD_E1">>),
    ?assertEqual(4, maps:get(<<"status">>, Order)).

unexpired_pending_order_keeps_pending() ->
    stub_order(0, utc_datetime(10 * 60 * 1000)),
    {ok, Order} = channel_logic_order:get_order(?UID, <<"ORD_E2">>),
    ?assertEqual(0, maps:get(<<"status">>, Order)).

%% 已支付订单即使 expires_at 早已过去也不能被改成过期
paid_order_never_marked_expired() ->
    stub_order(1, utc_datetime(-86400 * 1000)),
    {ok, Order} = channel_logic_order:get_order(?UID, <<"ORD_E3">>),
    ?assertEqual(1, maps:get(<<"status">>, Order)).

%% 取不到 expires_at 时按未过期处理，不误杀
missing_expires_at_keeps_pending() ->
    meck:expect(channel_order_ds, find_by_order_no, fun(OrderNo) ->
        {ok, #{
            <<"order_no">> => OrderNo,
            <<"channel_id">> => ?CID,
            <<"user_id">> => ?UID,
            <<"amount">> => 9.90,
            <<"status">> => 0
        }}
    end),
    {ok, Order} = channel_logic_order:get_order(?UID, <<"ORD_E4">>),
    ?assertEqual(0, maps:get(<<"status">>, Order)).
