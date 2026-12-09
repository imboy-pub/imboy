-module(channel_order_confirm_logic_tests).
-compile([nowarn_deprecated_catch]).

%%%===================================================================
%%% @doc G-C16：频道订单 confirm 查单端点（预定义合同）。
%%%
%%% GREEN 四腿 + 边界：
%%%   ① meck query_order 成功 → 订单 paid + 已订阅 + 返回转换后订单；
%%%   ② pending 网关无结果 → 如实返回 pending 不报错；
%%%   ③ 非本人 order_no → 拒绝（对齐 get_order 归属语义）；
%%%   ④ 已取消订单 confirm → 如实返回当前状态不报错。
%%% 另覆盖：wallet/mock 即时单不外呼、查单失败/unsupported 如实返回、
%%% pay 竞态复查、订阅失败镜像 ensure_subscribed 语义。
%%% 手法：meck DS/网关边界，不触真实 PG 与真实支付。
%%% @end
%%%===================================================================

-include_lib("eunit/include/eunit.hrl").

-define(UID, 9001).
-define(OTHER_UID, 9002).
-define(CHANNEL_ID, 77).
-define(ORDER_NO, <<"CH_CONFIRM_1">>).

%% 回调同款宽限默认（payment_callback_logic ?DEFAULT_CALLBACK_GRACE_MINUTES）
-define(DEFAULT_GRACE_MINUTES, 10080).

setup() ->
    meck:new(channel_order_ds, [no_link, non_strict]),
    meck:new(channel_ds, [no_link, non_strict]),
    meck:new(payment_gateway, [no_link, non_strict]),
    ok.

cleanup(_) ->
    catch meck:unload(channel_order_ds),
    catch meck:unload(channel_ds),
    catch meck:unload(payment_gateway),
    ok.

channel_order_confirm_logic_test_() ->
    {foreach, fun setup/0, fun cleanup/1, [
        fun leg1_gateway_success_pays_and_subscribes/0,
        fun leg2_gateway_not_paid_returns_pending_state/0,
        fun leg3_non_owner_is_rejected/0,
        fun leg4_cancelled_returns_current_state/0,
        fun wallet_instant_order_skips_gateway/0,
        fun mock_instant_order_skips_gateway/0,
        fun gateway_query_error_returns_current_state/0,
        fun gateway_unsupported_returns_current_state/0,
        fun order_not_found_is_rejected/0,
        fun invalid_owner_is_treated_as_missing/0,
        fun subscribe_failure_mirrors_ensure_subscribed/0,
        fun pay_race_order_already_paid_compensates/0,
        fun pay_race_still_pending_returns_honest_state/0
    ]}.

order(Status, Method) ->
    order(Status, Method, future_expires_at()).

order(Status, Method, ExpiresAt) ->
    #{
        <<"order_no">> => ?ORDER_NO,
        <<"channel_id">> => ?CHANNEL_ID,
        <<"user_id">> => ?UID,
        <<"amount">> => 990,
        <<"currency">> => <<"CNY">>,
        <<"status">> => Status,
        <<"payment_method">> => Method,
        <<"payment_no">> => <<>>,
        <<"extra_data">> => null,
        <<"expires_at">> => ExpiresAt
    }.

future_expires_at() ->
    elib_dt:millisecond() + 30 * 60 * 1000.

past_expires_at() ->
    elib_dt:millisecond() - 30 * 60 * 1000.

stub_find(Order) ->
    meck:expect(channel_order_ds, find_by_order_no, fun(_OrderNo) -> {ok, Order} end).

stub_find_sequence(First, Second) ->
    %% 本仓 meck 为 sequence/4 形态：按调用次序依次返回 Sequence 值
    meck:sequence(channel_order_ds, find_by_order_no, 1, [First, Second]).

%% ── ① 网关返回支付成功 → pay/3（带回调同款宽限）+ 订阅 + 返回转换后订单 ──

leg1_gateway_success_pays_and_subscribes() ->
    stub_find_sequence({ok, order(0, <<"alipay">>)}, {ok, order(1, <<"alipay">>)}),
    meck:expect(payment_gateway, query_order, fun(_Method, _OrderNo) ->
        {ok, #{trade_state => success, trade_no => <<"TR_1">>}}
    end),
    meck:expect(channel_order_ds, pay, fun(_OrderNo, _PaymentData, _Grace) -> ok end),
    meck:expect(channel_ds, subscribe, fun(_ChannelId, _Uid) -> ok end),

    ?assertMatch(
        {ok, #{<<"order_no">> := ?ORDER_NO, <<"status">> := 1}},
        channel_order_confirm_logic:confirm(?UID, ?ORDER_NO)
    ),

    %% pay/3 带回调同款宽限（默认 10080 分钟），payment_no 用网关 trade_no
    ?assertEqual(1, meck:num_calls(channel_order_ds, pay, '_')),
    [PayArgs] = [
        A
     || {_P, {channel_order_ds, pay, A}, _R} <- meck:history(channel_order_ds)
    ],
    [_OrderNo, PaymentData, Grace] = PayArgs,
    ?assertEqual(?DEFAULT_GRACE_MINUTES, Grace),
    ?assertEqual(<<"TR_1">>, maps:get(payment_no, PaymentData)),
    ?assertEqual(<<"alipay">>, maps:get(payment_method, PaymentData)),
    %% 订阅补偿：channel_ds:subscribe(ChannelId, Uid)
    ?assertEqual(1, meck:num_calls(channel_ds, subscribe, '_')),
    %% 入账后重读订单返回转换后结果：首次归属读 + pay 后重读，共 2 次
    ?assertEqual(2, meck:num_calls(channel_order_ds, find_by_order_no, '_')),
    ?assertEqual(
        ?ORDER_NO,
        begin
            [{_P, {channel_order_ds, find_by_order_no, [LastOrderNo]}, _R} | _] =
                lists:reverse(meck:history(channel_order_ds)),
            LastOrderNo
        end
    ).

%% ── ② pending 且网关无支付结果 → 如实返回 pending，不报错、不入账 ──

leg2_gateway_not_paid_returns_pending_state() ->
    stub_find(order(0, <<"alipay">>)),
    meck:expect(payment_gateway, query_order, fun(_Method, _OrderNo) ->
        {ok, #{trade_state => pending}}
    end),
    ?assertMatch(
        {ok, #{<<"order_no">> := ?ORDER_NO, <<"status">> := 0}},
        channel_order_confirm_logic:confirm(?UID, ?ORDER_NO)
    ),
    ?assertEqual(0, meck:num_calls(channel_order_ds, pay, '_')),
    ?assertEqual(0, meck:num_calls(channel_ds, subscribe, '_')).

%% ── ③ 非本人订单 → 拒绝（对齐 channel_logic_order:get_order 归属语义）──

leg3_non_owner_is_rejected() ->
    stub_find(order(0, <<"alipay">>)),
    ?assertEqual(
        {error, <<"无权查看此订单"/utf8>>},
        channel_order_confirm_logic:confirm(?OTHER_UID, ?ORDER_NO)
    ),
    %% 归属拒绝在查单之前：绝不外呼
    ?assertEqual(0, meck:num_calls(payment_gateway, query_order, '_')).

%% ── ④ 已取消订单 → 如实返回当前状态，不报错 ──

leg4_cancelled_returns_current_state() ->
    stub_find(order(3, <<"alipay">>)),
    ?assertMatch(
        {ok, #{<<"status">> := 3}},
        channel_order_confirm_logic:confirm(?UID, ?ORDER_NO)
    ),
    ?assertEqual(0, meck:num_calls(payment_gateway, query_order, '_')).

%% ── wallet/mock 即时单：钱在 pay_order 时已划走，confirm 不外呼 ──

wallet_instant_order_skips_gateway() ->
    stub_find(order(0, <<"wallet">>)),
    meck:expect(payment_gateway, query_order, fun(_M, _O) ->
        meck:exception(error, must_not_call_gateway)
    end),
    ?assertMatch(
        {ok, #{<<"status">> := 0}},
        channel_order_confirm_logic:confirm(?UID, ?ORDER_NO)
    ),
    ?assertEqual(0, meck:num_calls(channel_order_ds, pay, '_')).

mock_instant_order_skips_gateway() ->
    stub_find(order(0, <<"mock">>)),
    meck:expect(payment_gateway, query_order, fun(_M, _O) ->
        meck:exception(error, must_not_call_gateway)
    end),
    ?assertMatch(
        {ok, #{<<"status">> := 0}},
        channel_order_confirm_logic:confirm(?UID, ?ORDER_NO)
    ).

%% ── 查单失败 / 网关不支持 → 记日志、如实返回当前状态（recharge 语义）──

gateway_query_error_returns_current_state() ->
    stub_find(order(0, <<"alipay">>)),
    meck:expect(payment_gateway, query_order, fun(_M, _O) -> {error, <<"svc down">>} end),
    ?assertMatch(
        {ok, #{<<"status">> := 0}},
        channel_order_confirm_logic:confirm(?UID, ?ORDER_NO)
    ),
    ?assertEqual(0, meck:num_calls(channel_order_ds, pay, '_')).

gateway_unsupported_returns_current_state() ->
    stub_find(order(0, <<"alipay">>)),
    meck:expect(payment_gateway, query_order, fun(_M, _O) -> unsupported end),
    ?assertMatch(
        {ok, #{<<"status">> := 0}},
        channel_order_confirm_logic:confirm(?UID, ?ORDER_NO)
    ).

%% ── 订单不存在 / user_id 非法 → 订单不存在（get_order 同款）──

order_not_found_is_rejected() ->
    meck:expect(channel_order_ds, find_by_order_no, fun(_OrderNo) -> {error, not_found} end),
    ?assertEqual(
        {error, <<"订单不存在"/utf8>>},
        channel_order_confirm_logic:confirm(?UID, ?ORDER_NO)
    ).

invalid_owner_is_treated_as_missing() ->
    Bad = maps:put(<<"user_id">>, 0, order(0, <<"alipay">>)),
    stub_find(Bad),
    ?assertEqual(
        {error, <<"订单不存在"/utf8>>},
        channel_order_confirm_logic:confirm(?UID, ?ORDER_NO)
    ).

%% ── 订阅失败：镜像 payment_callback_logic ensure_subscribed（错误日志+报错）──

subscribe_failure_mirrors_ensure_subscribed() ->
    stub_find_sequence({ok, order(0, <<"alipay">>)}, {ok, order(1, <<"alipay">>)}),
    meck:expect(payment_gateway, query_order, fun(_M, _O) ->
        {ok, #{trade_state => success, trade_no => <<"TR_1">>}}
    end),
    meck:expect(channel_order_ds, pay, fun(_O, _D, _G) -> ok end),
    meck:expect(channel_ds, subscribe, fun(_C, _U) -> {error, <<"redis down">>} end),
    ?assertEqual(
        {error, <<"频道订阅失败"/utf8>>},
        channel_order_confirm_logic:confirm(?UID, ?ORDER_NO)
    ).

%% ── pay 竞态：not_found_or_expired 时复查，回调侧已入账 → 补订阅 + 返回 paid ──

pay_race_order_already_paid_compensates() ->
    stub_find_sequence({ok, order(0, <<"alipay">>)}, {ok, order(1, <<"alipay">>)}),
    meck:expect(payment_gateway, query_order, fun(_M, _O) ->
        {ok, #{trade_state => success, trade_no => <<"TR_1">>}}
    end),
    meck:expect(channel_order_ds, pay, fun(_O, _D, _G) -> {error, not_found_or_expired} end),
    meck:expect(channel_ds, subscribe, fun(_C, _U) -> ok end),
    ?assertMatch(
        {ok, #{<<"status">> := 1}},
        channel_order_confirm_logic:confirm(?UID, ?ORDER_NO)
    ),
    ?assertEqual(1, meck:num_calls(channel_ds, subscribe, '_')).

%% ── pay 竞态：复查仍未支付（超宽限）→ 如实返回当前状态，不报错 ──

pay_race_still_pending_returns_honest_state() ->
    stub_find_sequence(
        {ok, order(0, <<"alipay">>)},
        {ok, order(0, <<"alipay">>, past_expires_at())}
    ),
    meck:expect(payment_gateway, query_order, fun(_M, _O) ->
        {ok, #{trade_state => success, trade_no => <<"TR_1">>}}
    end),
    meck:expect(channel_order_ds, pay, fun(_O, _D, _G) -> {error, not_found_or_expired} end),
    meck:expect(channel_ds, subscribe, fun(_C, _U) -> ok end),
    %% 已超 pending 订单读时派生为已过期(4)（order_transfer 口径）
    ?assertMatch(
        {ok, #{<<"status">> := 4}},
        channel_order_confirm_logic:confirm(?UID, ?ORDER_NO)
    ),
    ?assertEqual(0, meck:num_calls(channel_ds, subscribe, '_')).
