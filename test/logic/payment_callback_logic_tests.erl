-module(payment_callback_logic_tests).
-compile([nowarn_deprecated_catch]).

%%%===================================================================
%%% @doc payment_callback_logic 回调字段提取/业务类型推导单测
%%%
%%% 验证 biz_type 由订单号前缀推导、各网关字段名兼容(pick)、频道金额元→分。
%%% @end
%%%===================================================================

-include_lib("eunit/include/eunit.hrl").

%% biz_type 由订单号前缀推导：RCH=充值(1) / CH=频道(2)；显式值作兜底
biz_type_of_test() ->
    ?assertEqual(1, payment_callback_logic:biz_type_of(<<"RCH1781400000123">>, 0)),
    ?assertEqual(2, payment_callback_logic:biz_type_of(<<"CH1781400000456">>, 0)),
    %% 无法识别前缀时用回调显式 biz_type 兜底
    ?assertEqual(2, payment_callback_logic:biz_type_of(<<"UNKNOWN">>, 2)),
    ?assertEqual(0, payment_callback_logic:biz_type_of(<<"UNKNOWN">>, 0)),
    %% RCH 优先于 CH（不被 CH 子句误匹配）
    ?assertEqual(1, payment_callback_logic:biz_type_of(<<"RCH999">>, 0)).

%% pick：按候选键列表取第一个非空值（适配各网关字段名）
pick_test() ->
    %% 命中第二候选键（微信 transaction_id）
    ?assertEqual(
        <<"4200001">>,
        payment_callback_logic:pick(
            #{<<"transaction_id">> => <<"4200001">>},
            [<<"gateway_payment_no">>, <<"transaction_id">>, <<"trade_no">>]
        )
    ),
    %% 命中第一候选键（统一字段优先）
    ?assertEqual(
        <<"UNI">>,
        payment_callback_logic:pick(
            #{<<"gateway_payment_no">> => <<"UNI">>, <<"trade_no">> => <<"TN">>},
            [<<"gateway_payment_no">>, <<"trade_no">>]
        )
    ),
    %% 全部缺失返回空
    ?assertEqual(<<>>, payment_callback_logic:pick(#{}, [<<"a">>, <<"b">>])),
    %% 空值跳过继续找
    ?assertEqual(
        <<"X">>,
        payment_callback_logic:pick(
            #{<<"a">> => <<>>, <<"b">> => <<"X">>}, [<<"a">>, <<"b">>]
        )
    ).

%% 支付回调结果指标必须在唯一出入口产出（C0-OPS-01）。
%% deploy/prometheus/rules/imboy-alerts.yml 的 imboy.payment 告警组依赖这两个
%% 计数器；若未来重构把 increment 丢了，告警会变成永远不触发的死规则。
callback_result_metric_test_() ->
    {setup, fun metric_setup/0, fun metric_cleanup/1, [
        fun sign_failure_emits_both_counters/0
    ]}.

metric_setup() ->
    meck:new(elib_metric, [passthrough, non_strict]),
    meck:expect(elib_metric, increment, fun(_N, _D, _L) -> ok end),
    meck:new(payment_sign, [passthrough, non_strict]),
    meck:expect(payment_sign, verify, fun(_G, _R, _H) -> {error, bad_sign} end),
    ok.

metric_cleanup(_) ->
    catch meck:unload(payment_sign),
    catch meck:unload(elib_metric),
    ok.

sign_failure_emits_both_counters() ->
    ?assertEqual(
        {error, <<"验签失败"/utf8>>},
        payment_callback_logic:handle(<<"alipay">>, #{}, #{raw => <<>>, headers => #{}})
    ),
    Calls = [Args || {_Pid, {elib_metric, increment, Args}, _Ret} <- meck:history(elib_metric)],
    Names = [N || [N | _] <- Calls],
    %% 验签失败要同时计入「安全信号」与「总结果」两个维度
    ?assert(lists:member(payment_callback_sign_failed_total, Names)),
    ?assert(lists:member(payment_callback_total, Names)),
    %% 总结果维度必须带 result="error" 标签，否则告警的 result 过滤失效
    ?assert(
        lists:any(
            fun
                ([payment_callback_total, _D, #{result := <<"error">>}]) -> true;
                (_) -> false
            end,
            Calls
        )
    ).

%%%===================================================================
%%% B-02：biz_type=2（频道订单）回调分支端到端。
%%%
%%% B-01 把第三方支付的发货动作全部移到回调侧后，这条分支成了付费频道**唯一**
%%% 的发货路径 —— 而它此前只有 helper 单测，主流程零行为覆盖。
%%% 这里走公开入口 handle/3，mock 所有 DS 边界，不触真实 PG。
%%%
%%% 真实沙箱 e2e（网关沙箱付款 → 回调到达 → 频道可见）需要运行中的后端 +
%%% PG + 网关沙箱凭据，不在单测范围内；本组测试钉死的是回调到达之后的行为。
%%%===================================================================

-define(CB_CID, 77).
-define(CB_UID, 9001).
-define(CB_ORDER, <<"CH1781400000456">>).

channel_callback_test_() ->
    {foreach, fun cb_setup/0, fun cb_cleanup/1, [
        fun callback_marks_paid_and_subscribes/0,
        fun repeat_callback_is_idempotent/0,
        fun subscribe_failure_does_not_report_paid/0,
        fun amount_comes_from_order_not_callback/0,
        fun callback_payment_data_contains_subscription_window/0
    ]}.

cb_setup() ->
    meck:new(payment_sign, [passthrough, non_strict]),
    meck:expect(payment_sign, verify, fun(_G, _R, _H) -> {ok, #{}} end),
    meck:new(elib_metric, [passthrough, non_strict]),
    meck:expect(elib_metric, increment, fun(_N, _D, _L) -> ok end),
    meck:new(channel_order_ds, [no_link, passthrough]),
    meck:new(channel_ds, [no_link, passthrough]),
    meck:new(payment_transaction_ds, [no_link, passthrough]),
    %% 订单存在且待支付（B-01 之后第三方订单在回调前就是这个状态）
    meck:expect(channel_order_ds, find_by_order_no, fun(OrderNo) ->
        {ok, #{
            <<"order_no">> => OrderNo,
            <<"channel_id">> => ?CB_CID,
            <<"user_id">> => ?CB_UID,
            <<"amount">> => <<"9.90">>,
            <<"currency">> => <<"CNY">>,
            <<"status">> => 0
        }}
    end),
    meck:expect(channel_order_ds, pay, fun(_OrderNo, _PaymentData, _Grace) -> ok end),
    meck:expect(channel_ds, subscribe, fun(_ChannelId, _Uid) -> ok end),
    %% 无既有流水 → 走首次回调路径
    meck:expect(payment_transaction_ds, find_by_gateway_no, fun(_G, _No) -> #{} end),
    meck:expect(payment_transaction_ds, create, fun(_Data) -> {ok, 1} end),
    meck:expect(payment_transaction_ds, mark_success, fun(_TradeNo, _Extra) -> {ok, 1} end),
    ok.

cb_cleanup(_) ->
    catch meck:unload(payment_transaction_ds),
    catch meck:unload(channel_ds),
    catch meck:unload(channel_order_ds),
    catch meck:unload(elib_metric),
    catch meck:unload(payment_sign),
    ok.

cb_notify() ->
    #{<<"gateway_payment_no">> => <<"WX_4200001">>, <<"out_trade_no">> => ?CB_ORDER}.

cb_handle() ->
    payment_callback_logic:handle(<<"wechat">>, cb_notify(), #{
        raw => <<"{\"x\":1}">>, headers => #{}
    }).

%% 回调到达 → 订单标记已支付 + 频道订阅生效 + 流水置成功
callback_marks_paid_and_subscribes() ->
    ?assertEqual({ok, paid}, cb_handle()),
    ?assert(meck:called(channel_order_ds, pay, '_')),
    ?assert(meck:called(channel_ds, subscribe, [?CB_CID, ?CB_UID])),
    ?assert(meck:called(payment_transaction_ds, mark_success, '_')).

%% 网关重推：已成功流水命中 → 直接 already，不得二次发货
repeat_callback_is_idempotent() ->
    meck:expect(payment_transaction_ds, find_by_gateway_no, fun(_G, _No) ->
        #{<<"status">> => 1, <<"trade_no">> => <<"PT_wechat_WX_4200001">>}
    end),
    ?assertEqual({ok, already}, cb_handle()),
    ?assertNot(meck:called(channel_order_ds, pay, '_')),
    ?assertNot(meck:called(channel_ds, subscribe, '_')).

%% 订阅失败不得回报 paid —— 否则网关停推，用户付了钱永远看不到频道
subscribe_failure_does_not_report_paid() ->
    meck:expect(channel_ds, subscribe, fun(_C, _U) -> {error, db_down} end),
    ?assertEqual({error, <<"频道订阅失败"/utf8>>}, cb_handle()),
    ?assertNot(meck:called(payment_transaction_ds, mark_success, '_')).

%% 金额以订单为准，不信回调金额（回调可伪造）：9.90 元 → 990 分入流水
amount_comes_from_order_not_callback() ->
    Notify = maps:put(<<"amount">>, 1, cb_notify()),
    ?assertEqual(
        {ok, paid},
        payment_callback_logic:handle(<<"wechat">>, Notify, #{raw => <<>>, headers => #{}})
    ),
    [Data] = [
        D
     || {_P, {payment_transaction_ds, create, [D]}, _R} <- meck:history(
            payment_transaction_ds
        )
    ],
    ?assertEqual(990, maps:get(<<"amount">>, Data)),
    ?assertEqual(?CB_UID, maps:get(<<"user_id">>, Data)).

callback_payment_data_contains_subscription_window() ->
    meck:expect(channel_order_ds, find_by_order_no, fun(OrderNo) ->
        {ok, #{
            <<"order_no">> => OrderNo,
            <<"channel_id">> => ?CB_CID,
            <<"user_id">> => ?CB_UID,
            <<"amount">> => <<"9.90">>,
            <<"status">> => 0,
            <<"extra_data">> => #{<<"subscription_type">> => 2}
        }}
    end),
    ?assertEqual({ok, paid}, cb_handle()),
    [{_Pid, {channel_order_ds, pay, [_OrderNo, PaymentData, _Grace]}, _Ret}] = [
        H
     || H = {_Pid, {channel_order_ds, pay, [_O, _D, _G]}, _Ret} <-
            meck:history(channel_order_ds)
    ],
    Start = maps:get(subscription_start_at, PaymentData),
    End = maps:get(subscription_end_at, PaymentData),
    ?assert(is_integer(Start)),
    ?assertEqual(30 * 24 * 60 * 60 * 1000, End - Start).

%% 频道订单金额 元 → 分
yuan_to_fen_test() ->
    ?assertEqual(900, payment_callback_logic:yuan_to_fen(9)),
    ?assertEqual(990, payment_callback_logic:yuan_to_fen(<<"9.90">>)),
    ?assertEqual(10001, payment_callback_logic:yuan_to_fen(<<"100.01">>)),
    ?assertEqual(0, payment_callback_logic:yuan_to_fen(<<"bad">>)).

%%%===================================================================
%%% G-B03：biz_type=3（SaaS 账单）回调分支 + BILL 前缀推导。
%%%
%%% billing do_pay_invoice 第三方网关只创建支付意图（不 mark_paid）后，
%%% 回调侧的 biz_type=3 入账分支成了订阅账单**唯一**的入账路径。
%%% 按 biz_order_no=invoice_no 查账单 → billing_invoice_repo:mark_paid
%%% 条件更新（幂等）→ ok；查不到拒绝；重复回调/已付账单幂等成功。
%%%===================================================================

-define(BILL_INV, <<"BILL1771481621000_ABCD1234">>).
-define(BILL_SUB, 500001).
-define(BILL_OWNER, 9100).

billing_callback_test_() ->
    {foreach, fun bill_cb_setup/0, fun bill_cb_cleanup/1, [
        fun bill_prefix_derives_biz_type_3/0,
        fun billing_callback_marks_invoice_paid/0,
        fun billing_repeat_callback_is_idempotent/0,
        fun billing_invoice_missing_rejected/0,
        fun billing_tx_row_uses_invoice_amount_and_owner/0
    ]}.

bill_cb_setup() ->
    meck:new(payment_sign, [passthrough, non_strict]),
    meck:expect(payment_sign, verify, fun(_G, _R, _H) -> {ok, #{}} end),
    meck:new(elib_metric, [passthrough, non_strict]),
    meck:expect(elib_metric, increment, fun(_N, _D, _L) -> ok end),
    meck:new(billing_invoice_ds, [no_link, passthrough]),
    meck:new(billing_subscription_ds, [no_link, passthrough]),
    meck:new(payment_transaction_ds, [no_link, passthrough]),
    meck:expect(billing_invoice_ds, find_by_invoice_no, fun(?BILL_INV) ->
        #{
            <<"invoice_no">> => ?BILL_INV,
            <<"subscription_id">> => ?BILL_SUB,
            <<"amount">> => 39000,
            <<"currency">> => <<"CNY">>,
            <<"status">> => 0
        }
    end),
    meck:expect(billing_invoice_ds, mark_paid, fun(_Inv, _PayNo) -> ok end),
    meck:expect(billing_subscription_ds, find_by_id, fun(?BILL_SUB) ->
        #{<<"id">> => ?BILL_SUB, <<"owner_uid">> => ?BILL_OWNER}
    end),
    meck:expect(payment_transaction_ds, find_by_gateway_no, fun(_G, _No) -> #{} end),
    meck:expect(payment_transaction_ds, create, fun(_Data) -> {ok, 1} end),
    meck:expect(payment_transaction_ds, mark_success, fun(_TradeNo, _Extra) -> {ok, 1} end),
    ok.

bill_cb_cleanup(_) ->
    catch meck:unload(payment_transaction_ds),
    catch meck:unload(billing_subscription_ds),
    catch meck:unload(billing_invoice_ds),
    catch meck:unload(elib_metric),
    catch meck:unload(payment_sign),
    ok.

bill_cb_notify() ->
    #{<<"gateway_payment_no">> => <<"ALI_7577">>, <<"out_trade_no">> => ?BILL_INV}.

bill_cb_handle() ->
    payment_callback_logic:handle(<<"alipay">>, bill_cb_notify(), #{
        raw => <<"{\"x\":1}">>, headers => #{}
    }).

%% BILL 前缀 → biz_type=3（现状：前缀表无 BILL，落到显式兜底 0 → 拒绝）
bill_prefix_derives_biz_type_3() ->
    ?assertEqual(3, payment_callback_logic:biz_type_of(?BILL_INV, 0)),
    ?assertEqual(3, payment_callback_logic:biz_type_of(?BILL_INV, 1)).

%% 回调到达 → 账单条件更新 mark_paid（幂等）+ 流水置成功
billing_callback_marks_invoice_paid() ->
    ?assertEqual({ok, paid}, bill_cb_handle()),
    ?assert(meck:called(billing_invoice_ds, mark_paid, [?BILL_INV, <<"ALI_7577">>])),
    ?assert(meck:called(payment_transaction_ds, mark_success, '_')).

%% 重复回调 / 已付账单：mark_paid 条件更新返回 not_found_or_paid → 幂等成功，
%% 流水仍置成功（让网关停推）
billing_repeat_callback_is_idempotent() ->
    meck:expect(billing_invoice_ds, mark_paid, fun(_Inv, _PayNo) ->
        {error, not_found_or_paid}
    end),
    ?assertEqual({ok, paid}, bill_cb_handle()),
    ?assert(meck:called(payment_transaction_ds, mark_success, '_')).

%% 账单查不到 → 拒绝且不写流水（fail-closed）
billing_invoice_missing_rejected() ->
    meck:expect(billing_invoice_ds, find_by_invoice_no, fun(_) -> #{} end),
    ?assertEqual({error, <<"账单不存在"/utf8>>}, bill_cb_handle()),
    ?assertEqual(0, meck:num_calls(payment_transaction_ds, create, 1)),
    ?assertEqual(0, meck:num_calls(billing_invoice_ds, mark_paid, 2)).

%% 流水行金额以账单为准（分）、user_id 从订阅归属反查、biz_type=3
billing_tx_row_uses_invoice_amount_and_owner() ->
    ?assertEqual({ok, paid}, bill_cb_handle()),
    [Data] = [
        D
     || {_P, {payment_transaction_ds, create, [D]}, _R} <- meck:history(
            payment_transaction_ds
        )
    ],
    ?assertEqual(39000, maps:get(<<"amount">>, Data)),
    ?assertEqual(?BILL_OWNER, maps:get(<<"user_id">>, Data)),
    ?assertEqual(3, maps:get(<<"biz_type">>, Data)),
    ?assertEqual(?BILL_INV, maps:get(<<"biz_order_no">>, Data)).

%%%===================================================================
%%% B-08：回调侧带过期宽限 —— 第 31 分钟到达的回调仍能入账。
%%% 钱是真收了的，被 expires_at 守卫挡掉等于"收了钱不发货"。
%%%===================================================================

callback_grace_test_() ->
    {foreach, fun cb_setup/0, fun cb_cleanup/1, [
        fun callback_pay_passes_grace_minutes/0
    ]}.

%% 回调必须走 pay/3 并带上非 0 宽限
callback_pay_passes_grace_minutes() ->
    meck:expect(channel_order_ds, pay, fun(_OrderNo, _PaymentData, _Grace) -> ok end),
    ?assertEqual({ok, paid}, cb_handle()),
    [Grace] = [
        G
     || {_P, {channel_order_ds, pay, [_O, _D, G]}, _R} <- meck:history(channel_order_ds)
    ],
    ?assert(is_integer(Grace)),
    ?assert(Grace > 30).

%% 反向对照：用户主动支付路径仍是 pay/2（宽限 0），过期就该重新下

%% ===================================================================
%% live Stripe 事件形态（原始 webhook JSON）字段提取
%% ===================================================================

%% erlang_pay 验签 Stripe webhook 后透出的是原始事件 JSON：支付单号在
%% data.object.id（PaymentIntent/charge/refund 对象主键），业务订单号在
%% 下单写入的 data.object.metadata.out_trade_no。此前提取只读顶层键，
%% live Stripe 回调恒「缺少支付单号」被安全拒绝（sandbox 腿不受影响）。
stripe_live_mocks() ->
    meck:new(payment_sign, [passthrough, non_strict]),
    meck:new(elib_metric, [passthrough, non_strict]),
    meck:new(recharge_order_ds, [non_strict]),
    meck:new(wallet_ds, [non_strict]),
    meck:new(payment_transaction_ds, [non_strict]),
    meck:expect(elib_metric, increment, fun(_N, _D, _L) -> ok end),
    meck:expect(wallet_ds, ensure_wallet, fun(_Uid) -> ok end),
    meck:expect(payment_transaction_ds, find_by_gateway_no, fun(_G, _No) -> #{} end),
    meck:expect(payment_transaction_ds, create, fun(_Data) -> {ok, 1} end),
    meck:expect(payment_transaction_ds, mark_success, fun(_T, _E) -> {ok, 1} end).

stripe_live_unload() ->
    [
        catch meck:unload(M)
     || M <- [
            payment_sign,
            elib_metric,
            recharge_order_ds,
            wallet_ds,
            payment_transaction_ds
        ]
    ].

stripe_live_event_extraction_test() ->
    StripeEvent = #{
        <<"id">> => <<"evt_1">>,
        <<"type">> => <<"payment_intent.succeeded">>,
        <<"data">> => #{
            <<"object">> => #{
                <<"id">> => <<"pi_123">>,
                <<"object">> => <<"payment_intent">>,
                <<"amount">> => 1000,
                <<"metadata">> => #{<<"out_trade_no">> => <<"RCH9">>}
            }
        }
    },
    stripe_live_mocks(),
    meck:expect(payment_sign, verify, fun(_G, _R, _H) -> {ok, StripeEvent} end),
    %% 参数模式即断言：从嵌套层提取出的支付单号/订单号/用户/金额必须正确
    meck:expect(
        recharge_order_ds,
        find_by_order_no,
        fun(<<"RCH9">>) ->
            {ok, #{
                <<"user_id">> => 9,
                <<"amount">> => 1000,
                <<"currency">> => <<"CNY">>
            }}
        end
    ),
    meck:expect(
        recharge_order_ds,
        credit_in_tx,
        fun(_OrderNo, <<"pi_123">>, 9, 1000) -> {ok, 500} end
    ),
    try
        ?assertEqual(
            {ok, paid},
            payment_callback_logic:handle(
                <<"stripe">>,
                #{},
                #{raw => <<>>, headers => #{}}
            )
        )
    after
        stripe_live_unload()
    end.

stripe_live_event_missing_metadata_rejected_test() ->
    %% metadata 缺 out_trade_no：安全拒绝（fail-closed），绝不反查/入账
    StripeEvent = #{
        <<"id">> => <<"evt_2">>,
        <<"type">> => <<"payment_intent.succeeded">>,
        <<"data">> => #{
            <<"object">> => #{
                <<"id">> => <<"pi_x">>, <<"amount">> => 1000
            }
        }
    },
    stripe_live_mocks(),
    meck:expect(payment_sign, verify, fun(_G, _R, _H) -> {ok, StripeEvent} end),
    meck:expect(
        recharge_order_ds,
        find_by_order_no,
        fun(_) -> erlang:error(should_not_lookup_order) end
    ),
    try
        Result = payment_callback_logic:handle(
            <<"stripe">>,
            #{},
            #{raw => <<>>, headers => #{}}
        ),
        ?assertMatch({error, _}, Result),
        ?assertEqual(0, meck:num_calls(recharge_order_ds, find_by_order_no, '_'))
    after
        stripe_live_unload()
    end.

stripe_live_event_malformed_metadata_safe_test() ->
    %% metadata 非 map（畸形事件）：不崩溃，安全拒绝
    StripeEvent = #{
        <<"data">> => #{
            <<"object">> => #{
                <<"id">> => <<"pi_y">>, <<"metadata">> => 42
            }
        }
    },
    stripe_live_mocks(),
    meck:expect(payment_sign, verify, fun(_G, _R, _H) -> {ok, StripeEvent} end),
    meck:expect(
        recharge_order_ds,
        find_by_order_no,
        fun(_) -> erlang:error(should_not_lookup_order) end
    ),
    try
        Result = payment_callback_logic:handle(
            <<"stripe">>,
            #{},
            #{raw => <<>>, headers => #{}}
        ),
        ?assertMatch({error, _}, Result)
    after
        stripe_live_unload()
    end.
