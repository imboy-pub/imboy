-module(billing_logic_tests).

%%%===================================================================
%%% @doc billing_logic 纯函数单测（套餐校验/周期换算/jsonb 编解码）
%%%
%%% 覆盖 SaaS 计费的配置校验与金额/周期相关纯逻辑，防回归。
%%% @end
%%%===================================================================

-include_lib("eunit/include/eunit.hrl").

%% 套餐校验：空编码/空名称/负价格/非法周期拒绝；合法通过
validate_plan_test() ->
    ?assertEqual(ok, billing_logic:validate_plan(<<"pro">>, <<"专业版"/utf8>>, 39000, <<"month">>)),
    ?assertEqual(ok, billing_logic:validate_plan(<<"ent">>, <<"企业版"/utf8>>, 0, <<"year">>)),
    ?assertMatch({error, _}, billing_logic:validate_plan(<<>>, <<"x">>, 100, <<"month">>)),
    ?assertMatch({error, _}, billing_logic:validate_plan(<<"c">>, <<>>, 100, <<"month">>)),
    ?assertMatch({error, _}, billing_logic:validate_plan(<<"c">>, <<"x">>, -1, <<"month">>)),
    ?assertMatch({error, _}, billing_logic:validate_plan(<<"c">>, <<"x">>, 100, <<"week">>)).

%% 周期 → 毫秒（month≈30 天 / year≈365 天）
period_ms_test() ->
    ?assertEqual(30 * 86400000, billing_logic:period_ms(<<"month">>)),
    ?assertEqual(365 * 86400000, billing_logic:period_ms(<<"year">>)),
    %% 未知周期回退 month
    ?assertEqual(30 * 86400000, billing_logic:period_ms(<<"unknown">>)).

%% 计费周期标识解析：显式值原样返回；缺省返回当前 YYYY-MM 格式
resolve_period_test() ->
    ?assertEqual(<<"2026-06">>, billing_logic:resolve_period(<<"2026-06">>)),
    P = billing_logic:resolve_period(undefined),
    ?assertEqual(7, byte_size(P)),
    ?assertMatch([_Y, _M], binary:split(P, <<"-">>)).

%% 月份补零
pad2_test() ->
    ?assertEqual(<<"05">>, billing_logic:pad2(5)),
    ?assertEqual(<<"12">>, billing_logic:pad2(12)),
    ?assertEqual(<<"01">>, billing_logic:pad2(1)).

%% jsonb 编码：map→JSON，binary 原样
encode_jsonb_test() ->
    ?assertEqual(<<"{}">>, billing_logic:encode_jsonb(#{})),
    ?assertEqual(<<"already_json">>, billing_logic:encode_jsonb(<<"already_json">>)),
    Enc = billing_logic:encode_jsonb(#{<<"message">> => 1000}),
    ?assert(is_binary(Enc)),
    ?assertEqual(#{<<"message">> => 1000}, jsone:decode(Enc)).

%% jsonb 解码：JSON binary→map，map 原样，非法→空 map
decode_jsonb_test() ->
    ?assertEqual(#{<<"a">> => 1}, billing_logic:decode_jsonb(<<"{\"a\":1}">>)),
    ?assertEqual(#{<<"a">> => 1}, billing_logic:decode_jsonb(#{<<"a">> => 1})),
    ?assertEqual(#{}, billing_logic:decode_jsonb(<<"not json">>)),
    ?assertEqual(#{}, billing_logic:decode_jsonb(undefined)),
    ?assertEqual(#{}, billing_logic:decode_jsonb(null)).

%% 毫秒时间戳 → timestamptz SQL 片段
ts_ms_to_sql_test() ->
    ?assertEqual(
        <<"to_timestamp(1771481621000::bigint/1000.0)">>,
        billing_logic:ts_ms_to_sql(1771481621000)
    ).

%%%===================================================================
%%% 归属校验（W0-SEC-01 / C0-BILL-01）—— 8 类跨用户拒绝
%%%===================================================================
-define(OWNER, 1001).
-define(ATTACKER, 2002).
-define(SUB_ID, 500001).

owner_guard_test_() ->
    {foreach, fun setup/0, fun cleanup/1, [
        fun t1_owner_allowed/0,
        fun t2_other_user_denied/0,
        fun t3_ownerless_legacy_denied/0,
        fun t4_missing_subscription_denied/0,
        fun t5_invalid_sub_id_denied/0,
        fun t6_invalid_uid_denied/0,
        fun t7_invoice_owner_allowed/0,
        fun t8_invoice_other_user_denied/0,
        fun t9_invoice_missing_denied/0,
        fun t10_denial_message_does_not_leak_existence/0
    ]}.

setup() ->
    meck:new(billing_subscription_ds, [passthrough, non_strict]),
    meck:new(billing_invoice_ds, [passthrough, non_strict]),
    ok.

cleanup(_) ->
    catch meck:unload(billing_invoice_ds),
    catch meck:unload(billing_subscription_ds),
    ok.

sub_with_owner(OwnerUid) ->
    #{
        <<"id">> => ?SUB_ID,
        <<"billing_group_id">> => 0,
        <<"owner_uid">> => OwnerUid,
        <<"plan_id">> => 7,
        <<"status">> => 1
    }.

expect_sub(Sub) ->
    meck:expect(billing_subscription_ds, find_by_id, fun(_) -> Sub end).

%% 1) 本人操作自己的订阅 → 放行
t1_owner_allowed() ->
    expect_sub(sub_with_owner(?OWNER)),
    ?assertEqual(ok, billing_logic:assert_owner(?SUB_ID, ?OWNER)).

%% 2) 他人订阅 → 拒绝（核心越权场景）
t2_other_user_denied() ->
    expect_sub(sub_with_owner(?OWNER)),
    ?assertMatch({error, _}, billing_logic:assert_owner(?SUB_ID, ?ATTACKER)).

%% 3) owner_uid=0 的历史无主订阅 → 用户端一律拒绝，不得被任意用户接管
t3_ownerless_legacy_denied() ->
    expect_sub(sub_with_owner(0)),
    ?assertMatch({error, _}, billing_logic:assert_owner(?SUB_ID, ?OWNER)),
    ?assertMatch({error, _}, billing_logic:assert_owner(?SUB_ID, ?ATTACKER)).

%% 4) 订阅不存在 → 拒绝
t4_missing_subscription_denied() ->
    expect_sub(#{}),
    ?assertMatch({error, _}, billing_logic:assert_owner(?SUB_ID, ?OWNER)).

%% 5) subscription_id 非法（0/负数/非整数）→ 拒绝且不触达 DS
t5_invalid_sub_id_denied() ->
    meck:expect(billing_subscription_ds, find_by_id, fun(_) ->
        erlang:error(should_not_be_called)
    end),
    lists:foreach(
        fun(Bad) -> ?assertMatch({error, _}, billing_logic:assert_owner(Bad, ?OWNER)) end,
        [0, -1, undefined, <<"500001">>]
    ).

%% 6) uid 非法（未登录场景）→ 拒绝且不触达 DS
t6_invalid_uid_denied() ->
    meck:expect(billing_subscription_ds, find_by_id, fun(_) ->
        erlang:error(should_not_be_called)
    end),
    lists:foreach(
        fun(Bad) -> ?assertMatch({error, _}, billing_logic:assert_owner(?SUB_ID, Bad)) end,
        [0, -1, undefined, <<"1001">>]
    ).

%% 7) 账单支付：invoice → subscription 反查归属，本人放行
t7_invoice_owner_allowed() ->
    expect_sub(sub_with_owner(?OWNER)),
    meck:expect(billing_invoice_ds, find_by_invoice_no, fun(<<"INV-1">>) ->
        #{<<"invoice_no">> => <<"INV-1">>, <<"subscription_id">> => ?SUB_ID}
    end),
    ?assertEqual(ok, billing_logic:assert_invoice_owner(<<"INV-1">>, ?OWNER)).

%% 8) 账单支付：他人账单 → 拒绝（付款人不得替他人订阅结算）
t8_invoice_other_user_denied() ->
    expect_sub(sub_with_owner(?OWNER)),
    meck:expect(billing_invoice_ds, find_by_invoice_no, fun(<<"INV-1">>) ->
        #{<<"invoice_no">> => <<"INV-1">>, <<"subscription_id">> => ?SUB_ID}
    end),
    ?assertMatch({error, _}, billing_logic:assert_invoice_owner(<<"INV-1">>, ?ATTACKER)).

%% 9) 账单不存在 / 账单号非法 → 拒绝
t9_invoice_missing_denied() ->
    meck:expect(billing_invoice_ds, find_by_invoice_no, fun(_) -> #{} end),
    ?assertMatch({error, _}, billing_logic:assert_invoice_owner(<<"NOPE">>, ?OWNER)),
    ?assertMatch({error, _}, billing_logic:assert_invoice_owner(<<>>, ?OWNER)),
    ?assertMatch({error, _}, billing_logic:assert_invoice_owner(undefined, ?OWNER)).

%% 10) 拒绝文案不得区分「不存在」与「非本人」，否则可枚举他人订阅 id
t10_denial_message_does_not_leak_existence() ->
    expect_sub(sub_with_owner(?OWNER)),
    {error, MsgOther} = billing_logic:assert_owner(?SUB_ID, ?ATTACKER),
    expect_sub(#{}),
    {error, MsgMissing} = billing_logic:assert_owner(?SUB_ID, ?ATTACKER),
    ?assertEqual(MsgOther, MsgMissing).

%%%===================================================================
%%% 账单支付 pay_invoice —— 网关返回透传（对齐 wallet recharge_pay 信封）
%%%
%%% payment_gateway:pay/3 契约返回 {ok, PaymentNo, Extra}，Extra 携带
%%% 支付宝 orderStr 等拉起参数；充值链路（recharge_logic:do_pay）已把
%%% Extra 以 pay_params 透传客户端，billing 链路须同构，否则订阅支付
%%% 无法拉起支付宝。
%%%===================================================================
-define(INV_NO, <<"BILL1771481621000_ABCD1234">>).
-define(PAY_NO, <<"GW-20260820-0001">>).
-define(ALIPAY_EXTRA, #{<<"order_str">> => <<"alipay_sdk=dev&sign=TEST">>}).
%% G-B01 renew 周期匹配口径用的当前周期边界（毫秒）
-define(PER_START, 1771481621000).
-define(PER_END, 1774073621000).

pay_invoice_test_() ->
    {foreach, fun pay_setup/0, fun pay_cleanup/1, [
        fun t11_pay_gateway_extra_passthrough/0,
        fun t12_pay_gateway_no_extra_compat/0,
        fun t13_pay_envelope_aligned_with_recharge/0,
        fun t13b_wallet_instant_keeps_mark_paid/0,
        fun t14_gateway_failure_log_privacy/0,
        fun t15_mark_paid_failure_log_privacy/0,
        fun t16_unknown_invoice_status_rejected/0,
        fun t17_overdue_invoice_can_pay/0,
        fun t18_prod_env_mock_zero_purchase_rejected/0,
        fun t19_external_method_requires_gateway_enabled/0,
        fun t20_instant_method_skips_gateway_enabled/0
    ]}.

pay_setup() ->
    meck:new(elib_log, [passthrough, non_strict]),
    meck:expect(elib_log, internal_log, fun(_, _, _, _) -> ok end),
    meck:new(billing_invoice_ds, [passthrough, non_strict]),
    meck:new(payment_gateway, [passthrough, non_strict]),
    %% 套件 env 自洽合同：白名单/总开关依赖的 env 显式固定，不依赖宿主机
    %% IMBOYENV 与 boot 配置的偶然值（local 下 mock 放行 = 既有即时支付回归面）。
    meck:new(imboy_env, [no_link, passthrough]),
    meck:expect(imboy_env, current, fun() -> <<"local">> end),
    meck:expect(payment_gateway, enabled, fun() -> true end),
    meck:expect(billing_invoice_ds, find_by_invoice_no, fun(?INV_NO) ->
        #{<<"invoice_no">> => ?INV_NO, <<"amount">> => 39000, <<"status">> => 0}
    end),
    meck:expect(billing_invoice_ds, mark_paid, fun(?INV_NO, ?PAY_NO) -> ok end),
    ok.

pay_cleanup(_) ->
    try
        meck:unload(elib_log)
    catch
        _:_ -> ok
    end,
    catch meck:unload(imboy_env),
    catch meck:unload(payment_gateway),
    catch meck:unload(billing_invoice_ds),
    ok.

%% 11) 网关返回 {ok, PaymentNo, Extra}（alipay orderStr）→ pay_params 必须透传
t11_pay_gateway_extra_passthrough() ->
    meck:expect(payment_gateway, pay, fun(<<"alipay">>, ?INV_NO, _Opts) ->
        {ok, ?PAY_NO, ?ALIPAY_EXTRA}
    end),
    {ok, Result} = billing_logic:pay_invoice(?INV_NO, <<"alipay">>),
    ?assertEqual(?ALIPAY_EXTRA, maps:get(<<"pay_params">>, Result, missing)).

%% 12) 网关返回 {ok, PaymentNo}（wallet/mock 无额外参数）→ pay_params 缺省为空 map
t12_pay_gateway_no_extra_compat() ->
    meck:expect(payment_gateway, pay, fun(<<"wallet">>, ?INV_NO, _Opts) ->
        {ok, ?PAY_NO}
    end),
    {ok, Result} = billing_logic:pay_invoice(?INV_NO, <<"wallet">>),
    ?assertEqual(#{}, maps:get(<<"pay_params">>, Result, missing)),
    ?assertEqual(?PAY_NO, maps:get(<<"payment_no">>, Result)).

%% 13) 第三方网关（alipay）信封与 recharge 同构：payment_method/payment_no/
%%     pay_params/order_no(=invoice_no)/amount 透传；G-B03 方案 A——第三方网关
%%     只创建支付意图：status=0（待支付）且不得 mark_paid（先斩后奏封堵），
%%     入账由 payment_callback_logic biz_type=3 回调分支幂等完成。
t13_pay_envelope_aligned_with_recharge() ->
    meck:expect(payment_gateway, pay, fun(<<"alipay">>, ?INV_NO, _Opts) ->
        {ok, ?PAY_NO, ?ALIPAY_EXTRA}
    end),
    {ok, Result} = billing_logic:pay_invoice(?INV_NO, <<"alipay">>),
    ?assertEqual(<<"alipay">>, maps:get(<<"payment_method">>, Result)),
    ?assertEqual(?PAY_NO, maps:get(<<"payment_no">>, Result)),
    ?assertEqual(?ALIPAY_EXTRA, maps:get(<<"pay_params">>, Result)),
    ?assertEqual(?INV_NO, maps:get(<<"order_no">>, Result)),
    ?assertEqual(39000, maps:get(<<"amount">>, Result)),
    %% 用户尚未付款：不得置 1、不得标记已付
    ?assertEqual(0, maps:get(<<"status">>, Result)),
    ?assertEqual(0, meck:num_calls(billing_invoice_ds, mark_paid, 2)),
    %% 保留 invoice_no 字段，兼容旧客户端按账单号取值
    ?assertEqual(?INV_NO, maps:get(<<"invoice_no">>, Result)).

%% 13b) 即时结算网关（wallet）保持同步 mark_paid + status=1（G-B03 现状路径）
t13b_wallet_instant_keeps_mark_paid() ->
    meck:expect(payment_gateway, pay, fun(<<"wallet">>, ?INV_NO, _Opts) ->
        {ok, ?PAY_NO}
    end),
    {ok, Result} = billing_logic:pay_invoice(?INV_NO, <<"wallet">>),
    ?assertEqual(1, maps:get(<<"status">>, Result)),
    ?assertEqual(?PAY_NO, maps:get(<<"payment_no">>, Result)),
    ?assertEqual(1, meck:num_calls(billing_invoice_ds, mark_paid, 2)).

t14_gateway_failure_log_privacy() ->
    meck:expect(payment_gateway, pay, fun(_, _, _) ->
        {error, {gateway_error, <<"synthetic-private-payment-key">>}}
    end),
    ?assertEqual(
        {error, <<"支付失败，请稍后重试"/utf8>>},
        billing_logic:pay_invoice(?INV_NO, <<"alipay">>)
    ),
    ?assert(
        meck:called(
            elib_log,
            internal_log,
            [error, [billing_gateway_payment_error], billing_logic, '_']
        )
    ),
    ?assertEqual(1, meck:num_calls(elib_log, internal_log, 4)).

t15_mark_paid_failure_log_privacy() ->
    meck:expect(payment_gateway, pay, fun(_, _, _) -> {ok, ?PAY_NO} end),
    meck:expect(billing_invoice_ds, mark_paid, fun(_, _) ->
        {error, {database_error, <<"synthetic-private-payment-key">>}}
    end),
    ?assertEqual(
        {error, <<"支付状态更新失败，请稍后重试"/utf8>>},
        billing_logic:pay_invoice(?INV_NO, <<"wallet">>)
    ),
    ?assert(
        meck:called(
            elib_log,
            internal_log,
            [error, [billing_mark_paid_error], billing_logic, '_']
        )
    ),
    ?assertEqual(1, meck:num_calls(elib_log, internal_log, 4)).

cancel_failure_privacy_test() ->
    meck:new(elib_log, [passthrough, non_strict]),
    meck:new(billing_subscription_ds, [passthrough, non_strict]),
    try
        meck:expect(elib_log, internal_log, fun(_, _, _, _) -> ok end),
        meck:expect(billing_subscription_ds, update, fun(?SUB_ID, Fields) ->
            ?assertEqual(#{<<"status">> => 3, <<"auto_renew">> => false}, Fields),
            {error, {database_error, <<"synthetic-private-cancel-key">>}}
        end),
        ?assertEqual(
            {error, <<"取消订阅失败，请稍后重试"/utf8>>},
            billing_logic:cancel(?SUB_ID)
        ),
        ?assert(
            meck:called(
                elib_log,
                internal_log,
                [error, [billing_cancel_error], billing_logic, '_']
            )
        ),
        ?assertEqual(1, meck:num_calls(elib_log, internal_log, 4))
    after
        meck:unload(billing_subscription_ds),
        meck:unload(elib_log)
    end.

renew_failure_privacy_test() ->
    Modules = [elib_log, billing_subscription_ds, billing_plan_ds, billing_invoice_ds],
    lists:foreach(fun(M) -> meck:new(M, [passthrough, non_strict]) end, Modules),
    try
        meck:expect(elib_log, internal_log, fun(_, _, _, _) -> ok end),
        meck:expect(billing_subscription_ds, find_by_id, fun(?SUB_ID) ->
            #{
                <<"id">> => ?SUB_ID,
                <<"status">> => 1,
                <<"plan_id">> => 7,
                <<"current_period_start">> => ?PER_START,
                <<"current_period_end">> => 4102444800000
            }
        end),
        meck:expect(billing_plan_ds, find_by_id, fun(7) ->
            #{<<"billing_period">> => <<"month">>}
        end),
        %% G-B01 前置门：当前周期账单已付才走到续费失败路径
        meck:expect(billing_invoice_ds, list_by_subscription, fun(?SUB_ID) ->
            [period_invoice(1, ?PER_START, 4102444800000)]
        end),
        meck:expect(billing_subscription_ds, renew, fun(?SUB_ID, Start, End) ->
            ?assertEqual(4102444800000, Start),
            ?assertEqual(Start + 30 * 86400000, End),
            {error, {database_error, <<"synthetic-private-renew-key">>}}
        end),
        ?assertEqual(
            {error, <<"续费失败，请稍后重试"/utf8>>},
            billing_logic:renew(?SUB_ID)
        ),
        ?assert(
            meck:called(
                elib_log,
                internal_log,
                [error, [billing_renew_error], billing_logic, '_']
            )
        ),
        ?assertEqual(1, meck:num_calls(elib_log, internal_log, 4))
    after
        lists:foreach(fun meck:unload/1, lists:reverse(Modules))
    end.

usage_failure_privacy_test() ->
    Modules = [elib_log, billing_subscription_ds, billing_plan_ds, billing_usage_ds],
    lists:foreach(fun(M) -> meck:new(M, [passthrough, non_strict]) end, Modules),
    try
        Metric = <<"synthetic-private-metric">>,
        Period = <<"2026-10">>,
        meck:expect(elib_log, internal_log, fun(_, _, _, _) -> ok end),
        meck:expect(billing_subscription_ds, find_by_id, fun(?SUB_ID) ->
            #{<<"plan_id">> => 7}
        end),
        meck:expect(billing_plan_ds, find_by_id, fun(7) ->
            #{<<"quota_config">> => #{Metric => 10}}
        end),
        meck:expect(billing_usage_ds, get_used, fun(?SUB_ID, M, P) ->
            ?assertEqual(Metric, M),
            ?assertEqual(Period, P),
            2
        end),
        meck:expect(billing_usage_ds, incr, fun(?SUB_ID, M, P, 3) ->
            ?assertEqual(Metric, M),
            ?assertEqual(Period, P),
            {error, {database_error, <<"synthetic-private-usage-key">>}}
        end),
        ?assertEqual(
            {error, <<"用量上报失败，请稍后重试"/utf8>>},
            billing_logic:report_usage(?SUB_ID, Metric, 3, Period)
        ),
        ?assert(
            meck:called(
                elib_log,
                internal_log,
                [error, [billing_usage_report_error], billing_logic, '_']
            )
        ),
        ?assertEqual(1, meck:num_calls(elib_log, internal_log, 4)),
        ?assertEqual(
            {error, quota_exceeded},
            billing_logic:report_usage(?SUB_ID, Metric, 9, Period)
        ),
        ?assertEqual(1, meck:num_calls(billing_usage_ds, incr, 4))
    after
        lists:foreach(fun meck:unload/1, lists:reverse(Modules))
    end.

invoice_generation_failure_privacy_test() ->
    Modules = [elib_log, billing_subscription_ds, billing_plan_ds, billing_invoice_ds],
    lists:foreach(fun(M) -> meck:new(M, [passthrough, non_strict]) end, Modules),
    try
        meck:expect(elib_log, internal_log, fun(_, _, _, _) -> ok end),
        meck:expect(billing_subscription_ds, find_by_id, fun(?SUB_ID) ->
            #{
                <<"plan_id">> => 7,
                <<"current_period_start">> => 1771481621000,
                <<"current_period_end">> => 1774073621000
            }
        end),
        meck:expect(billing_plan_ds, find_by_id, fun(7) -> #{<<"price">> => 39000} end),
        meck:expect(billing_invoice_ds, create, fun(Data) ->
            ?assertEqual(?SUB_ID, maps:get(subscription_id, Data)),
            ?assertEqual(39000, maps:get(amount, Data)),
            ?assertEqual(1771481621000, maps:get(period_start, Data)),
            ?assertEqual(1774073621000, maps:get(period_end, Data)),
            {error, {database_error, <<"synthetic-private-invoice-key">>}}
        end),
        ?assertEqual(
            {error, <<"账单生成失败，请稍后重试"/utf8>>},
            billing_logic:generate_invoice(?SUB_ID)
        ),
        ?assert(
            meck:called(
                elib_log,
                internal_log,
                [error, [billing_invoice_generation_error], billing_logic, '_']
            )
        ),
        ?assertEqual(1, meck:num_calls(elib_log, internal_log, 4)),
        meck:expect(billing_invoice_ds, create, fun(_) -> {error, duplicate} end),
        ?assertEqual({ok, already_generated}, billing_logic:generate_invoice(?SUB_ID)),
        ?assertEqual(1, meck:num_calls(elib_log, internal_log, 4))
    after
        lists:foreach(fun meck:unload/1, lists:reverse(Modules))
    end.

plan_subscription_failure_privacy_test() ->
    Modules = [elib_log, billing_plan_ds, billing_subscription_ds],
    lists:foreach(fun(M) -> meck:new(M, [passthrough, non_strict]) end, Modules),
    try
        meck:expect(elib_log, internal_log, fun(_, _, _, _) -> ok end),
        Failure = {error, {database_error, <<"synthetic-private-plan-key">>}},
        Params = #{
            <<"code">> => <<"pro">>,
            <<"name">> => <<"Pro">>,
            <<"price">> => 39000,
            <<"quota_config">> => #{<<"message">> => 10}
        },
        meck:expect(billing_plan_ds, create, fun(Data) ->
            ?assertEqual(39000, maps:get(<<"price">>, Data)),
            ?assertEqual(
                #{<<"message">> => 10},
                jsone:decode(maps:get(<<"quota_config">>, Data))
            ),
            Failure
        end),
        ?assertEqual(
            {error, <<"创建套餐失败，请稍后重试"/utf8>>},
            billing_logic:create_plan(Params)
        ),
        assert_billing_event(billing_plan_creation_error, 1),
        meck:expect(billing_plan_ds, update, fun(7, Data) ->
            ?assertEqual(
                #{<<"message">> => 10},
                jsone:decode(maps:get(<<"quota_config">>, Data))
            ),
            Failure
        end),
        ?assertEqual(
            {error, <<"更新套餐失败，请稍后重试"/utf8>>},
            billing_logic:update_plan(7, Params)
        ),
        assert_billing_event(billing_plan_update_error, 2),
        meck:expect(billing_plan_ds, find_by_id, fun(7) ->
            #{<<"billing_period">> => <<"month">>}
        end),
        meck:expect(billing_subscription_ds, create, fun(Data) ->
            ?assertEqual(3001, maps:get(<<"billing_group_id">>, Data)),
            ?assertEqual(?OWNER, maps:get(<<"owner_uid">>, Data)),
            ?assertEqual(1, maps:get(<<"status">>, Data)),
            Failure
        end),
        ?assertEqual(
            {error, <<"创建订阅失败，请稍后重试"/utf8>>},
            billing_logic:subscribe(3001, 7, #{owner_uid => ?OWNER})
        ),
        assert_billing_event(billing_subscription_creation_error, 3)
    after
        lists:foreach(fun meck:unload/1, lists:reverse(Modules))
    end.

assert_billing_event(Event, Count) ->
    ?assert(
        meck:called(
            elib_log,
            internal_log,
            [error, [Event], billing_logic, '_']
        )
    ),
    ?assertEqual(Count, meck:num_calls(elib_log, internal_log, 4)).

t16_unknown_invoice_status_rejected() ->
    lists:foreach(
        fun(Status) ->
            meck:expect(billing_invoice_ds, find_by_invoice_no, fun(?INV_NO) ->
                #{
                    <<"invoice_no">> => ?INV_NO,
                    <<"amount">> => 39000,
                    <<"status">> => Status
                }
            end),
            meck:expect(payment_gateway, pay, fun(_, _, _) -> {ok, ?PAY_NO} end),
            ?assertMatch({error, _}, billing_logic:pay_invoice(?INV_NO, <<"mock">>))
        end,
        [-1, 99, null, <<"0">>]
    ),
    meck:expect(billing_invoice_ds, find_by_invoice_no, fun(?INV_NO) ->
        #{<<"invoice_no">> => ?INV_NO, <<"amount">> => 39000}
    end),
    ?assertMatch({error, _}, billing_logic:pay_invoice(?INV_NO, <<"mock">>)),
    ?assertEqual(0, meck:num_calls(payment_gateway, pay, 3)),
    ?assertEqual(0, meck:num_calls(billing_invoice_ds, mark_paid, 2)).

t17_overdue_invoice_can_pay() ->
    meck:expect(billing_invoice_ds, find_by_invoice_no, fun(?INV_NO) ->
        #{<<"invoice_no">> => ?INV_NO, <<"amount">> => 39000, <<"status">> => 2}
    end),
    meck:expect(payment_gateway, pay, fun(_, _, _) -> {ok, ?PAY_NO} end),
    ?assertMatch({ok, _}, billing_logic:pay_invoice(?INV_NO, <<"mock">>)),
    ?assertEqual(1, meck:num_calls(payment_gateway, pay, 3)).

%%%===================================================================
%%% G-B02 支付方式白名单 —— 生产环境 mock 零元购封堵
%%%
%%% 现状缺陷：do_pay_invoice 直接 payment_gateway:pay，无白名单无
%%% enabled 前置，mock 网关恒成功 → 生产环境传 method=mock 即零元购。
%%% 修复镜像 recharge_logic/channel_logic_order 的 env 白名单机制。
%%%===================================================================

%% 18) 生产环境 method=mock 必须拒绝且不触达网关/不标记已付（零元购封堵）
t18_prod_env_mock_zero_purchase_rejected() ->
    meck:expect(imboy_env, current, fun() -> <<"prod">> end),
    meck:expect(payment_gateway, pay, fun(_, _, _) -> {ok, ?PAY_NO} end),
    ?assertEqual(
        {error, <<"不支持的支付方式"/utf8>>},
        billing_logic:pay_invoice(?INV_NO, <<"mock">>)
    ),
    ?assertEqual(0, meck:num_calls(payment_gateway, pay, 3)),
    ?assertEqual(0, meck:num_calls(billing_invoice_ds, mark_paid, 2)).

%% 19) 外部网关（非即时结算）须 payment_gateway:enabled() 前置：
%%     总开关关闭时 alipay 拒绝且不触达网关（对齐 channel_logic_order 门禁）
t19_external_method_requires_gateway_enabled() ->
    meck:expect(payment_gateway, enabled, fun() -> false end),
    meck:expect(payment_gateway, pay, fun(_, _, _) -> {ok, ?PAY_NO} end),
    ?assertEqual(
        {error, <<"不支持的支付方式"/utf8>>},
        billing_logic:pay_invoice(?INV_NO, <<"alipay">>)
    ),
    ?assertEqual(0, meck:num_calls(payment_gateway, pay, 3)),
    ?assertEqual(0, meck:num_calls(billing_invoice_ds, mark_paid, 2)).

%% 20) 即时结算网关（mock/wallet）不需要总开关：非 prod 保持默认可用
%%     （既有 local/test 对 mock 即时支付的依赖不得被破坏）
t20_instant_method_skips_gateway_enabled() ->
    meck:expect(payment_gateway, enabled, fun() -> false end),
    meck:expect(payment_gateway, pay, fun(<<"mock">>, ?INV_NO, _Opts) ->
        {ok, <<"MOCK_", ?INV_NO/binary>>}
    end),
    meck:expect(billing_invoice_ds, mark_paid, fun(_Inv, _PayNo) -> ok end),
    {ok, Result} = billing_logic:pay_invoice(?INV_NO, <<"mock">>),
    ?assertEqual(1, maps:get(<<"status">>, Result)),
    ?assertEqual(1, meck:num_calls(billing_invoice_ds, mark_paid, 2)).

%%%===================================================================
%%% G-B01：renew 前置门 —— 当前周期账单未付不得续费
%%%
%%% 现状缺陷：renew/1 只推进周期+置生效，全程无账单/支付校验。
%%% 修复口径：按 subscription_id + 当前周期
%%% （current_period_start/current_period_end 精确匹配 invoice 的
%%% period_start/period_end）查 billing_invoice；无 invoice 行或
%%% status=/=1（已付）一律拒绝。
%%%===================================================================

%% 仓储读回形态的账单行（period 字段为毫秒整型，period_field_ms 直读）
period_invoice(Status, StartMs, EndMs) ->
    #{
        <<"invoice_no">> => <<"BILL1771481621000_PER0001">>,
        <<"subscription_id">> => ?SUB_ID,
        <<"amount">> => 39000,
        <<"currency">> => <<"CNY">>,
        <<"status">> => Status,
        <<"period_start">> => StartMs,
        <<"period_end">> => EndMs
    }.

active_sub_with_period() ->
    #{
        <<"id">> => ?SUB_ID,
        <<"status">> => 1,
        <<"plan_id">> => 7,
        <<"current_period_start">> => ?PER_START,
        <<"current_period_end">> => ?PER_END
    }.

renew_setup() ->
    Modules = [elib_log, billing_subscription_ds, billing_plan_ds, billing_invoice_ds],
    lists:foreach(fun(M) -> meck:new(M, [passthrough, non_strict]) end, Modules),
    meck:expect(elib_log, internal_log, fun(_, _, _, _) -> ok end),
    meck:expect(billing_subscription_ds, find_by_id, fun(?SUB_ID) -> active_sub_with_period() end),
    meck:expect(billing_plan_ds, find_by_id, fun(7) -> #{<<"billing_period">> => <<"month">>} end),
    meck:expect(billing_subscription_ds, renew, fun(?SUB_ID, Start, End) ->
        ?assert(End > Start),
        {ok, 1}
    end),
    ok.

renew_cleanup(_) ->
    lists:foreach(
        fun(M) -> catch meck:unload(M) end,
        [billing_invoice_ds, billing_plan_ds, billing_subscription_ds, elib_log]
    ),
    ok.

renew_gate_test_() ->
    {foreach, fun renew_setup/0, fun renew_cleanup/1, [
        fun r1_unpaid_invoice_renew_rejected/0,
        fun r2_missing_invoice_renew_rejected/0,
        fun r3_overdue_invoice_renew_rejected/0,
        fun r4_paid_invoice_renew_advances/0,
        fun r5_period_mismatch_not_accepted/0
    ]}.

%% 21) 当前周期账单未付（status=0）→ 拒绝续费，不得推进周期
r1_unpaid_invoice_renew_rejected() ->
    meck:expect(billing_invoice_ds, list_by_subscription, fun(?SUB_ID) ->
        [period_invoice(0, ?PER_START, ?PER_END)]
    end),
    ?assertEqual(
        {error, <<"当前周期账单未支付，不可续费"/utf8>>},
        billing_logic:renew(?SUB_ID)
    ),
    ?assertEqual(0, meck:num_calls(billing_subscription_ds, renew, 3)).

%% 22) 当前周期无账单行 → 拒绝续费（fail-closed）
r2_missing_invoice_renew_rejected() ->
    meck:expect(billing_invoice_ds, list_by_subscription, fun(?SUB_ID) -> [] end),
    ?assertEqual(
        {error, <<"当前周期账单未支付，不可续费"/utf8>>},
        billing_logic:renew(?SUB_ID)
    ),
    ?assertEqual(0, meck:num_calls(billing_subscription_ds, renew, 3)).

%% 23) 当前周期账单逾期未付（status=2）→ 拒绝续费
r3_overdue_invoice_renew_rejected() ->
    meck:expect(billing_invoice_ds, list_by_subscription, fun(?SUB_ID) ->
        [period_invoice(2, ?PER_START, ?PER_END)]
    end),
    ?assertEqual(
        {error, <<"当前周期账单未支付，不可续费"/utf8>>},
        billing_logic:renew(?SUB_ID)
    ),
    ?assertEqual(0, meck:num_calls(billing_subscription_ds, renew, 3)).

%% 24) 当前周期账单已付 → 续费正常推进（回归：不误伤合法续费）
r4_paid_invoice_renew_advances() ->
    meck:expect(billing_invoice_ds, list_by_subscription, fun(?SUB_ID) ->
        [period_invoice(1, ?PER_START, ?PER_END)]
    end),
    {ok, NewEndMs} = billing_logic:renew(?SUB_ID),
    ?assert(is_integer(NewEndMs)),
    ?assertEqual(1, meck:num_calls(billing_subscription_ds, renew, 3)).

%% 25) 周期错配（账单属于其它周期）不得当作已付凭据 —— 匹配口径钉死
r5_period_mismatch_not_accepted() ->
    meck:expect(billing_invoice_ds, list_by_subscription, fun(?SUB_ID) ->
        [
            period_invoice(1, ?PER_START - 30 * 86400000, ?PER_START),
            period_invoice(0, ?PER_START, ?PER_END)
        ]
    end),
    ?assertEqual(
        {error, <<"当前周期账单未支付，不可续费"/utf8>>},
        billing_logic:renew(?SUB_ID)
    ),
    ?assertEqual(0, meck:num_calls(billing_subscription_ds, renew, 3)).

%%%===================================================================
%%% G-B04：读时过期比对 —— 配额/计量门
%%%
%%% report_usage/check_quota 经 find_by_id 直读订阅，绕过 find_active 的
%%% 惰性过期判定；到期后不得再计量/放行配额（行内 status 仍=1，
%%% 惰性方案不写库，读时比对 current_period_end）。
%%%===================================================================

expired_sub() ->
    #{
        <<"id">> => ?SUB_ID,
        <<"status">> => 1,
        <<"plan_id">> => 7,
        <<"current_period_start">> => ?PER_START,
        <<"current_period_end">> => 1
    }.

usage_gate_test_() ->
    {foreach, fun usage_gate_setup/0, fun usage_gate_cleanup/1, [
        fun g04_report_usage_expired_rejected/0,
        fun g04_check_quota_expired_rejected/0
    ]}.

usage_gate_cleanup(_) ->
    lists:foreach(
        fun(M) -> catch meck:unload(M) end,
        [billing_usage_ds, billing_plan_ds, billing_subscription_ds, elib_log]
    ),
    ok.

usage_gate_setup() ->
    Modules = [elib_log, billing_subscription_ds, billing_plan_ds, billing_usage_ds],
    lists:foreach(fun(M) -> meck:new(M, [passthrough, non_strict]) end, Modules),
    meck:expect(elib_log, internal_log, fun(_, _, _, _) -> ok end),
    meck:expect(billing_subscription_ds, find_by_id, fun(?SUB_ID) -> expired_sub() end),
    meck:expect(billing_plan_ds, find_by_id, fun(7) ->
        #{<<"quota_config">> => #{<<"message">> => 10}}
    end),
    meck:expect(billing_usage_ds, get_used, fun(_, _, _) -> 0 end),
    meck:expect(billing_usage_ds, incr, fun(?SUB_ID, <<"message">>, _, 1) -> {ok, 1} end),
    ok.

%% 到期订阅 report_usage → 具名过期拒绝，不触达 incr（meter 停计量）
g04_report_usage_expired_rejected() ->
    ?assertEqual(
        {error, <<"订阅已到期，不可用量上报"/utf8>>},
        billing_logic:report_usage(?SUB_ID, <<"message">>, 1, <<"2026-12">>)
    ),
    ?assertEqual(0, meck:num_calls(billing_usage_ds, incr, 4)).

%% 到期订阅 check_quota → 拒绝（读视图同口径）
g04_check_quota_expired_rejected() ->
    ?assertEqual(
        {error, <<"订阅已到期"/utf8>>},
        billing_logic:check_quota(?SUB_ID, <<"message">>, <<"2026-12">>)
    ).
