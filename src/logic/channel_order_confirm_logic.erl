-module(channel_order_confirm_logic).
-compile([nowarn_deprecated_catch]).
%%%===================================================================
%%% @doc 频道订单主动查单确认（G-C16）
%%%
%%% 充值已有 confirm（recharge_logic:confirm/2），频道订单此前只能等回调；
%%% 回调丢失/不可达时订单永远 pending，用户已付款频道却不生效。本模块镜像
%%% recharge_logic:confirm_via_gateway 语义：服务端主动向网关查单，
%%%   - trade_state=success → channel_order_ds:pay/3（带回调同款过期宽限）
%%%     + 订阅补偿（payment_callback_logic ensure_subscribed 同语义薄壳），
%%%     返回 order_transfer 后的订单；
%%%   - 其余（未付/查单失败/网关不支持）→ 如实返回当前订单状态，不报错。
%%% 归属校验对齐 channel_logic_order:get_order（非本人订单拒绝）。
%%% wallet/mock 即时单不外呼：钱在 pay_order 时已划走，pending 即未付款。
%%%
%%% 只读依赖：channel_logic_order / channel_order_ds / payment_gateway /
%%% channel_ds（既有导出）。order_transfer / ensure_subscribed /
%%% callback_grace_minutes 为 L1/L2 私有函数的同语义薄壳，本模块自建不改源。
%%% @end
%%%===================================================================

-export([confirm/2]).

-include("log.hrl").

%% channel_order.status（迁移 00000003：0待支付 1已支付 2已退款 3已取消 4已过期）
-define(STATUS_PENDING, 0).
-define(STATUS_PAID, 1).
-define(STATUS_EXPIRED, 4).

%% 即时入账网关口径镜像 channel_logic_order:?INSTANT_SETTLE_METHODS：
%% 钱在 pay/3 返回时已真实划走，confirm 无需（也不得）外呼查单。
-define(INSTANT_SETTLE_METHODS, [<<"wallet">>, <<"mock">>]).

%% 回调补单的过期宽限（分钟）默认——与 payment_callback_logic 同 config 键同默认。
-define(DEFAULT_CALLBACK_GRACE_MINUTES, 10080).

%% @doc 主动查单确认（客户端支付回跳后调用；仅本人订单）。
%% @returns {ok, Order}（order_transfer 后）| {error, binary()}
-spec confirm(integer(), binary()) -> {ok, map()} | {error, binary()}.
confirm(Uid, OrderNo) ->
    case channel_order_ds:find_by_order_no(OrderNo) of
        {ok, Order} when is_map(Order) ->
            OrderUserId = maps:get(<<"user_id">>, Order, 0),
            case is_integer(OrderUserId) andalso OrderUserId > 0 of
                false ->
                    {error, <<"订单不存在"/utf8>>};
                true ->
                    case OrderUserId =/= Uid of
                        true -> {error, <<"无权查看此订单"/utf8>>};
                        false -> confirm_owned(Order)
                    end
            end;
        {error, not_found} ->
            {error, <<"订单不存在"/utf8>>};
        {error, LookupReason} ->
            {error, error_binary(LookupReason)};
        {ok, _InvalidOrder} ->
            {error, <<"订单不存在"/utf8>>};
        _UnexpectedOrder ->
            {error, <<"订单数据异常"/utf8>>}
    end.

%% ===================================================================
%% Internal
%% ===================================================================

-spec confirm_owned(map()) -> {ok, map()} | {error, binary()}.
confirm_owned(Order) ->
    Status = maps:get(<<"status">>, Order, 0),
    case Status of
        %% 已支付：如实返回（recharge confirm 镜像；订阅幂等性由回调/对账侧补偿）
        ?STATUS_PAID ->
            {ok, order_transfer(Order)};
        ?STATUS_PENDING ->
            confirm_pending(Order);
        %% 已退款/已取消/已过期/退款中：如实返回当前状态，不报错
        _ ->
            {ok, order_transfer(Order)}
    end.

-spec confirm_pending(map()) -> {ok, map()} | {error, binary()}.
confirm_pending(Order) ->
    Method = maps:get(<<"payment_method">>, Order, <<>>),
    case lists:member(Method, ?INSTANT_SETTLE_METHODS) of
        true ->
            %% 即时单：钱在 pay_order 时已划走，pending 即未付款，不外呼
            {ok, order_transfer(Order)};
        false ->
            confirm_via_gateway(Order, Method)
    end.

%% 镜像 recharge_logic:confirm_via_gateway：查单失败≈未确认，记日志不吓客户端
-spec confirm_via_gateway(map(), binary()) -> {ok, map()} | {error, binary()}.
confirm_via_gateway(Order, Method) ->
    OrderNo = maps:get(<<"order_no">>, Order),
    case payment_gateway:query_order(Method, OrderNo) of
        {ok, #{trade_state := success} = Q} ->
            confirm_via_pay(Order, Q);
        {ok, _NotPaid} ->
            {ok, order_transfer(Order)};
        {error, Reason} ->
            ?ERROR_LOG([channel_order_confirm, gateway_query_failed, OrderNo, Reason]),
            {ok, order_transfer(Order)};
        unsupported ->
            {ok, order_transfer(Order)}
    end.

%% 网关已收到钱 → 回调同款入账：pay/3 带过期宽限 + 订阅补偿（B-08 语义）
-spec confirm_via_pay(map(), map()) -> {ok, map()} | {error, binary()}.
confirm_via_pay(Order, Q) ->
    OrderNo = maps:get(<<"order_no">>, Order),
    ChannelId = maps:get(<<"channel_id">>, Order, 0),
    Uid = maps:get(<<"user_id">>, Order, 0),
    TradeNo =
        case maps:get(trade_no, Q, <<>>) of
            <<>> -> OrderNo;
            T -> T
        end,
    Method = maps:get(<<"payment_method">>, Order, <<>>),
    PaymentData = #{payment_no => TradeNo, payment_method => Method},
    PaymentData2 = channel_logic_order:payment_data_with_subscription(Order, PaymentData),
    Grace = callback_grace_minutes(),
    case channel_order_ds:pay(OrderNo, PaymentData2, Grace) of
        ok ->
            case ensure_subscribed(ChannelId, Uid) of
                ok -> reload_transferred(OrderNo);
                {error, _} = Err -> Err
            end;
        {error, not_found_or_expired} ->
            %% 并发/过期竞态：回调侧可能已入账，复查最终状态后如实返回
            recheck_after_race(Order);
        {error, Reason} ->
            ?ERROR_LOG([channel_order_confirm, channel_pay_failed, OrderNo, Reason]),
            {error, <<"频道订单入账失败"/utf8>>}
    end.

%% pay 报 not_found_or_expired：复查订单——已支付则补订阅并返回；
%% 仍未支付（超出宽限）则如实返回当前状态，不报错。
-spec recheck_after_race(map()) -> {ok, map()} | {error, binary()}.
recheck_after_race(Order) ->
    OrderNo = maps:get(<<"order_no">>, Order),
    case channel_order_ds:find_by_order_no(OrderNo) of
        {ok, Order2} when is_map(Order2) ->
            case maps:get(<<"status">>, Order2, 0) of
                ?STATUS_PAID ->
                    ChannelId = maps:get(<<"channel_id">>, Order2, 0),
                    Uid = maps:get(<<"user_id">>, Order2, 0),
                    case ensure_subscribed(ChannelId, Uid) of
                        ok -> {ok, order_transfer(Order2)};
                        {error, _} = Err -> Err
                    end;
                _ ->
                    {ok, order_transfer(Order2)}
            end;
        _ ->
            {error, <<"订单不存在或已过期"/utf8>>}
    end.

-spec reload_transferred(binary()) -> {ok, map()} | {error, binary()}.
reload_transferred(OrderNo) ->
    case channel_order_ds:find_by_order_no(OrderNo) of
        {ok, Order} when is_map(Order) -> {ok, order_transfer(Order)};
        {error, Reason} -> {error, error_binary(Reason)};
        _Unexpected -> {error, <<"订单数据异常"/utf8>>}
    end.

%% payment_callback_logic:ensure_subscribed 同语义薄壳（源为私有函数，不改 L1）
-spec ensure_subscribed(integer(), integer()) -> ok | {error, binary()}.
ensure_subscribed(ChannelId, Uid) when
    is_integer(ChannelId), is_integer(Uid), ChannelId > 0, Uid > 0
->
    case channel_ds:subscribe(ChannelId, Uid) of
        ok ->
            ok;
        {error, Reason} ->
            ?ERROR_LOG([channel_order_confirm, subscribe_failed, ChannelId, Uid, Reason]),
            {error, <<"频道订阅失败"/utf8>>}
    end;
ensure_subscribed(_, _) ->
    {error, <<"频道订单数据异常"/utf8>>}.

%% payment_callback_logic:callback_grace_minutes 同语义薄壳（同 config 键同默认）
-spec callback_grace_minutes() -> non_neg_integer().
callback_grace_minutes() ->
    Default = ?DEFAULT_CALLBACK_GRACE_MINUTES,
    case config_ds:env(channel_order_callback_grace_minutes, Default) of
        N when is_integer(N), N >= 0 -> N;
        N when is_binary(N) -> max(0, safe_int(N));
        _ -> Default
    end.

-spec safe_int(binary()) -> integer().
safe_int(B) ->
    try binary_to_integer(B) of
        I when is_integer(I) -> I;
        _ -> 0
    catch
        _:_ -> 0
    end.

-spec error_binary(term()) -> binary().
error_binary(Reason) when is_binary(Reason) ->
    Reason;
error_binary(Reason) ->
    elib_cnv:safe_to_binary(Reason).

%% ===================================================================
%% 出参整形（channel_logic_order:order_transfer 同语义薄壳，源仅 TEST 导出）：
%% 「已超时但仍是待支付」的订单读时派生为已过期(4)，不写库——迟到的真实付款
%% 仍可经本模块 pay/3 宽限入账。
%% ===================================================================

-spec order_transfer(map()) -> map().
order_transfer(Order) ->
    case maps:get(<<"status">>, Order, -1) =:= ?STATUS_PENDING of
        false -> Order;
        true -> maybe_mark_expired(Order)
    end.

-spec maybe_mark_expired(map()) -> map().
maybe_mark_expired(Order) ->
    case expires_at_ms(maps:get(<<"expires_at">>, Order, undefined)) of
        Ms when is_integer(Ms), Ms =< 0 -> Order;
        Ms when is_integer(Ms) ->
            case elib_dt:millisecond() >= Ms of
                true -> Order#{<<"status">> => ?STATUS_EXPIRED};
                false -> Order
            end;
        _ ->
            Order
    end.

%% PG timestamptz 经 epgsql 回来是 {{Y,M,D},{H,Mi,S}}（UTC）；注册了
%% RFC3339 codec 的环境则是 binary。取不到/形状不认识安全返回 0（不误杀）。
-define(EPOCH_GREGORIAN_SECS, 62167219200).

-spec expires_at_ms(term()) -> integer().
expires_at_ms({{_, _, _}, {H, Mi, S}} = Dt) when is_number(H), is_number(Mi), is_number(S) ->
    {Date, {_, _, _}} = Dt,
    try calendar:datetime_to_gregorian_seconds({Date, {trunc(H), trunc(Mi), trunc(S)}}) of
        Secs -> (Secs - ?EPOCH_GREGORIAN_SECS) * 1000
    catch
        _:_ -> 0
    end;
expires_at_ms(Bin) when is_binary(Bin), Bin =/= <<>> ->
    case elib_dt:rfc3339_to(Bin) of
        Ms when is_integer(Ms) -> Ms;
        _ -> 0
    end;
expires_at_ms(Ms) when is_integer(Ms), Ms > 0 ->
    Ms;
expires_at_ms(_) ->
    0.
