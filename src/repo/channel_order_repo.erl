-module(channel_order_repo).
%%%===================================================================
%%% @doc 频道订单 Repo 层
%%%
%%% 管理付费频道订单的数据库操作
%%% @end
%%%===================================================================

-include("log.hrl").

%%===================================================================
%%% API Functions
%%===================================================================

-export([tablename/0]).
-export([create_order/1]).
-export([find_by_order_no/1]).
-export([pay/2, pay/3, pay_tx/4]).
-export([refund/3]).
-export([
    mark_refunding/1,
    finalize_refund/3,
    release_refunding/1,
    release_refunding_tx/2,
    record_refund_success/2,
    find_for_transition_tx/2,
    transition_tx/4
]).
-export([cancel/1]).
-export([list_by_user/2]).
-export([has_purchased/2]).
-export([get_active_subscription/2]).
-export([set_gateway_params/3]).

%%===================================================================
%%% Constants
%%===================================================================

-define(STATUS_PENDING, 0).
-define(STATUS_PAID, 1).
-define(STATUS_REFUNDED, 2).
-define(STATUS_REFUNDING, 5).
-define(STATUS_CANCELLED, 3).
-define(STATUS_EXPIRED, 4).

-define(ORDER_EXPIRE_MINUTES, 30).

%%===================================================================
%%% API Implementation
%%===================================================================

%% @doc 返回表名
-spec tablename() -> binary().
tablename() ->
    <<"channel_order">>.

%% @doc 创建订单
%% @param Data 订单数据 map
%% @returns {ok, OrderNo} | {error, Reason}
-spec create_order(map()) -> {ok, binary()} | {error, term()}.
create_order(Data) ->
    ChannelId = maps:get(channel_id, Data),
    UserId = maps:get(user_id, Data),
    Amount = maps:get(amount, Data),
    Currency = maps:get(currency, Data, <<"CNY">>),
    %% 新订单默认钱包；mock 仅允许调用方在开发/测试环境显式传入。
    PaymentMethod = maps:get(payment_method, Data, <<"wallet">>),
    ExpiresAt = maps:get(expires_at, Data, default_expire_time()),
    ExtraData =
        case maps:get(extra_data, Data, null) of
            null -> null;
            % ponytail: encode map/list→jsonb, guard against future callers
            % 上限：binary 分支原样落库、不校验是否合法 JSON，非法 JSON binary 会在
            %   PG 侧报 22P02（与 msg_store 密文那次真 bug 同形）；非 map/list/binary/null
            %   的类型直接 function_clause 崩在这里。
            % 升级触发：extra_data 开始接受外部/客户端直传的 binary 时，比照
            %   msg_store_repo:msg_store_payload_to_jsonb 补 try-decode 校验。
            M when is_map(M) -> jsone:encode(M, [native_utf8]);
            L when is_list(L) -> jsone:encode(L, [native_utf8]);
            B when is_binary(B) -> B
        end,
    CreatedAt = maps:get(created_at, Data, elib_dt:millisecond()),

    OrderNo = generate_order_no(),
    GenId = elib_tsid:generate(channel_order),

    Sql =
        <<"INSERT INTO channel_order ",
            "(id, channel_id, user_id, order_no, amount, currency, status, payment_method, ",
            "expires_at, extra_data, created_at) ",
            "VALUES ($1, $2, $3, $4, $5, $6, $7, $8, to_timestamp($9::bigint / 1000), $10,"
            " to_timestamp($11::bigint / 1000)) ", "RETURNING order_no">>,
    case
        elib_pg:execute(Sql, [
            GenId,
            ChannelId,
            UserId,
            OrderNo,
            Amount,
            Currency,
            ?STATUS_PENDING,
            PaymentMethod,
            ExpiresAt,
            ExtraData,
            CreatedAt
        ])
    of
        {ok, 1, [{OrderNo}]} ->
            {ok, OrderNo};
        {error, {pgsql_error, #{code := <<"23505">>}}} ->
            % 订单号重复（极少情况），重试
            create_order(Data#{order_no => generate_order_no()});
        {error, Reason} ->
            ?ERROR_LOG([channel_order_create, failed, Reason]),
            {error, Reason}
    end.

%% @doc 根据订单号查找订单
%% JOIN channel 带出 channel_name：详情页与列表页（list_by_user）
%% 行为保持一致，客户端频道字段不再回退显示 #<channelId>。
-spec find_by_order_no(binary()) -> {ok, map()} | {error, term()}.
find_by_order_no(OrderNo) ->
    Sql =
        <<"SELECT o.id, o.channel_id, o.user_id, o.order_no, o.amount, o.currency, o.status, ",
            "o.payment_method, o.payment_no, o.payment_at, o.subscription_start_at, o.subscription_end_at, ",
            "o.expires_at, o.refund_reason, o.refund_at, o.extra_data, o.created_at, o.updated_at, ",
            "c.name as channel_name ", "FROM channel_order o ",
            "JOIN channel c ON o.channel_id = c.id ", "WHERE o.order_no = $1">>,
    case elib_pg:query(Sql, [OrderNo]) of
        {ok, []} -> {error, not_found};
        {ok, [Row | _]} -> {ok, Row};
        {error, Reason} -> {error, Reason}
    end.

%% @doc 支付订单
%% @param OrderNo 订单号
%% @param PaymentData 支付数据 #{payment_no, payment_method, ...}
-spec pay(binary(), map()) -> ok | {error, term()}.
pay(OrderNo, PaymentData) ->
    pay(OrderNo, PaymentData, 0).

%% @doc 支付订单，允许 GraceMinutes 分钟的过期宽限（B-08）。
%%
%% 用户主动支付走 pay/2（宽限 0）：订单过期就该重新下单。
%% **第三方回调走 pay/3 带宽限**：钱是真收了的，第 31 分钟到达的回调若被
%% `expires_at > NOW()` 挡掉，等于我们收了钱不发货 —— 比订单超时严重得多。
-spec pay(binary(), map(), non_neg_integer()) -> ok | {error, term()}.
pay(OrderNo, PaymentData, GraceMinutes) ->
    pay_with(fun elib_pg:execute/2, OrderNo, PaymentData, GraceMinutes).

pay_tx(Conn, OrderNo, PaymentData, GraceMinutes) ->
    pay_with(
        fun(Sql, Params) -> elib_pg:execute(Conn, Sql, Params) end,
        OrderNo,
        PaymentData,
        GraceMinutes
    ).

pay_with(Execute, OrderNo, PaymentData, GraceMinutes) ->
    PaymentNo = maps:get(payment_no, PaymentData, <<>>),
    PaymentMethod = maps:get(payment_method, PaymentData, <<"mock">>),
    SubscriptionStart = maps:get(subscription_start_at, PaymentData, elib_dt:millisecond()),
    SubscriptionEnd = maps:get(subscription_end_at, PaymentData, null),

    % 构建SQL
    Sql =
        <<"UPDATE channel_order ",
            "SET status = $1, payment_no = $2, payment_method = $3, payment_at = NOW(), ",
            "subscription_start_at = to_timestamp($4::bigint / 1000), ",
            "subscription_end_at = CASE WHEN $5::bigint IS NULL THEN NULL ELSE to_timestamp($5::bigint / 1000) END, ",
            "updated_at = NOW() ", "WHERE order_no = $6 AND status = 0 ",
            "AND expires_at > NOW() - make_interval(mins => $7::int)">>,
    case
        Execute(Sql, [
            ?STATUS_PAID,
            PaymentNo,
            PaymentMethod,
            SubscriptionStart,
            SubscriptionEnd,
            OrderNo,
            max(0, GraceMinutes)
        ])
    of
        {ok, 0} -> {error, not_found_or_expired};
        {ok, _} -> ok;
        {error, Reason} -> {error, Reason}
    end.

%% @doc 取消订单
-spec cancel(binary()) -> ok | {error, term()}.
cancel(OrderNo) ->
    Sql =
        <<"UPDATE channel_order ", "SET status = $1, updated_at = NOW() ",
            "WHERE order_no = $2 AND status = 0">>,
    case elib_pg:execute(Sql, [?STATUS_CANCELLED, OrderNo]) of
        {ok, 0} -> {error, not_found_or_not_pending};
        {ok, _} -> ok;
        {error, Reason} -> {error, Reason}
    end.

%% @doc 退款
-spec refund(binary(), integer(), binary()) -> ok | {error, term()}.
refund(OrderNo, _AdminUid, Reason) ->
    Sql =
        <<"UPDATE channel_order ",
            "SET status = $1, refund_reason = $2, refund_at = NOW(), updated_at = NOW() ",
            "WHERE order_no = $3 AND status = 1">>,
    case elib_pg:execute(Sql, [?STATUS_REFUNDED, Reason, OrderNo]) of
        {ok, 0} -> {error, not_found_or_not_paid};
        {ok, _} -> ok;
        {error, Err} -> {error, Err}
    end.

%% @doc B-09 退款占位：paid(1) → refunding(5)，CAS 抢占。
%% 抢占成功才允许调第三方网关；并发/重试的第二个请求拿不到 {ok,1}，
%% 走不到网关那一步，防重复退款。
%% @returns {ok, 1} 抢占成功 | {ok, 0} 非已支付态（已在退款中/已退款/从未支付）
-spec mark_refunding(binary()) -> {ok, 0 | 1} | {error, term()}.
mark_refunding(OrderNo) ->
    cas_status(OrderNo, ?STATUS_PAID, ?STATUS_REFUNDING).

%% @doc B-09 退款收尾：refunding(5) → refunded(2)。网关退款成功后调用。
%% 落 refund_reason / refund_at。
-spec finalize_refund(binary(), integer(), binary()) -> ok | {error, term()}.
finalize_refund(OrderNo, _AdminUid, Reason) ->
    Sql =
        <<"UPDATE channel_order ",
            "SET status = $1, refund_reason = $2, refund_at = NOW(), updated_at = NOW() ",
            "WHERE order_no = $3 AND status = $4">>,
    case elib_pg:execute(Sql, [?STATUS_REFUNDED, Reason, OrderNo, ?STATUS_REFUNDING]) of
        {ok, 0} -> {error, not_found_or_not_refunding};
        {ok, _} -> ok;
        {error, Err} -> {error, Err}
    end.

%% @doc B-09 释放退款占位：refunding(5) → paid(1)。网关退款确定失败时回滚。
%% @returns {ok, 1} 已释放 | {ok, 0} 不在退款中 | {error, term()}
-spec release_refunding(binary()) -> {ok, 0 | 1} | {error, term()}.
release_refunding(OrderNo) ->
    cas_status(OrderNo, ?STATUS_REFUNDING, ?STATUS_PAID).

release_refunding_tx(Conn, OrderNo) ->
    Sql =
        <<"UPDATE public.channel_order SET status=$1,updated_at=NOW() ",
            "WHERE order_no=$2 AND status=$3 AND refund_at IS NULL">>,
    elib_pg:execute_count(Conn, Sql, [?STATUS_PAID, OrderNo, ?STATUS_REFUNDING]).

%% Persist the first positive gateway result while local finalization is pending.
record_refund_success(OrderNo, Reason) ->
    elib_pg:execute_count(
        <<"UPDATE public.channel_order SET refund_at=COALESCE(refund_at,NOW()), ",
            "refund_reason=CASE WHEN refund_at IS NULL THEN $2 ELSE refund_reason END, ",
            "updated_at=NOW() WHERE order_no=$1 AND status=5">>,
        [OrderNo, Reason]
    ).

%% @doc 获取用户的订单列表
-spec list_by_user(integer(), integer()) -> {ok, [map()]} | {error, term()}.
list_by_user(UserId, Limit) ->
    Sql =
        <<"SELECT o.id, o.channel_id, o.user_id, o.order_no, o.amount, o.currency, o.status, ",
            "o.payment_method, o.payment_no, o.payment_at, ",
            "o.subscription_start_at, o.subscription_end_at, o.expires_at, ",
            "o.refund_reason, o.refund_at, o.extra_data, o.created_at, o.updated_at, ",
            "c.name as channel_name ", "FROM channel_order o ",
            "JOIN channel c ON o.channel_id = c.id ", "WHERE o.user_id = $1 ",
            "ORDER BY o.created_at DESC LIMIT $2">>,
    case elib_pg:query(Sql, [UserId, Limit]) of
        {ok, Rows} -> {ok, Rows};
        {error, Reason} -> {error, Reason}
    end.

%% @doc 检查用户是否已购买频道
-spec has_purchased(integer(), integer()) -> boolean() | {error, term()}.
has_purchased(ChannelId, UserId) ->
    Sql =
        <<"SELECT COUNT(*) as cnt FROM channel_order ",
            "WHERE channel_id = $1 AND user_id = $2 AND status = 1 ",
            "AND (subscription_end_at IS NULL OR subscription_end_at > NOW())">>,
    case elib_pg:query(Sql, [ChannelId, UserId]) of
        {ok, [#{<<"cnt">> := Count}]} when is_integer(Count), Count >= 0 -> Count > 0;
        {error, Reason} -> {error, Reason};
        {ok, _} -> {error, invalid_purchase_count}
    end.

%% @doc 获取用户的有效订阅
-spec get_active_subscription(integer(), integer()) -> {ok, map()} | {error, not_found}.
get_active_subscription(ChannelId, UserId) ->
    Sql =
        <<"SELECT id, channel_id, user_id, order_no, amount, currency, ",
            "subscription_start_at, subscription_end_at, created_at ", "FROM channel_order ",
            "WHERE channel_id = $1 AND user_id = $2 AND status = 1 ",
            "AND (subscription_end_at IS NULL OR subscription_end_at > NOW()) ",
            "ORDER BY created_at DESC LIMIT 1">>,
    case elib_pg:query(Sql, [ChannelId, UserId]) of
        {ok, []} -> {error, not_found};
        {ok, [Row | _]} -> {ok, Row};
        {error, Reason} -> {error, Reason}
    end.

%% @doc 存储网关支付参数（首次 payment_gateway:pay 成功后调用）。
%% 将 PayNo 写入 payment_no 列，将 Extra 合并入 extra_data jsonb，
%% 后续 pay_order 调用可复用，避免重复创建支付意图。
%% 仅对 status=0 的订单生效（已支付/已退款/已取消的订单不更新）。
-spec set_gateway_params(binary(), binary(), map()) -> ok | {error, term()}.
set_gateway_params(OrderNo, PayNo, Extra) ->
    Wrapped = #{<<"gateway_pay_no">> => PayNo, <<"gateway_extra">> => Extra},
    ExtraJson = jsone:encode(Wrapped, [native_utf8]),
    Sql =
        <<
            "UPDATE channel_order SET payment_no = $1, "
            "extra_data = coalesce(extra_data, '{}'::jsonb) || $2::jsonb, "
            "updated_at = NOW() WHERE order_no = $3 AND status = 0"
        >>,
    case elib_pg:execute(Sql, [PayNo, ExtraJson, OrderNo]) of
        {ok, 0} -> {error, not_found_or_not_pending};
        {ok, _} -> ok;
        {error, Reason} -> {error, Reason}
    end.

%%===================================================================
%%% Internal Functions
%%===================================================================

%% @doc 生成订单号
%% 格式: CH + 时间戳(13位) + 随机数(6位)
-spec generate_order_no() -> binary().
generate_order_no() ->
    Timestamp = erlang:system_time(millisecond),
    Random = rand:uniform(1000000) - 1,
    RandomStr = lists:flatten(io_lib:format("~6..0B", [Random])),
    iolist_to_binary(["CH", integer_to_binary(Timestamp), RandomStr]).

%% @doc 默认过期时间（30分钟后）
-spec default_expire_time() -> integer().
default_expire_time() ->
    elib_dt:millisecond() + (?ORDER_EXPIRE_MINUTES * 60 * 1000).

%% @doc CAS 状态更新：仅当当前 status=From 时更新为 To
-spec cas_status(binary(), integer(), integer()) -> {ok, 0 | 1} | {error, term()}.
cas_status(OrderNo, From, To) ->
    Sql =
        <<
            "UPDATE channel_order SET status = $1, updated_at = NOW() "
            "WHERE order_no = $2 AND status = $3"
        >>,
    case elib_pg:execute_count(Sql, [To, OrderNo, From]) of
        %% CAS 按 order_no 唯一命中至多 1 行：非零归一为 1（不可能分支的
        %% 类型总化），0/1 语义与调用方完全不变。
        {ok, N} when N >= 1 -> {ok, 1};
        {ok, _} -> {ok, 0};
        {error, Reason} -> {error, Reason}
    end.

find_for_transition_tx(Conn, OrderNo) ->
    elib_pg:query(
        Conn,
        <<"SELECT channel_id,user_id,status,refund_at FROM public.channel_order WHERE order_no=$1">>,
        [OrderNo]
    ).

transition_tx(Conn, OrderNo, FromStatus, {ToStatus, Reason}) ->
    elib_pg:execute_count(
        Conn,
        <<
            "UPDATE public.channel_order SET status=$1::smallint, refund_reason=$2, "
            "refund_at=CASE WHEN $1=2 THEN COALESCE(refund_at,NOW()) ELSE refund_at END, updated_at=NOW() "
            "WHERE order_no=$3 AND status=$4 AND ($4<>5 OR refund_at IS NOT NULL)"
        >>,
        [ToStatus, Reason, OrderNo, FromStatus]
    ).
