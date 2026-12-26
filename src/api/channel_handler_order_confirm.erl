-module(channel_handler_order_confirm).
-behaviour(cowboy_rest).
-export([init/2, handle_action/3]).
-export([confirm_order/2]).
-include("error_code.hrl").

init(#{method := Method} = Req, State) when Method =/= <<"POST">> ->
    {ok, cowboy_req:reply(405, #{<<"allow">> => <<"POST">>}, Req), maps:remove(action, State)};
init(Req0, State0) ->
    Action = maps:get(action, State0),
    State = maps:remove(action, State0),
    Req1 = handle_action(Action, Req0, State),
    {ok, Req1, State}.

handle_action(confirm_order, Req, State) -> confirm_order(Req, State);
handle_action(false, Req, _State) -> Req.

%% 订单相关 API（付费频道）
%% ===================================================================

%% @doc 主动查单确认（客户端支付回跳后调用）。
%%
%% 为什么需要它：频道订单入账原本只依赖异步回调，回调丢失/不可达时
%% 订单永远 pending。confirm 由服务端主动向网关查单（G-C16，镜像
%% recharge_logic:confirm 语义）：
%%   - 网关已收款 → 回调同款入账（带过期宽限）+ 订阅补偿，返回转换后订单；
%%   - 其余情况如实返回当前订单状态，不报错 —— 客户端轮询语义不变。
%% 归属校验与 get_order 同款：非本人订单拒绝。
-spec confirm_order(cowboy_req:req(), map()) -> cowboy_req:req().
confirm_order(Req0, State) ->
    Uid = maps:get(current_uid, State),
    PostVals = elib_param:post(Req0),
    OrderNo = normalize_non_empty_binary(maps:get(<<"order_no">>, PostVals, <<>>)),
    case OrderNo of
        <<>> ->
            elib_response:error(Req0, <<"订单号不能为空"/utf8>>);
        _ ->
            case channel_order_confirm_logic:confirm(Uid, OrderNo) of
                {ok, Order} ->
                    elib_response:success(Req0, Order);
                {error, Msg} ->
                    elib_response:error(Req0, Msg)
            end
    end.

%% ===================================================================
%% Internal Functions
%% ===================================================================

-spec normalize_non_empty_binary(term()) -> binary().
normalize_non_empty_binary(undefined) ->
    <<>>;
normalize_non_empty_binary(Value) when is_binary(Value) ->
    list_to_binary(string:trim(binary_to_list(Value)));
normalize_non_empty_binary(Value) when is_list(Value) ->
    list_to_binary(string:trim(Value));
normalize_non_empty_binary(Value) when is_integer(Value) ->
    integer_to_binary(Value);
normalize_non_empty_binary(_) ->
    <<>>.
