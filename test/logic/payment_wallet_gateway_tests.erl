-module(payment_wallet_gateway_tests).

%%%===================================================================
%%% @doc payment_wallet_gateway 元→分换算单元测试
%%%
%%% 金额换算是支付的金融核心，必须精确无浮点误差。
%%% 覆盖：整数 / 浮点 / binary 字符串（多种小数位）/ 边界 / 非法输入。
%%% @end
%%%===================================================================

-include_lib("eunit/include/eunit.hrl").

%% 整数元 → 分
yuan_to_fen_integer_test() ->
    ?assertEqual(900, payment_wallet_gateway:yuan_to_fen(9)),
    ?assertEqual(0, payment_wallet_gateway:yuan_to_fen(0)),
    ?assertEqual(1000000, payment_wallet_gateway:yuan_to_fen(10000)).

%% 浮点元 → 分（round 处理）
yuan_to_fen_float_test() ->
    ?assertEqual(990, payment_wallet_gateway:yuan_to_fen(9.9)),
    ?assertEqual(1, payment_wallet_gateway:yuan_to_fen(0.01)),
    ?assertEqual(12345, payment_wallet_gateway:yuan_to_fen(123.45)).

%% binary 字符串（numeric 从 epgsql 常以 binary 返回）—— 整数精确换算
yuan_to_fen_binary_test() ->
    ?assertEqual(990, payment_wallet_gateway:yuan_to_fen(<<"9.90">>)),
    ?assertEqual(990, payment_wallet_gateway:yuan_to_fen(<<"9.9">>)),
    ?assertEqual(900, payment_wallet_gateway:yuan_to_fen(<<"9">>)),
    ?assertEqual(1, payment_wallet_gateway:yuan_to_fen(<<"0.01">>)),
    ?assertEqual(10000, payment_wallet_gateway:yuan_to_fen(<<"100">>)),
    ?assertEqual(0, payment_wallet_gateway:yuan_to_fen(<<"0">>)),
    ?assertEqual(10001, payment_wallet_gateway:yuan_to_fen(<<"100.01">>)).

%% 小数超过 2 位 —— 截断到 2 位（建表已约束 numeric(10,2)）
yuan_to_fen_truncate_test() ->
    ?assertEqual(999, payment_wallet_gateway:yuan_to_fen(<<"9.999">>)),
    ?assertEqual(990, payment_wallet_gateway:yuan_to_fen(<<"9.901">>)).

%% list 字符串
yuan_to_fen_list_test() ->
    ?assertEqual(990, payment_wallet_gateway:yuan_to_fen("9.90")),
    ?assertEqual(1000, payment_wallet_gateway:yuan_to_fen("10")).

%% 非法输入 —— 安全返回 0（不崩溃）
yuan_to_fen_invalid_test() ->
    ?assertEqual(0, payment_wallet_gateway:yuan_to_fen(undefined)),
    ?assertEqual(0, payment_wallet_gateway:yuan_to_fen(<<"abc">>)),
    ?assertEqual(0, payment_wallet_gateway:yuan_to_fen(#{})).

%%%===================================================================
%%% G-B02 网关入口 uid 防御 —— 缺 uid 直接拒绝，不触达钱包扣款
%%%
%%% billing 链路 PayOpts 不带 uid（金额单位=分）。一旦白名单误放行
%%% wallet：缺 uid 必须在网关入口拒绝，既不能扣错人的账，也同时挡住
%%% 「分当元×100」的 100 倍错账。
%%%===================================================================

%% opts 缺 uid → 具名拒绝，且不得触达 wallet_ds（无 meck 即无触达）
pay_missing_uid_rejected_test() ->
    ?assertEqual(
        {error, <<"缺少用户标识"/utf8>>},
        payment_wallet_gateway:pay(<<"BILL1771481621000_TEST">>, 39000, #{})
    ).

%% uid 非正整数（0/负数/二进制串）→ 同样拒绝
pay_invalid_uid_rejected_test() ->
    lists:foreach(
        fun(BadUid) ->
            ?assertEqual(
                {error, <<"缺少用户标识"/utf8>>},
                payment_wallet_gateway:pay(<<"BILL1771481621000_TEST">>, 39000, #{uid => BadUid})
            )
        end,
        [0, -1, <<"1001">>, undefined]
    ).
