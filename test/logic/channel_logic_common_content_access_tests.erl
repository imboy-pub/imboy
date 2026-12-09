-module(channel_logic_common_content_access_tests).
-include_lib("eunit/include/eunit.hrl").
-include("eunit_setup.hrl").

%%%===================================================================
%%% @doc 终验矩阵必需行（retro 2026-12-08 L2）：付费频道内容门行为测试。
%%%
%%% ensure_channel_content_access/2 是内容读取的唯一 logic 门（BUG#135 后
%%% admins 亦复用其 role>0 放行；G-C10 后 stats/subscribers 亦同口径）。
%%% 本套件在一次性库上合成数据，验证付费权益唯一来源=**有效订单**：
%%%   - 过期订单订阅者（subscription_end_at < NOW()）→ 拒绝（403 语义）
%%%   - 无订单订阅者 → 拒绝
%%%   - 有效订单订阅者（subscription_end_at > NOW()）→ 放行
%%%   - 频道 status≠1（禁用/删除）→ 拒绝（即使订单有效）
%%% has_purchased 口径：status=1 AND (subscription_end_at IS NULL OR > NOW())。
%%% DB 不可用时按 TEST_WITH_DB 惯例 skip（PG-absent 运行不得计为通过）。
%%% @end
%%%===================================================================

-define(CID, 881601).
-define(UID_EXPIRED, 881501).
-define(UID_VALID, 881502).
-define(UID_NO_ORDER, 881503).
-define(ALL_UIDS, [?UID_EXPIRED, ?UID_VALID, ?UID_NO_ORDER]).
-define(ORDER_EXPIRED, <<"CH881701EXP">>).
-define(ORDER_VALID, <<"CH881702VAL">>).
-define(SUB_ID_EXPIRED, 881801).
-define(SUB_ID_VALID, 881802).
-define(SUB_ID_NO_ORDER, 881803).

cleanup_test_rows() ->
    lists:foreach(
        fun({Sql, Params}) -> _ = elib_pg:execute(Sql, Params) end,
        [
            {<<"DELETE FROM channel_order WHERE channel_id = ANY($1)">>, [[?CID]]},
            {<<"DELETE FROM channel_subscription WHERE channel_id = ANY($1)">>, [[?CID]]},
            {<<"DELETE FROM channel_admin WHERE channel_id = ANY($1)">>, [[?CID]]},
            {<<"DELETE FROM channel WHERE id = ANY($1)">>, [[?CID]]},
            {<<"DELETE FROM \"user\" WHERE id = ANY($1)">>, [?ALL_UIDS]}
        ]
    ),
    ok.

seed_test_rows() ->
    lists:foreach(
        fun({Sql, Params}) -> {ok, _} = elib_pg:execute(Sql, Params) end,
        [
            {
                <<"INSERT INTO \"user\" (id, account, nickname, password, reg_ip, reg_cosv) VALUES ",
                    "($1,'l2-acc-exp','l2-acc-exp','l2-synthetic','127.0.0.1','l2-synthetic'),",
                    "($2,'l2-acc-val','l2-acc-val','l2-synthetic','127.0.0.1','l2-synthetic'),",
                    "($3,'l2-acc-none','l2-acc-none','l2-synthetic','127.0.0.1','l2-synthetic')">>,
                [?UID_EXPIRED, ?UID_VALID, ?UID_NO_ORDER]
            },
            {
                %% 公开付费频道（C3 组合：visibility=0 / access_type=1 / join_policy=3）
                %% 名称用纯 ASCII（W04.c 教训：SQL 内 CJK 需逐段 /utf8，易踩 22021）
                <<"INSERT INTO channel (id, name, creator_uid, visibility, access_type, join_policy, status) ",
                    "VALUES ($1, 'l2-paid-channel', $2, 0, 1, 3, 1)">>,
                [?CID, ?UID_VALID]
            },
            {
                %% 参数必须连续无跳号：未使用的 $N 会让 PG 报 42P18
                %% indeterminate_datatype（无法推断未出现参数的类型）
                <<"INSERT INTO channel_subscription (id, channel_id, user_id, status) VALUES ",
                    "($1, $2, $3, 1), ($4, $5, $6, 1), ($7, $8, $9, 1)">>,
                [
                    ?SUB_ID_EXPIRED,
                    ?CID,
                    ?UID_EXPIRED,
                    ?SUB_ID_VALID,
                    ?CID,
                    ?UID_VALID,
                    ?SUB_ID_NO_ORDER,
                    ?CID,
                    ?UID_NO_ORDER
                ]
            },
            {
                %% 过期订单：已支付但 subscription_end_at 已过去
                <<"INSERT INTO channel_order (id, channel_id, user_id, order_no, amount, status, ",
                    "payment_method, payment_at, subscription_start_at, subscription_end_at, expires_at) ",
                    "VALUES (881701, $1, $2, $3, 9.90, 1, 'wallet', NOW() - INTERVAL '31 days', ",
                    "NOW() - INTERVAL '31 days', NOW() - INTERVAL '1 day', NOW() + INTERVAL '1 hour')">>,
                [?CID, ?UID_EXPIRED, ?ORDER_EXPIRED]
            },
            {
                %% 有效订单：已支付且订阅期未过
                <<"INSERT INTO channel_order (id, channel_id, user_id, order_no, amount, status, ",
                    "payment_method, payment_at, subscription_start_at, subscription_end_at, expires_at) ",
                    "VALUES (881702, $1, $2, $3, 9.90, 1, 'wallet', NOW() - INTERVAL '1 day', ",
                    "NOW() - INTERVAL '1 day', NOW() + INTERVAL '29 days', NOW() + INTERVAL '1 hour')">>,
                [?CID, ?UID_VALID, ?ORDER_VALID]
            }
        ]
    ),
    ok.

content_access_gate_test_() ->
    {timeout, 180, ?_test(expired_paid_order_subscriber_is_rejected())}.

expired_paid_order_subscriber_is_rejected() ->
    case eunit_runner:eunit_setup_with_db() of
        {ok, _Conn} ->
            try
                cleanup_test_rows(),
                seed_test_rows(),
                run_gate_assertions(),
                cleanup_test_rows()
            catch
                Class:Reason:Stack ->
                    cleanup_test_rows(),
                    erlang:raise(Class, Reason, Stack)
            end;
        {error, Reason} ->
            {skip, "Database connection not available", Reason}
    end.

run_gate_assertions() ->
    %% 过期订单订阅者：is_subscribed 语义下仍是"订阅者"（订阅行在），
    %% 但内容门必须拒绝（403 语义）——付费权益唯一来源是有效订单。
    ?assertEqual(
        {error, <<"付费频道需要先购买"/utf8>>},
        channel_logic_common:ensure_channel_content_access(?UID_EXPIRED, ?CID)
    ),
    %% 无订单订阅者：同样拒绝
    ?assertEqual(
        {error, <<"付费频道需要先购买"/utf8>>},
        channel_logic_common:ensure_channel_content_access(?UID_NO_ORDER, ?CID)
    ),
    %% 对照：有效订单订阅者放行
    ?assertEqual(
        ok,
        channel_logic_common:ensure_channel_content_access(?UID_VALID, ?CID)
    ),
    %% status≠1（禁用/删除）：即使订单有效也拒绝（G-C13 同口径）。
    %% 注意：channel_repo:find_by_id 只取 status=1 行，status=0 的频道在
    %% 内容门处表现为「频道不存在」（不可见=拒绝），而非「已禁用」文案。
    {ok, _} = elib_pg:execute(
        <<"UPDATE channel SET status = 0 WHERE id = $1">>, [?CID]
    ),
    ?assertEqual(
        {error, <<"频道不存在"/utf8>>},
        channel_logic_common:ensure_channel_content_access(?UID_VALID, ?CID)
    ),
    {ok, _} = elib_pg:execute(
        <<"UPDATE channel SET status = 1 WHERE id = $1">>, [?CID]
    ),
    ok.
