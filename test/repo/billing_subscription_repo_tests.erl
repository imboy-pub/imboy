-module(billing_subscription_repo_tests).
-include_lib("eunit/include/eunit.hrl").
-include("eunit_setup.hrl").

%%%===================================================================
%%% G-B04：读时惰性过期 —— current_period_end 已过的订阅不得再算「活跃」
%%%
%%% 一期方案：不加定时任务、不写 status、不删代码；find_active_by_billing_group
%%% 在 SQL 侧比对 current_period_end >= NOW()，过期行读时即不返回。
%%% current_period_end IS NULL（历史行无周期口径）按不可判定处理，保持
%%% 返回（不扩大误杀面；trial 重刷/升降级边界不在本 gap 范围）。
%%%===================================================================

%% 毫秒时间戳 → timestamptz SQL 字面量（与 repo renew 同一换算口径）
period_ts_sql(Ms) ->
    <<"to_timestamp(", (integer_to_binary(Ms))/binary, "::bigint/1000.0)">>.

%% 每次运行唯一的 billing_group_id：unique_integer 只在单 VM 内单调，一次性库会
%% 跨运行残留行，叠加 system_time 保证跨运行不撞 uniq_billing_sub_active。
unique_billing_group_id() ->
    erlang:system_time(millisecond) + erlang:unique_integer([positive, monotonic]).

%% 建订阅行（每用例唯一 billing_group_id，避开 uniq_billing_sub_active 部分唯一索引）
create_sub(BillingGroupId, OwnerUid, StartMs, EndMs) ->
    billing_subscription_repo:create(#{
        <<"billing_group_id">> => BillingGroupId,
        <<"owner_uid">> => OwnerUid,
        <<"plan_id">> => 1,
        <<"status">> => 1,
        <<"current_period_start">> => {raw, period_ts_sql(StartMs)},
        <<"current_period_end">> => {raw, period_ts_sql(EndMs)},
        <<"auto_renew">> => true
    }).

legacy_invoice_not_reissued_test_() ->
    ?TEST_WITH_DB_TIMEOUT(60, fun() ->
        Start = 1800000000000,
        End = Start + 86400000,
        BillingGroup = unique_billing_group_id(),
        {ok, SubId} = create_sub(BillingGroup, 1, Start + 744, End),
        Legacy = #{
            invoice_no => integer_to_binary(BillingGroup),
            subscription_id => SubId,
            amount => 100,
            period_start => Start,
            period_end => End
        },
        {ok, _} = billing_invoice_repo:create(Legacy),
        Next = Legacy#{
            invoice_no => integer_to_binary(unique_billing_group_id()), period_start => Start + 744
        },
        ?assertEqual({error, duplicate}, billing_invoice_repo:create(Next)),
        ?assertEqual(1, length(billing_invoice_repo:list_by_subscription(SubId)))
    end).

period_precision_test_() ->
    ?TEST_WITH_DB_TIMEOUT(60, fun() ->
        Start = 1800000000744,
        End = Start + 86400000,
        BillingGroup = unique_billing_group_id(),
        {ok, SubId} = create_sub(BillingGroup, 1, Start, End),
        {ok, 1} = billing_subscription_repo:renew(SubId, Start, End),
        Sub = billing_subscription_repo:find_by_id(SubId),
        Invoice = #{
            invoice_no => integer_to_binary(BillingGroup),
            subscription_id => SubId,
            amount => 100,
            period_start => Start,
            period_end => End
        },
        {ok, Id} = billing_invoice_repo:create(Invoice),
        Row = billing_invoice_repo:find_by_id(Id),
        ?assertEqual(Start, elib_dt:rfc3339_to(maps:get(<<"period_start">>, Row), millisecond)),
        ?assertEqual(End, elib_dt:rfc3339_to(maps:get(<<"period_end">>, Row), millisecond)),
        ?assertEqual(maps:get(<<"period_end">>, Row), maps:get(<<"current_period_end">>, Sub)),
        ?assertEqual(maps:get(<<"period_start">>, Row), maps:get(<<"current_period_start">>, Sub))
    end).

billing_group_owner_and_uniqueness_test_() ->
    ?TEST_WITH_DB_TIMEOUT(60, fun() ->
        Group = unique_billing_group_id(),
        Other = unique_billing_group_id(),
        Start = erlang:system_time(millisecond),
        End = Start + 86400000,
        {ok, Id} = create_sub(Group, 42401, Start, End),
        {ok, _} = create_sub(Other, 42401, Start, End),
        ?assertEqual({error, duplicate}, create_sub(Group, 42402, Start, End)),
        Sub = billing_logic:current_subscription(Group),
        ?assertEqual(Id, maps:get(<<"id">>, Sub)),
        ?assertEqual(42401, maps:get(<<"owner_uid">>, Sub)),
        ?assertEqual(Group, maps:get(<<"billing_group_id">>, Sub)),
        ?assertNot(maps:is_key(<<"tenant_id">>, Sub)),
        {ok, #{list := [Row]}} = billing_logic:list_subscriptions_page(
            #{billing_group_id => Group}, 1, 10
        ),
        ?assertEqual(Id, maps:get(<<"id">>, Row))
    end).

find_active_by_billing_group_excludes_expired_test_() ->
    ?TEST_WITH_DB_TIMEOUT(60, fun() ->
        NowMs = erlang:system_time(millisecond),
        DayMs = 86400000,
        %% 已过期：周期已结束（行内 status 仍=1 —— 惰性方案不写库）
        ExpiredBillingGroup = unique_billing_group_id(),
        {ok, _} = create_sub(ExpiredBillingGroup, 42401, NowMs - 2 * DayMs, NowMs - DayMs),
        %% G-B04：过期订阅不得再被 find_active_by_billing_group 当作活跃返回
        ?assertEqual(
            #{}, billing_subscription_repo:find_active_by_billing_group(ExpiredBillingGroup)
        ),
        %% 对照组：未到期订阅仍正常返回（修复不得误伤活跃读取）
        ActiveBillingGroup = unique_billing_group_id(),
        {ok, _} = create_sub(ActiveBillingGroup, 42402, NowMs, NowMs + 30 * DayMs),
        Active = billing_subscription_repo:find_active_by_billing_group(ActiveBillingGroup),
        ?assert(maps:size(Active) > 0),
        ?assertEqual(ActiveBillingGroup, maps:get(<<"billing_group_id">>, Active))
    end).

%%%===================================================================
%%% @doc billing_subscription Repo 选列回归测试（C0-CONTRACT-01）
%%%
%%% 背景（真 bug）：C0-BILL-01 通过迁移 00000050 给 billing_subscription 加了
%%% owner_uid 并接上 fail-closed 归属校验，但 repo 的 ?COLUMNS 没同步加该列 ——
%%% find_by_id/find_active_by_billing_group/page 选出来的 map 里根本没有 owner_uid，
%%% billing_logic:assert_owner/2 与 billing_handler:sub_owned_by/2 读到默认 0，
%%% 于是**合法订阅人**的 renew/cancel/usage/quota/invoice 全部 403，
%%% GET /billing/subscription 恒返回 {}。
%%%
%%% 既有单测把 billing_subscription_ds:find_by_id/1 整个 mock 掉，
%%% 因此完全看不到这条 SQL 少选列 —— 用选列断言把契约锁在 repo 层。
%%% @end
%%%===================================================================

%% 归属校验与对外契约依赖的列，任何一个漏选都会造成线上静默故障
columns_cover_contract_fields_test_() ->
    ?TEST_SIMPLE(fun() ->
        Cols = billing_subscription_repo:columns(),
        Required = [
            <<"id">>,
            <<"billing_group_id">>,
            <<"plan_id">>,
            %% 授权依据：缺列 = 所有归属校验 fail-closed 误杀
            <<"owner_uid">>,
            <<"status">>,
            <<"current_period_start">>,
            <<"current_period_end">>,
            <<"auto_renew">>
        ],
        [
            ?assertNotEqual(nomatch, binary:match(Cols, C))
         || C <- Required
        ],
        ok
    end).

%% 选列必须是逗号分隔的裸列名，不得退化成 SELECT *（新增敏感列会自动外泄）
columns_not_wildcard_test_() ->
    ?TEST_SIMPLE(fun() ->
        Cols = billing_subscription_repo:columns(),
        ?assertEqual(nomatch, binary:match(Cols, <<"*">>)),
        ?assert(byte_size(Cols) > 0)
    end).
