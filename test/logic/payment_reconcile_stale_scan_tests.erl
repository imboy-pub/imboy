-module(payment_reconcile_stale_scan_tests).
-compile([nowarn_deprecated_catch]).

%%%===================================================================
%%% @doc G-C06 / G-C07：对账第二遍扫描（只观测，不改任何状态）。
%%%
%%% 判据：
%%%   G-C06 合成「卡 0 超龄」pending 流水 → 第二遍扫描报告精确计数 + 告警指标；
%%%   G-C07 合成 refunding(5) 超龄订单 → 扫描报告精确计数 + 告警指标。
%%% 手法：meck elib_pg / elib_metric，不触真实 PG；elib_pg 不用 passthrough，
%%% 任何未打桩调用（如 execute 写库）直接报错 = 「只观测」的结构化证明。
%%% @end
%%%===================================================================

-include_lib("eunit/include/eunit.hrl").

setup() ->
    meck:new(elib_pg, [no_link, non_strict]),
    meck:new(elib_metric, [passthrough, non_strict]),
    meck:new(payment_transaction_ds, [no_link, passthrough]),
    meck:expect(elib_metric, increment, fun(_N, _V) -> ok end),
    meck:expect(elib_metric, increment, fun(_N, _V, _L) -> ok end),
    ok.

cleanup(_) ->
    catch meck:unload(elib_metric),
    catch meck:unload(elib_pg),
    catch meck:unload(payment_transaction_ds),
    ok.

reconcile_stale_scan_test_() ->
    {foreach, fun setup/0, fun cleanup/1, [
        fun stale_pending_scan_reports_exact_count/0,
        fun stale_pending_scan_passes_window_and_threshold_args/0,
        fun stale_pending_scan_empty_emits_no_metric/0,
        fun stale_refunding_scan_reports_exact_count/0,
        fun stale_refunding_scan_targets_status5_only/0,
        fun scan_failure_does_not_crash_run_hourly/0,
        fun run_hourly_runs_second_pass_and_emits_metrics/0,
        fun observation_only_no_execute/0
    ]}.

metric_names() ->
    [N || {_P, {elib_metric, increment, [N | _]}, _R} <- meck:history(elib_metric)].

%% 打桩：按 SQL 形状分流 —— pending 扫描 / refunding 扫描 / 兜底空集
stub_scan_results(PendingRows, RefundingRows) ->
    meck:expect(elib_pg, query, fun(Sql, _Args) ->
        case
            {
                binary:match(Sql, <<"payment_transaction">>) =/= nomatch,
                binary:match(Sql, <<"status = 5">>) =/= nomatch
            }
        of
            {true, false} -> {ok, PendingRows};
            {false, true} -> {ok, RefundingRows};
            _ -> {ok, []}
        end
    end).

stale_tx_row(TradeNo) ->
    #{
        <<"trade_no">> => TradeNo,
        <<"biz_type">> => 2,
        <<"biz_order_no">> => <<"CH_STALE_1">>
    }.

stale_order_row(OrderNo) ->
    #{
        <<"order_no">> => OrderNo,
        <<"user_id">> => 9001,
        <<"channel_id">> => 77
    }.

%% G-C06：两条卡 0 超龄流水 → {ok, 2}，精确计数 + 告警指标
stale_pending_scan_reports_exact_count() ->
    stub_scan_results([stale_tx_row(<<"PT_S1">>), stale_tx_row(<<"PT_S2">>)], []),
    {ok, 2} = payment_reconcile_logic:scan_stale_pending(
        <<"2026-12-08T00:00:00Z">>, <<"2026-12-08T01:00:00Z">>
    ),
    ?assert(lists:member(payment_reconcile_stale_pending_total, metric_names())).

%% G-C06：窗口参数透传 + 默认阈值 30 分钟（镜像 channel_order_repo 30 分钟语义）
stale_pending_scan_passes_window_and_threshold_args() ->
    stub_scan_results([], []),
    meck:expect(elib_pg, query, fun(Sql, Args) ->
        case binary:match(Sql, <<"payment_transaction">>) =/= nomatch of
            true ->
                [From, To, Minutes] = Args,
                ?assertEqual(<<"2026-12-08T00:00:00Z">>, From),
                ?assertEqual(<<"2026-12-08T01:00:00Z">>, To),
                ?assertEqual(30, Minutes),
                ?assert(binary:match(Sql, <<"status = 0">>) =/= nomatch),
                {ok, []};
            false ->
                {ok, []}
        end
    end),
    {ok, 0} = payment_reconcile_logic:scan_stale_pending(
        <<"2026-12-08T00:00:00Z">>, <<"2026-12-08T01:00:00Z">>
    ).

%% G-C06：0 条不产指标序列（increment 拒绝 Delta=<0 的既有口径）
stale_pending_scan_empty_emits_no_metric() ->
    stub_scan_results([], []),
    {ok, 0} = payment_reconcile_logic:scan_stale_pending(
        <<"2026-12-08T00:00:00Z">>, <<"2026-12-08T01:00:00Z">>
    ),
    ?assertNot(lists:member(payment_reconcile_stale_pending_total, metric_names())).

%% G-C07：一条 refunding 超龄订单 → {ok, 1}，精确计数 + 告警指标
stale_refunding_scan_reports_exact_count() ->
    stub_scan_results([], [stale_order_row(<<"CH_R1">>)]),
    {ok, 1} = payment_reconcile_logic:scan_stale_refunding(),
    ?assert(lists:member(payment_reconcile_stale_refunding_total, metric_names())).

%% G-C07：SQL 必须锚定 status = 5（refunding），不误报其他状态
stale_refunding_scan_targets_status5_only() ->
    meck:expect(elib_pg, query, fun(Sql, Args) ->
        case binary:match(Sql, <<"status = 5">>) =/= nomatch of
            true ->
                ?assert(binary:match(Sql, <<"channel_order">>) =/= nomatch),
                ?assertEqual([30], Args),
                {ok, [stale_order_row(<<"CH_R1">>)]};
            false ->
                {ok, []}
        end
    end),
    {ok, 1} = payment_reconcile_logic:scan_stale_refunding().

%% 扫描崩溃不得掀掉对账 job（一条脏查询让每小时对账停摆 = 不可接受）
scan_failure_does_not_crash_run_hourly() ->
    meck:expect(payment_transaction_ds, reconcile_list, fun(_F, _T, _S) -> {ok, []} end),
    meck:expect(elib_pg, query, fun(_Sql, _Args) ->
        meck:exception(error, boom)
    end),
    ?assertEqual(ok, payment_reconcile_logic:run_hourly(3)),
    ?assert(lists:member(payment_reconcile_error_total, metric_names())).

%% do_run 第二遍扫描接线：主对账（reconcile_list）与两个扫描同轮发生
run_hourly_runs_second_pass_and_emits_metrics() ->
    meck:expect(payment_transaction_ds, reconcile_list, fun(_F, _T, _S) -> {ok, []} end),
    stub_scan_results([stale_tx_row(<<"PT_S1">>)], [stale_order_row(<<"CH_R1">>)]),
    ?assertEqual(ok, payment_reconcile_logic:run_hourly(3)),
    ?assert(lists:member(payment_reconcile_run_total, metric_names())),
    ?assert(lists:member(payment_reconcile_stale_pending_total, metric_names())),
    ?assert(lists:member(payment_reconcile_stale_refunding_total, metric_names())).

%% 只观测：全程不得有任何写库调用（elib_pg 未打桩 execute → 一旦调用即报错）
observation_only_no_execute() ->
    stub_scan_results([stale_tx_row(<<"PT_S1">>)], [stale_order_row(<<"CH_R1">>)]),
    {ok, 1} = payment_reconcile_logic:scan_stale_pending(
        <<"2026-12-08T00:00:00Z">>, <<"2026-12-08T01:00:00Z">>
    ),
    {ok, 1} = payment_reconcile_logic:scan_stale_refunding(),
    ?assertEqual(0, meck:num_calls(elib_pg, execute, '_')),
    ?assertEqual(0, meck:num_calls(elib_pg, execute_count, '_')).
