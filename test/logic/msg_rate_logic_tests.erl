-module(msg_rate_logic_tests).
-include_lib("eunit/include/eunit.hrl").

%%% @doc msg_rate_logic 模块测试

%% @doc 确保测试前初始化 ETS 表
setup() ->
    msg_rate_logic:init_table(),
    ok.

cleanup(_) ->
    %% 清空 ETS 表
    true = ets:delete_all_objects(msg_rate_counter),
    true = ets:delete_all_objects(msg_rate_muted),
    ok.

%% @doc 正常消息通过
normal_message_pass_test_() ->
    {setup, fun setup/0, fun cleanup/1, fun(_) ->
        [?_assertEqual(ok, msg_rate_logic:check_and_record(1001))]
    end}.

%% @doc 未被禁言的用户
not_muted_test_() ->
    {setup, fun setup/0, fun cleanup/1, fun(_) ->
        [?_assertEqual(false, msg_rate_logic:is_muted(2001))]
    end}.

%% @doc 超过警告阈值（960 条/分钟）
warning_threshold_test_() ->
    {setup, fun setup/0, fun cleanup/1, fun(_) ->
        Uid = 3001,
        %% 发送 960 条消息，不触发警告
        lists:foreach(
            fun(_) ->
                msg_rate_logic:check_and_record(Uid)
            end,
            lists:seq(1, 959)
        ),
        ?assertEqual(ok, msg_rate_logic:check_and_record(Uid)),
        %% 第 961 条应触发警告
        Result = msg_rate_logic:check_and_record(Uid),
        [?_assertEqual({warning, 961}, Result)]
    end}.

%% @doc 超过禁言阈值（1200 条/分钟）
mute_threshold_test_() ->
    {setup, fun setup/0, fun cleanup/1, fun(_) ->
        Uid = 4001,
        %% 发送 1200 条消息
        lists:foreach(
            fun(_) ->
                msg_rate_logic:check_and_record(Uid)
            end,
            lists:seq(1, 1199)
        ),
        ?assertEqual({warning, 1200}, msg_rate_logic:check_and_record(Uid)),
        %% 第 1201 条应触发禁言
        Result = msg_rate_logic:check_and_record(Uid),
        [
            ?_assertEqual({error, muted}, Result),
            ?_assertEqual(true, msg_rate_logic:is_muted(Uid))
        ]
    end}.

%% @doc 被禁言后继续发消息被拒绝
muted_user_rejected_test_() ->
    {setup, fun setup/0, fun cleanup/1, fun(_) ->
        Uid = 5001,
        %% 发送 1201 条消息触发禁言
        lists:foreach(
            fun(_) ->
                msg_rate_logic:check_and_record(Uid)
            end,
            lists:seq(1, 1201)
        ),
        %% 后续消息应被拒绝
        Result = msg_rate_logic:check_and_record(Uid),
        [?_assertEqual({error, muted}, Result)]
    end}.

%% @doc 禁言时间到期自动解除
mute_expiry_test_() ->
    {setup, fun setup/0, fun cleanup/1, fun(_) ->
        Uid = 6001,
        %% 手动设置一个已过期的禁言记录
        ets:insert(msg_rate_muted, {Uid, erlang:system_time(millisecond) - 1000}),
        %% 禁言应已过期
        [?_assertEqual(false, msg_rate_logic:is_muted(Uid))]
    end}.

%% @doc 手动解除禁言
manual_unmute_test_() ->
    {setup, fun setup/0, fun cleanup/1, fun(_) ->
        Uid = 7001,
        %% 手动设置禁言（未来时间）
        ets:insert(msg_rate_muted, {Uid, erlang:system_time(millisecond) + 300000}),
        ?assertEqual(true, msg_rate_logic:is_muted(Uid)),
        %% 手动解除
        ok = msg_rate_logic:unmute(Uid),
        [?_assertEqual(false, msg_rate_logic:is_muted(Uid))]
    end}.

%% @doc unmute 不存在的用户不报错
unmute_nonexistent_test_() ->
    {setup, fun setup/0, fun cleanup/1, fun(_) ->
        [?_assertEqual(ok, msg_rate_logic:unmute(99999))]
    end}.

%% @doc 窗口重置：reset_counters 清零后，此前累积到警告档的用户重新放行
window_reset_test_() ->
    {setup, fun setup/0, fun cleanup/1, fun(_) ->
        Uid = 8001,
        %% 累积到超过警告阈值（961 条 → 第 961 条 warning）
        lists:foreach(
            fun(_) ->
                msg_rate_logic:check_and_record(Uid)
            end,
            lists:seq(1, 961)
        ),
        ?assertMatch({warning, _}, msg_rate_logic:check_and_record(Uid)),
        %% 窗口重置（定时器每分钟做同样的事）
        ok = msg_rate_logic:reset_counters(),
        %% 计数归零 → 重新放行
        [?_assertEqual(ok, msg_rate_logic:check_and_record(Uid))]
    end}.

explicit_thresholds_test_() ->
    {setup, fun setup/0, fun cleanup/1, fun(_) ->
        [?_test(check_explicit_thresholds())]
    end}.

check_explicit_thresholds() ->
    Saved = [
        {K, application:get_env(imboy, K)}
     || K <- [msg_rate_warn_threshold, msg_rate_mute_threshold]
    ],
    try
        ok = application:set_env(imboy, msg_rate_warn_threshold, 1),
        ok = application:set_env(imboy, msg_rate_mute_threshold, 2),
        ?assertEqual(ok, msg_rate_logic:check_and_record(9001)),
        ?assertMatch({warning, _}, msg_rate_logic:check_and_record(9001)),
        ?assertEqual({error, muted}, msg_rate_logic:check_and_record(9001))
    after
        lists:foreach(
            fun
                ({K, undefined}) -> application:unset_env(imboy, K);
                ({K, {ok, V}}) -> application:set_env(imboy, K, V)
            end,
            Saved
        )
    end.
