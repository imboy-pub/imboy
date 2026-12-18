%% @doc 消息发送性能测试
%% 测试范围：
%% - 单聊消息发送性能
%% - 群聊消息发送性能
%% - 批量消息发送性能
%% - 消息查询性能
-module(msg_send_performance_tests).

-include_lib("eunit/include/eunit.hrl").

%% 性能阈值定义

% 单条消息最大耗时 100ms
-define(MAX_SINGLE_MSG_TIME_MS, 100).
% 批量100条消息最大耗时 5s
-define(MAX_BATCH_MSG_TIME_MS, 5000).
% 查询最大耗时 200ms
-define(MAX_QUERY_TIME_MS, 200).
% 批量测试数量
-define(BATCH_COUNT, 100).

%% 测试夹具
msg_performance_test_() ->
    {foreach, fun setup/0, fun cleanup/1, [
        %% 外层预算允许完成测量；性能是否达标仍由原耗时断言判断。
        {"单聊消息发送性能", {timeout, 30, fun test_c2c_send_performance/0}},
        {"群聊消息发送性能", {timeout, 30, fun test_c2g_send_performance/0}},
        {"批量消息发送性能", {timeout, 30, fun test_batch_send_performance/0}},
        %% 50 条消息的落库轮询最多 sleep 50s；性能断言仍为每次平均 <= 200ms。
        {"消息查询性能", {timeout, 90, fun test_query_performance/0}},
        {"并发发送性能", {timeout, 30, fun test_concurrent_send_performance/0}}
    ]}.

setup() ->
    _ = eunit_runner:eunit_setup(),
    application:set_env(imboy, env, test),
    case eunit_runner:eunit_try_db() of
        {ok, _Driver, _Conn} -> ok;
        {error, _Reason} -> throw({skip, "Database not available"})
    end,
    % 性能测试会连发大量消息，提高限流阈值避免触发 auto-mute（60 条/分钟默认值）。
    % 否则 check_and_record 返回 {error, muted} → 消息被 rate_limited，测的是限流而非性能。
    application:set_env(imboy, msg_rate_mute_threshold, 100000),
    application:set_env(imboy, msg_rate_warn_threshold, 100000),
    % 创建测试用户
    {ok, User1} = create_test_user(<<"perf_user1">>),
    {ok, User2} = create_test_user(<<"perf_user2">>),
    % 创建好友关系
    ok = ensure_friends(User1, User2),
    % 创建测试群组
    {ok, Group} = create_test_group(User1, <<"perf_test_group">>),
    ok = group_member_ds:add_member(Group, User2),
    Wal = wal_eunit_support:install([User1, User2]),
    ok = wal_eunit_support:prepare_group(Group),
    Context = #{
        user1 => User1,
        user2 => User2,
        group => Group,
        wal => Wal,
        msg_ids => []
    },
    persistent_term:put({?MODULE, test_context}, Context),
    Context.

cleanup(Context) ->
    %% 还原 setup 抬高的限流阈值，防止污染同 VM 后续模块
    application:unset_env(imboy, msg_rate_mute_threshold),
    application:unset_env(imboy, msg_rate_warn_threshold),
    wal_eunit_support:cleanup(maps:get(wal, Context)),
    persistent_term:erase({?MODULE, test_context}),
    ok.

%% ===================================================================
%% 测试用例
%% ===================================================================

test_c2c_send_performance() ->
    Context = get_context(),
    User1 = maps:get(user1, Context),
    User2 = maps:get(user2, Context),
    Wal = maps:get(wal, Context),

    % 发送100条单聊消息，计算平均耗时
    Times = lists:map(
        fun(N) ->
            MsgId = integer_to_binary(elib_tsid:generate(msg_c2c)),
            MsgData = wal_eunit_support:c2c_data(
                User1,
                User2,
                #{<<"text">> => iolist_to_binary([integer_to_binary(N), <<"性能测试消息"/utf8>>])},
                Wal
            ),

            StartTime = erlang:monotonic_time(millisecond),
            ok = msg_c2c_logic:c2c(MsgId, User1, MsgData),
            EndTime = erlang:monotonic_time(millisecond),
            wal_eunit_support:flush_acks(),

            EndTime - StartTime
        end,
        lists:seq(1, ?BATCH_COUNT)
    ),

    % 计算统计数据
    AvgTime = lists:sum(Times) / length(Times),
    MaxTime = lists:max(Times),
    MinTime = lists:min(Times),

    % 输出性能报告
    io:format("~n单聊消息发送性能报告:~n"),
    io:format("  总消息数: ~p~n", [?BATCH_COUNT]),
    io:format("  平均耗时: ~.2f ms~n", [AvgTime]),
    io:format("  最大耗时: ~p ms~n", [MaxTime]),
    io:format("  最小耗时: ~p ms~n", [MinTime]),

    % 验证性能阈值
    ?assert(AvgTime =< ?MAX_SINGLE_MSG_TIME_MS, "单聊消息平均耗时超过阈值"),

    ok.

test_c2g_send_performance() ->
    Context = get_context(),
    User1 = maps:get(user1, Context),
    Group = maps:get(group, Context),
    Wal = maps:get(wal, Context),

    % 发送100条群聊消息，计算平均耗时
    Measurements = lists:map(
        fun(N) ->
            MsgId = integer_to_binary(elib_tsid:generate(msg_c2g)),
            MsgData = wal_eunit_support:c2g_data(
                User1,
                Group,
                #{<<"text">> => <<(integer_to_binary(N))/binary, "群聊性能测试"/utf8>>},
                Wal
            ),

            StartTime = erlang:monotonic_time(millisecond),
            ok = msg_c2g_logic:c2g(MsgId, User1, MsgData),
            EndTime = erlang:monotonic_time(millisecond),
            wal_eunit_support:flush_acks(),

            {EndTime - StartTime, MsgId}
        end,
        lists:seq(1, ?BATCH_COUNT)
    ),

    {Times, MsgIds} = lists:unzip(Measurements),
    lists:foreach(fun(Id) -> wait_for_group_msg(Id, 100) end, MsgIds),

    % 计算统计数据
    AvgTime = lists:sum(Times) / length(Times),
    MaxTime = lists:max(Times),
    MinTime = lists:min(Times),

    % 输出性能报告
    io:format("~n群聊消息发送性能报告:~n"),
    io:format("  总消息数: ~p~n", [?BATCH_COUNT]),
    io:format("  平均耗时: ~.2f ms~n", [AvgTime]),
    io:format("  最大耗时: ~p ms~n", [MaxTime]),
    io:format("  最小耗时: ~p ms~n", [MinTime]),

    % 验证性能阈值
    ?assert(AvgTime =< ?MAX_SINGLE_MSG_TIME_MS, "群聊消息平均耗时超过阈值"),

    ok.

test_batch_send_performance() ->
    Context = get_context(),
    User1 = maps:get(user1, Context),
    User2 = maps:get(user2, Context),
    Wal = maps:get(wal, Context),

    % 批量发送消息
    StartTime = erlang:monotonic_time(millisecond),

    MsgIds = lists:map(
        fun(N) ->
            MsgId = integer_to_binary(elib_tsid:generate(msg_c2c)),
            MsgData = wal_eunit_support:c2c_data(
                User1,
                User2,
                #{<<"text">> => <<(integer_to_binary(N))/binary, "批量测试"/utf8>>},
                Wal
            ),
            ok = msg_c2c_logic:c2c(MsgId, User1, MsgData),
            MsgId
        end,
        lists:seq(1, ?BATCH_COUNT)
    ),

    EndTime = erlang:monotonic_time(millisecond),
    wal_eunit_support:flush_acks(),
    TotalTime = EndTime - StartTime,

    % 输出性能报告
    io:format("~n批量消息发送性能报告:~n"),
    io:format("  总消息数: ~p~n", [?BATCH_COUNT]),
    io:format("  总耗时: ~p ms~n", [TotalTime]),
    io:format("  吞吐量: ~.2f msg/s~n", [?BATCH_COUNT * 1000 / TotalTime]),

    % 验证性能阈值
    ?assert(TotalTime =< ?MAX_BATCH_MSG_TIME_MS, "批量消息发送耗时超过阈值"),

    % 保存消息ID供后续测试使用
    put(batch_msg_ids, MsgIds),

    ok.

test_query_performance() ->
    Context = get_context(),
    User1 = maps:get(user1, Context),
    User2 = maps:get(user2, Context),
    Wal = maps:get(wal, Context),

    % 先发送一些消息
    MsgIds = lists:map(
        fun(N) ->
            MsgId = integer_to_binary(elib_tsid:generate(msg_c2c)),
            MsgData = wal_eunit_support:c2c_data(
                User1,
                User2,
                #{<<"text">> => <<(integer_to_binary(N))/binary, "查询测试"/utf8>>},
                Wal
            ),
            ok = msg_c2c_logic:c2c(MsgId, User1, MsgData),
            MsgId
        end,
        lists:seq(1, 50)
    ),
    wal_eunit_support:flush_acks(),

    % 消息发送走异步暂存（stage → msg_store_worker 批量落库），查询前必须先等
    % staging 写入 msg_c2c，否则立即 find_msg_by_id 会 {error, not_found}。
    % 主动 kick worker 触发一轮 drain，再轮询等待全部消息可查。
    catch gen_statem:cast(msg_store_worker, kick),
    lists:foreach(
        fun(MsgId) ->
            wait_for_msg(MsgId, 100)
        end,
        MsgIds
    ),

    % 测试单条消息查询性能
    QueryTimes = lists:map(
        fun(MsgId) ->
            StartTime = erlang:monotonic_time(millisecond),
            {ok, _} = msg_c2c_repo:find_msg_by_id(MsgId),
            EndTime = erlang:monotonic_time(millisecond),
            EndTime - StartTime
        end,
        MsgIds
    ),

    AvgQueryTime = lists:sum(QueryTimes) / length(QueryTimes),

    % 输出性能报告
    io:format("~n消息查询性能报告:~n"),
    io:format("  查询次数: ~p~n", [length(MsgIds)]),
    io:format("  平均耗时: ~.2f ms~n", [AvgQueryTime]),

    % 验证性能阈值
    ?assert(AvgQueryTime =< ?MAX_QUERY_TIME_MS, "消息查询平均耗时超过阈值"),

    ok.

test_concurrent_send_performance() ->
    Context = get_context(),
    User1 = maps:get(user1, Context),
    User2 = maps:get(user2, Context),
    Wal = maps:get(wal, Context),

    % 并发发送消息
    ConcurrentCount = 50,
    StartTime = erlang:monotonic_time(millisecond),
    Results = concurrent_results(
        ConcurrentCount,
        fun(N) ->
            MsgId = integer_to_binary(elib_tsid:generate(msg_c2c)),
            MsgData = wal_eunit_support:c2c_data(
                User1,
                User2,
                #{<<"text">> => <<(integer_to_binary(N))/binary, "并发测试"/utf8>>},
                Wal
            ),
            msg_c2c_logic:c2c(MsgId, User1, MsgData)
        end,
        10000
    ),

    EndTime = erlang:monotonic_time(millisecond),
    TotalTime = EndTime - StartTime,

    % 统计成功数量
    SuccessCount = length(lists:filter(fun(R) -> R =:= ok end, Results)),

    % 输出性能报告
    io:format("~n并发发送性能报告:~n"),
    io:format("  并发数: ~p~n", [ConcurrentCount]),
    io:format("  总耗时: ~p ms~n", [TotalTime]),
    io:format("  成功数: ~p~n", [SuccessCount]),
    io:format("  吞吐量: ~.2f msg/s~n", [SuccessCount * 1000 / TotalTime]),

    % 验证性能
    ?assert(SuccessCount >= ConcurrentCount * 0.95, "并发发送成功率低于95%"),

    ok.

%% One bounded owner monitors the caller and every worker. Cleanup completes
%% before results/errors return; caller death also reaps workers before owner exit.
%% The outer EUnit budget includes cleanup; business assertions above are unchanged.
concurrent_results(Count, Task, TimeoutMs) ->
    concurrent_results(Count, Task, TimeoutMs, fun erlang:spawn_monitor/1).

concurrent_results(Count, Task, TimeoutMs, Spawn) ->
    Caller = self(),
    Ref = make_ref(),
    {Owner, Monitor} = spawn_monitor(fun() ->
        concurrent_owner(Caller, Ref, Count, Task, TimeoutMs, Spawn)
    end),
    receive
        {Ref, Result} ->
            receive
                {'DOWN', Monitor, process, Owner, normal} -> ok;
                {'DOWN', Monitor, process, Owner, Reason} -> error({worker_owner_failed, Reason})
            after 5000 -> error(worker_owner_cleanup_timeout)
            end,
            case Result of
                {ok, Values} -> Values;
                {raised, Class, Reason0, Stack} -> erlang:raise(Class, Reason0, Stack)
            end;
        {'DOWN', Monitor, process, Owner, Reason} ->
            error({worker_owner_failed, Reason})
    end.

concurrent_owner(Caller, Ref, Count, Task, TimeoutMs, Spawn) ->
    CallerMonitor = erlang:monitor(process, Caller),
    Owner = self(),
    WorkerKey = {Ref, owned_workers},
    put(WorkerKey, []),
    Result =
        try
            Workers = [
                begin
                    {Pid, Monitor} = Spawn(fun() -> Owner ! {Ref, result, self(), Task(N)} end),
                    put(WorkerKey, [{Pid, Monitor, N} | get(WorkerKey)]),
                    {Pid, Monitor, N}
                end
             || N <- lists:seq(1, Count)
            ],
            Pending = maps:from_list([{Pid, N} || {Pid, _, N} <- Workers]),
            Deadline = erlang:monotonic_time(millisecond) + TimeoutMs,
            Values = collect_concurrent(Ref, CallerMonitor, Pending, #{}, Deadline),
            {ok, [maps:get(N, Values) || N <- lists:seq(1, Count)]}
        catch
            Class:Reason:Stack -> {raised, Class, Reason, Stack}
        after
            try
                stop_concurrent_workers(erase(WorkerKey))
            after
                erlang:demonitor(CallerMonitor, [flush])
            end
        end,
    Caller ! {Ref, Result}.

collect_concurrent(_, _, Pending, Values, _) when map_size(Pending) =:= 0 -> Values;
collect_concurrent(Ref, CallerMonitor, Pending, Values, Deadline) ->
    Remaining = max(0, Deadline - erlang:monotonic_time(millisecond)),
    receive
        {Ref, result, Pid, Value} ->
            {N, Rest} = maps:take(Pid, Pending),
            collect_concurrent(Ref, CallerMonitor, Rest, Values#{N => Value}, Deadline);
        {'DOWN', CallerMonitor, process, _, _} ->
            error(concurrent_caller_exited);
        {'DOWN', _, process, Pid, Reason} ->
            case maps:find(Pid, Pending) of
                {ok, N} -> error({concurrent_worker_failed, N, Reason});
                error -> collect_concurrent(Ref, CallerMonitor, Pending, Values, Deadline)
            end
    after Remaining -> error(concurrent_workers_timeout)
    end.

stop_concurrent_workers(Workers) ->
    Live = [{Pid, Monitor} || {Pid, Monitor, _} <- Workers, is_process_alive(Pid)],
    [exit(Pid, kill) || {Pid, _} <- Live],
    Deadline = erlang:monotonic_time(millisecond) + 5000,
    Missing = lists:foldl(
        fun({Pid, Monitor}, Acc) ->
            Remaining = max(0, Deadline - erlang:monotonic_time(millisecond)),
            receive
                {'DOWN', Monitor, process, Pid, _} -> Acc
            after Remaining -> [Pid | Acc]
            end
        end,
        [],
        Live
    ),
    [erlang:demonitor(Monitor, [flush]) || {_, Monitor, _} <- Workers],
    case Missing of
        [] -> ok;
        _ -> error({worker_cleanup_timeout, Missing})
    end.

concurrent_workers_normal_test() ->
    ?assertEqual(lists:seq(1, 50), concurrent_results(50, fun(N) -> N end, 1000)).

concurrent_workers_timeout_cleanup_test() ->
    Observer = self(),
    Ref = make_ref(),
    Task = fun(_) ->
        receive
            stop -> ok
        end
    end,
    ?assertError(
        concurrent_workers_timeout,
        concurrent_results(3, Task, 25, observed_spawner(Observer, Ref))
    ),
    assert_workers_dead(collect_test_workers(Ref, 3)).

concurrent_workers_exception_cleanup_test() ->
    Observer = self(),
    Ref = make_ref(),
    Task = fun(N) ->
        case N of
            1 ->
                exit(worker_boom);
            _ ->
                receive
                    stop -> ok
                end
        end
    end,
    ?assertError(
        {concurrent_worker_failed, 1, worker_boom},
        concurrent_results(3, Task, 1000, observed_spawner(Observer, Ref))
    ),
    assert_workers_dead(collect_test_workers(Ref, 3)).

concurrent_workers_spawn_failure_cleanup_test() ->
    Observer = self(),
    Ref = make_ref(),
    Spawn0 = observed_spawner(Observer, Ref),
    Spawn = fun(Fun) ->
        case get({Ref, spawn_count}) of
            2 ->
                error(system_limit);
            Old ->
                put(
                    {Ref, spawn_count},
                    case Old of
                        undefined -> 1;
                        N -> N + 1
                    end
                ),
                Spawn0(Fun)
        end
    end,
    ?assertError(
        system_limit,
        concurrent_results(
            3,
            fun(_) ->
                receive
                    stop -> ok
                end
            end,
            1000,
            Spawn
        )
    ),
    assert_workers_dead(collect_test_workers(Ref, 2)).

concurrent_workers_caller_exit_cleanup_test() ->
    Observer = self(),
    Ref = make_ref(),
    Task = fun(_) ->
        receive
            stop -> ok
        end
    end,
    {Caller, CallerMonitor} = spawn_monitor(fun() ->
        concurrent_results(3, Task, 10000, observed_spawner(Observer, Ref))
    end),
    Workers = collect_test_workers(Ref, 3),
    [Owner] = lists:usort(
        lists:append([
            begin
                {monitored_by, Pids} = process_info(Pid, monitored_by),
                Pids
            end
         || Pid <- Workers
        ])
    ),
    OwnerMonitor = erlang:monitor(process, Owner),
    WorkerMonitors = [{Pid, erlang:monitor(process, Pid)} || Pid <- Workers],
    exit(Caller, kill),
    receive
        {'DOWN', CallerMonitor, process, Caller, killed} -> ok
    after 1000 -> error(caller_not_stopped)
    end,
    [
        receive
            {'DOWN', M, process, Pid, _} -> ok
        after 5000 -> error(worker_leaked)
        end
     || {Pid, M} <- WorkerMonitors
    ],
    receive
        {'DOWN', OwnerMonitor, process, Owner, normal} -> ok
    after 5000 -> error(worker_owner_leaked)
    end,
    assert_workers_dead(Workers).

%% Deterministic readiness handshake: tests know every spawned process exists
%% before measuring timeout/exception cleanup, without scheduler-dependent sleep.
observed_spawner(Observer, Ref) ->
    fun(Fun) ->
        Owner = self(),
        {Pid, Monitor} = spawn_monitor(fun() ->
            Owner ! {Ref, ready, self()},
            receive
                {Ref, run} -> Fun()
            end
        end),
        receive
            {Ref, ready, Pid} -> ok
        after 5000 ->
            exit(Pid, kill),
            receive
                {'DOWN', Monitor, process, Pid, _} -> ok
            end,
            error(worker_readiness_timeout)
        end,
        Observer ! {Ref, Pid},
        Pid ! {Ref, run},
        {Pid, Monitor}
    end.

collect_test_workers(_, 0) ->
    [];
collect_test_workers(Ref, N) ->
    receive
        {Ref, Pid} -> [Pid | collect_test_workers(Ref, N - 1)]
    after 1000 -> error(worker_start_missing)
    end.
assert_workers_dead(Workers) ->
    [?assertNot(is_process_alive(Pid)) || Pid <- Workers],
    ok.

%% ===================================================================
%% 辅助函数
%% ===================================================================

get_context() ->
    persistent_term:get({?MODULE, test_context}).

ensure_friends(User1, User2) ->
    NowTs = elib_dt:now(),
    ok = friend_ds:confirm_friend(
        friend_ds:is_friend(User1, User2),
        User1,
        User2,
        <<>>,
        #{<<"is_from">> => 1, <<"source">> => <<"test">>},
        <<>>,
        NowTs
    ),
    ok = friend_ds:confirm_friend(
        friend_ds:is_friend(User2, User1),
        User2,
        User1,
        <<>>,
        #{<<"source">> => <<"test">>},
        <<>>,
        NowTs
    ),
    ok = friend_ds:invalidate_cache(User1, User2),
    imboy_cache:flush({check_relationship3, User1, User2}),
    imboy_cache:flush({check_relationship3, User2, User1}),
    ok.

create_test_user(Nickname) ->
    Uid = elib_tsid:generate(user),
    %% 后缀用 uid 本身：phash2(Uid, 1e9) 在共享库多轮累计下会撞
    %% account/email 唯一索引（23505）
    Suffix = integer_to_binary(Uid),
    User = #{
        <<"nickname">> => Nickname,
        <<"account">> => <<Nickname/binary, "_", Suffix/binary>>,
        <<"mobile">> => <<"13", (integer_to_binary(Uid))/binary>>,
        <<"email">> => <<"test_", Suffix/binary, "@example.com">>,
        <<"password">> => <<"password123">>,
        <<"reg_ip">> => <<"127.0.0.1">>,
        <<"reg_cosv">> => <<"perf-test">>
    },
    %% 套件隔离治理：user_repo:save/1 强制服务端生成 TSID（create/1 只返回
    %% ok 且丢弃调用方 uid），必须取返回的真实 id；否则成员/好友/消息等
    %% 全部引用一个不存在的用户行（孤儿用户）。
    {ok, RealUid} = user_ds:insert_and_get_id(User),
    {ok, RealUid}.

create_test_group(OwnerId, Name) ->
    Data = #{
        <<"owner_uid">> => OwnerId,
        <<"creator_uid">> => OwnerId,
        <<"title">> => Name,
        <<"status">> => 1,
        <<"created_at">> => elib_dt:now(),
        <<"updated_at">> => elib_dt:now()
    },
    {ok, Gid} = elib_pg:with_tx(fun(Conn) -> group_repo:add(Conn, Data) end),
    ok = group_member_ds:add_member(Gid, OwnerId),
    {ok, Gid}.

%% 轮询等待消息落库（msg_store_worker 异步批量写入，最多等 Attempts*10ms）
wait_for_msg(_MsgId, 0) ->
    ok;
wait_for_msg(MsgId, Attempts) ->
    case msg_c2c_repo:find_msg_by_id(MsgId) of
        {ok, _} ->
            ok;
        {error, not_found} ->
            timer:sleep(10),
            catch gen_statem:cast(msg_store_worker, kick),
            wait_for_msg(MsgId, Attempts - 1)
    end.

%% A fast rejected request is not a successful message send.
wait_for_group_msg(MsgId, 0) ->
    error({group_message_not_persisted, MsgId});
wait_for_group_msg(MsgId, Attempts) ->
    case msg_c2g_repo:find_msg_by_id(MsgId) of
        {ok, _} ->
            ok;
        {error, not_found} ->
            _ = (catch msg_store_ds:enqueue(<<"c2g">>, MsgId, #{})),
            gen_statem:cast(msg_store_worker, kick),
            timer:sleep(10),
            wait_for_group_msg(MsgId, Attempts - 1);
        Other ->
            error({group_message_read_failed, MsgId, Other})
    end.
