-module(msg_journal_projector_tests).
-include_lib("eunit/include/eunit.hrl").

%% M06-B 静态审计的针：journal checkpoint 调用的全部书写形态——直调 facade、
%% 经 msg_journal_route 分流（嵌入式/独立 Journal 的唯一入口）、绕过 route
%% 直连窄传输客户端——外加 PG checkpoint 表名。新增调用形态必须在此登记，
%% 否则写点清单会漏项。
%% 调用形态自 r26 分域拆族后更新：静态入口=msg_journal_route_lease:checkpoint，
%% 远端中介=msg_journal_transport_client:call_op（msg_journal_route_dispatch
%% 的 remote 臂）；直调 imboy_journal:checkpoint 与 PG checkpoint 表名保留。
-define(CHECKPOINT_CALL_NEEDLES, [
    <<"imboy_journal:checkpoint">>,
    <<"msg_journal_route_lease:checkpoint">>,
    <<"msg_journal_transport_client:call_op">>,
    <<"msg_journal_projector_checkpoint">>
]).

%% These three run in a fresh peer VM: the full application VM already owns
%% the registered projector, so a direct start_link/0 would return
%% already_started before reaching the fail-closed configuration validation.
missing_callback_fails_closed_test() ->
    pure_mock_fixture:run(fun() ->
        ok = application:set_env(imboy, projector_callback, undefined),
        assert_invalid_configuration()
    end).

non_exporting_callback_fails_closed_test() ->
    pure_mock_fixture:run(fun() ->
        ok = application:set_env(imboy, projector_callback, lists),
        assert_invalid_configuration()
    end).

invalid_batch_size_fails_closed_test() ->
    pure_mock_fixture:run(fun() ->
        ok = application:set_env(imboy, projector_callback, msg_journal_projector_test_callback),
        ok = application:set_env(imboy, projector_batch_size, 0),
        assert_invalid_configuration(),
        application:unset_env(imboy, projector_batch_size)
    end).

%% A rejecting OTP start_link can signal its linked caller as well as
%% returning the startup error. Keep the EUnit process outside that link.
assert_invalid_configuration() ->
    {Pid, Ref} = spawn_monitor(fun() ->
        process_flag(trap_exit, true),
        exit({start_result, msg_journal_projector:start_link()})
    end),
    receive
        {'DOWN', Ref, process, Pid, Result} ->
            ?assertEqual({start_result, {error, invalid_journal_projector_configuration}}, Result)
    after 1000 -> error(projector_start_timeout)
    end.

timeout_override_is_bounded_test() ->
    pure_mock_fixture:run(fun() ->
        ok = application:set_env(imboy, projector_timeout_ms, 250),
        ?assertEqual(1250, msg_journal_projector:call_timeout_ms()),
        application:unset_env(imboy, projector_timeout_ms)
    end).

partition_retry_state_is_independent_test() ->
    {Retries1, Delay1} = msg_journal_projector:partition_retry(<<"p1">>, #{}, 1000, 30000),
    ?assert(Delay1 >= 1000),
    ?assert(Delay1 =< 1250),
    {Retries2, Delay2} = msg_journal_projector:partition_retry(<<"p2">>, Retries1, 1000, 30000),
    ?assert(Delay2 >= 1000),
    ?assert(Delay2 =< 1250),
    ?assertEqual(1, maps:get(failures, maps:get(<<"p1">>, Retries2))),
    ?assertEqual(1, maps:get(failures, maps:get(<<"p2">>, Retries2))).

partition_retry_due_is_scoped_to_partition_test() ->
    Retries = #{<<"p1">> => #{failures => 2, retry_after_ms => 5000}},
    ?assertEqual(false, msg_journal_projector:partition_retry_due(<<"p1">>, Retries, 4999)),
    ?assertEqual(true, msg_journal_projector:partition_retry_due(<<"p1">>, Retries, 5000)),
    ?assertEqual(true, msg_journal_projector:partition_retry_due(<<"p2">>, Retries, 1)).

select_partition_batch_is_bounded_test() ->
    Partitions = [{<<"p1">>, 1}, {<<"p2">>, 2}, {<<"p3">>, 3}, {<<"p4">>, 4}],
    ?assertEqual(
        {[{<<"p1">>, 1}, {<<"p2">>, 2}], <<"p2">>},
        msg_journal_projector:select_partition_batch(Partitions, undefined, 2)
    ).

select_partition_batch_rotates_without_starvation_test() ->
    Partitions = [{<<"p1">>, 1}, {<<"p2">>, 2}, {<<"p3">>, 3}, {<<"p4">>, 4}],
    {First, Cursor1} = msg_journal_projector:select_partition_batch(Partitions, undefined, 2),
    {Second, Cursor2} = msg_journal_projector:select_partition_batch(Partitions, Cursor1, 2),
    ?assertEqual([<<"p1">>, <<"p2">>], [P || {P, _} <- First]),
    ?assertEqual([<<"p3">>, <<"p4">>], [P || {P, _} <- Second]),
    ?assertEqual(<<"p4">>, Cursor2).

select_partition_batch_wraps_around_test() ->
    Partitions = [{<<"p1">>, 1}, {<<"p2">>, 2}, {<<"p3">>, 3}],
    {Selected, Cursor} = msg_journal_projector:select_partition_batch(Partitions, <<"p3">>, 2),
    ?assertEqual([<<"p1">>, <<"p2">>], [P || {P, _} <- Selected]),
    ?assertEqual(<<"p2">>, Cursor).

retry_delay_starts_at_poll_interval_with_bounded_jitter_test() ->
    {1, Delay} = msg_journal_projector:retry_delay(1000, 30000, 0),
    ?assert(Delay >= 1000),
    ?assert(Delay =< 1250).

retry_delay_exponentially_increases_test() ->
    {2, Delay} = msg_journal_projector:retry_delay(1000, 30000, 1),
    ?assert(Delay >= 2000),
    ?assert(Delay =< 2500).

retry_delay_is_capped_test() ->
    {16, Delay} = msg_journal_projector:retry_delay(1000, 30000, 15),
    ?assert(Delay >= 30000),
    ?assert(Delay =< 30000).

retry_delay_caps_failure_counter_test() ->
    {16, _Delay} = msg_journal_projector:retry_delay(1000, 30000, 100).

wal_nested_page_result_test() ->
    Events = [#{partition_seq => 1}],
    ?assertEqual(
        {ok, Events},
        msg_journal_projector:normalize_page_result({ok, {ok, Events}, node_a})
    ).

legacy_page_result_test() ->
    Events = [#{partition_seq => 2}],
    ?assertEqual(
        {ok, Events},
        msg_journal_projector:normalize_page_result({ok, Events, node_a})
    ).

unexpected_page_result_fails_closed_test() ->
    ?assertMatch(
        {error, {unexpected_journal_page_result, _}},
        msg_journal_projector:normalize_page_result({ok, read_accepted, node_a})
    ).

valid_contiguous_page_is_accepted_test() ->
    Events = [
        #{partition_key => <<"conv-1">>, partition_seq => 7},
        #{partition_key => <<"conv-1">>, partition_seq => 8}
    ],
    ?assertEqual(ok, msg_journal_projector:validate_event_page(<<"conv-1">>, 7, Events)).

page_with_sequence_gap_is_rejected_test() ->
    Events = [
        #{partition_key => <<"conv-1">>, partition_seq => 7},
        #{partition_key => <<"conv-1">>, partition_seq => 9}
    ],
    ?assertMatch(
        {error, {sequence_or_partition_mismatch, 8, _, 9}},
        msg_journal_projector:validate_event_page(<<"conv-1">>, 7, Events)
    ).

page_from_wrong_partition_is_rejected_test() ->
    Events = [#{partition_key => <<"conv-2">>, partition_seq => 7}],
    ?assertMatch(
        {error, {sequence_or_partition_mismatch, 7, <<"conv-2">>, 7}},
        msg_journal_projector:validate_event_page(<<"conv-1">>, 7, Events)
    ).

malformed_event_in_page_is_rejected_test() ->
    ?assertMatch(
        {error, {invalid_event, 7}},
        msg_journal_projector:validate_event_page(<<"conv-1">>, 7, [not_a_map])
    ).

default_projector_consumer_matches_required_consumer_test() ->
    pure_mock_fixture:run(fun() ->
        application:unset_env(imboy_journal, required_consumers),
        %% Journal main (4c2c07fd6e) is WAL-only: the engine precondition moved
        %% into the journal itself, the projector only guards required consumers.
        ?assertEqual(
            ok,
            msg_journal_projector:validate_journal_contract(<<"postgres-projector-v1">>)
        )
    end).

required_consumer_is_accepted_test() ->
    pure_mock_fixture:run(fun() ->
        ok = application:set_env(imboy_journal, required_consumers, [<<"postgres-projector-v1">>]),
        ?assertEqual(
            ok, msg_journal_projector:validate_journal_contract(<<"postgres-projector-v1">>)
        )
    end).

unregistered_consumer_is_rejected_test() ->
    pure_mock_fixture:run(fun() ->
        ok = application:set_env(imboy_journal, required_consumers, [<<"postgres-projector-v1">>]),
        ?assertEqual(
            {error, {projector_not_required_consumer, <<"other">>}},
            msg_journal_projector:validate_journal_contract(<<"other">>)
        )
    end).

empty_consumer_is_rejected_test() ->
    ?assertEqual(
        {error, invalid_projector_consumer_id},
        msg_journal_projector:validate_journal_contract(<<>>)
    ).

%% A fresh VM keeps Ra's node-global applications and directories isolated.
wal_replay_and_checkpoint_test_() ->
    {timeout, 30, fun() ->
        Dir = filename:join(
            os:getenv("TMPDIR", "/tmp"),
            "imboy-projector-" ++ binary_to_list(binary:encode_hex(crypto:strong_rand_bytes(16)))
        ),
        ok = file:make_dir(Dir),
        try
            pure_mock_fixture:run(fun() -> wal_replay_and_checkpoint(Dir) end)
        after
            %% The peer owns its applications and environment.
            file:del_dir_r(Dir)
        end
    end}.

%% These isolated peers exercise Ra replies with a synthetic one-event
%% callback. Real owner reads and denial are covered by the callback suite.
mock_unregistered_prefix() ->
    mock_unregistered_prefix(fun() -> 1 end).

mock_unregistered_prefix(Position) ->
    ok = meck:new(elib_pg, [non_strict, no_link]),
    meck:expect(elib_pg, query, fun(<<"SELECT phase, committed_p,", _/binary>>, [_, _]) ->
        {ok, [
            #{
                <<"phase">> => <<"UNREGISTERED">>,
                <<"committed_p">> => Position(),
                <<"generation">> => 0,
                <<"lease_valid">> => false
            }
        ]}
    end).

wal_replay_and_checkpoint(Dir) ->
    Prefix = atomics:new(1, []),
    mock_unregistered_prefix(fun() -> atomics:get(Prefix, 1) end),
    ok = file:set_cwd(Dir),
    Consumer = <<"postgres-projector-v1">>,
    Partition = <<"c2c:1:2">>,
    ok = application:load(imboy_journal),
    ok = application:set_env(imboy_journal, data_dir, filename:join(Dir, "journal")),
    ok = application:set_env(imboy_journal, required_consumers, [Consumer]),
    {ok, _} = application:ensure_all_started(imboy_journal),
    ok = application:set_env(imboy, projector_consumer_id, Consumer),
    ok = application:set_env(imboy, projector_poll_interval_ms, 60000),
    ok = application:set_env(imboy, projector_max_poll_interval_ms, 60000),
    ok = application:set_env(imboy, projector_callback, msg_journal_projector_test_callback),
    Owner = self(),
    ok = meck:new(msg_journal_projector_test_callback, [no_link]),
    Event = #{
        event_id => <<"alice-1">>,
        idempotency_key => <<"phone-1">>,
        partition_key => Partition,
        schema_version => 1,
        event_type => <<"message.c2c.accepted">>,
        payload => <<0, 255, 127>>
    },
    ExpectedPage = [Event#{partition_seq => 1}],
    {ok, {ok, committed, _, Partition, 1}, _} = imboy_journal:append(Event),
    meck:expect(
        msg_journal_projector_test_callback,
        project_batch,
        fun(C, P, Page) ->
            Owner ! {attempted, C, P, Page},
            {error, pg_unavailable}
        end
    ),
    {ok, Pid1} = msg_journal_projector:start_link(),
    ?assertMatch(
        #{
            projected_batches := 0,
            last_error := {partition_projection, Partition, {projection_failed, pg_unavailable}}
        },
        msg_journal_projector:status()
    ),
    ?assertEqual({attempted, Consumer, Partition, ExpectedPage}, next_projection_attempt()),
    ?assertMatch({ok, {_, 0}, _}, imboy_journal:checkpoint_position(Consumer, Partition)),
    ok = gen_server:stop(Pid1),
    meck:expect(
        msg_journal_projector_test_callback,
        project_batch,
        fun(C, P, Page) ->
            atomics:put(Prefix, 1, maps:get(partition_seq, lists:last(Page))),
            Owner ! {replayed, C, P, Page},
            ok
        end
    ),
    {ok, Pid2} = msg_journal_projector:start_link(),
    ?assertMatch(
        #{projected_batches := 1, last_error := undefined},
        msg_journal_projector:status()
    ),
    ?assertEqual({replayed, Consumer, Partition, ExpectedPage}, next_projection_attempt()),
    {ok, {Position, 1}, _} = imboy_journal:checkpoint_position(Consumer, Partition),
    Pid2 ! poll,
    ?assertMatch(#{projected_batches := 1}, msg_journal_projector:status()),
    %% Completed partitions don't submit an empty read command on every poll.
    ?assertMatch({ok, {Position, 1}, _}, imboy_journal:checkpoint_position(Consumer, Partition)),
    New = Event#{event_id => <<"alice-2">>, idempotency_key => <<"phone-2">>},
    {ok, {ok, committed, _, Partition, 2}, _} = imboy_journal:append(New),
    ok = msg_journal_projector:file_committed(Partition, 2),
    ?assertEqual(
        {replayed, Consumer, Partition, [New#{partition_seq => 2}]},
        next_projection_attempt()
    ),
    ?assertMatch(#{projected_batches := 2}, msg_journal_projector:status()),
    ?assertMatch({ok, {_, 2}, _}, imboy_journal:checkpoint_position(Consumer, Partition)),
    ok = gen_server:stop(Pid2).

checkpoint_requires_exact_machine_ack_test_() ->
    {timeout, 30, fun() -> pure_mock_fixture:run(fun checkpoint_requires_exact_machine_ack/0) end}.

checkpoint_requires_exact_machine_ack() ->
    mock_unregistered_prefix(),
    Consumer = <<"postgres-projector-v1">>,
    Partition = <<"c2c:1:2">>,
    Page = [#{partition_key => Partition, partition_seq => 1}],
    %% 错误动作表（M06J §3）：checkpoint 收到 unknown_consumer（配置漂移）或
    %% invalid_checkpoint（游标回归/超前）或机器回执与已投影 LastSeq 不等
    %% （契约违约）→ fail-closed halt 停机告警，不得静默重试。
    lists:foreach(
        fun(MachineReply) ->
            ok = meck:new(imboy_journal, [no_link]),
            meck:expect(imboy_journal, list_partitions, 0, {ok, [], node()}),
            meck:expect(
                imboy_journal,
                overview,
                0,
                {ok, #{required_consumers => [Consumer]}, node()}
            ),
            meck:expect(imboy_journal, checkpoint_position, 2, {ok, 0}),
            meck:expect(imboy_journal, read_partition_page, 4, {ok, {ok, Page}, node()}),
            ok = application:set_env(imboy_journal, required_consumers, [Consumer]),
            ok = application:set_env(imboy, projector_consumer_id, Consumer),
            ok = application:set_env(
                imboy, projector_callback, msg_journal_projector_test_callback
            ),
            {ok, Pid} = msg_journal_projector:start_link(),
            Reply = {ok, MachineReply, node()},
            meck:expect(imboy_journal, checkpoint, 4, Reply),
            ?assertEqual(
                {error, {projection_halted, {journal_checkpoint_failed, Reply}}},
                msg_journal_projector:run_partition_once(Partition)
            ),
            ?assertMatch(
                #{
                    projected_batches := 0,
                    halted := true,
                    halted_reason := {journal_checkpoint_failed, Reply}
                },
                msg_journal_projector:status()
            ),
            %% halt 后同分区直接调用被短路（不再触发任何 journal 交互）
            #{halted := true} = msg_journal_projector:status(),
            ok = gen_server:stop(Pid),
            ok = meck:unload(imboy_journal)
        end,
        [{error, unknown_consumer}, {error, invalid_checkpoint}, {ok, checkpointed, 2}]
    ).

%% ── M06-B：错误动作表（M06J §1/§3）fail-closed halt ──────────────────

fatal_read_halts_consumer_test_() ->
    {timeout, 30, fun() -> pure_mock_fixture:run(fun fatal_read_halts_consumer/0) end}.

fatal_read_halts_consumer() ->
    Consumer = <<"postgres-projector-v1">>,
    Partition = <<"c2c:1:2">>,
    %% sequence_reclaimed：required 消费者读到即配置漂移/外部推进——数据不可补，
    %% 告警+停机，绝不当作空页；损坏三兄弟同理 fail-closed。
    FatalErrors = [
        {sequence_reclaimed, 5},
        {sequence_index_gap, 3, 5},
        {sequence_metadata_missing, 3, <<"evt-1">>},
        {sequence_index_error, 3}
    ],
    lists:foreach(
        fun(Fatal) ->
            ok = meck:new(imboy_journal, [no_link]),
            meck:expect(
                imboy_journal,
                overview,
                0,
                {ok, #{required_consumers => [Consumer]}, node()}
            ),
            meck:expect(imboy_journal, checkpoint_position, 2, {ok, 0}),
            meck:expect(
                imboy_journal,
                read_partition_page,
                4,
                {ok, {error, Fatal}, node()}
            ),
            ok = application:set_env(imboy_journal, required_consumers, [Consumer]),
            ok = application:set_env(imboy, projector_consumer_id, Consumer),
            ok = application:set_env(
                imboy,
                projector_callback,
                msg_journal_projector_test_callback
            ),
            {ok, Pid} = msg_journal_projector:start_link(),
            ?assertEqual(
                {error, {projection_halted, {journal_read_failed, Fatal}}},
                msg_journal_projector:run_partition_once(Partition)
            ),
            Status = msg_journal_projector:status(),
            ?assertMatch(#{halted := true}, Status),
            ?assertEqual(
                {journal_read_failed, Fatal},
                maps:get(halted_reason, Status)
            ),
            %% 进程保留（观测/告警用），但不再消费：后续直接调用短路
            ?assertEqual(
                {error, {projection_halted, {journal_read_failed, Fatal}}},
                msg_journal_projector:run_partition_once(Partition)
            ),
            ?assert(is_process_alive(Pid)),
            ok = gen_server:stop(Pid),
            ok = meck:unload(imboy_journal)
        end,
        FatalErrors
    ).

%% ── M06-B：O-7 checkpoint {timeout,_} 幂等重试，不推进读取游标 ────────

checkpoint_timeout_retries_idempotently_test_() ->
    {timeout, 30, fun() -> pure_mock_fixture:run(fun checkpoint_timeout_retries/0) end}.

checkpoint_timeout_retries() ->
    mock_unregistered_prefix(),
    Consumer = <<"postgres-projector-v1">>,
    Partition = <<"c2c:1:2">>,
    Page = [#{partition_key => Partition, partition_seq => 1}],
    ok = meck:new(imboy_journal, [no_link]),
    meck:expect(
        imboy_journal,
        overview,
        0,
        {ok, #{required_consumers => [Consumer]}, node()}
    ),
    meck:expect(imboy_journal, list_partitions, 0, {ok, [], node()}),
    meck:expect(imboy_journal, checkpoint_position, 2, {ok, 0}),
    meck:expect(imboy_journal, read_partition_page, 4, {ok, {ok, Page}, node()}),
    %% timeout = unknown-outcome：PG 已提交但 journal 回执未知
    meck:expect(imboy_journal, checkpoint, 4, {timeout, node()}),
    ok = application:set_env(imboy_journal, required_consumers, [Consumer]),
    ok = application:set_env(imboy, projector_consumer_id, Consumer),
    ok = application:set_env(imboy, projector_callback, msg_journal_projector_test_callback),
    {ok, Pid} = msg_journal_projector:start_link(),
    ?assertEqual(
        {error, {journal_checkpoint_failed, {timeout, node()}}},
        msg_journal_projector:run_partition_once(Partition)
    ),
    %% 不是 halt：退避重试状态（O-7 允许幂等重试）
    ?assertMatch(#{halted := false}, msg_journal_projector:status()),
    %% 复核轮：checkpoint 实际已提交（timeout 期间多数派落盘）→ checkpoint_position
    %% 复核跳过重投影（读取游标不前跳、无重复副作用，O-7 合同）；
    %% 契约：空页/已追平的回执是 ok（(Result, NewState) 元组的 Result 位）
    meck:expect(imboy_journal, checkpoint_position, 2, {ok, 1}),
    meck:expect(imboy_journal, read_partition_page, 4, {ok, {ok, []}, node()}),
    ?assertEqual(ok, msg_journal_projector:run_partition_once(Partition)),
    ?assertMatch(
        #{projected_batches := 0, halted := false},
        msg_journal_projector:status()
    ),
    ok = gen_server:stop(Pid),
    ok = meck:unload(imboy_journal).

%% ── M06-B：page_size 钳制（错误动作表：page_size_exceeded 可自愈）──────

batch_size_clamped_to_journal_limit_test_() ->
    {timeout, 30, fun() -> pure_mock_fixture:run(fun batch_size_clamped/0) end}.

batch_size_clamped() ->
    mock_unregistered_prefix(),
    Consumer = <<"postgres-projector-v1">>,
    Partition = <<"c2c:1:2">>,
    ok = meck:new(imboy_journal, [no_link]),
    Owner = self(),
    meck:expect(
        imboy_journal,
        overview,
        0,
        {ok, #{required_consumers => [Consumer]}, node()}
    ),
    meck:expect(imboy_journal, list_partitions, 0, {ok, [], node()}),
    meck:expect(imboy_journal, checkpoint_position, 2, {ok, 0}),
    meck:expect(
        imboy_journal,
        read_partition_page,
        4,
        fun(_P, _From, Limit, _T) ->
            %% meck fun 在调用方（projector 进程）内执行，显式回投测试进程
            Owner ! {read_limit, Limit},
            {ok, {ok, []}, node()}
        end
    ),
    ok = application:set_env(imboy_journal, required_consumers, [Consumer]),
    ok = application:set_env(imboy_journal, max_read_page_size, 5),
    ok = application:set_env(imboy, projector_consumer_id, Consumer),
    ok = application:set_env(imboy, projector_batch_size, 2000),
    ok = application:set_env(imboy, projector_callback, msg_journal_projector_test_callback),
    {ok, Pid} = msg_journal_projector:start_link(),
    ?assertEqual(ok, msg_journal_projector:run_partition_once(Partition)),
    Limits = [L || {read_limit, L} <- collect_messages(2)],
    ?assert(Limits =/= []),
    ?assert(lists:all(fun(L) -> L =< 5 end, Limits)),
    ok = gen_server:stop(Pid),
    ok = application:unset_env(imboy, projector_batch_size),
    application:unset_env(imboy_journal, max_read_page_size),
    ok = meck:unload(imboy_journal).

%% ── M06-B：O-1 运行时身份探针 ────────────────────────────────────────

live_consumer_mismatch_halts_test_() ->
    {timeout, 30, fun() -> pure_mock_fixture:run(fun live_consumer_mismatch_halts/0) end}.

live_consumer_mismatch_halts() ->
    Consumer = <<"postgres-projector-v1">>,
    Partition = <<"c2c:1:2">>,
    ok = meck:new(imboy_journal, [no_link]),
    %% 运行中 journal 的 required_consumers 不含本消费者 = 配置漂移：
    %% 禁止消费（其读取可能撞 sequence_reclaimed，M06J §1）
    meck:expect(
        imboy_journal,
        overview,
        0,
        {ok, #{required_consumers => [<<"other-consumer">>]}, node()}
    ),
    ok = application:set_env(imboy, projector_consumer_id, Consumer),
    ok = application:set_env(imboy, projector_callback, msg_journal_projector_test_callback),
    {ok, Pid} = msg_journal_projector:start_link(),
    ?assertEqual(
        {error, {projection_halted, {consumer_not_required_by_journal, Consumer}}},
        msg_journal_projector:run_partition_once(Partition)
    ),
    ?assertMatch(
        #{halted := true, ownership_verified := false},
        msg_journal_projector:status()
    ),
    ok = gen_server:stop(Pid),
    ok = meck:unload(imboy_journal).

live_probe_deferred_when_journal_unavailable_test_() ->
    {timeout, 30, fun() -> pure_mock_fixture:run(fun live_probe_deferred/0) end}.

live_probe_deferred() ->
    Consumer = <<"postgres-projector-v1">>,
    Partition = <<"c2c:1:2">>,
    ok = meck:new(imboy_journal, [no_link]),
    %% cluster 冷启/引导窗口：overview 不可用 → defer（退避重试），不误停
    meck:expect(
        imboy_journal,
        overview,
        0,
        {error, {journal_unavailable, noproc}}
    ),
    ok = application:set_env(imboy, projector_consumer_id, Consumer),
    ok = application:set_env(imboy, projector_callback, msg_journal_projector_test_callback),
    {ok, Pid} = msg_journal_projector:start_link(),
    ?assertEqual(
        {error, ownership_probe_deferred},
        msg_journal_projector:run_partition_once(Partition)
    ),
    ?assertMatch(
        #{halted := false, ownership_verified := false},
        msg_journal_projector:status()
    ),
    ok = gen_server:stop(Pid),
    ok = meck:unload(imboy_journal).

%% ── M06-B：C-02/O-6 设备 ACK 不推进 projector checkpoint（静态审计）──

device_ack_never_touches_projector_checkpoint_test() ->
    Root = beam_path_root(),
    %% The R2 relay reads the PG checkpoint and submits signed Ra decisions.
    %% Do not allow a direct checkpoint API or PG DML here.
    {ok, Relay} = file:read_file(filename:join(Root, "src/msg_journal_decision_relay.erl")),
    ?assertMatch({_, _}, binary:match(Relay, <<"JOIN public.msg_journal_projector_checkpoint">>)),
    ?assertEqual(nomatch, binary:match(Relay, lists:droplast(?CHECKPOINT_CALL_NEEDLES))),
    ?assertEqual(
        nomatch,
        re:run(
            Relay,
            <<"(INSERT INTO|UPDATE|DELETE FROM|TRUNCATE)\\s+(public[.])?msg_journal_projector_checkpoint">>,
            [caseless]
        )
    ),
    %% Every module that mentions the checkpoint position, table or transport.
    %% The coordinator checks the ACL without reading or modifying rows.
    %% Five only read it (history splice, privilege probe, relay position,
    %% timeline gap check, S2C delete admission); none is on the device ACK path.
    {ok, Coordinator} = file:read_file(
        filename:join(Root, "src/msg_journal_grant_coordinator.erl")
    ),
    ?assertEqual(1, length(binary:matches(Coordinator, <<"msg_journal_projector_checkpoint">>))),
    ?assertMatch(
        {_, _},
        binary:match(
            Coordinator,
            <<"has_table_privilege(current_user,'public.msg_journal_projector_checkpoint','UPDATE')">>
        )
    ),
    CheckpointWriters = lists:sort([
        <<"src/msg_journal_grant_coordinator.erl">>,
        <<"src/msg_journal_decision_relay.erl">>,
        <<"src/msg_journal_projection_remote.erl">>,
        <<"src/msg_journal_witness_transport.erl">>,
        <<"src/msg_journal_projector.erl">>,
        <<"src/repo/msg_journal_c2c_action_projection.erl">>,
        <<"src/repo/msg_journal_c2c_action_revoke_edit_projection.erl">>,
        <<"src/repo/msg_journal_c2c_projector_callback.erl">>,
        <<"src/repo/msg_journal_c2g_action_projection.erl">>,
        <<"src/repo/cs_pg_journal_history.erl">>,
        <<"src/lib/imboy_pg_connection.erl">>,
        <<"src/msg_journal_channel_removal_relay.erl">>,
        <<"src/repo/channel_message_repo.erl">>,
        <<"src/repo/msg_s2c_delete_repo.erl">>,
        <<"src/msg_journal_route_dispatch.erl">>
    ]),
    %% projector checkpoint 的写点（journal checkpoint 调用，直调或经
    %% msg_journal_route 分流 / PG checkpoint 表）
    %% 只允许存在于 projector 消费循环、PG 回调与各业务投影（恢复后落 PG 读
    %% 模型时各自推进自己的分区 checkpoint，PG30 C2C/C2G action 车道）。
    ?assertEqual(
        {ok, CheckpointWriters},
        checkpoint_writers_under(Root, "src", ?CHECKPOINT_CALL_NEEDLES)
    ),
    %% 设备 ACK 路径（websocket_handler CLIENT_ACK → msg_c2c_logic:c2c_client_ack
    %% → msg_ack_logic:client_ack）与上述写点零交集
    AckFiles = [
        "src/api/websocket_handler.erl",
        "src/logic/msg_c2c_logic.erl",
        "src/logic/msg_ack_logic.erl"
    ],
    lists:foreach(
        fun(Rel) ->
            Path = filename:join(Root, Rel),
            {ok, Bin} = file:read_file(Path),
            ?assertEqual(
                false,
                touches_checkpoint(Bin, [
                    <<"msg_journal_witness_transport">> | ?CHECKPOINT_CALL_NEEDLES
                ])
            )
        end,
        AckFiles
    ).

%% The remote witness adapter may query the binding and exchange witness
%% commands. It must never issue a direct checkpoint or write the PG table.
witness_transport_operations_test() ->
    {ok, Bin} = file:read_file(
        filename:join(beam_path_root(), "src/msg_journal_witness_transport.erl")
    ),
    Calls = ~S"msg_journal_transport_client\s*:\s*call_op\s*\(\s*([^,[:space:]]+)\s*,",
    ?assertEqual(
        {match, [[<<"projection_binding">>], [<<"projection_witness">>]]},
        re:run(Bin, Calls, [global, {capture, [1], binary}])
    ),
    ?assertNot(
        touches_checkpoint(
            Bin, lists:delete(<<"msg_journal_transport_client:call_op">>, ?CHECKPOINT_CALL_NEEDLES)
        )
    ).

checkpoint_request_forms_test() ->
    ?assert(
        touches_checkpoint(
            <<"msg_journal_route_dispatch:dispatch(\n checkpoint, [C, P, S, T])">>,
            ?CHECKPOINT_CALL_NEEDLES
        )
    ),
    ?assert(
        touches_checkpoint(
            <<"msg_journal_route_lease:checkpoint(C, P, S, T)">>, ?CHECKPOINT_CALL_NEEDLES
        )
    ),
    ?assertNot(
        touches_checkpoint(
            <<"msg_journal_route_dispatch:dispatch(append, Args)">>, ?CHECKPOINT_CALL_NEEDLES
        )
    ).

touches_checkpoint(Bin, Needles) ->
    lists:any(fun(N) -> binary:match(Bin, N) =/= nomatch end, Needles) orelse
        re:run(
            Bin, ~S"msg_journal_route_dispatch\s*:\s*dispatch\s*\(\s*checkpoint", [
                {capture, none}
            ]
        ) =:= match.

checkpoint_writers_under(Root, Dir, Needles) ->
    Paths = filelib:wildcard(filename:join([Root, Dir, "**", "*.erl"])),
    Hits = lists:sort(
        [
            list_to_binary(path_relative(Root, P))
         || P <- Paths,
            begin
                {ok, Bin} = file:read_file(P),
                touches_checkpoint(Bin, Needles)
            end
        ]
    ),
    {ok, Hits}.

path_relative(Root, Path) ->
    RootS = lists:flatten(Root) ++ "/",
    case string:prefix(lists:flatten(Path), RootS) of
        nomatch -> Path;
        Rest -> Rest
    end.

beam_path_root() ->
    Beam = code:which(msg_journal_projector),
    %% <root>/ebin/msg_journal_projector.beam → <root>
    %% Packaged layouts keep the beams under lib/imboy/ebin while the sources
    %% stay at the run root, so walk up until the source tree is found.
    beam_source_root(filename:dirname(filename:dirname(Beam)), 4).

beam_source_root(Dir, Steps) ->
    Probe = filename:join([Dir, "src", "msg_journal_decision_relay.erl"]),
    case filelib:is_regular(Probe) of
        true ->
            Dir;
        false when Steps > 0 ->
            beam_source_root(filename:dirname(Dir), Steps - 1);
        false ->
            Dir
    end.

collect_messages(N) ->
    collect_messages(N, []).
collect_messages(0, Acc) ->
    lists:reverse(Acc);
collect_messages(N, Acc) ->
    receive
        M -> collect_messages(N - 1, [M | Acc])
    after 1000 -> lists:reverse(Acc)
    end.

next_projection_attempt() ->
    receive
        Message -> Message
    after 1000 -> timeout
    end.

active_tail_with_nine_partitions_test() ->
    Old = [{integer_to_binary(I), 1} || I <- lists:seq(1, 9)],
    Now = lists:keyreplace(<<"9">>, 1, Old, {<<"9">>, 2}),
    {Batch, Cursor} = msg_journal_projector:select_partition_batch(
        Now, undefined, 8, maps:from_list(Old)
    ),
    ?assertEqual(8, length(Batch)),
    ?assertEqual(8, length(lists:usort(Batch))),
    ?assert(lists:member({<<"9">>, 2}, Batch)),
    ?assertEqual(<<"7">>, Cursor),
    {Next, _} = msg_journal_projector:select_partition_batch(
        Now, Cursor, 8, maps:from_list(Now)
    ),
    ?assertEqual({<<"8">>, 1}, hd(Next)).

unchanged_or_single_slot_keeps_rotation_test() ->
    P = [{<<"a">>, 1}, {<<"b">>, 2}, {<<"c">>, 3}],
    lists:foreach(
        fun({Limit, Previous}) ->
            ?assertEqual(
                msg_journal_projector:select_partition_batch(P, undefined, Limit),
                msg_journal_projector:select_partition_batch(P, undefined, Limit, Previous)
            )
        end,
        [{1, #{<<"c">> => 1}}, {2, #{}}, {2, maps:from_list(P)}, {3, #{}}]
    ).

active_partition_does_not_starve_regular_cursor_test() ->
    Keys = [integer_to_binary(I) || I <- lists:seq(1, 9)],
    {Seen, _} = lists:foldl(
        fun(N, {Acc, Cursor}) ->
            Now = [
                {K,
                    case K of
                        <<"9">> -> N;
                        _ -> 1
                    end}
             || K <- Keys
            ],
            Previous = maps:put(<<"9">>, N - 1, maps:from_list(Now)),
            {Batch, Next} = msg_journal_projector:select_partition_batch(Now, Cursor, 2, Previous),
            ?assertEqual(2, length(lists:usort(Batch))),
            ?assert(lists:member({<<"9">>, N}, Batch)),
            {[K || {K, _} <- Batch] ++ Acc, Next}
        end,
        {[], undefined},
        lists:seq(2, 10)
    ),
    ?assertEqual(Keys, lists:usort(Seen)).

file_commit_coalesces_normal_poll_test() ->
    Ref = erlang:send_after(5000, self(), poll),
    State = #{
        running => false,
        halted => false,
        consecutive_failures => 0,
        partition_retries => #{},
        idle_poll => Ref
    },
    try
        {noreply, Next} = msg_journal_projector:handle_cast({file_committed, <<"p">>, 2}, State),
        ?assertEqual(false, erlang:read_timer(Ref)),
        ?assertNot(maps:is_key(idle_poll, Next)),
        ?assertEqual(
            {noreply, Next}, msg_journal_projector:handle_cast({file_committed, <<"p">>, 2}, Next)
        ),
        receive
            poll -> ok
        after 500 -> error(no_early_poll)
        end,
        receive
            poll -> error(duplicate_poll)
        after 100 -> ok
        end
    after
        erlang:cancel_timer(Ref)
    end.

file_commit_respects_projection_guards_test() ->
    Ref = erlang:send_after(5000, self(), poll),
    State = #{running => false, halted => false, consecutive_failures => 0, idle_poll => Ref},
    try
        lists:foreach(
            fun(S) ->
                ?assertEqual(
                    {noreply, S}, msg_journal_projector:handle_cast({file_committed, <<"p">>, 2}, S)
                ),
                ?assert(is_integer(erlang:read_timer(Ref)))
            end,
            [
                State#{halted => true},
                State#{running => true},
                State#{consecutive_failures => 1},
                State#{previous_watermarks => #{<<"p">> => 2}},
                State#{partition_retries => #{<<"p">> => #{failures => 1}}}
            ]
        )
    after
        erlang:cancel_timer(Ref)
    end.
