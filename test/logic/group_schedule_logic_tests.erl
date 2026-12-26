-module(group_schedule_logic_tests).
-include_lib("eunit/include/eunit.hrl").
-include("eunit_setup.hrl").
-include("log.hrl").

%%%===================================================================
%%% @doc
%%% group_schedule_logic 模块的 EUnit 测试
%%%
%%% 目标：验证群组日程业务逻辑功能
%%% 覆盖：创建日程、修改日程、取消日程、参与人确认、提醒处理
%%%===================================================================

%% ===================================================================
%% create_schedule/5 测试 - 创建日程
%% ===================================================================

create_schedule_success_test() ->
    mock_schedule_message(),
    _ = catch meck:unload(group_schedule_repo),
    meck:new(group_schedule_repo, [passthrough, no_link]),
    %% T7 归档写守卫收口适配：personal 直通 + with_tx 直跑（DS 层走 _tx 变体）
    _ = catch meck:unload(workspace_resolver),
    _ = catch meck:unload(elib_pg),
    meck:new(workspace_resolver, [passthrough, no_link]),
    meck:new(elib_pg, [passthrough, no_link]),
    meck:expect(workspace_resolver, resolve_workspace, fun(_Target) -> personal end),
    meck:expect(elib_pg, with_tx, fun(TxFun) -> TxFun(fake_conn) end),
    meck:expect(group_schedule_repo, insert_tx, fun(_Conn, _Data) ->
        {ok, 1001, #{<<"id">> => 1001, <<"schedule_id">> => <<"sched_123">>}}
    end),
    meck:expect(group_schedule_repo, insert_participant_tx, fun(_Conn, _Data) ->
        {ok, 2001, #{<<"id">> => 2001}}
    end),
    meck:expect(group_schedule_repo, list_unregistered_reminders, fun(_) -> {ok, []} end),
    meck:expect(group_schedule_repo, insert_remind_tx, fun(_Conn, _Data) ->
        {ok, 3001, #{<<"id">> => 3001}}
    end),
    _ = catch meck:unload(elib_dt),
    meck:new(elib_dt, [passthrough, no_link]),
    meck:expect(elib_dt, now, fun() -> 1640995200000 end),
    meck:expect(elib_dt, timestamp, fun() -> 1640995200000 end),
    _ = catch meck:unload(group_ds),
    meck:new(group_ds, [passthrough, no_link]),
    meck:expect(group_ds, is_member, fun(_Uid, _Gid) -> true end),
    %% B4 群级 fail-closed 门（group_e2ee_gate）：schedule 逻辑测试不触真库，
    %% 门默认关（{ok,0}），与 msg_c2g_logic_tests 同口径
    meck:expect(group_ds, e2ee_mode, fun(_Gid) -> {ok, 0} end),

    Result = group_schedule_logic:create_schedule(
        % GroupId
        123,
        % CreatorId
        456,
        <<"团队会议"/utf8>>,
        <<"讨论项目进展"/utf8>>,
        <<"会议室A"/utf8>>,
        <<"2026-02-20T10:00:00Z">>,
        <<"2026-02-20T11:00:00Z">>,
        % RemindBefore
        15,
        % ParticipantIds
        [789, 790]
    ),

    ?assertMatch(
        {ok, #{
            schedule_id := <<"sched_", _/binary>>,
            reminder_registration := <<"registered">>,
            chat_message := #{}
        }},
        Result
    ),
    meck:unload(group_collab_message_logic),
    meck:unload(elib_dt),
    meck:unload(group_ds),
    _ = catch meck:unload(workspace_resolver),
    _ = catch meck:unload(elib_pg),
    meck:unload(group_schedule_repo),
    _ = catch meck:unload(group_ds).

create_schedule_without_participants_test() ->
    mock_schedule_message(),
    _ = catch meck:unload(group_schedule_repo),
    meck:new(group_schedule_repo, [passthrough, no_link]),
    %% T7 归档写守卫收口适配：personal 直通 + with_tx 直跑（DS 层走 _tx 变体）
    _ = catch meck:unload(workspace_resolver),
    _ = catch meck:unload(elib_pg),
    meck:new(workspace_resolver, [passthrough, no_link]),
    meck:new(elib_pg, [passthrough, no_link]),
    meck:expect(workspace_resolver, resolve_workspace, fun(_Target) -> personal end),
    meck:expect(elib_pg, with_tx, fun(TxFun) -> TxFun(fake_conn) end),
    meck:expect(group_schedule_repo, insert_tx, fun(_Conn, _Data) ->
        {ok, 1001, #{<<"id">> => 1001, <<"schedule_id">> => <<"sched_123">>}}
    end),
    meck:expect(group_schedule_repo, insert_participant_tx, fun(_Conn, _Data) ->
        {ok, 2001, #{<<"id">> => 2001}}
    end),
    meck:expect(group_schedule_repo, list_unregistered_reminders, fun(_) ->
        {error, pg_unavailable}
    end),
    meck:expect(group_schedule_repo, insert_remind_tx, fun(_Conn, _Data) ->
        {ok, 3001, #{<<"id">> => 3001}}
    end),
    _ = catch meck:unload(elib_dt),
    meck:new(elib_dt, [passthrough, no_link]),
    meck:expect(elib_dt, now, fun() -> 1640995200000 end),
    meck:expect(elib_dt, timestamp, fun() -> 1640995200 end),
    _ = catch meck:unload(group_ds),
    meck:new(group_ds, [passthrough, no_link]),
    meck:expect(group_ds, is_member, fun(_Uid, _Gid) -> true end),
    %% B4 群级 fail-closed 门（group_e2ee_gate）：schedule 逻辑测试不触真库，
    %% 门默认关（{ok,0}），与 msg_c2g_logic_tests 同口径
    meck:expect(group_ds, e2ee_mode, fun(_Gid) -> {ok, 0} end),

    Result = group_schedule_logic:create_schedule(
        % GroupId
        123,
        % CreatorId
        456,
        <<"团队会议"/utf8>>,
        <<"讨论项目进展"/utf8>>,
        <<"会议室A"/utf8>>,
        <<"2026-02-20T10:00:00Z">>,
        <<"2026-02-20T11:00:00Z">>,
        % RemindBefore
        15,
        % ParticipantIds
        []
    ),

    ?assertMatch(
        {ok, #{reminder_registration := <<"pending">>, chat_message := #{}}},
        Result
    ),
    meck:unload(group_collab_message_logic),
    meck:unload(elib_dt),
    meck:unload(group_ds),
    _ = catch meck:unload(workspace_resolver),
    _ = catch meck:unload(elib_pg),
    meck:unload(group_schedule_repo),
    _ = catch meck:unload(group_ds).

%% H：建日程消息 payload 并列携带 end_time（与 start_time 同 RFC3339 形态）
create_schedule_publishes_end_time_test() ->
    mock_schedule_message(),
    _ = catch meck:unload(group_schedule_repo),
    meck:new(group_schedule_repo, [passthrough, no_link]),
    _ = catch meck:unload(workspace_resolver),
    _ = catch meck:unload(elib_pg),
    meck:new(workspace_resolver, [passthrough, no_link]),
    meck:new(elib_pg, [passthrough, no_link]),
    meck:expect(workspace_resolver, resolve_workspace, fun(_Target) -> personal end),
    meck:expect(elib_pg, with_tx, fun(TxFun) -> TxFun(fake_conn) end),
    meck:expect(group_schedule_repo, insert_tx, fun(_Conn, _Data) ->
        {ok, 1001, #{<<"id">> => 1001, <<"schedule_id">> => <<"sched_h1">>}}
    end),
    meck:expect(group_schedule_repo, insert_participant_tx, fun(_Conn, _Data) ->
        {ok, 2001, #{<<"id">> => 2001}}
    end),
    meck:expect(group_schedule_repo, insert_remind_tx, fun(_Conn, _Data) ->
        {ok, 3001, #{<<"id">> => 3001}}
    end),
    _ = catch meck:unload(elib_dt),
    meck:new(elib_dt, [passthrough, no_link]),
    meck:expect(elib_dt, now, fun() -> 1640995200000 end),
    meck:expect(elib_dt, timestamp, fun() -> 1640995200000 end),
    _ = catch meck:unload(group_ds),
    meck:new(group_ds, [passthrough, no_link]),
    meck:expect(group_ds, is_member, fun(_Uid, _Gid) -> true end),
    meck:expect(group_ds, e2ee_mode, fun(_Gid) -> {ok, 0} end),

    Result = group_schedule_logic:create_schedule(
        123,
        456,
        <<"团队会议"/utf8>>,
        <<"讨论项目进展"/utf8>>,
        <<"会议室A"/utf8>>,
        <<"2026-02-20T10:00:00Z">>,
        <<"2026-02-20T11:00:00Z">>,
        15,
        [789]
    ),

    ?assertMatch({ok, #{chat_message := #{}}}, Result),
    Payload = erase(schedule_publish_payload),
    %% end_time 取日程表实际 end_at 值
    ?assertEqual(<<"2026-02-20T11:00:00Z">>, maps:get(<<"end_time">>, Payload)),
    %% start_time 保持不变
    ?assertEqual(<<"2026-02-20T10:00:00Z">>, maps:get(<<"start_time">>, Payload)),
    %% 键集恰为 6 个（id/group_id/title/content/start_time/end_time）
    ?assertEqual(
        [<<"content">>, <<"end_time">>, <<"group_id">>, <<"id">>, <<"start_time">>, <<"title">>],
        lists:sort(maps:keys(Payload))
    ),
    meck:unload(group_collab_message_logic),
    meck:unload(elib_dt),
    meck:unload(group_ds),
    _ = catch meck:unload(workspace_resolver),
    _ = catch meck:unload(elib_pg),
    meck:unload(group_schedule_repo),
    _ = catch meck:unload(group_ds).

mock_schedule_message() ->
    _ = catch meck:unload(group_collab_message_logic),
    meck:new(group_collab_message_logic, [passthrough, no_link]),
    meck:expect(
        group_collab_message_logic,
        publish,
        fun(123, 456, <<"groupSchedule">>, ScheduleId, Payload) ->
            %% H 验证：捕获建日程消息 payload 供断言（同进程 process dictionary）
            put(schedule_publish_payload, Payload),
            {ok, #{<<"id">> => ScheduleId}}
        end
    ).

create_schedule_with_invalid_time_range_test() ->
    _ = catch meck:unload(group_schedule_repo),
    meck:new(group_schedule_repo, [passthrough, no_link]),
    %% T7 归档写守卫收口适配：personal 直通 + with_tx 直跑（DS 层走 _tx 变体）
    _ = catch meck:unload(workspace_resolver),
    _ = catch meck:unload(elib_pg),
    meck:new(workspace_resolver, [passthrough, no_link]),
    meck:new(elib_pg, [passthrough, no_link]),
    meck:expect(workspace_resolver, resolve_workspace, fun(_Target) -> personal end),
    meck:expect(elib_pg, with_tx, fun(TxFun) -> TxFun(fake_conn) end),
    meck:expect(group_schedule_repo, insert_tx, fun(_Conn, _Data) ->
        {error, {invalid_time_range, start_at, end_at}}
    end),
    _ = catch meck:unload(elib_dt),
    meck:new(elib_dt, [passthrough, no_link]),
    meck:expect(elib_dt, now, fun() -> 1640995200000 end),
    meck:expect(elib_dt, timestamp, fun() -> 1640995200000 end),
    _ = catch meck:unload(group_ds),
    meck:new(group_ds, [passthrough, no_link]),
    meck:expect(group_ds, is_member, fun(_Uid, _Gid) -> true end),
    %% B4 群级 fail-closed 门（group_e2ee_gate）：schedule 逻辑测试不触真库，
    %% 门默认关（{ok,0}），与 msg_c2g_logic_tests 同口径
    meck:expect(group_ds, e2ee_mode, fun(_Gid) -> {ok, 0} end),

    Result = group_schedule_logic:create_schedule(
        % GroupId
        123,
        % CreatorId
        456,
        <<"团队会议"/utf8>>,
        <<"讨论项目进展"/utf8>>,
        <<"会议室A"/utf8>>,
        % 结束时间早于开始时间
        <<"2026-02-20T11:00:00Z">>,
        <<"2026-02-20T10:00:00Z">>,
        15,
        []
    ),

    ?assertMatch({error, {invalid_time_range, _, _}}, Result),
    meck:unload(elib_dt),
    meck:unload(group_ds),
    _ = catch meck:unload(workspace_resolver),
    _ = catch meck:unload(elib_pg),
    meck:unload(group_schedule_repo),
    _ = catch meck:unload(group_ds).

%% ===================================================================
%% update_schedule/6 测试 - 修改日程
%% ===================================================================

update_schedule_success_test() ->
    _ = catch meck:unload(group_schedule_repo),
    meck:new(group_schedule_repo, [passthrough, no_link]),
    %% T7 归档写守卫收口适配：personal 直通 + with_tx 直跑（DS 层走 _tx 变体）
    _ = catch meck:unload(workspace_resolver),
    _ = catch meck:unload(elib_pg),
    meck:new(workspace_resolver, [passthrough, no_link]),
    meck:new(elib_pg, [passthrough, no_link]),
    meck:expect(workspace_resolver, resolve_workspace, fun(_Target) -> personal end),
    meck:expect(elib_pg, with_tx, fun(TxFun) -> TxFun(fake_conn) end),
    %% B′：staging 身份查询 mock（行缺身份键 → 零副作用跳过，用例焦点不变）
    meck:expect(elib_pg, query, fun(_C, _S, _P) -> {ok, []} end),
    meck:expect(group_schedule_repo, find_by_schedule_id, fun(_ScheduleId) ->
        #{
            <<"id">> => 1001,
            <<"schedule_id">> => <<"sched_123">>,
            <<"creator_id">> => 456,
            <<"status">> => 1,
            <<"remind_before">> => undefined
        }
    end),
    meck:expect(group_schedule_repo, lock_schedule_tx, fun(_, _) ->
        {ok, [#{<<"id">> => 1001, <<"status">> => 1, <<"remind_before">> => undefined}]}
    end),
    meck:expect(group_schedule_repo, update_tx, fun(_Conn, _Id, _Data) ->
        {ok, 1}
    end),
    %% R18：更新后重排提醒（remind_before=undefined 时不建提醒，仅作废旧 pending）
    meck:expect(group_schedule_repo, list_reserved_reminders_tx, fun(_, _) -> {ok, []} end),
    meck:expect(group_schedule_repo, cancel_pending_reminds_tx, fun(_Conn, _SchedId) -> {ok, 0} end),
    meck:expect(group_schedule_repo, list_participants_tx, fun(_Conn, _SchedId) -> {ok, []} end),

    Result = group_schedule_logic:update_schedule(
        <<"sched_123">>,
        % CreatorId
        456,
        <<"更新后的会议"/utf8>>,
        <<"新的描述"/utf8>>,
        <<"会议室B"/utf8>>,
        <<"2026-02-20T10:30:00Z">>,
        <<"2026-02-20T11:30:00Z">>
    ),

    ?assertEqual(
        ok,
        group_schedule_logic:update_schedule(
            <<"sched_123">>, 456, <<"edited">>, undefined, undefined, undefined, undefined
        )
    ),
    ?assert(
        meck:called(group_schedule_repo, update_tx, [fake_conn, 1001, #{title => <<"edited">>}])
    ),
    ?assertEqual(1, meck:num_calls(group_schedule_repo, cancel_pending_reminds_tx, '_')),
    ?assertEqual(ok, Result),
    _ = catch meck:unload(workspace_resolver),
    _ = catch meck:unload(elib_pg),
    meck:unload(group_schedule_repo),
    _ = catch meck:unload(group_ds).

update_schedule_unauthorized_test() ->
    _ = catch meck:unload(group_schedule_repo),
    meck:new(group_schedule_repo, [passthrough, no_link]),
    %% T7 归档写守卫收口适配：personal 直通 + with_tx 直跑（DS 层走 _tx 变体）
    _ = catch meck:unload(workspace_resolver),
    _ = catch meck:unload(elib_pg),
    meck:new(workspace_resolver, [passthrough, no_link]),
    meck:new(elib_pg, [passthrough, no_link]),
    meck:expect(workspace_resolver, resolve_workspace, fun(_Target) -> personal end),
    meck:expect(elib_pg, with_tx, fun(TxFun) -> TxFun(fake_conn) end),
    meck:expect(group_schedule_repo, find_by_schedule_id, fun(_ScheduleId) ->
        #{
            <<"id">> => 1001,
            <<"schedule_id">> => <<"sched_123">>,
            <<"creator_id">> => 789,
            <<"status">> => 1
        }
    end),

    Result = group_schedule_logic:update_schedule(
        <<"sched_123">>,
        % 不是创建者
        456,
        <<"更新后的会议"/utf8>>,
        <<"新的描述"/utf8>>,
        <<"会议室B"/utf8>>,
        <<"2026-02-20T10:30:00Z">>,
        <<"2026-02-20T11:30:00Z">>
    ),

    ?assertEqual({error, unauthorized}, Result),
    _ = catch meck:unload(workspace_resolver),
    _ = catch meck:unload(elib_pg),
    meck:unload(group_schedule_repo),
    _ = catch meck:unload(group_ds).

update_schedule_not_found_test() ->
    _ = catch meck:unload(group_schedule_repo),
    meck:new(group_schedule_repo, [passthrough, no_link]),
    %% T7 归档写守卫收口适配：personal 直通 + with_tx 直跑（DS 层走 _tx 变体）
    _ = catch meck:unload(workspace_resolver),
    _ = catch meck:unload(elib_pg),
    meck:new(workspace_resolver, [passthrough, no_link]),
    meck:new(elib_pg, [passthrough, no_link]),
    meck:expect(workspace_resolver, resolve_workspace, fun(_Target) -> personal end),
    meck:expect(elib_pg, with_tx, fun(TxFun) -> TxFun(fake_conn) end),
    meck:expect(group_schedule_repo, find_by_schedule_id, fun(_ScheduleId) ->
        {error, not_found}
    end),

    Result = group_schedule_logic:update_schedule(
        <<"sched_not_exist">>,
        456,
        <<"更新后的会议"/utf8>>,
        <<"新的描述"/utf8>>,
        <<"会议室B"/utf8>>,
        <<"2026-02-20T10:30:00Z">>,
        <<"2026-02-20T11:30:00Z">>
    ),

    ?assertEqual({error, not_found}, Result),
    _ = catch meck:unload(workspace_resolver),
    _ = catch meck:unload(elib_pg),
    meck:unload(group_schedule_repo),
    _ = catch meck:unload(group_ds).

%% ===================================================================
%% cancel_schedule/2 测试 - 取消日程
%% ===================================================================

cancel_schedule_success_test() ->
    _ = catch meck:unload(group_schedule_repo),
    meck:new(group_schedule_repo, [passthrough, no_link]),
    %% T7 归档写守卫收口适配：personal 直通 + with_tx 直跑（DS 层走 _tx 变体）
    _ = catch meck:unload(workspace_resolver),
    _ = catch meck:unload(elib_pg),
    meck:new(workspace_resolver, [passthrough, no_link]),
    meck:new(elib_pg, [passthrough, no_link]),
    meck:expect(workspace_resolver, resolve_workspace, fun(_Target) -> personal end),
    meck:expect(elib_pg, with_tx, fun(TxFun) -> TxFun(fake_conn) end),
    %% B′：staging 身份查询 mock（行缺身份键 → 零副作用跳过，用例焦点不变）
    meck:expect(elib_pg, query, fun(_C, _S, _P) -> {ok, []} end),
    meck:expect(group_schedule_repo, find_by_schedule_id, fun(_ScheduleId) ->
        #{
            <<"id">> => 1001,
            <<"schedule_id">> => <<"sched_123">>,
            <<"creator_id">> => 456,
            <<"status">> => 1
        }
    end),
    meck:expect(group_schedule_repo, lock_schedule_tx, fun(_, _) ->
        {ok, [#{<<"id">> => 1001, <<"status">> => 1, <<"remind_before">> => undefined}]}
    end),
    meck:expect(group_schedule_repo, update_status_tx, fun(_Conn, _Id, _Status) ->
        {ok, 1}
    end),
    %% R18：取消后作废全部待发提醒
    meck:expect(group_schedule_repo, list_reserved_reminders_tx, fun(_, _) -> {ok, []} end),
    meck:expect(group_schedule_repo, cancel_pending_reminds_tx, fun(_Conn, _SchedId) -> {ok, 0} end),

    Result = group_schedule_logic:cancel_schedule(<<"sched_123">>, 456),

    ?assertEqual(ok, Result),
    _ = catch meck:unload(workspace_resolver),
    _ = catch meck:unload(elib_pg),
    meck:unload(group_schedule_repo),
    _ = catch meck:unload(group_ds).

cancel_schedule_already_cancelled_test() ->
    _ = catch meck:unload(group_schedule_repo),
    meck:new(group_schedule_repo, [passthrough, no_link]),
    %% T7 归档写守卫收口适配：personal 直通 + with_tx 直跑（DS 层走 _tx 变体）
    _ = catch meck:unload(workspace_resolver),
    _ = catch meck:unload(elib_pg),
    meck:new(workspace_resolver, [passthrough, no_link]),
    meck:new(elib_pg, [passthrough, no_link]),
    meck:expect(workspace_resolver, resolve_workspace, fun(_Target) -> personal end),
    meck:expect(elib_pg, with_tx, fun(TxFun) -> TxFun(fake_conn) end),
    meck:expect(group_schedule_repo, find_by_schedule_id, fun(_ScheduleId) ->
        #{
            <<"id">> => 1001,
            <<"schedule_id">> => <<"sched_123">>,
            <<"creator_id">> => 456,
            <<"status">> => 4
        }
    end),

    Result = group_schedule_logic:cancel_schedule(<<"sched_123">>, 456),

    ?assertEqual({error, already_cancelled}, Result),
    _ = catch meck:unload(workspace_resolver),
    _ = catch meck:unload(elib_pg),
    meck:unload(group_schedule_repo),
    _ = catch meck:unload(group_ds).

cancel_schedule_unauthorized_test() ->
    _ = catch meck:unload(group_schedule_repo),
    meck:new(group_schedule_repo, [passthrough, no_link]),
    %% T7 归档写守卫收口适配：personal 直通 + with_tx 直跑（DS 层走 _tx 变体）
    _ = catch meck:unload(workspace_resolver),
    _ = catch meck:unload(elib_pg),
    meck:new(workspace_resolver, [passthrough, no_link]),
    meck:new(elib_pg, [passthrough, no_link]),
    meck:expect(workspace_resolver, resolve_workspace, fun(_Target) -> personal end),
    meck:expect(elib_pg, with_tx, fun(TxFun) -> TxFun(fake_conn) end),
    meck:expect(group_schedule_repo, find_by_schedule_id, fun(_ScheduleId) ->
        #{
            <<"id">> => 1001,
            <<"schedule_id">> => <<"sched_123">>,
            <<"creator_id">> => 789,
            <<"status">> => 1
        }
    end),

    Result = group_schedule_logic:cancel_schedule(<<"sched_123">>, 456),

    ?assertEqual({error, unauthorized}, Result),
    _ = catch meck:unload(workspace_resolver),
    _ = catch meck:unload(elib_pg),
    meck:unload(group_schedule_repo),
    _ = catch meck:unload(group_ds).

%% ===================================================================
%% confirm_participation/3 测试 - 确认参与
%% ===================================================================

confirm_participation_accept_test() ->
    _ = catch meck:unload(group_schedule_repo),
    meck:new(group_schedule_repo, [passthrough, no_link]),
    %% T7 归档写守卫收口适配：personal 直通 + with_tx 直跑（DS 层走 _tx 变体）
    _ = catch meck:unload(workspace_resolver),
    _ = catch meck:unload(elib_pg),
    meck:new(workspace_resolver, [passthrough, no_link]),
    meck:new(elib_pg, [passthrough, no_link]),
    meck:expect(workspace_resolver, resolve_workspace, fun(_Target) -> personal end),
    meck:expect(elib_pg, with_tx, fun(TxFun) -> TxFun(fake_conn) end),
    meck:expect(group_schedule_repo, find_by_schedule_id, fun(_ScheduleId) ->
        #{
            <<"id">> => 1001,
            <<"schedule_id">> => <<"sched_123">>,
            <<"group_id">> => 123,
            <<"status">> => 1
        }
    end),
    meck:expect(group_schedule_repo, lock_schedule_tx, fun(fake_conn, <<"sched_123">>) ->
        {ok, [#{<<"id">> => 1001, <<"status">> => 1}]}
    end),
    _ = catch meck:unload(group_ds),
    meck:new(group_ds, [passthrough, no_link]),
    meck:expect(group_ds, is_member, fun(789, 123) -> true end),
    meck:expect(group_schedule_repo, update_participant_status_tx, fun(
        _Conn, _ScheduleId, _UserId, _Status
    ) ->
        {ok, 1}
    end),

    Result = group_schedule_logic:confirm_participation(<<"sched_123">>, 789, true),

    ?assertEqual(ok, Result),
    _ = catch meck:unload(workspace_resolver),
    _ = catch meck:unload(elib_pg),
    meck:unload(group_ds),
    meck:unload(group_schedule_repo).

confirm_participation_decline_test() ->
    _ = catch meck:unload(group_schedule_repo),
    meck:new(group_schedule_repo, [passthrough, no_link]),
    %% T7 归档写守卫收口适配：personal 直通 + with_tx 直跑（DS 层走 _tx 变体）
    _ = catch meck:unload(workspace_resolver),
    _ = catch meck:unload(elib_pg),
    meck:new(workspace_resolver, [passthrough, no_link]),
    meck:new(elib_pg, [passthrough, no_link]),
    meck:expect(workspace_resolver, resolve_workspace, fun(_Target) -> personal end),
    meck:expect(elib_pg, with_tx, fun(TxFun) -> TxFun(fake_conn) end),
    meck:expect(group_schedule_repo, find_by_schedule_id, fun(_ScheduleId) ->
        #{
            <<"id">> => 1001,
            <<"schedule_id">> => <<"sched_123">>,
            <<"group_id">> => 123,
            <<"status">> => 1
        }
    end),
    meck:expect(group_schedule_repo, lock_schedule_tx, fun(fake_conn, <<"sched_123">>) ->
        {ok, [#{<<"id">> => 1001, <<"status">> => 1}]}
    end),
    _ = catch meck:unload(group_ds),
    meck:new(group_ds, [passthrough, no_link]),
    meck:expect(group_ds, is_member, fun(789, 123) -> true end),
    meck:expect(group_schedule_repo, update_participant_status_tx, fun(
        _Conn, _ScheduleId, _UserId, _Status
    ) ->
        {ok, 1}
    end),

    Result = group_schedule_logic:confirm_participation(<<"sched_123">>, 789, false),

    ?assertEqual(ok, Result),
    _ = catch meck:unload(workspace_resolver),
    _ = catch meck:unload(elib_pg),
    meck:unload(group_ds),
    meck:unload(group_schedule_repo).

confirm_participation_schedule_not_found_test() ->
    _ = catch meck:unload(group_schedule_repo),
    meck:new(group_schedule_repo, [passthrough, no_link]),
    %% T7 归档写守卫收口适配：personal 直通 + with_tx 直跑（DS 层走 _tx 变体）
    _ = catch meck:unload(workspace_resolver),
    _ = catch meck:unload(elib_pg),
    meck:new(workspace_resolver, [passthrough, no_link]),
    meck:new(elib_pg, [passthrough, no_link]),
    meck:expect(workspace_resolver, resolve_workspace, fun(_Target) -> personal end),
    meck:expect(elib_pg, with_tx, fun(TxFun) -> TxFun(fake_conn) end),
    meck:expect(group_schedule_repo, find_by_schedule_id, fun(_ScheduleId) ->
        {error, not_found}
    end),

    Result = group_schedule_logic:confirm_participation(<<"sched_not_exist">>, 789, true),

    ?assertEqual({error, schedule_not_found}, Result),
    _ = catch meck:unload(workspace_resolver),
    _ = catch meck:unload(elib_pg),
    meck:unload(group_schedule_repo),
    _ = catch meck:unload(group_ds).

%% ===================================================================
%% get_schedule_detail/1 测试 - 获取日程详情
%% ===================================================================

get_schedule_detail_success_test() ->
    _ = catch meck:unload(group_schedule_repo),
    meck:new(group_schedule_repo, [passthrough, no_link]),
    %% T7 归档写守卫收口适配：personal 直通 + with_tx 直跑（DS 层走 _tx 变体）
    _ = catch meck:unload(workspace_resolver),
    _ = catch meck:unload(elib_pg),
    meck:new(workspace_resolver, [passthrough, no_link]),
    meck:new(elib_pg, [passthrough, no_link]),
    meck:expect(workspace_resolver, resolve_workspace, fun(_Target) -> personal end),
    meck:expect(elib_pg, with_tx, fun(TxFun) -> TxFun(fake_conn) end),
    meck:expect(group_schedule_repo, find_by_schedule_id, fun(_ScheduleId) ->
        #{<<"id">> => 1001, <<"schedule_id">> => <<"sched_123">>, <<"title">> => <<"会议"/utf8>>}
    end),
    meck:expect(group_schedule_repo, list_participants, fun(_ScheduleId) ->
        {ok, [#{<<"user_id">> => 789, <<"status">> => 1}]}
    end),
    meck:expect(group_schedule_repo, count_participants, fun(_ScheduleId) ->
        {ok, 5}
    end),

    Result = group_schedule_logic:get_schedule_detail(<<"sched_123">>),

    ?assertMatch({ok, #{schedule := _, participants := _}}, Result),
    _ = catch meck:unload(workspace_resolver),
    _ = catch meck:unload(elib_pg),
    meck:unload(group_schedule_repo),
    _ = catch meck:unload(group_ds).

get_schedule_detail_not_found_test() ->
    _ = catch meck:unload(group_schedule_repo),
    meck:new(group_schedule_repo, [passthrough, no_link]),
    %% T7 归档写守卫收口适配：personal 直通 + with_tx 直跑（DS 层走 _tx 变体）
    _ = catch meck:unload(workspace_resolver),
    _ = catch meck:unload(elib_pg),
    meck:new(workspace_resolver, [passthrough, no_link]),
    meck:new(elib_pg, [passthrough, no_link]),
    meck:expect(workspace_resolver, resolve_workspace, fun(_Target) -> personal end),
    meck:expect(elib_pg, with_tx, fun(TxFun) -> TxFun(fake_conn) end),
    meck:expect(group_schedule_repo, find_by_schedule_id, fun(_ScheduleId) ->
        {error, not_found}
    end),

    Result = group_schedule_logic:get_schedule_detail(<<"sched_not_exist">>),

    ?assertEqual({error, schedule_not_found}, Result),
    _ = catch meck:unload(workspace_resolver),
    _ = catch meck:unload(elib_pg),
    meck:unload(group_schedule_repo),
    _ = catch meck:unload(group_ds).

%% 回归（IDOR）：get_schedule_detail/2 用户侧入口，非该群成员 → 拒绝
%% （管理端 get_schedule_detail/1 保持不做该校验，由 adm_acl 权限门控收口）
get_schedule_detail_2_non_member_rejected_test() ->
    _ = catch meck:unload(group_schedule_repo),
    _ = catch meck:unload(group_ds),
    meck:new(group_schedule_repo, [passthrough, no_link]),
    %% T7 归档写守卫收口适配：personal 直通 + with_tx 直跑（DS 层走 _tx 变体）
    _ = catch meck:unload(workspace_resolver),
    _ = catch meck:unload(elib_pg),
    meck:new(workspace_resolver, [passthrough, no_link]),
    meck:new(elib_pg, [passthrough, no_link]),
    meck:expect(workspace_resolver, resolve_workspace, fun(_Target) -> personal end),
    meck:expect(elib_pg, with_tx, fun(TxFun) -> TxFun(fake_conn) end),
    meck:new(group_ds, [passthrough, no_link]),
    meck:expect(group_schedule_repo, find_by_schedule_id, fun(_ScheduleId) ->
        #{
            <<"id">> => 1001,
            <<"schedule_id">> => <<"sched_123">>,
            <<"group_id">> => 101,
            <<"title">> => <<"会议"/utf8>>
        }
    end),
    meck:expect(group_schedule_repo, list_participants, fun(_ScheduleId) ->
        {ok, []}
    end),
    meck:expect(group_schedule_repo, count_participants, fun(_ScheduleId) ->
        {ok, 0}
    end),
    meck:expect(group_ds, is_member, fun(_Uid, _Gid) -> false end),

    Result = group_schedule_logic:get_schedule_detail(<<"sched_123">>, 999),

    ?assertEqual({error, unauthorized}, Result),
    _ = catch meck:unload(workspace_resolver),
    _ = catch meck:unload(elib_pg),
    meck:unload(group_schedule_repo),
    meck:unload(group_ds).

%% ===================================================================
%% list_group_schedules/3 测试 - 查询群组日程
%% ===================================================================

list_group_schedules_success_test() ->
    _ = catch meck:unload(group_schedule_repo),
    meck:new(group_schedule_repo, [passthrough, no_link]),
    %% T7 归档写守卫收口适配：personal 直通 + with_tx 直跑（DS 层走 _tx 变体）
    _ = catch meck:unload(workspace_resolver),
    _ = catch meck:unload(elib_pg),
    meck:new(workspace_resolver, [passthrough, no_link]),
    meck:new(elib_pg, [passthrough, no_link]),
    meck:expect(workspace_resolver, resolve_workspace, fun(_Target) -> personal end),
    meck:expect(elib_pg, with_tx, fun(TxFun) -> TxFun(fake_conn) end),
    meck:expect(group_schedule_repo, list_by_group_id, fun(
        _GroupId, undefined, undefined, _Page, _Size
    ) ->
        {ok, [
            #{<<"id">> => 1001, <<"title">> => <<"会议1"/utf8>>},
            #{<<"id">> => 1002, <<"title">> => <<"会议2"/utf8>>}
        ]}
    end),
    meck:expect(group_schedule_repo, count_by_group_id, fun(_GroupId, undefined, undefined) ->
        {ok, 10}
    end),

    Result = group_schedule_logic:list_group_schedules(123, 1, 20),

    ?assertMatch({ok, #{list := [_, _], total := 10}}, Result),
    _ = catch meck:unload(workspace_resolver),
    _ = catch meck:unload(elib_pg),
    meck:unload(group_schedule_repo),
    _ = catch meck:unload(group_ds).

list_group_schedules_with_time_filter_success_test() ->
    _ = catch meck:unload(group_schedule_repo),
    meck:new(group_schedule_repo, [passthrough, no_link]),
    %% T7 归档写守卫收口适配：personal 直通 + with_tx 直跑（DS 层走 _tx 变体）
    _ = catch meck:unload(workspace_resolver),
    _ = catch meck:unload(elib_pg),
    meck:new(workspace_resolver, [passthrough, no_link]),
    meck:new(elib_pg, [passthrough, no_link]),
    meck:expect(workspace_resolver, resolve_workspace, fun(_Target) -> personal end),
    meck:expect(elib_pg, with_tx, fun(TxFun) -> TxFun(fake_conn) end),
    meck:expect(group_schedule_repo, list_by_group_id, fun(
        123, <<"2026-02-22T00:00:00Z">>, <<"2026-02-23T00:00:00Z">>, 1, 20
    ) ->
        {ok, [#{<<"id">> => 1001, <<"title">> => <<"会议1"/utf8>>}]}
    end),
    meck:expect(group_schedule_repo, count_by_group_id, fun(
        123, <<"2026-02-22T00:00:00Z">>, <<"2026-02-23T00:00:00Z">>
    ) ->
        {ok, 1}
    end),

    Result = group_schedule_logic:list_group_schedules(
        123,
        <<"2026-02-22T00:00:00Z">>,
        <<"2026-02-23T00:00:00Z">>,
        1,
        20
    ),

    ?assertMatch({ok, #{list := [_], total := 1}}, Result),
    _ = catch meck:unload(workspace_resolver),
    _ = catch meck:unload(elib_pg),
    meck:unload(group_schedule_repo),
    _ = catch meck:unload(group_ds).

%% 回归（IDOR）：list_group_schedules/6 用户侧入口，非该群成员 → 拒绝
%% （管理端 list_group_schedules/5 保持不做该校验，由 adm_acl 权限门控收口）
list_group_schedules_6_non_member_rejected_test() ->
    _ = catch meck:unload(group_ds),
    meck:new(group_ds, [passthrough, no_link]),
    meck:expect(group_ds, is_member, fun(_Uid, _Gid) -> false end),

    Result = group_schedule_logic:list_group_schedules(123, 999, undefined, undefined, 1, 20),

    ?assertEqual({error, unauthorized}, Result),
    meck:unload(group_ds).

%% ===================================================================
%% list_my_schedules/3 测试 - 查询我的日程
%% ===================================================================

list_my_schedules_success_test() ->
    _ = catch meck:unload(group_schedule_repo),
    meck:new(group_schedule_repo, [passthrough, no_link]),
    %% T7 归档写守卫收口适配：personal 直通 + with_tx 直跑（DS 层走 _tx 变体）
    _ = catch meck:unload(workspace_resolver),
    _ = catch meck:unload(elib_pg),
    meck:new(workspace_resolver, [passthrough, no_link]),
    meck:new(elib_pg, [passthrough, no_link]),
    meck:expect(workspace_resolver, resolve_workspace, fun(_Target) -> personal end),
    meck:expect(elib_pg, with_tx, fun(TxFun) -> TxFun(fake_conn) end),
    meck:expect(group_schedule_repo, list_by_user_id, fun(
        _UserId, undefined, undefined, _Page, _Size
    ) ->
        {ok, [
            #{<<"id">> => 1001, <<"title">> => <<"会议1"/utf8>>},
            #{<<"id">> => 1002, <<"title">> => <<"会议2"/utf8>>}
        ]}
    end),

    Result = group_schedule_logic:list_my_schedules(456, 1, 20),

    ?assertMatch({ok, [_, _]}, Result),
    _ = catch meck:unload(workspace_resolver),
    _ = catch meck:unload(elib_pg),
    meck:unload(group_schedule_repo),
    _ = catch meck:unload(group_ds).

list_my_schedules_with_time_filter_success_test() ->
    _ = catch meck:unload(group_schedule_repo),
    meck:new(group_schedule_repo, [passthrough, no_link]),
    %% T7 归档写守卫收口适配：personal 直通 + with_tx 直跑（DS 层走 _tx 变体）
    _ = catch meck:unload(workspace_resolver),
    _ = catch meck:unload(elib_pg),
    meck:new(workspace_resolver, [passthrough, no_link]),
    meck:new(elib_pg, [passthrough, no_link]),
    meck:expect(workspace_resolver, resolve_workspace, fun(_Target) -> personal end),
    meck:expect(elib_pg, with_tx, fun(TxFun) -> TxFun(fake_conn) end),
    meck:expect(group_schedule_repo, list_by_user_id, fun(
        456, <<"2026-02-22T00:00:00Z">>, <<"2026-02-23T00:00:00Z">>, 1, 20
    ) ->
        {ok, [#{<<"id">> => 1001, <<"title">> => <<"会议1"/utf8>>}]}
    end),

    Result = group_schedule_logic:list_my_schedules(
        456,
        <<"2026-02-22T00:00:00Z">>,
        <<"2026-02-23T00:00:00Z">>,
        1,
        20
    ),

    ?assertMatch({ok, [_]}, Result),
    _ = catch meck:unload(workspace_resolver),
    _ = catch meck:unload(elib_pg),
    meck:unload(group_schedule_repo),
    _ = catch meck:unload(group_ds).

%% ===================================================================
%% process_reminders/0 测试 - 处理提醒
%% ===================================================================

process_reminders_success_test() ->
    _ = catch meck:unload(group_schedule_repo),
    meck:new(group_schedule_repo, [passthrough, no_link]),
    %% T7 归档写守卫收口适配：personal 直通 + with_tx 直跑（DS 层走 _tx 变体）
    _ = catch meck:unload(workspace_resolver),
    _ = catch meck:unload(elib_pg),
    meck:new(workspace_resolver, [passthrough, no_link]),
    meck:new(elib_pg, [passthrough, no_link]),
    meck:expect(workspace_resolver, resolve_workspace, fun(_Target) -> personal end),
    meck:expect(elib_pg, with_tx, fun(TxFun) -> TxFun(fake_conn) end),
    meck:expect(group_schedule_repo, list_pending_reminds, fun() ->
        {ok, [#{<<"id">> => 3001, <<"schedule_id">> => <<"sched_123">>, <<"user_id">> => 789}]}
    end),
    %% R18：派发前 claim CAS（is_sent false→true）
    meck:expect(group_schedule_repo, lock_schedule_tx, fun(_, _) ->
        {ok, [
            #{
                <<"status">> => 1,
                <<"title">> => <<"t">>,
                <<"start_at">> => <<"2026-02-20T10:00:00Z">>
            }
        ]}
    end),
    meck:expect(group_schedule_repo, claim_remind_tx, fun(_, _, _, _) -> {ok, 1} end),
    meck:expect(group_schedule_repo, claim_remind, fun(_Id) -> {ok, 1} end),
    meck:expect(group_schedule_repo, find_by_schedule_id, fun(_ScheduleId) ->
        #{
            <<"title">> => <<"会议提醒"/utf8>>,
            <<"start_at">> => <<"2026-02-20T10:00:00Z">>,
            <<"status">> => 1
        }
    end),
    _ = catch meck:unload(msg_s2c_ds),
    meck:new(msg_s2c_ds, [passthrough, no_link]),
    meck:expect(msg_s2c_ds, stage_schedule_remind_tx, fun(_, _, _, _) -> ok end),
    meck:expect(msg_s2c_ds, send, fun(_From, _To, _Action, _MsgId, _Body, _Payload, _Save) ->
        ok
    end),

    Result = group_schedule_logic:process_reminders(),

    ?assertEqual({ok, 1}, Result),
    meck:unload(msg_s2c_ds),
    _ = catch meck:unload(workspace_resolver),
    _ = catch meck:unload(elib_pg),
    meck:unload(group_schedule_repo),
    _ = catch meck:unload(group_ds).

process_reminders_failed_delivery_stays_pending_test() ->
    meck:new(group_schedule_ds, [passthrough, no_link]),
    try
        meck:expect(group_schedule_ds, list_pending_reminds, fun() ->
            {ok, [
                #{<<"id">> => 3001, <<"schedule_id">> => <<"sched_retry">>, <<"user_id">> => 789}
            ]}
        end),
        meck:expect(group_schedule_ds, dispatch_remind, fun(_, _, _) -> {error, staging_failed} end),
        ?assertEqual({ok, 0}, group_schedule_logic:process_reminders()),
        meck:expect(group_schedule_ds, dispatch_remind, fun(_, _, _) -> {written, sent} end),
        ?assertEqual({ok, 1}, group_schedule_logic:process_reminders())
    after
        meck:unload(group_schedule_ds)
    end.

process_reminders_unavailable_then_recovers_test_() ->
    {timeout, 30, fun() ->
        pure_mock_fixture:run(fun() ->
            pure_mock_fixture:with_mocks(
                [
                    {group_schedule_ds, [
                        {list_pending_reminds, 0, fun() -> {error, {dependency_timeout, pgsql}} end},
                        {dispatch_remind, 3, fun(_, _, _) -> {written, sent} end}
                    ]}
                ],
                fun() ->
                    ?assertEqual(
                        {error, {dependency_timeout, pgsql}},
                        group_schedule_logic:process_reminders()
                    ),
                    ?assertEqual(0, meck:num_calls(group_schedule_ds, dispatch_remind, 3)),
                    meck:expect(group_schedule_ds, list_pending_reminds, fun() ->
                        {ok, [
                            #{
                                <<"id">> => 3001,
                                <<"schedule_id">> => <<"schedule">>,
                                <<"user_id">> => 789
                            }
                        ]}
                    end),
                    ?assertEqual({ok, 1}, group_schedule_logic:process_reminders()),
                    ?assert(
                        meck:called(group_schedule_ds, dispatch_remind, [3001, <<"schedule">>, 789])
                    )
                end
            )
        end)
    end}.

process_reminders_empty_test() ->
    _ = catch meck:unload(group_schedule_repo),
    meck:new(group_schedule_repo, [passthrough, no_link]),
    %% T7 归档写守卫收口适配：personal 直通 + with_tx 直跑（DS 层走 _tx 变体）
    _ = catch meck:unload(workspace_resolver),
    _ = catch meck:unload(elib_pg),
    meck:new(workspace_resolver, [passthrough, no_link]),
    meck:new(elib_pg, [passthrough, no_link]),
    meck:expect(workspace_resolver, resolve_workspace, fun(_Target) -> personal end),
    meck:expect(elib_pg, with_tx, fun(TxFun) -> TxFun(fake_conn) end),
    meck:expect(group_schedule_repo, list_pending_reminds, fun() ->
        {ok, []}
    end),

    Result = group_schedule_logic:process_reminders(),

    ?assertEqual({ok, 0}, Result),
    _ = catch meck:unload(workspace_resolver),
    _ = catch meck:unload(elib_pg),
    meck:unload(group_schedule_repo),
    _ = catch meck:unload(group_ds).

%% ===================================================================
%% 边界条件测试
%% ===================================================================

create_schedule_with_empty_title_test() ->
    _ = catch meck:unload(group_schedule_repo),
    meck:new(group_schedule_repo, [passthrough, no_link]),
    %% T7 归档写守卫收口适配：personal 直通 + with_tx 直跑（DS 层走 _tx 变体）
    _ = catch meck:unload(workspace_resolver),
    _ = catch meck:unload(elib_pg),
    meck:new(workspace_resolver, [passthrough, no_link]),
    meck:new(elib_pg, [passthrough, no_link]),
    meck:expect(workspace_resolver, resolve_workspace, fun(_Target) -> personal end),
    meck:expect(elib_pg, with_tx, fun(TxFun) -> TxFun(fake_conn) end),
    meck:expect(group_schedule_repo, insert_tx, fun(_Conn, _Data) ->
        {error, {missing_field, title}}
    end),
    _ = catch meck:unload(elib_dt),
    meck:new(elib_dt, [passthrough, no_link]),
    meck:expect(elib_dt, now, fun() -> 1640995200000 end),
    meck:expect(elib_dt, timestamp, fun() -> 1640995200000 end),
    _ = catch meck:unload(group_ds),
    meck:new(group_ds, [passthrough, no_link]),
    meck:expect(group_ds, is_member, fun(_Uid, _Gid) -> true end),
    %% B4 群级 fail-closed 门（group_e2ee_gate）：schedule 逻辑测试不触真库，
    %% 门默认关（{ok,0}），与 msg_c2g_logic_tests 同口径
    meck:expect(group_ds, e2ee_mode, fun(_Gid) -> {ok, 0} end),

    Result = group_schedule_logic:create_schedule(
        123,
        456,
        <<>>,
        <<>>,
        <<>>,
        <<"2026-02-20T10:00:00Z">>,
        <<"2026-02-20T11:00:00Z">>,
        15,
        []
    ),

    ?assertMatch({error, {missing_field, title}}, Result),
    meck:unload(elib_dt),
    meck:unload(group_ds),
    _ = catch meck:unload(workspace_resolver),
    _ = catch meck:unload(elib_pg),
    meck:unload(group_schedule_repo),
    _ = catch meck:unload(group_ds).

create_schedule_with_too_many_participants_test() ->
    _ = catch meck:unload(group_schedule_repo),
    meck:new(group_schedule_repo, [passthrough, no_link]),
    %% T7 归档写守卫收口适配：personal 直通 + with_tx 直跑（DS 层走 _tx 变体）
    _ = catch meck:unload(workspace_resolver),
    _ = catch meck:unload(elib_pg),
    meck:new(workspace_resolver, [passthrough, no_link]),
    meck:new(elib_pg, [passthrough, no_link]),
    meck:expect(workspace_resolver, resolve_workspace, fun(_Target) -> personal end),
    meck:expect(elib_pg, with_tx, fun(TxFun) -> TxFun(fake_conn) end),
    meck:expect(group_schedule_repo, insert_tx, fun(_Conn, _Data) ->
        {ok, 1001, #{<<"id">> => 1001, <<"schedule_id">> => <<"sched_123">>}}
    end),
    _ = catch meck:unload(group_ds),
    meck:new(group_ds, [passthrough, no_link]),
    meck:expect(group_ds, is_member, fun(_Uid, _Gid) -> true end),
    %% B4 群级 fail-closed 门（group_e2ee_gate）：schedule 逻辑测试不触真库，
    %% 门默认关（{ok,0}），与 msg_c2g_logic_tests 同口径
    meck:expect(group_ds, e2ee_mode, fun(_Gid) -> {ok, 0} end),

    % 生成超过限制的参与人列表
    ParticipantIds = lists:seq(1, 101),

    Result = group_schedule_logic:create_schedule(
        123,
        456,
        <<"会议"/utf8>>,
        <<>>,
        <<>>,
        <<"2026-02-20T10:00:00Z">>,
        <<"2026-02-20T11:00:00Z">>,
        15,
        ParticipantIds
    ),

    ?assertMatch({error, too_many_participants}, Result),
    ?assertEqual(1, meck:num_calls(group_ds, is_member, '_')),
    ?assertEqual(0, meck:num_calls(group_schedule_repo, insert_tx, '_')),
    meck:unload(group_ds),
    _ = catch meck:unload(workspace_resolver),
    _ = catch meck:unload(elib_pg),
    meck:unload(group_schedule_repo),
    _ = catch meck:unload(group_ds).

create_schedule_not_group_member_test() ->
    _ = catch meck:unload(group_ds),
    meck:new(group_ds, [passthrough, no_link]),
    meck:expect(group_ds, is_member, fun(_Uid, _Gid) -> false end),

    Result = group_schedule_logic:create_schedule(
        123,
        456,
        <<"会议"/utf8>>,
        <<>>,
        <<>>,
        <<"2026-02-20T10:00:00Z">>,
        <<"2026-02-20T11:00:00Z">>,
        15,
        []
    ),

    ?assertMatch({error, not_group_member}, Result),
    meck:unload(group_ds).

%% ===================================================================
%% R18：日程提醒改期/取消/调度生命周期
%% 规则（记录在案，R18-5）：已发送（is_sent=true）的提醒不因改期重发；
%% 改期只作废未发送提醒并按新 start_at 重建；取消作废全部未发送提醒。
%% 所有用例 mock 推送层（msg_s2c_ds），不触生产推送通道。
%% ===================================================================

%% R18-1：改期（10:00→12:00）后作废旧未发送提醒并按新 start_at 重建
%% （mock 断言：cancel_pending_reminds 被调 + insert_remind 收到新 remind_at）
r18_update_reschedules_pending_reminds_test() ->
    _ = catch meck:unload(group_schedule_repo),
    _ = catch meck:unload(workspace_resolver),
    _ = catch meck:unload(elib_pg),
    _ = catch meck:unload(msg_s2c_ds),
    meck:new(group_schedule_repo, [passthrough, no_link]),
    meck:new(workspace_resolver, [passthrough, no_link]),
    meck:new(elib_pg, [passthrough, no_link]),
    meck:expect(workspace_resolver, resolve_workspace, fun(_T) -> personal end),
    meck:expect(elib_pg, with_tx, fun(F) -> F(fake_conn) end),
    %% B′：staging 身份查询 mock（行缺身份键 → 零副作用跳过，用例焦点不变）
    meck:expect(elib_pg, query, fun(_C, _S, _P) -> {ok, []} end),
    Now = 1000000000000,
    _ = catch meck:unload(elib_dt),
    meck:new(elib_dt, [passthrough, no_link]),
    meck:expect(elib_dt, now, fun() -> Now end),
    %% StartAt(12:00Z) 解析为未来毫秒；其余返回当前
    meck:expect(elib_dt, rfc3339_to, fun
        (<<"2026-02-20T12:00:00Z">>) -> Now + 7200000;
        (_X) -> Now
    end),
    meck:expect(elib_dt, to_rfc3339, fun(X) -> X end),
    NewStartAt = <<"2026-02-20T12:00:00Z">>,
    meck:expect(group_schedule_repo, find_by_schedule_id, fun(_Id) ->
        #{
            <<"id">> => 1001,
            <<"creator_id">> => 55,
            <<"status">> => 1,
            <<"remind_before">> => 15,
            <<"group_id">> => 123,
            <<"title">> => <<"t">>,
            <<"start_at">> => NewStartAt
        }
    end),
    meck:expect(group_schedule_repo, lock_schedule_tx, fun(_, _) ->
        {ok, [#{<<"id">> => 1001, <<"status">> => 1, <<"remind_before">> => 15}]}
    end),
    meck:expect(group_schedule_repo, update_tx, fun(_Conn, _Id, _Data) -> {ok, 1} end),
    meck:expect(group_schedule_repo, list_reserved_reminders_tx, fun(_, _) -> {ok, []} end),
    meck:expect(group_schedule_repo, cancel_pending_reminds_tx, fun(_Conn, _SchedId) ->
        {ok, 2}
    end),
    meck:expect(group_schedule_repo, list_participants_tx, fun(_Conn, _SchedId) ->
        {ok, [#{<<"user_id">> => 789, <<"status">> => 1}]}
    end),
    %% ds guard 路径走 _tx 变体；直调路径走 insert_remind——两处都捕获
    MeckInsert = fun(Data) ->
        %% 新 remind_at = 12:00 - 15min；旧提醒（9:45）已作废
        %% （create_remind_records 用原子键构造）
        #{remind_at := RemindAt} = Data,
        store(r18_remind_at, RemindAt),
        {ok, 3002, #{<<"id">> => 3002}}
    end,
    meck:expect(group_schedule_repo, insert_remind, MeckInsert),
    meck:expect(group_schedule_repo, insert_remind_tx, fun(_Conn, Data) -> MeckInsert(Data) end),

    Result = group_schedule_logic:update_schedule(
        <<"sched_123">>, 55, <<"t2">>, <<>>, <<>>, NewStartAt, <<"2026-02-20T13:00:00Z">>
    ),

    ?assertEqual(ok, Result),
    ?assert(meck:called(group_schedule_repo, cancel_pending_reminds_tx, ['_', '_'])),
    RemindAt = fetch(r18_remind_at),
    %% 12:00Z(mock 解析为 Now+7200000) - 15min = Now+6300000
    ?assert(is_integer(RemindAt)),
    ?assertEqual(Now + 7200000 - 15 * 60 * 1000, RemindAt),
    _ = catch meck:unload(elib_dt),
    _ = catch meck:unload(workspace_resolver),
    _ = catch meck:unload(elib_pg),
    meck:unload(group_schedule_repo),
    _ = catch meck:unload(group_ds).

%% R18-2：取消日程后作废全部待发提醒（不发送）
r18_cancel_stops_pending_reminds_test() ->
    _ = catch meck:unload(group_schedule_repo),
    _ = catch meck:unload(workspace_resolver),
    _ = catch meck:unload(elib_pg),
    meck:new(group_schedule_repo, [passthrough, no_link]),
    meck:new(workspace_resolver, [passthrough, no_link]),
    meck:new(elib_pg, [passthrough, no_link]),
    meck:expect(workspace_resolver, resolve_workspace, fun(_T) -> personal end),
    meck:expect(elib_pg, with_tx, fun(F) -> F(fake_conn) end),
    %% B′：staging 身份查询 mock（行缺身份键 → 零副作用跳过，用例焦点不变）
    meck:expect(elib_pg, query, fun(_C, _S, _P) -> {ok, []} end),
    meck:expect(group_schedule_repo, find_by_schedule_id, fun(_Id) ->
        #{<<"id">> => 1001, <<"creator_id">> => 55, <<"status">> => 1}
    end),
    meck:expect(group_schedule_repo, lock_schedule_tx, fun(_, _) ->
        {ok, [#{<<"id">> => 1001, <<"status">> => 1, <<"remind_before">> => undefined}]}
    end),
    meck:expect(group_schedule_repo, update_status_tx, fun(_C, _DbId, _St) -> {ok, 1} end),
    meck:expect(group_schedule_repo, list_reserved_reminders_tx, fun(_, _) -> {ok, []} end),
    meck:expect(group_schedule_repo, cancel_pending_reminds_tx, fun(_Conn, _SchedId) -> {ok, 3} end),

    Result = group_schedule_logic:cancel_schedule(<<"sched_123">>, 55),

    ?assertEqual(ok, Result),
    %% 取消后待发提醒被作废
    ?assert(meck:called(group_schedule_repo, cancel_pending_reminds_tx, ['_', <<"sched_123">>])),
    _ = catch meck:unload(workspace_resolver),
    _ = catch meck:unload(elib_pg),
    meck:unload(group_schedule_repo),
    _ = catch meck:unload(group_ds).

%% R18-3：worker 读到旧记录后日程被取消 → 发送前状态复查跳过，不误发
r18_cancelled_schedule_skips_send_test() ->
    _ = catch meck:unload(group_schedule_repo),
    _ = catch meck:unload(workspace_resolver),
    _ = catch meck:unload(elib_pg),
    _ = catch meck:unload(msg_s2c_ds),
    meck:new(group_schedule_repo, [passthrough, no_link]),
    meck:new(workspace_resolver, [passthrough, no_link]),
    meck:new(elib_pg, [passthrough, no_link]),
    meck:new(msg_s2c_ds, [passthrough, no_link]),
    meck:expect(msg_s2c_ds, stage_schedule_remind_tx, fun(_, _, _, _) -> ok end),
    meck:expect(workspace_resolver, resolve_workspace, fun(_T) -> personal end),
    meck:expect(elib_pg, with_tx, fun(F) -> F(fake_conn) end),
    meck:expect(group_schedule_repo, list_pending_reminds, fun() ->
        {ok, [#{<<"id">> => 3001, <<"schedule_id">> => <<"sched_x">>, <<"user_id">> => 789}]}
    end),
    meck:expect(group_schedule_repo, lock_schedule_tx, fun(_, _) ->
        {ok, [
            #{
                <<"status">> => 4,
                <<"title">> => <<"t">>,
                <<"start_at">> => <<"2026-02-20T10:00:00Z">>
            }
        ]}
    end),
    meck:expect(group_schedule_repo, claim_remind_tx, fun(_, _, _, _) -> {ok, 1} end),
    meck:expect(group_schedule_repo, claim_remind, fun(_Id) -> {ok, 1} end),
    %% 日程已被取消（status=4）：发送前复查发现，跳过
    meck:expect(group_schedule_repo, find_by_schedule_id, fun(_Id) ->
        #{
            <<"title">> => <<"t">>,
            <<"start_at">> => <<"2026-02-20T10:00:00Z">>,
            <<"status">> => 4
        }
    end),

    Result = group_schedule_logic:process_reminders(),

    ?assertEqual({ok, 0}, Result),
    %% 不触达推送通道
    ?assertNot(meck:called(msg_s2c_ds, stage_schedule_remind_tx, '_')),
    meck:unload(msg_s2c_ds),
    _ = catch meck:unload(workspace_resolver),
    _ = catch meck:unload(elib_pg),
    meck:unload(group_schedule_repo),
    _ = catch meck:unload(group_ds).

%% R18-4：claim CAS 幂等——并发 worker 认领失败（0）不重发
r18_claim_cas_prevents_duplicate_test() ->
    _ = catch meck:unload(group_schedule_repo),
    _ = catch meck:unload(workspace_resolver),
    _ = catch meck:unload(elib_pg),
    _ = catch meck:unload(msg_s2c_ds),
    meck:new(group_schedule_repo, [passthrough, no_link]),
    meck:new(workspace_resolver, [passthrough, no_link]),
    meck:new(elib_pg, [passthrough, no_link]),
    meck:new(msg_s2c_ds, [passthrough, no_link]),
    meck:expect(msg_s2c_ds, stage_schedule_remind_tx, fun(_, _, _, _) -> ok end),
    meck:expect(workspace_resolver, resolve_workspace, fun(_T) -> personal end),
    meck:expect(elib_pg, with_tx, fun(F) -> F(fake_conn) end),
    meck:expect(group_schedule_repo, list_pending_reminds, fun() ->
        {ok, [#{<<"id">> => 3001, <<"schedule_id">> => <<"sched_y">>, <<"user_id">> => 789}]}
    end),
    %% 另一 worker 已认领（返回 0）
    meck:expect(group_schedule_repo, lock_schedule_tx, fun(_, _) ->
        {ok, [
            #{
                <<"status">> => 1,
                <<"title">> => <<"t">>,
                <<"start_at">> => <<"2026-02-20T10:00:00Z">>
            }
        ]}
    end),
    meck:expect(group_schedule_repo, claim_remind_tx, fun(_, _, _, _) -> {ok, 0} end),
    meck:expect(group_schedule_repo, claim_remind, fun(_Id) -> {ok, 0} end),
    meck:expect(group_schedule_repo, find_by_schedule_id, fun(_Id) ->
        #{
            <<"title">> => <<"t">>,
            <<"start_at">> => <<"2026-02-20T10:00:00Z">>,
            <<"status">> => 1
        }
    end),

    Result = group_schedule_logic:process_reminders(),

    ?assertEqual({ok, 0}, Result),
    ?assertNot(meck:called(msg_s2c_ds, stage_schedule_remind_tx, '_')),
    meck:unload(msg_s2c_ds),
    _ = catch meck:unload(workspace_resolver),
    _ = catch meck:unload(elib_pg),
    meck:unload(group_schedule_repo),
    _ = catch meck:unload(group_ds).

%% R18-5（规则验证）：认领成功 + 日程活跃 → 正常发送一次
r18_active_schedule_sends_once_test() ->
    _ = catch meck:unload(group_schedule_repo),
    _ = catch meck:unload(workspace_resolver),
    _ = catch meck:unload(elib_pg),
    _ = catch meck:unload(msg_s2c_ds),
    meck:new(group_schedule_repo, [passthrough, no_link]),
    meck:new(workspace_resolver, [passthrough, no_link]),
    meck:new(elib_pg, [passthrough, no_link]),
    meck:new(msg_s2c_ds, [passthrough, no_link]),
    meck:expect(msg_s2c_ds, stage_schedule_remind_tx, fun(fake_conn, 3001, 789, _) -> ok end),
    meck:expect(workspace_resolver, resolve_workspace, fun(_T) -> personal end),
    meck:expect(elib_pg, with_tx, fun(F) -> F(fake_conn) end),
    meck:expect(group_schedule_repo, list_pending_reminds, fun() ->
        {ok, [#{<<"id">> => 3001, <<"schedule_id">> => <<"sched_z">>, <<"user_id">> => 789}]}
    end),
    meck:expect(group_schedule_repo, lock_schedule_tx, fun(_, _) ->
        {ok, [
            #{
                <<"status">> => 1,
                <<"title">> => <<"t">>,
                <<"start_at">> => <<"2026-02-20T10:00:00Z">>
            }
        ]}
    end),
    meck:expect(group_schedule_repo, claim_remind_tx, fun(_, _, _, _) -> {ok, 1} end),
    meck:expect(group_schedule_repo, claim_remind, fun(_Id) -> {ok, 1} end),
    meck:expect(group_schedule_repo, find_by_schedule_id, fun(_Id) ->
        #{
            <<"title">> => <<"t">>,
            <<"start_at">> => <<"2026-02-20T10:00:00Z">>,
            <<"status">> => 1
        }
    end),
    meck:expect(msg_s2c_ds, send, fun(_F, _To, _A, _M, _B, _P, _S) -> ok end),

    Result = group_schedule_logic:process_reminders(),

    ?assertEqual({ok, 1}, Result),
    ?assertEqual(1, meck:num_calls(msg_s2c_ds, stage_schedule_remind_tx, 4)),
    meck:unload(msg_s2c_ds),
    _ = catch meck:unload(workspace_resolver),
    _ = catch meck:unload(elib_pg),
    meck:unload(group_schedule_repo),
    _ = catch meck:unload(group_ds).

%% 测试辅助：进程字典存取（捕获 insert_remind 参数）
store(Key, Val) -> put(Key, Val).
fetch(Key) -> get(Key).

confirm_participation_rechecks_schedule_under_lock_test_() ->
    [
        {"cancelled while waiting for the transaction",
            locked_participation_rejection(
                {ok, [#{<<"id">> => 1001, <<"status">> => 4}]}, schedule_cancelled
            )},
        {"removed before the transaction",
            locked_participation_rejection({ok, []}, schedule_not_found)}
    ].

locked_participation_rejection(LockedResult, ExpectedError) ->
    ?WITH_MECKS(
        [
            {workspace_guard, [{write_tx, 2, fun(_, TxFun) -> TxFun(fake_conn) end}]},
            {group_ds, [{is_member, 2, fun(456, 123) -> true end}]},
            {group_schedule_repo, [
                {find_by_schedule_id, 1, fun(<<"sched_123">>) ->
                    #{<<"id">> => 1001, <<"group_id">> => 123, <<"status">> => 1}
                end},
                {lock_schedule_tx, 2, fun(fake_conn, <<"sched_123">>) -> LockedResult end},
                {update_participant_status_tx, 4, fun(_, _, _, _) ->
                    error(unexpected_participation_write)
                end}
            ]}
        ],
        fun() ->
            ?assertEqual(
                {error, ExpectedError},
                group_schedule_logic:confirm_participation(<<"sched_123">>, 456, true)
            ),
            ?assertEqual(1, meck:num_calls(group_schedule_repo, lock_schedule_tx, '_')),
            ?assertEqual(0, meck:num_calls(group_schedule_repo, update_participant_status_tx, '_'))
        end
    ).

schedule_confirm_rejects_cancelled_schedule_test_() ->
    ?WITH_MECKS(
        [
            {group_schedule_ds, [
                {'find_by_schedule_id', 1, fun(_ScheduleId) ->
                    #{<<"group_id">> => 101, <<"status">> => 4}
                end}
            ]}
        ],
        fun() ->
            ?assertEqual(
                {error, schedule_cancelled},
                group_schedule_logic:confirm_participation(<<"sched_cancelled">>, 789, true)
            )
        end
    ).

schedule_confirm_rejects_non_member_test_() ->
    ?WITH_MECKS(
        [
            {group_schedule_ds, [
                {'find_by_schedule_id', 1, fun(_ScheduleId) ->
                    #{<<"group_id">> => 101, <<"status">> => 1}
                end},
                {update_participant_status, 3, fun(_, _, _) ->
                    error(unexpected_participation_write)
                end}
            ]},
            {group_ds, [{'is_member', 2, fun(789, 101) -> false end}]}
        ],
        fun() ->
            ?assertEqual(
                {error, not_group_member},
                group_schedule_logic:confirm_participation(<<"sched_123">>, 789, true)
            ),
            ?assertEqual(0, meck:num_calls(group_schedule_ds, update_participant_status, '_'))
        end
    ).

schedule_create_rejects_non_member_invitee_test_() ->
    ?WITH_MECKS(
        [
            {group_ds, [
                {'is_member', 2, fun
                    (456, 101) -> true;
                    (789, 101) -> false
                end}
            ]}
        ],
        fun() ->
            ?assertEqual(
                {error, participant_not_group_member},
                group_schedule_logic:create_schedule(
                    101,
                    456,
                    <<"Planning">>,
                    <<>>,
                    <<>>,
                    <<"2026-12-10T10:00:00Z">>,
                    <<"2026-12-10T11:00:00Z">>,
                    15,
                    [789]
                )
            )
        end
    ).

%% ===================================================================
%% F：status_map / enrich_history_messages 测试
%% ===================================================================

mock_status_by_ids(Rows) ->
    _ = catch meck:unload(group_schedule_ds),
    meck:new(group_schedule_ds, [passthrough, no_link]),
    meck:expect(group_schedule_ds, status_by_ids, fun(_Ids) -> {ok, Rows} end).

status_map_builds_live_fields_test() ->
    mock_status_by_ids([
        #{
            <<"id">> => 1001,
            <<"status">> => 4,
            <<"end_at">> => <<"2026-02-20T11:00:00Z">>,
            <<"updated_at">> => <<"2026-12-11T12:00:00Z">>
        }
    ]),
    Map = group_schedule_logic:status_map([1001]),
    #{1001 := Fields} = Map,
    ?assertEqual(4, maps:get(<<"schedule_status">>, Fields)),
    ?assertEqual(<<"2026-02-20T11:00:00Z">>, maps:get(<<"end_time">>, Fields)),
    ?assertEqual(<<"2026-12-11T12:00:00Z">>, maps:get(<<"schedule_updated_at">>, Fields)),
    meck:unload(group_schedule_ds).

status_map_empty_ids_skips_ds_test() ->
    _ = catch meck:unload(group_schedule_ds),
    meck:new(group_schedule_ds, [passthrough, no_link]),
    ?assertEqual(#{}, group_schedule_logic:status_map([])),
    ?assertEqual(0, meck:num_calls(group_schedule_ds, status_by_ids, 1)),
    meck:unload(group_schedule_ds).

status_map_ds_error_fails_open_test() ->
    _ = catch meck:unload(group_schedule_ds),
    meck:new(group_schedule_ds, [passthrough, no_link]),
    meck:expect(group_schedule_ds, status_by_ids, fun(_Ids) -> {error, pg_down} end),
    ?assertEqual(#{}, group_schedule_logic:status_map([1001])),
    meck:unload(group_schedule_ds).

schedule_card_message() ->
    #{
        <<"msg_type">> => <<"groupSchedule">>,
        <<"payload">> => #{
            <<"id">> => <<"1001">>,
            <<"group_id">> => <<"9">>,
            <<"title">> => <<"T-H">>,
            <<"start_time">> => <<"2026-02-20T10:00:00Z">>
        }
    }.

enrich_history_merges_live_fields_test() ->
    mock_status_by_ids([
        #{
            <<"id">> => 1001,
            <<"status">> => 4,
            <<"end_at">> => <<"2026-02-20T11:00:00Z">>,
            <<"updated_at">> => <<"2026-12-11T12:00:00Z">>
        }
    ]),
    TextMsg = #{<<"msg_type">> => <<"text">>, <<"payload">> => #{<<"text">> => <<"hi">>}},
    BadPkMsg = #{<<"msg_type">> => <<"groupSchedule">>, <<"payload">> => #{<<"id">> => <<"abc">>}},
    [Card, Text, BadPk] = group_schedule_logic:enrich_history_messages([
        schedule_card_message(), TextMsg, BadPkMsg
    ]),
    Payload = maps:get(<<"payload">>, Card),
    %% 读时值覆盖快照、快照键保留
    ?assertEqual(4, maps:get(<<"schedule_status">>, Payload)),
    ?assertEqual(<<"2026-02-20T11:00:00Z">>, maps:get(<<"end_time">>, Payload)),
    ?assertEqual(<<"2026-12-11T12:00:00Z">>, maps:get(<<"schedule_updated_at">>, Payload)),
    ?assertEqual(<<"T-H">>, maps:get(<<"title">>, Payload)),
    %% 非日程消息原样
    ?assertEqual(#{<<"text">> => <<"hi">>}, maps:get(<<"payload">>, Text)),
    %% 非法主键卡片不注入
    ?assertEqual(#{<<"id">> => <<"abc">>}, maps:get(<<"payload">>, BadPk)),
    meck:unload(group_schedule_ds).

enrich_history_no_schedule_cards_skips_ds_test() ->
    _ = catch meck:unload(group_schedule_ds),
    meck:new(group_schedule_ds, [passthrough, no_link]),
    Msgs = [#{<<"msg_type">> => <<"text">>, <<"payload">> => #{<<"text">> => <<"hi">>}}],
    ?assertEqual(Msgs, group_schedule_logic:enrich_history_messages(Msgs)),
    ?assertEqual(0, meck:num_calls(group_schedule_ds, status_by_ids, 1)),
    meck:unload(group_schedule_ds).

enrich_history_failure_fails_open_test() ->
    _ = catch meck:unload(group_schedule_ds),
    meck:new(group_schedule_ds, [passthrough, no_link]),
    meck:expect(group_schedule_ds, status_by_ids, fun(_Ids) -> error(enrichment_boom) end),
    Msgs = [schedule_card_message()],
    ?assertEqual(Msgs, group_schedule_logic:enrich_history_messages(Msgs)),
    meck:unload(group_schedule_ds).

%% 归档信封行形状（msg_store）：外层 id=gc_ 消息 id，业务 payload 内嵌二级
%% （App archiveRowToOfflineShape 解信封取内嵌层）→ 注入必须落内嵌层。
enrich_history_envelope_archived_row_test() ->
    mock_status_by_ids([
        #{
            <<"id">> => 1001,
            <<"status">> => 4,
            <<"end_at">> => <<"2026-02-20T11:00:00Z">>,
            <<"updated_at">> => <<"2026-12-11T15:10:22.752040Z">>
        }
    ]),
    EnvMsg = #{
        <<"msg_type">> => <<"groupSchedule">>,
        <<"msg_id">> => <<"gc_x1">>,
        <<"payload">> => #{
            <<"id">> => <<"gc_x1">>,
            <<"type">> => <<"C2G">>,
            <<"ver">> => 2,
            <<"from">> => <<"123">>,
            <<"to">> => <<"456">>,
            <<"payload">> => #{
                <<"id">> => <<"1001">>,
                <<"title">> => <<"T-ENV">>,
                <<"start_time">> => <<"2026-02-20T10:00:00Z">>
            }
        }
    },
    [Card] = group_schedule_logic:enrich_history_messages([EnvMsg]),
    Envelope = maps:get(<<"payload">>, Card),
    %% 外层信封不带注入字段
    ?assertEqual(false, maps:is_key(<<"schedule_status">>, Envelope)),
    Inner = maps:get(<<"payload">>, Envelope),
    ?assertEqual(4, maps:get(<<"schedule_status">>, Inner)),
    ?assertEqual(<<"2026-02-20T11:00:00Z">>, maps:get(<<"end_time">>, Inner)),
    ?assertEqual(<<"2026-12-11T15:10:22.752040Z">>, maps:get(<<"schedule_updated_at">>, Inner)),
    ?assertEqual(<<"T-ENV">>, maps:get(<<"title">>, Inner)),
    meck:unload(group_schedule_ds).
%% ===================================================================
%% G：cancel_schedule_with_tip / publish_cancel_tip 测试
%% ===================================================================

tip_schedule_row() ->
    #{
        <<"id">> => 1001,
        <<"schedule_id">> => <<"sched_g1">>,
        <<"group_id">> => 66,
        <<"creator_id">> => 123,
        <<"status">> => 1,
        <<"title">> => <<"团队会议"/utf8>>
    }.

mock_tip_env(Row, PublishResult) ->
    _ = catch meck:unload(group_schedule_ds),
    meck:new(group_schedule_ds, [passthrough, no_link]),
    meck:expect(group_schedule_ds, find_by_schedule_id, fun(_ScheduleId) -> Row end),
    meck:expect(group_schedule_ds, cancel_with_reminders, fun(_ScheduleId, _Id) -> {ok, 1} end),
    _ = catch meck:unload(user_ds),
    meck:new(user_ds, [passthrough, no_link]),
    meck:expect(user_ds, find_by_id, fun(_Uid, _Column) ->
        #{<<"nickname">> => <<"张三"/utf8>>}
    end),
    _ = catch meck:unload(group_collab_message_logic),
    meck:new(group_collab_message_logic, [passthrough, no_link]),
    meck:expect(group_collab_message_logic, publish, fun(Gid, Creator, Type, ResourceId, Payload) ->
        put(tip_capture, #{
            gid => Gid,
            creator => Creator,
            type => Type,
            resource_id => ResourceId,
            payload => Payload
        }),
        PublishResult
    end),
    _ = catch meck:unload(elib_dt),
    meck:new(elib_dt, [passthrough, no_link]),
    meck:expect(elib_dt, millisecond, fun() -> 1640995200000 end),
    ok.

unload_tip_env() ->
    _ = catch meck:unload(group_schedule_ds),
    _ = catch meck:unload(user_ds),
    _ = catch meck:unload(group_collab_message_logic),
    _ = catch meck:unload(elib_dt),
    ok.

cancel_schedule_with_tip_publishes_system_tip_test() ->
    mock_tip_env(tip_schedule_row(), {ok, #{<<"id">> => <<"gc_1">>}}),
    Result = group_schedule_logic:cancel_schedule_with_tip(<<"sched_g1">>, 123),
    ?assertMatch(
        {ok, #{schedule_id := <<"sched_g1">>, id := <<"1001">>, chat_message := _}},
        Result
    ),
    #{gid := Gid, creator := Creator, type := Type, payload := Payload} = erase(tip_capture),
    ?assertEqual(66, Gid),
    ?assertEqual(123, Creator),
    %% 不新增 msg_type：复用 text
    ?assertEqual(<<"text">>, Type),
    ?assertEqual(true, maps:get(<<"system_tip">>, Payload)),
    ?assertEqual(<<"sched_g1">>, maps:get(<<"schedule_id">>, Payload)),
    Text = maps:get(<<"text">>, Payload),
    ?assertNotEqual(nomatch, binary:match(Text, <<"张三"/utf8>>)),
    ?assertNotEqual(nomatch, binary:match(Text, <<"团队会议"/utf8>>)),
    unload_tip_env().

cancel_schedule_with_tip_publish_failure_still_cancels_test() ->
    mock_tip_env(tip_schedule_row(), {error, journal_unavailable}),
    Result = group_schedule_logic:cancel_schedule_with_tip(<<"sched_g1">>, 123),
    %% 取消成功、chat_message 缺省（fail-open）
    ?assertMatch({ok, #{schedule_id := <<"sched_g1">>, id := <<"1001">>}}, Result),
    {ok, Base} = Result,
    ?assertEqual(false, maps:is_key(chat_message, Base)),
    unload_tip_env().

cancel_schedule_with_tip_crash_fails_open_test() ->
    mock_tip_env(tip_schedule_row(), {ok, #{<<"id">> => <<"gc_1">>}}),
    %% nickname 查询崩溃 → 提示链路 fail-open，取消不回滚
    meck:expect(user_ds, find_by_id, fun(_Uid, _Column) -> error(nickname_boom) end),
    Result = group_schedule_logic:cancel_schedule_with_tip(<<"sched_g1">>, 123),
    ?assertMatch({ok, #{schedule_id := <<"sched_g1">>, id := <<"1001">>}}, Result),
    unload_tip_env().

cancel_schedule_with_tip_already_cancelled_test() ->
    Row = tip_schedule_row(),
    mock_tip_env(Row#{<<"status">> => 4}, {ok, #{<<"id">> => <<"gc_1">>}}),
    ?assertEqual(
        {error, already_cancelled},
        group_schedule_logic:cancel_schedule_with_tip(<<"sched_g1">>, 123)
    ),
    ?assertEqual(0, meck:num_calls(group_schedule_ds, cancel_with_reminders, 2)),
    unload_tip_env().

cancel_schedule_with_tip_unauthorized_test() ->
    mock_tip_env(tip_schedule_row(), {ok, #{<<"id">> => <<"gc_1">>}}),
    ?assertEqual(
        {error, unauthorized},
        group_schedule_logic:cancel_schedule_with_tip(<<"sched_g1">>, 999)
    ),
    ?assertEqual(0, meck:num_calls(group_schedule_ds, cancel_with_reminders, 2)),
    unload_tip_env().

cancel_schedule_with_tip_not_found_test() ->
    _ = catch meck:unload(group_schedule_ds),
    meck:new(group_schedule_ds, [passthrough, no_link]),
    meck:expect(group_schedule_ds, find_by_schedule_id, fun(_ScheduleId) -> #{} end),
    ?assertEqual(
        {error, not_found},
        group_schedule_logic:cancel_schedule_with_tip(<<"sched_g1">>, 123)
    ),
    _ = catch meck:unload(group_schedule_ds),
    ok.
