-module(group_schedule_ds_tests).
-include_lib("eunit/include/eunit.hrl").

%%%===================================================================
%%% @doc group_schedule_ds B′（schedule_invalidate 薄失效事件）EUnit 测试
%%%
%%% 覆盖（O3.1 §7.1 B′ 组 + O3.2 追加）：
%%%   ① cancel/update/admin cancel/admin restore 四条写路径均同事务 staging；
%%%   ② send_tx 失败（非 23505）=throw {abort_tx,_} 整体回滚（fail-fast）；
%%%   ⑥ 同键重放 23505 幂等归一 ok；
%%%   ⑦/⑧ EffectKey 第 4 段=txid：连续操作异键（txid 全局单调不碰撞）；
%%%   锁行缺 group_id（单测 mock 形态）→ 零副作用跳过 staging。
%%%===================================================================

%% 事务守卫：personal 直通 + with_tx 直跑 fake_conn。
setup_tx_guard() ->
    _ = catch meck:unload(workspace_resolver),
    meck:new(workspace_resolver, [passthrough, no_link]),
    meck:expect(workspace_resolver, resolve_workspace, fun(_Target) -> personal end),
    _ = catch meck:unload(elib_pg),
    meck:new(elib_pg, [passthrough, no_link]),
    meck:expect(elib_pg, with_tx, fun(TxFun) -> TxFun(fake_conn) end),
    ok.

setup_repo_lock(Row, LockFun) ->
    _ = catch meck:unload(group_schedule_repo),
    meck:new(group_schedule_repo, [passthrough, no_link]),
    meck:expect(group_schedule_repo, LockFun, fun(_Conn, _Key) -> {ok, [Row]} end),
    meck:expect(group_schedule_repo, update_status_tx, fun(_Conn, _Id, _Status) -> {ok, 1} end),
    meck:expect(group_schedule_repo, update_tx, fun(_Conn, _Id, _Data) -> {ok, 1} end),
    meck:expect(group_schedule_repo, cancel_pending_reminds_tx, fun(_Conn, _ScheduleId) ->
        {ok, 1}
    end),
    %% Cancel/update hold the journal-reserved reminders in the same transaction.
    meck:expect(group_schedule_repo, list_reserved_reminders_tx, fun(_Conn, _ScheduleId) ->
        {ok, []}
    end),
    meck:expect(group_schedule_repo, list_participants_tx, fun(_Conn, _ScheduleId) ->
        {ok, []}
    end),
    ok.

%% 同事务身份查询：staging 身份（group_id/creator_id）+txid/updated_at
%% （一条 SELECT 四值同源；锁查询列清单不得扩，remind pg gate 回归不变式）
expect_identity_query(Txid, UpdatedAt) ->
    meck:expect(elib_pg, query, fun(_Conn, _Sql, _Params) ->
        {ok, [
            #{
                <<"group_id">> => 66,
                <<"creator_id">> => 456,
                <<"txid">> => Txid,
                <<"updated_at">> => UpdatedAt
            }
        ]}
    end),
    ok.

%% 成员与 S2C 投递 mock（send_tx 捕获入参供断言）
expect_members_and_capture(Uids) ->
    _ = catch meck:unload(group_member_ds),
    meck:new(group_member_ds, [passthrough, no_link]),
    meck:expect(group_member_ds, member_uids_tx, fun(_Conn, _Gid) -> {ok, Uids} end),
    _ = catch meck:unload(msg_s2c_ds),
    meck:new(msg_s2c_ds, [passthrough, no_link]),
    meck:expect(msg_s2c_ds, send_tx, fun(_Conn, FromId, Recipients, Action, Payload, EffectKey) ->
        put(
            bprime_capture,
            #{
                from => FromId,
                to => Recipients,
                action => Action,
                payload => Payload,
                effect_key => EffectKey
            }
        ),
        ok
    end),
    ok.

unload_bprime() ->
    _ = catch meck:unload(group_member_ds),
    _ = catch meck:unload(msg_s2c_ds),
    _ = catch meck:unload(group_schedule_repo),
    _ = catch meck:unload(elib_pg),
    _ = catch meck:unload(workspace_resolver),
    ok.

%% 锁行（schedule_id 形态，cancel_with_reminders/update_with_reminders 用；
%% 不含 group_id/creator_id——staging 身份走跟随 SELECT，锁列清单钉死）
locked_row() ->
    #{
        <<"id">> => 9900001,
        <<"schedule_id">> => <<"sched_b1">>,
        <<"status">> => 1,
        <<"title">> => <<"T-B1">>,
        <<"start_at">> => <<"2026-02-20T10:00:00Z">>,
        <<"remind_before">> => 15
    }.

%% 锁行（PK 形态，update_status/2 用）
locked_row_by_id() ->
    #{
        <<"id">> => 9900001,
        <<"schedule_id">> => <<"sched_b1">>,
        <<"status">> => 1
    }.

%% ------------------------------------------------------------------
%% ① 用户取消路径：全员（含操作者）staging，payload/EffectKey 精确
%% ------------------------------------------------------------------
cancel_stages_schedule_invalidate_test() ->
    setup_tx_guard(),
    setup_repo_lock(locked_row(), lock_schedule_tx),
    expect_identity_query(424242, <<"2026-12-11T12:00:00Z">>),
    expect_members_and_capture([456, 789, 1011]),
    ?assertEqual({ok, 1}, group_schedule_ds:cancel_with_reminders(<<"sched_b1">>, 9900001)),
    #{
        from := From,
        to := To,
        action := Action,
        payload := Payload,
        effect_key := EffectKey
    } = erase(bprime_capture),
    %% 操作者本人也在收件人（多端同步），全员来自 member_uids_tx
    ?assertEqual(456, From),
    ?assertEqual([456, 789, 1011], To),
    ?assertEqual(<<"schedule_invalidate">>, Action),
    %% 硬约束：group_id 十进制字符串；薄失效不携权威状态字段
    ?assertEqual(<<"66">>, maps:get(<<"group_id">>, Payload)),
    ?assertEqual(<<"sched_b1">>, maps:get(<<"schedule_id">>, Payload)),
    ?assertEqual(<<"cancel">>, maps:get(<<"action">>, Payload)),
    ?assertEqual(<<"2026-12-11T12:00:00Z">>, maps:get(<<"updated_at">>, Payload)),
    ?assertEqual(false, maps:is_key(<<"schedule_status">>, Payload)),
    %% EffectKey 第 4 段=txid_current()
    ?assertEqual(<<"schedule_invalidate:sched_b1:cancel:424242">>, EffectKey),
    unload_bprime().

%% ------------------------------------------------------------------
%% ① 用户改期路径：action=update 同事务 staging
%% ------------------------------------------------------------------
update_stages_schedule_invalidate_test() ->
    setup_tx_guard(),
    setup_repo_lock(locked_row(), lock_schedule_tx),
    expect_identity_query(424243, <<"2026-12-11T12:00:01Z">>),
    expect_members_and_capture([456, 789]),
    ?assertEqual(
        {ok, 1},
        group_schedule_ds:update_with_reminders(
            <<"sched_b1">>, 9900001, #{title => <<"T2">>}, <<"2026-02-21T10:00:00Z">>
        )
    ),
    #{action := Action, payload := Payload, effect_key := EffectKey} = erase(bprime_capture),
    ?assertEqual(<<"schedule_invalidate">>, Action),
    ?assertEqual(<<"update">>, maps:get(<<"action">>, Payload)),
    ?assertEqual(<<"2026-12-11T12:00:01Z">>, maps:get(<<"updated_at">>, Payload)),
    ?assertEqual(<<"schedule_invalidate:sched_b1:update:424243">>, EffectKey),
    unload_bprime().

%% ------------------------------------------------------------------
%% ⑨ 管理端取消路径（update_status/2 status=4）
%% ------------------------------------------------------------------
admin_cancel_stages_schedule_invalidate_test() ->
    setup_tx_guard(),
    setup_repo_lock(locked_row_by_id(), lock_schedule_by_id_tx),
    expect_identity_query(424244, <<"2026-12-11T12:00:02Z">>),
    expect_members_and_capture([456]),
    ?assertEqual({ok, 1}, group_schedule_ds:update_status(9900001, 4)),
    #{action := Action, payload := Payload} = erase(bprime_capture),
    ?assertEqual(<<"schedule_invalidate">>, Action),
    ?assertEqual(<<"cancel">>, maps:get(<<"action">>, Payload)),
    unload_bprime().

%% ------------------------------------------------------------------
%% ⑨ 管理端恢复路径（update_status/2 非 4）→ action=update
%% ------------------------------------------------------------------
admin_restore_stages_schedule_invalidate_test() ->
    setup_tx_guard(),
    setup_repo_lock(locked_row_by_id(), lock_schedule_by_id_tx),
    expect_identity_query(424245, <<"2026-12-11T12:00:03Z">>),
    expect_members_and_capture([456]),
    ?assertEqual({ok, 1}, group_schedule_ds:update_status(9900001, 1)),
    #{action := Action, payload := Payload} = erase(bprime_capture),
    ?assertEqual(<<"schedule_invalidate">>, Action),
    ?assertEqual(<<"update">>, maps:get(<<"action">>, Payload)),
    unload_bprime().

%% ------------------------------------------------------------------
%% 身份查询缺 group_id/creator_id（既有单测 mock 形态）→ 零副作用跳过 staging
%% ------------------------------------------------------------------
missing_group_id_skips_invalidate_test() ->
    setup_tx_guard(),
    _ = catch meck:unload(group_schedule_repo),
    meck:new(group_schedule_repo, [passthrough, no_link]),
    Row = #{<<"id">> => 9900001, <<"schedule_id">> => <<"sched_b1">>, <<"status">> => 1},
    meck:expect(group_schedule_repo, lock_schedule_tx, fun(_Conn, _ScheduleId) ->
        {ok, [Row]}
    end),
    meck:expect(group_schedule_repo, update_status_tx, fun(_Conn, _Id, _Status) -> {ok, 1} end),
    meck:expect(group_schedule_repo, cancel_pending_reminds_tx, fun(_Conn, _ScheduleId) ->
        {ok, 1}
    end),
    meck:expect(group_schedule_repo, list_reserved_reminders_tx, fun(_Conn, _ScheduleId) ->
        {ok, []}
    end),
    %% 身份查询只回 txid/updated_at（旧形态 mock）→ 缺身份键即跳过
    meck:expect(elib_pg, query, fun(_Conn, _Sql, _Params) ->
        {ok, [#{<<"txid">> => 424248, <<"updated_at">> => <<"2026-12-11T12:00:07Z">>}]}
    end),
    _ = catch meck:unload(group_member_ds),
    meck:new(group_member_ds, [passthrough, no_link]),
    _ = catch meck:unload(msg_s2c_ds),
    meck:new(msg_s2c_ds, [passthrough, no_link]),
    ?assertEqual({ok, 1}, group_schedule_ds:cancel_with_reminders(<<"sched_b1">>, 9900001)),
    ?assertEqual(0, meck:num_calls(group_member_ds, member_uids_tx, 2)),
    ?assertEqual(0, meck:num_calls(msg_s2c_ds, send_tx, 6)),
    unload_bprime().

%% ------------------------------------------------------------------
%% ② staging 失败（非 23505）=fail-fast 整体回滚
%% ------------------------------------------------------------------
staging_failure_aborts_whole_tx_test() ->
    setup_tx_guard(),
    setup_repo_lock(locked_row(), lock_schedule_tx),
    expect_identity_query(424246, <<"2026-12-11T12:00:04Z">>),
    _ = catch meck:unload(group_member_ds),
    meck:new(group_member_ds, [passthrough, no_link]),
    meck:expect(group_member_ds, member_uids_tx, fun(_Conn, _Gid) -> {ok, [456, 789]} end),
    _ = catch meck:unload(msg_s2c_ds),
    meck:new(msg_s2c_ds, [passthrough, no_link]),
    %% 非 23505 形态：驱动 #error{} 六元组展开（undefined_table）
    meck:expect(msg_s2c_ds, send_tx, fun(_Conn, _From, _To, _Action, _Payload, _Key) ->
        {error, {error, <<"ERROR">>, <<"42P01">>, undefined_table, <<"boom">>, []}}
    end),
    ?assertThrow(
        {abort_tx, {schedule_invalidate_stage_failed, _}},
        group_schedule_ds:cancel_with_reminders(<<"sched_b1">>, 9900001)
    ),
    unload_bprime().

%% ------------------------------------------------------------------
%% ⑥ 同键重放 23505 幂等归一 ok
%% ------------------------------------------------------------------
staging_unique_violation_normalized_ok_test() ->
    setup_tx_guard(),
    setup_repo_lock(locked_row(), lock_schedule_tx),
    expect_identity_query(424247, <<"2026-12-11T12:00:05Z">>),
    _ = catch meck:unload(group_member_ds),
    meck:new(group_member_ds, [passthrough, no_link]),
    meck:expect(group_member_ds, member_uids_tx, fun(_Conn, _Gid) -> {ok, [456]} end),
    _ = catch meck:unload(msg_s2c_ds),
    meck:new(msg_s2c_ds, [passthrough, no_link]),
    %% 真实 epgsql #error{} 形态：{error, Severity, <<"23505">>, unique_violation, Msg, Extra}
    meck:expect(msg_s2c_ds, send_tx, fun(_Conn, _From, _To, _Action, _Payload, _Key) ->
        {error, {error, <<"ERROR">>, <<"23505">>, unique_violation, <<"dup">>, []}}
    end),
    ?assertEqual({ok, 1}, group_schedule_ds:cancel_with_reminders(<<"sched_b1">>, 9900001)),
    unload_bprime().

%% ------------------------------------------------------------------
%% ⑦/⑧ O3.2 追加：EffectKey 第 4 段=txid——连续操作异键
%% ------------------------------------------------------------------
effectkey_txid_differs_across_operations_test() ->
    setup_tx_guard(),
    setup_repo_lock(locked_row(), lock_schedule_tx),
    %% txid 全局单调：两次操作取到不同 txid
    meck:expect(elib_pg, query, fun(_Conn, _Sql, _Params) ->
        N = get(txid_seq) + 1,
        put(txid_seq, N),
        {ok, [
            #{
                <<"group_id">> => 66,
                <<"creator_id">> => 456,
                <<"txid">> => N,
                <<"updated_at">> => <<"2026-12-11T12:00:06Z">>
            }
        ]}
    end),
    _ = catch meck:unload(group_member_ds),
    meck:new(group_member_ds, [passthrough, no_link]),
    meck:expect(group_member_ds, member_uids_tx, fun(_Conn, _Gid) -> {ok, [456]} end),
    _ = catch meck:unload(msg_s2c_ds),
    meck:new(msg_s2c_ds, [passthrough, no_link]),
    meck:expect(msg_s2c_ds, send_tx, fun(_Conn, _From, _To, _Action, _Payload, EffectKey) ->
        put(bprime_key, EffectKey),
        ok
    end),
    put(txid_seq, 100),
    ?assertEqual({ok, 1}, group_schedule_ds:cancel_with_reminders(<<"sched_b1">>, 9900001)),
    Key1 = erase(bprime_key),
    ?assertEqual({ok, 1}, group_schedule_ds:cancel_with_reminders(<<"sched_b1">>, 9900001)),
    Key2 = erase(bprime_key),
    %% 连续操作异键（txid 单调 ⇒ 不碰撞）；同操作内同键（同一事务一次取值）
    ?assertNotEqual(Key1, Key2),
    ?assertEqual(<<"schedule_invalidate:sched_b1:cancel:101">>, Key1),
    ?assertEqual(<<"schedule_invalidate:sched_b1:cancel:102">>, Key2),
    erase(txid_seq),
    unload_bprime().
