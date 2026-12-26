-module(workspace_journal_departure_hook_tests).
-include_lib("eunit/include/eunit.hrl").

%% remove_member/3 钩子合同（meck 面，真库面见 workspace_departure_hook_pg_tests）：
%%   * authorize/1 在每个写事务首句（tx1 在 reserve_tx 之前、tx2 在
%%     lock_current_tx 之前）各被调用恰一次；tx1 进入时无从预知预约是否已完成，
%%     故已完成再调的只读路径 authorize 仍被调用恰一次（与组织级同构实现
%%     organization_journal_departure_logic:remove_member/4 一致）；
%%   * authorize 拒绝：tx1（无预约）→ {error, Reason}（throw({abort_tx, Reason})），
%%     事务内零写入（连 reserve_tx 都未执行）；tx2（已留存 pending 预约）→
%%     {error, {workspace_departure_authorization_denied, Reason}}（阶段标识，
%%     供调用方只对已留存 pending 的拒绝写对账审计）；
%%   * on_committed/2 在同一事务内、写入全部完成之后被调用并拿到与 /2 返回
%%     同形的结果 map；其返回 {error, Reason} → 整个事务回滚（成员恢复 active）；
%%   * {already_removed, _} 分支不调用 on_committed；
%%   * /2 等价于 /3 传 #{}：默认 no-op 回调，行为逐字不变。

%%%===================================================================
%%% 无 Journal 群路径（单事务）
%%%===================================================================

no_journal_authorize_runs_once_before_any_write_test() ->
    pure_mock_fixture:run(fun no_journal_authorize_runs_once_before_any_write_case/0).

no_journal_authorize_runs_once_before_any_write_case() ->
    Result = departure_result(),
    pure_mock_fixture:with_mocks(
        [
            {elib_pg, [with_tx_mock()]},
            {workspace_journal_departure_repo, [
                {reserve_tx, 4, fun(conn, 27, 8, _) ->
                    self() ! reserved,
                    {ok, no_journal_groups}
                end}
            ]},
            {workspace_ds, [
                {remove_member_tx, 3, fun(conn, 27, 8) ->
                    self() ! removed,
                    Result
                end}
            ]}
        ],
        fun() ->
            drain(),
            Count = erlang:make_ref(),
            Opts = #{authorize => authorize_counter(Count, ok)},
            ?assertEqual(Result, workspace_journal_departure_logic:remove_member(27, 8, Opts)),
            %% 恰一次，且先于 reserve_tx（事务首句）与 remove_member_tx（唯一写入）
            assert_messages([{authorized, 1}, reserved, removed]),
            ?assertEqual(1, get(Count)),
            ?assertEqual(1, meck:num_calls(workspace_ds, remove_member_tx, 3)),
            drain(),
            ok
        end
    ).

no_journal_authorize_rejection_writes_nothing_test() ->
    pure_mock_fixture:run(fun no_journal_authorize_rejection_writes_nothing_case/0).

no_journal_authorize_rejection_writes_nothing_case() ->
    pure_mock_fixture:with_mocks(
        [
            {elib_pg, [with_tx_mock()]},
            {workspace_journal_departure_repo, [
                {reserve_tx, 4, fun(conn, 27, 8, _) ->
                    self() ! reserved,
                    {ok, no_journal_groups}
                end}
            ]},
            {workspace_ds, [
                {remove_member_tx, 3, fun(conn, 27, 8) -> error(unexpected_removal) end}
            ]}
        ],
        fun() ->
            drain(),
            Opts = #{authorize => fun(_Conn) -> {error, ibs_mapping_lost} end},
            ?assertEqual(
                {error, ibs_mapping_lost},
                workspace_journal_departure_logic:remove_member(27, 8, Opts)
            ),
            %% authorize 是事务首句：拒绝时 reserve_tx 尚未执行（预约零影响）、
            %% remove_member_tx 永不执行（零写入）。
            ?assertEqual(0, meck:num_calls(workspace_journal_departure_repo, reserve_tx, 4)),
            ?assertEqual(0, meck:num_calls(workspace_ds, remove_member_tx, 3)),
            drain(),
            ok
        end
    ).

no_journal_on_committed_sees_result_and_can_abort_test() ->
    pure_mock_fixture:run(fun no_journal_on_committed_sees_result_and_can_abort_case/0).

no_journal_on_committed_sees_result_and_can_abort_case() ->
    Result = departure_result(),
    pure_mock_fixture:with_mocks(
        [
            {elib_pg, [with_tx_mock()]},
            {workspace_journal_departure_repo, [
                {reserve_tx, 4, fun(conn, 27, 8, _) -> {ok, no_journal_groups} end}
            ]},
            {workspace_ds, [
                {remove_member_tx, 3, fun(conn, 27, 8) ->
                    self() ! removed,
                    Result
                end}
            ]}
        ],
        fun() ->
            drain(),
            Opts = #{
                on_committed =>
                    fun(Conn, R) ->
                        ?assertEqual(conn, Conn),
                        self() ! {on_committed, R},
                        {error, audit_write_failed}
                    end
            },
            %% 回调错误 → 整个事务回滚（真实连接上成员恢复 active，真库面验证），
            %% 对外 {error, audit_write_failed}；回调拿到与返回同形的结果 map。
            ?assertEqual(
                {error, audit_write_failed},
                workspace_journal_departure_logic:remove_member(27, 8, Opts)
            ),
            assert_messages([removed, {on_committed, Result}]),
            drain(),
            ok
        end
    ).

no_journal_before_write_runs_once_before_mutation_test() ->
    pure_mock_fixture:run(fun no_journal_before_write_runs_once_before_mutation_case/0).

no_journal_before_write_runs_once_before_mutation_case() ->
    Result = departure_result(),
    pure_mock_fixture:with_mocks(
        [
            {elib_pg, [with_tx_mock()]},
            {workspace_journal_departure_repo, [
                {reserve_tx, 4, fun(conn, 27, 8, _) ->
                    self() ! reserved,
                    {ok, no_journal_groups}
                end}
            ]},
            {workspace_ds, [
                {remove_member_tx, 3, fun(conn, 27, 8) ->
                    self() ! removed,
                    Result
                end}
            ]}
        ],
        fun() ->
            drain(),
            Count = erlang:make_ref(),
            Opts = #{
                before_write =>
                    fun(Conn) ->
                        ?assertEqual(conn, Conn),
                        counter_bump(Count),
                        self() ! before_write,
                        ok
                    end
            },
            ?assertEqual(Result, workspace_journal_departure_logic:remove_member(27, 8, Opts)),
            assert_messages([reserved, before_write, removed]),
            ?assertEqual(1, get(Count)),
            drain(),
            ok
        end
    ).

no_journal_before_write_rejection_aborts_before_mutation_test() ->
    pure_mock_fixture:run(fun no_journal_before_write_rejection_aborts_before_mutation_case/0).

no_journal_before_write_rejection_aborts_before_mutation_case() ->
    pure_mock_fixture:with_mocks(
        [
            {elib_pg, [with_tx_mock()]},
            {workspace_journal_departure_repo, [
                {reserve_tx, 4, fun(conn, 27, 8, _) -> {ok, no_journal_groups} end}
            ]},
            {workspace_ds, [
                {remove_member_tx, 3, fun(conn, 27, 8) -> error(unexpected_removal) end}
            ]}
        ],
        fun() ->
            drain(),
            Opts = #{before_write => fun(_Conn) -> {error, security_gate_closed} end},
            ?assertEqual(
                {error, security_gate_closed},
                workspace_journal_departure_logic:remove_member(27, 8, Opts)
            ),
            ?assertEqual(0, meck:num_calls(workspace_ds, remove_member_tx, 3)),
            drain(),
            ok
        end
    ).

%%%===================================================================
%%% Journal 路径（两事务 + WAL 空窗）
%%%===================================================================

journal_authorize_runs_in_both_transactions_test() ->
    pure_mock_fixture:run(fun journal_authorize_runs_in_both_transactions_case/0).

journal_authorize_runs_in_both_transactions_case() ->
    ParentResult = #{
        workspace_id => 27,
        user_id => 8,
        status => <<"removed">>,
        affected_channels => [],
        affected_groups => []
    },
    FinalResult = ParentResult#{affected_groups := [#{group_id => 11}]},
    Plan = journal_plan([[11, 1, 3]]),
    with_journal_fixture(
        [
            {workspace_ds, [
                {ensure_removal_dependencies_tx, 3, fun(conn, 27, 8) ->
                    self() ! deps_checked,
                    ok
                end},
                {remove_member_tx, 3, fun(conn, 27, 8) ->
                    self() ! parent_removed,
                    ParentResult
                end}
            ]},
            {workspace_journal_departure_repo, [
                {reserve_tx, 4, fun(conn, 27, 8, _) ->
                    self() ! reserved,
                    {ok, Plan}
                end},
                {lock_current_tx, 4, fun(conn, 27, 8, Joined) ->
                    ?assertEqual(maps:get(joined_at, Plan), Joined),
                    self() ! locked_current,
                    {ok, Plan}
                end},
                {bind_operation_tx, 2, fun(conn, K) when K =:= <<"ws-departure-27">> ->
                    self() ! token_bound,
                    ok
                end},
                {complete_tx, 4, fun(conn, 27, 8, _) ->
                    self() ! completed,
                    ok
                end}
            ]},
            {imboy_journal, [
                {group_parent_departure_ready, 5, fun(<<"fixture">>, 11, 1, K, _) when
                    K =:= <<"ws-departure-27">>
                ->
                    {ok, {ok, true}, leader}
                end}
            ]},
            {group_parent_authority_logic, [
                {prepare_departure, 7, fun(<<"fixture">>, 11, 1, 8, 3, K, _) when
                    K =:= <<"ws-departure-27">>
                ->
                    {ok, {11, 1, 8, 4, 11, 1, K, #{}}}
                end},
                {lock_departure_tx, 2, fun(conn, {11, _, _, _, _, _, _, _}) ->
                    self() ! {locked, 11},
                    ok
                end},
                {stage_departure_tx, 2, fun(conn, {11, _, _, _, _, _, _, _}) ->
                    self() ! {staged, 11},
                    ok
                end}
            ]}
        ],
        fun() ->
            drain(),
            Count = erlang:make_ref(),
            Opts = #{
                authorize => authorize_counter(Count, ok),
                on_committed =>
                    fun(Conn, R) ->
                        ?assertEqual(conn, Conn),
                        self() ! {on_committed, R},
                        ok
                    end
            },
            ?assertEqual(
                FinalResult,
                workspace_journal_departure_logic:remove_member(27, 8, Opts)
            ),
            %% tx1: authorize → reserve → deps；WAL 空窗（prepare 零回调零写）；
            %% tx2: authorize → lock_current → 群锁 → bind → remove → stage →
            %% complete → on_committed。authorize 两事务各恰一次。
            assert_messages([
                {authorized, 1},
                reserved,
                deps_checked,
                {authorized, 2},
                locked_current,
                {locked, 11},
                token_bound,
                parent_removed,
                {staged, 11},
                completed,
                {on_committed, FinalResult}
            ]),
            drain(),
            ?assertEqual(2, get(Count)),
            ok
        end
    ).

journal_before_write_runs_only_in_final_transaction_test() ->
    pure_mock_fixture:run(fun journal_before_write_runs_only_in_final_transaction_case/0).

journal_before_write_runs_only_in_final_transaction_case() ->
    ParentResult = #{
        workspace_id => 27,
        user_id => 8,
        status => <<"removed">>,
        affected_channels => [],
        affected_groups => []
    },
    FinalResult = ParentResult#{affected_groups := [#{group_id => 11}]},
    Plan = journal_plan([[11, 1, 3]]),
    with_journal_fixture(
        [
            {workspace_ds, [
                {ensure_removal_dependencies_tx, 3, fun(conn, 27, 8) -> ok end},
                {remove_member_tx, 3, fun(conn, 27, 8) ->
                    self() ! parent_removed,
                    ParentResult
                end}
            ]},
            {workspace_journal_departure_repo, [
                {reserve_tx, 4, fun(conn, 27, 8, _) ->
                    self() ! reserved,
                    {ok, Plan}
                end},
                {lock_current_tx, 4, fun(conn, 27, 8, _) ->
                    self() ! locked_current,
                    {ok, Plan}
                end},
                {bind_operation_tx, 2, fun(conn, _) ->
                    self() ! token_bound,
                    ok
                end},
                {complete_tx, 4, fun(conn, 27, 8, _) ->
                    self() ! completed,
                    ok
                end}
            ]},
            {imboy_journal, [
                {group_parent_departure_ready, 5, fun(<<"fixture">>, 11, 1, K, _) when
                    K =:= <<"ws-departure-27">>
                ->
                    {ok, {ok, true}, leader}
                end}
            ]},
            {group_parent_authority_logic, [
                {prepare_departure, 7, fun(<<"fixture">>, 11, 1, 8, 3, K, _) when
                    K =:= <<"ws-departure-27">>
                ->
                    {ok, {11, 1, 8, 4, 11, 1, K, #{}}}
                end},
                {lock_departure_tx, 2, fun(conn, {11, _, _, _, _, _, _, _}) ->
                    self() ! {locked, 11},
                    ok
                end},
                {stage_departure_tx, 2, fun(conn, {11, _, _, _, _, _, _, _}) ->
                    self() ! {staged, 11},
                    ok
                end}
            ]}
        ],
        fun() ->
            drain(),
            Count = erlang:make_ref(),
            Opts = #{
                authorize => authorize_counter(Count, ok),
                before_write =>
                    fun(Conn) ->
                        ?assertEqual(conn, Conn),
                        self() ! before_write,
                        ok
                    end,
                on_committed =>
                    fun(Conn, R) ->
                        ?assertEqual(conn, Conn),
                        self() ! {on_committed, R},
                        ok
                    end
            },
            ?assertEqual(
                FinalResult,
                workspace_journal_departure_logic:remove_member(27, 8, Opts)
            ),
            assert_messages([
                {authorized, 1},
                reserved,
                {authorized, 2},
                locked_current,
                {locked, 11},
                before_write,
                token_bound,
                parent_removed,
                {staged, 11},
                completed,
                {on_committed, FinalResult}
            ]),
            ?assertEqual(2, get(Count)),
            drain(),
            ok
        end
    ).

journal_tx2_before_write_rejection_completes_nothing_test() ->
    pure_mock_fixture:run(fun journal_tx2_before_write_rejection_completes_nothing_case/0).

journal_tx2_before_write_rejection_completes_nothing_case() ->
    Plan = journal_plan([[11, 1, 3]]),
    with_journal_fixture(
        [
            {workspace_ds, [
                {ensure_removal_dependencies_tx, 3, fun(conn, 27, 8) -> ok end},
                {remove_member_tx, 3, fun(conn, 27, 8) -> error(unexpected_removal) end}
            ]},
            {workspace_journal_departure_repo, [
                {reserve_tx, 4, fun(conn, 27, 8, _) -> {ok, Plan} end},
                {lock_current_tx, 4, fun(conn, 27, 8, _) -> {ok, Plan} end},
                {bind_operation_tx, 2, fun(conn, _) -> error(unexpected_bind) end},
                {complete_tx, 4, fun(conn, 27, 8, _) -> error(unexpected_complete) end}
            ]},
            {imboy_journal, [
                {group_parent_departure_ready, 5, fun(<<"fixture">>, 11, 1, K, _) when
                    K =:= <<"ws-departure-27">>
                ->
                    {ok, {ok, true}, leader}
                end}
            ]},
            {group_parent_authority_logic, [
                {prepare_departure, 7, fun(<<"fixture">>, 11, 1, 8, 3, K, _) when
                    K =:= <<"ws-departure-27">>
                ->
                    {ok, {11, 1, 8, 4, 11, 1, K, #{}}}
                end},
                {lock_departure_tx, 2, fun(conn, _) -> ok end},
                {stage_departure_tx, 2, fun(conn, _) -> error(unexpected_stage) end}
            ]}
        ],
        fun() ->
            drain(),
            Count = erlang:make_ref(),
            Opts = #{
                authorize => authorize_counter(Count, ok),
                before_write => fun(Conn) ->
                    ?assertEqual(conn, Conn),
                    {error, security_gate_closed}
                end,
                on_committed => fun(_Conn, _R) -> error(unexpected_on_committed) end
            },
            ?assertEqual(
                {error, security_gate_closed},
                workspace_journal_departure_logic:remove_member(27, 8, Opts)
            ),
            ?assertEqual(2, get(Count)),
            ?assertEqual(0, meck:num_calls(workspace_ds, remove_member_tx, 3)),
            ?assertEqual(0, meck:num_calls(workspace_journal_departure_repo, complete_tx, 4)),
            drain(),
            ok
        end
    ).

journal_tx2_authorize_rejection_completes_nothing_test() ->
    pure_mock_fixture:run(fun journal_tx2_authorize_rejection_completes_nothing_case/0).

journal_tx2_authorize_rejection_completes_nothing_case() ->
    Plan = journal_plan([[11, 1, 3]]),
    with_journal_fixture(
        [
            {workspace_ds, [
                {ensure_removal_dependencies_tx, 3, fun(conn, 27, 8) -> ok end},
                {remove_member_tx, 3, fun(conn, 27, 8) -> error(unexpected_removal) end}
            ]},
            {workspace_journal_departure_repo, [
                {reserve_tx, 4, fun(conn, 27, 8, _) -> {ok, Plan} end},
                {lock_current_tx, 4, fun(conn, 27, 8, _) ->
                    self() ! locked_current,
                    {ok, Plan}
                end},
                {bind_operation_tx, 2, fun(conn, _) ->
                    self() ! token_bound,
                    ok
                end},
                {complete_tx, 4, fun(conn, 27, 8, _) ->
                    self() ! completed,
                    ok
                end}
            ]},
            {imboy_journal, [
                {group_parent_departure_ready, 5, fun(<<"fixture">>, 11, 1, K, _) when
                    K =:= <<"ws-departure-27">>
                ->
                    {ok, {ok, true}, leader}
                end}
            ]},
            {group_parent_authority_logic, [
                {prepare_departure, 7, fun(<<"fixture">>, 11, 1, 8, 3, K, _) when
                    K =:= <<"ws-departure-27">>
                ->
                    {ok, {11, 1, 8, 4, 11, 1, K, #{}}}
                end}
            ]}
        ],
        fun() ->
            drain(),
            Count = erlang:make_ref(),
            Opts = #{
                authorize => fun(Conn) ->
                    ?assertEqual(conn, Conn),
                    N = counter_bump(Count),
                    case N of
                        1 -> ok;
                        2 -> {error, ibs_owner_changed}
                    end
                end
            },
            %% prepare 成功之后事务二首句拒绝：不 bind、不移除、不 complete、
            %% on_committed 不被调用；对外带阶段标识的拒绝（预约已留存 pending）。
            ?assertEqual(
                {error, {workspace_departure_authorization_denied, ibs_owner_changed}},
                workspace_journal_departure_logic:remove_member(27, 8, Opts)
            ),
            %% tx2 首句即拒绝：lock_current_tx 及其后的一切都不执行，零消息。
            drain(),
            ?assertEqual(2, get(Count)),
            ?assertEqual(1, meck:num_calls(group_parent_authority_logic, prepare_departure, 7)),
            ?assertEqual(0, meck:num_calls(workspace_journal_departure_repo, bind_operation_tx, 2)),
            ?assertEqual(0, meck:num_calls(workspace_ds, remove_member_tx, 3)),
            ?assertEqual(0, meck:num_calls(workspace_journal_departure_repo, complete_tx, 4)),
            drain(),
            ok
        end
    ).

%%%===================================================================
%%% 已完成再调（tx1 只读分支）与 /2 默认行为
%%%===================================================================

already_removed_calls_no_commit_hook_test() ->
    pure_mock_fixture:run(fun already_removed_calls_no_commit_hook_case/0).

already_removed_calls_no_commit_hook_case() ->
    Plan = (journal_plan([[11, 1, 3]]))#{completed => true},
    pure_mock_fixture:with_mocks(
        [
            {elib_pg, [with_tx_mock()]},
            {workspace_journal_departure_repo, [
                {reserve_tx, 4, fun(conn, 27, 8, _) -> {ok, Plan} end}
            ]}
        ],
        fun() ->
            drain(),
            AuthCount = erlang:make_ref(),
            CommitCount = erlang:make_ref(),
            WriteCount = erlang:make_ref(),
            Opts = #{
                authorize => authorize_counter(AuthCount, ok),
                before_write =>
                    fun(_Conn) ->
                        counter_bump(WriteCount),
                        ok
                    end,
                on_committed => counter(CommitCount, fun() -> ok end)
            },
            {already_removed, Result} = workspace_journal_departure_logic:remove_member(
                27, 8, Opts
            ),
            ?assertEqual(
                #{
                    workspace_id => 27,
                    user_id => 8,
                    status => <<"removed">>,
                    affected_groups => [#{group_id => 11}],
                    affected_channels => []
                },
                Result
            ),
            %% tx1 首句语义：authorize 恰一次；before_write 与 on_committed 不调用。
            ?assertEqual(1, get(AuthCount)),
            ?assertEqual(undefined, get(WriteCount)),
            ?assertEqual(undefined, get(CommitCount)),
            drain(),
            ok
        end
    ).

slash_two_behaves_as_empty_opts_test() ->
    pure_mock_fixture:run(fun slash_two_behaves_as_empty_opts_case/0).

slash_two_behaves_as_empty_opts_case() ->
    Result = departure_result(),
    pure_mock_fixture:with_mocks(
        [
            {elib_pg, [with_tx_mock()]},
            {workspace_journal_departure_repo, [
                {reserve_tx, 4, fun(conn, 27, 8, _) -> {ok, no_journal_groups} end}
            ]},
            {workspace_ds, [
                {remove_member_tx, 3, fun(conn, 27, 8) ->
                    self() ! removed,
                    Result
                end}
            ]}
        ],
        fun() ->
            drain(),
            %% /2 逐字旧行为：无回调注入、裸结果 map、零额外副作用。
            ?assertEqual(Result, workspace_journal_departure_logic:remove_member(27, 8)),
            assert_messages([removed]),
            drain(),
            ok
        end
    ).

%%%===================================================================
%%% 夹具
%%%===================================================================

departure_result() ->
    #{
        workspace_id => 27,
        user_id => 8,
        status => <<"removed">>,
        affected_groups => [],
        affected_channels => []
    }.

journal_plan(Targets) ->
    #{
        token => <<"ws-departure-27">>,
        joined_at => <<"2026-12-11 00:00:00+00">>,
        completed => false,
        targets => Targets
    }.

authorize_counter(Key, OnCall) ->
    fun(Conn) ->
        ?assertEqual(conn, Conn),
        N = counter_bump(Key),
        self() ! {authorized, N},
        OnCall
    end.

counter(Key, Fun) ->
    fun(_Conn, _Result) ->
        counter_bump(Key),
        Fun()
    end.

counter_bump(Key) ->
    N =
        case get(Key) of
            undefined -> 0;
            V -> V
        end,
    put(Key, N + 1),
    N + 1.

with_journal_fixture(Configs, TestFun) ->
    Previous = application:get_env(imboy, journal_lease_tenant),
    application:set_env(imboy, journal_lease_tenant, {dedicated, <<"fixture">>}),
    try
        pure_mock_fixture:with_mocks([{elib_pg, [with_tx_mock()]} | Configs], TestFun)
    after
        case Previous of
            undefined -> application:unset_env(imboy, journal_lease_tenant);
            {ok, Value} -> application:set_env(imboy, journal_lease_tenant, Value)
        end
    end.

with_tx_mock() ->
    {with_tx, 1, fun(F) ->
        try
            F(conn)
        catch
            throw:{abort_tx, Reason} -> {error, Reason}
        end
    end}.

assert_messages(Expected) ->
    lists:foreach(
        fun(ExpectedMsg) ->
            Actual =
                receive
                    Msg -> Msg
                after 200 -> missing
                end,
            ?assertEqual(ExpectedMsg, Actual)
        end,
        Expected
    ).

drain() ->
    receive
        _ -> drain()
    after 0 ->
        ok
    end.

%%%===================================================================
%%% pending_departure/2 只读对账查询
%%%===================================================================

pending_departure_reports_pending_targets_test() ->
    pure_mock_fixture:run(fun pending_departure_reports_pending_targets_case/0).

pending_departure_reports_pending_targets_case() ->
    Targets = [[11, 1, 3]],
    pure_mock_fixture:with_mocks(
        [
            {elib_pg, [with_tx_mock()]},
            {workspace_journal_departure_repo, [
                {pending_tx, 3, fun(conn, 27, 8) -> {pending, Targets} end}
            ]}
        ],
        fun() ->
            ?assertEqual(
                {pending, Targets}, workspace_journal_departure_logic:pending_departure(27, 8)
            )
        end
    ).

pending_departure_none_and_error_pass_through_test() ->
    pure_mock_fixture:run(fun pending_departure_none_and_error_pass_through_case/0).

pending_departure_none_and_error_pass_through_case() ->
    pure_mock_fixture:with_mocks(
        [
            {elib_pg, [with_tx_mock()]},
            {workspace_journal_departure_repo, [
                {pending_tx, 3, fun(conn, 27, 8) -> none end}
            ]}
        ],
        fun() ->
            ?assertEqual(none, workspace_journal_departure_logic:pending_departure(27, 8))
        end
    ),
    pure_mock_fixture:with_mocks(
        [
            {elib_pg, [with_tx_mock()]},
            {workspace_journal_departure_repo, [
                {pending_tx, 3, fun(conn, 27, 8) -> {error, db_down} end}
            ]}
        ],
        fun() ->
            ?assertEqual(
                {error, db_down}, workspace_journal_departure_logic:pending_departure(27, 8)
            )
        end
    ).
