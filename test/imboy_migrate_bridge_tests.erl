-module(imboy_migrate_bridge_tests).

%%% EUnit（纯逻辑）：迁移缺口桥接的状态判定 classify/5。
%%% 不依赖 PG、不依赖文件系统 —— 版本集合判定 / 未知状态拒绝 / 幂等。
%%% 桥接事务与对象探针属 IO 路径，由演练库 drill 覆盖（见
%%% scripts/ops/migration/drill_judge.lib.sh 与 v2.2 runbook），此处不测。

-include_lib("eunit/include/eunit.hrl").

%% 全量文件集合（fixed 树 5b38754b 的 388 个版本在本测试中用其末段近似：
%% 分类只关心集合运算，不关心版本间距；用连续 1..N 段 + 真实缺口版本
%% 412/413/414 语义等价）。
full_set() -> lists:seq(1, 411) ++ [412, 413, 414].

%% V5.3 库画像：历史 = full∩(≤413) − {412}，current=413。
v53_applied() -> (lists:seq(1, 411) ++ [413]).

%% RC 库画像：历史 = full∩(≤414) − {413}，current=414。
rc_applied() -> (lists:seq(1, 412) ++ [414]).

allow() -> [412, 413].

classify_v53_bridge_test() ->
    ?assertEqual(
        {ok, bridge, [412]},
        imboy_migrate_bridge:classify(
            full_set(),
            v53_applied(),
            413,
            false,
            allow()
        )
    ).

classify_rc_bridge_test() ->
    ?assertEqual(
        {ok, bridge, [413]},
        imboy_migrate_bridge:classify(
            full_set(),
            rc_applied(),
            414,
            false,
            allow()
        )
    ).

classify_plain_complete_test() ->
    ?assertEqual(
        {ok, plain},
        imboy_migrate_bridge:classify(
            full_set(),
            full_set(),
            414,
            false,
            allow()
        )
    ).

classify_plain_empty_test() ->
    ?assertEqual(
        {ok, plain},
        imboy_migrate_bridge:classify(
            full_set(),
            [],
            undefined,
            false,
            allow()
        )
    ).

classify_plain_empty_history_with_current_defers_to_library_test() ->
    %% 有 current 而历史为空：桥接让位（plain、不写库），由 erlang_migrate 按
    %% strict_bootstrap => fail 返回其文档化的 strict_bootstrap_needed
    %% （docs/reference/engineering/migration-naming.md）；桥接不得以自己的
    %% 拒绝词覆盖该既有合同。
    ?assertEqual(
        {ok, plain},
        imboy_migrate_bridge:classify(
            full_set(),
            [],
            414,
            false,
            allow()
        )
    ).

classify_plain_partial_no_gap_test() ->
    %% 起点低于缺口版本（393/397/411/412 等）：文件集合 ∩ (≤Current) 与
    %% 历史一致 → plain，剩余版本交由 erlang_migrate 顺序应用。
    ?assertEqual(
        {ok, plain},
        imboy_migrate_bridge:classify(
            full_set(),
            lists:seq(1, 411),
            411,
            false,
            allow()
        )
    ),
    ?assertEqual(
        {ok, plain},
        imboy_migrate_bridge:classify(
            full_set(),
            lists:seq(1, 412),
            412,
            false,
            allow()
        )
    ).

classify_refuse_dirty_test() ->
    ?assertMatch(
        {refuse, {dirty_state, _}},
        imboy_migrate_bridge:classify(
            full_set(),
            v53_applied(),
            413,
            true,
            allow()
        )
    ).

classify_refuse_unknown_history_version_test() ->
    %% 历史含非预期版本（>414 或非文件集合成员）→ 拒绝，库不变。
    ?assertMatch(
        {refuse, {unknown_history_versions, [415]}},
        imboy_migrate_bridge:classify(
            full_set(),
            full_set() ++ [415],
            415,
            false,
            allow()
        )
    ),
    ?assertMatch(
        {refuse, {unknown_history_versions, [415]}},
        imboy_migrate_bridge:classify(
            full_set(),
            v53_applied() ++ [415],
            413,
            false,
            allow()
        )
    ).

classify_refuse_applied_without_current_test() ->
    ?assertMatch(
        {refuse, {applied_without_current, _}},
        imboy_migrate_bridge:classify(
            full_set(),
            [1, 2, 3],
            undefined,
            false,
            allow()
        )
    ).

classify_refuse_current_not_in_history_test() ->
    ?assertMatch(
        {refuse, {current_not_in_history, 413}},
        imboy_migrate_bridge:classify(
            full_set(),
            lists:seq(1, 412),
            413,
            false,
            allow()
        )
    ).

classify_refuse_current_not_max_test() ->
    ?assertMatch(
        {refuse, {current_not_max, _, _}},
        imboy_migrate_bridge:classify(
            full_set(),
            full_set(),
            410,
            false,
            allow()
        )
    ).

classify_refuse_unknown_missing_test() ->
    %% 缺口在白名单之外（如 405，或 405+412 双缺）→ 未知状态拒绝。
    %% 注意 v53 画像本缺 412：干净 411 画像删 405 → Missing 恰为 [405]；
    %% v53 画像删 405 → Missing = [405, 412]（412 是分叉缺口，仍在白名单内，
    %% not_allowed 只含 405 —— 双缺仍整体拒绝，不做部分桥接）。
    ?assertMatch(
        {refuse, {unknown_migration_state, {missing, [405]}, {not_allowed, [405]}}},
        imboy_migrate_bridge:classify(
            full_set(),
            lists:seq(1, 411) -- [405],
            411,
            false,
            allow()
        )
    ),
    ?assertMatch(
        {refuse, {unknown_migration_state, {missing, [405, 412]}, {not_allowed, [405]}}},
        imboy_migrate_bridge:classify(
            full_set(),
            v53_applied() -- [405],
            413,
            false,
            allow()
        )
    ).

classify_refuse_empty_allowlist_test() ->
    %% fail-closed：白名单为空 → 任何缺口都拒绝（桥接完全关闭）。
    ?assertMatch(
        {refuse, {unknown_migration_state, {missing, [412]}, {not_allowed, [412]}}},
        imboy_migrate_bridge:classify(
            full_set(),
            v53_applied(),
            413,
            false,
            []
        )
    ).

classify_allowlist_scoped_test() ->
    %% 白名单只含 412 时，缺 413 的 RC 画像必须被拒绝。
    ?assertMatch(
        {refuse, {unknown_migration_state, {missing, [413]}, {not_allowed, [413]}}},
        imboy_migrate_bridge:classify(
            full_set(),
            rc_applied(),
            414,
            false,
            [412]
        )
    ).

classify_idempotent_after_bridge_test() ->
    %% 桥接成功后的第二次 reconcile（画像回到完整集合）必须判 plain，
    %% 不产生第二次桥接。
    ?assertEqual(
        {ok, plain},
        imboy_migrate_bridge:classify(
            full_set(),
            full_set(),
            414,
            false,
            allow()
        )
    ),
    V53After = lists:seq(1, 412) ++ [413],
    ?assertEqual(
        {ok, plain},
        imboy_migrate_bridge:classify(
            full_set(),
            V53After,
            413,
            false,
            allow()
        )
    ).

classify_multi_gap_ascending_test() ->
    %% 多缺口（均在白名单内）按版本号升序桥接。白名单是显式入参：
    %% 本例以 [411, 412] 验证升序语义（411 < 412）。
    Applied = (v53_applied() -- [411]) ++ [414],
    ?assertEqual(
        {ok, bridge, [411, 412]},
        imboy_migrate_bridge:classify(
            full_set(), lists:usort(Applied), 414, false, [411, 412]
        )
    ).

classify_duplicate_inputs_test() ->
    %% 输入含重复版本（防御）不影响判定。
    ?assertEqual(
        {ok, bridge, [412]},
        imboy_migrate_bridge:classify(
            full_set() ++ [413],
            v53_applied() ++ [413],
            413,
            false,
            allow()
        )
    ).

%% ===================================================================
%% 锁等待超时识别（is_lock_timeout/1，纯函数）——55P03 正例 ≥2、
%% 非锁错误反例（23505/22P02/连接错）各 ≥1。匹配只认 55P03，不放宽。
%% ===================================================================

-define(ERR(STATE, NAME, MSG),
    {error, {sql_exec_failed, {error, {error, error, STATE, NAME, MSG, []}}}}
).

is_lock_timeout_advisory_lock_pos_test() ->
    %% 正例 1：advisory lock 等待被 lock_timeout 取消（epgsql 错误形状）。
    ?assert(
        imboy_migrate_bridge:is_lock_timeout(
            ?ERR(
                <<"55P03">>,
                lock_not_available,
                <<"canceling statement due to lock timeout">>
            )
        )
    ).

is_lock_timeout_lock_table_pos_test() ->
    %% 正例 2：LOCK TABLE 处的锁等待超时（不同 message 与 extra）。
    ?assert(
        imboy_migrate_bridge:is_lock_timeout(
            {error,
                {sql_exec_failed,
                    {error,
                        {error, error, <<"55P03">>, lock_not_available,
                            <<"canceling statement due to statement timeout">>, [
                                {file, <<"proc.c">>}, {line, <<"911">>}
                            ]}}}}
        )
    ).

is_lock_timeout_unique_violation_neg_test() ->
    %% 反例 1：23505 unique_violation（真实写冲突）不是锁等待超时。
    ?assertNot(
        imboy_migrate_bridge:is_lock_timeout(
            ?ERR(<<"23505">>, unique_violation, <<"duplicate key value">>)
        )
    ).

is_lock_timeout_invalid_text_neg_test() ->
    %% 反例 2：22P02 invalid_text_representation 不是锁等待超时。
    ?assertNot(
        imboy_migrate_bridge:is_lock_timeout(
            ?ERR(
                <<"22P02">>,
                invalid_text_representation,
                <<"invalid input syntax">>
            )
        )
    ).

is_lock_timeout_connection_neg_test() ->
    %% 反例 3：连接层错误不是锁等待超时。
    ?assertNot(
        imboy_migrate_bridge:is_lock_timeout(
            {error, {sql_exec_failed, {error, {error, sock_closed}}}}
        )
    ).
