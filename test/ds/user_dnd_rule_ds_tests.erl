-module(user_dnd_rule_ds_tests).
-include_lib("eunit/include/eunit.hrl").
-include("eunit_setup.hrl").

%% Run the unchanged unit body in an isolated peer; the parent app is untouched.
-define(LOCAL_MOCKS(Configs, Test),
    {timeout, 45, fun() ->
        pure_mock_fixture:run(fun() -> pure_mock_fixture:with_mocks(Configs, Test) end)
    end}
).
-define(LOCAL_MOCK(Module, Expectations, Test),
    ?LOCAL_MOCKS([{Module, Expectations}], Test)
).

%%%===================================================================
%%% @doc
%%% user_dnd_rule_ds 模块的 EUnit 测试
%%%
%%% 目标：验证免打扰领域服务的缓存读写与时段判断
%%% 覆盖：find_by_uid(缓存命中/未命中)、save、delete、is_dnd_at(同日/跨午夜/停用/起止相等)
%%%===================================================================

%% ===================================================================
%% find_by_uid/1 缓存
%% ===================================================================

find_by_uid_cache_hit_skips_repo_test_() ->
    Rule = #{<<"user_id">> => 1, <<"status">> => 1},
    ?LOCAL_MOCK(
        imboy_cache,
        [
            {'memo', 3, fun(_F, _K, _T) -> Rule end}
        ],
        fun() ->
            %% 命中缓存：不应触及 repo（repo 未 mock，若被调用将 undef 报错）
            ?assertEqual(Rule, user_dnd_rule_ds:find_by_uid(1))
        end
    ).

find_by_uid_cache_miss_loads_and_sets_test_() ->
    Rule = #{<<"user_id">> => 2, <<"status">> => 1},
    ?LOCAL_MOCKS(
        [
            {imboy_cache, [
                {'memo', 3, fun(F, _K, _T) -> F() end},
                {'uncached', 1, fun(R) -> R end}
            ]},
            {user_dnd_rule_repo, [{'find_by_uid', 1, fun(2) -> Rule end}]}
        ],
        fun() ->
            ?assertEqual(Rule, user_dnd_rule_ds:find_by_uid(2))
        end
    ).

%% ===================================================================
%% save/1 与 delete/1：写后失效缓存
%% ===================================================================

save_upserts_and_invalidates_cache_test_() ->
    ?LOCAL_MOCKS(
        [
            {user_dnd_rule_repo, [{'upsert', 1, fun(#{<<"user_id">> := 1}) -> ok end}]},
            {imboy_cache, [{'invalidate', 1, fun({user_dnd_rule, 1}) -> ok end}]},
            {elib_metric, []}
        ],
        fun() ->
            Data = #{
                <<"user_id">> => 1, <<"start_min">> => 0, <<"end_min">> => 0, <<"status">> => 1
            },
            ?assertEqual(ok, user_dnd_rule_ds:save(Data))
        end
    ).

delete_removes_and_invalidates_cache_test_() ->
    ?LOCAL_MOCKS(
        [
            {user_dnd_rule_repo, [{'delete_by_uid', 1, fun(1) -> ok end}]},
            {imboy_cache, [{'invalidate', 1, fun({user_dnd_rule, 1}) -> ok end}]},
            {elib_metric, []}
        ],
        fun() ->
            ?assertEqual(ok, user_dnd_rule_ds:delete(1))
        end
    ).

cache_sync_unavailable_is_counted_after_committed_write_test_() ->
    [
        post_commit_sync_unavailable(save, ok),
        post_commit_sync_unavailable(delete, ok),
        post_commit_sync_unavailable(save, sink_unavailable)
    ].

post_commit_sync_unavailable(Op, Observation) ->
    {Repo, Write} =
        case Op of
            save ->
                {
                    {user_dnd_rule_repo, [
                        {'upsert', 1, fun(#{<<"user_id">> := 1}) ->
                            self() ! committed,
                            ok
                        end}
                    ]},
                    fun() -> user_dnd_rule_ds:save(#{<<"user_id">> => 1}) end
                };
            delete ->
                {
                    {user_dnd_rule_repo, [
                        {'delete_by_uid', 1, fun(1) ->
                            self() ! committed,
                            ok
                        end}
                    ]},
                    fun() -> user_dnd_rule_ds:delete(<<"1">>) end
                }
        end,
    ?LOCAL_MOCKS(
        [
            Repo,
            {imboy_cache, [
                {'invalidate', 1, fun({user_dnd_rule, 1}) ->
                    self() ! invalidation_unconfirmed,
                    {error, sync_unavailable}
                end}
            ]},
            {elib_metric, [
                {'increment', 1, fun(dnd_cache_invalidation_unconfirmed_total) ->
                    self() ! observed,
                    case Observation of
                        ok -> ok;
                        sink_unavailable -> meck:exception(error, metric_sink_unavailable)
                    end
                end}
            ]}
        ],
        fun() ->
            ?assertEqual(ok, Write()),
            {messages, Messages} = process_info(self(), messages),
            ?assertEqual(
                [committed, invalidation_unconfirmed, observed],
                [
                    M
                 || M <- Messages, lists:member(M, [committed, invalidation_unconfirmed, observed])
                ]
            ),
            ?assertEqual(
                1,
                meck:num_calls(
                    elib_metric,
                    increment,
                    [dnd_cache_invalidation_unconfirmed_total]
                )
            )
        end
    ).

repo_rejection_does_not_invalidate_or_report_test_() ->
    ?LOCAL_MOCKS(
        [
            {user_dnd_rule_repo, [
                {'upsert', 1, fun(#{<<"user_id">> := 1}) -> {error, invalid_zone} end},
                {'delete_by_uid', 1, fun(1) -> meck:exception(error, dnd_write_failed) end}
            ]},
            {imboy_cache, []},
            {elib_metric, []}
        ],
        fun() ->
            ?assertEqual({error, invalid_zone}, user_dnd_rule_ds:save(#{<<"user_id">> => 1})),
            ?assertError(dnd_write_failed, user_dnd_rule_ds:delete(1))
        end
    ).

%% ===================================================================
%% is_dnd_at/2 时段判断（经缓存喂入规则）
%% ===================================================================

%% 同日区间 [480, 1320) 即 08:00-22:00
is_dnd_at_same_day_inside_test_() ->
    with_rule(#{<<"status">> => 1, <<"start_min">> => 480, <<"end_min">> => 1320}, fun() ->
        % 10:00 在区间内
        ?assert(user_dnd_rule_ds:is_dnd_at(1, 600))
    end).

is_dnd_at_same_day_outside_test_() ->
    with_rule(#{<<"status">> => 1, <<"start_min">> => 480, <<"end_min">> => 1320}, fun() ->
        % 23:00 区间外
        ?assertNot(user_dnd_rule_ds:is_dnd_at(1, 1380))
    end).

%% 跨午夜区间 [1320, 480) 即 22:00-次日08:00
is_dnd_at_overnight_inside_test_() ->
    with_rule(#{<<"status">> => 1, <<"start_min">> => 1320, <<"end_min">> => 480}, fun() ->
        % 23:00 命中
        ?assert(user_dnd_rule_ds:is_dnd_at(1, 1380)),
        % 01:00 命中
        ?assert(user_dnd_rule_ds:is_dnd_at(1, 60))
    end).

is_dnd_at_overnight_outside_test_() ->
    with_rule(#{<<"status">> => 1, <<"start_min">> => 1320, <<"end_min">> => 480}, fun() ->
        % 10:00 不命中
        ?assertNot(user_dnd_rule_ds:is_dnd_at(1, 600))
    end).

%% 规则停用 status=0
is_dnd_at_disabled_returns_false_test_() ->
    with_rule(#{<<"status">> => 0, <<"start_min">> => 480, <<"end_min">> => 1320}, fun() ->
        ?assertNot(user_dnd_rule_ds:is_dnd_at(1, 600))
    end).

%% 起止相等视为未设置
is_dnd_at_equal_bounds_returns_false_test_() ->
    with_rule(#{<<"status">> => 1, <<"start_min">> => 0, <<"end_min">> => 0}, fun() ->
        ?assertNot(user_dnd_rule_ds:is_dnd_at(1, 600))
    end).

%% 无规则（空 map）→ false
is_dnd_at_no_rule_returns_false_test_() ->
    with_rule(#{}, fun() ->
        ?assertNot(user_dnd_rule_ds:is_dnd_at(1, 600))
    end).

%% ===================================================================
%% 内部辅助：用缓存命中喂入指定规则
%% ===================================================================
with_rule(Rule, TestFun) ->
    ?LOCAL_MOCK(
        imboy_cache,
        [
            {'memo', 3, fun(_F, _K, _T) -> Rule end}
        ],
        TestFun
    ).
