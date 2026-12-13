-module(friend_ds_tests).
-include_lib("eunit/include/eunit.hrl").
-include("eunit_setup.hrl").

%%%===================================================================
%%% @doc
%%% friend_ds 模块的 EUnit 测试
%%%
%%% 目标：验证好友服务功能
%%% 覆盖：好友关系检查、好友列表、备注修改、分类设置
%%%===================================================================

%% ===================================================================
%% is_friend/2 测试
%% ===================================================================

is_friend_returns_boolean_test_() ->
    ?TEST_WITH_DB(fun() ->
        FromUid = 1,
        ToUid = 2,
        Result = friend_ds:is_friend(FromUid, ToUid),
        % 验证返回的是布尔值
        ?assert(is_boolean(Result))
    end).

is_friend_false_when_not_friends_test_() ->
    ?TEST_WITH_DB(fun() ->
        FromUid = 999999,
        ToUid = 999998,
        Result = friend_ds:is_friend(FromUid, ToUid),
        ?assertEqual(false, Result)
    end).

%% ===================================================================
%% is_friend/3 测试
%% ===================================================================

is_friend_with_field_returns_tuple_test_() ->
    ?TEST_WITH_DB(fun() ->
        FromUid = 1,
        ToUid = 2,
        Field = <<"remark">>,
        Result = friend_ds:is_friend(FromUid, ToUid, Field),
        ?assertMatch({Boolean, _} when is_boolean(Boolean), Result)
    end).

%% ===================================================================
%% list_by_uid/1 测试
%% ===================================================================

list_by_uid_returns_list_test_() ->
    {setup,
        fun() ->
            meck:new(friend_repo, [no_link, passthrough]),
            meck:expect(
                friend_repo,
                list_by_uid,
                2,
                {ok, [#{<<"to_user_id">> => 2}, #{<<"to_user_id">> => 3}]}
            ),
            ok
        end,
        fun(_) ->
            meck:unload(friend_repo)
        end,
        fun(_) ->
            ?_test(fun() ->
                Uid = 1,
                Result = friend_ds:list_by_uid(Uid),
                ?assertMatch([_ | _], Result),
                ?assert(length(Result) > 0),
                lists:foreach(
                    fun(FriendId) ->
                        ?assert(is_integer(FriendId)),
                        ?assert(FriendId > 0)
                    end,
                    Result
                )
            end)
        end}.

list_by_uid_empty_when_no_friends_test_() ->
    ?TEST_WITH_DB(fun() ->
        Uid = 999999,
        Result = friend_ds:list_by_uid(Uid),
        ?assertEqual([], Result)
    end).

%% ===================================================================
%% page_by_uid/1 测试
%% ===================================================================

page_by_uid_returns_list_test_() ->
    {setup,
        fun() ->
            meck:new(elib_pg, [no_link, passthrough]),
            meck:new(friend_repo, [no_link, passthrough]),
            meck:new(user_logic, [no_link, passthrough]),
            MockRows = [
                #{
                    <<"id">> => 100,
                    <<"uid">> => 2,
                    <<"remark">> => <<"">>,
                    <<"category_id">> => 0,
                    <<"is_friend">> => 1,
                    <<"is_from">> => <<"false">>,
                    <<"source">> => <<"search">>
                },
                #{
                    <<"id">> => 101,
                    <<"uid">> => 3,
                    <<"remark">> => <<"test">>,
                    <<"category_id">> => 1,
                    <<"is_friend">> => 1,
                    <<"is_from">> => <<"false">>,
                    <<"source">> => <<"search">>
                }
            ],
            meck:expect(elib_pg, query, 2, {ok, MockRows}),
            meck:expect(
                user_logic,
                batch_online_state,
                1,
                fun(Rows) -> Rows end
            ),
            ok
        end,
        fun(_) ->
            meck:unload(user_logic),
            meck:unload(friend_repo),
            meck:unload(elib_pg)
        end,
        fun(_) ->
            ?_test(fun() ->
                Uid = 1,
                Result = friend_ds:page_by_uid(Uid),
                ?assertMatch([_ | _], Result),
                ?assert(length(Result) > 0),
                lists:foreach(
                    fun(Friend) ->
                        ?assert(is_map(Friend)),
                        ?assert(maps:is_key(<<"id">>, Friend)),
                        ?assert(maps:is_key(<<"remark">>, Friend)),
                        ?assert(maps:is_key(<<"category_id">>, Friend))
                    end,
                    Result
                )
            end)
        end}.

%% ===================================================================
%% page_by_uid/3 测试
%% ===================================================================

page_by_uid_with_limit_test_() ->
    ?TEST_WITH_DB(fun() ->
        Uid = 1,
        Result = friend_ds:page_by_uid(Uid, 10, 0),
        % 返回列表即可（可能为空）
        ?assert(is_list(Result))
    end).

page_by_uid_large_offset_test_() ->
    ?TEST_WITH_DB(fun() ->
        Uid = 1,
        Result = friend_ds:page_by_uid(Uid, 10, 1000),
        case Result of
            [_ | _] -> ok;
            [] -> ok
        end
    end).

%% ===================================================================
%% change_remark/3 测试
%% ===================================================================

change_remark_updates_remark_test_() ->
    ?TEST_WITH_DB(fun() ->
        FromUid = 1,
        ToUid = 2,
        Remark = <<"Test Remark"/utf8>>,
        Result = friend_ds:change_remark(FromUid, ToUid, Remark),
        ?assertMatch({ok, UpdatedCount} when is_integer(UpdatedCount), Result)
    end).

change_remark_with_utf8_content_test_() ->
    ?TEST_WITH_DB(fun() ->
        FromUid = 1,
        ToUid = 2,
        Remark = <<"中文备注"/utf8>>,
        Result = friend_ds:change_remark(FromUid, ToUid, Remark),
        ?assertMatch({ok, _}, Result)
    end).

change_remark_with_empty_remark_test_() ->
    ?TEST_WITH_DB(fun() ->
        FromUid = 1,
        ToUid = 2,
        Remark = <<>>,
        Result = friend_ds:change_remark(FromUid, ToUid, Remark),
        ?assertMatch({ok, _}, Result)
    end).

change_remark_with_long_remark_test_() ->
    ?TEST_WITH_DB(fun() ->
        FromUid = 1,
        ToUid = 2,
        LongRemark = list_to_binary(lists:duplicate(500, $x)),
        Result = friend_ds:change_remark(FromUid, ToUid, LongRemark),
        case Result of
            {ok, _} -> ok;
            {error, _} -> ok
        end
    end).

%% ===================================================================
%% set_category_id/3 测试
%% ===================================================================

set_category_id_updates_category_test_() ->
    ?TEST_WITH_DB(fun() ->
        Uid = 1,
        CategoryId = 1,
        NewCid = 2,
        Result = friend_ds:set_category_id(Uid, CategoryId, NewCid),
        ?assertMatch({ok, UpdatedCount} when is_integer(UpdatedCount), Result)
    end).

set_category_id_to_zero_test_() ->
    ?TEST_WITH_DB(fun() ->
        Uid = 1,
        CategoryId = 1,
        NewCid = 0,
        Result = friend_ds:set_category_id(Uid, CategoryId, NewCid),
        ?assertMatch({ok, UpdatedCount} when is_integer(UpdatedCount), Result)
    end).

%% ===================================================================
%% delete/2 测试
%% ===================================================================

delete_removes_friend_relationship_test_() ->
    ?TEST_WITH_DB(fun() ->
        FromUid = 999998,
        ToUid = 999999,
        ok = meck:new(moment_notice_revision, [passthrough, no_link]),
        try
            meck:expect(moment_notice_revision, prepare_unfriend_tx, fun(_, F, T) when
                F =:= FromUid, T =:= ToUid
            ->
                ok
            end),
            ?assertEqual(ok, friend_ds:delete(FromUid, ToUid)),
            ?assertEqual(1, meck:num_calls(moment_notice_revision, prepare_unfriend_tx, 3))
        after
            meck:unload(moment_notice_revision)
        end
    end).

%% ===================================================================
%% check_relationship/2 测试
%% ===================================================================

check_relationship_returns_map_test_() ->
    ?TEST_WITH_DB(fun() ->
        FromUid = 1,
        ToUid = 2,
        {B1, B2} = friend_ds:check_relationship(FromUid, ToUid),
        ?assert(is_boolean(B1)),
        ?assert(is_boolean(B2))
    end).

check_relationship_non_existent_test_() ->
    ?TEST_WITH_DB(fun() ->
        FromUid = 999999,
        ToUid = 999998,
        {B1, B2} = friend_ds:check_relationship(FromUid, ToUid),
        ?assert(is_boolean(B1)),
        ?assert(is_boolean(B2))
    end).

%% ===================================================================
%% 边界条件测试
%% ===================================================================

is_friend_with_same_uid_test_() ->
    ?TEST_WITH_DB(fun() ->
        Uid = 1,
        Result = friend_ds:is_friend(Uid, Uid),
        ?assert(is_boolean(Result))
    end).

is_friend_with_large_uid_test_() ->
    ?TEST_WITH_DB(fun() ->
        LargeUid = 999999999,
        Result = friend_ds:is_friend(LargeUid, LargeUid + 1),
        ?assert(is_boolean(Result))
    end).

list_by_uid_with_large_uid_test_() ->
    ?TEST_WITH_DB(fun() ->
        Uid = 999999999,
        Result = friend_ds:list_by_uid(Uid),
        ?assertEqual([], Result)
    end).

page_by_uid_with_negative_offset_test_() ->
    ?TEST_WITH_DB(fun() ->
        Uid = 1,
        Result = friend_ds:page_by_uid(Uid, 10, -1),
        case Result of
            [_ | _] -> ok;
            [] -> ok
        end
    end).

%% ===================================================================
%% UTF-8 编码测试
%% ===================================================================

change_remark_with_chinese_chars_test_() ->
    ?TEST_WITH_DB(fun() ->
        FromUid = 1,
        ToUid = 2,
        Remark = <<"测试备注"/utf8>>,
        Result = friend_ds:change_remark(FromUid, ToUid, Remark),
        ?assertMatch({ok, _}, Result)
    end).

change_remark_with_emoji_test_() ->
    ?TEST_WITH_DB(fun() ->
        FromUid = 1,
        ToUid = 2,
        Remark = <<"备注 😊👍"/utf8>>,
        Result = friend_ds:change_remark(FromUid, ToUid, Remark),
        ?assertMatch({ok, _}, Result)
    end).

%% ===================================================================
%% W1-02：is_friend/3 缓存 Key 字段维度隔离（修复针对性测试）
%% 修复前 Key 为 {is_friend2,F,T}（不含 Field）：先查 remark 再查 nickname
%% 会命中 remark 的缓存旧值。修复后 Key 含 Field 维度并依赖 FRIEND_REL_DEP
%% 标签级联失效。
%% ===================================================================
is_friend_field_queries_are_isolated_by_field_test_() ->
    {setup,
        fun() ->
            meck:new(friend_repo, [no_link, passthrough]),
            meck:new(imboy_cache, [no_link, passthrough]),
            meck:expect(
                friend_repo,
                friend_field,
                3,
                fun
                    (_F, _T, <<"remark">>) ->
                        {ok, [#{<<"remark">> => <<"备注"/utf8>>}]};
                    (_F, _T, <<"nickname">>) ->
                        {ok, [#{<<"nickname">> => <<"昵称"/utf8>>}]}
                end
            ),
            %% passthrough 保留真实 imboy_cache:memo（真实 depcache，fenced 关闭走旧路径）
            ok
        end,
        fun(_) ->
            meck:unload(friend_repo),
            meck:unload(imboy_cache)
        end,
        fun(_) ->
            ?_test(fun() ->
                F = 880101,
                T = 880102,
                %% 先查 remark（填充缓存）
                ?assertEqual({true, <<"备注"/utf8>>}, friend_ds:is_friend(F, T, <<"remark">>)),
                %% 再查同好友对不同字段：不得命中 remark 的旧缓存值
                ?assertEqual({true, <<"昵称"/utf8>>}, friend_ds:is_friend(F, T, <<"nickname">>)),
                %% 底层 repo 按字段被分别真实调用（未被缓存短路）
                ?assertEqual(2, meck:num_calls(friend_repo, friend_field, 3)),
                %% 清理测试键
                imboy_cache:delete({is_friend2, F, T, <<"remark">>}),
                imboy_cache:delete({is_friend2, F, T, <<"nickname">>}),
                imboy_cache:flush({friend_rel_dep, F, T})
            end)
        end}.
