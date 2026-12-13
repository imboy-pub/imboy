-module(group_ds_tests).
-include_lib("eunit/include/eunit.hrl").
-include("eunit_setup.hrl").

%%%===================================================================
%%% @doc
%%% group_ds 的纯单元测试
%%%
%%% 当前实现主要是缓存协调层：
%%% - is_member/2 直接查 repo
%%% - member_uids/1 带缓存读写
%%% - join/2 / leave/2 / dissolve/1 只维护缓存
%%% - check_avatar/1 接收 map，返回 map
%%%===================================================================

is_member_returns_true_when_repo_finds_member_test_() ->
    ?WITH_MECK(
        group_member_repo,
        [
            {'find', 3, fun(1, 100, <<"id">>) ->
                #{<<"id">> => 1}
            end}
        ],
        fun() ->
            ?assertEqual(true, group_ds:is_member(100, 1))
        end
    ).

is_member_returns_false_when_repo_is_empty_test_() ->
    ?WITH_MECK(
        group_member_repo,
        [
            {'find', 3, fun(999999, 999999, <<"id">>) ->
                #{}
            end}
        ],
        fun() ->
            ?assertEqual(false, group_ds:is_member(999999, 999999))
        end
    ).

authorize_group_history_returns_finite_sequence_snapshot_test_() ->
    ?WITH_MECK(
        elib_pg,
        [
            {'query', 2, fun(Sql, [42, 123]) ->
                ?assertNotEqual(nomatch, binary:match(Sql, <<"public.msg_store_seq">>)),
                ?assertNotEqual(nomatch, binary:match(Sql, <<"LEFT JOIN">>)),
                ?assertNotEqual(nomatch, binary:match(Sql, <<"COALESCE">>)),
                %% The store sequence is compared with the tenure floor, not
                %% with the PostgreSQL generation start.
                ?assertNotEqual(
                    nomatch, binary:match(Sql, <<"mss.seq >= history_window.start_seq">>)
                ),
                {ok, [
                    #{
                        <<"generation_no">> => 2,
                        <<"start_seq">> => 481,
                        <<"end_seq">> => 900,
                        <<"journal_epoch">> => 0,
                        <<"journal_member_version">> => 1
                    }
                ]}
            end}
        ],
        fun() ->
            ?assertEqual(
                {ok, #{generation_no => 2, start_seq => 481, end_seq => 900}},
                group_ds:authorize_group_history(123, 42)
            )
        end
    ).

authorize_group_history_allows_empty_current_generation_test_() ->
    ?WITH_MECK(
        elib_pg,
        [
            {'query', 2, fun(_Sql, [42, 123]) ->
                {ok, [
                    #{
                        <<"generation_no">> => 1,
                        <<"start_seq">> => 1,
                        <<"end_seq">> => 0,
                        <<"journal_epoch">> => 0,
                        <<"journal_member_version">> => 1
                    }
                ]}
            end}
        ],
        fun() ->
            ?assertEqual(
                {ok, #{generation_no => 1, start_seq => 1, end_seq => 0}},
                group_ds:authorize_group_history(123, 42)
            )
        end
    ).

authorize_group_history_without_finite_snapshot_denies_test_() ->
    ?WITH_MECK(
        elib_pg,
        [{'query', 2, fun(_Sql, [42, 123]) -> {ok, []} end}],
        fun() ->
            ?assertEqual({error, denied}, group_ds:authorize_group_history(123, 42))
        end
    ).

authorize_group_history_strict_separates_query_failure_from_denied_test_() ->
    ?WITH_MECK(
        elib_pg,
        [{'query', 2, fun(_Sql, _Vals) -> {error, no_connection} end}],
        fun() ->
            %% strict：查询失败带原因上抛（供 sync 区分「无权访问」与「存储故障」）
            ?assertEqual(
                {error, {storage_unavailable, no_connection}},
                group_ds:authorize_group_history_strict(123, 42)
            ),
            %% 既有 /2 合同不变：查询失败仍折叠为 denied（REST history 等调用方零影响）
            ?assertEqual({error, denied}, group_ds:authorize_group_history(123, 42))
        end
    ).

authorize_group_history_session_delegates_attested_session_test_() ->
    ?WITH_MECK(
        msg_store_repo,
        [
            {'authorize_group_session_history', 3, fun(123, 42, <<"session-a">>) ->
                {ok, #{generation_no => 2, start_seq => 500, end_seq => 550}}
            end}
        ],
        fun() ->
            ?assertEqual(
                {ok, #{generation_no => 2, start_seq => 500, end_seq => 550}},
                group_ds:authorize_group_history(123, 42, <<"session-a">>)
            )
        end
    ).

member_uids_reads_repo_and_populates_cache_on_miss_test_() ->
    ?WITH_MECKS(
        [
            {micro_community_access_repo, [{'filter_uids', 2, fun(_, Uids) -> {ok, Uids} end}]},
            {imboy_cache, [
                {'get', 1, fun({group, 1}) -> undefined end},
                {'set', 3, fun({group, 1}, [11, 12], Ttl) ->
                    ?assert(is_integer(Ttl)),
                    ok
                end}
            ]},
            {group_member_repo, [
                {'list_active_relation_uids', 1, fun(1) ->
                    {ok, [
                        #{<<"user_id">> => 11},
                        #{<<"user_id">> => 12}
                    ]}
                end}
            ]}
        ],
        fun() ->
            ?assertEqual([11, 12], group_ds:member_uids(1))
        end
    ).

member_uids_uses_cache_on_hit_test_() ->
    ?WITH_MECKS(
        [
            {imboy_cache, [{'get', 1, fun({group, 2}) -> {ok, [21, 22]} end}]},
            {micro_community_access_repo, [{'filter_uids', 2, fun(_, Uids) -> {ok, Uids} end}]}
        ],
        fun() ->
            ?assertEqual([21, 22], group_ds:member_uids(2))
        end
    ).

member_uids_returns_empty_list_on_repo_error_test_() ->
    ?WITH_MECKS(
        [
            {imboy_cache, [
                {'get', 1, fun({group, 3}) -> undefined end}
            ]},
            {group_member_repo, [
                {'list_active_relation_uids', 1, fun(3) ->
                    {error, db_error}
                end}
            ]}
        ],
        fun() ->
            ?assertEqual([], group_ds:member_uids(3))
        end
    ).

check_avatar_sets_default_when_avatar_empty_test_() ->
    ?TEST_SIMPLE(fun() ->
        Result = group_ds:check_avatar(#{
            <<"id">> => 1,
            <<"avatar">> => <<>>
        }),
        ?assertEqual(
            <<"/static/image/group_default_avatar.jpeg">>,
            maps:get(<<"avatar">>, Result)
        )
    end).

check_avatar_preserves_existing_avatar_test_() ->
    ?TEST_SIMPLE(fun() ->
        Avatar = <<"https://example.com/avatar.jpg">>,
        Result = group_ds:check_avatar(#{
            <<"id">> => 1,
            <<"avatar">> => Avatar
        }),
        ?assertEqual(Avatar, maps:get(<<"avatar">>, Result))
    end).

check_avatar_returns_empty_map_for_non_map_input_test_() ->
    ?TEST_SIMPLE(fun() ->
        ?assertEqual(#{}, group_ds:check_avatar(<<"not-a-map">>))
    end).

join_invalidates_without_reading_or_overwriting_members_test_() ->
    ?WITH_MECK(
        imboy_cache,
        [
            {'invalidate', 1, fun({group, 10}) -> ok end},
            {'get', 1, fun(_) -> error(unexpected_cache_read) end},
            {'set', 3, fun(_, _, _) -> error(unexpected_cache_write) end}
        ],
        fun() ->
            ?assertEqual(ok, group_ds:join(1, 10)),
            ?assertEqual(ok, group_ds:join(2, 10)),
            ?assertEqual(2, meck:num_calls(imboy_cache, invalidate, [{group, 10}]))
        end
    ).

leave_invalidates_without_reading_or_overwriting_members_test_() ->
    ?WITH_MECK(
        imboy_cache,
        [
            {'invalidate', 1, fun({group, 12}) -> ok end},
            {'get', 1, fun(_) -> error(unexpected_cache_read) end},
            {'set', 3, fun(_, _, _) -> error(unexpected_cache_write) end}
        ],
        fun() ->
            ?assertEqual(ok, group_ds:leave(1, 12)),
            ?assertEqual(ok, group_ds:leave(1, 12)),
            ?assertEqual(2, meck:num_calls(imboy_cache, invalidate, [{group, 12}]))
        end
    ).

concurrent_membership_changes_only_invalidate_test_() ->
    ?WITH_MECK(
        imboy_cache,
        [
            {'invalidate', 1, fun({group, 14}) -> ok end},
            {'get', 1, fun(_) -> error(unexpected_cache_read) end},
            {'set', 3, fun(_, _, _) -> error(unexpected_cache_write) end}
        ],
        fun() ->
            Parent = self(),
            Pids = [
                spawn(fun() ->
                    Parent ! {self(), group_ds:join(Uid, 14), group_ds:leave(Uid, 14)}
                end)
             || Uid <- lists:seq(1, 20)
            ],
            lists:foreach(
                fun(Pid) ->
                    receive
                        {Pid, ok, ok} -> ok
                    after 2000 -> error(membership_timeout)
                    end
                end,
                Pids
            ),
            ?assertEqual(40, meck:num_calls(imboy_cache, invalidate, [{group, 14}]))
        end
    ).

dissolve_flushes_group_cache_test_() ->
    ?WITH_MECK(
        imboy_cache,
        [
            {'invalidate', 1, fun({group, 14}) ->
                ok
            end}
        ],
        fun() ->
            ?assertEqual(ok, group_ds:dissolve(14))
        end
    ).

%%%===================================================================
%%% load_aggregate / save_aggregate（T2.2：group_agg 聚合根 DS 接线）
%%% 经 group_repo（mock）验证字段映射与 status 码↔atom 转换，零 DB 依赖。
%%%===================================================================

load_aggregate_rehydrates_active_group_test_() ->
    ?WITH_MECK(
        group_repo,
        [
            {'find_by_id', 2, fun(1, _Col) ->
                #{
                    <<"id">> => 1,
                    <<"owner_uid">> => 100,
                    <<"member_count">> => 5,
                    <<"type">> => 1,
                    <<"status">> => 1
                }
            end}
        ],
        fun() ->
            {ok, Agg} = group_ds:load_aggregate(1),
            ?assertEqual(1, group_agg:id(Agg)),
            ?assertEqual(100, group_agg:owner(Agg)),
            ?assertEqual(5, group_agg:member_count(Agg)),
            ?assertEqual(active, group_agg:status(Agg))
        end
    ).

load_aggregate_maps_dissolved_status_test_() ->
    ?WITH_MECK(
        group_repo,
        [
            {'find_by_id', 2, fun(2, _Col) ->
                #{
                    <<"id">> => 2,
                    <<"owner_uid">> => 100,
                    <<"member_count">> => 0,
                    <<"type">> => 1,
                    <<"status">> => 0
                }
            end}
        ],
        fun() ->
            {ok, Agg} = group_ds:load_aggregate(2),
            ?assertEqual(dissolved, group_agg:status(Agg))
        end
    ).

load_aggregate_returns_error_when_not_found_test_() ->
    ?WITH_MECK(
        group_repo,
        [
            {'find_by_id', 2, fun(999, _Col) -> #{} end}
        ],
        fun() ->
            ?assertEqual({error, group_not_found}, group_ds:load_aggregate(999))
        end
    ).

save_aggregate_persists_mapped_active_row_test_() ->
    ?WITH_MECK(
        group_repo,
        [
            {'update', 1, fun(Data) ->
                ?assertEqual(3, maps:get(<<"id">>, Data)),
                ?assertEqual(100, maps:get(<<"owner_uid">>, Data)),
                ?assertEqual(7, maps:get(<<"member_count">>, Data)),
                ?assertEqual(1, maps:get(<<"status">>, Data)),
                {ok, 1}
            end}
        ],
        fun() ->
            Agg = group_agg:rehydrate(#{
                <<"group_id">> => 3,
                <<"owner">> => 100,
                <<"member_count">> => 7,
                <<"type">> => 1
            }),
            ?assertEqual({ok, 1}, group_ds:save_aggregate(Agg))
        end
    ).

save_aggregate_maps_dissolved_to_status_zero_test_() ->
    ?WITH_MECK(
        group_repo,
        [
            {'update', 1, fun(Data) ->
                ?assertEqual(0, maps:get(<<"status">>, Data)),
                {ok, 1}
            end}
        ],
        fun() ->
            Agg0 = group_agg:rehydrate(#{
                <<"group_id">> => 4,
                <<"owner">> => 100,
                <<"member_count">> => 2,
                <<"type">> => 1
            }),
            {ok, Agg1, _} = group_agg:dissolve(Agg0),
            ?assertEqual({ok, 1}, group_ds:save_aggregate(Agg1))
        end
    ).
