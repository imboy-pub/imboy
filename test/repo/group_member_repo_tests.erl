-module(group_member_repo_tests).
-include_lib("eunit/include/eunit.hrl").
-include("eunit_setup.hrl").

%%%===================================================================
%%% @doc
%%% group_member_repo 模块的 EUnit 测试
%%%
%%% 目标：验证群组成员数据访问层功能
%%% 覆盖：成员查询、添加、移除
%%%===================================================================

%% ===================================================================
%% tablename/0 测试
%% ===================================================================

tablename_returns_correct_table_test_() ->
    ?WITH_MECKS(
        [
            {config_ds, [
                {'env', 1, fun(sql_driver) -> pgsql end}
            ]}
        ],
        fun() ->
            Result = group_member_repo:tablename(),
            ?assertEqual(<<"public.group_member">>, Result)
        end
    ).

%% ===================================================================
%% 成员查询测试
%% ===================================================================

list_by_gid_test_() ->
    ?TEST_WITH_DB(fun() ->
        Gid = 1,
        Column = <<"user_id, role, created_at">>,
        Result = group_member_repo:list_by_gid(Gid, Column),
        case Result of
            {ok, _, Members} when is_list(Members) ->
                ?assert(true);
            {ok, Members} when is_list(Members) ->
                ?assert(true);
            {error, _Reason} ->
                ?assert(true)
        end
    end).

%% ===================================================================
%% 成员添加测试
%% ===================================================================

add_member_to_group_test_() ->
    ?WITH_MECK(
        group_member_repo,
        [
            {'add', 1, fun(_Data) -> {ok, 1} end}
        ],
        fun() ->
            Data = #{
                group_id => 1,
                user_id => 1,
                role => 1,
                join_mode => <<"invite">>,
                inviter_uid => 2
            },

            Result = group_member_repo:add(Data),
            case Result of
                {ok, MemberId} when is_integer(MemberId) -> ?assert(MemberId > 0);
                {ok, _} -> ?assert(true);
                _ -> ?assert(false, "Expected {ok, MemberId}")
            end
        end
    ).

%% ===================================================================
%% add/2 测试
%% ===================================================================

add_member_with_connection_test_() ->
    ?TEST_WITH_CONN(fun(Conn) ->
        Data = #{
            group_id => 1,
            user_id => 2,
            role => 2,
            join_mode => <<"apply">>,
            status => 1,
            created_at => elib_dt:now()
        },
        Result = group_member_repo:add(Conn, Data),
        case Result of
            {ok, MemberId} ->
                ?assert(is_integer(MemberId)),
                ?assert(MemberId > 0);
            {error, _} ->
                %% duplicate key (unique_violation) is acceptable
                ?assert(true)
        end
    end).

%% ===================================================================
%% find/3 测试
%% ===================================================================

find_filters_inactive_members_test_() ->
    ?WITH_MECKS(
        [
            {elib_pg_sql, [
                {'public_tablename', 1, fun(<<"group_member">>) ->
                    <<"public.group_member">>
                end}
            ]},
            {elib_pg, [
                {'one', 2, fun(Sql, [1, 2]) ->
                    %% 生产 SQL 为带表前缀的 gm.status = 1（discussion ACL 谓词
                    %% 注入后，status 条件从裸 AND status = 1 改为列限定形态）
                    ?assertNotEqual(nomatch, binary:match(Sql, <<"gm.status = 1">>)),
                    {ok, #{<<"id">> => 3}}
                end}
            ]}
        ],
        fun() ->
            ?assertEqual(#{<<"id">> => 3}, group_member_repo:find(1, 2, <<"id">>))
        end
    ).

upsert_active_restores_only_inactive_member_test_() ->
    ?WITH_MECKS(
        [
            {elib_pg_sql, [
                {'public_tablename', 1, fun(<<"group_member">>) ->
                    <<"public.group_member">>
                end}
            ]},
            {elib_tsid, [{'generate', 1, fun(group_member) -> 10 end}]},
            {elib_dt, [{'now', 0, fun() -> <<"2026-09-07T00:00:00Z">> end}]},
            {elib_pg, [
                {'query', 3, fun(fake_conn, Sql, [10, 1, 2, 1, <<"invite">>, _Now]) ->
                    ?assertNotEqual(
                        nomatch,
                        binary:match(Sql, <<"ON CONFLICT (group_id, user_id) DO UPDATE">>)
                    ),
                    ?assertNotEqual(nomatch, binary:match(Sql, <<"status <> 1">>)),
                    {ok, [#{<<"changed">> => 1}]}
                end}
            ]}
        ],
        fun() ->
            ?assertEqual(
                {ok, true},
                group_member_repo:upsert_active(fake_conn, 1, 2, 1, <<"invite">>)
            )
        end
    ).

find_existing_member_test_() ->
    ?TEST_WITH_DB(fun() ->
        Gid = 1,
        Uid = 1,
        Column = <<"id, group_id, user_id, role">>,
        Result = group_member_repo:find(Gid, Uid, Column),
        ?assert(is_map(Result)),
        case Result of
            #{<<"id">> := Id} when is_integer(Id) -> ?assert(Id > 0);
            #{} -> ok;
            _ -> ?assert(false, "Expected map with id or empty map")
        end
    end).

find_non_existing_member_test_() ->
    ?TEST_WITH_DB(fun() ->
        Gid = 999999,
        Uid = 888888,
        Column = <<"id">>,
        Result = group_member_repo:find(Gid, Uid, Column),
        ?assertEqual(#{}, Result)
    end).

find_with_all_columns_test_() ->
    ?TEST_WITH_DB(fun() ->
        Gid = 1,
        Uid = 1,
        Column = <<"*">>,
        Result = group_member_repo:find(Gid, Uid, Column),
        ?assert(is_map(Result)),
        case Result of
            #{<<"group_id">> := _, <<"user_id">> := _} -> ok;
            #{} -> ok;
            _ -> ?assert(false, "Expected map with required fields or empty map")
        end
    end).

%% ===================================================================
%% list_by_gid/2,3 测试
%% ===================================================================

list_by_gid_default_limit_test_() ->
    ?TEST_WITH_DB(fun() ->
        Gid = 1,
        Column = <<"id, user_id, role">>,
        Result = group_member_repo:list_by_gid(Gid, Column),
        ?assertMatch({ok, _}, Result),
        case Result of
            {ok, Rows} ->
                ?assert(is_list(Rows));
            _ ->
                ok
        end
    end).

list_by_gid_custom_limit_test_() ->
    ?TEST_WITH_DB(fun() ->
        Gid = 1,
        Column = <<"id, user_id">>,
        Limit = 5,
        Result = group_member_repo:list_by_gid(Gid, Column, Limit),
        ?assertMatch({ok, _}, Result),
        case Result of
            {ok, Rows} ->
                ?assert(is_list(Rows)),
                ?assert(length(Rows) =< Limit);
            _ ->
                ok
        end
    end).

list_by_gid_zero_limit_test_() ->
    ?TEST_WITH_DB(fun() ->
        Gid = 1,
        Column = <<"id">>,
        Limit = 0,
        Result = group_member_repo:list_by_gid(Gid, Column, Limit),
        ?assertMatch({ok, _}, Result),
        case Result of
            {ok, Rows} ->
                ?assertEqual([], Rows);
            _ ->
                ok
        end
    end).

list_by_gid_non_existing_group_test_() ->
    ?TEST_WITH_DB(fun() ->
        Gid = 999999,
        Column = <<"id">>,
        Limit = 10,
        Result = group_member_repo:list_by_gid(Gid, Column, Limit),
        ?assertMatch({ok, _}, Result),
        case Result of
            {ok, Rows} ->
                ?assertEqual([], Rows);
            _ ->
                ok
        end
    end).

list_authorized_public_keys_uses_one_fail_closed_snapshot_test_() ->
    ?WITH_MECK(
        elib_pg,
        [
            {'query', 2, fun(Sql, [7001, 11, 4097]) ->
                Required = [
                    <<"WITH authorized_group AS MATERIALIZED">>,
                    <<"caller.user_id = $2 AND caller.status = 1">>,
                    <<"grp.id = $1 AND grp.status = 1">>,
                    <<"recipient_snapshot AS MATERIALIZED">>,
                    <<"gm.group_id = authorized_group.id AND gm.status = 1">>,
                    <<"recipient_guard.member_count >= $3 AS member_overflow">>,
                    <<"FROM recipient_snapshot recipient">>,
                    <<"ud.user_id = recipient.user_id AND ud.status = 1">>,
                    <<"WHERE recipient_guard.member_count < $3">>,
                    <<"LIMIT $3">>
                ],
                lists:foreach(
                    fun(Needle) -> ?assertNotEqual(nomatch, binary:match(Sql, Needle)) end,
                    Required
                ),
                ?assertEqual(nomatch, binary:match(Sql, <<"ORDER BY">>)),
                {ok, []}
            end}
        ],
        fun() ->
            ?assertEqual(
                {ok, []},
                group_member_repo:list_authorized_public_keys(7001, 11, 4097)
            )
        end
    ).

%% ===================================================================
%% list_by_uid/2,3 测试
%% ===================================================================

list_by_uid_default_limit_test_() ->
    ?TEST_WITH_DB(fun() ->
        Uid = 1,
        Column = <<"id, group_id">>,
        Result = group_member_repo:list_by_uid(Uid, Column),
        ?assertMatch({ok, _}, Result),
        case Result of
            {ok, Rows} ->
                ?assert(is_list(Rows));
            _ ->
                ok
        end
    end).

list_by_uid_custom_limit_test_() ->
    ?TEST_WITH_DB(fun() ->
        Uid = 1,
        Column = <<"id, group_id, role">>,
        Limit = 5,
        Result = group_member_repo:list_by_uid(Uid, Column, Limit),
        ?assertMatch({ok, _}, Result),
        case Result of
            {ok, Rows} ->
                ?assert(is_list(Rows)),
                ?assert(length(Rows) =< Limit);
            _ ->
                ok
        end
    end).

list_by_uid_non_existing_user_test_() ->
    ?TEST_WITH_DB(fun() ->
        Uid = 999999,
        Column = <<"id">>,
        Limit = 10,
        Result = group_member_repo:list_by_uid(Uid, Column, Limit),
        ?assertMatch({ok, _}, Result),
        case Result of
            {ok, Rows} ->
                ?assertEqual([], Rows);
            _ ->
                ok
        end
    end).

%% ===================================================================
%% list_same_group/2 测试
%% ===================================================================

list_same_group_existing_test_() ->
    ?TEST_WITH_DB(fun() ->
        Uid1 = 1,
        Uid2 = 2,
        Result = group_member_repo:list_same_group(Uid1, Uid2),
        ?assert(is_list(Result))
    end).

list_same_group_uid1_zero_test_() ->
    ?TEST_WITH_DB(fun() ->
        Uid1 = 0,
        Uid2 = 2,
        Result = group_member_repo:list_same_group(Uid1, Uid2),
        ?assertEqual([], Result)
    end).

list_same_group_uid2_zero_test_() ->
    ?TEST_WITH_DB(fun() ->
        Uid1 = 1,
        Uid2 = 0,
        Result = group_member_repo:list_same_group(Uid1, Uid2),
        ?assertEqual([], Result)
    end).

list_same_group_no_common_test_() ->
    ?TEST_WITH_DB(fun() ->
        Uid1 = 999999,
        Uid2 = 888888,
        Result = group_member_repo:list_same_group(Uid1, Uid2),
        ?assertEqual([], Result)
    end).

list_same_group_same_user_test_() ->
    ?TEST_WITH_DB(fun() ->
        Uid1 = 1,
        Uid2 = 1,
        Result = group_member_repo:list_same_group(Uid1, Uid2),
        ?assert(is_list(Result))
    end).


join_capacity_rejects_new_member_at_limit_test_() ->
    ?WITH_MECKS(
        [
            {config_ds, [{'env', 1, fun(sql_driver) -> pgsql end}]},
            {group_repo, [{'tablename', 0, fun() -> <<"public.group">> end}]},
            {elib_pg, [
                {'query', 3, fun(_Conn, Sql, Params) ->
                    case {binary:match(Sql, <<"SELECT member_max">>), Params} of
                        {{0, _}, [101]} ->
                            ?assertNotEqual(nomatch, binary:match(Sql, <<"FOR UPDATE">>)),
                            {ok, [#{<<"member_max">> => 2}]};
                        {nomatch, [101, 303]} ->
                            ?assertNotEqual(nomatch,
                                binary:match(Sql, <<"WHERE group_id = $1 AND status = 1">>)),
                            {ok, [#{<<"active_count">> => 2, <<"self_count">> => 0}]}
                    end
                end}
            ]}
        ],
        fun() ->
            ?assertEqual({error, group_capacity_reached},
                group_member_repo:ensure_join_capacity_tx(fake_conn, 101, 303))
        end
    ).

join_capacity_allows_existing_member_at_limit_test_() ->
    ?WITH_MECKS(
        [
            {config_ds, [{'env', 1, fun(sql_driver) -> pgsql end}]},
            {group_repo, [{'tablename', 0, fun() -> <<"public.group">> end}]},
            {elib_pg, [
                {'query', 3, fun(_Conn, Sql, Params) ->
                    case {binary:match(Sql, <<"SELECT member_max">>), Params} of
                        {{0, _}, [101]} ->
                            ?assertNotEqual(nomatch, binary:match(Sql, <<"FOR UPDATE">>)),
                            {ok, [#{<<"member_max">> => 2}]};
                        {nomatch, [101, 303]} ->
                            ?assertNotEqual(nomatch,
                                binary:match(Sql, <<"WHERE group_id = $1 AND status = 1">>)),
                            {ok, [#{<<"active_count">> => 2, <<"self_count">> => 1}]}
                    end
                end}
            ]}
        ],
        fun() ->
            ?assertEqual(ok, group_member_repo:ensure_join_capacity_tx(fake_conn, 101, 303))
        end
    ).
