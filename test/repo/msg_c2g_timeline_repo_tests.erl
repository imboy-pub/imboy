-module(msg_c2g_timeline_repo_tests).
-include_lib("eunit/include/eunit.hrl").
-include("eunit_setup.hrl").

%%%===================================================================
%%% @doc
%%% msg_c2g_timeline_repo 模块的 EUnit 测试
%%%
%%% 目标：验证群组消息时间线数据访问层功能
%%% 覆盖：时间线查询
%%%===================================================================

tablename_returns_correct_table_test_() ->
    ?WITH_MECKS(
        [
            {config_ds, [
                {'env', 1, fun(sql_driver) -> pgsql end}
            ]}
        ],
        fun() ->
            Result = msg_c2g_timeline_repo:tablename(),
            ?assertEqual(<<"public.msg_c2g_timeline">>, Result)
        end
    ).

list_by_uid_test_() ->
    ?WITH_MECKS(
        [
            {config_ds, [
                {'env', 1, fun(sql_driver) -> pgsql end}
            ]},
            {elib_pg, [
                {'query', 2, fun(_Sql, [1, 10000000]) -> {ok, []} end}
            ]}
        ],
        fun() ->
            ?assertEqual({ok, []}, msg_c2g_timeline_repo:list_by_uid(1, <<"tl.msg_id">>))
        end
    ).

client_ack_test_() ->
    ?WITH_MECKS(
        [
            {config_ds, [
                {'env', 1, fun(sql_driver) -> pgsql end}
            ]},
            {elib_pg, [
                {'execute', 2, fun(_Sql, [1, <<"msg_123">>]) -> {ok, 1} end}
            ]}
        ],
        fun() ->
            ?assertEqual({ok, 1}, msg_c2g_timeline_repo:client_ack(1, <<"msg_123">>))
        end
    ).

authorized_pending_query_test_() ->
    ?WITH_MECKS(
        [
            {config_ds, [
                {'env', 1, fun(sql_driver) -> pgsql end}
            ]},
            {elib_pg, [
                {'query', 2, fun(Sql, Params) ->
                    assert_generation_acl(Sql),
                    ?assertEqual([42, 25], Params),
                    {ok, [
                        #{
                            <<"msg_id">> => <<"new-generation">>,
                            <<"journal_group_id">> => 101,
                            <<"journal_epoch">> => 0
                        }
                    ]}
                end}
            ]}
        ],
        fun() ->
            ?assertMatch(
                {ok, [#{<<"msg_id">> := <<"new-generation">>}]},
                msg_c2g_timeline_repo:list_by_uid(42, <<"tl.msg_id">>, 25)
            )
        end
    ).

authorized_pending_since_query_test_() ->
    ?WITH_MECKS(
        [
            {config_ds, [
                {'env', 1, fun(sql_driver) -> pgsql end}
            ]},
            {elib_pg, [
                {'query', 2, fun(Sql, Params) ->
                    assert_generation_acl(Sql),
                    ?assertNotEqual(nomatch, binary:match(Sql, <<"tl.created_at >= $2">>)),
                    ?assertNotEqual(nomatch, binary:match(Sql, <<"LIMIT $3">>)),
                    ?assertEqual([42, <<"2026-09-11T00:00:00Z">>, 25], Params),
                    {ok, []}
                end}
            ]}
        ],
        fun() ->
            ?assertEqual(
                {ok, []},
                msg_c2g_timeline_repo:list_by_uid_since(
                    42, <<"tl.msg_id, tl.created_at">>, 25, <<"2026-09-11T00:00:00Z">>
                )
            )
        end
    ).

authorized_pending_count_uses_same_acl_test_() ->
    ?WITH_MECKS(
        [
            {config_ds, [
                {'env', 1, fun(sql_driver) -> pgsql end}
            ]},
            {elib_pg, [
                {'query', 2, fun(Sql, Params) ->
                    assert_generation_acl(Sql),
                    %% 顶层分页 LIMIT 必为参数形态（LIMIT $N）；ACL 子查询的
                    %% LIMIT 1（791b8817 discussion 谓词）不属分页，允许
                    ?assertEqual(nomatch, binary:match(Sql, <<"LIMIT $">>)),
                    ?assertEqual([42], Params),
                    {ok, [
                        #{<<"count">> => 3, <<"journal_group_id">> => 101, <<"journal_epoch">> => 0}
                    ]}
                end}
            ]}
        ],
        fun() ->
            ?assertEqual(3, msg_c2g_timeline_repo:count_pending_by_uid(42, undefined))
        end
    ).

assert_generation_acl(Sql) ->
    [
        ?assertNotEqual(nomatch, binary:match(Sql, Fragment))
     || Fragment <- [
            <<"grp.status = 1">>,
            <<"gm.status = 1">>,
            <<"gmg.end_seq IS NULL">>,
            <<"tl.to_uid = $1">>,
            <<"tl.conv_seq IS NOT NULL">>,
            <<"tl.conv_seq >= gmg.start_seq">>
        ]
    ],
    %% Q04/F05（I3）：pending 过滤不得排除 client_ack = true 的行——
    %% client_ack 是 per-uid 送达标记，同 uid 设备 A ACK 后设备 B 仍须取回。
    ?assertEqual(nomatch, binary:match(Sql, <<"client_ack = false">>)).

composite_cursor_page_and_count_keep_acl_test_() ->
    At = <<"2026-10-08T00:00:00.123456Z">>,
    Id = <<"m2">>,
    ?WITH_MECKS(
        [
            {config_ds, [{'env', 1, fun(sql_driver) -> pgsql end}]},
            {elib_pg, [
                {'query', 2, fun(Sql, Params) ->
                    assert_generation_acl(Sql),
                    ?assertNotEqual(
                        nomatch,
                        binary:match(
                            Sql, <<"(tl.created_at, tl.msg_id) > ($2::timestamptz, $3::varchar)">>
                        )
                    ),
                    case Params of
                        [42, At, Id, 2] ->
                            ?assertNotEqual(
                                nomatch,
                                binary:match(
                                    Sql, <<"ORDER BY tl.created_at ASC, tl.msg_id ASC LIMIT $4">>
                                )
                            ),
                            {ok, []};
                        [42, At, Id] ->
                            ?assertEqual(nomatch, binary:match(Sql, <<"LIMIT $">>)),
                            {ok, [
                                #{
                                    <<"count">> => 3,
                                    <<"journal_group_id">> => 101,
                                    <<"journal_epoch">> => 0
                                }
                            ]}
                    end
                end}
            ]}
        ],
        fun() ->
            ?assertEqual(
                {ok, []}, msg_c2g_timeline_repo:list_by_uid_after(42, <<"tl.msg_id">>, 2, {At, Id})
            ),
            ?assertEqual(3, msg_c2g_timeline_repo:count_pending_after(42, {At, Id}))
        end
    ).
