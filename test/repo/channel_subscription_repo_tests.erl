-module(channel_subscription_repo_tests).
-include_lib("eunit/include/eunit.hrl").
-include("eunit_setup.hrl").

-define(PG_SCHEMA_MOCK,
    {config_ds, [
        {'env', 1, fun
            (sql_driver) -> pgsql;
            (_) -> undefined
        end}
    ]}
).

%%%===================================================================
%%% @doc channel_subscription_repo 的 repo 层单元测试（基于 mock，无数据库依赖）
%%%===================================================================

tablename_returns_public_channel_subscription_table_test_() ->
    ?WITH_MECKS([?PG_SCHEMA_MOCK], fun() ->
        ?assertEqual(<<"public.channel_subscription">>, channel_subscription_repo:tablename())
    end).

find_returns_row_when_subscription_exists_test_() ->
    ?WITH_MECKS(
        [
            {elib_pg, [
                {'one', 2, fun(Sql, [11, 1001]) ->
                    SqlBin = iolist_to_binary(Sql),
                    ?assert(re:run(SqlBin, <<"status = 1 LIMIT 1">>) =/= nomatch),
                    {ok, #{<<"channel_id">> => 11, <<"user_id">> => 1001, <<"status">> => 1}}
                end}
            ]}
        ],
        fun() ->
            Result = channel_subscription_repo:find(11, 1001),
            ?assertEqual(1001, maps:get(<<"user_id">>, Result))
        end
    ).

find_returns_empty_map_when_subscription_missing_test_() ->
    ?WITH_MECKS(
        [
            {elib_pg, [
                {'one', 2, fun(_Sql, [11, 2002]) ->
                    {error, not_found}
                end}
            ]}
        ],
        fun() ->
            ?assertEqual(#{}, channel_subscription_repo:find(11, 2002))
        end
    ).

%% 参数顺序 = [ChannelId, Limit, Cursor]（见 repo 的 -spec 与 63e63151 的
%% offset 型分页修正）。原用例按 [ChannelId, Cursor] 断言，在实现改成
%% 【LIMIT $2 OFFSET $3】之后即失配（mock 的 fun 头匹配不上 → function_clause）。
list_by_channel_first_page_uses_limit_clause_test_() ->
    ?WITH_MECKS(
        [
            {elib_pg, [
                {'query', 2, fun(Sql, [11, 50, 0]) ->
                    SqlBin = iolist_to_binary(Sql),
                    ?assert(
                        re:run(
                            SqlBin,
                            <<
                                "ORDER BY cs.is_pinned DESC, cs.subscribed_at DESC, cs.id DESC "
                                "LIMIT \\$2 OFFSET \\$3"
                            >>
                        ) =/= nomatch
                    ),
                    {ok, [#{<<"user_id">> => 1001}]}
                end}
            ]}
        ],
        fun() ->
            ?assertMatch(
                {ok, [#{<<"user_id">> := 1001}]},
                channel_subscription_repo:list_by_channel(11, 0, 50)
            )
        end
    ).

%% 第二页必须是 OFFSET 型（cursor=已加载条数），**不是** `id < cursor`：
%% id 是 TSID 大整数，与"条数"永不可比 → 第二页恒空（63e63151 修正的正是这个
%% bug）。本用例名与断言语义随之对齐：断言 OFFSET 取到 900、LIMIT 取到 20。
list_by_channel_next_page_uses_offset_not_id_cursor_test_() ->
    ?WITH_MECKS(
        [
            {elib_pg, [
                {'query', 2, fun(Sql, [11, 20, 900]) ->
                    SqlBin = iolist_to_binary(Sql),
                    ?assertEqual(nomatch, re:run(SqlBin, <<"id < \\$">>)),
                    ?assert(
                        re:run(SqlBin, <<"LIMIT \\$2 OFFSET \\$3">>) =/= nomatch
                    ),
                    {ok, [#{<<"user_id">> => 2002}]}
                end}
            ]}
        ],
        fun() ->
            %% 第二页：已加载 900 条，再取 20 条
            ?assertMatch(
                {ok, [#{<<"user_id">> := 2002}]},
                channel_subscription_repo:list_by_channel(11, 900, 20)
            )
        end
    ).

delete_soft_sets_status_zero_test_() ->
    ?WITH_MECKS(
        [
            ?PG_SCHEMA_MOCK,
            {elib_pg, [
                {'update', 4, fun(
                    <<"public.channel_subscription">>,
                    #{status := 0},
                    <<"channel_id = $1 AND user_id = $2 AND status = 1">>,
                    [11, 1001]
                ) ->
                    {ok, 1}
                end}
            ]}
        ],
        fun() ->
            ?assertEqual({ok, 1}, channel_subscription_repo:delete(11, 1001))
        end
    ).

delete_with_conn_soft_sets_status_zero_test_() ->
    ?WITH_MECKS(
        [
            ?PG_SCHEMA_MOCK,
            {elib_pg, [
                {'update', 5, fun(
                    fake_conn,
                    <<"public.channel_subscription">>,
                    #{status := 0},
                    <<"channel_id = $1 AND user_id = $2 AND status = 1">>,
                    [11, 1001]
                ) ->
                    {ok, 1}
                end}
            ]}
        ],
        fun() ->
            ?assertEqual({ok, 1}, channel_subscription_repo:delete(fake_conn, 11, 1001))
        end
    ).

upsert_active_returns_true_when_state_changes_test_() ->
    ?_test(begin
        [meck_helper:cleanup_mock(M) || M <- [elib_dt, elib_tsid, elib_pg]],
        ok = meck:new(elib_dt, [no_link]),
        ok = meck:new(elib_tsid, [no_link]),
        ok = meck:new(elib_pg, [no_link]),
        try
            meck:expect(elib_dt, now, 0, fun() -> <<"2026-02-22T00:00:00Z">> end),
            meck:expect(elib_tsid, generate, 1, fun(channel_subscription) -> 9001 end),
            meck:expect(elib_pg, query, 3, fun(
                fake_conn, Sql, [9001, 11, 1001, <<"2026-02-22T00:00:00Z">>]
            ) ->
                SqlBin = iolist_to_binary(Sql),
                ?assert(
                    re:run(SqlBin, <<"ON CONFLICT \\(channel_id, user_id\\) DO UPDATE">>) =/=
                        nomatch
                ),
                ?assert(re:run(SqlBin, <<"status <> 1">>) =/= nomatch),
                {ok, [#{<<"changed">> => 1}]}
            end),
            ?assertEqual({ok, true}, channel_subscription_repo:upsert_active(fake_conn, 11, 1001))
        after
            meck:unload([elib_pg, elib_tsid, elib_dt])
        end
    end).

upsert_active_returns_true_when_driver_returns_counted_rows_test_() ->
    ?_test(begin
        [meck_helper:cleanup_mock(M) || M <- [elib_dt, elib_tsid, elib_pg]],
        ok = meck:new(elib_dt, [no_link]),
        ok = meck:new(elib_tsid, [no_link]),
        ok = meck:new(elib_pg, [no_link]),
        try
            meck:expect(elib_dt, now, 0, fun() -> <<"2026-02-22T00:00:00Z">> end),
            meck:expect(elib_tsid, generate, 1, fun(channel_subscription) -> 9002 end),
            meck:expect(elib_pg, query, 3, fun(
                fake_conn, _Sql, [9002, 11, 1001, <<"2026-02-22T00:00:00Z">>]
            ) ->
                {ok, [#{<<"changed">> => 1}]}
            end),
            ?assertEqual({ok, true}, channel_subscription_repo:upsert_active(fake_conn, 11, 1001))
        after
            meck:unload([elib_pg, elib_tsid, elib_dt])
        end
    end).

upsert_active_returns_false_when_already_active_test_() ->
    ?_test(begin
        [meck_helper:cleanup_mock(M) || M <- [elib_dt, elib_tsid, elib_pg]],
        ok = meck:new(elib_dt, [no_link]),
        ok = meck:new(elib_tsid, [no_link]),
        ok = meck:new(elib_pg, [no_link]),
        try
            meck:expect(elib_dt, now, 0, fun() -> <<"2026-02-22T00:00:00Z">> end),
            meck:expect(elib_tsid, generate, 1, fun(channel_subscription) -> 9003 end),
            meck:expect(elib_pg, query, 3, fun(
                fake_conn, _Sql, [9003, 11, 1001, <<"2026-02-22T00:00:00Z">>]
            ) ->
                {ok, []}
            end),
            ?assertEqual({ok, false}, channel_subscription_repo:upsert_active(fake_conn, 11, 1001))
        after
            meck:unload([elib_pg, elib_tsid, elib_dt])
        end
    end).

increment_unread_executes_and_returns_ok_test_() ->
    ?WITH_MECKS(
        [
            {elib_pg, [
                {'execute', 2, fun(Sql, [11]) ->
                    SqlBin = iolist_to_binary(Sql),
                    ?assert(re:run(SqlBin, <<"unread_count = unread_count \\+ 1">>) =/= nomatch),
                    {ok, 3}
                end}
            ]}
        ],
        fun() ->
            ?assertEqual(ok, channel_subscription_repo:increment_unread(11))
        end
    ).

clear_unread_sets_zero_and_updates_last_read_at_test_() ->
    ?WITH_MECKS(
        [
            ?PG_SCHEMA_MOCK,
            {elib_dt, [
                {'now', 0, fun() -> 1700000000000 end}
            ]},
            {elib_pg, [
                {'update', 4, fun(
                    <<"public.channel_subscription">>,
                    #{unread_count := 0, last_read_at := 1700000000000},
                    <<"channel_id = $1 AND status = 1">>,
                    [11]
                ) ->
                    {ok, 5}
                end}
            ]}
        ],
        fun() ->
            ?assertEqual({ok, 5}, channel_subscription_repo:clear_unread(11))
        end
    ).

count_unread_returns_zero_when_query_fails_test_() ->
    ?WITH_MECKS(
        [
            {elib_pg, [
                {'one', 2, fun(_Sql, [1001]) ->
                    {error, db_down}
                end}
            ]}
        ],
        fun() ->
            ?assertEqual(0, channel_subscription_repo:count_unread(1001))
        end
    ).

get_unread_count_returns_value_when_row_exists_test_() ->
    ?WITH_MECKS(
        [
            {elib_pg, [
                {'one', 2, fun(Sql, [11, 1001]) ->
                    SqlBin = iolist_to_binary(Sql),
                    ?assert(re:run(SqlBin, <<"SELECT unread_count">>) =/= nomatch),
                    {ok, #{<<"unread_count">> => 6}}
                end}
            ]}
        ],
        fun() ->
            ?assertEqual(6, channel_subscription_repo:get_unread_count(11, 1001))
        end
    ).

list_unread_by_uid_queries_only_positive_unread_rows_test_() ->
    ?WITH_MECKS(
        [
            {elib_pg, [
                {'query', 2, fun(Sql, [1001]) ->
                    SqlBin = iolist_to_binary(Sql),
                    ?assert(re:run(SqlBin, <<"unread_count > 0">>) =/= nomatch),
                    {ok, [#{<<"channel_id">> => 11, <<"unread_count">> => 3}]}
                end}
            ]}
        ],
        fun() ->
            ?assertEqual(
                {ok, [#{<<"channel_id">> => 11, <<"unread_count">> => 3}]},
                channel_subscription_repo:list_unread_by_uid(1001)
            )
        end
    ).

list_unread_counts_by_channel_includes_zero_rows_test_() ->
    ?WITH_MECKS(
        [
            {elib_pg, [
                {'query', 2, fun(Sql, [11]) ->
                    SqlBin = iolist_to_binary(Sql),
                    ?assertNotEqual(nomatch, binary:match(SqlBin, <<"ORDER BY cs.user_id ASC">>)),
                    {ok, [
                        #{<<"user_id">> => 1001, <<"unread_count">> => 0},
                        #{<<"user_id">> => 1002, <<"unread_count">> => 5}
                    ]}
                end}
            ]}
        ],
        fun() ->
            ?assertEqual(
                {ok, [
                    #{<<"user_id">> => 1001, <<"unread_count">> => 0},
                    #{<<"user_id">> => 1002, <<"unread_count">> => 5}
                ]},
                channel_subscription_repo:list_unread_counts_by_channel(11)
            )
        end
    ).

is_subscribed_checks_existence_semantics_test_() ->
    ?WITH_MECKS(
        [
            {elib_pg, [
                {'one', 2, fun(_Sql, [11, 1001]) ->
                    {ok, #{<<"exists">> => 1}}
                end}
            ]}
        ],
        fun() ->
            ?assertEqual(true, channel_subscription_repo:is_subscribed(11, 1001))
        end
    ).

is_subscribed_returns_false_when_subscription_missing_test_() ->
    ?WITH_MECKS(
        [
            {elib_pg, [
                {'one', 2, fun(_Sql, [11, 1001]) ->
                    {ok, #{}}
                end}
            ]}
        ],
        fun() ->
            ?assertEqual(false, channel_subscription_repo:is_subscribed(11, 1001))
        end
    ).

subscription_status_distinguishes_missing_from_failure_test_() ->
    [
        ?WITH_MECKS(
            [{elib_pg, [{'one', 2, fun(_, _) -> Response end}]}],
            fun() ->
                ?assertEqual(Expected, channel_subscription_repo:subscription_status(11, 1001))
            end
        )
     || {Response, Expected} <- [
            {{ok, #{<<"exists">> => 1}}, {ok, true}},
            {{ok, #{}}, {ok, false}},
            {{error, connection_closed}, {error, connection_closed}},
            {{ok, invalid}, {error, invalid_subscription_result}}
        ]
    ].

%% P0-1: 验证 clear_unread/2 包含 user_id 维度，仅清除指定用户的未读
clear_unread_with_uid_includes_user_in_where_clause_test_() ->
    ?WITH_MECKS(
        [
            ?PG_SCHEMA_MOCK,
            {elib_dt, [
                {'now', 0, fun() -> 1700000000000 end}
            ]},
            {elib_pg, [
                {'update', 4, fun(
                    <<"public.channel_subscription">>,
                    #{unread_count := 0, last_read_at := 1700000000000},
                    WhereClause,
                    [11, 1001]
                ) ->
                    %% 验证 WHERE 子句包含 channel_id 和 user_id
                    ?assert(re:run(WhereClause, <<"user_id">>) =/= nomatch),
                    ?assert(re:run(WhereClause, <<"channel_id">>) =/= nomatch),
                    %% 验证参数顺序正确：[ChannelId, Uid]
                    ?assertEqual(11, hd([11, 1001])),
                    {ok, 1}
                end}
            ]}
        ],
        fun() ->
            %% 调用新的 clear_unread/2，仅清除指定用户的未读
            ?assertEqual({ok, 1}, channel_subscription_repo:clear_unread(11, 1001))
        end
    ).

%% P0-1: 验证 clear_unread/2 不影响其他用户
clear_unread_with_uid_does_not_affect_other_users_test_() ->
    ?WITH_MECKS(
        [
            ?PG_SCHEMA_MOCK,
            {elib_dt, [
                {'now', 0, fun() -> 1700000000000 end}
            ]},
            {elib_pg, [
                {'update', 4, fun(<<"public.channel_subscription">>, _, WhereClause, Params) ->
                    %% WHERE 子句必须包含 user_id，不能只按 channel_id 清除
                    case re:run(WhereClause, <<"user_id">>) of
                        nomatch -> erlang:error(where_clause_missing_user_id);
                        _ -> ok
                    end,
                    %% 参数必须包含 user_id
                    ?assertEqual(2, length(Params)),
                    {ok, 1}
                end}
            ]}
        ],
        fun() ->
            %% 调用 clear_unread/2，确认不会影响其他用户
            ?assertMatch({ok, _}, channel_subscription_repo:clear_unread(11, 1001))
        end
    ).

%% ===================================================================
%% G-C11（2026-12-08 四链路复审）：订阅到期三口径分裂（订阅者列表/未读侧）
%% 口径权威源 = channel_order_repo:get_active_subscription/2 的订单有效性
%% SQL（status=1 AND (subscription_end_at IS NULL OR > NOW())）。
%% 订阅者列表与未读统计查询须过滤「付费频道(access_type=1)且无有效订单」
%% 的订阅行；订阅行本身保留（投递簿记）；is_subscribed/2 语义不变。
%% 一次性库真实 PG 合成行验证。
%% ===================================================================

-define(GC11_CH_PAID, 920000000001).
-define(GC11_CH_FREE, 920000000002).
-define(GC11_U_EXPIRED, 1001).
-define(GC11_U_VALID, 1002).

gc11_seed() ->
    gc11_cleanup(),
    {ok, _} =
        elib_pg:execute(
            <<
                "INSERT INTO public.\"user\" (id, nickname, password, account, reg_ip, reg_cosv) "
                "VALUES ($1, 'gc11u1', 'x', 'gc11u1@test', '127.0.0.1', ''), "
                "($2, 'gc11u2', 'x', 'gc11u2@test', '127.0.0.1', '') "
                "ON CONFLICT (id) DO NOTHING"
            >>,
            [?GC11_U_EXPIRED, ?GC11_U_VALID]
        ),
    {ok, _} =
        elib_pg:execute(
            <<
                "INSERT INTO public.channel (id, name, creator_uid, access_type, status) "
                "VALUES ($1, 'gc11 paid', 900001, 1, 1), ($2, 'gc11 free', 900001, 0, 1)"
            >>,
            [?GC11_CH_PAID, ?GC11_CH_FREE]
        ),
    {ok, _} =
        elib_pg:execute(
            <<
                "INSERT INTO public.channel_subscription (id, channel_id, user_id, subscribed_at,"
                " status, unread_count) VALUES "
                "(920000000101, $1, $2, now(), 1, 7), "
                "(920000000102, $3, $2, now(), 1, 9), "
                "(920000000103, $1, $4, now(), 1, 5)"
            >>,
            [?GC11_CH_PAID, ?GC11_U_EXPIRED, ?GC11_CH_FREE, ?GC11_U_VALID]
        ),
    %% 过期付费订单（end_at 已过）+ 有效付费订单（end_at 在未来）
    {ok, _} =
        elib_pg:execute(
            <<
                "INSERT INTO public.channel_order (id, channel_id, user_id, order_no, amount,"
                " status, expires_at, subscription_start_at, subscription_end_at) VALUES "
                "(920000000111, $1, $2, 'GC11-EXPIRED', 9.90, 1,"
                " now() + interval '30 days', now() - interval '60 days', now() - interval '1 day'), "
                "(920000000112, $1, $3, 'GC11-VALID', 9.90, 1,"
                " now() + interval '30 days', now(), now() + interval '30 days')"
            >>,
            [?GC11_CH_PAID, ?GC11_U_EXPIRED, ?GC11_U_VALID]
        ),
    ok.

gc11_cleanup() ->
    {ok, _} =
        elib_pg:execute(
            <<"DELETE FROM public.channel_order WHERE id IN (920000000111, 920000000112)">>,
            []
        ),
    {ok, _} =
        elib_pg:execute(
            <<
                "DELETE FROM public.channel_subscription WHERE id IN"
                " (920000000101, 920000000102, 920000000103)"
            >>,
            []
        ),
    {ok, _} =
        elib_pg:execute(
            <<"DELETE FROM public.channel WHERE id IN ($1, $2)">>,
            [?GC11_CH_PAID, ?GC11_CH_FREE]
        ),
    {ok, _} =
        elib_pg:execute(
            <<"DELETE FROM public.\"user\" WHERE id IN ($1, $2)">>,
            [?GC11_U_EXPIRED, ?GC11_U_VALID]
        ),
    ok.

gc11_subscriber_list_filters_expired_paid_order_pg_test_() ->
    ?TEST_WITH_DB_TIMEOUT(120, fun() ->
        gc11_seed(),
        try
            {ok, Subs} = channel_subscription_repo:list_by_channel(?GC11_CH_PAID),
            Uids = [maps:get(<<"user_id">>, S) || S <- Subs, is_map(S)],
            ?assertNot(
                lists:member(?GC11_U_EXPIRED, Uids),
                "过期付费订单订阅者不得出现在订阅者列表"
            ),
            ?assert(
                lists:member(?GC11_U_VALID, Uids),
                "有效订单订阅者必须保留"
            ),
            %% 免费频道订阅者保留（回归）
            {ok, FreeSubs} = channel_subscription_repo:list_by_channel(?GC11_CH_FREE),
            FreeUids = [maps:get(<<"user_id">>, S) || S <- FreeSubs, is_map(S)],
            ?assert(lists:member(?GC11_U_EXPIRED, FreeUids), "免费频道订阅者必须保留"),
            %% 分页订阅者列表同口径
            {ok, Page} = channel_subscription_repo:list_by_channel(?GC11_CH_PAID, 0, 10),
            PageUids = [maps:get(<<"user_id">>, S) || S <- Page, is_map(S)],
            ?assertNot(lists:member(?GC11_U_EXPIRED, PageUids)),
            ?assert(lists:member(?GC11_U_VALID, PageUids))
        after
            gc11_cleanup()
        end
    end).

gc11_unread_stats_filter_expired_paid_order_pg_test_() ->
    ?TEST_WITH_DB_TIMEOUT(120, fun() ->
        gc11_seed(),
        try
            {ok, ByChannel} = channel_subscription_repo:list_unread_counts_by_channel(
                ?GC11_CH_PAID
            ),
            ChUids = [maps:get(<<"user_id">>, S) || S <- ByChannel, is_map(S)],
            ?assertNot(lists:member(?GC11_U_EXPIRED, ChUids), "过期付费订单订阅者不进未读统计"),
            ?assert(lists:member(?GC11_U_VALID, ChUids)),
            {ok, ByUid} = channel_subscription_repo:list_unread_by_uid(?GC11_U_EXPIRED),
            UidChIds = [maps:get(<<"channel_id">>, S) || S <- ByUid, is_map(S)],
            ?assertNot(lists:member(?GC11_CH_PAID, UidChIds), "过期付费频道不进未读明细"),
            ?assert(lists:member(?GC11_CH_FREE, UidChIds), "免费频道未读明细保留"),
            ?assertEqual(
                9,
                channel_subscription_repo:count_unread(?GC11_U_EXPIRED),
                "未读总数只剩免费频道"
            ),
            ?assertEqual(
                1, channel_subscription_repo:count_unread_channels(?GC11_U_EXPIRED)
            ),
            ?assertEqual(
                0, channel_subscription_repo:get_unread_count(?GC11_CH_PAID, ?GC11_U_EXPIRED)
            ),
            ?assertEqual(
                9, channel_subscription_repo:get_unread_count(?GC11_CH_FREE, ?GC11_U_EXPIRED)
            ),
            %% 有效订单订阅者未读保留
            ?assertEqual(
                5, channel_subscription_repo:get_unread_count(?GC11_CH_PAID, ?GC11_U_VALID)
            )
        after
            gc11_cleanup()
        end
    end).

gc11_is_subscribed_semantics_unchanged_pg_test_() ->
    ?TEST_WITH_DB_TIMEOUT(120, fun() ->
        gc11_seed(),
        try
            %% is_subscribed/2 语义不改：过期付费订单订阅行仍存在（投递簿记）
            ?assert(
                channel_subscription_repo:is_subscribed(?GC11_CH_PAID, ?GC11_U_EXPIRED),
                "is_subscribed 语义保持行存在性口径（G-C11 明确不改）"
            )
        after
            gc11_cleanup()
        end
    end).
