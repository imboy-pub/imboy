-module(attachment_repo_tests).
-include_lib("eunit/include/eunit.hrl").
-include("eunit_setup.hrl").

%%%===================================================================
%%% @doc
%%% attachment_repo 模块的 EUnit 测试
%%%
%%% 目标：验证附件数据访问层功能
%%% 覆盖：附件查询、创建
%%%===================================================================

%% ===================================================================
%% tablename/0 测试
%% ===================================================================

tablename_returns_correct_table_test_() ->
    ?WITH_MECK(
        elib_pg_sql,
        [
            {'public_tablename', 1, fun(_Table) -> <<"public.attachment">> end}
        ],
        fun() ->
            Result = attachment_repo:tablename(),
            ?assertEqual(<<"public.attachment">>, Result)
        end
    ).

%% ===================================================================
%% save/4 测试
%% ===================================================================

save_with_empty_attachments_test_() ->
    ?TEST_SIMPLE(fun() ->
        Conn = mock_conn,
        CreatedAt = 1234567890,
        Uid = 12345,
        Attachments = [],

        Result = attachment_repo:save(Conn, CreatedAt, Uid, Attachments),
        ?assertEqual(ok, Result)
    end).

save_with_single_attachment_test_() ->
    ?WITH_MECKS(
        [
            {elib_pg, [
                {'execute', 3, fun(_Conn, _Sql, _Params) -> {ok, 1} end}
            ]},
            {elib_tsid, [
                {'generate', 1, fun(_Table) -> 123456789 end}
            ]},
            {elib_pg_sql, [
                {'insert', 2, fun(_Tb, _Data) -> {<<"INSERT INTO t VALUES($1)">>, [1]} end}
            ]}
        ],
        fun() ->
            Conn = mock_conn,
            CreatedAt = 1234567890,
            Uid = 12345,
            Attachments = [
                #{
                    <<"md5">> => <<"abc123">>,
                    <<"mime_type">> => <<"image/jpeg">>,
                    <<"name">> => <<"photo.jpg">>,
                    <<"path">> => <<"/uploads/photo.jpg">>,
                    <<"url">> => <<"https://example.com/photo.jpg">>,
                    <<"size">> => 102400
                }
            ],

            Result = attachment_repo:save(Conn, CreatedAt, Uid, Attachments),
            ?assertEqual(ok, Result)
        end
    ).

save_with_multiple_attachments_test_() ->
    ?WITH_MECKS(
        [
            {elib_pg, [
                {'execute', 3, fun(_Conn, _Sql, _Params) -> {ok, 1} end}
            ]},
            {elib_tsid, [
                {'generate', 1, fun(_Table) -> 123456789 end}
            ]},
            {elib_pg_sql, [
                {'insert', 2, fun(_Tb, _Data) -> {<<"INSERT INTO t VALUES($1)">>, [1]} end}
            ]}
        ],
        fun() ->
            Conn = mock_conn,
            CreatedAt = 1234567890,
            Uid = 12345,
            Attachments = [
                #{
                    <<"md5">> => <<"abc123">>,
                    <<"mime_type">> => <<"image/jpeg">>,
                    <<"name">> => <<"photo1.jpg">>,
                    <<"path">> => <<"/uploads/photo1.jpg">>,
                    <<"url">> => <<"https://example.com/photo1.jpg">>,
                    <<"size">> => 102400
                },
                #{
                    <<"md5">> => <<"def456">>,
                    <<"mime_type">> => <<"image/png">>,
                    <<"name">> => <<"photo2.png">>,
                    <<"path">> => <<"/uploads/photo2.png">>,
                    <<"url">> => <<"https://example.com/photo2.png">>,
                    <<"size">> => 51200
                }
            ],

            Result = attachment_repo:save(Conn, CreatedAt, Uid, Attachments),
            ?assertEqual(ok, Result)
        end
    ).

save_with_image_mime_type_test_() ->
    ?WITH_MECKS(
        [
            {elib_pg, [
                {'execute', 3, fun(_Conn, _Sql, _Params) -> {ok, 1} end}
            ]},
            {elib_tsid, [
                {'generate', 1, fun(_Table) -> 123456789 end}
            ]},
            {elib_pg_sql, [
                {'insert', 2, fun(_Tb, _Data) -> {<<"INSERT INTO t VALUES($1)">>, [1]} end}
            ]}
        ],
        fun() ->
            Conn = mock_conn,
            CreatedAt = 1234567890,
            Uid = 12345,
            Attachments = [
                #{
                    <<"md5">> => <<"abc123">>,
                    <<"mime_type">> => <<"image/jpeg">>,
                    <<"name">> => <<"photo.jpg">>,
                    <<"path">> => <<"/uploads/photo.jpg">>,
                    <<"url">> => <<"https://example.com/photo.jpg">>,
                    <<"size">> => 102400
                }
            ],

            Result = attachment_repo:save(Conn, CreatedAt, Uid, Attachments),
            ?assertEqual(ok, Result)
        end
    ).

save_with_non_image_mime_type_test_() ->
    ?WITH_MECKS(
        [
            {elib_pg, [
                {'execute', 3, fun(_Conn, _Sql, _Params) -> {ok, 1} end}
            ]},
            {elib_tsid, [
                {'generate', 1, fun(_Table) -> 123456789 end}
            ]},
            {elib_pg_sql, [
                {'insert', 2, fun(_Tb, _Data) -> {<<"INSERT INTO t VALUES($1)">>, [1]} end}
            ]}
        ],
        fun() ->
            Conn = mock_conn,
            CreatedAt = 1234567890,
            Uid = 12345,
            Attachments = [
                #{
                    <<"md5">> => <<"xyz789">>,
                    <<"mime_type">> => <<"application/pdf">>,
                    <<"name">> => <<"document.pdf">>,
                    <<"path">> => <<"/uploads/document.pdf">>,
                    <<"url">> => <<"https://example.com/document.pdf">>,
                    <<"size">> => 204800
                }
            ],

            Result = attachment_repo:save(Conn, CreatedAt, Uid, Attachments),
            ?assertEqual(ok, Result)
        end
    ).

%% ===================================================================
%% update_status/2
%% ===================================================================

update_status_disable_test_() ->
    ?WITH_MECKS(
        [
            {elib_pg_sql, [{'public_tablename', 1, fun(_) -> <<"public.attachment">> end}]},
            {elib_pg, [
                {'with_physical_guard_retry_tx', 1, fun(F) -> F(self()) end},
                {'update', 5, fun(_C, _Tb, _D, _W, _P) -> {ok, 1} end}
            ]},
            {elib_dt, [{'now', 0, fun() -> 1748430000 end}]}
        ],
        fun() ->
            ?assertEqual(ok, attachment_repo:update_status(123, 0))
        end
    ).

update_status_soft_delete_test_() ->
    ?WITH_MECKS(
        [
            {elib_pg_sql, [{'public_tablename', 1, fun(_) -> <<"public.attachment">> end}]},
            {elib_pg, [
                {'with_physical_guard_retry_tx', 1, fun(F) -> F(self()) end},
                {'update', 5, fun(_C, _Tb, _D, _W, _P) -> {ok, 1} end}
            ]},
            {elib_dt, [{'now', 0, fun() -> 1748430000 end}]}
        ],
        fun() ->
            ?assertEqual(ok, attachment_repo:update_status(456, -1))
        end
    ).

update_status_db_error_test_() ->
    ?WITH_MECKS(
        [
            {elib_pg_sql, [{'public_tablename', 1, fun(_) -> <<"public.attachment">> end}]},
            {elib_pg, [
                {'with_physical_guard_retry_tx', 1, fun(F) -> F(self()) end},
                {'update', 5, fun(_C, _Tb, _D, _W, _P) -> {error, db_error} end}
            ]},
            {elib_dt, [{'now', 0, fun() -> 1748430000 end}]}
        ],
        fun() ->
            ?assertEqual({error, db_error}, attachment_repo:update_status(789, 0))
        end
    ).

%% ===================================================================
%% orphan_stats/1
%% ===================================================================

orphan_stats_returns_map_test_() ->
    ?WITH_MECKS(
        [
            {elib_pg_sql, [{'public_tablename', 1, fun(_) -> <<"public.attachment">> end}]},
            {elib_pg, [
                {'one', 2, fun(_Sql, [_AgeDays]) ->
                    {ok, #{<<"count">> => 5, <<"total_size">> => 1024000}}
                end}
            ]}
        ],
        fun() ->
            {ok, Stats} = attachment_repo:orphan_stats(#{age_days => 30}),
            ?assertEqual(5, maps:get(<<"count">>, Stats)),
            ?assertEqual(1024000, maps:get(<<"total_size">>, Stats))
        end
    ).

%% ===================================================================
%% orphan_list_for_delete/1
%% ===================================================================

orphan_list_for_delete_returns_rows_test_() ->
    ?WITH_MECKS(
        [
            {elib_pg_sql, [{'public_tablename', 1, fun(_) -> <<"public.attachment">> end}]},
            {elib_pg, [
                {'query', 2, fun(_Sql, [_AgeDays]) ->
                    {ok, [
                        #{<<"id">> => 1, <<"path">> => <<"file_1/a.jpg">>},
                        #{<<"id">> => 2, <<"path">> => <<"file_2/b.png">>}
                    ]}
                end}
            ]}
        ],
        fun() ->
            {ok, Rows} = attachment_repo:orphan_list_for_delete(#{age_days => 7}),
            ?assertEqual(2, length(Rows))
        end
    ).

%% ===================================================================
%% hard_delete_by_ids/1
%% ===================================================================

hard_delete_by_ids_empty_noop_test_() ->
    ?TEST_SIMPLE(fun() ->
        ?assertEqual(ok, attachment_repo:hard_delete_by_ids([]))
    end).

hard_delete_by_ids_success_test_() ->
    ?WITH_MECKS(
        [
            {elib_pg_sql, [{'public_tablename', 1, fun(_) -> <<"public.attachment">> end}]},
            {elib_pg, [{'execute', 2, fun(_Sql, _Params) -> {ok, 2} end}]}
        ],
        fun() ->
            ?assertEqual(ok, attachment_repo:hard_delete_by_ids([1, 2]))
        end
    ).

%% ===================================================================
%% authorize_group_access/2
%% ===================================================================

authorize_group_access_uses_anchor_generation_statement_test_() ->
    ?WITH_MECKS(
        [
            {elib_pg_sql, [
                {'public_tablename', 1, fun(<<"attachment">>) -> <<"public.attachment">> end}
            ]},
            {elib_pg, [
                {'one', 2, fun(Sql, [<<"u1/g66/a.png">>, 7]) ->
                    ?assertNotEqual(
                        nomatch,
                        binary:match(Sql, <<"history_window.start_seq <= a.anchor_conv_seq">>)
                    ),
                    ?assertNotEqual(
                        nomatch, binary:match(Sql, <<"a.anchor_conv_seq IS NOT NULL">>)
                    ),
                    ?assertNotEqual(nomatch, binary:match(Sql, <<"gmg.end_seq IS NULL">>)),
                    ?assertNotEqual(nomatch, binary:match(Sql, <<"gm.status = 1">>)),
                    ?assertNotEqual(nomatch, binary:match(Sql, <<"grp.status = 1">>)),
                    {ok, #{
                        <<"allowed">> => true,
                        <<"group_id">> => 66,
                        <<"journal_epoch">> => 0,
                        <<"journal_member_version">> => 1
                    }}
                end}
            ]}
        ],
        fun() ->
            ?assert(attachment_repo:authorize_group_access(<<"u1/g66/a.png">>, 7))
        end
    ).

authorize_group_file_uses_explicit_active_resource_link_test_() ->
    ?WITH_MECKS(
        [
            {elib_pg_sql, [
                {'public_tablename', 1, fun(_) -> <<"public.attachment">> end}
            ]},
            {elib_pg, [
                {'one', 2, fun(Sql, [<<"file_abc/a.png">>, 7]) ->
                    ?assertNotEqual(nomatch, binary:match(Sql, <<"a.group_file_id IS NOT NULL">>)),
                    ?assertNotEqual(nomatch, binary:match(Sql, <<"gf.id = a.group_file_id">>)),
                    ?assertNotEqual(nomatch, binary:match(Sql, <<"gf.group_id = gmg.group_id">>)),
                    ?assertNotEqual(nomatch, binary:match(Sql, <<"gf.status = 1">>)),
                    {ok, #{
                        <<"allowed">> => true,
                        <<"group_id">> => 66,
                        <<"journal_epoch">> => 0,
                        <<"journal_member_version">> => 1
                    }}
                end}
            ]}
        ],
        fun() ->
            ?assert(attachment_repo:authorize_group_access(<<"file_abc/a.png">>, 7))
        end
    ).

authorize_group_access_fails_closed_test_() ->
    ?WITH_MECKS(
        [
            {elib_pg_sql, [
                {'public_tablename', 1, fun(_) -> <<"public.attachment">> end}
            ]},
            {elib_pg, [{'one', 2, fun(_, _) -> {error, connection_lost} end}]}
        ],
        fun() ->
            ?assertNot(attachment_repo:authorize_group_access(<<"u1/g66/a.png">>, 7))
        end
    ).

channel_scope_query_failure_denies_test_() ->
    ?WITH_MECK(
        elib_pg,
        [{'one', 2, fun(_, [9, 7]) -> {error, unavailable} end}],
        fun() ->
            ?assertNot(attachment_repo:authorize_channel_scope(0, 7)),
            ?assertNot(attachment_repo:authorize_channel_scope(9, 0)),
            ?assertNot(attachment_repo:authorize_channel_scope(<<"9">>, 7)),
            ?assertEqual(0, meck:num_calls(elib_pg, one, 2)),
            ?assertNot(attachment_repo:authorize_channel_scope(9, 7))
        end
    ).

attachment_write_error_aborts_transaction_test_() ->
    ?WITH_MECKS(
        [
            {elib_pg, [{'execute', 3, fun(_, _, _) -> {error, write_failed} end}]},
            {elib_tsid, [{'generate', 1, fun(_) -> 123 end}]}
        ],
        fun() ->
            Attach = #{
                <<"mime_type">> => <<"text/plain">>,
                <<"name">> => <<"a.txt">>,
                <<"path">> => <<"u1/a.txt">>,
                <<"url">> => <<"u1/a.txt">>,
                <<"size">> => 1
            },
            ?assertThrow(
                {abort_tx, {attachment_save_failed, write_failed}},
                attachment_repo:save(fake_conn, 1700000000, 1, [Attach])
            )
        end
    ).

moment_binding_requires_explicit_owner_test_() ->
    ?WITH_MECKS(
        [
            {elib_pg_sql, [{'public_tablename', 1, fun(_) -> <<"public.attachment">> end}]},
            {elib_pg, [
                {'query', 3, fun(owned_conn, Sql, [<<"other/path">>]) ->
                    ?assertNotEqual(nomatch, binary:match(Sql, <<"pg_advisory_xact_lock">>)),
                    ?assertNotEqual(nomatch, binary:match(Sql, <<"FOR UPDATE">>)),
                    {ok, [#{<<"lifecycle_state">> => <<"live">>}]}
                end},
                {'execute', 3, fun(owned_conn, Sql, Params) ->
                    ?assertNotEqual(nomatch, binary:match(Sql, <<"creator_user_id = $4">>)),
                    ?assertEqual(
                        [<<"7001">>, lists:nth(2, Params), [<<"other/path">>], 1001], Params
                    ),
                    {ok, 1}
                end}
            ]}
        ],
        fun() ->
            ?assertEqual(
                ok,
                attachment_repo:bind_moment_scope_ref(owned_conn, 1001, [<<"other/path">>], 7001)
            )
        end
    ).

moment_binding_rejects_tombstone_before_write_test_() ->
    ?WITH_MECKS(
        [
            {elib_pg, [
                {'query', 3, fun(owned_conn, _, [<<"deleted/path">>]) ->
                    {ok, [#{<<"lifecycle_state">> => <<"delete_intent">>}]}
                end},
                {'execute', 3, fun(_, _, _) -> error(should_not_bind_tombstone) end}
            ]}
        ],
        fun() ->
            ?assertThrow(
                {abort_tx, {reference_bind, <<"deleted/path">>, tombstone}},
                attachment_repo:bind_moment_scope_ref(owned_conn, 1001, [<<"deleted/path">>], 7001)
            ),
            ?assertEqual(0, meck:num_calls(elib_pg, execute, 3))
        end
    ).

moment_binding_rejects_invalid_owner_test() ->
    ?assertEqual(
        {error, invalid_user},
        attachment_repo:bind_moment_scope_ref(owned_conn, 0, [<<"path">>], 7001)
    ),
    ?assertEqual(
        {error, invalid_user},
        attachment_repo:bind_moment_scope_ref(owned_conn, <<"1001">>, [], 7001)
    ).
