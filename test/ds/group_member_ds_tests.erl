-module(group_member_ds_tests).
-include_lib("eunit/include/eunit.hrl").
-include("eunit_setup.hrl").

join_rejects_removed_inviter_before_membership_write_test_() ->
    ?WITH_MECKS(
        [
            {group_member_repo, [
                {lock_inviter_tx, 3, fun(conn, 101, 7) -> {ok, []} end}
            ]}
        ],
        fun() ->
            ?assertThrow(
                {abort_tx, invalid_group_invitation},
                group_member_ds:join_group(
                    conn,
                    <<"scan_qr_code">>,
                    8,
                    101,
                    #{invite_issuer => 7}
                )
            )
        end
    ).

join_rechecks_public_policy_in_transaction_test_() ->
    ?WITH_MECKS(
        [
            {group_member_repo, [
                {lock_public_join_policy_tx, 2, fun(conn, 101) -> {ok, []} end}
            ]}
        ],
        fun() ->
            ?assertThrow(
                {abort_tx, invalid_group_invitation},
                group_member_ds:join_group(
                    conn,
                    <<"public">>,
                    8,
                    101,
                    #{public_self_join => true}
                )
            )
        end
    ).

join_authorization_database_error_fails_closed_test_() ->
    ?WITH_MECKS(
        [
            {group_member_repo, [
                {lock_inviter_tx, 3, fun(conn, 101, 7) -> {error, unavailable} end}
            ]}
        ],
        fun() ->
            ?assertThrow(
                {abort_tx, invalid_group_invitation},
                group_member_ds:join_group(
                    conn,
                    <<"scan_qr_code">>,
                    8,
                    101,
                    #{invite_issuer => 7}
                )
            )
        end
    ).

list_member_all_success_test_() ->
    ?WITH_MECKS(
        [
            {group_member_repo, [
                {'tablename', 0, fun() ->
                    <<"group_member">>
                end}
            ]},
            {user_repo, [
                {'tablename', 0, fun() ->
                    <<"user">>
                end}
            ]},
            {elib_pg, [
                {'query', 2, fun(Sql, [1, 50000]) ->
                    ?assertNotEqual(nomatch, binary:match(Sql, <<"gm.status = 1">>)),
                    {ok, [#{<<"nickname">> => <<"user-1">>, <<"user_id">> => 100}]}
                end}
            ]}
        ],
        fun() ->
            ?assertEqual(
                {ok, [#{<<"nickname">> => <<"user-1">>, <<"user_id">> => 100}]},
                group_member_ds:list_member(1, [])
            )
        end
    ).

list_member_filtered_uses_offset_placeholders_test_() ->
    ?WITH_MECKS(
        [
            {group_member_repo, [
                {'tablename', 0, fun() ->
                    <<"group_member">>
                end}
            ]},
            {user_repo, [
                {'tablename', 0, fun() ->
                    <<"user">>
                end}
            ]},
            {elib_pg, [
                {'query', 2, fun(Sql, [1, 100, 200]) ->
                    SqlBin = iolist_to_binary(Sql),
                    Active = msg_journal_c2g_cutover_repo:active_member_sql(
                        <<"gm.group_id">>, <<"gm.user_id">>
                    ),
                    case
                        binary:match(
                            SqlBin,
                            <<"gm.group_id = $1 AND gm.status = 1 AND ", Active/binary,
                                " AND gm.user_id IN ($2,$3)">>
                        )
                    of
                        nomatch -> erlang:error({unexpected_sql, SqlBin});
                        {_, _} -> ok
                    end,
                    {ok, []}
                end}
            ]}
        ],
        fun() ->
            ?assertEqual({ok, []}, group_member_ds:list_member(1, [100, 200]))
        end
    ).

join_group_success_test_() ->
    ?WITH_MECKS(
        [
            {group_member_repo, [
                {'tablename', 0, fun() ->
                    <<"group_member">>
                end},
                {'upsert_active', 5, fun(_Conn, 1, 100, 1, <<"invite">>) ->
                    {ok, true}
                end}
            ]},
            {elib_dt, [
                {'now', 0, fun() ->
                    <<"2026-03-16T00:00:00Z">>
                end}
            ]},
            {elib_str, [
                {'trunc', 2, fun(Value, 100) ->
                    Value
                end}
            ]},
            {elib_pg, [
                {'after_commit', 3, fun(_Conn, {group_members, 1}, Action) ->
                    put(gm_commit_action, Action),
                    ok
                end},
                %% T5：join_group 前置 workspace 子集校验的 scope 查询——
                %% 返回空行（个人群/无 workspace 归属）→ 校验放行，
                %% 保持本测试"普通群入群成功"的原有语义。
                %% （meck 同名 expect 后注册会覆盖前者，多分支须合并为
                %%  单个多子句 fun）
                {'query', 3, fun
                    %% discussion 访问锁（791b8817）：无 discussion 绑定语义 → 放行
                    (_Conn, <<"LOCK TABLE public.channel", _/binary>>, []) ->
                        {ok, []};
                    %% Capacity check: row lock then authoritative active membership count.
                    (_Conn, <<"SELECT member_max FROM ", _/binary>>, [1]) ->
                        {ok, [#{<<"member_max">> => 100}]};
                    (_Conn, <<"SELECT COUNT(*) AS active_count", _/binary>>, [1, 100]) ->
                        {ok, [#{<<"active_count">> => 99, <<"self_count">> => 0}]};
                    %% join 成员校验（allowed 谓词）→ 放行
                    (_Conn, Sql, [1, 100]) ->
                        Predicate = micro_community_access_repo:predicate_sql(
                            <<"request.gid">>, <<"request.uid">>
                        ),
                        ?assertEqual(
                            <<"SELECT (", Predicate/binary,
                                ") AS allowed FROM (SELECT $1::bigint AS gid, $2::bigint AS uid) request">>,
                            Sql
                        ),
                        {ok, [#{<<"allowed">> => true}]};
                    (_Conn, <<"SELECT id FROM public.channel", _/binary>>, _) ->
                        {ok, []};
                    (_Conn, <<"SELECT discussion_group_id FROM public.channel", _/binary>>, _) ->
                        {ok, []};
                    (_Conn, <<"SELECT id FROM public.\"group\"", _/binary>>, _) ->
                        {ok, []};
                    (_Conn, <<"INSERT INTO public.msg_store_seq", _/binary>>, _) ->
                        {ok, []};
                    (_Conn, <<"SELECT workspace_id FROM \"group\"", _/binary>>, _) ->
                        {ok, []};
                    (_Conn, _Sql, [1]) ->
                        {ok, [#{<<"member_count">> => 100}]}
                end},
                {'update', 5, fun(_Conn, <<"group">>, Data, <<"id = $1">>, [1]) ->
                    ?assertEqual(100, maps:get(member_count, Data)),
                    {ok, 1}
                end},
                %% E2EE-2026-012：join 事务内 open 世代（msg_store_seq 无自增锁）
                {'execute', 3, fun(_Conn, <<"WITH lock_row AS ", _/binary>>, _) ->
                    {ok, 1}
                end}
            ]},
            {group_repo, [
                {'tablename', 0, fun() ->
                    <<"group">>
                end}
            ]},
            {group_ds, [
                {'join', 2, fun(100, 1) ->
                    ok
                end}
            ]}
        ],
        fun() ->
            ?assertEqual(
                {ok, 100}, group_member_ds:join_group(self(), <<"invite">>, 100, 1, #{role => 1})
            ),
            ?assertEqual(0, meck:num_calls(group_ds, join, 2)),
            Action = erase(gm_commit_action),
            ok = Action(),
            ?assertEqual(1, meck:num_calls(group_ds, join, 2))
        end
    ).

join_group_already_member_returns_zero_test_() ->
    ?WITH_MECKS(
        [
            {config_ds, [
                {'get', 2, fun
                    (<<"product_profile">>, Default) -> Default;
                    (<<"capabilities">>, Default) -> Default;
                    (<<"features">>, Default) -> Default
                end}
            ]},
            {group_member_repo, [
                {'tablename', 0, fun() ->
                    <<"group_member">>
                end},
                {'upsert_active', 5, fun(_Conn, 1, 100, 1, <<"invite">>) ->
                    {ok, false}
                end}
            ]},
            %% T5：前置 workspace 子集校验的 scope 查询（个人群 → 空行放行）
            {elib_pg, [
                {'query', 3, fun
                    %% discussion 访问锁（791b8817）：无 discussion 绑定语义 → 放行
                    (_Conn, <<"LOCK TABLE public.channel", _/binary>>, []) ->
                        {ok, []};
                    %% Capacity check: row lock then authoritative active membership count.
                    (_Conn, <<"SELECT member_max FROM ", _/binary>>, [1]) ->
                        {ok, [#{<<"member_max">> => 100}]};
                    (_Conn, <<"SELECT COUNT(*) AS active_count", _/binary>>, [1, 100]) ->
                        {ok, [#{<<"active_count">> => 100, <<"self_count">> => 1}]};
                    %% join 成员校验（allowed 谓词）→ 放行
                    (_Conn, Sql, [1, 100]) ->
                        Predicate = micro_community_access_repo:predicate_sql(
                            <<"request.gid">>, <<"request.uid">>
                        ),
                        ?assertEqual(
                            <<"SELECT (", Predicate/binary,
                                ") AS allowed FROM (SELECT $1::bigint AS gid, $2::bigint AS uid) request">>,
                            Sql
                        ),
                        {ok, [#{<<"allowed">> => true}]};
                    (_Conn, <<"SELECT id FROM public.channel", _/binary>>, _) ->
                        {ok, []};
                    (_Conn, <<"SELECT discussion_group_id FROM public.channel", _/binary>>, _) ->
                        {ok, []};
                    (_Conn, <<"SELECT id FROM public.\"group\"", _/binary>>, _) ->
                        {ok, []};
                    (_Conn, <<"INSERT INTO public.msg_store_seq", _/binary>>, _) ->
                        {ok, []};
                    (_Conn, <<"SELECT workspace_id FROM \"group\"", _/binary>>, _) ->
                        {ok, []}
                end}
            ]},
            {group_repo, [
                {'tablename', 0, fun() -> <<"group">> end}
            ]}
        ],
        fun() ->
            ?assertEqual({ok, 0}, group_member_ds:join_group(self(), <<"invite">>, 100, 1, #{}))
        end
    ).

leave_success_test_() ->
    ?WITH_MECKS(
        [
            {group_member_repo, [
                {'tablename', 0, fun() ->
                    <<"group_member">>
                end},
                {'find_tx', 4, fun(_Conn, 1, 100, <<"*">>) ->
                    {ok, #{
                        <<"id">> => 1, <<"group_id">> => 1, <<"user_id">> => 100, <<"role">> => 2
                    }}
                end}
            ]},
            {elib_dt, [
                {'now', 0, fun() ->
                    <<"2026-03-16T00:00:00Z">>
                end}
            ]},
            {elib_pg, [
                %% E2EE-2026-012：leave 事务内 close 世代（首子句）；
                %% 原成员 DELETE 为第二子句
                {'execute', 3, fun
                    (_Conn, <<"WITH lock_row AS ", _/binary>>, _) ->
                        {ok, 1};
                    (_Conn, _Sql, [1]) ->
                        {ok, 1}
                end},
                {'query', 3, fun
                    %% discussion 访问锁（791b8817）：无 discussion 绑定语义 → 放行
                    (_Conn, <<"LOCK TABLE public.channel", _/binary>>, []) ->
                        {ok, []};
                    %% Capacity check: existing active member is idempotent even at capacity.
                    (_Conn, <<"SELECT member_max FROM ", _/binary>>, [1]) ->
                        {ok, [#{<<"member_max">> => 100}]};
                    (_Conn, <<"SELECT COUNT(*) AS active_count", _/binary>>, [1, 100]) ->
                        {ok, [#{<<"active_count">> => 100, <<"self_count">> => 1}]};
                    %% join 成员校验（allowed 谓词）→ 放行
                    (_Conn, Sql, [1, 100]) ->
                        Predicate = micro_community_access_repo:predicate_sql(
                            <<"request.gid">>, <<"request.uid">>
                        ),
                        ?assertEqual(
                            <<"SELECT (", Predicate/binary,
                                ") AS allowed FROM (SELECT $1::bigint AS gid, $2::bigint AS uid) request">>,
                            Sql
                        ),
                        {ok, [#{<<"allowed">> => true}]};
                    (_Conn, <<"SELECT id FROM public.channel", _/binary>>, _) ->
                        {ok, []};
                    (_Conn, <<"SELECT discussion_group_id FROM public.channel", _/binary>>, _) ->
                        {ok, []};
                    (_Conn, <<"SELECT id FROM public.\"group\"", _/binary>>, _) ->
                        {ok, []};
                    (_Conn, <<"INSERT INTO public.msg_store_seq", _/binary>>, _) ->
                        {ok, []};
                    (_Conn, _Sql, [1]) ->
                        {ok, [#{<<"member_count">> => 200}]}
                end},
                {'update', 5, fun(_Conn, <<"group">>, Data, <<"id = $1">>, [1]) ->
                    ?assertEqual(200, maps:get(member_count, Data)),
                    {ok, 1}
                end}
            ]},
            {group_repo, [
                {'tablename', 0, fun() ->
                    <<"group">>
                end}
            ]},
            {jsone_encode, [
                {'encode', 2, fun(_Data, [native_utf8]) ->
                    {ok, <<"{}">>}
                end}
            ]},
            {group_log_repo, [
                {'add', 2, fun(_Conn, LogData) ->
                    ?assertEqual(200, maps:get(type, LogData)),
                    {ok, 1, #{}}
                end}
            ]}
        ],
        fun() ->
            {ok, 200, GM} = group_member_ds:leave(self(), 100, 1, 100),
            ?assertEqual(100, maps:get(<<"user_id">>, GM))
        end
    ).

%% Q05/F07：成员行不存在时返回 {ok, absent}，供 logic 层区分"真实删除"
%% 与"重复请求"，避免重复 publish group_member_leave 通知。
leave_absent_member_returns_absent_test_() ->
    ?WITH_MECKS(
        [
            {elib_pg, [
                {'query', 3, fun(_Conn, Sql, Params) ->
                    personal_access_query(Sql, Params)
                end}
            ]},
            {group_member_repo, [
                {'tablename', 0, fun() ->
                    <<"group_member">>
                end},
                {'find_tx', 4, fun(_Conn, 1, 100, <<"*">>) ->
                    ?assertEqual(group_locked, get(t_access_lock)),
                    {ok, #{}}
                end}
            ]}
        ],
        fun() ->
            erase(t_access_lock),
            ?assertEqual({ok, absent}, group_member_ds:leave(self(), 100, 1, 100)),
            ?assertEqual(group_locked, erase(t_access_lock)),
            ?assertEqual(3, meck:num_calls(elib_pg, query, '_')),
            ?assertEqual(0, meck:num_calls(elib_pg, execute, '_'))
        end
    ).

alias_success_test_() ->
    ?WITH_MECKS(
        [
            {workspace_guard, [
                {'write_tx', 2, fun({group, 1}, Write) -> Write(self()) end}
            ]},
            {micro_community_access_repo, [
                {'lock_group_tx', 2, fun(_Conn, 1) -> ok end}
            ]},
            {msg_journal_c2g_cutover_repo, [
                {'ensure_pg_owner_tx', 2, fun(_Conn, 1) -> ok end}
            ]},
            {group_member_repo, [
                {'tablename', 0, fun() ->
                    <<"group_member">>
                end}
            ]},
            {elib_dt, [
                {'now', 0, fun() ->
                    <<"2026-03-16T00:00:00Z">>
                end}
            ]},
            {elib_pg, [
                {'update', 5, fun(
                    _Conn,
                    <<"group_member">>,
                    Data,
                    <<"group_id = $1 AND user_id = $2 AND status = 1">>,
                    [1, 100]
                ) ->
                    ?assertEqual(<<"alias">>, maps:get(alias, Data)),
                    {ok, 1}
                end}
            ]}
        ],
        fun() ->
            ?assertEqual(ok, group_member_ds:alias(100, 1, <<"alias">>, <<"desc">>))
        end
    ).

get_member_info_not_found_test_() ->
    ?WITH_MECK(
        group_member_repo,
        [
            {'find_result', 3, fun(1, 100, <<"*">>) ->
                {ok, #{}}
            end}
        ],
        fun() ->
            ?assertEqual({error, not_found}, group_member_ds:get_member_info(1, 100, <<"*">>))
        end
    ).

current_roster_uses_projected_tenure_test_() ->
    {timeout, 30, fun() ->
        Current = #{
            <<"user_id">> => 42,
            <<"journal_member_epoch">> => <<"7">>,
            <<"journal_member_version">> => <<"3">>
        },
        NoCutover = #{
            <<"user_id">> => 43,
            <<"journal_member_epoch">> => null,
            <<"journal_member_version">> => <<"1">>
        },
        pure_mock_fixture:run(fun() ->
            pure_mock_fixture:with_mocks(
                [
                    {elib_pg, [
                        {page_with_total, 6, fun(
                            Table, Fields, #{<<"m.group_id">> := Group}, <<"m.id desc">>, 2, 20
                        ) ->
                            ?assertNotEqual(
                                nomatch,
                                binary:match(
                                    Table,
                                    <<"gm.status=1 AND public.fn_msg_journal_c2g_current_member(gm.group_id,gm.user_id)">>
                                )
                            ),
                            ?assertNotEqual(
                                nomatch,
                                binary:match(
                                    Table,
                                    <<"LEFT JOIN public.msg_journal_c2g_cutover gc ON gc.group_id=m.group_id">>
                                )
                            ),
                            ?assertNotEqual(
                                nomatch,
                                binary:match(
                                    Fields, <<"gc.cutover_epoch::text AS journal_member_epoch">>
                                )
                            ),
                            ?assertNotEqual(
                                nomatch,
                                binary:match(
                                    Fields,
                                    <<"COALESCE((SELECT MAX(r.member_version) ",
                                        "FROM public.msg_journal_c2g_member_rejoin r WHERE r.group_id=m.group_id ",
                                        "AND r.cutover_epoch=gc.cutover_epoch AND r.user_id=m.user_id),1)::text AS journal_member_version">>
                                )
                            ),
                            case Group of
                                1 -> {ok, #{total => 21, list => [Current]}};
                                2 -> {ok, #{total => 21, list => [NoCutover]}};
                                3 -> {error, unavailable}
                            end
                        end}
                    ]}
                ],
                fun() ->
                    ?assertEqual(
                        {ok, #{total => 21, list => [Current]}},
                        group_member_ds:page_with_user_info(1, 2, 20)
                    ),
                    ?assertEqual(
                        {ok, #{total => 21, list => [#{<<"user_id">> => 43}]}},
                        group_member_ds:page_with_user_info(2, 2, 20)
                    ),
                    ?assertEqual(
                        {error, unavailable}, group_member_ds:page_with_user_info(3, 2, 20)
                    )
                end
            )
        end)
    end}.

get_member_info_preserves_storage_error_test_() ->
    {timeout, 30, fun() ->
        pure_mock_fixture:run(fun() ->
            pure_mock_fixture:with_mocks(
                [{elib_pg, [{one, 2, fun(_Sql, [1, 100]) -> {error, connection_unavailable} end}]}],
                fun() ->
                    ?assertEqual(
                        {error, connection_unavailable},
                        group_member_ds:get_member_info(1, 100, <<"gm.id, gm.mute_until">>)
                    )
                end
            )
        end)
    end}.

check_admin_true_test_() ->
    ?WITH_MECK(
        group_member_repo,
        [
            {'find', 3, fun(1, 100, <<"role">>) ->
                #{<<"role">> => 3}
            end}
        ],
        fun() ->
            ?assertEqual(true, group_member_ds:check_admin(100, 1))
        end
    ).

%% Personal fixtures have no channel binding; authorization still locks first.
personal_access_query(<<"LOCK TABLE public.channel IN ROW EXCLUSIVE MODE">>, []) ->
    put(t_access_lock, table_locked),
    {ok, []};
personal_access_query(
    <<"SELECT id FROM public.channel WHERE discussion_group_id=$1 FOR UPDATE">>, [1]
) ->
    ?assertEqual(table_locked, get(t_access_lock)),
    put(t_access_lock, binding_checked),
    {ok, []};
personal_access_query(<<"SELECT id FROM public.\"group\" WHERE id=$1 FOR UPDATE">>, [1]) ->
    ?assertEqual(binding_checked, get(t_access_lock)),
    put(t_access_lock, group_locked),
    {ok, [#{<<"id">> => 1}]};
personal_access_query(Sql, [1, 100]) ->
    ?assertEqual(group_locked, get(t_access_lock)),
    Predicate = micro_community_access_repo:predicate_sql(<<"request.gid">>, <<"request.uid">>),
    ?assertEqual(
        <<"SELECT (", Predicate/binary,
            ") AS allowed FROM "
            "(SELECT $1::bigint AS gid, $2::bigint AS uid) request">>,
        Sql
    ),
    {ok, [#{<<"allowed">> => true}]}.

join_lock_failure_stops_mutation_test_() -> join_guard_failure(lock).
join_entitlement_denial_stops_mutation_test_() -> join_guard_failure(denied).

join_guard_failure(Kind) ->
    ?WITH_MECKS(
        [
            {elib_pg, [
                {'query', 3, fun
                    (_Conn, <<"SELECT workspace_id FROM \"group\"", _/binary>>, [1]) ->
                        {ok, []};
                    (_Conn, Sql = <<"LOCK TABLE public.channel IN ROW EXCLUSIVE MODE">>, []) ->
                        case Kind of
                            lock -> {error, lock_unavailable};
                            denied -> personal_access_query(Sql, [])
                        end;
                    (
                        _Conn,
                        Sql =
                            <<"SELECT id FROM public.channel WHERE discussion_group_id=$1 FOR UPDATE">>,
                        [1]
                    ) ->
                        personal_access_query(Sql, [1]);
                    (
                        _Conn,
                        Sql = <<"SELECT id FROM public.\"group\" WHERE id=$1 FOR UPDATE">>,
                        [1]
                    ) ->
                        personal_access_query(Sql, [1]);
                    (_Conn, Sql, [1, 100]) ->
                        {ok, [#{<<"allowed">> := true}]} = personal_access_query(Sql, [1, 100]),
                        {ok, [#{<<"allowed">> => false}]}
                end}
            ]},
            {group_member_repo, [
                {'upsert_active', 5, fun(_, _, _, _, _) -> error(unexpected_mutation) end}
            ]}
        ],
        fun() ->
            erase(t_access_lock),
            Reason =
                case Kind of
                    lock -> {discussion_access_query_failed, lock_unavailable};
                    denied -> discussion_access_denied
                end,
            ?assertThrow(
                {abort_tx, Reason}, group_member_ds:join_group(self(), <<"invite">>, 100, 1, #{})
            ),
            ?assertEqual(0, meck:num_calls(group_member_repo, upsert_active, '_')),
            ?assertEqual(0, meck:num_calls(elib_pg, execute, '_')),
            ?assertEqual(0, meck:num_calls(elib_pg, update, '_')),
            case Kind of
                lock -> ?assertEqual(undefined, erase(t_access_lock));
                denied -> ?assertEqual(group_locked, erase(t_access_lock))
            end
        end
    ).

%% Concurrent joiners serialize on the group row; a new member cannot exceed member_max.
join_group_rejects_capacity_overflow_test_() ->
    capacity_rejection_test(10, 10).

join_group_rejects_zero_capacity_test_() ->
    capacity_rejection_test(0, 0).

capacity_rejection_test(Max, Count) ->
    ?WITH_MECKS(
        [
            {group_member_repo, [
                {'tablename', 0, fun() -> <<"group_member">> end},
                {'upsert_active', 5, fun(_, _, _, _, _) -> error(upsert_must_not_run) end}
            ]},
            {group_repo, [
                {'tablename', 0, fun() -> <<"group">> end}
            ]},
            {elib_str, [
                {'trunc', 2, fun(Value, 100) -> Value end}
            ]},
            {elib_pg, [
                {'query', 3, fun
                    (_Conn, <<"LOCK TABLE public.channel", _/binary>>, []) ->
                        {ok, []};
                    (_Conn, <<"SELECT member_max FROM ", _/binary>>, [1]) ->
                        {ok, [#{<<"member_max">> => Max}]};
                    (_Conn, <<"SELECT COUNT(*) AS active_count", _/binary>>, [1, 100]) ->
                        {ok, [#{<<"active_count">> => Count, <<"self_count">> => 0}]};
                    (_Conn, Sql, [1, 100]) ->
                        Predicate = micro_community_access_repo:predicate_sql(
                            <<"request.gid">>, <<"request.uid">>
                        ),
                        ?assertEqual(
                            <<"SELECT (", Predicate/binary,
                                ") AS allowed FROM (SELECT $1::bigint AS gid, $2::bigint AS uid) request">>,
                            Sql
                        ),
                        {ok, [#{<<"allowed">> => true}]};
                    (_Conn, <<"SELECT id FROM public.channel", _/binary>>, _) ->
                        {ok, []};
                    (_Conn, <<"SELECT discussion_group_id FROM public.channel", _/binary>>, _) ->
                        {ok, []};
                    (_Conn, <<"SELECT id FROM public.\"group\"", _/binary>>, _) ->
                        {ok, []};
                    (_Conn, <<"SELECT workspace_id FROM \"group\"", _/binary>>, _) ->
                        {ok, []}
                end}
            ]}
        ],
        fun() ->
            ?assertEqual(
                {error, group_capacity_reached},
                group_member_ds:join_group(self(), <<"invite">>, 100, 1, #{role => 1})
            ),
            ?assertEqual(0, meck:num_calls(group_member_repo, upsert_active, 5))
        end
    ).
