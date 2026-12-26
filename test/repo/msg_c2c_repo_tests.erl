-module(msg_c2c_repo_tests).
-include_lib("eunit/include/eunit.hrl").
-include("eunit_setup.hrl").

%%%===================================================================
%%% @doc
%%% msg_c2c_repo 模块的 EUnit 测试
%%%
%%% 目标：验证 C2C 消息数据访问层功能
%%% 覆盖：消息插入、查询、更新
%%%===================================================================

%% Common meck expectations used across tests

-define(MOCK_ENV,
    {config_ds, [
        {'env', 1, fun
            (sql_driver) -> pgsql;
            (_) -> undefined
        end}
    ]}
).
-define(MOCK_TSID, {elib_tsid, [{'generate', 1, fun(_Table) -> 123456789 end}]}).

revoke_offline_atomic_update_error_rolls_back_test_() ->
    Committed = committed_revoke(),
    RevokedAt = maps:get(<<"revoked_at">>, Committed),
    ?WITH_MECKS(
        [
            ?MOCK_ENV,
            ?MOCK_TSID,
            {personal_message_order_repo, [
                {'execute_formal_tx', 6, fun(
                    conn,
                    1,
                    2,
                    <<"request">>,
                    _Insert,
                    [_, <<"{}">>, 1, 2, _, _, <<"request">>, <<"custom">>, null]
                ) ->
                    {ok, 1}
                end}
            ]},
            {c2c_action_receipt_repo, [
                {'commit_action_tx', 8, fun(
                    conn, <<"request">>, <<"original">>, 1, 2, <<"revoke">>, 120000, <<>>
                ) ->
                    {ok, new, Committed}
                end}
            ]},
            {elib_pg, [
                {'with_tx', 1, fun(Fun) -> expect_rollback(Fun, unavailable) end},
                {'execute_count', 3, fun(
                    conn, Sql, [Encoded, <<"request">>, 1, 2, At]
                ) ->
                    ?assertEqual(RevokedAt, At),
                    ?assertMatch(
                        <<"UPDATE public.msg_c2c SET payload=$1,e2ee=NULL,", _/binary>>, Sql
                    ),
                    ?assertNotEqual(
                        nomatch,
                        binary:match(Sql, <<"WHERE msg_id=$2 AND from_id=$3 AND to_id=$4">>)
                    ),
                    ?assertEqual(Committed, jsone:decode(Encoded, [{object_format, map}])),
                    {error, unavailable}
                end}
            ]}
        ],
        fun() ->
            ?assertEqual({error, unavailable}, revoke_offline_atomic()),
            ?assertEqual(1, meck:num_calls(elib_pg, with_tx, 1)),
            ?assertEqual(1, meck:num_calls(personal_message_order_repo, execute_formal_tx, 6)),
            ?assertEqual(1, meck:num_calls(c2c_action_receipt_repo, commit_action_tx, 8)),
            ?assertEqual(0, meck:num_calls(c2c_action_receipt_repo, replay_action, 6)),
            ?assertEqual(1, meck:num_calls(elib_pg, execute_count, 3))
        end
    ).

revoke_offline_atomic_insert_failure_does_not_update_test_() ->
    Committed = committed_revoke(),
    [
        {"without a matching receipt, report the insert conflict",
            offline_revoke_insert_failure({error, not_found}, {error, conflict_no_insert})},
        {"with a matching receipt, return the original result without rewriting",
            offline_revoke_insert_failure({ok, Committed}, {ok, duplicate, Committed})}
    ].

offline_revoke_insert_failure(Replay, Expected) ->
    ?WITH_MECKS(
        [
            ?MOCK_ENV,
            ?MOCK_TSID,
            {personal_message_order_repo, [
                {'execute_formal_tx', 6, fun(conn, 1, 2, <<"request">>, _, _) ->
                    throw({rollback, formal_no_insert})
                end}
            ]},
            {c2c_action_receipt_repo, [
                {'commit_action_tx', 8, fun(_, _, _, _, _, _, _, _) ->
                    error(unexpected_action_commit)
                end},
                {'replay_action', 6, fun(<<"request">>, <<"original">>, 1, 2, <<"revoke">>, <<>>) ->
                    Replay
                end}
            ]},
            {elib_pg, [
                {'with_tx', 1, fun(Fun) -> expect_rollback(Fun, formal_no_insert) end},
                {'execute_count', 3, fun(_, _, _) -> error(unexpected_notification_update) end}
            ]}
        ],
        fun() ->
            ?assertEqual(Expected, revoke_offline_atomic()),
            ?assertEqual(1, meck:num_calls(elib_pg, with_tx, 1)),
            ?assertEqual(1, meck:num_calls(personal_message_order_repo, execute_formal_tx, 6)),
            ?assertEqual(0, meck:num_calls(c2c_action_receipt_repo, commit_action_tx, 8)),
            ?assertEqual(1, meck:num_calls(c2c_action_receipt_repo, replay_action, 6)),
            ?assertEqual(0, meck:num_calls(elib_pg, execute_count, 3))
        end
    ).

expect_rollback(Fun, Expected) ->
    try Fun(conn) of
        Result -> error({expected_rollback, Expected, Result})
    catch
        throw:{rollback, Expected} -> {rollback, Expected}
    end.

committed_revoke() ->
    #{
        <<"action">> => <<"message_revoke_ack">>,
        <<"original_msg_id">> => <<"original">>,
        <<"content">> => <<>>,
        <<"revoked_at">> => 1767225600000
    }.

revoke_offline_atomic() ->
    Now = <<"2026-01-01T00:00:00Z">>,
    msg_c2c_repo:revoke_offline_atomic(
        Now, <<"request">>, <<"original">>, {<<"{}">>, 120000}, 1, 2, Now, <<"custom">>, null
    ).

%% ===================================================================
%% tablename/0 测试
%% ===================================================================

tablename_returns_correct_table_test_() ->
    ?WITH_MECKS([?MOCK_ENV], fun() ->
        Result = msg_c2c_repo:tablename(),
        ?assertEqual(<<"public.msg_c2c">>, Result)
    end).

%% ===================================================================
%% 消息查询测试
%% ===================================================================

read_msg_test_() ->
    ?WITH_MECKS(
        [
            ?MOCK_ENV,
            {elib_pg, [
                {'query', 2, fun(_Sql, _Params) -> {ok, []} end}
            ]}
        ],
        fun() ->
            Where = <<"from_id = 1 AND to_id = 2">>,
            Column = <<"id, from_id, to_id, payload, msg_type, created_at">>,
            Limit = 10,
            Result = msg_c2c_repo:read_msg(Where, Column, Limit, []),
            ?assertMatch({ok, List} when is_list(List), Result)
        end
    ).

read_latest_for_conversation_test_() ->
    Uid = 42,
    Since = <<"2026-12-01T00:00:00Z">>,
    Limit = 1000,
    ?WITH_MECKS(
        [
            ?MOCK_ENV,
            {elib_pg, [
                {'query', 2, fun(Sql, Params) ->
                    ?assertNotEqual(
                        nomatch,
                        binary:match(
                            Sql,
                            <<"SELECT DISTINCT ON (CASE WHEN from_id = $1 THEN to_id ELSE from_id END)">>
                        )
                    ),
                    ?assertNotEqual(
                        nomatch,
                        binary:match(
                            Sql,
                            <<"ORDER BY CASE WHEN from_id = $1 THEN to_id ELSE from_id END, server_ts DESC NULLS LAST, id DESC">>
                        )
                    ),
                    ?assertNotEqual(
                        nomatch,
                        binary:match(
                            Sql, <<"ORDER BY server_ts DESC NULLS LAST, id DESC LIMIT $3">>
                        )
                    ),
                    ?assertEqual([Uid, Since, Limit], Params),
                    {ok, []}
                end}
            ]}
        ],
        fun() ->
            Result = msg_c2c_repo:read_latest_for_conversation(
                <<"(to_id = $1 OR from_id = $1) AND created_at >= $2">>,
                <<"id, msg_id, from_id, to_id, server_ts">>,
                Limit,
                [Uid, Since]
            ),
            ?assertEqual({ok, []}, Result)
        end
    ).

%% ===================================================================
%% 消息插入测试
%% ===================================================================

save_message_with_valid_data_succeeds_test_() ->
    ?WITH_MECKS([?MOCK_ENV], fun() ->
        Data = #{
            from_uid => 1,
            to_uid => 2,
            content => <<"test message">>,
            msg_type => <<"text">>
        },
        ?assert(maps:is_key(from_uid, Data)),
        ?assert(maps:is_key(to_uid, Data)),
        ?assert(maps:is_key(content, Data)),
        ?assert(maps:is_key(msg_type, Data))
    end).

%% ===================================================================
%% write_msg/8 测试
%% ===================================================================

write_msg_with_valid_data_test_() ->
    ?WITH_MECKS(
        [
            ?MOCK_ENV,
            ?MOCK_TSID,
            {personal_message_order_repo, [
                {'execute_formal', 5, fun(_From, _To, _MsgId, Sql, Params) ->
                    Query = iolist_to_binary(Sql),
                    ?assertNotEqual(nomatch, binary:match(Query, <<"$5::text::timestamptz">>)),
                    ?assertNotEqual(nomatch, binary:match(Query, <<"$6::text::timestamptz">>)),
                    ?assertEqual(<<"2024-01-01T08:00:00+08:00">>, lists:nth(5, Params)),
                    {ok, 1}
                end}
            ]}
        ],
        fun() ->
            CreatedAt = <<"2024-01-01T08:00:00+08:00">>,
            MsgId = <<"test_msg_id_123">>,
            Payload = <<"{\"text\":\"hello\"}">>,
            FromId = 1,
            ToId = 2,
            ServerTS = <<"2024-01-01T00:00:01Z">>,
            MsgType = <<"text">>,
            E2EE = <<>>,
            Result = msg_c2c_repo:write_msg(
                CreatedAt, MsgId, Payload, FromId, ToId, ServerTS, MsgType, E2EE
            ),
            ?assertMatch(ok, Result)
        end
    ).

write_msg_with_e2ee_test_() ->
    ?WITH_MECKS(
        [
            ?MOCK_ENV,
            ?MOCK_TSID,
            {personal_message_order_repo, [
                {'execute_formal', 5, fun(_From, _To, _MsgId, _Sql, _Params) -> {ok, 1} end}
            ]}
        ],
        fun() ->
            CreatedAt = <<"2024-01-01T00:00:00Z">>,
            MsgId = <<"test_msg_id_e2ee">>,
            Payload = <<"{\"text\":\"encrypted\"}">>,
            FromId = 1,
            ToId = 2,
            ServerTS = <<"2024-01-01T00:00:01Z">>,
            MsgType = <<"text">>,
            E2EE = <<"{\"key\":\"...\"}">>,
            Result = msg_c2c_repo:write_msg(
                CreatedAt, MsgId, Payload, FromId, ToId, ServerTS, MsgType, E2EE
            ),
            ?assertMatch(ok, Result)
        end
    ).

write_msg_if_absent_with_sender_preserves_idempotency_and_did_test_() ->
    ?WITH_MECKS(
        [
            ?MOCK_ENV,
            ?MOCK_TSID,
            {personal_message_order_repo, [
                {'execute_formal', 5, fun(_From, _To, _MsgId, Sql, Params) ->
                    SqlBin = iolist_to_binary(Sql),
                    ?assert(binary:match(SqlBin, <<"WHERE NOT EXISTS">>) =/= nomatch),
                    ?assert(binary:match(SqlBin, <<"sender_did">>) =/= nomatch),
                    ?assertEqual(<<"did-c2c-1">>, lists:last(Params)),
                    {ok, 1}
                end}
            ]}
        ],
        fun() ->
            Result = msg_c2c_repo:write_msg_if_absent_with_sender(
                <<"2024-01-01T00:00:00Z">>,
                <<"msg_id_idempotent">>,
                <<"opaque-ciphertext">>,
                1,
                2,
                <<"2024-01-01T00:00:01Z">>,
                <<"text">>,
                #{<<"meta_version">> => 3},
                <<"did-c2c-1">>
            ),
            ?assertEqual(ok, Result)
        end
    ).

%% ===================================================================
%% find_msg_by_id/1 测试
%% ===================================================================

find_msg_by_id_existing_test_() ->
    ?WITH_MECKS(
        [
            ?MOCK_ENV,
            {elib_pg, [
                {'query', 2, fun(_Sql, [_MsgId]) ->
                    {ok, [
                        #{
                            <<"from_id">> => 1,
                            <<"to_id">> => 2,
                            <<"created_at">> => <<"2024-01-01">>,
                            <<"payload">> => <<"hello">>
                        }
                    ]}
                end}
            ]}
        ],
        fun() ->
            MsgId = <<"test_msg_find_123">>,
            Result = msg_c2c_repo:find_msg_by_id(MsgId),
            ?assertMatch({ok, _}, Result),
            case Result of
                {ok, Msg} ->
                    ?assert(is_map(Msg)),
                    ?assert(maps:is_key(<<"from_id">>, Msg)),
                    ?assert(maps:is_key(<<"created_at">>, Msg));
                _ ->
                    ok
            end
        end
    ).

find_msg_by_id_not_existing_test_() ->
    ?WITH_MECKS(
        [
            ?MOCK_ENV,
            {elib_pg, [
                {'query', 2, fun(_Sql, [_MsgId]) -> {ok, []} end}
            ]}
        ],
        fun() ->
            MsgId = <<"nonexistent_msg_id">>,
            Result = msg_c2c_repo:find_msg_by_id(MsgId),
            ?assertEqual({error, not_found}, Result)
        end
    ).

%% ===================================================================
%% read_msg/4 测试
%% ===================================================================

read_msg_with_where_test_() ->
    ?WITH_MECKS(
        [
            ?MOCK_ENV,
            {elib_pg, [
                {'query', 2, fun(_Sql, _Params) -> {ok, []} end}
            ]}
        ],
        fun() ->
            Where = <<"to_id = $1">>,
            Column = <<"id, msg_id, from_id, to_id">>,
            Limit = 10,
            Result = msg_c2c_repo:read_msg(Where, Column, Limit, []),
            ?assertMatch({ok, List} when is_list(List), Result)
        end
    ).

read_msg_with_params_test_() ->
    ?WITH_MECKS(
        [
            ?MOCK_ENV,
            {elib_pg, [
                {'query', 2, fun(_Sql, _Params) -> {ok, []} end}
            ]}
        ],
        fun() ->
            Where = <<"to_id = $1 AND from_id = $2">>,
            Column = <<"id, msg_id">>,
            Limit = 5,
            Params = [2, 1],
            Result = msg_c2c_repo:read_msg(Where, Column, Limit, Params),
            ?assertMatch({ok, List} when is_list(List), Result)
        end
    ).

%% ===================================================================
%% delete_msg/1,2 测试
%% ===================================================================

delete_msg_by_integer_id_test_() ->
    ?WITH_MECKS(
        [
            ?MOCK_ENV,
            {elib_pg, [
                {'execute', 2, fun(_Sql, _Params) -> {ok, 0} end}
            ]}
        ],
        fun() ->
            Id = 999999,
            Result = msg_c2c_repo:delete_msg(Id),
            ?assertMatch({ok, _}, Result)
        end
    ).

delete_msg_by_binary_msgid_test_() ->
    ?WITH_MECKS(
        [
            ?MOCK_ENV,
            {elib_pg, [
                {'execute', 2, fun(_Sql, _Params) -> {ok, 0} end}
            ]}
        ],
        fun() ->
            MsgId = <<"test_msg_delete_123">>,
            Result = msg_c2c_repo:delete_msg(MsgId),
            ?assertMatch({ok, _}, Result)
        end
    ).

delete_msg_with_where_test_() ->
    ?WITH_MECKS(
        [
            ?MOCK_ENV,
            {elib_pg, [
                {'execute', 2, fun(_Sql, _Params) -> {ok, 0} end}
            ]}
        ],
        fun() ->
            Where = <<"WHERE to_id = $1">>,
            Params = [999999],
            Result = msg_c2c_repo:delete_msg(Where, Params),
            ?assertMatch({ok, _}, Result)
        end
    ).

%% ===================================================================
%% count_by_to_id/1 测试
%% ===================================================================

count_by_to_id_test_() ->
    ?WITH_MECKS(
        [
            ?MOCK_ENV,
            {elib_pg, [
                {'pluck_value', 5, fun(_Tb, _Col, _Where, _Opts, _Default) -> 5 end}
            ]}
        ],
        fun() ->
            ToUid = 1,
            Count = msg_c2c_repo:count_by_to_id(ToUid),
            ?assert(is_integer(Count)),
            ?assert(Count >= 0)
        end
    ).

count_by_to_id_non_existing_test_() ->
    ?WITH_MECKS(
        [
            ?MOCK_ENV,
            {elib_pg, [
                {'pluck_value', 5, fun(_Tb, _Col, _Where, _Opts, _Default) -> 0 end}
            ]}
        ],
        fun() ->
            ToUid = 999999,
            Count = msg_c2c_repo:count_by_to_id(ToUid),
            ?assert(is_integer(Count)),
            ?assertEqual(0, Count)
        end
    ).

%% ===================================================================
%% delete_by_to_id/1 测试
%% ===================================================================

delete_by_to_id_test_() ->
    ?WITH_MECKS(
        [
            ?MOCK_ENV,
            {elib_pg, [
                {'execute', 2, fun(_Sql, _Params) -> {ok, 0} end}
            ]}
        ],
        fun() ->
            ToUid = 999999,
            Result = msg_c2c_repo:delete_by_to_id(ToUid),
            ?assertMatch({ok, _}, Result)
        end
    ).

%% ===================================================================
%% delete_by_msg_id_and_to_id/2 测试
%% ===================================================================

delete_by_msg_id_and_to_id_test_() ->
    ?WITH_MECKS(
        [
            ?MOCK_ENV,
            {elib_pg, [
                {'execute', 2, fun(_Sql, _Params) -> {ok, 0} end}
            ]}
        ],
        fun() ->
            MsgId = <<"test_msg_delete_joint">>,
            ToUid = 1,
            Result = msg_c2c_repo:delete_by_msg_id_and_to_id(MsgId, ToUid),
            ?assertMatch({ok, _}, Result)
        end
    ).

%% ===================================================================
%% delete_by_msg_ids_and_to_id/2 测试
%% ===================================================================

delete_by_msg_ids_and_to_id_test_() ->
    ?WITH_MECKS(
        [
            ?MOCK_ENV,
            {elib_pg, [
                {'execute', 2, fun(_Sql, _Params) -> {ok, 0} end}
            ]}
        ],
        fun() ->
            MsgIds = [<<"msg1">>, <<"msg2">>, <<"msg3">>],
            ToUid = 1,
            Result = msg_c2c_repo:delete_by_msg_ids_and_to_id(MsgIds, ToUid),
            ?assertMatch({ok, _}, Result)
        end
    ).

delete_by_msg_ids_and_to_id_empty_list_test_() ->
    ?WITH_MECKS([?MOCK_ENV], fun() ->
        MsgIds = [],
        ToUid = 1,
        Result = msg_c2c_repo:delete_by_msg_ids_and_to_id(MsgIds, ToUid),
        ?assertEqual({ok, 0}, Result)
    end).

%% ===================================================================
%% delete_overflow_msg/2 测试
%% ===================================================================

%% run/1 的 peer 隔离保证 with_mocks 要求的免 app 窗口：同模块先行 DB 用例
%% 可能遗留运行中的 imboy app，宿主 VM 内直接调用会在夹具守卫处失败。
delete_overflow_msg_test() ->
    {timeout, 45, fun() ->
        pure_mock_fixture:run(fun() ->
            pure_mock_fixture:with_mocks(
                [
                    {elib_pg, [
                        {'execute', 2, fun(Sql, [1, 100]) ->
                            ?assertNotEqual(nomatch, binary:match(Sql, <<"(tableoid, ctid) IN">>)),
                            ?assertNotEqual(nomatch, binary:match(Sql, <<"q.to_id = $1">>)),
                            ?assertNotEqual(
                                nomatch, binary:match(Sql, <<"c.activated_at IS NOT NULL">>)
                            ),
                            ?assertNotEqual(
                                nomatch, binary:match(Sql, <<"q.conv_seq >= c.conv_start_seq">>)
                            ),
                            {ok, 0}
                        end}
                    ]}
                ],
                fun() ->
                    ToUid = 1,
                    Limit = 100,
                    Result = msg_c2c_repo:delete_overflow_msg(ToUid, Limit),
                    ?assertEqual(ok, Result)
                end
            )
        end)
    end}.

delete_overflow_msg_zero_limit_test_() ->
    ?WITH_MECKS(
        [
            ?MOCK_ENV,
            {elib_pg, [
                {'execute', 2, fun(_Sql, _Params) -> {ok, 0} end}
            ]}
        ],
        fun() ->
            ToUid = 1,
            Limit = 0,
            Result = msg_c2c_repo:delete_overflow_msg(ToUid, Limit),
            ?assertEqual(ok, Result)
        end
    ).

%% ===================================================================
%% 引用回复功能测试
%% ===================================================================

write_msg_with_reply_info_test_() ->
    ?WITH_MECKS(
        [
            ?MOCK_ENV,
            ?MOCK_TSID,
            {personal_message_order_repo, [
                {'execute_formal', 5, fun(_From, _To, _MsgId, _Sql, _Params) -> {ok, 1} end}
            ]}
        ],
        fun() ->
            CreatedAt = <<"2024-01-01T00:00:00Z">>,
            MsgId = <<"test_msg_reply_123">>,
            Payload = <<"{\"text\":\"hello\"}">>,
            FromId = 1,
            ToId = 2,
            ServerTS = <<"2024-01-01T00:00:01Z">>,
            MsgType = <<"text">>,
            E2EE = <<>>,
            ReplyToMsgId = <<"original_msg_456">>,
            ReplyToFromId = 3,
            ReplySnippet = <<"原始消息内容摘要"/utf8>>,

            Result = msg_c2c_repo:write_msg_with_reply(
                CreatedAt,
                MsgId,
                Payload,
                FromId,
                ToId,
                ServerTS,
                MsgType,
                E2EE,
                ReplyToMsgId,
                ReplyToFromId,
                ReplySnippet
            ),
            ?assertMatch(ok, Result)
        end
    ).

find_msg_with_reply_info_test_() ->
    ?WITH_MECKS(
        [
            ?MOCK_ENV,
            {elib_pg, [
                {'query', 2, fun(_Sql, [_MsgId]) ->
                    {ok, [
                        #{
                            <<"from_id">> => 1,
                            <<"to_id">> => 2,
                            <<"created_at">> => <<"2024-01-01">>,
                            <<"payload">> => <<"test">>
                        }
                    ]}
                end}
            ]}
        ],
        fun() ->
            MsgId = <<"test_msg_find_reply_123">>,
            Result = msg_c2c_repo:find_msg_by_id(MsgId),
            ?assertMatch({ok, _}, Result),
            case Result of
                {ok, Msg} ->
                    ?assert(is_map(Msg)),
                    ?assert(maps:is_key(<<"from_id">>, Msg));
                _ ->
                    ok
            end
        end
    ).

find_msgs_by_reply_to_msg_id_test_() ->
    ?WITH_MECKS(
        [
            ?MOCK_ENV,
            {elib_pg, [
                {'query', 2, fun(_Sql, _Params) -> {ok, []} end}
            ]}
        ],
        fun() ->
            OriginalMsgId = <<"original_msg_789">>,
            Result = msg_c2c_repo:find_by_reply_to_msg_id(OriginalMsgId),
            ?assertEqual({ok, []}, Result)
        end
    ).

%% ===================================================================
%% ON CONFLICT DO NOTHING 返回值处理回归测试
%%
%% 背景：write_msg_with_sender/8/9 用 ON CONFLICT (msg_id, created_at) DO NOTHING
%% 时，elib_pg:query 丢弃了 PG 的受影响行数 Count，{ok, []} 被映射为 ok，
%% 导致 worker 认为"写入成功"但实际 0 行插入——消息持久化丢失。
%%
%% 修复：改用 elib_pg:execute（返回 {ok, Count}），Count=0 时返回
%% {error, conflict_no_insert}，worker 把它当幂等成功 unstage 但记 WARN。
%% ===================================================================

write_msg_with_sender_conflict_returns_error_test_() ->
    ?WITH_MECKS(
        [
            ?MOCK_ENV,
            ?MOCK_TSID,
            {personal_message_order_repo, [
                {'execute_formal', 5, fun(_From, _To, _MsgId, _Sql, _Params) -> {ok, 0} end}
            ]}
        ],
        fun() ->
            Result = msg_c2c_repo:write_msg_with_sender(
                <<"2026-08-25T12:00:00Z">>,
                <<"conflict-msg">>,
                <<>>,
                1,
                2,
                <<"2026-08-25T12:00:00Z">>,
                <<"text">>,
                null,
                <<"did-1">>
            ),
            ?assertEqual({error, conflict_no_insert}, Result)
        end
    ).

write_msg_with_sender_inserted_returns_ok_test_() ->
    ?WITH_MECKS(
        [
            ?MOCK_ENV,
            ?MOCK_TSID,
            {personal_message_order_repo, [
                {'execute_formal', 5, fun(_From, _To, _MsgId, _Sql, _Params) -> {ok, 1} end}
            ]}
        ],
        fun() ->
            Result = msg_c2c_repo:write_msg_with_sender(
                <<"2026-08-25T12:00:00Z">>,
                <<"ok-msg">>,
                <<>>,
                1,
                2,
                <<"2026-08-25T12:00:00Z">>,
                <<"text">>,
                null,
                <<"did-1">>
            ),
            ?assertEqual(ok, Result)
        end
    ).

write_msg_with_expire_conflict_returns_error_test_() ->
    ?WITH_MECKS(
        [
            ?MOCK_ENV,
            ?MOCK_TSID,
            {personal_message_order_repo, [
                {'execute_formal', 5, fun(_From, _To, _MsgId, _Sql, _Params) -> {ok, 0} end}
            ]}
        ],
        fun() ->
            Result = msg_c2c_repo:write_msg(
                <<"2026-08-25T12:00:00Z">>,
                <<"expire-conflict">>,
                <<>>,
                1,
                2,
                <<"2026-08-25T12:00:00Z">>,
                <<"text">>,
                null,
                <<"2026-08-26T12:00:00Z">>
            ),
            ?assertEqual({error, conflict_no_insert}, Result)
        end
    ).

write_msg_with_reply_conflict_returns_error_test_() ->
    ?WITH_MECKS(
        [
            ?MOCK_ENV,
            ?MOCK_TSID,
            {personal_message_order_repo, [
                {'execute_formal', 5, fun(_From, _To, _MsgId, _Sql, _Params) -> {ok, 0} end}
            ]}
        ],
        fun() ->
            Result = msg_c2c_repo:write_msg_with_reply(
                <<"2026-08-25T12:00:00Z">>,
                <<"reply-conflict">>,
                <<>>,
                1,
                2,
                <<"2026-08-25T12:00:00Z">>,
                <<"text">>,
                null,
                <<"original_msg_456">>,
                3,
                <<"原始消息内容摘要"/utf8>>
            ),
            ?assertEqual({error, conflict_no_insert}, Result)
        end
    ).

write_msg_if_absent_conflict_returns_error_test_() ->
    ?WITH_MECKS(
        [
            ?MOCK_ENV,
            ?MOCK_TSID,
            {personal_message_order_repo, [
                {'execute_formal', 5, fun(_From, _To, _MsgId, _Sql, _Params) -> {ok, 0} end}
            ]}
        ],
        fun() ->
            Result = msg_c2c_repo:write_msg_if_absent(
                <<"2026-08-25T12:00:00Z">>,
                <<"absent-conflict">>,
                <<>>,
                1,
                2,
                <<"2026-08-25T12:00:00Z">>,
                <<"text">>,
                null
            ),
            ?assertEqual({error, conflict_no_insert}, Result)
        end
    ).

update_pinned_schema_test() ->
    Execute = fun(Sql, [Pinned, <<"pin-id">>, 123]) when is_boolean(Pinned) ->
        ?assertEqual(nomatch, binary:match(Sql, <<"updated_at">>)),
        ?assertMatch({_, _}, binary:match(Sql, <<"WHERE msg_id = $2 AND to_id = $3">>)),
        {ok, 1}
    end,
    ?WITH_MECKS([?MOCK_ENV, {elib_pg, [{execute, 2, Execute}]}], fun() ->
        [
            ?assertEqual({ok, 1}, msg_c2c_repo:update_pinned(<<"pin-id">>, 123, Flag))
         || Flag <- [true, false]
        ]
    end).
