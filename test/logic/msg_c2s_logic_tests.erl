-module(msg_c2s_logic_tests).
-include_lib("eunit/include/eunit.hrl").
-include("eunit_setup.hrl").

%%%===================================================================
%%% @doc
%%% msg_c2s_logic 模块的 EUnit 测试
%%%
%%% 目标：验证客户端到服务端消息业务逻辑功能
%%% 覆盖：C2S 消息处理、外部服务调用、消息路由、ACK 确认、边界条件
%%%
%%% 测试范围：
%%% - c2s/3: C2S 消息入口，路由到不同的外部服务
%%% - c2s_client_ack/3: 客户端确认 C2S 投递消息
%%% - c2s_to_external/5: C2S 消息发送到外部服务（AI/Bot/第三方 API）
%%% - c2s_to_role_chat/3: AI 角色聊天处理（预留接口）
%%%===================================================================

%% ===================================================================
%% c2s/3 测试 - C2S 消息入口与路由
%% ===================================================================

c2s_with_qianfan_bot_deprecated_test_() ->
    ?WITH_MECKS(
        [],
        fun() ->
            MsgId = <<"msg_123">>,
            CurrentUid = 123,
            Data = #{
                <<"to">> => <<"bot_qian_fan">>,
                <<"payload">> => #{
                    <<"text">> => <<"hello">>, <<"topic_id">> => 0, <<"topic_title">> => <<>>
                },
                <<"created_at">> => 1704067200000
            },

            Result = msg_c2s_logic:c2s(MsgId, CurrentUid, Data),
            ?assertMatch({reply, #{<<"action">> := <<"bot_prefix_deprecated">>}}, Result)
        end
    ).

c2s_with_unsupported_bot_fails_test_() ->
    ?WITH_MECKS(
        [
            {message_ds, [
                {'assemble_s2c', 3, fun(_MsgId, Code, _Msg) ->
                    #{<<"type">> => <<"S2C">>, <<"code">> => Code}
                end}
            ]}
        ],
        fun() ->
            MsgId = <<"msg_123">>,
            CurrentUid = 123,
            Data = #{<<"to">> => <<"unknown_bot">>},

            Result = msg_c2s_logic:c2s(MsgId, CurrentUid, Data),
            ?assertMatch({reply, #{<<"type">> := <<"S2C">>}}, Result)
        end
    ).

c2s_with_lowercase_bot_name_deprecated_test_() ->
    ?WITH_MECKS(
        [],
        fun() ->
            MsgId = <<"msg_123">>,
            CurrentUid = 123,
            Data = #{
                <<"to">> => <<"BOT_QIAN_FAN">>,
                <<"payload">> => #{
                    <<"text">> => <<"hello">>, <<"topic_id">> => 0, <<"topic_title">> => <<>>
                },
                <<"created_at">> => 1704067200000
            },

            Result = msg_c2s_logic:c2s(MsgId, CurrentUid, Data),
            ?assertMatch({reply, #{<<"action">> := <<"bot_prefix_deprecated">>}}, Result)
        end
    ).

%% ===================================================================
%% c2s sync 路由测试
%% ===================================================================

c2s_sync_routes_to_handle_sync_test_() ->
    ?WITH_MECKS(
        [
            {msg_archive_ds, [
                {'history_batch', 2, fun(_Authed, _Limit) -> {ok, []} end}
            ]}
        ],
        fun() ->
            MsgId = <<"msg_sync_1">>,
            CurrentUid = 100,
            Data = #{
                <<"to">> => <<"sync">>,
                <<"payload">> => #{
                    <<"cursors">> => [#{<<"conv_key">> => <<"c2c:100:200">>, <<"seq">> => 0}],
                    <<"limit">> => 50
                }
            },
            Result = msg_c2s_logic:c2s(MsgId, CurrentUid, Data),
            ?assertMatch({reply, #{<<"action">> := <<"sync_resp">>}}, Result)
        end
    ).

c2s_group_sync_times_out_with_correlated_retryable_error_test() ->
    %% The worker the logic spawns must share the VM with this test process,
    %% so the whole case - not only the mocked body - runs in the peer VM.
    {timeout, 30, fun() ->
        pure_mock_fixture:run(fun() ->
            Parent = self(),
            DelayQuery = fun(100, 200) ->
                Parent ! {sync_worker, self()},
                receive
                after 10000 -> {error, denied}
                end
            end,
            pure_mock_fixture:with_mocks(
                [{group_ds, [{authorize_group_history_strict, 2, DelayQuery}]}],
                fun() ->
                    Id = <<"sync-timeout">>,
                    Cursor = #{<<"conv_key">> => <<"c2g:200">>, <<"seq">> => 10},
                    {reply, #{<<"in_reply_to">> := Id, <<"payload">> := Payload}} =
                        msg_c2s_logic:c2s(Id, 100, #{
                            <<"to">> => <<"sync">>, <<"payload">> => #{<<"cursors">> => [Cursor]}
                        }),
                    ?assertEqual(<<"storage_unavailable">>, maps:get(<<"error">>, Payload)),
                    ?assertEqual(true, maps:get(<<"retryable">>, Payload)),
                    ?assertNot(maps:is_key(<<"results">>, Payload)),
                    receive
                        {sync_worker, Worker} ->
                            Ref = erlang:monitor(process, Worker),
                            receive
                                {'DOWN', Ref, process, Worker, _} -> ok
                            after 500 -> ?assert(false)
                            end
                    after 500 ->
                        ?assert(false)
                    end
                end
            )
        end)
    end}.

c2s_sync_uppercase_routes_correctly_test_() ->
    ?WITH_MECKS(
        [
            {msg_archive_ds, [
                {'history_batch', 2, fun(_Authed, _Limit) -> {ok, []} end}
            ]}
        ],
        fun() ->
            MsgId = <<"msg_sync_2">>,
            CurrentUid = 100,
            Data = #{
                <<"to">> => <<"SYNC">>,
                <<"payload">> => #{<<"cursors">> => [], <<"limit">> => 50}
            },
            Result = msg_c2s_logic:c2s(MsgId, CurrentUid, Data),
            ?assertMatch({reply, #{<<"action">> := <<"sync_resp">>}}, Result)
        end
    ).

%% ===================================================================
%% handle_sync/3 测试
%% ===================================================================

handle_sync_returns_messages_for_valid_c2c_test_() ->
    ?WITH_MECKS(
        [
            {msg_archive_ds, [
                {'history_batch', 2, fun(_Authed, _Limit) ->
                    {ok, [
                        #{
                            <<"conv_key">> => <<"c2c:100:200">>,
                            <<"conv_seq">> => 1,
                            <<"from_id">> => 200,
                            <<"to_id">> => 100,
                            <<"payload">> => <<"hello">>
                        }
                    ]}
                end}
            ]},
            {messaging_logic, [
                {'encode_history_msg', 2, fun(_Uid, Row) -> Row end},
                {'next_seq_from_rows', 2, fun(_Rows, _Seq) -> 1 end}
            ]}
        ],
        fun() ->
            Result = msg_c2s_logic:handle_sync(
                100,
                [#{<<"conv_key">> => <<"c2c:100:200">>, <<"seq">> => 0}],
                50
            ),
            #{<<"results">> := Results} = Result,
            ?assertEqual(1, length(Results)),
            [First | _] = Results,
            ?assertEqual(<<"c2c:100:200">>, maps:get(<<"conv_key">>, First)),
            ?assertEqual(1, maps:get(<<"next_seq">>, First))
        end
    ).

handle_sync_rejects_unauthorized_c2c_test_() ->
    ?TEST_SIMPLE(fun() ->
        %% Uid 999 不在 c2c:100:200 中，应被拒绝（不会调用 history）
        Result = msg_c2s_logic:handle_sync(
            999,
            [#{<<"conv_key">> => <<"c2c:100:200">>, <<"seq">> => 0}],
            50
        ),
        #{<<"results">> := Results} = Result,
        ?assertEqual([], Results)
    end).

handle_sync_authorizes_c2g_member_test_() ->
    ?WITH_MECKS(
        [
            {group_ds, [
                {'is_member', 2, fun(100, 500) -> true end},
                %% E2EE-2026-012：sync 游标授权改走共享谓词（start_seq=1 = 无钳制）
                {'authorize_group_history_strict', 2, fun(100, 500) ->
                    {ok, #{generation_no => 1, start_seq => 1}}
                end}
            ]},
            {msg_archive_ds, [
                {'history_batch', 2, fun(_Authed, _Limit) ->
                    {ok, [
                        #{
                            <<"conv_key">> => <<"c2g:500">>,
                            <<"conv_seq">> => 1,
                            <<"group_id">> => 500,
                            <<"from_id">> => 200,
                            <<"payload">> => <<"hi group">>
                        }
                    ]}
                end}
            ]},
            {messaging_logic, [
                {'encode_history_msg', 2, fun(_Uid, Row) -> Row end},
                {'next_seq_from_rows', 2, fun(_Rows, _Seq) -> 1 end}
            ]}
        ],
        fun() ->
            Result = msg_c2s_logic:handle_sync(
                100,
                [#{<<"conv_key">> => <<"c2g:500">>, <<"seq">> => 0}],
                50
            ),
            #{<<"results">> := Results} = Result,
            ?assertEqual(1, length(Results))
        end
    ).

handle_sync_rejects_c2g_non_member_test_() ->
    ?WITH_MECKS(
        [
            {group_ds, [
                {'is_member', 2, fun(_Uid, _Gid) -> false end},
                %% E2EE-2026-012：无 open 世代（非成员）fail-closed deny
                {'authorize_group_history_strict', 2, fun(_Uid, _Gid) -> {error, denied} end}
            ]}
        ],
        fun() ->
            Result = msg_c2s_logic:handle_sync(
                999,
                [#{<<"conv_key">> => <<"c2g:500">>, <<"seq">> => 0}],
                50
            ),
            #{<<"results">> := Results} = Result,
            ?assertEqual([], Results)
        end
    ).

handle_sync_clamps_limit_to_100_test_() ->
    ?WITH_MECKS(
        [
            {msg_archive_ds, [
                {'history_batch', 2, fun(_Authed, Limit) ->
                    %% 验证 limit 被 clamp 到 100
                    ?assert(Limit =< 100),
                    {ok, []}
                end}
            ]}
        ],
        fun() ->
            Result = msg_c2s_logic:handle_sync(
                100,
                [#{<<"conv_key">> => <<"c2c:100:200">>, <<"seq">> => 0}],
                9999
            ),
            ?assertMatch(#{<<"results">> := []}, Result)
        end
    ).

handle_sync_empty_cursors_returns_empty_test_() ->
    ?TEST_SIMPLE(fun() ->
        Result = msg_c2s_logic:handle_sync(100, [], 50),
        ?assertEqual(#{<<"results">> => []}, Result)
    end).

handle_sync_skips_empty_history_test_() ->
    ?WITH_MECKS(
        [
            {msg_archive_ds, [
                {'history_batch', 2, fun(_Authed, _Limit) -> {ok, []} end}
            ]}
        ],
        fun() ->
            Result = msg_c2s_logic:handle_sync(
                100,
                [#{<<"conv_key">> => <<"c2c:100:200">>, <<"seq">> => 5}],
                50
            ),
            #{<<"results">> := Results} = Result,
            ?assertEqual([], Results)
        end
    ).

handle_sync_has_more_flag_test_() ->
    ?WITH_MECKS(
        [
            {msg_archive_ds, [
                {'history_batch', 2, fun(_Authed, Limit) ->
                    %% 返回刚好等于 limit 条数据，表示还有更多
                    Rows = [
                        #{
                            <<"conv_key">> => <<"c2c:100:200">>,
                            <<"conv_seq">> => I,
                            <<"from_id">> => 200,
                            <<"to_id">> => 100,
                            <<"payload">> => <<"msg">>
                        }
                     || I <- lists:seq(1, Limit)
                    ],
                    {ok, Rows}
                end}
            ]},
            {messaging_logic, [
                {'encode_history_msg', 2, fun(_Uid, Row) -> Row end},
                {'next_seq_from_rows', 2, fun(Rows, _Seq) ->
                    Last = lists:last(Rows),
                    maps:get(<<"conv_seq">>, Last, 0)
                end}
            ]}
        ],
        fun() ->
            Result = msg_c2s_logic:handle_sync(
                100,
                [#{<<"conv_key">> => <<"c2c:100:200">>, <<"seq">> => 0}],
                10
            ),
            #{<<"results">> := [First | _]} = Result,
            ?assertEqual(true, maps:get(<<"has_more">>, First))
        end
    ).

handle_sync_skips_unknown_conv_key_format_test_() ->
    ?TEST_SIMPLE(fun() ->
        Result = msg_c2s_logic:handle_sync(
            100,
            [#{<<"conv_key">> => <<"invalid:format">>, <<"seq">> => 0}],
            50
        ),
        ?assertEqual(#{<<"results">> => []}, Result)
    end).

handle_sync_non_list_cursors_returns_empty_test_() ->
    ?TEST_SIMPLE(fun() ->
        Result = msg_c2s_logic:handle_sync(100, not_a_list, 50),
        ?assertEqual(#{<<"results">> => []}, Result)
    end).

%% ===================================================================
%% SYNC-01（IMBOY_SYNC_V2_5_20261204/T06，PRD §9）：
%% 存储故障（群游标鉴权 / 归档批量查询）不得伪装为「无增量」空成功
%% ===================================================================

handle_sync_storage_failure_returns_explicit_retryable_error_test_() ->
    ?WITH_MECKS(
        [
            {msg_archive_ds, [
                {'history_batch', 2, fun(_Authed, _Limit) -> {error, {db_down, conn_refused}} end}
            ]},
            {elib_log, [
                {'internal_log', 4, fun(_, _, _, _) -> ok end},
                {'internal_log', 5, fun(_, _, _, _, _) -> ok end}
            ]}
        ],
        fun() ->
            Result = msg_c2s_logic:handle_sync(
                100,
                [#{<<"conv_key">> => <<"c2c:100:200">>, <<"seq">> => 5}],
                50
            ),
            %% 失败响应：与 message_read_ack 同款的扁平可重试错误，且不含 results 键——
            %% 调用方无法把它误读为「无增量」而推进游标（fail-closed）
            ?assertEqual(
                #{<<"error">> => <<"storage_unavailable">>, <<"retryable">> => true},
                Result
            ),
            ?assertNot(maps:is_key(<<"results">>, Result)),
            %% 完整错误元组必须进 logger 级错误日志（不得静默）
            ?assert(
                meck:called(
                    elib_log,
                    internal_log,
                    [
                        error,
                        [c2s_sync_history_batch_failed, {db_down, conn_refused}],
                        msg_c2s_logic,
                        '_'
                    ]
                )
            )
        end
    ).

%% 群游标鉴权的存储故障原先在 repo 层折叠成 denied → 游标被静默丢弃 → 全 c2g 请求
%% 短路成 {ok, []} → 回空成功且零日志（SYNC-01 的群会话残留面）。
handle_sync_c2g_authorization_storage_failure_is_not_empty_success_test_() ->
    ?WITH_MECKS(
        [
            {group_ds, [
                %% sync 必须走 strict 变体：回落到折叠版即回归本缺陷
                {'authorize_group_history', 2, fun(_Uid, _Gid) -> error(legacy_authorize_path) end},
                {'authorize_group_history_strict', 2, fun(_Uid, _Gid) ->
                    {error, {storage_unavailable, {db_down, conn_refused}}}
                end}
            ]},
            {msg_archive_ds, [
                {'history_batch', 2, fun(_Authed, _Limit) -> {ok, []} end}
            ]},
            {elib_log, [
                {'internal_log', 4, fun(_, _, _, _) -> ok end},
                {'internal_log', 5, fun(_, _, _, _, _) -> ok end}
            ]}
        ],
        fun() ->
            Result = msg_c2s_logic:handle_sync(
                100,
                [#{<<"conv_key">> => <<"c2g:500">>, <<"seq">> => 120}],
                50
            ),
            ?assertEqual(
                #{<<"error">> => <<"storage_unavailable">>, <<"retryable">> => true},
                Result
            ),
            %% 鉴权已失败：不得再以（可能被截短的）授权表查询归档
            ?assertEqual(0, meck:num_calls(msg_archive_ds, history_batch, 2)),
            ?assert(
                meck:called(
                    elib_log,
                    internal_log,
                    [
                        error,
                        [c2s_sync_authorize_failed, {db_down, conn_refused}],
                        msg_c2s_logic,
                        '_'
                    ]
                )
            )
        end
    ).

%% 混合请求同样整体失败：不能带着被静默丢掉的群游标返回部分成功
handle_sync_c2g_authorization_storage_failure_aborts_whole_request_test_() ->
    ?WITH_MECKS(
        [
            {group_ds, [
                {'authorize_group_history_strict', 2, fun(_Uid, _Gid) ->
                    {error, {storage_unavailable, timeout}}
                end}
            ]},
            {msg_archive_ds, [
                {'history_batch', 2, fun(_Authed, _Limit) -> {ok, []} end}
            ]},
            {elib_log, [
                {'internal_log', 4, fun(_, _, _, _) -> ok end},
                {'internal_log', 5, fun(_, _, _, _, _) -> ok end}
            ]}
        ],
        fun() ->
            Result = msg_c2s_logic:handle_sync(
                100,
                [
                    #{<<"conv_key">> => <<"c2c:100:200">>, <<"seq">> => 5},
                    #{<<"conv_key">> => <<"c2g:500">>, <<"seq">> => 120}
                ],
                50
            ),
            ?assertEqual(
                #{<<"error">> => <<"storage_unavailable">>, <<"retryable">> => true},
                Result
            ),
            ?assertEqual(0, meck:num_calls(msg_archive_ds, history_batch, 2))
        end
    ).

handle_sync_empty_success_distinct_from_failure_test_() ->
    ?WITH_MECKS(
        [
            {msg_archive_ds, [
                {'history_batch', 2, fun(_Authed, _Limit) -> {ok, []} end}
            ]}
        ],
        fun() ->
            Result = msg_c2s_logic:handle_sync(
                100,
                [#{<<"conv_key">> => <<"c2c:100:200">>, <<"seq">> => 5}],
                50
            ),
            %% 真空成功：results==[] 且无 error 键——与失败响应严格可区分（PRD §9）
            ?assertEqual(#{<<"results">> => []}, Result)
        end
    ).

c2s_sync_storage_failure_returns_error_payload_test_() ->
    ?WITH_MECKS(
        [
            {msg_archive_ds, [
                {'history_batch', 2, fun(_Authed, _Limit) -> {error, timeout} end}
            ]},
            {elib_log, [
                {'internal_log', 4, fun(_, _, _, _) -> ok end},
                {'internal_log', 5, fun(_, _, _, _, _) -> ok end}
            ]}
        ],
        fun() ->
            MsgId = <<"msg_sync_err">>,
            Data = #{
                <<"to">> => <<"sync">>,
                <<"payload">> => #{
                    <<"cursors">> => [#{<<"conv_key">> => <<"c2c:100:200">>, <<"seq">> => 0}],
                    <<"limit">> => 50
                }
            },
            {reply, Resp} = msg_c2s_logic:c2s(MsgId, 100, Data),
            ?assertEqual(<<"sync_resp">>, maps:get(<<"action">>, Resp)),
            Payload = maps:get(<<"payload">>, Resp),
            ?assertMatch(
                #{<<"error">> := <<"storage_unavailable">>, <<"retryable">> := true},
                Payload
            ),
            ?assertNot(maps:is_key(<<"results">>, Payload))
        end
    ).

%% ===================================================================
%% authorize_conv/2 单元测试（通过 handle_sync 间接测试）
%% ===================================================================

authorize_conv_c2c_min_uid_test_() ->
    %% 当前用户是 min uid (50 < 200)
    ?WITH_MECKS(
        [
            {msg_archive_ds, [
                {'history_batch', 2, fun(_Authed, _Limit) -> {ok, []} end}
            ]}
        ],
        fun() ->
            Result = msg_c2s_logic:handle_sync(
                50,
                [#{<<"conv_key">> => <<"c2c:50:200">>, <<"seq">> => 0}],
                50
            ),
            %% 不会返回消息（空历史），但不会被 authorize 拒绝
            ?assertMatch(#{<<"results">> := []}, Result)
        end
    ).

authorize_conv_c2c_max_uid_test_() ->
    %% 当前用户是 max uid
    ?WITH_MECKS(
        [
            {msg_archive_ds, [
                {'history_batch', 2, fun(_Authed, _Limit) -> {ok, []} end}
            ]}
        ],
        fun() ->
            Result = msg_c2s_logic:handle_sync(
                200,
                [#{<<"conv_key">> => <<"c2c:50:200">>, <<"seq">> => 0}],
                50
            ),
            ?assertMatch(#{<<"results">> := []}, Result)
        end
    ).

%% ===================================================================
%% c2s_client_ack/3 测试 - 客户端确认 C2S 投递消息
%% ===================================================================

c2s_client_ack_with_valid_params_succeeds_test_() ->
    ?WITH_MECKS(
        [
            {msg_ack_logic, [
                {'client_ack', 4, fun(_Type, _MsgId, _Uid, _DID) -> ok end}
            ]}
        ],
        fun() ->
            MsgId = <<"msg_123">>,
            CurrentUid = 123,
            DID = <<"device_456">>,

            Result = msg_c2s_logic:c2s_client_ack(MsgId, CurrentUid, DID),
            ?assertEqual(ok, Result)
        end
    ).

c2s_client_ack_with_empty_did_succeeds_test_() ->
    ?WITH_MECKS(
        [
            {msg_ack_logic, [
                {'client_ack', 4, fun(_Type, _MsgId, _Uid, _DID) -> ok end}
            ]}
        ],
        fun() ->
            MsgId = <<"msg_123">>,
            CurrentUid = 123,
            DID = <<>>,

            Result = msg_c2s_logic:c2s_client_ack(MsgId, CurrentUid, DID),
            ?assertEqual(ok, Result)
        end
    ).

%% ===================================================================
%% c2s_to_external/5 测试 - C2S 消息发送到外部服务
%% ===================================================================

c2s_to_external_with_valid_data_succeeds_test_() ->
    ?WITH_MECKS(
        [
            {elib_dt, [
                {'to_rfc3339', 1, fun(_Ts) -> <<"2024-01-01T00:00:00Z">> end},
                {'millisecond', 0, fun() -> 1704067200000 end}
            ]},
            {msg_c2s_ds, [
                {'write_topic', 6, fun(_Type, _TopicId, _Uid, _To, _Title, _CreatedAt) -> ok end}
            ]},
            {msg_store_ds, [
                {'stage', 10, fun(
                    _Type,
                    _MsgId,
                    _MsgType,
                    _Action,
                    _E2ee,
                    _Payload,
                    _FromId,
                    _ToId,
                    _CreatedAt,
                    _UpdatedAt
                ) ->
                    {ok, new}
                end},
                {'enqueue', 3, fun(_Type, _MsgId, _Data) -> ok end}
            ]},
            {qianfan_api, [
                {'create_chat', 3, fun(_Uid, _Text, _Opts) ->
                    #{<<"result">> => <<"AI 响应内容"/utf8>>}
                end}
            ]},
            {message_ds, [
                {'send_next', 4, fun(_Uid, _MsgId, _Msg, _MsLi) -> ok end}
            ]},
            {elib_str, [
                {'replace_single_quote', 1, fun(Text) -> Text end}
            ]},
            {jsone, [
                {'encode', 2, fun(_Map, _Opts) -> <<"{\"encoded\":\"json\"}">> end}
            ]},
            {elib_retry_config, [
                {'intervals', 1, fun(_Type) -> [2000, 5000, 7000, 11000] end}
            ]}
        ],
        fun() ->
            MsgId = <<"msg_123">>,
            CurrentUid = 123,
            To = <<"bot_qian_fan">>,
            Payload = #{
                <<"text">> => <<"你好"/utf8>>,
                <<"topic_id">> => 1,
                <<"topic_title">> => <<"测试主题"/utf8>>
            },
            Data = #{
                <<"payload">> => Payload,
                <<"created_at">> => 1704067200000
            },
            ApiCallback = fun(_Uid, _Text, _Opts) ->
                #{<<"result">> => <<"AI 响应"/utf8>>}
            end,

            Result = msg_c2s_logic:c2s_to_external(MsgId, CurrentUid, To, Data, ApiCallback),
            ?assertEqual(ok, Result)
        end
    ).

c2s_to_external_with_stage_failure_fails_test_() ->
    ?WITH_MECKS(
        [
            {elib_log, [
                {'internal_log', 4, fun(_, _, _, _) -> ok end},
                {'internal_log', 5, fun(_, _, _, _, _) -> ok end}
            ]},
            {elib_dt, [
                {'to_rfc3339', 1, fun(_Ts) -> <<"2024-01-01T00:00:00Z">> end},
                {'millisecond', 0, fun() -> 1704067200000 end}
            ]},
            {msg_c2s_ds, [
                {'write_topic', 6, fun(_Type, _TopicId, _Uid, _To, _Title, _CreatedAt) -> ok end}
            ]},
            {msg_store_ds, [
                {'stage', 10, fun(
                    _Type,
                    _MsgId,
                    _MsgType,
                    _Action,
                    _E2ee,
                    _Payload,
                    _FromId,
                    _ToId,
                    _CreatedAt,
                    _UpdatedAt
                ) ->
                    error
                end}
            ]},
            {message_ds, [
                {'assemble_s2c', 3, fun(_MsgId, _Code, _Msg) ->
                    #{<<"type">> => <<"S2C">>, <<"code">> => <<"internal_error">>}
                end}
            ]},
            {jsone, [
                {'encode', 2, fun(_Map, _Opts) -> <<"{\"encoded\":\"json\"}">> end}
            ]}
        ],
        fun() ->
            MsgId = <<"msg_123">>,
            CurrentUid = 123,
            To = <<"bot_qian_fan">>,
            Payload = #{
                <<"text">> => <<"测试消息"/utf8>>, <<"topic_id">> => 0, <<"topic_title">> => <<>>
            },
            Data = #{
                <<"payload">> => Payload,
                <<"created_at">> => 1704067200000
            },
            ApiCallback = fun(_Uid, _Text, _Opts) ->
                #{<<"result">> => <<"响应"/utf8>>}
            end,

            Result = msg_c2s_logic:c2s_to_external(MsgId, CurrentUid, To, Data, ApiCallback),
            ?assertMatch({reply, #{<<"type">> := <<"S2C">>}}, Result)
        end
    ).

c2s_to_external_with_topic_id_succeeds_test_() ->
    ?WITH_MECKS(
        [
            {elib_dt, [
                {'to_rfc3339', 1, fun(_Ts) -> <<"2024-01-01T00:00:00Z">> end},
                {'millisecond', 0, fun() -> 1704067200000 end}
            ]},
            {msg_c2s_ds, [
                {'write_topic', 6, fun(_Type, _TopicId, _Uid, _To, _Title, _CreatedAt) -> ok end}
            ]},
            {msg_store_ds, [
                {'stage', 10, fun(
                    _Type,
                    _MsgId,
                    _MsgType,
                    _Action,
                    _E2ee,
                    _Payload,
                    _FromId,
                    _ToId,
                    _CreatedAt,
                    _UpdatedAt
                ) ->
                    {ok, new}
                end},
                {'enqueue', 3, fun(_Type, _MsgId, _Data) -> ok end}
            ]},
            {qianfan_api, [
                {'create_chat', 3, fun(_Uid, _Text, _Opts) ->
                    #{<<"result">> => <<"主题 AI 响应"/utf8>>}
                end}
            ]},
            {message_ds, [
                {'send_next', 4, fun(_Uid, _MsgId, _Msg, _MsLi) -> ok end}
            ]},
            {elib_str, [
                {'replace_single_quote', 1, fun(Text) -> Text end}
            ]},
            {jsone, [
                {'encode', 2, fun(_Map, _Opts) -> <<"{\"encoded\":\"json\"}">> end}
            ]},
            {elib_retry_config, [
                {'intervals', 1, fun(_Type) -> [2000, 5000, 7000, 11000] end}
            ]}
        ],
        fun() ->
            MsgId = <<"msg_123">>,
            CurrentUid = 123,
            To = <<"bot_qian_fan">>,
            TopicId = 12345,
            TopicTitle = <<"AI 对话主题"/utf8>>,
            Payload = #{
                <<"text">> => <<"继续讨论"/utf8>>,
                <<"topic_id">> => TopicId,
                <<"topic_title">> => TopicTitle
            },
            Data = #{
                <<"payload">> => Payload,
                <<"created_at">> => 1704067200000
            },
            ApiCallback = fun(_Uid, _Text, _Opts) ->
                #{<<"result">> => <<"继续讨论的响应"/utf8>>}
            end,

            Result = msg_c2s_logic:c2s_to_external(MsgId, CurrentUid, To, Data, ApiCallback),
            ?assertEqual(ok, Result)
        end
    ).

c2s_to_external_without_topic_succeeds_test_() ->
    ?WITH_MECKS(
        [
            {elib_dt, [
                {'to_rfc3339', 1, fun(_Ts) -> <<"2024-01-01T00:00:00Z">> end},
                {'millisecond', 0, fun() -> 1704067200000 end}
            ]},
            {msg_c2s_ds, [
                {'write_topic', 6, fun(_Type, _TopicId, _Uid, _To, _Title, _CreatedAt) -> ok end}
            ]},
            {msg_store_ds, [
                {'stage', 10, fun(
                    _Type,
                    _MsgId,
                    _MsgType,
                    _Action,
                    _E2ee,
                    _Payload,
                    _FromId,
                    _ToId,
                    _CreatedAt,
                    _UpdatedAt
                ) ->
                    {ok, new}
                end},
                {'enqueue', 3, fun(_Type, _MsgId, _Data) -> ok end}
            ]},
            {qianfan_api, [
                {'create_chat', 3, fun(_Uid, _Text, _Opts) ->
                    #{<<"result">> => <<"无主题 AI 响应"/utf8>>}
                end}
            ]},
            {message_ds, [
                {'send_next', 4, fun(_Uid, _MsgId, _Msg, _MsLi) -> ok end}
            ]},
            {elib_str, [
                {'replace_single_quote', 1, fun(Text) -> Text end}
            ]},
            {jsone, [
                {'encode', 2, fun(_Map, _Opts) -> <<"{\"encoded\":\"json\"}">> end}
            ]},
            {elib_retry_config, [
                {'intervals', 1, fun(_Type) -> [2000, 5000, 7000, 11000] end}
            ]}
        ],
        fun() ->
            MsgId = <<"msg_123">>,
            CurrentUid = 123,
            To = <<"bot_qian_fan">>,
            Payload = #{
                <<"text">> => <<"简单问题"/utf8>>, <<"topic_id">> => 0, <<"topic_title">> => <<>>
            },
            Data = #{
                <<"payload">> => Payload,
                <<"created_at">> => 1704067200000
            },
            ApiCallback = fun(_Uid, _Text, _Opts) ->
                #{<<"result">> => <<"简单回答"/utf8>>}
            end,

            Result = msg_c2s_logic:c2s_to_external(MsgId, CurrentUid, To, Data, ApiCallback),
            ?assertEqual(ok, Result)
        end
    ).

%% ===================================================================
%% 边界条件测试
%% ===================================================================

c2s_with_empty_msg_id_test_() ->
    ?WITH_MECKS(
        [
            {message_ds, [
                {'assemble_s2c', 3, fun(_MsgId, _Code, _Msg) ->
                    #{<<"type">> => <<"S2C">>, <<"code">> => <<"c2s_unsupported">>}
                end}
            ]}
        ],
        fun() ->
            MsgId = <<>>,
            CurrentUid = 123,
            Data = #{<<"to">> => <<"unknown_bot">>},

            Result = msg_c2s_logic:c2s(MsgId, CurrentUid, Data),
            % 空消息 ID 应该被处理
            ?assert(is_atom(Result) orelse is_tuple(Result))
        end
    ).

c2s_with_empty_to_field_fails_test_() ->
    ?WITH_MECKS(
        [
            {message_ds, [
                {'assemble_s2c', 3, fun(_MsgId, _Code, _Msg) ->
                    #{<<"type">> => <<"S2C">>, <<"code">> => <<"c2s_unsupported">>}
                end}
            ]}
        ],
        fun() ->
            MsgId = <<"msg_123">>,
            CurrentUid = 123,
            Data = #{<<"to">> => <<>>},

            Result = msg_c2s_logic:c2s(MsgId, CurrentUid, Data),
            % 空 to 字段应该返回不支持的消息
            ?assertMatch({reply, #{<<"type">> := <<"S2C">>}}, Result)
        end
    ).

c2s_to_external_with_empty_text_succeeds_test_() ->
    ?WITH_MECKS(
        [
            {elib_dt, [
                {'to_rfc3339', 1, fun(_Ts) -> <<"2024-01-01T00:00:00Z">> end},
                {'millisecond', 0, fun() -> 1704067200000 end}
            ]},
            {msg_c2s_ds, [
                {'write_topic', 6, fun(_Type, _TopicId, _Uid, _To, _Title, _CreatedAt) -> ok end}
            ]},
            {msg_store_ds, [
                {'stage', 10, fun(
                    _Type,
                    _MsgId,
                    _MsgType,
                    _Action,
                    _E2ee,
                    _Payload,
                    _FromId,
                    _ToId,
                    _CreatedAt,
                    _UpdatedAt
                ) ->
                    {ok, new}
                end},
                {'enqueue', 3, fun(_Type, _MsgId, _Data) -> ok end}
            ]},
            {qianfan_api, [
                {'create_chat', 3, fun(_Uid, _Text, _Opts) ->
                    #{<<"result">> => <<"空文本响应"/utf8>>}
                end}
            ]},
            {message_ds, [
                {'send_next', 4, fun(_Uid, _MsgId, _Msg, _MsLi) -> ok end}
            ]},
            {elib_str, [
                {'replace_single_quote', 1, fun(Text) -> Text end}
            ]},
            {jsone, [
                {'encode', 2, fun(_Map, _Opts) -> <<"{\"encoded\":\"json\"}">> end}
            ]},
            {elib_retry_config, [
                {'intervals', 1, fun(_Type) -> [2000, 5000, 7000, 11000] end}
            ]}
        ],
        fun() ->
            MsgId = <<"msg_123">>,
            CurrentUid = 123,
            To = <<"bot_qian_fan">>,
            Payload = #{<<"text">> => <<>>, <<"topic_id">> => 0, <<"topic_title">> => <<>>},
            Data = #{
                <<"payload">> => Payload,
                <<"created_at">> => 1704067200000
            },
            ApiCallback = fun(_Uid, _Text, _Opts) ->
                #{<<"result">> => <<"请提供问题"/utf8>>}
            end,

            Result = msg_c2s_logic:c2s_to_external(MsgId, CurrentUid, To, Data, ApiCallback),
            ?assertEqual(ok, Result)
        end
    ).

c2s_to_external_with_unicode_text_succeeds_test_() ->
    ?WITH_MECKS(
        [
            {elib_dt, [
                {'to_rfc3339', 1, fun(_Ts) -> <<"2024-01-01T00:00:00Z">> end},
                {'millisecond', 0, fun() -> 1704067200000 end}
            ]},
            {msg_c2s_ds, [
                {'write_topic', 6, fun(_Type, _TopicId, _Uid, _To, _Title, _CreatedAt) -> ok end}
            ]},
            {msg_store_ds, [
                {'stage', 10, fun(
                    _Type,
                    _MsgId,
                    _MsgType,
                    _Action,
                    _E2ee,
                    _Payload,
                    _FromId,
                    _ToId,
                    _CreatedAt,
                    _UpdatedAt
                ) ->
                    {ok, new}
                end},
                {'enqueue', 3, fun(_Type, _MsgId, _Data) -> ok end}
            ]},
            {qianfan_api, [
                {'create_chat', 3, fun(_Uid, _Text, _Opts) ->
                    #{<<"result">> => <<"Unicode 响应 🚀🎉"/utf8>>}
                end}
            ]},
            {message_ds, [
                {'send_next', 4, fun(_Uid, _MsgId, _Msg, _MsLi) -> ok end}
            ]},
            {elib_str, [
                {'replace_single_quote', 1, fun(Text) -> Text end}
            ]},
            {jsone, [
                {'encode', 2, fun(_Map, _Opts) -> <<"{\"encoded\":\"json\"}">> end}
            ]},
            {elib_retry_config, [
                {'intervals', 1, fun(_Type) -> [2000, 5000, 7000, 11000] end}
            ]}
        ],
        fun() ->
            MsgId = <<"msg_123">>,
            CurrentUid = 123,
            To = <<"bot_qian_fan">>,
            Payload = #{
                <<"text">> => <<"你好，世界！🌍"/utf8>>, <<"topic_id">> => 0, <<"topic_title">> => <<>>
            },
            Data = #{
                <<"payload">> => Payload,
                <<"created_at">> => 1704067200000
            },
            ApiCallback = fun(_Uid, _Text, _Opts) ->
                #{<<"result">> => <<"收到！🎉"/utf8>>}
            end,

            Result = msg_c2s_logic:c2s_to_external(MsgId, CurrentUid, To, Data, ApiCallback),
            ?assertEqual(ok, Result)
        end
    ).

%% ===================================================================
%% 错误处理测试
%% ===================================================================

c2s_with_invalid_data_structure_test_() ->
    ?WITH_MECKS(
        [
            {message_ds, [
                {'assemble_s2c', 3, fun(_MsgId, _Code, _Msg) ->
                    #{<<"type">> => <<"S2C">>, <<"code">> => <<"c2s_unsupported">>}
                end}
            ]}
        ],
        fun() ->
            MsgId = <<"msg_123">>,
            CurrentUid = 123,
            % 空数据，缺少 to 字段
            Data = #{},

            % 由于缺少 to 字段，会抛出 badkey 错误
            try
                msg_c2s_logic:c2s(MsgId, CurrentUid, Data),
                ?assert(false, "Expected badkey error")
            catch
                error:{badkey, _} ->
                    ?assert(true)
            end
        end
    ).

c2s_to_external_with_missing_payload_test_() ->
    ?WITH_MECKS(
        [
            {elib_dt, [
                {'to_rfc3339', 1, fun(_Ts) -> <<"2024-01-01T00:00:00Z">> end}
            ]}
        ],
        fun() ->
            MsgId = <<"msg_123">>,
            CurrentUid = 123,
            To = <<"bot_qian_fan">>,
            % 缺少 payload
            Data = #{<<"created_at">> => 1704067200000},
            ApiCallback = fun(_Uid, _Text, _Opts) ->
                #{<<"result">> => <<"响应"/utf8>>}
            end,

            % 由于缺少 payload 字段，会抛出 badkey 错误
            try
                msg_c2s_logic:c2s_to_external(MsgId, CurrentUid, To, Data, ApiCallback),
                ?assert(false, "Expected badkey error")
            catch
                error:{badkey, _} ->
                    ?assert(true)
            end
        end
    ).

c2s_to_external_with_missing_text_in_payload_test_() ->
    ?WITH_MECKS(
        [
            {elib_dt, [
                {'to_rfc3339', 1, fun(_Ts) -> <<"2024-01-01T00:00:00Z">> end}
            ]}
        ],
        fun() ->
            MsgId = <<"msg_123">>,
            CurrentUid = 123,
            To = <<"bot_qian_fan">>,
            % 缺少 text 字段
            Payload = #{<<"topic_id">> => 0},
            Data = #{
                <<"payload">> => Payload,
                <<"created_at">> => 1704067200000
            },
            ApiCallback = fun(_Uid, _Text, _Opts) ->
                #{<<"result">> => <<"响应"/utf8>>}
            end,

            % 由于缺少 text 字段，会抛出 badkey 错误
            try
                msg_c2s_logic:c2s_to_external(MsgId, CurrentUid, To, Data, ApiCallback),
                ?assert(false, "Expected badkey error")
            catch
                error:{badkey, _} ->
                    ?assert(true)
            end
        end
    ).

%% ===================================================================
%% 特殊场景测试
%% ===================================================================

c2s_with_special_characters_in_bot_name_deprecated_test_() ->
    ?WITH_MECKS(
        [],
        fun() ->
            MsgId = <<"msg_123">>,
            CurrentUid = 123,
            Data = #{<<"to">> => <<"bot_with-special_char.name">>},

            Result = msg_c2s_logic:c2s(MsgId, CurrentUid, Data),
            ?assertMatch({reply, #{<<"action">> := <<"bot_prefix_deprecated">>}}, Result)
        end
    ).

c2s_client_ack_with_binary_did_test_() ->
    ?WITH_MECKS(
        [
            {msg_ack_logic, [
                {'client_ack', 4, fun(_Type, _MsgId, _Uid, _DID) -> ok end}
            ]}
        ],
        fun() ->
            MsgId = <<"msg_123">>,
            CurrentUid = 123,
            DID = <<"device_abc123_xyz">>,

            Result = msg_c2s_logic:c2s_client_ack(MsgId, CurrentUid, DID),
            ?assertEqual(ok, Result)
        end
    ).

c2s_to_external_with_large_topic_id_test_() ->
    ?WITH_MECKS(
        [
            {elib_dt, [
                {'to_rfc3339', 1, fun(_Ts) -> <<"2024-01-01T00:00:00Z">> end},
                {'millisecond', 0, fun() -> 1704067200000 end}
            ]},
            {msg_c2s_ds, [
                {'write_topic', 6, fun(_Type, _TopicId, _Uid, _To, _Title, _CreatedAt) -> ok end}
            ]},
            {msg_store_ds, [
                {'stage', 10, fun(
                    _Type,
                    _MsgId,
                    _MsgType,
                    _Action,
                    _E2ee,
                    _Payload,
                    _FromId,
                    _ToId,
                    _CreatedAt,
                    _UpdatedAt
                ) ->
                    {ok, new}
                end},
                {'enqueue', 3, fun(_Type, _MsgId, _Data) -> ok end}
            ]},
            {qianfan_api, [
                {'create_chat', 3, fun(_Uid, _Text, _Opts) ->
                    #{<<"result">> => <<"大主题 ID 响应"/utf8>>}
                end}
            ]},
            {message_ds, [
                {'send_next', 4, fun(_Uid, _MsgId, _Msg, _MsLi) -> ok end}
            ]},
            {elib_str, [
                {'replace_single_quote', 1, fun(Text) -> Text end}
            ]},
            {jsone, [
                {'encode', 2, fun(_Map, _Opts) -> <<"{\"encoded\":\"json\"}">> end}
            ]},
            {elib_retry_config, [
                {'intervals', 1, fun(_Type) -> [2000, 5000, 7000, 11000] end}
            ]}
        ],
        fun() ->
            MsgId = <<"msg_123">>,
            CurrentUid = 123,
            To = <<"bot_qian_fan">>,
            LargeTopicId = 999999999,
            Payload = #{
                <<"text">> => <<"大主题 ID 消息"/utf8>>,
                <<"topic_id">> => LargeTopicId,
                <<"topic_title">> => <<"大主题"/utf8>>
            },
            Data = #{
                <<"payload">> => Payload,
                <<"created_at">> => 1704067200000
            },
            ApiCallback = fun(_Uid, _Text, _Opts) ->
                #{<<"result">> => <<"响应"/utf8>>}
            end,

            Result = msg_c2s_logic:c2s_to_external(MsgId, CurrentUid, To, Data, ApiCallback),
            ?assertEqual(ok, Result)
        end
    ).

c2s_to_external_with_long_topic_title_test_() ->
    ?WITH_MECKS(
        [
            {elib_dt, [
                {'to_rfc3339', 1, fun(_Ts) -> <<"2024-01-01T00:00:00Z">> end},
                {'millisecond', 0, fun() -> 1704067200000 end}
            ]},
            {msg_c2s_ds, [
                {'write_topic', 6, fun(_Type, _TopicId, _Uid, _To, _Title, _CreatedAt) -> ok end}
            ]},
            {msg_store_ds, [
                {'stage', 10, fun(
                    _Type,
                    _MsgId,
                    _MsgType,
                    _Action,
                    _E2ee,
                    _Payload,
                    _FromId,
                    _ToId,
                    _CreatedAt,
                    _UpdatedAt
                ) ->
                    {ok, new}
                end},
                {'enqueue', 3, fun(_Type, _MsgId, _Data) -> ok end}
            ]},
            {qianfan_api, [
                {'create_chat', 3, fun(_Uid, _Text, _Opts) ->
                    #{<<"result">> => <<"长主题标题响应"/utf8>>}
                end}
            ]},
            {message_ds, [
                {'send_next', 4, fun(_Uid, _MsgId, _Msg, _MsLi) -> ok end}
            ]},
            {elib_str, [
                {'replace_single_quote', 1, fun(Text) -> Text end}
            ]},
            {jsone, [
                {'encode', 2, fun(_Map, _Opts) -> <<"{\"encoded\":\"json\"}">> end}
            ]},
            {elib_retry_config, [
                {'intervals', 1, fun(_Type) -> [2000, 5000, 7000, 11000] end}
            ]}
        ],
        fun() ->
            MsgId = <<"msg_123">>,
            CurrentUid = 123,
            To = <<"bot_qian_fan">>,
            % 构造超长标题
            LongTitle = binary:copy(<<"非常长的主题标题"/utf8>>, 100),
            Payload = #{
                <<"text">> => <<"消息"/utf8>>, <<"topic_id">> => 1, <<"topic_title">> => LongTitle
            },
            Data = #{
                <<"payload">> => Payload,
                <<"created_at">> => 1704067200000
            },
            ApiCallback = fun(_Uid, _Text, _Opts) ->
                #{<<"result">> => <<"响应"/utf8>>}
            end,

            Result = msg_c2s_logic:c2s_to_external(MsgId, CurrentUid, To, Data, ApiCallback),
            ?assertEqual(ok, Result)
        end
    ).

%% ===================================================================
%% UTF-8 编码测试
%% ===================================================================

c2s_to_external_with_utf8_text_succeeds_test_() ->
    ?WITH_MECKS(
        [
            {elib_dt, [
                {'to_rfc3339', 1, fun(_Ts) -> <<"2024-01-01T00:00:00Z">> end},
                {'millisecond', 0, fun() -> 1704067200000 end}
            ]},
            {msg_c2s_ds, [
                {'write_topic', 6, fun(_Type, _TopicId, _Uid, _To, _Title, _CreatedAt) -> ok end}
            ]},
            {msg_store_ds, [
                {'stage', 10, fun(
                    _Type,
                    _MsgId,
                    _MsgType,
                    _Action,
                    _E2ee,
                    _Payload,
                    _FromId,
                    _ToId,
                    _CreatedAt,
                    _UpdatedAt
                ) ->
                    {ok, new}
                end},
                {'enqueue', 3, fun(_Type, _MsgId, _Data) -> ok end}
            ]},
            {qianfan_api, [
                {'create_chat', 3, fun(_Uid, _Text, _Opts) ->
                    #{<<"result">> => <<"中文响应"/utf8>>}
                end}
            ]},
            {message_ds, [
                {'send_next', 4, fun(_Uid, _MsgId, _Msg, _MsLi) -> ok end}
            ]},
            {elib_str, [
                {'replace_single_quote', 1, fun(Text) -> Text end}
            ]},
            {jsone, [
                {'encode', 2, fun(_Map, _Opts) -> <<"{\"encoded\":\"json\"}">> end}
            ]},
            {elib_retry_config, [
                {'intervals', 1, fun(_Type) -> [2000, 5000, 7000, 11000] end}
            ]}
        ],
        fun() ->
            MsgId = <<"msg_123">>,
            CurrentUid = 123,
            To = <<"bot_qian_fan">>,
            Payload = #{
                <<"text">> => <<"你好，这是一条中文消息"/utf8>>, <<"topic_id">> => 0, <<"topic_title">> => <<>>
            },
            Data = #{
                <<"payload">> => Payload,
                <<"created_at">> => 1704067200000
            },
            ApiCallback = fun(_Uid, _Text, _Opts) ->
                #{<<"result">> => <<"收到，我会用中文回复"/utf8>>}
            end,

            Result = msg_c2s_logic:c2s_to_external(MsgId, CurrentUid, To, Data, ApiCallback),
            ?assertEqual(ok, Result)
        end
    ).

%% ===================================================================
%% BE-02（IMBOY_MASTER_V2_2_20261118）补齐断言（逻辑层，mock 口径与邻测一致）
%% ===================================================================

c2s_client_ack_duplicate_calls_idempotent_test_() ->
    ?WITH_MECKS(
        [
            {msg_ack_logic, [
                {'client_ack', 4, fun(_Type, _MsgId, _Uid, _DID) -> ok end}
            ]}
        ],
        fun() ->
            MsgId = <<"msg_ack_dup">>,
            CurrentUid = 321,
            DID = <<"device_dup">>,
            %% 重试/重复 ACK：两次同参调用均成功，底层各收到一次同参 client_ack
            ?assertEqual(ok, msg_c2s_logic:c2s_client_ack(MsgId, CurrentUid, DID)),
            ?assertEqual(ok, msg_c2s_logic:c2s_client_ack(MsgId, CurrentUid, DID)),
            ?assertEqual(
                2, meck:num_calls(msg_ack_logic, client_ack, [<<"c2s">>, MsgId, CurrentUid, DID])
            ),
            %% 底层幂等由 msg_delivery_repo 打标语义保证（真库覆盖见
            %% msg_safe_boundary_pg_tests 的归档/游标家族）；本断言钉住
            %% 逻辑层不因重复 ACK 产生第二类业务效果或报错。
            ?assert(meck:validate(msg_ack_logic))
        end
    ).

handle_sync_clamps_c2g_cursor_to_open_generation_test_() ->
    ?WITH_MECKS(
        [
            {group_ds, [
                {'authorize_group_history_strict', 2, fun(_Uid, _Gid) ->
                    {ok, #{generation_no => 2, start_seq => 10, end_seq => undefined}}
                end}
            ]},
            {msg_archive_ds, [
                {'history_batch', 2, fun(Authed, _Limit) ->
                    {ok, [#{<<"conv_key">> => <<"c2g:777">>, <<"capture">> => Authed}]}
                end}
            ]},
            {messaging_logic, [
                {'encode_history_msg', 2, fun(_Uid, R) -> R end},
                {'next_seq_from_rows', 2, fun(_Rows, Seq) -> Seq end}
            ]}
        ],
        fun() ->
            %% 成员世代 open：start_seq=10 → 客户端旧游标 0/3 均被钳到 9，
            %% 入群前历史（seq<=9）不可越权拉取
            Cursors = [#{<<"conv_key">> => <<"c2g:777">>, <<"seq">> => 3}],
            #{<<"results">> := [R]} = msg_c2s_logic:handle_sync(777, Cursors, 50),
            %% clamp：客户端旧游标 3 → max(3, start_seq-1)=9，下游以此查询
            ?assertEqual(9, maps:get(<<"next_seq">>, R)),
            ?assertEqual(
                1,
                meck:num_calls(msg_archive_ds, history_batch, [
                    [{<<"c2g:777">>, 9, {group_reader, 777, 777}}], 50
                ])
            )
        end
    ).

handle_sync_preserves_skipped_control_cursor_test_() ->
    ?WITH_MECKS(
        [
            {group_ds, [
                {'authorize_group_history_strict', 2, fun(100, 777) -> {ok, #{start_seq => 10}} end}
            ]},
            {msg_archive_ds, [
                {'history_batch', 2, fun([{<<"c2g:777">>, 9, {group_reader, 100, 777}}], 2) ->
                    {ok, [
                        #{
                            <<"conv_key">> => <<"c2g:777">>,
                            <<"conv_seq">> => 10,
                            history_action => group_edit_skipped
                        },
                        #{
                            <<"conv_key">> => <<"c2g:777">>,
                            <<"conv_seq">> => 11,
                            history_action => group_revoke_skipped
                        }
                    ]}
                end}
            ]}
        ],
        fun() ->
            Cursors = [#{<<"conv_key">> => <<"c2g:777">>, <<"seq">> => 3}],
            ?assertMatch(
                #{
                    <<"results">> := [
                        #{
                            <<"conv_key">> := <<"c2g:777">>,
                            <<"messages">> := [],
                            <<"next_seq">> := 11,
                            <<"has_more">> := true
                        }
                    ]
                },
                msg_c2s_logic:handle_sync(100, Cursors, 2)
            )
        end
    ).

handle_sync_drops_denied_c2g_session_test_() ->
    ?WITH_MECKS(
        [
            {group_ds, [
                {'authorize_group_history_strict', 2, fun(_Uid, _Gid) -> {error, denied} end}
            ]},
            {msg_archive_ds, [
                {'history_batch', 2, fun(_Authed, _Limit) -> {ok, []} end}
            ]}
        ],
        fun() ->
            %% deny fail-closed：该会话被整条丢弃，不进入下游查询
            Cursors = [#{<<"conv_key">> => <<"c2g:888">>, <<"seq">> => 0}],
            ?assertEqual(#{<<"results">> => []}, msg_c2s_logic:handle_sync(888, Cursors, 50)),
            %% deny 后 Authed=[]：批量查询仅以空授权表调用（fail-closed 下游零会话）
            ?assertEqual(1, meck:num_calls(msg_archive_ds, history_batch, [[], 50]))
        end
    ).
