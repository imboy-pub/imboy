-module(msg_forward_logic_tests).
-include_lib("eunit/include/eunit.hrl").
-include("eunit_setup.hrl").

%%%===================================================================
%%% @doc
%%% msg_forward_logic 模块的 EUnit 测试
%%%
%%% 目标：验证消息转发业务逻辑功能
%%% 覆盖：单聊→单聊、单聊→群聊、群聊→单聊、群聊→群聊、批量转发、权限验证
%%%===================================================================

%% ===================================================================
%% 单聊 → 单聊转发测试
%% ===================================================================

forward_c2c_to_c2c_with_valid_data_succeeds_test_() ->
    ?WITH_MECKS(
        [
            {msg_c2c_ds, [
                {'find_msg_by_id', 1, fun(_MsgId) ->
                    {ok, #{<<"from_id">> => 123, <<"to_id">> => 456, <<"msg_type">> => <<"text">>}}
                end}
            ]},
            {msg_c2c_logic, [
                {'c2c', 3, fun(_MsgId, _FromUid, _Data) -> ok end}
            ]},
            {friend_ds, [
                {'check_relationship', 2, fun(_ToId, _FromUid) -> {true, false} end}
            ]},
            {elib_uuid, [{'gen_v7', 0, fun() -> <<"018f0000-0000-7000-8000-000987654321">> end}]},
            {elib_dt, [
                {'millisecond', 0, fun() -> 1700000000000 end}
            ]},
            {msg_forward_ds, [
                {'save_forward_record', 8, fun(_, _, _, _, _, _, _, _) -> ok end}
            ]}
        ],
        fun() ->
            MsgIds = [<<"msg_123">>],
            FromUid = 123,
            ToId = 789,
            ToType = <<"c2c">>,

            Result = msg_forward_logic:forward(MsgIds, FromUid, ToId, ToType),
            ?assertMatch({ok, [_]}, Result)
        end
    ).

forward_c2c_payload_contains_to_field_test_() ->
    ?WITH_MECKS(
        [
            {msg_c2c_ds, [
                {'find_msg_by_id', 1, fun(_MsgId) ->
                    {ok, #{<<"from_id">> => 123, <<"to_id">> => 456, <<"msg_type">> => <<"text">>}}
                end}
            ]},
            {msg_c2c_logic, [
                {'c2c', 3, fun(_MsgId, _FromUid, Data) ->
                    ?assertEqual(true, maps:is_key(<<"to">>, Data)),
                    ok
                end}
            ]},
            {friend_ds, [
                {'check_relationship', 2, fun(_ToId, _FromUid) -> {true, false} end}
            ]},
            {elib_uuid, [{'gen_v7', 0, fun() -> <<"018f0000-0000-7000-8000-000987654321">> end}]},
            {elib_dt, [
                {'millisecond', 0, fun() -> 1700000000000 end}
            ]},
            {msg_forward_ds, [
                {'save_forward_record', 8, fun(_, _, _, _, _, _, _, _) -> ok end}
            ]}
        ],
        fun() ->
            MsgIds = [<<"msg_123">>],
            FromUid = 123,
            ToId = 789,
            ToType = <<"c2c">>,

            Result = msg_forward_logic:forward(MsgIds, FromUid, ToId, ToType),
            ?assertMatch({ok, [_]}, Result)
        end
    ).

forward_c2c_reply_rejected_returns_error_test_() ->
    ?WITH_MECKS(
        [
            {msg_c2c_ds, [
                {'find_msg_by_id', 1, fun(_MsgId) ->
                    {ok, #{<<"from_id">> => 123, <<"to_id">> => 456, <<"msg_type">> => <<"text">>}}
                end}
            ]},
            {msg_c2c_logic, [
                {'c2c', 3, fun(_MsgId, _FromUid, _Data) ->
                    {reply, #{<<"type">> => <<"C2C_ERROR">>}}
                end}
            ]},
            {friend_ds, [
                {'check_relationship', 2, fun(_ToId, _FromUid) -> {true, false} end}
            ]},
            {elib_uuid, [{'gen_v7', 0, fun() -> <<"018f0000-0000-7000-8000-000987654321">> end}]},
            {elib_dt, [
                {'millisecond', 0, fun() -> 1700000000000 end}
            ]}
        ],
        fun() ->
            MsgIds = [<<"msg_123">>],
            FromUid = 123,
            ToId = 789,
            ToType = <<"c2c">>,

            Result = msg_forward_logic:forward(MsgIds, FromUid, ToId, ToType),
            ?assertMatch({error, {forward_rejected, _}}, Result)
        end
    ).

forward_c2c_to_c2c_with_non_friend_fails_test_() ->
    ?WITH_MECKS(
        [
            {msg_c2c_ds, [
                {'find_msg_by_id', 1, fun(_MsgId) ->
                    {ok, #{<<"from_id">> => 123, <<"to_id">> => 456}}
                end}
            ]},
            {friend_ds, [
                {'check_relationship', 2, fun(_ToId, _FromUid) -> {false, false} end}
            ]}
        ],
        fun() ->
            MsgIds = [<<"msg_123">>],
            FromUid = 123,
            ToId = 789,
            ToType = <<"c2c">>,

            Result = msg_forward_logic:forward(MsgIds, FromUid, ToId, ToType),
            ?assertMatch({error, {not_friends, _}}, Result)
        end
    ).

%% ===================================================================
%% 单聊 → 群聊转发测试
%% ===================================================================

forward_c2c_to_c2g_with_valid_data_succeeds_test_() ->
    ?WITH_MECKS(
        [
            {msg_c2c_ds, [
                {'find_msg_by_id', 1, fun(_MsgId) ->
                    {ok, #{<<"from_id">> => 123, <<"to_id">> => 456, <<"msg_type">> => <<"text">>}}
                end}
            ]},
            {msg_c2g_logic, [
                {'c2g', 3, fun(_MsgId, _FromUid, _Data) -> ok end}
            ]},
            {group_ds, [
                {'is_member', 2, fun(_Uid, _Gid) -> true end}
            ]},
            {elib_uuid, [{'gen_v7', 0, fun() -> <<"018f0000-0000-7000-8000-000987654321">> end}]},
            {elib_dt, [
                {'millisecond', 0, fun() -> 1700000000000 end}
            ]},
            {msg_forward_ds, [
                {'save_forward_record', 8, fun(_, _, _, _, _, _, _, _) -> ok end}
            ]}
        ],
        fun() ->
            MsgIds = [<<"msg_123">>],
            FromUid = 123,
            ToId = 1001,
            ToType = <<"c2g">>,

            Result = msg_forward_logic:forward(MsgIds, FromUid, ToId, ToType),
            ?assertMatch({ok, [_]}, Result)
        end
    ).

forward_c2c_to_c2g_with_non_group_member_fails_test_() ->
    ?WITH_MECKS(
        [
            {msg_c2c_ds, [
                {'find_msg_by_id', 1, fun(_MsgId) ->
                    {ok, #{<<"from_id">> => 123, <<"to_id">> => 456}}
                end}
            ]},
            {group_ds, [
                {'is_member', 2, fun(_Uid, _Gid) -> false end}
            ]}
        ],
        fun() ->
            MsgIds = [<<"msg_123">>],
            FromUid = 123,
            ToId = 1001,
            ToType = <<"c2g">>,

            Result = msg_forward_logic:forward(MsgIds, FromUid, ToId, ToType),
            ?assertMatch({error, {not_group_member, _}}, Result)
        end
    ).

%% ===================================================================
%% 群聊 → 单聊转发测试
%% ===================================================================

forward_c2g_to_c2c_with_valid_data_succeeds_test_() ->
    ?WITH_MECKS(
        [
            {msg_c2c_ds, [
                {'find_msg_by_id', 1, fun(_MsgId) ->
                    {error, not_found}
                end}
            ]},
            {msg_c2g_ds, [
                {'timeline_find_body_by_msg_id', 1, fun(_MsgId) ->
                    {ok, [
                        #{
                            <<"from_id">> => 123,
                            <<"to_gid">> => 1001,
                            <<"msg_type">> => <<"text">>,
                            <<"payload">> => #{<<"text">> => <<"group hi"/utf8>>}
                        }
                    ]}
                end}
            ]},
            {group_ds, [
                {'is_member', 2, fun(_Uid, _Gid) -> true end}
            ]},
            {msg_c2c_logic, [
                {'c2c', 3, fun(_MsgId, _FromUid, _Data) -> ok end}
            ]},
            {friend_ds, [
                {'check_relationship', 2, fun(_ToId, _FromUid) -> {true, false} end}
            ]},
            {elib_uuid, [{'gen_v7', 0, fun() -> <<"018f0000-0000-7000-8000-000987654321">> end}]},
            {elib_dt, [
                {'millisecond', 0, fun() -> 1700000000000 end}
            ]},
            {msg_forward_ds, [
                {'source_group_visible', 3, fun(_, _, _) -> true end},
                {'save_forward_record', 8, fun(_, _, _, _, _, _, _, _) -> ok end}
            ]}
        ],
        fun() ->
            MsgIds = [<<"msg_123">>],
            FromUid = 123,
            ToId = 789,
            ToType = <<"c2c">>,

            Result = msg_forward_logic:forward(MsgIds, FromUid, ToId, ToType),
            ?assertMatch({ok, [_]}, Result)
        end
    ).

forward_c2g_to_c2c_without_group_membership_fails_test_() ->
    ?WITH_MECKS(
        [
            {msg_forward_ds, [{'source_group_visible', 3, fun(_, _, _) -> false end}]},
            {msg_c2c_ds, [
                {'find_msg_by_id', 1, fun(_MsgId) ->
                    {error, not_found}
                end}
            ]},
            {msg_c2g_ds, [
                {'timeline_find_body_by_msg_id', 1, fun(_MsgId) ->
                    {ok, [
                        #{<<"from_id">> => 999, <<"to_gid">> => 1001, <<"msg_type">> => <<"text">>}
                    ]}
                end}
            ]},
            {group_ds, [
                {'is_member', 2, fun(Uid, Gid) ->
                    ?assertEqual(123, Uid),
                    ?assertEqual(1001, Gid),
                    false
                end}
            ]},
            {friend_ds, [
                {'check_relationship', 2, fun(_ToId, _FromUid) -> {true, false} end}
            ]}
        ],
        fun() ->
            MsgIds = [<<"msg_123">>],
            FromUid = 123,
            ToId = 789,
            ToType = <<"c2c">>,

            Result = msg_forward_logic:forward(MsgIds, FromUid, ToId, ToType),
            ?assertMatch({error, {permission_denied, _}}, Result)
        end
    ).

forward_group_sender_not_in_original_recipient_snapshot_is_denied_test_() ->
    ?WITH_MECKS(
        [
            {msg_c2c_ds, [{'find_msg_by_id', 1, fun(_) -> {error, not_found} end}]},
            {msg_c2g_ds, [
                {'timeline_find_body_by_msg_id', 1, fun(_) ->
                    {ok, [
                        #{<<"from_id">> => 999, <<"to_gid">> => 1001, <<"msg_type">> => <<"text">>}
                    ]}
                end}
            ]},
            {msg_forward_ds, [
                {'source_group_visible', 3, fun(<<"msg_123">>, 1001, 123) -> false end}
            ]},
            {friend_ds, [{'check_relationship', 2, fun(_, _) -> {true, false} end}]}
        ],
        fun() ->
            ?assertMatch(
                {error, {permission_denied, _}},
                msg_forward_logic:forward([<<"msg_123">>], 123, 789, <<"c2c">>)
            )
        end
    ).

forward_original_group_sender_after_exit_fails_test_() ->
    ?WITH_MECKS(
        [
            {msg_forward_ds, [{'source_group_visible', 3, fun(_, _, _) -> false end}]},
            {msg_c2c_ds, [{'find_msg_by_id', 1, fun(_) -> {error, not_found} end}]},
            {msg_c2g_ds, [
                {'timeline_find_body_by_msg_id', 1, fun(_) ->
                    {ok, [
                        #{<<"from_id">> => 123, <<"to_gid">> => 1001, <<"msg_type">> => <<"text">>}
                    ]}
                end}
            ]},
            {group_ds, [{'is_member', 2, fun(123, 1001) -> false end}]},
            {friend_ds, [{'check_relationship', 2, fun(_, _) -> {true, false} end}]}
        ],
        fun() ->
            ?assertMatch(
                {error, {permission_denied, _}},
                msg_forward_logic:forward([<<"msg_123">>], 123, 789, <<"c2c">>)
            )
        end
    ).

%% ===================================================================
%% 群聊 → 群聊转发测试
%% ===================================================================

forward_c2g_to_c2g_with_valid_data_succeeds_test_() ->
    ?WITH_MECKS(
        [
            {msg_c2c_ds, [
                {'find_msg_by_id', 1, fun(_MsgId) ->
                    {error, not_found}
                end}
            ]},
            {msg_c2g_ds, [
                {'timeline_find_body_by_msg_id', 1, fun(_MsgId) ->
                    {ok, [
                        #{
                            <<"from_id">> => 123,
                            <<"to_gid">> => 1001,
                            <<"msg_type">> => <<"text">>,
                            <<"payload">> => #{<<"text">> => <<"group hi"/utf8>>}
                        }
                    ]}
                end}
            ]},
            {msg_c2g_logic, [
                {'c2g', 3, fun(_MsgId, _FromUid, _Data) -> ok end}
            ]},
            {group_ds, [
                {'is_member', 2, fun(_Uid, _Gid) -> true end}
            ]},
            {elib_uuid, [{'gen_v7', 0, fun() -> <<"018f0000-0000-7000-8000-000987654321">> end}]},
            {elib_dt, [
                {'millisecond', 0, fun() -> 1700000000000 end}
            ]},
            {msg_forward_ds, [
                {'source_group_visible', 3, fun(_, _, _) -> true end},
                {'save_forward_record', 8, fun(_, _, _, _, _, _, _, _) -> ok end}
            ]}
        ],
        fun() ->
            MsgIds = [<<"msg_123">>],
            FromUid = 123,
            ToId = 1002,
            ToType = <<"c2g">>,

            Result = msg_forward_logic:forward(MsgIds, FromUid, ToId, ToType),
            ?assertMatch({ok, [_]}, Result)
        end
    ).

%% ===================================================================
%% 批量转发测试
%% ===================================================================

forward_batch_messages_succeeds_test_() ->
    ?WITH_MECKS(
        [
            {msg_c2c_ds, [
                {'find_msg_by_id', 1, fun(_MsgId) ->
                    {ok, #{<<"from_id">> => 123, <<"to_id">> => 456, <<"msg_type">> => <<"text">>}}
                end}
            ]},
            {msg_c2c_logic, [
                {'c2c', 3, fun(_MsgId, _FromUid, _Data) -> ok end}
            ]},
            {friend_ds, [
                {'check_relationship', 2, fun(_ToId, _FromUid) -> {true, false} end}
            ]},
            {elib_uuid, [{'gen_v7', 0, fun() -> <<"018f0000-0000-7000-8000-000987654321">> end}]},
            {elib_dt, [
                {'millisecond', 0, fun() -> 1700000000000 end}
            ]},
            {msg_forward_ds, [
                {'save_forward_record', 8, fun(_, _, _, _, _, _, _, _) -> ok end}
            ]}
        ],
        fun() ->
            MsgIds = [<<"msg_123">>, <<"msg_124">>, <<"msg_125">>],
            FromUid = 123,
            ToId = 789,
            ToType = <<"c2c">>,

            Result = msg_forward_logic:forward(MsgIds, FromUid, ToId, ToType),
            ?assertMatch({ok, [_, _, _]}, Result)
        end
    ).

%% ===================================================================
%% 权限验证测试
%% ===================================================================

forward_with_permission_denied_fails_test_() ->
    ?WITH_MECKS(
        [
            {msg_c2c_ds, [
                {'find_msg_by_id', 1, fun(_MsgId) ->
                    {ok, #{<<"from_id">> => 999, <<"to_id">> => 888}}
                end}
            ]},
            {friend_ds, [
                {'check_relationship', 2, fun(_ToId, _FromUid) -> {true, false} end}
            ]}
        ],
        fun() ->
            MsgIds = [<<"msg_123">>],
            FromUid = 123,
            ToId = 789,
            ToType = <<"c2c">>,

            Result = msg_forward_logic:forward(MsgIds, FromUid, ToId, ToType),
            ?assertMatch({error, {permission_denied, _}}, Result)
        end
    ).

forward_msg_not_found_fails_test_() ->
    ?WITH_MECKS(
        [
            {msg_c2c_ds, [
                {'find_msg_by_id', 1, fun(_MsgId) ->
                    {error, not_found}
                end}
            ]},
            {msg_c2g_ds, [
                {'timeline_find_body_by_msg_id', 1, fun(_MsgId) ->
                    {ok, []}
                end}
            ]},
            {friend_ds, [
                {'check_relationship', 2, fun(_ToId, _FromUid) -> {true, false} end}
            ]}
        ],
        fun() ->
            MsgIds = [<<"non_existent_msg">>],
            FromUid = 123,
            ToId = 789,
            ToType = <<"c2c">>,

            Result = msg_forward_logic:forward(MsgIds, FromUid, ToId, ToType),
            ?assertMatch({error, {msg_not_found, _}}, Result)
        end
    ).

forward_rejects_chat_history_bundle_test_() ->
    ?WITH_MECKS(
        [
            {msg_c2c_ds, [
                {'find_msg_by_id', 1, fun(_MsgId) ->
                    {ok, #{
                        <<"from_id">> => 123,
                        <<"to_id">> => 456,
                        <<"msg_type">> => <<"chat_history_bundle">>,
                        <<"payload">> => #{
                            <<"bundle_version">> => 1,
                            <<"entries">> => []
                        }
                    }}
                end}
            ]},
            {msg_c2c_logic, [
                {'c2c', 3, fun(_MsgId, _FromUid, _Data) -> ok end}
            ]},
            {friend_ds, [
                {'check_relationship', 2, fun(_ToId, _FromUid) -> {true, false} end}
            ]}
        ],
        fun() ->
            %% S2 安全审查（2026-11-12）：bundle 由客户端按目标逐目标构建
            %% （合同 §1），服务端整体复刻会注入 §4 禁止字段族
            %% （original_msg_id）并使 256KiB 边界超限——必须稳定拒绝，
            %% 引导用户在目标会话内重新合并转发。
            Result = msg_forward_logic:forward([<<"msg_123">>], 123, 789, <<"c2c">>),
            ?assertMatch({error, {invalid_param, _}}, Result)
        end
    ).

%% ===================================================================
%% 边界条件测试
%% ===================================================================

forward_with_empty_msg_ids_fails_test_() ->
    ?TEST_SIMPLE(fun() ->
        MsgIds = [],
        FromUid = 123,
        ToId = 789,
        ToType = <<"c2c">>,

        Result = msg_forward_logic:forward(MsgIds, FromUid, ToId, ToType),
        ?assertMatch({error, {invalid_param, _}}, Result)
    end).

forward_with_invalid_to_type_fails_test_() ->
    ?TEST_SIMPLE(fun() ->
        MsgIds = [<<"msg_123">>],
        FromUid = 123,
        ToId = 789,
        ToType = <<"invalid_type">>,

        Result = msg_forward_logic:forward(MsgIds, FromUid, ToId, ToType),
        ?assertMatch({error, {invalid_param, _}}, Result)
    end).

%% ===================================================================
%% 发送失败必须反馈给调用方（不 mock 协议边界：真跑 msg_c2c_logic / msg_c2g_logic）
%% ===================================================================

%% c2c 发送被真实 msg_c2c_logic 拒绝（限流禁言 → 返回 {reply, ErrFrame}）
%% 调用方必须拿到失败，且不得落转发记录
forward_c2c_send_rejected_propagates_error_test_() ->
    ?WITH_MECKS(
        [
            {msg_c2c_ds, [
                {'find_msg_by_id', 1, fun(_MsgId) ->
                    {ok, #{<<"from_id">> => 123, <<"to_id">> => 456, <<"msg_type">> => <<"text">>}}
                end}
            ]},
            {friend_ds, [
                {'check_relationship', 2, fun(_ToId, _FromUid) -> {true, false} end}
            ]},
            %% 只 mock 限流器（非协议边界），msg_c2c_logic:c2c/3 走真实代码
            {msg_rate_logic, [
                {'check_and_record', 1, fun(_Uid) -> {error, muted} end}
            ]},
            {elib_uuid, [{'gen_v7', 0, fun() -> <<"018f0000-0000-7000-8000-000987654321">> end}]},
            {elib_dt, [
                {'millisecond', 0, fun() -> 1700000000000 end}
            ]},
            {msg_forward_ds, [
                {'save_forward_record', 8, fun(_, _, _, _, _, _, _, _) ->
                    erlang:error(forward_record_saved_but_message_not_sent)
                end}
            ]}
        ],
        fun() ->
            Result = msg_forward_logic:forward([<<"msg_123">>], 123, 789, <<"c2c">>),
            ?assertMatch({error, {forward_rejected, <<"rate_limited">>}}, Result),
            ?assertEqual([], drain_reply_frames())
        end
    ).

%% c2g 发送被真实 msg_c2g_logic 拒绝（群内禁言 → 带外 self() ! {reply, C2G_ERROR}）
%% 这是本次修复的核心：带外帧在 REST 进程里无人消费，调用方必须仍能拿到失败
forward_c2g_send_rejected_propagates_error_test_() ->
    ?WITH_MECKS(
        [
            {msg_c2c_ds, [
                {'find_msg_by_id', 1, fun(_MsgId) ->
                    {ok, #{<<"from_id">> => 123, <<"to_id">> => 456, <<"msg_type">> => <<"text">>}}
                end}
            ]},
            {group_ds, [
                {'is_member', 2, fun(_Uid, _Gid) -> true end}
            ]},
            %% msg_c2g_logic:c2g/3 走真实代码，使用全局限速拒绝分支验证带外错误帧
            {msg_rate_logic, [
                {'check_and_record', 1, fun(_Uid) -> {error, muted} end}
            ]},
            {elib_uuid, [{'gen_v7', 0, fun() -> <<"018f0000-0000-7000-8000-000987654321">> end}]},
            {elib_dt, [
                {'millisecond', 0, fun() -> 1700000000000 end}
            ]},
            {msg_forward_ds, [
                {'save_forward_record', 8, fun(_, _, _, _, _, _, _, _) ->
                    erlang:error(forward_record_saved_but_message_not_sent)
                end}
            ]}
        ],
        fun() ->
            Result = msg_forward_logic:forward([<<"msg_123">>], 123, 1001, <<"c2g">>),
            ?assertMatch({error, {forward_rejected, <<"Message rate limit exceeded">>}}, Result),
            %% 带外帧必须被消费掉，不留在进程邮箱里当死信
            ?assertEqual([], drain_reply_frames())
        end
    ).

%% 批量转发：一条发送失败时按条区分成败，而不是一个总的 ok
forward_batch_with_send_failure_returns_partial_test_() ->
    ?WITH_MECKS(
        [
            {msg_c2c_ds, [
                {'find_msg_by_id', 1, fun(_MsgId) ->
                    {ok, #{<<"from_id">> => 123, <<"to_id">> => 456, <<"msg_type">> => <<"text">>}}
                end}
            ]},
            {msg_c2c_logic, [
                {'c2c', 3, fun(_MsgId, _FromUid, Data) ->
                    %% 复刻真实契约：拒绝时返回 {reply, S2C 帧}
                    case maps:get(<<"payload">>, Data) of
                        #{<<"original_msg_id">> := <<"msg_124">>} ->
                            {reply, #{
                                <<"id">> => _MsgId,
                                <<"type">> => <<"S2C">>,
                                <<"action">> => <<"in_denylist">>
                            }};
                        _ ->
                            ok
                    end
                end}
            ]},
            {friend_ds, [
                {'check_relationship', 2, fun(_ToId, _FromUid) -> {true, false} end}
            ]},
            {elib_uuid, [{'gen_v7', 0, fun() -> <<"018f0000-0000-7000-8000-000987654321">> end}]},
            {elib_dt, [
                {'millisecond', 0, fun() -> 1700000000000 end}
            ]},
            {msg_forward_ds, [
                {'save_forward_record', 8, fun(_, _, _, _, _, _, _, _) -> ok end}
            ]}
        ],
        fun() ->
            MsgIds = [<<"msg_123">>, <<"msg_124">>, <<"msg_125">>],
            Result = msg_forward_logic:forward(MsgIds, 123, 789, <<"c2c">>),
            ?assertMatch(
                {partial, [_, _], [{<<"msg_124">>, {forward_rejected, <<"in_denylist">>}}]},
                Result
            )
        end
    ).

%% 取走进程邮箱里残留的 {reply, _}，用于断言"没有死信"
drain_reply_frames() ->
    receive
        {reply, Frame} -> [Frame | drain_reply_frames()]
    after 0 ->
        []
    end.

%% ===================================================================
%% 部分失败测试
%% ===================================================================

forward_partial_success_test_() ->
    ?WITH_MECKS(
        [
            {msg_c2c_ds, [
                {'find_msg_by_id', 1, fun(_MsgId) ->
                    case _MsgId of
                        <<"msg_123">> -> {ok, #{<<"from_id">> => 123, <<"to_id">> => 456}};
                        <<"msg_124">> -> {error, not_found};
                        <<"msg_125">> -> {ok, #{<<"from_id">> => 123, <<"to_id">> => 456}}
                    end
                end}
            ]},
            {msg_c2g_ds, [
                {'timeline_find_body_by_msg_id', 1, fun(<<"msg_124">>) -> {ok, []} end}
            ]},
            {msg_c2c_logic, [
                {'c2c', 3, fun(_MsgId, _FromUid, _Data) -> ok end}
            ]},
            {friend_ds, [
                {'check_relationship', 2, fun(_ToId, _FromUid) -> {true, false} end}
            ]},
            {elib_uuid, [{'gen_v7', 0, fun() -> <<"018f0000-0000-7000-8000-000987654321">> end}]},
            {elib_dt, [
                {'millisecond', 0, fun() -> 1700000000000 end}
            ]},
            {msg_forward_ds, [
                {'save_forward_record', 8, fun(_, _, _, _, _, _, _, _) -> ok end}
            ]}
        ],
        fun() ->
            MsgIds = [<<"msg_123">>, <<"msg_124">>, <<"msg_125">>],
            FromUid = 123,
            ToId = 789,
            ToType = <<"c2c">>,

            Result = msg_forward_logic:forward(MsgIds, FromUid, ToId, ToType),
            %% msg_124 查不到原消息：不能谎报整批 ok，必须按条区分
            ?assertMatch(
                {partial, [_, _], [{<<"msg_124">>, {msg_not_found, _}}]},
                Result
            )
        end
    ).

%% ===================================================================
%% 转发内容复刻（回归：旧实现丢正文 + 写未知类型 + 写控制 action）
%% ===================================================================

forward_copies_original_content_and_drops_control_action_test_() ->
    ?WITH_MECKS(
        [
            {msg_c2c_ds, [
                {'find_msg_by_id', 1, fun(_MsgId) ->
                    {ok, #{
                        <<"from_id">> => 123,
                        <<"to_id">> => 456,
                        <<"msg_type">> => <<"text">>,
                        %% epgsql 读 jsonb 得到的是原文 binary
                        <<"payload">> => <<"{\"text\":\"hello\"}">>,
                        <<"e2ee">> => null
                    }}
                end}
            ]},
            {msg_c2c_logic, [
                {'c2c', 3, fun(_MsgId, _FromUid, Data) ->
                    %% 类型必须是原类型：`forward` 在客户端没有注册渲染器
                    ?assertEqual(<<"text">>, maps:get(<<"msg_type">>, Data)),
                    %% 转发是内容消息，不是控制帧：带 action 会被客户端 action
                    %% 分发吞掉（不落库、不渲染）
                    ?assertNot(maps:is_key(<<"action">>, Data)),
                    Payload = maps:get(<<"payload">>, Data),
                    ?assertEqual(<<"hello">>, maps:get(<<"text">>, Payload)),
                    ?assertEqual(true, maps:get(<<"forwarded">>, Payload)),
                    ?assertEqual(<<"msg_123">>, maps:get(<<"original_msg_id">>, Payload)),
                    ok
                end}
            ]},
            {friend_ds, [
                {'check_relationship', 2, fun(_ToId, _FromUid) -> {true, false} end}
            ]},
            {elib_uuid, [{'gen_v7', 0, fun() -> <<"018f0000-0000-7000-8000-000987654321">> end}]},
            {elib_dt, [
                {'millisecond', 0, fun() -> 1700000000000 end}
            ]},
            {msg_forward_ds, [
                {'save_forward_record', 8, fun(_, _, _, _, _, _, _, _) -> ok end}
            ]}
        ],
        fun() ->
            Result = msg_forward_logic:forward([<<"msg_123">>], 123, 789, <<"c2c">>),
            ?assertMatch({ok, [_]}, Result)
        end
    ).

forward_rejects_e2ee_message_test_() ->
    ?WITH_MECKS(
        [
            {msg_c2c_ds, [
                {'find_msg_by_id', 1, fun(_MsgId) ->
                    {ok, #{
                        <<"from_id">> => 123,
                        <<"to_id">> => 456,
                        <<"msg_type">> => <<"text">>,
                        <<"payload">> => #{},
                        <<"e2ee">> => #{<<"alg">> => <<"m.olm.v1">>}
                    }}
                end}
            ]},
            {msg_c2c_logic, [
                {'c2c', 3, fun(_MsgId, _FromUid, _Data) -> ok end}
            ]},
            {friend_ds, [
                {'check_relationship', 2, fun(_ToId, _FromUid) -> {true, false} end}
            ]},
            {elib_uuid, [{'gen_v7', 0, fun() -> <<"018f0000-0000-7000-8000-000987654321">> end}]},
            {elib_dt, [
                {'millisecond', 0, fun() -> 1700000000000 end}
            ]}
        ],
        fun() ->
            %% 密文只对原会话密钥有效：复制给第三方等于投递一条永远解不开的消息
            Result = msg_forward_logic:forward([<<"msg_123">>], 123, 789, <<"c2c">>),
            ?assertMatch({error, {invalid_param, _}}, Result)
        end
    ).

%% A successful send must include the target reference in its transaction.
forward_rejects_uncommitted_media_reference_test_() ->
    ?WITH_MECKS(
        [
            {msg_c2c_ds, [
                {'find_msg_by_id', 1, fun(_MsgId) ->
                    {ok, #{
                        <<"from_id">> => 123,
                        <<"to_id">> => 456,
                        <<"msg_type">> => <<"image">>,
                        <<"payload">> => #{
                            <<"uri">> => <<"u4/c2c/20261008/a/b.png">>,
                            <<"name">> => <<"b.png"/utf8>>
                        },
                        <<"e2ee">> => null
                    }}
                end}
            ]},
            {msg_c2c_logic, [
                {'c2c', 3, fun(_MsgId, _FromUid, _Data) -> ok end}
            ]},
            {friend_ds, [
                {'check_relationship', 2, fun(_ToId, _FromUid) -> {true, false} end}
            ]},
            {elib_uuid, [{'gen_v7', 0, fun() -> <<"018f0000-0000-7000-8000-000987654321">> end}]},
            {elib_dt, [
                {'millisecond', 0, fun() -> 1700000000000 end}
            ]}
        ],
        fun() ->
            Result = msg_forward_logic:forward([<<"msg_123">>], 123, 789, <<"c2c">>),
            ?assertEqual({error, forward_reference_not_committed}, Result)
        end
    ).

forward_accepts_committed_media_reference_test_() ->
    ?WITH_MECKS(
        [
            {msg_c2c_ds, [
                {'find_msg_by_id', 1, fun(_) ->
                    {ok, #{
                        <<"from_id">> => 123,
                        <<"to_id">> => 456,
                        <<"msg_type">> => <<"image">>,
                        <<"payload">> => #{<<"uri">> => <<"u4/c2c/20261008/a/b.png">>},
                        <<"e2ee">> => null
                    }}
                end}
            ]},
            {msg_c2c_logic, [
                {'c2c', 3, fun(Id, _, _) ->
                    forward_attachment_repo:mark_committed(<<"c2c">>, Id),
                    ok
                end}
            ]},
            {friend_ds, [{'check_relationship', 2, fun(_, _) -> {true, false} end}]},
            {elib_uuid, [{'gen_v7', 0, fun() -> <<"018f0000-0000-7000-8000-000987654321">> end}]},
            {elib_dt, [{'millisecond', 0, fun() -> 1700000000000 end}]},
            {msg_forward_ds, [{'save_forward_record', 8, fun(_, _, _, _, _, _, _, _) -> ok end}]}
        ],
        fun() ->
            ?assertMatch({ok, [_]}, msg_forward_logic:forward([<<"msg_123">>], 123, 789, <<"c2c">>))
        end
    ).

forward_group_media_preserves_source_envelope_test_() ->
    Envelope = #{
        <<"payload">> => #{<<"uri">> => <<"u4/c2g/image.png">>},
        <<"msg_type">> => <<"image">>
    },
    ?WITH_MECKS(
        [
            {msg_c2c_ds, [{'find_msg_by_id', 1, fun(_) -> {error, not_found} end}]},
            {msg_c2g_ds, [
                {'timeline_find_body_by_msg_id', 1, fun(_) ->
                    {ok, [
                        #{
                            <<"from_id">> => 123,
                            <<"to_gid">> => 456,
                            <<"msg_type">> => <<"image">>,
                            <<"payload">> => Envelope,
                            <<"e2ee">> => null
                        }
                    ]}
                end}
            ]},
            {msg_forward_ds, [
                {'source_group_visible', 3, fun(_, _, _) -> true end},
                {'save_forward_record', 8, fun(_, _, _, _, _, _, _, _) -> ok end}
            ]},
            {friend_ds, [{'check_relationship', 2, fun(_, _) -> {true, false} end}]},
            {elib_uuid, [{'gen_v7', 0, fun() -> <<"018f0000-0000-7000-8000-000987654321">> end}]},
            {elib_dt, [{'millisecond', 0, fun() -> 1700000000000 end}]},
            {forward_attachment_repo, [
                {'with_context', 2, fun(Context, _) ->
                    ?assertEqual(Envelope, maps:get(source_payload, Context)),
                    {ok, <<"forwarded">>}
                end}
            ]}
        ],
        fun() ->
            ?assertEqual(
                {ok, [<<"forwarded">>]},
                msg_forward_logic:forward([<<"msg_123">>], 123, 789, <<"c2c">>)
            )
        end
    ).

%% payload 里出现 uri/thumb/url 即使类型没登记在媒体集合里也要拒（location 用
%% thumb、expression 用 url，都是对象存储引用）
forward_rejects_payload_with_object_reference_test_() ->
    ?WITH_MECKS(
        [
            {msg_c2c_ds, [
                {'find_msg_by_id', 1, fun(_MsgId) ->
                    {ok, #{
                        <<"from_id">> => 123,
                        <<"to_id">> => 456,
                        <<"msg_type">> => <<"card">>,
                        <<"payload">> => #{<<"thumb">> => <<"u50/c2c/x/y.png">>},
                        <<"e2ee">> => null
                    }}
                end}
            ]},
            {msg_c2c_logic, [
                {'c2c', 3, fun(_MsgId, _FromUid, _Data) -> ok end}
            ]},
            {friend_ds, [
                {'check_relationship', 2, fun(_ToId, _FromUid) -> {true, false} end}
            ]},
            {elib_uuid, [{'gen_v7', 0, fun() -> <<"018f0000-0000-7000-8000-000987654321">> end}]},
            {elib_dt, [
                {'millisecond', 0, fun() -> 1700000000000 end}
            ]}
        ],
        fun() ->
            Result = msg_forward_logic:forward([<<"msg_123">>], 123, 789, <<"c2c">>),
            ?assertMatch({error, {invalid_param, _}}, Result)
        end
    ).

forward_rejects_unknown_attachment_reference_shape_test_() ->
    ?WITH_MECKS(
        [
            {msg_c2c_ds, [
                {'find_msg_by_id', 1, fun(_) ->
                    {ok, #{
                        <<"from_id">> => 123,
                        <<"to_id">> => 456,
                        <<"msg_type">> => <<"card">>,
                        <<"payload">> => #{<<"uri">> => [<<"u50/c2c/x/y.png">>]},
                        <<"e2ee">> => null
                    }}
                end}
            ]},
            {friend_ds, [{'check_relationship', 2, fun(_, _) -> {true, false} end}]}
        ],
        fun() ->
            ?assertMatch(
                {error, {invalid_param, _}},
                msg_forward_logic:forward([<<"msg_123">>], 123, 789, <<"c2c">>)
            )
        end
    ).

forward_rejects_nested_attachment_reference_test_() ->
    ?WITH_MECKS(
        [
            {msg_c2c_ds, [
                {'find_msg_by_id', 1, fun(_MsgId) ->
                    {ok, #{
                        <<"from_id">> => 123,
                        <<"to_id">> => 456,
                        <<"msg_type">> => <<"card">>,
                        <<"payload">> => #{
                            <<"items">> => [
                                #{<<"preview">> => #{<<"uri">> => <<"u50/c2c/x/y.png">>}}
                            ]
                        },
                        <<"e2ee">> => null
                    }}
                end}
            ]},
            {msg_c2c_logic, [
                {'c2c', 3, fun(_, _, _) -> error(unexpected_send) end}
            ]},
            {friend_ds, [
                {'check_relationship', 2, fun(_, _) -> {true, false} end}
            ]}
        ],
        fun() ->
            ?assertMatch(
                {error, {invalid_param, _}},
                msg_forward_logic:forward([<<"msg_123">>], 123, 789, <<"c2c">>)
            )
        end
    ).

%% 历史 forward 空壳（payload 只有 original_msg_id/original_type）不再被复制成
%% 一个空气泡：类型回落 text 但没有 text 正文 ⇒ 拒绝
forward_rejects_empty_shell_test_() ->
    ?WITH_MECKS(
        [
            {msg_c2c_ds, [
                {'find_msg_by_id', 1, fun(_MsgId) ->
                    {ok, #{
                        <<"from_id">> => 123,
                        <<"to_id">> => 456,
                        <<"msg_type">> => <<"forward">>,
                        <<"payload">> => #{
                            <<"original_msg_id">> => <<"msg_old">>,
                            <<"original_type">> => <<"c2c">>
                        },
                        <<"e2ee">> => null
                    }}
                end}
            ]},
            {msg_c2c_logic, [
                {'c2c', 3, fun(_MsgId, _FromUid, _Data) -> ok end}
            ]},
            {friend_ds, [
                {'check_relationship', 2, fun(_ToId, _FromUid) -> {true, false} end}
            ]},
            {elib_uuid, [{'gen_v7', 0, fun() -> <<"018f0000-0000-7000-8000-000987654321">> end}]},
            {elib_dt, [
                {'millisecond', 0, fun() -> 1700000000000 end}
            ]}
        ],
        fun() ->
            Result = msg_forward_logic:forward([<<"msg_123">>], 123, 789, <<"c2c">>),
            ?assertMatch({error, {invalid_param, _}}, Result)
        end
    ).

%% Megolm 群会话密钥帧不是用户内容：库里确实存在这种行（msg_c2g e2ee_room_key），
%% 若不拦，转发会把密钥材料搬进另一个会话
forward_rejects_room_key_frame_test_() ->
    ?WITH_MECKS(
        [
            {msg_c2c_ds, [
                {'find_msg_by_id', 1, fun(_MsgId) ->
                    {ok, #{
                        <<"from_id">> => 123,
                        <<"to_id">> => 456,
                        <<"msg_type">> => <<"e2ee_room_key">>,
                        <<"payload">> => #{<<"gid">> => 1001, <<"keys">> => []},
                        <<"e2ee">> => null
                    }}
                end}
            ]},
            {msg_c2c_logic, [
                {'c2c', 3, fun(_MsgId, _FromUid, _Data) -> ok end}
            ]},
            {friend_ds, [
                {'check_relationship', 2, fun(_ToId, _FromUid) -> {true, false} end}
            ]},
            {elib_uuid, [{'gen_v7', 0, fun() -> <<"018f0000-0000-7000-8000-000987654321">> end}]},
            {elib_dt, [
                {'millisecond', 0, fun() -> 1700000000000 end}
            ]}
        ],
        fun() ->
            Result = msg_forward_logic:forward([<<"msg_123">>], 123, 789, <<"c2c">>),
            ?assertMatch({error, {invalid_param, _}}, Result)
        end
    ).

batch_replay_returns_settled_ids_without_loading_sources_test_() ->
    ?WITH_MECKS(
        [
            {friend_ds, [
                {'check_relationship', 2, fun(789, 123) -> {true, false} end}
            ]},
            {msg_forward_repo, [
                {'bind_batch', 5, fun(123, <<"batch-retry-token">>, <<"c2c">>, 789, [<<"src">>]) ->
                    ok
                end},
                {'batch_result', 3, fun(123, <<"batch-retry-token">>, 1) ->
                    {ok, <<"settled-result">>}
                end}
            ]},
            {msg_c2c_ds, [
                {'find_msg_by_id', 1, fun(_) -> error(replay_loaded_source) end}
            ]}
        ],
        fun() ->
            ?assertEqual(
                {ok, [<<"settled-result">>]},
                msg_forward_logic:forward([<<"src">>], 123, 789, <<"c2c">>, <<"batch-retry-token">>)
            )
        end
    ).

batch_conflict_stops_before_loading_sources_test_() ->
    ?WITH_MECKS(
        [
            {friend_ds, [
                {'check_relationship', 2, fun(_ToId, _FromUid) -> {true, false} end}
            ]},
            {msg_forward_repo, [
                {'bind_batch', 5, fun(_, _, _, _, _) -> {error, forward_request_conflict} end},
                {'batch_result', 3, fun(_, _, _) -> error(conflict_loaded_result) end}
            ]},
            {msg_c2c_ds, [
                {'find_msg_by_id', 1, fun(_) -> error(conflict_loaded_source) end}
            ]}
        ],
        fun() ->
            ?assertEqual(
                {error, forward_request_conflict},
                msg_forward_logic:forward(
                    [<<"changed">>], 123, 789, <<"c2c">>, <<"batch-retry-token">>
                )
            )
        end
    ).

organization_direct_message_is_not_forwardable_test_() ->
    ?WITH_MECKS(
        [
            {msg_c2c_ds, [
                {'find_msg_by_id', 1, fun(<<"org-msg">>) ->
                    {ok, #{
                        <<"from_id">> => 123,
                        <<"to_id">> => 456,
                        <<"msg_type">> => <<"text">>,
                        <<"payload">> => <<"{\"text\":\"secret\"}">>,
                        <<"conversation_kind">> => <<"organization_direct">>,
                        <<"conversation_id">> => 777
                    }}
                end}
            ]},
            {friend_ds, [
                {'check_relationship', 2, fun(_ToId, _FromUid) -> {true, false} end}
            ]},
            {msg_c2c_logic, [
                {'c2c', 3, fun(_, _, _) -> error(org_message_forwarded) end}
            ]}
        ],
        fun() ->
            ?assertMatch(
                {error, {permission_denied, _}},
                msg_forward_logic:forward([<<"org-msg">>], 123, 789, <<"c2c">>)
            )
        end
    ).

forward_http_uses_authenticated_device_test_() ->
    ?WITH_MECKS(
        [
            {msg_c2c_ds, [
                {'find_msg_by_id', 1, fun(_MsgId) ->
                    {ok, #{
                        <<"from_id">> => 123,
                        <<"to_id">> => 456,
                        <<"msg_type">> => <<"text">>,
                        <<"payload">> => #{
                            <<"text">> => <<"hello">>,
                            <<"content">> => <<"hello">>,
                            <<"sender_did">> => <<"old">>,
                            <<"peer_id">> => 456
                        }
                    }}
                end}
            ]},
            {msg_c2c_logic, [
                {'c2c', 3, fun(_MsgId, _FromUid, Data) ->
                    ?assertMatch(
                        #{
                            <<"to">> := 789,
                            <<"sender_did">> := <<"new">>,
                            journal_auth_context := #{current_uid := 123},
                            server_forward := true
                        },
                        Data
                    ),
                    Payload = maps:get(<<"payload">>, Data),
                    ?assertMatch(
                        #{
                            <<"forwarded">> := true,
                            <<"text">> := <<"hello">>,
                            <<"original_msg_id">> := <<"msg_123">>
                        },
                        Payload
                    ),
                    ?assertNot(maps:is_key(<<"sender_did">>, Payload)),
                    ?assertNot(maps:is_key(<<"peer_id">>, Payload)),
                    ?assertNot(maps:is_key(<<"content">>, Payload)),
                    ok
                end}
            ]},
            {friend_ds, [
                {'check_relationship', 2, fun(_ToId, _FromUid) -> {true, false} end}
            ]},
            {elib_uuid, [{'gen_v7', 0, fun() -> <<"018f0000-0000-7000-8000-000987654321">> end}]},
            {elib_dt, [
                {'millisecond', 0, fun() -> 1700000000000 end}
            ]},
            {msg_forward_ds, [
                {'save_forward_record', 8, fun(_, _, _, _, _, _, _, _) -> ok end}
            ]}
        ],
        fun() ->
            MsgIds = [<<"msg_123">>],
            FromUid = 123,
            ToId = 789,
            ToType = <<"c2c">>,

            Result = msg_forward_logic:forward_http(MsgIds, FromUid, ToId, ToType, #{
                current_uid => FromUid, auth_did => <<"new">>
            }),
            ?assertMatch({ok, [_]}, Result)
        end
    ).
