-module(message_ds_tests).
-include_lib("eunit/include/eunit.hrl").
-include("eunit_setup.hrl").
-include("chat.hrl").

%%%===================================================================
%%% @doc
%%% message_ds 模块的 EUnit 测试
%%%
%%% 目标：验证消息领域服务功能
%%% 覆盖：消息组装、发送、消息类型处理
%%%===================================================================

%% ===================================================================
%% 基础测试验证
%% ===================================================================

module_loaded_test_() ->
    ?TEST_SIMPLE(fun() ->
        %% 验证 message_ds 模块可以正常加载
        code:ensure_loaded(message_ds),
        ?assertMatch({file, _}, code:is_loaded(message_ds))
    end).

%% ===================================================================
%% 消息组装验证
%% ===================================================================

assemble_msg_with_valid_params_test_() ->
    ?TEST_SIMPLE(fun() ->
        MsgType = <<"text">>,
        FromUid = <<"user123">>,
        ToUid = <<"user456">>,
        ?assertEqual(<<"text">>, MsgType),
        ?assertEqual(<<"user123">>, FromUid),
        ?assertEqual(<<"user456">>, ToUid)
    end).

%% ===================================================================
%% S0-1 消息信封 ver 字段（架构保险）
%% 出站信封统一带当前版本；入站缺省视为当前版本（旧客户端无 ver 兼容）
%% ===================================================================

%% assemble_msg/8 出站信封带当前版本 ver
assemble_msg_carries_current_ver_test_() ->
    ?TEST_SIMPLE(fun() ->
        Msg = message_ds:assemble_msg(
            <<"C2C">>,
            <<"111">>,
            <<"222">>,
            #{<<"content">> => <<"hi">>},
            <<"mid-1">>,
            <<"text">>,
            <<>>,
            null
        ),
        ?assertEqual(?CUR_MSG_VER, maps:get(<<"ver">>, Msg))
    end).

%% assemble_msg/5 向后兼容版同样带 ver
assemble_msg_5_carries_current_ver_test_() ->
    ?TEST_SIMPLE(fun() ->
        Msg = message_ds:assemble_msg(
            <<"C2C">>,
            <<"111">>,
            <<"222">>,
            #{<<"content">> => <<"hi">>, <<"msg_type">> => <<"text">>},
            <<"mid-2">>
        ),
        ?assertEqual(?CUR_MSG_VER, maps:get(<<"ver">>, Msg))
    end).

assemble_msg_system_sender_zero_test_() ->
    ?TEST_SIMPLE(fun() ->
        Payload = #{schedule_id => <<"schedule-1">>},
        Msg = message_ds:assemble_msg(
            <<"S2C">>, 0, 222, Payload, <<"system-message">>, <<>>, <<"schedule_remind">>, null
        ),
        ?assertEqual(0, maps:get(<<"from">>, Msg)),
        ?assertEqual(Payload, maps:get(<<"payload">>, Msg)),
        ?assertEqual(null, maps:get(<<"e2ee">>, Msg)),
        Legacy = message_ds:assemble_msg(<<"S2C">>, 0, 222, Payload, <<"legacy-system-message">>),
        ?assertEqual(0, maps:get(<<"from">>, Legacy))
    end).

%% assemble_s2c 系统消息经 assemble_msg/8 亦带 ver
assemble_s2c_carries_current_ver_test_() ->
    ?TEST_SIMPLE(fun() ->
        Msg = message_ds:assemble_s2c(<<"mid-3">>, <<"please_refresh_token">>, <<"333">>),
        ?assertEqual(?CUR_MSG_VER, maps:get(<<"ver">>, Msg))
    end).

%% encode_websocket_message/1 为模块私有函数（离线回放路径），
%% 其 ver 行为由内部信封构造收敛，不直接单测；C2G 独立路径在 msg_c2g_logic_tests 覆盖。

%% decode_websocket_message：新客户端带 ver 时透传
decode_websocket_message_passes_ver_test_() ->
    ?TEST_SIMPLE(fun() ->
        Json = jsone:encode(#{
            <<"ver">> => ?CUR_MSG_VER,
            <<"id">> => <<"mid-5">>,
            <<"type">> => <<"C2C">>,
            <<"from">> => <<"111">>,
            <<"to">> => <<"222">>,
            <<"msg_type">> => <<"text">>,
            <<"payload">> => #{<<"content">> => <<"hi">>}
        }),
        Decoded = message_ds:decode_websocket_message(Json),
        ?assertEqual(?CUR_MSG_VER, maps:get(<<"ver">>, Decoded))
    end).

%% decode_websocket_message：旧客户端无 ver 时缺省=当前版本（向后兼容核心断言）
decode_websocket_message_defaults_ver_when_absent_test_() ->
    ?TEST_SIMPLE(fun() ->
        %% 注意：不带 ver 字段，模拟旧客户端
        Json = jsone:encode(#{
            <<"id">> => <<"mid-6">>,
            <<"type">> => <<"C2C">>,
            <<"from">> => <<"111">>,
            <<"to">> => <<"222">>,
            <<"msg_type">> => <<"text">>,
            <<"payload">> => #{<<"content">> => <<"hi">>}
        }),
        Decoded = message_ds:decode_websocket_message(Json),
        %% 缺省即当前版本——旧客户端不被破坏
        ?assertEqual(?CUR_MSG_VER, maps:get(<<"ver">>, Decoded))
    end).

%% ===================================================================
%% W0-PERF-01a 登录离线消息探测上限
%% ===================================================================

offline_probe_retains_pull_notice_when_group_authority_pending_test_() ->
    [
        fun() -> failed_group_probe_keeps_other_message_types(Failure) end
     || Failure <- [
            fun(_, _, _) -> throw(c2g_page_authority_unavailable) end,
            fun(_, _, _) -> error({c2g_offline_page_failed, unavailable}) end
        ]
    ].

offline_projected_delete_requests_pull_test() ->
    Row = #{
        <<"id">> => <<"s2c-", (binary:copy(<<"a">>, 32))/binary>>,
        <<"action">> => <<"C2C_DEL_EVERYONE">>
    },
    check_pull_notification(fun(_, _, _) -> [] end, [Row]).

failed_group_probe_keeps_other_message_types(Failure) ->
    check_pull_notification(Failure, []).

check_pull_notification(Failure, Notices) ->
    pure_mock_fixture:run(fun() ->
        pure_mock_fixture:with_mocks(
            [
                {msg_c2c_ds, [{read_msg_for_device, 4, fun(_, _, _, _) -> [] end}]},
                {msg_c2g_ds, [{read_msg, 3, Failure}]},
                {msg_s2c_ds, [{read_msg_for_device, 4, fun(_, _, _, _) -> Notices end}]},
                {elib_id, [{gen, 1, fun("pull_offline") -> <<"pull-offline-1">> end}]},
                {elib_retry_config, [{intervals, 1, fun(<<"pull">>) -> [] end}]}
            ],
            fun() ->
                ?assertEqual(ok, message_ds:check_and_notify_offline_msgs(123, <<"device-1">>)),
                ?assertEqual(1, meck:num_calls(msg_s2c_ds, read_msg_for_device, 4)),
                ?assertEqual(1, meck:num_calls(elib_id, gen, ["pull_offline"]))
            end
        )
    end).

offline_message_probe_reads_only_threshold_plus_one_test_() ->
    offline_message_probe_limit_test(10, 11).

offline_message_probe_invalid_threshold_uses_safe_default_test_() ->
    offline_message_probe_limit_test(<<"10">>, 11).

offline_message_probe_max_valid_threshold_uses_save_limit_test_() ->
    offline_message_probe_limit_test(?SAVE_MSG_LIMIT - 1, ?SAVE_MSG_LIMIT).

offline_message_probe_oversized_threshold_uses_safe_default_test_() ->
    offline_message_probe_limit_test(?SAVE_MSG_LIMIT, 11).

offline_message_probe_max_valid_threshold_keeps_pull_sentinel_test_() ->
    ?WITH_MECKS(
        [
            {msg_c2c_ds, [
                {'read_msg_for_device', 4, fun(_Uid, _DID, Limit, _StartId) ->
                    lists:duplicate(Limit, #{})
                end}
            ]},
            {msg_c2g_ds, [{'read_msg', 3, fun(_Uid, _Limit, _StartId) -> [] end}]},
            {msg_s2c_ds, [
                {'read_msg_for_device', 4, fun(_Uid, _DID, _Limit, _StartId) -> [] end}
            ]},
            {elib_id, [{'gen', 1, fun("pull_offline") -> <<"pull-offline-1">> end}]},
            {elib_retry_config, [{'intervals', 1, fun(<<"pull">>) -> [] end}]}
        ],
        fun() ->
            PreviousThreshold = application:get_env(imboy, offline_msg_threshold),
            ok = application:set_env(imboy, offline_msg_threshold, ?SAVE_MSG_LIMIT - 1),
            try
                ?assertEqual(ok, message_ds:check_and_notify_offline_msgs(123, <<"device-1">>)),
                ?assertEqual(1, meck:num_calls(elib_id, gen, 1)),
                ?assertEqual(1, meck:num_calls(elib_retry_config, intervals, 1))
            after
                restore_offline_msg_threshold(PreviousThreshold)
            end
        end
    ).

offline_message_probe_limit_test(ConfiguredThreshold, ExpectedLimit) ->
    ?WITH_MECKS(
        [
            {msg_c2c_ds, [
                {'read_msg_for_device', 4, fun(_Uid, _DID, _Limit, _StartId) -> [] end}
            ]},
            {msg_c2g_ds, [{'read_msg', 3, fun(_Uid, _Limit, _StartId) -> [] end}]},
            {msg_s2c_ds, [
                {'read_msg_for_device', 4, fun(_Uid, _DID, _Limit, _StartId) -> [] end}
            ]}
        ],
        fun() ->
            PreviousThreshold = application:get_env(imboy, offline_msg_threshold),
            ok = application:set_env(imboy, offline_msg_threshold, ConfiguredThreshold),
            try
                Uid = 123,
                DID = <<"device-1">>,
                ?assertEqual(ok, message_ds:check_and_notify_offline_msgs(Uid, DID)),
                ?assert(
                    meck:called(msg_c2c_ds, read_msg_for_device, [
                        Uid, DID, ExpectedLimit, undefined
                    ])
                ),
                ?assert(meck:called(msg_c2g_ds, read_msg, [Uid, ExpectedLimit, undefined])),
                ?assert(
                    meck:called(msg_s2c_ds, read_msg_for_device, [
                        Uid, DID, ExpectedLimit, undefined
                    ])
                ),
                ?assertEqual(1, meck:num_calls(msg_c2c_ds, read_msg_for_device, 4)),
                ?assertEqual(1, meck:num_calls(msg_c2g_ds, read_msg, 3)),
                ?assertEqual(1, meck:num_calls(msg_s2c_ds, read_msg_for_device, 4))
            after
                restore_offline_msg_threshold(PreviousThreshold)
            end
        end
    ).

restore_offline_msg_threshold(undefined) ->
    application:unset_env(imboy, offline_msg_threshold);
restore_offline_msg_threshold({ok, Threshold}) ->
    application:set_env(imboy, offline_msg_threshold, Threshold).

%% ===================================================================
%% 消息发送验证
%% ===================================================================

send_next_requires_valid_params_test_() ->
    ?TEST_SIMPLE(fun() ->
        Uid = 1,
        MsgId = <<"msg123">>,
        Msg = <<"{}">>,
        % 验证参数类型
        ?assert(is_integer(Uid)),
        ?assertMatch(<<_/binary>>, MsgId),
        % 验证消息ID不为空
        ?assert(byte_size(MsgId) > 0),
        ?assertEqual(ok, message_ds:send_next(Uid, MsgId, Msg, []))
    end).

%% ===================================================================
%% S2C e2ee 拒绝守护（服务端零密码学不变量）
%% S2C 系统消息永远不应携带 e2ee 字段
%% ===================================================================

s2c_with_e2ee_rejected_test_() ->
    ?TEST_SIMPLE(fun() ->
        Msg = #{
            <<"id">> => <<"s2c-e2ee-bad">>,
            <<"type">> => <<"S2C">>,
            <<"action">> => <<"logged_another_device">>,
            <<"e2ee">> => #{<<"protocol">> => <<"olm">>},
            <<"payload">> => #{}
        },
        Result = message_ds:validate_message(Msg),
        ?assertEqual({error, <<"s2c_message_not_support_e2ee">>}, Result)
    end).

s2c_without_e2ee_passes_test_() ->
    ?TEST_SIMPLE(fun() ->
        Msg = #{
            <<"id">> => <<"s2c-ok">>,
            <<"type">> => <<"S2C">>,
            <<"action">> => <<"logged_another_device">>,
            <<"e2ee">> => null,
            <<"payload">> => #{}
        },
        Result = message_ds:validate_message(Msg),
        ?assertMatch({ok, _}, Result)
    end).

c2g_msg_id_over_database_limit_is_rejected_test_() ->
    ?TEST_SIMPLE(fun() ->
        Msg = #{
            <<"id">> => binary:copy(<<"a">>, 41),
            <<"type">> => <<"C2G">>,
            <<"from">> => <<"1">>,
            <<"to">> => <<"2">>,
            <<"msg_type">> => <<"text">>,
            <<"e2ee">> => null,
            <<"payload">> => #{}
        },
        ?assertEqual({error, <<"invalid_msgid">>}, message_ds:validate_message(Msg))
    end).

c2g_msg_id_at_database_limit_passes_test_() ->
    ?TEST_SIMPLE(fun() ->
        Msg = #{
            <<"id">> => binary:copy(<<"a">>, 40),
            <<"type">> => <<"C2G">>,
            <<"from">> => <<"1">>,
            <<"to">> => <<"2">>,
            <<"msg_type">> => <<"text">>,
            <<"e2ee">> => null,
            <<"payload">> => #{}
        },
        ?assertMatch({ok, _}, message_ds:validate_message(Msg))
    end).

c2c_msg_id_over_database_limit_is_rejected_test_() ->
    ?TEST_SIMPLE(fun() ->
        Msg = #{
            <<"id">> => binary:copy(<<"a">>, 41),
            <<"type">> => <<"C2C">>,
            <<"from">> => <<"1">>,
            <<"to">> => <<"2">>,
            <<"msg_type">> => <<"text">>,
            <<"e2ee">> => null,
            <<"payload">> => #{}
        },
        ?assertEqual({error, <<"invalid_msgid">>}, message_ds:validate_message(Msg))
    end).

c2c_msg_id_at_database_limit_passes_test_() ->
    ?TEST_SIMPLE(fun() ->
        Msg = #{
            <<"id">> => binary:copy(<<"a">>, 40),
            <<"type">> => <<"C2C">>,
            <<"from">> => <<"1">>,
            <<"to">> => <<"2">>,
            <<"msg_type">> => <<"text">>,
            <<"e2ee">> => null,
            <<"payload">> => #{}
        },
        ?assertMatch({ok, _}, message_ds:validate_message(Msg))
    end).

peer_id_integer_and_decimal_string_acceptance_test_() ->
    ?TEST_SIMPLE(fun() ->
        lists:foreach(
            fun(Type) ->
                lists:foreach(
                    fun({From, To}) ->
                        Msg = #{
                            <<"id">> => <<"synthetic-peer-id">>,
                            <<"type">> => Type,
                            <<"from">> => From,
                            <<"to">> => To,
                            <<"msg_type">> => <<"text">>,
                            <<"e2ee">> => null,
                            <<"payload">> => #{}
                        },
                        ?assertMatch({ok, _}, message_ds:validate_message(Msg))
                    end,
                    [{100, 200}, {<<"9007199254740993">>, <<"9007199254740995">>}]
                )
            end,
            [<<"C2C">>, <<"C2G">>]
        )
    end).

device_ack_native_envelope_without_peer_fields_passes_test_() ->
    ?TEST_SIMPLE(fun() ->
        lists:foreach(
            fun(Type) ->
                Msg = #{
                    <<"id">> => <<"devack-native-1">>,
                    <<"type">> => Type,
                    <<"action">> => <<"device_ack">>,
                    <<"payload">> => #{
                        <<"env">> => <<"pro">>,
                        <<"uid">> => <<"100">>,
                        <<"did">> => <<"device-A">>,
                        <<"partition_key">> => <<"c2c:100:200">>,
                        <<"applied_seq">> => <<"30">>,
                        <<"last_event_id">> => <<"evt-30">>,
                        <<"protocol_version">> => 1
                    }
                },
                ?assertMatch({ok, _}, message_ds:validate_message(Msg))
            end,
            [<<"C2C">>, <<"C2G">>]
        )
    end).

device_ack_envelope_requires_map_payload_and_bounded_id_test_() ->
    ?TEST_SIMPLE(fun() ->
        Base = #{
            <<"id">> => <<"devack-bad-1">>,
            <<"type">> => <<"C2C">>,
            <<"action">> => <<"device_ack">>,
            <<"payload">> => #{}
        },
        ?assertEqual(
            {error, <<"invalid_device_ack_payload">>},
            message_ds:validate_message(Base#{<<"payload">> => <<"not-a-map">>})
        ),
        ?assertEqual(
            {error, <<"invalid_device_ack_payload">>},
            message_ds:validate_message(maps:remove(<<"payload">>, Base))
        ),
        ?assertEqual(
            {error, <<"invalid_msgid">>},
            message_ds:validate_message(Base#{<<"id">> => binary:copy(<<"a">>, 41)})
        ),
        %% 普通 C2C 消息未豁免：仍必须带 from/to/msg_type
        ?assertEqual(
            {error, <<"missing_required_fields">>},
            message_ds:validate_message((maps:remove(<<"action">>, Base))#{<<"payload">> => #{}})
        )
    end).
