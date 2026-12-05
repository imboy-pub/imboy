-module(msg_s2c_ds_tests).
-include_lib("eunit/include/eunit.hrl").
-include("eunit_setup.hrl").

encoded_uid(Uid) ->
    list_to_binary(["uid:", integer_to_list(Uid)]).

module_loaded_test_() ->
    ?TEST_SIMPLE(fun() ->
        ?assertEqual({module, msg_s2c_ds}, code:ensure_loaded(msg_s2c_ds)),
        ?assertMatch({file, _}, code:is_loaded(msg_s2c_ds))
    end).

write_msg_extracts_action_and_msg_type_from_payload_test_() ->
    CreatedAt = <<"2026-03-16T00:00:00Z">>,
    MsgId = <<"msg_s2c_123">>,
    FromId = 0,
    ToId = 1,
    ServerTS = <<"2026-03-16T00:00:01Z">>,
    Payload = #{
        <<"action">> => <<"notification">>,
        <<"msg_type">> => <<"system">>,
        <<"content">> => <<"System notification">>
    },
    PayloadJson = <<"payload-json">>,
    ?WITH_MECKS(
        [
            {jsone, [
                {'encode', 2, fun(Payload, [native_utf8]) -> PayloadJson end},
                {'decode', 1, fun(PayloadJson) -> Payload end}
            ]},
            {msg_s2c_repo, [
                {'count_by_to_id', 1, fun(ToId) -> 0 end},
                {'write_msg', 9, fun(
                    CreatedAt,
                    MsgId,
                    PayloadJson,
                    FromId,
                    ToId,
                    ServerTS,
                    <<"notification">>,
                    <<"system">>,
                    null
                ) ->
                    {ok, saved}
                end}
            ]}
        ],
        fun() ->
            ?assertEqual(
                {ok, saved},
                msg_s2c_ds:write_msg(CreatedAt, MsgId, Payload, FromId, ToId, ServerTS)
            )
        end
    ).

read_msg_returns_processed_rows_test_() ->
    ToUid = 1,
    Limit = 20,
    Row = #{
        <<"id">> => 100,
        <<"payload">> => <<"payload-json">>,
        <<"from_id">> => 0,
        <<"to_id">> => ToUid,
        <<"created_at">> => <<"2026-03-16T00:00:00Z">>,
        <<"server_ts">> => <<"2026-03-16T00:00:01Z">>,
        <<"msg_id">> => <<"msg_s2c_123">>,
        <<"msg_type">> => <<"system">>,
        <<"action">> => <<"notification">>,
        <<"e2ee">> => null
    },
    ?WITH_MECKS(
        [
            {msg_s2c_repo, [
                {'read_msg', 4, fun(_Where, [ToUid], _Column, Limit) ->
                    {ok, [Row]}
                end}
            ]},
            {elib_response, [
                {'json_decode_field', 2, fun
                    (Row, <<"payload">>) ->
                        Row#{
                            <<"payload">> => #{
                                <<"payload">> => #{<<"content">> => <<"System notification">>}
                            }
                        };
                    (Row, <<"e2ee">>) ->
                        Row
                end}
            ]}
        ],
        fun() ->
            [Msg] = msg_s2c_ds:read_msg(ToUid, Limit),
            ?assertEqual(<<"msg_s2c_123">>, maps:get(<<"id">>, Msg)),
            ?assertEqual(false, maps:is_key(<<"msg_id">>, Msg)),
            ?assertEqual(
                #{<<"content">> => <<"System notification">>},
                maps:get(<<"payload">>, Msg)
            )
        end
    ).

%% 按设备读取：delivery_allowed 在 LIMIT 之后才拒行，被拒行须按 (uid, did) 标记
%% 已确认，否则会永久留在 per-device pending 集里（count 数得到、list 读不出）。
read_msg_for_device_marks_undeliverable_rows_test_() ->
    ToUid = 1,
    DID = <<"device-a">>,
    Row = fun(MsgId) ->
        #{
            <<"id">> => 100,
            <<"payload">> => <<"payload-json">>,
            <<"from_id">> => 0,
            <<"to_id">> => ToUid,
            <<"created_at">> => <<"2026-03-16T00:00:00Z">>,
            <<"server_ts">> => <<"2026-03-16T00:00:01Z">>,
            <<"msg_id">> => MsgId,
            <<"msg_type">> => <<"system">>,
            <<"action">> => <<"notification">>,
            <<"e2ee">> => null
        }
    end,
    ?WITH_MECKS(
        [
            {msg_s2c_repo, [
                {'read_msg', 4, fun(_Where, _Vals, _Column, _Limit) ->
                    {ok, [Row(<<"s2c_allowed">>), Row(<<"s2c_denied">>)]}
                end}
            ]},
            {elib_response, [
                {'json_decode_field', 2, fun
                    (R, <<"payload">>) -> R#{<<"payload">> => #{}};
                    (R, <<"e2ee">>) -> R
                end}
            ]},
            {micro_community_access_ds, [
                {'delivery_allowed_strict', 2, fun
                    (_Uid, #{<<"id">> := <<"s2c_denied">>}) -> {ok, false};
                    (_Uid, _Msg) -> {ok, true}
                end}
            ]},
            {msg_delivery_repo, [
                {'mark_acked_batch', 4, fun(Kind, Ids, Uid, Did) ->
                    self() ! {mark_acked, Kind, Ids, Uid, Did},
                    {ok, 1}
                end}
            ]}
        ],
        fun() ->
            %% 被拒行不下发，且按 (uid, did) 标记已确认
            [Msg] = msg_s2c_ds:read_msg_for_device(ToUid, DID, 20, undefined),
            ?assertEqual(<<"s2c_allowed">>, maps:get(<<"id">>, Msg)),
            receive
                {mark_acked, <<"s2c">>, [<<"s2c_denied">>], ToUid, DID} -> ok
            after 1000 ->
                ?assert(false)
            end,
            %% uid 级读取（旧客户端）无设备维度可记：只丢弃、不标记
            [_] = msg_s2c_ds:read_msg(ToUid, 20),
            ?assertEqual(1, meck:num_calls(msg_delivery_repo, mark_acked_batch, 4))
        end
    ).

%% 资格判定遇存储故障（{error, _}）：fail-closed 不下发、**不标记**——存储抖动不得
%% 被放大成永久丢单设备投递（标记只准给确定性拒绝；SYNC-01 同类教训）。
read_msg_for_device_check_error_rows_defer_mark_test_() ->
    ToUid = 1,
    DID = <<"device-a">>,
    Row = fun(MsgId) ->
        #{
            <<"id">> => 100,
            <<"payload">> => <<"payload-json">>,
            <<"from_id">> => 0,
            <<"to_id">> => ToUid,
            <<"created_at">> => <<"2026-03-16T00:00:00Z">>,
            <<"server_ts">> => <<"2026-03-16T00:00:01Z">>,
            <<"msg_id">> => MsgId,
            <<"msg_type">> => <<"system">>,
            <<"action">> => <<"notification">>,
            <<"e2ee">> => null
        }
    end,
    ?WITH_MECKS(
        [
            {msg_s2c_repo, [
                {'read_msg', 4, fun(_Where, _Vals, _Column, _Limit) ->
                    {ok, [Row(<<"s2c_ok">>), Row(<<"s2c_blip">>)]}
                end}
            ]},
            {elib_response, [
                {'json_decode_field', 2, fun
                    (R, <<"payload">>) -> R#{<<"payload">> => #{}};
                    (R, <<"e2ee">>) -> R
                end}
            ]},
            {micro_community_access_ds, [
                {'delivery_allowed_strict', 2, fun
                    (_Uid, #{<<"id">> := <<"s2c_blip">>}) -> {error, {pg_down, conn_refused}};
                    (_Uid, _Msg) -> {ok, true}
                end}
            ]},
            {msg_delivery_repo, [
                {'mark_acked_batch', 4, fun(_K, _I, _U, _D) ->
                    self() ! {unexpected_mark},
                    {ok, 1}
                end}
            ]},
            {elib_log, [
                {'internal_log', 4, fun(_, _, _, _) -> ok end},
                {'internal_log', 5, fun(_, _, _, _, _) -> ok end}
            ]}
        ],
        fun() ->
            %% 存疑行不下发，但也不标记（下次拉取重判）
            [Msg] = msg_s2c_ds:read_msg_for_device(ToUid, DID, 20, undefined),
            ?assertEqual(<<"s2c_ok">>, maps:get(<<"id">>, Msg)),
            ?assertEqual(0, meck:num_calls(msg_delivery_repo, mark_acked_batch, 4)),
            receive
                {unexpected_mark} -> ?assert(false)
            after 0 ->
                ok
            end,
            ?assert(
                meck:called(elib_log, internal_log, [
                    error,
                    [s2c_delivery_check_failed, ToUid, 1, {pg_down, conn_refused}],
                    msg_s2c_ds,
                    '_'
                ])
            )
        end
    ).

%% 拆分保持行序（reverse 语义）：拒绝中间行，前后可投递行顺序不变。
read_msg_for_device_preserves_order_test_() ->
    ToUid = 1,
    DID = <<"device-a">>,
    Row = fun(MsgId) ->
        #{
            <<"id">> => 100,
            <<"payload">> => <<"payload-json">>,
            <<"from_id">> => 0,
            <<"to_id">> => ToUid,
            <<"created_at">> => <<"2026-03-16T00:00:00Z">>,
            <<"server_ts">> => <<"2026-03-16T00:00:01Z">>,
            <<"msg_id">> => MsgId,
            <<"msg_type">> => <<"system">>,
            <<"action">> => <<"notification">>,
            <<"e2ee">> => null
        }
    end,
    ?WITH_MECKS(
        [
            {msg_s2c_repo, [
                {'read_msg', 4, fun(_Where, _Vals, _Column, _Limit) ->
                    {ok, [Row(<<"r1">>), Row(<<"r2">>), Row(<<"r3">>)]}
                end}
            ]},
            {elib_response, [
                {'json_decode_field', 2, fun
                    (R, <<"payload">>) -> R#{<<"payload">> => #{}};
                    (R, <<"e2ee">>) -> R
                end}
            ]},
            {micro_community_access_ds, [
                {'delivery_allowed_strict', 2, fun
                    (_Uid, #{<<"id">> := <<"r2">>}) -> {ok, false};
                    (_Uid, _Msg) -> {ok, true}
                end}
            ]},
            {msg_delivery_repo, [
                {'mark_acked_batch', 4, fun(_K, _I, _U, _D) ->
                    self() ! {mark_acked, _K, _I, _U, _D},
                    {ok, 1}
                end}
            ]}
        ],
        fun() ->
            Msgs = msg_s2c_ds:read_msg_for_device(ToUid, DID, 20, undefined),
            ?assertEqual([<<"r1">>, <<"r3">>], [maps:get(<<"id">>, M) || M <- Msgs]),
            receive
                {mark_acked, <<"s2c">>, [<<"r2">>], ToUid, DID} -> ok
            after 1000 ->
                ?assert(false)
            end
        end
    ).

%% repo 查询失败：与 base 语义一致回空列表，且零标记。
read_msg_repo_error_returns_empty_and_marks_nothing_test_() ->
    ToUid = 1,
    ?WITH_MECKS(
        [
            {msg_s2c_repo, [
                {'read_msg', 4, fun(_Where, _Vals, _Column, _Limit) -> {error, boom} end}
            ]},
            {micro_community_access_ds, [
                {'delivery_allowed_strict', 2, fun(_Uid, _Msg) -> {ok, true} end}
            ]},
            {msg_delivery_repo, [
                {'mark_acked_batch', 4, fun(_K, _I, _U, _D) ->
                    self() ! {unexpected_mark},
                    {ok, 1}
                end}
            ]}
        ],
        fun() ->
            ?assertEqual([], msg_s2c_ds:read_msg_for_device(ToUid, <<"device-a">>, 20, undefined)),
            ?assertEqual([], msg_s2c_ds:read_msg(ToUid, 20)),
            ?assertEqual(0, meck:num_calls(msg_delivery_repo, mark_acked_batch, 4))
        end
    ).

%% 被拒行无法定位 msg_id（id 为空）：只丢弃——无处标记，不得空串入标记集。
read_msg_denied_row_without_msg_id_dropped_without_mark_test_() ->
    ToUid = 1,
    DID = <<"device-a">>,
    Row = fun(MsgId) ->
        #{
            <<"id">> => 100,
            <<"payload">> => <<"payload-json">>,
            <<"from_id">> => 0,
            <<"to_id">> => ToUid,
            <<"created_at">> => <<"2026-03-16T00:00:00Z">>,
            <<"server_ts">> => <<"2026-03-16T00:00:01Z">>,
            <<"msg_id">> => MsgId,
            <<"msg_type">> => <<"system">>,
            <<"action">> => <<"notification">>,
            <<"e2ee">> => null
        }
    end,
    ?WITH_MECKS(
        [
            {msg_s2c_repo, [
                {'read_msg', 4, fun(_Where, _Vals, _Column, _Limit) ->
                    {ok, [Row(<<"r_ok">>), Row(<<>>)]}
                end}
            ]},
            {elib_response, [
                {'json_decode_field', 2, fun
                    (R, <<"payload">>) -> R#{<<"payload">> => #{}};
                    (R, <<"e2ee">>) -> R
                end}
            ]},
            {micro_community_access_ds, [
                {'delivery_allowed_strict', 2, fun
                    (_Uid, #{<<"id">> := <<>>}) -> {ok, false};
                    (_Uid, _Msg) -> {ok, true}
                end}
            ]},
            {msg_delivery_repo, [
                {'mark_acked_batch', 4, fun(_K, _I, _U, _D) ->
                    self() ! {unexpected_mark},
                    {ok, 1}
                end}
            ]}
        ],
        fun() ->
            [Msg] = msg_s2c_ds:read_msg_for_device(ToUid, DID, 20, undefined),
            ?assertEqual(<<"r_ok">>, maps:get(<<"id">>, Msg)),
            ?assertEqual(0, meck:num_calls(msg_delivery_repo, mark_acked_batch, 4))
        end
    ).

delete_msg_returns_repo_result_test_() ->
    MsgId = <<"msg_to_delete_123">>,
    ?WITH_MECK(
        msg_s2c_repo,
        [
            {'delete_msg', 1, fun(MsgId) -> {ok, 1} end}
        ],
        fun() ->
            ?assertEqual({ok, 1}, msg_s2c_ds:delete_msg(MsgId))
        end
    ).

send_nosave_uses_current_send_7_contract_test_() ->
    FromId = 0,
    ToUid = 1,
    Action = <<"notification">>,
    MsgType = <<"system">>,
    Payload = #{<<"content">> => <<"Test">>},
    MsgId = <<"s2c_msg_1">>,
    EncodedMsg = <<"encoded-msg">>,
    Msg = #{<<"id">> => MsgId},
    EncodedFrom = encoded_uid(FromId),
    EncodedTo = encoded_uid(ToUid),
    ?WITH_MECKS(
        [
            {elib_id, [
                {'gen', 1, fun("s2c") -> MsgId end}
            ]},
            {message_ds, [
                {'assemble_msg', 8, fun(
                    <<"S2C">>,
                    EncodedFrom,
                    EncodedTo,
                    Payload,
                    MsgId,
                    MsgType,
                    Action,
                    null
                ) ->
                    Msg
                end}
            ]},
            {jsone, [
                {'encode', 2, fun(Msg, [native_utf8]) -> EncodedMsg end}
            ]},
            {imboy_syn, [
                {'publish', 2, fun(ToUid, EncodedMsg) -> ok end}
            ]}
        ],
        fun() ->
            ?assertEqual(
                ok, msg_s2c_ds:send(FromId, [ToUid], Action, MsgType, null, Payload, nosave)
            ),
            ?assert(meck:called(imboy_syn, publish, [ToUid, EncodedMsg]))
        end
    ).

send_save_persists_payload_and_schedules_retry_test_() ->
    FromId = 0,
    ToUid = 1,
    Action = <<"notification">>,
    MsgType = <<"system">>,
    Payload = #{<<"content">> => <<"Persist me">>},
    MsgId = <<"s2c_msg_2">>,
    EncodedMsg = <<"encoded-msg">>,
    PayloadJson = <<"payload-json">>,
    CreatedAt = <<"2026-03-16T00:00:00Z">>,
    Msg = #{<<"id">> => MsgId},
    EncodedFrom = encoded_uid(FromId),
    EncodedTo = encoded_uid(ToUid),
    ?WITH_MECKS(
        [
            {elib_id, [
                {'gen', 1, fun("s2c") -> MsgId end}
            ]},
            {message_ds, [
                {'assemble_msg', 8, fun(
                    <<"S2C">>,
                    EncodedFrom,
                    EncodedTo,
                    Payload,
                    MsgId,
                    MsgType,
                    Action,
                    null
                ) ->
                    Msg
                end},
                {'send_next', 4, fun(ToUid, MsgId, EncodedMsg, [0, 1000000, 1000000]) -> ok end}
            ]},
            {jsone, [
                {'encode', 2, fun(Value, [native_utf8]) ->
                    case Value of
                        #{<<"id">> := MsgId} -> EncodedMsg;
                        Payload -> PayloadJson
                    end
                end}
            ]},
            {elib_dt, [
                {'now', 0, fun() -> CreatedAt end}
            ]},
            {msg_store_ds, [
                {enqueue, 3, fun(_, _, _) -> ok end},
                {stage, 10, fun(
                    <<"s2c">>,
                    MsgId,
                    MsgType,
                    Action,
                    null,
                    PayloadJson,
                    FromId,
                    ToUid,
                    CreatedAt,
                    CreatedAt
                ) ->
                    {ok, new}
                end}
            ]},
            {msg_s2c_repo, [
                {'count_by_to_id', 1, fun(ToUid) -> 0 end},
                {'write_msg', 9, fun(
                    CreatedAt,
                    MsgId,
                    PayloadJson,
                    FromId,
                    ToUid,
                    CreatedAt,
                    Action,
                    MsgType,
                    null
                ) ->
                    {ok, saved}
                end}
            ]}
        ],
        fun() ->
            ?assertEqual(
                ok, msg_s2c_ds:send(FromId, [ToUid], Action, MsgType, null, Payload, save)
            ),
            ?assert(
                meck:called(message_ds, send_next, [ToUid, MsgId, EncodedMsg, [0, 1000000, 1000000]])
            )
        end
    ).
