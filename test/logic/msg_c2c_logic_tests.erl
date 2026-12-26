-module(msg_c2c_logic_tests).
-include_lib("eunit/include/eunit.hrl").
-include("eunit_setup.hrl").

c2c_success_sends_server_ack_and_dispatch_test_() ->
    ?WITH_MECKS(
        c2c_journal_mecks(#{
            peer_checks => [],
            agent_reply => false,
            lease_result => {ok, test_lease, c2c_wal_proof()},
            append_result => {ok, new, c2c_wal_partition(), 1}
        }),
        fun() ->
            MsgId = <<"msg_c2c_ok_001">>,
            Data = #{
                <<"to">> => <<"456">>,
                <<"from">> => <<"spoofed-account">>,
                <<"sender_did">> => <<"spoofed-device">>,
                <<"payload">> => #{<<"content">> => <<"hello">>},
                <<"created_at">> => 1708768700000,
                <<"msg_type">> => <<"text">>,
                <<"action">> => <<>>,
                <<"e2ee">> => null,
                journal_auth_context => c2c_wal_auth()
            },
            %% Use production connection stamping before the business entry.
            Stamped = message_ds:stamp_sender_device(
                Data, #{did => <<"server-device">>, dtype => <<"android">>}
            ),
            ?assertEqual(ok, msg_c2c_logic:c2c(MsgId, 123, Stamped)),
            Ack = receive_journal_ack(MsgId),
            ?assertEqual(<<"C2C_SERVER_ACK">>, maps:get(<<"type">>, Ack)),
            ?assertEqual(MsgId, maps:get(<<"in_reply_to">>, Ack)),
            ?assertEqual(91, maps:get(<<"conv_seq">>, Ack)),
            %% The Journal append boundary receives the validated context.
            ?assertEqual(
                1, meck:num_calls(msg_journal_writer, append_context_with_lease, 4)
            ),
            Context = meck:capture(1, msg_journal_writer, append_context_with_lease, 4, 1),
            ?assertEqual(
                7, meck:capture(1, msg_journal_writer, append_context_with_lease, 4, 2)
            ),
            ?assertEqual(
                c2c_wal_proof(),
                meck:capture(1, msg_journal_writer, append_context_with_lease, 4, 3)
            ),
            Timeout = meck:capture(
                1, msg_journal_writer, append_context_with_lease, 4, 4
            ),
            ?assert(is_integer(Timeout) andalso Timeout > 0),
            ?assertEqual(MsgId, maps:get(msg_id, Context)),
            ?assertEqual(123, maps:get(from_id, Context)),
            ?assertEqual(456, maps:get(to_id, Context)),
            ?assertEqual(<<"text">>, maps:get(msg_type, Context)),
            ?assertEqual(<<>>, maps:get(action, Context)),
            ?assertEqual(null, maps:get(e2ee, Context)),
            ?assertEqual(<<"server-device">>, maps:get(sender_did, Context)),
            PayloadJson = maps:get(payload_json, Context),
            ?assert(is_binary(PayloadJson) andalso byte_size(PayloadJson) > 0),
            ?assertEqual(
                #{<<"content">> => <<"hello">>},
                jsone:decode(PayloadJson, [{object_format, map}])
            ),
            ?assert(
                lists:all(
                    fun(Key) ->
                        Value = maps:get(Key, Context),
                        is_binary(Value) andalso byte_size(Value) > 0
                    end,
                    [created_at, server_ts, accepted_at]
                )
            ),
            %% Lease lookup and one billing meter per newly committed message.
            ?assertEqual(1, meck:num_calls(msg_journal_c2c_lease_cache, get, 3)),
            ?assertEqual(
                c2c_wal_auth(),
                meck:capture(1, msg_journal_c2c_lease_cache, get, 3, 1)
            ),
            ?assertEqual(456, meck:capture(1, msg_journal_c2c_lease_cache, get, 3, 2)),
            ?assertEqual(1, meck:num_calls(billing_meter, meter, 2)),
            ?assertEqual(<<"messages_sent">>, meck:capture(1, billing_meter, meter, 2, 1)),
            ?assertEqual(1, meck:capture(1, billing_meter, meter, 2, 2)),
            %% Async delivery runs once with the committed result and mapping.
            ?assertEqual(1, meck:num_calls(msg_journal_c2c_delivery, after_append, 3)),
            {ok, new, DeliveryPartition, 1} = meck:capture(
                1, msg_journal_c2c_delivery, after_append, 3, 1
            ),
            ?assertEqual(c2c_wal_partition(), DeliveryPartition),
            Event = meck:capture(1, msg_journal_c2c_delivery, after_append, 3, 2),
            ?assertEqual(c2c_wal_partition(), maps:get(partition_key, Event)),
            ?assert(
                is_binary(maps:get(payload, Event)) andalso
                    byte_size(maps:get(payload, Event)) > 0
            ),
            ?assertEqual(
                #{
                    <<"partition_key">> => c2c_wal_partition(),
                    <<"cutover_epoch">> => 7,
                    <<"journal_start_seq">> => 1,
                    <<"conv_start_seq">> => 91
                },
                meck:capture(1, msg_journal_c2c_delivery, after_append, 3, 3)
            ),
            %% Legacy staging and direct-send paths are gone from WAL sends.
            ?assertEqual(0, meck:num_calls(msg_store_ds, stage_with_sequence, 13)),
            ?assertEqual(0, meck:num_calls(msg_store_ds, enqueue, 3)),
            ?assertEqual(0, meck:num_calls(imboy_message_helper, encode_and_send, 4))
        end
    ).

%% #325：面聊记录卡片（T17 分享卡）在 Journal 通道逐键放行——受控定位
%% 载荷（content/title/record_id 数字串）与 text 同一受理链，落定即投递。
c2c_talk_record_card_commits_test_() ->
    ?WITH_MECKS(
        c2c_journal_mecks(#{
            peer_checks => [],
            agent_reply => false,
            lease_result => {ok, test_lease, c2c_wal_proof()},
            append_result => {ok, new, c2c_wal_partition(), 1}
        }),
        fun() ->
            MsgId = <<"msg_c2c_card_001">>,
            Stamped = message_ds:stamp_sender_device(
                c2c_wal_card_data(), #{did => <<"server-device">>, dtype => <<"android">>}
            ),
            ?assertEqual(ok, msg_c2c_logic:c2c(MsgId, 123, Stamped)),
            Ack = receive_journal_ack(MsgId),
            ?assertEqual(<<"C2C_SERVER_ACK">>, maps:get(<<"type">>, Ack)),
            Context = meck:capture(1, msg_journal_writer, append_context_with_lease, 4, 1),
            ?assertEqual(<<"talk_record_card">>, maps:get(msg_type, Context)),
            PayloadJson = jsone:decode(maps:get(payload_json, Context), [{object_format, map}]),
            ?assertEqual(
                #{
                    <<"content">> => <<"面聊记录"/utf8>>,
                    <<"title">> => <<"面聊记录"/utf8>>,
                    <<"record_id">> => <<"9007199254740993">>
                },
                PayloadJson
            )
        end
    ).

%% 卡片只认纯定位形态：引用/焚毁元数据（payload 回声键或顶层 expire_secs）
%% 都会被投递回放面拒脸——落定不可达的消息必须在受理面直接拒绝。
c2c_talk_record_card_rejects_metadata_test_() ->
    [
        ?_test(
            ?WITH_MECKS(card_reject_mecks(), fun() ->
                assert_card_rejected(card_data_with(#{<<"reply_to">> => <<"m-1">>}))
            end)
        ),
        ?_test(
            ?WITH_MECKS(card_reject_mecks(), fun() ->
                assert_card_rejected(card_data_with(#{<<"expire_secs">> => 60}))
            end)
        ),
        ?_test(
            ?WITH_MECKS(card_reject_mecks(), fun() ->
                assert_card_rejected(top_level_expire_card())
            end)
        )
    ].

%% record_id 必须是非空十进制数字串（与客户端 sender 的正则同口径）。
c2c_talk_record_card_rejects_bad_locator_test_() ->
    [
        ?_test(
            ?WITH_MECKS(card_reject_mecks(), fun() ->
                assert_card_rejected(card_data_with(#{<<"record_id">> => <<"12ab">>}))
            end)
        ),
        ?_test(
            ?WITH_MECKS(card_reject_mecks(), fun() ->
                assert_card_rejected(card_data_with(#{<<"record_id">> => <<>>}))
            end)
        ),
        ?_test(
            ?WITH_MECKS(card_reject_mecks(), fun() ->
                assert_card_rejected(card_data_with(#{<<"record_id">> => 123}))
            end)
        )
    ].

card_reject_mecks() ->
    c2c_journal_mecks(#{peer_checks => [], agent_reply => false}).

card_data_with(PayloadOverrides) ->
    Data = c2c_wal_card_data(),
    Payload = maps:get(<<"payload">>, Data),
    Data#{<<"payload">> => maps:merge(Payload, PayloadOverrides)}.

top_level_expire_card() ->
    (card_data_with(#{}))#{<<"expire_secs">> => 60}.

assert_card_rejected(Data) ->
    MsgId = <<"msg_c2c_card_reject">>,
    Stamped = message_ds:stamp_sender_device(
        Data, #{did => <<"server-device">>, dtype => <<"android">>}
    ),
    Result = msg_c2c_logic:c2c(MsgId, 123, Stamped),
    assert_service_unavailable(MsgId, Result),
    ?assertEqual(0, meck:num_calls(msg_journal_writer, append_context_with_lease, 4)).

%% Real friend/denylist facts gate lives in msg_journal_lease_repo:read/5
%% (covered by msg_journal_m05_lease_pg_tests); the WAL lease boundary is
%% fail-closed and the send path no longer calls friend_ds.
c2c_not_friend_returns_reply_test_() ->
    ?WITH_MECKS(
        c2c_journal_mecks(#{lease_result => {error, denied}}),
        fun() ->
            MsgId = <<"msg_c2c_not_friend_001">>,
            Result = msg_c2c_logic:c2c(MsgId, 123, c2c_wal_stamped()),
            assert_service_unavailable(MsgId, Result),
            assert_lease_checked(),
            ?assertEqual(
                0, meck:num_calls(msg_journal_writer, append_context_with_lease, 4)
            ),
            ?assertEqual(0, meck:num_calls(billing_meter, meter, 2)),
            ?assertEqual(0, meck:num_calls(msg_journal_c2c_delivery, after_append, 3)),
            ?assertEqual(0, meck:num_calls(friend_ds, check_relationship_result, 2))
        end
    ).

%% Legacy in_denylist reply is removed; the real denylist gate is the lease
%% fact read in msg_journal_m05_lease_pg_tests. Lease denial fails closed.
c2c_in_denylist_returns_reply_test_() ->
    ?WITH_MECKS(
        c2c_journal_mecks(#{lease_result => {error, denied}}),
        fun() ->
            MsgId = <<"msg_c2c_deny_001">>,
            Result = msg_c2c_logic:c2c(MsgId, 123, c2c_wal_stamped()),
            assert_service_unavailable(MsgId, Result),
            assert_lease_checked(),
            ?assertEqual(
                0, meck:num_calls(msg_journal_writer, append_context_with_lease, 4)
            ),
            ?assertEqual(0, meck:num_calls(msg_journal_c2c_delivery, after_append, 3)),
            ?assertEqual(0, meck:num_calls(friend_ds, check_relationship_result, 2))
        end
    ).

%% G3 gap: WAL-only send has no AI-agent exemption. Lease facts deny agent
%% peers before any send-side agent lookup; ai_agent_ds is not consulted.
c2c_to_enabled_agent_skips_friend_check_test_() ->
    ?WITH_MECKS(
        c2c_journal_mecks(#{lease_result => {error, denied}}),
        fun() ->
            MsgId = <<"msg_c2c_agent_ok_001">>,
            Result = msg_c2c_logic:c2c(MsgId, 123, c2c_wal_stamped()),
            assert_service_unavailable(MsgId, Result),
            assert_lease_checked(),
            ?assertEqual(
                0, meck:num_calls(msg_journal_writer, append_context_with_lease, 4)
            ),
            ?assertEqual(0, meck:num_calls(ai_agent_ds, is_agent, 1)),
            ?assertEqual(0, meck:num_calls(billing_meter, meter, 2))
        end
    ).

%% G3 gap: agent peer with a denylisted lease fact fails closed; no WAL
%% append and no legacy reply or agent lookup on the send path.
c2c_to_agent_still_blocked_when_denylisted_test_() ->
    ?WITH_MECKS(
        c2c_journal_mecks(#{lease_result => {error, denied}}),
        fun() ->
            MsgId = <<"msg_c2c_agent_deny_001">>,
            Result = msg_c2c_logic:c2c(MsgId, 123, c2c_wal_stamped()),
            assert_service_unavailable(MsgId, Result),
            assert_lease_checked(),
            ?assertEqual(
                0, meck:num_calls(msg_journal_writer, append_context_with_lease, 4)
            ),
            ?assertEqual(0, meck:num_calls(msg_journal_c2c_delivery, after_append, 3)),
            ?assertEqual(0, meck:num_calls(ai_agent_ds, is_agent, 1))
        end
    ).

%% Non-agent peers follow the same WAL lease gate; friend_ds is no longer
%% consulted in the send path (real facts live in m05 PG lease tests).
c2c_to_non_agent_keeps_friend_check_test_() ->
    ?WITH_MECKS(
        c2c_journal_mecks(#{lease_result => {error, denied}}),
        fun() ->
            MsgId = <<"msg_c2c_nonagent_001">>,
            Result = msg_c2c_logic:c2c(MsgId, 123, c2c_wal_stamped()),
            assert_service_unavailable(MsgId, Result),
            assert_lease_checked(),
            ?assertEqual(0, meck:num_calls(friend_ds, check_relationship_result, 2)),
            ?assertEqual(
                0, meck:num_calls(msg_journal_writer, append_context_with_lease, 4)
            )
        end
    ).

%% WAL-only acceptance records reply_to_msg_id without a PostgreSQL lookup;
%% from_id/snippet stay null (same-conversation integrity is enforced on the
%% PG read side). Invalid reply shape is covered by
%% msg_journal_c2c_cutover_tests.
c2c_reply_to_missing_message_emits_msg_not_found_reply_test_() ->
    ?WITH_MECKS(
        c2c_journal_mecks(#{}),
        fun() ->
            MsgId = <<"msg_c2c_reply_missing_001">>,
            Data0 = (c2c_wal_data())#{
                <<"payload">> => #{<<"content">> => <<"reply">>},
                <<"reply_to">> => #{
                    <<"msg_id">> => <<"missing_reply_msg">>,
                    <<"from_id">> => <<"456">>
                }
            },
            Data = message_ds:stamp_sender_device(
                Data0, #{did => <<"server-device">>, dtype => <<"android">>}
            ),
            ?assertEqual(ok, msg_c2c_logic:c2c(MsgId, 123, Data)),
            _ = receive_journal_ack(MsgId),
            Context = meck:capture(1, msg_journal_writer, append_context_with_lease, 4, 1),
            ?assertEqual(<<"missing_reply_msg">>, maps:get(reply_to_msg_id, Context)),
            ?assertEqual(null, maps:get(reply_to_from_id, Context)),
            ?assertEqual(null, maps:get(reply_snippet, Context)),
            assert_lease_checked(),
            ?assertEqual(0, meck:num_calls(msg_c2c_repo, find_msg_by_id, 1)),
            ?assertEqual(
                1, meck:num_calls(msg_journal_writer, append_context_with_lease, 4)
            )
        end
    ).

c2c_client_ack_delegates_to_ack_logic_test_() ->
    ?WITH_MECKS(
        [
            {msg_ack_logic, [
                {'client_ack', 4, fun(<<"c2c">>, <<"msg_ack_001">>, 123, <<"did_1">>) -> ok end}
            ]}
        ],
        fun() ->
            ok = msg_c2c_logic:c2c_client_ack(<<"msg_ack_001">>, 123, <<"did_1">>),
            ?assertEqual(1, meck:num_calls(msg_ack_logic, client_ack, 4))
        end
    ).

extract_reply_info_without_reply_to_returns_empty_tuple_test_() ->
    ?TEST_SIMPLE(fun() ->
        ?assertEqual({<<>>, 0, <<>>}, msg_c2c_logic:extract_reply_info(#{}))
    end).

extract_reply_info_with_json_payload_extracts_content_test_() ->
    ?WITH_MECKS(
        [
            {msg_c2c_repo, [
                {'find_msg_by_id', 1, fun(<<"origin_msg_001">>) ->
                    {ok, #{<<"payload">> => <<"{\"content\":\"hello reply\"}">>}}
                end}
            ]}
        ],
        fun() ->
            Data = #{
                <<"reply_to">> => #{
                    <<"msg_id">> => <<"origin_msg_001">>,
                    <<"from_id">> => <<"456">>
                }
            },

            {ReplyToMsgId, ReplyToFromId, ReplySnippet} = msg_c2c_logic:extract_reply_info(Data),
            ?assertEqual(<<"origin_msg_001">>, ReplyToMsgId),
            ?assertEqual(456, ReplyToFromId),
            ?assertEqual(<<"hello reply">>, ReplySnippet)
        end
    ).

extract_reply_info_with_non_json_payload_falls_back_to_raw_snippet_test_() ->
    ?WITH_MECKS(
        [
            {msg_c2c_repo, [
                {'find_msg_by_id', 1, fun(<<"origin_msg_002">>) ->
                    {ok, #{<<"payload">> => <<"plain payload text">>}}
                end}
            ]}
        ],
        fun() ->
            Data = #{
                <<"reply_to">> => #{
                    <<"msg_id">> => <<"origin_msg_002">>,
                    <<"from_id">> => <<"456">>
                }
            },

            {ReplyToMsgId, ReplyToFromId, ReplySnippet} = msg_c2c_logic:extract_reply_info(Data),
            ?assertEqual(<<"origin_msg_002">>, ReplyToMsgId),
            ?assertEqual(456, ReplyToFromId),
            ?assertEqual(<<"plain payload text">>, ReplySnippet)
        end
    ).

%% Lease plaintext_forbidden keeps its documented policy_violation mapping;
%% all WAL and legacy side effects stay zero.
c2c_plaintext_blocked_when_encryption_required_test_() ->
    ?WITH_MECKS(
        c2c_journal_mecks(#{lease_result => {error, plaintext_forbidden}}),
        fun() ->
            MsgId = <<"msg_c2c_plaintext_blocked_001">>,
            Result = msg_c2c_logic:c2c(MsgId, 123, c2c_wal_stamped()),
            assert_policy_violation(MsgId, Result),
            ?assertEqual(
                0, meck:num_calls(msg_journal_writer, append_context_with_lease, 4)
            ),
            ?assertEqual(0, meck:num_calls(billing_meter, meter, 2)),
            ?assertEqual(0, meck:num_calls(msg_journal_c2c_delivery, after_append, 3)),
            ?assertEqual(0, meck:num_calls(msg_store_ds, stage_with_sequence, 13)),
            ?assertEqual(0, meck:num_calls(msg_store_ds, enqueue, 3)),
            ?assertEqual(0, meck:num_calls(imboy_message_helper, encode_and_send, 4))
        end
    ).

%% G3 gap: AI agent peers get no plaintext exemption in WAL-only sends. The
%% lease facts (m05 PG gate) deny them fail-closed.
c2c_plaintext_allowed_for_agent_peer_when_encryption_required_test_() ->
    ?WITH_MECKS(
        c2c_journal_mecks(#{lease_result => {error, denied}}),
        fun() ->
            MsgId = <<"msg_c2c_agent_plaintext_001">>,
            Data = (c2c_wal_stamped())#{
                <<"payload">> => #{<<"content">> => <<"你好"/utf8>>}
            },
            Result = msg_c2c_logic:c2c(MsgId, 123, Data),
            assert_service_unavailable(MsgId, Result),
            assert_lease_checked(),
            ?assertEqual(
                0, meck:num_calls(msg_journal_writer, append_context_with_lease, 4)
            ),
            ?assertEqual(0, meck:num_calls(ai_agent_ds, is_agent, 1)),
            ?assertEqual(0, meck:num_calls(billing_meter, meter, 2))
        end
    ).

%% E-P0-2 / Issue #238: E2EE bodies fail closed in the WAL-only plaintext
%% path (journal_text_context rejects any non-null e2ee) with zero side effects.
c2c_e2ee_message_allowed_when_encryption_required_test_() ->
    ?WITH_MECKS(
        c2c_journal_mecks(#{}),
        fun() ->
            MsgId = <<"msg_c2c_e2ee_allowed_001">>,
            Data = (c2c_wal_stamped())#{
                <<"payload">> => <<"nonce.ciphertext">>,
                <<"e2ee">> => #{<<"e2ee">> => true}
            },
            Result = msg_c2c_logic:c2c(MsgId, 123, Data),
            assert_service_unavailable(MsgId, Result),
            ?assertEqual(
                0, meck:num_calls(msg_journal_writer, append_context_with_lease, 4)
            ),
            ?assertEqual(0, meck:num_calls(billing_meter, meter, 2)),
            ?assertEqual(0, meck:num_calls(msg_journal_c2c_delivery, after_append, 3)),
            ?assertEqual(0, meck:num_calls(msg_store_ds, stage_with_sequence, 13))
        end
    ).

c2c_edit_plaintext_blocked_when_encryption_required_test_() ->
    ?WITH_MECKS(
        [
            {elib_log, [
                {'internal_log', 4, fun(_, _, _, _) -> ok end},
                {'internal_log', 5, fun(_, _, _, _, _) -> ok end}
            ]},
            %% 透明 AI 豁免分支：对端是真人（非 agent），明文编辑维持拒收
            {ai_agent_ds, [
                {'is_agent', 1, fun(456) -> false end}
            ]},
            {imboy_policy, [
                {'validate_message_write', 5, fun(_, _, _, _, _) ->
                    {error, <<"encrypted_message_required">>}
                end}
            ]},
            {msg_c2c_ds, [
                {'replay_action', 6, fun(
                    <<"msg_c2c_edit_plaintext_blocked_001">>,
                    <<"orig_c2c_edit_001">>,
                    123,
                    456,
                    <<"edit">>,
                    <<"new content">>
                ) ->
                    {error, not_found}
                end},
                {'commit_action', 7, fun(_, _, _, _, _, _, _) ->
                    error(unexpected_commit_action)
                end},
                {'find_msg_by_id', 1, fun(<<"orig_c2c_edit_001">>) ->
                    {ok, #{
                        <<"from_id">> => 123, <<"to_id">> => 456, <<"created_at">> => 1700000000000
                    }}
                end},
                {'edit_offline_msg', 5, fun(_, _, _, _, _) -> ok end}
            ]},
            {elib_dt, [
                {'rfc3339_to', 2, fun(_, millisecond) -> 1700000000000 end},
                {'millisecond', 0, fun() -> 1700000060000 end},
                {'now', 0, fun() -> <<"2026-02-28T12:00:00Z">> end}
            ]}
        ],
        fun() ->
            MsgId = <<"msg_c2c_edit_plaintext_blocked_001">>,
            Data = #{
                <<"to">> => <<"456">>,
                <<"from">> => <<"123">>,
                <<"payload">> => #{
                    <<"original_msg_id">> => <<"orig_c2c_edit_001">>,
                    <<"content">> => <<"new content">>,
                    <<"msg_type">> => <<"text">>
                },
                <<"e2ee">> => null
            },

            {reply, Reply} = msg_c2c_logic:c2c_edit(MsgId, 123, Data),
            ?assertEqual(<<"S2C">>, maps:get(<<"type">>, Reply)),
            ?assertEqual(<<"policy_violation">>, maps:get(<<"action">>, Reply)),
            ?assertEqual(
                <<"encrypted_message_required">>,
                maps:get(<<"reason">>, maps:get(<<"payload">>, Reply))
            ),
            ?assertEqual(0, meck:num_calls(msg_c2c_ds, edit_offline_msg, 5)),
            ?assertEqual(1, meck:num_calls(msg_c2c_ds, replay_action, 6)),
            ?assertEqual(1, meck:num_calls(msg_c2c_ds, find_msg_by_id, 1)),
            ?assertEqual(0, meck:num_calls(msg_c2c_ds, commit_action, 7))
        end
    ).

%% v2.0 信封：msg_type/action 在顶层，payload 仅 original_msg_id/content，
%% e2ee 为空串。回归：do_c2c_edit_plain 曾 maps:get(<<"msg_type">>, Payload)
%% 无缺省，对 v2.0 客户端直接 badkey 崩溃，客户端只收到 invalid_json
%% （J18.d 真机复现）。
c2c_edit_plain_v2_envelope_reads_top_level_msg_type_test_() ->
    ?WITH_MECKS(
        [
            {elib_log, [
                {'internal_log', 4, fun(_, _, _, _) -> ok end},
                {'internal_log', 5, fun(_, _, _, _, _) -> ok end}
            ]},
            {imboy_policy, [
                {'validate_message_write', 5, fun(
                    <<"C2C">>, MsgType, <<"message_edit">>, _, _
                ) when
                    MsgType =:= <<"text">>; MsgType =:= <<"custom">>
                ->
                    ok
                end}
            ]},
            {user_logic, [
                {'is_online', 1, fun(456) -> true end}
            ]},
            {msg_c2c_ds, [
                {'replay_action', 6, fun
                    (
                        <<"msg_c2c_edit_v2_001">>,
                        <<"orig_c2c_edit_v2_001">>,
                        123,
                        456,
                        <<"edit">>,
                        <<"new content v2">>
                    ) ->
                        {error, not_found};
                    (
                        <<"archive-edit">>,
                        <<"orig_c2c_edit_v2_001">>,
                        123,
                        456,
                        <<"edit">>,
                        <<"new content v2">>
                    ) ->
                        {error, not_found}
                end},
                {'commit_action', 7, fun(
                    Request,
                    <<"orig_c2c_edit_v2_001">>,
                    123,
                    456,
                    <<"edit">>,
                    Window,
                    ReceiptContent
                ) when
                    Request =:= <<"msg_c2c_edit_v2_001">>; Request =:= <<"archive-edit">>
                ->
                    Expected =
                        case Request of
                            <<"msg_c2c_edit_v2_001">> -> <<"new content v2">>;
                            <<"archive-edit">> -> {<<"new content v2">>, <<"custom">>}
                        end,
                    ?assertEqual(Expected, ReceiptContent),
                    mock_commit_action(
                        Request,
                        <<"orig_c2c_edit_v2_001">>,
                        123,
                        456,
                        <<"edit">>,
                        Window,
                        ReceiptContent
                    )
                end},
                {'find_msg_by_id', 1, fun(<<"orig_c2c_edit_v2_001">>) ->
                    {ok, #{
                        <<"from_id">> => 123, <<"to_id">> => 456, <<"created_at">> => 1700000000000
                    }}
                end},
                {'edit_offline_msg', 5, fun(_, _, _, _, _) -> ok end}
            ]},
            {msg_store_ds, [
                {'find_staged', 2, fun(<<"c2c">>, <<"orig_c2c_edit_v2_001">>) ->
                    {error, not_found}
                end}
            ]},
            {msg_archive_ds, [
                {'find_c2c_action_target', 3, fun(<<"orig_c2c_edit_v2_001">>, 123, 456) ->
                    {ok, #{
                        <<"from_id">> => 123, <<"to_id">> => 456, <<"accepted_at">> => 1700000000000
                    }}
                end}
            ]},
            {imboy_message_helper, [
                {'encode_and_send', 4, fun(_, _, _, _) -> ok end}
            ]},
            {elib_dt, [
                {'rfc3339_to', 2, fun(_, millisecond) -> 1700000000000 end},
                {'millisecond', 0, fun() -> 1700000060000 end},
                {'now', 0, fun() -> <<"2026-02-28T12:00:00Z">> end}
            ]}
        ],
        fun() ->
            MsgId = <<"msg_c2c_edit_v2_001">>,
            Data = #{
                <<"to">> => <<"456">>,
                <<"from">> => <<"123">>,
                <<"msg_type">> => <<"text">>,
                <<"action">> => <<"message_edit">>,
                <<"payload">> => #{
                    <<"original_msg_id">> => <<"orig_c2c_edit_v2_001">>,
                    <<"content">> => <<"new content v2">>
                },
                <<"e2ee">> => <<>>
            },

            {reply, Ack} = msg_c2c_logic:c2c_edit(MsgId, 123, Data),
            ?assertEqual(<<"message_edit_ack">>, maps:get(<<"action">>, Ack)),
            ?assertEqual(<<"text">>, maps:get(<<"msg_type">>, Ack)),
            ?assertEqual(
                <<"new content v2">>,
                maps:get(<<"content">>, maps:get(<<"payload">>, Ack))
            ),
            meck:expect(msg_c2c_ds, find_msg_by_id, fun(_) -> {error, not_found} end),
            ArchiveData = Data#{<<"msg_type">> => <<"custom">>},
            {reply, ArchiveAck} = msg_c2c_logic:c2c_edit(<<"archive-edit">>, 123, ArchiveData),
            ?assertEqual(<<"custom">>, maps:get(<<"msg_type">>, ArchiveAck)),
            ?assertEqual(<<"message_edit_ack">>, maps:get(<<"action">>, ArchiveAck)),
            ?assertEqual(maps:get(<<"payload">>, Ack), maps:get(<<"payload">>, ArchiveAck)),
            ?assertEqual(1, meck:num_calls(msg_archive_ds, find_c2c_action_target, 3)),
            ArchivedPayload = maps:get(<<"payload">>, ArchiveAck),
            meck:expect(msg_c2c_ds, replay_action, fun(
                <<"archive-edit">>,
                <<"orig_c2c_edit_v2_001">>,
                123,
                456,
                <<"edit">>,
                <<"new content v2">>
            ) ->
                {ok, ArchivedPayload#{ack_msg_type => <<"custom">>}}
            end),
            meck:expect(msg_archive_ds, find_c2c_action_target, fun(_, _, _) ->
                {error, not_found}
            end),
            meck:expect(user_logic, is_online, fun(_) -> false end),
            {reply, Retry} = msg_c2c_logic:c2c_edit(<<"archive-edit">>, 123, ArchiveData),
            ?assertEqual(ArchiveAck, Retry),
            {reply, TypeRetry} = msg_c2c_logic:c2c_edit(
                <<"archive-edit">>, 123, ArchiveData#{<<"msg_type">> => <<"text">>}
            ),
            ?assertEqual(ArchiveAck, TypeRetry),
            ?assertNot(maps:is_key(ack_msg_type, ArchivedPayload)),
            ?assertNot(maps:is_key(<<"server_ack_msg_type">>, ArchivedPayload)),
            ?assertEqual(1, meck:num_calls(msg_archive_ds, find_c2c_action_target, 3)),
            ?assertEqual(2, meck:num_calls(imboy_message_helper, encode_and_send, 4)),
            ?assertEqual(0, meck:num_calls(msg_c2c_ds, edit_offline_msg, 5)),
            ?assertEqual(4, meck:num_calls(msg_c2c_ds, replay_action, 6)),
            ?assertEqual(2, meck:num_calls(msg_c2c_ds, commit_action, 7)),
            ?assertEqual(2, meck:num_calls(msg_c2c_ds, find_msg_by_id, 1)),
            ?assertEqual(1, meck:num_calls(msg_store_ds, find_staged, 2))
        end
    ).

c2c_edit_plain_offline_commits_and_replays_test_() ->
    ?WITH_MECKS(
        [
            {msg_c2c_ds, [
                {'find_msg_by_id', 1, fun(_) ->
                    {ok, #{
                        <<"from_id">> => 123,
                        <<"to_id">> => 456,
                        <<"created_at">> => 1700000000000,
                        <<"payload">> => <<"{\"text\":\"old\",\"reply_to\":\"other\"}">>
                    }}
                end},
                {'commit_action', 7, fun mock_commit_action/7},
                {'replay_action', 6, fun(_, _, _, _, _, _) -> {error, not_found} end},
                {'edit_offline_msg', 5, fun(_, _, _, _, _) -> {error, unavailable} end}
            ]},
            {elib_dt, [
                {'millisecond', 0, fun() -> 1700000060000 end},
                {'now', 0, fun() -> <<"2026-02-28T12:00:00Z">> end}
            ]},
            {user_logic, [{'is_online', 1, fun(_) -> false end}]},
            {imboy_message_helper, [{'encode_and_send', 4, fun(_, _, _, _) -> ok end}]},
            {message_ds, [{'assemble_s2c', 3, fun(_, Code, _) -> #{error => Code} end}]}
        ],
        fun() ->
            Data = #{
                <<"to">> => <<"456">>,
                <<"from">> => <<"123">>,
                <<"payload">> => #{
                    <<"original_msg_id">> => <<"original">>,
                    <<"content">> => <<"edited">>,
                    <<"msg_type">> => <<"text">>
                }
            },
            {reply, Denied} = msg_c2c_logic:c2c_edit(<<"edit">>, 123, Data#{<<"to">> => <<"789">>}),
            ?assertEqual(<<"permission_denied">>, maps:get(error, Denied)),
            ?assertEqual(0, meck:num_calls(msg_c2c_ds, edit_offline_msg, 5)),
            ?assertEqual(0, meck:num_calls(msg_c2c_ds, commit_action, 7)),
            {reply, Ack} = msg_c2c_logic:c2c_edit(<<"edit">>, 123, Data),
            ?assertEqual(<<"message_edit_ack">>, maps:get(<<"action">>, Ack)),
            Committed = maps:get(<<"payload">>, Ack),
            ?assertMatch(
                #{<<"original_msg_id">> := <<"original">>, <<"content">> := <<"edited">>},
                Committed
            ),
            ?assertEqual(1700000060000, maps:get(<<"server_ts">>, Ack)),
            meck:expect(msg_c2c_ds, replay_action, fun(
                <<"edit">>, <<"original">>, 123, 456, <<"edit">>, <<"edited">>
            ) ->
                {ok, Committed}
            end),
            meck:expect(user_logic, is_online, fun(456) -> true end),
            ?assertEqual({reply, Ack}, msg_c2c_logic:c2c_edit(<<"edit">>, 123, Data)),
            ?assertEqual(1, meck:num_calls(msg_c2c_ds, commit_action, 7)),
            ?assertEqual(0, meck:num_calls(msg_c2c_ds, edit_offline_msg, 5)),
            ?assertEqual(0, meck:num_calls(imboy_message_helper, encode_and_send, 4))
        end
    ).

c2c_edit_plain_staging_and_lookup_failures_test_() ->
    ?WITH_MECKS(
        [
            {msg_c2c_ds, [
                {'replay_action', 6, fun(_, _, _, _, _, _) -> {error, not_found} end},
                {'commit_action', 7, fun(_, _, _, _, _, _, _) -> {error, unavailable} end},
                {'find_msg_by_id', 1, fun(_) -> {error, not_found} end},
                {'edit_offline_msg', 5, fun(_, _, _, _, _) -> ok end}
            ]},
            {msg_store_ds, [
                {'find_staged', 2, fun(_, _) ->
                    {ok, #{
                        <<"from_id">> => 123,
                        <<"to_id">> => 456,
                        <<"created_at">> => 1700000000000
                    }}
                end}
            ]},
            {elib_pg, [
                {'query', 2, fun(Sql, [Key, <<"original">>, 123, Peer]) ->
                    ?assertEqual(iolist_to_binary([<<"c2c:123:">>, integer_to_binary(Peer)]), Key),
                    ?assertNotEqual(nomatch, binary:match(Sql, <<"chat_type='c2c'">>)),
                    ?assertNotEqual(nomatch, binary:match(Sql, <<"from_id=$3 AND to_id=$4">>)),
                    ?assertNotEqual(
                        nomatch, binary:match(Sql, <<"expire_at > statement_timestamp()">>)
                    ),
                    {ok, []}
                end}
            ]},
            {elib_dt, [{'millisecond', 0, fun() -> 1700000060000 end}]},
            {user_logic, [{'is_online', 1, fun(_) -> false end}]},
            {message_ds, [{'assemble_s2c', 3, fun(_, Code, _) -> #{error => Code} end}]}
        ],
        fun() ->
            Data = #{
                <<"to">> => <<"456">>,
                <<"from">> => <<"123">>,
                <<"payload">> => #{
                    <<"original_msg_id">> => <<"original">>,
                    <<"content">> => <<"edited">>,
                    <<"msg_type">> => <<"text">>
                }
            },
            {reply, Staged} = msg_c2c_logic:c2c_edit(<<"edit">>, 123, Data),
            ?assertEqual(<<"internal_error">>, maps:get(error, Staged)),
            ?assertEqual(1, meck:num_calls(msg_c2c_ds, commit_action, 7)),
            ?assertEqual(0, meck:num_calls(msg_c2c_ds, edit_offline_msg, 5)),
            meck:expect(msg_store_ds, find_staged, fun(_, _) -> {error, not_found} end),
            {reply, Missing} = msg_c2c_logic:c2c_edit(<<"edit">>, 123, Data),
            ?assertEqual(<<"msg_not_found">>, maps:get(error, Missing)),
            {reply, WrongPeer} = msg_c2c_logic:c2c_edit(<<"edit">>, 123, Data#{
                <<"to">> => <<"789">>
            }),
            ?assertEqual(<<"msg_not_found">>, maps:get(error, WrongPeer)),
            {reply, ExpiredRevoke} = msg_c2c_logic:c2c_revoke(<<"revoke">>, 123, Data),
            ?assertEqual(<<"msg_not_found">>, maps:get(error, ExpiredRevoke)),
            ExpiredTarget = #{
                <<"from_id">> => 123,
                <<"to_id">> => 456,
                <<"accepted_at">> => 1700000000000,
                <<"expire_at">> => 1700000060000
            },
            meck:expect(msg_store_ds, find_staged, fun(_, _) -> {ok, ExpiredTarget} end),
            {reply, ExpiredStage} = msg_c2c_logic:c2c_edit(<<"edit">>, 123, Data),
            ?assertEqual(<<"msg_not_found">>, maps:get(error, ExpiredStage)),
            meck:expect(msg_c2c_ds, find_msg_by_id, fun(_) -> {ok, ExpiredTarget} end),
            {reply, ExpiredFormal} = msg_c2c_logic:c2c_revoke(<<"revoke">>, 123, Data),
            ?assertEqual(<<"msg_not_found">>, maps:get(error, ExpiredFormal)),
            ArchiveLookups = lists:sort([
                Peer
             || {_, {elib_pg, query, [_, [_, <<"original">>, 123, Peer]]}, _} <-
                    meck:history(elib_pg)
            ]),
            ?assertEqual([456, 456, 789], ArchiveLookups),
            meck:expect(msg_c2c_ds, find_msg_by_id, fun(_) -> {error, not_found} end),
            meck:expect(msg_store_ds, find_staged, fun(_, _) -> {error, unavailable} end),
            {reply, StageFailure} = msg_c2c_logic:c2c_edit(<<"edit">>, 123, Data),
            ?assertEqual(<<"internal_error">>, maps:get(error, StageFailure)),
            meck:expect(msg_c2c_ds, find_msg_by_id, fun(_) -> {error, unavailable} end),
            {reply, LookupFailure} = msg_c2c_logic:c2c_edit(<<"edit">>, 123, Data),
            ?assertEqual(<<"internal_error">>, maps:get(error, LookupFailure)),
            ?assertEqual(0, meck:num_calls(msg_c2c_ds, edit_offline_msg, 5))
        end
    ).

c2c_edit_e2ee_rejects_other_recipient_test_() ->
    ?WITH_MECKS(
        [
            {msg_c2c_ds, [
                {'find_msg_by_id', 1, fun(_) ->
                    {ok, #{
                        <<"from_id">> => 123,
                        <<"to_id">> => 456,
                        <<"accepted_at">> => 1700000000000
                    }}
                end}
            ]},
            {msg_store_ds, [
                {'find_staged', 2, fun(_, _) ->
                    {ok, #{<<"from_id">> => 123, <<"to_id">> => 456}}
                end}
            ]},
            {message_ds, [
                {'assemble_s2c', 3, fun(_, Code, _) -> #{error => Code} end}
            ]},
            {imboy_message_helper, [{'encode_and_send', 4, fun(_, _, _, _) -> ok end}]}
        ],
        fun() ->
            Data = #{
                <<"to">> => <<"789">>,
                <<"from">> => <<"123">>,
                <<"payload">> => <<"ciphertext">>,
                <<"e2ee">> => #{<<"edit_of">> => <<"original">>}
            },
            {reply, Reply} = msg_c2c_logic:c2c_edit(<<"edit">>, 123, Data),
            ?assertEqual(<<"permission_denied">>, maps:get(error, Reply)),
            meck:expect(msg_c2c_ds, find_msg_by_id, fun(_) -> {error, not_found} end),
            {reply, StagedReply} = msg_c2c_logic:c2c_edit(<<"edit">>, 123, Data),
            ?assertEqual(<<"permission_denied">>, maps:get(error, StagedReply)),
            ?assertEqual(0, meck:num_calls(imboy_message_helper, encode_and_send, 4))
        end
    ).

c2c_edit_e2ee_payload_is_opaque_and_relayed_test_() ->
    ?WITH_MECKS(
        [
            {elib_dt, [
                {'rfc3339_to', 2, fun(_, millisecond) -> 1700000000000 end},
                {'millisecond', 0, fun() -> 1700000065000 end},
                {'now', 0, fun() -> <<"2026-02-28T12:00:00Z">> end}
            ]},
            {msg_c2c_ds, [
                {'find_msg_by_id', 1, fun(<<"orig_c2c_edit_e2ee_001">>) ->
                    {ok, #{
                        <<"from_id">> => 123, <<"to_id">> => 456, <<"created_at">> => 1700000000000
                    }}
                end}
            ]},
            {imboy_policy, [
                {'validate_message_write', 5, fun(_, _, _, _, _) -> ok end}
            ]},
            {user_logic, [
                {'is_online', 1, fun(456) -> true end}
            ]},
            {imboy_message_helper, [
                {'encode_and_send', 4, fun(456, <<"c2c_edit_e2ee_001">>, Msg, <<"c2s">>) ->
                    ?assertEqual(<<"did-sender">>, maps:get(<<"sender_did">>, Msg)),
                    ?assertEqual(<<"android">>, maps:get(<<"sender_dtype">>, Msg)),
                    ok
                end}
            ]}
        ],
        fun() ->
            OpaquePayload = <<"v3-ciphertext-edit-body">>,
            Data = #{
                <<"to">> => <<"456">>,
                <<"from">> => <<"123">>,
                <<"payload">> => OpaquePayload,
                <<"msg_type">> => <<"text">>,
                <<"sender_did">> => <<"did-sender">>,
                <<"sender_dtype">> => <<"android">>,
                <<"e2ee">> => #{
                    <<"meta_version">> => 3,
                    <<"edit_of">> => <<"orig_c2c_edit_e2ee_001">>,
                    <<"relay_action">> => <<"message_edit">>
                }
            },

            {reply, Reply} = msg_c2c_logic:c2c_edit(<<"c2c_edit_e2ee_001">>, 123, Data),
            ?assertEqual(<<"message_edit">>, maps:get(<<"action">>, Reply)),
            ?assertEqual(OpaquePayload, maps:get(<<"payload">>, Reply)),
            ?assertEqual(<<"did-sender">>, maps:get(<<"sender_did">>, Reply)),
            ?assertEqual(1, meck:num_calls(imboy_message_helper, encode_and_send, 4))
        end
    ).

c2c_revoke_success_online_sends_revoke_ack_test_() ->
    ?WITH_MECKS(
        [
            {msg_c2c_ds, [
                {'replay_action', 6, fun(
                    <<"c2c_revoke_001">>, <<"orig_c2c_revoke_001">>, 123, 456, <<"revoke">>, <<>>
                ) ->
                    {error, not_found}
                end},
                {'commit_action', 7, fun(
                    <<"c2c_revoke_001">> = Request,
                    <<"orig_c2c_revoke_001">> = Original,
                    123,
                    456,
                    <<"revoke">>,
                    120000,
                    <<>>
                ) ->
                    mock_commit_action(Request, Original, 123, 456, <<"revoke">>, 120000, <<>>)
                end},
                {'find_msg_by_id', 1, fun(<<"orig_c2c_revoke_001">>) ->
                    {ok, #{
                        <<"from_id">> => 123,
                        <<"to_id">> => 456,
                        <<"created_at">> => 1700000000000
                    }}
                end},
                %% 第 4 参必须是被撤回的原消息 ID（传错则 function_clause 直接挂测试）
                {'revoke_offline_msg', 9, fun(_, _, _, <<"orig_c2c_revoke_001">>, _, _, _, _, _) ->
                    ok
                end}
            ]},
            {elib_dt, [
                {'millisecond', 0, fun() -> 1700000060000 end},
                {'now', 0, fun() -> <<"2026-02-28T12:00:00Z">> end},
                {'rfc3339_to', 2, fun(_, millisecond) -> 1700000000000 end}
            ]},
            {user_logic, [
                {'is_online', 1, fun(456) -> true end}
            ]},
            {user_device_logic, [{'online_dids', 1, fun(456) -> [<<"peer-online">>] end}]},
            {websocket_logic, [
                {'cancel_timer', 3, fun(456, <<"peer-online">>, <<"orig_c2c_revoke_001">>) ->
                    ok
                end}
            ]},
            {imboy_message_helper, [
                {'encode_and_send', 4, fun(456, <<"c2c_revoke_001">>, _Msg, <<"c2s">>) -> ok end}
            ]}
        ],
        fun() ->
            Data = #{
                <<"to">> => <<"456">>,
                <<"from">> => <<"123">>,
                <<"payload">> => #{<<"original_msg_id">> => <<"orig_c2c_revoke_001">>}
            },

            {reply, Reply} = msg_c2c_logic:c2c_revoke(<<"c2c_revoke_001">>, 123, Data),
            ?assertEqual(<<"message_revoke_ack">>, maps:get(<<"action">>, Reply)),
            ?assertEqual(<<"custom">>, maps:get(<<"msg_type">>, Reply)),
            ?assertEqual(1, meck:num_calls(imboy_message_helper, encode_and_send, 4)),
            ?assertEqual(0, meck:num_calls(msg_c2c_ds, revoke_offline_msg, 9)),
            ?assertEqual(1, meck:num_calls(msg_c2c_ds, replay_action, 6)),
            ?assertEqual(1, meck:num_calls(msg_c2c_ds, commit_action, 7)),
            ?assertEqual(0, meck:num_calls(msg_c2c_ds, commit_offline_revoke, 5)),
            ?assertEqual(1, meck:num_calls(websocket_logic, cancel_timer, 3))
        end
    ).

c2c_revoke_offline_failure_is_not_ack_test_() ->
    ?WITH_MECKS(
        [
            {ec_cnv, [{'to_integer', 1, fun erlang:binary_to_integer/1}]},
            {msg_c2c_ds, [
                {'replay_action', 6, fun(
                    <<"revoke">>, <<"original">>, 123, 456, <<"revoke">>, <<>>
                ) ->
                    {error, not_found}
                end},
                {'find_msg_by_id', 1, fun(<<"original">>) ->
                    {ok, #{<<"from_id">> => 123, <<"to_id">> => 456}}
                end},
                {'commit_offline_revoke', 5, fun(<<"revoke">>, <<"original">>, 123, 456, 120000) ->
                    {error, unavailable}
                end}
            ]},
            {elib_dt, [
                {'millisecond', 0, fun() -> 1700000000000 end},
                {'now', 0, fun() -> <<"2026-01-01T00:00:00Z">> end}
            ]},
            {msg_store_repo, [
                {'resolve_accepted_ms', 1, fun(_) -> {ok, 1700000000000, trusted} end}
            ]},
            {user_device_logic, [{'online_dids', 1, fun(_) -> [] end}]},
            {user_logic, [{'is_online', 1, fun(_) -> false end}]},
            {message_ds, [
                {'assemble_s2c', 3, fun(_, Action, _) -> #{<<"action">> => Action} end}
            ]}
        ],
        fun() ->
            Data = #{
                <<"to">> => <<"456">>,
                <<"from">> => <<"123">>,
                <<"payload">> => #{<<"original_msg_id">> => <<"original">>}
            },
            {reply, Reply} = msg_c2c_logic:c2c_revoke(<<"revoke">>, 123, Data),
            ?assertEqual(<<"internal_error">>, maps:get(<<"action">>, Reply)),
            ?assertEqual(1, meck:num_calls(msg_c2c_ds, replay_action, 6)),
            ?assertEqual(1, meck:num_calls(msg_c2c_ds, commit_offline_revoke, 5)),
            ?assertEqual(0, meck:num_calls(msg_c2c_ds, commit_action, 7))
        end
    ).

c2c_revoke_wrong_recipient_and_lookup_failure_test_() ->
    ?WITH_MECKS(
        [
            {ec_cnv, [{'to_integer', 1, fun erlang:binary_to_integer/1}]},
            {msg_c2c_ds, [
                {'replay_action', 6, fun(
                    <<"revoke">>, <<"original">>, 123, 789, <<"revoke">>, <<>>
                ) ->
                    {error, not_found}
                end},
                {'commit_action', 7, fun(_, _, _, _, _, _, _) ->
                    error(unexpected_commit_action)
                end},
                {'commit_offline_revoke', 5, fun(_, _, _, _, _) ->
                    error(unexpected_commit_offline_revoke)
                end},
                {'find_msg_by_id', 1, fun(_) ->
                    {ok, #{<<"from_id">> => 123, <<"to_id">> => 456}}
                end}
            ]},
            {msg_store_ds, [{'find_staged', 2, fun(_, _) -> {error, not_found} end}]},
            {message_ds, [
                {'assemble_s2c', 3, fun(_, Action, _) -> #{<<"action">> => Action} end}
            ]}
        ],
        fun() ->
            Data = #{
                <<"to">> => <<"789">>,
                <<"from">> => <<"123">>,
                <<"payload">> => #{<<"original_msg_id">> => <<"original">>}
            },
            {reply, Denied} = msg_c2c_logic:c2c_revoke(<<"revoke">>, 123, Data),
            ?assertEqual(<<"permission_denied">>, maps:get(<<"action">>, Denied)),
            ?assertEqual(0, meck:num_calls(msg_c2c_ds, commit_action, 7)),
            ?assertEqual(0, meck:num_calls(msg_c2c_ds, commit_offline_revoke, 5)),
            meck:expect(msg_c2c_ds, find_msg_by_id, fun(_) -> {error, unavailable} end),
            {reply, Failed} = msg_c2c_logic:c2c_revoke(<<"revoke">>, 123, Data),
            ?assertEqual(<<"internal_error">>, maps:get(<<"action">>, Failed)),
            ?assertEqual(0, meck:num_calls(msg_store_ds, find_staged, 2)),
            ?assertEqual(2, meck:num_calls(msg_c2c_ds, replay_action, 6)),
            ?assertEqual(2, meck:num_calls(msg_c2c_ds, find_msg_by_id, 1)),
            ?assertEqual(0, meck:num_calls(msg_c2c_ds, commit_action, 7)),
            ?assertEqual(0, meck:num_calls(msg_c2c_ds, commit_offline_revoke, 5))
        end
    ).

c2c_revoke_permission_denied_when_operator_not_sender_test_() ->
    ?WITH_MECKS(
        [
            {message_ds, [
                {'assemble_s2c', 3, fun(
                    <<"c2c_revoke_denied_001">>, <<"permission_denied">>, <<"456">>
                ) ->
                    #{
                        <<"id">> => <<"c2c_revoke_denied_001">>,
                        <<"error">> => <<"permission_denied">>
                    }
                end}
            ]}
        ],
        fun() ->
            Data = #{
                <<"to">> => <<"456">>,
                <<"from">> => <<"789">>,
                <<"payload">> => #{<<"original_msg_id">> => <<"orig_c2c_revoke_002">>}
            },

            {reply, Reply} = msg_c2c_logic:c2c_revoke(<<"c2c_revoke_denied_001">>, 123, Data),
            ?assertEqual(<<"permission_denied">>, maps:get(<<"error">>, Reply))
        end
    ).

c2c_edit_success_online_sends_edit_ack_test_() ->
    ?WITH_MECKS(
        [
            {elib_log, [
                {'internal_log', 4, fun(_, _, _, _) -> ok end},
                {'internal_log', 5, fun(_, _, _, _, _) -> ok end}
            ]},
            {elib_dt, [
                {'now', 0, fun() -> <<"2026-02-28T12:00:00Z">> end},
                {'millisecond', 0, fun() -> 1700000065000 end},
                {'rfc3339_to', 2, fun(_, millisecond) -> 1700000000000 end}
            ]},
            {msg_c2c_ds, [
                {'replay_action', 6, fun(
                    <<"c2c_edit_001">>,
                    <<"orig_c2c_edit_001">>,
                    123,
                    456,
                    <<"edit">>,
                    <<"edited content">>
                ) ->
                    {error, not_found}
                end},
                {'commit_action', 7, fun(
                    <<"c2c_edit_001">> = Request,
                    <<"orig_c2c_edit_001">> = Original,
                    123,
                    456,
                    <<"edit">>,
                    Window,
                    <<"edited content">> = Content
                ) ->
                    mock_commit_action(Request, Original, 123, 456, <<"edit">>, Window, Content)
                end},
                {'find_msg_by_id', 1, fun(<<"orig_c2c_edit_001">>) ->
                    {ok, #{
                        <<"from_id">> => 123, <<"to_id">> => 456, <<"created_at">> => 1700000000000
                    }}
                end}
            ]},
            {user_logic, [
                {'is_online', 1, fun(456) -> true end}
            ]},
            {imboy_message_helper, [
                {'encode_and_send', 4, fun(456, <<"c2c_edit_001">>, _Msg, <<"c2s">>) -> ok end}
            ]}
        ],
        fun() ->
            Data = #{
                <<"to">> => <<"456">>,
                <<"from">> => <<"123">>,
                <<"payload">> => #{
                    <<"original_msg_id">> => <<"orig_c2c_edit_001">>,
                    <<"content">> => <<"edited content">>,
                    <<"msg_type">> => <<"text">>
                }
            },

            {reply, Reply} = msg_c2c_logic:c2c_edit(<<"c2c_edit_001">>, 123, Data),
            ReplyPayload = maps:get(<<"payload">>, Reply),
            ?assertEqual(<<"message_edit_ack">>, maps:get(<<"action">>, Reply)),
            ?assertEqual(<<"text">>, maps:get(<<"msg_type">>, Reply)),
            ?assertEqual(<<"edited content">>, maps:get(<<"content">>, ReplyPayload)),
            ?assertEqual(1, meck:num_calls(imboy_message_helper, encode_and_send, 4)),
            ?assertEqual(1, meck:num_calls(msg_c2c_ds, replay_action, 6)),
            ?assertEqual(1, meck:num_calls(msg_c2c_ds, commit_action, 7))
        end
    ).

c2c_edit_e2ee_offline_is_idempotent_and_keeps_sender_did_test_() ->
    ?WITH_MECKS(
        [
            {elib_dt, [
                {'now', 0, fun() -> <<"2026-02-28T12:00:00Z">> end},
                {'millisecond', 0, fun() -> 1700000065000 end},
                {'rfc3339_to', 2, fun(_, millisecond) -> 1700000000000 end},
                {'to_rfc3339', 1, fun(Value) -> Value end}
            ]},
            {msg_c2c_ds, [
                {'find_msg_by_id', 1, fun(<<"orig_c2c_edit_e2ee_offline_001">>) ->
                    {ok, #{
                        <<"from_id">> => 123, <<"to_id">> => 456, <<"created_at">> => 1700000000000
                    }}
                end},
                {'write_msg_if_absent_with_sender', 9, fun(
                    <<"2026-02-28T12:00:00Z">>,
                    <<"c2c_edit_e2ee_offline_001">>,
                    <<"opaque-edit-ciphertext">>,
                    123,
                    456,
                    <<"2026-02-28T12:00:00Z">>,
                    <<"text">>,
                    _E2EE,
                    <<"did-sender">>
                ) ->
                    ok
                end}
            ]},
            {imboy_policy, [
                {'validate_message_write', 5, fun(_, _, _, _, _) -> ok end}
            ]},
            {message_ds, [
                {'assemble_s2c', 3, fun(Id, Error, To) ->
                    #{<<"id">> => Id, error => Error, <<"to">> => To}
                end}
            ]},
            {user_logic, [
                {'is_online', 1, fun(456) -> false end}
            ]}
        ],
        fun() ->
            Data = #{
                <<"to">> => <<"456">>,
                <<"from">> => <<"123">>,
                <<"msg_type">> => <<"text">>,
                <<"payload">> => <<"opaque-edit-ciphertext">>,
                <<"sender_did">> => <<"did-sender">>,
                <<"e2ee">> => #{
                    <<"meta_version">> => 3,
                    <<"edit_of">> => <<"orig_c2c_edit_e2ee_offline_001">>,
                    <<"relay_action">> => <<"message_edit">>
                }
            },

            {reply, Reply} = msg_c2c_logic:c2c_edit(
                <<"c2c_edit_e2ee_offline_001">>, 123, Data
            ),
            ?assertEqual(<<"message_edit">>, maps:get(<<"action">>, Reply)),
            ?assertEqual(<<"opaque-edit-ciphertext">>, maps:get(<<"payload">>, Reply)),
            ?assertEqual(<<"did-sender">>, maps:get(<<"sender_did">>, Reply)),
            ?assertEqual(1, meck:num_calls(msg_c2c_ds, write_msg_if_absent_with_sender, 9)),
            lists:foreach(
                fun(Reason) ->
                    meck:expect(msg_c2c_ds, write_msg_if_absent_with_sender, fun(
                        _, _, _, _, _, _, _, _, _
                    ) ->
                        {error, Reason}
                    end),
                    {reply, Failed} = msg_c2c_logic:c2c_edit(
                        <<"c2c_edit_e2ee_offline_001">>, 123, Data
                    ),
                    ?assertEqual(<<"internal_error">>, maps:get(error, Failed))
                end,
                [unavailable, conflict_no_insert]
            )
        end
    ).

c2c_edit_permission_denied_when_operator_not_sender_test_() ->
    ?WITH_MECKS(
        [
            {elib_log, [
                {'internal_log', 4, fun(_, _, _, _) -> ok end},
                {'internal_log', 5, fun(_, _, _, _, _) -> ok end}
            ]},
            {message_ds, [
                {'assemble_s2c', 3, fun(
                    <<"c2c_edit_denied_001">>, <<"permission_denied">>, <<"456">>
                ) ->
                    #{<<"id">> => <<"c2c_edit_denied_001">>, <<"error">> => <<"permission_denied">>}
                end}
            ]}
        ],
        fun() ->
            Data = #{
                <<"to">> => <<"456">>,
                <<"from">> => <<"789">>,
                <<"payload">> => #{
                    <<"original_msg_id">> => <<"orig_c2c_edit_002">>,
                    <<"content">> => <<"edited content">>,
                    <<"msg_type">> => <<"text">>
                }
            },

            {reply, Reply} = msg_c2c_logic:c2c_edit(<<"c2c_edit_denied_001">>, 123, Data),
            ?assertEqual(<<"permission_denied">>, maps:get(<<"error">>, Reply))
        end
    ).

c2c_edit_rejected_when_window_expired_test_() ->
    ?WITH_MECKS(
        [
            {msg_c2c_ds, [
                {'replay_action', 6, fun(
                    <<"c2c_edit_expired_001">>,
                    <<"orig_c2c_edit_expired_001">>,
                    123,
                    456,
                    <<"edit">>,
                    <<"edited content">>
                ) ->
                    {error, not_found}
                end},
                {'commit_action', 7, fun(_, _, _, _, _, _, _) ->
                    error(unexpected_expired_edit_commit)
                end},
                {'find_msg_by_id', 1, fun(<<"orig_c2c_edit_expired_001">>) ->
                    {ok, #{
                        <<"from_id">> => 123, <<"to_id">> => 456, <<"created_at">> => 1700000000000
                    }}
                end}
            ]},
            {elib_dt, [
                {'rfc3339_to', 2, fun(_, millisecond) -> 1700000000000 end},
                %% 默认窗口 86400s，超出 1 秒
                {'millisecond', 0, fun() -> 1700000000000 + 86400000 + 1000 end}
            ]}
        ],
        fun() ->
            Data = #{
                <<"to">> => <<"456">>,
                <<"from">> => <<"123">>,
                <<"payload">> => #{
                    <<"original_msg_id">> => <<"orig_c2c_edit_expired_001">>,
                    <<"content">> => <<"edited content">>,
                    <<"msg_type">> => <<"text">>
                }
            },

            {reply, Reply} = msg_c2c_logic:c2c_edit(<<"c2c_edit_expired_001">>, 123, Data),
            ?assertEqual(<<"message_edit_error">>, maps:get(<<"action">>, Reply)),
            ReplyPayload = maps:get(<<"payload">>, Reply),
            ?assertEqual(409, maps:get(<<"code">>, ReplyPayload)),
            ?assertEqual(
                <<"orig_c2c_edit_expired_001">>, maps:get(<<"original_msg_id">>, ReplyPayload)
            ),
            ?assertEqual(1, meck:num_calls(msg_c2c_ds, replay_action, 6)),
            ?assertEqual(0, meck:num_calls(msg_c2c_ds, commit_action, 7))
        end
    ).

c2c_edit_allowed_when_window_disabled_test_() ->
    ?WITH_MECKS(
        [
            {elib_log, [
                {'internal_log', 4, fun(_, _, _, _) -> ok end},
                {'internal_log', 5, fun(_, _, _, _, _) -> ok end}
            ]},
            {msg_c2c_ds, [
                {'replay_action', 6, fun(
                    <<"c2c_edit_nowin_001">>,
                    <<"orig_c2c_edit_nowin_001">>,
                    123,
                    456,
                    <<"edit">>,
                    <<"edited content">>
                ) ->
                    {error, not_found}
                end},
                {'commit_action', 7, fun(
                    <<"c2c_edit_nowin_001">>,
                    <<"orig_c2c_edit_nowin_001">>,
                    123,
                    456,
                    <<"edit">>,
                    0,
                    <<"edited content">>
                ) ->
                    mock_commit_action(
                        <<"c2c_edit_nowin_001">>,
                        <<"orig_c2c_edit_nowin_001">>,
                        123,
                        456,
                        <<"edit">>,
                        0,
                        <<"edited content">>
                    )
                end},
                {'find_msg_by_id', 1, fun(<<"orig_c2c_edit_nowin_001">>) ->
                    {ok, #{
                        <<"from_id">> => 123, <<"to_id">> => 456, <<"created_at">> => 1700000000000
                    }}
                end}
            ]},
            {elib_dt, [
                {'rfc3339_to', 2, fun(_, millisecond) -> 1700000000000 end},
                %% 距创建已远超 24h，但窗口配置为 0（不限制）
                {'millisecond', 0, fun() -> 1700000000000 + 30 * 86400000 end},
                {'now', 0, fun() -> <<"2026-02-28T12:00:00Z">> end}
            ]},
            {user_logic, [
                {'is_online', 1, fun(456) -> true end}
            ]},
            {imboy_message_helper, [
                {'encode_and_send', 4, fun(456, <<"c2c_edit_nowin_001">>, _Msg, <<"c2s">>) ->
                    ok
                end}
            ]}
        ],
        fun() ->
            application:set_env(imboy, msg_edit_window_seconds, 0),
            try
                Data = #{
                    <<"to">> => <<"456">>,
                    <<"from">> => <<"123">>,
                    <<"payload">> => #{
                        <<"original_msg_id">> => <<"orig_c2c_edit_nowin_001">>,
                        <<"content">> => <<"edited content">>,
                        <<"msg_type">> => <<"text">>
                    }
                },

                {reply, Reply} = msg_c2c_logic:c2c_edit(<<"c2c_edit_nowin_001">>, 123, Data),
                ?assertEqual(<<"message_edit_ack">>, maps:get(<<"action">>, Reply)),
                ?assertEqual(1, meck:num_calls(msg_c2c_ds, replay_action, 6)),
                ?assertEqual(1, meck:num_calls(msg_c2c_ds, find_msg_by_id, 1)),
                ?assertEqual(1, meck:num_calls(msg_c2c_ds, commit_action, 7)),
                ?assertEqual(1, meck:num_calls(imboy_message_helper, encode_and_send, 4))
            after
                application:unset_env(imboy, msg_edit_window_seconds)
            end
        end
    ).

%% 机制演进出处：受理事实从原消息 payload 内嵌标记（1e7fd736c 的
%% accepted_revoke/accepted_edit）演进为专属表 c2c_action_receipt（本批 WIP）。
%% C2S *_ack 现走 msg_c2c_ds:consume_action/6 原子消费受理事实，不再经
%% msg_c2c_repo:update_payload_by_msg_id 覆写原行 payload。
c2c_revoke_ack_persists_action_receipt_test_() ->
    ?WITH_MECKS(
        [
            {elib_log, [
                {'internal_log', 4, fun(_, _, _, _) -> ok end},
                {'internal_log', 5, fun(_, _, _, _, _) -> ok end}
            ]},
            {elib_dt, [
                {'millisecond', 0, fun() -> 1700000090000 end}
            ]},
            {imboy_message_helper, [
                {'encode_json', 1, fun(_Map) -> <<"{\"action\":\"message_revoke_ack\"}">> end}
            ]},
            {msg_c2c_ds, [
                {'consume_action', 6, fun(MsgId, OriginalMsgId, AckUid, Action, ContentHash, _P) ->
                    erlang:put(consume_action_args, [
                        MsgId, OriginalMsgId, AckUid, Action, ContentHash
                    ]),
                    ok
                end}
            ]},
            {msg_c2c_repo, [
                {'update_payload_by_msg_id', 2, fun(_, _) -> {ok, 1} end}
            ]}
        ],
        fun() ->
            Data = #{
                <<"payload">> => #{
                    <<"original_msg_id">> => <<"orig_c2c_revoke_003">>
                }
            },

            Result = msg_c2c_logic:c2c_revoke_ack(<<"c2c_revoke_ack_003">>, 123, Data),
            ?assertEqual(ok, Result),
            %% 恰好一次受理事实原子消费，参数与受理契约一致
            ?assertEqual(1, meck:num_calls(msg_c2c_ds, consume_action, 6)),
            ?assertEqual(
                [
                    <<"c2c_revoke_ack_003">>,
                    <<"orig_c2c_revoke_003">>,
                    123,
                    <<"revoke">>,
                    null
                ],
                erlang:get(consume_action_args)
            ),
            %% 旧 payload 内嵌标记覆写路径必须保持下线（防回归）
            ?assertEqual(0, meck:num_calls(msg_c2c_repo, update_payload_by_msg_id, 2))
        end
    ).

c2c_revoke_ack_without_accepted_revoke_must_not_overwrite_original_test_() ->
    ?WITH_MECKS(
        [
            {elib_log, [
                {'internal_log', 4, fun(_, _, _, _) -> ok end},
                {'internal_log', 5, fun(_, _, _, _, _) -> ok end}
            ]},
            {elib_dt, [
                {'millisecond', 0, fun() -> 1700000095000 end}
            ]},
            {imboy_message_helper, [
                {'encode_json', 1, fun(_Map) -> <<"forged payload">> end}
            ]},
            {msg_c2c_repo, [
                {'update_payload_by_msg_id', 2, fun(_, _) -> {ok, 1} end}
            ]}
        ],
        fun() ->
            Data = #{
                <<"from">> => <<"999">>,
                <<"to">> => <<"123">>,
                <<"payload">> => #{
                    <<"original_msg_id">> => <<"orig_c2c_revoke_003">>
                }
            },
            _ = msg_c2c_logic:c2c_revoke_ack(<<"unknown_revoke_request">>, 999, Data),
            ?assertEqual(0, meck:num_calls(msg_c2c_repo, update_payload_by_msg_id, 2))
        end
    ).

c2c_edit_ack_without_accepted_edit_must_not_overwrite_original_test_() ->
    ?WITH_MECKS(
        [
            {elib_log, [
                {'internal_log', 4, fun(_, _, _, _) -> ok end},
                {'internal_log', 5, fun(_, _, _, _, _) -> ok end}
            ]},
            {elib_dt, [
                {'millisecond', 0, fun() -> 1700000095000 end}
            ]},
            {imboy_message_helper, [
                {'encode_json', 1, fun(_Map) -> <<"forged payload">> end}
            ]},
            {msg_c2c_repo, [
                {'update_payload_by_msg_id', 2, fun(_, _) -> {ok, 1} end}
            ]}
        ],
        fun() ->
            Data = #{
                <<"from">> => <<"999">>,
                <<"to">> => <<"123">>,
                <<"payload">> => #{
                    <<"original_msg_id">> => <<"orig_c2c_edit_003">>,
                    <<"content">> => <<"forged-content">>,
                    <<"edited_at">> => 1700000095000
                }
            },
            _ = msg_c2c_logic:c2c_edit_ack(<<"unknown_edit_request">>, 999, Data),
            ?assertEqual(0, meck:num_calls(msg_c2c_repo, update_payload_by_msg_id, 2))
        end
    ).

c2c_routed_forged_revoke_ack_must_not_write_test_() ->
    routed_forged_ack_test(<<"message_revoke_ack">>).

c2c_routed_forged_edit_ack_must_not_write_test_() ->
    routed_forged_ack_test(<<"message_edit_ack">>).

routed_forged_ack_test(Action) ->
    ?WITH_MECKS(
        [
            {elib_log, [
                {'internal_log', 4, fun(_, _, _, _) -> ok end},
                {'internal_log', 5, fun(_, _, _, _, _) -> ok end}
            ]},
            {elib_dt, [
                {'millisecond', 0, fun() -> 1700000095000 end}
            ]},
            {imboy_message_helper, [
                {'encode_json', 1, fun(_Map) -> <<"forged payload">> end}
            ]},
            {msg_c2c_repo, [
                {'update_payload_by_msg_id', 2, fun(_, _) -> {ok, 1} end}
            ]}
        ],
        fun() ->
            Data = #{
                <<"action">> => Action,
                <<"from">> => <<"999">>,
                <<"to">> => <<"123">>,
                <<"payload">> => #{
                    <<"original_msg_id">> => <<"original">>,
                    <<"content">> => <<"forged-content">>,
                    <<"edited_at">> => 1700000095000
                }
            },
            _ = message_router_logic:route(<<"unknown_request">>, 999, Data, <<"C2C">>, <<"{}">>),
            ?assertEqual(0, meck:num_calls(msg_c2c_repo, update_payload_by_msg_id, 2))
        end
    ).

c2c_action_ack_with_invalid_payload_must_not_write_test_() ->
    ?WITH_MECKS(
        [
            {elib_log, [
                {'internal_log', 4, fun(_, _, _, _) -> ok end},
                {'internal_log', 5, fun(_, _, _, _, _) -> ok end}
            ]},
            {elib_dt, [
                {'millisecond', 0, fun() -> 1700000095000 end}
            ]},
            {imboy_message_helper, [
                {'encode_json', 1, fun(_Map) -> <<"unexpected payload">> end}
            ]},
            {msg_c2c_repo, [
                {'update_payload_by_msg_id', 2, fun(_, _) -> {ok, 1} end}
            ]}
        ],
        fun() ->
            InvalidInputs = [
                #{},
                #{<<"payload">> => null},
                #{<<"payload">> => #{<<"original_msg_id">> => 123}}
            ],
            lists:foreach(
                fun(Data) ->
                    ?assertEqual(ok, msg_c2c_logic:c2c_revoke_ack(<<"request">>, 999, Data)),
                    ?assertEqual(ok, msg_c2c_logic:c2c_edit_ack(<<"request">>, 999, Data))
                end,
                InvalidInputs
            ),
            ?assertEqual(
                ok,
                msg_c2c_logic:c2c_edit_ack(
                    <<"request">>, 999, #{
                        <<"payload">> => #{<<"original_msg_id">> => <<"original">>}
                    }
                )
            ),
            ?assertEqual(0, meck:num_calls(msg_c2c_repo, update_payload_by_msg_id, 2))
        end
    ).

%% 机制演进出处同 revoke 用例：payload 内嵌标记（1e7fd736c）→ c2c_action_receipt
%% 表（本批 WIP）；edit 另验受理时的内容 sha256 绑定（明文编辑绑定编辑后明文）。
c2c_edit_ack_persists_action_receipt_test_() ->
    ?WITH_MECKS(
        [
            {elib_log, [
                {'internal_log', 4, fun(_, _, _, _) -> ok end},
                {'internal_log', 5, fun(_, _, _, _, _) -> ok end}
            ]},
            {elib_dt, [
                {'millisecond', 0, fun() -> 1700000095000 end}
            ]},
            {imboy_message_helper, [
                {'encode_json', 1, fun(_Map) -> <<"{\"action\":\"message_edit_ack\"}">> end}
            ]},
            {msg_c2c_ds, [
                {'consume_action', 6, fun(MsgId, OriginalMsgId, AckUid, Action, ContentHash, _P) ->
                    erlang:put(consume_action_args, [
                        MsgId, OriginalMsgId, AckUid, Action, ContentHash
                    ]),
                    ok
                end}
            ]},
            {msg_c2c_repo, [
                {'update_payload_by_msg_id', 2, fun(_, _) -> {ok, 1} end}
            ]}
        ],
        fun() ->
            Data = #{
                <<"payload">> => #{
                    <<"original_msg_id">> => <<"orig_c2c_edit_003">>,
                    <<"content">> => <<"edited-content">>,
                    <<"edited_at">> => 1700000095000
                }
            },

            Result = msg_c2c_logic:c2c_edit_ack(<<"c2c_edit_ack_003">>, 123, Data),
            ?assertEqual(ok, Result),
            %% 恰好一次受理事实原子消费；内容绑定 = 受理时编辑后内容的 sha256
            ?assertEqual(1, meck:num_calls(msg_c2c_ds, consume_action, 6)),
            ?assertEqual(
                [
                    <<"c2c_edit_ack_003">>,
                    <<"orig_c2c_edit_003">>,
                    123,
                    <<"edit">>,
                    binary:encode_hex(crypto:hash(sha256, <<"edited-content">>), lowercase)
                ],
                erlang:get(consume_action_args)
            ),
            %% 旧 payload 内嵌标记覆写路径必须保持下线（防回归）
            ?assertEqual(0, meck:num_calls(msg_c2c_repo, update_payload_by_msg_id, 2))
        end
    ).

%% Idempotent resend over the Journal: duplicate append restores the original
%% SERVER_ACK mapping without billing, async delivery, or legacy staging.
c2c_duplicate_resend_acks_without_redelivery_test_() ->
    ?WITH_MECKS(
        c2c_journal_mecks(#{
            append_result => {ok, duplicate, c2c_wal_partition(), 1}
        }),
        fun() ->
            MsgId = <<"msg_c2c_dup_001">>,
            ?assertEqual(ok, msg_c2c_logic:c2c(MsgId, 123, c2c_wal_stamped())),
            _ = receive_journal_ack(MsgId),
            assert_lease_checked(),
            ?assertEqual(
                1, meck:num_calls(msg_journal_writer, append_context_with_lease, 4)
            ),
            ?assertEqual(0, meck:num_calls(billing_meter, meter, 2)),
            ?assertEqual(0, meck:num_calls(msg_journal_c2c_delivery, after_append, 3)),
            ?assertEqual(0, meck:num_calls(elib_async, async, 1)),
            ?assertEqual(0, meck:num_calls(msg_store_ds, stage_with_sequence, 13)),
            ?assertEqual(0, meck:num_calls(msg_store_ds, enqueue, 3)),
            ?assertEqual(0, meck:num_calls(imboy_message_helper, encode_and_send, 4))
        end
    ).

%% ===================================================================
%% Journal WAL-only send tests
%%
%% The send path is WAL-only: lease facts (msg_journal_lease_repo:read/5,
%% covered by msg_journal_m05_lease_pg_tests) decide friend/denylist/policy
%% admission, and msg_journal_send_reply maps plaintext_forbidden to
%% policy_violation. The real policy/auth truth table lives in
%% msg_journal_auth_lease_tests and e2ee_safety_contract_tests.
%% policy_config_meck/1 remains for the revoke control-frame test below.
%% ===================================================================

%% 部署配置桩：Caps 为 capabilities 覆盖项（#{} = 用 community 档默认 e2ee_mode=optional）
policy_config_meck(Caps) ->
    {config_ds, [
        {'get', 2, fun(_Key, Default) -> Default end},
        {'env', 2, fun
            (product_profile, community) -> community;
            (capabilities, #{}) -> Caps;
            %% 其余 key（msg_rate_* 等）一律取默认值，不干扰被测判定
            (_Key, Default) -> Default
        end}
    ]}.

%% Shared Journal WAL-only C2C mocks. Overrides:
%%   lease_result => {ok, Lease, Proof} | {error, Reason}
%%   append_result => {ok, new | duplicate, Partition, Seq} | {error, Reason}
%%   mapping => map() (default epoch 7 / start 1 / conv_start 91)
%%   partition_cutover => raw imboy_journal:partition_cutover/2 return
%%   peer_checks => [] to omit friend_ds/ai_agent_ds mocks
%%   agent_reply => false to omit the ai_agent_reply mock
c2c_journal_mecks(Opts) ->
    Mapping = maps:get(mapping, Opts, c2c_wal_mapping()),
    Cutover = maps:get(
        partition_cutover, Opts, {ok, {ok, Mapping}, c2c_test_leader}
    ),
    LeaseResult = maps:get(lease_result, Opts, c2c_wal_lease_result()),
    AppendResult = maps:get(
        append_result, Opts, {ok, new, c2c_wal_partition(), 1}
    ),
    PeerChecks =
        case maps:get(peer_checks, Opts, default) of
            default ->
                [
                    {friend_ds, [
                        {'check_relationship_result', 2, fun(_, _) ->
                            {true, false}
                        end}
                    ]},
                    {ai_agent_ds, [
                        {'is_agent', 1, fun(_) -> false end}
                    ]}
                ];
            Checks ->
                Checks
        end,
    AgentReplyMocks =
        case maps:get(agent_reply, Opts, true) of
            true ->
                [{ai_agent_reply, [{'maybe_dispatch', 3, fun(_, _, _) -> ok end}]}];
            false ->
                []
        end,
    [
        {msg_journal_writer, [
            {'append_context_with_lease', 4, fun(
                _Context, _Epoch, _Proof, _Timeout
            ) ->
                AppendResult
            end}
        ]},
        {imboy_journal, [
            {'partition_cutover', 2, fun(_Partition, _Timeout) -> Cutover end}
        ]},
        {msg_journal_c2c_lease_cache, [
            {'get', 3, fun(_Auth, _Peer, _Timeout) -> LeaseResult end},
            {'clear', 2, fun(_Auth, _Peer) -> ok end}
        ]},
        {elib_async, [
            {'async', 1, fun(Fun) ->
                Fun(),
                self()
            end}
        ]},
        {billing_meter, [{'meter', 2, fun(_, _) -> ok end}]},
        {msg_journal_c2c_delivery, [{'after_append', 3, fun(_, _, _) -> ok end}]},
        {msg_c2c_repo, [{'find_msg_by_id', 1, fun(_) -> {error, not_found} end}]},
        {push_notification_logic, [
            {'maybe_push_for_c2c', 4, fun(_, _, _, _) -> ok end}
        ]},
        %% Legacy modules are not on the WAL path; expectations fail loudly
        %% if they are ever called and let tests assert zero calls.
        {msg_store_ds, [
            {'stage_with_sequence', 13, fun(
                _, _, _, _, _, _, _, _, _, _, _, _, _
            ) ->
                error(legacy_stage_called)
            end},
            {'enqueue', 3, fun(_, _, _) -> error(legacy_enqueue_called) end}
        ]},
        {imboy_message_helper, [
            {'encode_and_send', 4, fun(_, _, _, _) ->
                error(legacy_encode_and_send_called)
            end}
        ]}
    ] ++ PeerChecks ++ AgentReplyMocks.

c2c_wal_mapping() ->
    #{
        cutover_epoch => 7,
        journal_start_seq => 1,
        conv_start_seq => 91
    }.

c2c_wal_partition() ->
    <<"c2c:123:456">>.

c2c_wal_auth() ->
    #{current_uid => 123}.

c2c_wal_proof() ->
    #{actor => 123, subject => 456, device => <<"server-device">>}.

c2c_wal_lease_result() ->
    {ok, test_lease, c2c_wal_proof()}.

c2c_wal_data() ->
    #{
        <<"to">> => <<"456">>,
        <<"payload">> => #{<<"content">> => <<"hello">>},
        <<"created_at">> => 1708768700000,
        <<"msg_type">> => <<"text">>,
        <<"action">> => <<>>,
        <<"e2ee">> => null,
        journal_auth_context => c2c_wal_auth()
    }.

%% #325 面聊记录卡片帧：与客户端 talk_record_card_sender.dart 逐键一致
%% （无 peer_id/sender_did/sender_dtype 回声——基础键走受理面默认值）。
c2c_wal_card_data() ->
    #{
        <<"to">> => <<"456">>,
        <<"payload">> => #{
            <<"content">> => <<"面聊记录"/utf8>>,
            <<"title">> => <<"面聊记录"/utf8>>,
            <<"record_id">> => <<"9007199254740993">>
        },
        <<"created_at">> => 1708768700000,
        <<"msg_type">> => <<"talk_record_card">>,
        <<"action">> => <<>>,
        <<"e2ee">> => null,
        journal_auth_context => c2c_wal_auth()
    }.

c2c_wal_stamped() ->
    message_ds:stamp_sender_device(
        c2c_wal_data(), #{did => <<"server-device">>, dtype => <<"android">>}
    ).

receive_journal_ack(MsgId) ->
    receive
        {journal_commit_ack, Ack} ->
            ?assertEqual(MsgId, maps:get(<<"id">>, Ack)),
            ?assertEqual(<<"C2C_SERVER_ACK">>, maps:get(<<"type">>, Ack)),
            ?assertEqual(MsgId, maps:get(<<"in_reply_to">>, Ack)),
            ?assertEqual(91, maps:get(<<"conv_seq">>, Ack)),
            Ack
    after 1000 ->
        error({missing_journal_commit_ack, MsgId})
    end.

assert_no_journal_ack() ->
    receive
        {journal_commit_ack, Ack} ->
            error({unexpected_journal_commit_ack, Ack})
    after 0 ->
        ok
    end.

assert_lease_checked() ->
    ?assertEqual(1, meck:num_calls(msg_journal_c2c_lease_cache, get, 3)).

assert_service_unavailable(MsgId, Result) ->
    ?assertMatch(
        {reply, #{
            <<"id">> := MsgId,
            <<"type">> := <<"S2C">>,
            <<"action">> := <<"service_unavailable">>
        }},
        Result
    ),
    assert_no_journal_ack().

assert_policy_violation(MsgId, Result) ->
    ?assertMatch(
        {reply, #{
            <<"id">> := MsgId,
            <<"type">> := <<"S2C">>,
            <<"action">> := <<"policy_violation">>,
            <<"payload">> := #{<<"reason">> := <<"encrypted_message_required">>}
        }},
        Result
    ),
    assert_no_journal_ack(),
    assert_lease_checked().

assert_wal_new_commit(MsgId, Result) ->
    ?assertEqual(ok, Result),
    _ = receive_journal_ack(MsgId),
    assert_lease_checked(),
    ?assertEqual(
        1, meck:num_calls(msg_journal_writer, append_context_with_lease, 4)
    ),
    ?assertEqual(1, meck:num_calls(billing_meter, meter, 2)),
    ?assertEqual(<<"messages_sent">>, meck:capture(1, billing_meter, meter, 2, 1)),
    ?assertEqual(1, meck:capture(1, billing_meter, meter, 2, 2)),
    ?assertEqual(1, meck:num_calls(msg_journal_c2c_delivery, after_append, 3)),
    ?assertEqual(0, meck:num_calls(msg_store_ds, stage_with_sequence, 13)),
    ?assertEqual(0, meck:num_calls(msg_store_ds, enqueue, 3)),
    ?assertEqual(0, meck:num_calls(imboy_message_helper, encode_and_send, 4)).

%% WAL-only send succeeds for plaintext when the lease permits it. The real
%% policy truth table (deployment/e2ee modes) is covered by
%% msg_journal_auth_lease_tests; here the lease boundary is the authority.
c2c_plaintext_allowed_when_deployment_does_not_require_e2ee_test_() ->
    ?WITH_MECKS(
        c2c_journal_mecks(#{}),
        fun() ->
            MsgId = <<"msg_plain_allowed_001">>,
            Result = msg_c2c_logic:c2c(MsgId, 123, c2c_wal_stamped()),
            assert_wal_new_commit(MsgId, Result)
        end
    ).

%% storage_mode/e2ee_mode modes are resolved by the lease policy; a granted
%% lease appends and bills once.
c2c_plaintext_allowed_when_e2ee_disabled_test_() ->
    ?WITH_MECKS(
        c2c_journal_mecks(#{}),
        fun() ->
            MsgId = <<"msg_plain_allowed_002">>,
            Result = msg_c2c_logic:c2c(MsgId, 123, c2c_wal_stamped()),
            assert_wal_new_commit(MsgId, Result)
        end
    ).

%% Security mapping: plaintext_forbidden maps to
%% policy_violation/encrypted_message_required with zero side effects. Real
%% plaintext_forbidden issuance is covered by msg_journal_auth_lease_tests and
%% the m05 lease PG tests.
c2c_plaintext_blocked_by_real_policy_when_e2ee_required_test_() ->
    ?WITH_MECKS(
        c2c_journal_mecks(#{lease_result => {error, plaintext_forbidden}}),
        fun() ->
            MsgId = <<"msg_plain_blocked_001">>,
            Result = msg_c2c_logic:c2c(MsgId, 123, c2c_wal_stamped()),
            assert_policy_violation(MsgId, Result),
            ?assertEqual(
                0, meck:num_calls(msg_journal_writer, append_context_with_lease, 4)
            ),
            ?assertEqual(0, meck:num_calls(billing_meter, meter, 2)),
            ?assertEqual(0, meck:num_calls(msg_journal_c2c_delivery, after_append, 3)),
            ?assertEqual(0, meck:num_calls(msg_store_ds, stage_with_sequence, 13))
        end
    ).

%% storage_mode=secure_e2ee is another plaintext_forbidden source; same
%% fail-closed policy_violation mapping and zero side effects.
c2c_plaintext_blocked_when_storage_mode_secure_e2ee_test_() ->
    ?WITH_MECKS(
        c2c_journal_mecks(#{lease_result => {error, plaintext_forbidden}}),
        fun() ->
            MsgId = <<"msg_plain_blocked_002">>,
            Result = msg_c2c_logic:c2c(MsgId, 123, c2c_wal_stamped()),
            assert_policy_violation(MsgId, Result),
            ?assertEqual(
                0, meck:num_calls(msg_journal_writer, append_context_with_lease, 4)
            ),
            ?assertEqual(0, meck:num_calls(billing_meter, meter, 2)),
            ?assertEqual(0, meck:num_calls(msg_journal_c2c_delivery, after_append, 3))
        end
    ).

%% E-P0-2 / Issue #238: encrypted msg_type=text envelopes fail closed in the
%% WAL-only plaintext path even when encryption is required by deployment.
c2c_encrypted_allowed_when_msg_type_stays_text_test_() ->
    ?WITH_MECKS(
        c2c_journal_mecks(#{}),
        fun() ->
            MsgId = <<"msg_enc_allowed_001">>,
            Data = (c2c_wal_stamped())#{
                <<"payload">> => <<"bm9uY2U=.Y2lwaGVydGV4dA==">>,
                <<"msg_type">> => <<"text">>,
                <<"e2ee">> => #{
                    <<"e2ee">> => true,
                    <<"e2ee_ver">> => 1,
                    <<"e2ee_suite">> => <<"RSA-OAEP-256+AES-256-GCM">>,
                    <<"nonce">> => <<"bm9uY2U=">>,
                    <<"keys">> => [#{<<"did">> => <<"d1">>, <<"ek">> => <<"ZWs=">>}]
                }
            },
            Result = msg_c2c_logic:c2c(MsgId, 123, Data),
            assert_service_unavailable(MsgId, Result),
            ?assertEqual(
                0, meck:num_calls(msg_journal_writer, append_context_with_lease, 4)
            ),
            ?assertEqual(0, meck:num_calls(billing_meter, meter, 2)),
            ?assertEqual(0, meck:num_calls(msg_journal_c2c_delivery, after_append, 3))
        end
    ).

%% E-P0-2 / Issue #238: encrypted payload maps (e.g. image) are also rejected
%% by the WAL-only context boundary without touching append or billing.
c2c_encrypted_allowed_when_payload_is_map_test_() ->
    ?WITH_MECKS(
        c2c_journal_mecks(#{}),
        fun() ->
            MsgId = <<"msg_enc_allowed_002">>,
            Data = (c2c_wal_stamped())#{
                <<"payload">> => #{<<"content">> => <<"bm9uY2U=.Y2lwaGVy">>},
                <<"msg_type">> => <<"image">>,
                <<"e2ee">> => #{<<"e2ee">> => true, <<"nonce">> => <<"bm9uY2U=">>}
            },
            Result = msg_c2c_logic:c2c(MsgId, 123, Data),
            assert_service_unavailable(MsgId, Result),
            ?assertEqual(
                0, meck:num_calls(msg_journal_writer, append_context_with_lease, 4)
            ),
            ?assertEqual(0, meck:num_calls(billing_meter, meter, 2)),
            ?assertEqual(0, meck:num_calls(msg_journal_c2c_delivery, after_append, 3))
        end
    ).

%% 【防误伤】控制帧（撤回）不是内容承载动作，required 部署下必须照常工作。
%% 撤回/已读/各类 ack 只搬运 original_msg_id 等元数据，本身不含明文正文；
%% 若一并拦下，required 部署里用户将永远无法撤回消息。
c2c_revoke_not_blocked_when_e2ee_required_test_() ->
    ?WITH_MECKS(
        [
            policy_config_meck(#{e2ee_mode => required}),
            {msg_c2c_ds, [
                {'replay_action', 6, fun(
                    <<"msg_revoke_gate_001">>,
                    <<"orig_revoke_gate_001">>,
                    123,
                    456,
                    <<"revoke">>,
                    <<>>
                ) ->
                    {error, not_found}
                end},
                {'find_msg_by_id', 1, fun(<<"orig_revoke_gate_001">>) ->
                    {ok, #{
                        <<"from_id">> => 123, <<"to_id">> => 456, <<"created_at">> => 1700000000000
                    }}
                end},
                {'commit_offline_revoke', 5, fun(
                    <<"msg_revoke_gate_001">> = Request,
                    <<"orig_revoke_gate_001">> = Original,
                    123,
                    456,
                    120000
                ) ->
                    mock_commit_action(Request, Original, 123, 456, <<"revoke">>, 120000, <<>>)
                end}
            ]},
            {elib_dt, [
                {'millisecond', 0, fun() -> 1700000060000 end},
                {'now', 0, fun() -> <<"2026-02-28T12:00:00Z">> end},
                {'rfc3339_to', 2, fun(_, millisecond) -> 1700000000000 end}
            ]},
            {user_logic, [{'is_online', 1, fun(456) -> false end}]},
            {user_device_logic, [{'online_dids', 1, fun(456) -> [] end}]}
        ],
        fun() ->
            Data = #{
                <<"to">> => <<"456">>,
                <<"from">> => <<"123">>,
                <<"payload">> => #{<<"original_msg_id">> => <<"orig_revoke_gate_001">>}
            },
            {reply, Reply} = msg_c2c_logic:c2c_revoke(<<"msg_revoke_gate_001">>, 123, Data),
            %% 不是 policy_violation，而是正常的撤回确认
            ?assertEqual(<<"message_revoke_ack">>, maps:get(<<"action">>, Reply)),
            ?assertEqual(<<"C2C">>, maps:get(<<"type">>, Reply)),
            ?assertEqual(1, meck:num_calls(msg_c2c_ds, replay_action, 6)),
            ?assertEqual(1, meck:num_calls(msg_c2c_ds, find_msg_by_id, 1)),
            ?assertEqual(1, meck:num_calls(msg_c2c_ds, commit_offline_revoke, 5)),
            ?assertEqual(0, meck:num_calls(msg_c2c_ds, commit_action, 7))
        end
    ).

%% A lease policy rejection must not trigger agent dispatch or billing.
c2c_blocked_message_does_not_trigger_agent_or_billing_test_() ->
    ?WITH_MECKS(
        c2c_journal_mecks(#{lease_result => {error, plaintext_forbidden}}),
        fun() ->
            MsgId = <<"msg_blocked_noagent_001">>,
            Result = msg_c2c_logic:c2c(MsgId, 123, c2c_wal_stamped()),
            assert_policy_violation(MsgId, Result),
            ?assertEqual(
                0, meck:num_calls(msg_journal_writer, append_context_with_lease, 4)
            ),
            ?assertEqual(0, meck:num_calls(billing_meter, meter, 2)),
            ?assertEqual(0, meck:num_calls(msg_journal_c2c_delivery, after_append, 3)),
            ?assertEqual(0, meck:num_calls(ai_agent_reply, maybe_dispatch, 3))
        end
    ).

%% WAL success bills and delivers once. The old send-time agent side effect is
%% a documented G3 gap and is no longer invoked on the WAL-only path.
c2c_allowed_message_still_triggers_agent_and_billing_test_() ->
    ?WITH_MECKS(
        c2c_journal_mecks(#{}),
        fun() ->
            MsgId = <<"msg_allowed_agent_001">>,
            Result = msg_c2c_logic:c2c(MsgId, 123, c2c_wal_stamped()),
            assert_wal_new_commit(MsgId, Result),
            ?assertEqual(0, meck:num_calls(ai_agent_reply, maybe_dispatch, 3))
        end
    ).

%% LT02-SEC-01 / G3: a rejected plaintext frame has zero side effects across
%% WAL, billing, delivery, agent reply, push, and legacy staging paths.
c2c_agent_gate_rejection_zero_side_effects_test_() ->
    ?WITH_MECKS(
        c2c_journal_mecks(#{lease_result => {error, plaintext_forbidden}}),
        fun() ->
            MsgId = <<"msg_c2c_agent_gate_zero_001">>,
            Result = msg_c2c_logic:c2c(MsgId, 123, c2c_wal_stamped()),
            assert_policy_violation(MsgId, Result),
            ?assertEqual(
                0, meck:num_calls(msg_journal_writer, append_context_with_lease, 4)
            ),
            ?assertEqual(0, meck:num_calls(billing_meter, meter, 2)),
            ?assertEqual(0, meck:num_calls(msg_journal_c2c_delivery, after_append, 3)),
            ?assertEqual(0, meck:num_calls(ai_agent_reply, maybe_dispatch, 3)),
            ?assertEqual(0, meck:num_calls(push_notification_logic, maybe_push_for_c2c, 4)),
            ?assertEqual(0, meck:num_calls(msg_store_ds, stage_with_sequence, 13)),
            ?assertEqual(0, meck:num_calls(msg_store_ds, enqueue, 3))
        end
    ).

%% The hard-off storage_mode deployment truth table is covered by the lease
%% policy/auth tests; a granted lease commits once with ack and side effects.
c2c_plaintext_allowed_when_storage_mode_hard_off_test_() ->
    ?WITH_MECKS(
        c2c_journal_mecks(#{}),
        fun() ->
            MsgId = <<"msg_plain_allowed_hard_off">>,
            Result = msg_c2c_logic:c2c(MsgId, 123, c2c_wal_stamped()),
            assert_wal_new_commit(MsgId, Result)
        end
    ).

%% ===================================================================
%% Journal WAL append failure boundary: no ACK, no billing, no delivery
%% ===================================================================

%% A Journal append error ({error, outcome_unknown} or a generic failure)
%% returns a synchronous service_unavailable reply and must not emit
%% C2C_SERVER_ACK or run delivery/billing/legacy staging.
c2c_stage_failure_no_ack_no_dispatch_test_() ->
    ?WITH_MECKS(
        c2c_journal_mecks(#{append_result => {error, outcome_unknown}}),
        fun() ->
            MsgId = <<"msg_c2c_stage_fail_001">>,
            Result = msg_c2c_logic:c2c(MsgId, 123, c2c_wal_stamped()),
            assert_service_unavailable(MsgId, Result),
            assert_lease_checked(),
            ?assertEqual(
                1, meck:num_calls(msg_journal_writer, append_context_with_lease, 4)
            ),
            ?assertEqual(0, meck:num_calls(billing_meter, meter, 2)),
            ?assertEqual(0, meck:num_calls(msg_journal_c2c_delivery, after_append, 3)),
            ?assertEqual(0, meck:num_calls(msg_store_ds, stage_with_sequence, 13)),
            ?assertEqual(0, meck:num_calls(msg_store_ds, enqueue, 3)),
            %% A generic append error maps the same way.
            meck:expect(msg_journal_writer, append_context_with_lease, 4, fun(
                _Context, _Epoch, _Proof, _Timeout
            ) ->
                {error, unavailable}
            end),
            MsgId2 = <<"msg_c2c_stage_fail_002">>,
            Result2 = msg_c2c_logic:c2c(MsgId2, 123, c2c_wal_stamped()),
            assert_service_unavailable(MsgId2, Result2),
            ?assertEqual(2, meck:num_calls(msg_journal_c2c_lease_cache, get, 3)),
            ?assertEqual(
                2, meck:num_calls(msg_journal_writer, append_context_with_lease, 4)
            ),
            ?assertEqual(0, meck:num_calls(billing_meter, meter, 2)),
            ?assertEqual(0, meck:num_calls(msg_journal_c2c_delivery, after_append, 3)),
            ?assertEqual(0, meck:num_calls(msg_store_ds, stage_with_sequence, 13))
        end
    ).

%%%===================================================================
%%% R04（IMBOY-TIMEZONE-REPAIR-V1）：撤回/编辑窗口用可信时间
%%%
%%% 窗口基准 = 首次服务端接受时间 accepted_at（D04），比较对象 = 服务端
%%% 当前时刻；客户端 created_at 任意取值不影响允许时长；时间源全部缺失
%%% 时 fail-closed 明确拒绝。
%%%===================================================================

%% 固定基准：accepted_at = 2023-11-14T22:13:20Z = 1700000000000ms
-define(R04_ACCEPTED_MS, 1700000000000).
-define(R04_ACCEPTED_RFC, <<"2023-11-14T22:13:20Z">>).

r04_revoke_data(OriginalId) ->
    #{
        <<"to">> => <<"456">>,
        <<"from">> => <<"123">>,
        <<"payload">> => #{<<"original_msg_id">> => OriginalId}
    }.

%% R04-1：撤回窗口边界——窗口前/正好边界/边界后（`>` 才超时的现状语义保持）
r04_1_revoke_window_boundaries_test_() ->
    [
        %% 窗口前（接受后 119999ms < 120000ms）：允许
        ?WITH_MECKS(
            [
                {msg_c2c_ds, [
                    {'replay_action', 6, fun(
                        <<"r04_rev_before">>, <<"orig_r04_1">>, 123, 456, <<"revoke">>, <<>>
                    ) ->
                        {error, not_found}
                    end},
                    {'find_msg_by_id', 1, fun(_) ->
                        {ok, #{
                            <<"from_id">> => 123,
                            <<"to_id">> => 456,
                            <<"accepted_at">> => ?R04_ACCEPTED_RFC,
                            <<"created_at">> => ?R04_ACCEPTED_RFC
                        }}
                    end},
                    {'commit_offline_revoke', 5, fun(
                        <<"r04_rev_before">> = Request,
                        <<"orig_r04_1">> = Original,
                        123,
                        456,
                        120000
                    ) ->
                        mock_commit_action(
                            Request, Original, 123, 456, <<"revoke">>, 120000, <<>>
                        )
                    end}
                ]},
                {elib_dt, [
                    {'millisecond', 0, fun() -> ?R04_ACCEPTED_MS + 119999 end},
                    {'now', 0, fun() -> <<"2023-11-14T22:15:19Z">> end}
                ]},
                {user_logic, [{'is_online', 1, fun(456) -> false end}]},
                {user_device_logic, [{'online_dids', 1, fun(456) -> [] end}]}
            ],
            fun() ->
                {reply, Reply} = msg_c2c_logic:c2c_revoke(
                    <<"r04_rev_before">>, 123, r04_revoke_data(<<"orig_r04_1">>)
                ),
                ?assertEqual(<<"message_revoke_ack">>, maps:get(<<"action">>, Reply)),
                ?assertEqual(1, meck:num_calls(msg_c2c_ds, replay_action, 6)),
                ?assertEqual(1, meck:num_calls(msg_c2c_ds, find_msg_by_id, 1)),
                ?assertEqual(1, meck:num_calls(msg_c2c_ds, commit_offline_revoke, 5)),
                ?assertEqual(0, meck:num_calls(msg_c2c_ds, commit_action, 7))
            end
        ),
        %% 正好边界（差值 == 窗口，`>` 不成立）：仍允许
        ?WITH_MECKS(
            [
                {msg_c2c_ds, [
                    {'replay_action', 6, fun(
                        <<"r04_rev_boundary">>, <<"orig_r04_1">>, 123, 456, <<"revoke">>, <<>>
                    ) ->
                        {error, not_found}
                    end},
                    {'find_msg_by_id', 1, fun(_) ->
                        {ok, #{
                            <<"from_id">> => 123,
                            <<"to_id">> => 456,
                            <<"accepted_at">> => ?R04_ACCEPTED_RFC,
                            <<"created_at">> => ?R04_ACCEPTED_RFC
                        }}
                    end},
                    {'commit_offline_revoke', 5, fun(
                        <<"r04_rev_boundary">> = Request,
                        <<"orig_r04_1">> = Original,
                        123,
                        456,
                        120000
                    ) ->
                        mock_commit_action(
                            Request, Original, 123, 456, <<"revoke">>, 120000, <<>>
                        )
                    end}
                ]},
                {elib_dt, [
                    {'millisecond', 0, fun() -> ?R04_ACCEPTED_MS + 120000 end},
                    {'now', 0, fun() -> <<"2023-11-14T22:15:20Z">> end}
                ]},
                {user_logic, [{'is_online', 1, fun(456) -> false end}]},
                {user_device_logic, [{'online_dids', 1, fun(456) -> [] end}]}
            ],
            fun() ->
                {reply, Reply} = msg_c2c_logic:c2c_revoke(
                    <<"r04_rev_boundary">>, 123, r04_revoke_data(<<"orig_r04_1">>)
                ),
                ?assertEqual(<<"message_revoke_ack">>, maps:get(<<"action">>, Reply)),
                ?assertEqual(1, meck:num_calls(msg_c2c_ds, replay_action, 6)),
                ?assertEqual(1, meck:num_calls(msg_c2c_ds, find_msg_by_id, 1)),
                ?assertEqual(1, meck:num_calls(msg_c2c_ds, commit_offline_revoke, 5)),
                ?assertEqual(0, meck:num_calls(msg_c2c_ds, commit_action, 7))
            end
        ),
        %% 边界后（差值 > 窗口 1ms）：超时拒绝
        ?WITH_MECKS(
            [
                {msg_c2c_ds, [
                    {'replay_action', 6, fun(
                        <<"r04_rev_after">>, <<"orig_r04_1">>, 123, 456, <<"revoke">>, <<>>
                    ) ->
                        {error, not_found}
                    end},
                    {'commit_action', 7, fun(_, _, _, _, _, _, _) ->
                        error(unexpected_commit_action)
                    end},
                    {'commit_offline_revoke', 5, fun(_, _, _, _, _) ->
                        error(unexpected_commit_offline_revoke)
                    end},
                    {'find_msg_by_id', 1, fun(_) ->
                        {ok, #{
                            <<"from_id">> => 123,
                            <<"to_id">> => 456,
                            <<"accepted_at">> => ?R04_ACCEPTED_RFC,
                            <<"created_at">> => ?R04_ACCEPTED_RFC
                        }}
                    end}
                ]},
                {elib_dt, [
                    {'millisecond', 0, fun() -> ?R04_ACCEPTED_MS + 120001 end}
                ]}
            ],
            fun() ->
                {reply, Reply} = msg_c2c_logic:c2c_revoke(
                    <<"r04_rev_after">>, 123, r04_revoke_data(<<"orig_r04_1">>)
                ),
                ?assertEqual(<<"message_revoke_error">>, maps:get(<<"action">>, Reply)),
                ?assertEqual(409, maps:get(<<"code">>, maps:get(<<"payload">>, Reply))),
                ?assertEqual(1, meck:num_calls(msg_c2c_ds, replay_action, 6)),
                ?assertEqual(1, meck:num_calls(msg_c2c_ds, find_msg_by_id, 1)),
                ?assertEqual(0, meck:num_calls(msg_c2c_ds, commit_action, 7)),
                ?assertEqual(0, meck:num_calls(msg_c2c_ds, commit_offline_revoke, 5))
            end
        )
    ].

%% R04-2：设备快慢/时区/重试不改允许时长——客户端 created_at 任意取值
%% （慢 1 天 / 快 1 天 / 完全非法）不影响判定，窗口只看 accepted_at。
r04_2_client_created_at_irrelevant_test_() ->
    ClientVariants = [
        {slow_one_day, ?R04_ACCEPTED_MS - 86400000},
        {fast_one_day, ?R04_ACCEPTED_MS + 86400000},
        {unparsable, <<"not-a-time">>},
        {missing, null}
    ],
    [
        begin
            ClientCreatedAt =
                case Variant of
                    unparsable -> <<"not-a-time">>;
                    missing -> null;
                    _ -> elib_dt:to_rfc3339(Ms, millisecond, "Z")
                end,
            ?WITH_MECKS(
                [
                    {msg_c2c_ds, [
                        {'replay_action', 6, fun(
                            <<"r04_rev_var">>, <<"orig_r04_2">>, 123, 456, <<"revoke">>, <<>>
                        ) ->
                            {error, not_found}
                        end},
                        {'commit_action', 7, fun(
                            <<"r04_rev_var">>,
                            <<"orig_r04_2">>,
                            123,
                            456,
                            <<"revoke">>,
                            120000,
                            <<>>
                        ) ->
                            mock_commit_action(
                                <<"r04_rev_var">>,
                                <<"orig_r04_2">>,
                                123,
                                456,
                                <<"revoke">>,
                                120000,
                                <<>>
                            )
                        end},
                        {'find_msg_by_id', 1, fun(_) ->
                            {ok, #{
                                <<"from_id">> => 123,
                                <<"to_id">> => 456,
                                <<"accepted_at">> => ?R04_ACCEPTED_RFC,
                                <<"created_at">> => ClientCreatedAt
                            }}
                        end}
                    ]},
                    {elib_dt, [{'millisecond', 0, fun() -> ?R04_ACCEPTED_MS + 60000 end}]},
                    %% 窗口通过后，mock 仅替代已提交的存储响应。
                    {user_logic, [{'is_online', 1, fun(456) -> true end}]},
                    {user_device_logic, [{'online_dids', 1, fun(456) -> [<<"peer-online">>] end}]},
                    {websocket_logic, [
                        {'cancel_timer', 3, fun(456, <<"peer-online">>, <<"orig_r04_2">>) -> ok end}
                    ]},
                    {imboy_message_helper, [
                        {'encode_and_send', 4, fun(_, _, _, _) -> ok end}
                    ]}
                ],
                fun() ->
                    %% 接受后 60s（< 2 分钟窗口）→ 无论客户端 created_at 多离谱都允许
                    {reply, Reply} = msg_c2c_logic:c2c_revoke(
                        <<"r04_rev_var">>, 123, r04_revoke_data(<<"orig_r04_2">>)
                    ),
                    ?assertEqual(<<"message_revoke_ack">>, maps:get(<<"action">>, Reply)),
                    ?assertEqual(1, meck:num_calls(msg_c2c_ds, replay_action, 6)),
                    ?assertEqual(1, meck:num_calls(msg_c2c_ds, find_msg_by_id, 1)),
                    ?assertEqual(1, meck:num_calls(msg_c2c_ds, commit_action, 7)),
                    ?assertEqual(0, meck:num_calls(msg_c2c_ds, commit_offline_revoke, 5)),
                    ?assertEqual(1, meck:num_calls(websocket_logic, cancel_timer, 3)),
                    ?assertEqual(1, meck:num_calls(imboy_message_helper, encode_and_send, 4))
                end
            )
        end
     || {Variant, Ms} <- ClientVariants
    ].

%% R04-3：第一次编辑不重置后续期限——编辑成功后，原消息 accepted_at 不变，
%% 后续编辑仍以首次接受时间为基准（accepted_at 不可变，D04）。
r04_3_first_edit_does_not_reset_deadline_test_() ->
    ?WITH_MECKS(
        [
            {elib_log, [
                {'internal_log', 4, fun(_, _, _, _) -> ok end},
                {'internal_log', 5, fun(_, _, _, _, _) -> ok end}
            ]},
            {msg_c2c_ds, [
                {'replay_action', 6, fun
                    (<<"r04_edit_1">>, <<"orig_r04_3">>, 123, 456, <<"edit">>, <<"first edit">>) ->
                        {error, not_found};
                    (<<"r04_edit_2">>, <<"orig_r04_3">>, 123, 456, <<"edit">>, <<"second edit">>) ->
                        {error, not_found}
                end},
                {'commit_action', 7, fun(
                    <<"r04_edit_1">>,
                    <<"orig_r04_3">>,
                    123,
                    456,
                    <<"edit">>,
                    86400000,
                    <<"first edit">>
                ) ->
                    mock_commit_action(
                        <<"r04_edit_1">>,
                        <<"orig_r04_3">>,
                        123,
                        456,
                        <<"edit">>,
                        86400000,
                        <<"first edit">>
                    )
                end},
                {'find_msg_by_id', 1, fun(_) ->
                    %% 编辑#1 与编辑#2 看到同一原消息行：accepted_at 不随编辑变化
                    {ok, #{
                        <<"from_id">> => 123,
                        <<"to_id">> => 456,
                        <<"accepted_at">> => ?R04_ACCEPTED_RFC,
                        <<"created_at">> => ?R04_ACCEPTED_RFC
                    }}
                end},
                {'update_payload_by_msg_id', 2, fun(_, _) -> {ok, 1} end}
            ]},
            {elib_dt, [
                %% 编辑#1 时刻：接受后 1 小时（默认 24h 窗口内）
                {'millisecond', 0, fun() -> ?R04_ACCEPTED_MS + 3600000 end},
                {'now', 0, fun() -> <<"2023-11-14T23:13:20Z">> end}
            ]},
            {user_logic, [{'is_online', 1, fun(456) -> true end}]},
            {imboy_message_helper, [
                {'encode_and_send', 4, fun(_, _, _, _) -> ok end}
            ]}
        ],
        fun() ->
            EditData = #{
                <<"to">> => <<"456">>,
                <<"from">> => <<"123">>,
                <<"payload">> => #{
                    <<"original_msg_id">> => <<"orig_r04_3">>,
                    <<"content">> => <<"first edit"/utf8>>,
                    <<"msg_type">> => <<"text">>
                }
            },
            %% 编辑#1：窗口内成功
            {reply, Reply1} = msg_c2c_logic:c2c_edit(<<"r04_edit_1">>, 123, EditData),
            ?assertEqual(<<"message_edit_ack">>, maps:get(<<"action">>, Reply1)),
            ?assertEqual(1, meck:num_calls(msg_c2c_ds, commit_action, 7)),
            %% 编辑#2：距首次接受 24h+1s（默认窗口外）——即便编辑#1 刚发生过，
            %% 期限仍是首次接受时间 + 窗口，不被编辑#1 重置。
            %% 编辑#2 前推进固定时钟（卸载后按同一 passthrough 方式重建桩）
            ok = meck:unload(elib_dt),
            {ok, _} = meck_helper:setup_mock(elib_dt, [
                {'millisecond', 0, fun() -> ?R04_ACCEPTED_MS + 86400000 + 1000 end},
                {'now', 0, fun() -> <<"2023-11-15T22:13:21Z">> end}
            ]),
            EditData2 = EditData#{
                <<"payload">> =>
                    (maps:get(<<"payload">>, EditData))#{<<"content">> => <<"second edit"/utf8>>}
            },
            {reply, Reply2} = msg_c2c_logic:c2c_edit(<<"r04_edit_2">>, 123, EditData2),
            ?assertEqual(<<"message_edit_error">>, maps:get(<<"action">>, Reply2)),
            ?assertEqual(409, maps:get(<<"code">>, maps:get(<<"payload">>, Reply2))),
            ?assertEqual(2, meck:num_calls(msg_c2c_ds, replay_action, 6)),
            ?assertEqual(2, meck:num_calls(msg_c2c_ds, find_msg_by_id, 1)),
            ?assertEqual(1, meck:num_calls(msg_c2c_ds, commit_action, 7)),
            ?assertEqual(0, meck:num_calls(msg_c2c_ds, update_payload_by_msg_id, 2)),
            ?assertEqual(1, meck:num_calls(imboy_message_helper, encode_and_send, 4))
        end
    ).

%% R04-4：旧数据回退与双缺失拒绝——accepted_at NULL 时回退 server_ts（低可信），
%% 全部时间源缺失/非法时 fail-closed 明确拒绝（不再静默放行）。
r04_4_legacy_fallback_and_fail_closed_test_() ->
    [
        %% 旧行：accepted_at NULL → server_ts 回退（低可信），窗口判定照常
        ?WITH_MECKS(
            [
                {msg_c2c_ds, [
                    {'replay_action', 6, fun(
                        <<"r04_rev_fallback">>, <<"orig_r04_4">>, 123, 456, <<"revoke">>, <<>>
                    ) ->
                        {error, not_found}
                    end},
                    {'commit_action', 7, fun(_, _, _, _, _, _, _) ->
                        error(unexpected_commit_action)
                    end},
                    {'commit_offline_revoke', 5, fun(_, _, _, _, _) ->
                        error(unexpected_commit_offline_revoke)
                    end},
                    {'find_msg_by_id', 1, fun(_) ->
                        {ok, #{
                            <<"from_id">> => 123,
                            <<"to_id">> => 456,
                            <<"accepted_at">> => null,
                            <<"server_ts">> => ?R04_ACCEPTED_RFC,
                            <<"created_at">> => null
                        }}
                    end}
                ]},
                {elib_dt, [{'millisecond', 0, fun() -> ?R04_ACCEPTED_MS + 130000 end}]}
            ],
            fun() ->
                {reply, Reply} = msg_c2c_logic:c2c_revoke(
                    <<"r04_rev_fallback">>, 123, r04_revoke_data(<<"orig_r04_4">>)
                ),
                ?assertEqual(<<"message_revoke_error">>, maps:get(<<"action">>, Reply)),
                ?assertEqual(409, maps:get(<<"code">>, maps:get(<<"payload">>, Reply))),
                ?assertEqual(1, meck:num_calls(msg_c2c_ds, replay_action, 6)),
                ?assertEqual(1, meck:num_calls(msg_c2c_ds, find_msg_by_id, 1)),
                ?assertEqual(0, meck:num_calls(msg_c2c_ds, commit_action, 7)),
                ?assertEqual(0, meck:num_calls(msg_c2c_ds, commit_offline_revoke, 5))
            end
        ),
        %% 双缺失：accepted_at/server_ts/created_at 全部缺失 → fail-closed 明确拒绝
        ?WITH_MECKS(
            [
                {msg_c2c_ds, [
                    {'replay_action', 6, fun(
                        <<"r04_rev_nosrc">>, <<"orig_r04_4b">>, 123, 456, <<"revoke">>, <<>>
                    ) ->
                        {error, not_found}
                    end},
                    {'commit_action', 7, fun(_, _, _, _, _, _, _) ->
                        error(unexpected_commit_action)
                    end},
                    {'commit_offline_revoke', 5, fun(_, _, _, _, _) ->
                        error(unexpected_commit_offline_revoke)
                    end},
                    {'find_msg_by_id', 1, fun(_) ->
                        {ok, #{<<"from_id">> => 123, <<"to_id">> => 456}}
                    end}
                ]},
                {elib_dt, [{'millisecond', 0, fun() -> ?R04_ACCEPTED_MS + 1000 end}]}
            ],
            fun() ->
                {reply, Reply} = msg_c2c_logic:c2c_revoke(
                    <<"r04_rev_nosrc">>, 123, r04_revoke_data(<<"orig_r04_4b">>)
                ),
                ?assertEqual(<<"message_revoke_error">>, maps:get(<<"action">>, Reply)),
                ?assertEqual(
                    500, maps:get(<<"code">>, maps:get(<<"payload">>, Reply))
                ),
                ?assertEqual(1, meck:num_calls(msg_c2c_ds, replay_action, 6)),
                ?assertEqual(1, meck:num_calls(msg_c2c_ds, find_msg_by_id, 1)),
                ?assertEqual(0, meck:num_calls(msg_c2c_ds, commit_action, 7)),
                ?assertEqual(0, meck:num_calls(msg_c2c_ds, commit_offline_revoke, 5))
            end
        ),
        %% 双非法：全部时间源存在但都不可解析 → 同样 fail-closed 拒绝
        ?WITH_MECKS(
            [
                {msg_c2c_ds, [
                    {'replay_action', 6, fun(
                        <<"r04_rev_badsrc">>, <<"orig_r04_4c">>, 123, 456, <<"revoke">>, <<>>
                    ) ->
                        {error, not_found}
                    end},
                    {'commit_action', 7, fun(_, _, _, _, _, _, _) ->
                        error(unexpected_commit_action)
                    end},
                    {'commit_offline_revoke', 5, fun(_, _, _, _, _) ->
                        error(unexpected_commit_offline_revoke)
                    end},
                    {'find_msg_by_id', 1, fun(_) ->
                        {ok, #{
                            <<"from_id">> => 123,
                            <<"to_id">> => 456,
                            <<"accepted_at">> => <<>>,
                            <<"server_ts">> => <<"garbage">>,
                            <<"created_at">> => null
                        }}
                    end}
                ]},
                {elib_dt, [{'millisecond', 0, fun() -> ?R04_ACCEPTED_MS + 1000 end}]}
            ],
            fun() ->
                {reply, Reply} = msg_c2c_logic:c2c_revoke(
                    <<"r04_rev_badsrc">>, 123, r04_revoke_data(<<"orig_r04_4c">>)
                ),
                ?assertEqual(<<"message_revoke_error">>, maps:get(<<"action">>, Reply)),
                ?assertEqual(
                    500, maps:get(<<"code">>, maps:get(<<"payload">>, Reply))
                ),
                ?assertEqual(1, meck:num_calls(msg_c2c_ds, replay_action, 6)),
                ?assertEqual(1, meck:num_calls(msg_c2c_ds, find_msg_by_id, 1)),
                ?assertEqual(0, meck:num_calls(msg_c2c_ds, commit_action, 7)),
                ?assertEqual(0, meck:num_calls(msg_c2c_ds, commit_offline_revoke, 5))
            end
        ),
        %% 编辑路径同款 fail-closed（c2c_edit_window_check → no_time_source 分支）
        ?WITH_MECKS(
            [
                {msg_c2c_ds, [
                    {'replay_action', 6, fun(
                        <<"r04_edit_nosrc">>, <<"orig_r04_4d">>, 123, 456, <<"edit">>, <<"x">>
                    ) ->
                        {error, not_found}
                    end},
                    {'commit_action', 7, fun(_, _, _, _, _, _, _) ->
                        error(unexpected_commit_action)
                    end},
                    {'find_msg_by_id', 1, fun(_) ->
                        {ok, #{<<"from_id">> => 123, <<"to_id">> => 456}}
                    end}
                ]},
                {elib_dt, [{'millisecond', 0, fun() -> ?R04_ACCEPTED_MS + 1000 end}]}
            ],
            fun() ->
                EditData = #{
                    <<"to">> => <<"456">>,
                    <<"from">> => <<"123">>,
                    <<"payload">> => #{
                        <<"original_msg_id">> => <<"orig_r04_4d">>,
                        <<"content">> => <<"x">>,
                        <<"msg_type">> => <<"text">>
                    }
                },
                {reply, Reply} = msg_c2c_logic:c2c_edit(<<"r04_edit_nosrc">>, 123, EditData),
                ?assertEqual(<<"message_edit_error">>, maps:get(<<"action">>, Reply)),
                ?assertEqual(
                    500, maps:get(<<"code">>, maps:get(<<"payload">>, Reply))
                ),
                ?assertEqual(1, meck:num_calls(msg_c2c_ds, replay_action, 6)),
                ?assertEqual(1, meck:num_calls(msg_c2c_ds, find_msg_by_id, 1)),
                ?assertEqual(0, meck:num_calls(msg_c2c_ds, commit_action, 7))
            end
        )
    ].

mock_commit_action(Request, Original, Actor, Peer, <<"edit">> = Action, Window, {Content, MsgType}) ->
    {ok, new, Result} = mock_commit_action(Request, Original, Actor, Peer, Action, Window, Content),
    {ok, new, Result#{ack_msg_type => MsgType}};
mock_commit_action(_Request, Original, 123, 456, Action, _Window, Content) ->
    {ActionKey, TimeKey} =
        case Action of
            <<"edit">> -> {<<"message_edit_ack">>, <<"edited_at">>};
            <<"revoke">> -> {<<"message_revoke_ack">>, <<"revoked_at">>}
        end,
    {ok, new, #{
        <<"action">> => ActionKey,
        TimeKey => elib_dt:millisecond(),
        <<"original_msg_id">> => Original,
        <<"content">> => Content
    }}.
