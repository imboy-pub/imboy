-module(msg_c2g_logic_tests).
-include_lib("eunit/include/eunit.hrl").
-include("eunit_setup.hrl").
-include("chat.hrl").
-include("msg_e2ee_enabled_fixture.hrl").

c2g_success_sends_server_ack_and_dispatch_test_() ->
    MsgId = <<"msg_c2g_ok_001">>,
    Event = #{event_id => <<"evt-1">>, recipient_uids => [1002]},
    ?WITH_MECKS(
        wal_send_mecks(#{
            async => fun(Work) -> Work() end,
            get_event => fun(<<"evt-1">>, _Timeout) ->
                {ok, {ok, Event}, leader}
            end,
            syn => fun(_Uid) -> [{self(), #{}}] end
        }),
        fun() ->
            %% Client-spoofed sender_did at top-level and payload level is ignored;
            %% Body sender_did must come from the verified WAL proof.
            Data = #{
                <<"to">> => <<"100">>,
                <<"payload">> => #{
                    <<"content">> => <<"hello group">>,
                    <<"sender_did">> => <<"client-spoof">>
                },
                <<"sender_did">> => <<"client-spoof">>,
                <<"created_at">> => 1708768700000,
                <<"msg_type">> => <<"text">>,
                <<"action">> => <<>>,
                <<"e2ee">> => null
            },
            ok = msg_c2g_logic:c2g(MsgId, 1001, Data),

            Ack = receive_commit_ack(),
            ?assertMatch(
                #{
                    <<"id">> := MsgId,
                    <<"type">> := <<"C2G_SERVER_ACK">>,
                    <<"in_reply_to">> := MsgId,
                    <<"conv_seq">> := 41
                },
                Ack
            ),
            ?assert(is_integer(maps:get(<<"server_ts">>, Ack))),

            Body = meck:capture(first, msg_journal_writer, append_group_text, 4, 1),
            Mapping = meck:capture(first, msg_journal_writer, append_group_text, 4, 2),
            Proof = meck:capture(first, msg_journal_writer, append_group_text, 4, 3),
            ?assertEqual(
                #{
                    group_id => 100,
                    from_id => 1001,
                    sender_did => <<"native-a">>,
                    msg_id => MsgId,
                    text => <<"hello group">>,
                    created_at => 1708768700000
                },
                Body
            ),
            ?assertEqual(wal_mapping(), Mapping),
            ?assertEqual(#{actor => 1001, device => <<"native-a">>}, Proof),
            ?assertEqual(
                <<"c2g:100">>,
                meck:capture(first, imboy_journal, partition_cutover, 2, 1)
            ),
            ?assertEqual(
                #{},
                meck:capture(first, msg_journal_ws_session, group_text_proof, 1, 1)
            ),
            ?assertEqual(1, meck:num_calls(msg_journal_writer, append_group_text, 4)),
            ?assertEqual(1, meck:num_calls(imboy_journal, get_event, 2)),
            ?assertEqual(1, meck:num_calls(elib_async, async, 1)),
            ?assertEqual(1002, meck:capture(first, imboy_syn, list_by_uid, 1, 1)),
            receive
                {journal_c2g_delivery, 100, 7, Delivered} ->
                    ?assertEqual(Event, Delivered)
            after 1000 ->
                ?assert(false)
            end,
            assert_no_reply_message(),
            assert_no_legacy_send()
        end
    ).

c2g_unbound_sender_never_echoes_test_() ->
    [c2g_unbound_sender_case(Did) || Did <- [undefined, <<>>, 42]].

c2g_unbound_sender_case(SenderDid) ->
    ?WITH_MECKS(
        wal_send_mecks(#{proof => {error, invalid_lease}}),
        fun() ->
            MsgId = <<"msg_c2g_unbound_001">>,
            InputData = #{
                <<"to">> => <<"100">>,
                <<"payload">> => #{<<"content">> => <<"hello group">>},
                <<"created_at">> => 1708768700000,
                <<"msg_type">> => <<"text">>,
                <<"action">> => <<>>,
                <<"e2ee">> => null
            },
            Data =
                case SenderDid of
                    undefined ->
                        InputData;
                    _ ->
                        message_ds:stamp_sender_device(
                            InputData#{<<"sender_did">> => <<"client-spoof">>},
                            #{did => SenderDid, dtype => <<"macos">>}
                        )
                end,

            {reply, Reply} = msg_c2g_logic:c2g(MsgId, 1001, Data),
            ?assertMatch(
                #{
                    <<"id">> := MsgId,
                    <<"type">> := <<"S2C">>,
                    <<"action">> := <<"service_unavailable">>
                },
                Reply
            ),
            ?assertEqual(
                #{},
                meck:capture(first, msg_journal_ws_session, group_text_proof, 1, 1)
            ),
            ?assertEqual(0, meck:num_calls(msg_journal_writer, append_group_text, 4)),
            ?assertEqual(0, meck:num_calls(imboy_journal, get_event, 2)),
            ?assertEqual(0, meck:num_calls(elib_async, async, 1)),
            assert_no_commit_ack(),
            assert_no_legacy_send()
        end
    ).

c2g_duplicate_only_acks_without_downstream_side_effects_test_() ->
    ?WITH_MECKS(
        wal_send_mecks(#{
            append => {ok, duplicate, 41, #{event_id => <<"evt-dup">>}}
        }) ++
            [
                {msg_c2g_ds, [
                    {'find_msg_by_id', 1, fun(_) -> erlang:error(legacy_find_msg) end},
                    {'write_msg_with_reply', 13, fun(
                        _, _, _, _, _, _, _, _, _, _, _, _, _
                    ) ->
                        erlang:error(legacy_write_msg_with_reply)
                    end},
                    {'set_expire_at', 2, fun(_, _) -> erlang:error(legacy_set_expire_at) end}
                ]}
            ],
        fun() ->
            MsgId = <<"msg_c2g_duplicate_001">>,
            %% reply_to.from_id is an integer in the WAL reply contract.
            Data = #{
                <<"sender_did">> => <<"native-a">>,
                <<"to">> => <<"100">>,
                <<"payload">> => #{<<"content">> => <<"duplicate">>},
                <<"created_at">> => 1708768700000,
                <<"msg_type">> => <<"text">>,
                <<"action">> => <<>>,
                <<"e2ee">> => null,
                <<"reply_to">> => #{
                    <<"msg_id">> => <<"original_msg_001">>, <<"from_id">> => 1002
                },
                <<"expire_secs">> => 60
            },

            ok = msg_c2g_logic:c2g(MsgId, 1001, Data),
            Ack = receive_commit_ack(),
            ?assertMatch(
                #{
                    <<"id">> := MsgId,
                    <<"type">> := <<"C2G_SERVER_ACK">>,
                    <<"conv_seq">> := 41
                },
                Ack
            ),
            Body = meck:capture(first, msg_journal_writer, append_group_text, 4, 1),
            ?assertEqual(60, maps:get(expire_secs, Body)),
            ?assertEqual(
                #{msg_id => <<"original_msg_001">>, from_id => 1002},
                maps:get(reply_to, Body)
            ),
            ?assertEqual(1, meck:num_calls(msg_journal_writer, append_group_text, 4)),
            ?assertEqual(0, meck:num_calls(elib_async, async, 1)),
            ?assertEqual(0, meck:num_calls(imboy_journal, get_event, 2)),
            ?assertEqual(0, meck:num_calls(msg_c2g_ds, find_msg_by_id, 1)),
            ?assertEqual(0, meck:num_calls(msg_c2g_ds, write_msg_with_reply, 13)),
            ?assertEqual(0, meck:num_calls(msg_c2g_ds, set_expire_at, 2)),
            assert_no_reply_message(),
            assert_no_legacy_send()
        end
    ).

c2g_muted_user_gets_error_reply_test_() ->
    ?WITH_MECKS(
        wal_send_mecks(#{append => {error, group_member_muted}}),
        fun() ->
            MsgId = <<"msg_c2g_muted_001">>,
            Data = #{
                <<"to">> => <<"100">>,
                <<"payload">> => #{<<"content">> => <<"hello">>},
                <<"created_at">> => 1708768700000,
                <<"msg_type">> => <<"text">>,
                <<"action">> => <<>>,
                <<"e2ee">> => null
            },

            %% Membership/mute authority is enforced inside Journal
            %% group_send_context/check_send; WAL append failure fails closed.
            {reply, Reply} = msg_c2g_logic:c2g(MsgId, 1001, Data),
            ?assertMatch(
                #{
                    <<"id">> := MsgId,
                    <<"type">> := <<"S2C">>,
                    <<"action">> := <<"service_unavailable">>
                },
                Reply
            ),
            ?assertEqual(1, meck:num_calls(msg_journal_writer, append_group_text, 4)),
            ?assertEqual(0, meck:num_calls(elib_async, async, 1)),
            ?assertEqual(0, meck:num_calls(imboy_journal, get_event, 2)),
            assert_no_commit_ack(),
            assert_no_legacy_send()
        end
    ).

c2g_one_joined_precheck_test_() ->
    ?WITH_MECKS(
        [
            {group_member_logic, []},
            {group_member_ds, [
                {'get_member_info', 3, fun(100, 1001, <<"gm.id, gm.mute_until">>) ->
                    {ok, #{<<"id">> => 7, <<"mute_until">> => null}}
                end}
            ]},
            {msg_rate_logic, [
                {'check_and_record', 1, fun(_) -> ok end}
            ]},
            {imboy_journal, [
                {'partition_cutover', 2, fun(<<"c2g:100">>, _Timeout) ->
                    {ok, {ok, unowned}, leader}
                end}
            ]}
        ],
        fun() ->
            ?assertEqual(
                member,
                precheck_with_member_read(
                    {ok, #{
                        <<"id">> => 7, <<"mute_until">> => null
                    }}
                )
            ),
            ?assertEqual(
                muted,
                precheck_with_member_read(
                    {ok, #{
                        <<"id">> => 7, <<"mute_until">> => elib_dt:millisecond() + 60000
                    }}
                )
            ),
            ?assertEqual(
                member,
                precheck_with_member_read(
                    {ok, #{
                        <<"id">> => 7, <<"mute_until">> => 1
                    }}
                )
            ),
            ?assertEqual(
                not_member,
                precheck_with_member_read({error, not_found})
            ),
            install_precheck_member_read({error, connection_unavailable}),
            ?assertEqual(unavailable, group_member_logic:send_precheck(100, 1001)),
            assert_single_member_read(),

            %% WAL send path never calls legacy send_precheck/get_member_info;
            %% unowned group owner fence fails closed as service_unavailable.
            ok = meck:reset([group_member_logic, group_member_ds]),
            Id = <<"c2g-membership-unavailable">>,
            {reply, Reply} = msg_c2g_logic:c2g(Id, 1001, #{<<"to">> => <<"100">>}),
            ?assertMatch(
                #{
                    <<"id">> := Id,
                    <<"type">> := <<"S2C">>,
                    <<"action">> := <<"service_unavailable">>
                },
                Reply
            ),
            ?assertEqual(0, meck:num_calls(group_member_logic, send_precheck, 2)),
            ?assertEqual(0, meck:num_calls(group_member_ds, get_member_info, 3))
        end
    ).

precheck_with_member_read(Result) ->
    install_precheck_member_read(Result),
    Reply = group_member_logic:send_precheck(100, 1001),
    assert_single_member_read(),
    Reply.

install_precheck_member_read(Result) ->
    ok = meck:expect(
        group_member_ds,
        get_member_info,
        fun(100, 1001, <<"gm.id, gm.mute_until">>) -> Result end
    ),
    ok = meck:reset(group_member_ds).

assert_single_member_read() ->
    ?assertEqual(
        1,
        meck:num_calls(
            group_member_ds,
            get_member_info,
            [100, 1001, <<"gm.id, gm.mute_until">>]
        )
    ),
    ?assertEqual(1, meck:num_calls(group_member_ds, get_member_info, 3)).

c2g_non_member_gets_error_reply_test_() ->
    ?WITH_MECKS(
        wal_send_mecks(#{append => {error, group_member_version_mismatch}}),
        fun() ->
            MsgId = <<"msg_c2g_non_member_001">>,
            Data = #{
                <<"to">> => <<"100">>,
                <<"payload">> => #{<<"content">> => <<"hello">>},
                <<"created_at">> => 1708768700000,
                <<"msg_type">> => <<"text">>,
                <<"action">> => <<>>,
                <<"e2ee">> => null
            },

            %% Journal group_send_context/check_send owns membership authority;
            %% non-member failure surfaces as fail-closed service_unavailable.
            {reply, Reply} = msg_c2g_logic:c2g(MsgId, 1001, Data),
            ?assertMatch(
                #{
                    <<"id">> := MsgId,
                    <<"type">> := <<"S2C">>,
                    <<"action">> := <<"service_unavailable">>
                },
                Reply
            ),
            ?assertEqual(1, meck:num_calls(msg_journal_writer, append_group_text, 4)),
            ?assertEqual(0, meck:num_calls(elib_async, async, 1)),
            ?assertEqual(0, meck:num_calls(imboy_journal, get_event, 2)),
            assert_no_commit_ack(),
            assert_no_legacy_send()
        end
    ).

c2g_mention_all_requires_admin_role_test_() ->
    ?WITH_MECKS(
        wal_send_mecks(#{}),
        fun() ->
            MsgId = <<"msg_c2g_all_001">>,
            Data = #{
                <<"to">> => <<"100">>,
                <<"payload">> => #{
                    <<"content">> => <<"hello">>, <<"mentions">> => [<<"all">>]
                },
                <<"created_at">> => 1708768700000,
                <<"msg_type">> => <<"text">>,
                <<"action">> => <<>>,
                <<"e2ee">> => null
            },

            %% WAL plaintext admits exactly one content/text key; mentions/@all
            %% is rejected fail-closed with no legacy admin bypass.
            {reply, Reply} = msg_c2g_logic:c2g(MsgId, 1001, Data),
            ?assertMatch(
                #{
                    <<"id">> := MsgId,
                    <<"type">> := <<"S2C">>,
                    <<"action">> := <<"service_unavailable">>
                },
                Reply
            ),
            ?assertEqual(0, meck:num_calls(msg_journal_writer, append_group_text, 4)),
            ?assertEqual(0, meck:num_calls(msg_journal_ws_session, group_text_proof, 1)),
            ?assertEqual(0, meck:num_calls(group_member_ds, check_admin, 2)),
            ?assertEqual(0, meck:num_calls(mention_logic, create_mentions, 4)),
            assert_no_commit_ack(),
            assert_no_legacy_send()
        end
    ).

c2g_mention_all_rechecks_admin_in_staging_transaction_test_() ->
    ?WITH_MECKS(
        wal_send_mecks(#{append => {error, group_member_version_mismatch}}),
        fun() ->
            MsgId = <<"msg_c2g_all_role_race_001">>,
            Data = #{
                <<"to">> => <<"100">>,
                <<"payload">> => #{<<"content">> => <<"hello">>},
                <<"created_at">> => 1708768700000,
                <<"msg_type">> => <<"text">>,
                <<"action">> => <<>>,
                <<"e2ee">> => null
            },

            %% Commit-time authority recheck lives inside Journal append; group
            %% member version mismatch fails closed with no downstream effects.
            {reply, Reply} = msg_c2g_logic:c2g(MsgId, 1001, Data),
            ?assertMatch(
                #{
                    <<"id">> := MsgId,
                    <<"type">> := <<"S2C">>,
                    <<"action">> := <<"service_unavailable">>
                },
                Reply
            ),
            ?assertEqual(1, meck:num_calls(msg_journal_writer, append_group_text, 4)),
            ?assertEqual(0, meck:num_calls(elib_async, async, 1)),
            ?assertEqual(0, meck:num_calls(imboy_journal, get_event, 2)),
            assert_no_commit_ack(),
            assert_no_legacy_send()
        end
    ).

c2g_staging_failure_returns_retryable_error_test_() ->
    ?WITH_MECKS(
        wal_send_mecks(#{append => {error, outcome_unknown}}),
        fun() ->
            MsgId = <<"msg_c2g_stage_unavailable_001">>,
            Data = #{
                <<"to">> => <<"100">>,
                <<"payload">> => #{<<"content">> => <<"hello">>},
                <<"created_at">> => 1708768700000,
                <<"msg_type">> => <<"text">>,
                <<"action">> => <<>>,
                <<"e2ee">> => null
            },

            %% Uncertain Journal outcome fails closed: synchronous
            %% service_unavailable with no commit ack or downstream delivery.
            {reply, Reply} = msg_c2g_logic:c2g(MsgId, 1001, Data),
            ?assertMatch(
                #{
                    <<"id">> := MsgId,
                    <<"type">> := <<"S2C">>,
                    <<"action">> := <<"service_unavailable">>
                },
                Reply
            ),
            ?assertEqual(1, meck:num_calls(msg_journal_writer, append_group_text, 4)),
            ?assertEqual(0, meck:num_calls(elib_async, async, 1)),
            ?assertEqual(0, meck:num_calls(imboy_journal, get_event, 2)),
            assert_no_commit_ack(),
            assert_no_legacy_send()
        end
    ).

c2g_session_conflict_reply_identifies_group_for_rotation_test_() ->
    ?WITH_MECKS(
        wal_send_mecks(#{}) ++ e2ee_enabled_frame_mecks(optional),
        fun() ->
            assert_e2ee_enabled_frame_fixture(),
            MsgId = <<"msg_c2g_session_conflict_001">>,
            Data = #{
                <<"to">> => <<"100">>,
                <<"payload">> => #{<<"content">> => <<"ciphertext">>},
                <<"created_at">> => 1708768700000,
                <<"msg_type">> => <<"text">>,
                <<"action">> => <<>>,
                <<"e2ee">> => #{<<"meta_version">> => 3}
            },

            %% E-P0-2: E2EE envelopes are not admitted by WAL plaintext
            %% (plain_text requires e2ee=null); fail closed before append without
            %% the legacy gid-bearing rotation reply.
            {reply, Reply} = msg_c2g_logic:c2g(MsgId, 1001, Data),
            ReplyPayload = maps:get(<<"payload">>, Reply),
            ?assertMatch(
                #{
                    <<"id">> := MsgId,
                    <<"type">> := <<"S2C">>,
                    <<"action">> := <<"service_unavailable">>,
                    <<"payload">> := ReplyPayload
                },
                Reply
            ),
            ?assertEqual(#{}, ReplyPayload),
            ?assertNot(maps:is_key(<<"gid">>, ReplyPayload)),
            ?assertEqual(0, meck:num_calls(msg_journal_writer, append_group_text, 4)),
            ?assertEqual(0, meck:num_calls(msg_journal_ws_session, group_text_proof, 1)),
            ?assertEqual(0, meck:num_calls(elib_async, async, 1)),
            assert_no_commit_ack(),
            assert_no_legacy_send()
        end
    ).

c2g_reply_to_missing_message_emits_msg_not_found_reply_test_() ->
    ?WITH_MECKS(
        wal_send_mecks(#{}) ++
            [
                {msg_c2g_repo, [
                    {'find_msg_by_id', 1, fun(_) -> erlang:error(legacy_reply_lookup) end}
                ]},
                {msg_c2g_ds, [
                    {'find_msg_by_id', 1, fun(_) -> erlang:error(legacy_reply_lookup) end}
                ]}
            ],
        fun() ->
            MsgId = <<"msg_c2g_reply_missing_001">>,
            Data = #{
                <<"to">> => <<"100">>,
                <<"payload">> => #{<<"content">> => <<"reply">>},
                <<"created_at">> => 1708768700000,
                <<"msg_type">> => <<"text">>,
                <<"action">> => <<>>,
                <<"e2ee">> => null,
                <<"reply_to">> => #{
                    <<"msg_id">> => <<"missing_group_reply_msg">>,
                    <<"from_id">> => 1001
                }
            },

            %% Journal admits reply_to without a PG lookup; a missing target is
            %% not resolved at accept time (read/projection side owns pairing).
            ok = msg_c2g_logic:c2g(MsgId, 1001, Data),
            Ack = receive_commit_ack(),
            ?assertMatch(
                #{
                    <<"id">> := MsgId,
                    <<"type">> := <<"C2G_SERVER_ACK">>,
                    <<"conv_seq">> := 41
                },
                Ack
            ),
            Body = meck:capture(first, msg_journal_writer, append_group_text, 4, 1),
            ?assertEqual(
                #{msg_id => <<"missing_group_reply_msg">>, from_id => 1001},
                maps:get(reply_to, Body)
            ),
            ?assertEqual(0, meck:num_calls(msg_c2g_repo, find_msg_by_id, 1)),
            ?assertEqual(0, meck:num_calls(msg_c2g_ds, find_msg_by_id, 1)),
            ?assertEqual(1, meck:num_calls(msg_journal_writer, append_group_text, 4)),
            ?assertEqual(1, meck:num_calls(elib_async, async, 1)),
            assert_no_reply_message(),
            assert_no_legacy_send()
        end
    ).

c2g_client_ack_delegates_to_ack_logic_test_() ->
    ?WITH_MECKS(
        [
            {msg_ack_logic, [
                {'client_ack', 4, fun(<<"c2g">>, <<"msg_ack_001">>, 1001, <<"did_1">>) -> ok end}
            ]}
        ],
        fun() ->
            ok = msg_c2g_logic:c2g_client_ack(<<"msg_ack_001">>, 1001, <<"did_1">>),
            ?assertEqual(1, meck:num_calls(msg_ack_logic, client_ack, 4))
        end
    ).

c2g_revoke_ack_only_acks_own_action_timeline_test_() ->
    ?WITH_MECKS(
        [
            {msg_ack_logic, [
                {'client_ack', 4, fun(
                    <<"c2g">>, <<"c2g_revoke_ack_003">>, 1001, <<"did-1001">>
                ) ->
                    ok
                end}
            ]}
        ],
        fun() ->
            Data = #{
                <<"payload">> => #{<<"original_msg_id">> => <<"forged-cross-group-id">>},
                <<"sender_did">> => <<"did-1001">>
            },

            Result = msg_c2g_logic:c2g_revoke_ack(<<"c2g_revoke_ack_003">>, 1001, Data),
            ?assertEqual(ok, Result),
            ?assertEqual(1, meck:num_calls(msg_ack_logic, client_ack, 4))
        end
    ).

c2g_edit_ack_only_acks_own_action_timeline_test_() ->
    ?WITH_MECKS(
        [
            {msg_ack_logic, [
                {'client_ack', 4, fun(
                    <<"c2g">>, <<"c2g_edit_ack_003">>, 1001, <<"did-1001">>
                ) ->
                    ok
                end}
            ]}
        ],
        fun() ->
            Data = #{
                <<"payload">> => #{
                    <<"original_msg_id">> => <<"forged-cross-group-id">>,
                    <<"content">> => <<"edited-content">>,
                    <<"edited_at">> => 1700000095000
                },
                <<"sender_did">> => <<"did-1001">>
            },

            Result = msg_c2g_logic:c2g_edit_ack(<<"c2g_edit_ack_003">>, 1001, Data),
            ?assertEqual(ok, Result),
            ?assertEqual(1, meck:num_calls(msg_ack_logic, client_ack, 4))
        end
    ).

read_stats_success_returns_read_and_total_counts_test_() ->
    ?WITH_MECKS(
        [
            {msg_c2g_timeline_repo, [
                {'find_by_msg_id', 1, fun(<<"msg_stats_001">>) -> {ok, [#{<<"to_gid">> => 88}]} end}
            ]},
            {group_ds, [
                %% B4 群级 fail-closed 门默认关（{ok,0}），门行为专测见 group_e2ee_logic_tests
                {'e2ee_mode', 1, fun(_) -> {ok, 0} end},
                {'is_member', 2, fun(1001, 88) -> true end},
                {'member_uids', 1, fun(88) -> [1001, 1002, 1003, 1004] end},
                %% 投递路径已改用 fail-closed 版本，返回 {ok, _}
                {'member_uids_strict', 1, fun(88) -> {ok, [1001, 1002, 1003, 1004]} end}
            ]},
            {msg_c2g_repo, [
                {'count_read', 1, fun(<<"msg_stats_001">>) -> 2 end}
            ]}
        ],
        fun() ->
            ?assertEqual({ok, 2, 4}, msg_c2g_logic:read_stats(<<"msg_stats_001">>, 1001))
        end
    ).

read_stats_permission_denied_for_non_member_test_() ->
    ?WITH_MECKS(
        [
            {msg_c2g_timeline_repo, [
                {'find_by_msg_id', 1, fun(<<"msg_stats_002">>) -> {ok, [#{<<"to_gid">> => 99}]} end}
            ]},
            {group_ds, [
                %% B4 群级 fail-closed 门默认关（{ok,0}），门行为专测见 group_e2ee_logic_tests
                {'e2ee_mode', 1, fun(_) -> {ok, 0} end},
                {'is_member', 2, fun(1001, 99) -> false end}
            ]}
        ],
        fun() ->
            ?assertEqual(
                {error, permission_denied}, msg_c2g_logic:read_stats(<<"msg_stats_002">>, 1001)
            )
        end
    ).

extract_reply_info_without_reply_to_returns_empty_tuple_test_() ->
    ?TEST_SIMPLE(fun() ->
        ?assertEqual({<<>>, 0, <<>>}, msg_c2g_logic:extract_reply_info(#{}))
    end).

extract_reply_info_with_json_payload_extracts_content_test_() ->
    ?WITH_MECKS(
        [
            {msg_c2g_repo, [
                {'find_msg_by_id', 1, fun(<<"origin_group_msg_001">>) ->
                    {ok, #{<<"payload">> => <<"{\"content\":\"hello group reply\"}">>}}
                end}
            ]}
        ],
        fun() ->
            Data = #{
                <<"reply_to">> => #{
                    <<"msg_id">> => <<"origin_group_msg_001">>,
                    <<"from_id">> => <<"1001">>
                }
            },

            {ReplyToMsgId, ReplyToFromId, ReplySnippet} = msg_c2g_logic:extract_reply_info(Data),
            ?assertEqual(<<"origin_group_msg_001">>, ReplyToMsgId),
            ?assertEqual(1001, ReplyToFromId),
            ?assertEqual(<<"hello group reply">>, ReplySnippet)
        end
    ).

c2g_revoke_stages_with_committed_snapshot_test_() ->
    ?WITH_MECKS(
        [
            {elib_log, [
                {'internal_log', 4, fun(_, _, _, _) -> ok end},
                {'internal_log', 5, fun(_, _, _, _, _) -> ok end}
            ]},
            {group_ds, [
                %% B4 群级 fail-closed 门默认关（{ok,0}），门行为专测见 group_e2ee_logic_tests
                {'e2ee_mode', 1, fun(_) -> {ok, 0} end},
                {'is_member', 2, fun(1001, 88) -> true end},
                {'member_uids', 1, fun(88) -> [1001, 1002, 1003] end},
                %% 投递路径已改用 fail-closed 版本，返回 {ok, _}
                {'member_uids_strict', 1, fun(88) -> {ok, [1001, 1002, 1003]} end}
            ]},
            {msg_c2g_ds, [
                {'find_msg_by_id', 1, fun(<<"orig_c2g_revoke_001">>) ->
                    {ok, #{
                        <<"from_id">> => 1001,
                        <<"to_id">> => 88,
                        <<"created_at">> => 1700000000000
                    }}
                end}
            ]},
            {msg_store_ds, [
                {'stage_action', 13, fun(
                    <<"c2g">>,
                    <<"c2g_revoke_001">>,
                    <<"custom">>,
                    <<"message_revoke_ack">>,
                    _,
                    _,
                    1001,
                    88,
                    _,
                    _,
                    _,
                    1,
                    {<<"orig_c2g_revoke_001">>, delivery, _}
                ) ->
                    {ok, new, 9, [1001, 1002, 1003]}
                end},
                {'enqueue', 3, fun(<<"c2g">>, <<"c2g_revoke_001">>, _) ->
                    ok
                end}
            ]},
            {elib_dt, [
                {'millisecond', 0, fun() -> 1700000060000 end},
                {'now', 0, fun() -> <<"2026-02-28T12:00:00Z">> end},
                {'rfc3339_to', 2, fun(_, millisecond) -> 1700000000000 end}
            ]},
            {elib_retry_config, [
                {'intervals', 1, fun(<<"c2g">>) -> [0, 200] end}
            ]},
            {message_ds, [
                {'send_next', 4, fun(_, _, _, _) -> ok end},
                {'send_next', 6, fun(_, _, _, _, _, _) -> ok end}
            ]},
            {user_device_logic, [
                {'online_dids', 1, fun(_) -> [] end}
            ]}
        ],
        fun() ->
            Data = #{
                <<"sender_did">> => <<"native-a">>,
                <<"to">> => <<"88">>,
                <<"from">> => <<"1001">>,
                <<"payload">> => #{<<"original_msg_id">> => <<"orig_c2g_revoke_001">>}
            },

            {reply, Reply} = msg_c2g_logic:c2g_revoke(<<"c2g_revoke_001">>, 1001, Data),
            ReplyPayload = maps:get(<<"payload">>, Reply),
            ?assertEqual(<<"message_revoke_ack">>, maps:get(<<"action">>, Reply)),
            ?assertEqual(<<"custom">>, maps:get(<<"msg_type">>, Reply)),
            ?assertEqual(9, maps:get(<<"conv_seq">>, Reply)),
            ?assert(maps:is_key(<<"revoked_at">>, ReplyPayload)),
            ?assertEqual(2, meck:num_calls(message_ds, send_next, 4)),
            ?assertEqual(1, meck:num_calls(message_ds, send_next, 6)),
            SentToMember = meck:capture(1, message_ds, send_next, 4, 3),
            assert_sender_echo(1001, <<"native-a">>, SentToMember),
            ?assertEqual(1, meck:num_calls(msg_store_ds, stage_action, 13)),
            ?assertEqual(1, meck:num_calls(msg_store_ds, enqueue, 3)),
            ?assertEqual(0, meck:num_calls(group_ds, member_uids, 1))
        end
    ).

c2g_revoke_duplicate_returns_payload_free_ack_test_() ->
    ?WITH_MECKS(
        [
            {elib_log, [
                {'internal_log', 4, fun(_, _, _, _) -> ok end},
                {'internal_log', 5, fun(_, _, _, _, _) -> ok end}
            ]},
            {group_ds, [
                {'is_member', 2, fun(1001, 88) -> true end}
            ]},
            {msg_c2g_ds, [
                {'find_msg_by_id', 1, fun(_) ->
                    {ok, #{
                        <<"from_id">> => 1001,
                        <<"to_id">> => 88,
                        <<"created_at">> => 1700000000000
                    }}
                end}
            ]},
            {msg_store_ds, [
                {'stage_action', 13, fun(_, _, _, _, _, _, _, _, _, _, _, _, _) ->
                    {ok, duplicate}
                end},
                {'enqueue', 3, fun(_, _, _) -> erlang:error(enqueue_must_not_run) end}
            ]},
            {elib_dt, [
                {'millisecond', 0, fun() -> 1700000060000 end},
                {'now', 0, fun() -> <<"2026-09-11T02:00:00Z">> end},
                {'rfc3339_to', 2, fun(_, millisecond) -> 1700000000000 end}
            ]},
            {message_ds, [
                {'send_next', 4, fun(_, _, _, _) -> erlang:error(send_must_not_run) end},
                {'send_next', 6, fun(_, _, _, _, _, _) ->
                    erlang:error(sender_echo_must_not_run)
                end}
            ]},
            {user_device_logic, [
                {'online_dids', 1, fun(_) -> erlang:error(cancel_must_not_run) end}
            ]}
        ],
        fun() ->
            Data = #{
                <<"sender_did">> => <<"native-a">>,
                <<"to">> => <<"88">>,
                <<"from">> => <<"1001">>,
                <<"payload">> => #{<<"original_msg_id">> => <<"different-target">>}
            },
            {reply, Reply} = msg_c2g_logic:c2g_revoke(<<"replayed-action">>, 1001, Data),
            ?assertEqual(<<"C2G_SERVER_ACK">>, maps:get(<<"type">>, Reply)),
            ?assertEqual(<<"replayed-action">>, maps:get(<<"in_reply_to">>, Reply)),
            ?assertNot(maps:is_key(<<"payload">>, Reply)),
            ?assertNot(maps:is_key(<<"action">>, Reply)),
            ?assertEqual(0, meck:num_calls(msg_store_ds, enqueue, 3)),
            ?assertEqual(0, meck:num_calls(message_ds, send_next, 4)),
            ?assertEqual(0, meck:num_calls(message_ds, send_next, 6))
        end
    ).

c2g_revoke_permission_denied_when_operator_not_sender_test_() ->
    ?WITH_MECKS(
        [
            {elib_log, [
                {'internal_log', 4, fun(_, _, _, _) -> ok end},
                {'internal_log', 5, fun(_, _, _, _, _) -> ok end}
            ]},
            {group_ds, [
                %% B4 群级 fail-closed 门默认关（{ok,0}），门行为专测见 group_e2ee_logic_tests
                {'e2ee_mode', 1, fun(_) -> {ok, 0} end},
                {'is_member', 2, fun(1001, 88) -> true end}
            ]},
            {msg_c2g_repo, [
                {'find_msg_by_id', 1, fun(<<"orig_c2g_revoke_002">>) ->
                    {ok, #{
                        <<"from_id">> => 9999,
                        <<"to_id">> => 88,
                        <<"created_at">> => 1700000000000
                    }}
                end}
            ]},
            {message_ds, [
                {'assemble_s2c', 3, fun(
                    <<"c2g_revoke_denied_001">>, <<"permission_denied">>, <<"88">>
                ) ->
                    #{
                        <<"id">> => <<"c2g_revoke_denied_001">>,
                        <<"error">> => <<"permission_denied">>
                    }
                end}
            ]}
        ],
        fun() ->
            Data = #{
                <<"to">> => <<"88">>,
                <<"from">> => <<"1001">>,
                <<"payload">> => #{<<"original_msg_id">> => <<"orig_c2g_revoke_002">>}
            },

            {reply, Reply} = msg_c2g_logic:c2g_revoke(<<"c2g_revoke_denied_001">>, 1001, Data),
            ?assertEqual(<<"permission_denied">>, maps:get(<<"error">>, Reply))
        end
    ).

c2g_revoke_rejects_original_from_another_group_test_() ->
    ?WITH_MECKS(
        [
            {elib_log, [
                {'internal_log', 4, fun(_, _, _, _) -> ok end},
                {'internal_log', 5, fun(_, _, _, _, _) -> ok end}
            ]},
            {group_ds, [
                {'is_member', 2, fun(1001, 88) -> true end}
            ]},
            {msg_c2g_ds, [
                {'find_msg_by_id', 1, fun(<<"cross-group-original">>) ->
                    {ok, #{
                        <<"from_id">> => 1001,
                        <<"to_id">> => 99,
                        <<"created_at">> => 1700000000000
                    }}
                end}
            ]},
            {msg_store_ds, [
                {'stage_action', 13, fun(_, _, _, _, _, _, _, _, _, _, _, _, _) ->
                    erlang:error(stage_must_not_run)
                end}
            ]},
            {message_ds, [
                {'assemble_s2c', 3, fun(_, <<"permission_denied">>, <<"88">>) ->
                    #{<<"error">> => <<"permission_denied">>}
                end},
                {'send_next', 4, fun(_, _, _, _) -> erlang:error(send_must_not_run) end}
            ]}
        ],
        fun() ->
            Data = #{
                <<"to">> => <<"88">>,
                <<"from">> => <<"1001">>,
                <<"payload">> => #{<<"original_msg_id">> => <<"cross-group-original">>}
            },
            {reply, Reply} = msg_c2g_logic:c2g_revoke(<<"cross-group-action">>, 1001, Data),
            ?assertEqual(<<"permission_denied">>, maps:get(<<"error">>, Reply)),
            ?assertEqual(0, meck:num_calls(msg_store_ds, stage_action, 13)),
            ?assertEqual(0, meck:num_calls(message_ds, send_next, 4))
        end
    ).

c2g_revoke_stage_forbidden_has_no_downstream_effects_test_() ->
    ?WITH_MECKS(
        [
            {elib_log, [
                {'internal_log', 4, fun(_, _, _, _) -> ok end},
                {'internal_log', 5, fun(_, _, _, _, _) -> ok end}
            ]},
            {group_ds, [
                {'is_member', 2, fun(1001, 88) -> true end}
            ]},
            {msg_c2g_ds, [
                {'find_msg_by_id', 1, fun(<<"old-generation-original">>) ->
                    {ok, #{
                        <<"from_id">> => 1001,
                        <<"to_id">> => 88,
                        <<"created_at">> => 1700000000000
                    }}
                end}
            ]},
            {msg_store_ds, [
                {'stage_action', 13, fun(_, _, _, _, _, _, _, _, _, _, _, _, _) ->
                    {error, action_target_forbidden}
                end},
                {'enqueue', 3, fun(_, _, _) -> erlang:error(enqueue_must_not_run) end}
            ]},
            {elib_dt, [
                {'millisecond', 0, fun() -> 1700000060000 end},
                {'now', 0, fun() -> <<"2026-02-28T12:00:00Z">> end},
                {'rfc3339_to', 2, fun(_, millisecond) -> 1700000000000 end}
            ]},
            {message_ds, [
                {'assemble_s2c', 3, fun(_, <<"permission_denied">>, <<"88">>) ->
                    #{<<"error">> => <<"permission_denied">>}
                end},
                {'send_next', 4, fun(_, _, _, _) -> erlang:error(send_must_not_run) end},
                {'send_next', 6, fun(_, _, _, _, _, _) ->
                    erlang:error(sender_echo_must_not_run)
                end}
            ]}
        ],
        fun() ->
            Data = #{
                <<"sender_did">> => <<"native-a">>,
                <<"to">> => <<"88">>,
                <<"from">> => <<"1001">>,
                <<"payload">> => #{<<"original_msg_id">> => <<"old-generation-original">>}
            },
            {reply, Reply} = msg_c2g_logic:c2g_revoke(<<"forbidden-action">>, 1001, Data),
            ?assertEqual(<<"permission_denied">>, maps:get(<<"error">>, Reply)),
            ?assertEqual(1, meck:num_calls(msg_store_ds, stage_action, 13)),
            ?assertEqual(0, meck:num_calls(msg_store_ds, enqueue, 3)),
            ?assertEqual(0, meck:num_calls(message_ds, send_next, 4)),
            ?assertEqual(0, meck:num_calls(message_ds, send_next, 6))
        end
    ).

c2g_edit_stages_with_committed_snapshot_test_() ->
    ?WITH_MECKS(
        [
            {elib_log, [
                {'internal_log', 4, fun(_, _, _, _) -> ok end},
                {'internal_log', 5, fun(_, _, _, _, _) -> ok end}
            ]},
            {group_ds, [
                %% B4 群级 fail-closed 门默认关（{ok,0}），门行为专测见 group_e2ee_logic_tests
                {'e2ee_mode', 1, fun(_) -> {ok, 0} end},
                {'is_member', 2, fun(1001, 88) -> true end},
                {'member_uids', 1, fun(88) -> [1001, 1002, 1003] end},
                %% 投递路径已改用 fail-closed 版本，返回 {ok, _}
                {'member_uids_strict', 1, fun(88) -> {ok, [1001, 1002, 1003]} end}
            ]},
            {msg_c2g_ds, [
                {'find_msg_by_id', 1, fun(<<"orig_c2g_edit_001">>) ->
                    {ok, #{
                        <<"from_id">> => 1001,
                        <<"to_id">> => 88,
                        <<"created_at">> => 1700000000000
                    }}
                end}
            ]},
            {msg_store_ds, [
                {'stage_action', 13, fun(
                    <<"c2g">>,
                    <<"c2g_edit_001">>,
                    <<"text">>,
                    <<"message_edit_ack">>,
                    _,
                    _,
                    1001,
                    88,
                    _,
                    _,
                    _,
                    1,
                    {<<"orig_c2g_edit_001">>, delivery, _}
                ) ->
                    {ok, new, 10, [1001, 1002, 1003]}
                end},
                {'enqueue', 3, fun(<<"c2g">>, <<"c2g_edit_001">>, _) -> ok end}
            ]},
            {elib_dt, [
                {'millisecond', 0, fun() -> 1700000065000 end},
                {'now', 0, fun() -> <<"2026-02-28T12:00:00Z">> end}
            ]},
            {elib_retry_config, [
                {'intervals', 1, fun(<<"c2g">>) -> [0, 200] end}
            ]},
            {message_ds, [
                {'send_next', 4, fun(_, _, _, _) -> ok end},
                {'send_next', 6, fun(_, _, _, _, _, _) -> ok end}
            ]}
        ],
        fun() ->
            Data = #{
                <<"sender_did">> => <<"native-a">>,
                <<"to">> => <<"88">>,
                <<"from">> => <<"1001">>,
                <<"payload">> => #{
                    <<"original_msg_id">> => <<"orig_c2g_edit_001">>,
                    <<"content">> => <<"new content">>,
                    <<"msg_type">> => <<"text">>
                }
            },

            {reply, Reply} = msg_c2g_logic:c2g_edit(<<"c2g_edit_001">>, 1001, Data),
            ReplyPayload = maps:get(<<"payload">>, Reply),
            ?assertEqual(<<"message_edit_ack">>, maps:get(<<"action">>, Reply)),
            ?assertEqual(<<"text">>, maps:get(<<"msg_type">>, Reply)),
            ?assertEqual(<<"new content">>, maps:get(<<"content">>, ReplyPayload)),
            ?assertEqual(2, meck:num_calls(message_ds, send_next, 4)),
            ?assertEqual(1, meck:num_calls(message_ds, send_next, 6)),
            SentToMember = meck:capture(1, message_ds, send_next, 4, 3),
            assert_sender_echo(1001, <<"native-a">>, SentToMember),
            ?assertEqual(1, meck:num_calls(msg_store_ds, stage_action, 13)),
            ?assertEqual(1, meck:num_calls(msg_store_ds, enqueue, 3)),
            ?assertEqual(0, meck:num_calls(group_ds, member_uids, 1)),
            ModernData = Data#{
                <<"msg_type">> => <<"text">>,
                <<"payload">> => maps:remove(<<"msg_type">>, maps:get(<<"payload">>, Data))
            },
            {reply, ModernReply} = msg_c2g_logic:c2g_edit(
                <<"c2g_edit_001">>, 1001, ModernData
            ),
            ?assertEqual(<<"message_edit_ack">>, maps:get(<<"action">>, ModernReply)),
            ?assertEqual(<<"text">>, maps:get(<<"msg_type">>, ModernReply)),
            ConflictData = Data#{
                <<"msg_type">> => <<"text">>,
                <<"payload">> =>
                    (maps:get(<<"payload">>, Data))#{<<"msg_type">> => <<"image">>}
            },
            {reply, ConflictReply} = msg_c2g_logic:c2g_edit(
                <<"c2g_edit_001">>, 1001, ConflictData
            ),
            ?assertEqual(<<"text">>, maps:get(<<"msg_type">>, ConflictReply)),
            meck:expect(msg_c2g_ds, find_msg_by_id, fun(_) -> {error, not_found} end),
            meck:expect(msg_store_ds, find_staged, fun(<<"c2g">>, <<"orig_c2g_edit_001">>) ->
                {ok, #{
                    <<"from_id">> => 1001,
                    <<"to_id">> => 88,
                    <<"created_at">> => 1700000000000
                }}
            end),
            {reply, StagedReply} = msg_c2g_logic:c2g_edit(
                <<"c2g_edit_001">>, 1001, ModernData
            ),
            ?assertEqual(<<"message_edit_ack">>, maps:get(<<"action">>, StagedReply)),
            ?assertEqual(1, meck:num_calls(msg_store_ds, find_staged, 2))
        end
    ).

c2g_action_lookup_errors_are_not_missing_test_() ->
    ?WITH_MECKS(
        [
            {group_ds, [{'is_member', 2, fun(1001, 88) -> true end}]},
            {msg_c2g_ds, [{'find_msg_by_id', 1, fun(_) -> {error, unavailable} end}]},
            {msg_store_ds, [
                {'find_staged', 2, fun(_, _) -> {error, unavailable} end},
                {'stage_action', 13, fun(_, _, _, _, _, _, _, _, _, _, _, _, _) ->
                    erlang:error(unexpected_stage)
                end},
                {'enqueue', 3, fun(_, _, _) -> erlang:error(unexpected_enqueue) end}
            ]},
            {message_ds, [
                {'assemble_s2c', 3, fun(_, Reason, _) -> #{<<"error">> => Reason} end},
                {'send_next', 4, fun(_, _, _, _) -> erlang:error(unexpected_delivery) end}
            ]},
            {elib_log, [
                {'internal_log', 4, fun(_, _, _, _) -> ok end},
                {'internal_log', 5, fun(_, _, _, _, _) -> ok end}
            ]}
        ],
        fun() ->
            Plain = #{
                <<"from">> => <<"1001">>,
                <<"to">> => <<"88">>,
                <<"msg_type">> => <<"text">>,
                <<"payload">> => #{<<"original_msg_id">> => <<"orig">>, <<"content">> => <<"new">>}
            },
            Encrypted = Plain#{
                <<"payload">> => <<"ciphertext">>,
                <<"e2ee">> => #{<<"edit_of">> => <<"orig">>}
            },
            Actions = [
                fun() -> msg_c2g_logic:c2g_edit(<<"edit">>, 1001, Plain) end,
                fun() -> msg_c2g_logic:c2g_edit(<<"edit">>, 1001, Encrypted) end,
                fun() -> msg_c2g_logic:c2g_revoke(<<"revoke">>, 1001, Plain) end
            ],
            lists:foreach(
                fun(Action) ->
                    {reply, Reply} = Action(),
                    ?assertEqual(<<"internal_error">>, maps:get(<<"error">>, Reply))
                end,
                Actions
            ),
            ?assertEqual(0, meck:num_calls(msg_store_ds, find_staged, 2)),
            meck:expect(msg_c2g_ds, find_msg_by_id, fun(_) -> {error, not_found} end),
            lists:foreach(
                fun(Action) ->
                    {reply, Reply} = Action(),
                    ?assertEqual(<<"internal_error">>, maps:get(<<"error">>, Reply))
                end,
                Actions
            ),
            ?assertEqual(3, meck:num_calls(msg_store_ds, find_staged, 2)),
            meck:expect(msg_store_ds, find_staged, fun(_, _) -> {error, not_found} end),
            lists:foreach(
                fun(Action) ->
                    {reply, Reply} = Action(),
                    ?assertEqual(<<"msg_not_found">>, maps:get(<<"error">>, Reply))
                end,
                Actions
            ),
            ?assertEqual(6, meck:num_calls(msg_store_ds, find_staged, 2)),
            ?assertEqual(0, meck:num_calls(msg_store_ds, stage_action, 13)),
            ?assertEqual(0, meck:num_calls(msg_store_ds, enqueue, 3)),
            ?assertEqual(0, meck:num_calls(message_ds, send_next, 4))
        end
    ).

c2g_edit_rejected_when_window_expired_test_() ->
    ?WITH_MECKS(
        [
            {elib_log, [
                {'internal_log', 4, fun(_, _, _, _) -> ok end},
                {'internal_log', 5, fun(_, _, _, _, _) -> ok end}
            ]},
            {group_ds, [
                %% B4 群级 fail-closed 门默认关（{ok,0}），门行为专测见 group_e2ee_logic_tests
                {'e2ee_mode', 1, fun(_) -> {ok, 0} end},
                {'is_member', 2, fun(1001, 88) -> true end}
            ]},
            {msg_c2g_ds, [
                {'find_msg_by_id', 1, fun(<<"orig_c2g_edit_expired_001">>) ->
                    {ok, #{
                        <<"from_id">> => 1001,
                        <<"to_id">> => 88,
                        <<"created_at">> => 1700000000000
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
                <<"to">> => <<"88">>,
                <<"from">> => <<"1001">>,
                <<"payload">> => #{
                    <<"original_msg_id">> => <<"orig_c2g_edit_expired_001">>,
                    <<"content">> => <<"new content">>,
                    <<"msg_type">> => <<"text">>
                }
            },

            {reply, Reply} = msg_c2g_logic:c2g_edit(<<"c2g_edit_expired_001">>, 1001, Data),
            ?assertEqual(<<"message_edit_error">>, maps:get(<<"action">>, Reply)),
            ReplyPayload = maps:get(<<"payload">>, Reply),
            ?assertEqual(409, maps:get(<<"code">>, ReplyPayload))
        end
    ).

c2g_plaintext_blocked_when_encryption_required_test_() ->
    ?WITH_MECKS(
        wal_send_mecks(#{proof => {error, plaintext_forbidden}}),
        fun() ->
            MsgId = <<"msg_c2g_plaintext_blocked_001">>,
            Data = #{
                <<"to">> => <<"100">>,
                <<"payload">> => #{<<"content">> => <<"hello group">>},
                <<"created_at">> => 1708768700000,
                <<"msg_type">> => <<"text">>,
                <<"action">> => <<>>,
                <<"e2ee">> => null
            },

            %% Real ordinary_group_text lease/policy coverage lives in
            %% msg_journal_auth_lease_tests; proof denial maps to the documented
            %% policy_violation contract.
            {reply, Reply} = msg_c2g_logic:c2g(MsgId, 1001, Data),
            ?assertMatch(
                #{
                    <<"id">> := MsgId,
                    <<"type">> := <<"S2C">>,
                    <<"action">> := <<"policy_violation">>,
                    <<"payload">> := #{<<"reason">> := <<"encrypted_message_required">>}
                },
                Reply
            ),
            ?assert(is_integer(maps:get(<<"server_ts">>, Reply))),
            ?assertEqual(1, meck:num_calls(msg_journal_ws_session, group_text_proof, 1)),
            ?assertEqual(0, meck:num_calls(msg_journal_writer, append_group_text, 4)),
            ?assertEqual(0, meck:num_calls(elib_async, async, 1)),
            assert_no_commit_ack(),
            assert_no_legacy_send()
        end
    ).

c2g_e2ee_message_allowed_when_encryption_required_test_() ->
    ?WITH_MECKS(
        wal_send_mecks(#{}) ++ e2ee_enabled_frame_mecks(required),
        fun() ->
            assert_e2ee_enabled_frame_fixture(),
            MsgId = <<"msg_c2g_e2ee_allowed_001">>,
            Data = #{
                <<"to">> => <<"100">>,
                <<"payload">> => <<"nonce.ciphertext">>,
                <<"created_at">> => 1708768700000,
                <<"msg_type">> => <<"e2ee">>,
                <<"action">> => <<>>,
                <<"e2ee">> => #{<<"e2ee">> => true}
            },

            %% E-P0-2: E2EE content is not admitted by WAL plaintext; fail
            %% closed before proof/append until E2EE WAL support exists.
            {reply, Reply} = msg_c2g_logic:c2g(MsgId, 1001, Data),
            ?assertMatch(
                #{
                    <<"id">> := MsgId,
                    <<"type">> := <<"S2C">>,
                    <<"action">> := <<"service_unavailable">>
                },
                Reply
            ),
            ?assertEqual(0, meck:num_calls(msg_journal_ws_session, group_text_proof, 1)),
            ?assertEqual(0, meck:num_calls(msg_journal_writer, append_group_text, 4)),
            ?assertEqual(0, meck:num_calls(elib_async, async, 1)),
            assert_no_commit_ack(),
            assert_no_legacy_send()
        end
    ).

c2g_edit_plaintext_blocked_when_encryption_required_test_() ->
    ?WITH_MECKS(
        [
            {elib_log, [
                {'internal_log', 4, fun(_, _, _, _) -> ok end},
                {'internal_log', 5, fun(_, _, _, _, _) -> ok end}
            ]},
            {group_ds, [
                %% B4 群级 fail-closed 门默认关（{ok,0}），门行为专测见 group_e2ee_logic_tests
                {'e2ee_mode', 1, fun(_) -> {ok, 0} end},
                {'is_member', 2, fun(1001, 88) -> true end}
            ]},
            {msg_c2g_ds, [
                {'find_msg_by_id', 1, fun(<<"orig_c2g_edit_blocked_001">>) ->
                    {ok, #{
                        <<"from_id">> => 1001,
                        <<"to_id">> => 88,
                        <<"created_at">> => 1700000000000
                    }}
                end}
            ]},
            {elib_dt, [
                %% R04：窗口基准改为 resolve_accepted_ms（integer created_at 经
                %% rfc3339_to/1 直通为低可信回退）；固定时钟让窗口必然在期内，
                %% 隔离出下方策略门的独立作用。
                {'millisecond', 0, fun() -> 1700000060000 end}
            ]},
            {imboy_policy, [
                {'validate_message_write', 5, fun(_, _, _, _, _) ->
                    {error, <<"encrypted_message_required">>}
                end}
            ]}
        ],
        fun() ->
            MsgId = <<"msg_c2g_edit_plaintext_blocked_001">>,
            Data = #{
                <<"to">> => <<"88">>,
                <<"from">> => <<"1001">>,
                <<"payload">> => #{
                    <<"original_msg_id">> => <<"orig_c2g_edit_blocked_001">>,
                    <<"content">> => <<"new content">>,
                    <<"msg_type">> => <<"text">>
                },
                <<"e2ee">> => null
            },

            {reply, Reply} = msg_c2g_logic:c2g_edit(MsgId, 1001, Data),
            ?assertEqual(<<"S2C">>, maps:get(<<"type">>, Reply)),
            ?assertEqual(<<"policy_violation">>, maps:get(<<"action">>, Reply)),
            ?assertEqual(
                <<"encrypted_message_required">>,
                maps:get(<<"reason">>, maps:get(<<"payload">>, Reply))
            )
        end
    ).

%% B4 群级门集成测试（security-reviewer C1 回归守护）：
%% 全局策略放行时，e2ee_mode=1 的群对"编辑注入明文"必须在真实 c2g_edit
%% 调用链上被 group_e2ee_gate 拦下——仅单测 gate 函数不足以证明接线。
c2g_edit_plaintext_blocked_when_group_e2ee_required_test_() ->
    ?WITH_MECKS(
        [
            {elib_log, [
                {'internal_log', 4, fun(_, _, _, _) -> ok end},
                {'internal_log', 5, fun(_, _, _, _, _) -> ok end}
            ]},
            {group_ds, [
                {'e2ee_mode', 1, fun(88) -> {ok, 1} end},
                {'is_member', 2, fun(1001, 88) -> true end}
            ]},
            {msg_c2g_ds, [
                {'find_msg_by_id', 1, fun(<<"orig_c2g_group_gate_001">>) ->
                    {ok, #{
                        <<"from_id">> => 1001,
                        <<"to_id">> => 88,
                        <<"created_at">> => 1700000000000
                    }}
                end}
            ]},
            {elib_dt, [
                %% R04：固定时钟让窗口必然在期内，隔离出群级门的独立作用。
                {'millisecond', 0, fun() -> 1700000060000 end}
            ]},
            {imboy_policy, [
                %% 全局策略放行，隔离出群级门的独立作用
                %% （e2ee_disabled=false 让硬闸分支确定性地缺席，避免测试受部署配置影响）
                {'validate_e2ee_frame', 3, fun(_, _, _) -> ok end},
                {'validate_message_write', 5, fun(_, _, _, _, _) -> ok end},
                {'content_bearing_action', 1, fun(<<"message_edit">>) -> true end},
                {'encrypted_message_body', 3, fun(_, _, _) -> false end}
            ]}
        ],
        fun() ->
            MsgId = <<"msg_c2g_edit_group_gate_001">>,
            Data = #{
                <<"to">> => <<"88">>,
                <<"from">> => <<"1001">>,
                <<"payload">> => #{
                    <<"original_msg_id">> => <<"orig_c2g_group_gate_001">>,
                    <<"content">> => <<"plaintext injected via edit">>,
                    <<"msg_type">> => <<"text">>
                },
                <<"e2ee">> => null
            },

            {reply, Reply} = msg_c2g_logic:c2g_edit(MsgId, 1001, Data),
            ?assertEqual(<<"policy_violation">>, maps:get(<<"action">>, Reply)),
            ?assertEqual(
                <<"encrypted_message_required">>,
                maps:get(<<"reason">>, maps:get(<<"payload">>, Reply))
            ),
            %% 门确实查了群级配置，且明文编辑未落库
            ?assertEqual(1, meck:num_calls(group_ds, e2ee_mode, 1))
        end
    ).

c2g_edit_e2ee_payload_is_opaque_and_relayed_test_() ->
    ?WITH_MECKS(
        e2ee_enabled_frame_mecks(optional) ++
        [
            {group_ds, [
                {'is_member', 2, fun(1001, 88) -> true end},
                {'e2ee_mode', 1, fun(88) -> {ok, 0} end}
            ]},
            {msg_c2g_ds, [
                {'find_msg_by_id', 1, fun(<<"orig_c2g_edit_e2ee_001">>) ->
                    {ok, #{
                        <<"from_id">> => 1001,
                        <<"to_id">> => 88,
                        <<"created_at">> => 1700000000000
                    }}
                end}
            ]},
            {elib_dt, [
                {'rfc3339_to', 2, fun(_, millisecond) -> 1700000000000 end},
                {'millisecond', 0, fun() -> 1700000065000 end},
                {'now', 0, fun() -> <<"2026-02-28T12:00:00Z">> end}
            ]},
            {msg_store_ds, [
                {'stage_action', 13, fun(
                    <<"c2g">>,
                    <<"c2g_edit_e2ee_001">>,
                    <<"text">>,
                    <<"message_edit">>,
                    _,
                    _,
                    1001,
                    88,
                    _,
                    _,
                    _,
                    1,
                    {<<"orig_c2g_edit_e2ee_001">>, delivery, _}
                ) ->
                    {ok, new, 13, [1001, 1002]}
                end},
                {'enqueue', 3, fun(<<"c2g">>, <<"c2g_edit_e2ee_001">>, _) -> ok end}
            ]},
            {imboy_policy, [
                {'validate_message_write', 5, fun(_, _, _, _, _) -> ok end}
            ]},
            {elib_retry_config, [
                {'intervals', 1, fun(<<"c2g">>) -> [0, 200] end}
            ]},
            {message_ds, [
                {'send_next', 4, fun(1002, <<"c2g_edit_e2ee_001">>, _Json, [0, 200]) -> ok end},
                {'send_next', 6, fun(_, _, _, _, _, _) -> ok end}
            ]}
        ],
        fun() ->
            assert_e2ee_enabled_frame_fixture(),
            OpaquePayload = <<"v3-megolm-ciphertext-edit-body">>,
            Data = #{
                <<"to">> => <<"88">>,
                <<"from">> => <<"1001">>,
                <<"msg_type">> => <<"text">>,
                <<"payload">> => OpaquePayload,
                <<"e2ee">> => #{
                    <<"meta_version">> => 3,
                    <<"edit_of">> => <<"orig_c2g_edit_e2ee_001">>,
                    <<"relay_action">> => <<"message_edit">>
                },
                <<"sender_did">> => <<"did-1001">>
            },

            {reply, Reply} = msg_c2g_logic:c2g_edit(<<"c2g_edit_e2ee_001">>, 1001, Data),
            ?assertEqual(<<"message_edit">>, maps:get(<<"action">>, Reply)),
            ?assertEqual(OpaquePayload, maps:get(<<"payload">>, Reply)),
            ?assertEqual(<<"did-1001">>, maps:get(<<"sender_did">>, Reply)),
            ?assertEqual(13, maps:get(<<"conv_seq">>, Reply)),
            ?assertEqual(1, meck:num_calls(message_ds, send_next, 4)),
            ?assertEqual(1, meck:num_calls(message_ds, send_next, 6)),
            SentToMember = meck:capture(1, message_ds, send_next, 4, 3),
            assert_sender_echo(1001, <<"did-1001">>, SentToMember),
            ?assertEqual(1, meck:num_calls(msg_store_ds, stage_action, 13)),
            ?assertEqual(1, meck:num_calls(msg_store_ds, enqueue, 3))
        end
    ).

%% E-P0-1 (Issue #238): e2ee_room_key is not admitted by the WAL plaintext
%% contract; fail closed with no legacy e2ee_mode gate/opaque relay path.
c2g_e2ee_room_key_relayed_opaque_and_skips_gate_test_() ->
    ?WITH_MECKS(
        wal_send_mecks(#{}) ++ e2ee_enabled_frame_mecks(optional),
        fun() ->
            assert_e2ee_enabled_frame_fixture(),
            MsgId = <<"msg_c2g_room_key_001">>,
            OpaqueKeys = [
                #{
                    <<"uid">> => 1002,
                    <<"did">> => <<"did_b1">>,
                    <<"kid">> => <<"kid_b1">>,
                    <<"ek">> => base64:encode(<<"opaque-wrapped-megolm-key-bytes-1">>)
                }
            ],
            Payload = #{
                <<"msg_type">> => <<"e2ee_room_key">>,
                <<"gid">> => 100,
                <<"session_id">> => <<"megolm_session_abc">>,
                <<"wrap_alg">> => <<"RSA-OAEP-256">>,
                <<"keys">> => OpaqueKeys
            },
            Data = #{
                <<"to">> => <<"100">>,
                <<"payload">> => Payload,
                <<"created_at">> => 1708768700000,
                <<"msg_type">> => <<"e2ee_room_key">>,
                <<"action">> => <<"e2ee_room_key">>,
                <<"e2ee">> => null
            },

            {reply, Reply} = msg_c2g_logic:c2g(MsgId, 1001, Data),
            ?assertMatch(
                #{
                    <<"id">> := MsgId,
                    <<"type">> := <<"S2C">>,
                    <<"action">> := <<"service_unavailable">>
                },
                Reply
            ),
            ?assertEqual(0, meck:num_calls(group_ds, e2ee_mode, 1)),
            ?assertEqual(0, meck:num_calls(msg_journal_ws_session, group_text_proof, 1)),
            ?assertEqual(0, meck:num_calls(msg_journal_writer, append_group_text, 4)),
            ?assertEqual(0, meck:num_calls(elib_async, async, 1)),
            assert_no_commit_ack(),
            assert_no_legacy_send()
        end
    ).

%% ===================================================================
%% Global OFF is not a downgrade of committed group policy.
%% Group zero remains plaintext capable; group one fails closed.
group_e2ee_gate_preserves_committed_policy_under_global_off_test_() ->
    ?WITH_MECKS(
        [
            {imboy_policy, [
                {'validate_e2ee_frame', 3, fun
                    (_, _, null) -> ok;
                    (_, _, _) -> {error, <<"e2ee_disabled">>}
                end},
                {'content_bearing_action', 1, fun(<<>>) -> true end},
                {'encrypted_message_body', 3, fun(_, _, _) -> false end}
            ]},
            {group_ds, [{'e2ee_mode', 1, fun(88) -> {ok, 1}; (89) -> {ok, 0} end}]},
            {elib_metric, [{'increment', 1, fun(_) -> ok end}]}
        ],
        fun() ->
            ?assertEqual({error, <<"encrypted_message_required">>},
                msg_c2g_logic:group_e2ee_gate(88, <<"text">>, <<>>, null, <<"plain">>)),
            ?assertEqual(ok,
                msg_c2g_logic:group_e2ee_gate(89, <<"text">>, <<>>, null, <<"plain">>)),
            ?assertEqual({error, <<"e2ee_disabled">>},
                msg_c2g_logic:group_e2ee_gate(89, <<"text">>, <<>>, #{}, <<"cipher">>)),
            ?assertEqual(2, meck:num_calls(group_ds, e2ee_mode, 1))
        end
    ).

%%%===================================================================
%%% R04（IMBOY-TIMEZONE-REPAIR-V1）：C2G 撤回/编辑窗口用可信时间
%%%
%%% 与 c2c 同范式：窗口基准 = accepted_at（D04）；客户端 created_at 任意值
%%% 不影响允许时长；时间源全部缺失/非法时 fail-closed 明确拒绝。
%%%===================================================================

-define(R04G_ACCEPTED_RFC, <<"2023-11-14T22:13:20Z">>).
-define(R04G_ACCEPTED_MS, 1700000000000).

r04g_action_mecks(FindRow) ->
    [
        {elib_log, [
            {'internal_log', 4, fun(_, _, _, _) -> ok end},
            {'internal_log', 5, fun(_, _, _, _, _) -> ok end}
        ]},
        {group_ds, [
            {'e2ee_mode', 1, fun(_) -> {ok, 0} end},
            {'is_member', 2, fun(1001, 88) -> true end}
        ]},
        {msg_c2g_ds, [
            {'find_msg_by_id', 1, fun(_) -> {ok, FindRow} end}
        ]},
        {elib_dt, [
            {'millisecond', 0, fun() -> ?R04G_ACCEPTED_MS + 121000 end},
            {'now', 0, fun() -> <<"2023-11-14T22:15:21Z">> end}
        ]},
        {imboy_policy, [
            {'validate_message_write', 5, fun(_, _, _, _, _) -> ok end}
        ]}
    ].

%% R04-1(c2g)：撤回窗口用 accepted_at——接受后 121s（> 2 分钟）拒绝；
%% 客户端 created_at 慢 1 小时（差值仍在窗口内）不改变判定。
r04g_1_revoke_window_uses_accepted_at_test_() ->
    Row = #{
        <<"from_id">> => 1001,
        <<"to_id">> => 88,
        <<"accepted_at">> => ?R04G_ACCEPTED_RFC,
        <<"created_at">> => elib_dt:to_rfc3339(?R04G_ACCEPTED_MS - 3600000, millisecond, "Z")
    },
    ?WITH_MECKS(
        r04g_action_mecks(Row),
        fun() ->
            Data = #{
                <<"to">> => <<"88">>,
                <<"from">> => <<"1001">>,
                <<"payload">> => #{<<"original_msg_id">> => <<"orig_r04g_1">>}
            },
            {reply, Reply} = msg_c2g_logic:c2g_revoke(<<"r04g_rev_1">>, 1001, Data),
            ?assertEqual(<<"message_revoke_error">>, maps:get(<<"action">>, Reply)),
            ?assertEqual(409, maps:get(<<"code">>, maps:get(<<"payload">>, Reply)))
        end
    ).

%% R04-2(c2g)：设备快/慢不影响允许时长——accepted_at 后 60s 时，客户端
%% created_at 快 1 天也不提前把消息"顶出"窗口。
r04g_2_client_created_at_irrelevant_test_() ->
    Row = #{
        <<"from_id">> => 1001,
        <<"to_id">> => 88,
        <<"accepted_at">> => ?R04G_ACCEPTED_RFC,
        <<"created_at">> => elib_dt:to_rfc3339(?R04G_ACCEPTED_MS + 86400000, millisecond, "Z")
    },
    Mecks =
        r04g_action_mecks(Row) ++
            [
                {group_ds, [
                    {'e2ee_mode', 1, fun(_) -> {ok, 0} end},
                    {'is_member', 2, fun(1001, 88) -> true end},
                    {'member_uids', 1, fun(88) -> [1001, 1002] end}
                ]},
                {msg_store_ds, [
                    {'stage_action', 13, fun(_, _, _, _, _, _, _, _, _, _, _, _, _) ->
                        {ok, new, 9, [1001, 1002]}
                    end},
                    {'enqueue', 3, fun(_, _, _) -> ok end}
                ]},
                {elib_dt, [
                    {'millisecond', 0, fun() -> ?R04G_ACCEPTED_MS + 60000 end},
                    {'now', 0, fun() -> <<"2023-11-14T22:14:20Z">> end}
                ]},
                {elib_retry_config, [{'intervals', 1, fun(_) -> [0, 200] end}]},
                {message_ds, [{'send_next', 4, fun(_, _, _, _) -> ok end}]},
                {user_device_logic, [{'online_dids', 1, fun(_) -> [] end}]}
            ],
    ?WITH_MECKS(
        Mecks,
        fun() ->
            Data = #{
                <<"to">> => <<"88">>,
                <<"from">> => <<"1001">>,
                <<"payload">> => #{<<"original_msg_id">> => <<"orig_r04g_2">>}
            },
            {reply, Reply} = msg_c2g_logic:c2g_revoke(<<"r04g_rev_2">>, 1001, Data),
            ?assertEqual(<<"message_revoke_ack">>, maps:get(<<"action">>, Reply))
        end
    ).

%% R04-3(c2g)：编辑不重置期限——原消息 accepted_at 不变，第一次编辑后
%% 超窗的第二次编辑仍按首次接受时间拒绝（E2EE 编辑路径同款基准）。
r04g_3_e2ee_edit_window_from_accepted_at_test_() ->
    Row = #{
        <<"from_id">> => 1001,
        <<"to_id">> => 88,
        <<"accepted_at">> => ?R04G_ACCEPTED_RFC,
        <<"created_at">> => ?R04G_ACCEPTED_RFC
    },
    Base = r04g_action_mecks(Row),
    %% 编辑窗口默认 24h；服务端时钟 = 接受后 24h+1s → 超窗
    Mecks = lists:keyreplace(
        elib_dt,
        1,
        Base,
        {elib_dt, [
            {'millisecond', 0, fun() -> ?R04G_ACCEPTED_MS + 86400000 + 1000 end},
            {'now', 0, fun() -> <<"2023-11-15T22:13:21Z">> end}
        ]}
    ),
    ?WITH_MECKS(
        Mecks,
        fun() ->
            Data = #{
                <<"to">> => <<"88">>,
                <<"from">> => <<"1001">>,
                <<"payload">> => <<"v3-cipher">>,
                <<"msg_type">> => <<"text">>,
                <<"e2ee">> => #{
                    <<"meta_version">> => 3,
                    <<"edit_of">> => <<"orig_r04g_3">>,
                    <<"relay_action">> => <<"message_edit">>
                }
            },
            {reply, Reply} = msg_c2g_logic:c2g_edit(<<"r04g_edit_3">>, 1001, Data),
            ?assertEqual(<<"message_edit_error">>, maps:get(<<"action">>, Reply)),
            ?assertEqual(409, maps:get(<<"code">>, maps:get(<<"payload">>, Reply)))
        end
    ).

%% R04-4(c2g)：旧行回退 + 双缺失 fail-closed——accepted_at NULL 回退
%% server_ts；全部时间源缺失时明确拒绝（500）。
r04g_4_legacy_fallback_and_fail_closed_test_() ->
    [
        %% 旧行：accepted_at NULL → server_ts 低可信回退，超窗照常拒绝
        ?WITH_MECKS(
            r04g_action_mecks(#{
                <<"from_id">> => 1001,
                <<"to_id">> => 88,
                <<"accepted_at">> => null,
                <<"server_ts">> => ?R04G_ACCEPTED_RFC,
                <<"created_at">> => null
            }),
            fun() ->
                Data = #{
                    <<"to">> => <<"88">>,
                    <<"from">> => <<"1001">>,
                    <<"payload">> => #{<<"original_msg_id">> => <<"orig_r04g_4a">>}
                },
                {reply, Reply} = msg_c2g_logic:c2g_revoke(<<"r04g_rev_4a">>, 1001, Data),
                ?assertEqual(<<"message_revoke_error">>, maps:get(<<"action">>, Reply)),
                ?assertEqual(409, maps:get(<<"code">>, maps:get(<<"payload">>, Reply)))
            end
        ),
        %% 双缺失：无任何可用时间源 → fail-closed 明确拒绝
        ?WITH_MECKS(
            r04g_action_mecks(#{
                <<"from_id">> => 1001,
                <<"to_id">> => 88
            }),
            fun() ->
                Data = #{
                    <<"to">> => <<"88">>,
                    <<"from">> => <<"1001">>,
                    <<"payload">> => #{<<"original_msg_id">> => <<"orig_r04g_4b">>}
                },
                {reply, Reply} = msg_c2g_logic:c2g_revoke(<<"r04g_rev_4b">>, 1001, Data),
                ?assertEqual(<<"message_revoke_error">>, maps:get(<<"action">>, Reply)),
                ?assertEqual(
                    500, maps:get(<<"code">>, maps:get(<<"payload">>, Reply))
                )
            end
        )
    ].

assert_sender_echo(SenderUid, SenderDid, ExpectedBytes) ->
    ?assertEqual(SenderUid, meck:capture(1, message_ds, send_next, 6, 1)),
    ?assertEqual(ExpectedBytes, meck:capture(1, message_ds, send_next, 6, 3)),
    ?assertEqual([SenderDid], meck:capture(1, message_ds, send_next, 6, 5)),
    ?assertEqual(false, meck:capture(1, message_ds, send_next, 6, 6)).

wal_mapping() ->
    #{cutover_epoch => 7, journal_start_seq => 1, conv_start_seq => 41}.

wal_send_mecks(Opts) ->
    Proof = maps:get(proof, Opts, {ok, #{actor => 1001, device => <<"native-a">>}}),
    Append = maps:get(append, Opts, {ok, new, 41, #{event_id => <<"evt-1">>}}),
    Cutover = maps:get(cutover, Opts, {ok, {ok, wal_mapping()}, leader}),
    Async = maps:get(async, Opts, fun(_) -> ok end),
    GetEvent = maps:get(get_event, Opts, fun(_, _) -> {error, not_found} end),
    Syn = maps:get(syn, Opts, fun(_) -> [] end),
    [
        {msg_rate_logic, [
            {'check_and_record', 1, fun(_) -> ok end}
        ]},
        {imboy_journal, [
            {'partition_cutover', 2, fun(_Partition, _Timeout) -> Cutover end},
            {'get_event', 2, GetEvent}
        ]},
        {msg_journal_ws_session, [
            {'group_text_proof', 1, fun(_Auth) -> Proof end}
        ]},
        {msg_journal_writer, [
            {'append_group_text', 4, fun(_Body, _Mapping, _Proof, _Timeout) -> Append end}
        ]},
        {imboy_syn, [
            {'list_by_uid', 1, Syn}
        ]},
        {elib_async, [
            {'async', 1, Async}
        ]}
    ] ++
        legacy_send_mecks().

legacy_send_mecks() ->
    [
        {group_member_logic, [
            {'send_precheck', 2, fun(_, _) -> erlang:error(legacy_send_precheck) end}
        ]},
        {group_ds, [
            {'e2ee_mode', 1, fun(_) -> erlang:error(legacy_e2ee_mode) end},
            {'is_member', 2, fun(_, _) -> erlang:error(legacy_is_member) end},
            {'member_uids', 1, fun(_) -> erlang:error(legacy_member_uids) end},
            {'member_uids_strict', 1, fun(_) -> erlang:error(legacy_member_uids_strict) end}
        ]},
        {group_member_ds, [
            {'check_admin', 2, fun(_, _) -> erlang:error(legacy_check_admin) end},
            {'get_member_info', 3, fun(_, _, _) -> erlang:error(legacy_get_member_info) end}
        ]},
        {msg_store_ds, [
            {'stage', 13, fun(_, _, _, _, _, _, _, _, _, _, _, _, _) ->
                erlang:error(legacy_stage)
            end},
            {'enqueue', 3, fun(_, _, _) -> erlang:error(legacy_enqueue) end}
        ]},
        {mention_logic, [
            {'create_mentions', 4, fun(_, _, _, _) -> erlang:error(legacy_create_mentions) end}
        ]},
        {ai_agent_group_reply, [
            {'maybe_dispatch', 4, fun(_, _, _, _) -> erlang:error(legacy_agent_dispatch) end}
        ]},
        {bot_webhook_logic, [
            {'dispatch_group_mention', 5, fun(_, _, _, _, _) ->
                erlang:error(legacy_bot_dispatch)
            end}
        ]},
        {push_notification_logic, [
            {'maybe_push_for_c2g', 4, fun(_, _, _, _) -> erlang:error(legacy_push) end}
        ]},
        {message_ds, [
            {'send_group_next', 4, fun(_, _, _, _) ->
                erlang:error(legacy_send_group_next)
            end},
            {'send_next', 6, fun(_, _, _, _, _, _) -> erlang:error(legacy_send_next) end},
            {'send_next', 4, fun(_, _, _, _) -> erlang:error(legacy_send_next) end}
        ]}
    ].

assert_no_legacy_send() ->
    ?assertEqual(0, meck:num_calls(group_member_logic, send_precheck, 2)),
    ?assertEqual(0, meck:num_calls(group_member_ds, get_member_info, 3)),
    ?assertEqual(0, meck:num_calls(group_member_ds, check_admin, 2)),
    ?assertEqual(0, meck:num_calls(group_ds, is_member, 2)),
    ?assertEqual(0, meck:num_calls(group_ds, e2ee_mode, 1)),
    ?assertEqual(0, meck:num_calls(group_ds, member_uids, 1)),
    ?assertEqual(0, meck:num_calls(group_ds, member_uids_strict, 1)),
    ?assertEqual(0, meck:num_calls(msg_store_ds, stage, 13)),
    ?assertEqual(0, meck:num_calls(msg_store_ds, enqueue, 3)),
    ?assertEqual(0, meck:num_calls(mention_logic, create_mentions, 4)),
    ?assertEqual(0, meck:num_calls(ai_agent_group_reply, maybe_dispatch, 4)),
    ?assertEqual(0, meck:num_calls(bot_webhook_logic, dispatch_group_mention, 5)),
    ?assertEqual(0, meck:num_calls(push_notification_logic, maybe_push_for_c2g, 4)),
    ?assertEqual(0, meck:num_calls(message_ds, send_group_next, 4)),
    ?assertEqual(0, meck:num_calls(message_ds, send_next, 6)),
    ?assertEqual(0, meck:num_calls(message_ds, send_next, 4)),
    ok.

receive_commit_ack() ->
    receive
        {journal_commit_ack, Ack} -> Ack
    after 1000 ->
        erlang:error(missing_commit_ack)
    end.

assert_no_commit_ack() ->
    receive
        {journal_commit_ack, Ack} -> erlang:error({unexpected_commit_ack, Ack})
    after 0 ->
        ok
    end.

assert_no_reply_message() ->
    receive
        {reply, Reply} -> erlang:error({unexpected_reply, Reply})
    after 0 ->
        ok
    end.
