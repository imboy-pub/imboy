-module(msg_journal_s2c_notice_projection_tests).

-include_lib("eunit/include/eunit.hrl").

projects_ra_recipient_and_receipt_identity_test() ->
    pure_mock_fixture:run(fun() ->
        Id = <<"s2cnotice:fixture">>,
        Partition = <<"s2cnotice:01">>,
        Action = <<"channel_admin_added">>,
        Payload = #{<<"channel_id">> => 12},
        Encoded = json:encode(#{
            <<"from_id">> => 8, <<"action">> => Action, <<"payload">> => Payload
        }),
        Event = #{
            event_id => Id,
            partition_key => Partition,
            partition_seq => 1,
            event_type => <<"delivery.recipient.v1">>,
            schema_version => 1,
            payload => iolist_to_binary(Encoded)
        },
        MsgId = msg_journal_s2c_notice:projection_id(Id, 7),
        Connection = self(),
        pure_mock_fixture:with_mocks(
            [
                {imboy_journal, [
                    {verify_recipient, 2, fun(Input, _) ->
                        ?assertEqual(Event, Input),
                        {ok, {ok, {<<"tenant">>, 7}}, leader}
                    end}
                ]},
                {msg_s2c_repo, [
                    {insert_journal_notice_tx, 6, fun(Conn, Key, From, To, Kind, Body) ->
                        ?assertEqual(
                            {Connection, MsgId, 8, 7, Action, Payload},
                            {Conn, Key, From, To, Kind, Body}
                        ),
                        ok
                    end}
                ]}
            ],
            fun() ->
                ok = msg_journal_s2c_notice_projection:project(Connection, Partition, 1, Event),
                ?assertEqual(1, meck:num_calls(msg_s2c_repo, insert_journal_notice_tx, 6))
            end
        )
    end).

staging_retry_keeps_source_occurrence_test() ->
    with_notice_tenant(fun() ->
        assert_staging_retry(<<"channel_admin_added">>, #{<<"channel_id">> => 12})
    end).

group_notice_staging_retry_keeps_generation_test() ->
    Action = <<"group_notice_published">>,
    Payload = #{<<"gid">> => 12, <<"notice_member_generation">> => 3},
    ?assertNot(msg_journal_s2c_notice:uses_wal(Action, #{<<"gid">> => 12})),
    ?assert(msg_journal_s2c_notice:uses_wal(Action, jsone:encode(jsone:encode(Payload)))),
    with_notice_tenant(fun() -> assert_staging_retry(Action, Payload) end).

with_notice_tenant(Fun) ->
    pure_mock_fixture:run(fun() ->
        Key = journal_lease_tenant,
        Previous = application:get_env(imboy, Key),
        ok = application:set_env(imboy, Key, {dedicated, <<"tenant">>}),
        try
            Fun()
        after
            case Previous of
                undefined -> application:unset_env(imboy, Key);
                {ok, Value} -> application:set_env(imboy, Key, Value)
            end
        end
    end).

assert_staging_retry(Action, Payload) ->
    Source = <<"staging-42">>,
    Row = #{
        <<"msg_id">> => Source,
        <<"to_id">> => 7,
        <<"from_id">> => 8,
        <<"action">> => Action,
        <<"payload">> => jsone:encode(jsone:encode(Payload))
    },
    pure_mock_fixture:with_mocks(
        [
            {imboy_journal, [
                {append_recipient, 5, fun(<<"tenant">>, 7, Actual, Encoded, _) ->
                    ?assertEqual(Source, Actual),
                    ?assertEqual(
                        #{<<"from_id">> => 8, <<"action">> => Action, <<"payload">> => Payload},
                        json:decode(Encoded)
                    ),
                    case meck:num_calls(imboy_journal, append_recipient, 5) of
                        0 -> {error, timeout};
                        _ -> {ok, {ok, duplicate, <<"wal-id">>, <<"partition">>, 1}, leader}
                    end
                end}
            ]}
        ],
        fun() ->
            ?assertEqual({error, timeout}, msg_journal_s2c_notice:append_staged(Row)),
            ?assertEqual({ok, <<"wal-id">>}, msg_journal_s2c_notice:append_staged(Row))
        end
    ).

moment_visibility_preserves_storage_failure_test() ->
    pure_mock_fixture:run(fun() ->
        pure_mock_fixture:with_mocks(
            [
                {elib_pg, [
                    {query, 2, fun(Sql, [100, 8, Viewer]) ->
                        ?assertNotEqual(nomatch, binary:match(Sql, <<"p.status=1">>)),
                        ?assertNotEqual(nomatch, binary:match(Sql, <<"public.user_denylist">>)),
                        case Viewer of
                            7 -> {ok, [#{<<"visible">> => false}]};
                            9 -> {error, timeout}
                        end
                    end}
                ]}
            ],
            fun() ->
                Payload = #{<<"moment_id">> => 100, <<"author_uid">> => 8},
                ?assertEqual(
                    {ok, false},
                    msg_journal_s2c_notice:delivery_allowed(<<"moment_at">>, Payload, 7)
                ),
                ?assertEqual(
                    {error, timeout},
                    msg_journal_s2c_notice:delivery_allowed(<<"moment_at">>, Payload, 9)
                )
            end
        )
    end).

due_notice_hint_completes_only_after_routing_test() ->
    with_notice_tenant(fun() ->
        pure_mock_fixture:with_mocks(
            [
                {imboy_journal, [
                    {due_recipient_hints, 2, fun(64, _) ->
                        {ok, {ok, [{1000, <<"notice">>, <<"tenant">>, 7}]}, leader}
                    end},
                    {complete_recipient_hint, 3, fun(1000, <<"notice">>, _) -> {ok, ok, leader} end}
                ]},
                {imboy_syn, [
                    {notify_offline_pull, 2, fun(7, notify_wal_offline_pull) ->
                        {error, registry_unavailable}
                    end}
                ]}
            ],
            fun() ->
                ?assertEqual(
                    {error, registry_unavailable}, msg_journal_s2c_notice:wake_due_recipients()
                ),
                ?assertEqual(0, meck:num_calls(imboy_journal, complete_recipient_hint, 3)),
                meck:expect(imboy_syn, notify_offline_pull, fun(7, notify_wal_offline_pull) ->
                    ok
                end),
                ?assertEqual(ok, msg_journal_s2c_notice:wake_due_recipients()),
                ?assertEqual(1, meck:num_calls(imboy_journal, complete_recipient_hint, 3))
            end
        )
    end).

%% 定时提醒（append_recipient_at，Due != 0）在 WAL 中是"预定 recipient"hint：
%% collector 给出裸整数 Recipient。到期唤醒必须走 WAL-committed 通知（150ms
%% 批量、wal_committed=true），而不是退回 1-arg notify_offline_pull 的 35s
%% 背压重试定时器（到期 ~35s 才通知，停库窗内还会被租约校验静默吞掉）。
scheduled_reminder_hint_uses_wal_committed_notice_test() ->
    with_notice_tenant(fun() ->
        pure_mock_fixture:with_mocks(
            [
                {imboy_journal, [
                    {due_recipient_hints, 2, fun(64, _) ->
                        {ok, {ok, [{1000, <<"remind">>, <<"tenant">>, 7}]}, leader}
                    end},
                    {complete_recipient_hint, 3, fun(1000, <<"remind">>, _) -> {ok, ok, leader} end}
                ]},
                {imboy_syn, [{notify_offline_pull, 2, fun(7, notify_wal_offline_pull) -> ok end}]}
            ],
            fun() ->
                ?assertEqual(ok, msg_journal_s2c_notice:wake_due_recipients()),
                ?assertEqual(
                    1,
                    meck:num_calls(
                        imboy_syn, notify_offline_pull, [7, notify_wal_offline_pull]
                    )
                ),
                ?assertEqual(0, meck:num_calls(imboy_syn, notify_offline_pull, 1)),
                ?assertEqual(1, meck:num_calls(imboy_journal, complete_recipient_hint, 3))
            end
        )
    end).

reminder_hold_recovery_waits_for_pg_outcome_test() ->
    with_notice_tenant(fun() ->
        Source = <<"schedule-remind:99">>,
        Token = <<"mutation">>,
        pure_mock_fixture:with_mocks(
            [
                {imboy_journal, [
                    {scheduled_recipient_holds, 4, fun(<<"tenant">>, <<>>, 64, _) ->
                        {ok, {ok, [{<<"event">>, {7, Source, Token, 1000}}], <<"event">>}, leader}
                    end},
                    {scheduled_recipient_mutation, 6, fun(
                        <<"tenant">>, 7, Actual, cancel, ActualToken, _
                    ) ->
                        ?assertEqual(Source, Actual),
                        ?assertEqual(Token, ActualToken),
                        {ok, ok, leader}
                    end}
                ]},
                {group_schedule_ds, [
                    {resolve_reminder_hold, 3, fun(99, 7, _) -> {error, pg_down} end}
                ]}
            ],
            fun() ->
                ?assertEqual({error, pg_down}, msg_journal_s2c_notice:recover_reminder_holds()),
                ?assertEqual(0, meck:num_calls(imboy_journal, scheduled_recipient_mutation, 6)),
                meck:expect(group_schedule_ds, resolve_reminder_hold, fun(99, 7, Resolve) ->
                    {written, Resolve(cancel)}
                end),
                ?assertEqual(ok, msg_journal_s2c_notice:recover_reminder_holds()),
                ?assertEqual(1, meck:num_calls(imboy_journal, scheduled_recipient_mutation, 6))
            end
        )
    end).

schedule_mutation_holds_registered_occurrences_test() ->
    with_notice_tenant(fun() ->
        Rows = [
            #{<<"id">> => 10, <<"user_id">> => 7, <<"journal_registered_at">> => null},
            #{<<"id">> => 11, <<"user_id">> => 8, <<"journal_registered_at">> => <<"registered">>}
        ],
        pure_mock_fixture:with_mocks(
            [
                {imboy_journal, [
                    {scheduled_recipient_mutation, 6, fun(
                        <<"tenant">>, User, Source, hold, Token, Timeout
                    ) ->
                        ?assertEqual(16, byte_size(Token)),
                        ?assert(Timeout > 0),
                        ?assert(
                            lists:member({User, Source}, [
                                {7, <<"schedule-remind:10">>}, {8, <<"schedule-remind:11">>}
                            ])
                        ),
                        {ok, {error, scheduled_recipient_not_found}, leader}
                    end}
                ]}
            ],
            fun() ->
                ?assertEqual(
                    {error, scheduled_recipient_not_found},
                    msg_journal_s2c_notice:hold_schedule_reminders(Rows)
                ),
                ?assertEqual(2, meck:num_calls(imboy_journal, scheduled_recipient_mutation, 6))
            end
        )
    end).

scheduled_registration_uses_same_identity_on_retry_test() ->
    with_notice_tenant(fun() ->
        pure_mock_fixture:with_mocks(
            [
                {group_schedule_ds, [
                    {list_unregistered_reminders, 0, fun() ->
                        {ok, [#{<<"id">> => 99, <<"user_id">> => 7}]}
                    end},
                    {register_reminder, 3, fun(99, 7, Append) ->
                        case
                            Append(<<"schedule-remind:99">>, #{schedule_id => <<"schedule">>}, 4000)
                        of
                            ok -> {written, registered};
                            Error -> Error
                        end
                    end}
                ]},
                {imboy_journal, [
                    {append_recipient_at, 6, fun(
                        <<"tenant">>,
                        7,
                        <<"schedule-remind:99">>,
                        Body,
                        4000,
                        Timeout
                    ) ->
                        ?assert(Timeout > 0),
                        ?assertMatch(#{<<"action">> := <<"schedule_remind">>}, json:decode(Body)),
                        case meck:num_calls(imboy_journal, append_recipient_at, 6) of
                            0 -> {error, timeout};
                            _ -> {ok, {ok, duplicate, <<"wal">>, <<"partition">>, 1}, leader}
                        end
                    end}
                ]}
            ],
            fun() ->
                ?assertEqual(
                    {error, timeout}, msg_journal_s2c_notice:register_scheduled_reminders()
                ),
                ?assertEqual(ok, msg_journal_s2c_notice:register_scheduled_reminders())
            end
        )
    end).

personal_group_notice_outage_refresh_is_scoped_test() ->
    pure_mock_fixture:run(fun() ->
        Action = <<"group_notice_published">>,
        Payload = #{
            <<"gid">> => 12,
            <<"notice_member_generation">> => 1,
            <<"notice_personal_epoch">> => 3,
            <<"notice_id">> => 44,
            <<"publisher_id">> => 8,
            <<"body">> => <<"announcement">>,
            <<"title">> => <<"title">>
        },
        pure_mock_fixture:with_mocks(
            [
                {group_history_access_repo, [
                    {authorize_strict, 2, fun(_, 12) ->
                        {error, {storage_unavailable, disconnected}}
                    end}
                ]},
                {msg_journal_c2g_cutover_repo, [
                    {current_member, 3, fun
                        (12, 7, 3) -> ok;
                        (12, 9, 3) -> {error, denied}
                    end}
                ]}
            ],
            fun() ->
                {ok, Refresh} = msg_journal_s2c_notice:delivery_payload(Action, Payload, 7),
                ?assertNot(maps:is_key(<<"body">>, Refresh)),
                ?assertNot(maps:is_key(<<"title">>, Refresh)),
                ?assertEqual(44, maps:get(<<"notice_id">>, Refresh)),
                ?assertEqual(
                    {ok, false}, msg_journal_s2c_notice:delivery_payload(Action, Payload, 9)
                ),
                ?assertMatch(
                    {error, {storage_unavailable, _}},
                    msg_journal_s2c_notice:delivery_payload(
                        Action,
                        maps:remove(<<"notice_personal_epoch">>, Payload),
                        7
                    )
                ),
                Frame = #{
                    <<"type">> => <<"S2C">>,
                    <<"action">> => Action,
                    <<"id">> => <<"s2cnotice:fixture">>,
                    <<"to">> => <<"7">>,
                    <<"payload">> => Refresh
                },
                ?assertEqual(
                    {ok, true}, micro_community_access_ds:delivery_allowed_strict(7, Frame)
                ),
                ?assertEqual(
                    {ok, false}, micro_community_access_ds:delivery_allowed_strict(9, Frame)
                )
            end
        )
    end).

mutation_hint_waits_for_both_accounts_test() ->
    with_notice_tenant(fun() ->
        pure_mock_fixture:with_mocks(
            [
                {imboy_journal, [
                    {due_recipient_hints, 2, fun(64, _) ->
                        {ok, {ok, [{1000, <<"mutation">>, <<"tenant">>, {c2c_mutation, 7, 8}}]},
                            leader}
                    end},
                    {complete_recipient_hint, 3, fun(1000, <<"mutation">>, _) ->
                        {ok, ok, leader}
                    end}
                ]},
                {imboy_syn, [
                    {notify_offline_pull, 2, fun
                        (7, notify_wal_offline_pull) -> ok;
                        (8, notify_wal_offline_pull) -> {error, registry_unavailable}
                    end}
                ]}
            ],
            fun() ->
                ?assertEqual(
                    {error, registry_unavailable}, msg_journal_s2c_notice:wake_due_recipients()
                ),
                ?assertEqual(0, meck:num_calls(imboy_journal, complete_recipient_hint, 3)),
                meck:expect(imboy_syn, notify_offline_pull, fun(_, notify_wal_offline_pull) ->
                    ok
                end),
                ?assertEqual(ok, msg_journal_s2c_notice:wake_due_recipients()),
                ?assertEqual(1, meck:num_calls(imboy_journal, complete_recipient_hint, 3)),
                ?assertEqual(4, meck:num_calls(imboy_syn, notify_offline_pull, 2))
            end
        )
    end).

terminal_control_projection_stages_only_historical_notices_test() ->
    with_notice_tenant(fun() ->
        {ok, #{partition_key := Partition} = Event} =
            imboy_journal_group_auth:dissolve_event(<<"tenant">>, 12, 3, 7),
        pure_mock_fixture:with_mocks(
            [
                {elib_pg, [
                    {execute_count, 3, fun(_, _, _) -> {ok, 1} end},
                    {query, 3, fun(_, _, [12]) -> {ok, [#{<<"user_id">> => 7}]} end},
                    {after_commit, 3, fun(_, _, _) -> ok end}
                ]},
                {group_member_ds, [
                    {close_group_history_generations, 3, fun(_, 12, <<"dissolve">>) -> ok end}
                ]},
                {resource_create_receipt_repo, [
                    {mark_deleted_by_resource_tx, 3, fun(_, _, 12) -> ok end}
                ]},
                {msg_journal_c2g_cutover_repo, [
                    {active_member_sql, 2, fun(_, _) -> <<"true">> end}
                ]},
                {msg_s2c_ds, [{send_tx, 6, fun(_, 7, [7], <<"group_dissolve">>, _, _) -> ok end}]}
            ],
            fun() ->
                ?assertEqual(
                    ok, msg_journal_c2g_control_projection:project(self(), Partition, 1, Event)
                ),
                ?assertEqual(1, meck:num_calls(elib_pg, query, 3)),
                ?assertEqual(1, meck:num_calls(msg_s2c_ds, send_tx, 6)),
                ?assertEqual(
                    ok,
                    msg_journal_c2g_control_projection:project(
                        self(), Partition, 1, Event#{schema_version := 2}
                    )
                ),
                ?assertEqual(1, meck:num_calls(elib_pg, query, 3)),
                ?assertEqual(1, meck:num_calls(msg_s2c_ds, send_tx, 6))
            end
        )
    end).

member_leave_control_projection_keeps_historical_notification_test() ->
    with_notice_tenant(fun() ->
        {ok, #{partition_key := Partition} = Event} =
            imboy_journal_group_auth:leave_event(12, 3, 1, #{actor => 7}),
        pure_mock_fixture:with_mocks(
            [
                {elib_pg, [
                    {execute, 3, fun(_, _, [12, 3, 7, 2, 1]) -> {ok, 1} end},
                    {query, 3, fun(_, _, [12]) -> {ok, [#{<<"updated">> => true}]} end}
                ]},
                {group_event_handler, [{stage_journal_leave_tx, 5, fun(_, 12, 3, 7, 2) -> ok end}]}
            ],
            fun() ->
                ?assertEqual(
                    ok, msg_journal_c2g_control_projection:project(self(), Partition, 1, Event)
                ),
                ?assertEqual(
                    ok,
                    msg_journal_c2g_control_projection:project(
                        self(), Partition, 1, Event#{schema_version := 2}
                    )
                ),
                ?assertEqual(2, meck:num_calls(elib_pg, execute, 3)),
                ?assertEqual(1, meck:num_calls(group_event_handler, stage_journal_leave_tx, 5))
            end
        )
    end).

moment_comment_wal_replay_is_author_only_test() ->
    Action = <<"moment_comment">>,
    Payload = #{
        <<"moment_id">> => 9007199254740993,
        <<"comment_id">> => 14,
        <<"from_uid">> => 7,
        <<"author_uid">> => 8
    },
    ?assertEqual(
        {ok, #{
            <<"moment_id">> => <<"9007199254740993">>,
            <<"comment_id">> => <<"14">>,
            <<"from_uid">> => <<"7">>,
            <<"author_uid">> => <<"8">>
        }},
        msg_journal_s2c_notice:delivery_payload(Action, Payload, 8)
    ),
    ?assertEqual({ok, false}, msg_journal_s2c_notice:delivery_payload(Action, Payload, 7)),
    ?assertEqual({ok, false}, msg_journal_s2c_notice:delivery_payload(Action, Payload, 9)),
    Historical = maps:remove(<<"author_uid">>, Payload),
    ?assertNot(msg_journal_s2c_notice:uses_wal(Action, Historical)),
    ?assert(msg_journal_s2c_notice:uses_wal(Action, Payload)).

member_leave_replay_suppresses_superseded_generation_test() ->
    with_notice_tenant(fun() ->
        Action = <<"group_member_leave">>,
        Payload = #{
            <<"gid">> => 12, <<"leave_uid">> => 7, <<"leave_epoch">> => 3, <<"leave_version">> => 2
        },
        pure_mock_fixture:with_mocks(
            [
                {imboy_journal, [
                    {group_member_status, 5, fun(12, <<"tenant">>, 3, 7, _) ->
                        {ok, {ok, revoked, 2}, leader}
                    end}
                ]}
            ],
            fun() ->
                ?assertEqual(
                    {ok, Payload}, msg_journal_s2c_notice:delivery_payload(Action, Payload, 7)
                ),
                meck:expect(imboy_journal, group_member_status, fun(_, _, _, _, _) ->
                    {ok, {ok, active, 3}, leader}
                end),
                ?assertEqual(
                    {ok, false}, msg_journal_s2c_notice:delivery_payload(Action, Payload, 7)
                ),
                meck:expect(imboy_journal, group_member_status, fun(_, _, _, _, _) ->
                    {error, timeout}
                end),
                ?assertEqual(
                    {error, group_leave_authority_unavailable},
                    msg_journal_s2c_notice:delivery_payload(Action, Payload, 7)
                )
            end
        )
    end).

peer_leave_checks_original_recipient_online_and_offline_test() ->
    with_notice_tenant(fun() ->
        Id = <<"s2cnotice:peer-leave">>,
        Payload = #{
            <<"gid">> => 12, <<"leave_uid">> => 7, <<"leave_epoch">> => 3, <<"leave_version">> => 2
        },
        Body = #{
            <<"from_id">> => 7, <<"action">> => <<"group_member_leave">>, <<"payload">> => Payload
        },
        Notice = Body#{<<"to_id">> => 8},
        Auth = #{current_uid => 8, auth_did => <<"did">>},
        Page = fun() -> msg_journal_s2c_delete_offline:page(Auth, <<"wal:start">>, 64, false) end,
        pure_mock_fixture:with_mocks(peer_leave_mocks(Id, Body), fun() ->
            ?assertEqual(
                {error, invalid_group_leave_notice},
                msg_journal_s2c_notice:delivery_payload(<<"group_member_leave">>, Payload, 8)
            ),
            ok = msg_journal_s2c_notice:deliver(Id, Notice),
            {ok, #{
                <<"list">> := [#{<<"msg_id">> := Id, <<"payload">> := Payload}],
                <<"retry_required">> := false
            }} = Page(),
            meck:expect(imboy_journal, peer_leave_status, fun(_, _, _, _, _, _, _, _) ->
                {ok, {ok, false}, leader}
            end),
            ok = msg_journal_s2c_notice:deliver(Id, Notice),
            {ok, #{<<"list">> := [], <<"retry_required">> := false}} = Page(),
            meck:expect(imboy_journal, peer_leave_status, fun(_, _, _, _, _, _, _, _) ->
                {error, timeout}
            end),
            ?assertEqual(
                {error, group_leave_authority_unavailable},
                msg_journal_s2c_notice:deliver(Id, Notice)
            ),
            {ok, #{<<"list">> := [], <<"retry_required">> := true}} = Page(),
            ?assertEqual(1, meck:num_calls(message_ds, send_next, 4))
        end)
    end).

peer_leave_mocks(Id, Body) ->
    Ref = #{
        acknowledged => false,
        event_id => Id,
        partition_key => <<"s2cnotice:01">>,
        partition_seq => 1
    },
    Event = Ref#{payload => iolist_to_binary(json:encode(Body))},
    Proof = #{tenant => <<"tenant">>, actor => 8, device => <<"did">>},
    [
        {msg_journal_ws_session, [
            {proof, 1, fun(_) -> {ok, Proof} end},
            {same_authority, 2, fun(A, B) -> A =:= B end}
        ]},
        {imboy_journal, [
            {peer_leave_status, 8, fun(Key, <<"tenant">>, 8, 12, 3, 7, 2, _) when Key =:= Id ->
                {ok, {ok, 5}, leader}
            end},
            {s2c_replay_refs, 4, fun(_, 0, 64, _) -> {ok, {ok, [Ref], 1, false}, leader} end},
            {get_event, 2, fun(Key, _) when Key =:= Id -> {ok, {ok, Event}, leader} end},
            {verify_recipient, 2, fun(_, _) -> {ok, {ok, {<<"tenant">>, 8}}, leader} end},
            {check_session_lease, 2, fun(_, _) -> {ok, ok, leader} end}
        ]},
        {message_ds, [
            {assemble_msg, 8, fun(
                <<"S2C">>, <<"7">>, <<"8">>, Payload, Key, _, <<"group_member_leave">>, _
            ) when
                Key =:= Id
            ->
                #{<<"payload">> => Payload}
            end},
            {send_next, 4, fun(8, Key, _, _) when Key =:= Id -> ok end}
        ]}
    ].

rejoin_tenure_notice_requires_current_recipient_generation_test() ->
    with_notice_tenant(fun() ->
        Action = <<"group_member_tenure">>,
        Payload = #{
            <<"gid">> => <<"12">>,
            <<"user_id">> => <<"7">>,
            <<"journal_member_epoch">> => <<"3">>,
            <<"journal_member_version">> => <<"5">>
        },
        pure_mock_fixture:with_mocks(
            [
                {msg_journal_c2g_cutover_repo, [
                    {current_member, 4, fun
                        (12, 7, 3, 5) -> ok;
                        (12, 7, 3, 3) -> {error, denied}
                    end}
                ]}
            ],
            fun() ->
                ?assertEqual(
                    {ok, Payload}, msg_journal_s2c_notice:delivery_payload(Action, Payload, 7)
                ),
                ?assertEqual(
                    {ok, false},
                    msg_journal_s2c_notice:delivery_payload(
                        Action, Payload#{<<"journal_member_version">> := <<"3">>}, 7
                    )
                ),
                ?assertEqual(
                    {error, invalid_group_tenure_notice},
                    msg_journal_s2c_notice:delivery_payload(Action, Payload, 8)
                )
            end
        )
    end).

alias_notice_checks_both_member_generations_in_one_ra_read_test() ->
    with_notice_tenant(fun() ->
        Action = <<"group_member_alias">>,
        Payload = #{
            <<"gid">> => <<"12">>,
            <<"user_id">> => <<"7">>,
            <<"journal_member_epoch">> => <<"3">>,
            <<"journal_member_version">> => <<"5">>,
            <<"journal_subject_member_version">> => <<"3">>,
            <<"journal_control_seq">> => <<"44">>,
            <<"alias">> => <<"new name">>,
            <<"description">> => <<>>
        },
        pure_mock_fixture:with_mocks(
            [
                {imboy_journal, [
                    {check_group_alias_notice, 8, fun
                        (<<"tenant">>, 12, 3, 7, 3, 8, 5, _) -> {ok, {ok, true}, leader};
                        (<<"tenant">>, 12, 3, 7, 3, 8, 3, _) -> {ok, {ok, false}, leader};
                        (<<"tenant">>, 12, 3, 7, 3, 8, 1, _) -> {error, unavailable}
                    end}
                ]}
            ],
            fun() ->
                ?assertEqual(
                    {ok, Payload}, msg_journal_s2c_notice:delivery_payload(Action, Payload, 8)
                ),
                ?assertEqual(
                    {ok, false},
                    msg_journal_s2c_notice:delivery_payload(
                        Action, Payload#{<<"journal_member_version">> := <<"3">>}, 8
                    )
                ),
                ?assertEqual(
                    {error, group_alias_authority_unavailable},
                    msg_journal_s2c_notice:delivery_payload(
                        Action, Payload#{<<"journal_member_version">> := <<"1">>}, 8
                    )
                ),
                ?assertEqual(
                    {error, invalid_group_alias_notice},
                    msg_journal_s2c_notice:delivery_payload(
                        Action, Payload#{<<"journal_control_seq">> := <<"044">>}, 8
                    )
                ),
                ?assertNot(msg_journal_s2c_notice:uses_wal(Action))
            end
        )
    end).

mute_notice_checks_target_and_recipient_generation_test() ->
    with_notice_tenant(fun() ->
        Action = <<"group_member_mute">>,
        Payload = #{
            <<"gid">> => <<"12">>,
            <<"user_id">> => <<"7">>,
            <<"mute_until">> => 0,
            <<"journal_member_epoch">> => <<"3">>,
            <<"journal_member_version">> => <<"5">>,
            <<"journal_subject_member_version">> => <<"3">>,
            <<"journal_control_seq">> => <<"44">>
        },
        pure_mock_fixture:with_mocks(
            [
                {imboy_journal, [
                    {check_group_mute_notice, 8, fun
                        (<<"tenant">>, 12, 3, 7, 3, 8, 5, _) -> {ok, {ok, true}, leader};
                        (<<"tenant">>, 12, 3, 7, 3, 8, 4, _) -> {ok, {ok, false}, leader};
                        (<<"tenant">>, 12, 3, 7, 3, 8, 1, _) -> {error, unavailable}
                    end}
                ]}
            ],
            fun() ->
                ?assert(msg_journal_s2c_notice:owns_action(Action)),
                ?assertNot(msg_journal_s2c_notice:uses_wal(Action)),
                ?assertEqual(
                    {ok, Payload}, msg_journal_s2c_notice:delivery_payload(Action, Payload, 8)
                ),
                ?assertEqual(
                    {ok, false},
                    msg_journal_s2c_notice:delivery_payload(
                        Action, Payload#{<<"journal_member_version">> := <<"4">>}, 8
                    )
                ),
                ?assertEqual(
                    {error, group_mute_authority_unavailable},
                    msg_journal_s2c_notice:delivery_payload(
                        Action, Payload#{<<"journal_member_version">> := <<"1">>}, 8
                    )
                ),
                ?assertEqual(
                    {error, invalid_group_mute_notice},
                    msg_journal_s2c_notice:delivery_payload(
                        Action, Payload#{<<"mute_until">> := -1}, 8
                    )
                )
            end
        )
    end).

group_role_notice_checks_recipient_and_all_affected_members_test() ->
    with_notice_tenant(fun() ->
        Base = #{
            <<"gid">> => <<"12">>,
            <<"journal_member_epoch">> => <<"3">>,
            <<"journal_member_version">> => <<"5">>,
            <<"journal_subject_member_version">> => <<"3">>,
            <<"journal_control_seq">> => <<"44">>
        },
        Edit = Base#{<<"user_id">> => <<"7">>, <<"role">> => 5},
        Transfer = Base#{
            <<"from_owner_uid">> => <<"9">>,
            <<"to_owner_uid">> => <<"7">>,
            <<"journal_former_owner_version">> => <<"4">>,
            <<"former_owner_role">> => 1
        },
        pure_mock_fixture:with_mocks(
            [
                {imboy_journal, [
                    {check_group_role_notice, 5, fun
                        (<<"tenant">>, 12, 3, [{8, 5}, {7, 3}], _) ->
                            {ok, {ok, [true, true]}, leader};
                        (<<"tenant">>, 12, 3, [{8, 5}, {7, 3}, {9, 4}], _) ->
                            {ok, {ok, [true, true, true]}, leader};
                        (<<"tenant">>, 12, 3, [{8, 5}, {7, 3}, {9, 2}], _) ->
                            {ok, {ok, [true, true, false]}, leader};
                        (<<"tenant">>, 12, 3, [{8, 1}, {7, 3}], _) ->
                            {error, unavailable}
                    end}
                ]}
            ],
            fun() ->
                EditAction = <<"group_member_role">>,
                TransferAction = <<"group_transfer">>,
                ?assertEqual(
                    {ok, Edit}, msg_journal_s2c_notice:delivery_payload(EditAction, Edit, 8)
                ),
                ?assertEqual(
                    {ok, Transfer},
                    msg_journal_s2c_notice:delivery_payload(TransferAction, Transfer, 8)
                ),
                OwnershipOnly = Base#{<<"to_owner_uid">> => <<"7">>},
                ?assertEqual(
                    {ok, OwnershipOnly},
                    msg_journal_s2c_notice:delivery_payload(
                        TransferAction, Transfer#{<<"journal_former_owner_version">> := <<"2">>}, 8
                    )
                ),
                ?assertEqual(
                    {error, invalid_group_role_notice},
                    msg_journal_s2c_notice:delivery_payload(
                        EditAction, Edit#{<<"role">> := 4}, 8
                    )
                ),
                ?assertEqual(
                    {error, group_role_authority_unavailable},
                    msg_journal_s2c_notice:delivery_payload(
                        EditAction, Edit#{<<"journal_member_version">> := <<"1">>}, 8
                    )
                ),
                ?assertNot(msg_journal_s2c_notice:uses_wal(EditAction)),
                ?assertNot(msg_journal_s2c_notice:uses_wal(TransferAction))
            end
        )
    end).

recipient_hint_versions_use_wal_notification_test() ->
    with_notice_tenant(fun() ->
        pure_mock_fixture:with_mocks(
            [
                {imboy_journal, [
                    {due_recipient_hints, 2, fun(64, _) ->
                        {ok,
                            {ok, [
                                {1000, <<"terminal">>, <<"tenant">>, {group_terminal, 7}},
                                {1001, <<"ordinary">>, <<"tenant">>, {wal_recipient, 8}},
                                {1002, <<"enterprise-group">>, <<"tenant">>, {wal_group, [9, 10]}}
                            ]},
                            leader}
                    end},
                    {complete_recipient_hint, 3, fun
                        (1000, <<"terminal">>, _) -> {ok, ok, leader};
                        (1001, <<"ordinary">>, _) -> {ok, ok, leader};
                        (1002, <<"enterprise-group">>, _) -> {ok, ok, leader}
                    end}
                ]},
                {imboy_syn, [
                    {notify_offline_pull, 2, fun
                        (7, notify_wal_offline_pull) -> ok;
                        (8, notify_wal_offline_pull) -> ok;
                        (9, notify_wal_offline_pull) -> ok;
                        (10, notify_wal_offline_pull) -> ok
                    end}
                ]}
            ],
            fun() ->
                ?assertEqual(ok, msg_journal_s2c_notice:wake_due_recipients()),
                ?assertEqual(
                    1, meck:num_calls(imboy_syn, notify_offline_pull, [7, notify_wal_offline_pull])
                ),
                ?assertEqual(
                    1, meck:num_calls(imboy_syn, notify_offline_pull, [8, notify_wal_offline_pull])
                ),
                ?assertEqual(
                    1, meck:num_calls(imboy_syn, notify_offline_pull, [9, notify_wal_offline_pull])
                ),
                ?assertEqual(
                    1, meck:num_calls(imboy_syn, notify_offline_pull, [10, notify_wal_offline_pull])
                ),
                ?assertEqual(3, meck:num_calls(imboy_journal, complete_recipient_hint, 3))
            end
        )
    end).

due_notice_drains_multiple_pages_test() ->
    with_notice_tenant(fun() ->
        Hints = [
            {1000, integer_to_binary(I), <<"tenant">>, {wal_recipient, I}}
         || I <- lists:seq(1, 65)
        ],
        pure_mock_fixture:with_mocks(
            [
                {imboy_journal, [
                    {due_recipient_hints, 2, fun(_, _) -> error(unconfigured_page) end},
                    {complete_recipient_hint, 3, fun(_, _, _) -> {ok, ok, leader} end}
                ]},
                {imboy_syn, [{notify_offline_pull, 2, fun(_, notify_wal_offline_pull) -> ok end}]}
            ],
            fun() ->
                meck:expect(
                    imboy_journal,
                    due_recipient_hints,
                    [64, '_'],
                    meck:seq([
                        {ok, {ok, lists:sublist(Hints, 64)}, leader},
                        {ok, {ok, lists:nthtail(64, Hints)}, leader}
                    ])
                ),
                ?assertEqual(ok, msg_journal_s2c_notice:wake_due_recipients()),
                ?assertEqual(2, meck:num_calls(imboy_journal, due_recipient_hints, 2)),
                ?assertEqual(65, meck:num_calls(imboy_journal, complete_recipient_hint, 3)),
                ?assertEqual(
                    1, meck:num_calls(imboy_syn, notify_offline_pull, [65, notify_wal_offline_pull])
                )
            end
        )
    end).

due_notice_ra_timeout_is_retryable_test() ->
    with_notice_tenant(fun() ->
        pure_mock_fixture:with_mocks(
            [
                {imboy_journal, [
                    {due_recipient_hints, 2, fun(64, _) -> {timeout, peer} end},
                    {complete_recipient_hint, 3, fun(_, _, _) -> {timeout, peer} end}
                ]},
                {imboy_syn, [{notify_offline_pull, 2, fun(7, notify_wal_offline_pull) -> ok end}]}
            ],
            fun() ->
                ?assertEqual(
                    {error, recipient_hint_timeout}, msg_journal_s2c_notice:wake_due_recipients()
                ),
                meck:expect(imboy_journal, due_recipient_hints, fun(64, _) ->
                    {ok, {ok, [{1000, <<"notice">>, <<"tenant">>, 7}]}, leader}
                end),
                ?assertEqual(
                    {error, recipient_hint_timeout}, msg_journal_s2c_notice:wake_due_recipients()
                ),
                ?assertEqual(1, meck:num_calls(imboy_journal, complete_recipient_hint, 3))
            end
        )
    end).

parent_revocation_projects_exact_generation_without_self_leave_notice_test_() ->
    {timeout, 35, fun() ->
        pure_mock_fixture:run(
            fun parent_revocation_projects_exact_generation_without_self_leave_notice/0
        )
    end}.

parent_revocation_projects_exact_generation_without_self_leave_notice() ->
    {ok, #{partition_key := Partition} = Event} =
        imboy_journal_parent_auth:revocation_event(12, 3, 7, 5),
    pure_mock_fixture:with_mocks(
        [
            {elib_pg, [
                {execute, 3, fun(_, Sql, [12, 3, 7, 6, 19]) ->
                    ?assertNotEqual(
                        nomatch, binary:match(Sql, <<"msg_journal_c2g_member_revocation">>)
                    ),
                    {ok, 1}
                end},
                {query, 3, fun(_, Sql, [12]) ->
                    ?assertNotEqual(
                        nomatch, binary:match(Sql, <<"fn_msg_journal_c2g_refresh_member_count">>)
                    ),
                    {ok, [#{<<"updated">> => true}]}
                end}
            ]},
            {group_event_handler, [
                {stage_journal_leave_tx, 4, fun(_, _, _, _) ->
                    error(unexpected_self_leave_notice)
                end}
            ]}
        ],
        fun() ->
            ?assertEqual(
                ok, msg_journal_c2g_control_projection:project(self(), Partition, 19, Event)
            )
        end
    ).

group_notice_rejoin_parent_refresh_test() ->
    pure_mock_fixture:run(fun() ->
        Payload = #{
            <<"gid">> => 90,
            <<"notice_id">> => 4,
            <<"publisher_id">> => 8,
            <<"notice_member_generation">> => 2,
            <<"notice_ra_epoch">> => 1,
            <<"notice_ra_version">> => 3,
            <<"notice_ra_scope">> => <<"parent">>
        },
        Frame = #{
            <<"type">> => <<"S2C">>,
            <<"action">> => <<"group_notice_published">>,
            <<"id">> => <<"s2cnotice:test">>,
            <<"to">> => 7,
            <<"payload">> => Payload
        },
        pure_mock_fixture:with_mocks(
            [
                {msg_journal_c2g_cutover_repo, [{current_member, 4, fun(90, 7, 1, 3) -> ok end}]},
                {imboy_journal, [
                    {check_group_parent_authority, 5, fun(<<"tenant">>, 90, 1, 7, _) ->
                        {ok, {ok, 2, 3}, leader}
                    end},
                    {personal_group_scope_ready, 4, fun(<<"tenant">>, 90, 1, _) ->
                        {ok, {ok, true}, leader}
                    end}
                ]}
            ],
            fun() ->
                ok = application:set_env(imboy, journal_lease_tenant, {dedicated, <<"tenant">>}),
                ?assertEqual(
                    {ok, Payload},
                    msg_journal_s2c_notice:personal_notice_refresh(
                        Payload#{<<"body">> => <<"not replayed">>}, 7
                    )
                ),
                ?assertEqual(
                    {ok, true}, micro_community_access_ds:delivery_allowed_strict(7, Frame)
                ),
                ?assertEqual(
                    {ok, false}, micro_community_access_ds:delivery_allowed_strict(8, Frame)
                ),
                meck:expect(imboy_journal, check_group_parent_authority, fun(_, _, _, _, _) ->
                    {ok, {ok, 3, 5}, leader}
                end),
                ?assertMatch(
                    {error, {storage_unavailable, _}},
                    msg_journal_s2c_notice:personal_notice_refresh(Payload, 7)
                ),
                Personal = Payload#{<<"notice_ra_scope">> := <<"personal">>},
                ?assertEqual(
                    {ok, Personal}, msg_journal_s2c_notice:personal_notice_refresh(Personal, 7)
                ),
                meck:expect(msg_journal_c2g_cutover_repo, current_member, fun(_, _, _, _) ->
                    {error, denied}
                end),
                ?assertEqual(
                    {ok, false}, msg_journal_s2c_notice:personal_notice_refresh(Payload, 7)
                )
            end
        )
    end).
