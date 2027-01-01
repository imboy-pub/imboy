-module(msg_s2c_delete_fault_tests).
-include_lib("eunit/include/eunit.hrl").

unverified_record_has_no_effect_test_() ->
    pure_mock_fixture:isolated(fun unverified_record_has_no_effect/0).

unverified_record_has_no_effect() ->
    with_mocks([imboy_journal, elib_pg, msg_s2c_delete_repo], fun() ->
        meck:expect(elib_pg, abort, fun(R) -> throw(R) end),
        [
            begin
                meck:expect(imboy_journal, verify_s2c_delete, fun(_, _) -> Reply end),
                ?assertThrow(
                    {rollback, {unverified_s2c_delete, Reply}},
                    msg_s2c_delete_projection:project(conn, <<"test">>, <<"s2cdel:c2g:2">>, 1, #{})
                ),
                ?assertNot(meck:called(msg_s2c_delete_repo, source_ready_tx, '_'))
            end
         || Reply <- [{error, unverified_delete}, {timeout, leader}]
        ]
    end).

invalid_private_audience_has_no_effect_test_() ->
    pure_mock_fixture:isolated(fun invalid_private_audience_has_no_effect/0).

invalid_private_audience_has_no_effect() ->
    with_mocks([imboy_journal, elib_pg, msg_s2c_delete_repo], fun() ->
        meck:expect(elib_pg, abort, fun(R) -> throw(R) end),
        meck:expect(imboy_journal, verify_s2c_delete, fun(_, _) -> {ok, ok, leader} end),
        A = <<"C2G_DEL_FOR_ME">>,
        Id = imboy_journal_s2c_delete:event_id(<<"test">>, 1, A, 1, 2, <<"old">>),
        Payload = #{
            action => A,
            actor => 1,
            scope => 2,
            target => <<"old">>,
            source_partition => <<"c2g:2">>,
            source_seq => 3,
            source_epoch => 1,
            source_index => 17,
            tenant => <<"test">>,
            recipients => [3]
        },
        Event = #{
            event_type => <<"message.s2c.delete.v1">>,
            schema_version => 1,
            payload => term_to_binary(Payload),
            event_id => Id,
            producer_id => <<"1">>
        },
        ?assertThrow(
            {rollback, invalid_delete_recipients},
            msg_s2c_delete_projection:project(conn, <<"test">>, <<"s2cdel:c2g:2">>, 1, Event)
        ),
        ?assertNot(meck:called(msg_s2c_delete_repo, source_ready_tx, '_'))
    end).

invalid_everyone_audience_test_() ->
    [
        {Name, pure_mock_fixture:isolated(fun() ->
            invalid_everyone_audience(Action, Scope, Audience)
        end)}
     || {Name, Action, Scope, Audience} <- [
            {"direct missing actor", <<"C2C_DEL_EVERYONE">>, 4, [4]},
            {"direct wrong peer", <<"C2C_DEL_EVERYONE">>, 4, [1, 3]},
            {"direct unsorted", <<"C2C_DEL_EVERYONE">>, 4, [4, 1]},
            {"direct duplicate", <<"C2C_DEL_EVERYONE">>, 4, [1, 4, 4]},
            {"group missing actor", <<"C2G_DEL_EVERYONE">>, 2, [3, 4]},
            {"group invalid member", <<"C2G_DEL_EVERYONE">>, 2, [0, 1]},
            {"group unsorted", <<"C2G_DEL_EVERYONE">>, 2, [3, 1]},
            {"group duplicate", <<"C2G_DEL_EVERYONE">>, 2, [1, 3, 3]}
        ]
    ].

invalid_everyone_audience(Action, Scope, Audience) ->
    with_mocks([imboy_journal, elib_pg, msg_s2c_delete_repo], fun() ->
        meck:expect(elib_pg, abort, fun(R) -> throw(R) end),
        meck:expect(imboy_journal, verify_s2c_delete, fun(_, _) -> {ok, ok, leader} end),
        Source =
            case Action of
                <<"C2C_DEL_EVERYONE">> -> <<"c2c:1:4">>;
                _ -> <<"c2g:2">>
            end,
        Id = imboy_journal_s2c_delete:event_id(<<"test">>, 1, Action, 1, Scope, <<"old">>),
        Payload = #{
            action => Action,
            actor => 1,
            scope => Scope,
            target => <<"old">>,
            source_partition => Source,
            source_seq => 3,
            source_epoch => 1,
            source_index => 17,
            tenant => <<"test">>,
            recipients => Audience
        },
        Event = #{
            event_type => <<"message.s2c.delete.v1">>,
            schema_version => 1,
            payload => term_to_binary(Payload),
            event_id => Id,
            producer_id => <<"1">>
        },
        ?assertThrow(
            {rollback, invalid_delete_recipients},
            msg_s2c_delete_projection:project(
                conn, <<"test">>, <<"s2cdel:", Source/binary>>, 1, Event
            )
        ),
        ?assertNot(meck:called(msg_s2c_delete_repo, source_ready_tx, '_'))
    end).

actor_everyone_notice_needs_current_authority_test_() ->
    pure_mock_fixture:isolated(fun actor_everyone_notice_needs_current_authority/0).

actor_everyone_notice_needs_current_authority() ->
    with_mocks([imboy_journal, msg_s2c_delete_repo], fun() ->
        ActorNotice = (notice())#{<<"to">> => <<"1">>},
        meck:expect(
            imboy_journal,
            s2c_group_recipient_status,
            fun(2, <<"test">>, 1, 17, 1, _) -> {ok, {ok, true}, leader} end
        ),
        [
            begin
                meck:expect(msg_s2c_delete_repo, recipient_allowed, fun(2, 1) -> Result end),
                ?assertEqual(Result, delivered(1, ActorNotice))
            end
         || Result <- [{ok, true}, {ok, false}, {error, db_unavailable}]
        ],
        meck:reset(msg_s2c_delete_repo),
        meck:expect(
            imboy_journal,
            s2c_group_recipient_status,
            fun(2, <<"test">>, 1, 17, 1, _) -> {ok, {ok, false}, leader} end
        ),
        ?assertEqual({ok, false}, delivered(1, ActorNotice)),
        ?assertNot(meck:called(msg_s2c_delete_repo, recipient_allowed, '_'))
    end).

revoked_member_is_denied_test_() ->
    pure_mock_fixture:isolated(fun revoked_member_is_denied/0).

revoked_member_is_denied() ->
    with_mocks([imboy_journal, msg_s2c_delete_repo], fun() ->
        status({ok, {ok, false}, leader}),
        ?assertEqual({ok, false}, delivered(4, notice())),
        ?assertNot(meck:called(msg_s2c_delete_repo, recipient_allowed, '_'))
    end).

retained_member_needs_pg_acl_test_() ->
    pure_mock_fixture:isolated(fun retained_member_needs_pg_acl/0).

retained_member_needs_pg_acl() ->
    with_mocks([imboy_journal, msg_s2c_delete_repo], fun() ->
        status({ok, {ok, true}, leader}),
        [
            begin
                meck:expect(msg_s2c_delete_repo, recipient_allowed, fun(2, 4) -> Result end),
                ?assertEqual(Result, delivered(<<"4">>, notice()))
            end
         || Result <- [{ok, true}, {ok, false}, {error, db_unavailable}]
        ]
    end).

unavailable_authority_preserves_pending_device_test_() ->
    pure_mock_fixture:isolated(fun unavailable_authority_preserves_pending_device/0).

unavailable_authority_preserves_pending_device() ->
    with_mocks([imboy_journal], fun() ->
        status({timeout, leader}),
        ?assertMatch({error, {delete_recipient_authority, _}}, delivered(4, notice()))
    end).

offline_storage_error_never_marks_device_acked_test_() ->
    pure_mock_fixture:isolated(fun offline_storage_error_never_marks_device_acked/0).

offline_storage_error_never_marks_device_acked() ->
    Modules = [
        imboy_journal, msg_s2c_delete_repo, msg_s2c_repo, msg_delivery_repo, elib_response, elib_log
    ],
    with_mocks(Modules, fun() ->
        status({ok, {ok, true}, leader}),
        Row = #{
            <<"msg_id">> => <<"delete-notice">>,
            <<"from_id">> => 1,
            <<"to_id">> => 4,
            <<"action">> => <<"C2G_DEL_EVERYONE">>,
            <<"payload">> => maps:get(<<"payload">>, notice())
        },
        meck:expect(msg_delivery_repo, pending_filter, fun(<<"s2c">>, 1, 2) -> <<>> end),
        meck:expect(msg_delivery_repo, mark_acked_batch, fun(
            <<"s2c">>, [<<"delete-notice">>], 4, <<"phone">>
        ) ->
            {ok, 1}
        end),
        meck:expect(msg_s2c_repo, read_msg, fun(_, _, _, _) -> {ok, [Row]} end),
        meck:expect(elib_response, json_decode_field, fun(R, _) -> R end),
        meck:expect(elib_log, internal_log, fun(_, _, _, _) -> ok end),
        meck:expect(msg_s2c_delete_repo, recipient_allowed, fun(2, 4) -> {error, db_unavailable} end),
        ?assertError(
            {offline_read_failed, s2c_delivery_authority},
            msg_s2c_ds:read_offline_page(4, <<"phone">>, 20, undefined)
        ),
        ?assertNot(meck:called(msg_delivery_repo, mark_acked_batch, '_')),
        meck:expect(msg_s2c_delete_repo, recipient_allowed, fun(2, 4) -> {ok, true} end),
        ?assertMatch(
            [#{<<"id">> := <<"delete-notice">>}],
            msg_s2c_ds:read_offline_page(4, <<"phone">>, 20, undefined)
        ),
        ?assertNot(meck:called(msg_delivery_repo, mark_acked_batch, '_')),
        meck:expect(msg_s2c_delete_repo, recipient_allowed, fun(2, 4) -> {ok, false} end),
        ?assertEqual([], msg_s2c_ds:read_msg_for_device(4, <<"phone">>, 20, undefined)),
        ?assertEqual(1, meck:num_calls(msg_delivery_repo, mark_acked_batch, 4))
    end).

wrong_destination_and_private_actor_test_() ->
    pure_mock_fixture:isolated(fun wrong_destination_and_private_actor/0).

wrong_destination_and_private_actor() ->
    with_mocks([imboy_journal], fun() ->
        ?assertEqual({ok, false}, delivered(2, notice())),
        ?assertEqual({ok, false}, delivered(4, (notice())#{<<"action">> => <<"C2G_DEL_FOR_ME">>})),
        ?assertNot(meck:called(imboy_journal, s2c_group_recipient_status, '_'))
    end).

legacy_group_user_id_collision_test_() ->
    pure_mock_fixture:isolated(fun legacy_group_user_id_collision/0).

legacy_group_user_id_collision() ->
    with_mocks([group_history_access_repo], fun() ->
        Legacy = (notice())#{<<"payload">> => #{<<"old_msg_id">> => <<"old">>}},
        ?assertEqual({ok, false}, delivered(4, Legacy)),
        ?assertNot(meck:called(group_history_access_repo, authorize_strict, '_')),
        meck:expect(group_history_access_repo, authorize_strict, fun(1, 2) -> {ok, member} end),
        ?assertEqual({ok, true}, delivered(1, Legacy#{<<"to">> => 2}))
    end).

status(Result) ->
    meck:expect(imboy_journal, s2c_group_recipient_status, fun(2, <<"test">>, 1, 17, 4, _) ->
        Result
    end).

notice() ->
    #{
        <<"type">> => <<"S2C">>,
        <<"action">> => <<"C2G_DEL_EVERYONE">>,
        <<"from">> => <<"1">>,
        <<"to">> => <<"4">>,
        <<"payload">> => #{
            <<"gid">> => <<"2">>,
            <<"s2c_source_index">> => <<"17">>,
            <<"s2c_tenant">> => <<"test">>,
            <<"s2c_epoch">> => <<"1">>
        }
    }.

delivered(Uid, Msg) -> micro_community_access_ds:delivery_allowed_strict(Uid, Msg).

with_mocks(Modules, Fun) ->
    [meck:new(M, [non_strict, no_link]) || M <- Modules],
    try
        Fun()
    after
        [meck:unload(M) || M <- Modules]
    end.
