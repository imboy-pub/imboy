-module(msg_journal_c2g_attachment_tests).
-include_lib("eunit/include/eunit.hrl").

attachment_request_hash_known_wire_test() ->
    Request = #{<<"text">> => <<"hello">>},
    Expected = <<"672c38cec72380a57d58004daf473f42bd0ca9f94ee9dbc711b11156e2f41107">>,
    ?assertEqual(Expected, msg_journal_c2g_event:attachment_request_hash(Request)),
    ?assertEqual(Expected, msg_c2g_attachment_logic:request_hash(Request)).

attachment_request_hash_immutable_identity_test() ->
    A = maps:from_list([{group_id, 19}, {payload, file_body()}, {msg_id, <<"message-id">>}]),
    B = maps:from_list(lists:reverse(maps:to_list(A))),
    Hash = msg_journal_c2g_event:attachment_request_hash(A),
    ?assertEqual(Hash, msg_journal_c2g_event:attachment_request_hash(B)),
    ?assertEqual(Hash, msg_c2g_attachment_logic:request_hash(A)),
    ?assertNotEqual(Hash, msg_journal_c2g_event:attachment_request_hash(A#{group_id := 20})),
    ?assertMatch({match, _}, re:run(Hash, <<"^[0-9a-f]{64}$">>)).

attachment_request_hash_invalid_term_preserves_legacy_test() ->
    %% This pure helper is not the admission validator. Keep the old
    %% runtime behavior for terms outside its map() contract.
    Expected = binary:encode_hex(crypto:hash(sha256, term_to_binary(invalid, [deterministic])), lowercase),
    ?assertEqual(Expected, apply(msg_journal_c2g_event, attachment_request_hash, [invalid])),
    ?assertEqual(Expected, apply(msg_c2g_attachment_logic, request_hash, [invalid])).

typed_payload_roundtrip_test_() ->
    [
        fun() -> typed_payload_roundtrip(Type, Payload) end
     || {Type, Payload} <- [
            {<<"file">>, file_body()},
            {<<"image">>, #{
                <<"uri">> => <<"u7/group/19/image.png">>,
                <<"size">> => 128,
                <<"width">> => 32,
                <<"height">> => 32
            }}
        ]
    ].

app_group_image_hash_wire_contract_test() ->
    Payload = #{
        <<"uri">> => <<"u7/group/19/image.png">>,
        <<"size">> => 128,
        <<"width">> => 1,
        <<"height">> => 1,
        <<"file_hash256">> => binary:copy(<<"a">>, 64)
    },
    ?assertNot(msg_c2c_image_logic:valid_body(<<"image">>, Payload, 7, 19, <<"device">>)),
    ?assert(msg_c2c_image_logic:valid_typed_body(<<"image">>, Payload, 7, 19, <<"device">>)),
    typed_payload_roundtrip(<<"image">>, Payload),
    ?assertNot(
        msg_c2c_image_logic:valid_typed_body(
            <<"image">>, Payload#{<<"file_hash256">> => <<"bad">>}, 7, 19, <<"device">>
        )
    ),
    ?assertNot(
        msg_c2c_image_logic:valid_typed_body(
            <<"image">>, Payload#{<<"unapproved">> => true}, 7, 19, <<"device">>
        )
    ).

typed_payload_roundtrip(Type, Payload) ->
    Event = body(Type, Payload),
    Json = jsone:encode(Event),
    {ok, Decoded} = msg_journal_c2g_event:decode(4, Json),
    ?assertEqual(Type, maps:get(msg_type, Decoded)),
    ?assertEqual(Payload, maps:get(payload, Decoded)),
    ?assertEqual(19, maps:get(group_id, Decoded)),
    ?assertEqual(<<"message-id">>, maps:get(msg_id, Decoded)),
    Frame = msg_journal_c2g_delivery:envelope(
        19, 1, 1700000000001, <<"event">>, Decoded, {1, 1}
    ),
    ?assertEqual(Type, maps:get(<<"msg_type">>, Frame)),
    ?assertEqual(Payload, maps:get(<<"payload">>, Frame)),
    ?assertEqual({error, invalid_c2g_journal_event}, msg_journal_c2g_event:decode(1, Json)).

strict_schema_four_negative_test_() ->
    B = body(<<"file">>, file_body()),
    [
        fun() ->
            ?assertEqual(
                {error, invalid_c2g_journal_event},
                msg_journal_c2g_event:decode(4, jsone:encode(Bad))
            )
        end
     || Bad <- [
            B#{<<"text">> => <<"pretend">>},
            B#{<<"msg_type">> => <<"text">>},
            B#{<<"payload">> => (file_body())#{<<"file_hash256">> => <<"invalid">>}},
            B#{<<"payload">> => (file_body())#{<<"uri">> => <<"u8/group/19/file.bin">>}},
            B#{<<"payload">> => (file_body())#{<<"peer_id">> => 20}},
            B#{
                <<"payload">> => (file_body())#{<<"external_url">> => <<"https://example.invalid">>}
            },
            B#{<<"e2ee">> => #{}},
            maps:remove(<<"payload">>, B)
        ]
    ].

gate_false_prevents_route_and_writer_test() ->
    meck:new(msg_journal_c2g_schema_gate, [non_strict, no_link]),
    meck:new(msg_journal_route_lease, [non_strict, no_link]),
    meck:new(msg_journal_route_group_read, [non_strict, no_link]),
    try
        meck:expect(msg_journal_c2g_schema_gate, attachments_enabled, fun() -> false end),
        {reply, Reply} = msg_journal_c2g_send:route(
            <<"message-id">>, 7, <<"19">>, 19, #{<<"msg_type">> => <<"file">>}
        ),
        ?assertEqual(<<"service_unavailable">>, maps:get(<<"action">>, Reply)),
        ?assertNot(meck:called(msg_journal_route_lease, partition_cutover, '_')),
        Writer = #{
            group_id => 19,
            from_id => 7,
            msg_id => <<"message-id">>,
            sender_did => <<"device">>,
            created_at => 1700000000000,
            msg_type => <<"file">>,
            payload => file_body()
        },
        ?assertEqual(
            {error, {not_appended, invalid_group_attachment}},
            msg_journal_writer:append_group_attachment(
                Writer,
                #{cutover_epoch => 1, journal_start_seq => 1, conv_start_seq => 1},
                #{actor => 7, device => <<"device">>},
                100
            )
        ),
        ?assertNot(meck:called(msg_journal_route_group_read, group_send_context, '_'))
    after
        meck:unload(msg_journal_route_group_read),
        meck:unload(msg_journal_route_lease),
        meck:unload(msg_journal_c2g_schema_gate)
    end.

writer_verified_gate_emits_typed_group_event_test() ->
    Mods = [
        msg_journal_c2g_schema_gate,
        msg_journal_route_group_read,
        msg_journal_route_group_write,
        msg_archive_repo
    ],
    lists:foreach(fun(M) -> meck:new(M, [non_strict, no_link]) end, Mods),
    try
        meck:expect(msg_journal_c2g_schema_gate, attachments_enabled, fun() -> true end),
        meck:expect(msg_archive_repo, conv_key, fun(<<"c2g">>, 7, 19) -> <<"c2g:19">> end),
        meck:expect(
            msg_journal_route_group_read,
            group_send_context,
            fun(19, 1, _, _) ->
                {ok, {ok, #{member_version => 5, recipient_uids => [7, 8]}}, leader}
            end
        ),
        meck:expect(
            msg_journal_route_group_write,
            append_group_with_sequence,
            fun(Event, 19, 1, 5, _, _) ->
                self() ! {committed_group_event, Event},
                {ok, {ok, committed, maps:get(event_id, Event), <<"c2g:19">>, 2, 9}, leader}
            end
        ),
        Writer = #{
            group_id => 19,
            from_id => 7,
            msg_id => <<"message-id">>,
            sender_did => <<"device">>,
            created_at => 1700000000000,
            msg_type => <<"file">>,
            payload => file_body()
        },
        {ok, new, 9, Committed} = msg_journal_writer:append_group_attachment(
            Writer,
            #{cutover_epoch => 1, journal_start_seq => 1, conv_start_seq => 1},
            #{actor => 7, device => <<"device">>},
            500
        ),
        receive
            {committed_group_event, Event} ->
                ?assertEqual(4, maps:get(schema_version, Event)),
                ?assertEqual([7, 8], maps:get(recipient_uids, Event)),
                ?assertEqual(maps:get(event_id, Event), maps:get(idempotency_key, Event)),
                ?assertEqual(maps:get(event_id, Event), maps:get(event_id, Committed)),
                ?assertEqual(<<"message.c2g.accepted">>, maps:get(event_type, Event)),
                {ok, Decoded} = msg_journal_c2g_event:decode_event(Event),
                ?assertEqual(<<"file">>, maps:get(msg_type, Decoded)),
                ?assertEqual(file_body(), maps:get(payload, Decoded))
        after 500 ->
            ?assert(false)
        end
    after
        lists:foreach(fun meck:unload/1, Mods)
    end.

e2ee_off_rejects_group_frame_before_route_test() ->
    meck:new(imboy_feature, [non_strict, no_link]),
    meck:new(msg_journal_route_lease, [non_strict, no_link]),
    try
        meck:expect(imboy_feature, compiled, fun(e2ee) -> false end),
        lists:foreach(
            fun(Data) ->
                {reply, Reply} = msg_journal_c2g_send:route(
                    <<"message-id">>, 7, <<"19">>, 19, Data
                ),
                ?assertEqual(<<"policy_violation">>, maps:get(<<"action">>, Reply)),
                ?assertEqual(#{<<"reason">> => <<"e2ee_disabled">>}, maps:get(<<"payload">>, Reply))
            end,
            [
                #{<<"msg_type">> => <<"text">>, <<"e2ee">> => #{}},
                #{<<"msg_type">> => <<"e2ee_room_key">>, <<"action">> => <<"e2ee_room_key">>}
            ]
        ),
        ?assertNot(meck:called(msg_journal_route_lease, partition_cutover, '_'))
    after
        meck:unload(msg_journal_route_lease),
        meck:unload(imboy_feature)
    end.

reservation_claim_wrapper_preserves_reference_digest_and_token_test() ->
    with_reservation_mocks(fun() ->
        meck:expect(elib_pg, query, fun(
            _,
            Sql,
            [
                <<"message-id">>,
                7,
                19,
                <<"u7/group/19/file.bin">>,
                Hash,
                <<"file">>,
                128,
                Sha,
                Token,
                Lease
            ]
        ) ->
            ?assertMatch(<<"SELECT public.fn_c2g_attachment_claim", _/binary>>, Sql),
            ?assertEqual(digest(), Hash),
            ?assertEqual(binary:copy(<<"a">>, 64), Sha),
            ?assertEqual(32, byte_size(Token)),
            ?assert(Lease >= 30000 andalso Lease =< 120000),
            {ok, [#{<<"state">> => <<"claimed">>}]}
        end),
        ?assertMatch({ok, _}, reserve(<<"message-id">>, digest()))
    end).

reservation_finish_wrapper_distinguishes_unknown_and_definite_test() ->
    with_reservation_mocks(fun() ->
        meck:expect(elib_pg, query, fun(_, Sql, [<<"message-id">>, <<"token">>, Reason]) ->
            ?assertMatch(<<"SELECT public.fn_c2g_attachment_finish", _/binary>>, Sql),
            self() ! {finish_reason, Reason},
            {ok, [#{<<"finished">> => true}]}
        end),
        ok = msg_c2g_attachment_repo:finish(<<"message-id">>, <<"token">>, uncertain),
        receive
            {finish_reason, <<"uncertain">>} -> ok
        after 500 -> ?assert(false)
        end,
        ok = msg_c2g_attachment_repo:finish(<<"message-id">>, <<"token">>, definite_reject),
        receive
            {finish_reason, <<"definite_reject">>} -> ok
        after 500 -> ?assert(false)
        end,
        ok = msg_c2g_attachment_repo:finish(<<"message-id">>, committed, definite_reject),
        ?assertEqual(2, meck:num_calls(elib_pg, query, '_'))
    end).

reserve(Id, Hash) -> msg_c2g_attachment_repo:reserve(Id, 7, 19, <<"file">>, file_body(), Hash).
digest() -> binary:copy(<<"a">>, 64).

reservation_guard_denies_before_query_test() ->
    with_reservation_mocks(fun() ->
        meck:expect(
            attachment_ds,
            ensure_upload_scope_tx_retryable,
            fun(_, {group, 19}, 7) -> {error, forbidden} end
        ),
        ?assertNot(reserve(<<"message-id">>, digest())),
        ?assertNot(meck:called(elib_pg, query, '_'))
    end).

reservation_structured_transaction_outcome_fails_closed_test() ->
    with_reservation_mocks(fun() ->
        lists:foreach(
            fun(Outcome) ->
                %% Actual with_deadlock_retry_tx normalizes scoped aborts to
                %% {error,forbidden}; an unknown commit outcome may also be
                %% returned rather than thrown. Neither can become success or
                %% trigger an unsafe release.
                meck:expect(elib_pg, with_deadlock_retry_tx, fun(_) -> Outcome end),
                ?assertEqual(false, reserve(<<"message-id">>, digest()))
            end,
            [{error, forbidden}, {error, outcome_unknown}, {rollback, closed}, {ok, invalid}]
        ),
        ?assertNot(meck:called(elib_pg, query, '_'))
    end).

materialized_reference_uses_definer_result_not_raw_ra_seq_test() ->
    with_reservation_mocks(fun() ->
        meck:expect(elib_pg, query, fun
            (_, _, [55 | _]) ->
                {ok, []};
            (_, _, [<<"message-id">>, 7, 19, _, Hash, _, _, _, _, _]) ->
                case Hash =:= digest() of
                    true -> {ok, [#{<<"state">> => <<"committed">>}]};
                    false -> {ok, [#{<<"state">> => <<"denied">>}]}
                end
        end),
        ?assertEqual({ok, committed}, reserve(<<"message-id">>, digest())),
        ?assertNot(reserve(<<"message-id">>, binary:copy(<<"b">>, 64)))
    end).

with_reservation_mocks(Fun) ->
    Mods = [elib_pg, attachment_ds, workspace_guard],
    lists:foreach(fun(M) -> meck:new(M, [non_strict, no_link]) end, Mods),
    try
        meck:expect(elib_pg, with_deadlock_retry_tx, fun(F) -> F(self()) end),
        meck:expect(attachment_ds, ensure_upload_scope_tx_retryable, fun(_, {group, 19}, 7) ->
            ok
        end),
        meck:expect(workspace_guard, abort_on_error, fun
            (ok) -> ok;
            ({error, R}) -> throw(R)
        end),
        Fun()
    after
        lists:foreach(fun meck:unload/1, Mods)
    end.

projection_binds_exact_reference_and_audits_once_test() ->
    with_projection_mocks(fun() ->
        put(projected, false),
        meck:expect(elib_pg, query, fun(
            _, Sql, [<<"message-id">>, 7, 19, 9, <<"u7/group/19/file.bin">>, Hash]
        ) ->
            ?assertMatch(<<"SELECT * FROM public.fn_c2g_attachment_project", _/binary>>, Sql),
            ?assertEqual(digest(), Hash),
            Bound = not get(projected),
            put(projected, true),
            {ok, [#{<<"attachment_id">> => 55, <<"bound">> => Bound}]}
        end),
        meck:expect(
            msg_store_repo,
            audit_group_anchor_binds,
            fun(_, <<"message-id">>, 7, 19, 9, [#{<<"id">> := 55}]) -> ok end
        ),
        ?assertEqual(ok, project(9)),
        ?assertEqual(ok, project(9)),
        ?assertEqual(1, meck:num_calls(msg_store_repo, audit_group_anchor_binds, '_'))
    end).

revoked_anchor_never_reaudited_test() ->
    with_projection_mocks(fun() ->
        meck:expect(elib_pg, query, fun(_, _, _) ->
            {ok, [#{<<"attachment_id">> => 55, <<"bound">> => false}]}
        end),
        ?assertEqual(ok, project(1)),
        ?assertNot(meck:called(msg_store_repo, audit_group_anchor_binds, '_'))
    end).

projection_conflict_rolls_back_test() ->
    with_projection_mocks(fun() ->
        meck:expect(elib_pg, query, fun(_, _, _) -> {error, conflict} end),
        ?assertThrow({rollback, {attachment_anchor_bind_failed, {error, conflict}}}, project(2)),
        ?assertNot(meck:called(msg_store_repo, audit_group_anchor_binds, '_'))
    end).

with_projection_mocks(Fun) ->
    meck:new(elib_pg, [non_strict, no_link]),
    meck:new(msg_store_repo, [non_strict, no_link]),
    try
        Fun()
    after
        meck:unload(msg_store_repo),
        meck:unload(elib_pg),
        erase(projected)
    end.

project(Seq) ->
    msg_c2g_attachment_repo:project_anchor(
        self(),
        <<"message-id">>,
        7,
        19,
        Seq,
        <<"u7/group/19/file.bin">>,
        digest()
    ).

body(Type, Payload) ->
    #{
        <<"group_id">> => 19,
        <<"from_id">> => 7,
        <<"sender_did">> => <<"device">>,
        <<"msg_id">> => <<"message-id">>,
        <<"created_at">> => 1700000000000,
        <<"msg_type">> => Type,
        <<"payload">> => Payload
    }.

file_body() ->
    #{
        <<"uri">> => <<"u7/group/19/file.bin">>,
        <<"size">> => 128,
        <<"name">> => <<"file.bin">>,
        <<"text">> => <<"file.bin">>,
        <<"mime_type">> => <<"application/octet-stream">>,
        <<"file_hash256">> => binary:copy(<<"a">>, 64)
    }.
