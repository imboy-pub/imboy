-module(msg_journal_cs_projection_tests).
-include_lib("eunit/include/eunit.hrl").

codec_scope_and_bounds_test() ->
    {Message, Cs} = payload_material(),
    {ok, Payload} = msg_journal_cs_accepted_event:encode(9, 10, Message, Cs),
    ?assert(msg_journal_cs_accepted_event:is_payload(Payload)),
    ?assertNot(msg_journal_cs_accepted_event:is_payload(<<"{}">>)),
    ?assert(msg_journal_cs_accepted_event:is_payload(<<"imboy-cs-accepted:", 2>>)),
    {ok, #{
        scope := {9, 10, 11},
        material := #{accepted_at := 100, message := Canonical},
        cs := #{accepted_at := 100, event_id := 19, response_effect := {first_human, 20, 99}},
        effects := #{audit_id := 18, asset_ids := [42]}
    }} = msg_journal_cs_accepted_event:decode(Payload, 100),
    ?assertEqual(Message#{retain_until => 100 + 30 * 86400}, Canonical),
    ?assertEqual(39, byte_size(msg_journal_cs_accepted_event:request_key(<<"client-id">>))),
    Invalid = {error, invalid_cs_accepted_payload},
    ?assertEqual(Invalid, msg_journal_cs_accepted_event:decode(<<Payload/binary, 1>>, 100)),
    ?assertEqual(Invalid, msg_journal_cs_accepted_event:decode(<<"imboy-cs-accepted:", 2>>, 100)),
    ?assertEqual(Invalid, msg_journal_cs_accepted_event:decode(Payload, 98)),
    ?assertEqual(
        Invalid, msg_journal_cs_accepted_event:encode(9, 10, Message, Cs#{asset_ids := [42, 42]})
    ),
    ?assertEqual(
        Invalid,
        msg_journal_cs_accepted_event:encode(
            9,
            10,
            Message#{body_cipher := binary:copy(<<1>>, 131073)},
            Cs
        )
    ),
    ?assertEqual(
        Invalid, msg_journal_cs_accepted_event:encode(9, 10, Message#{sender_type := contact}, Cs)
    ).

visitor_codec_binds_contact_and_response_test() ->
    {Seat, SeatEffects} = payload_material(),
    Contact = Seat#{
        sender_type := contact,
        sender_contact_id := 30,
        sender_business_identity_id := undefined,
        actor_user_id := undefined
    },
    Effects = SeatEffects#{asset_ids := [], response_effect := first_visitor},
    {ok, Payload} = msg_journal_cs_accepted_event:encode(9, 10, Contact, Effects),
    {ok, #{
        scope := {9, 10, 11},
        material := #{message := Message},
        cs := #{
            actor_kind := visitor, actor_user_id := undefined, response_effect := first_visitor
        },
        effects := #{asset_ids := [], actor_role := <<"visitor">>}
    }} =
        msg_journal_cs_accepted_event:decode(Payload, 100),
    ?assertEqual(Contact#{retain_until => 100 + 30 * 86400}, Message),
    Invalid = {error, invalid_cs_accepted_payload},
    ?assertEqual(Invalid, msg_journal_cs_accepted_event:decode(<<Payload/binary, 0>>, 100)),
    ?assertEqual(
        Invalid, msg_journal_cs_accepted_event:encode(9, 10, Contact#{actor_user_id := 17}, Effects)
    ),
    ?assertEqual(
        Invalid, msg_journal_cs_accepted_event:encode(9, 10, Contact, Effects#{asset_ids := [42]})
    ),
    Partition = <<"fenced:visitor">>,
    Event = #{
        event_id => <<"visitor">>,
        idempotency_key => <<"visitor">>,
        partition_key => Partition,
        partition_seq => 1,
        event_type => <<"event.fenced.v1">>,
        schema_version => 1,
        producer_id => <<"30">>,
        accepted_at_ms => 100000,
        payload => Payload
    },
    ?assertThrow(
        {rollback, {cs_fenced_projection_failed, cs_event_producer_mismatch}},
        msg_journal_cs_projection:project(conn, Partition, 1, Event)
    ).

journal_profile_identity_test() ->
    Scope = msg_journal_cs_conversation_revision:scope_key({9, 10, 11}),
    Key = msg_journal_cs_accepted_event:request_key(<<"client-id">>),
    Tenant = <<"tenant">>,
    Request = #{scope => Scope, request_id => Key, idempotency_profile => cs_conversation_v1},
    {ok, Shared} = imboy_journal:fenced_event_id_for_request(Request, #{
        tenant => Tenant, actor => 17
    }),
    ?assertEqual(
        {ok, Shared},
        imboy_journal:fenced_event_id_for_request(Request, #{tenant => Tenant, actor => 18})
    ),
    {ok, LegacyActorId} = imboy_journal:fenced_event_id(Tenant, Scope, 17, Key),
    ?assertNotEqual(LegacyActorId, Shared).

verified_typed_projection_test() ->
    pure_mock_fixture:run(fun check_projection/0).

check_projection() ->
    {Message, Cs} = payload_material(),
    {ok, Payload} = msg_journal_cs_accepted_event:encode(9, 10, Message, Cs),
    Partition = <<"fenced:test">>,
    Id = <<"fenced-event:test">>,
    Source = #{
        event_id => Id,
        idempotency_key => Id,
        partition_key => Partition,
        partition_seq => 3,
        event_type => <<"event.fenced.v1">>,
        schema_version => 1,
        producer_id => <<"17">>,
        accepted_at_ms => 100999,
        payload => Payload
    },
    Key = msg_journal_cs_accepted_event:request_key(<<"client-id">>),
    <<"cs-msg:", Hash:32/binary>> = Key,
    Marker = <<"9:10:11:12:", (binary:encode_hex(Hash, lowercase))/binary>>,
    pure_mock_fixture:with_mocks(
        [
            {elib_pg, [
                {abort, 1, fun(Failure) -> meck:passthrough([Failure]) end},
                {query, 3, fun(
                    conn,
                    <<"SELECT set_config('imboy.cs_journal_verified_projection'", _/binary>>,
                    [Value]
                ) when
                    Value =:= Marker; Value =:= <<>>
                ->
                    put(projector_marker, Value),
                    {ok, [#{}]}
                end}
            ]},
            {imboy_journal, [
                {fenced_event_partition, 2, fun(<<"tenant">>, <<"cs-conversation:9:10:11">>) ->
                    Partition
                end},
                {fenced_event_id_for_request, 2, fun(
                    #{
                        scope := <<"cs-conversation:9:10:11">>,
                        request_id := K,
                        idempotency_profile := cs_conversation_v1
                    },
                    #{tenant := <<"tenant">>, actor := 17}
                ) when K =:= Key ->
                    {ok, Id}
                end},
                {verify_fenced_event, 2, fun(E, Timeout) when E =:= Source, Timeout > 0 ->
                    case get(proof_rejected) of
                        true -> {ok, {error, bad_fingerprint}, leader};
                        _ -> {ok, ok, leader}
                    end
                end}
            ]},
            {eb_pg_canonical_tx, [
                {project_accepted_in, 5, fun(conn, 9, 10, Material, Effects) ->
                    ?assertEqual(Marker, get(projector_marker)),
                    ?assertMatch(
                        #{accepted_at := 100, message := #{id := 12, actor_user_id := 17}}, Material
                    ),
                    ?assertMatch(#{audit_id := 18, asset_ids := [42]}, Effects),
                    put(canonical_written, true),
                    ok
                end}
            ]},
            {cs_pg_journal_message_projection, [
                {project_accepted_in, 4, fun(conn, 9, 10, Event) ->
                    ?assertEqual(<<>>, get(projector_marker)),
                    ?assertEqual(true, erase(canonical_written)),
                    ?assertMatch(
                        #{accepted_at := 100, event_id := 19, session_id := 13, message_id := 12},
                        Event
                    ),
                    put(event_written, true),
                    ok
                end},
                {record_position_in, 4, fun(conn, {9, 10, 11}, CsEvent, JournalEvent) ->
                    ?assertEqual(true, erase(event_written)),
                    ?assertMatch(#{event_id := 19, session_id := 13, message_id := 12}, CsEvent),
                    ?assertEqual(Source, JournalEvent),
                    ok
                end}
            ]}
        ],
        fun() ->
            application:set_env(imboy, journal_lease_tenant, {dedicated, <<"tenant">>}),
            Project = fun(E) -> msg_journal_cs_projection:project(conn, Partition, 3, E) end,
            ?assertEqual(ok, Project(Source)),
            ?assertThrow(
                {rollback, {cs_fenced_projection_failed, cs_event_producer_mismatch}},
                Project(Source#{producer_id := <<"16">>})
            ),
            LegacyActorId = <<"fenced-event:v52-actor-scoped">>,
            ?assertThrow(
                {rollback, {cs_fenced_projection_failed, cs_event_scope_mismatch}},
                Project(Source#{event_id := LegacyActorId, idempotency_key := LegacyActorId})
            ),
            put(proof_rejected, true),
            ?assertThrow(
                {rollback, {cs_fenced_projection_failed, cs_event_provenance_unverified}},
                Project(Source)
            ),
            ?assertEqual(2, meck:num_calls(elib_pg, query, 3)),
            ?assertEqual(1, meck:num_calls(eb_pg_canonical_tx, project_accepted_in, 5)),
            ?assertEqual(
                1, meck:num_calls(cs_pg_journal_message_projection, project_accepted_in, 4)
            ),
            ?assertEqual(1, meck:num_calls(cs_pg_journal_message_projection, record_position_in, 4))
        end
    ).

payload_material() ->
    Message = #{
        id => 12,
        conversation_id => 11,
        sender_type => business_identity,
        sender_contact_id => undefined,
        sender_business_identity_id => 16,
        actor_user_id => 17,
        client_msg_id => <<"client-id">>,
        body_cipher => <<"synthetic-cipher">>,
        key_version => 2,
        aad_hash => binary:copy(<<"a">>, 64),
        content_hash => binary:copy(<<"b">>, 64),
        policy_id => 21,
        policy_version => 1,
        retention_days => 30
    },
    Cs = #{
        event_id => 19,
        session_id => 13,
        audit_id => 18,
        asset_ids => [42],
        response_effect => {first_human, 20, 99}
    },
    {Message, Cs}.
