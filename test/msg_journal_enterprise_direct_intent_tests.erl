-module(msg_journal_enterprise_direct_intent_tests).
-include_lib("eunit/include/eunit.hrl").

direct_intent_is_tied_to_signed_request_scope_and_policy_test_() ->
    pure_mock_fixture:isolated(fun direct_intent_is_tied_to_signed_request_scope_and_policy/0).

direct_intent_is_tied_to_signed_request_scope_and_policy() ->
    Ctx = #{
        authentication => hmac,
        source_kind => integration_system,
        source_id => 7,
        credential_id => 8,
        organization_id => 9
    },
    Request = #{
        method => <<"POST">>,
        path => <<"/api/internal/v1/messages/direct">>,
        query => <<>>,
        body => <<
            "{\"recipient_user_id\":\"to\",\"msg_type\":\"text\",\"content\":\"body\","
            "\"sender_display_name\":\"forbidden\"}"
        >>,
        headers => #{<<"idempotency-key">> => <<"a">>, <<"x-imboy-organization">> => <<"org">>}
    },
    {ok, Fingerprint} = enterprise_internal_request:signed_message_fingerprint(Request),
    Binding = #{credential_domain => integration_system, credential_id => 8, organization_id => 9},
    Grant = #{
        source_id => 7,
        principal_user_id => null,
        expires_at_ms => erlang:system_time(millisecond) + 60000
    },
    Witness = #{message_fingerprint => Fingerprint, binding => Binding, grant => Grant},
    Mods = [
        enterprise_message_logic,
        enterprise_internal_boundary,
        msg_journal_enterprise_account_revision,
        msg_journal_enterprise_identity_revision,
        msg_journal_organization_member_revision,
        enterprise_external_identity_repo
    ],
    meck:new(Mods, [non_strict]),
    try
        meck:expect(
            enterprise_internal_boundary,
            enforce,
            fun(conn, TestedCtx, <<"INT-09">>, undefined) when TestedCtx =:= Ctx -> ok end
        ),
        meck:expect(enterprise_message_logic, prepare_direct_tx, fun(
            conn,
            #{source_kind := integration_system, source_id := 7},
            #{
                recipient_user_id := <<"to">>,
                content := <<"body">>,
                sender_display_name := <<"forbidden">>
            }
        ) ->
            {ok, #{
                sender_kind => <<"system">>,
                sender_uid => 100,
                recipient_uid => 101,
                msg_type => <<"text">>,
                payload => #{}
            }}
        end),
        meck:expect(enterprise_message_logic, direct_resource_scope, fun(_) ->
            {ok, {<<"system">>, undefined, <<"to">>, inline}}
        end),
        ?assertMatch(
            {ok, #{
                message_fingerprint := Fingerprint, receipt := #{key := _}, recipient_uid := 101
            }},
            msg_journal_enterprise_direct_intent:prepare_tx(conn, Ctx, Request, Witness)
        ),
        lists:foreach(
            fun(Changed) ->
                ?assertEqual(
                    {error, invalid_credential},
                    msg_journal_enterprise_direct_intent:prepare_tx(conn, Ctx, Changed, Witness)
                )
            end,
            [
                Request#{query := <<"a=b">>},
                Request#{body := <<"{}">>},
                Request#{headers := (maps:get(headers, Request))#{<<"idempotency-key">> := <<"b">>}}
            ]
        ),
        ?assertEqual(
            {error, invalid_credential},
            msg_journal_enterprise_direct_intent:prepare_tx(
                conn, Ctx#{organization_id := 10}, Request, Witness
            )
        ),
        ?assertEqual(
            {error, invalid_credential},
            msg_journal_enterprise_direct_intent:prepare_tx(
                conn, Ctx, Request, Witness#{grant := Grant#{expires_at_ms := 1}}
            )
        ),
        ?assertEqual(1, meck:num_calls(enterprise_internal_boundary, enforce, '_')),
        ?assertEqual(
            {error, invalid_credential},
            msg_journal_enterprise_direct_intent:prepare_tx(
                conn, Ctx, Request, Witness#{grant := Grant#{principal_user_id := 101}}
            )
        ),
        ?assertEqual(1, meck:num_calls(enterprise_message_logic, prepare_direct_tx, '_')),
        meck:expect(msg_journal_enterprise_account_revision, verified_tx, fun
            (conn, 100) -> {ok, {<<"sender">>, 1, <<"active:3">>}};
            (conn, 101) -> {ok, {<<"recipient">>, 2, <<"active:0">>}}
        end),
        meck:expect(
            msg_journal_enterprise_identity_revision,
            verified_tx,
            fun(conn, 9, integration_system, 7) -> {ok, {<<"mapping">>, 3, <<"mapping">>}} end
        ),
        meck:expect(
            msg_journal_organization_member_revision,
            verified_tx,
            fun(conn, 9, 101) -> {ok, {<<"member">>, 4, <<"member">>}} end
        ),
        meck:expect(
            enterprise_external_identity_repo,
            active_human_snapshot_tx,
            fun(conn, 9, integration_system, 7, <<"to">>) -> {ok, 101} end
        ),
        ?assertMatch(
            {ok, #{
                resource_revisions := [
                    {<<"mapping">>, 3, _},
                    {<<"sender">>, 1, _},
                    {<<"recipient">>, 2, _},
                    {<<"member">>, 4, _}
                ]
            }},
            msg_journal_enterprise_direct_intent:prepare_grant_tx(conn, Ctx, Request, Witness)
        ),
        meck:expect(
            enterprise_external_identity_repo,
            active_human_snapshot_tx,
            fun(conn, 9, integration_system, 7, <<"to">>) -> {ok, 102} end
        ),
        ?assertEqual(
            {error, identity_not_mapped},
            msg_journal_enterprise_direct_intent:prepare_grant_tx(conn, Ctx, Request, Witness)
        ),
        meck:expect(msg_journal_enterprise_account_revision, verified_tx, fun
            (conn, 100) -> {ok, {<<"sender">>, 1, <<"active:3">>}};
            (conn, 101) -> {ok, {<<"recipient">>, 5, <<"active:3">>}}
        end),
        ?assertEqual(
            {error, invalid_account_type},
            msg_journal_enterprise_direct_intent:prepare_grant_tx(conn, Ctx, Request, Witness)
        )
    after
        meck:unload(Mods)
    end.

integration_intent_does_not_inherit_a_caller_principal_test_() ->
    pure_mock_fixture:isolated(fun integration_intent_does_not_inherit_a_caller_principal/0).

integration_intent_does_not_inherit_a_caller_principal() ->
    Ctx = #{
        authentication => hmac,
        source_kind => integration_system,
        source_id => 7,
        credential_id => 8,
        organization_id => 9,
        principal_user_id => 100
    },
    Req = #{
        method => <<"POST">>,
        path => <<"/api/internal/v1/messages/direct">>,
        query => <<>>,
        body => <<"{}">>,
        headers => #{<<"idempotency-key">> => <<"integration-a">>}
    },
    {ok, Fingerprint} = enterprise_internal_request:signed_message_fingerprint(Req),
    Binding = #{credential_domain => integration_system, credential_id => 8, organization_id => 9},
    Grant = #{
        source_id => 7,
        principal_user_id => null,
        expires_at_ms => erlang:system_time(millisecond) + 60000
    },
    Witness = #{message_fingerprint => Fingerprint, binding => Binding, grant => Grant},
    Mods = [enterprise_message_logic, enterprise_internal_boundary],
    meck:new(Mods, [non_strict]),
    try
        meck:expect(enterprise_internal_boundary, enforce, fun(conn, _, <<"INT-09">>, undefined) ->
            ok
        end),
        meck:expect(
            enterprise_message_logic,
            prepare_direct_tx,
            fun(conn, SenderCtx, #{}) ->
                ?assertNot(maps:is_key(principal_user_id, SenderCtx)),
                {ok, #{sender_uid => 200, recipient_uid => 101}}
            end
        ),
        ?assertMatch(
            {ok, #{sender_uid := 200}},
            msg_journal_enterprise_direct_intent:prepare_tx(conn, Ctx, Req, Witness)
        ),
        ?assertEqual(
            {error, invalid_credential},
            msg_journal_enterprise_direct_intent:prepare_tx(
                conn, Ctx, Req, Witness#{grant := Grant#{principal_user_id := 100}}
            )
        ),
        ?assertEqual(1, meck:num_calls(enterprise_message_logic, prepare_direct_tx, '_'))
    after
        meck:unload(Mods)
    end.

message_input_keeps_known_content_and_forbidden_fields_test_() ->
    pure_mock_fixture:isolated(fun message_input_keeps_known_content_and_forbidden_fields/0).

message_input_keeps_known_content_and_forbidden_fields() ->
    FreshName = <<"pg30_unknown_", (integer_to_binary(erlang:unique_integer([positive])))/binary>>,
    ?assertError(badarg, binary_to_existing_atom(FreshName)),
    ?assertEqual(
        #{action_params => #{}, system_name => <<"attempt">>, width => 48},
        enterprise_internal_request:message_input(#{
            <<"action_params">> => #{},
            <<"system_name">> => <<"attempt">>,
            <<"width">> => 48,
            FreshName => 1
        })
    ),
    ?assertError(badarg, binary_to_existing_atom(FreshName)).

enterprise_intent_wal_event_preserves_payload_and_origin_test_() ->
    pure_mock_fixture:isolated(fun enterprise_intent_wal_event_preserves_payload_and_origin/0).

enterprise_intent_wal_event_preserves_payload_and_origin() ->
    Payload = #{<<"content">> => <<"hello">>, <<"origin">> => #{<<"application_id">> => 7}},
    Intent = #{
        sender_uid => 100,
        recipient_uid => 101,
        msg_type => <<"text">>,
        payload => Payload,
        organization_id => 9,
        source_kind => application,
        source_id => 7,
        sender_kind => <<"application">>
    },
    {ok, Context} = msg_journal_enterprise_direct_intent:wal_context(
        Intent, <<"test-message">>, 1760000000000, 123
    ),
    {ok, Event} = msg_journal_writer:encode_enterprise_c2c(Context),
    ?assertMatch(
        #{event_type := <<"message.c2c.accepted">>, partition_key := <<"c2c:100:101">>}, Event
    ),
    {ok, Decoded} = msg_journal_c2c_event:decode(maps:get(payload, Event)),
    ?assertMatch(
        #{
            <<"enterprise_attribution">> := #{
                <<"row_id">> := 123,
                <<"organization_id">> := 9,
                <<"source_id">> := 7,
                <<"source_kind">> := <<"application">>
            }
        },
        Decoded
    ),
    ?assertEqual(
        {error, invalid_enterprise_attribution},
        msg_journal_writer:encode_enterprise_c2c(Context#{sender_did := <<"forged-device">>})
    ),
    ?assertEqual(
        Payload, jsone:decode(maps:get(<<"payload_json">>, Decoded), [{object_format, map}])
    ),
    ?assertEqual(
        {error, invalid_enterprise_event_context},
        msg_journal_enterprise_direct_intent:wal_context(
            Intent#{payload := #{}}, <<"test-message">>, 1760000000000, 123
        )
    ).

resource_grant_rebuilds_fresh_inline_payload_and_rejects_scope_change_test_() ->
    pure_mock_fixture:isolated(fun resource_grant_rebuilds_fresh_inline_payload_and_rejects_scope_change/0).

resource_grant_rebuilds_fresh_inline_payload_and_rejects_scope_change() ->
    Binding = #{credential_domain => integration_system, organization_id => 9, credential_id => 8},
    Expiry = erlang:system_time(millisecond) + 60000,
    Scope = {<<"human">>, <<"employee">>, <<"to">>, inline},
    Resource = #{
        credential_binding => Binding,
        resource_scope => Scope,
        sender_kind => <<"human">>,
        sender_uid => 100,
        recipient_uid => 101,
        source_kind => integration_system,
        source_id => 7,
        organization_id => 9,
        origin_extra => undefined,
        expires_at_ms => Expiry
    },
    Input = #{
        <<"sender_mode">> => <<"human">>,
        <<"sender_user_id">> => <<"employee">>,
        <<"recipient_user_id">> => <<"to">>,
        <<"msg_type">> => <<"text">>,
        <<"content">> => <<"new message">>
    },
    Sign = fun(Params) ->
        Request = #{
            method => <<"POST">>,
            path => <<"/api/internal/v1/messages/direct">>,
            query => <<>>,
            body => jsone:encode(Params),
            headers => #{<<"idempotency-key">> => <<"new-request">>}
        },
        {ok, Fingerprint} = enterprise_internal_request:signed_message_fingerprint(Request),
        {Request, #{
            binding => Binding,
            message_fingerprint => Fingerprint,
            grant => #{source_id => 7, expires_at_ms => Expiry}
        }}
    end,
    ?assertMatch(
        {ok, #{recipient_uid := 101, payload := #{<<"content">> := <<"new message">>}}},
        msg_journal_enterprise_direct_intent:reuse_grant(Sign(Input), Resource)
    ),
    lists:foreach(
        fun(Changed) ->
            ?assertEqual(
                {error, enterprise_resource_stale},
                msg_journal_enterprise_direct_intent:reuse_grant(Sign(Changed), Resource)
            )
        end,
        [
            Input#{<<"recipient_user_id">> := <<"other">>},
            Input#{<<"sender_user_id">> => <<"forged">>},
            Input#{<<"msg_type">> := <<"image">>, <<"object_key">> => <<"asset">>}
        ]
    ).

replicated_resource_grant_roundtrip_and_tamper_test_() ->
    pure_mock_fixture:isolated(fun replicated_resource_grant_roundtrip_and_tamper/0).

replicated_resource_grant_roundtrip_and_tamper() ->
    Binding = #{credential_domain => integration_system, organization_id => 9, credential_id => 8},
    Expiry = erlang:system_time(millisecond) + 60000,
    Rules = [
        {<<"enterprise-external-identities:9:integration_system:7">>, 3,
            <<"external-identity-bindings-v1">>},
        {<<"enterprise-account:101">>, 4, <<"active:0">>},
        {<<"organization-member:9:101">>, 5, <<"member">>}
    ],
    Lease = #{
        tenant => <<"isolated-resource">>,
        actor => 100,
        subject => 101,
        device => <<"enterprise-http:v1">>,
        session => <<1:256>>,
        aud => c2c_send,
        expires_at_ms => Expiry,
        issued_at_ms => Expiry - 60000,
        versions => #{
            actor => 1, device => 2, session => 3, subject => 4, forward => 5, reverse => 6
        }
    },
    Resource = #{
        credential_binding => Binding,
        resource_scope => {<<"human">>, <<"employee">>, <<"to">>, inline},
        sender_uid => 100,
        recipient_uid => 101,
        source_id => 7,
        origin_extra => undefined,
        resource_revisions => Rules,
        expires_at_ms => Expiry,
        route => {7, Lease}
    },
    Req = fun(Content) ->
        #{
            method => <<"POST">>,
            path => <<"/api/internal/v1/messages/direct">>,
            query => <<>>,
            body => jsone:encode(#{
                <<"sender_mode">> => <<"human">>,
                <<"sender_user_id">> => <<"employee">>,
                <<"recipient_user_id">> => <<"to">>,
                <<"msg_type">> => <<"text">>,
                <<"content">> => Content
            }),
            headers => #{<<"idempotency-key">> => Content}
        }
    end,
    Witness = fun(Request) ->
        {ok, Fingerprint} = enterprise_internal_request:signed_message_fingerprint(Request),
        #{
            binding => Binding,
            message_fingerprint => Fingerprint,
            grant => #{source_id => 7, expires_at_ms => Expiry},
            authority_revisions => [
                {<<"enterprise-credential-authority:integration_system:8">>, 1, <<1>>}
            ]
        }
    end,
    Env = application:get_env(imboy, journal_lease_tenant),
    ok = application:set_env(imboy, journal_lease_tenant, {dedicated, <<"isolated-resource">>}),
    Mods = [config_ds, imboy_journal],
    ok = meck:new(Mods, [non_strict]),
    try
        meck:expect(config_ds, env, fun(postgre_aes_key, _) -> binary:copy(<<"synthetic">>, 4) end),
        meck:expect(config_ds, env, fun(
            imboy, enterprise_internal_idempotency_ttl_seconds, Default
        ) ->
            Default
        end),
        meck:expect(imboy_journal, expiring_grant, fun(<<"isolated-resource">>, {read, Key}, _) ->
            {ok,
                case get(Key) of
                    undefined -> missing;
                    Value -> Value
                end, fixture}
        end),
        meck:expect(imboy_journal, publish_enterprise_resource, fun(
            <<"isolated-resource">>,
            #{key := Key, expected := missing, expires_at_ms := Expires, value := Blob},
            _
        ) ->
            ?assert(byte_size(Blob) =< 1024),
            put(Key, {grant, Expires, Blob}),
            put(test_resource_key, Key),
            {ok, ok, fixture}
        end),
        Before = Req(<<"old">>),
        After = Req(<<"fresh">>),
        ok = msg_journal_enterprise_direct_resource:publish_committed(
            Before, Witness(Before), Resource, 500
        ),
        ?assertMatch(
            {ok, #{
                payload := #{<<"content">> := <<"fresh">>},
                resource_revisions := Rules,
                route := {7, Lease}
            }},
            msg_journal_enterprise_direct_resource:read(After, Witness(After), 500)
        ),
        Key = erase(test_resource_key),
        {grant, Expiry, <<First, Rest/binary>>} = erase(Key),
        put(Key, {grant, Expiry, <<(First bxor 1), Rest/binary>>}),
        ?assertEqual(
            {error, security_gate_closed},
            msg_journal_enterprise_direct_resource:read(After, Witness(After), 500)
        ),
        erase(Key),
        GroupReq = fun(Group, Content) ->
            (Req(Content))#{
                path :=
                    <<"/api/internal/v1/groups/", (integer_to_binary(Group))/binary, "/messages">>,
                body := jsone:encode(#{
                    <<"sender_mode">> => <<"human">>,
                    <<"sender_user_id">> => <<"employee">>,
                    <<"msg_type">> => <<"text">>,
                    <<"content">> => Content
                })
            }
        end,
        GroupResource = (maps:without([recipient_uid, origin_extra], Resource))#{
            group_id => 19,
            resource_scope := {<<"human">>, <<"employee">>, {group, 19}, inline}
        },
        FirstGroup = GroupReq(19, <<"first">>),
        LaterGroup = GroupReq(19, <<"later">>),
        OtherGroup = GroupReq(20, <<"later">>),
        ok = msg_journal_enterprise_direct_resource:publish_committed(
            FirstGroup, Witness(FirstGroup), GroupResource, 500
        ),
        ?assertMatch(
            {ok, #{group_id := 19, payload := #{<<"content">> := <<"later">>}}},
            msg_journal_enterprise_direct_resource:read(LaterGroup, Witness(LaterGroup), 500)
        ),
        ?assertEqual(
            {error, enterprise_resource_cache_miss},
            msg_journal_enterprise_direct_resource:read(OtherGroup, Witness(OtherGroup), 500)
        ),
        ChannelReq = fun(Content) ->
            (GroupReq(19, Content))#{path := <<"/api/internal/v1/channels/19/messages">>}
        end,
        FirstChannel = ChannelReq(<<"channel-first">>),
        LaterChannel = ChannelReq(<<"channel-later">>),
        ?assertEqual(
            {error, enterprise_resource_cache_miss},
            msg_journal_enterprise_direct_resource:read(FirstChannel, Witness(FirstChannel), 500)
        ),
        GroupKey = erase(test_resource_key),
        ChannelResource = (maps:remove(group_id, GroupResource))#{
            channel_id => 19,
            resource_scope := {<<"human">>, <<"employee">>, {channel, 19}, inline}
        },
        ok = msg_journal_enterprise_direct_resource:publish_committed(
            FirstChannel, Witness(FirstChannel), ChannelResource, 500
        ),
        ?assertMatch(
            {ok, #{channel_id := 19, payload := #{<<"content">> := <<"channel-later">>}}},
            msg_journal_enterprise_direct_resource:read(LaterChannel, Witness(LaterChannel), 500)
        ),
        erase(erase(test_resource_key)),
        erase(GroupKey)
    after
        meck:unload(Mods),
        case Env of
            {ok, Old} -> application:set_env(imboy, journal_lease_tenant, Old);
            undefined -> application:unset_env(imboy, journal_lease_tenant)
        end
    end.

resource_warm_transaction_failure_does_not_publish_test_() ->
    pure_mock_fixture:isolated(fun resource_warm_transaction_failure_does_not_publish/0).

resource_warm_transaction_failure_does_not_publish() ->
    lists:foreach(
        fun assert_resource_warm_rollback/1,
        [
            <<"/api/internal/v1/messages/direct">>,
            <<"/api/internal/v1/groups/19/messages">>,
            <<"/api/internal/v1/channels/19/messages">>
        ]
    ).

assert_resource_warm_rollback(Path) ->
    Request = #{
        method => <<"POST">>,
        path => Path,
        query => <<>>,
        body => <<"{}">>,
        headers => #{}
    },
    Mods = [
        msg_journal_enterprise_credential_reader,
        enterprise_internal_signature,
        enterprise_internal_auth,
        msg_journal_enterprise_direct_intent,
        elib_pg,
        imboy_journal
    ],
    ok = meck:new(Mods, [non_strict]),
    try
        meck:expect(
            msg_journal_enterprise_credential_reader,
            read_verified,
            fun(Tested, _) when Tested =:= Request -> {ok, #{fixture => witness}} end
        ),
        meck:expect(enterprise_internal_signature, parse, fun(#{}, _) ->
            {ok, #{fixture => signed}}
        end),
        meck:expect(
            enterprise_internal_auth,
            with_signed_authority_tx,
            fun(
                conn,
                <<"POST">>,
                SignedPath,
                <<>>,
                <<"{}">>,
                #{fixture := signed, headers := #{}},
                Use
            ) when SignedPath =:= Path ->
                Use(#{fixture => ctx}, <<"synthetic">>, null)
            end
        ),
        meck:expect(
            msg_journal_enterprise_direct_intent,
            prepare_grant_tx,
            fun(conn, #{fixture := ctx}, Tested, #{fixture := witness}) when Tested =:= Request ->
                {ok, #{fixture => prepared}}
            end
        ),
        meck:expect(
            msg_journal_enterprise_direct_intent,
            prepare_target_grant_tx,
            fun(conn, #{fixture := ctx}, Tested, #{fixture := witness}) when Tested =:= Request ->
                {ok, #{fixture => prepared}}
            end
        ),
        meck:expect(elib_pg, with_tx, fun(Body) ->
            {ok, #{fixture := prepared}} = Body(conn),
            {rollback, commit_failure}
        end),
        meck:expect(imboy_journal, expiring_grant, fun(_, _, _) ->
            erlang:error(unexpected_publish)
        end),
        ?assertEqual(
            {error, commit_failure}, msg_journal_enterprise_direct_resource:warm(Request, 500)
        ),
        ?assertEqual(0, meck:num_calls(imboy_journal, expiring_grant, '_')),
        ?assertEqual(0, meck:num_calls(imboy_journal, publish_enterprise_resource, '_'))
    after
        meck:unload(Mods)
    end.

enterprise_send_binds_receipt_and_rejects_mismatched_lease_test_() ->
    pure_mock_fixture:isolated(fun enterprise_send_binds_receipt_and_rejects_mismatched_lease/0).

enterprise_send_binds_receipt_and_rejects_mismatched_lease() ->
    Request = #{
        method => <<"POST">>, path => <<"/api/internal/v1/messages/direct">>, headers => #{}
    },
    Fingerprint = <<1:256>>,
    Rules = [{<<"resource">>, 1, <<1>>}],
    Witness = #{
        organization_id => 9,
        grant_key => <<"credential">>,
        binding => #{
            credential_domain => integration_system, organization_id => 9, credential_id => 8
        },
        grant => #{source_id => 7}
    },
    Intent = #{
        sender_uid => 100,
        recipient_uid => 101,
        msg_type => <<"text">>,
        payload => #{<<"content">> => <<"body">>, <<"origin">> => #{}},
        source_kind => integration_system,
        source_id => 7,
        organization_id => 9,
        sender_kind => <<"human">>,
        expires_at_ms => erlang:system_time(millisecond) + 60000,
        receipt => #{key => <<"receipt">>},
        resource_revisions => Rules,
        message_fingerprint => Fingerprint
    },
    Lease = #{
        tenant => <<"isolated-send">>,
        actor => 100,
        subject => 101,
        expires_at_ms => erlang:system_time(millisecond) + 60000
    },
    Env = application:get_env(imboy, journal_lease_tenant),
    ok = application:set_env(imboy, journal_lease_tenant, {dedicated, <<"isolated-send">>}),
    Mods = [
        msg_journal_enterprise_credential_reader,
        msg_journal_enterprise_credential_warm,
        msg_journal_enterprise_direct_resource,
        imboy_journal,
        elib_tsid,
        elib_uuid,
        enterprise_internal_auth,
        elib_async,
        imboy_syn,
        msg_journal_c2c_delivery
    ],
    ok = meck:new(Mods, [non_strict]),
    try
        meck:expect(elib_async, async, fun(Fun) ->
            Fun(),
            self()
        end),
        meck:expect(
            msg_journal_c2c_delivery,
            after_enterprise_append,
            fun(<<"isolated-send">>, {<<"allocated-id">>, <<"c2c:100:101">>, 1}) ->
                {error, unavailable}
            end
        ),
        meck:expect(imboy_syn, notify_offline_pull, fun(101, notify_wal_offline_pull) -> ok end),
        meck:expect(
            msg_journal_enterprise_credential_reader,
            read_verified,
            fun(Tested, _) when Tested =:= Request -> {ok, Witness} end
        ),
        meck:expect(msg_journal_enterprise_credential_warm, read_admitted, fun(Tested, _) when
            Tested =:= Request
        ->
            {ok, Witness}
        end),
        meck:expect(
            msg_journal_enterprise_direct_resource,
            read,
            fun(Tested, TestWitness, _) when Tested =:= Request, TestWitness =:= Witness ->
                {ok, Intent#{route => {9, Lease}}}
            end
        ),
        meck:expect(
            enterprise_internal_auth,
            decide,
            fun(<<"POST">>, <<"/api/internal/v1/messages/direct">>, #{}, Authenticate) ->
                {ok, Ctx} = Authenticate(),
                ?assertMatch(
                    #{integration_system_id := 7, organization_id := 9, credential_id := 8}, Ctx
                ),
                {ok, Ctx}
            end
        ),
        meck:expect(elib_tsid, generate, fun(msg_c2c) -> 123 end),
        meck:expect(elib_uuid, gen_v7, fun() -> <<"allocated-id">> end),
        meck:expect(
            imboy_journal,
            enterprise_receipt_cutover,
            fun(<<"isolated-send">>, status, _) -> {ok, {ready, 7, 0, <<>>}, fixture} end
        ),
        meck:expect(
            imboy_journal,
            expiring_grant,
            fun(<<"isolated-send">>, {put, Key, missing, _, Digest}, _) ->
                put(published_event_grant, {Key, Digest}),
                {ok, ok, fixture}
            end
        ),
        meck:expect(
            imboy_journal,
            append_enterprise_c2c,
            fun(
                Event,
                9,
                TestedLease,
                #{resource_grant_key := Key, receipt := #{response := Response}} = Auth,
                _
            ) when
                TestedLease =:= Lease
            ->
                {ok, Key, Digest} = imboy_journal_expiring_grant:enterprise_resource_binding(
                    Auth, Event
                ),
                ?assertEqual({Key, Digest}, erase(published_event_grant)),
                ?assertMatch(
                    #{<<"msg_id">> := <<"allocated-id">>, <<"webhook_resource_id">> := 123},
                    jsone:decode(maps:get(response_body, Response), [{object_format, map}])
                ),
                {ok, {ok, committed, Response, {<<"allocated-id">>, <<"c2c:100:101">>, 1}}, fixture}
            end
        ),
        ?assertEqual(
            {error, invalid_enterprise_resource},
            msg_journal_enterprise_direct_send:send(Request, 9, Lease#{subject := 102}, 500)
        ),
        ?assertEqual(0, meck:num_calls(imboy_journal, expiring_grant, '_')),
        ?assertMatch(
            {ok, new, #{resource_id := 123}, {<<"allocated-id">>, _, 1}},
            msg_journal_enterprise_direct_send:send(Request, 500)
        ),
        ?assertEqual(
            1, meck:num_calls(imboy_syn, notify_offline_pull, [101, notify_wal_offline_pull])
        ),
        meck:expect(msg_journal_enterprise_direct_resource, read, fun(_, _, _) ->
            case get(test_route_warmed) of
                true -> {ok, Intent#{route => {9, Lease}}};
                _ -> {error, enterprise_resource_cache_miss}
            end
        end),
        meck:expect(msg_journal_enterprise_direct_resource, warm_for_send, fun(
            Tested, TestedWitness, _
        ) when
            Tested =:= Request, TestedWitness =:= Witness
        ->
            put(test_route_warmed, true),
            ok
        end),
        ?assertMatch(
            {ok, new, #{resource_id := 123}, _},
            msg_journal_enterprise_direct_send:send(Request, 500)
        ),
        erase(test_route_warmed),
        meck:expect(msg_journal_enterprise_direct_resource, warm_for_send, fun(_, _, _) ->
            {error, pg_unavailable}
        end),
        Appends = meck:num_calls(imboy_journal, append_enterprise_c2c, '_'),
        ?assertEqual(
            {error, pg_unavailable}, msg_journal_enterprise_direct_send:send(Request, 500)
        ),
        ?assertEqual(Appends, meck:num_calls(imboy_journal, append_enterprise_c2c, '_')),
        ok = meck:expect(
            msg_journal_enterprise_direct_resource, read, 3, {ok, Intent#{route => {9, Lease}}}
        ),
        Response = #{resource_id => 123},
        ok = meck:expect(
            imboy_journal, append_enterprise_c2c, 5, {ok, {ok, duplicate, Response}, fixture}
        ),
        Wakeups = meck:num_calls(imboy_syn, notify_offline_pull, 2),
        ?assertEqual(
            {ok, duplicate, Response}, msg_journal_enterprise_direct_send:send(Request, 500)
        ),
        ?assertEqual(Wakeups, meck:num_calls(imboy_syn, notify_offline_pull, 2))
    after
        meck:unload(Mods),
        case Env of
            {ok, Old} -> application:set_env(imboy, journal_lease_tenant, Old);
            undefined -> application:unset_env(imboy, journal_lease_tenant)
        end
    end.

%% 历史应用代发测试已收敛为系统来源：企业来源消息此前只落 WAL、不触发在线投递；
%% 现在与 human 走同一条 after_enterprise_append 链。
enterprise_system_send_notifies_recipient_test_() ->
    pure_mock_fixture:isolated(fun enterprise_system_send_notifies_recipient/0).

enterprise_system_send_notifies_recipient() ->
    Request = #{
        method => <<"POST">>, path => <<"/api/internal/v1/messages/direct">>, headers => #{}
    },
    Witness = #{
        organization_id => 9,
        grant_key => <<"credential">>,
        binding => #{
            credential_domain => integration_system, organization_id => 9, credential_id => 8
        },
        grant => #{source_id => 7}
    },
    Lease = #{
        tenant => <<"isolated-send">>,
        actor => 100,
        subject => 101,
        expires_at_ms => erlang:system_time(millisecond) + 60000
    },
    Resource = #{
        sender_uid => 100,
        recipient_uid => 101,
        msg_type => <<"text">>,
        payload => #{<<"content">> => <<"body">>, <<"origin">> => #{}},
        source_kind => integration_system,
        source_id => 7,
        organization_id => 9,
        sender_kind => <<"system">>,
        expires_at_ms => erlang:system_time(millisecond) + 60000,
        receipt => #{key => <<"receipt">>},
        resource_revisions => [{<<"resource">>, 1, <<1>>}],
        message_fingerprint => <<1:256>>,
        route => {9, Lease}
    },
    Env = application:get_env(imboy, journal_lease_tenant),
    ok = application:set_env(imboy, journal_lease_tenant, {dedicated, <<"isolated-send">>}),
    Mods = [
        msg_journal_enterprise_credential_warm,
        msg_journal_enterprise_direct_resource,
        imboy_journal,
        elib_tsid,
        elib_uuid,
        enterprise_internal_auth,
        elib_async,
        msg_journal_c2c_delivery
    ],
    ok = meck:new(Mods, [non_strict]),
    try
        meck:expect(elib_async, async, fun(Fun) ->
            Fun(),
            self()
        end),
        meck:expect(msg_journal_c2c_delivery, after_enterprise_append, fun(_, _) ->
            {ok, {online_routes, 1}}
        end),
        meck:expect(msg_journal_enterprise_credential_warm, read_admitted, fun(_, _) ->
            {ok, Witness}
        end),
        meck:expect(msg_journal_enterprise_direct_resource, read, fun(_, _, _) ->
            {ok, Resource}
        end),
        meck:expect(
            enterprise_internal_auth,
            decide,
            fun(<<"POST">>, <<"/api/internal/v1/messages/direct">>, #{}, Authenticate) ->
                {ok, Ctx} = Authenticate(),
                {ok, Ctx}
            end
        ),
        meck:expect(elib_tsid, generate, fun(msg_c2c) -> 123 end),
        meck:expect(elib_uuid, gen_v7, fun() -> <<"allocated-id">> end),
        meck:expect(imboy_journal, enterprise_receipt_cutover, fun(_, status, _) ->
            {ok, {ready, 7, 0, <<>>}, fixture}
        end),
        meck:expect(imboy_journal, expiring_grant, fun(_, _, _) -> {ok, ok, fixture} end),
        meck:expect(imboy_journal, append_enterprise_c2c, fun(
            _, _, _, #{receipt := #{response := Response}}, _
        ) ->
            {ok, {ok, committed, Response, {<<"allocated-id">>, <<"c2c:100:101">>, 1}}, fixture}
        end),
        ?assertMatch(
            {ok, new, #{resource_id := 123}, {<<"allocated-id">>, _, 1}},
            msg_journal_enterprise_direct_send:send(Request, 500)
        ),
        ?assertEqual(
            1,
            meck:num_calls(
                msg_journal_c2c_delivery,
                after_enterprise_append,
                [<<"isolated-send">>, {<<"allocated-id">>, <<"c2c:100:101">>, 1}]
            )
        )
    after
        meck:unload(Mods),
        case Env of
            {ok, Old} -> application:set_env(imboy, journal_lease_tenant, Old);
            undefined -> application:unset_env(imboy, journal_lease_tenant)
        end
    end.

%% 切换到 Journal 后凭证授权此前没有任何生产入口（warm_tx/7 零调用）。惰性准入：
%% Journal 里没有可用授权时，按 PG 复核同一个已签名请求并发布授权；发送 nonce 不被
%% 准入占用（只由最后的 Ra 追加消费），之后 Journal 仍是唯一权威。
cold_credential_is_admitted_from_pg_without_reserving_the_nonce_test_() ->
    pure_mock_fixture:isolated(fun cold_credential_is_admitted_from_pg_without_reserving_the_nonce/0).

cold_credential_is_admitted_from_pg_without_reserving_the_nonce() ->
    Request = signed_direct_request(),
    Signed = #{
        credential_domain => integration_system,
        headers => #{<<"x-imboy-organization">> => <<"org">>}
    },
    Witness = #{admitted => true},
    Env = application:get_env(imboy, journal_lease_tenant),
    ok = application:set_env(imboy, journal_lease_tenant, {dedicated, <<"admission">>}),
    Mods = [
        msg_journal_enterprise_credential_reader,
        elib_pg,
        enterprise_internal_signature,
        enterprise_internal_auth,
        enterprise_internal_signature_repo,
        msg_journal_enterprise_nonce,
        enterprise_application_directory_revision,
        enterprise_binding_revision,
        journal_revision_guard,
        msg_journal_organization_lifecycle_revision,
        msg_journal_enterprise_credential,
        imboy_journal
    ],
    ok = meck:new(Mods, [non_strict]),
    try
        put(admission_reads, [{error, credential_grant_missing}, {ok, Witness}]),
        ok = meck:expect(
            msg_journal_enterprise_credential_reader, read_verified, fun admission_read/2
        ),
        ok = meck:expect(elib_pg, with_tx, fun(Body) -> Body(conn) end),
        ok = meck:expect(enterprise_internal_signature, parse, fun(#{}, _) -> {ok, Signed} end),
        ok = meck:expect(enterprise_internal_auth, organization_target, fun(_) ->
            {ok, <<"org">>}
        end),
        ok = meck:expect(enterprise_binding_revision, verified_tx, fun(conn, 7, <<"org">>) ->
            {ok, {<<"binding-key">>, 4, <<1, 9:64, 0:64>>}, 9, null}
        end),
        ok = meck:expect(enterprise_internal_auth, with_unreserved_authority_tx, fun(
            conn, <<"POST">>, _Path, <<>>, <<"{}">>, #{headers := #{}}, Use
        ) ->
            Use(
                #{
                    source_kind => integration_system,
                    source_id => 7,
                    credential_id => 8,
                    organization_id => 9
                },
                <<"secret">>,
                null
            )
        end),
        ok = meck:expect(enterprise_internal_signature_repo, authority_tx, fun(conn) ->
            {ok, {ra, 3}}
        end),
        ok = meck:expect(msg_journal_enterprise_nonce, check_ready_epoch, fun(3, _) -> ok end),
        ok = meck:expect(enterprise_application_directory_revision, verified_target_tx, fun(
            conn, _, undefined
        ) ->
            {ok, 2, null, 0}
        end),
        ok = meck:expect(journal_revision_guard, verified_revision_tx, fun(conn, _, _) ->
            {ok, 4, <<1>>}
        end),
        ok = meck:expect(msg_journal_organization_lifecycle_revision, verified_tx, fun(conn, 9) ->
            {ok, 5}
        end),
        ok = meck:expect(msg_journal_enterprise_credential, wire_key, fun(_) ->
            {ok, <<"wire-key">>}
        end),
        ok = meck:expect(msg_journal_enterprise_credential, seal_wire, fun(_, _, _, _, _, _, _, _) ->
            {ok, <<"sealed">>}
        end),
        ok = meck:expect(imboy_journal, expiring_grant, fun
            (<<"admission">>, {read, <<"wire-key">>}, _) ->
                {ok, missing, leader};
            (<<"admission">>, {put, <<"wire-key">>, missing, _, <<"sealed">>}, _) ->
                put(admission_published, true),
                {ok, ok, leader}
        end),
        ?assertEqual(
            {ok, Witness}, msg_journal_enterprise_credential_warm:read_admitted(Request, 500)
        ),
        ?assertEqual(true, get(admission_published)),
        %% 发送 nonce 没有被准入占用：只走了不预留的校验入口，且只进了一次 PG 事务。
        ?assertEqual(
            1, meck:num_calls(enterprise_internal_auth, with_unreserved_authority_tx, '_')
        ),
        ?assertEqual(0, meck:num_calls(enterprise_internal_auth, with_signed_authority_tx, '_')),
        ?assertEqual(1, meck:num_calls(elib_pg, with_tx, '_')),
        ?assertEqual(
            2, meck:num_calls(msg_journal_enterprise_credential_reader, read_verified, '_')
        ),
        %% 企业群/频道代发（INT-10、INT-50）走同一个准入入口。
        lists:foreach(
            fun(Path) ->
                put(admission_reads, [{error, credential_grant_missing}, {ok, Witness}]),
                ?assertEqual(
                    {ok, Witness},
                    msg_journal_enterprise_credential_warm:read_admitted(
                        Request#{path := Path}, 500
                    )
                )
            end,
            [
                <<"/api/internal/v1/groups/19/messages">>,
                <<"/api/internal/v1/channels/19/messages">>
            ]
        ),
        ?assertEqual(3, meck:num_calls(elib_pg, with_tx, '_')),
        ?assertEqual(
            6, meck:num_calls(msg_journal_enterprise_credential_reader, read_verified, '_')
        )
    after
        erase(admission_reads),
        erase(admission_published),
        meck:unload(Mods),
        case Env of
            {ok, Old} -> application:set_env(imboy, journal_lease_tenant, Old);
            undefined -> application:unset_env(imboy, journal_lease_tenant)
        end
    end.

%% 授权缺失/漂移之外的状态不进 PG；准入的各类结局如何落到调用方。
credential_refresh_outcomes_test_() ->
    pure_mock_fixture:isolated(fun credential_refresh_outcomes/0).

credential_refresh_outcomes() ->
    Request = signed_direct_request(),
    Witness = #{admitted => true},
    Env = application:get_env(imboy, journal_lease_tenant),
    ok = application:set_env(imboy, journal_lease_tenant, {dedicated, <<"admission">>}),
    Mods = [msg_journal_enterprise_credential_reader, elib_pg],
    ok = meck:new(Mods, [non_strict]),
    try
        Run =
            fun(Reads, Transaction) ->
                put(admission_reads, Reads),
                meck:reset(msg_journal_enterprise_credential_reader),
                meck:reset(elib_pg),
                ok = meck:expect(
                    msg_journal_enterprise_credential_reader, read_verified, fun admission_read/2
                ),
                ok = meck:expect(
                    elib_pg,
                    with_tx,
                    fun
                        (_) when is_function(Transaction, 0) -> Transaction();
                        (_) -> Transaction
                    end
                ),
                Outcome = msg_journal_enterprise_credential_warm:read_admitted(Request, 500),
                #{
                    result => Outcome,
                    reads => meck:num_calls(
                        msg_journal_enterprise_credential_reader, read_verified, '_'
                    ),
                    transactions => meck:num_calls(elib_pg, with_tx, '_')
                }
            end,
        %% 授权有效：全程不碰 PG。
        ?assertEqual(
            #{result => {ok, Witness}, reads => 1, transactions => 0},
            Run([{ok, Witness}], ok)
        ),
        %% 授权钉住的修订已移动：同样走惰性准入。
        ?assertEqual(
            #{result => {ok, Witness}, reads => 2, transactions => 1},
            Run([{error, credential_grant_stale}, {ok, Witness}], ok)
        ),
        %% 并发竞争：本请求的发布没成功，但另一请求已发布，以第二次读为准。
        ?assertEqual(
            #{result => {ok, Witness}, reads => 2, transactions => 1},
            Run([{error, credential_grant_missing}, {ok, Witness}], {rollback, cas_lost})
        ),
        %% PG 判定凭证本身不可用：直接拒绝，不再读第二次。
        ?assertEqual(
            #{result => {error, invalid_credential}, reads => 1, transactions => 1},
            Run([{error, credential_grant_missing}], {error, invalid_credential})
        ),
        %% PG 不可用：原样返回失败原因，不发布任何授权。
        ?assertEqual(
            #{result => {error, no_connection}, reads => 2, transactions => 1},
            Run(
                [{error, credential_grant_missing}, {error, credential_grant_missing}],
                {error, no_connection}
            )
        ),
        %% 准入成功但读回仍不可用（例如 Ra 侧未就绪）：以读回为准。
        ?assertEqual(
            #{result => {error, security_gate_closed}, reads => 2, transactions => 1},
            Run(
                [{error, credential_grant_missing}, {error, security_gate_closed}],
                {rollback, not_ready}
            )
        ),
        %% 准入事务体自身抛出异常：回滚后关闸，不打死请求进程。
        ?assertEqual(
            #{result => {error, security_gate_closed}, reads => 2, transactions => 1},
            Run(
                [{error, credential_grant_missing}, {error, credential_grant_missing}],
                fun() -> error(admission_defect) end
            )
        ),
        %% Journal 自身失败与签名错误：关闸/原样返回，不进 PG。
        ?assertEqual(
            #{result => {error, security_gate_closed}, reads => 1, transactions => 0},
            Run([{error, security_gate_closed}], ok)
        ),
        ?assertEqual(
            #{result => {error, invalid_credential}, reads => 1, transactions => 0},
            Run([{error, invalid_credential}], ok)
        )
    after
        erase(admission_reads),
        meck:unload(Mods),
        case Env of
            {ok, Old} -> application:set_env(imboy, journal_lease_tenant, Old);
            undefined -> application:unset_env(imboy, journal_lease_tenant)
        end
    end.

%% reader 把"只有 PG 能裁决"的两种状态单列出来，其余失败保持原样。
credential_reader_names_the_states_postgresql_can_decide_test_() ->
    pure_mock_fixture:isolated(fun credential_reader_names_the_states_postgresql_can_decide/0).

credential_reader_names_the_states_postgresql_can_decide() ->
    Now = erlang:system_time(millisecond),
    Request = signed_direct_request(),
    Signed = #{
        credential_domain => integration_system,
        headers => #{},
        nonce => <<"n">>,
        seconds => 1
    },
    Binding = #{credential_domain => integration_system, organization_id => 9, credential_id => 8},
    Grant = #{signing_secret => <<"secret">>, expires_at_ms => Now + 60000, source_id => 7},
    Lease = #{tenant => <<"reader">>, actor => 100, subject => 101, expires_at_ms => Now + 60000},
    CredentialKey = enterprise_credential_revision:key(integration_system, 8),
    Resolved = #{
        CredentialKey => {resolved, 4, <<1>>},
        enterprise_source_revision:key(integration_system, 7) => {resolved, 6, <<1>>},
        msg_journal_organization_lifecycle_revision:key(9) => {resolved, 5, <<"active">>},
        enterprise_binding_revision:key(7, <<"org">>) => {resolved, 2, <<1, 9:64, 0:64>>}
    },
    Env = application:get_env(imboy, journal_lease_tenant),
    ok = application:set_env(imboy, journal_lease_tenant, {dedicated, <<"reader">>}),
    Mods = [
        enterprise_internal_signature,
        enterprise_internal_request,
        msg_journal_enterprise_credential,
        msg_journal_enterprise_nonce,
        imboy_journal,
        msg_journal_enterprise_direct_resource,
        elib_pg
    ],
    ok = meck:new(Mods, [non_strict]),
    try
        meck:expect(enterprise_internal_signature, parse, fun(#{}, _) -> {ok, Signed} end),
        meck:expect(enterprise_internal_signature, verify, fun(_, _, _, _, _, _) -> true end),
        meck:expect(enterprise_internal_signature, canonical, fun(_, _, _, _, _) ->
            <<"canonical">>
        end),
        meck:expect(enterprise_internal_request, signed_message_fingerprint, fun(_) ->
            {ok, <<1:32>>}
        end),
        meck:expect(msg_journal_enterprise_nonce, check_ready_epoch, fun(_, _) -> ok end),
        meck:expect(msg_journal_enterprise_nonce, nonce_key, fun(_, _, _) -> <<"nonce-key">> end),
        meck:expect(msg_journal_enterprise_credential, wire_key, fun(_) -> {ok, <<"wire-key">>} end),
        meck:expect(msg_journal_enterprise_credential, open_wire, fun(_, _, _, _) ->
            {ok, Binding, Grant, 3, 4, 6, 5, {2, 0}, 0}
        end),
        Read =
            fun() ->
                msg_journal_enterprise_credential_reader:read_verified(Request, 500)
            end,
        %% 没有可用授权：交给惰性准入。
        ok = meck:expect(imboy_journal, expiring_grant, fun(_, {read, <<"wire-key">>}, _) ->
            {ok, missing, leader}
        end),
        ?assertEqual({error, credential_grant_missing}, Read()),
        %% Journal 不可用：关闸，不进 PG。
        ok = meck:expect(imboy_journal, expiring_grant, fun(_, _, _) ->
            {error, {journal_unavailable, leader}}
        end),
        ?assertEqual({error, security_gate_closed}, Read()),
        %% 有授权但钉住的凭证修订已移动。
        ok = meck:expect(imboy_journal, expiring_grant, fun(_, {read, <<"wire-key">>}, _) ->
            {ok, {grant, Now + 60000, <<"value">>}, leader}
        end),
        Moved = Resolved#{CredentialKey => {resolved, 9, <<1>>}},
        ok = meck:expect(imboy_journal, revision_fence, fun(_, {read_many, _}, _) ->
            {ok, {ok, Moved}, leader}
        end),
        ?assertEqual({error, credential_grant_stale}, Read()),
        %% 修订尚未解析（变更进行中）：关闸。
        Pending = Resolved#{CredentialKey => pending},
        ok = meck:expect(imboy_journal, revision_fence, fun(_, {read_many, _}, _) ->
            {ok, {ok, Pending}, leader}
        end),
        ?assertEqual({error, security_gate_closed}, Read()),
        %% PG-free 入口对外维持原来的两种回答，且不触碰 PG。
        ok = meck:expect(imboy_journal, revision_fence, fun(_, {read_many, _}, _) ->
            {ok, {ok, Moved}, leader}
        end),
        ?assertEqual(
            {error, invalid_credential},
            msg_journal_enterprise_direct_send:send(Request, 9, Lease, 500)
        ),
        ok = meck:expect(imboy_journal, expiring_grant, fun(_, {read, <<"wire-key">>}, _) ->
            {ok, missing, leader}
        end),
        ?assertEqual(
            {error, security_gate_closed},
            msg_journal_enterprise_direct_send:send(Request, 9, Lease, 500)
        ),
        ?assertEqual(0, meck:num_calls(elib_pg, '_', '_')),
        %% 修订一致：放行到见证。
        ok = meck:expect(imboy_journal, expiring_grant, fun(_, {read, <<"wire-key">>}, _) ->
            {ok, {grant, Now + 60000, <<"value">>}, leader}
        end),
        ok = meck:expect(imboy_journal, revision_fence, fun(_, {read_many, _}, _) ->
            {ok, {ok, Resolved}, leader}
        end),
        ?assertMatch({ok, #{binding := Binding}}, Read())
    after
        meck:unload(Mods),
        case Env of
            {ok, Old} -> application:set_env(imboy, journal_lease_tenant, Old);
            undefined -> application:unset_env(imboy, journal_lease_tenant)
        end
    end.

signed_direct_request() ->
    #{
        method => <<"POST">>,
        path => <<"/api/internal/v1/messages/direct">>,
        query => <<>>,
        body => <<"{}">>,
        headers => #{<<"x-imboy-organization">> => <<"org">>}
    }.

%% 按进程字典里的队列依次给出读结果；队列耗尽即让用例失败。
admission_read(_Tested, _) ->
    case get(admission_reads) of
        [Next | Rest] ->
            put(admission_reads, Rest),
            Next;
        _ ->
            error(admission_reads_exhausted)
    end.

%% 已备路由钉住的修订发生移动（如身份映射写入）后，Ra 在追加前拒绝该路由。
%% 同一个已签名请求在重新备路由后重试一次：拒绝发生在任何追加之前，nonce 未被消费。
stale_direct_route_is_provisioned_once_before_failing_test_() ->
    pure_mock_fixture:isolated(fun stale_direct_route_is_provisioned_once_before_failing/0).

stale_direct_route_is_provisioned_once_before_failing() ->
    Now = erlang:system_time(millisecond),
    Request = #{
        method => <<"POST">>, path => <<"/api/internal/v1/messages/direct">>, headers => #{}
    },
    Witness = #{
        organization_id => 9,
        grant_key => <<"credential">>,
        binding => #{credential_domain => application, organization_id => 9, credential_id => 8},
        grant => #{source_id => 7}
    },
    Lease = #{
        tenant => <<"isolated-stale">>,
        actor => 100,
        subject => 101,
        expires_at_ms => Now + 60000
    },
    Resource = #{
        sender_uid => 100,
        recipient_uid => 101,
        msg_type => <<"text">>,
        payload => #{<<"content">> => <<"body">>, <<"origin">> => #{}},
        source_kind => application,
        source_id => 7,
        organization_id => 9,
        sender_kind => <<"application">>,
        expires_at_ms => Now + 60000,
        receipt => #{key => <<"receipt">>},
        resource_revisions => [{<<"resource">>, 1, <<1>>}],
        message_fingerprint => <<1:256>>,
        route => {9, Lease}
    },
    Stale = {error, enterprise_resource_stale},
    Env = application:get_env(imboy, journal_lease_tenant),
    ok = application:set_env(imboy, journal_lease_tenant, {dedicated, <<"isolated-stale">>}),
    Mods = [
        msg_journal_enterprise_credential_warm,
        msg_journal_enterprise_direct_resource,
        imboy_journal,
        elib_tsid,
        elib_uuid,
        enterprise_internal_auth,
        elib_async,
        msg_journal_c2c_delivery
    ],
    ok = meck:new(Mods, [non_strict]),
    try
        meck:expect(elib_async, async, fun(Fun) ->
            Fun(),
            self()
        end),
        meck:expect(msg_journal_c2c_delivery, after_enterprise_append, fun(_, _) ->
            {ok, {online_routes, 1}}
        end),
        meck:expect(msg_journal_enterprise_credential_warm, read_admitted, fun(_, _) ->
            {ok, Witness}
        end),
        meck:expect(msg_journal_enterprise_direct_resource, read, fun(_, _, _) ->
            {ok, Resource}
        end),
        meck:expect(enterprise_internal_auth, decide, fun(_, _, _, Authenticate) ->
            Authenticate()
        end),
        meck:expect(elib_tsid, generate, fun(msg_c2c) -> 123 end),
        meck:expect(elib_uuid, gen_v7, fun() -> <<"allocated-id">> end),
        meck:expect(imboy_journal, enterprise_receipt_cutover, fun(_, status, _) ->
            {ok, {ready, 7, 0, <<>>}, fixture}
        end),
        meck:expect(imboy_journal, expiring_grant, fun(_, _, _) -> {ok, ok, fixture} end),
        ok = meck:expect(imboy_journal, append_enterprise_c2c, fun(_, _, _, _, _) -> Stale end),
        %% 备路由失败：原样返回失败原因，不再追加。
        ok = meck:expect(msg_journal_enterprise_direct_resource, warm_for_send, fun(_, _, _) ->
            {error, no_connection}
        end),
        ?assertEqual({error, no_connection}, msg_journal_enterprise_direct_send:send(Request, 500)),
        ?assertEqual(1, meck:num_calls(imboy_journal, append_enterprise_c2c, '_')),
        ?assertEqual(1, meck:num_calls(msg_journal_enterprise_direct_resource, warm_for_send, '_')),
        %% 备路由成功：同一个已签名请求重试一次并提交（第一次追加 stale，第二次落）。
        ok = meck:expect(msg_journal_enterprise_direct_resource, warm_for_send, fun(_, _, _) ->
            ok
        end),
        put(stale_first_append, true),
        ok = meck:expect(imboy_journal, append_enterprise_c2c, fun(
            _, _, _, #{receipt := #{response := Response}}, _
        ) ->
            case get(stale_first_append) of
                true ->
                    put(stale_first_append, false),
                    Stale;
                _ ->
                    {ok, {ok, committed, Response, {<<"allocated-id">>, <<"c2c:100:101">>, 1}},
                        fixture}
            end
        end),
        ?assertMatch(
            {ok, new, #{resource_id := 123}, _},
            msg_journal_enterprise_direct_send:send(Request, 500)
        ),
        ?assertEqual(2, meck:num_calls(msg_journal_enterprise_direct_resource, warm_for_send, '_')),
        ?assertEqual(3, meck:num_calls(imboy_journal, append_enterprise_c2c, '_')),
        %% 重备后仍然 stale：只重备一次，不无限重试。
        ok = meck:expect(imboy_journal, append_enterprise_c2c, fun(_, _, _, _, _) -> Stale end),
        ?assertEqual(Stale, msg_journal_enterprise_direct_send:send(Request, 500)),
        ?assertEqual(3, meck:num_calls(msg_journal_enterprise_direct_resource, warm_for_send, '_')),
        ?assertEqual(5, meck:num_calls(imboy_journal, append_enterprise_c2c, '_')),
        %% 与 stale 无关的失败不触发重备。
        ok = meck:expect(imboy_journal, append_enterprise_c2c, fun(_, _, _, _, _) ->
            {error, security_gate_closed}
        end),
        ?assertEqual(
            {error, security_gate_closed}, msg_journal_enterprise_direct_send:send(Request, 500)
        ),
        ?assertEqual(3, meck:num_calls(msg_journal_enterprise_direct_resource, warm_for_send, '_'))
    after
        meck:unload(Mods),
        case Env of
            {ok, Old} -> application:set_env(imboy, journal_lease_tenant, Old);
            undefined -> application:unset_env(imboy, journal_lease_tenant)
        end
    end.

http_messages_use_wal_after_cutover_without_pg_fallback_test_() ->
    pure_mock_fixture:isolated(fun http_messages_use_wal_after_cutover_without_pg_fallback/0).

http_messages_use_wal_after_cutover_without_pg_fallback() ->
    lists:foreach(
        fun assert_http_message_uses_wal/1,
        [
            <<"/api/internal/v1/messages/direct">>,
            <<"/api/internal/v1/groups/19/messages">>,
            <<"/api/internal/v1/channels/19/messages">>
        ]
    ).

assert_http_message_uses_wal(Path) ->
    Req = #{fixture => request},
    Env = application:get_env(imboy, journal_lease_tenant),
    ok = application:set_env(imboy, journal_lease_tenant, {dedicated, <<"isolated-http">>}),
    Mods = [
        cowboy_req,
        enterprise_internal_signature,
        imboy_journal,
        msg_journal_enterprise_direct_send,
        elib_pg,
        enterprise_internal_error
    ],
    ok = meck:new(Mods, [non_strict]),
    try
        meck:expect(cowboy_req, headers, fun(_) -> #{} end),
        meck:expect(cowboy_req, method, fun(_) -> <<"POST">> end),
        meck:expect(cowboy_req, path, fun(_) -> Path end),
        meck:expect(cowboy_req, qs, fun(_) -> <<>> end),
        meck:expect(cowboy_req, read_body, fun(_, _) -> {ok, <<"{}">>, Req} end),
        meck:expect(cowboy_req, reply, fun(Code, Headers, Body, _) -> {Code, Headers, Body} end),
        meck:expect(enterprise_internal_signature, parse, fun(_, _) -> {ok, #{}} end),
        meck:expect(
            imboy_journal,
            enterprise_nonce_cutover,
            fun(<<"isolated-http">>, status, _) -> {ok, {ready, 8}, fixture} end
        ),
        meck:expect(msg_journal_enterprise_direct_send, send, fun(#{path := Tested}, _) when
            Tested =:= Path
        ->
            {ok, duplicate, #{response_code => 200, response_body => <<"original">>}}
        end),
        meck:expect(enterprise_internal_error, reply, fun(_, Code, _) -> Code end),
        meck:expect(elib_pg, with_tx, fun(_) -> erlang:error(pg_fallback) end),
        {stop, {200, Headers, <<"original">>}} = enterprise_internal_middleware:execute(Req, #{}),
        {ReplayKey, ReplayValue} = enterprise_internal_idempotency:replay_header(),
        ?assertEqual(ReplayValue, maps:get(ReplayKey, Headers)),
        meck:expect(msg_journal_enterprise_direct_send, send, fun(_, _) ->
            {error, enterprise_resource_stale}
        end),
        ?assertEqual(
            {stop, <<"security_gate_closed">>}, enterprise_internal_middleware:execute(Req, #{})
        ),
        ?assertEqual(0, meck:num_calls(elib_pg, with_tx, '_'))
    after
        meck:unload(Mods),
        case Env of
            {ok, Old} -> application:set_env(imboy, journal_lease_tenant, Old);
            undefined -> application:unset_env(imboy, journal_lease_tenant)
        end
    end.

unsupported_attachment_does_not_enter_cold_pg_preparation_test_() ->
    pure_mock_fixture:isolated(fun unsupported_attachment_does_not_enter_cold_pg_preparation/0).

unsupported_attachment_does_not_enter_cold_pg_preparation() ->
    Request = #{
        method => <<"POST">>,
        path => <<"/api/internal/v1/messages/direct">>,
        query => <<>>,
        body => jsone:encode(#{
            <<"sender_mode">> => <<"application">>,
            <<"recipient_user_id">> => <<"to">>,
            <<"msg_type">> => <<"image">>,
            <<"object_key">> => <<"unwarmed-asset">>
        }),
        headers => #{}
    },
    {ok, Fingerprint} = enterprise_internal_request:signed_message_fingerprint(Request),
    Witness = #{
        nonce_epoch => 8,
        binding => #{credential_domain => application, organization_id => 9, credential_id => 8},
        message_fingerprint => Fingerprint,
        grant => #{source_id => 7},
        authority_revisions => [{<<"ref">>, 1, <<1>>}]
    },
    Mods = [elib_pg, msg_journal_c2c_cutover, imboy_journal],
    ok = meck:new(Mods, [non_strict]),
    try
        ?assertEqual(
            {error, enterprise_attachment_authority_unavailable},
            msg_journal_enterprise_direct_resource:read(Request, Witness, 500)
        ),
        ?assertEqual(
            {error, enterprise_attachment_authority_unavailable},
            msg_journal_enterprise_direct_resource:warm_for_send(Request, Witness, 500)
        ),
        ?assertEqual(0, meck:num_calls(elib_pg, with_tx, '_')),
        ?assertEqual(0, meck:num_calls(msg_journal_c2c_cutover, ensure, '_')),
        ?assertEqual(0, meck:num_calls(imboy_journal, expiring_grant, '_'))
    after
        meck:unload(Mods)
    end.

enterprise_group_provisions_only_owned_human_route_test_() ->
    {timeout, 35, fun() ->
        pure_mock_fixture:run(fun enterprise_group_provisions_only_owned_human_route/0)
    end}.

enterprise_group_provisions_only_owned_human_route() ->
    Resource = #{
        sender_kind => <<"human">>,
        sender_uid => 101,
        group_id => 19,
        expires_at_ms => erlang:system_time(millisecond) + 3500000,
        credential_binding => #{
            credential_domain => application, credential_id => 8, organization_id => 9
        }
    },
    Tenant = <<"isolated-group">>,
    Versions = #{actor => 1, device => 2, session => 3},
    RaIssued = erlang:system_time(millisecond) - 1000,
    PreviousTenant = application:get_env(imboy, journal_lease_tenant),
    PreviousTTL = application:get_env(imboy, journal_lease_ttl_seconds),
    ok = application:set_env(imboy, journal_lease_tenant, {dedicated, Tenant}),
    ok = application:set_env(imboy, journal_lease_ttl_seconds, 3600),
    try
        pure_mock_fixture:with_mocks(
            [
                {imboy_journal, [
                    {partition_cutover, 2, fun(<<"c2g:19">>, _) ->
                        {ok, {ok, #{tenant => Tenant, cutover_epoch => 7}}, fixture}
                    end},
                    {ensure_enterprise_lease_versions_at, 3, fun(
                        session,
                        #{
                            tenant := T,
                            actor := 101,
                            device := <<"enterprise-http:v1">>
                        },
                        _
                    ) when T =:= Tenant ->
                        {ok, {ok, Versions, RaIssued}, fixture}
                    end},
                    {enterprise_group_send_context, 4, fun(19, 7, #{aud := session}, _) ->
                        {ok, {ok, #{member_version => 1, recipient_uids => [101]}}, fixture}
                    end}
                ]}
            ],
            fun() ->
                {ok, #{route := {7, #{issued_at_ms := Issued, expires_at_ms := Expiry}}}} =
                    msg_journal_enterprise_direct_resource:provision_group_route(Resource, 500),
                ?assertEqual(RaIssued, Issued),
                ?assert(Expiry - Issued > 1800000),
                ?assertEqual(maps:get(expires_at_ms, Resource), Expiry),
                ?assertEqual(
                    {error, invalid_enterprise_resource},
                    msg_journal_enterprise_direct_resource:provision_group_route(
                        Resource#{sender_kind := <<"application">>}, 500
                    )
                ),
                ok = meck:expect(
                    imboy_journal,
                    partition_cutover,
                    2,
                    {ok,
                        {ok, #{
                            tenant => <<"other">>,
                            cutover_epoch => 7
                        }},
                        fixture}
                ),
                ?assertEqual(
                    {error, group_owner_unavailable},
                    msg_journal_enterprise_direct_resource:provision_group_route(Resource, 500)
                ),
                ?assertEqual(1, meck:num_calls(imboy_journal, ensure_enterprise_lease_versions_at, 3)),
                ok = meck:expect(
                    imboy_journal,
                    partition_cutover,
                    2,
                    {ok, {ok, #{tenant => Tenant, cutover_epoch => 7}}, fixture}
                ),
                ?assertEqual(
                    {error, security_gate_closed},
                    msg_journal_enterprise_direct_resource:provision_group_route(
                        Resource#{expires_at_ms := 0}, 500
                    )
                ),
                ?assertEqual(1, meck:num_calls(imboy_journal, ensure_enterprise_lease_versions_at, 3)),
                ok = meck:expect(
                    imboy_journal,
                    enterprise_group_send_context,
                    4,
                    {ok, {error, group_member_version_mismatch}, fixture}
                ),
                ?assertEqual(
                    {error, group_member_version_mismatch},
                    msg_journal_enterprise_direct_resource:provision_group_route(Resource, 500)
                )
            end
        )
    after
        restore_env(journal_lease_tenant, PreviousTenant),
        restore_env(journal_lease_ttl_seconds, PreviousTTL)
    end.

restore_env(Key, {ok, Value}) -> application:set_env(imboy, Key, Value);
restore_env(Key, undefined) -> application:unset_env(imboy, Key).

enterprise_group_writer_binds_snapshot_and_notifies_once_test_() ->
    {timeout, 35, fun() ->
        pure_mock_fixture:run(fun enterprise_group_writer_binds_snapshot_and_notifies_once/0)
    end}.

enterprise_group_writer_binds_snapshot_and_notifies_once() ->
    Tenant = <<"isolated-group">>,
    Expiry = erlang:system_time(millisecond) + 60000,
    Resource = #{
        sender_kind => <<"human">>,
        sender_uid => 101,
        group_id => 19,
        msg_type => <<"text">>,
        payload => #{<<"content">> => <<"hello">>},
        expires_at_ms => Expiry,
        route => {7, #{tenant => Tenant, actor => 101, expires_at_ms => Expiry}},
        source_kind => integration_system,
        source_id => 1,
        organization_id => 9,
        receipt => #{key => <<"receipt">>},
        resource_revisions => [{<<"r">>, 1, <<1>>}],
        message_fingerprint => <<1:256>>
    },
    Witness = #{organization_id => 9, grant_key => <<"credential">>},
    EventId = msg_journal_c2g_device_ack:message_event_id(<<"group-msg">>),
    PreviousTenant = application:get_env(imboy, journal_lease_tenant),
    ok = application:set_env(imboy, journal_lease_tenant, {dedicated, Tenant}),
    try
        pure_mock_fixture:with_mocks(
            [
                {elib_uuid, [{gen_v7, 0, <<"group-msg">>}]},
                {elib_tsid, [{generate, 1, fun(msg_c2g) -> 61 end}]},
                {msg_journal_c2g_send, [
                    {notify, 5, fun(new, 19, 7, Id, _) when Id =:= EventId -> ok end}
                ]},
                {imboy_journal, [
                    {enterprise_receipt_cutover, 3, {ok, {ready, 8, 0, <<>>}, fixture}},
                    {enterprise_group_send_context, 4,
                        {ok, {ok, #{member_version => 2, recipient_uids => [101, 102]}}, fixture}},
                    {expiring_grant, 3, fun(T, {put, Key, missing, _, Digest}, _) when
                        T =:= Tenant
                    ->
                        put(group_event_grant, {Key, Digest}),
                        {ok, ok, fixture}
                    end},
                    {append_enterprise_group, 7, fun(
                        #{event_id := Id, recipient_uids := [101, 102]} = Event,
                        19,
                        7,
                        2,
                        _,
                        #{resource_grant_key := Key, receipt := #{response := Response}} = Bound,
                        _
                    ) when Id =:= EventId ->
                        {ok, Key, Digest} = imboy_journal_expiring_grant:enterprise_resource_binding(
                            Bound, Event
                        ),
                        ?assertEqual({Key, Digest}, erase(group_event_grant)),
                        ?assertEqual(61, maps:get(resource_id, Response)),
                        {ok, {ok, committed, Response, {Id, <<"c2g:19">>, 3, 45}}, fixture}
                    end}
                ]}
            ],
            fun() ->
                {ok, new, Response, {EventId, <<"c2g:19">>, 3, 45}} =
                    msg_journal_enterprise_direct_send:submit_group(Resource, Witness, 500),
                ok = meck:expect(
                    imboy_journal,
                    append_enterprise_group,
                    7,
                    {ok, {ok, duplicate, Response}, fixture}
                ),
                {ok, duplicate, Response} = msg_journal_enterprise_direct_send:submit_group(
                    Resource, Witness, 500
                ),
                ?assertEqual(1, meck:num_calls(msg_journal_c2g_send, notify, 5))
            end
        )
    after
        erase(group_event_grant),
        restore_env(journal_lease_tenant, PreviousTenant)
    end.

enterprise_group_intent_requires_exact_signed_workspace_scope_test_() ->
    {timeout, 35, fun() ->
        pure_mock_fixture:run(fun enterprise_group_intent_requires_exact_signed_workspace_scope/0)
    end}.

enterprise_group_intent_requires_exact_signed_workspace_scope() ->
    Ctx = #{
        organization_id => 9,
        source_kind => integration_system,
        source_id => 7,
        credential_id => 8,
        authentication => hmac
    },
    Request = #{
        method => <<"POST">>,
        path => <<"/api/internal/v1/groups/19/messages">>,
        query => <<>>,
        headers => #{<<"idempotency-key">> => <<"group-intent-key">>},
        body => jsone:encode(#{
            <<"sender_mode">> => <<"human">>,
            <<"sender_user_id">> => <<"employee">>,
            <<"msg_type">> => <<"text">>,
            <<"content">> => <<"hello">>
        })
    },
    {ok, Fingerprint} = enterprise_internal_request:signed_message_fingerprint(Request),
    Witness = #{
        binding => #{
            credential_domain => integration_system, organization_id => 9, credential_id => 8
        },
        message_fingerprint => Fingerprint,
        grant => #{
            source_id => 7,
            expires_at_ms => erlang:system_time(millisecond) + 60000
        }
    },
    pure_mock_fixture:with_mocks(
        [
            {enterprise_group_logic, [
                {boundary_workspace_tx, 3, fun(fixture, C, 19) when C =:= Ctx -> {ok, 31} end}
            ]},
            {enterprise_internal_boundary, [
                {enforce, 4, fun(fixture, C, <<"INT-10">>, 31) when C =:= Ctx -> ok end}
            ]},
            {enterprise_message_logic, [
                {prepare_group_tx, 4, fun(
                    fixture,
                    C,
                    19,
                    #{sender_mode := <<"human">>, sender_user_id := <<"employee">>}
                ) when C =:= Ctx ->
                    {ok, #{sender_uid => 101, group_id => 19, workspace_id => 31}}
                end}
            ]},
            {msg_journal_enterprise_identity_revision, [
                {verified_tx, 4, {ok, {<<"mapping">>, 1, <<1>>}}}
            ]},
            {msg_journal_enterprise_account_revision, [
                {verified_tx, 2, {ok, {<<"actor">>, 1, <<"active:0">>}}}
            ]},
            {msg_journal_organization_member_revision, [
                {verified_tx, 3, {ok, {<<"member">>, 1, <<1>>}}}
            ]},
            {enterprise_external_identity_repo, [{active_human_snapshot_tx, 5, {ok, 101}}]}
        ],
        fun() ->
            ?assertMatch(
                {ok, #{
                    resource_scope := {<<"human">>, <<"employee">>, {group, 19}, inline},
                    workspace_id := 31
                }},
                msg_journal_enterprise_direct_intent:prepare_target_grant_tx(
                    fixture, Ctx, Request, Witness
                )
            ),
            ?assertEqual(
                {error, invalid_request},
                msg_journal_enterprise_direct_intent:prepare_target_grant_tx(
                    fixture,
                    Ctx,
                    Request#{path := <<"/api/internal/v1/groups/20/messages">>},
                    Witness
                )
            ),
            ?assertEqual(1, meck:num_calls(enterprise_group_logic, boundary_workspace_tx, 3)),
            ok = meck:expect(enterprise_group_logic, boundary_workspace_tx, 3, {error, denied}),
            ?assertEqual(
                {error, denied},
                msg_journal_enterprise_direct_intent:prepare_target_grant_tx(
                    fixture, Ctx, Request, Witness
                )
            ),
            ?assertEqual(1, meck:num_calls(enterprise_message_logic, prepare_group_tx, 4))
        end
    ).
