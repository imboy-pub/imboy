-module(organization_direct_conversation_delivery_tests).
-moduledoc """
Delivery shapes and gate for organization direct conversations.

The envelope carries the conversation keys, E2EE payload stays opaque, and the
organization access data source decides whether the recipient may receive the
message at its accepted time.
""".

-include_lib("eunit/include/eunit.hrl").

-define(KIND, <<"organization_direct">>).
-define(FROM, 101).
-define(TO, 202).
-define(CONV, 777).

plaintext_organization_envelope_carries_keys_and_gate_test() ->
    with_gate(
        fun(_Conv, _User, _Peer, _At) -> ok end,
        fun() ->
            Event = event(plaintext_context()),
            {ok, Envelope} = msg_journal_c2c_delivery:replay_envelope(?TO, Event, 55),
            ?assertEqual(?KIND, maps:get(<<"conversation_kind">>, Envelope)),
            ?assertEqual(<<"777">>, maps:get(<<"conversation_id">>, Envelope)),
            ?assertEqual(<<"hello org">>, maps:get(<<"text">>, maps:get(<<"payload">>, Envelope))),
            ?assertEqual(55, maps:get(<<"conv_seq">>, Envelope)),
            [{_Conv, User, Peer, At}] = get(gate_calls),
            ?assertEqual(?TO, User),
            ?assertEqual(?FROM, Peer),
            ?assert(is_integer(At) andalso At > 0)
        end
    ).

plain_organization_attachment_replay_preserves_type_payload_and_scope_test() ->
    with_gate(
        fun(?CONV, ?TO, ?FROM, _At) -> ok end,
        fun() ->
            lists:foreach(
                fun(Type) ->
                    Body = attachment_body(Type),
                    Context = (plaintext_context())#{
                        msg_type => Type,
                        payload_json => jsone:encode(Body)
                    },
                    Event = event(Context),
                    {ok, Row} = msg_journal_c2c_event:decode(maps:get(payload, Event)),
                    ?assertEqual(Type, maps:get(<<"msg_type">>, Row)),
                    ?assertEqual(?KIND, maps:get(<<"conversation_kind">>, Row)),
                    ?assertEqual(?CONV, maps:get(<<"conversation_id">>, Row)),
                    ?assertEqual(jsone:encode(Body), maps:get(<<"payload_json">>, Row)),
                    {ok, Envelope} = msg_journal_c2c_delivery:replay_envelope(?TO, Event, 59),
                    ?assertEqual(?KIND, maps:get(<<"conversation_kind">>, Envelope)),
                    ?assertEqual(<<"777">>, maps:get(<<"conversation_id">>, Envelope)),
                    ?assertEqual(Type, maps:get(<<"msg_type">>, Envelope)),
                    ?assertEqual(Body, maps:get(<<"payload">>, Envelope)),
                    ?assertEqual(59, maps:get(<<"conv_seq">>, Envelope))
                end,
                [<<"image">>, <<"file">>]
            )
        end
    ).

guarded_online_readback_requires_exact_marker_and_digest_test_() ->
    {timeout, 30, fun() -> pure_mock_fixture:run(fun guarded_online_readback/0) end}.

guarded_online_readback() ->
    Body = attachment_body(<<"image">>),
    Base = event((plaintext_context())#{
        msg_type => <<"image">>, payload_json => jsone:encode(Body)
    }),
    Guards = [
        {<<"organization-member:9:101">>, 7, <<"member">>},
        {<<"organization-member:9:202">>, 8, <<"member">>},
        {<<"organization-lifecycle:9">>, 4, <<"active">>}
    ],
    Digest = crypto:hash(
        sha256, term_to_binary(lists:sort(Guards), [deterministic, {minor_version, 2}])
    ),
    Expected = msg_journal_writer:guarded_delivery_event(Base, Guards),
    ?assertEqual(Digest, maps:get(revision_precondition_digest, Expected)),
    Stored = Base#{
        event_type => <<"message.c2c.accepted">>,
        partition_seq => 5,
        revision_preconditions_required => true,
        revision_precondition_digest => Digest
    },
    Partition = maps:get(partition_key, Base),
    EventId = maps:get(event_id, Base),
    Mapping = #{
        <<"partition_key">> => Partition,
        <<"cutover_epoch">> => 7,
        <<"journal_start_seq">> => 1,
        <<"conv_start_seq">> => 51
    },
    Receipt = {ok, new, Partition, 5},
    pure_mock_fixture:with_mocks(
        [
            {msg_journal_route_ops, [
                {get_event, 2, fun(Id, _) ->
                    ?assertEqual(EventId, Id),
                    {ok, {ok, get(stored)}, leader}
                end}
            ]},
            {organization_direct_conversation_access_ds, [
                {deliver_conversation, 4, fun(?CONV, ?TO, ?FROM, _) -> ok end}
            ]},
            {msg_journal_device_ack, [{committed_for_partition, 2, fun(_, _) -> {ok, 55} end}]},
            {imboy_syn, [
                {list_by_uid, 1, fun(?TO) -> [{self(), {<<"desktop">>, <<"receiver">>}}] end}
            ]},
            {message_ds, [
                {offline_envelope, 2, fun(Type, Row) ->
                    meck:passthrough([Type, Row])
                end},
                {offer_journal_c2c, 5, fun(_, <<"org-test">>, ?TO, <<"receiver">>, Frame) ->
                    put(delivered_frame, Frame),
                    ok
                end}
            ]}
        ],
        fun() ->
            application:set_env(imboy, journal_lease_tenant, {dedicated, <<"org-test">>}),
            lists:foreach(
                fun(Bad) ->
                    put(stored, Bad),
                    ?assertEqual(
                        {error, committed_delivery_mismatch},
                        msg_journal_c2c_delivery:after_append(Receipt, Expected, Mapping)
                    )
                end,
                [
                    maps:remove(revision_preconditions_required, Stored),
                    Stored#{revision_preconditions_required => false},
                    maps:remove(revision_precondition_digest, Stored),
                    Stored#{revision_precondition_digest => <<0:256>>},
                    Stored#{extra_unknown_field => true}
                ]
            ),
            ?assertEqual(0, meck:num_calls(message_ds, offer_journal_c2c, 5)),
            put(stored, Stored),
            %% Reproduce the real old callback passing the unguarded event.
            ?assertEqual(
                {error, committed_delivery_mismatch},
                msg_journal_c2c_delivery:after_append(Receipt, Base, Mapping)
            ),
            ?assertEqual(0, meck:num_calls(message_ds, offer_journal_c2c, 5)),
            ?assertEqual(
                {ok, {online_routes, 1}},
                msg_journal_c2c_delivery:after_append(Receipt, Expected, Mapping)
            ),
            ?assertEqual(1, meck:num_calls(message_ds, offer_journal_c2c, 5)),
            ?assert(is_binary(get(delivered_frame)))
        end
    ).

old_attachment_replay_after_membership_change_is_refused_test() ->
    with_gate(
        fun(?CONV, ?TO, ?FROM, _At) -> {error, not_visible} end,
        fun() ->
            Context = (plaintext_context())#{
                msg_type => <<"file">>,
                payload_json => jsone:encode(attachment_body(<<"file">>))
            },
            ?assertEqual(
                {error, organization_delivery_forbidden},
                msg_journal_c2c_delivery:replay_envelope(?TO, event(Context), 60)
            )
        end
    ).

malformed_org_attachment_delivery_never_falls_back_test() ->
    with_gate(
        fun(?CONV, ?TO, ?FROM, _At) -> ok end,
        fun() ->
            Body = (attachment_body(<<"file">>))#{<<"uri">> => <<"u999/org_dm/not-owned">>},
            Context = (plaintext_context())#{
                msg_type => <<"file">>, payload_json => jsone:encode(Body)
            },
            ?assertMatch(
                {error, _}, msg_journal_c2c_delivery:replay_envelope(?TO, event(Context), 61)
            )
        end
    ).

attachment_body(<<"image">>) ->
    #{
        <<"uri">> => <<"u101/org_dm/20261231/image.png">>,
        <<"size">> => 42,
        <<"file_hash256">> => <<"aaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaa">>
    };
attachment_body(<<"file">>) ->
    #{
        <<"uri">> => <<"u101/org_dm/20261231/file.bin">>,
        <<"size">> => 42,
        <<"name">> => <<"file.bin">>,
        <<"file_hash256">> => <<"aaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaa">>
    }.

e2ee_organization_envelope_is_not_decoded_test() ->
    with_gate(
        fun(_Conv, _User, _Peer, _At) -> ok end,
        fun() ->
            Context = encrypted_context(),
            Event = event(Context),
            {ok, Envelope} = msg_journal_c2c_delivery:replay_envelope(?TO, Event, 56),
            ?assertEqual(?KIND, maps:get(<<"conversation_kind">>, Envelope)),
            ?assertEqual(<<"777">>, maps:get(<<"conversation_id">>, Envelope)),
            ?assertEqual(maps:get(e2ee, Context), maps:get(<<"e2ee">>, Envelope)),
            ?assertEqual(<<>>, maps:get(<<"payload">>, Envelope)),
            ?assertEqual(56, maps:get(<<"conv_seq">>, Envelope))
        end
    ).

refused_organization_delivery_is_skipped_test() ->
    with_gate(
        fun(_Conv, _User, _Peer, _At) -> {error, revoked} end,
        fun() ->
            Event = event(encrypted_context()),
            ?assertEqual(
                {error, organization_delivery_forbidden},
                msg_journal_c2c_delivery:replay_envelope(?TO, Event, 57)
            )
        end
    ).

personal_delivery_never_calls_organization_gate_test() ->
    with_gate(
        fun(_Conv, _User, _Peer, _At) -> error(unexpected_gate_call) end,
        fun() ->
            Context = #{
                msg_id => <<"personal-1">>,
                from_id => ?FROM,
                to_id => ?TO,
                msg_type => <<"text">>,
                action => <<>>,
                e2ee => null,
                payload_json => <<"{\"text\":\"hello personal\"}">>,
                sender_did => <<"did-from">>,
                created_at => <<"2026-12-15T06:00:00.000Z">>,
                server_ts => <<"2026-12-15T06:00:00.000Z">>,
                accepted_at => <<"2026-12-15T06:00:00.000Z">>,
                expire_at => null,
                reply_to_msg_id => null,
                reply_to_from_id => null,
                reply_snippet => null
            },
            Event = event(Context),
            {ok, Envelope} = msg_journal_c2c_delivery:replay_envelope(?TO, Event, 58),
            ?assertEqual(error, maps:find(<<"conversation_kind">>, Envelope)),
            ?assertEqual(error, maps:find(<<"conversation_id">>, Envelope)),
            ?assertEqual([], get(gate_calls))
        end
    ).

with_gate(Gate, Fun) ->
    _ = code:ensure_loaded(organization_direct_conversation_access_ds),
    meck:new(organization_direct_conversation_access_ds, [non_strict, no_link]),
    put(gate_calls, []),
    meck:expect(organization_direct_conversation_access_ds, deliver_conversation, fun(
        Conv, User, Peer, At
    ) ->
        put(gate_calls, [{Conv, User, Peer, At} | get(gate_calls)]),
        Gate(Conv, User, Peer, At)
    end),
    try
        Fun()
    after
        catch meck:unload(organization_direct_conversation_access_ds),
        erase(gate_calls)
    end.

event(Context) ->
    {ok, Encoded} = msg_journal_c2c_event:encode(Context),
    Encoded.

plaintext_context() ->
    base_context(#{
        payload_json => <<"{\"text\":\"hello org\"}">>,
        conversation_kind => ?KIND,
        conversation_id => ?CONV
    }).

encrypted_context() ->
    base_context(#{
        e2ee => #{
            <<"e2ee">> => true,
            <<"e2ee_ver">> => 3,
            <<"devices">> => #{<<"device-peer">> => #{<<"ciphertext">> => <<"c2VjcmV0">>}}
        },
        payload_json => <<>>,
        conversation_kind => ?KIND,
        conversation_id => ?CONV
    }).

base_context(Extra) ->
    maps:merge(
        #{
            msg_id => <<"org-msg-1">>,
            from_id => ?FROM,
            to_id => ?TO,
            msg_type => <<"text">>,
            action => <<>>,
            e2ee => null,
            payload_json => <<"{\"text\":\"hi\"}">>,
            sender_did => <<"did-from">>,
            created_at => <<"2026-12-15T06:00:00.000Z">>,
            server_ts => <<"2026-12-15T06:00:00.000Z">>,
            accepted_at => <<"2026-12-15T06:00:00.000Z">>,
            expire_at => null,
            reply_to_msg_id => null,
            reply_to_from_id => null,
            reply_snippet => null
        },
        Extra
    ).
