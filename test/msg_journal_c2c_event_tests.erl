-module(msg_journal_c2c_event_tests).
-include_lib("eunit/include/eunit.hrl").

encode_v1_preserves_payload_and_trusted_metadata_test() ->
    Context = context(),
    {ok, Event} = msg_journal_c2c_event:encode(Context),
    ?assertNotEqual(<<"client-msg-1">>, maps:get(event_id, Event)),
    ?assertMatch(<<"c2c:1001:", _/binary>>, maps:get(event_id, Event)),
    ?assertEqual(1, maps:get(schema_version, Event)),
    {ok, Payload} = msg_journal_c2c_event:decode(maps:get(payload, Event)),
    ?assertEqual(<<"{\"ciphertext\":\"opaque\"}">>, maps:get(<<"payload_json">>, Payload)),
    ?assertEqual(<<"device-A">>, maps:get(<<"sender_did">>, Payload)),
    ?assertEqual(<<"2026-12-04T10:00:00.000Z">>, maps:get(<<"accepted_at">>, Payload)),
    ?assertEqual(<<"reply-1">>, maps:get(<<"reply_to_msg_id">>, Payload)).

missing_trusted_field_is_rejected_test() ->
    ?assertEqual({error, missing_c2c_event_field},
                 msg_journal_c2c_event:encode(maps:remove(accepted_at, context()))).

invalid_sender_recipient_is_rejected_test() ->
    ?assertEqual({error, invalid_c2c_event_field},
                 msg_journal_c2c_event:encode((context())#{from_id => 0})).

unsupported_schema_version_is_rejected_test() ->
    ?assertEqual({error, {unsupported_schema_version, 2}},
                 msg_journal_c2c_event:decode(<<"{\"schema_version\":2}">>)).


empty_message_id_is_rejected_test() ->
    ?assertEqual({error, invalid_c2c_event_field},
                 msg_journal_c2c_event:encode((context())#{msg_id => <<>>})).

invalid_e2ee_shape_is_rejected_test() ->
    ?assertEqual({error, invalid_c2c_event_field},
                 msg_journal_c2c_event:encode((context())#{e2ee => <<"not-a-map">>})).

invalid_expiry_shape_is_rejected_test() ->
    ?assertEqual({error, invalid_c2c_event_field},
                 msg_journal_c2c_event:encode((context())#{expire_at => 12345})).

invalid_reply_author_is_rejected_test() ->
    ?assertEqual({error, invalid_c2c_event_field},
                 msg_journal_c2c_event:encode((context())#{reply_to_from_id => 0})).


event_id_is_namespaced_by_sender_and_device_test() ->
    {ok, EventA} = msg_journal_c2c_event:encode(context()),
    ContextB = (context())#{from_id => 3003},
    {ok, EventB} = msg_journal_c2c_event:encode(ContextB),
    ContextC = (context())#{sender_did => <<"device-B">>},
    {ok, EventC} = msg_journal_c2c_event:encode(ContextC),
    ?assertNotEqual(maps:get(event_id, EventA), maps:get(event_id, EventB)),
    ?assertNotEqual(maps:get(event_id, EventA), maps:get(event_id, EventC)),
    ?assertEqual(<<"client-msg-1">>, maps:get(<<"msg_id">>,
        element(2, msg_journal_c2c_event:decode(maps:get(payload, EventA))))).


decode_rejects_missing_canonical_fields_test() ->
    Malformed = jsone:encode(#{
        <<"schema_version">> => 1,
        <<"msg_id">> => <<"msg-1">>,
        <<"from_id">> => 1,
        <<"to_id">> => 2
    }),
    ?assertEqual({error, missing_c2c_event_payload_field},
                 msg_journal_c2c_event:decode(Malformed)).

decode_rejects_invalid_payload_types_test() ->
    Malformed = jsone:encode(#{
        <<"schema_version">> => 1,
        <<"msg_id">> => <<"msg-1">>,
        <<"from_id">> => 1,
        <<"to_id">> => 2,
        <<"msg_type">> => <<"text">>,
        <<"action">> => <<"message">>,
        <<"payload_json">> => 123,
        <<"created_at">> => <<"2026-12-04T10:00:00Z">>,
        <<"server_ts">> => <<"2026-12-04T10:00:00Z">>,
        <<"accepted_at">> => <<"2026-12-04T10:00:00Z">>
    }),
    ?assertEqual({error, invalid_c2c_event_payload},
                 msg_journal_c2c_event:decode(Malformed)).


decode_rejects_non_binary_sender_device_test() ->
    Payload = (valid_decoded_payload())#{<<"sender_did">> => 42},
    ?assertEqual({error, invalid_c2c_event_payload},
                 msg_journal_c2c_event:decode(jsone:encode(Payload))).


decode_rejects_empty_reply_identity_test() ->
    Payload = (valid_decoded_payload())#{<<"reply_to_msg_id">> => <<>>},
    ?assertEqual({error, invalid_c2c_event_payload},
                 msg_journal_c2c_event:decode(jsone:encode(Payload))).

valid_decoded_payload() ->
    #{
        <<"schema_version">> => 1,
        <<"from_id">> => 1,
        <<"to_id">> => 2,
        <<"msg_id">> => <<"msg-1">>,
        <<"msg_type">> => <<"text">>,
        <<"action">> => <<"message">>,
        <<"payload_json">> => <<"{}">>,
        <<"sender_did">> => <<"device-a">>,
        <<"created_at">> => <<"2026-12-04T10:00:00Z">>,
        <<"server_ts">> => <<"2026-12-04T10:00:00Z">>,
        <<"accepted_at">> => <<"2026-12-04T10:00:00Z">>
    }.

context() ->
    #{
        msg_id => <<"client-msg-1">>,
        from_id => 1001,
        to_id => 2002,
        msg_type => <<"text">>,
        action => <<"message">>,
        e2ee => #{<<"alg">> => <<"test">>},
        payload_json => <<"{\"ciphertext\":\"opaque\"}">>,
        sender_did => <<"device-A">>,
        created_at => <<"2026-12-04T09:59:59.000Z">>,
        server_ts => <<"2026-12-04T10:00:00.000Z">>,
        accepted_at => <<"2026-12-04T10:00:00.000Z">>,
        expire_at => null,
        reply_to_msg_id => <<"reply-1">>,
        reply_to_from_id => 2002,
        reply_snippet => <<"quoted text">>
    }.
