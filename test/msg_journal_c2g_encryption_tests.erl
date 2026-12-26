-module(msg_journal_c2g_encryption_tests).
-include_lib("eunit/include/eunit.hrl").

encrypted_group_frame_test() ->
    Meta = #{
        <<"session_id">> => <<"session">>,
        <<"gid">> => <<"19">>,
        <<"e2ee_suite">> => <<"MEGOLM.V1">>,
        <<"protocol">> => <<"megolm">>,
        <<"version">> => 1
    },
    Cipher = base64:encode(crypto:strong_rand_bytes(128)),
    {ok, Encoded} = msg_journal_c2g_event:encrypted_text(19, Meta, Cipher),
    ?assertEqual(invalid, msg_journal_c2g_event:encrypted_text(20, Meta, Cipher)),
    ?assertEqual(invalid, msg_journal_c2g_event:encrypted_text(19, Meta, <<"plain">>)),
    ?assertEqual(invalid, msg_journal_c2g_event:encrypted_text(19, #{}, Cipher)),
    Payload =
        <<"C2GE", 19:64, 7:64, (byte_size(Encoded)):16, Encoded/binary, 1:16, "d", 1:8, "m",
            1700000000000:64, 1:8, Cipher/binary>>,
    {ok, Body} = msg_journal_c2g_event:decode(3, Payload),
    Frame = msg_journal_c2g_delivery:envelope(19, 1, 1700000000001, <<"event">>, Body, {1, 1}),
    ?assertEqual(Cipher, maps:get(<<"payload">>, Frame)),
    ?assertEqual(Meta, maps:get(<<"e2ee">>, Frame)),
    ?assertEqual(
        {error, invalid_c2g_journal_event},
        msg_journal_c2g_event:decode(3, <<"{\"text\":\"plain\"}">>)
    ).

invalid_control_identity_test() ->
    meck:new(elib_pg, [non_strict, no_link]),
    try
        meck:expect(elib_pg, abort, fun(Reason) -> throw(Reason) end),
        Event = #{
            event_type => <<"group.encryption.enabled">>,
            schema_version => 1,
            event_id => <<"bad">>,
            idempotency_key => <<"bad">>,
            producer_id => <<"7">>,
            partition_key => <<"c2gctl:19">>,
            partition_seq => 1,
            payload => <<19:64, 1:64, 7:64>>
        },
        ?assertThrow(
            {rollback, invalid_c2g_encryption_event},
            msg_journal_c2g_control_projection:project(self(), <<"c2gctl:19">>, 1, Event)
        ),
        ?assertNot(meck:called(elib_pg, query, '_'))
    after
        meck:unload(elib_pg)
    end.
