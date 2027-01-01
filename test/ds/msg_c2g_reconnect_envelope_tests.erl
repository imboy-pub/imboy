-module(msg_c2g_reconnect_envelope_tests).

-include_lib("eunit/include/eunit.hrl").

-define(AT, 1750000000000).
-define(PG_AT, <<"2025-06-15T15:06:40Z">>).

authoritative_recipient_row_matches_live_frame_test() ->
    Row = row(#{<<"conv_seq">> => 7, <<"created_at">> => ?PG_AT}),
    Frame = message_ds:offline_envelope(<<"C2G">>, Row),
    Live = msg_journal_c2g_delivery:envelope(200, 7, ?AT + 1, <<"event-id">>, #{
        group_id => 200, from_id => 100, msg_id => <<"business-message">>,
        sender_did => <<"sender-device">>, created_at => ?AT,
        msg_type => <<"text">>, payload => maps:get(<<"payload">>, Row)
    }, {1, 1}),
    ?assertEqual(?AT, maps:get(<<"created_at">>, Frame)),
    ?assertEqual(7, maps:get(<<"conv_seq">>, Frame)),
    ?assertEqual(<<"business-message">>, maps:get(<<"id">>, Frame)),
    ?assertEqual(<<"sender-device">>, maps:get(<<"sender_did">>, Frame)),
    Keys = [<<"id">>, <<"from">>, <<"to">>, <<"payload">>, <<"conv_seq">>, <<"created_at">>],
    ?assertEqual(maps:with(Keys, Live), maps:with(Keys, Frame)),
    ?assertNot(maps:is_key(<<"committed_seq">>, Frame)).

malformed_and_legacy_sequence_not_fabricated_test() ->
    Payload = #{<<"text">> => <<"legacy">>, <<"conv_seq">> => 999, <<"created_at">> => 123},
    lists:foreach(fun(Extra) ->
        Frame = message_ds:offline_envelope(<<"C2G">>, row(Extra#{<<"payload">> => Payload})),
        ?assertNot(maps:is_key(<<"conv_seq">>, Frame)),
        ?assertNot(maps:is_key(<<"created_at">>, Frame)),
        ?assertEqual(Payload, maps:get(<<"payload">>, Frame))
    end, [#{}, #{<<"conv_seq">> => null}, #{<<"conv_seq">> => 0},
          #{<<"conv_seq">> => -1}, #{<<"conv_seq">> => <<"7">>}]).

invalid_creation_does_not_discard_authoritative_seq_test() ->
    lists:foreach(fun(At) ->
        Frame = message_ds:offline_envelope(<<"C2G">>, row(#{
            <<"conv_seq">> => 7, <<"created_at">> => At,
            <<"committed_seq">> => 99
        })),
        ?assertEqual(7, maps:get(<<"conv_seq">>, Frame)),
        ?assertNot(maps:is_key(<<"created_at">>, Frame)),
        ?assertNot(maps:is_key(<<"committed_seq">>, Frame))
    end, [null, 0, -1, <<"invalid">>, undefined]),
    Frame2 = message_ds:offline_envelope(<<"C2G">>, row(#{
        <<"conv_seq">> => 7, <<"created_at">> => ?AT
    })),
    ?assertEqual(?AT, maps:get(<<"created_at">>, Frame2)).

other_wire_types_unchanged_test() ->
    Row = row(#{<<"conv_seq">> => 7, <<"committed_seq">> => 9}),
    Direct = message_ds:offline_envelope(<<"C2C">>, Row),
    ?assertEqual(7, maps:get(<<"conv_seq">>, Direct)),
    ?assertEqual(9, maps:get(<<"committed_seq">>, Direct)),
    ?assertNot(maps:is_key(<<"created_at">>, Direct)),
    System = message_ds:offline_envelope(<<"S2C">>, Row),
    ?assertNot(maps:is_key(<<"conv_seq">>, System)),
    ?assertNot(maps:is_key(<<"created_at">>, System)).

row(Extra) ->
    maps:merge(#{
        <<"id">> => 987654321, <<"msg_id">> => <<"business-message">>,
        <<"from_id">> => 100, <<"to_id">> => 200,
        <<"msg_type">> => <<"text">>, <<"payload">> => #{<<"text">> => <<"hello">>},
        <<"sender_did">> => <<"sender-device">>, <<"e2ee">> => null,
        <<"created_at">> => ?AT, <<"server_ts">> => ?AT + 1
    }, Extra).
