-module(organization_direct_conversation_envelope_tests).
-moduledoc """
message_ds conversation-key pass-through for organization direct conversations.

Personal frames and personal rows must produce exactly the same maps as before;
only explicit top-level frame keys or rows with both conversation columns set
gain the two keys.
""".

-include_lib("eunit/include/eunit.hrl").

-define(KIND, <<"organization_direct">>).

decode_personal_frame_has_no_conversation_keys_test() ->
    Decoded = decode(frame(#{})),
    ?assertEqual(error, maps:find(<<"conversation_kind">>, Decoded)),
    ?assertEqual(error, maps:find(<<"conversation_id">>, Decoded)).

decode_carries_both_conversation_keys_verbatim_test() ->
    Decoded = decode(
        frame(#{
            <<"conversation_kind">> => ?KIND,
            <<"conversation_id">> => <<"424242">>
        })
    ),
    ?assertEqual(?KIND, maps:get(<<"conversation_kind">>, Decoded)),
    ?assertEqual(<<"424242">>, maps:get(<<"conversation_id">>, Decoded)).

decode_carries_a_single_key_for_logic_to_reject_test() ->
    OnlyId = decode(frame(#{<<"conversation_id">> => 42})),
    ?assertEqual(error, maps:find(<<"conversation_kind">>, OnlyId)),
    ?assertEqual(42, maps:get(<<"conversation_id">>, OnlyId)),
    OnlyKind = decode(frame(#{<<"conversation_kind">> => ?KIND})),
    ?assertEqual(?KIND, maps:get(<<"conversation_kind">>, OnlyKind)),
    ?assertEqual(error, maps:find(<<"conversation_id">>, OnlyKind)).

offline_envelope_personal_row_unchanged_test() ->
    Msg = message_ds:offline_envelope(<<"C2C">>, row(#{})),
    ?assertEqual(error, maps:find(<<"conversation_kind">>, Msg)),
    ?assertEqual(error, maps:find(<<"conversation_id">>, Msg)),
    ?assertEqual(<<"100">>, maps:get(<<"from">>, Msg)),
    ?assertEqual(<<"200">>, maps:get(<<"to">>, Msg)),
    ?assertEqual(<<"m-offline-1">>, maps:get(<<"id">>, Msg)).

offline_envelope_organization_row_carries_keys_test() ->
    Msg = message_ds:offline_envelope(
        <<"C2C">>,
        row(#{
            <<"conversation_kind">> => ?KIND,
            <<"conversation_id">> => 424242,
            <<"conv_seq">> => 9
        })
    ),
    ?assertEqual(?KIND, maps:get(<<"conversation_kind">>, Msg)),
    ?assertEqual(<<"424242">>, maps:get(<<"conversation_id">>, Msg)),
    ?assertEqual(9, maps:get(<<"conv_seq">>, Msg)).

offline_envelope_half_conversation_row_not_fabricated_test() ->
    OnlyKind = message_ds:offline_envelope(
        <<"C2C">>,
        row(#{
            <<"conversation_kind">> => ?KIND,
            <<"conversation_id">> => null
        })
    ),
    ?assertEqual(error, maps:find(<<"conversation_kind">>, OnlyKind)),
    ?assertEqual(error, maps:find(<<"conversation_id">>, OnlyKind)),
    OnlyId = message_ds:offline_envelope(
        <<"C2C">>,
        row(#{
            <<"conversation_kind">> => null,
            <<"conversation_id">> => 424242
        })
    ),
    ?assertEqual(error, maps:find(<<"conversation_kind">>, OnlyId)),
    ?assertEqual(error, maps:find(<<"conversation_id">>, OnlyId)).

admin_c2c_search_excludes_organization_rows_test() ->
    Sql = message_ds:build_adm_union_sql([c2c]),
    ?assertNotEqual(nomatch, binary:match(Sql, <<"AND m.conversation_kind IS NULL ">>)).

frame(Extra) ->
    Base = #{
        <<"id">> => <<"m-1">>,
        <<"type">> => <<"C2C">>,
        <<"from">> => <<"100">>,
        <<"to">> => <<"200">>,
        <<"msg_type">> => <<"text">>,
        <<"action">> => <<>>,
        <<"e2ee">> => null,
        <<"payload">> => #{<<"text">> => <<"hi">>},
        <<"created_at">> => 1750000000000
    },
    jsone:encode(maps:merge(Base, Extra)).

decode(Bin) ->
    message_ds:decode_websocket_message(Bin).

row(Extra) ->
    maps:merge(
        #{
            <<"msg_id">> => <<"m-offline-1">>,
            <<"id">> => <<"internal-1">>,
            <<"from_id">> => 100,
            <<"to_id">> => 200,
            <<"payload">> => <<>>,
            <<"msg_type">> => <<"text">>,
            <<"action">> => <<>>,
            <<"e2ee">> => null,
            <<"sender_did">> => <<"dev-sender">>,
            <<"created_at">> => 1750000000000,
            <<"server_ts">> => 1750000000001
        },
        Extra
    ).
