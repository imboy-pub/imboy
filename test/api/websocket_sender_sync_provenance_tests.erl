-module(websocket_sender_sync_provenance_tests).
-include_lib("eunit/include/eunit.hrl").
-include("eunit_setup.hrl").
-include("imboy_frame.hrl").

actual_websocket_input_controls_plain_sender_sync_test_() ->
    [
        {atom_to_list(Name), sender_sync_case(Format, Kind, Accepted)}
     || {Name, Format, Kind, Accepted} <- [
            {current_json_null, json_v2, explicit_null, true},
            {json_missing_is_not_plain_authority, json_v2, missing, true},
            {json_binary_marker_cannot_authorize, json_v2, forged_marker, true},
            {legacy_json_defaults_cannot_authorize, json_v2, legacy, false},
            {current_protobuf_none, protobuf_v2, missing, true},
            {text_json_missing_is_not_plain_authority, json_text, missing, true},
            {authenticated_sender_overrides_json_fields, json_v2, spoofed_sender, true}
        ]
    ].

sender_sync_case(Format, Kind, Accepted) ->
    ?WITH_MECKS(
        [
            {elib_log, [
                {internal_log, 4, fun(_, _, _, _) -> ok end},
                {internal_log, 5, fun(_, _, _, _, _) -> ok end}
            ]},
            {auth_ds, [{current_uid, 1, fun(_) -> 100 end}]},
            {throttle, [{check, 2, fun(_, _) -> ok end}]},
            {imboy_rate_limit, [{check, 2, fun(_, _) -> {ok, 1, 1} end}]},
            {msg_rate_logic, [{check_and_record, 1, fun(_) -> ok end}]},
            {friend_ds, [{check_relationship_result, 2, fun(200, 100) -> {true, false} end}]},
            {ai_agent_ds, [{is_agent, 1, fun(200) -> false end}]},
            {bot_ds, [{is_bot, 1, fun(_) -> false end}]},
            {imboy_journal, [
                {partition_cutover, 2, fun(_, _) ->
                    {ok, {ok, #{cutover_epoch => 7, journal_start_seq => 1, conv_start_seq => 7}},
                        leader}
                end}
            ]},
            {msg_journal_c2c_lease_cache, [
                {get, 3, fun(_Auth, 200, _Timeout) ->
                    {ok, lease, #{actor => 100, subject => 200, device => <<"native-a">>}}
                end}
            ]},
            {msg_journal_writer, [
                {append_context_with_lease, 4, fun(_Context, 7, _Proof, _Timeout) ->
                    {ok, new, <<"c2c:100:200">>, 1}
                end}
            ]},
            {msg_journal_c2c_delivery, [{after_append, 3, fun(_, _, _) -> ok end}]},
            {billing_meter, [{meter, 2, fun(_, _) -> ok end}]},
            {elib_async, [
                {async_retry, 3, fun(F, 3, 1000) ->
                    F(),
                    ok
                end},
                {async, 1, fun(F) ->
                    F(),
                    self()
                end}
            ]},
            {push_notification_logic, [{maybe_push_for_c2c, 4, fun(_, _, _, _) -> ok end}]},
            {elib_retry_config, [{intervals, 1, fun(<<"c2c">>) -> [0] end}]},
            {message_ds, [
                {send_next, 6, fun(_, _, _, _, _, _) ->
                    erlang:error(legacy_send_next_called)
                end}
            ]},
            {imboy_message_helper, [
                {encode_and_send, 4, fun(_, _, _, _) ->
                    erlang:error(legacy_encode_and_send_called)
                end}
            ]}
        ],
        fun() ->
            State = #{
                current_uid => 100,
                did => <<"native-a">>,
                dtype => <<"macos">>,
                protocol => protobuf,
                framing => v2
            },
            Wire = wire_message(Kind),
            {Frame, ActualState} =
                case Format of
                    json_v2 ->
                        {
                            {binary,
                                imboy_frame:encode(?FRAME_TYPE_MSG_C2C, 0, jsone:encode(Wire))},
                            State
                        };
                    protobuf_v2 ->
                        Payload = imboy_codec:encode_payload(protobuf, <<"text">>, #{
                            body => <<"owned-test">>
                        }),
                        Pb = imboy_codec:encode(protobuf, Wire#{<<"payload">> => Payload}),
                        {{binary, imboy_frame:encode(?FRAME_TYPE_MSG_C2C, 0, Pb)}, State};
                    json_text ->
                        {{text, jsone:encode(Wire)}, State#{protocol => json, framing => none}}
                end,
            Result = websocket_handler:websocket_handle(Frame, ActualState),
            case Accepted of
                true ->
                    ?assertMatch({ok, ActualState, hibernate}, Result),
                    ?assertEqual(
                        1, meck:num_calls(msg_journal_writer, append_context_with_lease, 4)
                    ),
                    Context = meck:capture(
                        1, msg_journal_writer, append_context_with_lease, 4, 1
                    ),
                    assert_outbound_context(Context),
                    Ack =
                        receive
                            {journal_commit_ack, Ack0} -> Ack0
                        after 1000 ->
                            error(missing_journal_commit_ack)
                        end,
                    ?assertEqual(<<"C2C_SERVER_ACK">>, maps:get(<<"type">>, Ack)),
                    ?assertEqual(<<"source-bound-mid">>, maps:get(<<"in_reply_to">>, Ack)),
                    ?assertEqual(7, maps:get(<<"conv_seq">>, Ack));
                false ->
                    ?assertMatch({reply, _, ActualState, hibernate}, Result),
                    ?assertEqual(
                        0, meck:num_calls(msg_journal_writer, append_context_with_lease, 4)
                    )
            end,
            ?assertEqual(
                case Accepted of
                    true -> 1;
                    false -> 0
                end,
                meck:num_calls(push_notification_logic, maybe_push_for_c2c, 4)
            )
        end
    ).

wire_message(Kind) ->
    Base = #{
        <<"id">> => <<"source-bound-mid">>,
        <<"type">> => <<"C2C">>,
        <<"from">> => 100,
        <<"to">> => 200,
        <<"msg_type">> => <<"text">>,
        <<"action">> => <<>>,
        <<"payload">> => #{<<"text">> => <<"owned-test">>},
        <<"created_at">> => 1700000000123
    },
    case Kind of
        explicit_null ->
            Base#{<<"e2ee">> => null};
        missing ->
            Base;
        forged_marker ->
            Base#{<<"sender_sync_plain_eligible">> => true};
        spoofed_sender ->
            Base#{
                <<"e2ee">> => null,
                <<"from">> => 999,
                <<"sender_did">> => <<"forged-device">>
            };
        legacy ->
            (maps:without([<<"msg_type">>, <<"action">>], Base))#{
                <<"payload">> => #{<<"text">> => <<"owned-test">>, <<"msg_type">> => <<"text">>}
            }
    end.

assert_outbound_context(Context) ->
    ?assertEqual(100, maps:get(from_id, Context)),
    ?assertEqual(200, maps:get(to_id, Context)),
    ?assertEqual(<<"native-a">>, maps:get(sender_did, Context)),
    ?assertEqual(null, maps:get(e2ee, Context)),
    ?assertNot(maps:is_key(sender_sync_plain_eligible, Context)),
    ?assertNot(maps:is_key(<<"sender_sync_plain_eligible">>, Context)).

raw_json_provenance_precedes_compatibility_defaults_test() ->
    lists:foreach(
        fun({Wire, Expected}) ->
            Decoded = message_ds:decode_websocket_message(jsone:encode(Wire)),
            ?assertEqual(Expected, maps:get(sender_sync_plain_eligible, Decoded)),
            ?assertNot(maps:is_key(<<"sender_sync_plain_eligible">>, Decoded))
        end,
        [
            {wire_message(explicit_null), true},
            {wire_message(missing), false},
            {wire_message(forged_marker), false},
            {(wire_message(legacy))#{<<"e2ee">> => null}, false},
            {(wire_message(explicit_null))#{<<"e2ee">> => #{<<"version">> => 2}}, false},
            {(wire_message(explicit_null))#{<<"e2ee">> => <<"unknown-legacy">>}, false}
        ]
    ).
