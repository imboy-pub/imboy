-module(msg_journal_c2c_action_tests).

-moduledoc """
PG30-ACTIONS-24H freeze v1 C2C read/ack action entry-chain EUnit suite.

Runs without PG and without a booted Ra: `imboy_journal` is mocked at the
exact wire the entry module uses (append/2), so every assertion pins the
frozen shapes — the event handed to `imboy_journal:append/2` field-by-field,
the CONFIRM/REJECT envelopes, the session-gate three states, the conversation
authority checks, and the deterministic event id (single target vs batch).
""".

-include_lib("eunit/include/eunit.hrl").

-define(UID, 91001).
-define(DID, <<"act-test-device">>).
-define(PEER, 91002).
-define(PARTITION, <<"act:91001:91002">>).
-define(LEADER, {imboy_journal@localhost, node()}).

%% ===================================================================
%% Fixture
%% ===================================================================

setup() ->
    application:set_env(imboy, env, test),
    meck:new(imboy_journal, [non_strict, no_link, passthrough]),
    ok.

cleanup(_) ->
    catch meck:unload(imboy_journal),
    ok.

auth_context() ->
    #{
        current_uid => ?UID,
        auth_did => ?DID,
        token_type => <<"app">>,
        surface => native
    }.

frame_data(PayloadOverrides) ->
    Payload = maps:merge(
        #{
            <<"action">> => <<"read">>,
            <<"peer">> => ?PEER,
            <<"msg_ids">> => [<<"m-1">>, <<"m-2">>],
            <<"read_at">> => 1700000000000,
            <<"correlation">> => <<"corr-1">>
        },
        PayloadOverrides
    ),
    #{<<"payload">> => Payload, journal_auth_context => auth_context()}.

%% The event map is the first argument of the single append/2 call.
captured_event() ->
    meck:capture(first, imboy_journal, append_if_session_lease, ['_', '_', '_'], 2).

expect_append(Result) ->
    meck:expect(imboy_journal, append_if_session_lease, 3, fun(_Proof, _Event, _Timeout) ->
        Result
    end).

committed_ok() ->
    expect_append(
        {ok, {ok, committed, event_id_read(), ?PARTITION, 1}, ?LEADER}
    ).

%% ===================================================================
%% §6 chain: append + CONFIRM shape
%% ===================================================================

read_accept_appends_frozen_event_shape_and_confirms_test_() ->
    {setup, fun setup/0, fun cleanup/1, fun(_) ->
        fun() ->
            committed_ok(),
            Result = msg_journal_c2c_action:c2c_action(<<"xid-1">>, ?UID, frame_data(#{})),
            {reply, Reply} = Result,
            %% CONFIRM envelope: action, partition_key, deterministic id,
            %% echoed targets + correlation.
            ?assertEqual(<<"c2c_action_confirm">>, maps:get(<<"action">>, Reply)),
            ?assertEqual(<<"S2C">>, maps:get(<<"type">>, Reply)),
            ?assertEqual(?PARTITION, maps:get(<<"partition_key">>, Reply)),
            ?assertEqual(<<"read">>, maps:get(<<"c2c_action">>, Reply)),
            ?assertEqual(event_id_read(), maps:get(<<"event_id">>, Reply)),
            ?assertEqual([<<"m-1">>, <<"m-2">>], maps:get(<<"msg_ids">>, Reply)),
            ?assertEqual(<<"corr-1">>, maps:get(<<"correlation">>, Reply)),
            ?assert(maps:is_key(<<"id">>, Reply)),
            %% Event shape, freeze v1 §1 field-by-field.
            Event = captured_event(),
            ?assertEqual(<<"message.c2c.action.v1">>, maps:get(event_type, Event)),
            ?assertEqual(1, maps:get(schema_version, Event)),
            ?assertEqual(<<"c2c_action_service">>, maps:get(producer_id, Event)),
            ?assertEqual(?PARTITION, maps:get(partition_key, Event)),
            ?assertEqual(event_id_read(), maps:get(event_id, Event)),
            ?assertEqual(event_id_read(), maps:get(idempotency_key, Event)),
            Payload = jsone:decode(maps:get(payload, Event), [{object_format, map}]),
            ?assertEqual(<<"pro">>, maps:get(<<"env">>, Payload)),
            ?assertEqual(?UID, maps:get(<<"uid">>, Payload)),
            ?assertEqual(?PEER, maps:get(<<"peer">>, Payload)),
            ?assertEqual(?DID, maps:get(<<"did">>, Payload)),
            ?assertEqual(<<"read">>, maps:get(<<"action">>, Payload)),
            ?assertEqual(?PARTITION, maps:get(<<"partition_key">>, Payload)),
            ?assertEqual([<<"m-1">>, <<"m-2">>], maps:get(<<"msg_ids">>, Payload)),
            ?assertEqual(1700000000000, maps:get(<<"read_at">>, Payload)),
            ?assert(is_integer(maps:get(<<"judged_at">>, Payload))),
            ?assertEqual(<<"corr-1">>, maps:get(<<"correlation">>, Payload))
        end
    end}.

duplicate_append_confirms_with_same_shape_test_() ->
    {setup, fun setup/0, fun cleanup/1, fun(_) ->
        fun() ->
            %% Machine idempotency (devack §4 precedent): duplicate -> same-shape
            %% CONFIRM.
            expect_append(
                {ok, {ok, duplicate, event_id_read(), ?PARTITION, 1}, ?LEADER}
            ),
            {reply, Reply} =
                msg_journal_c2c_action:c2c_action(<<"xid-2">>, ?UID, frame_data(#{})),
            ?assertEqual(<<"c2c_action_confirm">>, maps:get(<<"action">>, Reply)),
            ?assertEqual(event_id_read(), maps:get(<<"event_id">>, Reply)),
            ?assertEqual(?PARTITION, maps:get(<<"partition_key">>, Reply)),
            ?assertEqual(1, meck:num_calls(imboy_journal, append_if_session_lease, 3))
        end
    end}.

%% ===================================================================
%% Session gate three states (devack T04 §3)
%% ===================================================================

missing_auth_context_fails_closed_test_() ->
    {setup, fun setup/0, fun cleanup/1, fun(_) ->
        fun() ->
            committed_ok(),
            #{<<"payload">> := BarePayload} = frame_data(#{}),
            {reply, Reply} =
                msg_journal_c2c_action:c2c_action(<<"xid-3">>, ?UID, #{
                    <<"payload">> => BarePayload
                }),
            ?assertEqual(<<"c2c_action_rejected">>, maps:get(<<"action">>, Reply)),
            ?assertEqual(<<"ACT_REJECTED_TRANSIENT">>, maps:get(<<"reason">>, Reply)),
            ?assertEqual(0, meck:num_calls(imboy_journal, append_if_session_lease, 3))
        end
    end}.

auth_context_mismatch_fails_closed_test_() ->
    {setup, fun setup/0, fun cleanup/1, fun(_) ->
        fun() ->
            committed_ok(),
            %% Auth uid disagrees with the routed uid.
            Foreign =
                (frame_data(#{}))#{
                    journal_auth_context =>
                        (auth_context())#{current_uid := 66666}
                },
            {reply, Reply} =
                msg_journal_c2c_action:c2c_action(<<"xid-4">>, ?UID, Foreign),
            ?assertEqual(<<"ACT_REJECTED_TRANSIENT">>, maps:get(<<"reason">>, Reply)),
            ?assertEqual(0, meck:num_calls(imboy_journal, append_if_session_lease, 3))
        end
    end}.

empty_did_fails_closed_test_() ->
    {setup, fun setup/0, fun cleanup/1, fun(_) ->
        fun() ->
            committed_ok(),
            EmptyDid =
                (frame_data(#{}))#{
                    journal_auth_context => (auth_context())#{auth_did := <<>>}
                },
            {reply, Reply} =
                msg_journal_c2c_action:c2c_action(<<"xid-5">>, ?UID, EmptyDid),
            ?assertEqual(<<"ACT_REJECTED_TRANSIENT">>, maps:get(<<"reason">>, Reply)),
            ?assertEqual(0, meck:num_calls(imboy_journal, append_if_session_lease, 3))
        end
    end}.

%% ===================================================================
%% Conversation authority + shape validation (permanent rejects)
%% ===================================================================

invalid_action_rejected_test_() ->
    {setup, fun setup/0, fun cleanup/1, fun(_) ->
        fun() ->
            committed_ok(),
            {reply, Reply} =
                msg_journal_c2c_action:c2c_action(
                    <<"xid-6">>,
                    ?UID,
                    frame_data(#{<<"action">> => <<"revoke">>})
                ),
            ?assertEqual(<<"c2c_action_rejected">>, maps:get(<<"action">>, Reply)),
            ?assertEqual(<<"ACT_REJECTED_INVALID">>, maps:get(<<"reason">>, Reply)),
            ?assertEqual(0, meck:num_calls(imboy_journal, append_if_session_lease, 3))
        end
    end}.

empty_targets_rejected_test_() ->
    {setup, fun setup/0, fun cleanup/1, fun(_) ->
        fun() ->
            committed_ok(),
            {reply, Reply} =
                msg_journal_c2c_action:c2c_action(
                    <<"xid-7">>,
                    ?UID,
                    frame_data(#{<<"msg_ids">> => []})
                ),
            ?assertEqual(<<"ACT_REJECTED_INVALID">>, maps:get(<<"reason">>, Reply)),
            ?assertEqual(0, meck:num_calls(imboy_journal, append_if_session_lease, 3))
        end
    end}.

oversized_batch_rejected_test_() ->
    {setup, fun setup/0, fun cleanup/1, fun(_) ->
        fun() ->
            committed_ok(),
            TooMany = [integer_to_binary(I) || I <- lists:seq(1, 201)],
            {reply, Reply} =
                msg_journal_c2c_action:c2c_action(
                    <<"xid-8">>,
                    ?UID,
                    frame_data(#{<<"msg_ids">> => TooMany})
                ),
            ?assertEqual(<<"ACT_REJECTED_INVALID">>, maps:get(<<"reason">>, Reply)),
            ?assertEqual(0, meck:num_calls(imboy_journal, append_if_session_lease, 3))
        end
    end}.

foreign_cursor_key_rejected_test_() ->
    {setup, fun setup/0, fun cleanup/1, fun(_) ->
        fun() ->
            committed_ok(),
            %% Session gate: a cursor key outside the authenticated user's own
            %% conversation domains never reaches append.
            {reply, Reply} =
                msg_journal_c2c_action:c2c_action(
                    <<"xid-9">>,
                    ?UID,
                    frame_data(#{
                        <<"peer">> => undefined,
                        <<"partition_key">> => <<"c2c:77777:88888">>
                    })
                ),
            ?assertEqual(<<"ACT_REJECTED_INVALID">>, maps:get(<<"reason">>, Reply)),
            ?assertEqual(0, meck:num_calls(imboy_journal, append_if_session_lease, 3))
        end
    end}.

owned_cursor_key_derives_peer_test_() ->
    {setup, fun setup/0, fun cleanup/1, fun(_) ->
        fun() ->
            committed_ok(),
            %% devack wire form: owned `c2c:{min}:{max}` cursor key derives the
            %% peer; the act partition is stamped from the authenticated uid.
            {reply, Reply} =
                msg_journal_c2c_action:c2c_action(
                    <<"xid-10">>,
                    ?UID,
                    frame_data(#{
                        <<"peer">> => undefined,
                        <<"partition_key">> => msg_archive_repo:conv_key(
                            <<"c2c">>, ?UID, ?PEER
                        )
                    })
                ),
            ?assertEqual(<<"c2c_action_confirm">>, maps:get(<<"action">>, Reply)),
            ?assertEqual(?PARTITION, maps:get(<<"partition_key">>, Reply)),
            ?assertEqual(?PARTITION, maps:get(partition_key, captured_event()))
        end
    end}.

self_peer_rejected_test_() ->
    {setup, fun setup/0, fun cleanup/1, fun(_) ->
        fun() ->
            committed_ok(),
            {reply, Reply} =
                msg_journal_c2c_action:c2c_action(
                    <<"xid-11">>,
                    ?UID,
                    frame_data(#{<<"peer">> => ?UID})
                ),
            ?assertEqual(<<"ACT_REJECTED_INVALID">>, maps:get(<<"reason">>, Reply)),
            ?assertEqual(0, meck:num_calls(imboy_journal, append_if_session_lease, 3))
        end
    end}.

client_claimed_act_partition_is_not_a_coordinate_test_() ->
    {setup, fun setup/0, fun cleanup/1, fun(_) ->
        fun() ->
            committed_ok(),
            %% A client-forged `act:` partition is never trusted; coordinates
            %% come from the owned cursor key or the explicit peer only.
            {reply, Reply} =
                msg_journal_c2c_action:c2c_action(
                    <<"xid-12">>,
                    ?UID,
                    frame_data(#{
                        <<"peer">> => undefined,
                        <<"partition_key">> => <<"act:91001:91002">>
                    })
                ),
            ?assertEqual(<<"ACT_REJECTED_INVALID">>, maps:get(<<"reason">>, Reply)),
            ?assertEqual(0, meck:num_calls(imboy_journal, append_if_session_lease, 3))
        end
    end}.

%% ===================================================================
%% Fail-closed journal branches
%% ===================================================================

journal_unreachable_fails_closed_transient_test_() ->
    {setup, fun setup/0, fun cleanup/1, fun(_) ->
        fun() ->
            expect_append({error, noproc}),
            {reply, Reply} =
                msg_journal_c2c_action:c2c_action(<<"xid-13">>, ?UID, frame_data(#{})),
            ?assertEqual(<<"c2c_action_rejected">>, maps:get(<<"action">>, Reply)),
            ?assertEqual(<<"ACT_REJECTED_TRANSIENT">>, maps:get(<<"reason">>, Reply)),
            ?assertEqual(<<"corr-1">>, maps:get(<<"correlation">>, Reply))
        end
    end}.

journal_timeout_fails_closed_transient_test_() ->
    {setup, fun setup/0, fun cleanup/1, fun(_) ->
        fun() ->
            expect_append({timeout, ?LEADER}),
            {reply, Reply} =
                msg_journal_c2c_action:c2c_action(<<"xid-14">>, ?UID, frame_data(#{})),
            ?assertEqual(<<"ACT_REJECTED_TRANSIENT">>, maps:get(<<"reason">>, Reply))
        end
    end}.

%% ===================================================================
%% Identity stamping + ack action + deterministic ids
%% ===================================================================

context_stamps_uid_did_and_partition_ignoring_frame_values_test_() ->
    {setup, fun setup/0, fun cleanup/1, fun(_) ->
        fun() ->
            committed_ok(),
            %% Identity stamping: uid/did come from the connection context and
            %% a forged payload <<"did">> is ignored. The peer is a validated
            %% FRAME coordinate (like devack's cursor key), not a stamped
            %% identity: an explicit decimal peer selects the conversation and
            %% the act partition is stamped from the authenticated uid + that
            %% peer.
            {reply, _Reply} =
                msg_journal_c2c_action:c2c_action(
                    <<"xid-15">>,
                    ?UID,
                    frame_data(#{
                        <<"did">> => <<"forged-device">>,
                        <<"peer">> => 66666
                    })
                ),
            Payload = jsone:decode(
                maps:get(payload, captured_event()), [{object_format, map}]
            ),
            ?assertEqual(?UID, maps:get(<<"uid">>, Payload)),
            ?assertEqual(?DID, maps:get(<<"did">>, Payload)),
            ?assertEqual(66666, maps:get(<<"peer">>, Payload)),
            ?assertEqual(<<"act:91001:66666">>, maps:get(<<"partition_key">>, Payload))
        end
    end}.

ack_action_accepts_and_confirms_test_() ->
    {setup, fun setup/0, fun cleanup/1, fun(_) ->
        fun() ->
            expect_append(
                {ok, {ok, committed, event_id_ack(), ?PARTITION, 1}, ?LEADER}
            ),
            {reply, Reply} =
                msg_journal_c2c_action:c2c_action(
                    <<"xid-16">>,
                    ?UID,
                    frame_data(#{<<"action">> => <<"ack">>})
                ),
            ?assertEqual(<<"c2c_action_confirm">>, maps:get(<<"action">>, Reply)),
            Event = captured_event(),
            Payload = jsone:decode(maps:get(payload, Event), [{object_format, map}]),
            ?assertEqual(<<"ack">>, maps:get(<<"action">>, Payload)),
            ?assertEqual(event_id_ack(), maps:get(event_id, Event))
        end
    end}.

integer_msg_ids_are_normalized_test_() ->
    {setup, fun setup/0, fun cleanup/1, fun(_) ->
        fun() ->
            committed_ok(),
            {reply, _Reply} =
                msg_journal_c2c_action:c2c_action(
                    <<"xid-17">>,
                    ?UID,
                    frame_data(#{<<"msg_ids">> => [12345, 12345, <<"67">>]})
                ),
            Event = captured_event(),
            Payload = jsone:decode(maps:get(payload, Event), [{object_format, map}]),
            ?assertEqual([<<"12345">>, <<"67">>], maps:get(<<"msg_ids">>, Payload))
        end
    end}.

registry_builtin_routes_are_wired_test() ->
    {ok, {Module, Function}} =
        imboy_ws_action_registry:builtin_lookup(<<"c2c">>, <<"read_action">>),
    ?assertEqual(msg_journal_c2c_action, Module),
    ?assertEqual(c2c_action, Function),
    {ok, {Module2, Function2}} =
        imboy_ws_action_registry:builtin_lookup(<<"c2c">>, <<"ack_action">>),
    ?assertEqual(msg_journal_c2c_action, Module2),
    ?assertEqual(c2c_action, Function2).

event_id_is_deterministic_and_freeze_shaped_test() ->
    %% Single target: the contract slot carries the plain msg id.
    Single = msg_journal_c2c_action:action_event_id(?UID, ?PEER, <<"read">>, [<<"m-1">>]),
    ?assertEqual(<<"act:91001:91002:read:m-1">>, Single),
    ?assertEqual(
        Single, msg_journal_c2c_action:action_event_id(?UID, ?PEER, <<"read">>, [<<"m-1">>])
    ),
    %% Multi target: deterministic digest over the sorted target set (order-
    %% independent).
    BatchA = msg_journal_c2c_action:action_event_id(?UID, ?PEER, <<"read">>, [
        <<"m-2">>, <<"m-1">>
    ]),
    BatchB = msg_journal_c2c_action:action_event_id(?UID, ?PEER, <<"read">>, [
        <<"m-1">>, <<"m-2">>
    ]),
    ?assertEqual(BatchA, BatchB),
    ?assertMatch(
        <<"act:91001:91002:read:batch:", _/binary>>, BatchA
    ),
    %% Different actions map to different ids.
    ?assertNotEqual(
        msg_journal_c2c_action:action_event_id(?UID, ?PEER, <<"read">>, [<<"m-1">>]),
        msg_journal_c2c_action:action_event_id(?UID, ?PEER, <<"ack">>, [<<"m-1">>])
    ),
    %% Partition: `act:{uid}:{peer}` (freeze v1).
    ?assertEqual(
        <<"act:91001:91002">>, msg_journal_c2c_action:action_partition_key(?UID, ?PEER)
    ).

decode_event_validates_frozen_payload_shape_test() ->
    Good = jsone:encode(#{
        <<"env">> => <<"pro">>,
        <<"uid">> => ?UID,
        <<"peer">> => ?PEER,
        <<"did">> => ?DID,
        <<"action">> => <<"read">>,
        <<"partition_key">> => ?PARTITION,
        <<"msg_ids">> => [<<"m-1">>],
        <<"read_at">> => 1700000000000,
        <<"judged_at">> => 1700000000001,
        <<"correlation">> => <<"c">>
    }),
    {ok, Payload} = msg_journal_c2c_action:decode_event(Good),
    ?assertEqual(<<"read">>, maps:get(<<"action">>, Payload)),
    %% Not a binary (bad JSON) / wrong types / missing fields / partition
    %% mismatch all degrade to an explicit decode error for the projector's
    %% WARN+skip lane.
    ?assertMatch({error, _}, msg_journal_c2c_action:decode_event(<<"{bad json">>)),
    ?assertMatch(
        {error, _},
        msg_journal_c2c_action:decode_event(
            jsone:encode(maps:without([<<"judged_at">>], jsone:decode(Good)))
        )
    ),
    ?assertMatch(
        {error, _},
        msg_journal_c2c_action:decode_event(
            jsone:encode((jsone:decode(Good))#{<<"action">> => <<"revoke">>})
        )
    ),
    ?assertMatch(
        {error, _},
        msg_journal_c2c_action:decode_event(
            jsone:encode((jsone:decode(Good))#{<<"msg_ids">> => []})
        )
    ),
    ?assertMatch(
        {error, _},
        msg_journal_c2c_action:decode_event(
            jsone:encode((jsone:decode(Good))#{<<"partition_key">> => <<"act:1:2">>})
        )
    ),
    ?assertMatch(
        {error, _},
        msg_journal_c2c_action:decode_event(
            jsone:encode((jsone:decode(Good))#{<<"peer">> => ?UID})
        )
    ),
    ?assertMatch({error, _}, msg_journal_c2c_action:decode_event(not_a_binary)).

%% ===================================================================
%% Internals
%% ===================================================================

event_id_read() ->
    msg_journal_c2c_action:action_event_id(?UID, ?PEER, <<"read">>, [<<"m-1">>, <<"m-2">>]).

event_id_ack() ->
    msg_journal_c2c_action:action_event_id(?UID, ?PEER, <<"ack">>, [<<"m-1">>, <<"m-2">>]).
