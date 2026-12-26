-module(msg_journal_device_ack_tests).

-moduledoc """
M08 / C-04 方案A device ACK entry-chain EUnit suite (freeze §1/§4/§6).

Runs without PG and without a booted Ra: `imboy_journal` is mocked at the exact
wire the entry module uses via msg_journal_route (append_if_session_lease/3,
list_partitions/0, partition_cutover/2), so every assertion below pins the
frozen shapes — the event handed to `imboy_journal:append_if_session_lease/3`, the CONFIRM/REJECT envelopes, the
AHEAD / TRANSIENT fail-closed branches, and the uid/did stamping rule (T04 §3:
frame values never trusted).
""".

-include_lib("eunit/include/eunit.hrl").

-define(UID, 91001).
-define(DID, <<"devack-test-device">>).
-define(PEER, 91002).
-define(PARTITION, <<"c2c:91001:91002">>).
-define(LEADER, {imboy_journal@localhost, node()}).

%% ===================================================================
%% Fixture
%% ===================================================================

setup() ->
    application:set_env(imboy, env, test),
    application:set_env(imboy, device_ack_committed_ttl_ms, 0),
    ok = msg_journal_device_ack:cache_clear(),
    meck:new(imboy_journal, [non_strict, no_link, passthrough]),
    ok.

cleanup(_) ->
    catch meck:unload(imboy_journal),
    ok = msg_journal_device_ack:cache_clear(),
    ok.

journal_committed_ok() ->
    %% list_partitions/0 -> {ok, Value, Leader} (query_reply-unwrapable shape)
    meck:expect(imboy_journal, list_partitions, 0, fun() ->
        {ok, [{?PARTITION, 10}], ?LEADER}
    end),
    meck:expect(imboy_journal, partition_cutover, 2, fun(_P, _T) ->
        {ok,
            {ok, #{
                partition_key => ?PARTITION,
                tenant => <<"t">>,
                cutover_epoch => 1,
                journal_start_seq => 1,
                conv_start_seq => 43,
                legacy_high_water_seq => 42
            }},
            ?LEADER}
    end).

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
            <<"env">> => <<"pro">>,
            <<"uid">> => ?UID,
            <<"did">> => ?DID,
            <<"partition_key">> => ?PARTITION,
            %% Freeze §6: applied_seq travels as a decimal string.
            <<"applied_seq">> => <<"8">>,
            <<"last_event_id">> => <<"le-1">>,
            <<"protocol_version">> => 1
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

%% ===================================================================
%% §6 chain: committed query + append + CONFIRM shape
%% ===================================================================

accept_appends_frozen_event_shape_and_confirms_test_() ->
    {setup, fun setup/0, fun cleanup/1, fun(_) ->
        fun() ->
            journal_committed_ok(),
            %% Ra committed form seen by msg_journal_writer:normalize_append_result
            expect_append({ok, {ok, committed, event_id(), devack_partition(), 3}, ?LEADER}),
            Result = msg_journal_device_ack:device_ack(<<"xid-1">>, ?UID, frame_data(#{})),
            {reply, Reply} = Result,
            %% CONFIRM envelope (freeze §6): action, partition_key, decimal
            %% acked_seq == accepted applied_seq, correlation == last_event_id.
            ?assertEqual(<<"device_ack_confirm">>, maps:get(<<"action">>, Reply)),
            ?assertEqual(?PARTITION, maps:get(<<"partition_key">>, Reply)),
            ?assertEqual(<<"8">>, maps:get(<<"acked_seq">>, Reply)),
            ?assertEqual(<<"le-1">>, maps:get(<<"correlation">>, Reply)),
            ?assertEqual(<<"S2C">>, maps:get(<<"type">>, Reply)),
            %% Frame class contract (websocket_handler msg_to_v2_frame_type):
            %% the default branch must stay MSG_S2C; type is present and never
            %% maps a confirm to the 0x03 ACK lane.
            ?assert(maps:is_key(<<"id">>, Reply)),
            %% Event shape, freeze §1 field-by-field.
            Event = captured_event(),
            ?assertEqual(<<"sync.device_ack.v1">>, maps:get(event_type, Event)),
            ?assertEqual(1, maps:get(schema_version, Event)),
            ?assertEqual(<<"device_ack_service">>, maps:get(producer_id, Event)),
            ?assertEqual(devack_partition(), maps:get(partition_key, Event)),
            ?assertEqual(event_id(), maps:get(event_id, Event)),
            ?assertEqual(event_id(), maps:get(idempotency_key, Event)),
            Payload = jsone:decode(maps:get(payload, Event), [{object_format, map}]),
            ?assertEqual(<<"pro">>, maps:get(<<"env">>, Payload)),
            ?assertEqual(?UID, maps:get(<<"uid">>, Payload)),
            ?assertEqual(?DID, maps:get(<<"did">>, Payload)),
            ?assertEqual(?PARTITION, maps:get(<<"partition_key">>, Payload)),
            ?assertEqual(8, maps:get(<<"applied_seq">>, Payload)),
            ?assertEqual(<<"le-1">>, maps:get(<<"last_event_id">>, Payload)),
            ?assertEqual(1, maps:get(<<"protocol_version">>, Payload)),
            %% Audit field = admission-time observed committed (10 here: high
            %% water 10 == journal_start 1 -> conv 43 + (10 - 1) = 52).
            ?assertEqual(52, maps:get(<<"committed_observed">>, Payload))
        end
    end}.

duplicate_append_confirms_with_same_shape_test_() ->
    {setup, fun setup/0, fun cleanup/1, fun(_) ->
        fun() ->
            journal_committed_ok(),
            %% Machine idempotency (freeze §4): duplicate -> same-shape CONFIRM.
            expect_append({ok, {ok, duplicate, event_id(), devack_partition(), 3}, ?LEADER}),
            {reply, Reply} =
                msg_journal_device_ack:device_ack(<<"xid-2">>, ?UID, frame_data(#{})),
            ?assertEqual(<<"device_ack_confirm">>, maps:get(<<"action">>, Reply)),
            ?assertEqual(<<"8">>, maps:get(<<"acked_seq">>, Reply)),
            ?assertEqual(?PARTITION, maps:get(<<"partition_key">>, Reply)),
            ?assertEqual(1, meck:num_calls(imboy_journal, append_if_session_lease, 3))
        end
    end}.

%% ===================================================================
%% §4 AHEAD + §3 fail-closed branches
%% ===================================================================

ack_ahead_of_cache_refreshes_committed_watermark_test_() ->
    {setup, fun setup/0, fun cleanup/1, fun(_) ->
        fun() ->
            journal_committed_ok(),
            application:set_env(imboy, device_ack_committed_ttl_ms, 5000),
            ?assertEqual(
                {ok, 52}, msg_journal_device_ack:committed_for_partition(?PARTITION, 1000)
            ),
            meck:expect(imboy_journal, list_partitions, 0, fun() ->
                {ok, [{?PARTITION, 11}], ?LEADER}
            end),
            meck:expect(imboy_journal, append_if_session_lease, 3, fun(
                _Proof, #{event_id := Id}, _
            ) ->
                {ok, {ok, committed, Id, devack_partition(), 3}, ?LEADER}
            end),
            {reply, Reply} = msg_journal_device_ack:device_ack(
                <<"refresh-1">>, ?UID, frame_data(#{<<"applied_seq">> => <<"53">>})
            ),
            ?assertEqual(<<"device_ack_confirm">>, maps:get(<<"action">>, Reply)),
            ?assertEqual(<<"53">>, maps:get(<<"acked_seq">>, Reply))
        end
    end}.

ahead_claim_is_rejected_test_() ->
    {setup, fun setup/0, fun cleanup/1, fun(_) ->
        fun() ->
            %% committed observation = 52 (high water 10), applied 99 -> AHEAD.
            journal_committed_ok(),
            expect_append({ok, {ok, committed, event_id(), devack_partition(), 3}, ?LEADER}),
            {reply, Reply} =
                msg_journal_device_ack:device_ack(
                    <<"xid-3">>,
                    ?UID,
                    frame_data(#{
                        <<"applied_seq">> => <<"99">>
                    })
                ),
            ?assertEqual(<<"device_ack_rejected">>, maps:get(<<"action">>, Reply)),
            ?assertEqual(<<"ACK_REJECTED_AHEAD">>, maps:get(<<"reason">>, Reply)),
            ?assertEqual(?PARTITION, maps:get(<<"partition_key">>, Reply)),
            ?assertEqual(<<"le-1">>, maps:get(<<"correlation">>, Reply)),
            ?assertEqual(0, meck:num_calls(imboy_journal, append_if_session_lease, 3))
        end
    end}.

journal_unreachable_fails_closed_transient_test_() ->
    {setup, fun setup/0, fun cleanup/1, fun(_) ->
        fun() ->
            journal_committed_ok(),
            expect_append({error, noproc}),
            {reply, Reply} =
                msg_journal_device_ack:device_ack(<<"xid-4">>, ?UID, frame_data(#{})),
            ?assertEqual(<<"device_ack_rejected">>, maps:get(<<"action">>, Reply)),
            ?assertEqual(<<"ACK_REJECTED_TRANSIENT">>, maps:get(<<"reason">>, Reply)),
            ?assertEqual(<<"le-1">>, maps:get(<<"correlation">>, Reply))
        end
    end}.

journal_timeout_fails_closed_transient_test_() ->
    {setup, fun setup/0, fun cleanup/1, fun(_) ->
        fun() ->
            journal_committed_ok(),
            expect_append({timeout, ?LEADER}),
            {reply, Reply} =
                msg_journal_device_ack:device_ack(<<"xid-5">>, ?UID, frame_data(#{})),
            ?assertEqual(<<"ACK_REJECTED_TRANSIENT">>, maps:get(<<"reason">>, Reply))
        end
    end}.

unowned_cutover_has_no_committed_watermark_test_() ->
    {setup, fun setup/0, fun cleanup/1, fun(_) ->
        fun() ->
            %% Conversation never cut over: journal has no committed authority
            %% for it -> the AHEAD check cannot be established -> TRANSIENT.
            meck:expect(imboy_journal, list_partitions, 0, fun() ->
                {ok, [{?PARTITION, 7}], ?LEADER}
            end),
            meck:expect(imboy_journal, partition_cutover, 2, fun(_P, _T) ->
                {ok, {ok, unowned}, ?LEADER}
            end),
            {reply, Reply} =
                msg_journal_device_ack:device_ack(<<"xid-6">>, ?UID, frame_data(#{})),
            ?assertEqual(<<"ACK_REJECTED_TRANSIENT">>, maps:get(<<"reason">>, Reply)),
            ?assertEqual(0, meck:num_calls(imboy_journal, append_if_session_lease, 3))
        end
    end}.

journal_partition_listing_unavailable_is_transient_test_() ->
    {setup, fun setup/0, fun cleanup/1, fun(_) ->
        fun() ->
            meck:expect(imboy_journal, list_partitions, 0, fun() ->
                {error, journal_down}
            end),
            {reply, Reply} =
                msg_journal_device_ack:device_ack(<<"xid-7">>, ?UID, frame_data(#{})),
            ?assertEqual(<<"ACK_REJECTED_TRANSIENT">>, maps:get(<<"reason">>, Reply)),
            ?assertEqual(0, meck:num_calls(imboy_journal, partition_cutover, 2))
        end
    end}.

%% ===================================================================
%% T04 §3: uid/did stamped from connection context, frame values ignored
%% ===================================================================

context_stamps_uid_and_did_ignoring_frame_values_test_() ->
    {setup, fun setup/0, fun cleanup/1, fun(_) ->
        fun() ->
            journal_committed_ok(),
            expect_append({ok, {ok, committed, event_id(), devack_partition(), 3}, ?LEADER}),
            %% Forged frame identity: a foreign uid and device in the payload.
            {reply, _Reply} =
                msg_journal_device_ack:device_ack(
                    <<"xid-8">>,
                    ?UID,
                    frame_data(#{
                        <<"uid">> => 66666,
                        <<"did">> => <<"forged-device">>
                    })
                ),
            Payload = jsone:decode(
                maps:get(payload, captured_event()), [{object_format, map}]
            ),
            ?assertEqual(?UID, maps:get(<<"uid">>, Payload)),
            ?assertEqual(?DID, maps:get(<<"did">>, Payload)),
            ?assertEqual(devack_partition(), maps:get(partition_key, captured_event()))
        end
    end}.

foreign_conversation_cursor_key_rejected_test_() ->
    {setup, fun setup/0, fun cleanup/1, fun(_) ->
        fun() ->
            journal_committed_ok(),
            expect_append({ok, {ok, committed, event_id(), devack_partition(), 3}, ?LEADER}),
            %% Session gate: a cursor key outside the authenticated user's own
            %% conversation domains never reaches append.
            {reply, Reply} =
                msg_journal_device_ack:device_ack(
                    <<"xid-9">>,
                    ?UID,
                    frame_data(#{
                        <<"partition_key">> => <<"c2c:77777:88888">>
                    })
                ),
            ?assertEqual(<<"ACK_REJECTED_TRANSIENT">>, maps:get(<<"reason">>, Reply)),
            ?assertEqual(0, meck:num_calls(imboy_journal, append_if_session_lease, 3))
        end
    end}.

missing_auth_context_fails_closed_test_() ->
    {setup, fun setup/0, fun cleanup/1, fun(_) ->
        fun() ->
            journal_committed_ok(),
            expect_append({ok, {ok, committed, event_id(), devack_partition(), 3}, ?LEADER}),
            %% Route without the stamped journal_auth_context (defence in depth:
            %% cannot happen behind the real WS gate, must still fail closed).
            #{<<"payload">> := BarePayload} = frame_data(#{}),
            {reply, Reply} =
                msg_journal_device_ack:device_ack(<<"xid-10">>, ?UID, #{
                    <<"payload">> => BarePayload
                }),
            ?assertEqual(<<"ACK_REJECTED_TRANSIENT">>, maps:get(<<"reason">>, Reply)),
            ?assertEqual(0, meck:num_calls(imboy_journal, append_if_session_lease, 3))
        end
    end}.

%% ===================================================================
%% Registry wiring + event decode shared with the projector
%% ===================================================================

registry_builtin_route_is_wired_test() ->
    {ok, {Module, Function}} =
        imboy_ws_action_registry:builtin_lookup(<<"c2c">>, <<"device_ack">>),
    ?assertEqual(msg_journal_device_ack, Module),
    ?assertEqual(device_ack, Function).

decode_event_validates_frozen_payload_shape_test() ->
    Good = jsone:encode(#{
        <<"env">> => <<"pro">>,
        <<"uid">> => ?UID,
        <<"did">> => ?DID,
        <<"partition_key">> => ?PARTITION,
        <<"applied_seq">> => 8,
        <<"last_event_id">> => <<"le">>,
        <<"protocol_version">> => 1,
        <<"committed_observed">> => 52
    }),
    {ok, Payload} = msg_journal_device_ack:decode_event(Good),
    ?assertEqual(8, maps:get(<<"applied_seq">>, Payload)),
    %% Not a binary (bad JSON) / wrong types / missing fields all degrade to an
    %% explicit decode error for the projector's WARN+skip lane.
    ?assertMatch({error, _}, msg_journal_device_ack:decode_event(<<"{bad json">>)),
    ?assertMatch(
        {error, _},
        msg_journal_device_ack:decode_event(
            jsone:encode(maps:without([<<"applied_seq">>], jsone:decode(Good)))
        )
    ),
    ?assertMatch(
        {error, _},
        msg_journal_device_ack:decode_event(
            jsone:encode((jsone:decode(Good))#{<<"protocol_version">> => 2})
        )
    ),
    ?assertMatch(
        {error, _},
        msg_journal_device_ack:decode_event(
            jsone:encode((jsone:decode(Good))#{<<"did">> => <<>>})
        )
    ),
    ?assertMatch({error, _}, msg_journal_device_ack:decode_event(not_a_binary)).

devack_event_id_is_deterministic_and_freeze_shaped_test() ->
    Id = msg_journal_device_ack:devack_event_id(?UID, ?DID, ?PARTITION, 8),
    ?assertEqual(
        iolist_to_binary([
            <<"devack:">>,
            integer_to_binary(?UID),
            <<":">>,
            integer_to_binary(byte_size(?DID)),
            <<":">>,
            ?DID,
            <<":">>,
            ?PARTITION,
            <<":">>,
            <<"8">>
        ]),
        Id
    ),
    ?assertEqual(Id, msg_journal_device_ack:devack_event_id(?UID, ?DID, ?PARTITION, 8)),
    %% Journal partition: one device one partition, `devack:{uid}:{did}`.
    ?assertEqual(
        <<"devack:91001:devack-test-device">>,
        msg_journal_device_ack:devack_partition_key(?UID, ?DID)
    ).

%% ===================================================================
%% Internals
%% ===================================================================

event_id() ->
    msg_journal_device_ack:devack_event_id(?UID, ?DID, ?PARTITION, 8).

devack_partition() ->
    msg_journal_device_ack:devack_partition_key(?UID, ?DID).
