-module(msg_journal_m08_id_contract_tests).

-moduledoc """
M08 / GAP-2 + GAP-6 EUnit suite.

* prefix derivation determinism + format (GAP-2)
* manifest supply shape, handler wiring (withhold vs present), degradation
  (GAP-2)
* lenient msg_id validation matrix: both client forms (legacy 20-char xid and
  30-char prefixed) pass the server consumption path, foreign-instance
  prefixes are never hard-rejected, only ids beyond the varchar(40) lane
  budget are refused at WS admission (GAP-6)

Runs entirely without PG, Ra, or a booted imboy app.
""".
-include_lib("eunit/include/eunit.hrl").

-define(INSTANCE_A, <<"imboy_journal@imboy@127.0.0.1">>).
-define(INSTANCE_B, <<"imboy_journal@prod-a@10.0.0.5">>).

%% sha256(instance_id) first 8 lowercase hex, pinned fixtures (shasum -a 256).
-define(PREFIX_A, <<"j0b053eb9_">>).
-define(PREFIX_B, <<"jed9da3a0_">>).

%% Exactly 20 chars drawn from [0-9a-v] (the bare xid candidate shape).
-define(LEGACY_XID, <<"m08kmg05dcqh7q8s4v2a">>).
%% 20 chars but outside [0-9a-v] ('z'): classifies as `other`.
-define(OTHER_XID, <<"zzzotherxidnotxid1234">>).

%% ===================================================================
%% GAP-2: prefix derivation
%% ===================================================================

prefix_is_deterministic_per_instance_test() ->
    ?assertEqual(?PREFIX_A, msg_journal_id_contract:message_id_prefix(?INSTANCE_A)),
    ?assertEqual(
        msg_journal_id_contract:message_id_prefix(?INSTANCE_A),
        msg_journal_id_contract:message_id_prefix(?INSTANCE_A)
    ).

different_instances_yield_different_prefixes_test() ->
    ?assertEqual(?PREFIX_B, msg_journal_id_contract:message_id_prefix(?INSTANCE_B)),
    ?assertNotEqual(
        msg_journal_id_contract:message_id_prefix(?INSTANCE_A),
        msg_journal_id_contract:message_id_prefix(?INSTANCE_B)
    ).

prefix_matches_client_contract_regex_test() ->
    lists:foreach(
        fun(InstanceId) ->
            Prefix = msg_journal_id_contract:message_id_prefix(InstanceId),
            ?assertEqual(10, byte_size(Prefix)),
            ?assertMatch(
                {match, _},
                re:run(Prefix, <<"^j[0-9a-f]{8}_$">>)
            )
        end,
        [
            ?INSTANCE_A,
            ?INSTANCE_B,
            <<"x">>,
            <<"very-long-instance-">>,
            crypto:strong_rand_bytes(64)
        ]
    ).

%% ===================================================================
%% GAP-2: contract shape
%% ===================================================================

contract_for_instance_has_client_consumable_shape_test() ->
    Contract = msg_journal_id_contract:contract_for_instance(?INSTANCE_A),
    ?assertEqual(
        [<<"instance_id">>, <<"journal_c2c_text">>, <<"message_id_prefix">>],
        lists:sort(maps:keys(Contract))
    ),
    ?assertEqual(1, maps:get(<<"journal_c2c_text">>, Contract)),
    ?assert(is_integer(maps:get(<<"journal_c2c_text">>, Contract))),
    ?assertEqual(?INSTANCE_A, maps:get(<<"instance_id">>, Contract)),
    ?assertEqual(?PREFIX_A, maps:get(<<"message_id_prefix">>, Contract)),
    %% Flutter JournalMessageContract.fromMap gate: version==1, instance
    %% 1..128 bytes, prefix ^j[0-9a-f]{8}_$ of length 10.
    ?assert(byte_size(maps:get(<<"instance_id">>, Contract)) =< 128),
    ?assertEqual(10, byte_size(maps:get(<<"message_id_prefix">>, Contract))).

supply_ok_or_graceful_error_never_malformed_test() ->
    %% Env-agnostic: whatever the journal state is in the eunit VM, supply
    %% must either be a fully valid contract or an explicit error tuple.
    case msg_journal_id_contract:supply() of
        {ok, Contract} ->
            ?assert(is_map(Contract)),
            ?assertEqual(1, maps:get(<<"journal_c2c_text">>, Contract)),
            ?assert(is_binary(maps:get(<<"instance_id">>, Contract))),
            ?assertMatch(
                {match, _},
                re:run(maps:get(<<"message_id_prefix">>, Contract), <<"^j[0-9a-f]{8}_$">>)
            );
        {error, Reason} ->
            ?assert(is_atom(Reason) orelse is_tuple(Reason))
    end.

instance_id_is_compact_and_binary_when_available_test() ->
    case msg_journal_id_contract:instance_id() of
        {ok, InstanceId} ->
            ?assert(is_binary(InstanceId)),
            ?assert(byte_size(InstanceId) > 0),
            ?assert(byte_size(InstanceId) =< 128);
        {error, _} ->
            ?assert(true)
    end.

%% ===================================================================
%% GAP-2: manifest handler wiring (withhold vs present) + ETag
%% ===================================================================

manifest_withholds_contract_when_journal_identity_unavailable_test_() ->
    {setup, fun wire_setup/0, fun wire_cleanup/1, fun(_) ->
        fun() ->
            meck_helper:setup_mock(msg_journal_id_contract, [
                {supply, 0, fun() -> {error, not_started} end}
            ]),
            Manifest = app_manifest_handler:build_manifest(),
            %% M08 §7 per-contract merge: a withheld supplier loses only its own
            %% keys — the static journal_device_cursor contract still ships.
            Contracts = maps:get(<<"message_contracts">>, Manifest, #{}),
            ?assertNot(maps:is_key(<<"journal_c2c_text">>, Contracts)),
            ?assertNot(maps:is_key(<<"instance_id">>, Contracts)),
            ?assertNot(maps:is_key(<<"message_id_prefix">>, Contracts)),
            ?assert(maps:is_key(<<"journal_device_cursor">>, Contracts))
        end
    end}.

manifest_carries_contract_when_journal_identity_ready_test_() ->
    {setup, fun wire_setup/0, fun wire_cleanup/1, fun(_) ->
        fun() ->
            Contract = msg_journal_id_contract:contract_for_instance(?INSTANCE_A),
            meck_helper:setup_mock(msg_journal_id_contract, [
                {supply, 0, fun() -> {ok, Contract} end}
            ]),
            Manifest = app_manifest_handler:build_manifest(),
            Contracts = maps:get(<<"message_contracts">>, Manifest, undefined),
            ?assert(is_map(Contracts)),
            %% Per-contract merge (M08 §7): the id contract keys land unchanged
            %% alongside the second (static) contract.
            ?assertEqual(
                Contract,
                maps:with(
                    [<<"journal_c2c_text">>, <<"instance_id">>, <<"message_id_prefix">>],
                    Contracts
                )
            ),
            ?assert(maps:is_key(<<"journal_device_cursor">>, Contracts)),
            %% Stable content keeps the ETag stable; the contract participates
            %% in the ETag so rotation is picked up by If-None-Match clients.
            Etag1 = app_manifest_handler:compute_etag(Manifest),
            Etag2 = app_manifest_handler:compute_etag(
                Manifest#{<<"message_contracts">> => Contracts#{<<"instance_id">> => ?INSTANCE_B}}
            ),
            ?assert(Etag1 =/= Etag2)
        end
    end}.

manifest_real_build_stays_consistent_with_supply_test_() ->
    {setup, fun wire_setup/0, fun wire_cleanup/1, fun(_) ->
        fun() ->
            %% Un-mocked real build: whatever the ambient journal state, the
            %% manifest must never carry a malformed contract; the static
            %% device-cursor contract always supplies.
            Manifest = app_manifest_handler:build_manifest(),
            Contracts = maps:get(<<"message_contracts">>, Manifest, undefined),
            ?assert(is_map(Contracts)),
            ?assert(maps:is_key(<<"journal_device_cursor">>, Contracts)),
            case maps:get(<<"journal_c2c_text">>, Contracts, undefined) of
                undefined ->
                    ?assertMatch({error, _}, msg_journal_id_contract:supply());
                1 ->
                    ?assertMatch(
                        {match, _},
                        re:run(
                            maps:get(<<"message_id_prefix">>, Contracts), <<"^j[0-9a-f]{8}_$">>
                        )
                    )
            end
        end
    end}.

%% ===================================================================
%% Remote (dedicated) Journal instance identity
%% ===================================================================

remote_instance_id_uses_dedicated_journal_member_not_backend_node_test_() ->
    {setup, fun wire_setup/0, fun wire_cleanup/1, fun(_) ->
        fun() ->
            JNode = 'uirv1journal@127.0.0.1',
            %% r26 route mirror split: id_contract reads dispatch:mode + route_ops:health.
            meck_helper:setup_mock(msg_journal_route_dispatch, [
                {mode, 0, fun() -> remote end}
            ]),
            meck_helper:setup_mock(msg_journal_route_ops, [
                {health, 0, fun() -> {ok, [{imboy_journal, JNode}], {imboy_journal, JNode}} end}
            ]),
            ?assertEqual(
                {ok, <<"imboy_journal@uirv1journal@127.0.0.1">>},
                msg_journal_id_contract:instance_id()
            ),
            ?assertMatch(
                {ok, #{
                    <<"journal_c2c_text">> := 1,
                    <<"instance_id">> := <<"imboy_journal@uirv1journal@127.0.0.1">>
                }},
                msg_journal_id_contract:supply()
            ),
            %% Local imboy_journal:server_id/0 must never be consulted in remote mode.
            meck_helper:setup_mock(imboy_journal, [
                {server_id, 0, fun() -> error(local_journal_called_in_remote_mode) end}
            ]),
            ?assertMatch(
                {ok, <<"imboy_journal@uirv1journal@127.0.0.1">>},
                msg_journal_id_contract:instance_id()
            )
        end
    end}.

remote_instance_id_stable_across_member_order_and_release_drift_test_() ->
    {setup, fun wire_setup/0, fun wire_cleanup/1, fun(_) ->
        fun() ->
            N1 = 'j-a@127.0.0.1',
            N2 = 'j-b@127.0.0.1',
            N3 = 'j-c@127.0.0.1',
            M1 = {imboy_journal, N1},
            M2 = {imboy_journal, N2},
            M3 = {imboy_journal, N3},
            meck_helper:setup_mock(msg_journal_route_dispatch, [
                {mode, 0, fun() -> remote end}
            ]),
            meck_helper:setup_mock(msg_journal_route_ops, [
                {health, 0, fun() -> {ok, [M3, M1, M2], M3} end}
            ]),
            R1 = msg_journal_id_contract:instance_id(),
            ?assertEqual({ok, <<"imboy_journal@j-a@127.0.0.1">>}, R1),
            %% Leader rotation / member order change must not rotate instance_id.
            meck_helper:setup_mock(msg_journal_route_ops, [
                {health, 0, fun() -> {ok, [M2, M1, M3], M1} end}
            ]),
            ?assertEqual(R1, msg_journal_id_contract:instance_id())
        end
    end}.

remote_instance_id_withholds_when_journal_not_ready_test_() ->
    {setup, fun wire_setup/0, fun wire_cleanup/1, fun(_) ->
        fun() ->
            meck_helper:setup_mock(msg_journal_route_dispatch, [
                {mode, 0, fun() -> remote end}
            ]),
            meck_helper:setup_mock(msg_journal_route_ops, [
                {health, 0, fun() -> {ok, [], undefined} end}
            ]),
            ?assertMatch({error, _}, msg_journal_id_contract:instance_id()),
            ?assertMatch({error, _}, msg_journal_id_contract:supply()),
            meck_helper:setup_mock(msg_journal_route_ops, [
                {health, 0, fun() -> {error, timeout} end}
            ]),
            ?assertEqual({error, timeout}, msg_journal_id_contract:instance_id())
        end
    end}.

local_instance_id_still_uses_local_server_id_test_() ->
    {setup, fun wire_setup/0, fun wire_cleanup/1, fun(_) ->
        fun() ->
            meck_helper:setup_mock(msg_journal_route_dispatch, [
                {mode, 0, fun() -> local end}
            ]),
            meck_helper:setup_mock(imboy_journal, [
                {server_id, 0, fun() -> {ok, {imboy_journal, 'localnode@127.0.0.1'}} end}
            ]),
            ?assertEqual(
                {ok, <<"imboy_journal@localnode@127.0.0.1">>}, msg_journal_id_contract:instance_id()
            )
        end
    end}.

%% ===================================================================
%% GAP-6: lenient validation matrix
%% ===================================================================

lenient_ws_admission_accepts_both_client_forms_test() ->
    ?assertMatch({ok, _}, c2c_frame(<<?PREFIX_A/binary, ?LEGACY_XID/binary>>)),
    ?assertMatch({ok, _}, c2c_frame(?LEGACY_XID)).

lenient_ws_admission_never_rejects_foreign_instance_prefix_test() ->
    %% Rotation: a retry issued under a previous instance carries the old
    %% prefix; admission is length-based and must let it through.
    ?assertMatch({ok, _}, c2c_frame(<<?PREFIX_B/binary, ?LEGACY_XID/binary>>)),
    ?assertMatch({match, _}, re:run(<<?PREFIX_B/binary>>, <<"^j[0-9a-f]{8}_$">>)).

lenient_ws_admission_accepts_server_sender_id_shapes_test() ->
    %% Server-side producers (bot/forward/ai_agent_reply) use UUIDv7-shaped
    %% ids; WS admission stays length-only so other well-formed shapes pass.
    ?assertMatch({ok, _}, c2c_frame(<<"018f6a1c-3d4a-7abc-9def-2fedcba98765">>)).

ws_admission_rejects_ids_beyond_lane_budget_test() ->
    %% 41 bytes > varchar(40) lane budget (msg_c2c.msg_id): hard refuse, the
    %% only hard gate added (mirrors the existing C2G gate).
    Overlong = <<(binary:copy(<<"a">>, 41))/binary>>,
    ?assertEqual(41, byte_size(Overlong)),
    ?assertEqual({error, <<"invalid_msgid">>}, c2c_frame(Overlong)).

ws_admission_rejects_empty_id_test() ->
    ?assertEqual(
        {error, <<"missing_required_fields">>},
        message_ds:validate_message(
            base_frame(<<>>)
        )
    ).

format_classification_matrix_test() ->
    Prefixed = <<?PREFIX_A/binary, ?LEGACY_XID/binary>>,
    Foreign = <<?PREFIX_B/binary, ?LEGACY_XID/binary>>,
    ?assertEqual(namespaced, msg_journal_id_contract:msg_id_form(Prefixed)),
    ?assertEqual(namespaced, msg_journal_id_contract:msg_id_form(Foreign)),
    ?assertEqual(legacy_xid, msg_journal_id_contract:msg_id_form(?LEGACY_XID)),
    %% Bad hex tag (letter outside [0-9a-f]) does not classify as namespaced
    %% even though WS admission (length-only) would still pass it.
    BadHex = <<"jZ053eb9_", ?LEGACY_XID/binary>>,
    ?assertEqual(other, msg_journal_id_contract:msg_id_form(BadHex)),
    ?assertMatch({ok, _}, c2c_frame(BadHex)),
    ?assertEqual(other, msg_journal_id_contract:msg_id_form(?OTHER_XID)),
    ?assertEqual(other, msg_journal_id_contract:msg_id_form(<<>>)),
    ?assertEqual(other, msg_journal_id_contract:msg_id_form(not_a_binary)).

journal_encoder_passes_both_forms_and_foreign_prefix_test() ->
    Prefixed = <<?PREFIX_A/binary, ?LEGACY_XID/binary>>,
    Foreign = <<?PREFIX_B/binary, ?LEGACY_XID/binary>>,
    ?assertMatch({ok, _}, msg_journal_c2c_event:encode(c2c_context(Prefixed))),
    ?assertMatch({ok, _}, msg_journal_c2c_event:encode(c2c_context(Foreign))),
    ?assertMatch({ok, _}, msg_journal_c2c_event:encode(c2c_context(?LEGACY_XID))),
    ?assertMatch(
        {ok, _},
        msg_journal_c2c_event:encode(c2c_context(<<"018f6a1c-3d4a-7abc-9def-2fedcba98765">>))
    ),
    %% Only truly empty ids are refused at the journal boundary (unchanged).
    ?assertMatch(
        {error, invalid_c2c_event_field},
        msg_journal_c2c_event:encode(c2c_context(<<>>))
    ).

idempotency_key_immune_to_instance_rotation_test() ->
    Prefixed = <<?PREFIX_A/binary, ?LEGACY_XID/binary>>,
    Key1 = msg_journal_writer:c2c_idempotency_key(1001, <<"device-A">>, Prefixed),
    Key2 = msg_journal_writer:c2c_idempotency_key(1001, <<"device-A">>, Prefixed),
    ?assertEqual(Key1, Key2),
    %% Same id retried after rotation keeps the same key: keys derive from
    %% the client msg_id string only, never from the current instance.
    ?assert(
        byte_size(Key1) > byte_size(Prefixed)
    ),
    %% The prefixed id and its bare candidate are intentionally different
    %% identities (the prefix is bound at creation, never mutated on retry).
    ?assertNotEqual(
        Key1, msg_journal_writer:c2c_idempotency_key(1001, <<"device-A">>, ?LEGACY_XID)
    ).

%% ===================================================================
%% Fixtures
%% ===================================================================

base_frame(Id) ->
    #{
        <<"id">> => Id,
        <<"type">> => <<"C2C">>,
        <<"from">> => <<"1001">>,
        <<"to">> => <<"2002">>,
        <<"msg_type">> => <<"text">>
    }.

c2c_frame(Id) ->
    message_ds:validate_message(base_frame(Id)).

c2c_context(MsgId) ->
    #{
        msg_id => MsgId,
        from_id => 1001,
        to_id => 2002,
        msg_type => <<"text">>,
        action => <<>>,
        payload_json => <<"{\"ciphertext\":\"opaque\"}">>,
        sender_did => <<"device-A">>,
        created_at => <<"2026-12-04T09:59:59.000Z">>,
        server_ts => <<"2026-12-04T10:00:00.000Z">>,
        accepted_at => <<"2026-12-04T10:00:00.000Z">>
    }.

wire_setup() ->
    application:set_env(imboy, env, test),
    ok.

wire_cleanup(_) ->
    catch meck_helper:cleanup_mocks([
        msg_journal_id_contract,
        msg_journal_route,
        msg_journal_route_dispatch,
        msg_journal_route_ops,
        imboy_journal
    ]),
    ok.
