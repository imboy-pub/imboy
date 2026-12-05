-module(msg_journal_c2c_cutover_tests).
-include_lib("eunit/include/eunit.hrl").

journal_flags_disabled_keep_legacy_route_test() ->
    with_flags(false, false, fun() ->
        ?assertEqual(legacy, msg_c2c_logic:journal_cutover_route(101, 202))
    end).

explicit_unowned_uses_legacy_route_test() ->
    with_mocked_owner({ok, {ok, unowned}, node_a}, fun() ->
        with_flags(true, true, fun() ->
            ?assertEqual(legacy, msg_c2c_logic:journal_cutover_route(101, 202))
        end)
    end).

active_cutover_uses_journal_route_test() ->
    Mapping = #{
        partition_key => <<"c2c:101:202">>,
        tenant => <<"tenant-a">>,
        cutover_epoch => 7,
        journal_start_seq => 1,
        conv_start_seq => 901,
        legacy_high_water_seq => 900
    },
    with_mocked_owner({ok, {ok, Mapping}, node_a}, fun() ->
        with_flags(true, true, fun() ->
            ?assertEqual(
                {journal, Mapping},
                msg_c2c_logic:journal_cutover_route(101, 202)
            )
        end)
    end).

unknown_owner_must_not_fall_back_to_postgres_test_() ->
    {timeout, 5, fun() ->
        with_mocked_owner({timeout, journal_server}, fun() ->
            with_flags(true, true, fun() ->
                ?assertEqual(
                    unavailable,
                    msg_c2c_logic:journal_cutover_route(101, 202)
                )
            end)
        end)
    end}.

invalid_owner_result_must_not_fall_back_to_postgres_test() ->
    with_mocked_owner({ok, {error, partition_owner_mismatch}, node_a}, fun() ->
        with_flags(true, true, fun() ->
            ?assertEqual(
                unavailable,
                msg_c2c_logic:journal_cutover_route(101, 202)
            )
        end)
    end).

ordinary_text_payload_is_narrowly_admitted_test() ->
    Payload = #{
        <<"content">> => <<"hello">>,
        <<"peer_id">> => <<"202">>,
        <<"sender_did">> => <<"device-a">>,
        <<"sender_dtype">> => <<"android">>
    },
    ?assert(msg_c2c_logic:journal_plain_text(Payload, 202, <<"device-a">>)).

payload_with_extra_business_fields_is_rejected_test() ->
    Payload = #{
        <<"content">> => <<"hello">>,
        <<"peer_id">> => <<"202">>,
        <<"sender_did">> => <<"device-a">>,
        <<"sender_dtype">> => <<"android">>,
        <<"expire_secs">> => 60
    },
    ?assertNot(msg_c2c_logic:journal_plain_text(Payload, 202, <<"device-a">>)).

payload_sender_device_mismatch_is_rejected_test() ->
    Payload = #{
        <<"text">> => <<"hello">>,
        <<"peer_id">> => 202,
        <<"sender_did">> => <<"forged-device">>,
        <<"sender_dtype">> => <<"android">>
    },
    ?assertNot(msg_c2c_logic:journal_plain_text(Payload, 202, <<"device-a">>)).

with_mocked_owner(Result, Fun) ->
    meck:new(msg_journal_writer, [non_strict]),
    meck:expect(msg_journal_writer, c2c_partition_key, fun(101, 202) -> <<"c2c:101:202">> end),
    meck:new(imboy_journal, [non_strict]),
    meck:expect(imboy_journal, partition_cutover, fun(<<"c2c:101:202">>, _Timeout) -> Result end),
    try Fun()
    after
        meck:unload(imboy_journal),
        meck:unload(msg_journal_writer)
    end.

with_flags(JournalEnabled, DeliveryEnabled, Fun) ->
    PreviousJournal = application:get_env(imboy, journal_enabled),
    PreviousDelivery = application:get_env(imboy, journal_c2c_online_delivery_enabled),
    application:set_env(imboy, journal_enabled, JournalEnabled),
    application:set_env(imboy, journal_c2c_online_delivery_enabled, DeliveryEnabled),
    try Fun()
    after
        restore_env(journal_enabled, PreviousJournal),
        restore_env(journal_c2c_online_delivery_enabled, PreviousDelivery)
    end.

restore_env(Key, {ok, Value}) -> application:set_env(imboy, Key, Value);
restore_env(Key, undefined) -> application:unset_env(imboy, Key).
