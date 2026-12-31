-module(rc22_global_off_pure_tests).

-include_lib("eunit/include/eunit.hrl").

%% Standalone: no application boot, PG, Journal, transport, or devices. Real
%% ingress/policy/matcher code; only configuration and word persistence seams
%% plus forbidden side-effect sentinels are mocked.
global_off_no_durable_or_external_side_effects_test() ->
    Modules = [config_ds, group_ds, elib_metric, imboy_cache,
        msg_rate_logic, msg_journal_writer, msg_journal_route_lease,
        moderation_shadow, moderation_detector_http, moderation_detector_grpc, textguard_export],
    lists:foreach(fun(M) -> meck:new(M, [non_strict]) end, Modules),
    try
        set_config(#{}, legacy),
        meck:expect(group_ds, e2ee_mode, fun(10) -> {ok, 0}; (11) -> {ok, 1} end),
        meck:expect(elib_metric, increment, fun(_) -> ok end),
        meck:expect(imboy_cache, memo, fun(_, {moderation_sensitive_words}, _) ->
            {ok, [#{<<"word">> => <<"syntheticbad">>, <<"severity">> => <<"high">>}]}
        end),
        ?assertEqual({ok, false}, imboy_policy:cached_configured_encryption_required()),
        ?assertEqual(ok, imboy_policy:validate_e2ee_frame(<<"text">>, <<>>, null)),
        ?assertEqual(ok, msg_c2g_logic:group_e2ee_gate(10, <<"text">>, <<>>, null, <<"plain">>)),
        ?assertEqual({error, <<"encrypted_message_required">>},
            msg_c2g_logic:group_e2ee_gate(11, <<"text">>, <<>>, null, <<"plain">>)),
        Frames = [
            #{<<"msg_type">> => <<"text">>, <<"action">> => <<>>, <<"e2ee">> => #{<<"ct">> => <<"x">>}},
            #{<<"msg_type">> => <<"e2ee_room_key">>, <<"action">> => <<"e2ee_room_key">>, <<"e2ee">> => null}
        ],
        lists:foreach(fun(Frame) ->
            ?assertMatch({reply, #{<<"action">> := <<"policy_violation">>,
                <<"payload">> := #{<<"reason">> := <<"e2ee_disabled">>}}},
                msg_c2c_logic:c2c(<<"c2c-off">>, 1, Frame)),
            ?assertMatch({reply, #{<<"action">> := <<"policy_violation">>,
                <<"payload">> := #{<<"reason">> := <<"e2ee_disabled">>}}},
                msg_journal_c2g_send:route(<<"c2g-off">>, 1, <<"10">>, 10, Frame))
        end, Frames),
        lists:foreach(fun(M) -> ?assertEqual([], meck:history(M)) end,
            [msg_rate_logic, msg_journal_writer, msg_journal_route_lease]),
        ?assertEqual(moderation_detector_transport, moderation_detector_transport:select()),
        ?assertEqual({error, textguard_disabled}, textguard_publisher:start_link()),
        ?assertMatch({blocked, [#{word := <<"syntheticbad">>}]},
            moderation_business:inspect_moment(0, <<"SYNTHETICBAD">>)),
        ?assertEqual(allow, moderation_business:inspect_moment(0, <<"ordinary">>)),
        lists:foreach(fun(M) -> ?assertEqual([], meck:history(M)) end,
            [moderation_shadow, moderation_detector_http, moderation_detector_grpc, textguard_export]),
        %% Turning on TextGuard does not enable E2EE; turning on an explicit
        %% encryption requirement does not activate TextGuard.
        set_config(#{}, rust),
        ?assertEqual(moderation_detector_grpc, moderation_detector_transport:select()),
        ?assertEqual({error, <<"e2ee_disabled">>},
            imboy_policy:validate_e2ee_frame(<<"e2ee_room_key">>, <<>>, null)),
        set_config(#{e2ee_mode => required}, legacy),
        ?assertEqual({ok, true}, imboy_policy:cached_configured_encryption_required()),
        ?assertEqual(false, imboy_policy:lease_allows_plaintext(
            imboy_policy:lease_encryption_modes(phase1_delivery, #{e2ee_mode => required}))),
        ?assertEqual(moderation_detector_transport, moderation_detector_transport:select()),
        ?assertEqual({error, <<"encrypted_message_required">>},
            imboy_policy:validate_message_write(<<"C2C">>, <<"text">>, <<>>, null, <<"plain">>))
    after
        lists:foreach(fun(M) -> meck:unload(M) end, lists:reverse(Modules))
    end.

set_config(Caps, Mode) ->
    meck:expect(config_ds, env, fun
        (product_profile, _) -> phase1_delivery;
        (capabilities, _) -> Caps;
        (moderation_detector, _) -> [{mode, Mode}, {transport, grpc}];
        (_, Default) -> Default
    end),
    meck:expect(config_ds, get, fun(_, Default) -> Default end),
    meck:expect(config_ds, cached_policy_values, fun() ->
        {ok, #{<<"product_profile">> => <<"phase1_delivery">>, <<"capabilities">> => Caps}}
    end).

publisher_switch_off_cancels_pending_work_test() ->
    Modules = [config_ds, textguard_export, moderation_detector_http],
    lists:foreach(fun(M) -> meck:new(M, [non_strict]) end, Modules),
    Owner = self(),
    try
        set_config(#{}, rust),
        meck:expect(textguard_export, export_package, fun() ->
            Owner ! export_attempt,
            {error, synthetic_export_not_ready}
        end),
        {ok, Pid} = textguard_publisher:start_link(#{reconcile_interval_ms => 50}),
        unlink(Pid),
        receive export_attempt -> ok after 1000 -> ?assert(false) end,
        %% The already scheduled periodic tick must be harmless once OFF.
        set_config(#{}, legacy),
        textguard_publisher:mark_dirty(),
        {ok, _} = textguard_publisher:reconcile(),
        timer:sleep(160),
        receive export_attempt -> ?assert(false) after 0 -> ok end,
        ?assertEqual(1, meck:num_calls(textguard_export, export_package, 0)),
        ?assertEqual([], meck:history(moderation_detector_http)),
        ?assertMatch({ok, #{state := idle}}, textguard_publisher:status())
    after
        textguard_publisher:stop(),
        lists:foreach(fun(M) -> meck:unload(M) end, lists:reverse(Modules))
    end.
