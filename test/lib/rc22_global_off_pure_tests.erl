-module(rc22_global_off_pure_tests).

-include_lib("eunit/include/eunit.hrl").

%% Standalone: no application boot, PG, Journal, transport, or devices. Real
%% ingress/policy/matcher code; only configuration and word persistence seams
%% plus forbidden side-effect sentinels are mocked.
global_off_no_durable_or_external_side_effects_test_() ->
    pure_mock_fixture:isolated(fun global_off_no_durable_or_external_side_effects/0).

global_off_no_durable_or_external_side_effects() ->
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

publisher_switch_off_cancels_pending_work_test_() ->
    pure_mock_fixture:isolated(fun publisher_switch_off_cancels_pending_work/0).

publisher_switch_off_cancels_pending_work() ->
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

malformed_snapshot_never_grants_plaintext_test_() ->
    pure_mock_fixture:isolated(fun malformed_snapshot_never_grants_plaintext/0).

malformed_snapshot_never_grants_plaintext() ->
    meck:new(config_ds, [non_strict]),
    try
        set_config(#{}, legacy),
        Old = #{storage_mode => archived, e2ee_mode => optional},
        lists:foreach(fun(Values) ->
            meck:expect(config_ds, cached_policy_values, fun() -> {ok, Values} end),
            ?assertEqual({error, invalid_policy_snapshot},
                imboy_policy:cached_configured_encryption_required()),
            ?assertNot(imboy_policy:lease_allows_plaintext(Old))
        end, [
            #{<<"product_profile">> => <<"unknown">>},
            #{<<"product_profile">> => null},
            #{<<"capabilities">> => null},
            #{<<"capabilities">> => [#{e2ee_mode => required}]},
            #{<<"capabilities">> => #{<<"e2ee_mode">> => <<"typo">>}},
            #{<<"capabilities">> => #{<<"storage_mode">> => <<"typo">>}},
            #{<<"capabilities">> => #{e2ee_mode => optional, <<"e2ee_mode">> => <<"required">>}}
        ]),
        meck:expect(config_ds, cached_policy_values, fun() ->
            {ok, #{<<"capabilities">> => #{<<"e2ee_mode">> => <<"required">>}}}
        end),
        ?assertEqual({ok, true}, imboy_policy:cached_configured_encryption_required()),
        ?assertNot(imboy_policy:lease_allows_plaintext(Old)),
        meck:expect(config_ds, cached_policy_values, fun() ->
            {ok, #{<<"capabilities">> => #{<<"e2ee_mode">> => <<"optional">>}}}
        end),
        ?assert(imboy_policy:lease_allows_plaintext(Old)),
        meck:expect(config_ds, cached_policy_values, fun() -> {error, policy_snapshot_unavailable} end),
        ?assert(imboy_policy:lease_allows_plaintext(Old)),
        meck:expect(config_ds, cached_policy_values, fun() -> {error, policy_snapshot_dirty} end),
        ?assertNot(imboy_policy:lease_allows_plaintext(Old))
    after meck:unload(config_ds) end.

%% Real config_ds fence with cache storage/generation seam only. No DB, no
%% distributed node: observed remote cache-generation increments are simulated.
known_hot_policy_change_fences_old_lease_until_warm_test_() ->
    {timeout, 30, fun() ->
        pure_mock_fixture:run(fun known_hot_policy_change_fences_old_lease_until_warm/0)
    end}.

known_hot_policy_change_fences_old_lease_until_warm() ->
    Modules = [imboy_cache, imboy_cache_sync],
    lists:foreach(fun(M) -> meck:new(M, [non_strict]) end, Modules),
    State = ets:new(policy_fence_fixture, [public, set]),
    Key = {config5, journal_cs_policy_snapshot_v1},
    Old = #{storage_mode => archived, e2ee_mode => optional},
    Optional = #{<<"capabilities">> => #{<<"e2ee_mode">> => <<"optional">>}},
    Required = #{<<"capabilities">> => #{<<"e2ee_mode">> => <<"required">>}},
    ets:insert(State, [{gen, 0}, {cache, Optional}, {authoritative, Optional}, {sync, ok}]),
    true = register(journal_cs_policy_refresher, self()),
    try
        meck:expect(imboy_cache_sync, node_boot, fun() -> synthetic_boot end),
        meck:expect(imboy_cache_sync, generation, fun(K) when K =:= Key ->
            ets:lookup_element(State, gen, 2)
        end),
        meck:expect(imboy_cache, get, fun(K) when K =:= Key ->
            case ets:lookup_element(State, cache, 2) of
                absent -> undefined;
                Values -> {ok, {ok, Values}}
            end
        end),
        meck:expect(imboy_cache, invalidate, fun(K) when K =:= Key ->
            case ets:lookup_element(State, sync, 2) of
                ok -> ets:update_counter(State, gen, 1), ets:insert(State, {cache, absent}), ok;
                Error -> Error
            end
        end),
        meck:expect(imboy_cache, memo, fun(_, K, _) when K =:= Key ->
            Values = ets:lookup_element(State, authoritative, 2),
            ets:insert(State, {cache, Values}),
            {ok, Values}
        end),
        ok = config_ds:warm_policy_values(),
        ?assert(imboy_policy:lease_allows_plaintext(Old)),
        %% Local DB commit succeeds, cache sync fails; stale hit MUST NOT grant.
        ets:insert(State, [{sync, {error, sync_unavailable}}, {authoritative, Required}]),
        ?assertEqual({error, sync_unavailable}, config_ds:invalidate_policy_values(<<"capabilities">>)),
        ?assertEqual({error, policy_snapshot_dirty}, config_ds:cached_policy_values()),
        ?assertNot(imboy_policy:lease_allows_plaintext(Old)),
        ?assertEqual({error, sync_unavailable}, config_ds:warm_policy_values()),
        ets:insert(State, {sync, ok}),
        ok = config_ds:warm_policy_values(),
        ?assertEqual({ok, true}, imboy_policy:cached_configured_encryption_required()),
        ?assertNot(imboy_policy:lease_allows_plaintext(Old)),
        %% An eviction of the newer required snapshot cannot resurrect the
        %% old optional lease even if the cache generation has not changed.
        ets:insert(State, {cache, absent}),
        ?assertEqual({error, policy_snapshot_dirty}, config_ds:cached_policy_values()),
        ?assertNot(imboy_policy:lease_allows_plaintext(Old)),
        %% Observed remote generation bump invalidates an otherwise signed lease
        %% until a newly loaded authorized policy is available.
        ets:update_counter(State, gen, 1),
        ets:insert(State, [{cache, absent}, {authoritative, Optional}]),
        ?assertEqual({error, policy_snapshot_dirty}, config_ds:cached_policy_values()),
        ?assertNot(imboy_policy:lease_allows_plaintext(Old)),
        ok = config_ds:warm_policy_values(),
        ?assert(imboy_policy:lease_allows_plaintext(Old)),
        %% A cache miss without a known policy change retains bounded offline
        %% authorization, as required by the existing PG outage contract.
        ets:insert(State, {cache, absent}),
        ?assertEqual({error, policy_snapshot_unavailable}, config_ds:cached_policy_values()),
        ?assert(imboy_policy:lease_allows_plaintext(Old))
    after
        unregister(journal_cs_policy_refresher),
        persistent_term:erase({config_ds, policy_change_token}),
        persistent_term:erase({config_ds, policy_warmed_snapshot}),
        ets:delete(State),
        lists:foreach(fun(M) -> meck:unload(M) end, lists:reverse(Modules))
    end.

%% Actual config_ds generation binding, with only distributed cache storage
%% and peer boot/generation simulated. No trusted freeze fact => no dirty
%% bypass. The signed lease issuer is verified separately in auth lease tests.
frozen_group_policy_recovery_binding_test_() ->
    {timeout, 30, fun() -> pure_mock_fixture:run(fun frozen_group_policy_recovery_binding/0) end}.

frozen_group_policy_recovery_binding() ->
    Modules = [imboy_cache, imboy_cache_sync],
    lists:foreach(fun(M) -> meck:new(M, [non_strict]) end, Modules),
    S = ets:new(frozen_group_policy_fixture, [public, set]),
    K = {config5, journal_cs_policy_snapshot_v1},
    Plain = #{storage_mode => archived, e2ee_mode => optional},
    Optional = #{<<"capabilities">> => #{<<"e2ee_mode">> => <<"optional">>}},
    Required = #{<<"capabilities">> => #{<<"e2ee_mode">> => <<"required">>}},
    ets:insert(S, [{gen, 1}, {boot, synthetic_boot}, {cache, Optional}]),
    true = register(journal_cs_policy_refresher, self()),
    try
        meck:expect(imboy_cache_sync, node_boot, fun() -> ets:lookup_element(S, boot, 2) end),
        meck:expect(imboy_cache_sync, generation, fun(Key) when Key =:= K -> ets:lookup_element(S, gen, 2) end),
        meck:expect(imboy_cache, get, fun(Key) when Key =:= K ->
            case ets:lookup_element(S, cache, 2) of absent -> undefined; V -> {ok, {ok, V}} end
        end),
        meck:expect(imboy_cache, memo, fun(_, Key, _) when Key =:= K -> {ok, Optional} end),
        meck:expect(imboy_cache, invalidate, fun(Key) when Key =:= K -> {error, sync_unavailable} end),
        ok = config_ds:warm_policy_values(),
        Binding = config_ds:frozen_policy_context(),
        ?assert(is_map(Binding)),
        Frozen = Plain#{group_policy_frozen => true, frozen_policy_binding => Binding},
        ets:insert(S, [{gen, 2}, {cache, absent}]),
        ?assertEqual({error, policy_snapshot_dirty}, config_ds:cached_policy_values()),
        ?assertNot(imboy_policy:lease_allows_plaintext(Plain)),
        ?assertNot(imboy_policy:frozen_group_lease_allows_plaintext(Plain#{group_policy_frozen => true})),
        ?assertNot(imboy_policy:frozen_group_lease_allows_plaintext(Frozen#{group_policy_frozen := false})),
        ?assert(imboy_policy:frozen_group_lease_allows_plaintext(Frozen)),
        Personal = Plain#{c2c_policy_frozen => 18, frozen_policy_binding => Binding},
        ?assert(imboy_policy:frozen_c2c_lease_allows_plaintext(Personal, 18)),
        ?assertNot(imboy_policy:frozen_c2c_lease_allows_plaintext(Personal, 19)),
        ?assertNot(imboy_policy:frozen_c2c_lease_allows_plaintext(Frozen, 18)),
        ?assertNot(imboy_policy:frozen_group_lease_allows_plaintext(Personal)),
        ?assertNot(imboy_policy:frozen_group_lease_allows_plaintext(Frozen#{e2ee_mode := required})),
        ?assertNot(imboy_policy:frozen_c2c_lease_allows_plaintext(Personal#{e2ee_mode := required}, 18)),
        ets:insert(S, {cache, Required}),
        ?assertNot(imboy_policy:frozen_group_lease_allows_plaintext(Frozen)),
        %% Contradictory observed required policy at/after issuance stays a
        %% rejection even after eviction; older pre-freeze history is superseded
        %% by a freshly issued immutable primary-PG snapshot.
        ets:insert(S, {cache, absent}),
        persistent_term:put({config_ds, policy_warmed_snapshot}, {undefined, {synthetic_boot, 2}, true}),
        ?assertNot(imboy_policy:frozen_group_lease_allows_plaintext(Frozen)),
        ?assertNot(imboy_policy:frozen_c2c_lease_allows_plaintext(Personal, 18)),
        Fresh = Plain#{group_policy_frozen => true, frozen_policy_binding =>
            config_ds:frozen_policy_context()},
        ets:insert(S, {gen, 3}),
        Fresh3 = Fresh#{frozen_policy_binding := config_ds:frozen_policy_context()},
        ?assert(imboy_policy:frozen_group_lease_allows_plaintext(Fresh3)),
        persistent_term:put({config_ds, policy_warmed_snapshot}, {undefined, {synthetic_boot, 1}, false}),
        ets:insert(S, {cache, #{<<"capabilities">> => null}}),
        ?assertNot(imboy_policy:frozen_group_lease_allows_plaintext(Frozen)),
        ets:insert(S, {cache, absent}),
        OldAuthority = application:get_env(imboy, journal_lease_tenant),
        application:set_env(imboy, journal_lease_tenant, {dedicated, <<"another">>}),
        ?assertNot(imboy_policy:frozen_group_lease_allows_plaintext(Frozen)),
        case OldAuthority of {ok, A} -> application:set_env(imboy, journal_lease_tenant, A); undefined -> application:unset_env(imboy, journal_lease_tenant) end,
        OldCaps = application:get_env(imboy, capabilities),
        application:set_env(imboy, capabilities, #{e2ee_mode => invalid}),
        ?assertNot(imboy_policy:frozen_group_lease_allows_plaintext(Frozen)),
        case OldCaps of {ok, C} -> application:set_env(imboy, capabilities, C); undefined -> application:unset_env(imboy, capabilities) end,
        ets:insert(S, {boot, another_boot}),
        ?assertNot(imboy_policy:frozen_group_lease_allows_plaintext(Frozen)),
        ets:insert(S, {boot, synthetic_boot}),
        ?assertEqual({error, sync_unavailable}, config_ds:invalidate_policy_values(<<"capabilities">>)),
        ?assertNot(imboy_policy:frozen_group_lease_allows_plaintext(Frozen)),
        ?assertNot(imboy_policy:frozen_c2c_lease_allows_plaintext(Personal, 18))
    after
        unregister(journal_cs_policy_refresher),
        persistent_term:erase({config_ds, policy_change_token}),
        persistent_term:erase({config_ds, policy_warmed_snapshot}),
        ets:delete(S),
        lists:foreach(fun(M) -> meck:unload(M) end, lists:reverse(Modules))
    end.

stale_adapter_selection_and_connection_off_barrier_test_() ->
    pure_mock_fixture:isolated(fun stale_adapter_selection_and_connection_off_barrier/0).

stale_adapter_selection_and_connection_off_barrier() ->
    Modules = [config_ds, gun],
    lists:foreach(fun(M) -> meck:new(M, [non_strict]) end, Modules),
    State = ets:new(textguard_switch_test, [public, set]),
    Owner = self(),
    ets:insert(State, {mode, rust}),
    try
        meck:expect(config_ds, env, fun
            (moderation_detector, _) ->
                [{mode, ets:lookup_element(State, mode, 2)}, {transport, http},
                 {http_base_url, <<"http://127.0.0.1:1">>}, {token, <<"fixture">>},
                 {publish_token, <<"fixture">>}, {grpc_host, <<"127.0.0.1">>},
                 {grpc_port, 1},
                 {grpc_transport, fun(_, _, _, _) -> Owner ! unexpected_grpc_call, {error, not_ready} end}];
            (_, Default) -> Default
        end),
        Detection = #{request_id => <<"synthetic-off">>, scene => profile_field,
            fields => [{<<"name">>, <<"ordinary">>}]},
        Selected = moderation_detector_transport:select(),
        ?assertEqual(moderation_detector_http, Selected),
        ets:insert(State, {mode, legacy}),
        ?assertEqual({error, not_ready}, Selected:check(Detection, #{})),
        ?assertEqual({error, not_ready}, Selected:info(#{})),
        ?assertEqual({error, not_ready}, Selected:get_active_ruleset(#{})),
        ?assertEqual({error, not_ready}, Selected:publish_package(<<"synthetic">>,
            #{if_match => binary:copy(<<"a">>, 64)})),
        ?assertEqual({error, not_ready}, moderation_detector_grpc:check(Detection, #{})),
        ?assertEqual({error, not_ready}, moderation_detector_grpc:info(#{})),
        ?assertEqual({error, not_ready},
            moderation_detector_grpcbox:request(get_info, #{}, 10)),
        ?assertEqual([], meck:history(gun)),
        receive unexpected_grpc_call -> ?assert(false) after 0 -> ok end,
        %% A connection opened before OFF is in-flight. After it becomes
        %% ready the final send boundary must recheck OFF, sending no request.
        ets:insert(State, {mode, rust}),
        meck:expect(gun, open, fun(_, _, _) -> {ok, Owner} end),
        meck:expect(gun, await_up, fun(_, _) ->
            ets:insert(State, {mode, legacy}), {ok, http}
        end),
        ?assertEqual({error, not_ready}, moderation_detector_http:info(#{})),
        ?assertEqual(1, meck:num_calls(gun, open, 3)),
        ?assertEqual(0, meck:num_calls(gun, request, 5))
    after
        [erase(K) || {K, _} <- get(), is_tuple(K), element(1, K) =:= gun_conn],
        ets:delete(State),
        lists:foreach(fun(M) -> meck:unload(M) end, lists:reverse(Modules))
    end.
