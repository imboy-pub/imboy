-module(wal_eunit_support_lifecycle_tests).
-include_lib("eunit/include/eunit.hrl").

attach_failure_rolls_back_both_owned_devices_test() ->
    with_tenant({ok, {dedicated, <<"previous">>}}, fun(Ref, Previous) ->
        Attach = fun
            (11, D) -> lease(11, D);
            (22, _) -> {error, unavailable}
        end,
        ?assertError(
            {wal_fixture_attach_failed, 22, unavailable},
            wal_eunit_support:install_with([11, 22, 33], fun add/1, Attach, delete(Ref))
        ),
        ?assertEqual([{delete, device(22)}, {delete, device(11)}], received(Ref)),
        ?assertEqual(Previous, get_tenant())
    end).

insert_failure_never_deletes_an_unowned_device_test() ->
    with_tenant(undefined, fun(Ref, Previous) ->
        Add = fun
            (11) -> add(11);
            (22) -> error(insert_not_confirmed)
        end,
        ?assertError(
            insert_not_confirmed,
            wal_eunit_support:install_with([11, 22], Add, fun lease/2, delete(Ref))
        ),
        ?assertEqual([{delete, device(11)}], received(Ref)),
        ?assertEqual(Previous, get_tenant())
    end).

a_session_without_a_lease_is_not_a_valid_fixture_test() ->
    with_tenant(undefined, fun(Ref, Previous) ->
        ?assertError(
            {wal_fixture_attach_missing_lease, 11},
            wal_eunit_support:install_with([11], fun add/1, fun(_, _) -> {ok, #{}} end, delete(Ref))
        ),
        ?assertEqual([{delete, device(11)}], received(Ref)),
        ?assertEqual(Previous, get_tenant())
    end).

setup_error_and_cleanup_error_are_both_reported_test() ->
    with_tenant(undefined, fun(Ref, Previous) ->
        Delete = fun(#{uid := Uid} = D) ->
            self() ! {Ref, {delete, D}},
            case Uid of
                22 -> error(database_unavailable);
                _ -> {ok, 1}
            end
        end,
        D22 = device(22),
        ?assertError(
            {wal_fixture_setup_and_cleanup_failed, {wal_fixture_attach_failed, 22, unavailable}, [
                {D22, {error, database_unavailable}}
            ]},
            wal_eunit_support:install_with(
                [11, 22],
                fun add/1,
                fun
                    (11, D) -> lease(11, D);
                    (22, _) -> {error, unavailable}
                end,
                Delete
            )
        ),
        ?assertEqual([{delete, device(22)}, {delete, device(11)}], received(Ref)),
        ?assertEqual(Previous, get_tenant())
    end).

teardown_attempts_all_devices_and_restores_tenant_even_on_error_test() ->
    with_tenant({ok, {dedicated, <<"old">>}}, fun(Ref, Previous) ->
        State = wal_eunit_support:install_with([11, 22], fun add/1, fun lease/2, delete(Ref)),
        ?assertMatch(
            #{auths := #{11 := #{journal_session_lease := _}, 22 := #{journal_session_lease := _}}},
            State
        ),
        Delete = fun(#{uid := Uid} = D) ->
            self() ! {Ref, {delete, D}},
            case Uid of
                22 -> {error, database_unavailable};
                11 -> {ok, 0}
            end
        end,
        D22 = device(22),
        ?assertError(
            {wal_fixture_cleanup_failed, [{D22, {error, database_unavailable}}]},
            wal_eunit_support:cleanup_with(State, Delete)
        ),
        ?assertEqual([{delete, device(22)}, {delete, device(11)}], received(Ref)),
        ?assertEqual(Previous, get_tenant())
    end).

scoped_setup_failure_restores_set_and_unset_values_and_erases_context_test() ->
    with_scope_baseline(fun() ->
        persistent_term:put({?MODULE, test_context}, stale),
        ?assertError(
            {wal_fixture_attach_failed, 22, unavailable},
            wal_eunit_support:scoped_setup(?MODULE, scoped_overrides(), fun() ->
                assert_overrides(),
                error({wal_fixture_attach_failed, 22, unavailable})
            end)
        ),
        assert_scope_restored()
    end).

scoped_cleanup_failure_restores_post_boot_baseline_and_erases_context_test() ->
    with_scope_baseline(fun() ->
        Context = wal_eunit_support:scoped_setup(?MODULE, scoped_overrides(), fun() ->
            assert_overrides(),
            #{wal => synthetic_wal}
        end),
        ?assertEqual(Context, persistent_term:get({?MODULE, test_context})),
        ?assertError(
            {wal_fixture_cleanup_failed, database_unavailable},
            wal_eunit_support:scoped_cleanup_with(?MODULE, Context, fun(synthetic_wal) ->
                error({wal_fixture_cleanup_failed, database_unavailable})
            end)
        ),
        assert_scope_restored()
    end).

post_install_failure_reclaims_held_devices_and_composes_with_outer_scope_test() ->
    with_tenant({ok, {dedicated, <<"old">>}}, fun(Ref, Previous) ->
        with_scope_baseline(fun() ->
            ?assertError(
                group_preparation_failed,
                wal_eunit_support:scoped_setup(?MODULE, scoped_overrides(), fun() ->
                    Wal = wal_eunit_support:install_with(
                        [11, 22], fun add/1, fun lease/2, delete(Ref)
                    ),
                    wal_eunit_support:after_install(
                        Wal,
                        fun(_) -> error(group_preparation_failed) end,
                        fun(State) -> wal_eunit_support:cleanup_with(State, delete(Ref)) end
                    )
                end)
            ),
            ?assertEqual([{delete, device(22)}, {delete, device(11)}], received(Ref)),
            ?assertEqual(Previous, get_tenant()),
            assert_scope_restored()
        end)
    end).

post_install_and_wal_cleanup_errors_are_both_visible_test() ->
    with_scope_baseline(fun() ->
        ?assertError(
            {wal_fixture_setup_and_cleanup_failed, group_preparation_failed,
                {error, {wal_fixture_cleanup_failed, database_unavailable}}},
            wal_eunit_support:scoped_setup(?MODULE, scoped_overrides(), fun() ->
                wal_eunit_support:after_install(
                    synthetic_wal,
                    fun(_) -> error(group_preparation_failed) end,
                    fun(synthetic_wal) ->
                        error({wal_fixture_cleanup_failed, database_unavailable})
                    end
                )
            end)
        ),
        assert_scope_restored()
    end).

scoped_overrides() ->
    [
        {env, test},
        {msg_rate_mute_threshold, 1000000},
        {msg_rate_warn_threshold, 1000000},
        {msg_archive_enabled, true}
    ].

assert_overrides() ->
    [
        ?assertEqual({ok, Value}, application:get_env(imboy, Key))
     || {Key, Value} <- scoped_overrides()
    ].

assert_scope_restored() ->
    ?assertEqual({ok, prior_env}, application:get_env(imboy, env)),
    ?assertEqual({ok, 41}, application:get_env(imboy, msg_rate_mute_threshold)),
    ?assertEqual(undefined, application:get_env(imboy, msg_rate_warn_threshold)),
    ?assertEqual({ok, false}, application:get_env(imboy, msg_archive_enabled)),
    ?assertEqual(absent, persistent_term:get({?MODULE, test_context}, absent)).

with_scope_baseline(Test) ->
    Previous = [{K, application:get_env(imboy, K)} || {K, _} <- scoped_overrides()],
    try
        ok = application:set_env(imboy, env, prior_env),
        ok = application:set_env(imboy, msg_rate_mute_threshold, 41),
        ok = application:unset_env(imboy, msg_rate_warn_threshold),
        ok = application:set_env(imboy, msg_archive_enabled, false),
        Test()
    after
        [
            case Value of
                undefined -> application:unset_env(imboy, K);
                {ok, Actual} -> application:set_env(imboy, K, Actual)
            end
         || {K, Value} <- Previous
        ],
        persistent_term:erase({?MODULE, test_context})
    end.

device(Uid) ->
    #{id => 1000 + Uid, uid => Uid, did => <<"synthetic-", (integer_to_binary(Uid))/binary>>}.

add(Uid) ->
    ?assertEqual({ok, {dedicated, <<"eunit-wal">>}}, get_tenant()),
    device(Uid).

lease(Uid, Device) ->
    ?assertEqual(device(Uid), Device),
    {ok, #{journal_session_lease => synthetic_test_lease}}.

delete(Ref) ->
    fun(Device) ->
        self() ! {Ref, {delete, Device}},
        {ok, 1}
    end.

received(Ref) ->
    receive
        {Ref, Event} -> [Event | received(Ref)]
    after 0 -> []
    end.

with_tenant(Previous, Test) ->
    Initial = get_tenant(),
    try
        ok = restore(Previous),
        Test(make_ref(), Previous)
    after
        ok = restore(Initial)
    end.

get_tenant() -> application:get_env(imboy, journal_lease_tenant).
restore(undefined) -> application:unset_env(imboy, journal_lease_tenant);
restore({ok, Tenant}) -> application:set_env(imboy, journal_lease_tenant, Tenant).


retry_diagnostic_only_existing_attempt_and_sanitized_result_test() ->
    Ref = make_ref(),
    Attach = fun() ->
        self() ! Ref,
        {error, unavailable}
    end,
    ?assertEqual({error, unavailable}, wal_eunit_support:retry_attach_with(1, Attach)),
    receive Ref -> ok after 0 -> error(first_attach_missing) end,
    receive Ref -> error(first_attach_repeated) after 0 -> ok end,
    ?assertEqual({error, unavailable}, wal_eunit_support:retry_attach_with(2, Attach, self())),
    receive Ref -> ok after 0 -> error(retry_attach_missing) end,
    receive Ref -> error(retry_attach_repeated) after 0 -> ok end,
    Tracer = receive {wal_diag_tracer, Pid} -> Pid after 0 -> error(trace_start_missing) end,
    Monitor = erlang:monitor(process, Tracer),
    receive
        {wal_diag_done, Tracer, Summary} ->
            ?assertMatch(#{outcome := {{error, unavailable}, _},
                delivery := unverified, session_cleanup := destroyed}, Summary)
    after 2000 -> error(trace_async_completion_missing)
    end,
    receive {'DOWN', Monitor, process, Tracer, _} -> ok
    after 2000 -> error(trace_async_cleanup_missing) end,
    ?assertEqual({error, unavailable}, wal_eunit_support:retry_attach_with(3, Attach, self())),
    receive Ref -> ok after 0 -> error(later_attach_missing) end,
    receive Ref -> error(later_attach_repeated);
        {wal_diag_tracer, _} -> error(later_attach_traced)
    after 0 -> ok end,
    ?assertEqual({error, signing_key_unavailable},
        wal_eunit_support:diagnostic_result({error, signing_key_unavailable})),
    ?assertEqual({remote_error, lease_capacity_exceeded},
        wal_eunit_support:diagnostic_result({ok, {error, lease_capacity_exceeded}, ignored})),
    ?assertEqual({error, other}, wal_eunit_support:diagnostic_result(
        {error, {unexpected, <<"synthetic-private-term">>}})),
    ?assertEqual({error, other}, wal_eunit_support:diagnostic_result(
        {error, unknown_fixture_atom})).


retry_diagnostic_otp_trace_session_supported_test() ->
    %% No network, DB or authority call; the exact session+MFA setup must be
    %% supported in the official OTP28 test runtime (otherwise this test fails).
    Tracer = spawn(fun() -> receive stop -> ok end end),
    try
        {ok, Session} = wal_eunit_support:diagnostic_start(self(), Tracer),
        try
            ?assertEqual({error, invalid_request},
                msg_journal_auth_lease:issue(#{}, ordinary_session, 0, 1))
        after
            trace:session_destroy(Session)
        end
    after
        exit(Tracer, kill)
    end.


retry_diagnostic_exception_preserves_error_and_releases_session_test() ->
    ?assertError(synthetic_attach_exception,
        wal_eunit_support:retry_attach_with(2, fun() ->
            error(synthetic_attach_exception)
        end, self())),
    Tracer = receive {wal_diag_tracer, Pid} -> Pid after 0 -> error(trace_start_missing) end,
    Monitor = erlang:monitor(process, Tracer),
    receive
        {wal_diag_done, Tracer, Summary} ->
            ?assertMatch(#{outcome := absent, delivery := unverified,
                session_cleanup := destroyed}, Summary)
    after 2000 -> error(trace_async_exception_cleanup_missing)
    end,
    receive {'DOWN', Monitor, process, Tracer, _} -> ok
    after 2000 -> error(trace_async_exception_tracer_left) end.
