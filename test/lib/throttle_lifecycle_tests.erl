-module(throttle_lifecycle_tests).
-include_lib("eunit/include/eunit.hrl").

-define(SCOPES, [throttle_lifecycle_probe, throttle_lifecycle_short, throttle_lifecycle_long]).

%% Serial, isolated scopes in the real dependency. No database or mock clock.
lifecycle_test_() ->
    {foreach, fun setup/0, fun cleanup/1, [
        fun concurrent_setup_is_unique/0,
        fun concurrent_admission_honours_limit/0,
        fun repeated_setup_preserves_usage/0,
        fun explicit_configuration_preserves_usage/0,
        fun scope_worker_restart_preserves_usage/0,
        fun stopped_worker_is_unavailable_without_reset/0,
        fun dependency_restart_requires_explicit_bootstrap/0,
        fun stale_timer_does_not_reset_usage/0,
        fun expired_window_reopens_once/0,
        fun dual_windows_are_both_enforced/0,
        fun missing_scope_never_auto_registers/0,
        fun invalid_and_duplicate_configuration_rejected/0,
        fun retry_after_uses_nonnegative_seconds/0
    ]}.

setup() ->
    Running = lists:keymember(throttle, 1, application:which_applications()),
    OldAuto = application:get_env(throttle, auto_setup),
    ok = application:set_env(throttle, auto_setup, false),
    {ok, _} = application:ensure_all_started(throttle),
    {Running, OldAuto}.

cleanup({Running, OldAuto}) ->
    lists:foreach(fun remove_probe/1, ?SCOPES),
    case Running of
        true -> ok;
        false -> application:stop(throttle)
    end,
    case OldAuto of
        {ok, V} -> application:set_env(throttle, auto_setup, V);
        undefined -> application:unset_env(throttle, auto_setup)
    end.

remove_probe(Scope) ->
    Id = {throttle, Scope},
    _ = supervisor:terminate_child(throttle_sup, Id),
    _ = supervisor:delete_child(throttle_sup, Id),
    ets:delete(throttle_state_table, Scope),
    ets:match_delete(throttle_counter_table, {{Scope, '_', '_'}, '_'}).

concurrent_setup_is_unique() ->
    Parent = self(),
    Ref = make_ref(),
    [
        spawn(fun() -> Parent ! {Ref, throttle:setup(throttle_lifecycle_probe, 10, per_minute)} end)
     || _ <- lists:seq(1, 64)
    ],
    Results = [
        receive
            {Ref, R} -> R
        after 5000 -> timeout
        end
     || _ <- lists:seq(1, 64)
    ],
    ?assertEqual(lists:duplicate(64, ok), Results),
    ?assertEqual(1, length(probe_children(throttle_lifecycle_probe))).

concurrent_admission_honours_limit() ->
    ok = throttle:setup(throttle_lifecycle_probe, 10, per_minute),
    Parent = self(),
    Ref = make_ref(),
    [
        spawn(fun() -> Parent ! {Ref, throttle:check(throttle_lifecycle_probe, shared_key)} end)
     || _ <- lists:seq(1, 128)
    ],
    Results = [
        receive
            {Ref, R} -> R
        after 5000 -> timeout
        end
     || _ <- lists:seq(1, 128)
    ],
    ?assertEqual(10, length([R || R = {ok, _, _} <- Results])),
    ?assertEqual(118, length([R || R = {limit_exceeded, _, _} <- Results])).

repeated_setup_preserves_usage() ->
    ok = throttle:setup(throttle_lifecycle_probe, 1, per_minute),
    ?assertMatch({ok, 0, _}, throttle:check(throttle_lifecycle_probe, key)),
    ok = throttle:setup(throttle_lifecycle_probe, 1, per_minute),
    ?assertMatch({limit_exceeded, 0, _}, throttle:check(throttle_lifecycle_probe, key)),
    ?assertEqual(1, length(probe_children(throttle_lifecycle_probe))).

explicit_configuration_preserves_usage() ->
    ok = throttle:setup(throttle_lifecycle_probe, 2, per_minute),
    {ok, _, _} = throttle:check(throttle_lifecycle_probe, key),
    {ok, _, _} = throttle:check(throttle_lifecycle_probe, key),
    {ok, _, _, Deadline} = throttle:configuration(throttle_lifecycle_probe),
    ?assertEqual(
        {error, {configuration_mismatch, throttle_lifecycle_probe}},
        throttle:setup(throttle_lifecycle_probe, 4, per_second)
    ),
    ok = throttle:configure(throttle_lifecycle_probe, 4, per_second),
    ?assertEqual({ok, 4, 1000, Deadline}, throttle:configuration(throttle_lifecycle_probe)),
    ?assertMatch({ok, 1, _}, throttle:check(throttle_lifecycle_probe, key)),
    ?assertMatch({ok, 0, _}, throttle:check(throttle_lifecycle_probe, key)),
    ?assertMatch({limit_exceeded, _, _}, throttle:check(throttle_lifecycle_probe, key)).

scope_worker_restart_preserves_usage() ->
    ok = throttle:setup(throttle_lifecycle_probe, 1, per_minute),
    {ok, _, _} = throttle:check(throttle_lifecycle_probe, key),
    [{_, Pid, _, _}] = probe_children(throttle_lifecycle_probe),
    Mon = monitor(process, Pid),
    exit(Pid, kill),
    receive
        {'DOWN', Mon, process, Pid, _} -> ok
    after 1000 -> error(no_down)
    end,
    await_restarted(Pid, 100),
    ?assertMatch({limit_exceeded, _, _}, throttle:check(throttle_lifecycle_probe, key)).

stopped_worker_is_unavailable_without_reset() ->
    ok = throttle:setup(throttle_lifecycle_probe, 1, per_minute),
    {ok, _, _} = throttle:check(throttle_lifecycle_probe, key),
    ok = supervisor:terminate_child(throttle_sup, {throttle, throttle_lifecycle_probe}),
    ?assertEqual({error, unavailable}, imboy_rate_limit:check(throttle_lifecycle_probe, key)),
    {ok, _} = supervisor:restart_child(throttle_sup, {throttle, throttle_lifecycle_probe}),
    ?assertMatch({limit_exceeded, _, _}, throttle:check(throttle_lifecycle_probe, key)).

%% A separate VM proves full dependency restart semantics without resetting
%% any other application's counters in a larger serial EUnit run.
dependency_restart_requires_explicit_bootstrap() ->
    ThrottlePath = filename:dirname(code:which(throttle)),
    AdapterPath = filename:dirname(code:which(imboy_rate_limit)),
    {ok, Peer, _} = peer:start_link(#{
        connection => standard_io,
        args => ["+S", "2", "-pa", ThrottlePath, "-pa", AdapterPath]
    }),
    try
        ok = peer:call(Peer, application, set_env, [throttle, auto_setup, false]),
        {ok, _} = peer:call(Peer, application, ensure_all_started, [throttle]),
        ok = peer:call(Peer, throttle, setup, [throttle_lifecycle_probe, 1, per_minute]),
        ?assertMatch({ok, _, _}, peer:call(Peer, throttle, check, [throttle_lifecycle_probe, key])),
        ok = peer:call(Peer, application, stop, [throttle]),
        {ok, _} = peer:call(Peer, application, ensure_all_started, [throttle]),
        ?assertEqual(
            {error, unavailable},
            peer:call(
                Peer,
                imboy_rate_limit,
                check,
                [throttle_lifecycle_probe, key]
            )
        ),
        ?assertEqual([], peer:call(Peer, supervisor, which_children, [throttle_sup]))
    after
        peer:stop(Peer)
    end.

stale_timer_does_not_reset_usage() ->
    ok = throttle:setup(throttle_lifecycle_probe, 1, per_minute),
    {ok, _, _} = throttle:check(throttle_lifecycle_probe, key),
    [{_, Pid, _, _}] = probe_children(throttle_lifecycle_probe),
    Pid ! {timeout, make_ref(), reset_counters},
    Pid ! reset_counters,
    _ = sys:get_state(Pid),
    ?assertMatch({limit_exceeded, _, _}, throttle:check(throttle_lifecycle_probe, key)).

expired_window_reopens_once() ->
    ok = throttle:setup(throttle_lifecycle_probe, 1, 100),
    {ok, _, RemainingMs} = throttle:check(throttle_lifecycle_probe, key),
    timer:sleep(RemainingMs + 5),
    ?assertMatch({ok, 0, _}, throttle:check(throttle_lifecycle_probe, key)),
    ?assertMatch({limit_exceeded, _, _}, throttle:check(throttle_lifecycle_probe, key)).

dual_windows_are_both_enforced() ->
    ok = throttle:setup(throttle_lifecycle_short, 2, 100),
    ok = throttle:setup(throttle_lifecycle_long, 3, 60000),
    Scopes = [throttle_lifecycle_short, throttle_lifecycle_long],
    ?assertMatch({ok, _, _}, imboy_rate_limit:check_all(Scopes, key)),
    ?assertMatch({ok, _, _}, imboy_rate_limit:check_all(Scopes, key)),
    ?assertMatch({limit_exceeded, _, _}, imboy_rate_limit:check_all(Scopes, key)),
    {ok, _, _, Deadline} = throttle:configuration(throttle_lifecycle_short),
    timer:sleep(throttle_time:left_til(Deadline) + 5),
    ?assertMatch({ok, _, _}, imboy_rate_limit:check_all(Scopes, key)),
    ?assertMatch({limit_exceeded, _, _}, imboy_rate_limit:check_all(Scopes, key)).

missing_scope_never_auto_registers() ->
    ?assertEqual({error, unavailable}, imboy_rate_limit:check(throttle_lifecycle_probe, key)),
    ?assertEqual({error, not_found}, throttle:configure(throttle_lifecycle_probe, 1, per_minute)),
    ?assertEqual([], probe_children(throttle_lifecycle_probe)),
    ?assertEqual(rate_not_set, throttle:configuration(throttle_lifecycle_probe)).

invalid_and_duplicate_configuration_rejected() ->
    ?assertEqual(
        ok,
        throttle:validate_rates([
            {throttle_lifecycle_probe, 1, per_second},
            {throttle_lifecycle_probe, 2, per_minute}
        ])
    ),
    ?assertEqual(
        {error, {duplicate_scope, throttle_lifecycle_probe}},
        throttle:validate_rates([
            {throttle_lifecycle_probe, 1, per_second},
            {throttle_lifecycle_probe, 2, per_second}
        ])
    ),
    ?assertMatch({error, _}, throttle:setup(throttle_lifecycle_probe, 0, per_second)),
    ?assertMatch({error, _}, throttle:setup(throttle_lifecycle_probe, 1, 0)),
    ?assertEqual([], probe_children(throttle_lifecycle_probe)).

retry_after_uses_nonnegative_seconds() ->
    ?assertEqual(0, throttle_time:left_til(throttle_time:now() - 1)),
    ?assertEqual(1, imboy_rate_limit:retry_after_seconds(-1)),
    ?assertEqual(1, imboy_rate_limit:retry_after_seconds(1000)),
    ?assertEqual(2, imboy_rate_limit:retry_after_seconds(1001)).

probe_children(Scope) ->
    [C || C = {{throttle, S}, _, _, _} <- supervisor:which_children(throttle_sup), S =:= Scope].

await_restarted(_OldPid, 0) ->
    error(worker_not_restarted);
await_restarted(OldPid, Tries) ->
    case probe_children(throttle_lifecycle_probe) of
        [{_, Pid, _, _}] when is_pid(Pid), Pid =/= OldPid -> ok;
        _ -> receive
            after 10 -> await_restarted(OldPid, Tries - 1)
            end
    end.
