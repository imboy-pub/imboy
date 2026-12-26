-module(eunit_throttle_config_tests).
-include_lib("eunit/include/eunit.hrl").

-export([run/1]).

%% Each scenario owns a peer; both initializations retain its workers and ETS.
%% No PostgreSQL, application boot mocks, worker resets or production changes.

same_config_preserves_worker_and_usage_test_() ->
    {timeout, 30, fun() ->
        Result = with_peer(matching_config),
        First = maps:get(first, Result),
        Second = maps:get(second, Result),
        ?assertEqual(ok, outcome(First)),
        ?assertEqual(ok, outcome(Second)),
        ?assertEqual({api_per_user, 30000, per_minute}, request(First)),
        ?assertEqual(request(First), request(Second)),
        ?assertMatch({ok, 29999, _}, maps:get(consumption, Result)),
        assert_same_worker(First, Second),
        ?assertEqual(
            maps:get(counter_before_second, Result),
            maps:get(counter_after_second, Result)
        ),
        ?assertMatch([{_, 1}], maps:get(counter_after_second, Result))
    end}.

restored_config_rejects_stale_worker_test_() ->
    {timeout, 30, fun() ->
        Result = with_peer(stale_worker),
        First = maps:get(first, Result),
        Second = maps:get(second, Result),
        ?assertEqual(ok, outcome(First)),
        ?assertEqual({api_per_user, 100000, per_minute}, request(First)),
        ?assertEqual({api_per_user, 30000, per_minute}, request(Second)),
        ?assertMatch(
            {error, error, {badmatch, {error, {configuration_mismatch, api_per_user}}}, _},
            outcome(Second)
        ),
        assert_same_worker(First, Second),
        ?assertMatch({ok, 100000, 60000, _}, actual(Second)),
        ?assertMatch({ok, 99999, _}, maps:get(consumption, Result)),
        ?assertEqual(
            maps:get(counter_before_second, Result),
            maps:get(counter_after_second, Result)
        ),
        ?assertMatch([{_, 1}], maps:get(counter_after_second, Result))
    end}.

explicit_environment_override_preserves_worker_and_enforces_limit_test_() ->
    {timeout, 30, fun() ->
        ?assertEqual(ok, with_peer(explicit_env_override))
    end}.

run(#{mode := explicit_env_override}) ->
    ok = isolate_override_environment(),
    {ok, _} = application:ensure_all_started(throttle),
    {ok, 30000, 60000, Deadline} = throttle:configuration(api_per_user),
    [{_, Worker, _, _}] = [
        C
     || C = {{throttle, api_per_user}, _, _, _} <- supervisor:which_children(throttle_sup)
    ],
    ?assertMatch({ok, 29999, _}, throttle:check(api_per_user, fixture)),
    true = os:putenv("IMBOY_THROTTLE_API_PER_USER", "3"),
    ok = imboy_env:override_from_env(),
    ok = imboy_rate_limit:init_throttle_rates(),
    ok = imboy_env:override_from_env(),
    ok = imboy_rate_limit:init_throttle_rates(),
    ?assertEqual({ok, 3, 60000, Deadline}, throttle:configuration(api_per_user)),
    ?assertMatch({ok, 1, _}, throttle:check(api_per_user, fixture)),
    ?assertMatch({ok, 0, _}, throttle:check(api_per_user, fixture)),
    ?assertMatch({limit_exceeded, 0, _}, throttle:check(api_per_user, fixture)),
    ?assert(
        lists:member(
            {{throttle, api_per_user}, Worker, worker, [throttle]},
            supervisor:which_children(throttle_sup)
        )
    ),
    ok = verify_invalid_override_rejected(),
    Rates = application:get_env(throttle, rates, []),
    ok = application:set_env(throttle, rates, [{api_per_user, 4, per_second} | Rates]),
    true = os:putenv("IMBOY_THROTTLE_API_PER_USER", "5"),
    ?assertError({invalid_config, api_per_user_period}, imboy_env:override_from_env()),
    ?assertEqual({ok, 3, 60000, Deadline}, throttle:configuration(api_per_user)),
    true = os:unsetenv("IMBOY_THROTTLE_API_PER_USER"),
    ok = application:set_env(throttle, rates, Rates),
    ok = application:stop(throttle),
    {ok, _} = application:ensure_all_started(throttle),
    ok = imboy_rate_limit:init_throttle_rates(),
    ?assertMatch({ok, 3, 60000, _}, throttle:configuration(api_per_user)),
    ?assertMatch({ok, 2, _}, throttle:check(api_per_user, fixture)),
    ok;
%% Diagnostic-only entry point for the missing fallback-file reproduction.
run(#{mode := Mode, config_path := Config0} = Options) ->
    false = lists:keymember(throttle, 1, application:loaded_applications()),
    undefined = whereis(throttle_sup),
    Config = filename:absname(Config0),
    FirstConfig = filename:absname(maps:get(first_config_path, Options, Config)),
    Print = maps:get(print, Options, true),
    case Mode of
        missing_config ->
            true = os:unsetenv("IMBOY_TEST_CONFIG"),
            false = filelib:is_regular(eunit_runner:test_config_path());
        matching_config ->
            true = os:putenv("IMBOY_TEST_CONFIG", Config);
        inherited_config ->
            Config = os:getenv("IMBOY_TEST_CONFIG");
        stale_worker ->
            true = os:putenv("IMBOY_TEST_CONFIG", FirstConfig)
    end,
    First = initialize(1, Print),
    ProbeKey = {?MODULE, erlang:unique_integer([positive])},
    Consumption =
        case outcome(First) of
            ok -> throttle:check(api_per_user, ProbeKey);
            _ -> not_measured
        end,
    CounterBefore = counter(ProbeKey),
    case Mode of
        stale_worker -> true = os:putenv("IMBOY_TEST_CONFIG", Config);
        _ -> ok
    end,
    Second = initialize(2, Print),
    Result = #{
        mode => Mode,
        os_pid => os:getpid(),
        node => node(),
        otp => erlang:system_info(otp_release),
        erts => erlang:system_info(version),
        first => First,
        second => Second,
        consumption => Consumption,
        counter_before_second => CounterBefore,
        counter_after_second => counter(ProbeKey)
    },
    emit(Print, result, Result),
    Result.

isolate_override_environment() ->
    lists:foreach(
        fun
            ({"IMBOY_" ++ _ = Key, _}) -> true = os:unsetenv(Key);
            (_) -> ok
        end,
        os:env()
    ).

verify_invalid_override_rejected() ->
    lists:foreach(
        fun({Key, Invalid}) ->
            true = os:putenv(Key, Invalid),
            ?assertError({invalid_env, Key, Invalid}, imboy_env:override_from_env()),
            true = os:unsetenv(Key)
        end,
        [
            {"IMBOY_THROTTLE_API_PER_USER", "3garbage"},
            {"IMBOY_THROTTLE_API_PER_USER", "0"},
            {"IMBOY_THROTTLE_API_PER_IP", "-1"},
            {"IMBOY_THROTTLE_PASSPORT_PER_IP", "invalid"}
        ]
    ).

initialize(Round, Print) ->
    Before = snapshot(),
    emit(Print, {Round, before_reload}, Before),
    ok = application:unset_env(throttle, rates),
    LoadResult = eunit_runner:load_test_config(),
    Reloaded = snapshot(),
    emit(Print, {Round, after_reload}, Reloaded),
    StartResult = application:ensure_all_started(throttle),
    BeforeInit = snapshot(),
    emit(Print, {Round, before_init}, BeforeInit),
    Call =
        case StartResult of
            {ok, _} -> observe_init();
            Error -> #{result => {throttle_start_failed, Error}, requested => []}
        end,
    After = snapshot(),
    emit(Print, {Round, after_init}, #{call => Call, state => After}),
    #{
        before_reload => Before,
        load_result => LoadResult,
        after_reload => Reloaded,
        start_result => StartResult,
        before_init => BeforeInit,
        call => Call,
        after_init => After
    }.

%% Trace the real throttle:setup/3 arguments instead of copying startup defaults.
observe_init() ->
    Parent = self(),
    {Pid, Monitor} = spawn_monitor(fun() ->
        receive
            initialize ->
                Result =
                    try imboy_rate_limit:init_throttle_rates() of
                        Value -> Value
                    catch
                        Class:Reason:Stack -> {error, Class, Reason, Stack}
                    end,
                Parent ! {initialized, self(), Result},
                receive
                    finish -> ok
                end
        end
    end),
    try
        1 = erlang:trace_pattern({throttle, setup, 3}, true, [local]),
        1 = erlang:trace(Pid, true, [call, {tracer, self()}]),
        Pid ! initialize,
        Result = collect_init(Pid, Monitor, []),
        Pid ! finish,
        receive
            {'DOWN', Monitor, process, Pid, normal} -> ok
        after 1000 -> error(initializer_exit_timeout)
        end,
        Result
    after
        erlang:trace_pattern({throttle, setup, 3}, false, [local]),
        case is_process_alive(Pid) of
            true -> exit(Pid, kill);
            false -> ok
        end,
        demonitor(Monitor, [flush])
    end.

collect_init(Pid, Monitor, Calls) ->
    receive
        {trace, Pid, call, {throttle, setup, [Scope, Limit, Period]}} ->
            collect_init(Pid, Monitor, [{Scope, Limit, Period} | Calls]);
        {initialized, Pid, Result} ->
            Ref = erlang:trace_delivered(Pid),
            collect_delivered(Pid, Ref, Result, Calls);
        {'DOWN', Monitor, process, Pid, Reason} ->
            error({initializer_died, Reason})
    after 5000 -> error(initializer_timeout)
    end.

collect_delivered(Pid, Ref, Result, Calls) ->
    receive
        {trace, Pid, call, {throttle, setup, [Scope, Limit, Period]}} ->
            collect_delivered(Pid, Ref, Result, [{Scope, Limit, Period} | Calls]);
        {trace_delivered, Pid, Ref} ->
            #{result => Result, requested => lists:reverse(Calls)}
    after 1000 -> error(trace_delivery_timeout)
    end.

snapshot() ->
    Path = eunit_runner:test_config_path(),
    Sup = whereis(throttle_sup),
    Children =
        case Sup of
            undefined ->
                [];
            _ ->
                [
                    C
                 || C = {{throttle, S}, _, _, _} <- supervisor:which_children(Sup),
                    lists:member(S, [api_per_user, api_per_user_burst])
                ]
        end,
    #{
        os_pid => os:getpid(),
        node => node(),
        config_argument => init:get_argument(config),
        test_config_env => os:getenv("IMBOY_TEST_CONFIG"),
        eunit_config_env => os:getenv("EUNIT_CONFIG"),
        loader_path => Path,
        loader_file_rates => file_rates(Path),
        application_rates => application:get_env(throttle, rates),
        auto_setup => application:get_env(throttle, auto_setup),
        loaded => lists:keymember(throttle, 1, application:loaded_applications()),
        running => lists:keymember(throttle, 1, application:which_applications()),
        supervisor => Sup,
        children => Children,
        childspecs => [supervisor:get_childspec(Sup, Id) || {Id, _, _, _} <- Children],
        table_owner => ets:info(throttle_state_table, owner),
        api_per_user => throttle:configuration(api_per_user),
        api_per_user_burst => throttle:configuration(api_per_user_burst),
        ets_rows => state_rows()
    }.

file_rates(Path) ->
    case file:consult(Path) of
        {ok, [Config]} when is_list(Config) ->
            proplists:get_value(rates, proplists:get_value(throttle, Config, []), undefined);
        {error, Reason} ->
            {error, Reason};
        _ ->
            unexpected_config_shape
    end.

state_rows() ->
    case ets:info(throttle_state_table) of
        undefined ->
            [];
        _ ->
            lists:append([
                ets:lookup(throttle_state_table, Scope)
             || Scope <- [api_per_user, api_per_user_burst]
            ])
    end.

counter(Key) ->
    case ets:info(throttle_counter_table) of
        undefined -> [];
        _ -> ets:match_object(throttle_counter_table, {{api_per_user, '_', Key}, '_'})
    end.

emit(false, _, _) -> ok;
emit(true, Stage, Data) -> io:format("THROTTLE_CONFIG_DIAGNOSTIC ~tp ~tp~n", [Stage, Data]).

outcome(Round) -> maps:get(result, maps:get(call, Round)).
request(Round) -> lists:keyfind(api_per_user, 1, maps:get(requested, maps:get(call, Round))).
actual(Round) -> maps:get(api_per_user, maps:get(after_init, Round)).

assert_same_worker(First, Second) ->
    Before = maps:get(after_init, First),
    After = maps:get(after_init, Second),
    ?assertEqual(maps:get(os_pid, Before), maps:get(os_pid, After)),
    ?assertEqual(maps:get(supervisor, Before), maps:get(supervisor, After)),
    ?assertEqual(maps:get(table_owner, Before), maps:get(table_owner, After)),
    ?assertEqual(maps:get(children, Before), maps:get(children, After)),
    ?assertEqual(actual(First), actual(Second)).

with_peer(Mode) ->
    Tmp =
        case os:getenv("TMPDIR") of
            false -> "/tmp";
            Value -> Value
        end,
    Root = filename:join(
        Tmp,
        "imboy-throttle-config-" ++ os:getpid() ++ "-" ++
            integer_to_list(erlang:unique_integer([positive, monotonic]))
    ),
    ok = file:make_dir(Root),
    Config = filename:join(Root, "baseline.config"),
    Stale = filename:join(Root, "fixture.config"),
    try
        ok = write_config(Config, 30000, 3000),
        ok = write_config(Stale, 100000, 100000),
        FirstConfig =
            case Mode of
                stale_worker -> Stale;
                _ -> Config
            end,
        Paths = lists:usort([
            filename:dirname(code:which(M))
         || M <-
                [
                    ?MODULE,
                    eunit_runner,
                    imboy_app,
                    imboy_env,
                    imboy_env_overrides,
                    imboy_rate_limit,
                    config_ds,
                    enterprise_internal_rate,
                    throttle,
                    throttle_app,
                    throttle_sup,
                    throttle_time,
                    throttle_ets,
                    throttle_driver
                ]
        ]),
        Args =
            ["+S", "2", "-config", FirstConfig] ++
                lists:append([["-pa", filename:absname(P)] || P <- Paths]),
        {ok, Peer, _} = peer:start_link(#{connection => standard_io, args => Args}),
        try
            peer:call(
                Peer,
                ?MODULE,
                run,
                [
                    #{
                        mode => Mode,
                        config_path => Config,
                        first_config_path => FirstConfig,
                        print => false
                    }
                ],
                15000
            )
        after
            peer:stop(Peer)
        end
    after
        _ = file:delete(Config),
        _ = file:delete(Stale),
        _ = file:del_dir(Root)
    end.

write_config(Path, Limit, Burst) ->
    Config = [
        {throttle, [
            {rates, [
                {api_per_user, Limit, per_minute},
                {api_per_user_burst, Burst, per_second}
            ]}
        ]}
    ],
    file:write_file(Path, io_lib:format("~tp.~n", [Config])).
