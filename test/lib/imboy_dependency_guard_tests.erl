-module(imboy_dependency_guard_tests).
-include_lib("eunit/include/eunit.hrl").

%% Real fuse, real Erlang callers, isolated VM: no production app, global ETS
%% mocks or shared database. Each case owns its configuration and supervisor.
guard_test_() ->
    Cases = [
        {"explicitly disabled preserves the caller", fun disabled/0},
        {"enabled missing owner fails closed", fun missing_owner/0},
        {"invalid enabled configuration fails startup validation", fun invalid_config/0},
        {"callbacks run concurrently in their callers", fun concurrent_callers/0},
        {"in-flight admission is bounded", fun overload/0},
        {"dead callers release their permits", fun caller_death/0},
        {"failure threshold opens and preserves the original result", fun opens/0},
        {"business and pool capacity errors do not melt PostgreSQL", fun business_errors/0},
        {"HTTP adapters classify response status", fun custom_classifier/0},
        {"exceptions preserve class reason and release", fun exceptions/0},
        {"missing fuse is not reinstalled by requests", fun missing_fuse/0},
        {"circuit-free policy is independent of fuse", fun circuit_free/0},
        {"fuse restart fails closed during bounded recovery", fun fuse_restart/0},
        {"owner restart observes a cold recovery window", fun owner_restart/0},
        {"timed-out queued admission cannot leak permits", fun queued_admission/0},
        {"LLM template expands only configured providers", fun llm_template/0},
        {"nested dependencies inherit the shorter deadline", fun nested_deadline/0}
    ],
    [{Name, {timeout, 20, fun() -> pure_mock_fixture:run(Test) end}} || {Name, Test} <- Cases].

policy() ->
    #{
        timeout_ms => 1000,
        max_in_flight => 2,
        failure_limit => 2,
        window_ms => 1000,
        reset_ms => 1000
    }.

with_guard(Config, Test) ->
    application:set_env(imboy, dependency_guards, Config),
    {ok, _} = application:ensure_all_started(fuse),
    {ok, Pid} = imboy_dependency_guard:start_link(),
    unlink(Pid),
    try
        Test(Pid)
    after
        case whereis(imboy_dependency_guard) of
            undefined -> ok;
            Live -> gen_server:stop(Live)
        end,
        persistent_term:erase({imboy_dependency_guard, incarnation}),
        application:stop(fuse),
        application:unset_env(imboy, dependency_guards)
    end.

disabled() ->
    application:set_env(imboy, dependency_guards, false),
    put(guard_context, retained),
    Caller = self(),
    ?assertEqual(
        {Caller, retained, infinity},
        imboy_dependency_guard:run(any, fun(D) -> {self(), get(guard_context), D} end)
    ).

missing_owner() ->
    application:set_env(imboy, dependency_guards, #{test => policy()}),
    ?assertEqual(
        {error, {dependency_unavailable, test}},
        imboy_dependency_guard:run(test, fun(_) -> error(must_not_run) end)
    ).

invalid_config() ->
    application:set_env(imboy, dependency_guards, true),
    ?assertError({invalid_config, dependency_guards}, imboy_dependency_guard:validate_config()),
    application:set_env(imboy, dependency_guards, #{test => #{timeout_ms => 0}}),
    ?assertError(
        {invalid_dependency_option, test, timeout_ms},
        imboy_dependency_guard:validate_config()
    ).

worker(Parent) ->
    spawn(fun() ->
        put(worker_context, self()),
        Result = imboy_dependency_guard:run(test, fun(Deadline) ->
            true = imboy_dependency_guard:remaining_ms(Deadline) > 0,
            true = self() =:= get(worker_context),
            Parent ! {entered, self()},
            receive
                release -> {ok, self()}
            end
        end),
        Parent ! {finished, self(), Result}
    end).

entered(Pid) ->
    receive
        {entered, Pid} -> ok
    after 1000 -> error(callback_not_entered)
    end.
finished(Pid) ->
    receive
        {finished, Pid, R} -> R
    after 1000 -> error(callback_not_finished)
    end.

concurrent_callers() ->
    with_guard(#{test => policy()}, fun(_) ->
        P1 = worker(self()),
        P2 = worker(self()),
        entered(P1),
        entered(P2),
        P1 ! release,
        P2 ! release,
        ?assertEqual({ok, P1}, finished(P1)),
        ?assertEqual({ok, P2}, finished(P2)),
        await(fun() -> maps:get(in_flight, imboy_dependency_guard:status(test)) =:= 0 end)
    end).

overload() ->
    with_guard(#{test => (policy())#{max_in_flight => 1}}, fun(_) ->
        P = worker(self()),
        entered(P),
        ?assertEqual(
            {error, {dependency_overloaded, test}},
            imboy_dependency_guard:run(test, fun(_) -> error(must_not_run) end)
        ),
        P ! release,
        ?assertEqual({ok, P}, finished(P))
    end).

caller_death() ->
    with_guard(#{test => (policy())#{max_in_flight => 1}}, fun(_) ->
        P = worker(self()),
        entered(P),
        exit(P, kill),
        await(fun() -> maps:get(in_flight, imboy_dependency_guard:status(test)) =:= 0 end),
        ?assertEqual(ok, imboy_dependency_guard:run(test, fun(_) -> ok end))
    end).

opens() ->
    with_guard(#{test => policy()}, fun(_) ->
        F = fun(_) -> {error, closed} end,
        ?assertEqual({error, closed}, imboy_dependency_guard:run(test, F)),
        ?assertEqual({error, closed}, imboy_dependency_guard:run(test, F)),
        ?assertEqual(blown, maps:get(state, imboy_dependency_guard:status(test))),
        ?assertEqual(
            {error, {circuit_open, test}},
            imboy_dependency_guard:run(test, fun(_) -> error(must_not_run) end)
        )
    end).

business_errors() ->
    with_guard(#{test => policy()}, fun(_) ->
        Conflict = {error, {error, error, <<"23505">>, unique_violation, <<"conflict">>, []}},
        lists:foreach(
            fun(Result) ->
                ?assertEqual(
                    Result,
                    imboy_dependency_guard:run(
                        test,
                        fun(_) -> Result end,
                        fun imboy_dependency_guard:postgres_failure/1
                    )
                )
            end,
            [Conflict, Conflict, {error, no_connection}, {error, forbidden}]
        ),
        ?assertEqual(ok, maps:get(state, imboy_dependency_guard:status(test))),
        ?assert(
            imboy_dependency_guard:postgres_failure(
                {error, {error, error, <<"08006">>, connection_failure, <<"lost">>, []}}
            )
        )
    end).

custom_classifier() ->
    with_guard(#{test => (policy())#{failure_limit => 1}}, fun(_) ->
        Result = {ok, 503, [], <<"unavailable">>},
        Classifier = fun({ok, Status, _, _}) -> Status >= 500 end,
        ?assertEqual(Result, imboy_dependency_guard:run(test, fun(_) -> Result end, Classifier)),
        ?assertEqual(blown, maps:get(state, imboy_dependency_guard:status(test)))
    end).

exceptions() ->
    with_guard(#{test => policy()}, fun(_) ->
        ?assertError(synthetic, imboy_dependency_guard:run(test, fun(_) -> error(synthetic) end)),
        ?assertEqual(0, maps:get(in_flight, imboy_dependency_guard:status(test))),
        ?assertEqual(ok, maps:get(state, imboy_dependency_guard:status(test)))
    end).

missing_fuse() ->
    with_guard(#{test => policy()}, fun(_) ->
        ok = fuse:remove(imboy_dependency_test),
        lists:foreach(
            fun(_) ->
                ?assertEqual(
                    {error, {dependency_unavailable, test}},
                    imboy_dependency_guard:run(test, fun(_) -> error(must_not_run) end)
                )
            end,
            lists:seq(1, 3)
        ),
        ?assertEqual({error, not_found}, fuse:ask(imboy_dependency_test, async_dirty))
    end).

circuit_free() ->
    with_guard(#{test => (policy())#{circuit => false}}, fun(_) ->
        ok = application:stop(fuse),
        lists:foreach(
            fun(_) ->
                ?assertEqual(
                    {error, timeout},
                    imboy_dependency_guard:run(test, fun(_) -> {error, timeout} end)
                )
            end,
            [1, 2, 3]
        ),
        ?assertEqual(ok, maps:get(state, imboy_dependency_guard:status(test)))
    end).

fuse_restart() ->
    with_guard(#{test => (policy())#{reset_ms => 30}}, fun(_) ->
        exit(whereis(fuse_server), kill),
        await(fun() -> maps:get(state, imboy_dependency_guard:status(test)) =:= unavailable end),
        ?assertEqual(
            {error, {dependency_unavailable, test}},
            imboy_dependency_guard:run(test, fun(_) -> error(must_not_run) end)
        ),
        await(fun() -> maps:get(state, imboy_dependency_guard:status(test)) =:= ok end)
    end).

owner_restart() ->
    with_guard(#{test => (policy())#{timeout_ms => 40}}, fun(Pid) ->
        ok = gen_server:stop(Pid),
        {ok, New} = imboy_dependency_guard:start_link(),
        unlink(New),
        ?assertEqual(
            {error, {dependency_unavailable, test}},
            imboy_dependency_guard:run(test, fun(_) -> error(must_not_run) end)
        ),
        await(fun() -> not maps:get(recovering, imboy_dependency_guard:status(test)) end),
        ?assertEqual(ok, imboy_dependency_guard:run(test, fun(_) -> ok end))
    end).

queued_admission() ->
    with_guard(#{test => (policy())#{timeout_ms => 20}}, fun(Pid) ->
        ok = sys:suspend(Pid),
        Parent = self(),
        Caller = spawn(fun() ->
            Result = imboy_dependency_guard:run(test, fun(_) -> Parent ! unexpectedly_executed end),
            Parent ! {queued_result, Result},
            receive
                stop -> ok
            end
        end),
        receive
            {queued_result, Result} ->
                ?assertEqual({error, {dependency_unavailable, test}}, Result)
        after 1000 -> error(admission_not_bounded)
        end,
        ok = sys:resume(Pid),
        ?assertEqual(0, maps:get(in_flight, imboy_dependency_guard:status(test))),
        receive
            unexpectedly_executed -> error(stale_admission)
        after 0 -> ok
        end,
        Caller ! stop
    end).

llm_template() ->
    application:set_env(imboy, llm_providers, [#{name => <<"ark">>, module => ignored}]),
    with_guard(#{llm => policy(), {llm, <<"ark">>} => (policy())#{max_in_flight => 1}}, fun(_) ->
        ?assertEqual(1, maps:get(max_in_flight, imboy_dependency_guard:status({llm, <<"ark">>}))),
        ?assertEqual(
            2, maps:get(max_in_flight, imboy_dependency_guard:status({llm, <<"qianfan">>}))
        ),
        ?assertNotEqual(llm_fuse_name(<<"ark">>), llm_fuse_name(<<"qianfan">>)),
        ?assertEqual(ok, fuse:ask(llm_fuse_name(<<"ark">>), async_dirty)),
        ?assertEqual(ok, fuse:ask(llm_fuse_name(<<"qianfan">>), async_dirty)),
        ?assertEqual(
            {error, {dependency_unavailable, {llm, <<"arbitrary">>}}},
            imboy_dependency_guard:run({llm, <<"arbitrary">>}, fun(_) -> error(must_not_run) end)
        )
    end).

llm_fuse_name(Name) ->
    Encoded = base64:encode(Name, #{mode => urlsafe}),
    binary_to_atom(<<"imboy_dependency_llm_", Encoded/binary>>, utf8).

nested_deadline() ->
    with_guard(#{test => (policy())#{timeout_ms => 50}, inner => policy()}, fun(_) ->
        Result = imboy_dependency_guard:run(test, fun(Outer) ->
            imboy_dependency_guard:run(inner, fun(Inner) ->
                ?assertEqual(Outer, Inner),
                ok
            end)
        end),
        ?assertEqual(ok, Result)
    end).

await(Fun) -> await(Fun, erlang:monotonic_time(millisecond) + 1500).
await(Fun, Deadline) ->
    case Fun() of
        true ->
            ok;
        false ->
            case erlang:monotonic_time(millisecond) < Deadline of
                true ->
                    receive
                    after 5 -> ok
                    end,
                    await(Fun, Deadline);
                false ->
                    error(condition_not_reached)
            end
    end.
