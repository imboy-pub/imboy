-module(elib_pg_deadline_pg_checks).
-export([run/1]).

%% Real PostgreSQL + epgsql + pooler + fuse. Run in a disposable VM/database;
%% this intentionally does not start the IMBoy app or claim a quality receipt.
%% ConnOpts is an epgsql connection map for that disposable database.
run(ConnOpts) ->
    undefined = whereis(pgsql),
    undefined = whereis(imboy_dependency_guard),
    {ok, _} = application:ensure_all_started(pooler),
    {ok, _} = application:ensure_all_started(fuse),
    ok = application:set_env(imboy, sql_driver, pgsql),
    ok = application:set_env(imboy, dependency_guards, #{
        pgsql => #{
            timeout_ms => 250,
            max_in_flight => 4,
            failure_limit => 2,
            window_ms => 5000,
            reset_ms => 5000
        }
    }),
    {ok, _Guard} = imboy_dependency_guard:start_link(),
    {ok, _} = pooler:new_pool(#{
        name => pgsql,
        init_count => 2,
        max_count => 2,
        queue_max => 4,
        start_mfa => {epgsql, connect, [ConnOpts]}
    }),
    {ok, Verify} = epgsql:connect(ConnOpts),
    put({?MODULE, cleanup}, []),
    try
        setup_tables(Verify),
        check(caller_context_and_parallelism, fun caller_context_and_parallelism/0),
        single_permit_policy(),
        check(post_commit_gets_fresh_database_budget, fun post_commit_budget/0),
        check(constraint_errors_do_not_melt, fun constraint_errors_do_not_melt/0),
        check(pg_sleep_deadline_and_replacement, fun pg_sleep_deadline_and_replacement/0),
        check(unresponsive_driver_is_reclaimed, fun unresponsive_driver_is_reclaimed/0),
        check(pool_capacity_is_local_overload, fun pool_capacity_is_local_overload/0),
        check(blocked_pool_manager_is_bounded, fun blocked_pool_manager_is_bounded/0),
        check(caller_death_rolls_back_and_reclaims, fun() -> caller_death(Verify) end),
        check(return_wait_is_bounded_after_confirmed_commit, fun() -> bounded_return(Verify) end),
        check(caller_death_during_return_does_not_leak_owner, fun() ->
            return_caller_death(Verify)
        end),
        check(returned_connection_survives_old_deadline, fun old_deadline/0),
        check(retry_requires_confirmed_rollback, fun() -> confirmed_retry(Verify) end),
        check(commit_timeout_is_unknown_and_never_replayed, fun() -> commit_unknown(Verify) end),
        check(retry_api_does_not_replay_commit_timeout, fun() -> retry_commit_unknown(Verify) end),
        check(database_failures_open_and_fast_reject, fun database_circuit/0),
        await(fun() -> pool_value(free_count) =:= 2 andalso pool_value(starting_count) =:= 0 end),
        io:format("PG_DEADLINE_CHECKS=PASS cases=15~n"),
        ok
    after
        _ = catch sys:resume(pgsql),
        lists:foreach(
            fun(Sql) -> {ok, [], []} = epgsql:squery(Verify, Sql) end,
            erase({?MODULE, cleanup})
        ),
        epgsql:close(Verify),
        pooler:rm_pool(pgsql),
        gen_server:stop(whereis(imboy_dependency_guard)),
        persistent_term:erase({imboy_dependency_guard, incarnation}),
        application:unset_env(imboy, dependency_guards)
    end.

check(Name, Fun) ->
    ok = fuse:reset({imboy_dependency, pgsql}),
    await(fun() -> pool_value(in_use_count) =:= 0 andalso pool_value(free_count) =:= 2 end),
    Start = erlang:monotonic_time(millisecond),
    Fun(),
    await(fun() -> pool_value(in_use_count) =:= 0 andalso pool_value(queued_count) =:= 0 end),
    0 = maps:get(in_flight, imboy_dependency_guard:status(pgsql)),
    io:format("PG_DEADLINE ~p=PASS elapsed_ms=~B~n", [Name, elapsed(Start)]).

setup_tables(C) ->
    create(C, "CREATE TABLE guard_probe(id integer PRIMARY KEY)", "DROP TABLE guard_probe"),
    create(
        C, "CREATE TABLE guard_slow_commit(id integer PRIMARY KEY)", "DROP TABLE guard_slow_commit"
    ),
    create(
        C,
        "CREATE FUNCTION guard_commit_delay() RETURNS trigger LANGUAGE plpgsql AS $$ "
        "BEGIN PERFORM pg_sleep(2); RETURN NEW; END $$",
        "DROP FUNCTION guard_commit_delay()"
    ),
    create(
        C,
        "CREATE CONSTRAINT TRIGGER guard_commit_delay AFTER INSERT ON guard_slow_commit "
        "DEFERRABLE INITIALLY DEFERRED FOR EACH ROW EXECUTE FUNCTION guard_commit_delay()",
        "DROP TRIGGER guard_commit_delay ON guard_slow_commit"
    ).

%% Register cleanup only after successful CREATE. A pre-existing object that
%% prevents this test from starting is never mistaken for a test-owned object.
create(C, Sql, Drop) ->
    {ok, [], []} = epgsql:squery(C, Sql),
    put({?MODULE, cleanup}, [Drop | get({?MODULE, cleanup})]),
    ok.

single_permit_policy() ->
    {ok, #{pgsql := Policy}} = application:get_env(imboy, dependency_guards),
    ok = gen_server:stop(imboy_dependency_guard),
    ok = application:set_env(
        imboy,
        dependency_guards,
        #{pgsql => Policy#{max_in_flight => 1}}
    ),
    {ok, _} = imboy_dependency_guard:start_link(),
    await(fun() -> not maps:get(recovering, imboy_dependency_guard:status(pgsql)) end).

post_commit_budget() ->
    lists:foreach(
        fun(Transaction) ->
            {ok, committed} = Transaction(fun(C) ->
                ok = elib_pg:after_commit(C, new_query, fun() ->
                    0 = maps:get(in_flight, imboy_dependency_guard:status(pgsql)),
                    %% Beyond the old transaction deadline: post-commit work must
                    %% acquire its own permit and fresh deadline, not inherit the
                    %% completed transaction's exhausted budget.
                    receive
                    after 280 -> ok
                    end,
                    {ok, [#{<<"value">> := 9}]} = elib_pg:query("SELECT 9::integer AS value", []),
                    0 = maps:get(in_flight, imboy_dependency_guard:status(pgsql)),
                    ok
                end),
                {ok, committed}
            end),
            ok = maps:get(state, imboy_dependency_guard:status(pgsql))
        end,
        [fun elib_pg:with_tx/1, fun elib_pg:with_physical_guard_retry_tx/1]
    ).

caller_context_and_parallelism() ->
    Parent = self(),
    Workers = [
        spawn(fun() ->
            put(pg_original_caller, self()),
            Result = elib_pg:with_conn(fun(C) ->
                true = self() =:= get(pg_original_caller),
                {ok, _, [{1}]} = epgsql:equery(C, "SELECT 1", []),
                Parent ! {entered, self()},
                receive
                    release -> {ok, self()}
                end
            end),
            Parent ! {worker_result, self(), Result}
        end)
     || _ <- [1, 2]
    ],
    [
        receive
            {entered, P} -> ok
        after 1000 -> error(callback_serialized)
        end
     || P <- Workers
    ],
    [P ! release || P <- Workers],
    [
        receive
            {worker_result, P, {ok, P}} -> ok
        after 1000 -> error(callback_failed)
        end
     || P <- Workers
    ],
    ok.

constraint_errors_do_not_melt() ->
    {ok, 1} = elib_pg:execute("INSERT INTO guard_probe VALUES ($1)", [1]),
    lists:foreach(
        fun(_) ->
            {error, Reason} = elib_pg:execute("INSERT INTO guard_probe VALUES ($1)", [1]),
            <<"23505">> = elib_pg_error:sqlstate(Reason)
        end,
        [1, 2, 3]
    ),
    ok = maps:get(state, imboy_dependency_guard:status(pgsql)).

pg_sleep_deadline_and_replacement() ->
    Start = erlang:monotonic_time(millisecond),
    {error, {dependency_timeout, pgsql}} = elib_pg:with_conn(fun(C) ->
        put(timed_connection, C),
        epgsql:equery(C, "SELECT pg_sleep(2)", [])
    end),
    assert_elapsed(Start, 200, 1500),
    false = is_process_alive(erase(timed_connection)),
    {ok, [#{<<"value">> := 7}]} = elib_pg:query("SELECT 7::integer AS value", []).

unresponsive_driver_is_reclaimed() ->
    Start = erlang:monotonic_time(millisecond),
    {error, {dependency_timeout, pgsql}} = elib_pg:with_conn(fun(C) ->
        put(timed_connection, C),
        ok = sys:suspend(C),
        epgsql:equery(C, "SELECT 1", [])
    end),
    assert_elapsed(Start, 200, 1500),
    false = is_process_alive(erase(timed_connection)).

pool_capacity_is_local_overload() ->
    Held = [pooler:take_member(pgsql) || _ <- [1, 2]],
    try
        {error, no_connection} = elib_pg:with_conn(fun(_) -> error(must_not_run) end),
        ok = maps:get(state, imboy_dependency_guard:status(pgsql))
    after
        [pooler:return_member(pgsql, C) || C <- Held]
    end.

blocked_pool_manager_is_bounded() ->
    ok = sys:suspend(pgsql),
    Start = erlang:monotonic_time(millisecond),
    try
        {error, no_connection} = elib_pg:with_conn(fun(_) -> error(must_not_run) end),
        assert_elapsed(Start, 200, 1500)
    after
        ok = sys:resume(pgsql)
    end,
    %% This caller remains alive. A late queued call must not retain a lease.
    await(fun() -> pool_value(in_use_count) =:= 0 andalso pool_value(queued_count) =:= 0 end).

caller_death(Verify) ->
    Parent = self(),
    {Caller, CallerMon} = spawn_monitor(fun() ->
        elib_pg:with_tx(fun(C) ->
            {ok, 1} = elib_pg:execute(C, "INSERT INTO guard_probe VALUES ($1)", [2]),
            Parent ! {borrowed, self(), C},
            receive
                never -> ok
            end
        end)
    end),
    Conn =
        receive
            {borrowed, Caller, C} -> C
        after 1000 -> error(no_borrow)
        end,
    ConnMon = monitor(process, Conn),
    exit(Caller, kill),
    receive
        {'DOWN', CallerMon, process, Caller, killed} -> ok
    after 1000 -> error(caller_alive)
    end,
    receive
        {'DOWN', ConnMon, process, Conn, _} -> ok
    after 1000 -> error(connection_leaked)
    end,
    {ok, _, [{0}]} = epgsql:equery(Verify, "SELECT count(*) FROM guard_probe WHERE id=2", []).

bounded_return(Verify) ->
    Parent = self(),
    Resumer = spawn(fun() ->
        receive
            resume_pool ->
                receive
                after 1300 -> ok
                end,
                ok = sys:resume(pgsql),
                Parent ! resumed_pool
        end
    end),
    Start = erlang:monotonic_time(millisecond),
    committed = elib_pg:with_tx(fun(C) ->
        {ok, 1} = elib_pg:execute(C, "INSERT INTO guard_probe VALUES ($1)", [3]),
        ok = sys:suspend(pgsql),
        Resumer ! resume_pool,
        committed
    end),
    %% COMMIT was confirmed before the blocked return; cleanup must not turn
    %% this write into an error that encourages the application to replay it.
    assert_elapsed(Start, 900, 2000),
    receive
        resumed_pool -> ok
    after 1500 -> error(pool_not_resumed)
    end,
    {ok, _, [{1}]} = epgsql:equery(Verify, "SELECT count(*) FROM guard_probe WHERE id=3", []).

return_caller_death(Verify) ->
    Parent = self(),
    {Caller, CallerMon} = spawn_monitor(fun() ->
        elib_pg:with_tx(fun(C) ->
            {ok, 1} = elib_pg:execute(C, "INSERT INTO guard_probe VALUES ($1)", [5]),
            {_, Owner, _, _} = proplists:get_value(C, pooler:pool_stats(pgsql)),
            ok = sys:suspend(pgsql),
            Parent ! {returning, self(), Owner},
            committed
        end)
    end),
    Owner =
        receive
            {returning, Caller, Pid} -> Pid
        after 1000 -> error(no_return)
        end,
    OwnerMon = monitor(process, Owner),
    Pool = whereis(pgsql),
    try
        await(fun() ->
            {messages, Messages} = process_info(Pool, messages),
            lists:any(
                fun
                    ({'$gen_call', {Pid, _}, {return_member, _, _}}) -> Pid =:= Owner;
                    (_) -> false
                end,
                Messages
            )
        end),
        exit(Caller, kill),
        receive
            {'DOWN', CallerMon, process, Caller, killed} -> ok
        after 1000 -> error(caller_alive)
        end,
        receive
            {'DOWN', OwnerMon, process, Owner, _} -> ok
        after 1500 -> error(return_owner_leaked)
        end
    after
        ok = sys:resume(pgsql)
    end,
    {ok, _, [{1}]} = epgsql:equery(Verify, "SELECT count(*) FROM guard_probe WHERE id=5", []).

old_deadline() ->
    Held = pooler:take_member(pgsql),
    try
        Conn = elib_pg:with_tx(fun(C) -> C end),
        Conn = pooler:take_member(pgsql),
        try
            receive
            after 320 -> ok
            end,
            true = is_process_alive(Conn),
            {ok, _, [{1}]} = epgsql:equery(Conn, "SELECT 1", [])
        after
            pooler:return_member(pgsql, Conn)
        end
    after
        pooler:return_member(pgsql, Held)
    end.

confirmed_retry(Verify) ->
    Counters = atomics:new(2, []),
    committed = elib_pg:with_deadlock_retry_tx(fun(C) ->
        N = atomics:add_get(Counters, 1, 1),
        ok = elib_pg:after_commit(C, probe, fun() ->
            0 = maps:get(in_flight, imboy_dependency_guard:status(pgsql)),
            atomics:add(Counters, 2, 1),
            ok
        end),
        case N of
            3 ->
                {ok, 1} = elib_pg:execute(C, "INSERT INTO guard_probe VALUES ($1)", [4]),
                committed;
            _ ->
                elib_pg:execute(
                    C,
                    "DO $$ BEGIN RAISE EXCEPTION USING ERRCODE='40P01', MESSAGE='probe deadlock'; END $$",
                    []
                )
        end
    end),
    3 = atomics:get(Counters, 1),
    1 = atomics:get(Counters, 2),
    {ok, _, [{1}]} = epgsql:equery(Verify, "SELECT count(*) FROM guard_probe WHERE id=4", []).

commit_unknown(Verify) ->
    Counters = atomics:new(2, []),
    {error, {commit_not_confirmed, _}} = elib_pg:with_tx(fun(C) ->
        atomics:add(Counters, 1, 1),
        ok = elib_pg:after_commit(C, probe, fun() ->
            atomics:add(Counters, 2, 1),
            ok
        end),
        {ok, 1} = elib_pg:execute(C, "INSERT INTO guard_slow_commit VALUES ($1)", [1]),
        committed
    end),
    1 = atomics:get(Counters, 1),
    0 = atomics:get(Counters, 2),
    {ok, _, [{0}]} = epgsql:equery(Verify, "SELECT count(*) FROM guard_slow_commit WHERE id=1", []).

retry_commit_unknown(Verify) ->
    Counters = atomics:new(2, []),
    {error, {commit_not_confirmed, _}} = elib_pg:with_deadlock_retry_tx(fun(C) ->
        atomics:add(Counters, 1, 1),
        ok = elib_pg:after_commit(C, probe, fun() ->
            atomics:add(Counters, 2, 1),
            ok
        end),
        {ok, 1} = elib_pg:execute(C, "INSERT INTO guard_slow_commit VALUES ($1)", [2]),
        committed
    end),
    1 = atomics:get(Counters, 1),
    0 = atomics:get(Counters, 2),
    {ok, _, [{0}]} = epgsql:equery(Verify, "SELECT count(*) FROM guard_slow_commit WHERE id=2", []).

database_circuit() ->
    lists:foreach(
        fun(_) ->
            {error, {dependency_timeout, pgsql}} = elib_pg:query("SELECT pg_sleep(2)", [])
        end,
        [1, 2]
    ),
    blown = maps:get(state, imboy_dependency_guard:status(pgsql)),
    Start = erlang:monotonic_time(millisecond),
    {error, {circuit_open, pgsql}} = elib_pg:with_conn(fun(_) -> error(must_not_run) end),
    true = elapsed(Start) < 100.

pool_value(Key) -> proplists:get_value(Key, pooler:pool_utilization(pgsql)).
elapsed(Start) -> erlang:monotonic_time(millisecond) - Start.
assert_elapsed(Start, Min, Max) ->
    N = elapsed(Start),
    case N >= Min andalso N < Max of
        true -> ok;
        false -> error({elapsed_out_of_range, N, Min, Max})
    end.

await(Fun) -> await(Fun, erlang:monotonic_time(millisecond) + 3000).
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
