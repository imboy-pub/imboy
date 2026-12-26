-module(elib_pg_deadline).
-moduledoc "A bounded pooler lease; the database callback stays in its original process.".
-export([checkout/3, run/2, finish/2, expired/0]).

-define(CONTEXT, {?MODULE, lease}).
-define(CANCEL_GRACE_MS, 50).
-define(RETURN_TIMEOUT_MS, 1000).

%% pooler 1.7 take_member AND return_member use an infinite gen_server call.
%% A dedicated owner makes both waits cancellable without leaving a permit
%% assigned to a long-lived HTTP/WS caller. A separate watchdog also handles
%% caller death while that owner is blocked in the pool manager.
checkout(Driver, AcquireMs, Deadline) when AcquireMs > 0 ->
    Caller = self(),
    Ref = make_ref(),
    State = atomics:new(1, []),
    {Owner, OwnerMon} = spawn_monitor(fun() ->
        receive
            {start, Watchdog} -> lease(Caller, Ref, Watchdog, Driver, AcquireMs)
        after infinity ->
            ok
        end
    end),
    AcquireDeadline = erlang:monotonic_time(millisecond) + AcquireMs,
    {Watchdog, WatchMon} = spawn_monitor(fun() ->
        watch(Caller, Owner, Deadline, AcquireDeadline, State)
    end),
    Owner ! {start, Watchdog},
    receive
        {Ref, {ok, Conn}} ->
            {ok, Conn, {Owner, OwnerMon, Watchdog, WatchMon, State, Conn, Ref}};
        {Ref, {error, _} = Error} ->
            stop_checkout(Owner, OwnerMon, Watchdog, WatchMon, Ref),
            Error;
        {'DOWN', OwnerMon, process, Owner, _} ->
            stop_checkout(Owner, OwnerMon, Watchdog, WatchMon, Ref),
            {error, no_connection}
    after AcquireMs ->
        stop_checkout(Owner, OwnerMon, Watchdog, WatchMon, Ref),
        {error, no_connection}
    end;
checkout(Driver, _AcquireMs, Deadline) ->
    case imboy_dependency_guard:remaining_ms(Deadline) of
        0 -> {error, {dependency_timeout, Driver}};
        _ -> {error, no_connection}
    end.

stop_checkout(Owner, OwnerMon, Watchdog, WatchMon, Ref) ->
    %% No application callback has run. An abnormal owner exit tells pooler
    %% to discard any allocation, including one processed after this timeout.
    exit(Owner, kill),
    exit(Watchdog, kill),
    drain_monitor(Owner, OwnerMon),
    drain_monitor(Watchdog, WatchMon),
    receive
        {Ref, _} -> ok
    after 0 -> ok
    end.

run(Token, Fun) when is_function(Fun, 0) ->
    Previous = put(?CONTEXT, Token),
    try
        Fun()
    after
        case Previous of
            undefined -> erase(?CONTEXT);
            _ -> put(?CONTEXT, Previous)
        end
    end.

expired() ->
    case get(?CONTEXT) of
        {_, _, _, _, State, _, _} ->
            Value = atomics:get(State, 1),
            Value =:= 1 orelse Value =:= 3;
        _ ->
            false
    end.

finish({Owner, OwnerMon, Watchdog, WatchMon, State, _Conn, Ref}, Health) ->
    Status =
        case atomics:compare_exchange(State, 1, 0, 2) of
            ok ->
                Watchdog ! {stop, self()},
                ok;
            1 ->
                expired;
            _ ->
                unavailable
        end,
    %% Stop and join the watchdog BEFORE asking pooler to reuse the connection.
    %% After this barrier no old deadline can affect a subsequent borrower.
    drain_monitor(Watchdog, WatchMon),
    case Status of
        ok ->
            _ = Owner ! {release, Ref, Health},
            ok;
        _ ->
            _ = exit(Owner, kill),
            ok
    end,
    %% Returning to pooler can itself hang. Kill only the old lease owner:
    %% the connection may already have been handed to a different borrower.
    %% pooler monitors abnormal consumers and discards any still-owned member.
    drain_monitor(Owner, OwnerMon),
    receive
        {Ref, _} -> ok
    after 0 -> ok
    end,
    Status.

drain_monitor(Pid, Monitor) ->
    case is_process_alive(Pid) of
        false ->
            erlang:demonitor(Monitor, [flush]),
            ok;
        true ->
            wait_down(Pid, Monitor)
    end.

wait_down(Pid, Monitor) ->
    receive
        {'DOWN', Monitor, process, Pid, _} -> ok
    after 1000 ->
        exit(Pid, kill),
        wait_down_after_kill(Pid, Monitor)
    end.

wait_down_after_kill(Pid, Monitor) ->
    receive
        {'DOWN', Monitor, process, Pid, _} -> ok
    after 1000 ->
        erlang:demonitor(Monitor, [flush]),
        ok
    end.

lease(Caller, Ref, Watchdog, Driver, AcquireMs) ->
    CallerMon = erlang:monitor(process, Caller),
    try pooler:take_member(Driver, AcquireMs) of
        Conn when is_pid(Conn) ->
            Watchdog ! {connection, Conn},
            Caller ! {Ref, {ok, Conn}},
            receive
                {release, Ref, Health} ->
                    Status =
                        case Health =:= reusable andalso is_process_alive(Conn) of
                            true -> ok;
                            false -> fail
                        end,
                    return_member(Driver, Conn, Status, Caller);
                {'DOWN', CallerMon, process, Caller, CallerReason} ->
                    %% Never normal-exit with a live lease: pooler would reuse it.
                    exit({borrower_down, CallerReason})
            after infinity ->
                ok
            end;
        error_no_members ->
            Caller ! {Ref, {error, no_connection}}
    catch
        Class:Reason ->
            Caller ! {Ref, {error, {pool_unavailable, Class, Reason}}},
            exit({lease_failed, Class, Reason})
    after
        erlang:demonitor(CallerMon, [flush])
    end.

return_member(Driver, Conn, Status, Caller) ->
    Owner = self(),
    %% The connection watchdog has already stopped. A return-only watchdog
    %% must remain independent of Caller: Caller can die while this infinite
    %% pooler call is waiting. It never touches Conn, which may already have
    %% been handed to another borrower when the reply is lost or delayed.
    {Watcher, Monitor} = spawn_monitor(fun() -> watch_return(Caller, Owner) end),
    _ =
        try
            pooler:return_member(Driver, Conn, Status)
        after
            exit(Watcher, kill),
            erlang:demonitor(Monitor, [flush])
        end,
    ok.

watch_return(Caller, Owner) ->
    CallerMon = erlang:monitor(process, Caller),
    OwnerMon = erlang:monitor(process, Owner),
    receive
        {'DOWN', CallerMon, process, Caller, _} -> exit(Owner, kill);
        {'DOWN', OwnerMon, process, Owner, _} -> ok
    after ?RETURN_TIMEOUT_MS ->
        exit(Owner, kill)
    end.

watch(Caller, Owner, Deadline, AcquireDeadline, State) ->
    CallerMon = erlang:monitor(process, Caller),
    OwnerMon = erlang:monitor(process, Owner),
    try
        watch_loop(
            Caller,
            Owner,
            CallerMon,
            OwnerMon,
            undefined,
            AcquireDeadline,
            Deadline,
            State
        )
    after
        erlang:demonitor(CallerMon, [flush]),
        erlang:demonitor(OwnerMon, [flush])
    end.

watch_loop(Caller, Owner, CallerMon, OwnerMon, Conn, WaitUntil, Deadline, State) ->
    receive
        {connection, Acquired} ->
            watch_loop(Caller, Owner, CallerMon, OwnerMon, Acquired, Deadline, Deadline, State);
        {stop, Caller} ->
            ok;
        {'DOWN', CallerMon, process, Caller, _} ->
            _ = atomics:compare_exchange(State, 1, 0, 3),
            discard(Conn),
            exit(Owner, kill);
        {'DOWN', OwnerMon, process, Owner, _} ->
            case atomics:compare_exchange(State, 1, 0, 3) of
                ok -> discard(Conn);
                _ -> ok
            end
    after imboy_dependency_guard:remaining_ms(WaitUntil) ->
        case atomics:compare_exchange(State, 1, 0, 1) of
            ok ->
                discard(Conn),
                exit(Owner, kill);
            _ ->
                ok
        end
    end.

discard(undefined) ->
    ok;
discard(Conn) ->
    ConnMon = erlang:monitor(process, Conn),
    %% epgsql 4.8 cancel/close are asynchronous casts. A hung cancellation
    %% cannot retain the checked-out connection past this bounded grace.
    _ =
        try
            epgsql:cancel(Conn)
        catch
            CancelClass:CancelReason ->
                {error, {CancelClass, CancelReason}}
        end,
    _ =
        try
            epgsql:close(Conn)
        catch
            CloseClass:CloseReason ->
                {error, {CloseClass, CloseReason}}
        end,
    receive
        {'DOWN', ConnMon, process, Conn, _} -> ok
    after ?CANCEL_GRACE_MS ->
        exit(Conn, kill),
        wait_down_after_kill(Conn, ConnMon)
    end.
