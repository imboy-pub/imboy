%% Based on lambdaclass/throttle 0.3.0 (MIT); see ../../README.md.
-module(throttle_ets).
-behaviour(throttle_driver).
-export([setup/0, initialize/3, initialize/4, configure/3, configuration/1,
         reset/2, update/2, lookup/2]).

-define(STATE, throttle_state_table).
-define(COUNTERS, throttle_counter_table).

setup() ->
    ets:new(?STATE, [set, named_table, public, {read_concurrency, true}]),
    ets:new(?COUNTERS, [set, named_table, public,
                       {read_concurrency, true}, {write_concurrency, true}]),
    ok.

%% Compatibility entry point; control-plane callers should pass the interval.
initialize(Scope, Limit, NextReset) ->
    initialize(Scope, Limit, max(1, NextReset - throttle_time:now()), throttle_time:now()).

initialize(Scope, Limit, Interval, Now) ->
    _ = ets:insert_new(?STATE, {Scope, Limit + 1, Interval, Now + Interval, erlang:unique_integer([monotonic, positive]), self()}),
    true = ets:update_element(?STATE, Scope, {6, self()}),
    ok.

configuration(Scope) ->
    try ets:lookup(?STATE, Scope) of
        [{Scope, Limit, Interval, Deadline, _Generation, Owner}] when is_pid(Owner) ->
            case is_process_alive(Owner) of
                true -> {ok, Limit - 1, Interval, Deadline};
                false -> rate_not_set
            end;
        [] -> rate_not_set
    catch
        error:badarg -> rate_not_set
    end.

configure(Scope, Limit, Interval) ->
    [{Scope, _, _, Deadline, Generation, Owner} = Old] = ets:lookup(?STATE, Scope),
    New = {Scope, Limit + 1, Interval, Deadline, Generation, Owner},
    case ets:select_replace(?STATE, [{Old, [], [{const, New}]}]) of
        1 -> ok;
        0 -> configure(Scope, Limit, Interval)
    end.

%% Timers only advance an expired epoch; stale timers cannot clear new usage.
reset(Scope, _Now) ->
    _ = current(Scope),
    cleanup(Scope),
    ok.

update(Scope, Key) ->
    guarded(fun() -> update(Scope, Key, 3) end).

update(_Scope, _Key, 0) -> rate_not_set;
update(Scope, Key, Retries) ->
    case current(Scope) of
        {Scope, _, _, _, Generation, _} ->
            CounterKey = {Scope, Generation, Key},
            Count = ets:update_counter(?COUNTERS, CounterKey, {2, 1}, {CounterKey, 0}),
            case ets:lookup(?STATE, Scope) of
                [{Scope, Limit, _, Deadline, Generation, _}] -> {Count, Limit, Deadline};
                _ -> update(Scope, Key, Retries - 1)
            end;
        rate_not_set -> rate_not_set
    end.

lookup(Scope, Key) ->
    guarded(fun() ->
        case current(Scope) of
            {Scope, Limit, _, Deadline, Generation, _} ->
                Count = case ets:lookup(?COUNTERS, {Scope, Generation, Key}) of
                    [{_, N}] -> N;
                    [] -> 0
                end,
                {Count, Limit, Deadline};
            rate_not_set -> rate_not_set
        end
    end).

guarded(Fun) ->
    try Fun() catch error:badarg -> rate_not_set end.

current(Scope) ->
    case ets:lookup(?STATE, Scope) of
        [Old = {Scope, Limit, Interval, Deadline, _, Owner}] ->
            Now = throttle_time:now(),
            case {is_process_alive(Owner), Deadline > Now} of
                {false, _} -> rate_not_set;
                {true, true} -> Old;
                {true, false} ->
                    %% Advance from the previous boundary, avoiding timer drift.
                    Next = Deadline + ((Now - Deadline) div Interval + 1) * Interval,
                    New = {Scope, Limit, Interval, Next, erlang:unique_integer([monotonic, positive]), Owner},
                    case ets:select_replace(?STATE, [{Old, [], [{const, New}]}]) of
                        1 -> New;
                        0 -> current(Scope)
                    end
            end;
        [] -> rate_not_set
    end.

cleanup(Scope) ->
    case ets:lookup(?STATE, Scope) of
        [{Scope, _, _, _, Generation, _}] ->
            _ = ets:select_delete(?COUNTERS, [
                {{{Scope, '$1', '_'}, '_'}, [{'<', '$1', Generation}], [true]}
            ]),
            ok;
        [] -> ok
    end.
