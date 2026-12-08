%% Based on lambdaclass/throttle 0.3.0 (MIT); see ../README.md.
-module(throttle).
-behaviour(gen_server).

-export([setup/3, configure/3, configuration/1, check/2, peek/2, validate_rates/1]).
-export([start_link/3, init/1, handle_call/3, handle_cast/2, handle_info/2]).
-export_type([scope/0, rate_limit/0]).

-type scope() :: atom().
-type rate_limit() :: pos_integer().

%% Lifecycle calls are serialized by the supervisor and the scope worker.
%% Repeating setup never resets a window or changes an existing policy.
setup(Scope, Limit, Period) ->
    start_scope(Scope, Limit, Period, ensure).

%% Explicit control-plane update. Existing usage and window end are retained.
configure(Scope, Limit, Period) ->
    case valid_rate(Scope, Limit, Period) of
        {ok, Interval} ->
            try lists:keyfind({throttle, Scope}, 1, supervisor:which_children(throttle_sup)) of
                {_, Pid, worker, _} when is_pid(Pid) ->
                    gen_server:call(Pid, {configure, Limit, Interval});
                _ -> {error, not_found}
            catch
                exit:_ -> {error, unavailable}
            end;
        Error -> Error
    end.

configuration(Scope) ->
    throttle_ets:configuration(Scope).

start_scope(Scope, Limit, Period, Mode) ->
    case valid_rate(Scope, Limit, Period) of
        {ok, Interval} ->
            Spec = #{id => {throttle, Scope},
                     start => {?MODULE, start_link, [Scope, Limit, Interval]},
                     restart => permanent, shutdown => 5000, type => worker,
                     modules => [?MODULE]},
            try supervisor:start_child(throttle_sup, Spec) of
                {ok, _Pid} -> ok;
                {error, {already_started, Pid}} ->
                    gen_server:call(Pid, {Mode, Limit, Interval});
                {error, Reason} -> {error, Reason}
            catch
                exit:_ -> {error, unavailable}
            end;
        Error -> Error
    end.

validate_rates(Rates) when is_list(Rates) ->
    validate_rates(Rates, #{});
validate_rates(_) ->
    {error, invalid_rates}.

validate_rates([], _Seen) -> ok;
%% Dedup key is {Scope, Period}: the same scope on DIFFERENT windows is the
%% legitimate layered-limit form (e.g. refresh-token 11/minute + 5/second in
%% sys.dev.config). Only the same scope on the SAME window is a duplicate.
validate_rates([{Scope, Limit, Period} | Rest], Seen) ->
    Key = {Scope, Period},
    case {maps:is_key(Key, Seen), valid_rate(Scope, Limit, Period)} of
        {true, _} -> {error, {duplicate_scope, Scope}};
        {false, {ok, _}} -> validate_rates(Rest, Seen#{Key => true});
        {false, Error} -> Error
    end;
validate_rates(_, _) ->
    {error, invalid_rates}.

valid_rate(Scope, Limit, Period) when is_atom(Scope), is_integer(Limit), Limit > 0 ->
    try throttle_time:interval(Period) of
        Interval when is_integer(Interval), Interval > 0 -> {ok, Interval};
        _ -> {error, {invalid_rate, Scope}}
    catch
        _:_ -> {error, {invalid_rate, Scope}}
    end;
valid_rate(Scope, _, _) ->
    {error, {invalid_rate, Scope}}.

check(Scope, Key) ->
    count_result(throttle_driver:update(Scope, Key)).

peek(Scope, Key) ->
    count_result(throttle_driver:lookup(Scope, Key)).

start_link(Scope, Limit, Interval) ->
    gen_server:start_link(?MODULE, {Scope, Limit, Interval}, []).

init({Scope, Limit, Interval}) ->
    %% Tables belong to throttle_sup, so a scope worker restart retains usage.
    ok = throttle_ets:initialize(Scope, Limit, Interval, throttle_time:now()),
    {ok, schedule(#{scope => Scope})}.

handle_call({ensure, Limit, Interval}, _From, #{scope := Scope} = State) ->
    Reply = case configuration(Scope) of
        {ok, Limit, Interval, _} -> ok;
        {ok, _, _, _} -> {error, {configuration_mismatch, Scope}};
        _ -> {error, unavailable}
    end,
    {reply, Reply, State};
handle_call({configure, Limit, Interval}, _From, #{scope := Scope} = State) ->
    ok = throttle_ets:configure(Scope, Limit, Interval),
    %% The old deadline remains valid, including when the interval changes.
    {reply, ok, State};
handle_call(_Request, _From, State) ->
    {reply, {error, bad_request}, State}.

handle_cast(_Message, State) ->
    {noreply, State}.

handle_info({timeout, Ref, reset_counters}, #{timer := Ref, scope := Scope} = State) ->
    ok = throttle_ets:reset(Scope, throttle_time:now()),
    {noreply, schedule(State)};
handle_info(_StaleOrUnknown, State) ->
    {noreply, State}.

schedule(#{scope := Scope} = State) ->
    {ok, _, _, Deadline} = configuration(Scope),
    Ref = erlang:start_timer(max(1, throttle_time:left_til(Deadline)), self(), reset_counters),
    State#{timer => Ref}.

count_result({Count, Limit, NextReset}) when Count >= Limit ->
    {limit_exceeded, 0, throttle_time:left_til(NextReset)};
count_result({Count, Limit, NextReset}) ->
    {ok, max(0, Limit - Count - 1), throttle_time:left_til(NextReset)};
count_result(rate_not_set) ->
    rate_not_set.
