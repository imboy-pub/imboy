-module(imboy_dependency_guard).
-moduledoc "Bounded dependency admission and fuse integration; business code runs in its caller.".
-behaviour(gen_server).

-export([start_link/0, validate_config/0, run/2, run/3, remaining_ms/1, status/1]).
-export([transport_failure/1, postgres_failure/1]).
-export([init/1, handle_call/3, handle_cast/2, handle_info/2, terminate/2]).

-define(TABLE, imboy_dependency_guard).
-define(INCARNATION, {?MODULE, incarnation}).
-define(DEADLINE, {?MODULE, deadline}).
-define(ADMISSION_TIMEOUT, 1000).

start_link() ->
    gen_server:start_link({local, ?MODULE}, ?MODULE, [], []).

%% false is the explicit compatibility switch. A malformed enabled policy is
%% never interpreted as disabled. There is no per-request fuse installation.
validate_config() ->
    _ = policies(),
    ok.

run(Name, Fun) ->
    run(Name, Fun, fun transport_failure/1).

-spec run(term(), fun((integer() | infinity) -> Result), fun((term()) -> boolean())) ->
    Result | {error, {atom(), term()}}
when
    Result :: term().
run(Name, Fun, Classifier) when is_function(Fun, 1), is_function(Classifier, 1) ->
    case application:get_env(imboy, dependency_guards, false) of
        false ->
            Fun(infinity);
        _ ->
            case policy(Name) of
                {ok, Config} -> run_guarded(Name, Config, Fun, Classifier);
                error -> rejected(Name, dependency_unavailable)
            end
    end.

run_guarded(Name, #{timeout_ms := Timeout}, Fun, Classifier) ->
    Deadline = deadline(Timeout),
    Ref = make_ref(),
    case acquire(Name, Ref, Deadline) of
        ok ->
            Previous = get(?DEADLINE),
            put(?DEADLINE, Deadline),
            Start = erlang:monotonic_time(millisecond),
            try
                Result = Fun(Deadline),
                finish(Ref, Name, classify(Classifier, Result), Start),
                Result
            catch
                Class:Reason:Stack ->
                    finish(Ref, Name, classify(Classifier, {exception, Class, Reason}), Start),
                    erlang:raise(Class, Reason, Stack)
            after
                restore_deadline(Previous)
            end;
        {error, Reason} ->
            rejected(Name, Reason)
    end.

%% Completion cannot overwrite an already completed business result. The
%% owner receives finish before a later acquire from this same caller; melts
%% and releases are serialized there, never around the business function.
finish(Ref, Name, Failed, Start) ->
    gen_server:cast(?MODULE, {finish, Ref, Failed}),
    emit(
        completed,
        Name,
        #{duration_ms => erlang:monotonic_time(millisecond) - Start},
        #{failed => Failed}
    ).

classify(Classifier, Result) ->
    try Classifier(Result) of
        true -> true;
        _ -> false
    catch
        _:_ -> false
    end.

acquire(Name, Ref, Deadline) ->
    case remaining_ms(Deadline) of
        0 ->
            {error, dependency_timeout};
        Remaining ->
            try
                gen_server:call(
                    ?MODULE,
                    {acquire, Name, self(), Ref, Deadline},
                    min(?ADMISSION_TIMEOUT, Remaining)
                )
            catch
                exit:_ ->
                    %% A late queued acquire is either expired or followed by
                    %% this cancellation. It must not retain an orphan permit.
                    gen_server:cast(?MODULE, {cancel, Ref}),
                    {error, dependency_unavailable}
            end
    end.

rejected(Name, Reason) ->
    emit(rejected, Name, #{count => 1}, #{reason => Reason}),
    {error, {Reason, Name}}.

deadline(Timeout) ->
    Local = erlang:monotonic_time(millisecond) + Timeout,
    case get(?DEADLINE) of
        Existing when is_integer(Existing) -> min(Existing, Local);
        _ -> Local
    end.

restore_deadline(undefined) -> erase(?DEADLINE);
restore_deadline(Previous) -> put(?DEADLINE, Previous).

remaining_ms(infinity) ->
    infinity;
remaining_ms(Deadline) when is_integer(Deadline) ->
    max(0, Deadline - erlang:monotonic_time(millisecond)).

policy(Name) ->
    try ets:lookup(?TABLE, Name) of
        [{Name, Config}] -> {ok, Config};
        [] -> error
    catch
        error:badarg -> error
    end.

status(Name) ->
    try
        gen_server:call(?MODULE, {status, Name}, ?ADMISSION_TIMEOUT)
    catch
        exit:_ -> {error, dependency_unavailable}
    end.

init([]) ->
    Config = policies(),
    _ = ets:new(?TABLE, [named_table, protected, set, {read_concurrency, true}]),
    true = ets:insert(?TABLE, maps:to_list(Config)),
    Hold =
        case persistent_term:get(?INCARNATION, undefined) of
            undefined -> 0;
            _ -> max_option(timeout_ms, Config)
        end,
    persistent_term:put(?INCARNATION, self()),
    {FusePid, FuseMonitor} = install_fuses(Config),
    {ok, #{
        config => Config,
        leases => #{},
        monitors => #{},
        counts => #{},
        hold_until => erlang:monotonic_time(millisecond) + Hold,
        fuse_pid => FusePid,
        fuse_monitor => FuseMonitor,
        fuse_ready => true
    }}.

handle_call({acquire, Name, Caller, Ref, Deadline}, _From, State) ->
    case admission(Name, Deadline, State) of
        ok ->
            Monitor = erlang:monitor(process, Caller),
            Leases = maps:get(leases, State),
            Monitors = maps:get(monitors, State),
            Counts = maps:get(counts, State),
            N = maps:get(Name, Counts, 0),
            {reply, ok, State#{
                leases := Leases#{Ref => {Name, Monitor}},
                monitors := Monitors#{Monitor => Ref},
                counts := Counts#{Name => N + 1}
            }};
        Error ->
            {reply, Error, State}
    end;
handle_call({status, Name}, _From, #{config := Config, counts := Counts} = State) ->
    Reply =
        case maps:find(Name, Config) of
            {ok, Policy} ->
                #{
                    state => circuit_state(Name, Policy, State),
                    in_flight => maps:get(Name, Counts, 0),
                    max_in_flight => maps:get(max_in_flight, Policy),
                    recovering => remaining_ms(maps:get(hold_until, State)) > 0
                };
            error ->
                {error, dependency_unavailable}
        end,
    {reply, Reply, State};
handle_call(_Request, _From, State) ->
    {reply, {error, bad_request}, State}.

handle_cast({finish, Ref, Failed}, State) ->
    case maps:find(Ref, maps:get(leases, State)) of
        {ok, {Name, _}} ->
            maybe_melt(Name, Failed, State),
            {noreply, release(Ref, State)};
        error ->
            {noreply, State}
    end;
handle_cast({cancel, Ref}, State) ->
    {noreply, release(Ref, State)};
handle_cast(_Message, State) ->
    {noreply, State}.

handle_info(
    {'DOWN', Monitor, process, _Pid, _Reason},
    #{fuse_monitor := Monitor, config := Config} = State
) ->
    Hold = max_option(reset_ms, Config),
    _ = erlang:send_after(max(1, Hold), self(), recover_fuses),
    {noreply, State#{
        fuse_ready := false,
        fuse_pid := undefined,
        fuse_monitor := undefined
    }};
handle_info({'DOWN', Monitor, process, _Pid, _Reason}, State) ->
    case maps:find(Monitor, maps:get(monitors, State)) of
        {ok, Ref} -> {noreply, release(Ref, State)};
        error -> {noreply, State}
    end;
handle_info(recover_fuses, #{config := Config} = State) ->
    try install_fuses(Config) of
        {Pid, Monitor} ->
            {noreply, State#{fuse_pid := Pid, fuse_monitor := Monitor, fuse_ready := true}}
    catch
        _:_ ->
            _ = erlang:send_after(100, self(), recover_fuses),
            {noreply, State}
    end;
handle_info(_Message, State) ->
    {noreply, State}.

terminate(_Reason, _State) -> ok.

admission(Name, Deadline, #{config := Config, counts := Counts, hold_until := Hold} = State) ->
    case {remaining_ms(Deadline), remaining_ms(Hold), maps:find(Name, Config)} of
        {0, _, _} ->
            {error, dependency_timeout};
        {_, Remaining, _} when Remaining > 0 -> {error, dependency_unavailable};
        {_, _, error} ->
            {error, dependency_unavailable};
        {_, _, {ok, Policy}} ->
            case circuit_state(Name, Policy, State) of
                ok ->
                    case maps:get(Name, Counts, 0) < maps:get(max_in_flight, Policy) of
                        true -> ok;
                        false -> {error, dependency_overloaded}
                    end;
                blown ->
                    {error, circuit_open};
                unavailable ->
                    {error, dependency_unavailable}
            end
    end.

circuit_state(_Name, #{circuit := false}, _State) ->
    ok;
circuit_state(_Name, _Policy, #{fuse_ready := false}) ->
    unavailable;
circuit_state(_Name, Policy, _State) ->
    try fuse:ask(maps:get(fuse_name, Policy), async_dirty) of
        ok -> ok;
        blown -> blown;
        _ -> unavailable
    catch
        _:_ -> unavailable
    end.

release(Ref, #{leases := Leases, monitors := Monitors, counts := Counts} = State) ->
    case maps:take(Ref, Leases) of
        {{Name, Monitor}, Rest} ->
            _ = erlang:demonitor(Monitor, [flush]),
            State#{
                leases := Rest,
                monitors := maps:remove(Monitor, Monitors),
                counts := Counts#{Name => maps:get(Name, Counts) - 1}
            };
        error ->
            State
    end.

maybe_melt(Name, true, #{config := Config, fuse_ready := true}) ->
    Policy = maps:get(Name, Config),
    case maps:get(circuit, Policy) of
        true ->
            try
                fuse:melt(maps:get(fuse_name, Policy))
            catch
                _:_ -> ok
            end;
        false ->
            ok
    end;
maybe_melt(_Name, _Failed, _State) ->
    ok.

install_fuses(Config) ->
    Circuits = [{Name, P} || {Name, #{circuit := true} = P} <- maps:to_list(Config)],
    case Circuits of
        [] ->
            {undefined, undefined};
        _ ->
            Pid = whereis(fuse_server),
            true = is_pid(Pid),
            lists:foreach(
                fun({_Name, P}) ->
                    FuseName = maps:get(fuse_name, P),
                    case fuse:ask(FuseName, async_dirty) of
                        {error, not_found} ->
                            ok = fuse:install(
                                FuseName,
                                {
                                    {standard, maps:get(failure_limit, P) - 1,
                                        maps:get(window_ms, P)},
                                    {reset, maps:get(reset_ms, P)}
                                }
                            );
                        _ ->
                            ok
                    end
                end,
                Circuits
            ),
            {Pid, erlang:monitor(process, Pid)}
    end.

%% fuse_server requires atom names. At most 64 validated policy names are
%% materialized at boot; request-supplied names never reach this function.
%% LLM names are base64-encoded to keep custom provider IDs unique and safe.
fuse_name(Name) when is_atom(Name) ->
    binary_to_atom(
        <<"imboy_dependency_", (atom_to_binary(Name, utf8))/binary>>,
        utf8
    );
fuse_name({llm, Name}) when is_binary(Name) ->
    Encoded = base64:encode(Name, #{mode => urlsafe}),
    binary_to_atom(<<"imboy_dependency_llm_", Encoded/binary>>, utf8).

policies() ->
    case application:get_env(imboy, dependency_guards, false) of
        false ->
            #{};
        Config when is_map(Config), map_size(Config) > 0, map_size(Config) =< 64 ->
            Expanded = expand_llm(Config),
            case map_size(Expanded) =< 64 of
                true -> validate_policies(Expanded);
                false -> error({invalid_config, dependency_guards})
            end;
        _ ->
            error({invalid_config, dependency_guards})
    end.

validate_policies(Expanded) ->
    Policies = maps:map(fun validate_policy/2, Expanded),
    FuseNames = [maps:get(fuse_name, Policy) || Policy <- maps:values(Policies)],
    case length(FuseNames) =:= length(lists:usort(FuseNames)) of
        true -> Policies;
        false -> error({invalid_config, dependency_fuse_name_collision})
    end.

%% Provider identifiers are read only from the finite, operator-controlled
%% boot config. Request data never creates atoms or fuse instances.
expand_llm(Config) ->
    case maps:take(llm, Config) of
        error ->
            Config;
        {Template, Rest} ->
            Providers = application:get_env(imboy, llm_providers, []),
            true = is_list(Providers) orelse error({invalid_config, llm_providers}),
            Names = [<<"qianfan">> | [maps:get(name, P) || P <- Providers]],
            Generated = maps:from_list([{{llm, Name}, Template} || Name <- Names]),
            maps:merge(Generated, Rest)
    end.

validate_policy(Name, Policy) when is_map(Policy) ->
    true = valid_name(Name) orelse error({invalid_dependency_name, Name}),
    Allowed = [timeout_ms, max_in_flight, failure_limit, window_ms, reset_ms, circuit],
    [] = maps:keys(Policy) -- Allowed,
    Defaults = #{
        timeout_ms => 15000,
        max_in_flight => 80,
        failure_limit => 5,
        window_ms => 10000,
        reset_ms => 30000,
        circuit => true
    },
    P = maps:merge(Defaults, Policy),
    lists:foreach(
        fun({K, Max}) ->
            V = maps:get(K, P),
            case is_integer(V) andalso V > 0 andalso V =< Max of
                true -> ok;
                false -> error({invalid_dependency_option, Name, K})
            end
        end,
        [
            {timeout_ms, 600000},
            {max_in_flight, 100000},
            {failure_limit, 100000},
            {window_ms, 3600000},
            {reset_ms, 3600000}
        ]
    ),
    case maps:get(circuit, P) of
        B when is_boolean(B) -> P#{fuse_name => fuse_name(Name)};
        _ -> error({invalid_dependency_option, Name, circuit})
    end;
validate_policy(Name, _Policy) ->
    error({invalid_dependency_policy, Name}).

valid_name(Name) when is_atom(Name) ->
    byte_size(atom_to_binary(Name, utf8)) =< 220;
valid_name({llm, Name}) when is_binary(Name), byte_size(Name) > 0, byte_size(Name) =< 128 ->
    true;
valid_name(_) ->
    false.

max_option(Key, Config) ->
    lists:max([0 | [maps:get(Key, P) || P <- maps:values(Config)]]).

%% Deliberately narrow: a business {error, invalid_input} is not evidence of a
%% failed transport. HTTP adapters classify status codes with run/3.
transport_failure({error, Reason}) -> transport_reason(Reason);
transport_failure({exception, exit, Reason}) -> transport_reason(Reason);
transport_failure(_) -> false.

transport_reason(timeout) -> true;
transport_reason(closed) -> true;
transport_reason(econnrefused) -> true;
transport_reason(econnreset) -> true;
transport_reason(enetunreach) -> true;
transport_reason(ehostunreach) -> true;
transport_reason(nxdomain) -> true;
transport_reason(noproc) -> true;
transport_reason({dependency_timeout, _}) -> true;
transport_reason({shutdown, Reason}) -> transport_reason(Reason);
transport_reason({Reason, _}) -> transport_reason(Reason);
transport_reason(_) -> false.

postgres_failure({error, Reason}) -> postgres_reason(Reason);
postgres_failure({exception, exit, Reason}) -> transport_reason(Reason);
postgres_failure(_) -> false.

postgres_reason(no_connection) ->
    false;
postgres_reason(dead_connection) ->
    true;
postgres_reason({dependency_timeout, pgsql}) ->
    true;
postgres_reason({commit_not_confirmed, Reason}) ->
    postgres_reason(Reason);
postgres_reason({commit_not_confirmed, _, Reason}) ->
    postgres_reason(Reason);
postgres_reason({begin_not_confirmed, Reason}) ->
    postgres_reason(Reason);
postgres_reason({rollback_not_confirmed, _, Reason}) ->
    postgres_reason(Reason);
postgres_reason({db_exception, exit, Reason}) ->
    transport_reason(Reason);
postgres_reason({exit, Reason}) ->
    transport_reason(Reason);
postgres_reason({exit, Reason, _Stack}) ->
    transport_reason(Reason);
postgres_reason({unexpected_response, Reason}) ->
    postgres_reason(Reason);
postgres_reason({error, Reason}) ->
    postgres_reason(Reason);
postgres_reason(Reason) ->
    case elib_pg_error:sqlstate(Reason) of
        <<"08", _/binary>> -> true;
        <<"57P01">> -> true;
        <<"57P02">> -> true;
        <<"57P03">> -> true;
        <<"57014">> -> true;
        _ -> transport_reason(Reason)
    end.

emit(Event, Name, Measurements, Metadata) ->
    try
        telemetry:execute([imboy, dependency, Event], Measurements, Metadata#{dependency => Name})
    catch
        _:_ -> ok
    end.
