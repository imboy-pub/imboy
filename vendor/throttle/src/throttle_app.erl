%% Based on lambdaclass/throttle 0.3.0 (MIT); see ../README.md.
-module(throttle_app).
-behaviour(application).
-export([start/2, stop/1]).

start(_StartType, _StartArgs) ->
    case application:get_env(throttle, auto_setup, true) of
        false -> throttle_sup:start_link();
        true ->
            Rates = application:get_env(throttle, rates, []),
            case throttle:validate_rates(Rates) of
                ok ->
                    {ok, Pid} = throttle_sup:start_link(),
                    lists:foreach(fun({Scope, Limit, Period}) ->
                        ok = throttle:setup(Scope, Limit, Period)
                    end, Rates),
                    {ok, Pid};
                Error -> Error
            end
    end.

stop(_State) -> ok.
