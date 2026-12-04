%% Based on lambdaclass/throttle 0.3.0 (MIT); see ../README.md.
-module(throttle_sup).
-behaviour(supervisor).
-export([start_link/0, init/1]).

start_link() ->
    supervisor:start_link({local, ?MODULE}, ?MODULE, []).

init([]) ->
    %% The IMBoy fork only supports node-local ETS. Mnesia cannot provide the
    %% same monotonic-window and lifecycle contract and must not silently run.
    case application:get_env(throttle, driver, throttle_ets) of
        throttle_ets ->
            ok = throttle_ets:setup(),
            {ok, {#{strategy => one_for_one, intensity => 5, period => 1}, []}};
        Driver ->
            {stop, {unsupported_throttle_driver, Driver}}
    end.
