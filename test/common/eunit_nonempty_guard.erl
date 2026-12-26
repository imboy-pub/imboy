-module(eunit_nonempty_guard).
-moduledoc """
EUnit report listener used for explicit `t=` selections.

EUnit returns `ok` when a selected module contains zero tests. This listener
fails closed on that empty successful result so zero-test selections can never
be counted as passing.
""".

-behaviour(eunit_listener).
-export([start/1, init/1, handle_begin/3, handle_end/3, handle_cancel/3, terminate/2]).

start(Options) ->
    eunit_listener:start(?MODULE, Options).

init(Options) ->
    receive
        {start, _Reference} -> Options
    end.

handle_begin(_Type, _Data, State) ->
    State.

handle_end(_Type, _Data, State) ->
    State.

handle_cancel(_Type, _Data, State) ->
    State.

terminate({ok, Data}, _State) ->
    Pass = proplists:get_value(pass, Data, 0),
    Fail = proplists:get_value(fail, Data, 0),
    Skip = proplists:get_value(skip, Data, 0),
    Cancel = proplists:get_value(cancel, Data, 0),
    case Pass + Fail + Skip + Cancel of
        0 ->
            io:format(standard_error, "EUNIT_EMPTY_SELECTION: There were no tests to run.~n", []),
            erlang:halt(2);
        _ ->
            ok
    end;
terminate({error, _Reason}, _State) ->
    ok.
