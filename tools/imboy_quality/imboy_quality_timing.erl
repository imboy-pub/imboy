%% Scheduling hints only. Never deserialize events, intern names, select tests or
%% use timing data as evidence of execution. JSON is portable across fresh runs.
-module(imboy_quality_timing).
-behaviour(eunit_listener).
-include_lib("kernel/include/file.hrl").
-export([
    load/2, save/2, start/1, init/1, handle_begin/3, handle_end/3, handle_cancel/3, terminate/2
]).

load(Path, Roots) ->
    try
        absolute = filename:pathtype(Path),
        {ok, #file_info{type = regular, size = Size}} = file:read_link_info(Path),
        true = Size =< 4194304,
        {ok, Bin} = file:read_file(Path),
        #{<<"schema">> := 1, <<"root_ms">> := Times} = json:decode(Bin),
        true = lists:all(fun valid_ms/1, maps:values(Times)),
        Est = maps:from_list([
            {M, max(500, Ms)}
         || M <- Roots,
            {ok, Ms} <- [maps:find(atom_to_binary(M), Times)]
        ]),
        true = map_size(Est) > 0,
        Est
    catch
        error:_ -> error({invalid_timing_profile, Path})
    end.

valid_ms(Ms) -> is_integer(Ms) andalso Ms >= 0 andalso Ms =< 86400000.

save(Path, PerRoot) ->
    Times = maps:from_list([
        {atom_to_binary(M), Ms}
     || {M, #{exit := ok, wall_ms := Ms}} <- maps:to_list(PerRoot),
        is_atom(M),
        valid_ms(Ms)
    ]),
    write(Path, Times, 0).

write(Path, Times, Unknown) ->
    file:write_file(
        Path,
        json:encode(#{
            schema => 1,
            root_ms => Times,
            unattributed => Unknown
        }),
        [exclusive]
    ).

%% OTP can collapse a single-test module into a leaf. Count either shape once,
%% never double-count nested companion modules, or guess anonymous fixture roots.
start(Options) ->
    Path = proplists:get_value(path, Options, os:getenv("IMBOY_EUNIT_PROFILE_OUT")),
    absolute = filename:pathtype(Path),
    eunit_listener:start(?MODULE, [{path, Path}]).

init(Options) ->
    receive
        {start, _Ref} -> {proplists:get_value(path, Options), #{}, 0}
    end.

handle_begin(_, _, State) -> State.
handle_cancel(_, _, State) -> State.

handle_end(_, [{id, [_]} | _] = Data, {Path, Times, Unknown}) ->
    Ms = proplists:get_value(time, Data),
    case {proplists:get_value(desc, Data), valid_ms(Ms)} of
        {<<"module '", Tail/binary>>, true} ->
            case binary:split(Tail, <<"'">>) of
                [Name, <<>>] when byte_size(Name) > 0 ->
                    {Path, maps:update_with(Name, fun(Prev) -> max(Prev, Ms) end, Ms, Times),
                        Unknown};
                _ ->
                    {Path, Times, Unknown + 1}
            end;
        _ ->
            {Path, Times, Unknown + 1}
    end;
handle_end(_, _, State) ->
    State.

terminate({ok, _}, {Path, Times, Unknown}) ->
    case write(Path, Times, Unknown) of
        ok ->
            io:format(standard_error, "EUNIT_TIMING modules=~p unattributed=~p~n", [
                map_size(Times), Unknown
            ]);
        {error, Reason} ->
            io:format(standard_error, "EUNIT_TIMING write failed: ~p~n", [Reason])
    end;
terminate({error, _}, _) ->
    ok.
