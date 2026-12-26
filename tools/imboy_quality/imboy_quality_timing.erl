%% Scheduling hints only. Never deserialize events, intern names, select tests or
%% use timing data as evidence of execution. JSON is portable across fresh runs.
-module(imboy_quality_timing).
-behaviour(eunit_listener).
-include_lib("kernel/include/file.hrl").
-export([
    load/2,
    save/2,
    unscoped_estimates/1,
    audio_window/0,
    lpt/2,
    gate/2,
    accept/3,
    start/1,
    init/1,
    handle_begin/3,
    handle_end/3,
    handle_cancel/3,
    terminate/2
]).

-define(AUDIO_ROOT, talk_record_client_audio_http_pg_tests).
%% 车道噪声容忍：同一代码在两次全量之间的正常抖动。
-define(NOISE, 1.10).

load(Path, Roots) ->
    try
        absolute = filename:pathtype(Path),
        {ok, #file_info{type = regular, size = Size}} = file:read_link_info(Path),
        true = Size =< 4194304,
        {ok, Bin} = file:read_file(Path),
        #{<<"schema">> := 1, <<"root_ms">> := Times} = Profile = json:decode(Bin),
        Window = maps:get(<<"audio_window">>, Profile, undefined),
        true = lists:member(Window, [undefined, <<"original">>, <<"short_20s">>]),
        true = lists:all(fun valid_ms/1, maps:values(Times)),
        %% A root whose own run failed or was cancelled has no timing worth a ratchet,
        %% whatever the VM around it concluded; files written before non_ok existed
        %% carry every root.
        NonOk = maps:get(<<"non_ok">>, Profile, #{}),
        true =
            is_map(NonOk) andalso
                lists:all(
                    fun(K) -> lists:member(maps:get(K, NonOk), [<<"failed">>, <<"cancelled">>]) end,
                    maps:keys(NonOk)
                ),
        Est = maps:from_list([
            {M, max(500, Ms)}
         || M <- Roots,
            {ok, Ms} <- [maps:find(atom_to_binary(M), Times)],
            not maps:is_key(atom_to_binary(M), NonOk)
        ]),
        true = map_size(Est) > 0,
        scope_estimates(Est, Window)
    catch
        %% An unknown IMBOY_EUNIT_AUDIO_WINDOW is the run's fault, not the profile's.
        error:invalid_audio_window -> error(invalid_audio_window);
        error:_ -> error({invalid_timing_profile, Path})
    end.

%% Pre-scope profiles and legacy worker streams may contain an hour-long
%% natural expiry. They remain usable for the original window, not the short
%% one. Unrelated roots remain reusable across both window choices.
unscoped_estimates(Est) -> scope_estimates(Est, undefined).

scope_estimates(Est, From) ->
    case {audio_window(), From} of
        {Same, Same} -> Est;
        {<<"original">>, undefined} -> Est;
        _ -> maps:remove(?AUDIO_ROOT, Est)
    end.

audio_window() ->
    case imboy_quality_full:audio_window(os:getenv("IMBOY_EUNIT_AUDIO_WINDOW")) of
        original -> <<"original">>;
        {short, 20} -> <<"short_20s">>
    end.

valid_ms(Ms) -> is_integer(Ms) andalso Ms >= 0 andalso Ms =< 86400000.

%% ---- 600s 性能回归门禁 ----
%% 普通根按 LPT 建模 W 个 worker，独占根串行相加；模型值与入仓棘轮比较。
%% 棘轮只准下调（accept/3），600s 目标单独报告——未达标时如实给出差距。

lpt(Times, Workers) ->
    lists:foldl(
        fun(Ms, Loads) ->
            [Min | Rest] = lists:sort(Loads),
            lists:sort([Min + Ms | Rest])
        end,
        lists:duplicate(Workers, 0),
        lists:reverse(lists:sort(Times))
    ).

model(Est, Workers) ->
    Excluded = imboy_quality_full:excluded(),
    {Ordinary, Exclusive} = lists:partition(
        fun({Root, _}) -> not lists:member(Root, Excluded) end, maps:to_list(Est)
    ),
    {
        lists:max([0 | lpt([Ms || {_, Ms} <- Ordinary], Workers)]),
        lists:sum([Ms || {_, Ms} <- Exclusive])
    }.

gate(Est, #{workers := Workers, budget := Budget}) ->
    {OrdinaryMs, ExclusiveMs} = model(Est, Workers),
    Total = OrdinaryMs + ExclusiveMs,
    #{ceiling_ms := Ceiling, target_ms := Target} = Budget,
    Limit = round(Ceiling * ?NOISE),
    #{
        verdict =>
            case Total > Limit of
                true -> {fail, [{over_ceiling, Total, Limit}]};
                false -> ok
            end,
        ordinary_ms => OrdinaryMs,
        exclusive_ms => ExclusiveMs,
        total_ms => Total,
        target_ms => Target,
        limit_ms => Limit,
        target_gap_ms => Target - Total
    }.

accept(Est, #{workers := Workers}, Budget) ->
    {OrdinaryMs, ExclusiveMs} = model(Est, Workers),
    Ceiling = maps:get(ceiling_ms, Budget),
    case OrdinaryMs + ExclusiveMs of
        Total when Total =< Ceiling ->
            {ok, Budget#{
                ceiling_ms := Total, ordinary_ms := OrdinaryMs, exclusive_ms := ExclusiveMs
            }};
        Total ->
            {error, {ratchet_would_increase, Total, Ceiling}}
    end.

save(Path, PerRoot) ->
    Times = maps:from_list([
        {atom_to_binary(M), Ms}
     || {M, #{exit := ok, wall_ms := Ms}} <- maps:to_list(PerRoot),
        is_atom(M),
        valid_ms(Ms)
    ]),
    write(Path, Times, 0, #{}).

%% non_ok names every root whose own run failed or was cancelled: its milliseconds
%% are not a measurement, and load/2 leaves such a root out.
write(Path, Times, Unknown, NonOk) ->
    file:write_file(
        Path,
        json:encode(#{
            schema => 1,
            root_ms => Times,
            audio_window => audio_window(),
            unattributed => Unknown,
            non_ok => NonOk
        }),
        [exclusive]
    ).

%% OTP can collapse a single-test module into a leaf. Count either shape once,
%% never double-count nested companion modules, or guess anonymous fixture roots.
start(Options) ->
    Path = proplists:get_value(path, Options, os:getenv("IMBOY_EUNIT_PROFILE_OUT")),
    absolute = filename:pathtype(Path),
    eunit_listener:start(?MODULE, [{path, Path}]).

%% {path, times, unattributed, pending, non_ok}: pending maps a top-level group
%% index to the outcome of a failed or cancelled case seen inside it.
init(Options) ->
    receive
        {start, _Ref} -> {proplists:get_value(path, Options), #{}, 0, #{}, #{}}
    end.

handle_begin(_, _, State) -> State.
%% A group's own end carries no status, so a failing or cancelled case marks the
%% top-level group it sits in; the module that closes that index is not a pass.
%% A cancelled top-level group never ends at all (a setup that raises cancels its
%% whole module): its name is known from the cancel event or not at all.
handle_cancel(_, [{id, [Index]} | _] = Data, {Path, Times, Unknown, Pending, NonOk}) ->
    case module_name(proplists:get_value(desc, Data)) of
        {ok, Name} -> {Path, Times, Unknown, Pending, flag(Name, <<"cancelled">>, NonOk)};
        error -> {Path, Times, Unknown, Pending#{Index => <<"cancelled">>}, NonOk}
    end;
handle_cancel(_, [{id, [Index | _]} | _], {Path, Times, Unknown, Pending, NonOk}) ->
    {Path, Times, Unknown, Pending#{Index => <<"cancelled">>}, NonOk};
handle_cancel(_, _, State) ->
    State.

handle_end(
    test, [{id, [Index | _]}, {status, {error, _}} | _], {Path, Times, Unknown, Pending, NonOk}
) ->
    {Path, Times, Unknown, Pending#{Index => <<"failed">>}, NonOk};
handle_end(_, [{id, [Index]} | _] = Data, {Path, Times, Unknown, Pending, NonOk}) ->
    {Outcome, Pending1} =
        case maps:take(Index, Pending) of
            {Seen, Left} -> {Seen, Left};
            error -> {undefined, Pending}
        end,
    Ms = proplists:get_value(time, Data),
    case {module_name(proplists:get_value(desc, Data)), valid_ms(Ms)} of
        {{ok, Name}, true} when Outcome =:= undefined ->
            {Path, maps:update_with(Name, fun(Prev) -> max(Prev, Ms) end, Ms, Times), Unknown,
                Pending1, NonOk};
        {{ok, Name}, _} ->
            {Path, Times, Unknown + 1, Pending1, flag(Name, Outcome, NonOk)};
        _ ->
            {Path, Times, Unknown + 1, Pending1, NonOk}
    end;
handle_end(_, _, State) ->
    State.

module_name(<<"module '", Tail/binary>>) ->
    case binary:split(Tail, <<"'">>) of
        [Name, <<>>] when byte_size(Name) > 0 -> {ok, Name};
        _ -> error
    end;
module_name(_) ->
    error.

flag(_Name, undefined, NonOk) -> NonOk;
flag(Name, Outcome, NonOk) -> NonOk#{Name => Outcome}.

terminate({ok, _}, {Path, Times, Unknown, _, NonOk}) ->
    case write(Path, Times, Unknown, NonOk) of
        ok ->
            io:format(standard_error, "EUNIT_TIMING modules=~p unattributed=~p non_ok=~p~n", [
                map_size(Times), Unknown, map_size(NonOk)
            ]);
        {error, Reason} ->
            io:format(standard_error, "EUNIT_TIMING write failed: ~p~n", [Reason])
    end;
terminate({error, _}, _) ->
    ok.
