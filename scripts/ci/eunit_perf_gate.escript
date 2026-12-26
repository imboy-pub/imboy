#!/usr/bin/env escript
%%! -noshell
%% 性能回归门禁：把计时监听器 profile（IMBOY_EUNIT_PROFILE_OUT / root-times.json）
%% 交给 imboy_quality_timing:gate/2。模型 = 普通根按 LPT 分到 W 个 worker + 独占根
%% 串行；对照入仓棘轮 test/quality/eunit_perf_budget.json（target_ms = 600000）。
%%
%%   eunit_perf_gate.escript [--budget PATH] [--workers N] [--accept] PROFILE
%%
%% 退出码：0 通过；1 超出棘轮，或 --accept 被拒（试图上调、未计时的根变多）；
%% 2 用法/输入错误，含 profile 的 audio 窗口或 worker 数与棘轮封存的不一致。
%% --accept 把当前实测写成新棘轮：只准下调，上调须在评审中改文件。棘轮同时封存
%% 验收时的 audio 窗口、worker 数与未计时根数：前两者不同的 profile 不是同一个
%% 模型，不可比；未计时根变多说明这份 profile 量得更少，不得用来拉低棘轮。
%% 它不是验收门：没有计时的根只计数报告，不产生通过结论。
-mode(compile).

%% 正式工程目标：全量 eunit 600 秒。
-define(TARGET_MS, 600000).

main(Args) ->
    try
        run(Args)
    catch
        error:{budget_context_mismatch, Key, {budget, Sealed}, {run, Run}} ->
            %% One line, so a log can be grepped for it.
            io:format(
                standard_error,
                "eunit_perf_gate error budget_context_mismatch ~ts: sealed with ~ts, this run has ~ts~n",
                [Key, printed(Sealed), printed(Run)]
            ),
            halt(2);
        Class:Reason:Stack ->
            io:format(standard_error, "eunit_perf_gate error ~tp:~tp~n~tp~n", [Class, Reason, Stack]),
            halt(2)
    end.

printed(Term) -> lists:flatten(io_lib:format("~p", [Term])).

run(Args) ->
    {Opts, [Profile]} = parse(Args, #{}, []),
    %% os:getcwd/0 is a NIF that is not loaded this early in a boot.
    {ok, Repo} = file:get_cwd(),
    [
        true = code:add_patha(filename:join([Repo, P]))
     || P <- ["ebin", ".erlang.mk/quality-test-ebin"]
    ],
    #{ordinary := Ordinary, excluded := Excluded} = imboy_quality_full:inventory(Repo),
    Roots = Ordinary ++ Excluded,
    Est = imboy_quality_timing:load(filename:absname(Profile), Roots),
    Path = maps:get(budget, Opts, filename:join([Repo, "test/quality/eunit_perf_budget.json"])),
    Budget =
        case load_budget(Path) of
            {missing, Missing} ->
                %% First ratchet: --accept creates it under the formal target.
                case maps:is_key(accept, Opts) of
                    true ->
                        #{
                            target_ms => ?TARGET_MS,
                            ceiling_ms => infinity,
                            ordinary_ms => 0,
                            exclusive_ms => 0
                        };
                    false ->
                        erlang:error({budget_missing, Missing})
                end;
            Loaded ->
                Loaded
        end,
    Workers = maps:get(workers, Opts, 4),
    true = Workers > 0,
    Unmeasured = length([R || R <- Roots, not maps:is_key(R, Est)]),
    %% What a ratchet was measured with is part of the ratchet.
    Context = #{
        workers => Workers,
        audio_window => imboy_quality_timing:audio_window(),
        unmeasured => Unmeasured
    },
    ok = check_context(Budget, Context),
    GateOpts = #{workers => Workers},
    case maps:is_key(accept, Opts) of
        true -> accept(Est, GateOpts, Budget, Context, Path, Unmeasured);
        false -> describe(gate(Est, GateOpts, Budget), Unmeasured, 0)
    end.

%% A ratchet sealed with another audio window or worker count describes another
%% model; say so instead of comparing. Files sealed before the context was
%% recorded carry neither key and compare as they always did.
check_context(Budget, Context) ->
    [
        begin
            Run = maps:get(Key, Context),
            case maps:find(Key, Budget) of
                {ok, Run} ->
                    ok;
                {ok, Value} ->
                    erlang:error({budget_context_mismatch, Key, {budget, Value}, {run, Run}});
                error ->
                    ok
            end
        end
     || Key <- [audio_window, workers]
    ],
    ok.

accept(Est, GateOpts, Budget, Context, Path, Unmeasured) ->
    Verdict =
        case lost_coverage(Budget, Unmeasured) of
            ok -> imboy_quality_timing:accept(Est, GateOpts, Budget);
            {error, Lost} -> {error, Lost}
        end,
    case Verdict of
        {ok, New} ->
            Sealed = maps:merge(New, Context),
            ok = file:write_file(Path, encode(Sealed)),
            io:format("accepted ceiling_ms=~p -> ~ts~n", [maps:get(ceiling_ms, Budget), Path]),
            describe(gate(Est, GateOpts, Sealed), Unmeasured, 0);
        {error, Reason} ->
            io:format(standard_error, "refused ~tp: the ratchet only goes down~n", [Reason]),
            describe(gate(Est, GateOpts, Budget), Unmeasured, 1)
    end.

%% Fewer timed roots than the ratchet was sealed with is a smaller measurement,
%% not a faster suite.
lost_coverage(#{unmeasured := Known}, Unmeasured) when Unmeasured > Known ->
    {error, {unmeasured_grew, Unmeasured, Known}};
lost_coverage(_, _) ->
    ok.

gate(Est, GateOpts, Budget) ->
    imboy_quality_timing:gate(Est, GateOpts#{budget => Budget}).

%% Refused is the exit code of a run the model itself calls a pass: a refused
%% --accept must not exit 0 on the strength of the noise allowance.
describe(#{verdict := Verdict} = Gate, Unmeasured, Refused) ->
    Sec = fun(Ms) -> io_lib:format("~.1fs", [Ms / 1000]) end,
    io:format(
        "EUNIT_PERF_GATE verdict=~tp ordinary=~ts exclusive=~ts total=~ts "
        "limit=~ts target=~ts gap=~ts unmeasured=~p~n",
        [
            Verdict,
            Sec(maps:get(ordinary_ms, Gate)),
            Sec(maps:get(exclusive_ms, Gate)),
            Sec(maps:get(total_ms, Gate)),
            Sec(maps:get(limit_ms, Gate)),
            Sec(maps:get(target_ms, Gate)),
            Sec(maps:get(target_gap_ms, Gate)),
            Unmeasured
        ]
    ),
    case Verdict of
        ok -> halt(Refused);
        {fail, _} -> halt(1)
    end.

parse([], Opts, [Profile]) ->
    {Opts, [Profile]};
parse(["--accept" | Rest], Opts, Positional) ->
    parse(Rest, Opts#{accept => true}, Positional);
parse(["--workers" | Rest], Opts, Positional) ->
    parse_opt(Rest, fun list_to_integer/1, workers, Opts, Positional);
parse(["--workers=" ++ Value | Rest], Opts, Positional) ->
    parse(Rest, Opts#{workers => list_to_integer(Value)}, Positional);
parse(["--budget" | Rest], Opts, Positional) ->
    parse_opt(Rest, fun(V) -> V end, budget, Opts, Positional);
parse(["--budget=" ++ Value | Rest], Opts, Positional) ->
    parse(Rest, Opts#{budget => Value}, Positional);
parse(["--" | Rest], Opts, Positional) ->
    parse(Rest, Opts, Positional);
parse(["-h" | _], _, _) ->
    usage();
parse(["--help" | _], _, _) ->
    usage();
parse(["-" ++ _ | _], _, _) ->
    usage();
parse([Profile], Opts, []) ->
    {Opts, [Profile]};
parse(_, _, _) ->
    usage().

parse_opt([Value | Rest], Convert, Key, Opts, Positional) ->
    parse(Rest, Opts#{Key => Convert(Value)}, Positional);
parse_opt([], _, _, _, _) ->
    usage().

load_budget(Path) ->
    case file:read_file(Path) of
        {error, enoent} -> {missing, Path};
        {ok, Bytes} -> decode_budget(Bytes)
    end.

decode_budget(Bytes) ->
    #{
        <<"schema">> := 1,
        <<"target_ms">> := Target,
        <<"ceiling_ms">> := Ceiling
    } = Document = json:decode(Bytes),
    true = is_integer(Target) andalso Target > 0,
    true = is_integer(Ceiling) andalso Ceiling >= 0,
    Window = maps:get(<<"audio_window">>, Document, undefined),
    Workers = maps:get(<<"workers">>, Document, undefined),
    Unmeasured = maps:get(<<"unmeasured">>, Document, undefined),
    true = lists:member(Window, [undefined, <<"original">>, <<"short_20s">>]),
    true = Workers =:= undefined orelse (is_integer(Workers) andalso Workers > 0),
    true = Unmeasured =:= undefined orelse (is_integer(Unmeasured) andalso Unmeasured >= 0),
    maps:filter(
        fun(_, V) -> V =/= undefined end,
        #{
            target_ms => Target,
            ceiling_ms => Ceiling,
            ordinary_ms => maps:get(<<"ordinary_ms">>, Document, 0),
            exclusive_ms => maps:get(<<"exclusive_ms">>, Document, 0),
            audio_window => Window,
            workers => Workers,
            unmeasured => Unmeasured
        }
    ).

encode(Budget) ->
    Document = maps:fold(
        fun(Key, Value, Acc) -> Acc#{atom_to_binary(Key) => Value} end,
        #{<<"schema">> => 1},
        Budget
    ),
    %% json:encode/1 returns an iolist.
    iolist_to_binary([json:encode(Document), $\n]).

usage() ->
    io:put_chars(
        standard_error,
        "usage: eunit_perf_gate.escript [--budget PATH] [--workers N] [--accept] PROFILE\n"
    ),
    halt(2).
