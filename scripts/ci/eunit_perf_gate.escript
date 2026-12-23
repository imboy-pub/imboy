#!/usr/bin/env escript
%%! -noshell
%% 性能回归门禁：把计时监听器 profile（IMBOY_EUNIT_PROFILE_OUT / root-times.json）
%% 交给 imboy_quality_timing:gate/2。模型 = 普通根按 LPT 分到 W 个 worker + 独占根
%% 串行；对照入仓棘轮 test/quality/eunit_perf_budget.json（target_ms = 600000）。
%%
%%   eunit_perf_gate.escript [--budget PATH] [--workers N] [--accept] PROFILE
%%
%% 退出码：0 通过；1 超出棘轮（或 --accept 试图上调）；2 用法/输入错误。
%% --accept 把当前实测写成新棘轮：只准下调，上调须在评审中改文件。
%% 它不是验收门：没有计时的根只计数报告，不产生通过结论。
-mode(compile).

%% 正式工程目标：全量 eunit 600 秒。
-define(TARGET_MS, 600000).

main(Args) ->
    try
        run(Args)
    catch
        Class:Reason:Stack ->
            io:format(standard_error, "eunit_perf_gate error ~tp:~tp~n~tp~n", [Class, Reason, Stack]),
            halt(2)
    end.

run(Args) ->
    {Opts, [Profile]} = parse(Args, #{}, []),
    %% os:getcwd/0 is a NIF that is not loaded this early in a boot.
    {ok, Repo} = file:get_cwd(),
    [true = code:add_patha(filename:join([Repo, P])) || P <- ["ebin", ".erlang.mk/quality-test-ebin"]],
    #{ordinary := Ordinary, excluded := Excluded} = imboy_quality_full:inventory(Repo),
    Roots = Ordinary ++ Excluded,
    Est = imboy_quality_timing:load(filename:absname(Profile), Roots),
    Path = maps:get(budget, Opts, filename:join([Repo, "test/quality/eunit_perf_budget.json"])),
    Budget =
        case load_budget(Path) of
            {missing, Missing} ->
                %% First ratchet: --accept creates it under the formal target.
                case maps:is_key(accept, Opts) of
                    true -> #{
                        target_ms => ?TARGET_MS,
                        ceiling_ms => infinity,
                        ordinary_ms => 0,
                        exclusive_ms => 0
                    };
                    false -> erlang:error({budget_missing, Missing})
                end;
            Loaded -> Loaded
        end,
    Workers = maps:get(workers, Opts, 4),
    true = Workers > 0,
    GateOpts = #{workers => Workers},
    Unmeasured = length([R || R <- Roots, not maps:is_key(R, Est)]),
    case maps:is_key(accept, Opts) of
        true ->
            case imboy_quality_timing:accept(Est, GateOpts, Budget) of
                {ok, New} ->
                    ok = file:write_file(Path, encode(New)),
                    io:format("accepted ceiling_ms=~p -> ~ts~n", [maps:get(ceiling_ms, Budget), Path]),
                    describe(gate(Est, GateOpts, New), Unmeasured);
                {error, Reason} ->
                    io:format(standard_error, "refused ~tp: the ratchet only goes down~n", [Reason]),
                    describe(gate(Est, GateOpts, Budget), Unmeasured),
                    halt(1)
            end;
        false ->
            describe(gate(Est, GateOpts, Budget), Unmeasured)
    end.

gate(Est, GateOpts, Budget) ->
    imboy_quality_timing:gate(Est, GateOpts#{budget => Budget}).

describe(#{verdict := Verdict} = Gate, Unmeasured) ->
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
        ok -> halt(0);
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
    #{
        target_ms => Target,
        ceiling_ms => Ceiling,
        ordinary_ms => maps:get(<<"ordinary_ms">>, Document, 0),
        exclusive_ms => maps:get(<<"exclusive_ms">>, Document, 0)
    }.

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
