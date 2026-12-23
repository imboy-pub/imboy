-module(imboy_quality_timing_tests).
-include_lib("eunit/include/eunit.hrl").

%% Real OTP events, not a second runner. The nested suite never boots imboy.
listener_test() ->
    with_path(fun(Path) ->
        Report = {report, {imboy_quality_timing, [{path, Path}]}},
        Tests = [
            {<<"module 'sample'">>, [
                fun() -> timer:sleep(15) end,
                {<<"module 'sample_tests'">>, fun() -> ok end}
            ]},
            {<<"module 'single'">>, fun() -> ok end},
            fun() -> ok end
        ],
        ?assertEqual(ok, eunit:test(Tests, [no_tty, Report])),
        {ok, Bytes} = file:read_file(Path),
        #{<<"root_ms">> := Times, <<"unattributed">> := 1} = json:decode(Bytes),
        ?assertEqual([<<"sample">>, <<"single">>], lists:sort(maps:keys(Times))),
        ?assert(maps:get(<<"sample">>, Times) >= 10),
        ?assertEqual(
            #{sample => 500, single => 500},
            imboy_quality_timing:load(Path, [sample, single, extra])
        )
    end).

%% EUnit calls terminate({ok, Counts}) after a failed or a cancelled run just the
%% same: the file must then say which roots did not pass, and the gate must not
%% time them -- a root that fails fast must not lower the ratchet.
listener_marks_failed_and_cancelled_roots_test() ->
    with_path(fun(Path) ->
        Report = {report, {imboy_quality_timing, [{path, Path}]}},
        Tests = [
            {<<"module 'passing'">>, [fun() -> ok end]},
            {<<"module 'failing'">>, [fun() -> error(case_failed) end, fun() -> ok end]},
            {<<"module 'cancelled'">>, [
                {setup, fun() -> error(setup_failed) end, fun(_) -> ok end, [fun() -> ok end]}
            ]}
        ],
        ?assertEqual(error, eunit:test(Tests, [no_tty, Report])),
        {ok, Bytes} = file:read_file(Path),
        #{<<"non_ok">> := NonOk} = json:decode(Bytes),
        ?assertEqual(#{<<"failing">> => <<"failed">>, <<"cancelled">> => <<"cancelled">>}, NonOk),
        ?assertEqual(
            #{passing => 500}, imboy_quality_timing:load(Path, [passing, failing, cancelled])
        )
    end).

profile_roundtrip_test() ->
    with_path(fun(Path) ->
        Results = #{
            ordinary => #{exit => ok, wall_ms => 850},
            fast => #{exit => ok, wall_ms => 0},
            missing => #{exit => timeout_or_cancelled},
            broken => #{exit => test_failed, wall_ms => 150},
            {worker_info, 0} => #{wall_ms => 990}
        },
        ok = imboy_quality_timing:save(Path, Results),
        ?assertEqual(
            #{ordinary => 850, fast => 500},
            imboy_quality_timing:load(Path, [ordinary, fast, missing, broken])
        ),
        ?assertEqual(#{fast => 500}, imboy_quality_timing:load(Path, [fast])),
        ?assertEqual({error, eexist}, imboy_quality_timing:save(Path, #{})),
        ?assertEqual(#{ordinary => 850}, imboy_quality_timing:load(Path, [ordinary]))
    end).

invalid_profile_test() ->
    with_path(fun(Path) ->
        ?assertError({invalid_timing_profile, _}, imboy_quality_timing:load(Path, [a])),
        [
            begin
                ok = file:write_file(Path, Bytes),
                ?assertError({invalid_timing_profile, _}, imboy_quality_timing:load(Path, [a]))
            end
         || Bytes <- [
                <<"not json">>,
                <<"{}">>,
                json:encode(#{schema => 1, root_ms => #{a => -1}}),
                json:encode(#{schema => 1, root_ms => #{a => 1.5}}),
                json:encode(#{schema => 1, root_ms => #{a => 800}, audio_window => <<"unknown">>}),
                json:encode(#{schema => 1, root_ms => #{not_in_scope => 800}})
            ]
        ]
    end).

audio_legacy_profile_only_applies_to_original_window_test() ->
    with_path(fun(Path) ->
        Audio = talk_record_client_audio_http_pg_tests,
        ok = file:write_file(
            Path,
            json:encode(#{
                schema => 1, root_ms => #{Audio => 3596000, ordinary => 640}
            })
        ),
        with_audio_window("short", fun() ->
            ?assertEqual(#{ordinary => 640}, imboy_quality_timing:load(Path, [Audio, ordinary])),
            ?assertEqual(#{}, imboy_quality_timing:load(Path, [Audio])),
            ?assertEqual(
                #{ordinary => 640},
                imboy_quality_timing:unscoped_estimates(#{Audio => 3596000, ordinary => 640})
            )
        end),
        with_audio_window("original", fun() ->
            ?assertEqual(
                #{Audio => 3596000, ordinary => 640},
                imboy_quality_timing:load(Path, [Audio, ordinary])
            )
        end)
    end).

audio_profile_scope_is_written_and_compared_test() ->
    with_path(fun(Path) ->
        Audio = talk_record_client_audio_http_pg_tests,
        Results = #{
            Audio => #{exit => ok, wall_ms => 32100},
            ordinary => #{exit => ok, wall_ms => 925}
        },
        with_audio_window("short", fun() ->
            ok = imboy_quality_timing:save(Path, Results),
            {ok, Bytes} = file:read_file(Path),
            ?assertMatch(#{<<"audio_window">> := <<"short_20s">>}, json:decode(Bytes)),
            ?assertEqual(
                #{Audio => 32100, ordinary => 925},
                imboy_quality_timing:load(Path, [Audio, ordinary])
            )
        end),
        with_audio_window("original", fun() ->
            ?assertEqual(#{ordinary => 925}, imboy_quality_timing:load(Path, [Audio, ordinary]))
        end)
    end).

%% ---- 600s 性能回归门禁 ----

budget(Ceiling) -> budget(600000, Ceiling, Ceiling - 100, 100).
budget(Target, Ceiling, Ordinary, Exclusive) ->
    #{
        target_ms => Target,
        ceiling_ms => Ceiling,
        ordinary_ms => Ordinary,
        exclusive_ms => Exclusive
    }.

lpt_balances_the_longest_roots_first_test() ->
    %% 100+40+30 | 90+60: every sum is preserved and the slowest lane is minimal.
    ?assertEqual([150, 170], imboy_quality_timing:lpt([30, 100, 60, 90, 40], 2)),
    ?assertEqual(120, lists:max(imboy_quality_timing:lpt([30, 100, 60, 90, 40], 3))),
    ?assertEqual([0, 0, 0], imboy_quality_timing:lpt([], 3)).

gate_models_ordinary_workers_and_the_serial_exclusive_lane_test() ->
    %% elib_tsid is in imboy_quality_full:excluded/0, so it never joins the LPT lanes.
    Est = #{a => 300, b => 300, c => 300, d => 300, elib_tsid => 100},
    Gate = imboy_quality_timing:gate(Est, #{workers => 2, budget => budget(1000, 800, 600, 100)}),
    ?assertEqual(
        #{
            verdict => ok,
            ordinary_ms => 600,
            exclusive_ms => 100,
            total_ms => 700,
            target_ms => 1000,
            limit_ms => 880,
            target_gap_ms => 300
        },
        Gate
    ),
    %% Above the target is still fine while the committed ratchet allows it.
    Above = imboy_quality_timing:gate(Est, #{workers => 2, budget => budget(600, 800, 0, 0)}),
    ?assertEqual(ok, maps:get(verdict, Above)),
    ?assertEqual(-100, maps:get(target_gap_ms, Above)),
    ?assertEqual(
        300,
        maps:get(
            ordinary_ms,
            imboy_quality_timing:gate(Est, #{workers => 4, budget => budget(800)})
        )
    ).

gate_fails_only_when_the_measurement_exceeds_the_ratchet_test() ->
    Est = #{a => 400, b => 400, elib_tsid => 100},
    %% One worker stacks both ordinary roots: 800 + 100 > 500 x 1.10.
    ?assertEqual(
        {fail, [{over_ceiling, 900, 550}]},
        maps:get(verdict, imboy_quality_timing:gate(Est, #{workers => 1, budget => budget(500)}))
    ),
    ?assertEqual(
        ok,
        maps:get(verdict, imboy_quality_timing:gate(Est, #{workers => 2, budget => budget(900)}))
    ),
    %% An unknown root is ordinary, and no estimate at all is an honest zero.
    ?assertEqual(
        0,
        maps:get(total_ms, imboy_quality_timing:gate(#{}, #{workers => 4, budget => budget(10)}))
    ).

accept_only_lowers_the_ratchet_test() ->
    Opts = #{workers => 2},
    Est = #{a => 300, b => 300, elib_tsid => 100},
    {ok, New} = imboy_quality_timing:accept(Est, Opts, budget(600000, 2000, 1500, 500)),
    %% Two workers share the two ordinary roots: 300 + 100.
    ?assertEqual(budget(600000, 400, 300, 100), New),
    {ok, New} = imboy_quality_timing:accept(Est, Opts, New),
    ?assertEqual(
        {error, {ratchet_would_increase, 500, 400}},
        imboy_quality_timing:accept(#{a => 400, b => 400, elib_tsid => 100}, Opts, New)
    ).

with_audio_window(Window, Fun) ->
    Key = "IMBOY_EUNIT_AUDIO_WINDOW",
    Previous = os:getenv(Key),
    true = os:putenv(Key, Window),
    try
        Fun()
    after
        case Previous of
            false -> os:unsetenv(Key);
            _ -> os:putenv(Key, Previous)
        end
    end.

with_path(Fun) ->
    Path = imboy_eunit_tmp:json_path("quality-times"),
    try
        Fun(Path)
    after
        file:delete(Path)
    end.
