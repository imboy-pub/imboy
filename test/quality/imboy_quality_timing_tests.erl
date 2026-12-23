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
