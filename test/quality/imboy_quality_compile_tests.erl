-module(imboy_quality_compile_tests).
-include_lib("eunit/include/eunit.hrl").

framework_test_helpers_are_compiled_test() ->
    Dir = filename:join(imboy_eunit_tmp:root(), "imboy-quality-test-macro-" ++ os:getpid()),
    ok = file:make_dir(Dir),
    Src = filename:join(Dir, "quality_macro_fixture.erl"),
    Beam = filename:join(Dir, "quality_macro_fixture.beam"),
    try
        ok = file:write_file(
            Src,
            <<
                "-module(quality_macro_fixture).\n"
                "-ifdef(TEST).\n-export([test_helper/0]).\n"
                "test_helper() -> ok.\n-endif.\n"
            >>
        ),
        ?assertEqual(0, imboy_quality_compile:erlc(Src, Dir)),
        {ok, {quality_macro_fixture, [{exports, Exports}]}} = beam_lib:chunks(Beam, [exports]),
        ?assert(lists:member({test_helper, 0}, Exports))
    after
        file:delete(Beam),
        file:delete(Src),
        file:del_dir(Dir)
    end.

batch_compilation_preserves_test_and_failure_test() ->
    Dir = filename:join(imboy_eunit_tmp:root(), "quality batch " ++ os:getpid()),
    ok = file:make_dir(Dir),
    Names = ["batch_first", "batch_last"],
    Sources = [filename:join(Dir, N ++ ".erl") || N <- Names],
    Beams = [filename:join(Dir, N ++ ".beam") || N <- Names],
    try
        [
            ok = file:write_file(S, [
                "-module(",
                N,
                ").\n-ifdef(TEST).\n",
                "-export([marker/0]).\nmarker() -> ok.\n-endif.\n"
            ])
         || {N, S} <- lists:zip(Names, Sources)
        ],
        ?assertEqual(0, imboy_quality_compile:erlc_batch(Sources, Dir)),
        [
            begin
                {ok, {_, [{exports, Exports}]}} = beam_lib:chunks(B, [exports]),
                ?assert(lists:member({marker, 0}, Exports))
            end
         || B <- Beams
        ],
        ok = file:write_file(lists:last(Sources), <<"-module(batch_last). invalid syntax.">>),
        ?assertNotEqual(0, imboy_quality_compile:erlc_batch(Sources, Dir))
    after
        [file:delete(P) || P <- Sources ++ Beams],
        file:del_dir(Dir)
    end.

restored_timestamp_is_not_a_cache_hit_test() ->
    Dir = filename:join(imboy_eunit_tmp:root(), "imboy-quality-compile-" ++ os:getpid()),
    ok = file:make_dir(Dir),
    Src = filename:join(Dir, "source.erl"),
    Beam = filename:join(Dir, "cached.beam"),
    try
        ok = file:write_file(Src, <<"source">>),
        ok = file:write_file(Beam, <<"old beam">>),
        ok = file:change_time(Src, {{2000, 1, 1}, {0, 0, 0}}),
        ?assert(imboy_quality_compile:needs_compile(Src, Beam)),
        ?assertException(
            error,
            {missing_source, _},
            imboy_quality_compile:needs_compile(filename:join(Dir, "missing.erl"), Beam)
        )
    after
        file:delete(Src),
        file:delete(Beam),
        file:del_dir(Dir)
    end.
