-module(imboy_quality_expected_tests).
-include_lib("eunit/include/eunit.hrl").

discovers_generator_leaves_without_running_them_test() ->
    Generator = fun() ->
        [{"reviewed case", fun() -> error(body_must_not_run) end}]
    end,
    {ok, [#{path := Path, metadata := Metadata}]} =
        imboy_quality_expected:discover(sample, [{generator, Generator}], #{}),
    ?assertMatch([_ | _], Path),
    ?assertEqual(<<"reviewed case">>, maps:get(desc, Metadata)).

fixture_requires_reviewed_definition_without_running_setup_test() ->
    Spec = [{setup, fun() -> error(setup_must_not_run) end, fun(_) -> [] end}],
    ?assertEqual(
        {error, {fixture_definition_required, sample, [1]}},
        imboy_quality_expected:discover(sample, Spec, #{})
    ),
    ?assertMatch(
        {ok, [#{path := [1, 1, 1]}]},
        imboy_quality_expected:discover(sample, Spec, #{
            [1] => fun() -> error(body_must_not_run) end
        })
    ).

unused_fixture_definition_is_rejected_test() ->
    ?assertEqual(
        {error, {unused_fixture_definitions, sample, [[42]]}},
        imboy_quality_expected:discover(sample, [], #{[42] => []})
    ).

spawn_fixture_paths_match_eunit_listener_test() ->
    Body = fun() -> ok end,
    Spec = [{setup, fun() -> fixture end, fun(fixture) -> Body end}],
    {ok, [#{path := Path, metadata := Metadata}]} =
        imboy_quality_expected:discover(sample, Spec, #{[1] => Body}),
    ok = eunit:test(Spec, [{report, {imboy_quality_listener, [{collector, self()}]}}]),
    receive
        {leaf_metadata, Path, Metadata} -> ok
    after 1000 -> error(expected_leaf_identity_not_reported)
    end.

partial_definition_cannot_write_manifest_test() ->
    ?assertEqual(
        {error, {root_definition_mismatch, [missing], []}},
        imboy_quality_expected:generate(
            #{context => #{}, roots => [covered, missing]}, #{covered => {[], #{}}}, ""
        )
    ).
