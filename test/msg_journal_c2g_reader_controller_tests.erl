-module(msg_journal_c2g_reader_controller_tests).
-include_lib("eunit/include/eunit.hrl").
-import(msg_journal_c2g_reader_controller, [plan/5]).

cohort_initial_and_rollover_test() ->
    Old = binary:copy(<<"a">>, 64),
    New = binary:copy(<<"b">>, 64),
    Next = binary:copy(<<"c">>, 64),
    D = crypto:hash(sha256, <<"receipt">>),
    Legacy = #{floor => legacy, backend_fingerprints => [Old, New], observed_backend => [Old, New]},
    B = #{fingerprint => New, digest => D, admission => legacy},
    ?assertMatch({ok, 1, [New], [Old], <<_:256>>}, plan(legacy_first, Legacy, B, {Old, D}, D)),
    ?assertEqual({error, invalid_reader_transition}, plan(legacy_first, Legacy, B, {New, D}, D)),
    ?assertEqual(
        {error, invalid_reader_transition},
        plan(legacy_first, Legacy#{observed_backend := [New]}, B, {Old, D}, D)
    ),
    ?assertEqual(
        {error, invalid_reader_transition},
        plan(legacy_first, Legacy#{observed_backend := [Old, New, Next]}, B, {Old, D}, D)
    ),
    ?assertEqual({error, invalid_reader_transition}, plan(legacy_first, Legacy, B, legacy, D)),
    ?assertMatch(
        {ok, 1, [New], [], <<_:256>>},
        plan(
            legacy_first,
            Legacy#{backend_fingerprints := [New], observed_backend := [New]},
            B,
            legacy,
            D
        )
    ),
    ?assertEqual(
        {error, invalid_reader_transition},
        plan(legacy_first, Legacy#{backend_fingerprints := [Old, New, Next]}, B, {Old, D}, D)
    ),
    Active = #{
        floor => #{epoch => 1, cohort => [New], retired => [Old]},
        backend_fingerprints => [Old, New, Next],
        observed_backend => [Old, New, Next]
    },
    N = #{fingerprint => Next, digest => D, admission => {inactive, 1}},
    ?assertMatch({ok, 2, [New, Next], [], <<_:256>>}, plan(compatible_add, Active, N, {New, D}, D)),
    ?assertEqual(
        {error, invalid_reader_transition},
        plan(compatible_add, Active, N#{fingerprint := Old}, {New, D}, D)
    ),
    ?assertEqual(
        {error, invalid_reader_transition},
        plan(compatible_add, Active, N#{admission := {inactive, 2}}, {New, D}, D)
    ),
    Both = Active#{floor := #{epoch => 2, cohort => [New, Next], retired => [Old]}},
    ?assertMatch(
        {ok, 3, [Next], [New], <<_:256>>},
        plan(compatible_retire, Both, N#{admission := {active, 2}}, {New, D}, D)
    ),
    ?assertEqual(
        {error, invalid_reader_transition},
        plan(compatible_retire, Both, N#{admission := {inactive, 2}}, {New, D}, D)
    ).
