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

%% Exercise the precise classifier in the standalone production escript, not
%% a duplicate policy implementation. Embedded mode can report the same load
%% error both for an absent old reader module and existing unloaded code.
legacy_cli_reader_module_absence_test() ->
    {ok, Source} = file:read_file("scripts/imboy_ctl"),
    {_, Body} = split_first_line(Source),
    {ok, Tokens, _} = erl_scan:string(unicode:characters_to_list(Body)),
    FormTokens = find_absence_form(Tokens),
    {ok, Form} = erl_parse:parse_form(FormTokens),
    Mod = imboy_ctl_reader_probe_test_fixture,
    Forms = [{attribute, 1, module, Mod}, {attribute, 1, export, [{reader_module_absent, 3}]}, Form],
    {ok, Mod, Beam} = compile:forms(Forms, [binary]),
    {module, Mod} = code:load_binary(Mod, "scripts/imboy_ctl", Beam),
    try
        Class = fun Mod:reader_module_absent/3,
        ?assert(Class({error, nofile}, non_existing, false)),
        ?assert(Class({error, embedded}, non_existing, false)),
        ?assertNot(Class({error, embedded}, "/release/ebin/msg_journal_c2g_schema_gate.beam", false)),
        ?assertNot(Class({error, nofile}, non_existing, {file, "/old/path"})),
        ?assertNot(Class({error, badfile}, non_existing, false)),
        ?assertNot(Class({error, embedded}, preloaded, false)),
        ?assertNot(Class({error, nofile}, non_existing, unknown))
    after
        code:delete(Mod),
        code:purge(Mod)
    end.

split_first_line(Source) ->
    [Header, Body] = binary:split(Source, <<"\n">>),
    {Header, Body}.

find_absence_form([{atom, _, reader_module_absent} | _] = Tokens) ->
    {Form, [{dot, _} = Dot | _]} = lists:splitwith(fun(T) -> element(1, T) =/= dot end, Tokens),
    case erl_parse:parse_form(Form ++ [Dot]) of
        {ok, {function, _, reader_module_absent, 3, _}} -> Form ++ [Dot];
        _ -> find_absence_form(tl(Tokens))
    end;
find_absence_form([_ | Rest]) -> find_absence_form(Rest).
