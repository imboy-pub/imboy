%% Discover obligations from EUnit definitions without invoking test bodies.
%% Fixture instantiators need independently reviewed replacement definitions:
%% no setup, test, cleanup, or previous run events provide the expected leaves.
-module(imboy_quality_expected).
-export([discover/3, generate/3]).

%% The caller supplies the same root specs (including wrappers) as acceptance.
%% Each entry is {EUnitTests, ReviewedFixtureDefinitionsByGroupPath}.
generate(#{context := Context, roots := Roots}, Definitions, Destination) ->
    try
        Defined = lists:sort(maps:keys(Definitions)),
        case {ordsets:subtract(Roots, Defined), ordsets:subtract(Defined, Roots)} of
            {[], []} -> ok;
            {Missing, Extra} -> throw({root_definition_mismatch, Missing, Extra})
        end,
        {Zero, Leaves} = lists:foldl(
            fun(Root, {Empty, Acc}) ->
                {Spec, Fixtures} = maps:get(Root, Definitions),
                case discover(Root, Spec, Fixtures) of
                    {ok, []} -> {[Root | Empty], Acc};
                    {ok, Found} -> {Empty, Found ++ Acc};
                    {error, Reason} -> throw(Reason)
                end
            end,
            {[], []},
            Roots
        ),
        EmptyRoots = lists:sort(Zero),
        Manifest = #{
            schema => 1,
            kind => expected,
            context => Context,
            roots => ordsets:subtract(Roots, EmptyRoots),
            leaves => lists:sort(Leaves)
        },
        ok = imboy_quality_leaf_identity:validate_expected(Manifest),
        Expected = #{
            schema => backend_expected_v1,
            roots => Roots,
            zero_leaf_roots => EmptyRoots,
            leaf_manifest => Manifest
        },
        Bytes = unicode:characters_to_binary(io_lib:format("~tp.~n", [Expected])),
        file:write_file(Destination, Bytes, [exclusive])
    catch
        throw:Problem -> {error, Problem};
        Class:Problem -> {error, {expected_generation_failed, Class, Problem}}
    end.

discover(Root, Spec, Fixtures) ->
    try
        {Leaves, Remaining} = walk(Root, Spec, [], [], Fixtures),
        case map_size(Remaining) of
            0 -> {ok, lists:reverse(Leaves)};
            _ -> {error, {unused_fixture_definitions, Root, lists:sort(maps:keys(Remaining))}}
        end
    catch
        throw:Reason -> {error, Reason};
        Class:Reason -> {error, {definition_discovery_failed, Root, Class, Reason}}
    end.

walk(Root, Spec, Parent, Leaves, Fixtures) ->
    next(Root, eunit_data:iter_init(Spec, Parent, [{timeout, infinity}]), Leaves, Fixtures).

next(Root, Iter, Leaves, Fixtures) ->
    case eunit_data:iter_next(Iter) of
        none ->
            {Leaves, Fixtures};
        {Item, Rest} ->
            Path = eunit_data:iter_id(Rest),
            {NextLeaves, NextFixtures} = visit(Root, Path, Item, Leaves, Fixtures),
            next(Root, Rest, NextLeaves, NextFixtures)
    end.

%% Tuple layouts are from OTP 29 eunit_internal.hrl. Unknown layouts fail closed.
visit(Root, Path, {test, _Body, Desc, _Timeout, Source, Line}, Leaves, Fixtures) ->
    Leaf = #{
        root => Root,
        id => imboy_quality_leaf_identity:global_id(Root, Path),
        path => Path,
        metadata => #{source => Source, line => Line, desc => Desc}
    },
    {[Leaf | Leaves], Fixtures};
visit(Root, Path, {group, _, _, _, _, _, {remote, _}, _}, _Leaves, _Fixtures) ->
    throw({remote_definition_requires_review, Root, Path});
visit(Root, Path, {group, _, _, _, _, undefined, _, Spec}, Leaves, Fixtures) ->
    walk(Root, Spec, Path, Leaves, Fixtures);
visit(Root, Path, {group, _, _, _, _, {context, _, _, Process}, _, _}, Leaves, Fixtures) ->
    case maps:take(Path, Fixtures) of
        {ReviewedSpec, Rest} ->
            Spec =
                case Process of
                    local -> ReviewedSpec;
                    spawn -> {spawn, ReviewedSpec};
                    {spawn, _} -> throw({remote_definition_requires_review, Root, Path})
                end,
            walk(Root, Spec, Path, Leaves, Rest);
        error ->
            throw({fixture_definition_required, Root, Path})
    end.
