-module(enterprise_announcement_targets_input_tests).

-include_lib("eunit/include/eunit.hrl").

parse_replacement_has_sorted_exact_targets_and_accepts_empty_set_test() ->
    Group = #{<<"type">> => <<"group">>, <<"id">> => <<"9007199254740995">>},
    Organization = #{<<"type">> => <<"organization">>, <<"id">> => 9007199254740994},
    ?assertEqual(
        {ok, 3, [{group, 9007199254740995}, {organization, 9007199254740994}]},
        enterprise_announcement_targets_input:parse(9007199254740994, body([Organization, Group]))
    ),
    ?assertEqual({ok, 3, []}, enterprise_announcement_targets_input:parse(42, body([]))).

parse_rejects_invalid_complete_replacement_test() ->
    Group = #{<<"type">> => <<"group">>, <<"id">> => <<"17">>},
    lists:foreach(
        fun(Body) ->
            ?assertEqual(
                {error, invalid_request}, enterprise_announcement_targets_input:parse(42, Body)
            )
        end,
        [
            body([Group, Group#{<<"id">> => 17}]),
            body([Group, #{<<"type">> => <<"organization">>, <<"id">> => 43}]),
            body([Group#{<<"id">> => <<"9223372036854775808">>}]),
            body([Group#{<<"id">> => 0}]),
            body([Group#{<<"available">> => true}]),
            (body([Group]))#{<<"expected_version">> => 0},
            (body([Group]))#{<<"organization_id">> => 43},
            body(lists:duplicate(201, Group))
        ]
    ).

body(Targets) ->
    #{<<"expected_version">> => 3, <<"targets">> => Targets}.
