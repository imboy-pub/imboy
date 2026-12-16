-module(group_member_eligibility_handler_tests).

-include_lib("eunit/include/eunit.hrl").

parse_exact_ids_test() ->
    Request = #{
        <<"workspace_id">> => <<"9007199254740993">>,
        <<"group_id">> => 11,
        <<"user_ids">> => [<<"9007199254740994">>, 7, <<"7">>]
    },
    ?assertEqual(
        {ok, 9007199254740993, 11, [9007199254740994, 7]},
        group_member_eligibility_handler:parse_request(Request)
    ),
    ?assertEqual(
        {ok, 9007199254740993, undefined, [9007199254740994, 7]},
        group_member_eligibility_handler:parse_request(maps:remove(<<"group_id">>, Request))
    ).

reject_entire_malformed_batch_test() ->
    Valid = #{<<"workspace_id">> => 12, <<"user_ids">> => [5]},
    Invalid = [
        Valid#{<<"workspace_id">> => 0},
        Valid#{<<"group_id">> => null},
        Valid#{<<"user_ids">> => []},
        Valid#{<<"user_ids">> => [5, <<"invalid">>]},
        Valid#{<<"user_ids">> => [5, <<"9223372036854775808">>]},
        Valid#{<<"user_ids">> => lists:seq(1, 201)}
    ],
    [
        ?assertEqual(error, group_member_eligibility_handler:parse_request(Request))
     || Request <- Invalid
    ].
