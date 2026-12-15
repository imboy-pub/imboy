-module(group_member_eligibility_logic_tests).

-include_lib("eunit/include/eunit.hrl").

project_keeps_request_order_and_distinct_users_test() ->
    Result = group_member_eligibility_logic:project([9, 2, 5, 2, 7], #{
        eligible => [2, 5, 9],
        will_join_workspace => [2],
        already_group_member => [5],
        rejected => [{7, member_removed_not_revivable}]
    }),
    ?assertEqual([9, 2, 5, 7], [maps:get(<<"user_id">>, Row) || Row <- Result]),
    ?assertMatch(
        [
            #{<<"eligible">> := true, <<"will_join_workspace">> := false},
            #{<<"eligible">> := true, <<"will_join_workspace">> := true},
            #{<<"eligible">> := false, <<"already_group_member">> := true},
            #{<<"eligible">> := false, <<"reason">> := <<"member_removed_not_revivable">>}
        ],
        Result
    ).

project_does_not_grant_missing_or_rejected_users_test() ->
    Result = group_member_eligibility_logic:project([7, 8], #{
        eligible => [7, 9],
        will_join_workspace => [7, 9],
        already_group_member => [],
        rejected => [{7, member_guest_denied}]
    }),
    ?assertMatch(
        [
            #{
                <<"user_id">> := 7,
                <<"eligible">> := false,
                <<"will_join_workspace">> := false,
                <<"reason">> := <<"member_guest_denied">>
            },
            #{<<"user_id">> := 8, <<"eligible">> := false, <<"will_join_workspace">> := false}
        ],
        Result
    ).

structured_rejection_stays_unselectable_test() ->
    Result = group_member_eligibility_logic:project([7], #{
        organization_id => 123,
        eligible => [7],
        will_join_workspace => [7],
        already_group_member => [],
        rejected => [{7, {storage_unavailable, fixture_detail}}]
    }),
    ?assertMatch(
        [
            #{
                <<"eligible">> := false,
                <<"will_join_workspace">> := false,
                <<"reason">> := <<"eligibility_unavailable">>
            }
        ],
        Result
    ).
