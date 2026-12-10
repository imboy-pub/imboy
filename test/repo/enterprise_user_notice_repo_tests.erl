-module(enterprise_user_notice_repo_tests).

-include_lib("eunit/include/eunit.hrl").

-export([isolated_pg_cases/5]).

invalid_confirmation_ids_test_() ->
    [
        ?_assertEqual({error, invalid_request}, enterprise_user_notice_logic:confirm_seen(101, Ids))
     || Ids <- [
            undefined,
            [],
            [123],
            [<<"0">>],
            [<<"01">>],
            [<<"-1">>],
            [<<"9223372036854775808">>],
            lists:duplicate(21, <<"1">>)
        ]
    ].

isolated_pg_cases(First, Second, Fixture, Owner, OtherOwner) ->
    {"durable owner-bound notice confirmation on two PostgreSQL connections",
        ?_test(
            assert_delivery(First, Second, Fixture, Owner, OtherOwner)
        )}.

assert_delivery(First, Second, Fixture, Owner, OtherOwner) ->
    {ok, Before} = enterprise_user_notice_repo:list_unseen_tx(First, Owner, 20),
    ok = enterprise_user_notice_repo:insert_tx(
        First, Owner, null, <<"enterprise_linked">>, <<"Fixture">>, <<"Fixture text">>, #{}
    ),
    {ok, Rows} = enterprise_user_notice_repo:list_unseen_tx(First, Owner, 20),
    [#{<<"id">> := Id}] = Rows -- Before,
    try
        ?assertEqual({ok, Rows}, enterprise_user_notice_repo:list_unseen_tx(Second, Owner, 20)),
        ?assertEqual(null, seen_at(First, Id)),
        ?assertEqual(ok, enterprise_user_notice_repo:confirm_seen_tx(Second, OtherOwner, [Id])),
        ?assertEqual(null, seen_at(First, Id)),
        ?assertEqual(ok, enterprise_user_notice_repo:confirm_seen_tx(First, Owner, [Id])),
        Confirmed = seen_at(Second, Id),
        ?assertNotEqual(null, Confirmed),
        ?assertEqual({ok, Before}, enterprise_user_notice_repo:list_unseen_tx(Second, Owner, 20)),
        ?assertEqual(ok, enterprise_user_notice_repo:confirm_seen_tx(Second, Owner, [Id, Id])),
        ?assertEqual(Confirmed, seen_at(First, Id))
    after
        {ok, 1} = elib_pg:execute(Fixture, <<"DELETE FROM enterprise_user_notice WHERE id=$1">>, [
            Id
        ])
    end.

seen_at(Conn, Id) ->
    {ok, [#{<<"seen_at">> := Value}]} = elib_pg:query(
        Conn, <<"SELECT seen_at FROM enterprise_user_notice WHERE id=$1">>, [Id]
    ),
    Value.
