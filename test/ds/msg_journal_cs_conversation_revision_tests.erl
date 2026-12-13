-module(msg_journal_cs_conversation_revision_tests).
-include_lib("eunit/include/eunit.hrl").

-define(SCOPE, {11, 22, 33}).
-define(KEY, <<"cs-conversation:11:22:33">>).
-define(ACTIVE, <<1, 1, 44:64, 55:64>>).

precondition_test_() ->
    [
        ?_test(check(State, Actor, Identity, Expected))
     || {State, Actor, Identity, Expected} <- [
            {{resolved, 9, ?ACTIVE}, 44, 55, {ok, {?KEY, 9, ?ACTIVE}}},
            {{resolved, 9, ?ACTIVE}, 45, 55, {error, cs_conversation_seat_mismatch}},
            {{resolved, 9, ?ACTIVE}, 44, 56, {error, cs_conversation_seat_mismatch}},
            {{resolved, 10, <<1, 0>>}, 44, 55, {error, cs_conversation_closed}},
            {
                {resolved, 10, <<2, 1, 44:64, 55:64>>},
                44,
                55,
                {error, invalid_cs_conversation_authority}
            },
            {{pending, 11}, 44, 55, {error, revision_guard_pending}},
            {missing, 44, 55, {error, cs_conversation_authority_unavailable}}
        ]
    ].

check(State, Actor, Identity, Expected) ->
    pure_mock_fixture:run(fun() ->
        pure_mock_fixture:with_mocks(
            [
                {journal_revision_guard, [
                    {read_states, 1, fun([?KEY]) -> {ok, #{?KEY => State}} end}
                ]}
            ],
            fun() ->
                ?assertEqual(
                    Expected,
                    msg_journal_cs_conversation_revision:precondition(?SCOPE, Actor, Identity)
                )
            end
        )
    end).

verified_and_prepare_share_snapshot_test() ->
    pure_mock_fixture:run(fun() ->
        Conn = self(),
        Snapshot = fun(SeenConn, Scope) when SeenConn =:= Conn, Scope =:= ?SCOPE ->
            {ok, {active, 44, 55}}
        end,
        pure_mock_fixture:with_mocks(
            [
                {journal_revision_guard, [
                    {prepare_tx, 3, fun(SeenConn, ?KEY, Encode) when SeenConn =:= Conn ->
                        ?assertEqual({ok, ?ACTIVE}, Encode(Conn)),
                        9
                    end},
                    {verified_revision_tx, 3, fun(SeenConn, ?KEY, Encode) when SeenConn =:= Conn ->
                        {ok, Value} = Encode(Conn),
                        {ok, 9, Value}
                    end}
                ]}
            ],
            fun() ->
                ?assertEqual(
                    9, msg_journal_cs_conversation_revision:prepare_tx(Conn, ?SCOPE, Snapshot)
                ),
                ?assertEqual(
                    {ok, {?KEY, 9, ?ACTIVE}},
                    msg_journal_cs_conversation_revision:verified_tx(Conn, ?SCOPE, 44, 55, Snapshot)
                ),
                ?assertEqual(
                    {error, cs_conversation_seat_mismatch},
                    msg_journal_cs_conversation_revision:verified_tx(Conn, ?SCOPE, 44, 56, Snapshot)
                )
            end
        )
    end).
