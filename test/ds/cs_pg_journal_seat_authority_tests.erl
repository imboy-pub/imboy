-module(cs_pg_journal_seat_authority_tests).
-include_lib("eunit/include/eunit.hrl").

-define(KEY, <<"cs-seat:11:22">>).
-define(VALUE, <<1, 1, 33:64>>).

prepare_test_() ->
    [
        ?_test(check_prepare(Mode, Expected, Calls))
     || {Mode, Expected, Calls} <- [
            {before_migration, ok, 0},
            {unowned, ok, 0},
            {owned, ok, 1},
            {ra_down, {error, {cs_seat_guard_unavailable, timeout}}, 1}
        ]
    ].

read_test_() ->
    [
        ?_test(
            pure_mock_fixture:run(fun() ->
                pure_mock_fixture:with_mocks(
                    [
                        {journal_revision_guard, [
                            {read_states, 1, fun([?KEY]) -> {ok, #{?KEY => State}} end}
                        ]}
                    ],
                    fun() ->
                        ?assertEqual(
                            Expected, cs_pg_journal_seat_authority:precondition(11, 22, Actor)
                        )
                    end
                )
            end)
        )
     || {State, Actor, Expected} <- [
            {{resolved, 1, ?VALUE}, 33, {ok, {?KEY, 1, ?VALUE}}},
            {{resolved, 1, ?VALUE}, 34, {error, cs_seat_assignment_changed}},
            {{resolved, 2, <<1, 0>>}, 33, {error, cs_seat_inactive}},
            {{pending, 3}, 33, {error, revision_guard_pending}},
            {missing, 33, {error, cs_seat_guard_unavailable}}
        ]
    ].

check_prepare(Mode, Expected, Calls) ->
    pure_mock_fixture:run(fun() ->
        Conn = self(),
        pure_mock_fixture:with_mocks(
            [
                {journal_revision_repo, [
                    {lock_tx, 2, fun(C, ?KEY) when C =:= Conn ->
                        put(locked, true),
                        ok
                    end}
                ]},
                {elib_pg, [
                    {query, 3, fun(C, Sql, Params) when C =:= Conn ->
                        ?assert(get(locked)),
                        query(Sql, Params, Mode)
                    end}
                ]},
                {journal_revision_guard, [
                    {prepare_tx, 3, fun(C, ?KEY, Snapshot) when C =:= Conn ->
                        ?assert(get(locked)),
                        ?assertEqual({ok, ?VALUE}, Snapshot(C)),
                        case Mode of
                            ra_down ->
                                throw({abort_tx, timeout});
                            owned ->
                                put(prepared, true),
                                4
                        end
                    end}
                ]}
            ],
            fun() ->
                ?assertEqual(Expected, cs_pg_journal_seat_authority:prepare_tx(Conn, 11, 22)),
                ?assertEqual(Calls, meck:num_calls(journal_revision_guard, prepare_tx, 3)),
                ?assertEqual(Mode =:= owned, get(marked) =:= true)
            end
        )
    end).

query(<<"SELECT EXISTS", _/binary>>, [], Mode) ->
    {ok, [#{<<"installed">> => Mode =/= before_migration}]};
query(<<"SELECT journal_cs_seat_owned", _/binary>>, [11, 22], Mode) when
    Mode =/= before_migration
->
    {ok, [#{<<"journal_cs_seat_owned">> => Mode =/= unowned}]};
query(<<"SELECT a.user_id", _/binary>>, [11, 22], _) ->
    {ok, [#{<<"actor">> => 33}]};
query(<<"SELECT set_config", _/binary>>, [<<"11:22">>], owned) ->
    ?assert(get(prepared)),
    put(marked, true),
    {ok, [#{}]}.
