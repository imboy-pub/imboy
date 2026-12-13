-module(friend_confirm_authorization_pg_tests).
-include_lib("eunit/include/eunit.hrl").
-include("eunit_setup.hrl").

%% DB 不可用时按 TEST_WITH_DB 惯例返回 [] skip，不得计为通过。
confirm_recipient_pg_test_() ->
    {timeout, 60,
        {setup, fun eunit_runner:eunit_setup_with_db/0,
            fun
                ({ok, Conn}) -> eunit_runner:eunit_cleanup_db(Conn);
                (_) -> ok
            end, fun
                ({error, _}) ->
                    [];
                ({ok, Conn}) ->
                    ?WITH_MECKS(
                        [
                            {elib_pg, [
                                {with_tx, 1, fun(Fun) ->
                                    put(elib_pg_commit_actions, {Conn, #{}}),
                                    try
                                        Fun(Conn)
                                    catch
                                        throw:{rollback, _} = Error -> Error
                                    after
                                        erase(elib_pg_commit_actions)
                                    end
                                end}
                            ]},
                            {friend_ds, [{invalidate_cache, 2, fun(_, _) -> ok end}]},
                            {imboy_cache, [{invalidate, 1, fun(_) -> ok end}]}
                        ],
                        fun() ->
                            From = 9007199254740991,
                            To = 9007199254740992,
                            {ok, [], []} = epgsql:squery(Conn, "BEGIN"),
                            try
                                {ok, 1} = epgsql:equery(
                                    Conn,
                                    <<"INSERT INTO public.user_friend(id,from_user_id,to_user_id,status) VALUES($1,$2,$3,0)">>,
                                    [9007199254740980, From, To]
                                ),
                                lists:foreach(
                                    fun(Actor) ->
                                        ?assertEqual(
                                            {error, <<"Parameter error">>, <<"to">>},
                                            friend_logic:confirm_friend(Actor, From, To, <<"{}">>)
                                        )
                                    end,
                                    [From, 9007199254740993]
                                ),
                                ?assertNot(meck:called(elib_pg, with_tx, '_')),
                                ?assertEqual([{From, To, 0}], rows(Conn, From, To)),
                                ?assertMatch(
                                    {ok, From, _, _},
                                    friend_logic:confirm_friend(
                                        To,
                                        <<"0", (integer_to_binary(From))/binary>>,
                                        <<"0", (integer_to_binary(To))/binary>>,
                                        <<"{}">>
                                    )
                                ),
                                ?assertEqual([{From, To, 1}, {To, From, 1}], rows(Conn, From, To)),
                                ?assertMatch(
                                    {ok, _, [{1}]},
                                    epgsql:equery(
                                        Conn,
                                        <<
                                            "SELECT count(*) FROM msg_store_staging "
                                            "WHERE action='apply_friend_confirm' AND from_id=$1 AND to_id=$2"
                                        >>,
                                        [To, From]
                                    )
                                )
                            after
                                epgsql:squery(Conn, "ROLLBACK")
                            end
                        end
                    )
            end}}.

rows(Conn, From, To) ->
    {ok, _, Rows} = epgsql:equery(
        Conn,
        <<"SELECT from_user_id,to_user_id,status FROM public.user_friend WHERE (from_user_id=$1 AND to_user_id=$2) OR (from_user_id=$2 AND to_user_id=$1) ORDER BY from_user_id">>,
        [From, To]
    ),
    Rows.
