-module(channel_comment_parent_pg_tests).
-include_lib("eunit/include/eunit.hrl").
-include("eunit_setup.hrl").

%% DB 不可用时按 TEST_WITH_DB 惯例返回 [] skip，不得计为通过。
parent_id_pg_test_() ->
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
                            {channel_logic_common, [
                                {resolve_channel_id, 1, fun(_) -> 42 end},
                                {ensure_channel_content_access, 2, fun(_, _) -> ok end}
                            ]},
                            {channel_message_ds, [
                                {find_by_id, 1, fun(_) -> #{<<"channel_id">> => 42} end}
                            ]},
                            {user_ds, [{find_by_id, 2, fun(_, _) -> #{} end}]},
                            {channel_comment_ds, [
                                {add, 1, fun(Data) -> channel_comment_repo:add_tx(Conn, Data) end},
                                {find_by_id, 1, fun(Id) ->
                                    {ok, _, [{ParentId}]} = epgsql:equery(
                                        Conn,
                                        <<"SELECT parent_id FROM public.channel_comment WHERE id=$1">>,
                                        [Id]
                                    ),
                                    #{<<"parent_id">> => ParentId}
                                end}
                            ]}
                        ],
                        fun() ->
                            {ok, [], []} = epgsql:squery(Conn, "BEGIN"),
                            %% G-C13：create 走 channel.status 门（经连接池读真实
                            %% channel 行）——合成 status=1 的频道 42，测试后清理。
                            {ok, _} =
                                elib_pg:execute(
                                    <<
                                        "INSERT INTO public.channel (id, name, creator_uid, status) "
                                        "VALUES (42, 'gc13 pg fixture channel', 1001, 1) "
                                        "ON CONFLICT (id) DO UPDATE SET status = 1"
                                    >>,
                                    []
                                ),
                            try
                                lists:foreach(
                                    fun({Input, Expected}) ->
                                        ?assertEqual(
                                            {ok, #{<<"parent_id">> => Expected}},
                                            channel_comment_logic:create(
                                                1001, <<"42">>, <<"99">>, <<"ok">>, Input
                                            )
                                        )
                                    end,
                                    [
                                        {9007199254740993, 9007199254740993},
                                        {<<"9007199254740993">>, 9007199254740993},
                                        {0, 0},
                                        {<<"0">>, 0}
                                    ]
                                )
                            after
                                {ok, _} =
                                    elib_pg:execute(
                                        <<"DELETE FROM public.channel WHERE id = 42">>, []
                                    ),
                                epgsql:squery(Conn, "ROLLBACK")
                            end
                        end
                    )
            end}}.
