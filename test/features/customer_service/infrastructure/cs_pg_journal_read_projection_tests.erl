-module(cs_pg_journal_read_projection_tests).
-include_lib("eunit/include/eunit.hrl").

accepted_read_projects_exact_target_test() ->
    pure_mock_fixture:run(fun check_projection/0).

check_projection() ->
    Read = #{
        session_id => 63,
        conversation_id => 64,
        business_identity_id => 65,
        effective_message_id => 66,
        accepted_at => 1_767_225_600
    },
    pure_mock_fixture:with_mocks(
        [
            {cs_tsid, [{new_id, 1, fun(cs_read_cursor) -> 61 end}]},
            {elib_pg, [
                {abort, 1, fun(Failure) -> meck:passthrough([Failure]) end},
                {query, 3, fun(conn, Sql, [9, 10, 63, 64, Target]) ->
                    ?assertNotEqual(
                        nomatch,
                        binary:match(
                            Sql,
                            <<"(m.organization_id,m.workspace_id,m.conversation_id,m.id) = ($1,$2,$4,$5)">>
                        )
                    ),
                    ?assertEqual(nomatch, binary:match(Sql, <<"business_identity_id">>)),
                    case Target of
                        66 -> {ok, [#{<<"id">> => 63}]};
                        _ -> {ok, []}
                    end
                end},
                {execute, 3, fun(conn, Sql, [61, 9, 10, 63, 65, 66, 1_767_225_600]) ->
                    ?assertNotEqual(
                        nomatch, binary:match(Sql, <<"< EXCLUDED.last_read_message_id">>)
                    ),
                    case get(first_write) of
                        true ->
                            {ok, 0};
                        _ ->
                            put(first_write, true),
                            {ok, 1}
                    end
                end}
            ]}
        ],
        fun() ->
            Project = fun(Fact) -> cs_pg_session:project_accepted_read_in(conn, 9, 10, Fact) end,
            ?assertEqual(ok, Project(Read)),
            ?assertEqual(ok, Project(Read)),
            ?assertThrow(
                {rollback, cs_read_projection_target_unavailable},
                Project(Read#{effective_message_id := 67})
            ),
            ?assertThrow(
                {rollback, invalid_cs_accepted_read}, Project(Read#{effective_message_id := -1})
            ),
            ?assertEqual(2, meck:num_calls(elib_pg, execute, 3))
        end
    ).
