-module(cs_pg_journal_message_projection_tests).
-include_lib("eunit/include/eunit.hrl").

typed_accepted_message_test() ->
    pure_mock_fixture:run(fun check_projection/0).

check_projection() ->
    Event = #{
        event_id => 61,
        session_id => 62,
        conversation_id => 63,
        message_id => 64,
        accepted_at => 66,
        actor_kind => seat,
        business_identity_id => 67,
        actor_user_id => 68,
        response_effect => {first_human, 65, 65}
    },
    pure_mock_fixture:with_mocks(
        [
            {elib_pg, [
                {abort, 1, fun(Failure) -> meck:passthrough([Failure]) end},
                {execute, 3, fun
                    (
                        conn,
                        <<"INSERT", _/binary>> = Sql,
                        [61, 9, 10, 62, 63, 64, 66, <<"seat">>, 67, 68, Detail]
                    ) ->
                        ?assertEqual(nomatch, binary:match(Sql, <<"s.status">>)),
                        ?assertEqual(nomatch, binary:match(Sql, <<"s.business_identity_id">>)),
                        ?assertMatch(
                            #{
                                <<"message_id">> := 64,
                                <<"wal_response_effect_sha256">> := <<_:512>>
                            },
                            json:decode(Detail)
                        ),
                        case get(projection_mode) of
                            retry -> {ok, 0, []};
                            conflict -> {ok, 0, []};
                            _ -> {ok, 1, [{61}]}
                        end;
                    (conn, <<"UPDATE", _/binary>> = Sql, [9, 10, 62, 64, 66, 65, 65]) ->
                        ?assertNotEqual(nomatch, binary:match(Sql, <<"status <> 'closed'">>)),
                        case get(projection_mode) of
                            closed -> {ok, 0};
                            _ -> {ok, 1}
                        end
                end},
                {query, 3, fun(
                    conn, <<"SELECT", _/binary>>, [61, 9, 10, 62, 63, 64, 66, <<"seat">>, 67, 68, _]
                ) ->
                    case get(projection_mode) of
                        conflict -> {ok, []};
                        retry -> {ok, [#{<<"id">> => 62}]}
                    end
                end}
            ]}
        ],
        fun() ->
            Project = fun(Input) ->
                cs_pg_journal_message_projection:project_accepted_in(conn, 9, 10, Input)
            end,
            ?assertEqual(ok, Project(Event)),
            put(projection_mode, retry),
            ?assertEqual(ok, Project(Event)),
            ?assertEqual(3, meck:num_calls(elib_pg, execute, 3)),
            put(projection_mode, conflict),
            ?assertThrow(
                {rollback,
                    {cs_accepted_message_projection_failed,
                        {cs_accepted_message_projection_conflict, 61}}},
                Project(Event)
            ),
            put(projection_mode, closed),
            ?assertThrow(
                {rollback,
                    {cs_accepted_message_projection_failed, cs_response_projection_out_of_order}},
                Project(Event)
            ),
            ?assertThrow(
                {rollback, {cs_accepted_message_projection_failed, invalid_cs_accepted_message}},
                Project(Event#{actor_kind := visitor})
            )
        end
    ).

verified_position_insert_retry_and_conflict_test() ->
    pure_mock_fixture:run(fun check_position/0).

check_position() ->
    Partition = <<"fenced:", (binary:copy(<<"A">>, 64))/binary>>,
    JournalId = <<"fenced-event:", (binary:copy(<<"B">>, 64))/binary>>,
    Position = #{partition_key => Partition, partition_seq => 27, event_id => JournalId},
    Cs = #{event_id => 61, session_id => 62, conversation_id => 63, message_id => 64},
    Params = [9, 10, 63, 62, 64, 61, Partition, 27, JournalId],
    pure_mock_fixture:with_mocks(
        [
            {elib_pg, [
                {abort, 1, fun(Failure) -> meck:passthrough([Failure]) end},
                {execute, 3, fun(
                    conn, <<"INSERT INTO public.cs_journal_message_position", _/binary>> = Sql, Args
                ) when
                    Args =:= Params
                ->
                    ?assertNotEqual(
                        nomatch,
                        binary:match(
                            Sql,
                            <<"(e.organization_id,e.workspace_id,e.session_id,e.id)=($1,$2,$4,$6)">>
                        )
                    ),
                    ?assertNotEqual(nomatch, binary:match(Sql, <<"s.conversation_id=$3">>)),
                    case get(projection_mode) of
                        inserted -> {ok, 1, [{27}]};
                        _ -> {ok, 0, []}
                    end
                end},
                {query, 3, fun(
                    conn,
                    <<"SELECT partition_seq FROM public.cs_journal_message_position", _/binary>>,
                    Args
                ) when
                    Args =:= Params
                ->
                    case get(projection_mode) of
                        retry -> {ok, [#{<<"partition_seq">> => 27}]};
                        conflict -> {ok, []}
                    end
                end}
            ]}
        ],
        fun() ->
            Project = fun(Scope, Event) ->
                cs_pg_journal_message_projection:record_position_in(conn, Scope, Cs, Event)
            end,
            put(projection_mode, inserted),
            ?assertEqual(ok, Project({9, 10, 63}, Position)),
            put(projection_mode, retry),
            ?assertEqual(ok, Project({9, 10, 63}, Position)),
            put(projection_mode, conflict),
            ?assertThrow(
                {rollback,
                    {cs_accepted_message_projection_failed,
                        cs_journal_position_projection_conflict}},
                Project({9, 10, 63}, Position)
            ),
            ?assertThrow(
                {rollback, {cs_accepted_message_projection_failed, invalid_cs_journal_position}},
                Project({9, 10, 71}, Position)
            ),
            ?assertThrow(
                {rollback, {cs_accepted_message_projection_failed, invalid_cs_journal_position}},
                Project({9, 10, 63}, Position#{partition_key := <<"bad">>})
            ),
            ?assertEqual(3, meck:num_calls(elib_pg, execute, 3))
        end
    ).
