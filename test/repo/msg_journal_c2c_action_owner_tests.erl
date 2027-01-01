-module(msg_journal_c2c_action_owner_tests).
-include_lib("eunit/include/eunit.hrl").

-define(A, msg_journal_c2c_action_projection).
-define(P, <<"act:12:34">>).
-define(C, <<"consumer">>).

owned_tx_test_() ->
    pure_mock_fixture:isolated(fun owned_tx/0).

owned_tx() ->
    fixture(fun() ->
        ?assertEqual(ok, apply_owned(event(<<"read">>))),
        ?assertEqual(ok, apply_owned(event(<<"ack">>))),
        ?assertEqual(ok, apply_owned(event(<<"revoke">>))),
        ?assertEqual(ok, apply_owned(event(<<"edit">>))),
        ?assertEqual(1, meck:num_calls(msg_read_repo, save_read_batch_tx, 6)),
        ?assertEqual(1, meck:num_calls(msg_c2c_repo, project_read_notice_tx, 5)),
        ?assertEqual(1, meck:num_calls(msg_delivery_repo, mark_acked_batch_tx, 5)),
        ?assertEqual(1, meck:num_calls(msg_delivery_repo, delete_delivered_batch, 5)),
        ?assertEqual(2, meck:num_calls(c2c_action_receipt_repo, project_action_tx, 8)),
        ?assertEqual(0, meck:num_calls(elib_pg, with_tx, 1)),
        ?assertEqual(0, meck:num_calls(elib_pg, execute, 3))
    end).

invalid_binding_test_() ->
    pure_mock_fixture:isolated(fun invalid_binding/0).

invalid_binding() ->
    fixture(fun() ->
        E = event(<<"read">>),
        ?assertThrow({rollback, invalid_owned_action}, apply_owned(E#{partition_seq => 2})),
        ?assertThrow({rollback, invalid_owned_action}, apply_owned(E#{producer_id => <<"bad">>})),
        ?assertThrow(
            {rollback, invalid_owned_action},
            apply_owned(E#{event_id => <<"bad">>, idempotency_key => <<"bad">>})
        ),
        ?assertThrow({rollback, invalid_owned_action}, apply_owned(E#{payload => <<"{}">>})),
        ?assertEqual(0, meck:num_calls(msg_read_repo, save_read_batch_tx, 6))
    end).

old_path_test_() ->
    pure_mock_fixture:isolated(fun old_path/0).

old_path() ->
    fixture(fun() ->
        E = event(<<"read">>),
        lists:foreach(
            fun(Phase) ->
                status(Phase),
                ?assertMatch(
                    {error, {act_projection_failed, _, projection_owner_required}},
                    ?A:project_batch(?C, ?P, [E])
                )
            end,
            [<<"ACTIVE">>, <<"FROZEN">>, <<"HANDOFF">>, <<"unknown">>]
        ),
        ?assertEqual(0, meck:num_calls(msg_read_repo, save_read_batch_tx, 6)),
        status(<<"UNREGISTERED">>),
        ?assertEqual(ok, ?A:project_batch(?C, ?P, [E])),
        ?assertEqual(1, meck:num_calls(msg_read_repo, save_read_batch_tx, 6)),
        ?assertEqual(1, meck:num_calls(elib_pg, execute, [conn, '_', [?C, ?P, 0, 1]]))
    end).

replay_prefix_test_() ->
    pure_mock_fixture:isolated(fun replay_prefix/0).

replay_prefix() ->
    fixture(fun() ->
        status(<<"UNREGISTERED">>, 100),
        Read = event(<<"read">>),
        Ack = event(<<"ack">>),
        Prefix = [Read#{partition_seq => N} || N <- lists:seq(1, 100)],
        ?assertEqual(ok, ?A:project_batch(?C, ?P, Prefix ++ [Ack#{partition_seq => 101}])),
        ?assertEqual(2, meck:num_calls(elib_pg, with_tx, 1)),
        ?assertEqual(0, meck:num_calls(msg_read_repo, save_read_batch_tx, 6)),
        ?assertEqual(1, meck:num_calls(msg_delivery_repo, mark_acked_batch_tx, 5)),
        ?assertEqual(1, meck:num_calls(elib_pg, execute, [conn, '_', [?C, ?P, 100, 101]])),
        ?assertEqual(
            {error, invalid_journal_event_position},
            ?A:project_batch(?C, ?P, [Read, Ack#{partition_key => <<"other">>}])
        ),
        ?assertEqual(3, meck:num_calls(elib_pg, with_tx, 1))
    end).

replay_seen_test_() ->
    pure_mock_fixture:isolated(fun replay_seen/0).

replay_seen() ->
    fixture(fun() ->
        status(<<"UNREGISTERED">>, 2),
        Read = event(<<"read">>),
        Ack = event(<<"ack">>),
        Page = [Read, Ack#{partition_seq => 2}, Ack#{partition_seq => 3}],
        ?assertEqual(ok, ?A:project_batch(?C, ?P, Page)),
        ?assertEqual(2, meck:num_calls(elib_pg, with_tx, 1)),
        ?assertEqual(0, meck:num_calls(msg_delivery_repo, mark_acked_batch_tx, 5)),
        ?assertEqual(1, meck:num_calls(elib_pg, execute, [conn, '_', [?C, ?P, 2, 3]]))
    end).

owned_callback_test_() ->
    pure_mock_fixture:isolated(fun owned_callback/0).

owned_callback() ->
    fixture(fun() ->
        status(<<"ACTIVE">>),
        Cap = binary:copy(<<"a">>, 64),
        Grant = #{
            authority => {{<<"lab">>, <<"t">>, <<"l">>}, <<1:256>>},
            instance => <<"green">>,
            epoch => 42,
            handoff => <<"switch">>,
            capability => Cap
        },
        Expected = [
            ?C,
            ?P,
            <<"green">>,
            42,
            <<"switch">>,
            0,
            1,
            Cap,
            maps:get(event_id, event(<<"ack">>)),
            <<"lab">>,
            <<"t">>,
            <<"l">>
        ],
        meck:expect(epgsql, equery, fun(
            conn, <<"SELECT public.fn_msg_journal_owner_admit(", _/binary>>, Args
        ) ->
            case Args of
                Expected -> {ok, [], [{0}]};
                _ -> {error, denied}
            end
        end),
        Submit = fun(G) ->
            msg_journal_c2c_projector_callback:project_owned(?C, ?P, event(<<"ack">>), G)
        end,
        ?assertEqual({error, projection_admission_failed}, Submit(Grant#{epoch => 41})),
        ?assertEqual(0, meck:num_calls(msg_delivery_repo, mark_acked_batch_tx, 5)),
        ?assertEqual(ok, Submit(Grant)),
        ?assertEqual(1, meck:num_calls(msg_delivery_repo, mark_acked_batch_tx, 5)),
        ?assertEqual(1, meck:num_calls(elib_pg, execute, [conn, '_', [?C, ?P, 1]])),
        meck:expect(elib_pg, execute, fun(conn, _, _) -> {ok, 0} end),
        ?assertEqual({error, projector_checkpoint_not_advanced}, Submit(Grant))
    end).

deadline_test_() ->
    pure_mock_fixture:isolated(fun deadline/0).

deadline() ->
    fixture(fun() ->
        meck:expect(msg_journal_projector, timeout_ms, 0, 0),
        ?assertMatch(
            {error, {act_projection_failed, _, projector_deadline_exceeded}},
            ?A:project_batch(?C, ?P, [event(<<"read">>)])
        ),
        ?assertEqual(0, meck:num_calls(elib_pg, execute, 3))
    end).

failed_ack_aborts_before_cleanup_test_() ->
    pure_mock_fixture:isolated(fun failed_ack_aborts_before_cleanup/0).

failed_ack_aborts_before_cleanup() ->
    fixture(fun() ->
        meck:expect(msg_delivery_repo, mark_acked_batch_tx, fun(_, _, _, _, _) ->
            meck:exception(throw, {rollback, failed})
        end),
        ?assertThrow({rollback, failed}, apply_owned(event(<<"ack">>))),
        ?assertEqual(0, meck:num_calls(msg_delivery_repo, delete_delivered_batch, 5))
    end).

failed_read_test_() ->
    pure_mock_fixture:isolated(fun failed_read/0).

failed_read() ->
    fixture(fun() ->
        meck:expect(msg_read_repo, save_read_batch_tx, 6, {error, failed}),
        ?assertThrow({rollback, failed}, apply_owned(event(<<"read">>))),
        ?assertEqual(0, meck:num_calls(msg_c2c_repo, project_read_notice_tx, 5))
    end).

status(Phase) -> status(Phase, 0).

status(Phase, P) ->
    meck:expect(elib_pg, query, fun
        (conn, <<"SELECT set_config", _/binary>>, [T, Lock]) when T >= Lock, Lock > 0 ->
            {ok, [#{}, #{}]};
        (conn, <<"SELECT last_partition_seq", _/binary>>, [?C, ?P]) ->
            {ok, [#{<<"last_partition_seq">> => P}]};
        (conn, <<"SELECT phase", _/binary>>, [?C, ?P]) ->
            {ok, [#{<<"phase">> => Phase}]}
    end).

fixture(F) ->
    Modules = [
        msg_journal_projector,
        epgsql,
        elib_pg,
        msg_read_repo,
        msg_c2c_repo,
        msg_delivery_repo,
        c2c_action_receipt_repo
    ],
    lists:foreach(fun(M) -> meck:new(M, [non_strict, no_link]) end, Modules),
    try
        meck:expect(msg_journal_projector, timeout_ms, 0, 5000),
        meck:expect(elib_pg, abort, fun(E) -> meck:exception(throw, E) end),
        meck:expect(elib_pg, with_tx, fun(Tx) ->
            try
                Tx(conn)
            catch
                throw:{rollback, _} = Error -> Error
            end
        end),
        meck:expect(elib_pg, execute, fun(conn, _, _) -> {ok, 1} end),
        meck:expect(
            msg_read_repo,
            save_read_batch_tx,
            fun(conn, [<<"t">>], 34, 12, <<"d">>, _) -> ok end
        ),
        meck:expect(
            msg_c2c_repo,
            project_read_notice_tx,
            fun(conn, <<"t">>, 34, 12, _) -> ok end
        ),
        meck:expect(
            msg_delivery_repo,
            mark_acked_batch_tx,
            fun(conn, <<"c2c">>, [<<"t">>], 12, <<"d">>) -> {ok, 1} end
        ),
        meck:expect(
            msg_delivery_repo,
            delete_delivered_batch,
            fun(conn, <<"c2c">>, [<<"t">>], 12, _) -> ok end
        ),
        meck:expect(
            c2c_action_receipt_repo,
            project_action_tx,
            fun(conn, <<"r">>, <<"t">>, 12, 34, _, _, _) -> {ok, new, #{}} end
        ),
        F()
    after
        lists:foreach(fun meck:unload/1, Modules)
    end.

apply_owned(Event) ->
    ?A:apply_owned_tx(conn, ?C, ?P, 1, Event).

event(Kind) ->
    {Producer, Id} =
        case Kind of
            K when K =:= <<"read">>; K =:= <<"ack">> ->
                {<<"c2c_action_service">>,
                    msg_journal_c2c_action:action_event_id(12, 34, K, [<<"t">>])};
            K ->
                {<<"c2c_action_revoke_edit_service">>,
                    msg_journal_c2c_action_revoke_edit:event_id(12, 34, K, <<"t">>)}
        end,
    Content =
        case Kind of
            <<"edit">> -> <<"edited">>;
            _ -> <<>>
        end,
    Data = #{
        <<"uid">> => 12,
        <<"peer">> => 34,
        <<"action">> => Kind,
        <<"env">> => <<"test">>,
        <<"did">> => <<"d">>,
        <<"read_at">> => 1700000000000,
        <<"judged_at">> => 1700000000000,
        <<"partition_key">> => ?P,
        <<"correlation">> => Id,
        <<"msg_ids">> => [<<"t">>],
        <<"target_msg_id">> => <<"t">>,
        <<"content">> => Content,
        <<"protocol_version">> => 1,
        <<"request_msg_id">> => <<"r">>,
        <<"target_created_at">> => 1699999999000
    },
    #{
        partition_key => ?P,
        partition_seq => 1,
        event_type => <<"message.c2c.action.v1">>,
        schema_version => 1,
        event_id => Id,
        idempotency_key => Id,
        producer_id => Producer,
        payload => jsone:encode(Data)
    }.

read_notice_savepoint_test_() ->
    pure_mock_fixture:isolated(fun read_notice_savepoint/0).

read_notice_savepoint() ->
    Modules = [epgsql, elib_pg_sql, elib_tsid, personal_message_order_repo],
    lists:foreach(fun(M) -> meck:new(M, [non_strict, no_link]) end, Modules),
    try
        meck:expect(elib_pg_sql, public_tablename, fun(<<"msg_c2c">>) -> <<"public.msg_c2c">> end),
        meck:expect(elib_tsid, generate, fun(msg_c2c) -> 1 end),
        meck:expect(epgsql, squery, fun(conn, _) -> {ok, [], []} end),
        Notice = fun() ->
            msg_c2c_repo:project_read_notice_tx(
                conn, <<"t">>, 34, 12, elib_dt:to_rfc3339(1700000000000)
            )
        end,
        lists:foreach(
            fun(Why) ->
                meck:expect(
                    personal_message_order_repo,
                    execute_formal_tx,
                    fun(conn, 34, 12, <<"t">>, _, _) -> meck:exception(throw, {rollback, Why}) end
                ),
                ?assertEqual(ok, Notice())
            end,
            [formal_no_insert, {journal_owns_c2c_conversation, 7}]
        ),
        ?assertEqual(
            2, meck:num_calls(epgsql, squery, [conn, <<"ROLLBACK TO SAVEPOINT act_read_notice">>])
        ),
        ?assertEqual(
            2, meck:num_calls(epgsql, squery, [conn, <<"RELEASE SAVEPOINT act_read_notice">>])
        ),
        meck:expect(
            personal_message_order_repo,
            execute_formal_tx,
            fun(conn, 34, 12, <<"t">>, _, _) -> meck:exception(throw, {rollback, unavailable}) end
        ),
        ?assertThrow({rollback, unavailable}, Notice())
    after
        lists:foreach(fun meck:unload/1, Modules)
    end.
