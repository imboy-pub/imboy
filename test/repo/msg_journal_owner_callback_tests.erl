-module(msg_journal_owner_callback_tests).
-include_lib("eunit/include/eunit.hrl").

-define(C, <<"consumer">>).
-define(P, <<"s2cnotice:1">>).

owned_projection_test() ->
    Modules = [elib_pg, epgsql, msg_journal_s2c_notice_projection],
    lists:foreach(fun(M) -> meck:new(M, [non_strict, no_link]) end, Modules),
    try
        fake_transaction(),
        Event = #{partition_key => ?P, partition_seq => 2, event_id => <<"event-2">>},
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
            1,
            2,
            Cap,
            <<"event-2">>,
            <<"lab">>,
            <<"t">>,
            <<"l">>
        ],
        meck:expect(epgsql, equery, fun(conn, Sql, Args) ->
            ?assertMatch({_, _}, binary:match(Sql, <<"$9::text,$10::text,$11::text,$12::text">>)),
            case Args of
                Expected -> {ok, [], [{1}]};
                _ -> {error, {denied, Args}}
            end
        end),
        ?assertEqual({error, invalid_projection_authority}, project(Event, #{})),
        ?assertEqual(
            {error, invalid_projection_authority},
            project(Event#{partition_key => <<"other">>}, Grant)
        ),
        ?assertEqual(
            {error, invalid_projection_authority}, project(maps:remove(event_id, Event), Grant)
        ),
        lists:foreach(
            fun(Id) ->
                ?assertEqual(
                    {error, invalid_projection_authority}, project(Event#{event_id => Id}, Grant)
                )
            end,
            [<<>>, 2, <<"x", 0>>, <<255>>, binary:copy(<<"x">>, 1025)]
        ),
        ?assertEqual(
            {error, invalid_projection_authority}, project(Event, maps:remove(authority, Grant))
        ),
        ?assertEqual(
            {error, invalid_projection_authority}, project(Event, Grant#{authority => {bad, <<>>}})
        ),
        ?assertEqual(0, meck:num_calls(elib_pg, with_tx, 1)),
        Wrong = {{<<"lab">>, <<"t">>, <<"stale">>}, <<1:256>>},
        ?assertEqual(
            {error, projection_admission_failed}, project(Event, Grant#{authority => Wrong})
        ),
        ?assertEqual({error, projection_admission_failed}, project(Event, Grant#{epoch => 41})),
        ?assertEqual(
            {error, projection_admission_failed}, project(Event#{event_id => <<"other">>}, Grant)
        ),
        ?assertEqual(
            {error, projection_admission_failed}, project(Event#{partition_seq => 3}, Grant)
        ),
        ?assertEqual(0, meck:num_calls(msg_journal_s2c_notice_projection, project, 4)),
        ?assertEqual(0, meck:num_calls(elib_pg, execute, 3)),
        ?assertEqual(ok, project(Event, Grant)),
        ?assertEqual(
            1, meck:num_calls(msg_journal_s2c_notice_projection, project, [conn, ?P, 2, Event])
        ),
        ?assertEqual(1, meck:num_calls(elib_pg, execute, [conn, '_', [?C, ?P, 2]])),
        ?assertEqual(
            {error, invalid_projection_authority},
            msg_journal_c2c_projector_callback:project_owned(?C, <<"act:1:2">>, Event, Grant)
        )
    after
        lists:foreach(fun meck:unload/1, Modules)
    end.

project(Event, Grant) ->
    msg_journal_c2c_projector_callback:project_owned(?C, ?P, Event, Grant).

fake_transaction() ->
    meck:expect(elib_pg, with_tx, fun(F) ->
        try
            F(conn)
        catch
            throw:{rollback, _} = Error -> Error
        end
    end),
    meck:expect(elib_pg, abort, fun(Error) -> meck:exception(throw, Error) end),
    meck:expect(elib_pg, query, fun(conn, _, _) -> {ok, [#{}, #{}]} end),
    meck:expect(elib_pg, execute, fun(conn, _, _) -> {ok, 1} end),
    meck:expect(msg_journal_s2c_notice_projection, project, fun(conn, ?P, 2, _) -> ok end).

projector_boundary_test() ->
    Modules = [
        elib_pg, msg_journal_route_lease, msg_journal_route_ops, msg_journal_s2c_notice_projection
    ],
    lists:foreach(fun(M) -> meck:new(M, [non_strict, no_link]) end, Modules),
    try
        fake_transaction(),
        meck:expect(msg_journal_route_lease, checkpoint_position, fun(?C, ?P) -> {ok, 1, leader} end),
        meck:expect(msg_journal_route_ops, read_partition_page, fun(?P, 2, _, _) ->
            {ok, [#{partition_key => ?P, partition_seq => 2}], leader}
        end),
        meck:expect(elib_pg, query, fun(conn, Sql, _) ->
            case binary:match(Sql, <<"last_partition_seq">>) of
                nomatch -> {ok, [#{}, #{}]};
                _ -> {ok, [#{<<"last_partition_seq">> => 1}]}
            end
        end),
        Active = status_row(<<"ACTIVE">>, 2, 42, true),
        Old = status_row(<<"UNREGISTERED">>, 1, 0, false),
        New = status_row(<<"UNREGISTERED">>, 2, 0, false),
        ?assertEqual({error, {projection_failed, projection_owner_required}}, run_page([Active])),
        ?assertEqual(
            {error, {projection_failed, projection_authority_unavailable}},
            run_page([{error, disconnected}])
        ),
        ?assertEqual(0, meck:num_calls(elib_pg, with_tx, 1)),
        ?assertEqual({error, {projection_failed, pg_prefix_behind}}, run_page([Old, Old])),
        ?assertEqual(
            {error, {projection_failed, projection_owner_required}}, run_page([Old, Active])
        ),
        ?assertEqual(0, meck:num_calls(msg_journal_route_lease, checkpoint, 4)),
        meck:expect(msg_journal_route_lease, checkpoint, fun(?C, ?P, 2, _) ->
            {ok, {error, owner_required}, leader}
        end),
        ?assertEqual({error, projection_owner_required}, run_page([Old, New])),
        meck:expect(msg_journal_route_lease, checkpoint, fun(?C, ?P, 2, _) ->
            {ok, {ok, checkpointed, 2}, leader}
        end),
        ?assertEqual(ok, run_page([Old, New])),
        meck:expect(msg_journal_route_ops, read_partition_page, fun(?P, 2, _, _) ->
            {ok, [], leader}
        end),
        ?assertEqual(
            {error, {projection_failed, pg_prefix_behind}},
            run_page([status_row(<<"UNREGISTERED">>, 0, 0, false)])
        ),
        ?assertEqual({error, {projection_failed, projection_owner_required}}, run_page([Active])),
        ?assertEqual(ok, run_page([Old]))
    after
        lists:foreach(fun meck:unload/1, Modules)
    end.

status_row(Phase, P, G, Valid) ->
    {ok, [
        #{
            <<"phase">> => Phase,
            <<"committed_p">> => P,
            <<"generation">> => G,
            <<"lease_valid">> => Valid
        }
    ]}.

run_page(Reads) ->
    meck:sequence(elib_pg, query, 2, Reads),
    State = #{
        consumer_id => ?C,
        ownership_verified => true,
        halted => false,
        callback => msg_journal_c2c_projector_callback,
        projected_batches => 0,
        batch_size => 10,
        timeout_ms => 5000
    },
    {reply, Reply, #{halted := false}} =
        msg_journal_projector:handle_call({run_partition, ?P}, self(), State),
    Reply.

caught_up_requires_pg_prefix_test() ->
    Modules = [elib_pg, msg_journal_route_lease],
    lists:foreach(fun(M) -> meck:new(M, [non_strict, no_link]) end, Modules),
    try
        meck:expect(msg_journal_route_lease, partition_head, fun(?P, _) -> {ok, 2, leader} end),
        meck:expect(msg_journal_route_lease, checkpoint_position, fun(_, ?P) -> {ok, 2, leader} end),
        meck:sequence(elib_pg, query, 2, [
            status_row(<<"UNREGISTERED">>, 1, 0, false),
            status_row(<<"ACTIVE">>, 2, 1, false),
            {error, disconnected},
            status_row(<<"UNREGISTERED">>, 2, 0, false)
        ]),
        ?assertEqual(
            [false, false, false, true],
            [msg_journal_projector:partition_caught_up(?P) || _ <- lists:seq(1, 4)]
        )
    after
        lists:foreach(fun meck:unload/1, Modules)
    end.

managed_devack_binding_test() ->
    Mods = [elib_pg, epgsql, msg_journal_s2c_notice_projection],
    lists:foreach(fun(M) -> meck:new(M, [non_strict, no_link]) end, Mods),
    try
        fake_transaction(),
        meck:expect(epgsql, equery, fun(conn, _, _) -> {ok, [], [{0}]} end),
        P = <<"devack:1:d">>,
        Grant = #{
            authority => {{<<"lab">>, <<"t">>, <<"l">>}, <<1:256>>},
            instance => <<"i">>,
            epoch => 1,
            handoff => <<"h">>,
            capability => binary:copy(<<"a">>, 32)
        },
        Event = #{
            partition_key => P, partition_seq => 1, event_id => <<"bad">>, payload => <<"{}">>
        },
        Submit = fun(E) -> msg_journal_c2c_projector_callback:project_owned(?C, P, E, Grant) end,
        ?assertEqual({error, invalid_devack_event_payload}, Submit(Event)),
        Key = <<"c2c:1:2">>,
        Ack = #{
            env => <<"test">>,
            uid => 1,
            did => <<"d">>,
            partition_key => Key,
            applied_seq => 1,
            last_event_id => <<"m">>,
            committed_observed => 1,
            protocol_version => 1
        },
        Mismatch = Event#{payload => jsone:encode(Ack)},
        ?assertEqual({error, devack_identity_mismatch}, Submit(Mismatch)),
        ?assertEqual(0, meck:num_calls(elib_pg, execute, 3)),
        Id = msg_journal_device_ack:devack_event_id(1, <<"d">>, Key, 1),
        ?assertEqual(ok, Submit(Mismatch#{event_id => Id})),
        ?assertEqual(
            1,
            meck:num_calls(
                elib_pg,
                execute,
                [conn, '_', [<<"test">>, 1, <<"d">>, Key, 1, <<"m">>, 1, 1]]
            )
        ),
        ?assertEqual(1, meck:num_calls(elib_pg, execute, [conn, '_', [?C, P, 1]]))
    after
        lists:foreach(fun meck:unload/1, Mods)
    end.
