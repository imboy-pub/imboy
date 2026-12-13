-module(eb_pg_delivery_ack_projection_tests).
-include_lib("eunit/include/eunit.hrl").

accepted_per_device_ack_projects_exact_target_test() ->
    pure_mock_fixture:run(fun check_projection/0).

check_projection() ->
    At = 1_767_225_600_123,
    Base = #{
        id => 11,
        conversation_id => 12,
        message_id => 13,
        recipient => {contact, 14},
        device_id => <<"xiaomi-qa">>,
        accepted_at_ms => At
    },
    pure_mock_fixture:with_mocks(
        [
            {elib_pg, [
                {abort, 1, fun(Failure) -> meck:passthrough([Failure]) end},
                {execute, 3, fun(conn, Sql, [9, 10, Id, 13, Ref, Device, Stamp, 12, Contact]) when
                    Stamp =:= At
                ->
                    ?assertNotEqual(
                        nomatch,
                        binary:match(
                            Sql,
                            <<"(m.organization_id,m.workspace_id,m.id,m.conversation_id) = ($1,$2,$4,$8)">>
                        )
                    ),
                    ?assertNotEqual(nomatch, binary:match(Sql, <<"acked_at > EXCLUDED.acked_at">>)),
                    ?assertNotEqual(
                        nomatch, binary:match(Sql, <<"to_timestamp($7::double precision/1000)">>)
                    ),
                    assert_binding(Ref, Contact),
                    ?assertEqual(delivery_marker(Ref, Device, Stamp), get(active_marker)),
                    case get(projection_state) of
                        initial -> {ok, 1, [{Id}]};
                        second_device when Device =:= <<"macos-qa">> -> {ok, 1, [{Id}]};
                        _ -> {ok, 0, []}
                    end
                end},
                {query, 3, fun
                    (
                        conn,
                        <<"SELECT set_config('imboy.cs_journal_verified_ack_projection',$1,true) AS scope">>,
                        [Marker]
                    ) ->
                        put(active_marker, Marker),
                        {ok, [#{<<"scope">> => Marker}]};
                    (conn, Sql, [9, 10, 13, Ref, <<"xiaomi-qa">>, Stamp, 12, Contact]) when
                        Stamp =:= At
                    ->
                        ?assertNotEqual(
                            nomatch,
                            binary:match(Sql, <<"d.recipient_ref = $4 AND d.device_id = $5">>)
                        ),
                        assert_binding(Ref, Contact),
                        case get(projection_state) of
                            duplicate -> {ok, [#{<<"id">> => 11}]};
                            _ -> {ok, []}
                        end
                end}
            ]}
        ],
        fun() ->
            Project = fun(Fact) -> eb_pg_store:project_delivery_ack_in(conn, 9, 10, Fact) end,
            put(projection_state, initial),
            ?assertEqual(ok, Project(Base)),
            ?assertEqual(<<>>, get(active_marker)),
            put(projection_state, duplicate),
            ?assertEqual(ok, Project(Base)),
            put(projection_state, second_device),
            ?assertEqual(ok, Project(Base#{id := 15, device_id := <<"macos-qa">>})),
            put(projection_state, initial),
            ?assertEqual(ok, Project(Base#{id := 16, recipient := {identity, 16}})),
            put(projection_state, wrong_target),
            ?assertThrow(
                {rollback, {enterprise_delivery_ack_projection_failed, ack_message_not_in_scope}},
                Project(Base)
            ),
            ?assertThrow(
                {rollback, {enterprise_delivery_ack_projection_failed, invalid_ack}},
                Project(Base#{device_id := <<>>})
            ),
            ?assertEqual(5, meck:num_calls(elib_pg, execute, 3))
        end
    ).

assert_binding(<<"contact:14">>, 14) -> ok;
assert_binding(<<"identity:16">>, null) -> ok.

delivery_marker(Ref, Device, Stamp) ->
    Hash = fun(Bytes) -> binary:encode_hex(crypto:hash(sha256, Bytes), lowercase) end,
    <<"9:10:12:13:", (Hash(Ref))/binary, ":", (Hash(Device))/binary, ":",
        (integer_to_binary(Stamp))/binary>>.
