-module(msg_journal_c2c_projector_callback_tests).
-include_lib("eunit/include/eunit.hrl").

%% 2026-12-10 P0：s2cdel 分区必须走墓碑投影（msg_s2c_delete_projection），
%% 只删 legacy msg_c2c 的旧路径会让 journal 落点的正文在历史里继续可见。
s2cdel_dispatches_to_tombstone_projection_test() ->
    ok = meck:new(elib_pg, [non_strict, no_link]),
    ok = meck:new(msg_s2c_delete_projection, [non_strict, no_link]),
    ok = meck:new(msg_journal_s2c_delete_projection, [non_strict, no_link]),
    Self = self(),
    Ref = make_ref(),
    ok = meck:expect(elib_pg, with_tx, 1, fun(F) -> F(fake_conn) end),
    ok = meck:expect(elib_pg, execute, 3, fun(_C, _Sql, _Params) -> {ok, 1} end),
    ok = meck:expect(
        elib_pg,
        query,
        3,
        fun(_C, Sql, _Params) ->
            case binary:match(Sql, <<"last_partition_seq">>) of
                nomatch -> {ok, [#{}, #{}]};
                _ -> {ok, [#{<<"last_partition_seq">> => 0}]}
            end
        end
    ),
    ok = meck:expect(
        msg_s2c_delete_projection,
        project,
        5,
        fun(_C, _Consumer, _P, _Seq, _Event) ->
            Self ! {Ref, tombstone_lane},
            ok
        end
    ),
    ok = meck:expect(
        msg_journal_s2c_delete_projection,
        project,
        4,
        fun(_C, _P, _Seq, _Event) ->
            Self ! {Ref, legacy_lane},
            ok
        end
    ),
    try
        Event = #{
            event_type => <<"message.s2c.delete.v1">>,
            schema_version => 1,
            event_id => <<"e1">>,
            idempotency_key => <<"e1">>,
            partition_key => <<"s2cdel:c2c:1:2">>,
            partition_seq => 1,
            payload => <<>>
        },
        ok = msg_journal_c2c_projector_callback:project_batch(
            <<"consumer">>, <<"s2cdel:c2c:1:2">>, [Event]
        ),
        ?assertEqual(
            tombstone_lane,
            receive
                {Ref, Lane} -> Lane
            after 500 -> none
            end
        ),
        ?assertNot(meck:called(msg_journal_s2c_delete_projection, project, 4, '_'))
    after
        meck:unload(msg_journal_s2c_delete_projection),
        meck:unload(msg_s2c_delete_projection),
        meck:unload(elib_pg)
    end.

s2c_receipt_replay_checks_exact_receipt_without_rewinding_checkpoint_test() ->
    pure_mock_fixture:run(fun() ->
        pure_mock_fixture:with_mocks(
            [
                {elib_pg, [
                    {with_tx, 1, fun(F) -> F(conn) end},
                    {execute, 3, fun(_, _, _) -> {ok, 1} end},
                    {query, 3, fun(_, Sql, _) ->
                        case binary:match(Sql, <<"last_partition_seq">>) of
                            nomatch -> {ok, [#{}, #{}]};
                            _ -> {ok, [#{<<"last_partition_seq">> => 2}]}
                        end
                    end}
                ]},
                {msg_journal_s2c_device_receipt, [
                    {project, 4, fun(conn, <<"s2cack:58">>, 1, #{event_id := <<"exact-ack">>}) ->
                        ok
                    end}
                ]}
            ],
            fun() ->
                Event = #{
                    event_id => <<"exact-ack">>,
                    partition_key => <<"s2cack:58">>,
                    partition_seq => 1
                },
                ?assertEqual(
                    ok,
                    msg_journal_c2c_projector_callback:project_batch(
                        <<"consumer">>, <<"s2cack:58">>, [Event]
                    )
                ),
                ?assert(
                    meck:called(
                        msg_journal_s2c_device_receipt,
                        project,
                        [conn, <<"s2cack:58">>, 1, Event]
                    )
                ),
                ?assert(
                    meck:called(elib_pg, execute, [conn, '_', [<<"consumer">>, <<"s2cack:58">>, 2]])
                )
            end
        )
    end).

enterprise_origin_projection_replays_matching_row_and_rejects_conflict_test() ->
    Payload = #{
        <<"msg_id">> => <<"enterprise-1">>,
        <<"from_id">> => 19,
        <<"to_id">> => 20,
        <<"enterprise_attribution">> => #{
            <<"organization_id">> => 3,
            <<"source_kind">> => <<"application">>,
            <<"source_id">> => 4,
            <<"sender_kind">> => <<"human">>,
            <<"row_id">> => 123
        }
    },
    Stored = #{
        <<"conversation_kind">> => <<"direct">>,
        <<"organization_id">> => 3,
        <<"application_id">> => 4,
        <<"sender_kind">> => <<"human">>,
        <<"sender_user_id">> => 19,
        <<"msg_row_id">> => 123,
        <<"origin_kind">> => <<"enterprise_application">>,
        <<"integration_system_id">> => null,
        <<"journal_projected">> => true,
        <<"journal_from_id">> => 19,
        <<"journal_to_id">> => 20
    },
    ok = meck:new(elib_pg, [non_strict, no_link]),
    try
        ok = meck:expect(elib_pg, query, fun
            (matching, _, [<<"enterprise-1">>]) -> {ok, [Stored]};
            (conflicting, _, [<<"enterprise-1">>]) -> {ok, [Stored#{<<"msg_row_id">> := 456}]};
            (missing, _, [<<"enterprise-1">>]) -> {ok, []}
        end),
        ?assertEqual(ok, enterprise_message_origin_repo:project_c2c_tx(matching, Payload, verify)),
        ?assertEqual(ok, enterprise_message_origin_repo:project_c2c_tx(matching, Payload, insert)),
        ?assertEqual(
            {error, enterprise_origin_conflict},
            enterprise_message_origin_repo:project_c2c_tx(conflicting, Payload, insert)
        ),
        ?assertEqual(
            {error, not_found},
            enterprise_message_origin_repo:project_c2c_tx(missing, Payload, verify)
        )
    after
        meck:unload(elib_pg)
    end.
