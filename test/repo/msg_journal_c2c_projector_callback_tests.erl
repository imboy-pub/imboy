-module(msg_journal_c2c_projector_callback_tests).
-include_lib("eunit/include/eunit.hrl").

%% 2026-12-10 P0：s2cdel 分区必须走墓碑投影（msg_s2c_delete_projection），
%% 只删 legacy msg_c2c 的旧路径会让 journal 落点的正文在历史里继续可见。
s2cdel_dispatches_to_tombstone_projection_test() ->
    ok = meck:new(elib_pg, [non_strict, no_link]),
    ok = meck:new(msg_s2c_delete_projection, [non_strict, no_link]),
    ok = meck:new(msg_journal_s2c_delete_projection, [non_strict, no_link]),
    Self = self(),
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
            Self ! tombstone_lane,
            ok
        end
    ),
    ok = meck:expect(
        msg_journal_s2c_delete_projection,
        project,
        4,
        fun(_C, _P, _Seq, _Event) ->
            Self ! legacy_lane,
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
                X -> X
            after 500 -> none
            end
        ),
        ?assertNot(meck:called(msg_journal_s2c_delete_projection, project, 4, '_'))
    after
        meck:unload(msg_journal_s2c_delete_projection),
        meck:unload(msg_s2c_delete_projection),
        meck:unload(elib_pg)
    end.
