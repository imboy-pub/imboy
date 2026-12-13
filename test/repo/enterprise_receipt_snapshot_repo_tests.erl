-module(enterprise_receipt_snapshot_repo_tests).
-include_lib("eunit/include/eunit.hrl").

-define(GATE_CLOSED, {error, security_gate_closed}).

snapshot_state_requires_authoritative_marker_test() ->
    with_pg(fun() ->
        meck:expect(elib_pg, query, fun(conn, _, []) ->
            {ok, [#{<<"epoch">> => null, <<"total">> => null, <<"sealed_digest">> => null}]}
        end),
        ?assertEqual({ok, pg}, enterprise_receipt_snapshot_repo:state(conn)),
        meck:expect(elib_pg, query, fun(conn, _, []) ->
            {ok, [#{<<"epoch">> => 5, <<"total">> => 2, <<"sealed_digest">> => null}]}
        end),
        ?assertEqual({ok, #{epoch => 5, total => 2}}, enterprise_receipt_snapshot_repo:state(conn)),
        meck:expect(elib_pg, query, fun(conn, _, []) -> {ok, []} end),
        ?assertEqual(?GATE_CLOSED, enterprise_receipt_snapshot_repo:state(conn))
    end).

page_enforces_cursor_order_and_progress_test() ->
    with_pg(fun() ->
        A = row(<<"A">>),
        B = row(<<"B">>),
        meck:expect(elib_pg, query, fun(conn, _, [5, 0, <<>>, 0, <<>>, 2]) -> {ok, [A, B]} end),
        Cursor = {2, <<"application">>, 3, <<"B">>},
        ?assertEqual(
            {ok, [A, B], Cursor}, enterprise_receipt_snapshot_repo:page(conn, 5, start, 2)
        ),
        meck:expect(elib_pg, query, fun(conn, _, [5, 2, <<"application">>, 3, <<"B">>, 2]) ->
            {ok, [B]}
        end),
        ?assertEqual(?GATE_CLOSED, enterprise_receipt_snapshot_repo:page(conn, 5, Cursor, 2)),
        meck:expect(elib_pg, query, fun(conn, _, [5, 0, <<>>, 0, <<>>, 2]) -> {ok, [B, A]} end),
        ?assertEqual(?GATE_CLOSED, enterprise_receipt_snapshot_repo:page(conn, 5, start, 2))
    end).

row(Key) ->
    #{
        <<"organization_id">> => 2,
        <<"source_kind">> => <<"application">>,
        <<"source_id">> => 3,
        <<"idempotency_key">> => Key
    }.

with_pg(Test) ->
    meck:new(elib_pg, [non_strict]),
    try
        Test()
    after
        meck:unload(elib_pg)
    end.

message_origin_uses_formal_sender_and_target_test() ->
    with_pg(fun() ->
        Row = #{
            <<"organization_id">> => 2,
            <<"source_kind">> => <<"application">>,
            <<"source_id">> => 3,
            <<"resource_type">> => <<"enterprise_message">>,
            <<"resource_id">> => 23,
            <<"response_body">> =>
                <<"{\"msg_id\":\"original\",\"sender_user_id\":999,\"to_id\":888}">>
        },
        Formal = #{<<"kind">> => <<"direct">>, <<"actor">> => 10, <<"target">> => 20},
        Params = [2, <<"application">>, 3, <<"enterprise_message">>, 23, <<"original">>],
        meck:expect(
            elib_pg,
            query,
            [conn, '_', Params],
            meck:seq([
                {ok, [Formal]}, {ok, [Formal]}, {ok, [Formal, Formal]}, {ok, []}
            ])
        ),
        ?assertEqual(
            {ok, {direct, 10, 20}}, enterprise_receipt_snapshot_repo:message_origin(conn, Row)
        ),
        ?assertEqual(
            {ok, {direct, 10, 20}},
            enterprise_receipt_snapshot_repo:message_origin(
                conn,
                Row#{
                    <<"resource_id">> := null,
                    <<"response_body">> :=
                        <<"{\"msg_id\":\"original\",\"webhook_resource_id\":23}">>
                }
            )
        ),
        ?assertEqual(
            {error, invalid_receipt_origin},
            enterprise_receipt_snapshot_repo:message_origin(conn, Row)
        ),
        ?assertEqual(
            {error, invalid_receipt_origin},
            enterprise_receipt_snapshot_repo:message_origin(conn, Row)
        ),
        ?assertEqual(
            {error, invalid_receipt_origin},
            enterprise_receipt_snapshot_repo:message_origin(
                conn, Row#{<<"response_body">> := <<"{\"x\":3}">>}
            )
        ),
        ?assertEqual(4, length(meck:history(elib_pg)))
    end).
