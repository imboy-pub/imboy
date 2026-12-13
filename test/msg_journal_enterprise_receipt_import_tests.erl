-module(msg_journal_enterprise_receipt_import_tests).
-include_lib("eunit/include/eunit.hrl").

resume_checks_pg_count_and_matches_ra_offset_test() ->
    with_cutover(fun() ->
        [A, B] = Rows = [row(<<"a">>), row(<<"b">>)],
        [First, Last] = lists:sort([converted(A), converted(B)]),
        Key = maps:get(key, First),
        Digest = imboy_journal_enterprise_receipt_cutover:digest_rows([First, Last]),
        meck:expect(enterprise_receipt_snapshot_repo, state, fun(conn) ->
            {ok, #{epoch => 11, total => 2}}
        end),
        meck:expect(enterprise_receipt_snapshot_repo, page, fun
            (conn, 11, start, 2) -> {ok, Rows, {3, <<"application">>, 7, <<"b">>}};
            (conn, 11, Cursor, 1) -> {ok, [], Cursor}
        end),
        meck:expect(imboy_journal, enterprise_receipt_cutover, fun
            (<<"test">>, status, _) ->
                case get(receipt_import_status) of
                    undefined -> {ok, {importing, 11, 2, 1, Key, Digest}, node_a};
                    ready -> {ok, {ready, 11, 2, Digest}, node_a}
                end;
            (<<"test">>, {import, 11, 1, [BatchRow]}, _) when BatchRow =:= Last -> {ok, ok, node_a};
            (<<"test">>, {ready, 11}, _) ->
                put(receipt_import_status, ready),
                {ok, ok, node_a}
        end),
        meck:expect(enterprise_receipt_snapshot_repo, seal, [conn, 11, 2, Digest], ok),
        ?assertEqual(ok, msg_journal_enterprise_receipt_import:resume(conn, 5000)),
        ?assert(
            meck:called(imboy_journal, enterprise_receipt_cutover, [
                <<"test">>, {import, 11, 1, [Last]}, '_'
            ])
        ),
        erase(receipt_import_status)
    end).

incomplete_snapshot_never_starts_import_test() ->
    with_cutover(fun() ->
        meck:expect(enterprise_receipt_snapshot_repo, state, fun(conn) ->
            {ok, #{epoch => 11, total => 2}}
        end),
        meck:expect(enterprise_receipt_snapshot_repo, page, fun(conn, 11, start, 2) ->
            {ok, [], start}
        end),
        meck:expect(imboy_journal, enterprise_receipt_cutover, fun(<<"test">>, status, _) ->
            {ok, missing, node_a}
        end),
        ?assertEqual(
            {error, security_gate_closed}, msg_journal_enterprise_receipt_import:resume(conn, 5000)
        ),
        ?assertEqual(1, length(meck:history(imboy_journal)))
    end).

resume_rejects_changed_payload_at_same_key_test() ->
    with_cutover(fun() ->
        Row = row(<<"a">>),
        OriginalDigest = imboy_journal_enterprise_receipt_cutover:digest_rows([converted(Row)]),
        Key = maps:get(key, converted(Row)),
        Changed = Row#{<<"request_digest">> := binary:copy(<<"2">>, 64)},
        Cursor = {3, <<"application">>, 7, <<"a">>},
        meck:expect(
            enterprise_receipt_snapshot_repo,
            state,
            fun(conn) -> {ok, #{epoch => 11, total => 1}} end
        ),
        meck:expect(enterprise_receipt_snapshot_repo, page, fun
            (conn, 11, start, 1) -> {ok, [Changed], Cursor};
            (conn, 11, After, 1) -> {ok, [], After}
        end),
        meck:expect(
            imboy_journal,
            enterprise_receipt_cutover,
            fun(<<"test">>, status, _) ->
                {ok, {importing, 11, 1, 1, Key, OriginalDigest}, node_a}
            end
        ),
        ?assertEqual(
            {error, security_gate_closed}, msg_journal_enterprise_receipt_import:resume(conn, 5000)
        ),
        ?assertEqual(1, length(meck:history(imboy_journal)))
    end).

ready_with_different_snapshot_count_is_rejected_test() ->
    with_cutover(fun() ->
        meck:expect(enterprise_receipt_snapshot_repo, state, fun(conn) ->
            {ok, #{epoch => 11, total => 2}}
        end),
        meck:expect(
            imboy_journal,
            enterprise_receipt_cutover,
            fun(<<"test">>, status, _) -> {ok, {ready, 11, 0, <<0:256>>}, node_a} end
        ),
        ?assertEqual(
            {error, security_gate_closed}, msg_journal_enterprise_receipt_import:resume(conn, 5000)
        )
    end).

ready_digest_does_not_reopen_sealed_snapshot_test() ->
    with_cutover(fun() ->
        meck:expect(
            enterprise_receipt_snapshot_repo,
            state,
            fun(conn) -> {ok, #{epoch => 11, total => 2, sealed_digest => <<3:256>>}} end
        ),
        meck:expect(
            imboy_journal,
            enterprise_receipt_cutover,
            fun(<<"test">>, status, _) -> {ok, {ready, 11, 2, <<4:256>>}, node_a} end
        ),
        ?assertEqual(
            {error, security_gate_closed}, msg_journal_enterprise_receipt_import:resume(conn, 5000)
        ),
        ?assertEqual(1, length(meck:history(enterprise_receipt_snapshot_repo)))
    end).

row(Key) ->
    #{
        <<"organization_id">> => 3,
        <<"source_kind">> => <<"application">>,
        <<"source_id">> => 7,
        <<"idempotency_key">> => Key,
        <<"request_digest">> => binary:copy(<<"1">>, 64),
        <<"expires_at_ms">> => 5678,
        <<"resource_type">> => <<"enterprise_webhook_config">>
    }.

converted(Row) ->
    {ok, Payload} = msg_journal_enterprise_idempotency:prepare_pg_occupancy(Row),
    Payload.

with_cutover(Test) ->
    Previous = application:get_env(imboy, journal_lease_tenant),
    ok = application:set_env(imboy, journal_lease_tenant, {dedicated, <<"test">>}),
    meck:new([enterprise_receipt_snapshot_repo, imboy_journal], [non_strict]),
    try
        Test()
    after
        meck:unload([enterprise_receipt_snapshot_repo, imboy_journal]),
        case Previous of
            undefined -> application:unset_env(imboy, journal_lease_tenant);
            {ok, Value} -> application:set_env(imboy, journal_lease_tenant, Value)
        end
    end.
