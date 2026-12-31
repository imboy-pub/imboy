-module(msg_s2c_offline_storage_tests).
-include_lib("eunit/include/eunit.hrl").

storage_failure_is_not_an_empty_page_test_() ->
    [
        {Label ++ " " ++ binary_to_list(Did), fun() ->
            check_offline_response(Did, Body, Count, Status, Total)
        end}
     || Did <- [<<"device-b">>, <<>>],
        {Label, Body, Count, Status, Total} <- [
            {"read failure", {error, unavailable}, {ok, [#{<<"count">> => 7}]}, 503, 0},
            {"count failure", {ok, []}, {error, unavailable}, 503, 0},
            {"both failures", {error, unavailable}, {error, unavailable}, 503, 0},
            {"healthy empty page", {ok, []}, {ok, [#{<<"count">> => 0}]}, 200, 0}
        ]
    ].

check_offline_response(Did, Body, Count, Status, Total) ->
    pure_mock_fixture:run(fun() ->
        pure_mock_fixture:with_mocks(
            [
                {elib_pg, [{query, 2, fun(Sql, _) -> query_result(Sql, Body, Count) end}]},
                {msg_c2g_ds, [
                    {count_unread_timeline_since, 2, 0},
                    {read_msg, 3, []}
                ]},
                {msg_c2c_ds, [
                    {read_offline_page, 4, []},
                    {count_offline_pending, 3, 0},
                    {pg_committed_seq, 1, 0}
                ]}
            ],
            fun() ->
                Req = #{
                    pid => self(),
                    streamid => 1,
                    method => <<"GET">>,
                    qs => <<"did=", Did/binary, "&limit=2">>,
                    headers => #{}
                },
                ?assertEqual([], msg_s2c_ds:read_msg_for_device(71002, Did, 2, undefined)),
                _ = msg_handler:offline(Req, #{current_uid => 71002, current_did => Did}),
                receive
                    {{_, 1}, {response, Status, _, Json}} ->
                        assert_response(Status, Total, jsone:decode(Json))
                after 1000 ->
                    error({missing_offline_response, Status})
                end
            end
        )
    end).

query_result(Sql, Body, Count) ->
    case {binary:match(Sql, <<"count(*) as count">>), binary:match(Sql, <<"max(conv_seq)">>)} of
        {{_, _}, _} -> Count;
        {_, {_, _}} -> {ok, [#{<<"max_seq">> => 520}]};
        _ -> Body
    end.

assert_response(503, _, Response) ->
    ?assertMatch(#{<<"code">> := 503}, Response);
assert_response(200, Total, Response) ->
    ?assertMatch(
        #{
            <<"code">> := 0,
            <<"payload">> := #{
                <<"s2c">> := #{
                    <<"list">> := [],
                    <<"has_more">> := false,
                    <<"total">> := Total
                }
            }
        },
        Response
    ).

delivery_authority_failure_must_not_ack_test() ->
    check_delivery_failure({error, unavailable}, s2c_delivery_authority, 0).

denied_delivery_marker_failure_is_retryable_test() ->
    check_delivery_failure({ok, false}, s2c_delivery_marker, 1).

check_delivery_failure(Authority, Expected, Marks) ->
    pure_mock_fixture:run(fun() ->
        Did = <<"device-b">>,
        Row = #{<<"msg_id">> => <<"s2c-probe">>, <<"payload">> => #{}},
        pure_mock_fixture:with_mocks(
            [
                {msg_s2c_repo, [{read_msg, 4, {ok, [Row]}}]},
                {micro_community_access_ds, [{delivery_allowed_strict, 2, Authority}]},
                {msg_delivery_repo, [
                    {pending_filter, 3, <<>>},
                    {mark_acked_batch, 4, {error, unavailable}}
                ]}
            ],
            fun() ->
                ?assertError(
                    {offline_read_failed, Expected},
                    msg_s2c_ds:read_offline_page(71002, Did, 2, undefined)
                ),
                ?assertEqual(Marks, meck:num_calls(msg_delivery_repo, mark_acked_batch, '_')),
                ?assertEqual([], msg_s2c_ds:read_msg_for_device(71002, Did, 2, undefined))
            end
        )
    end).

denied_first_page_advances_after_device_marker_test_() ->
    [fun() -> check_first_page_advance(Marked) end || Marked <- [0, 1]].

check_first_page_advance(Marked) ->
    pure_mock_fixture:run(fun() ->
        Did = <<"device-b">>,
        Denied = #{<<"msg_id">> => <<"denied">>, <<"payload">> => #{}},
        Visible = #{<<"msg_id">> => <<"visible">>, <<"payload">> => #{}},
        pure_mock_fixture:with_mocks(
            [
                {msg_s2c_repo, [
                    {read_msg, 4, fun(_, _, _, _) ->
                        case get(denied_page_marked) of
                            true -> {ok, [Visible]};
                            _ -> {ok, [Denied]}
                        end
                    end}
                ]},
                {micro_community_access_ds, [
                    {delivery_allowed_strict, 2, fun(_, #{<<"id">> := Id}) ->
                        {ok, Id =:= <<"visible">>}
                    end}
                ]},
                {msg_delivery_repo, [
                    {pending_filter, 3, <<>>},
                    {mark_acked_batch, 4, fun(<<"s2c">>, [<<"denied">>], 71002, Device) when
                        Device =:= Did
                    ->
                        put(denied_page_marked, true),
                        {ok, Marked}
                    end}
                ]}
            ],
            fun() ->
                ?assertMatch(
                    [#{<<"id">> := <<"visible">>}],
                    msg_s2c_ds:read_offline_page(71002, Did, 1, undefined)
                ),
                ?assertEqual(2, meck:num_calls(msg_s2c_repo, read_msg, '_'))
            end
        )
    end).

fully_denied_scan_limit_is_retryable_test() ->
    pure_mock_fixture:run(fun() ->
        put(marked_count, 0),
        pure_mock_fixture:with_mocks(
            [
                {msg_s2c_repo, [
                    {read_msg, 4, fun(_, _, _, _) ->
                        Id = integer_to_binary(get(marked_count)),
                        {ok, [#{<<"msg_id">> => Id, <<"payload">> => #{}}]}
                    end}
                ]},
                {micro_community_access_ds, [{delivery_allowed_strict, 2, {ok, false}}]},
                {msg_delivery_repo, [
                    {pending_filter, 3, <<>>},
                    {mark_acked_batch, 4, fun(_, [Id], _, _) ->
                        Marked = get(marked_count),
                        ?assertEqual(integer_to_binary(Marked), Id),
                        put(marked_count, Marked + 1),
                        {ok, 1}
                    end}
                ]}
            ],
            fun() ->
                ?assertError(
                    {offline_read_failed, s2c_filtered_page_limit},
                    msg_s2c_ds:read_offline_page(71002, <<"device-b">>, 1, undefined)
                ),
                ?assertEqual(4, meck:num_calls(msg_s2c_repo, read_msg, '_')),
                ?assertEqual(4, get(marked_count))
            end
        )
    end).

delete_receipt_fence_test() ->
    pure_mock_fixture:run(fun delete_receipt_fence_case/0).

delete_receipt_fence_case() ->
    Tenant = <<"offline-fixture">>,
    Prior = application:get_env(imboy, journal_lease_tenant),
    ok = application:set_env(imboy, journal_lease_tenant, {dedicated, Tenant}),
    try
        Partition = imboy_journal_s2c_delete:receipt_partition(Tenant, 21),
        Row = #{
            <<"id">> => <<"s2c-", (binary:copy(<<"a">>, 32))/binary>>,
            <<"action">> => <<"C2G_DEL_EVERYONE">>
        },
        Read = fun() -> messaging_logic:offline_s2c_section(21, <<"device">>, 10, 0) end,
        Prefix = fun(Position) ->
            {ok, [#{
                <<"phase">> => <<"UNREGISTERED">>,
                <<"committed_p">> => Position,
                <<"generation">> => 0,
                <<"lease_valid">> => false
            }]}
        end,
        OwnerStatus = fun(Sql, [<<"postgres-projector-v1">>, P]) when P =:= Partition ->
            ?assertNotEqual(nomatch, binary:match(Sql, <<"fn_msg_journal_owner_status">>)),
            Prefix(3)
        end,
        pure_mock_fixture:with_mocks(
            [
                {elib_pg, [{query, 2, OwnerStatus}]},
                {msg_s2c_ds, [{read_offline_page, 4, [Row]}, {count_offline_pending, 3, 0}]},
                {imboy_journal, [
                    {partition_head, 2, fun(P, _) when P =:= Partition -> {ok, {{8, 1}, 4}, node()}
                    end},
                    {checkpoint_position, 2, {ok, {{9, 1}, 3}, node()}}
                ]}
            ],
            fun() ->
                ?assertError({offline_read_failed, s2c_ack_projection_pending}, Read()),
                meck:expect(imboy_journal, checkpoint_position, 2, {error, timeout}),
                ?assertError({offline_read_failed, s2c_ack_projection_pending}, Read()),
                meck:expect(imboy_journal, checkpoint_position, 2, {ok, {{10, 1}, 4}, node()}),
                %% Journal is current, but PG still has the previous prefix.
                ?assertError({offline_read_failed, s2c_ack_projection_pending}, Read()),
                ?assertEqual(1, meck:num_calls(elib_pg, query, 2)),
                meck:expect(elib_pg, query, fun(Sql, Params) ->
                    OwnerStatus(Sql, Params),
                    Prefix(4)
                end),
                meck:expect(msg_s2c_ds, read_offline_page, 4, meck:seq([[Row], []])),
                ?assertMatch(#{<<"list">> := [], <<"has_more">> := false}, Read())
            end
        )
    after
        case Prior of
            undefined -> application:unset_env(imboy, journal_lease_tenant);
            {ok, Value} -> application:set_env(imboy, journal_lease_tenant, Value)
        end
    end.
