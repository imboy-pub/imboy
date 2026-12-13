-module(enterprise_message_id_tests).
-include_lib("eunit/include/eunit.hrl").
-include("eunit_setup.hrl").

%% Guard undeclared DB/entity calls in a fresh peer without application startup.
-define(PURE_MOCKS(Configs, Test),
    {timeout, 45, fun() ->
        pure_mock_fixture:run(fun() -> pure_mock_fixture:with_mocks(Configs, Test) end)
    end}
).

%% OA 业务 msg_id 与消息行 ID 分离，origin/审计/响应不得重新发号。
%% OA business IDs are UUIDv7; origin, audit, and response share the accepted ID.
oa_direct_and_group_preserve_business_id_test_() ->
    ?PURE_MOCKS(
        [
            {enterprise_message_repo, [
                {'find_active_principal_tx', 2, fun(_, 10) -> {ok, 10} end},
                {'insert_direct_tx', 6, fun(_, _, 10, 20, <<"text">>, _) -> {ok, 71} end},
                {'insert_group_tx', 6, fun(_, _, 10, 30, <<"text">>, _) -> {ok, 72} end},
                {'insert_audit_tx', 4, fun(_, _, _, _) -> {ok, 81} end}
            ]},
            {enterprise_external_identity_repo, [
                {'resolve_tx', 4, fun(_, 1, 2, [<<"recipient">>]) ->
                    {ok, [#{<<"user_id">> => 20}]}
                end}
            ]},
            {enterprise_org_member_repo, [
                {'find_membership_with_user_tx', 3, fun(_, 1, 20) ->
                    {ok, #{
                        <<"member_status">> => <<"active">>,
                        <<"account_type">> => 0,
                        <<"user_status">> => 1
                    }}
                end}
            ]},
            {enterprise_group_repo, [
                {'find_group_in_org_tx', 3, fun(_, 1, 30) ->
                    {ok, #{<<"workspace_id">> => 40}}
                end},
                {'find_workspace_in_org_tx', 3, fun(_, 1, 40) ->
                    {ok, #{<<"status">> => <<"active">>}}
                end}
            ]},
            {channel_repo, [
                {'internal_find_tx', 3, fun(_, 1, 50) -> {ok, #{<<"workspace_id">> => 40}} end}
            ]},
            {enterprise_channel_message_repo, [
                {'insert_tx', 7, fun(_, 50, 1, 10, _, <<"text">>, _) -> {ok, 73} end}
            ]},
            {enterprise_message_origin_repo, [
                {'insert_tx', 8, fun(_, _, _, _, _, _, _, _) -> {ok, #{}} end}
            ]},
            {enterprise_webhook_logic, [
                {'emit_event_tx', 4, fun(_, _, _, _) -> ok end}
            ]},
            {enterprise_application_usage_repo, [
                {'bump_tx', 4, fun(_, _, _, _) -> ok end}
            ]}
        ],
        fun() ->
            Ctx = #{organization_id => 1, application_id => 2, principal_user_id => 10},
            Input = #{
                sender_mode => <<"application">>,
                msg_type => <<"text">>,
                content => <<"hello">>,
                recipient_user_id => <<"recipient">>
            },
            ?assertMatch(
                {ok, #{
                    group_id := 30, workspace_id := 40, sender_uid := 10, msg_type := <<"text">>
                }},
                enterprise_message_logic:prepare_group_tx(test_conn, Ctx, 30, Input)
            ),
            ?assertMatch(
                {ok, #{channel_id := 50, sender_uid := 10, msg_type := <<"text">>}},
                enterprise_channel_message_logic:prepare_channel_tx(test_conn, Ctx, 50, Input)
            ),
            ?assertEqual(0, meck:num_calls(enterprise_message_repo, insert_group_tx, '_')),
            ?assertEqual(0, meck:num_calls(enterprise_channel_message_repo, insert_tx, '_')),
            {ok, Direct} = enterprise_message_logic:direct_tx(test_conn, Ctx, Input),
            {ok, Group} = enterprise_message_logic:group_tx(test_conn, Ctx, 30, Input),
            {ok, Channel} = enterprise_channel_message_logic:channel_tx(test_conn, Ctx, 50, Input),
            DirectId = maps:get(<<"msg_id">>, Direct),
            GroupId = maps:get(<<"msg_id">>, Group),
            ?assertNotEqual(DirectId, GroupId),
            lists:foreach(
                fun({Result, Kind, RowId}) ->
                    Id = maps:get(<<"msg_id">>, Result),
                    ?assertEqual(36, byte_size(Id)),
                    ?assertMatch(
                        {match, _},
                        re:run(
                            Id,
                            <<"^[0-9a-f]{8}-[0-9a-f]{4}-7[0-9a-f]{3}-[89ab][0-9a-f]{3}-[0-9a-f]{12}$">>
                        )
                    ),
                    ?assertEqual(RowId, maps:get(<<"webhook_resource_id">>, Result)),
                    ?assert(
                        meck:called(
                            enterprise_message_origin_repo,
                            insert_tx,
                            [test_conn, Kind, 1, 2, application, undefined, RowId, Id]
                        )
                    )
                end,
                [{Direct, direct, 71}, {Group, group, 72}, {Channel, channel, 73}]
            ),
            ?assert(
                meck:called(
                    enterprise_message_repo,
                    insert_direct_tx,
                    [test_conn, DirectId, 10, 20, <<"text">>, '_']
                )
            ),
            ?assert(
                meck:called(
                    enterprise_message_repo,
                    insert_group_tx,
                    [test_conn, GroupId, 10, 30, <<"text">>, '_']
                )
            ),
            AuditIds = [
                maps:get(<<"msg_id">>, Detail)
             || {_, {_, insert_audit_tx, [_, _, _, Detail]}, _} <-
                    meck:history(enterprise_message_repo)
            ],
            ?assertEqual([DirectId, GroupId, maps:get(<<"msg_id">>, Channel)], AuditIds)
        end
    ).

%% §3c 辅助函数下沉最小断言：Conn 透传 + 宽松降级 + null 语义
%%（handler 改道后原链路等价；mock 未命中子句兜底 {error, not_found}）。
with_principal_tx_passthrough_test_() ->
    ?PURE_MOCKS(
        [
            {enterprise_application_repo, [
                {'find_tx', 3, fun
                    (test_conn, 1, 2) -> {ok, #{<<"principal_user_id">> => 10}};
                    (_, _, _) -> {error, not_found}
                end}
            ]}
        ],
        fun() ->
            Ctx = #{organization_id => 1, application_id => 2},
            %% 命中：principal 注入
            ?assertEqual(
                #{organization_id => 1, application_id => 2, principal_user_id => 10},
                enterprise_message_logic:with_principal_tx(test_conn, Ctx)
            ),
            ?assert(meck:called(enterprise_application_repo, find_tx, [test_conn, 1, 2])),
            %% 失败宽松降级：返回原 Ctx 不注入
            ?assertEqual(
                #{organization_id => 9, application_id => 8},
                enterprise_message_logic:with_principal_tx(
                    test_conn, #{organization_id => 9, application_id => 8}
                )
            )
        end
    ).

fetch_row_id_tx_semantics_test_() ->
    ?PURE_MOCKS(
        [
            {enterprise_message_repo, [
                {'find_direct_tx', 2, fun
                    (test_conn, <<"m1">>) -> {ok, #{<<"id">> => 71}};
                    (_, _) -> {error, not_found}
                end},
                {'find_group_tx', 2, fun
                    (test_conn, <<"m2">>) -> {ok, #{<<"id">> => 72}};
                    (_, _) -> {error, not_found}
                end}
            ]}
        ],
        fun() ->
            %% c2c/c2g 命中 → 行 id；未命中 → null（不致命）
            ?assertEqual(
                71, enterprise_message_logic:fetch_row_id_tx(test_conn, <<"msg_c2c">>, <<"m1">>)
            ),
            ?assertEqual(
                72, enterprise_message_logic:fetch_row_id_tx(test_conn, <<"msg_c2g">>, <<"m2">>)
            ),
            ?assertEqual(
                null, enterprise_message_logic:fetch_row_id_tx(test_conn, <<"msg_c2c">>, <<"none">>)
            )
        end
    ).

origin_lookup_preserves_database_errors_test_() ->
    ?PURE_MOCKS(
        [
            {elib_pg, [
                {'query', 3, fun
                    (test_conn, _, [<<"known">>]) -> {ok, [#{<<"msg_id">> => <<"known">>}]};
                    (test_conn, _, [<<"missing">>]) -> {ok, []};
                    (test_conn, _, [<<"db-error">>]) -> {error, connection_lost}
                end}
            ]}
        ],
        fun() ->
            ?assertEqual(
                {ok, #{<<"msg_id">> => <<"known">>}},
                enterprise_message_origin_repo:find_by_msg_id_tx(test_conn, <<"known">>)
            ),
            ?assertEqual(
                {error, not_found},
                enterprise_message_origin_repo:find_by_msg_id_tx(test_conn, <<"missing">>)
            ),
            ?assertEqual(
                {error, connection_lost},
                enterprise_message_origin_repo:find_by_msg_id_tx(test_conn, <<"db-error">>)
            )
        end
    ).

origin_lookup_failure_preserves_receipt_flow_test_() ->
    ?PURE_MOCKS(
        [
            {elib_pg, [
                {'with_tx', 1, fun(Fun) -> Fun(test_conn) end},
                {'query', 3, fun(test_conn, _, [<<"db-error">>]) ->
                    {error, connection_lost}
                end}
            ]},
            {elib_log, [
                {'internal_log', 5, fun(warning, _, [connection_lost], _, _) -> ok end}
            ]},
            {enterprise_application_repo, []},
            {enterprise_webhook_repo, []}
        ],
        fun() ->
            ?assertEqual(
                ok, enterprise_webhook_logic:emit_delivered_for(<<"msg_c2c">>, <<"db-error">>)
            ),
            ?assertEqual(ok, enterprise_webhook_logic:emit_read_for([<<"db-error">>])),
            ?assertEqual(2, meck:num_calls(elib_pg, query, 3)),
            ?assertEqual(2, meck:num_calls(elib_log, internal_log, 5))
        end
    ).

card_urls_reject_non_binary_input_test() ->
    Ctx = #{organization_id => 1, application_id => 2},
    lists:foreach(
        fun(Type) ->
            Input = #{
                msg_type => Type,
                title => <<"A card">>,
                action_type => <<"open">>,
                url => 123
            },
            ?assertEqual(
                {error, {<<"invalid_request">>, {invalid_field, <<"url">>}}},
                enterprise_message_logic:build_payload(test_conn, Ctx, Input, <<"application">>, 10)
            )
        end,
        [<<"link_card">>, <<"business_action_card">>]
    ).

wal_read_stages_stable_outbox_id_without_transport_test_() ->
    ?PURE_MOCKS(
        [
            {enterprise_message_origin_repo, [
                {find_direct_read_origin_tx, 4, fun
                    (test_conn, <<"owned">>, 11, 12) ->
                        {ok, #{
                            <<"organization_id">> => 1,
                            <<"application_id">> => 2,
                            <<"msg_row_id">> => 3
                        }};
                    (test_conn, <<"human">>, 11, 12) ->
                        {error, not_found};
                    (test_conn, <<"pending">>, 11, 12) ->
                        {error, read_target_not_projected};
                    (test_conn, <<"late">>, 11, 12) ->
                        case get(origin_has_landed) of
                            true ->
                                {ok, #{
                                    <<"organization_id">> => 1,
                                    <<"application_id">> => 2,
                                    <<"msg_row_id">> => 3
                                }};
                            _ ->
                                {error, read_target_not_projected}
                        end;
                    (test_conn, <<"unavailable">>, 11, 12) ->
                        {error, connection_lost}
                end}
            ]},
            {enterprise_application_repo, [
                {find_tx, 3, fun(test_conn, 1, 2) ->
                    {ok, #{<<"principal_user_id">> => 4}}
                end}
            ]},
            {enterprise_webhook_repo, [
                {find_bot_config_tx, 2, fun(test_conn, 4) ->
                    {ok, #{
                        <<"status">> => 1,
                        <<"events">> => <<"[\"message.enterprise.read\"]">>,
                        <<"webhook_url">> => <<"https://example.invalid/webhook">>
                    }}
                end},
                {delivery_bot_id, 1, fun(4) -> <<"enterprise-test">> end},
                {insert_delivery_tx, 2, fun(test_conn, Delivery) ->
                    self() ! {read_delivery, maps:get(idempotency_key, Delivery)},
                    {ok, inserted}
                end}
            ]},
            {bot_webhook_guard, [
                {validate_and_pin, 1, fun(_) ->
                    {ok, #{host => <<"example.invalid">>, ip => {192, 0, 2, 1}}}
                end}
            ]},
            {elib_metric, [{increment, 3, fun(_, _, _) -> ok end}]}
        ],
        fun() ->
            ?assertEqual(
                {error, read_target_not_projected},
                msg_journal_enterprise_read_stage:stage_read_tx(
                    test_conn, <<"wal-1">>, [<<"pending">>], 11, 12
                )
            ),
            ?assertEqual(
                ok,
                msg_journal_enterprise_read_stage:stage_read_tx(
                    test_conn, <<"wal-1">>, [<<"pending">>], 11, 12, fun(<<"pending">>) ->
                        drained
                    end
                )
            ),
            ok = msg_journal_enterprise_read_stage:stage_read_tx(
                test_conn, <<"wal-1">>, [<<"human">>, <<"owned">>], 11, 12
            ),
            ok = msg_journal_enterprise_read_stage:stage_read_tx(
                test_conn, <<"wal-1">>, [<<"owned">>], 11, 12
            ),
            First =
                receive
                    {read_delivery, A} -> A
                after 500 -> error(first_delivery_missing)
                end,
            Second =
                receive
                    {read_delivery, B} -> B
                after 500 -> error(second_delivery_missing)
                end,
            ?assertEqual(First, Second),
            ?assertEqual(2, meck:num_calls(enterprise_webhook_repo, insert_delivery_tx, 2)),
            ok = msg_journal_enterprise_read_stage:stage_read_tx(
                test_conn,
                <<"wal-1">>,
                [<<"late">>],
                11,
                12,
                fun(<<"late">>) ->
                    put(origin_has_landed, true),
                    drained
                end
            ),
            erase(origin_has_landed),
            ?assertEqual(3, meck:num_calls(enterprise_webhook_repo, insert_delivery_tx, 2)),
            ?assertEqual(
                {error, connection_lost},
                msg_journal_enterprise_read_stage:stage_read_tx(
                    test_conn, <<"wal-1">>, [<<"unavailable">>], 11, 12
                )
            )
        end
    ).
