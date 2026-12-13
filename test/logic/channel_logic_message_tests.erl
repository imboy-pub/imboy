-module(channel_logic_message_tests).
-include_lib("eunit/include/eunit.hrl").
-include("eunit_setup.hrl").

purchase_query_error_never_enters_channel_json_test_() ->
    ?_test(
        pure_mock_fixture:run(fun() ->
            pure_mock_fixture:with_mocks(
                [
                    {channel_ds, [
                        {find_by_id_with_price, 1, fun(_) ->
                            #{<<"id">> => 42, <<"access_type">> => 1}
                        end},
                        {find_by_custom_id, 1, fun(_) ->
                            #{<<"id">> => 42, <<"access_type">> => 1}
                        end}
                    ]},
                    {channel_order_ds, [
                        {has_purchased, 2, fun(_, _) -> {error, connection_closed} end}
                    ]}
                ],
                fun() ->
                    ?assertEqual(
                        {error, {503, <<"purchase_state_unavailable">>}},
                        channel_logic_message:get_channel(<<"42">>, 1001)
                    ),
                    ?assertEqual(
                        {error, {503, <<"purchase_state_unavailable">>}},
                        channel_logic_message:get_channel_by_custom_id(<<"paid">>, 1001)
                    )
                end
            )
        end)
    ).

channel_snapshot_storage_failure_is_retryable_test_() ->
    ?_test(
        pure_mock_fixture:run(fun() ->
            pure_mock_fixture:with_mocks(
                [
                    {channel_ds, [
                        {find_by_id_with_price, 1, fun(_) -> {error, connection_closed} end}
                    ]}
                ],
                fun() ->
                    ?assertEqual(
                        {error, {503, <<"channel_snapshot_unavailable">>}},
                        channel_logic_message:get_channel(<<"42">>, 1001)
                    )
                end
            )
        end)
    ).

channel_role_storage_failure_is_not_a_demotion_test_() ->
    ?_test(
        pure_mock_fixture:run(fun() ->
            pure_mock_fixture:with_mocks(
                [
                    {channel_ds, [{find_by_id_with_price, 1, fun(_) -> #{<<"id">> => 42} end}]},
                    {channel_admin_ds, [{get_role, 2, fun(_, _) -> {error, connection_closed} end}]}
                ],
                fun() ->
                    ?assertEqual(
                        {error, {503, <<"channel_role_unavailable">>}},
                        channel_logic_message:get_channel(<<"42">>, 1001)
                    )
                end
            )
        end)
    ).

channel_snapshot_uses_real_role_zero_and_creator_fallback_test_() ->
    ?_test(
        pure_mock_fixture:run(fun() ->
            pure_mock_fixture:with_mocks(
                [
                    {channel_ds, [
                        {find_by_id_with_price, 1, fun
                            (42) -> #{<<"id">> => 42, <<"creator_uid">> => 1001};
                            (43) -> #{}
                        end}
                    ]},
                    {channel_admin_ds, [{get_role, 2, fun(42, _) -> 0 end}]},
                    {channel_subscription_ds, [
                        {subscription_status, 2, fun(42, 1002) -> {ok, false} end}
                    ]}
                ],
                fun() ->
                    {ok, Creator} = channel_logic_message:get_channel(<<"42">>, 1001),
                    ?assertMatch(#{user_role := 3, is_subscribed := true}, Creator),
                    {ok, Other} = channel_logic_message:get_channel(<<"42">>, 1002),
                    ?assertMatch(#{user_role := 0, is_subscribed := false}, Other),
                    ?assertEqual(
                        {error, <<"频道不存在"/utf8>>},
                        channel_logic_message:get_channel(<<"43">>, 1002)
                    )
                end
            )
        end)
    ).

subscription_query_error_never_enters_channel_json_test_() ->
    ?WITH_MECKS(
        [
            {channel_ds, [
                {find_by_id_with_price, 1, fun(_) -> #{<<"id">> => 42} end},
                {find_by_custom_id, 1, fun(_) -> #{<<"id">> => 42} end},
                {find_by_id, 2, fun(_, _) -> #{<<"id">> => 42} end}
            ]},
            {channel_admin_ds, [{get_role, 2, fun(_, _) -> 0 end}]},
            {channel_subscription_ds, [
                {subscription_status, 2, fun(_, _) -> {error, connection_closed} end}
            ]}
        ],
        fun() ->
            ?assertEqual(
                {error, {503, <<"subscription_unavailable">>}},
                channel_logic_message:get_channel(<<"42">>, 1001)
            ),
            ?assertEqual(
                {error, {503, <<"subscription_unavailable">>}},
                channel_logic_message:get_channel_by_custom_id(<<"test">>, 1001)
            )
        end
    ).

purchase_query_error_blocks_message_read_and_ack_test_() ->
    [
        ?WITH_MECKS(
            [
                {channel_ds, [
                    {find_by_id, 2, fun(_, _) ->
                        #{<<"id">> => 42, <<"access_type">> => 1, <<"status">> => 1}
                    end}
                ]},
                {channel_admin_ds, [{get_role, 2, fun(_, _) -> 0 end}]},
                {channel_order_ds, [
                    {has_purchased, 2, fun(_, _) ->
                        {error, connection_closed}
                    end}
                ]},
                {channel_message_ds, [
                    {list_by_channel, 3, fun(_, _, _) ->
                        error(purchase_error_must_not_read_messages)
                    end}
                ]},
                {channel_subscription_ds, [
                    {clear_unread, 2, fun(_, _) ->
                        error(purchase_error_must_not_clear_unread)
                    end}
                ]},
                {channel_logic_notify, [
                    {notify_channel_unread_count, 3, fun(_, _, _) ->
                        error(purchase_error_must_not_notify)
                    end}
                ]}
            ],
            fun() ->
                ?assertEqual({error, <<"connection_closed">>}, Read()),
                ?assertEqual(0, meck:num_calls(channel_message_ds, list_by_channel, '_')),
                ?assertEqual(0, meck:num_calls(channel_subscription_ds, clear_unread, '_')),
                ?assertEqual(
                    0, meck:num_calls(channel_logic_notify, notify_channel_unread_count, '_')
                )
            end
        )
     || Read <- [
            fun() -> channel_logic_message:get_messages(1001, <<"42">>, 0, 10) end,
            fun() -> channel_logic_message:mark_as_read(1001, <<"42">>, <<"99">>) end
        ]
    ].

%% P1-7b：与 src/logic/channel_logic_message.erl 的 ?CHANNEL_SAFE_COLUMNS
%% 保持一致，钉住精确列清单防 <<"*">> 宽列查询回流。
-define(CHANNEL_SAFE_COLUMNS, <<
    "id,name,description,avatar,custom_id,creator_uid,subscriber_count,"
    "is_verified,tags,visibility,access_type,join_policy,created_at,updated_at"
>>).

%% @doc BUG#125 回归：editor(role=1) 退订后 is_subscribed 必须为 false，
%% 不能因 admin 表历史角色记录而恒返回 true。
get_channel_editor_unsubscribed_returns_false_test_() ->
    ?WITH_MECKS(
        [
            {channel_ds, [
                {'find_by_id_with_price', 1, fun(_ChannelId) ->
                    #{<<"id">> => 42, <<"name">> => <<"干饭"/utf8>>}
                end}
            ]},
            {channel_admin_ds, [
                {'get_role', 2, fun(_ChannelId, _Uid) -> 1 end}
            ]},
            {channel_subscription_ds, [
                {'subscription_status', 2, fun(_ChannelId, _Uid) -> {ok, false} end}
            ]}
        ],
        fun() ->
            Result = channel_logic_message:get_channel(<<"42">>, 1001),
            ?assertMatch({ok, _}, Result),
            {ok, Channel} = Result,
            ?assertEqual(false, maps:get(is_subscribed, Channel)),
            ?assertEqual(1, maps:get(user_role, Channel))
        end
    ).

%% @doc 创建者(role=3)恒为已订阅，即使 subscription 表无记录。
get_channel_creator_always_subscribed_test_() ->
    ?WITH_MECKS(
        [
            {channel_ds, [
                {'find_by_id_with_price', 1, fun(_ChannelId) ->
                    #{<<"id">> => 42, <<"name">> => <<"干饭"/utf8>>}
                end}
            ]},
            {channel_admin_ds, [
                {'get_role', 2, fun(_ChannelId, _Uid) -> 3 end}
            ]},
            {channel_subscription_ds, [
                {'subscription_status', 2, fun(_ChannelId, _Uid) -> {ok, false} end}
            ]}
        ],
        fun() ->
            Result = channel_logic_message:get_channel(<<"42">>, 1001),
            ?assertMatch({ok, _}, Result),
            {ok, Channel} = Result,
            ?assertEqual(true, maps:get(is_subscribed, Channel)),
            ?assertEqual(3, maps:get(user_role, Channel))
        end
    ).

%% @doc 普通用户(role=0)走真实订阅查询。
get_channel_role_zero_queries_subscription_test_() ->
    ?WITH_MECKS(
        [
            {channel_ds, [
                {'find_by_id_with_price', 1, fun(_ChannelId) ->
                    #{<<"id">> => 42, <<"name">> => <<"干饭"/utf8>>}
                end},
                {'find_by_id', 2, fun(_ChannelId, _Columns) ->
                    #{<<"id">> => 42}
                end}
            ]},
            {channel_admin_ds, [
                {'get_role', 2, fun(_ChannelId, _Uid) -> 0 end}
            ]},
            {channel_subscription_ds, [
                {'subscription_status', 2, fun(_ChannelId, _Uid) -> {ok, true} end}
            ]}
        ],
        fun() ->
            Result = channel_logic_message:get_channel(<<"42">>, 1001),
            ?assertMatch({ok, _}, Result),
            {ok, Channel} = Result,
            ?assertEqual(true, maps:get(is_subscribed, Channel)),
            ?assertEqual(0, maps:get(user_role, Channel))
        end
    ).

%% @doc 付费频道详情必须返回购买状态；历史订阅不能被当成内容权益。
get_paid_channel_returns_purchase_state_test_() ->
    ?WITH_MECKS(
        [
            {channel_ds, [
                {'find_by_id_with_price', 1, fun(_ChannelId) ->
                    #{
                        <<"id">> => 42,
                        <<"access_type">> => 1,
                        <<"type">> => 2,
                        <<"price">> => 990
                    }
                end},
                {'find_by_id', 2, fun(_ChannelId, _Columns) ->
                    #{<<"id">> => 42}
                end}
            ]},
            {channel_admin_ds, [
                {'get_role', 2, fun(_ChannelId, _Uid) -> 0 end}
            ]},
            {channel_subscription_ds, [
                {'subscription_status', 2, fun(_ChannelId, _Uid) -> {ok, true} end}
            ]},
            {channel_order_ds, [
                {'has_purchased', 2, fun(_ChannelId, _Uid) -> false end}
            ]}
        ],
        fun() ->
            {ok, Channel} = channel_logic_message:get_channel(<<"42">>, 1001),
            ?assertEqual(true, maps:get(is_subscribed, Channel)),
            ?assertEqual(false, maps:get(has_purchased, Channel))
        end
    ).

get_paid_channel_returns_true_for_purchased_user_test_() ->
    ?WITH_MECKS(
        [
            {channel_ds, [
                {'find_by_id_with_price', 1, fun(_ChannelId) ->
                    #{<<"id">> => 42, <<"access_type">> => 1, <<"price">> => 990}
                end},
                {'find_by_id', 2, fun(_ChannelId, _Columns) ->
                    #{<<"id">> => 42, <<"access_type">> => 1}
                end}
            ]},
            {channel_admin_ds, [
                {'get_role', 2, fun(_ChannelId, _Uid) -> 0 end}
            ]},
            {channel_subscription_ds, [
                {'subscription_status', 2, fun(_ChannelId, _Uid) -> {ok, false} end}
            ]},
            {channel_order_ds, [
                {'has_purchased', 2, fun(_ChannelId, _Uid) -> true end}
            ]}
        ],
        fun() ->
            {ok, Channel} = channel_logic_message:get_channel(<<"42">>, 1001),
            ?assertEqual(true, maps:get(has_purchased, Channel))
        end
    ).

get_paid_custom_channel_includes_price_and_purchase_state_test_() ->
    ?WITH_MECKS(
        [
            {channel_ds, [
                {'find_by_custom_id', 1, fun(<<"paid_daily">>) ->
                    #{<<"id">> => 42, <<"access_type">> => 1}
                end},
                {'find_by_id_with_price', 1, fun(42) ->
                    #{<<"id">> => 42, <<"access_type">> => 1, <<"price">> => 990}
                end},
                {'find_by_id', 2, fun(42, _Columns) ->
                    #{<<"id">> => 42, <<"access_type">> => 1}
                end}
            ]},
            {channel_admin_ds, [
                {'get_role', 2, fun(42, 1001) -> 0 end}
            ]},
            {channel_subscription_ds, [
                {'subscription_status', 2, fun(42, 1001) -> {ok, true} end}
            ]},
            {channel_order_ds, [
                {'has_purchased', 2, fun(42, 1001) -> false end}
            ]}
        ],
        fun() ->
            {ok, Channel} = channel_logic_message:get_channel_by_custom_id(
                <<"paid_daily">>,
                1001
            ),
            ?assertEqual(990, maps:get(<<"price">>, Channel)),
            ?assertEqual(false, maps:get(has_purchased, Channel))
        end
    ).

%% ===================================================================
%% update_channel/3 + custom_id（BUG#134）测试
%% ===================================================================

%% @doc BUG#134：未设过 custom_id 的频道，更新时传入 custom_id 应落库。
update_channel_custom_id_first_set_persists_test_() ->
    ?WITH_MECKS(
        [
            {channel_admin_ds, [
                {'get_role', 2, fun(_ChannelId, _Uid) -> 2 end}
            ]},
            {channel_ds, [
                {'find_by_id', 2, fun
                    (_ChannelId, <<"custom_id">>) ->
                        #{<<"id">> => 42, <<"custom_id">> => <<>>};
                    (_ChannelId, ?CHANNEL_SAFE_COLUMNS) ->
                        #{
                            <<"id">> => 42,
                            <<"name">> => <<"干饭"/utf8>>,
                            <<"custom_id">> => <<"ganfan">>
                        }
                end},
                % 真实 repo 无行时返回空 map #{}（elib_pg:one 的 Default=#{}），
                % 并非 {error, not_found}——mock 必须匹配真实形状，否则掩盖回归
                {'find_by_custom_id', 1, fun(_CustomId) -> #{} end},
                {'update', 2, fun(_ChannelId, Data) ->
                    put(captured_update, Data),
                    {ok, 1}
                end},
                {'subscriber_uids', 1, fun(_ChannelId) -> [] end}
            ]}
        ],
        fun() ->
            Result = channel_logic_message:update_channel(1001, <<"42">>, #{
                <<"name">> => <<"新名字"/utf8>>,
                <<"custom_id">> => <<"ganfan">>
            }),
            ?assertMatch({ok, _}, Result),
            Captured = get(captured_update),
            ?assertEqual(<<"ganfan">>, maps:get(<<"custom_id">>, Captured)),
            ?assertEqual(<<"新名字"/utf8>>, maps:get(<<"name">>, Captured))
        end
    ).

%% @doc BUG#134：已设过 custom_id（锁定）时再传不同值，必须忽略且整体更新仍成功。
update_channel_custom_id_locked_ignored_test_() ->
    ?WITH_MECKS(
        [
            {channel_admin_ds, [
                {'get_role', 2, fun(_ChannelId, _Uid) -> 2 end}
            ]},
            {channel_ds, [
                {'find_by_id', 2, fun
                    (_ChannelId, <<"custom_id">>) ->
                        #{<<"id">> => 42, <<"custom_id">> => <<"old_id">>};
                    (_ChannelId, ?CHANNEL_SAFE_COLUMNS) ->
                        #{
                            <<"id">> => 42,
                            <<"name">> => <<"干饭"/utf8>>,
                            <<"custom_id">> => <<"old_id">>
                        }
                end},
                {'find_by_custom_id', 1, fun(_CustomId) ->
                    erlang:error(should_not_check_uniqueness_when_locked)
                end},
                {'update', 2, fun(_ChannelId, Data) ->
                    put(captured_update, Data),
                    {ok, 1}
                end},
                {'subscriber_uids', 1, fun(_ChannelId) -> [] end}
            ]}
        ],
        fun() ->
            Result = channel_logic_message:update_channel(1001, <<"42">>, #{
                <<"name">> => <<"新名字"/utf8>>,
                <<"custom_id">> => <<"new_id">>
            }),
            ?assertMatch({ok, _}, Result),
            Captured = get(captured_update),
            ?assertEqual(false, maps:is_key(<<"custom_id">>, Captured)),
            ?assertEqual(<<"新名字"/utf8>>, maps:get(<<"name">>, Captured))
        end
    ).

%% @doc BUG#134：未设过但传入的 custom_id 已被其他频道占用，返回明确错误且不落库。
update_channel_custom_id_duplicate_returns_error_test_() ->
    ?WITH_MECKS(
        [
            {channel_admin_ds, [
                {'get_role', 2, fun(_ChannelId, _Uid) -> 2 end}
            ]},
            {channel_ds, [
                {'find_by_id', 2, fun(_ChannelId, <<"custom_id">>) ->
                    #{<<"id">> => 42, <<"custom_id">> => <<>>}
                end},
                {'find_by_custom_id', 1, fun(_CustomId) ->
                    #{<<"id">> => 99, <<"custom_id">> => <<"taken">>}
                end},
                {'update', 2, fun(_, _) ->
                    erlang:error(should_not_update_when_custom_id_duplicate)
                end}
            ]}
        ],
        fun() ->
            Result = channel_logic_message:update_channel(1001, <<"42">>, #{
                <<"custom_id">> => <<"taken">>
            }),
            ?assertEqual({error, <<"自定义ID已被使用"/utf8>>}, Result)
        end
    ).

%% @doc BUG#134：显式传入非 binary 或空 custom_id 视为格式非法，返回明确错误，
%% 不静默过滤（静默过滤正是本 bug 的失败模式）。
update_channel_custom_id_invalid_format_returns_error_test_() ->
    ?WITH_MECKS(
        [
            {channel_admin_ds, [
                {'get_role', 2, fun(_ChannelId, _Uid) -> 2 end}
            ]},
            {channel_ds, [
                {'update', 2, fun(_, _) ->
                    erlang:error(should_not_update_when_custom_id_invalid)
                end}
            ]}
        ],
        fun() ->
            Result1 = channel_logic_message:update_channel(1001, <<"42">>, #{
                <<"custom_id">> => 12345
            }),
            ?assertEqual({error, <<"自定义ID格式无效"/utf8>>}, Result1),
            Result2 = channel_logic_message:update_channel(1001, <<"42">>, #{
                <<"custom_id">> => <<>>
            }),
            ?assertEqual({error, <<"自定义ID格式无效"/utf8>>}, Result2)
        end
    ).

%% @doc 无权限（role<2）时 update_channel 行为不变。
update_channel_returns_permission_denied_for_role_below_two_test_() ->
    ?WITH_MECKS(
        [
            {channel_admin_ds, [
                {'get_role', 2, fun(_ChannelId, _Uid) -> 1 end}
            ]},
            {channel_ds, [
                {'update', 2, fun(_, _) ->
                    erlang:error(should_not_update_when_no_permission)
                end}
            ]}
        ],
        fun() ->
            Result = channel_logic_message:update_channel(1001, <<"42">>, #{
                <<"name">> => <<"新名字"/utf8>>,
                <<"custom_id">> => <<"ganfan">>
            }),
            ?assertEqual({error, <<"无权限操作"/utf8>>}, Result)
        end
    ).

%% @doc BUG#125 回归（custom_id 路径）：editor 退订后 is_subscribed 必须为 false。
get_channel_by_custom_id_editor_unsubscribed_returns_false_test_() ->
    ?WITH_MECKS(
        [
            {channel_ds, [
                {'find_by_custom_id', 1, fun(_CustomId) ->
                    #{<<"id">> => 42, <<"name">> => <<"干饭"/utf8>>}
                end}
            ]},
            {channel_admin_ds, [
                {'get_role', 2, fun(_ChannelId, _Uid) -> 1 end}
            ]},
            {channel_subscription_ds, [
                {'subscription_status', 2, fun(_ChannelId, _Uid) -> {ok, false} end}
            ]}
        ],
        fun() ->
            Result = channel_logic_message:get_channel_by_custom_id(<<"ganfan">>, 1001),
            ?assertMatch({ok, _}, Result),
            {ok, Channel} = Result,
            ?assertEqual(false, maps:get(is_subscribed, Channel)),
            ?assertEqual(1, maps:get(user_role, Channel))
        end
    ).

create_channel_custom_lookup_failure_is_closed_test_() ->
    ?WITH_MECKS(
        [
            {channel_ds, [
                {'find_by_custom_id', 1, fun(<<"synthetic-id">>) -> {error, db_down} end},
                {'create_channel', 3, fun(_, _, _) ->
                    erlang:error(should_not_create_on_lookup_error)
                end}
            ]}
        ],
        fun() ->
            ?assertEqual(
                {error, <<"db_down">>},
                channel_logic_message:create_channel(
                    1001, <<"channel">>, #{custom_id => <<"synthetic-id">>}, 20
                )
            ),
            ?assertEqual(0, meck:num_calls(channel_ds, create_channel, 3))
        end
    ).

%% TZ05 seam checks only; real PostgreSQL/HTTP tie ordering remains mandatory.
message_cursor_ties_and_microseconds_test_() ->
    At = <<"2026-10-24T01:02:03.123456Z">>,
    Rows = [#{<<"id">> => I, <<"cursor_at">> => At} || I <- lists:seq(25, 1, -1)],
    ?WITH_MECKS(
        [
            {channel_logic_common, [
                {resolve_channel_id, 1, fun(_) -> 42 end},
                {ensure_channel_content_access, 2, fun(_, _) -> ok end}
            ]},
            {channel_ds, [{list_user_reactions, 2, fun(_, _) -> {ok, []} end}]},
            {channel_message_ds, [
                {list_by_channel_page, 3, fun
                    (42, 0, 20) -> {ok, lists:sublist(Rows, 21)};
                    (42, {At0, <<"6">>}, 20) when At0 =:= At -> {ok, lists:nthtail(20, Rows)}
                end}
            ]}
        ],
        fun() ->
            {ok, #{list := First, next_cursor := Next}} =
                channel_logic_message:get_messages_page(1001, <<"42">>, <<>>, 20),
            ?assertEqual(20, length(First)),
            ?assertEqual({ok, {At, <<"6">>}}, msg_offline_cursor:decode(Next)),
            {ok, #{list := Last, next_cursor := null}} =
                channel_logic_message:get_messages_page(1001, <<"42">>, Next, 20),
            ?assertEqual(5, length(Last)),
            ?assertEqual(lists:seq(25, 1, -1), [maps:get(<<"id">>, M) || M <- First ++ Last]),
            ?assert(lists:all(fun(M) -> not maps:is_key(<<"cursor_at">>, M) end, First ++ Last))
        end
    ).

message_cursor_legacy_and_negative_test_() ->
    At = <<"2026-10-24T01:02:03.123456Z">>,
    Tokens = [
        <<"-1">>,
        <<"garbage">>,
        <<" ">>,
        binary:copy(<<"9">>, 512),
        10000000000000000000,
        msg_offline_cursor:encode({At, <<"0">>}),
        msg_offline_cursor:encode({At, <<"-1">>}),
        msg_offline_cursor:encode({At, <<"01">>}),
        msg_offline_cursor:encode({At, <<"1.0">>}),
        msg_offline_cursor:encode({At, <<"9223372036854775808">>}),
        <<"1700000000", 10>>,
        msg_offline_cursor:encode({At, <<"1", 10>>}),
        msg_offline_cursor:encode({<<"not-a-date">>, <<"1">>})
    ],
    ?WITH_MECKS(
        [
            {channel_logic_common, [
                {resolve_channel_id, 1, fun(_) -> 42 end},
                {ensure_channel_content_access, 2, fun(_, _) -> ok end}
            ]},
            {channel_ds, [{list_user_reactions, 2, fun(_, _) -> {ok, []} end}]},
            {channel_message_ds, [
                {list_by_channel_page, 3, fun(42, {legacy, LegacyAt}, 20) ->
                    ?assertEqual(
                        1700000000000000,
                        calendar:rfc3339_to_system_time(
                            binary_to_list(LegacyAt), [{unit, microsecond}]
                        )
                    ),
                    {ok, []}
                end}
            ]}
        ],
        fun() ->
            lists:foreach(
                fun(Token) ->
                    ?assertEqual(
                        {error, <<"invalid_message_cursor">>},
                        channel_logic_message:get_messages_page(1001, <<"42">>, Token, 20)
                    )
                end,
                Tokens
            ),
            ?assertEqual(0, meck:num_calls(channel_message_ds, list_by_channel_page, '_')),
            ?assertEqual(
                {ok, #{list => [], next_cursor => null}},
                channel_logic_message:get_messages_page(1001, <<"42">>, <<"1700000000000">>, 20)
            ),
            lists:foreach(
                fun(Legacy) ->
                    ?assertEqual(
                        {ok, #{list => [], next_cursor => null}},
                        channel_logic_message:get_messages_page(1001, <<"42">>, Legacy, 20)
                    )
                end,
                [
                    <<"1700000000">>,
                    1700000000,
                    1700000000000,
                    <<"1700000000000000">>,
                    <<"1700000000000000000">>
                ]
            )
        end
    ).

message_cursor_does_not_replace_access_guard_test_() ->
    ?WITH_MECKS(
        [
            {channel_logic_common, [
                {resolve_channel_id, 1, fun(_) -> 42 end},
                {ensure_channel_content_access, 2, fun(_, _) -> {error, <<"denied">>} end}
            ]},
            {channel_message_ds, [
                {list_by_channel_page, 3, fun(_, _, _) -> error(must_not_read) end}
            ]}
        ],
        fun() ->
            ?assertEqual(
                {error, <<"denied">>},
                channel_logic_message:get_messages_page(1001, <<"42">>, <<"garbage">>, 20)
            ),
            ?assertEqual(0, meck:num_calls(channel_message_ds, list_by_channel_page, '_'))
        end
    ).

message_cursor_real_helper_caps_test_() ->
    Maxima = [4102444800, 4102444800000, 4102444800000000, 4102444800000000000],
    ?WITH_MECKS(
        [
            {channel_logic_common, [
                {resolve_channel_id, 1, fun(_) -> 42 end},
                {ensure_channel_content_access, 2, fun(_, _) -> ok end}
            ]},
            {channel_ds, [{list_user_reactions, 2, fun(_, _) -> {ok, []} end}]},
            {channel_message_ds, [
                {list_by_channel_page, 3, fun(42, {legacy, At}, 20) ->
                    ?assertEqual(
                        4102444800000000,
                        calendar:rfc3339_to_system_time(
                            binary_to_list(At), [{unit, microsecond}]
                        )
                    ),
                    {ok, []}
                end}
            ]}
        ],
        fun() ->
            lists:foreach(
                fun(Max) ->
                    lists:foreach(
                        fun(Bad) ->
                            ?assertEqual(
                                {error, <<"invalid_message_cursor">>},
                                channel_logic_message:get_messages_page(1001, <<"42">>, Bad, 20)
                            )
                        end,
                        [Max + 1, integer_to_binary(Max + 1)]
                    )
                end,
                Maxima
            ),
            ?assertEqual(0, meck:num_calls(channel_message_ds, list_by_channel_page, '_')),
            lists:foreach(
                fun(Max) ->
                    lists:foreach(
                        fun(Good) ->
                            ?assertEqual(
                                {ok, #{list => [], next_cursor => null}},
                                channel_logic_message:get_messages_page(1001, <<"42">>, Good, 20)
                            )
                        end,
                        [Max, integer_to_binary(Max), <<"000", (integer_to_binary(Max))/binary>>]
                    )
                end,
                Maxima
            ),
            ?assertEqual(12, meck:num_calls(channel_message_ds, list_by_channel_page, '_'))
        end
    ).

%% D3（C11-03 回归）：归档(0)/删除(-1)频道发布一律拒绝（status 门在角色门后）。
archived_channel_publish_rejected_test_() ->
    ?WITH_MECKS(
        [
            {channel_logic_common, [
                {resolve_channel_id, 1, fun(_) -> 42 end},
                {get_user_role, 2, fun(_, _) -> 3 end}
            ]},
            {channel_ds, [
                {find_by_id, 2, fun(42, <<"status">>) -> #{<<"status">> => 0} end}
            ]}
        ],
        fun() ->
            ?assertEqual(
                {error, <<"频道已归档或删除，无法发布消息"/utf8>>},
                channel_logic_message:publish_message(1001, <<"42">>, <<"hi">>, <<"text">>, #{})
            )
        end
    ).

%% status=1 不误拦：穿 status 门 + 附件归属门 + 审核门，到达 store（此处以
%% store 故障形态断言穿门成功——若 status 门误拦会返回归档错误而非 store_down）。
active_channel_publish_passes_status_gate_test_() ->
    ?WITH_MECKS(
        [
            {channel_logic_common, [
                {resolve_channel_id, 1, fun(_) -> 42 end},
                {get_user_role, 2, fun(_, _) -> 3 end}
            ]},
            {channel_ds, [
                {find_by_id, 2, fun(42, <<"status">>) -> #{<<"status">> => 1} end}
            ]},
            {moderation_business, [
                {inspect_channel, 4, fun(_, _, _, _) -> ok end}
            ]},
            {channel_message_store, [
                {publish, 6, fun(_Mode, _Cid, _Uid, _Content, _Type, _Payload) ->
                    {error, store_down}
                end}
            ]}
        ],
        fun() ->
            ?assertEqual(
                {error, <<"store_down">>},
                channel_logic_message:publish_message(1001, <<"42">>, <<"hi">>, <<"text">>, #{})
            )
        end
    ).
