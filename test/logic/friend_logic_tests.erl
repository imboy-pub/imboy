-module(friend_logic_tests).
-include_lib("eunit/include/eunit.hrl").
-include("eunit_setup.hrl").

%%%===================================================================
%%% @doc
%%% friend_logic 模块的 EUnit 测试
%%%
%%% 目标：验证好友业务逻辑功能
%%% 覆盖：添加好友、确认好友、删除好友、移动分组、获取信息
%%%===================================================================

%% ⚠️ eunit 不解释 {Desc, fun} 返回的 {setup,...} spec（探针实证），
%% ?WITH_MECK/?WITH_MECKS 包在 fun 体内 = 静默空转。此 helper 立即执行等价语义：
%% setup → 执行断言 → cleanup，使断言真实生效（simple fun 与 generator 同进程，
%% Self 哨兵可用，无需改进程字典）。
run_with_mocks(MockConfigs, TestFun) ->
    lists:foreach(
        fun({Module, Expectations}) ->
            case meck_helper:setup_mock(Module, Expectations) of
                {ok, _} ->
                    ok;
                {error, Reason} ->
                    erlang:error({mock_setup_failed, Module, Reason})
            end
        end,
        MockConfigs
    ),
    try
        TestFun()
    after
        lists:foreach(
            fun({Module, _}) -> meck_helper:cleanup_mock(Module) end,
            MockConfigs
        )
    end.

%% 单模块便利形式，等价 run_with_mocks([{Module, Expectations}], TestFun)。
run_with_mock(Module, Expectations, TestFun) ->
    run_with_mocks([{Module, Expectations}], TestFun).

%% ===================================================================
%% add_friend/4 测试
%% ===================================================================

add_friend_with_undefined_to_returns_error_test_() ->
    ?TEST_SIMPLE(fun() ->
        CurrentUid = 1,
        To = undefined,
        Payload = #{<<"msg">> => <<"test">>},
        CreatedAt = 1234567890,
        Result = friend_logic:add_friend(CurrentUid, To, Payload, CreatedAt),
        ?assertEqual({error, <<"Parameter error">>, <<"to">>}, Result)
    end).

add_friend_with_undefined_payload_returns_error_test_() ->
    ?TEST_SIMPLE(fun() ->
        CurrentUid = 1,
        To = <<"test_to_2">>,
        Payload = undefined,
        CreatedAt = 1234567890,
        Result = friend_logic:add_friend(CurrentUid, To, Payload, CreatedAt),
        ?assertEqual({error, <<"Parameter error">>, <<"payload">>}, Result)
    end).

add_friend_with_undefined_created_at_returns_error_test_() ->
    ?TEST_SIMPLE(fun() ->
        CurrentUid = 1,
        To = <<"test_to_2">>,
        Payload = #{<<"msg">> => <<"test">>},
        CreatedAt = undefined,
        Result = friend_logic:add_friend(CurrentUid, To, Payload, CreatedAt),
        ?assertEqual({error, <<"Parameter error">>, <<"created_at">>}, Result)
    end).

add_friend_success_test_() ->
    [
        ?_test(assert_pending_notice(Payload))
     || Payload <-
            [#{<<"msg">> => <<"hi">>}, <<"{\"msg\":\"hi\"}">>]
    ].

assert_pending_notice(Payload) ->
    run_with_mock(
        friend_ds,
        [
            {pending_status_tx, 3, fun(conn, 1, 10002) -> none end},
            {insert_pending_notice_tx, 5, fun(conn, 1, 10002, #{<<"msg">> := <<"hi">>}, _) ->
                ok
            end},
            {invalidate_cache, 2, fun(1, 10002) -> ok end}
        ],
        fun() ->
            ?assertEqual(ok, add_in_mock_tx(1, <<"10002">>, Payload, 1640995200)),
            ?assertEqual(1, meck:num_calls(friend_ds, insert_pending_notice_tx, 5))
        end
    ).

add_friend_notice_failure_rolls_back_test() ->
    run_with_mock(
        friend_ds,
        [
            {pending_status_tx, 3, fun(conn, 1, 10002) -> none end},
            {insert_pending_notice_tx, 5, fun(conn, 1, 10002, _, _) -> {error, unavailable} end}
        ],
        fun() ->
            ?assertMatch(
                {error, <<"service_unavailable">>, _},
                add_in_mock_tx(1, <<"10002">>, #{<<"msg">> => <<"hi">>}, 1640995200)
            ),
            ?assertEqual(0, meck:num_calls(friend_ds, invalidate_cache, 2))
        end
    ).

add_in_mock_tx(Actor, Peer, Payload, CreatedAt) ->
    with_mock_friend_tx(fun() -> friend_logic:add_friend(Actor, Peer, Payload, CreatedAt) end).

with_mock_friend_tx(Fun) ->
    run_with_mock(
        elib_pg,
        [
            {with_tx, 1, fun(Tx) ->
                try
                    Tx(conn)
                catch
                    throw:{rollback, _} = Error -> Error
                end
            end}
        ],
        Fun
    ).

%% ===================================================================
%% add_friend/4 state-gating 测试（T3.4：委托 friend_agg 守护申请不变量）
%% ===================================================================

%% 对方已是好友 → friend_agg:request 拒绝 already_friends，不发送申请消息
add_friend_already_friends_returns_error_test_() ->
    ?WITH_MECK(
        friend_ds,
        [
            {'pending_status_tx', 3, fun(conn, _From, _To) -> friends end}
        ],
        fun() ->
            CurrentUid = 1,
            To = <<"2">>,
            Payload = #{<<"msg">> => <<"请加我好友"/utf8>>},
            CreatedAt = 1640995200,
            Result = add_in_mock_tx(CurrentUid, To, Payload, CreatedAt),
            ?assertMatch({error, <<"already_friends">>, _}, Result)
        end
    ).

%% 已拉黑对方 → friend_agg:request 拒绝 blocked，不发送申请消息
add_friend_when_blocked_returns_error_test_() ->
    ?WITH_MECK(
        friend_ds,
        [
            {'pending_status_tx', 3, fun(conn, _From, _To) -> blocked end}
        ],
        fun() ->
            CurrentUid = 1,
            To = <<"2">>,
            Payload = #{<<"msg">> => <<"请加我好友"/utf8>>},
            CreatedAt = 1640995200,
            Result = add_in_mock_tx(CurrentUid, To, Payload, CreatedAt),
            ?assertMatch({error, <<"blocked">>, _}, Result)
        end
    ).

%% 已发送过申请（pending）→ friend_agg:request 拒绝 already_requested（T3.4 余项）
add_friend_already_requested_returns_error_test_() ->
    ?WITH_MECK(
        friend_ds,
        [
            {'pending_status_tx', 3, fun(conn, _From, _To) -> pending end}
        ],
        fun() ->
            CurrentUid = 1,
            To = <<"2">>,
            Payload = #{<<"msg">> => <<"请加我好友"/utf8>>},
            CreatedAt = 1640995200,
            Result = add_in_mock_tx(CurrentUid, To, Payload, CreatedAt),
            ?assertMatch({error, <<"already_requested">>, _}, Result)
        end
    ).

%% ===================================================================
%% confirm_friend/4 测试
%% ===================================================================

confirm_friend_with_undefined_from_returns_error_test_() ->
    ?TEST_SIMPLE(fun() ->
        CurrentUid = 1,
        From = undefined,
        To = <<"test_to_2">>,
        Payload = <<"{}">>,
        Result = friend_logic:confirm_friend(CurrentUid, From, To, Payload),
        ?assertEqual({error, <<"Parameter error">>, <<"from">>}, Result)
    end).

confirm_friend_with_undefined_to_returns_error_test_() ->
    ?TEST_SIMPLE(fun() ->
        CurrentUid = 1,
        From = <<"test_from_2">>,
        To = undefined,
        Payload = <<"{}">>,
        Result = friend_logic:confirm_friend(CurrentUid, From, To, Payload),
        ?assertEqual({error, <<"Parameter error">>, <<"to">>}, Result)
    end).

confirm_friend_with_undefined_payload_returns_error_test_() ->
    ?TEST_SIMPLE(fun() ->
        CurrentUid = 1,
        From = <<"test_from_2">>,
        To = <<"test_to_2">>,
        Payload = undefined,
        Result = friend_logic:confirm_friend(CurrentUid, From, To, Payload),
        ?assertEqual({error, <<"Parameter error">>, <<"payload">>}, Result)
    end).

confirm_friend_success_test_() ->
    [?_test(assert_confirm_notice(Tag)) || Tag <- [<<>>, <<"work,family">>]].

assert_confirm_notice(Tag) ->
    Payload = jsone:encode(#{
        <<"from">> => #{<<"remark">> => <<"A">>, <<"tag">> => Tag, <<"source">> => <<"search">>},
        <<"to">> => #{<<"remark">> => <<"B">>, <<"tag">> => Tag}
    }),
    run_with_mocks(
        [
            {friend_ds, [
                {confirm_friend_notice_tx, 6, fun(conn, 1, 2, Forward, Reverse, Notice) ->
                    ?assertMatch(#{remark := <<"A">>, tag := Tag}, Forward),
                    ?assertMatch(#{remark := <<"B">>, tag := Tag}, Reverse),
                    ?assertMatch(#{<<"source">> := <<"search">>, <<"is_from">> := 1}, Notice),
                    ok
                end},
                {invalidate_cache, 2, fun(1, 2) -> ok end}
            ]},
            {imboy_cache, [{invalidate, 1, fun(_) -> ok end}]},
            {user_tag_relation_logic, [
                {add, 4, fun(_, 2, _, [<<"work">>, <<"family">>]) -> ok end}
            ]}
        ],
        fun() ->
            ?assertEqual({ok, 1, <<"B">>, <<"search">>}, confirm_in_mock_tx(2, 1, 2, Payload)),
            ?assertEqual(1, meck:num_calls(friend_ds, confirm_friend_notice_tx, 6)),
            ExpectedTagWrites =
                case Tag of
                    <<>> -> 0;
                    _ -> 2
                end,
            ?assertEqual(ExpectedTagWrites, meck:num_calls(user_tag_relation_logic, add, 4))
        end
    ).

confirm_in_mock_tx(Actor, From, To, Payload) ->
    with_mock_friend_tx(fun() -> friend_logic:confirm_friend(Actor, From, To, Payload) end).

%% ===================================================================
%% confirm_friend_resp/2 测试
%% ===================================================================

confirm_friend_resp_test_() ->
    ?WITH_MECK(
        user_logic,
        [
            {'find_by_id', 2, fun(_Uid, _Column) ->
                #{
                    <<"id">> => 123,
                    <<"account">> => <<"test_account">>,
                    <<"nickname">> => <<"测试用户"/utf8>>,
                    <<"avatar">> => <<"https://example.com/avatar.jpg">>,
                    <<"gender">> => 1,
                    <<"sign">> => <<"个性签名"/utf8>>,
                    <<"region">> => <<"北京"/utf8>>,
                    <<"last_seen_at">> => 1700000000000
                }
            end}
        ],
        fun() ->
            run_with_mock(
                user_ds,
                [
                    %% batch_online_state 注入实时 status + 透传 last_seen_at
                    {'batch_online_state', 1, fun([User]) ->
                        [
                            User#{
                                <<"status">> => online,
                                <<"last_seen_at">> => maps:get(<<"last_seen_at">>, User, <<>>)
                            }
                        ]
                    end}
                ],
                fun() ->
                    Uid = 123,
                    Remark = <<"备注名"/utf8>>,

                    Result = friend_logic:confirm_friend_resp(Uid, Remark),
                    ?assertMatch(
                        #{
                            <<"id">> := 123,
                            <<"peerId">> := 123,
                            <<"remark">> := <<"备注名"/utf8>>,
                            <<"account">> := <<"test_account">>,
                            <<"nickname">> := <<"测试用户"/utf8>>,
                            <<"is_friend">> := 1,
                            <<"status">> := online,
                            <<"last_seen_at">> := 1700000000000
                        },
                        Result
                    )
                end
            )
        end
    ).

%% ===================================================================
%% delete_friend/2 测试
%% ===================================================================

delete_friend_with_binary_uid_test_() ->
    ?WITH_MECK(
        friend_ds,
        [
            {'delete', 2, fun(_CurrentUid, _TargetUid) -> ok end}
        ],
        fun() ->
            run_with_mock(
                imboy_cache,
                [
                    {'flush', 1, fun(_Key) -> ok end}
                ],
                fun() ->
                    CurrentUid = 1,
                    Uid = <<"2">>,

                    Result = friend_logic:delete_friend(CurrentUid, Uid),
                    ?assertEqual(ok, Result)
                end
            )
        end
    ).

delete_friend_with_integer_uid_test_() ->
    ?WITH_MECK(
        friend_ds,
        [
            {'delete', 2, fun(_CurrentUid, _TargetUid) -> ok end}
        ],
        fun() ->
            run_with_mock(
                imboy_cache,
                [
                    {'flush', 1, fun(_Key) -> ok end}
                ],
                fun() ->
                    CurrentUid = 1,
                    Uid = 2,

                    Result = friend_logic:delete_friend(CurrentUid, Uid),
                    ?assertEqual(ok, Result)
                end
            )
        end
    ).

%% ===================================================================
%% move_to_category/3 测试
%% ===================================================================

move_to_category_success_test_() ->
    ?WITH_MECK(
        friend_ds,
        [
            {'move_to_category', 3, fun(_CurrentUid, _TargetUid, _CategoryId) -> ok end}
        ],
        fun() ->
            CurrentUid = 1,
            Uid = 2,
            CategoryId = 5,

            Result = friend_logic:move_to_category(CurrentUid, Uid, CategoryId),
            ?assertEqual(ok, Result)
        end
    ).

move_to_category_with_binary_uid_test_() ->
    ?WITH_MECK(
        friend_ds,
        [
            {'move_to_category', 3, fun(_CurrentUid, _TargetUid, _CategoryId) -> ok end}
        ],
        fun() ->
            CurrentUid = 1,
            Uid = <<"2">>,
            CategoryId = 3,

            Result = friend_logic:move_to_category(CurrentUid, Uid, CategoryId),
            ?assertEqual(ok, Result)
        end
    ).

%% ===================================================================
%% information/2 测试
%% ===================================================================

information_with_valid_friend_test_() ->
    ?WITH_MECK(
        friend_ds,
        [
            {'is_friend_fields', 3, fun(_CurrentUid, _Uid, _Column) -> {true, #{<<"id">> => 1}} end}
        ],
        fun() ->
            run_with_mock(
                user_logic,
                [
                    %% src 现行 find_by_id/1（2 元为历史契约）
                    {'find_by_id', 1, fun(_Uid) ->
                        #{
                            <<"id">> => 2,
                            <<"account">> => <<"test_account">>,
                            <<"nickname">> => <<"测试用户"/utf8>>,
                            <<"avatar">> => <<"https://example.com/avatar.jpg">>
                        }
                    end}
                ],
                fun() ->
                    CurrentUid = 1,
                    Uid = 2,

                    Result = friend_logic:information(CurrentUid, Uid),
                    ?assertMatch(#{<<"is_friend">> := true}, Result)
                end
            )
        end
    ).

information_with_non_friend_test_() ->
    ?WITH_MECK(
        friend_ds,
        [
            {'is_friend_fields', 3, fun(_CurrentUid, _Uid, _Column) -> {false, #{}} end}
        ],
        fun() ->
            CurrentUid = 1,
            Uid = 2,

            Result = friend_logic:information(CurrentUid, Uid),
            ?assertEqual(#{}, Result)
        end
    ).

information_with_nonexistent_user_test_() ->
    ?WITH_MECK(
        friend_ds,
        [
            {'is_friend_fields', 3, fun(_CurrentUid, _Uid, _Column) -> {true, #{<<"id">> => 1}} end}
        ],
        fun() ->
            run_with_mock(
                user_logic,
                [
                    {'find_by_id', 1, fun(_Uid) -> #{} end}
                ],
                fun() ->
                    CurrentUid = 1,
                    Uid = 999,

                    Result = friend_logic:information(CurrentUid, Uid),
                    ?assertEqual(#{}, Result)
                end
            )
        end
    ).

%% ===================================================================
%% T3.4 余项 pending-store：accept/reject gating 测试
%% ===================================================================

%% confirm_friend：无 pending 申请（none）→ friend_agg:accept 拒 no_pending_request
confirm_friend_restricts_recipient_and_ids_test_() ->
    ?WITH_MECK(
        friend_ds,
        [
            {confirm_friend_notice_tx, 6, fun(conn, _, _, _, _, _) ->
                {error, no_pending_request}
            end}
        ],
        fun() ->
            Payload = <<"{}">>,
            lists:foreach(
                fun({Actor, From, To, Field}) ->
                    ?assertEqual(
                        {error, <<"Parameter error">>, Field},
                        friend_logic:confirm_friend(Actor, From, To, Payload)
                    )
                end,
                [
                    {3, <<"1">>, <<"2">>, <<"to">>},
                    {3, 1, <<"2">>, <<"to">>},
                    {1, <<"1">>, <<"2">>, <<"to">>},
                    {2, <<"1.0">>, <<"2">>, <<"from">>},
                    {2, 0, <<"2">>, <<"from">>},
                    {2, <<"1">>, <<"2.0">>, <<"to">>},
                    {2, <<"1">>, 2.0, <<"to">>},
                    {2, <<"1">>, <<"9223372036854775808">>, <<"to">>}
                ]
            ),
            ?assertNot(meck:called(friend_ds, confirm_friend_notice_tx, '_')),
            ?assertMatch(
                {error, <<"no_pending_request">>, _},
                confirm_in_mock_tx(2, 1, <<"2">>, Payload)
            ),
            ?assertMatch(
                {error, <<"no_pending_request">>, _},
                confirm_in_mock_tx(2, <<"1">>, 2, Payload)
            ),
            ?assertMatch(
                {error, <<"no_pending_request">>, _},
                confirm_in_mock_tx(<<"af_1_2">>, 2, <<"1">>, Payload)
            ),
            ?assertEqual(3, meck:num_calls(friend_ds, confirm_friend_notice_tx, 6))
        end
    ).

confirm_friend_without_pending_returns_error_test_() ->
    ?WITH_MECK(
        friend_ds,
        [
            {confirm_friend_notice_tx, 6, fun(conn, _, _, _, _, _) ->
                {error, no_pending_request}
            end}
        ],
        fun() ->
            CurrentUid = 2,
            From = <<"1">>,
            To = <<"2">>,
            Payload = <<"{}">>,
            Result = confirm_in_mock_tx(CurrentUid, From, To, Payload),
            ?assertMatch({error, <<"no_pending_request">>, _}, Result)
        end
    ).

%% reject_friend：存在 pending → friend_agg:reject ok，删 pending 行
reject_friend_with_pending_returns_ok_test_() ->
    ?WITH_MECK(
        friend_ds,
        [
            {'pending_status', 2, fun(_From, _To) -> pending end},
            {'delete_pending', 2, fun(_From, _To) -> ok end}
        ],
        fun() ->
            CurrentUid = 2,
            From = <<"1">>,
            Result = friend_logic:reject_friend(CurrentUid, From),
            ?assertEqual(ok, Result)
        end
    ).

%% reject_friend：无 pending（none）→ friend_agg:reject 拒 no_pending_request
reject_friend_without_pending_returns_error_test_() ->
    ?WITH_MECK(
        friend_ds,
        [
            {'pending_status', 2, fun(_From, _To) -> none end}
        ],
        fun() ->
            CurrentUid = 2,
            From = <<"1">>,
            Result = friend_logic:reject_friend(CurrentUid, From),
            ?assertMatch({error, <<"no_pending_request">>, _}, Result)
        end
    ).

%% ===================================================================
%% 加友方式隐私开关读侧强制（QA #19）
%% ===================================================================

add_friend_denied_by_phone_switch_test_() ->
    ?WITH_MECK(
        user_setting_ds,
        [{'find_by_uid', 1, fun(_Uid) -> #{<<"allow_add_by_phone">> => false} end}],
        fun() ->
            Payload = #{
                <<"from">> => #{<<"source">> => <<"mobile">>},
                <<"msg">> => <<"hi">>
            },
            Result = friend_logic:add_friend(1, <<"2">>, Payload, 1640995200),
            ?assertMatch({error, <<"add_way_disabled">>, _}, Result)
        end
    ).

add_friend_denied_by_qr_switch_test_() ->
    ?WITH_MECK(
        user_setting_ds,
        [{'find_by_uid', 1, fun(_Uid) -> #{<<"allow_add_by_qr">> => false} end}],
        fun() ->
            Payload = #{
                <<"from">> => #{<<"source">> => <<"qrcode">>},
                <<"msg">> => <<"hi">>
            },
            Result = friend_logic:add_friend(1, <<"2">>, Payload, 1640995200),
            ?assertMatch({error, <<"add_way_disabled">>, _}, Result)
        end
    ).

add_friend_allowed_when_switch_absent_test_() ->
    ?WITH_MECKS(
        [
            {user_setting_ds, [{'find_by_uid', 1, fun(_Uid) -> #{} end}]},
            {friend_ds, [
                {'pending_status_tx', 3, fun(conn, _From, _To) -> pending end}
            ]}
        ],
        fun() ->
            %% 开关缺省=允许：source=mobile 但无设置时须走到 already_requested
            %% （pending 状态拦截），而非 add_way_disabled
            Payload = #{
                <<"from">> => #{<<"source">> => <<"mobile">>},
                <<"msg">> => <<"hi">>
            },
            Result = add_in_mock_tx(1, <<"2">>, Payload, 1640995200),
            ?assertMatch({error, <<"already_requested">>, _}, Result)
        end
    ).

%% ===================================================================
%% i152 BE08 影子账号守卫回归（user_repo:find_by_uid 返回 {ok, Map}
%% 包装——旧裸 map 模式 #{account_type := 3} 永不匹配，account_type=3
%% 的好友申请被放行直落状态机，BE08 R1-b-C 四约束②失效）
%% ===================================================================

add_friend_shadow_account_rejected_test_() ->
    ?WITH_MECKS(
        [
            {user_repo, [
                {'find_by_uid', 1, fun(_Uid) ->
                    {ok, #{<<"id">> => 991001, <<"account_type">> => 3}}
                end}
            ]}
        ],
        fun() ->
            %% 影子服务账号不可为好友申请目标——复用「用户不存在」既有
            %% 形态；修复前本腿不返此错误（守卫失配直落 gate）。
            Result =
                add_in_mock_tx(
                    1, <<"991001">>, #{<<"msg">> => <<"hi">>}, 1640995200
                ),
            ?assertEqual({error, <<"user_not_exist">>, <<"用户不存在"/utf8>>}, Result)
        end
    ).

add_friend_human_account_not_blocked_by_shadow_guard_test_() ->
    ?WITH_MECKS(
        [
            {user_repo, [
                {'find_by_uid', 1, fun(_Uid) ->
                    {ok, #{<<"id">> => 991002, <<"account_type">> => 0}}
                end}
            ]},
            {friend_ds, [
                {'pending_status_tx', 3, fun(conn, _From, _To) -> pending end}
            ]}
        ],
        fun() ->
            %% 普通人类账号越过守卫进入状态机（pending 拦截收口）——
            %% 证明守卫不误杀。
            Result =
                add_in_mock_tx(
                    1, <<"991002">>, #{<<"msg">> => <<"hi">>}, 1640995200
                ),
            ?assertMatch({error, <<"already_requested">>, _}, Result)
        end
    ).
