-module(group_member_logic_tests).
-include_lib("eunit/include/eunit.hrl").
-include("eunit_setup.hrl").

%%%===================================================================
%%% @doc
%%% group_member_logic 模块的 EUnit 测试
%%%
%%% 目标：验证群组成员业务逻辑功能
%%% 覆盖：加入群组、离开群组、设置别名、成员列表、边界条件
%%%===================================================================

%% ===================================================================
%% list_member/1 测试
%% ===================================================================

list_member_returns_members_test_() ->
    ?WITH_MECK(
        group_member_ds,
        [
            {'list_member', 2, fun(_Gid, _MemberUids) ->
                {ok, [
                    #{<<"uid">> => 123, <<"nickname">> => <<"用户A"/utf8>>},
                    #{<<"uid">> => 456, <<"nickname">> => <<"用户B"/utf8>>}
                ]}
            end}
        ],
        fun() ->
            Gid = 999,
            Result = group_member_logic:list_member(Gid),
            ?assertMatch({ok, [_, _]}, Result)
        end
    ).

list_member_with_uid_filter_test_() ->
    ?WITH_MECK(
        group_member_ds,
        [
            {'list_member', 2, fun(_Gid, _MemberUids) ->
                {ok, [#{<<"uid">> => 123, <<"nickname">> => <<"用户A"/utf8>>}]}
            end}
        ],
        fun() ->
            Gid = 999,
            MemberUids = [123, 456],
            Result = group_member_logic:list_member(Gid, MemberUids),
            ?assertMatch({ok, [_]}, Result)
        end
    ).

list_member_with_empty_filter_test_() ->
    ?WITH_MECK(
        group_member_ds,
        [
            {'list_member', 2, fun(_Gid, _MemberUids) ->
                {ok, []}
            end}
        ],
        fun() ->
            Gid = 999,
            MemberUids = [],
            Result = group_member_logic:list_member(Gid, MemberUids),
            ?assertEqual({ok, []}, Result)
        end
    ).

%% ===================================================================
%% join_group/4 测试
%% ===================================================================

join_group_success_test_() ->
    ?WITH_MECKS(
        [
            %% T7 归档写守卫桩：with_tx 内 ensure_writable_tx 直通（守卫行为由 workspace 域测试覆盖）
            {workspace_guard, [
                {'ensure_writable_tx', 2, fun(_Conn, _Target) -> ok end}
            ]},
            {group_member_ds, [
                {'join_group', 5, fun(_Conn, _Mode, _Uid, _Gid, _Data) -> {ok, 123456} end}
            ]},
            {elib_pg, [
                {'with_tx', 1, fun(Fun) -> Fun(self()) end}
            ]},
            {group_ds, [
                {'member_uids', 1, fun(_Gid) -> [100, 200] end}
            ]},
            {user_ds, [
                {'find_by_id', 2, fun(_Uid, _Col) ->
                    #{<<"nickname">> => <<"Test">>, <<"avatar">> => <<>>, <<"account">> => <<>>}
                end}
            ]},
            {msg_s2c_ds, [
                {'send', 7, fun(_From, _To, _Action, _MsgId, _Code, _Payload, _Save) -> ok end}
            ]}
        ],
        fun() ->
            JoinMode = <<"invite">>,
            Uid = 100,
            Gid = 1,
            OptData = #{},

            Result = group_member_logic:join_group(JoinMode, Uid, Gid, OptData),
            ?assertEqual(ok, Result)
        end
    ).

join_group_preserves_transaction_errors_test_() ->
    [
        ?WITH_MECKS(
            [
                {elib_pg, [{with_tx, 1, fun(_Fun) -> {error, Reason} end}]},
                {imboy_domain_event, [{publish, 1, fun(_Events) -> ok end}]}
            ],
            fun() ->
                ?assertEqual(
                    {error, Reason},
                    group_member_logic:join_group(<<"invite">>, 100, 1, #{})
                ),
                ?assertNot(meck:called(imboy_domain_event, publish, ['_']))
            end
        )
     || Reason <- [invalid_group_invitation, {group_member_upsert_failed, synthetic_db_error}]
    ].

join_group_uses_transactional_capacity_test_() ->
    [
        ?WITH_MECKS(
            [
                {workspace_guard, [{ensure_writable_tx, 2, fun(_, {group, 1}) -> ok end}]},
                {elib_pg, [{with_tx, 1, fun(Fun) -> Fun(self()) end}]},
                {group_member_ds, [
                    {join_group, 5, fun(_, <<"invite">>, 100, 1, Options) ->
                        ?assertEqual(OptData, Options),
                        WriteResult
                    end}
                ]},
                {imboy_domain_event, [{publish, 1, fun([{member_added, 1, 100}]) -> ok end}]}
            ],
            fun() ->
                ?assertEqual(
                    Expected,
                    group_member_logic:join_group(<<"invite">>, 100, 1, OptData)
                ),
                ?assertEqual(1, meck:num_calls(group_member_ds, join_group, 5)),
                ?assertEqual(PublishCount, meck:num_calls(imboy_domain_event, publish, 1))
            end
        )
     || {OptData, WriteResult, Expected, PublishCount} <- [
            {#{max_members => 100, current_count => 100}, {ok, 0}, ok, 0},
            {#{max_members => 0, current_count => 0}, {ok, 3}, ok, 1},
            {
                #{max_members => 100, current_count => 1},
                {error, group_capacity_reached},
                {error, group_capacity_reached},
                0
            }
        ]
    ].

join_group_within_limit_test_() ->
    ?WITH_MECKS(
        [
            %% T7 归档写守卫桩：with_tx 内 ensure_writable_tx 直通（守卫行为由 workspace 域测试覆盖）
            {workspace_guard, [
                {'ensure_writable_tx', 2, fun(_Conn, _Target) -> ok end}
            ]},
            {group_member_ds, [
                {'join_group', 5, fun(_Conn, _Mode, _Uid, _Gid, _Data) -> {ok, 123456} end}
            ]},
            {elib_pg, [
                {'with_tx', 1, fun(Fun) -> Fun(self()) end}
            ]},
            {group_ds, [
                {'member_uids', 1, fun(_Gid) -> [100, 200] end}
            ]},
            {user_ds, [
                {'find_by_id', 2, fun(_Uid, _Col) ->
                    #{<<"nickname">> => <<"Test">>, <<"avatar">> => <<>>, <<"account">> => <<>>}
                end}
            ]},
            {msg_s2c_ds, [
                {'send', 7, fun(_From, _To, _Action, _MsgId, _Code, _Payload, _Save) -> ok end}
            ]}
        ],
        fun() ->
            JoinMode = <<"invite">>,
            Uid = 100,
            Gid = 1,
            OptData = #{max_members => 100, current_count => 50},

            Result = group_member_logic:join_group(JoinMode, Uid, Gid, OptData),
            ?assertEqual(ok, Result)
        end
    ).

join_group_with_undefined_max_test_() ->
    ?WITH_MECKS(
        [
            %% T7 归档写守卫桩：with_tx 内 ensure_writable_tx 直通（守卫行为由 workspace 域测试覆盖）
            {workspace_guard, [
                {'ensure_writable_tx', 2, fun(_Conn, _Target) -> ok end}
            ]},
            {group_member_ds, [
                {'join_group', 5, fun(_Conn, _Mode, _Uid, _Gid, _Data) -> {ok, 123456} end}
            ]},
            {elib_pg, [
                {'with_tx', 1, fun(Fun) -> Fun(self()) end}
            ]},
            {group_ds, [
                {'member_uids', 1, fun(_Gid) -> [100, 200] end}
            ]},
            {user_ds, [
                {'find_by_id', 2, fun(_Uid, _Col) ->
                    #{<<"nickname">> => <<"Test">>, <<"avatar">> => <<>>, <<"account">> => <<>>}
                end}
            ]},
            {msg_s2c_ds, [
                {'send', 7, fun(_From, _To, _Action, _MsgId, _Code, _Payload, _Save) -> ok end}
            ]}
        ],
        fun() ->
            JoinMode = <<"invite">>,
            Uid = 100,
            Gid = 1,
            OptData = #{},

            Result = group_member_logic:join_group(JoinMode, Uid, Gid, OptData),
            ?assertEqual(ok, Result)
        end
    ).

%% ===================================================================
%% leave/3 测试
%% ===================================================================

leave_reports_fence_and_precheck_outage_test_() ->
    {timeout, 30, fun() ->
        pure_mock_fixture:run(fun() ->
            pure_mock_fixture:with_mocks(
                [
                    {elib_pg, [
                        {with_tx, 1, fun(_) -> {rollback, journal_group_authority_fenced} end}
                    ]},
                    {group_member_ds, [
                        {get_member_info, 3, fun(_, _, _) -> {error, no_connection} end}
                    ]}
                ],
                fun() ->
                    ?assertEqual(
                        {error, <<"service_unavailable">>}, group_member_logic:leave(10, 1, 10)
                    ),
                    ?assertEqual(
                        {error, <<"service_unavailable">>}, group_member_logic:admin_kick(10, 1, 11)
                    ),
                    ?assertEqual(
                        {error, <<"service_unavailable">>}, group_member_logic:leave(10, 1, 11)
                    )
                end
            )
        end)
    end}.

leave_success_test_() ->
    ?WITH_MECKS(
        [
            %% T7 归档写守卫桩：with_tx 内 ensure_writable_tx 直通（守卫行为由 workspace 域测试覆盖）
            {workspace_guard, [
                {'ensure_writable_tx', 2, fun(_Conn, _Target) -> ok end}
            ]},
            {group_member_ds, [
                {'leave', 4, fun(_Conn, _Uid, _Gid, _CurrentUid) ->
                    {ok, 123456, #{<<"id">> => 77}}
                end},
                {'get_member_info', 3, fun
                    (1, 999, <<"role">>) -> {ok, #{<<"role">> => 2}};
                    (1, 100, <<"role">>) -> {ok, #{<<"role">> => 1}}
                end}
            ]},
            {group_ds, [
                {'leave', 2, fun(_Uid, _Gid) -> ok end},
                {'member_uids', 1, fun(_Gid) -> [123, 456] end}
            ]},
            {group_event_handler, [
                {'stage_tx', 3, fun(_Conn, {member_removed, 1, 100}, 77) -> ok end}
            ]},
            {elib_pg, [
                {'with_tx', 1, fun(Fun) -> Fun(self()) end}
            ]}
        ],
        fun() ->
            Uid = 100,
            Gid = 1,
            CurrentUid = 100,

            Result = group_member_logic:leave(Uid, Gid, CurrentUid),
            ?assertEqual(ok, Result)
        end
    ).

guest_cannot_remove_another_member_test_() ->
    ?WITH_MECKS(
        [
            {workspace_guard, [{'ensure_writable_tx', 2, fun(_, _) -> ok end}]},
            {group_member_ds, [
                {'leave', 4, fun(_Conn, _Uid, _Gid, _CurrentUid) ->
                    {ok, 123456, #{<<"id">> => 77}}
                end},
                %% ROLE_GUEST (2) cannot remove another member. The administrator
                %% case is covered by admin_can_remove_lower_rank_member_test_.
                {'get_member_info', 3, fun(1, 999, <<"role">>) -> {ok, #{<<"role">> => 2}} end}
            ]},
            {group_ds, [
                {'leave', 2, fun(_Uid, _Gid) -> ok end},
                {'member_uids', 1, fun(_Gid) -> [123, 456] end}
            ]},
            {group_event_handler, [
                {'stage_tx', 3, fun(_Conn, {member_removed, 1, 100}, 77) -> ok end}
            ]},
            {elib_pg, [
                {'with_tx', 1, fun(Fun) -> Fun(self()) end}
            ]}
        ],
        fun() ->
            Uid = 100,
            Gid = 1,
            CurrentUid = 999,

            Result = group_member_logic:leave(Uid, Gid, CurrentUid),
            ?assertEqual({error, <<"你没有权限修改群成员角色"/utf8>>}, Result),
            ?assertEqual(0, meck:num_calls(elib_pg, with_tx, 1)),
            ?assertEqual(0, meck:num_calls(group_member_ds, leave, 4)),
            ?assertEqual(0, meck:num_calls(group_event_handler, stage_tx, 3))
        end
    ).

admin_can_remove_lower_rank_member_test_() ->
    ?WITH_MECKS(
        [
            {workspace_guard, [{ensure_writable_tx, 2, fun(_, {group, 1}) -> ok end}]},
            {group_member_ds, [
                {get_member_info, 3, fun
                    (1, 999, <<"role">>) -> {ok, #{<<"role">> => 3}};
                    (1, 100, <<"role">>) -> {ok, #{<<"role">> => 1}}
                end},
                {leave, 4, fun(_, 100, 1, 999) -> {ok, 1, #{<<"id">> => 77}} end}
            ]},
            {elib_pg, [{with_tx, 1, fun(Fun) -> Fun(self()) end}]},
            {group_ds, [{leave, 2, fun(100, 1) -> ok end}]},
            {group_event_handler, [
                {stage_tx, 3, fun(_, {member_removed, 1, 100}, 77) -> ok end}
            ]}
        ],
        fun() ->
            ?assertEqual(ok, group_member_logic:leave(100, 1, 999)),
            ?assertEqual(1, meck:num_calls(group_member_ds, leave, 4)),
            ?assertEqual(1, meck:num_calls(group_event_handler, stage_tx, 3))
        end
    ).

%% ===================================================================
%% alias/4 测试
%% ===================================================================

alias_updates_nickname_test_() ->
    ?WITH_MECKS(
        [
            {group_member_ds, [
                {'alias', 4, fun(_Uid, _Gid, _Alias, _Description) -> ok end}
            ]},
            {group_ds, [
                {'member_uids', 1, fun(_Gid) -> [123, 456] end}
            ]},
            {msg_s2c_ds, [
                {'send', 7, fun(_FromUid, _ToUidLi, _Action, _MsgId, _Code, _Payload, _Save) ->
                    ok
                end}
            ]},
            {elib_dt, [
                {'now', 0, fun() -> <<"2023-01-01T00:00:00Z">> end}
            ]}
        ],
        fun() ->
            Uid = 100,
            Gid = 1,
            Alias = <<"群昵称"/utf8>>,
            Description = <<"备注"/utf8>>,

            Result = group_member_logic:alias(Uid, Gid, Alias, Description),
            ?assertEqual(ok, Result)
        end
    ).

alias_with_empty_description_test_() ->
    ?WITH_MECKS(
        [
            {group_member_ds, [
                {'alias', 4, fun(_Uid, _Gid, _Alias, _Description) -> ok end}
            ]},
            {group_ds, [
                {'member_uids', 1, fun(_Gid) -> [123] end}
            ]},
            {msg_s2c_ds, [
                {'send', 7, fun(_FromUid, _ToUidLi, _Action, _MsgId, _Code, _Payload, _Save) ->
                    ok
                end}
            ]},
            {elib_dt, [
                {'now', 0, fun() -> <<"2023-01-01T00:00:00Z">> end}
            ]}
        ],
        fun() ->
            Uid = 100,
            Gid = 1,
            Alias = <<"群昵称"/utf8>>,
            Description = <<>>,

            Result = group_member_logic:alias(Uid, Gid, Alias, Description),
            ?assertEqual(ok, Result)
        end
    ).

alias_returns_error_on_failure_test_() ->
    ?WITH_MECK(
        group_member_ds,
        [
            {'alias', 4, fun(_Uid, _Gid, _Alias, _Description) -> {error, database_error} end}
        ],
        fun() ->
            Uid = 100,
            Gid = 1,
            Alias = <<"群昵称"/utf8>>,
            Description = <<"备注"/utf8>>,

            Result = group_member_logic:alias(Uid, Gid, Alias, Description),
            ?assertMatch({error, _}, Result)
        end
    ).

%% ===================================================================
%% 边界条件测试
%% ===================================================================

join_group_with_empty_data_map_test_() ->
    ?WITH_MECKS(
        [
            %% T7 归档写守卫桩：with_tx 内 ensure_writable_tx 直通（守卫行为由 workspace 域测试覆盖）
            {workspace_guard, [
                {'ensure_writable_tx', 2, fun(_Conn, _Target) -> ok end}
            ]},
            {group_member_ds, [
                {'join_group', 5, fun(_Conn, _Mode, _Uid, _Gid, _Data) -> {ok, 123456} end}
            ]},
            {elib_pg, [
                {'with_tx', 1, fun(Fun) -> Fun(self()) end}
            ]},
            {group_ds, [
                {'member_uids', 1, fun(_Gid) -> [100, 200] end}
            ]},
            {user_ds, [
                {'find_by_id', 2, fun(_Uid, _Col) ->
                    #{<<"nickname">> => <<"Test">>, <<"avatar">> => <<>>, <<"account">> => <<>>}
                end}
            ]},
            {msg_s2c_ds, [
                {'send', 7, fun(_From, _To, _Action, _MsgId, _Code, _Payload, _Save) -> ok end}
            ]}
        ],
        fun() ->
            JoinMode = <<"invite">>,
            Uid = 100,
            Gid = 1,
            OptData = #{},

            Result = group_member_logic:join_group(JoinMode, Uid, Gid, OptData),
            ?assertEqual(ok, Result)
        end
    ).

list_member_with_large_gid_test_() ->
    ?WITH_MECK(
        group_member_ds,
        [
            {'list_member', 2, fun(_Gid, _MemberUids) ->
                {ok, []}
            end}
        ],
        fun() ->
            Gid = 999999999,
            Result = group_member_logic:list_member(Gid),
            ?assertEqual({ok, []}, Result)
        end
    ).

%% ===================================================================
%% 角色权限验证测试（增强功能）
%% ===================================================================

%% 测试 has_admin_permission/2 - 群主有管理权限
has_admin_permission_owner_test_() ->
    ?WITH_MECK(
        group_member_ds,
        [
            {'get_member_info', 3, fun(_Gid, _Uid, _Column) ->
                {ok, #{<<"role">> => 4}}
            end}
        ],
        fun() ->
            Gid = 1,
            Uid = 100,
            Result = group_member_logic:has_admin_permission(Gid, Uid),
            ?assertEqual(true, Result)
        end
    ).

%% 测试 has_admin_permission/2 - 副群主有管理权限
has_admin_permission_vice_owner_test_() ->
    ?WITH_MECK(
        group_member_ds,
        [
            {'get_member_info', 3, fun(_Gid, _Uid, _Column) ->
                {ok, #{<<"role">> => 5}}
            end}
        ],
        fun() ->
            Gid = 1,
            Uid = 101,
            Result = group_member_logic:has_admin_permission(Gid, Uid),
            ?assertEqual(true, Result)
        end
    ).

%% 测试 has_admin_permission/2 - 管理员有管理权限
has_admin_permission_admin_test_() ->
    ?WITH_MECK(
        group_member_ds,
        [
            {'get_member_info', 3, fun(_Gid, _Uid, _Column) ->
                {ok, #{<<"role">> => 3}}
            end}
        ],
        fun() ->
            Gid = 1,
            Uid = 102,
            Result = group_member_logic:has_admin_permission(Gid, Uid),
            ?assertEqual(true, Result)
        end
    ).

%% 测试 has_admin_permission/2 - 普通成员无管理权限
has_admin_permission_member_test_() ->
    ?WITH_MECK(
        group_member_ds,
        [
            {'get_member_info', 3, fun(_Gid, _Uid, _Column) ->
                {ok, #{<<"role">> => 1}}
            end}
        ],
        fun() ->
            Gid = 1,
            Uid = 103,
            Result = group_member_logic:has_admin_permission(Gid, Uid),
            ?assertEqual(false, Result)
        end
    ).

%% 测试 has_admin_permission/2 - 非成员返回 false
has_admin_permission_non_member_test_() ->
    ?WITH_MECK(
        group_member_ds,
        [
            {'get_member_info', 3, fun(_Gid, _Uid, _Column) ->
                {error, not_found}
            end}
        ],
        fun() ->
            Gid = 1,
            Uid = 999,
            Result = group_member_logic:has_admin_permission(Gid, Uid),
            ?assertEqual(false, Result)
        end
    ).

%% 测试 has_senior_admin_permission/2 - 群主有高级管理权限
has_senior_admin_permission_owner_test_() ->
    ?WITH_MECK(
        group_member_ds,
        [
            {'get_member_info', 3, fun(_Gid, _Uid, _Column) ->
                {ok, #{<<"role">> => 4}}
            end}
        ],
        fun() ->
            Gid = 1,
            Uid = 100,
            Result = group_member_logic:has_senior_admin_permission(Gid, Uid),
            ?assertEqual(true, Result)
        end
    ).

%% 测试 has_senior_admin_permission/2 - 副群主有高级管理权限
has_senior_admin_permission_vice_owner_test_() ->
    ?WITH_MECK(
        group_member_ds,
        [
            {'get_member_info', 3, fun(_Gid, _Uid, _Column) ->
                {ok, #{<<"role">> => 5}}
            end}
        ],
        fun() ->
            Gid = 1,
            Uid = 101,
            Result = group_member_logic:has_senior_admin_permission(Gid, Uid),
            ?assertEqual(true, Result)
        end
    ).

%% 测试 has_senior_admin_permission/2 - 管理员无高级管理权限
has_senior_admin_permission_admin_test_() ->
    ?WITH_MECK(
        group_member_ds,
        [
            {'get_member_info', 3, fun(_Gid, _Uid, _Column) ->
                {ok, #{<<"role">> => 3}}
            end}
        ],
        fun() ->
            Gid = 1,
            Uid = 102,
            Result = group_member_logic:has_senior_admin_permission(Gid, Uid),
            ?assertEqual(false, Result)
        end
    ).

%% 测试 has_senior_admin_permission/2 - 普通成员无高级管理权限
has_senior_admin_permission_member_test_() ->
    ?WITH_MECK(
        group_member_ds,
        [
            {'get_member_info', 3, fun(_Gid, _Uid, _Column) ->
                {ok, #{<<"role">> => 1}}
            end}
        ],
        fun() ->
            Gid = 1,
            Uid = 103,
            Result = group_member_logic:has_senior_admin_permission(Gid, Uid),
            ?assertEqual(false, Result)
        end
    ).

%% 测试 is_owner_or_vice_owner/2 - 群主
is_owner_or_vice_owner_owner_test_() ->
    ?WITH_MECK(
        group_member_ds,
        [
            {'get_member_info', 3, fun(_Gid, _Uid, _Column) ->
                {ok, #{<<"role">> => 4}}
            end}
        ],
        fun() ->
            Gid = 1,
            Uid = 100,
            Result = group_member_logic:is_owner_or_vice_owner(Gid, Uid),
            ?assertEqual(true, Result)
        end
    ).

%% 测试 is_owner_or_vice_owner/2 - 副群主
is_owner_or_vice_owner_vice_owner_test_() ->
    ?WITH_MECK(
        group_member_ds,
        [
            {'get_member_info', 3, fun(_Gid, _Uid, _Column) ->
                {ok, #{<<"role">> => 5}}
            end}
        ],
        fun() ->
            Gid = 1,
            Uid = 101,
            Result = group_member_logic:is_owner_or_vice_owner(Gid, Uid),
            ?assertEqual(true, Result)
        end
    ).

%% 测试 is_owner_or_vice_owner/2 - 管理员返回 false
is_owner_or_vice_owner_admin_test_() ->
    ?WITH_MECK(
        group_member_ds,
        [
            {'get_member_info', 3, fun(_Gid, _Uid, _Column) ->
                {ok, #{<<"role">> => 3}}
            end}
        ],
        fun() ->
            Gid = 1,
            Uid = 102,
            Result = group_member_logic:is_owner_or_vice_owner(Gid, Uid),
            ?assertEqual(false, Result)
        end
    ).

%% 测试 is_owner_or_vice_owner/2 - 非成员返回 false
is_owner_or_vice_owner_non_member_test_() ->
    ?WITH_MECK(
        group_member_ds,
        [
            {'get_member_info', 3, fun(_Gid, _Uid, _Column) ->
                {error, not_found}
            end}
        ],
        fun() ->
            Gid = 1,
            Uid = 999,
            Result = group_member_logic:is_owner_or_vice_owner(Gid, Uid),
            ?assertEqual(false, Result)
        end
    ).

%% 测试角色名称获取
role_name_test_() ->
    ?TEST_SIMPLE(fun() ->
        ?assertEqual(<<"普通成员"/utf8>>, group_member_logic:role_name(1)),
        ?assertEqual(<<"嘉宾"/utf8>>, group_member_logic:role_name(2)),
        ?assertEqual(<<"管理员"/utf8>>, group_member_logic:role_name(3)),
        ?assertEqual(<<"群主"/utf8>>, group_member_logic:role_name(4)),
        ?assertEqual(<<"副群主"/utf8>>, group_member_logic:role_name(5)),
        ?assertEqual(<<"未知角色"/utf8>>, group_member_logic:role_name(99))
    end).

%% 测试 update_role 添加副群主
%% 安全回归：管理员不得罢免/降级群主或同级及以上成员
update_role_admin_cannot_demote_owner_test_() ->
    ?WITH_MECKS(
        [
            {group_member_ds, [
                {'get_member_info', 3, fun(_Gid, Uid, _Column) ->
                    case Uid of
                        % 操作者是管理员
                        100 -> {ok, #{<<"role">> => 3}};
                        % 目标是群主
                        101 -> {ok, #{<<"role">> => 4}}
                    end
                end}
            ]}
        ],
        fun() ->
            CurrentUid = 100,
            Gid = 1,
            UserId = 101,
            % 试图把群主降为普通成员
            Role = 1,
            Result = group_member_logic:update_role(CurrentUid, Gid, UserId, Role),
            ?assertMatch({error, _}, Result)
        end
    ).

update_role_to_vice_owner_test_() ->
    ?WITH_MECKS(
        [
            %% T7 归档写守卫桩：with_tx 内 ensure_writable_tx 直通（守卫行为由 workspace 域测试覆盖）
            {workspace_guard, [
                {'ensure_writable_tx', 2, fun(_Conn, _Target) -> ok end}
            ]},
            {group_member_ds, [
                {'get_member_info', 3, fun(_Gid, Uid, _Column) ->
                    case Uid of
                        % 操作者是群主
                        100 -> {ok, #{<<"role">> => 4}};
                        % 目标当前是普通成员
                        101 -> {ok, #{<<"role">> => 1}}
                    end
                end},
                {'update_role', 5, fun(_Conn, _Gid, _Uid, _Role, _Now) -> ok end}
            ]},
            {elib_pg, [
                {'with_tx', 1, fun(Fun) -> Fun(self()) end}
            ]},
            {group_ds, [
                {'member_uids', 1, fun(_Gid) -> [100, 101] end}
            ]},
            {user_ds, [
                {'find_by_id', 2, fun(_Uid, _Col) -> #{<<"nickname">> => <<"Test">>} end}
            ]},
            {msg_s2c_ds, [
                {'send', 7, fun(_From, _To, _Action, _MsgId, _Code, _Payload, _Save) -> ok end}
            ]},
            {elib_dt, [
                {'now', 0, fun() -> <<"2026-01-01T00:00:00Z">> end}
            ]}
        ],
        fun() ->
            CurrentUid = 100,
            Gid = 1,
            UserId = 101,
            % 副群主
            Role = 5,
            Result = group_member_logic:update_role(CurrentUid, Gid, UserId, Role),
            ?assertEqual(ok, Result)
        end
    ).

%% 测试副群主不能转让群
vice_owner_cannot_transfer_test_() ->
    ?WITH_MECKS(
        [
            {group_repo, [
                {'find_by_id', 2, fun(_Gid, _Column) ->
                    #{<<"id">> => 1, <<"owner_uid">> => 100}
                end}
            ]}
        ],
        fun() ->
            % 副群主
            ViceOwnerUid = 101,
            Gid = 1,
            NewOwnerUid = 102,
            Result = group_logic:transfer(ViceOwnerUid, Gid, NewOwnerUid),
            ?assertMatch({error, _}, Result)
        end
    ).

%% 测试副群主不能解散群
vice_owner_cannot_dissolve_test_() ->
    ?WITH_MECKS(
        [
            {group_ds, [
                {'dissolve_group', 4, fun(_Uid, _Gid, _OwnerUid, _G) ->
                    {error, <<"只有群主可以解散群组"/utf8>>}
                end}
            ]}
        ],
        fun() ->
            % 副群主
            ViceOwnerUid = 101,
            Gid = 1,
            OwnerUid = 100,
            G = #{},
            Result = group_logic:dissolve(ViceOwnerUid, Gid, OwnerUid, G),
            ?assertMatch({error, _}, Result)
        end
    ).

%% 群主不得直接自退，必须先转让或解散，防止群主外键悬空。
owner_self_leave_requires_transfer_or_dissolve_test_() ->
    ?WITH_MECKS(
        [
            {group_member_ds, [
                {'get_member_info', 3, fun(_Gid, _Uid, _Column) ->
                    {ok, #{<<"role">> => 4}}
                end}
            ]}
        ],
        fun() ->
            ?assertEqual(
                {error, <<"owner_must_transfer_or_disband">>},
                group_member_logic:leave(100, 1, 100)
            )
        end
    ).

%% 副群主的权限低于群主：不得降级或踢出群主。
vice_owner_cannot_demote_owner_test_() ->
    ?WITH_MECKS(
        [
            {group_member_ds, [
                {'get_member_info', 3, fun(_Gid, Uid, _Column) ->
                    case Uid of
                        100 -> {ok, #{<<"role">> => 5}};
                        101 -> {ok, #{<<"role">> => 4}}
                    end
                end}
            ]}
        ],
        fun() ->
            ?assertMatch({error, _}, group_member_logic:update_role(100, 1, 101, 1))
        end
    ).

%% 群主可以降级副群主；权限判断按业务等级而不是角色整数值。
owner_can_demote_vice_owner_test_() ->
    ?WITH_MECKS(
        [
            {workspace_guard, [
                {'ensure_writable_tx', 2, fun(_Conn, _Target) -> ok end}
            ]},
            {group_member_ds, [
                {'get_member_info', 3, fun(_Gid, Uid, _Column) ->
                    case Uid of
                        100 -> {ok, #{<<"role">> => 4}};
                        101 -> {ok, #{<<"role">> => 5}}
                    end
                end},
                {'update_role', 5, fun(_Conn, _Gid, _Uid, _Role, _Now) -> ok end}
            ]},
            {elib_pg, [
                {'with_tx', 1, fun(Fun) -> Fun(self()) end}
            ]},
            {group_ds, [
                {'member_uids', 1, fun(_Gid) -> [100, 101] end}
            ]},
            {user_ds, [
                {'find_by_id', 2, fun(_Uid, _Col) -> #{<<"nickname">> => <<"Test">>} end}
            ]},
            {msg_s2c_ds, [
                {'send', 7, fun(_From, _To, _Action, _MsgId, _Code, _Payload, _Save) -> ok end}
            ]},
            {elib_dt, [
                {'now', 0, fun() -> <<"2026-01-01T00:00:00Z">> end}
            ]}
        ],
        fun() ->
            ?assertEqual(ok, group_member_logic:update_role(100, 1, 101, 3))
        end
    ).

%% 管理员不得禁言副群主/群主，目标成员必须经过同一权限序校验。
admin_cannot_mute_owner_test_() ->
    {timeout, 30, fun() ->
        pure_mock_fixture:run(fun() ->
            pure_mock_fixture:with_mocks(
                [
                    {elib_pg, [{with_tx, 1, fun(Fun) -> Fun(self()) end}]},
                    {micro_community_access_repo, [{lock_group_tx, 2, fun(_, 1) -> ok end}]},
                    {workspace_guard, [
                        {ensure_writable_tx, 2, fun(_, {group, 1}) -> ok end},
                        {abort_on_error, 1, fun(ok) -> ok end}
                    ]},
                    {msg_journal_c2g_cutover_repo, [
                        {dissolution_epoch_tx, 2, fun(_, 1) -> unowned end}
                    ]},
                    {group_member_ds, [
                        {'get_member_info', 3, fun(_Gid, Uid, _Column) ->
                            case Uid of
                                100 -> {ok, #{<<"role">> => 3}};
                                101 -> {ok, #{<<"role">> => 4}}
                            end
                        end}
                    ]}
                ],
                fun() ->
                    ?assertMatch({error, _}, group_member_logic:mute(100, 1, 101, 600))
                end
            )
        end)
    end}.

fenced_group_mute_uses_wal_and_never_falls_back_test_() ->
    {timeout, 30, fun() ->
        Entitlement = micro_community_access_repo:predicate_sql(
            <<"gm.group_id">>, <<"gm.user_id">>, true
        ),
        pure_mock_fixture:run(fun() ->
            pure_mock_fixture:with_mocks(
                [
                    {elib_pg, [
                        {with_tx, 1, fun(Fun) -> Fun(self()) end},
                        {query, 3, fun(_, Sql, [1, 100, 101, 7]) ->
                            ?assertNotEqual(nomatch, binary:match(Sql, <<"organization_member">>)),
                            ?assertNotEqual(nomatch, binary:match(Sql, <<"channel_order">>)),
                            {ok, [
                                #{<<"user_id">> => 100, <<"role">> => 4, <<"version">> => 1},
                                #{<<"user_id">> => 101, <<"role">> => 1, <<"version">> => 3}
                            ]}
                        end}
                    ]},
                    {micro_community_access_repo, [
                        {lock_group_tx, 2, fun(_, 1) -> ok end},
                        {predicate_sql, 2, fun(<<"gm.group_id">>, <<"gm.user_id">>) ->
                            Entitlement
                        end}
                    ]},
                    {workspace_guard, [
                        {ensure_writable_tx, 2, fun(_, {group, 1}) -> ok end},
                        {abort_on_error, 1, fun(ok) -> ok end}
                    ]},
                    {msg_journal_c2g_cutover_repo, [
                        {dissolution_epoch_tx, 2, fun(_, 1) -> {ok, 7} end}
                    ]},
                    {group_member_ds, [
                        {update_mute, 4, fun(_, _, _, _) -> error(unexpected_pg_write) end}
                    ]},
                    {imboy_journal, [
                        {append_group_mute, 5, fun(
                            <<"tenant">>,
                            1,
                            7,
                            #{
                                actor := 100,
                                actor_version := 1,
                                target := 101,
                                target_version := 3,
                                until_ms := Until,
                                request_id := RequestId
                            },
                            _
                        ) ->
                            self() ! {mute_request, RequestId, Until},
                            case Until of
                                0 -> {error, unavailable};
                                _ -> {ok, {ok, committed, <<"event">>, <<"c2gctl:1">>, 1}, leader}
                            end
                        end}
                    ]}
                ],
                fun() ->
                    Old = application:get_env(imboy, journal_lease_tenant),
                    application:set_env(imboy, journal_lease_tenant, {dedicated, <<"tenant">>}),
                    try
                        IssuedAt = elib_dt:millisecond(),
                        Id = <<"mute-stable-req1">>,
                        Deadline = IssuedAt + 600000,
                        Request = #{<<"request_id">> => Id, <<"issued_at_ms">> => IssuedAt},
                        lists:foreach(
                            fun(_) ->
                                ?assertEqual(
                                    ok, group_member_logic:mute(100, 1, 101, 600, Request)
                                ),
                                ?assertEqual(
                                    {mute_request, Id, Deadline},
                                    receive
                                        Captured = {mute_request, _, _} -> Captured
                                    after 100 -> missing
                                    end
                                )
                            end,
                            [1, 2]
                        ),
                        ?assertEqual(
                            {error, <<"service_unavailable">>},
                            group_member_logic:unmute(100, 1, 101)
                        )
                    after
                        case Old of
                            undefined -> application:unset_env(imboy, journal_lease_tenant);
                            {ok, Value} -> application:set_env(imboy, journal_lease_tenant, Value)
                        end
                    end
                end
            )
        end)
    end}.

signed_mute_http_uses_ra_without_postgres_test_() ->
    {timeout, 30, fun() ->
        Proof = #{actor => 100, device => <<"phone">>},
        Auth = #{current_uid => 100, auth_did => <<"phone">>},
        Request = #{
            <<"request_id">> => <<"signed-mute-req1">>, <<"issued_at_ms">> => elib_dt:millisecond()
        },
        pure_mock_fixture:run(fun() ->
            pure_mock_fixture:with_mocks(
                [
                    {msg_journal_ws_session, [
                        {proof, 1, fun(A) when A =:= Auth -> {ok, Proof} end}
                    ]},
                    {elib_pg, [{with_tx, 1, fun(_) -> error(unexpected_pg_call) end}]},
                    {imboy_journal, [
                        {append_authorized_group_mute, 4, fun(
                            1,
                            #{
                                target := 101,
                                request_id := <<"signed-mute-req1">>,
                                until_ms := Until
                            },
                            P,
                            _
                        ) when
                            P =:= Proof
                        ->
                            case Until of
                                0 -> {ok, {error, group_moderation_denied}, leader};
                                _ -> {ok, {ok, committed, <<"event">>, <<"c2gctl:1">>, 1}, leader}
                            end
                        end}
                    ]}
                ],
                fun() ->
                    ?assertEqual(ok, group_member_logic:mute_http(1, 101, 600, Request, Auth)),
                    ?assertEqual(
                        {error, <<"mute_permission_denied">>},
                        group_member_logic:mute_http(1, 101, 0, Request, Auth)
                    )
                end
            )
        end)
    end}.

role_change_http_requires_session_and_returns_wal_receipt_test_() ->
    {timeout, 30, fun() ->
        Auth = #{current_uid => 11, auth_did => <<"device">>},
        State = #{journal_http_auth => Auth},
        Proof = #{actor => 11, device => <<"device">>},
        RequestId = <<"role-change-unique-request">>,
        ?assertEqual(
            {error, unavailable},
            group_member_logic:role_change_http(10, 12, transfer, 1, RequestId, #{})
        ),
        ?assertEqual(
            {error, invalid_request},
            group_member_logic:role_change_http(10, 12, set_role, 3, undefined, State)
        ),
        ?assertEqual(
            {error, forbidden},
            group_member_logic:role_change_http(10, 11, transfer, 1, RequestId, State)
        ),
        ?assertEqual(
            {error, unavailable},
            group_member_logic:role_change_http(10, 12, set_role, 3, RequestId, State)
        ),
        pure_mock_fixture:run(fun() ->
            pure_mock_fixture:with_mocks(
                [
                    {imboy_pg_connection, [
                        {role_projector_ready, 0, fun() -> get(role_projector_ready) =/= false end}
                    ]},
                    {msg_journal_ws_session, [
                        {proof, 1, fun(Auth0) when Auth0 =:= Auth -> {ok, Proof} end}
                    ]},
                    {imboy_journal, [
                        {group_role_receipt, 4, fun
                            (10, #{target := 12, kind := set_role, rank := 4}, P, _) when
                                P =:= Proof
                            ->
                                {ok, {ok, duplicate, <<"event">>, <<"c2gctl:10">>, 8}, leader};
                            (10, #{target := 13}, P, _) when P =:= Proof ->
                                {ok, {ok, missing}, leader}
                        end},
                        {append_group_role_change, 4, fun
                            (
                                10,
                                #{target := 12, kind := set_role, rank := 4, request_id := Id},
                                P,
                                _
                            ) when
                                Id =:= RequestId, P =:= Proof
                            ->
                                {ok, {ok, duplicate, <<"event">>, <<"c2gctl:10">>, 8}, leader};
                            (10, #{target := 12, kind := transfer, rank := 1}, P, _) when
                                P =:= Proof
                            ->
                                {ok, {error, group_role_change_denied}, leader};
                            (10, #{target := 13, kind := transfer, rank := 1}, P, _) when
                                P =:= Proof
                            ->
                                {ok, {error, group_role_rate_limited}, leader}
                        end}
                    ]}
                ],
                fun() ->
                    ?assertMatch(
                        {ok, #{
                            <<"result">> := <<"duplicate">>, <<"journal_control_seq">> := <<"8">>
                        }},
                        group_member_logic:role_change_http(10, 12, set_role, 5, RequestId, State)
                    ),
                    ?assertEqual(
                        {error, forbidden},
                        group_member_logic:role_change_http(10, 12, transfer, 1, RequestId, State)
                    ),
                    ?assertEqual(
                        {error, rate_limited},
                        group_member_logic:role_change_http(10, 13, transfer, 1, RequestId, State)
                    ),
                    put(role_projector_ready, false),
                    try
                        ?assertMatch(
                            {ok, #{<<"result">> := <<"duplicate">>}},
                            group_member_logic:role_change_http(
                                10, 12, set_role, 5, RequestId, State
                            )
                        ),
                        ?assertEqual(
                            {error, unavailable},
                            group_member_logic:role_change_http(
                                10, 13, transfer, 1, RequestId, State
                            )
                        ),
                        ?assertEqual(3, meck:num_calls(imboy_journal, append_group_role_change, 4))
                    after
                        erase(role_projector_ready)
                    end
                end
            )
        end)
    end}.
