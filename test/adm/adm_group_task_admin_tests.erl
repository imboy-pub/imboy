-module(adm_group_task_admin_tests).
-include_lib("eunit/include/eunit.hrl").
-include("eunit_setup.hrl").

%% Group task admin routes: list, review, close, restore, detail and deletion.
%% Shared EUnit setup manages per-case mocks; use the standard test environment.

group_task_feature_enabled_mocks() ->
    [
        {imboy_feature, [
            {'ensure_enabled', 2, fun(_Req, group_task) -> ok end}
        ]}
    ].

init_task_list_with_status_uses_repo_count_test_() ->
    ?WITH_MECKS(
        group_task_feature_enabled_mocks() ++
            [
                {adm_user_logic, [
                    {'find', 3, fun(9001, <<"id,role_id">>, _Key) ->
                        #{<<"id">> => 9001, <<"role_id">> => 2}
                    end}
                ]},
                {elib_param, [
                    {'int', 3, fun(Key, _Req, _Default) ->
                        case Key of
                            gid -> {ok, 66};
                            status -> {ok, 2};
                            deleted -> {ok, 0}
                        end
                    end},
                    {'page', 1, fun(_Req) -> {1, 10} end}
                ]},
                {group_task_repo, [
                    {'list_by_group_id', 4, fun(66, 2, 1, 10) ->
                        {ok, [#{<<"id">> => 1}]}
                    end},
                    {'count_by_group_id', 2, fun(66, 2) ->
                        {ok, 25}
                    end}
                ]},
                {elib_response, [
                    {'success', 2, fun(Req, Payload) ->
                        Req#{response_status => 200, payload => Payload}
                    end}
                ]}
            ],
        fun() ->
            Req = #{method => <<"GET">>},
            {ok, RespReq, _State} = adm_group_task_handler:init(Req, #{
                action => task_list, adm_user_id => 9001
            }),
            ?assertEqual(200, maps:get(response_status, RespReq)),
            Payload = maps:get(payload, RespReq),
            ?assertEqual(25, maps:get(total, Payload)),
            ?assertEqual(3, maps:get(total_pages, Payload))
        end
    ).

init_task_list_deleted_view_uses_deleted_repo_count_test_() ->
    ?WITH_MECKS(
        group_task_feature_enabled_mocks() ++
            [
                {adm_user_logic, [
                    {'find', 3, fun(9001, <<"id,role_id">>, _Key) ->
                        #{<<"id">> => 9001, <<"role_id">> => 2}
                    end}
                ]},
                {elib_param, [
                    {'int', 3, fun(Key, _Req, _Default) ->
                        case Key of
                            gid -> {ok, 66};
                            status -> {ok, -1};
                            deleted -> {ok, 1}
                        end
                    end},
                    {'page', 1, fun(_Req) -> {1, 10} end}
                ]},
                {group_task_repo, [
                    {'list_deleted_by_group_id', 3, fun(66, 1, 10) ->
                        {ok, [
                            #{<<"id">> => 9, <<"deleted_at">> => <<"2026-02-24T09:00:00+08:00">>}
                        ]}
                    end},
                    {'count_deleted_by_group_id', 1, fun(66) ->
                        {ok, 6}
                    end}
                ]},
                {elib_response, [
                    {'success', 2, fun(Req, Payload) ->
                        Req#{response_status => 200, payload => Payload}
                    end}
                ]}
            ],
        fun() ->
            Req = #{method => <<"GET">>},
            {ok, RespReq, _State} = adm_group_task_handler:init(Req, #{
                action => task_list, adm_user_id => 9001
            }),
            ?assertEqual(200, maps:get(response_status, RespReq)),
            Payload = maps:get(payload, RespReq),
            ?assertEqual(6, maps:get(total, Payload)),
            ?assertEqual(1, maps:get(total_pages, Payload))
        end
    ).

init_task_pending_review_success_test_() ->
    ?WITH_MECKS(
        group_task_feature_enabled_mocks() ++
            [
                {adm_user_logic, [
                    {'find', 3, fun(9001, <<"id,role_id">>, _Key) ->
                        #{<<"id">> => 9001, <<"role_id">> => 2}
                    end}
                ]},
                {elib_param, [
                    {'binary', 3, fun(task_id, _Req, _Default) -> {ok, <<"99">>} end},
                    {'page', 1, fun(_Req) -> {1, 10} end}
                ]},
                {group_task_repo, [
                    {'find_by_id', 1, fun(99) ->
                        {ok, #{<<"task_id">> => <<"task_uid_9">>}}
                    end}
                ]},
                {group_task_logic, [
                    {'pending_review', 3, fun(<<"task_uid_9">>, 1, 10) ->
                        {ok, [#{<<"id">> => 501, <<"status">> => 2}]}
                    end}
                ]},
                {group_task_assignment_repo, [
                    {'count_by_status', 2, fun(<<"task_uid_9">>, 2) ->
                        {ok, 21}
                    end}
                ]},
                {elib_response, [
                    {'success', 2, fun(Req, Payload) ->
                        Req#{response_status => 200, payload => Payload}
                    end}
                ]}
            ],
        fun() ->
            Req = #{method => <<"GET">>},
            {ok, RespReq, _State} = adm_group_task_handler:init(Req, #{
                action => task_pending_review, adm_user_id => 9001
            }),
            ?assertEqual(200, maps:get(response_status, RespReq)),
            Payload = maps:get(payload, RespReq),
            ?assertEqual(21, maps:get(total, Payload)),
            ?assertEqual(3, maps:get(total_pages, Payload))
        end
    ).

init_task_review_success_writes_audit_test_() ->
    ?WITH_MECKS(
        group_task_feature_enabled_mocks() ++
            [
                {adm_user_logic, [
                    {'find', 3, fun(9001, <<"id,role_id">>, _Key) ->
                        #{<<"id">> => 9001, <<"role_id">> => 2}
                    end}
                ]},
                {elib_param, [
                    {'post', 1, fun(_Req) ->
                        #{
                            <<"assignment_id">> => <<"501">>,
                            <<"score">> => 95,
                            <<"comment">> => <<"good">>
                        }
                    end}
                ]},
                {group_task_assignment_repo, [
                    {'find_by_id', 1, fun(501) ->
                        {ok, #{
                            <<"task_id">> => <<"task_uid_9">>,
                            <<"user_id">> => 1002,
                            <<"status">> => 2
                        }}
                    end}
                ]},
                {group_task_repo, [
                    {'find_by_task_id', 1, fun(<<"task_uid_9">>) ->
                        {ok, #{<<"group_id">> => 66}}
                    end}
                ]},
                {group_task_logic, [
                    {'review_as_admin', 3, fun(501, 9001, Data) ->
                        ?assertEqual(95, maps:get(score, Data)),
                        ?assertEqual(<<"good">>, maps:get(comment, Data)),
                        ok
                    end}
                ]},
                {user_log_repo, [
                    {'add', 1, fun(Data) ->
                        put(task_review_audit_data, Data),
                        {ok, 1}
                    end}
                ]},
                {elib_response, [
                    {'success', 3, fun(Req, Payload, Msg) ->
                        Req#{response_status => 200, payload => Payload, msg => Msg}
                    end}
                ]}
            ],
        fun() ->
            put(task_review_audit_data, undefined),
            Req = #{method => <<"POST">>},
            {ok, RespReq, _State} = adm_group_task_handler:init(Req, #{
                action => task_review, adm_user_id => 9001
            }),
            ?assertEqual(200, maps:get(response_status, RespReq)),
            ?assertEqual("操作成功", maps:get(msg, RespReq)),
            AuditData = get(task_review_audit_data),
            ?assertEqual(902, maps:get(type, AuditData)),
            ?assertEqual(9001, maps:get(uid, AuditData)),
            AuditBody = jsone:decode(maps:get(body, AuditData)),
            ?assertEqual(<<"review_task">>, maps:get(<<"action">>, AuditBody)),
            ?assertEqual(66, maps:get(<<"group_id">>, AuditBody)),
            ?assertEqual(501, maps:get(<<"target_id">>, AuditBody)),
            Extra = maps:get(<<"extra">>, AuditBody),
            ?assertEqual(<<"task_assignment">>, maps:get(<<"scope">>, Extra)),
            ?assertEqual(<<"task_uid_9">>, maps:get(<<"task_id">>, Extra)),
            ?assertEqual(1002, maps:get(<<"assignee_uid">>, Extra)),
            ?assertEqual(2, maps:get(<<"previous_status">>, Extra)),
            ?assertEqual(3, maps:get(<<"target_status">>, Extra)),
            ?assertEqual(95, maps:get(<<"score">>, Extra))
        end
    ).

init_task_review_permission_denied_test_() ->
    ?WITH_MECKS(
        group_task_feature_enabled_mocks() ++
            [
                {adm_user_logic, [
                    {'find', 3, fun(9003, <<"id,role_id">>, _Key) ->
                        #{<<"id">> => 9003, <<"role_id">> => 3}
                    end}
                ]},
                {group_task_logic, [
                    {'review', 3, fun(_, _, _) ->
                        erlang:error(should_not_review_task_when_permission_denied)
                    end}
                ]},
                {elib_response, [
                    {'error', 3, fun(Req, Msg, Code) ->
                        Req#{response_status => Code, error_msg => Msg}
                    end}
                ]}
            ],
        fun() ->
            Req = #{method => <<"POST">>},
            {ok, RespReq, _State} = adm_group_task_handler:init(Req, #{
                action => task_review, adm_user_id => 9003
            }),
            ?assertEqual(403, maps:get(response_status, RespReq)),
            ?assertEqual(0, meck:num_calls(group_task_logic, review, 3))
        end
    ).

init_task_close_success_writes_audit_test_() ->
    ?WITH_MECKS(
        group_task_feature_enabled_mocks() ++
            [
                {adm_user_logic, [
                    {'find', 3, fun(9001, <<"id,role_id">>, _Key) ->
                        #{<<"id">> => 9001, <<"role_id">> => 2}
                    end}
                ]},
                {elib_param, [
                    {'post', 1, fun(_Req) -> #{<<"task_id">> => <<"99">>} end}
                ]},
                {group_task_repo, [
                    {'find_by_id', 1, fun(99) ->
                        {ok, #{
                            <<"group_id">> => 66,
                            <<"task_id">> => <<"task_uid_9">>,
                            <<"status">> => 1
                        }}
                    end},
                    {'update_tx', 3, fun(_Conn, 99, #{status := 3}) -> {ok, 1} end}
                ]},
                {user_log_repo, [
                    {'add', 1, fun(Data) ->
                        put(task_close_audit_data, Data),
                        {ok, 1}
                    end}
                ]},
                %% T7 归档写守卫收口适配：personal 直通 + with_tx 直跑
                {workspace_resolver, [{'resolve_workspace', 1, fun(_) -> personal end}]},
                {elib_pg, [{'with_tx', 1, fun(TxFun) -> TxFun(fake_conn) end}]},
                {elib_response, [
                    {'success', 3, fun(Req, Payload, Msg) ->
                        Req#{response_status => 200, payload => Payload, msg => Msg}
                    end}
                ]}
            ],
        fun() ->
            put(task_close_audit_data, undefined),
            Req = #{method => <<"POST">>},
            {ok, RespReq, _State} = adm_group_task_handler:init(Req, #{
                action => task_close, adm_user_id => 9001
            }),
            ?assertEqual(200, maps:get(response_status, RespReq)),
            ?assertEqual("操作成功", maps:get(msg, RespReq)),
            AuditData = get(task_close_audit_data),
            ?assertEqual(902, maps:get(type, AuditData)),
            ?assertEqual(9001, maps:get(uid, AuditData)),
            AuditBody = jsone:decode(maps:get(body, AuditData)),
            ?assertEqual(<<"close_task">>, maps:get(<<"action">>, AuditBody)),
            ?assertEqual(66, maps:get(<<"group_id">>, AuditBody)),
            ?assertEqual(99, maps:get(<<"target_id">>, AuditBody)),
            Extra = maps:get(<<"extra">>, AuditBody),
            ?assertEqual(<<"task">>, maps:get(<<"scope">>, Extra)),
            ?assertEqual(<<"task_uid_9">>, maps:get(<<"task_id">>, Extra)),
            ?assertEqual(1, maps:get(<<"previous_status">>, Extra)),
            ?assertEqual(3, maps:get(<<"target_status">>, Extra))
        end
    ).

init_task_close_permission_denied_test_() ->
    ?WITH_MECKS(
        group_task_feature_enabled_mocks() ++
            [
                {adm_user_logic, [
                    {'find', 3, fun(9003, <<"id,role_id">>, _Key) ->
                        #{<<"id">> => 9003, <<"role_id">> => 3}
                    end}
                ]},
                {group_task_repo, [
                    {'update', 2, fun(_TaskPk, _Data) ->
                        erlang:error(should_not_close_task_when_permission_denied)
                    end}
                ]},
                {elib_response, [
                    {'error', 3, fun(Req, Msg, Code) ->
                        Req#{response_status => Code, error_msg => Msg}
                    end}
                ]}
            ],
        fun() ->
            Req = #{method => <<"POST">>},
            {ok, RespReq, _State} = adm_group_task_handler:init(Req, #{
                action => task_close, adm_user_id => 9003
            }),
            ?assertEqual(403, maps:get(response_status, RespReq)),
            ?assertEqual(0, meck:num_calls(group_task_repo, update, 2))
        end
    ).

init_task_restore_success_writes_audit_test_() ->
    ?WITH_MECKS(
        group_task_feature_enabled_mocks() ++
            [
                {adm_user_logic, [
                    {'find', 3, fun(9001, <<"id,role_id">>, _Key) ->
                        #{<<"id">> => 9001, <<"role_id">> => 2}
                    end}
                ]},
                {elib_param, [
                    {'post', 1, fun(_Req) -> #{<<"task_id">> => <<"task_uid_9">>} end}
                ]},
                {group_task_repo, [
                    {'find_any_by_task_id', 1, fun(<<"task_uid_9">>) ->
                        {ok, #{<<"id">> => 99}}
                    end},
                    {'find_any_by_id', 1, fun(99) ->
                        {ok, #{
                            <<"group_id">> => 66,
                            <<"task_id">> => <<"task_uid_9">>,
                            <<"deleted_at">> => <<"2026-02-24T08:00:00+08:00">>
                        }}
                    end},
                    {'restore_tx', 2, fun(_Conn, 99) -> {ok, 1} end}
                ]},
                {user_log_repo, [
                    {'add', 1, fun(Data) ->
                        put(task_restore_audit_data, Data),
                        {ok, 1}
                    end}
                ]},
                %% T7 归档写守卫收口适配：personal 直通 + with_tx 直跑
                {workspace_resolver, [{'resolve_workspace', 1, fun(_) -> personal end}]},
                {elib_pg, [{'with_tx', 1, fun(TxFun) -> TxFun(fake_conn) end}]},
                {elib_response, [
                    {'success', 3, fun(Req, Payload, Msg) ->
                        Req#{response_status => 200, payload => Payload, msg => Msg}
                    end}
                ]}
            ],
        fun() ->
            put(task_restore_audit_data, undefined),
            Req = #{method => <<"POST">>},
            {ok, RespReq, _State} = adm_group_task_handler:init(Req, #{
                action => task_restore, adm_user_id => 9001
            }),
            ?assertEqual(200, maps:get(response_status, RespReq)),
            ?assertEqual("操作成功", maps:get(msg, RespReq)),
            AuditData = get(task_restore_audit_data),
            ?assertEqual(902, maps:get(type, AuditData)),
            ?assertEqual(9001, maps:get(uid, AuditData)),
            AuditBody = jsone:decode(maps:get(body, AuditData)),
            ?assertEqual(<<"restore_task">>, maps:get(<<"action">>, AuditBody)),
            ?assertEqual(66, maps:get(<<"group_id">>, AuditBody)),
            ?assertEqual(99, maps:get(<<"target_id">>, AuditBody)),
            Extra = maps:get(<<"extra">>, AuditBody),
            ?assertEqual(<<"task">>, maps:get(<<"scope">>, Extra)),
            ?assertEqual(<<"task_uid_9">>, maps:get(<<"task_id">>, Extra))
        end
    ).

init_task_restore_permission_denied_test_() ->
    ?WITH_MECKS(
        group_task_feature_enabled_mocks() ++
            [
                {adm_user_logic, [
                    {'find', 3, fun(9003, <<"id,role_id">>, _Key) ->
                        #{<<"id">> => 9003, <<"role_id">> => 3}
                    end}
                ]},
                {group_task_repo, [
                    {'restore', 1, fun(_TaskPk) ->
                        erlang:error(should_not_restore_task_when_permission_denied)
                    end}
                ]},
                {elib_response, [
                    {'error', 3, fun(Req, Msg, Code) ->
                        Req#{response_status => Code, error_msg => Msg}
                    end}
                ]}
            ],
        fun() ->
            Req = #{method => <<"POST">>},
            {ok, RespReq, _State} = adm_group_task_handler:init(Req, #{
                action => task_restore, adm_user_id => 9003
            }),
            ?assertEqual(403, maps:get(response_status, RespReq)),
            ?assertEqual(0, meck:num_calls(group_task_repo, restore, 1))
        end
    ).

init_task_delete_success_writes_audit_test_() ->
    ?WITH_MECKS(
        group_task_feature_enabled_mocks() ++
            [
                {adm_user_logic, [
                    {'find', 3, fun(9001, <<"id,role_id">>, _Key) ->
                        #{<<"id">> => 9001, <<"role_id">> => 2}
                    end}
                ]},
                {elib_param, [
                    {'post', 1, fun(_Req) -> #{<<"task_id">> => <<"99">>} end}
                ]},
                {group_task_repo, [
                    {'find_by_id', 1, fun(99) ->
                        {ok, #{<<"group_id">> => 66, <<"task_id">> => <<"task_uid_9">>}}
                    end},
                    {'soft_delete_tx', 2, fun(_Conn, 99) -> {ok, 1} end}
                ]},
                {user_log_repo, [
                    {'add', 1, fun(Data) ->
                        put(task_audit_data, Data),
                        {ok, 1}
                    end}
                ]},
                %% T7 归档写守卫收口适配：personal 直通 + with_tx 直跑
                {workspace_resolver, [{'resolve_workspace', 1, fun(_) -> personal end}]},
                {elib_pg, [{'with_tx', 1, fun(TxFun) -> TxFun(fake_conn) end}]},
                {elib_response, [
                    {'success', 3, fun(Req, Payload, Msg) ->
                        Req#{response_status => 200, payload => Payload, msg => Msg}
                    end}
                ]}
            ],
        fun() ->
            put(task_audit_data, undefined),
            Req = #{method => <<"POST">>},
            {ok, RespReq, _State} = adm_group_task_handler:init(Req, #{
                action => task_delete, adm_user_id => 9001
            }),
            ?assertEqual(200, maps:get(response_status, RespReq)),
            ?assertEqual("操作成功", maps:get(msg, RespReq)),
            AuditData = get(task_audit_data),
            ?assertEqual(902, maps:get(type, AuditData)),
            ?assertEqual(9001, maps:get(uid, AuditData)),
            AuditBody = jsone:decode(maps:get(body, AuditData)),
            ?assertEqual(<<"delete_task">>, maps:get(<<"action">>, AuditBody)),
            ?assertEqual(66, maps:get(<<"group_id">>, AuditBody)),
            ?assertEqual(99, maps:get(<<"target_id">>, AuditBody)),
            Extra = maps:get(<<"extra">>, AuditBody),
            ?assertEqual(<<"task">>, maps:get(<<"scope">>, Extra)),
            ?assertEqual(<<"task_uid_9">>, maps:get(<<"task_id">>, Extra))
        end
    ).

init_task_detail_supports_task_uid_test_() ->
    ?WITH_MECKS(
        group_task_feature_enabled_mocks() ++
            [
                {adm_user_logic, [
                    {'find', 3, fun(9001, <<"id,role_id">>, _Key) ->
                        #{<<"id">> => 9001, <<"role_id">> => 2}
                    end}
                ]},
                {elib_param, [
                    {'binary', 3, fun(task_id, _Req, _Default) -> {ok, <<"task_uid_1">>} end}
                ]},
                {group_task_repo, [
                    {'find_by_task_id', 1, fun(<<"task_uid_1">>) ->
                        {ok, #{<<"id">> => 88}}
                    end}
                ]},
                {group_task_logic, [
                    {'detail', 1, fun(88) ->
                        {ok, #{<<"id">> => 88, <<"task_id">> => <<"task_uid_1">>}}
                    end}
                ]},
                {elib_response, [
                    {'success', 2, fun(Req, Payload) ->
                        Req#{response_status => 200, payload => Payload}
                    end}
                ]}
            ],
        fun() ->
            Req = #{method => <<"GET">>},
            {ok, RespReq, _State} = adm_group_task_handler:init(Req, #{
                action => task_detail, adm_user_id => 9001
            }),
            ?assertEqual(200, maps:get(response_status, RespReq)),
            Payload = maps:get(payload, RespReq),
            ?assertEqual(88, maps:get(<<"id">>, Payload))
        end
    ).

init_task_delete_soft_delete_success_test_() ->
    ?WITH_MECKS(
        group_task_feature_enabled_mocks() ++
            [
                {adm_user_logic, [
                    {'find', 3, fun(9002, <<"id,role_id">>, _Key) ->
                        #{<<"id">> => 9002, <<"role_id">> => 2}
                    end}
                ]},
                {elib_param, [
                    {'post', 1, fun(_Req) -> #{<<"task_id">> => <<"99">>} end}
                ]},
                {group_task_repo, [
                    {'find_by_id', 1, fun(99) ->
                        {ok, #{<<"group_id">> => 66, <<"task_id">> => <<"task_uid_1">>}}
                    end},
                    {'soft_delete_tx', 2, fun(_Conn, 99) -> {ok, 1} end}
                ]},
                %% T7 归档写守卫收口适配：personal 直通 + with_tx 直跑
                {workspace_resolver, [{'resolve_workspace', 1, fun(_) -> personal end}]},
                {elib_pg, [{'with_tx', 1, fun(TxFun) -> TxFun(fake_conn) end}]},
                {elib_response, [
                    {'success', 3, fun(Req, Payload, Msg) ->
                        Req#{response_status => 200, payload => Payload, msg => Msg}
                    end}
                ]}
            ],
        fun() ->
            Req = #{method => <<"POST">>},
            {ok, RespReq, _State} = adm_group_task_handler:init(Req, #{
                action => task_delete, adm_user_id => 9002
            }),
            ?assertEqual(200, maps:get(response_status, RespReq)),
            ?assertEqual("操作成功", maps:get(msg, RespReq))
        end
    ).

%%%===================================================================
%%% 企业菜单入口服务端强制过滤（plan §13.1；preset 只表达 UI 状态）
%%%===================================================================
