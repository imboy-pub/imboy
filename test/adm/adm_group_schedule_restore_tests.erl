-module(adm_group_schedule_restore_tests).
-include_lib("eunit/include/eunit.hrl").
-include("eunit_setup.hrl").

%%%===================================================================
%%% @doc adm_group_schedule_handler 恢复（schedule_restore）动作 EUnit 测试
%%%
%%% 自 adm_group_handler_tests 拆出（file_size_ratchet：源文件基线已超限
%%% 只许缩小；测试原文搬移、无断言增删）。
%%%===================================================================

group_schedule_feature_enabled_mocks() ->
    [
        {imboy_feature, [
            {'ensure_enabled', 2, fun(_Req, group_schedule) -> ok end}
        ]}
    ].

init_schedule_restore_success_writes_audit_test_() ->
    ?WITH_MECKS(
        group_schedule_feature_enabled_mocks() ++
            [
                {adm_user_logic, [
                    {'find', 3, fun(9001, <<"id,role_id">>, _Key) ->
                        #{<<"id">> => 9001, <<"role_id">> => 2}
                    end}
                ]},
                {elib_param, [
                    {'post', 1, fun(_Req) -> #{<<"schedule_id">> => <<"sched_abc">>} end}
                ]},
                {group_schedule_repo, [
                    {'find_by_schedule_id', 1, fun(<<"sched_abc">>) ->
                        #{
                            <<"id">> => 77,
                            <<"group_id">> => 66,
                            <<"status">> => 4,
                            <<"schedule_id">> => <<"sched_abc">>
                        }
                    end},
                    {'update_status_tx', 3, fun(_Conn, 77, 1) ->
                        {ok, 1}
                    end}
                ]},
                {user_log_repo, [
                    {'add', 1, fun(Data) ->
                        put(schedule_restore_audit_data, Data),
                        {ok, 1}
                    end}
                ]},
                %% T7 归档写守卫收口适配：personal 直通 + with_tx 直跑
                {workspace_resolver, [{'resolve_workspace', 1, fun(_) -> personal end}]},
                {elib_pg, [
                    {'with_tx', 1, fun(TxFun) -> TxFun(fake_conn) end},
                    %% B′：update_status/2 非 4 分支先锁行（SELECT id,
                    %% schedule_id, status ... WHERE id=$1 FOR UPDATE）；
                    %% 行与身份查询均不带 group_id/creator_id →
                    %% stage_schedule_invalidate_tx 零副作用，本用例保持
                    %% restore 焦点、不触发 B′ 投递面。
                    {'query', 3, fun(_Conn, _Sql, _Params) ->
                        {ok, [
                            #{
                                <<"id">> => 77,
                                <<"schedule_id">> => <<"sched_abc">>,
                                <<"status">> => 4
                            }
                        ]}
                    end}
                ]},
                {elib_response, [
                    {'success', 3, fun(Req, Payload, Msg) ->
                        Req#{response_status => 200, payload => Payload, msg => Msg}
                    end}
                ]}
            ],
        fun() ->
            put(schedule_restore_audit_data, undefined),
            Req = #{method => <<"POST">>},
            {ok, RespReq, _State} = adm_group_schedule_handler:init(Req, #{
                action => schedule_restore, adm_user_id => 9001
            }),
            ?assertEqual(200, maps:get(response_status, RespReq)),
            ?assertEqual("操作成功", maps:get(msg, RespReq)),
            AuditData = get(schedule_restore_audit_data),
            ?assertEqual(902, maps:get(type, AuditData)),
            ?assertEqual(9001, maps:get(uid, AuditData)),
            AuditBody = jsone:decode(maps:get(body, AuditData)),
            ?assertEqual(<<"restore_schedule">>, maps:get(<<"action">>, AuditBody)),
            ?assertEqual(66, maps:get(<<"group_id">>, AuditBody)),
            ?assertEqual(<<"sched_abc">>, maps:get(<<"target_id">>, AuditBody)),
            Extra = maps:get(<<"extra">>, AuditBody),
            ?assertEqual(<<"schedule">>, maps:get(<<"scope">>, Extra)),
            ?assertEqual(77, maps:get(<<"schedule_pk">>, Extra)),
            ?assertEqual(4, maps:get(<<"previous_status">>, Extra)),
            ?assertEqual(1, maps:get(<<"target_status">>, Extra))
        end
    ).

init_schedule_restore_permission_denied_test_() ->
    ?WITH_MECKS(
        group_schedule_feature_enabled_mocks() ++
            [
                {adm_user_logic, [
                    {'find', 3, fun(9003, <<"id,role_id">>, _Key) ->
                        #{<<"id">> => 9003, <<"role_id">> => 3}
                    end}
                ]},
                {group_schedule_repo, [
                    {'update_status', 2, fun(_Id, _Status) ->
                        erlang:error(should_not_restore_schedule_when_permission_denied)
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
            {ok, RespReq, _State} = adm_group_schedule_handler:init(Req, #{
                action => schedule_restore, adm_user_id => 9003
            }),
            ?assertEqual(403, maps:get(response_status, RespReq)),
            ?assertEqual(0, meck:num_calls(group_schedule_repo, update_status, 2))
        end
    ).
