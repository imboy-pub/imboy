-module(adm_admin_handler_tests).
-include_lib("eunit/include/eunit.hrl").
-include("eunit_setup.hrl").

%%%===================================================================
%%% @doc
%%% adm_admin_handler 模块 EUnit 测试
%%%
%%% 目标：覆盖管理员列表、创建、分配角色的核心路径
%%%===================================================================

init_list_success_test_() ->
    ?WITH_MECKS(
        [
            {cowboy_req, [
                {'method', 1, fun(_Req) -> <<"GET">> end}
            ]},
            {adm_user_logic, [
                {'find', 3, fun(1001, <<"id,role_id">>, _Key) ->
                    #{<<"id">> => 1001, <<"role_id">> => [1]}
                end}
            ]},
            {elib_param, [
                {'page', 1, fun(_Req) -> {1, 10} end},
                {'int', 3, fun(Key, _Req, Default) ->
                    case Key of
                        status -> {ok, -1};
                        role_id -> {ok, -1};
                        _ -> {ok, Default}
                    end
                end},
                {'binary', 3, fun(keyword, _Req, _Default) -> {ok, <<>>} end}
            ]},
            {adm_user_repo, [
                {'tablename', 0, fun() -> <<"public.adm_user">> end}
            ]},
            {elib_pg, [
                {'one', 2, fun(_Sql, []) -> {ok, #{<<"count">> => 1}} end},
                {'query', 2, fun(_Sql, [10, 0]) ->
                    {ok, [
                        #{
                            <<"id">> => 9,
                            <<"account">> => <<"ops_9">>,
                            <<"nickname">> => <<"ops">>,
                            <<"role_id">> => [2],
                            <<"status">> => 1,
                            <<"login_count">> => 12
                        }
                    ]}
                end}
            ]},
            {elib_response, [
                {'success', 2, fun(Req, Payload) ->
                    Req#{response_status => 200, payload => Payload}
                end}
            ]}
        ],
        fun() ->
            Req = #{},
            {ok, RespReq, _State} = adm_admin_handler:init(Req, #{
                action => list, adm_user_id => 1001
            }),
            ?assertEqual(200, maps:get(response_status, RespReq)),
            Payload = maps:get(payload, RespReq),
            ?assertEqual(1, maps:get(total, Payload)),
            [Row | _] = maps:get(list, Payload),
            ?assertEqual(2, maps:get(<<"role_id">>, Row)),
            ?assertEqual([2], maps:get(<<"role_ids">>, Row))
        end
    ).

init_create_forbidden_without_permission_test_() ->
    ?WITH_MECKS(
        [
            {cowboy_req, [
                {'method', 1, fun(_Req) -> <<"POST">> end}
            ]},
            {adm_user_logic, [
                {'find', 3, fun(2001, <<"id,role_id">>, _Key) ->
                    #{<<"id">> => 2001, <<"role_id">> => [3]}
                end},
                {'save', 1, fun(_Data) -> erlang:error(should_not_save) end}
            ]},
            {elib_response, [
                {'error', 3, fun(Req, Msg, Code) ->
                    Req#{response_status => 403, error_msg => Msg, error_code => Code}
                end}
            ]}
        ],
        fun() ->
            Req = #{},
            {ok, RespReq, _State} = adm_admin_handler:init(Req, #{
                action => create, adm_user_id => 2001
            }),
            ?assertEqual(403, maps:get(response_status, RespReq)),
            ?assertEqual(<<"无权限操作"/utf8>>, maps:get(error_msg, RespReq)),
            ?assertEqual(0, meck:num_calls(adm_user_logic, save, 1))
        end
    ).

init_create_success_test_() ->
    ?WITH_MECKS(
        [
            {cowboy_req, [
                {'method', 1, fun(_Req) -> <<"POST">> end}
            ]},
            {adm_user_logic, [
                {'find', 3, fun(1001, <<"id,role_id">>, _Key) ->
                    #{<<"id">> => 1001, <<"role_id">> => [1]}
                end},
                {'save', 1, fun(Data) ->
                    ?assertEqual(<<"new_ops">>, maps:get(<<"account">>, Data)),
                    ?assertEqual([2], maps:get(<<"role_id">>, Data)),
                    ?assertEqual(1, maps:get(<<"status">>, Data)),
                    %% ADM-NICKNAME-MOJIBAKE-001：中文昵称必须按 UTF-8 原样落库。
                    %% 旧 normalize_binary 会把 UTF-8 字节当码点再编码，
                    %% "运营新号" 会落成 "ç..." 开头的双重编码乱码（列表页症状）。
                    ?assertEqual(<<"运营新号"/utf8>>, maps:get(<<"nickname">>, Data)),
                    %% ADM-CREATE-LOGIN-001：save 必须收到【解密后的明文】，
                    %% 而不是前端 RSA 密文（修复前这里收到的是密文本体）。
                    ?assertEqual(<<"123456">>, maps:get(<<"password">>, Data)),
                    {ok, 1}
                end}
            ]},
            {elib_cipher, [
                {'rsa_decrypt', 1, fun(<<"RSA_CT_123456">>) -> <<"123456">> end}
            ]},
            {elib_param, [
                {'post', 1, fun(_Req) ->
                    #{
                        <<"account">> => <<"new_ops">>,
                        <<"pwd">> => <<"RSA_CT_123456">>,
                        <<"nickname">> => <<"运营新号"/utf8>>,
                        <<"role_id">> => 2,
                        <<"status">> => 1
                    }
                end}
            ]},
            {elib_response, [
                {'success', 2, fun(Req, _Payload) ->
                    Req#{response_status => 200}
                end}
            ]}
        ],
        fun() ->
            Req = #{},
            {ok, RespReq, _State} = adm_admin_handler:init(Req, #{
                action => create, adm_user_id => 1001
            }),
            ?assertEqual(200, maps:get(response_status, RespReq)),
            ?assertEqual(1, meck:num_calls(adm_user_logic, save, 1))
        end
    ).

%% ADM-CREATE-LOGIN-001（2026-11-10）：解密失败（未配置私钥/密文非法）
%% 必须走参数错误分支且【不得入库】，绝不把密文或空值落库。
create_admin_bad_cipher_rejected_test_() ->
    ?WITH_MECKS(
        [
            {cowboy_req, [
                {'method', 1, fun(_Req) -> <<"POST">> end}
            ]},
            {adm_user_logic, [
                {'find', 3, fun(1001, <<"id,role_id">>, _Key) ->
                    #{<<"id">> => 1001, <<"role_id">> => [1]}
                end},
                {'save', 1, fun(_Data) -> {error, <<"should_not_reach">>} end}
            ]},
            {elib_cipher, [
                {'rsa_decrypt', 1, fun(_CipherText) -> undefined end}
            ]},
            {elib_param, [
                {'post', 1, fun(_Req) ->
                    #{
                        <<"account">> => <<"new_ops">>,
                        <<"pwd">> => <<"GARBAGE_CIPHERTEXT">>,
                        <<"role_id">> => 2,
                        <<"status">> => 1
                    }
                end}
            ]},
            {elib_response, [
                {'error', 3, fun(Req, _Msg, _Code) ->
                    Req#{response_status => 400}
                end}
            ]}
        ],
        fun() ->
            Req = #{},
            {ok, RespReq, _State} = adm_admin_handler:init(Req, #{
                action => create, adm_user_id => 1001
            }),
            ?assertEqual(400, maps:get(response_status, RespReq)),
            ?assertEqual(0, meck:num_calls(adm_user_logic, save, 1))
        end
    ).

%% ADM-CREATE-LOGIN-001：真实往返——save 收到的解密明文经真实
%% elib_password:generate/verify 必须能通过校验（修复前恒 errorPassword 的那条链）。
create_admin_roundtrip_login_ok_test_() ->
    Plaintext = <<"RoundTrip2026">>,
    ?WITH_MECKS(
        [
            {cowboy_req, [
                {'method', 1, fun(_Req) -> <<"POST">> end}
            ]},
            {adm_user_logic, [
                {'find', 3, fun(1001, <<"id,role_id">>, _Key) ->
                    #{<<"id">> => 1001, <<"role_id">> => [1]}
                end},
                {'save', 1, fun(Data) ->
                    put(roundtrip_captured, Data),
                    {ok, 1}
                end}
            ]},
            {elib_cipher, [
                {'rsa_decrypt', 1, fun(<<"RSA_CT_RT">>) -> Plaintext end}
            ]},
            {elib_param, [
                {'post', 1, fun(_Req) ->
                    #{
                        <<"account">> => <<"rt_ops">>,
                        <<"pwd">> => <<"RSA_CT_RT">>,
                        <<"role_id">> => 2,
                        <<"status">> => 1
                    }
                end}
            ]},
            {elib_response, [
                {'success', 2, fun(Req, _Payload) ->
                    Req#{response_status => 200}
                end}
            ]}
        ],
        fun() ->
            Req = #{},
            {ok, RespReq, _State} = adm_admin_handler:init(Req, #{
                action => create, adm_user_id => 1001
            }),
            ?assertEqual(200, maps:get(response_status, RespReq)),
            Data = erase(roundtrip_captured),
            Pwd = maps:get(<<"password">>, Data, <<>>),
            ?assertEqual(Plaintext, Pwd),
            Hash = elib_password:generate(Pwd),
            ?assertMatch({ok, _}, elib_password:verify(Pwd, Hash)),
            ok
        end
    ).

init_assign_role_success_and_flush_cache_test_() ->
    ?WITH_MECKS(
        [
            {cowboy_req, [
                {'method', 1, fun(_Req) -> <<"PUT">> end}
            ]},
            {adm_user_logic, [
                {'find', 3, fun(1001, <<"id,role_id">>, _Key) ->
                    #{<<"id">> => 1001, <<"role_id">> => [1]}
                end},
                {'assign_roles', 2, fun(9, [3]) -> ok end}
            ]},
            {elib_param, [
                {'post', 1, fun(_Req) -> #{<<"admin_id">> => 9, <<"role_id">> => 3} end}
            ]},
            {imboy_cache, [
                {'invalidate', 1, fun(_Key) -> ok end}
            ]},
            {elib_response, [
                {'success', 2, fun(Req, _Payload) ->
                    Req#{response_status => 200}
                end}
            ]}
        ],
        fun() ->
            Req = #{},
            {ok, RespReq, _State} = adm_admin_handler:init(Req, #{
                action => assign_role, adm_user_id => 1001
            }),
            ?assertEqual(200, maps:get(response_status, RespReq)),
            ?assertEqual(1, meck:num_calls(adm_user_logic, assign_roles, 2)),
            assert_admin_cache_invalidated(9)
        end
    ).

%%% ===================================================================
%%% config_product_experience（双体验 v2.5.2 WP7/T11；只读，无运行时写接口）
%%% ===================================================================

config_product_experience_forbidden_without_settings_view_test_() ->
    ?WITH_MECKS(
        [
            {cowboy_req, [
                {'method', 1, fun(_Req) -> <<"GET">> end}
            ]},
            {adm_user_logic, [
                {'find', 3, fun(3001, <<"id,role_id">>, _Key) ->
                    #{<<"id">> => 3001, <<"role_id">> => [3]}
                end}
            ]},
            {adm_index_handler, [
                {'role_acl', 1, fun(3) -> {<<"audit_admin">>, [], []} end}
            ]},
            {elib_response, [
                {'error', 3, fun(Req, Msg, Code) ->
                    Req#{response_status => Code, error_msg => Msg}
                end}
            ]}
        ],
        fun() ->
            {ok, RespReq, _} = adm_admin_handler:init(
                #{}, #{action => config_product_experience, adm_user_id => 3001}
            ),
            ?assertEqual(403, maps:get(response_status, RespReq))
        end
    ).

config_product_experience_success_payload_test_() ->
    with_product_experience(
        workspace,
        ?WITH_MECKS(
            [
                {cowboy_req, [
                    {'method', 1, fun(_Req) -> <<"GET">> end}
                ]},
                {adm_user_logic, [
                    {'find', 3, fun(1001, <<"id,role_id">>, _Key) ->
                        #{<<"id">> => 1001, <<"role_id">> => [1]}
                    end}
                ]},
                {adm_index_handler, [
                    {'role_acl', 1, fun(1) -> {<<"super_admin">>, [<<"settings:view">>], []} end}
                ]},
                {elib_response, [
                    {'success', 2, fun(Req, Payload) ->
                        Req#{response_status => 200, payload => Payload}
                    end}
                ]},
                {product_experience, [
                    {'effective_binary', 0, fun() -> <<"workspace">> end},
                    {'config_version', 0, fun() -> <<"abc123def456abc1">> end}
                ]}
            ],
            fun() ->
                {ok, RespReq, _} = adm_admin_handler:init(
                    #{}, #{action => config_product_experience, adm_user_id => 1001}
                ),
                ?assertEqual(200, maps:get(response_status, RespReq)),
                Payload = maps:get(payload, RespReq),
                ?assertEqual(
                    <<"workspace">>, maps:get(<<"effective_product_experience">>, Payload)
                ),
                ?assertEqual(<<"abc123def456abc1">>, maps:get(<<"config_version">>, Payload)),
                ?assertEqual(<<"workspace">>, maps:get(<<"configured_value">>, Payload)),
                ?assertEqual(<<"workspace">>, maps:get(<<"configured_raw">>, Payload)),
                ?assertEqual(<<"install_env">>, maps:get(<<"source">>, Payload)),
                ?assertEqual(<<"install">>, maps:get(<<"level">>, Payload))
            end
        )
    ).

config_product_experience_failsafe_visible_test_() ->
    %% 部署配置非法值 → effective fail-safe 为 chat，且 configured_raw 保留原始值可见
    with_product_experience(
        <<"workspce-typo">>,
        ?WITH_MECKS(
            [
                {cowboy_req, [
                    {'method', 1, fun(_Req) -> <<"GET">> end}
                ]},
                {adm_user_logic, [
                    {'find', 3, fun(1001, <<"id,role_id">>, _Key) ->
                        #{<<"id">> => 1001, <<"role_id">> => [1]}
                    end}
                ]},
                {adm_index_handler, [
                    {'role_acl', 1, fun(1) -> {<<"super_admin">>, [<<"settings:view">>], []} end}
                ]},
                {elib_response, [
                    {'success', 2, fun(Req, Payload) ->
                        Req#{response_status => 200, payload => Payload}
                    end}
                ]},
                {product_experience, [
                    {'effective_binary', 0, fun() -> <<"chat">> end},
                    {'config_version', 0, fun() -> <<"0000000000000000">> end}
                ]}
            ],
            fun() ->
                {ok, RespReq, _} = adm_admin_handler:init(
                    #{}, #{action => config_product_experience, adm_user_id => 1001}
                ),
                Payload = maps:get(payload, RespReq),
                ?assertEqual(<<"chat">>, maps:get(<<"effective_product_experience">>, Payload)),
                ?assertEqual(<<"workspce-typo">>, maps:get(<<"configured_raw">>, Payload)),
                ?assertEqual(<<"chat">>, maps:get(<<"configured_value">>, Payload))
            end
        )
    ).

%% ===================================================================
%% A-02 防自我提权（角色分配 / 停用）
%% ===================================================================

%% 不能给自己分配角色（self-grant 通道）
init_assign_role_self_rejected_test_() ->
    ?WITH_MECKS(
        [
            {cowboy_req, [
                {'method', 1, fun(_Req) -> <<"PUT">> end}
            ]},
            {adm_user_logic, [
                {'find', 3, fun(1001, <<"id,role_id">>, _Key) ->
                    #{<<"id">> => 1001, <<"role_id">> => [1]}
                end},
                {'assign_roles', 2, fun(_, _) -> erlang:error(should_not_assign) end}
            ]},
            {elib_param, [
                {'post', 1, fun(_Req) -> #{<<"admin_id">> => 1001, <<"role_id">> => 4} end}
            ]},
            {imboy_cache, [
                {'invalidate', 1, fun(_Key) -> ok end}
            ]},
            {elib_response, [
                {'error', 3, fun(Req, Msg, Code) ->
                    Req#{response_status => 403, error_msg => Msg, error_code => Code}
                end}
            ]}
        ],
        fun() ->
            {ok, RespReq, _State} = adm_admin_handler:init(#{}, #{
                action => assign_role, adm_user_id => 1001
            }),
            ?assertEqual(403, maps:get(response_status, RespReq)),
            ?assertEqual(<<"不能给自己分配角色"/utf8>>, maps:get(error_msg, RespReq)),
            ?assertEqual(0, meck:num_calls(adm_user_logic, assign_roles, 2)),
            ?assertEqual(0, meck:num_calls(imboy_cache, invalidate, 1))
        end
    ).

%% 不能授予超出自身权限集的角色：持 admins:assign_role 的自定义角色无法 assign role 1
init_assign_role_superset_rejected_test_() ->
    ?WITH_MECKS(
        [
            {cowboy_req, [
                {'method', 1, fun(_Req) -> <<"PUT">> end}
            ]},
            {adm_user_logic, [
                {'find', 3, fun(1001, <<"id,role_id">>, _Key) ->
                    #{<<"id">> => 1001, <<"role_id">> => [7]}
                end},
                {'assign_roles', 2, fun(_, _) -> erlang:error(should_not_assign) end}
            ]},
            {elib_param, [
                {'post', 1, fun(_Req) -> #{<<"admin_id">> => 2002, <<"role_id">> => 1} end}
            ]},
            {config_ds, [
                {'get', 2, fun
                    (<<"adm_role_permissions">>, _D) ->
                        #{<<"7">> => [<<"dashboard:view">>, <<"admins:assign_role">>]};
                    (_K, D) ->
                        D
                end}
            ]},
            {imboy_cache, [
                {'invalidate', 1, fun(_Key) -> ok end}
            ]},
            {elib_response, [
                {'error', 3, fun(Req, Msg, Code) ->
                    Req#{response_status => 403, error_msg => Msg, error_code => Code}
                end}
            ]}
        ],
        fun() ->
            {ok, RespReq, _State} = adm_admin_handler:init(#{}, #{
                action => assign_role, adm_user_id => 1001
            }),
            ?assertEqual(403, maps:get(response_status, RespReq)),
            ?assertEqual(<<"不能授予超出自身权限集的角色"/utf8>>, maps:get(error_msg, RespReq)),
            ?assertEqual(0, meck:num_calls(adm_user_logic, assign_roles, 2)),
            ?assertEqual(0, meck:num_calls(imboy_cache, invalidate, 1))
        end
    ).

%% 不能停用自己的管理员账号（自锁通道）
init_disable_self_rejected_test_() ->
    ?WITH_MECKS(
        [
            {cowboy_req, [
                {'method', 1, fun(_Req) -> <<"POST">> end}
            ]},
            {adm_user_logic, [
                {'find', 3, fun(1001, <<"id,role_id">>, _Key) ->
                    #{<<"id">> => 1001, <<"role_id">> => [1]}
                end},
                {'update_status', 2, fun(_, _) -> erlang:error(should_not_disable) end}
            ]},
            {elib_param, [
                {'post', 1, fun(_Req) -> #{<<"admin_id">> => 1001} end}
            ]},
            {elib_response, [
                {'error', 3, fun(Req, Msg, Code) ->
                    Req#{response_status => 403, error_msg => Msg, error_code => Code}
                end}
            ]}
        ],
        fun() ->
            {ok, RespReq, _State} = adm_admin_handler:init(#{}, #{
                action => disable, adm_user_id => 1001
            }),
            ?assertEqual(403, maps:get(response_status, RespReq)),
            ?assertEqual(<<"不能停用自己的账号"/utf8>>, maps:get(error_msg, RespReq))
        end
    ).

%% 停用改走 logic 层：恢复「不能禁用超级管理员」防护（旧实现直连 adm_user_ds:update 绕过）
init_disable_routes_through_logic_guard_test_() ->
    ?WITH_MECKS(
        [
            {cowboy_req, [
                {'method', 1, fun(_Req) -> <<"POST">> end}
            ]},
            {adm_user_logic, [
                {'find', 3, fun(1001, <<"id,role_id">>, _Key) ->
                    #{<<"id">> => 1001, <<"role_id">> => [1]}
                end},
                {'update_status', 2, fun(9, 0) -> ok end}
            ]},
            {adm_user_ds, [
                {'update', 2, fun(_, _) -> erlang:error(should_not_bypass_logic) end}
            ]},
            {elib_param, [
                {'post', 1, fun(_Req) -> #{<<"admin_id">> => 9} end}
            ]},
            {imboy_cache, [
                {'invalidate', 1, fun(_Key) -> ok end}
            ]},
            {elib_response, [
                {'success', 2, fun(Req, _Payload) -> Req#{response_status => 200} end}
            ]}
        ],
        fun() ->
            {ok, RespReq, _State} = adm_admin_handler:init(#{}, #{
                action => disable, adm_user_id => 1001
            }),
            ?assertEqual(200, maps:get(response_status, RespReq)),
            ?assertEqual(1, meck:num_calls(adm_user_logic, update_status, 2)),
            ?assertEqual(0, meck:num_calls(adm_user_ds, update, 2)),
            assert_admin_cache_invalidated(9)
        end
    ).

%% 使用真实 env 的独立 fixture，失败/超时也恢复；不 mock VM 全局 application。
%% Restore the real env even on failure/timeout; never mock the global application API.
with_product_experience(Value, Test) ->
    {setup,
        fun() ->
            _ = eunit_runner:eunit_setup(),
            Previous = application:get_env(imboy, product_experience),
            ok = application:set_env(imboy, product_experience, Value),
            Previous
        end,
        fun
            (undefined) -> application:unset_env(imboy, product_experience);
            ({ok, Previous}) -> application:set_env(imboy, product_experience, Previous)
        end, Test}.

assert_admin_cache_invalidated(AdminId) ->
    Namespaces = [
        adm_user_current,
        adm_user_rbac,
        adm_user_admin_permission,
        adm_user_permission,
        adm_user_group_permission,
        adm_user_moment_permission,
        adm_user_report_permission,
        adm_user_feedback_permission,
        adm_user_stats_permission
    ],
    ?assertEqual(length(Namespaces), meck:num_calls(imboy_cache, invalidate, 1)),
    lists:foreach(
        fun(Namespace) ->
            ?assertEqual(1, meck:num_calls(imboy_cache, invalidate, [{Namespace, AdminId}]))
        end,
        Namespaces
    ).
