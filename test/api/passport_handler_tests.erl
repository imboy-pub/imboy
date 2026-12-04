-module(passport_handler_tests).
-include_lib("eunit/include/eunit.hrl").
-include("eunit_setup.hrl").

%%%===================================================================
%%% @doc
%%% passport_handler 当前接口回归测试
%%%
%%% 这些用例贴合当前 handler/logic 签名，验证：
%%% - signup / find_password 通过 handle_logic_result 收口
%%% - login 走 do_login/5 与 setting 注入
%%% - refreshtoken 走当前 decrypt_token / pluck_value 分支
%%%===================================================================

signup_test_() ->
    ?WITH_MECKS(
        [
            {elib_param, [
                {'post', 1, fun(_Req) ->
                    #{
                        <<"type">> => <<"email">>,
                        <<"account">> => <<"test@example.com">>,
                        <<"pwd">> => <<"password123">>,
                        <<"code">> => <<"123456">>,
                        <<"rsa_encrypt">> => <<"0">>
                    }
                end}
            ]},
            {cowboy_req, [
                {'header', 3, fun(_Name, _Req, Default) -> Default end}
            ]},
            {elib_cipher, [
                {'safe_rsa_decrypt', 2, fun(Pwd, _RsaEncrypt) -> Pwd end}
            ]},
            {passport_logic, [
                {'do_signup', 5, fun(
                    <<"email">>, <<"test@example.com">>, <<"password123">>, <<"123456">>, PostVals
                ) ->
                    ?assertEqual(<<"127.0.0.1">>, maps:get(<<"ip">>, PostVals)),
                    {ok, #{<<"uid">> => <<"12345">>}}
                end}
            ]},
            {elib_response, [
                {'handle_logic_result', 2, fun(_Req, {ok, Data}) ->
                    cowboy_req_h:new(#{
                        response_status => 200,
                        response_body => Data
                    })
                end}
            ]}
        ],
        fun() ->
            MockReq = cowboy_req_h:new(#{method => <<"POST">>}),
            {ok, Req, _State} = passport_handler:init(MockReq, #{action => signup}),
            {StatusCode, _, Body} = cowboy_req_h:response(Req),
            ?assertEqual(200, StatusCode),
            ?assertEqual(<<"12345">>, maps:get(<<"uid">>, Body))
        end
    ).

find_password_test_() ->
    ?WITH_MECKS(
        [
            {elib_param, [
                {'post', 1, fun(_Req) ->
                    #{
                        <<"type">> => <<"email">>,
                        <<"account">> => <<"test@example.com">>,
                        <<"pwd">> => <<"new-password">>,
                        <<"code">> => <<"654321">>,
                        <<"rsa_encrypt">> => <<"0">>
                    }
                end}
            ]},
            {cowboy_req, [
                {'header', 3, fun(_Name, _Req, Default) -> Default end}
            ]},
            {elib_cipher, [
                {'safe_rsa_decrypt', 2, fun(Pwd, _RsaEncrypt) -> Pwd end}
            ]},
            {passport_logic, [
                {'find_password', 5, fun(
                    <<"email">>, <<"test@example.com">>, <<"new-password">>, <<"654321">>, PostVals
                ) ->
                    ?assertEqual(<<"127.0.0.1">>, maps:get(<<"ip">>, PostVals)),
                    {ok, #{}}
                end}
            ]},
            {elib_response, [
                {'handle_logic_result', 2, fun(_Req, {ok, Data}) ->
                    cowboy_req_h:new(#{
                        response_status => 200,
                        response_body => Data
                    })
                end}
            ]}
        ],
        fun() ->
            MockReq = cowboy_req_h:new(#{method => <<"POST">>}),
            {ok, Req, _State} = passport_handler:init(MockReq, #{action => find_password}),
            {StatusCode, _, _Body} = cowboy_req_h:response(Req),
            ?assertEqual(200, StatusCode)
        end
    ).

login_test_() -> login_result_test(ok).

login_device_failure_test_() -> login_result_test({error, synthetic_device_write_failure}).

login_result_test(DeviceResult) ->
    ?WITH_MECKS(
        [
            {elib_param, [
                {'post', 1, fun(_Req) ->
                    #{
                        <<"type">> => <<"email">>,
                        <<"account">> => <<"test@example.com">>,
                        <<"pwd">> => <<"password123">>,
                        <<"rsa_encrypt">> => <<"0">>
                    }
                end}
            ]},
            {cowboy_req, [
                {'header', 3, fun
                    (<<"x-forwarded-for">>, _Req, _Default) -> <<"127.0.0.1">>;
                    (<<"cos">>, _Req, _Default) -> <<"ios">>;
                    (<<"did">>, _Req, _Default) -> <<"device-1">>;
                    (<<"dname">>, _Req, _Default) -> <<"iPhone">>;
                    (_Name, _Req, Default) -> Default
                end}
            ]},
            {elib_cipher, [
                {'safe_rsa_decrypt', 2, fun(Pwd, _RsaEncrypt) -> Pwd end}
            ]},
            {passport_logic, [
                {'record_login_device', 2, fun(12345, PostVals) ->
                    ?assertEqual(<<"device-1">>, maps:get(<<"did">>, PostVals)),
                    DeviceResult
                end},
                {'do_login', 5, fun(
                    <<"email">>,
                    <<"test@example.com">>,
                    <<"password123">>,
                    <<"ios">>,
                    <<"device-1">>
                ) ->
                    {ok, #{
                        <<"uid">> => <<"12345">>,
                        <<"account">> => <<"test@example.com">>
                    }}
                end}
            ]},
            {user_setting_ds, [
                {'find_by_uid', 1, fun(12345) ->
                    #{<<"theme">> => <<"light">>, <<"language">> => <<"zh-CN">>}
                end}
            ]},
            {elib_response, [
                {'error_with_status', 4, fun(_Req, 503, _Message, 503) ->
                    cowboy_req_h:new(#{response_status => 503, response_body => #{}})
                end},
                {'success', 3, fun(_Req, Data, _Message) ->
                    cowboy_req_h:new(#{
                        response_status => 200,
                        response_body => Data
                    })
                end}
            ]}
        ],
        fun() ->
            with_user_server(fun() ->
                MockReq = cowboy_req_h:new(#{method => <<"POST">>}),
                {ok, Req, _State} = passport_handler:init(MockReq, #{action => login}),
                {StatusCode, _, Body} = cowboy_req_h:response(Req),
                case DeviceResult of
                    ok ->
                        ?assertEqual(200, StatusCode),
                        ?assertMatch(#{<<"setting">> := _}, Body);
                    {error, _} ->
                        ?assertEqual(503, StatusCode),
                        ?assertNot(maps:is_key(<<"token">>, Body))
                end
            end)
        end
    ).

login_password_error_test_() ->
    ?WITH_MECKS(
        [
            {elib_param, [
                {'post', 1, fun(_Req) ->
                    #{
                        <<"type">> => <<"email">>,
                        <<"account">> => <<"test@example.com">>,
                        <<"pwd">> => <<"wrongpassword">>,
                        <<"rsa_encrypt">> => <<"0">>
                    }
                end}
            ]},
            {cowboy_req, [
                {'header', 3, fun
                    (<<"x-forwarded-for">>, _Req, _Default) -> <<"127.0.0.1">>;
                    (<<"cos">>, _Req, _Default) -> <<"ios">>;
                    (<<"did">>, _Req, _Default) -> <<"device-1">>;
                    (<<"dname">>, _Req, _Default) -> <<"iPhone">>;
                    (_Name, _Req, Default) -> Default
                end}
            ]},
            {elib_cipher, [
                {'safe_rsa_decrypt', 2, fun(Pwd, _RsaEncrypt) -> Pwd end}
            ]},
            {passport_logic, [
                {'do_login', 5, fun(
                    <<"email">>,
                    <<"test@example.com">>,
                    <<"wrongpassword">>,
                    <<"ios">>,
                    <<"device-1">>
                ) ->
                    {error, <<"密码错误"/utf8>>}
                end}
            ]},
            {elib_response, [
                {'error', 2, fun(_Req, _Message) ->
                    cowboy_req_h:new(#{
                        response_status => 401,
                        response_body => #{status => error}
                    })
                end}
            ]}
        ],
        fun() ->
            MockReq = cowboy_req_h:new(#{method => <<"POST">>}),
            {ok, Req, _State} = passport_handler:init(MockReq, #{action => login}),
            {StatusCode, _, _Body} = cowboy_req_h:response(Req),
            ?assertEqual(401, StatusCode)
        end
    ).

refresh_token_test_() ->
    ?WITH_MECKS(
        [
            {cowboy_req, [
                {'header', 2, fun(<<"imboy-refreshtoken">>, _Req) ->
                    <<"valid_refresh_token">>
                end}
            ]},
            {throttle, [
                {'check', 2, fun(_Type, _Token) -> {ok, 4, 1000} end}
            ]},
            {token_ds, [
                %% E2EE-013：decrypt_token 返回 6 元组（含绑定 DID + ep）；刷新以原 DID 重签。
                {'decrypt_token', 1, fun(<<"valid_refresh_token">>) ->
                    {ok, 12345, <<"2025-12-31">>, <<"rtk">>, <<"dev-1">>, 1}
                end},
                {'encrypt_token', 2, fun(12345, <<"dev-1">>) ->
                    <<"new_encrypted_token">>
                end}
            ]},
            {elib_pg, [
                {'pluck_value', 5, fun(_Table, _Column, _Conditions, _Options, _Default) ->
                    1
                end}
            ]},
            %% 刷新须校验 token 绑定的设备仍在（设备被移除 = token 吊销）。
            %% handler 现行契约调 ds 层 is_active_native（E2EE-013），mock 必须钉同层——
            %% 曾错钉 user_device_logic:is_active 未命中，真查 PG 无行 → 「设备已被移除」
            %% 假 401（2026-11-19 config 门修复后套件首次真跑暴露）。
            {user_device_ds, [
                {'is_active_native', 2, fun(12345, <<"dev-1">>) -> true end}
            ]},
            %% Task 10 / LT-04：rtk epoch 门（未 bump = 未吊销）
            {passport_logic, [
                {'refresh_session_epoch_valid', 3, fun(12345, <<"dev-1">>, 1) -> true end}
            ]},
            {elib_response, [
                {'success', 2, fun(_Req, Data) ->
                    cowboy_req_h:new(#{
                        response_status => 200,
                        response_body => Data
                    })
                end}
            ]}
        ],
        fun() ->
            MockReq = cowboy_req_h:new(#{method => <<"POST">>}),
            {ok, Req, _State} = passport_handler:init(MockReq, #{action => refreshtoken}),
            {StatusCode, _, Body} = cowboy_req_h:response(Req),
            ?assertEqual(200, StatusCode),
            ?assertEqual(<<"new_encrypted_token">>, maps:get(<<"token">>, Body))
        end
    ).

refresh_token_invalid_test_() ->
    ?WITH_MECKS(
        [
            {cowboy_req, [
                {'header', 2, fun(<<"imboy-refreshtoken">>, _Req) ->
                    <<"invalid_token">>
                end}
            ]},
            {throttle, [
                {'check', 2, fun(_Type, _Token) -> {ok, 4, 1000} end}
            ]},
            {token_ds, [
                {'decrypt_token', 1, fun(<<"invalid_token">>) ->
                    {error, 401, <<"invalid token">>, #{}}
                end}
            ]},
            {elib_response, [
                {'error', 3, fun(_Req, _Message, Code) ->
                    cowboy_req_h:new(#{
                        response_status => Code,
                        response_body => #{status => error}
                    })
                end}
            ]}
        ],
        fun() ->
            MockReq = cowboy_req_h:new(#{method => <<"POST">>}),
            {ok, Req, _State} = passport_handler:init(MockReq, #{action => refreshtoken}),
            {StatusCode, _, _Body} = cowboy_req_h:response(Req),
            ?assertEqual(401, StatusCode)
        end
    ).

with_user_server(TestFun) ->
    case whereis(user_server) of
        undefined ->
            Pid = spawn(fun user_server_loop/0),
            true = register(user_server, Pid),
            try
                TestFun()
            after
                unregister(user_server),
                exit(Pid, kill)
            end;
        _Pid ->
            TestFun()
    end.

user_server_loop() ->
    receive
        _Msg -> user_server_loop()
    end.

%% ===================================================================
%% Limiter V1（计划附录 C.6）：HTTP 协议映射
%% - limiter 服务不可用 → HTTP 503 envelope（code503，不泄凭据）
%% - 账户锁定 → 现有 HTTP200 + code1 + 锁定 msg（不冒充 429/503）
%% ===================================================================

-define(L3_LOCK_MSG, <<"失败次数过多，账户已临时锁定，请稍后再试"/utf8>>).

login_service_unavailable_test_() ->
    ?WITH_MECKS(
        [
            {elib_param, [
                {'post', 1, fun(_Req) ->
                    #{
                        <<"type">> => <<"email">>,
                        <<"account">> => <<"test@example.com">>,
                        <<"pwd">> => <<"password123">>,
                        <<"rsa_encrypt">> => <<"0">>
                    }
                end}
            ]},
            {cowboy_req, [
                {'header', 3, fun(_Name, _Req, Default) -> Default end}
            ]},
            {elib_cipher, [
                {'safe_rsa_decrypt', 2, fun(Pwd, _RsaEncrypt) -> Pwd end}
            ]},
            {passport_logic, [
                {'do_login', 5, fun(<<"email">>, _, _, _DType, _Did) ->
                    {error, service_unavailable}
                end}
            ]},
            {elib_response, [
                {'error_with_status', 4, fun(_Req, 503, Message, 503) ->
                    ?assertEqual(<<"服务暂不可用，请稍后重试"/utf8>>, Message),
                    cowboy_req_h:new(#{
                        response_status => 503,
                        response_body => #{code => 503, msg => Message}
                    })
                end}
            ]}
        ],
        fun() ->
            MockReq = cowboy_req_h:new(#{method => <<"POST">>}),
            {ok, Req, _State} = passport_handler:init(MockReq, #{action => login}),
            {StatusCode, _, Body} = cowboy_req_h:response(Req),
            ?assertEqual(503, StatusCode),
            ?assertEqual(503, maps:get(code, Body)),
            %% 服务不可用绝不返回凭据
            ?assertNot(maps:is_key(<<"token">>, Body))
        end
    ).

login_locked_message_test_() ->
    ?WITH_MECKS(
        [
            {elib_param, [
                {'post', 1, fun(_Req) ->
                    #{
                        <<"type">> => <<"email">>,
                        <<"account">> => <<"test@example.com">>,
                        <<"pwd">> => <<"password123">>,
                        <<"rsa_encrypt">> => <<"0">>
                    }
                end}
            ]},
            {cowboy_req, [
                {'header', 3, fun(_Name, _Req, Default) -> Default end}
            ]},
            {elib_cipher, [
                {'safe_rsa_decrypt', 2, fun(Pwd, _RsaEncrypt) -> Pwd end}
            ]},
            {passport_logic, [
                {'do_login', 5, fun(<<"email">>, _, _, _DType, _Did) ->
                    {error, ?L3_LOCK_MSG}
                end}
            ]},
            {elib_response, [
                %% 账户锁定走现有 HTTP200 + code1 envelope（C.6）
                {'error', 2, fun(_Req, Message) ->
                    ?assertEqual(?L3_LOCK_MSG, Message),
                    cowboy_req_h:new(#{
                        response_status => 200,
                        response_body => #{code => 1, msg => Message}
                    })
                end}
            ]}
        ],
        fun() ->
            MockReq = cowboy_req_h:new(#{method => <<"POST">>}),
            {ok, Req, _State} = passport_handler:init(MockReq, #{action => login}),
            {StatusCode, _, Body} = cowboy_req_h:response(Req),
            ?assertEqual(200, StatusCode),
            ?assertEqual(1, maps:get(code, Body)),
            ?assertEqual(?L3_LOCK_MSG, maps:get(msg, Body))
        end
    ).

refresh_unavailable_does_not_mint_credentials_test_() ->
    ?WITH_MECKS(
        [
            {cowboy_req, [{'header', 2, fun(<<"imboy-refreshtoken">>, _) -> <<"probe-rtk">> end}]},
            {throttle, [{'check', 2, fun
                (refreshtoken_second, _) -> {ok, 4, 1000};
                (refreshtoken_minute, _) -> rate_not_set
            end}]},
            {token_ds, [{'decrypt_token', 1, fun(_) -> error(must_not_mint_credentials) end}]},
            {elib_response, [{'error_with_status', 4, fun(_, Status, _, Code) ->
                #{status => Status, code => Code}
            end}]}
        ],
        fun() ->
            {ok, Req, _} = passport_handler:init(#{}, #{action => refreshtoken}),
            ?assertEqual(#{status => 503, code => 503}, Req),
            ?assertEqual(2, meck:num_calls(throttle, check, 2)),
            ?assertEqual(0, meck:num_calls(token_ds, decrypt_token, 1))
        end
    ).
