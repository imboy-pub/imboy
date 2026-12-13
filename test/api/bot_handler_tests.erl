-module(bot_handler_tests).
-include_lib("eunit/include/eunit.hrl").
-include("eunit_setup.hrl").

-define(PURE_MOCKS(Configs, Test),
    {timeout, 45, fun() ->
        pure_mock_fixture:run(fun() -> pure_mock_fixture:with_mocks(Configs, Test) end)
    end}
).

%%%===================================================================
%%% @doc bot_handler 的 API 层单元测试
%%% 覆盖：register 身份覆盖（H1 回归）、list_mine map 读取（H3 回归）、
%%%       update/disable 非属主拒绝（H2 回归）
%%%===================================================================

%% ===================================================================
%% register：owner_uid 一律取自 JWT 身份，忽略请求体
%% ===================================================================

register_ignores_body_owner_uid_test_() ->
    ?WITH_MECKS(
        [
            {elib_req, [
                {'body', 2, fun(_Req, _Opts) ->
                    {ok,
                        #{
                            <<"name">> => <<"EvilBot">>,
                            <<"username">> => <<"evil">>,
                            <<"owner_uid">> => 999
                        },
                        fake_req}
                end}
            ]},
            {bot_logic, [
                {'register', 1, fun(Data) ->
                    %% 关键断言：owner_uid 必须是 JWT 身份 100，而非请求体的 999
                    ?assertEqual(100, maps:get(owner_uid, Data)),
                    ?assertEqual(<<"EvilBot">>, maps:get(name, Data)),
                    {ok, #{<<"user_id">> => 1}}
                end}
            ]},
            {elib_response, [
                {'success', 2, fun(_Req, Data) ->
                    cowboy_req_h:new(#{response_status => 200, response_body => Data})
                end}
            ]}
        ],
        fun() ->
            MockReq = cowboy_req_h:new(#{method => <<"POST">>}),
            State = #{action => register, current_uid => 100},
            {ok, Req, _} = bot_handler:init(MockReq, State),
            {StatusCode, _, _} = cowboy_req_h:response(Req),
            ?ASSERT_EQUAL(200, StatusCode)
        end
    ).

%% ===================================================================
%% list_mine：从 map State 读 current_uid（H3 回归，proplists 读 map 必崩）
%% ===================================================================

list_mine_reads_current_uid_from_map_state_test_() ->
    ?WITH_MECKS(
        [
            {elib_param, [
                {'int', 3, fun(page, _Req, 1) -> {ok, 1} end}
            ]},
            {bot_logic, [
                {'list_mine', 2, fun(100, 1) ->
                    {ok, #{total => 0, page => 1, size => 20, list => []}}
                end}
            ]},
            {elib_response, [
                {'success', 2, fun(_Req, Data) ->
                    cowboy_req_h:new(#{response_status => 200, response_body => Data})
                end}
            ]}
        ],
        fun() ->
            MockReq = cowboy_req_h:new(#{method => <<"GET">>}),
            State = #{action => list_mine, current_uid => 100},
            {ok, Req, _} = bot_handler:init(MockReq, State),
            {StatusCode, _, Body} = cowboy_req_h:response(Req),
            ?ASSERT_EQUAL(200, StatusCode),
            ?ASSERT_EQUAL(0, maps:get(total, Body))
        end
    ).

%% ===================================================================
%% update：非属主请求被拒绝（H2 回归）
%% ===================================================================

update_rejects_non_owner_test_() ->
    ?WITH_MECKS(
        [
            {elib_req, [
                {'body', 2, fun(_Req, _Opts) ->
                    {ok,
                        #{
                            <<"bot_id">> => 1,
                            <<"webhook_url">> => <<"https://attacker.example.com/hook">>
                        },
                        fake_req}
                end}
            ]},
            {bot_logic, [
                {'update', 3, fun(1, Data, 999) ->
                    ?assertEqual(
                        #{webhook_url => <<"https://attacker.example.com/hook">>},
                        Data
                    ),
                    {error, <<"无权操作此 Bot"/utf8>>}
                end}
            ]},
            {elib_response, [
                {'error', 2, fun(_Req, _Reason) ->
                    cowboy_req_h:new(#{response_status => 200, response_body => #{errcode => 1}})
                end}
            ]}
        ],
        fun() ->
            MockReq = cowboy_req_h:new(#{method => <<"POST">>}),
            State = #{action => update, current_uid => 999},
            {ok, Req, _} = bot_handler:init(MockReq, State),
            {StatusCode, _, Body} = cowboy_req_h:response(Req),
            ?ASSERT_EQUAL(200, StatusCode),
            %% 业务错误经 errcode 表达（elib_response:error 返回 200 + errcode）
            ?ASSERT_EQUAL(1, maps:get(errcode, Body))
        end
    ).

%% ===================================================================
%% disable：属主身份透传到 logic（H2 回归）
%% ===================================================================

disable_passes_current_uid_to_logic_test_() ->
    ?WITH_MECKS(
        [
            {elib_req, [
                {'body', 2, fun(_Req, _Opts) ->
                    {ok, #{<<"bot_id">> => 1}, fake_req}
                end}
            ]},
            {bot_logic, [
                {'set_status', 3, fun(1, 0, 100) ->
                    {ok, #{<<"user_id">> => 1, <<"status">> => 0}}
                end}
            ]},
            {elib_response, [
                {'success', 2, fun(_Req, Data) ->
                    cowboy_req_h:new(#{response_status => 200, response_body => Data})
                end}
            ]}
        ],
        fun() ->
            MockReq = cowboy_req_h:new(#{method => <<"POST">>}),
            State = #{action => disable, current_uid => 100},
            {ok, Req, _} = bot_handler:init(MockReq, State),
            {StatusCode, _, Body} = cowboy_req_h:response(Req),
            ?ASSERT_EQUAL(200, StatusCode),
            ?ASSERT_EQUAL(0, maps:get(<<"status">>, Body))
        end
    ).

%% ===================================================================
%% send_message：api_token 认证 + 防骚扰前置校验（H4 回归）
%% ===================================================================

bot_direct_http_wal_test_() ->
    ?PURE_MOCKS(
        [
            {cowboy_req, [
                {header, 3, fun(<<"authorization">>, _, _) -> <<"Bearer test-token">> end}
            ]},
            {elib_req, [{body, 2, fun(Body, _) -> {ok, Body, fake_req} end}]},
            {msg_journal_bot_lease, [
                {authorize, 3, fun
                    (<<"test-token">>, 200, _) -> {ok, 1, #{proof => test}};
                    (<<"test-token">>, 201, _) -> {error, denied};
                    (<<"test-token">>, 202, _) -> {error, unavailable};
                    (<<"test-token">>, 203, _) -> {ok, 99, #{proof => test}}
                end}
            ]},
            {agent_rate_limiter, [
                {allow, 2, fun
                    (1, 1) -> allow;
                    (99, 99) -> {deny, rate_limited}
                end}
            ]},
            {msg_c2c_logic, [
                {send_bot, 5, fun bot_direct_test_commit/5}
            ]},
            {elib_response, [
                {success, 2, fun(_, Data) -> {200, Data} end},
                {error, 2, fun(_, Reason) -> {denied, Reason} end},
                {error_with_status, 4, fun(_, Code, Reason, Code) -> {Code, Reason} end}
            ]}
        ],
        fun() ->
            Id = <<"018f0000-0000-7000-8000-000000012345">>,
            Request = #{
                <<"to_uid">> => 200,
                <<"msg_id">> => Id,
                <<"payload">> => #{<<"text">> => <<"hello">>}
            },
            Ack = {200, #{<<"msg_id">> => Id, <<"conv_seq">> => 44}},
            ?assertEqual(Ack, bot_direct_http(Request)),
            ?assertEqual(Ack, bot_direct_http(Request#{<<"msg_id">> := string:uppercase(Id)})),
            ?assertEqual(
                {409, <<"idempotency_conflict">>},
                bot_direct_http(Request#{<<"payload">> := #{<<"text">> => <<"changed">>}})
            ),
            ?assertEqual(
                {503, <<"service_unavailable">>},
                bot_direct_http(Request#{<<"payload">> := #{<<"text">> => <<"no ack">>}})
            ),
            ?assertMatch({denied, _}, bot_direct_http(Request#{<<"to_uid">> := 201})),
            ?assertEqual(
                {503, <<"service_unavailable">>}, bot_direct_http(Request#{<<"to_uid">> := 202})
            ),
            ?assertMatch({denied, _}, bot_direct_http(Request#{<<"to_uid">> := 203})),
            ?assertMatch({denied, _}, bot_direct_http(Request#{<<"msg_id">> := <<"invalid-id">>})),
            ?assertMatch(
                {200, #{<<"msg_id">> := <<_:36/binary>>, <<"conv_seq">> := 44}},
                bot_direct_http(maps:remove(<<"msg_id">>, Request))
            ),
            ?assertEqual(5, meck:num_calls(msg_c2c_logic, send_bot, 5))
        end
    ).

bot_direct_http(Body) ->
    {ok, Response, _} = bot_handler:init(Body, #{action => send_message}),
    Response.

bot_direct_test_commit(
    Id,
    1,
    200,
    #{<<"payload">> := #{<<"text">> := <<"hello">>}, <<"created_at">> := CreatedAt},
    #{proof := test}
) ->
    <<Millis:48, _/binary>> = binary:decode_hex(binary:replace(Id, <<"-">>, <<>>, [global])),
    ?assertEqual(elib_dt:to_rfc3339(Millis, millisecond, "Z"), CreatedAt),
    self() ! {journal_commit_ack, #{<<"id">> => Id, <<"conv_seq">> => 44}},
    ok;
bot_direct_test_commit(_, 1, 200, #{<<"payload">> := #{<<"text">> := <<"changed">>}}, #{
    proof := test
}) ->
    {reply, #{<<"action">> => <<"idempotency_conflict">>}};
bot_direct_test_commit(_, 1, 200, #{<<"payload">> := #{<<"text">> := <<"no ack">>}}, #{
    proof := test
}) ->
    ok.

send_group_reply_uses_consumed_server_context_test_() ->
    ?PURE_MOCKS(
        [
            {imboy_feature, [{ensure_enabled, 2, fun(_, bot_webhook) -> ok end}]},
            {cowboy_req, [
                {'header', 3, fun(<<"authorization">>, _Req, _Default) ->
                    <<"Bearer valid_bot_token">>
                end}
            ]},
            {bot_ds, [
                {'find_by_token', 1, fun(<<"valid_bot_token">>) ->
                    {ok, #{<<"user_id">> => 1, <<"status">> => 1}}
                end}
            ]},
            {agent_rate_limiter, [
                {'allow', 2, fun(1, 1) -> allow end}
            ]},
            {elib_req, [
                {'body', 2, fun(_Req, _Opts) ->
                    {ok,
                        #{
                            <<"reply_context">> => <<"opaque-context">>,
                            <<"text">> => <<"bot reply">>,
                            <<"group_id">> => 999
                        },
                        fake_req}
                end}
            ]},
            {bot_webhook_logic, [
                {'consume_reply_context', 2, fun(<<"opaque-context">>, 1) ->
                    {ok, #{<<"group_id">> => 77}}
                end}
            ]},
            {bot_logic, [
                {'send_group_message', 3, fun(1, 77, <<"bot reply">>) ->
                    {ok, #{<<"msg_id">> => <<"group-msg">>}}
                end}
            ]},
            {elib_response, [
                {'success', 2, fun(_Req, Data) ->
                    cowboy_req_h:new(#{response_status => 200, response_body => Data})
                end}
            ]}
        ],
        fun() ->
            MockReq = cowboy_req_h:new(#{method => <<"POST">>}),
            {ok, Req, _} = bot_handler:init(MockReq, #{action => send_message}),
            {200, _, Body} = cowboy_req_h:response(Req),
            ?assertEqual(<<"group-msg">>, maps:get(<<"msg_id">>, Body))
        end
    ).

send_group_reply_rejects_invalid_context_without_sending_test_() ->
    ?PURE_MOCKS(
        [
            {imboy_feature, [{ensure_enabled, 2, fun(_, bot_webhook) -> ok end}]},
            {cowboy_req, [
                {'header', 3, fun(<<"authorization">>, _Req, _Default) ->
                    <<"Bearer valid_bot_token">>
                end}
            ]},
            {bot_ds, [
                {'find_by_token', 1, fun(<<"valid_bot_token">>) ->
                    {ok, #{<<"user_id">> => 1, <<"status">> => 1}}
                end}
            ]},
            {agent_rate_limiter, [
                {'allow', 2, fun(1, 1) -> allow end}
            ]},
            {elib_req, [
                {'body', 2, fun(_Req, _Opts) ->
                    {ok, #{<<"reply_context">> => <<"bad-context">>, <<"text">> => <<"x">>},
                        fake_req}
                end}
            ]},
            {bot_webhook_logic, [
                {'consume_reply_context', 2, fun(<<"bad-context">>, 1) ->
                    {error, invalid}
                end}
            ]},
            {bot_logic, [
                {'send_group_message', 3, fun(_, _, _) -> exit(send_should_not_be_called) end}
            ]},
            {elib_response, [
                {'error', 2, fun(_Req, Reason) ->
                    ?assertEqual(<<"reply_context 无效"/utf8>>, Reason),
                    cowboy_req_h:new(#{response_status => 200, response_body => #{errcode => 1}})
                end}
            ]}
        ],
        fun() ->
            MockReq = cowboy_req_h:new(#{method => <<"POST">>}),
            {ok, Req, _} = bot_handler:init(MockReq, #{action => send_message}),
            {200, _, Body} = cowboy_req_h:response(Req),
            ?assertEqual(1, maps:get(errcode, Body))
        end
    ).
