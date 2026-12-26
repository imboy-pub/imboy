-module(websocket_handler_tests).
-include_lib("eunit/include/eunit.hrl").
-include("eunit_setup.hrl").
-include("imboy_frame.hrl").

log_mocks() ->
    [
        {elib_log, [
            {'internal_log', 4, fun(_Level, _Msg, _Module, _Line) -> ok end},
            {'internal_log', 5, fun(_Level, _Fmt, _Args, _Module, _Line) -> ok end}
        ]}
    ].

init_device_throttle_exceeded_test_() ->
    ?WITH_MECKS(
        [
            {cowboy_req, [
                {'parse_qs', 1, fun(_) -> [] end},
                {'peer', 1, fun(_) -> {{127, 0, 0, 1}, 12345} end},
                {'header', 3, fun(_, _, _) -> undefined end},
                {'parse_header', 2, fun(_, _) -> undefined end},
                {'reply', 2, fun(429, _Req) -> req_429 end},
                {'set_resp_header', 3, fun(<<"retry-after">>, <<"1">>, Req) -> Req end}
            ]},
            {throttle, [
                {'check', 2, fun(throttle_ws_second, _Did) -> {limit_exceeded, 10, 60} end}
            ]},
            {elib_log, [
                {'warning', 2, fun(_Fmt, _Args) -> ok end}
            ]}
        ],
        fun() ->
            State0 = #{state_key => v},
            ?assertEqual({ok, req_429, State0}, websocket_handler:init(req0, State0))
        end
    ).

init_subprotocol_ok_test_() ->
    ?WITH_MECKS(
        [
            {cowboy_req, [
                {'parse_qs', 1, fun(_) -> [] end},
                {'peer', 1, fun(_) -> {{127, 0, 0, 1}, 12345} end},
                {'header', 3, fun
                    (<<"vsn">>, _, _) -> <<"1.0.0">>;
                    (<<"did">>, _, _) -> <<"did_1">>;
                    (<<"cos">>, _, _) -> <<"ios">>;
                    (<<"authorization">>, _, _) -> <<"token">>;
                    (_, _, Default) -> Default
                end},
                {'parse_header', 2, fun(_, _) -> undefined end}
            ]},
            {throttle, [
                {'check', 2, fun(Scope, _Did) when
                    Scope =:= throttle_ws_second; Scope =:= throttle_ws_minute
                ->
                    {ok, 9, 1000}
                end}
            ]},
            {websocket_ds, [
                {'check_subprotocols', 2, fun(undefined, _Req0) -> {ok, req1} end}
            ]}
        ],
        fun() ->
            {ok, Req1, State1} = websocket_handler:init(req0, #{}),
            ?assertEqual(req1, Req1),
            ?assertEqual(<<"did_1">>, maps:get(did, State1)),
            ?assertEqual(<<"ios">>, maps:get(dtype, State1))
        end
    ).

init_auth_path_test_() ->
    ?WITH_MECKS(
        [
            {cowboy_req, [
                {'parse_qs', 1, fun(_) -> [] end},
                {'peer', 1, fun(_) -> {{127, 0, 0, 1}, 12345} end},
                {'header', 3, fun
                    (<<"vsn">>, _, _) -> <<"1.0.0">>;
                    (<<"did">>, _, _) -> <<"did_2">>;
                    (<<"cos">>, _, _) -> <<"android">>;
                    (<<"authorization">>, _, _) -> <<"Bearer abc">>;
                    (_, _, Default) -> Default
                end},
                {'parse_header', 2, fun(_, _) -> undefined end}
            ]},
            {throttle, [
                {'check', 2, fun(Scope, _Did) when
                    Scope =:= throttle_ws_second; Scope =:= throttle_ws_minute
                ->
                    {ok, 9, 1000}
                end}
            ]},
            {websocket_ds, [
                {'check_subprotocols', 2, fun(undefined, _Req0) ->
                    {cowboy_websocket, req1, s, o}
                end},
                {'auth', 4, fun(parsed_auth, req1, State1, _Opt0) ->
                    {cowboy_websocket, req1, State1#{current_uid => 123}, #{idle_timeout => 128000}}
                end}
            ]},
            {auth_ds, [
                {'parse_authorization_header', 1, fun(<<"Bearer abc">>) -> parsed_auth end}
            ]}
        ],
        fun() ->
            {cowboy_websocket, Req1, State1, _Opt} = websocket_handler:init(req0, #{}),
            ?assertEqual(req1, Req1),
            ?assertEqual(123, maps:get(current_uid, State1))
        end
    ).

websocket_init_error_state_test_() ->
    ?WITH_MECKS(
        [
            {elib_dt, [
                {'now', 0, fun() -> 1700000000 end}
            ]}
        ],
        fun() ->
            State = #{error => 401},
            {reply, [{text, Bin}, close], State2, hibernate} = websocket_handler:websocket_init(
                State
            ),
            ?assertEqual(State, State2),
            Decoded = jsone:decode(Bin, [{object_format, map}]),
            ?assertEqual(401, maps:get(<<"code">>, Decoded))
        end
    ).

restricted_upgrade_notice_runs_after_recovery_test() ->
    Modules = [ws_admission, user_logic, msg_journal_ws_session, app_version_logic, elib_async],
    ok = meck:new(Modules, [passthrough, no_link]),
    try
        ok = meck:expect(ws_admission, admit, fun() -> {ok, 1} end),
        ok = meck:expect(user_logic, online, fun(_, _, _, _) -> ok end),
        ok = meck:expect(msg_journal_ws_session, attach, fun(State) -> {ok, State} end),
        ok = meck:expect(msg_journal_ws_session, renew_heartbeat, fun(State) ->
            {active, maps:remove(journal_restricted, State)}
        end),
        ok = meck:expect(app_version_logic, check, fun(_, _, _) ->
            #{<<"upgrade_type">> => <<"force">>, <<"vsn">> => <<"2.0.0">>}
        end),
        ok = meck:expect(elib_async, async, fun(Fun) ->
            _ = spawn(Fun),
            ok
        end),
        State = #{
            current_uid => 123,
            dtype => <<"android">>,
            did => <<"isolated-device">>,
            vsn => <<"1.0.0">>,
            journal_restricted => true
        },
        {ok, Restricted, hibernate} = websocket_handler:websocket_init(State),
        ?assertNot(meck:called(app_version_logic, check, '_')),
        {reply, {text, <<"PONG">>}, Recovered, hibernate} =
            websocket_handler:websocket_handle({text, <<"PING">>}, Restricted),
        ?assertNot(maps:is_key(journal_restricted, Recovered)),
        receive
            {reply, #{
                <<"action">> := <<"app_upgrade">>,
                <<"payload">> := #{<<"upgrade_type">> := <<"force">>, <<"vsn">> := <<"2.0.0">>}
            }} ->
                ok
        after 100 -> ?assert(false)
        end,
        ?assertEqual(1, meck:num_calls(app_version_logic, check, '_')),
        _ = erlang:cancel_timer(maps:get(offline_pull_retry_timer, Recovered)),
        ok
    after
        meck:unload(Modules)
    end.

online_register_failure_closes_with_1013_test() ->
    Modules = [ws_admission, user_logic, msg_journal_ws_session, elib_log],
    ok = meck:new(Modules, [passthrough, no_link]),
    try
        ok = meck:expect(ws_admission, admit, fun() -> {ok, 1} end),
        ok = meck:expect(msg_journal_ws_session, attach, fun(State) -> {ok, State} end),
        ok = meck:expect(user_logic, online, fun(_, _, _, _) -> {error, badpid} end),
        ok = meck:expect(elib_log, internal_log, 5, fun(_Level, _Msg, _Module, _Line) -> ok end),
        State = #{current_uid => 123, dtype => <<"android">>, did => <<"isolated-device">>},
        {reply, {close, 1013, <<"online_registry_unavailable">>}, State} =
            websocket_handler:websocket_init(State),
        ?assertEqual(1, meck:num_calls(user_logic, online, '_')),
        ?assert(
            meck:called(elib_log, internal_log, [
                warning, {ws_online_register_failed, 123, badpid}, '_', '_'
            ])
        )
    after
        meck:unload(Modules)
    end.

websocket_handle_ping_text_test_() ->
    State = #{current_uid => 123, did => <<"heartbeat-device">>},
    Renewed = State#{fixture_renewed => true},
    ?WITH_MECKS(
        [
            {msg_journal_ws_session, [
                {'renew_heartbeat', 1, fun(Seen) ->
                    ?assertEqual(State, Seen),
                    {active, Renewed}
                end}
            ]}
        ],
        fun() ->
            ?assertEqual(
                {reply, {text, <<"pong">>}, Renewed, hibernate},
                websocket_handler:websocket_handle({text, <<"ping">>}, State)
            ),
            ?assertEqual(1, meck:num_calls(msg_journal_ws_session, renew_heartbeat, 1))
        end
    ).

websocket_handle_client_ack_success_test_() ->
    ?WITH_MECKS(
        log_mocks() ++
            [
                {auth_ds, [
                    {'current_uid', 1, fun(_State) -> 123 end}
                ]},
                {websocket_logic, [
                    {'cancel_timer', 3, fun(123, <<"did_1">>, <<"msg_1">>) -> ok end}
                ]},
                {elib_dt, [
                    {'millisecond', 0, fun() -> 1700000000123 end}
                ]},
                {msg_c2c_logic, [
                    {'c2c_client_ack', 3, fun(<<"msg_1">>, 123, <<"did_1">>) -> ok end}
                ]}
            ],
        fun() ->
            State = #{did => <<"did_1">>, current_uid => 123},
            {reply, {text, Bin}, _, hibernate} = websocket_handler:websocket_handle(
                {text, <<"CLIENT_ACK,C2C,msg_1,did_1">>}, State
            ),
            Decoded = jsone:decode(Bin, [{object_format, map}]),
            ?assertEqual(<<"CLIENT_ACK_CONFIRM">>, maps:get(<<"action">>, Decoded))
        end
    ).

websocket_handle_webrtc_ack_does_not_poison_call_msg_id_test_() ->
    ?WITH_MECKS(
        log_mocks() ++
            [
                {auth_ds, [
                    {'current_uid', 1, fun(_State) -> 123 end}
                ]},
                {websocket_logic, [
                    {'cancel_timer', 3, fun(_, _, _) -> erlang:error(unexpected_cancel) end}
                ]},
                {elib_dt, [
                    {'millisecond', 0, fun() -> 1700000000123 end}
                ]}
            ],
        fun() ->
            State = #{did => <<"did_1">>, current_uid => 123},
            {reply, {text, Bin}, _, hibernate} = websocket_handler:websocket_handle(
                {text, <<"CLIENT_ACK,WEBRTC,call_msg_1,did_1">>}, State
            ),
            Decoded = jsone:decode(Bin, [{object_format, map}]),
            ?assertEqual(<<"CLIENT_ACK_CONFIRM">>, maps:get(<<"action">>, Decoded)),
            ?assertEqual(0, meck:num_calls(websocket_logic, cancel_timer, 3))
        end
    ).

websocket_handle_client_ack_did_mismatch_test_() ->
    ?WITH_MECKS(
        log_mocks() ++
            [
                {auth_ds, [
                    {'current_uid', 1, fun(_State) -> 123 end}
                ]},
                {elib_dt, [
                    {'millisecond', 0, fun() -> 1700000000123 end}
                ]}
            ],
        fun() ->
            State = #{did => <<"did_real">>, current_uid => 123},
            {reply, {text, Bin}, _, hibernate} = websocket_handler:websocket_handle(
                {text, <<"CLIENT_ACK,C2C,msg_1,did_fake">>}, State
            ),
            Decoded = jsone:decode(Bin, [{object_format, map}]),
            ?assertEqual(<<"CLIENT_ACK_ERROR">>, maps:get(<<"action">>, Decoded)),
            ?assertEqual(<<"did_mismatch">>, maps:get(<<"reason">>, Decoded))
        end
    ).

websocket_info_timeout_without_ack_resend_test_() ->
    ?WITH_MECKS(
        log_mocks() ++
            [
                {micro_community_access_logic, [
                    {'delivery_allowed', 2, fun(_, _) -> true end}
                ]},
                {ack_retry_cache, [
                    {'delete_if_value', 2, fun(_Key, _Ref) -> true end},
                    {'get', 1, fun(_Key) -> undefined end}
                ]},
                {message_ds, [
                    {'send_next', 6, fun(
                        1,
                        <<"msg_1">>,
                        <<"{\"id\":\"msg_1\",\"type\":\"C2C\"}">>,
                        [100, 200],
                        [<<"did_1">>],
                        true
                    ) ->
                        ok
                    end}
                ]}
            ],
        fun() ->
            State = #{current_uid => 1},
            Info =
                {timeout, ref1, {
                    [100, 200],
                    {1, <<"did_1">>, <<"msg_1">>},
                    <<"{\"id\":\"msg_1\",\"type\":\"C2C\"}">>
                }},
            {reply, {text, <<"{\"id\":\"msg_1\",\"type\":\"C2C\"}">>}, State2, hibernate} = websocket_handler:websocket_info(
                Info, State
            ),
            ?assertEqual(State, State2)
        end
    ).

positive_delay_chain_delivers_each_current_v2_message_test_() ->
    ?WITH_MECKS(
        log_mocks() ++
            [
                {micro_community_access_repo, [
                    {delivery_allowed_strict, 2, fun(9, 1) -> {ok, true} end}
                ]},
                {ack_retry_cache, [
                    {'delete_if_value', 2, fun(_, _) -> true end},
                    {'get', 1, fun(_) -> undefined end}
                ]},
                {message_ds, [{'send_next', 6, fun(_, _, _, _, _, _) -> ok end}]}
            ],
        fun() ->
            Msg = jsone:encode(#{
                <<"id">> => <<"offline-1">>, <<"type">> => <<"C2G">>, <<"to">> => 9
            }),
            State = #{current_uid => 1, protocol => json, framing => v2},
            ExpectedFrame = imboy_codec:wrap_v2_frame(?FRAME_TYPE_MSG_C2G, 0, Msg),
            lists:foreach(
                fun(Tail) ->
                    Info = {timeout, make_ref(), {Tail, {1, <<"did_1">>, <<"offline-1">>}, Msg}},
                    ?assertEqual(
                        {reply, {binary, ExpectedFrame}, State, hibernate},
                        websocket_handler:websocket_info(Info, State)
                    ),
                    ?assertEqual(
                        1,
                        meck:num_calls(
                            message_ds,
                            send_next,
                            [1, <<"offline-1">>, Msg, Tail, [<<"did_1">>], true]
                        )
                    )
                end,
                [[10000, 20000], [20000], []]
            ),
            ?assertEqual(
                3, meck:num_calls(micro_community_access_repo, delivery_allowed_strict, [9, 1])
            )
        end
    ).

websocket_info_stale_timeout_does_not_resend_test_() ->
    ?WITH_MECKS(
        log_mocks() ++
            [
                {ack_retry_cache, [
                    {'delete_if_value', 2, fun(_Key, stale_ref) -> false end},
                    {'get', 1, fun(_Key) -> erlang:error(unexpected_ack_lookup) end}
                ]},
                {message_ds, [
                    {'send_next', 6, fun(_, _, _, _, _, _) ->
                        erlang:error(unexpected_stale_retry)
                    end}
                ]}
            ],
        fun() ->
            State = #{current_uid => 1},
            Info =
                {timeout, stale_ref, {
                    [100, 200], {1, <<"did_1">>, <<"msg_stale">>}, <<"raw_stale">>
                }},
            ?assertEqual({ok, State, hibernate}, websocket_handler:websocket_info(Info, State)),
            ?assertEqual(0, meck:num_calls(ack_retry_cache, get, 1)),
            ?assertEqual(0, meck:num_calls(message_ds, send_next, 6))
        end
    ).

websocket_info_timeout_with_ack_received_skip_resend_test_() ->
    ?WITH_MECKS(
        log_mocks() ++
            [
                {ack_retry_cache, [
                    {'delete_if_value', 2, fun(_Key, _Ref) -> true end},
                    {'get', 1, fun(_Key) -> {ok, true} end}
                ]},
                {message_ds, [
                    {'send_next', 6, fun(_, _, _, _, _, _) ->
                        erlang:error(unexpected_send_next_call)
                    end}
                ]}
            ],
        fun() ->
            State = #{current_uid => 1},
            Info = {timeout, ref2, {[100, 200], {1, <<"did_1">>, <<"msg_2">>}, <<"raw_msg_2">>}},
            {ok, State2, hibernate} = websocket_handler:websocket_info(Info, State),
            ?assertEqual(State, State2),
            ?assertEqual(0, meck:num_calls(message_ds, send_next, 6))
        end
    ).

websocket_info_timeout_with_invalid_ack_flag_resend_test_() ->
    ?WITH_MECKS(
        log_mocks() ++
            [
                {micro_community_access_logic, [
                    {'delivery_allowed', 2, fun(_, _) -> true end}
                ]},
                {ack_retry_cache, [
                    {'delete_if_value', 2, fun(_Key, _Ref) -> true end},
                    {'get', 1, fun(_Key) -> {ok, <<"invalid">>} end}
                ]},
                {message_ds, [
                    {'send_next', 6, fun(
                        1,
                        <<"msg_3">>,
                        <<"{\"id\":\"msg_3\",\"type\":\"C2C\"}">>,
                        [100, 200],
                        [<<"did_1">>],
                        true
                    ) ->
                        ok
                    end}
                ]}
            ],
        fun() ->
            State = #{current_uid => 1},
            Info =
                {timeout, ref3, {
                    [100, 200],
                    {1, <<"did_1">>, <<"msg_3">>},
                    <<"{\"id\":\"msg_3\",\"type\":\"C2C\"}">>
                }},
            {reply, {text, <<"{\"id\":\"msg_3\",\"type\":\"C2C\"}">>}, State2, hibernate} = websocket_handler:websocket_info(
                Info, State
            ),
            ?assertEqual(State, State2),
            ?assertEqual(1, meck:num_calls(message_ds, send_next, 6))
        end
    ).

websocket_info_ack_cancel_from_remote_success_test_() ->
    ?WITH_MECKS(
        log_mocks() ++
            [
                {websocket_logic, [
                    {'handle_ack_cancel', 3, fun(1, <<"did_1">>, <<"msg_ack_1">>) -> ok end}
                ]}
            ],
        fun() ->
            State = #{current_uid => 1},
            Info = {ack_cancel, 1, <<"did_1">>, <<"msg_ack_1">>, 1700000000123},
            {ok, State2, hibernate} = websocket_handler:websocket_info(Info, State),
            ?assertEqual(State, State2),
            ?assertEqual(1, meck:num_calls(websocket_logic, handle_ack_cancel, 3))
        end
    ).

websocket_info_ack_cancel_from_remote_failure_is_tolerated_test_() ->
    ?WITH_MECKS(
        log_mocks() ++
            [
                {websocket_logic, [
                    {'handle_ack_cancel', 3, fun(_, _, _) ->
                        erlang:error(simulated_ack_cancel_failure)
                    end}
                ]}
            ],
        fun() ->
            State = #{current_uid => 1},
            Info = {ack_cancel, 1, <<"did_1">>, <<"msg_ack_2">>, 1700000000456},
            {ok, State2, hibernate} = websocket_handler:websocket_info(Info, State),
            ?assertEqual(State, State2)
        end
    ).

terminate_with_uid_calls_offline_test_() ->
    ?WITH_MECKS(
        log_mocks() ++
            [
                {user_logic, [
                    {'offline', 3, fun(123, _Pid, <<"did_1">>) -> ok end}
                ]}
            ],
        fun() ->
            ok = websocket_handler:terminate(normal, req, #{current_uid => 123, did => <<"did_1">>})
        end
    ).

%% ===================================================================
%% Protocol negotiation tests (迭代3)
%% ===================================================================

init_stores_protocol_json_test_() ->
    ?WITH_MECKS(
        [
            {cowboy_req, [
                {'parse_qs', 1, fun(_) -> [] end},
                {'peer', 1, fun(_) -> {{127, 0, 0, 1}, 12345} end},
                {'header', 3, fun
                    (<<"vsn">>, _, _) -> <<"1.0.0">>;
                    (<<"did">>, _, _) -> <<"did_proto">>;
                    (<<"cos">>, _, _) -> <<"android">>;
                    (<<"authorization">>, _, _) -> <<"Bearer abc">>;
                    (_, _, Default) -> Default
                end},
                {'parse_header', 2, fun(_, _) -> [<<"text">>] end}
            ]},
            {throttle, [
                {'check', 2, fun(Scope, _Did) when
                    Scope =:= throttle_ws_second; Scope =:= throttle_ws_minute
                ->
                    {ok, 9, 1000}
                end}
            ]},
            {websocket_ds, [
                {'check_subprotocols', 2, fun([<<"text">>], _Req) ->
                    {cowboy_websocket, req1, s, o}
                end},
                {'select_subprotocol', 1, fun([<<"text">>]) -> <<"text">> end},
                {'auth', 4, fun(_Auth, req1, State1, _Opt0) ->
                    {cowboy_websocket, req1, State1#{current_uid => 456}, #{idle_timeout => 128000}}
                end}
            ]},
            {auth_ds, [
                {'parse_authorization_header', 1, fun(_) -> parsed_auth end}
            ]}
        ],
        fun() ->
            {cowboy_websocket, _Req, State, _Opt} = websocket_handler:init(req0, #{}),
            ?assertEqual(json, maps:get(protocol, State))
        end
    ).

init_stores_protocol_protobuf_test_() ->
    ?WITH_MECKS(
        [
            {cowboy_req, [
                {'parse_qs', 1, fun(_) -> [] end},
                {'peer', 1, fun(_) -> {{127, 0, 0, 1}, 12345} end},
                {'header', 3, fun
                    (<<"vsn">>, _, _) -> <<"1.0.0">>;
                    (<<"did">>, _, _) -> <<"did_proto">>;
                    (<<"cos">>, _, _) -> <<"android">>;
                    (<<"authorization">>, _, _) -> <<"Bearer abc">>;
                    (_, _, Default) -> Default
                end},
                {'parse_header', 2, fun(_, _) -> [<<"imboy-protobuf">>, <<"text">>] end}
            ]},
            {throttle, [
                {'check', 2, fun(Scope, _Did) when
                    Scope =:= throttle_ws_second; Scope =:= throttle_ws_minute
                ->
                    {ok, 9, 1000}
                end}
            ]},
            {websocket_ds, [
                {'check_subprotocols', 2, fun([<<"imboy-protobuf">>, <<"text">>], _Req) ->
                    {cowboy_websocket, req1, s, o}
                end},
                {'select_subprotocol', 1, fun([<<"imboy-protobuf">>, <<"text">>]) ->
                    <<"imboy-protobuf">>
                end},
                {'auth', 4, fun(_Auth, req1, State1, _Opt0) ->
                    {cowboy_websocket, req1, State1#{current_uid => 789}, #{idle_timeout => 128000}}
                end}
            ]},
            {auth_ds, [
                {'parse_authorization_header', 1, fun(_) -> parsed_auth end}
            ]}
        ],
        fun() ->
            {cowboy_websocket, _Req, State, _Opt} = websocket_handler:init(req0, #{}),
            ?assertEqual(protobuf, maps:get(protocol, State))
        end
    ).

websocket_init_error_always_json_test_() ->
    ?WITH_MECKS(
        [
            {elib_dt, [
                {'now', 0, fun() -> 1700000000 end}
            ]}
        ],
        fun() ->
            %% 连接级错误始终使用 JSON text frame，即使协议为 protobuf；随后立即关闭连接
            State = #{error => 401, protocol => protobuf},
            {reply, [{text, Bin}, close], State2, hibernate} = websocket_handler:websocket_init(
                State
            ),
            ?assertEqual(State, State2),
            Decoded = jsone:decode(Bin, [{object_format, map}]),
            ?assertEqual(401, maps:get(<<"code">>, Decoded))
        end
    ).

websocket_handle_binary_ignored_for_json_test_() ->
    ?WITH_MECKS(log_mocks(), fun() ->
        State = #{protocol => json},
        {ok, State2, hibernate} = websocket_handler:websocket_handle({binary, <<1, 2, 3>>}, State),
        ?assertEqual(State, State2)
    end).

websocket_info_reply_map_protobuf_test_() ->
    ?WITH_MECKS(
        log_mocks() ++
            [
                {micro_community_access_logic, [
                    {'delivery_allowed', 2, fun(_, _) -> true end}
                ]}
            ],
        fun() ->
            State = #{protocol => protobuf},
            %% 使用合法的 IMBoyMessage 格式
            Msg = #{
                <<"id">> => <<"msg-test">>,
                <<"type">> => <<"S2C">>,
                <<"payload">> => #{},
                <<"action">> => <<"test_action">>,
                <<"server_ts">> => 1700000000
            },
            {reply, {binary, Bin}, _State2, hibernate} = websocket_handler:websocket_info(
                {reply, Msg}, State
            ),
            ?assert(is_binary(Bin)),
            ?assert(byte_size(Bin) > 0)
        end
    ).

websocket_info_reply_map_json_test_() ->
    ?WITH_MECKS(log_mocks(), fun() ->
        State = #{protocol => json},
        Msg = #{<<"code">> => 200, <<"msg">> => <<"ok">>},
        {reply, {text, Bin}, _State2, hibernate} = websocket_handler:websocket_info(
            {reply, Msg}, State
        ),
        Decoded = jsone:decode(Bin, [{object_format, map}]),
        ?assertEqual(200, maps:get(<<"code">>, Decoded))
    end).

%% ===================================================================
%% Delivery pipeline protocol adaptation tests (iteration 4)
%% ===================================================================

encode_delivery_frame_json_passthrough_test_() ->
    ?WITH_MECKS(
        log_mocks() ++
            [
                {micro_community_access_logic, [
                    {'delivery_allowed', 2, fun(_, _) -> true end}
                ]}
            ],
        fun() ->
            %% JSON 协议：预编码消息直接作为 text frame 透传
            JsonMsg = jsone:encode(
                #{<<"id">> => <<"m1">>, <<"type">> => <<"S2C">>, <<"payload">> => #{}}, [
                    native_utf8
                ]
            ),
            State = #{protocol => json},
            {reply, {text, Bin}, _, hibernate} = websocket_handler:websocket_info(
                {reply, JsonMsg}, State
            ),
            ?assertEqual(JsonMsg, Bin)
        end
    ).

encode_delivery_frame_protobuf_reencode_test_() ->
    ?WITH_MECKS(
        log_mocks() ++
            [
                {micro_community_access_logic, [
                    {'delivery_allowed', 2, fun(_, _) -> true end}
                ]}
            ],
        fun() ->
            %% Protobuf 协议：JSON 预编码消息被 decode -> reencode 为 protobuf binary frame
            Msg = #{
                <<"id">> => <<"m2">>,
                <<"type">> => <<"S2C">>,
                <<"payload">> => #{},
                <<"action">> => <<"pull_offline_msg">>,
                <<"server_ts">> => 1700000000
            },
            JsonMsg = jsone:encode(Msg, [native_utf8]),
            State = #{protocol => protobuf},
            {reply, {binary, PbBin}, _, hibernate} = websocket_handler:websocket_info(
                {reply, JsonMsg}, State
            ),
            ?assert(is_binary(PbBin)),
            ?assert(byte_size(PbBin) > 0),
            %% 验证 protobuf roundtrip
            Decoded = imboy_codec:decode(protobuf, PbBin),
            ?assertEqual(<<"m2">>, maps:get(<<"id">>, Decoded)),
            ?assertEqual(<<"S2C">>, maps:get(<<"type">>, Decoded))
        end
    ).

timeout_delivery_protobuf_test_() ->
    ?WITH_MECKS(
        log_mocks() ++
            [
                {ack_retry_cache, [
                    {'delete_if_value', 2, fun(_Key, _Ref) -> true end},
                    {'get', 1, fun(_Key) -> undefined end}
                ]},
                {message_ds, [
                    {'send_next', 6, fun(_, _, _, _, _, _) -> ok end}
                ]}
            ],
        fun() ->
            %% 验证超时重传路径对 protobuf 客户端使用 binary frame
            Msg = #{
                <<"id">> => <<"m3">>,
                <<"type">> => <<"C2C">>,
                <<"from">> => 111,
                <<"to">> => 222,
                <<"msg_type">> => <<"text">>,
                <<"server_ts">> => 1700000000
            },
            JsonMsg = jsone:encode(Msg, [native_utf8]),
            State = #{current_uid => 1, protocol => protobuf},
            Info = {timeout, ref1, {[100], {1, <<"did_1">>, <<"m3">>}, JsonMsg}},
            {reply, {binary, Frame}, State, hibernate} = websocket_handler:websocket_info(
                Info, State
            ),
            ?assertEqual(imboy_codec:encode(protobuf, Msg), Frame),
            ?assertEqual(1, meck:num_calls(ack_retry_cache, get, 1)),
            ?assertEqual(1, meck:num_calls(message_ds, send_next, 6))
        end
    ).

timeout_final_retry_protobuf_test_() ->
    ?WITH_MECKS(
        log_mocks() ++
            [
                {micro_community_access_logic, [
                    {'delivery_allowed', 2, fun(_, _) -> true end}
                ]},
                {ack_retry_cache, [
                    {'delete_if_value', 2, fun(_Key, ref2) -> true end},
                    {'get', 1, fun(_Key) -> undefined end}
                ]},
                {message_ds, [
                    {'send_next', 6, fun(1, <<"m4">>, _Msg, [], [<<"did_1">>], true) -> ok end}
                ]}
            ],
        fun() ->
            %% 最终重试超时也必须先查 ACK，再使用协议感知帧。
            Msg = #{
                <<"id">> => <<"m4">>,
                <<"type">> => <<"S2C">>,
                <<"payload">> => #{},
                <<"action">> => <<"test">>,
                <<"server_ts">> => 1700000000
            },
            JsonMsg = jsone:encode(Msg, [native_utf8]),
            State = #{protocol => protobuf},
            Info = {timeout, ref2, {[], {1, <<"did_1">>, <<"m4">>}, JsonMsg}},
            {reply, {binary, Frame}, State, hibernate} = websocket_handler:websocket_info(
                Info, State
            ),
            ?assertEqual(imboy_codec:encode(protobuf, Msg), Frame),
            ?assertEqual(1, meck:num_calls(ack_retry_cache, get, 1)),
            ?assertEqual(1, meck:num_calls(message_ds, send_next, 6))
        end
    ).

timeout_final_retry_with_ack_skips_resend_test_() ->
    ?WITH_MECKS(
        log_mocks() ++
            [
                {ack_retry_cache, [
                    {'delete_if_value', 2, fun(_Key, final_ref) -> true end},
                    {'get', 1, fun(_Key) -> {ok, true} end}
                ]},
                {message_ds, [
                    {'send_next', 6, fun(_, _, _, _, _, _) ->
                        erlang:error(unexpected_final_retry)
                    end}
                ]}
            ],
        fun() ->
            State = #{protocol => json},
            Info = {timeout, final_ref, {[], {1, <<"did_1">>, <<"m5">>}, <<"raw">>}},
            ?assertEqual({ok, State, hibernate}, websocket_handler:websocket_info(Info, State)),
            ?assertEqual(0, meck:num_calls(message_ds, send_next, 6))
        end
    ).

%% ===================================================================
%% Iteration 5: CLIENT_ACK 协议重构
%% ===================================================================

%% 测试 protobuf 格式的 CLIENT_ACK（二进制帧）
protobuf_client_ack_success_test_() ->
    ?WITH_MECKS(
        log_mocks() ++
            [
                {auth_ds, [
                    {'current_uid', 1, fun(_State) -> 123 end}
                ]},
                {websocket_logic, [
                    {'cancel_timer', 3, fun(123, <<"did_1">>, <<"msg_pb_1">>) -> ok end}
                ]},
                {elib_dt, [
                    {'millisecond', 0, fun() -> 1700000000123 end}
                ]},
                {msg_c2c_logic, [
                    {'c2c_client_ack', 3, fun(<<"msg_pb_1">>, 123, <<"did_1">>) -> ok end}
                ]},
                {websocket_ds, [
                    {'select_subprotocol', 1, fun(_) -> <<"imboy-protobuf">> end}
                ]}
            ],
        fun() ->
            State = #{did => <<"did_1">>, current_uid => 123, protocol => protobuf},
            %% 构建 protobuf CLIENT_ACK 消息
            AckPayload = imboy_pb:encode_msg(
                #{msg_direction => 'C2C', msg_id => <<"msg_pb_1">>, did => <<"did_1">>},
                'PayloadClientAck'
            ),
            PbMsg = imboy_codec:encode(
                protobuf,
                #{
                    <<"id">> => <<"msg_pb_1">>,
                    <<"type">> => <<"CLIENT_ACK">>,
                    %% BE-01 fail-closed 漏斗后 client_ack 无 ContentType 枚举值，
                    %% 真实线上 protobuf 客户端走 encode_ws_msg 自动 JSON 回退；
                    %% 本夹具保留二进制 protobuf ACK 路径覆盖，msg_type 置空串
                    %% （与漏斗合同一致的可编码形态）。
                    <<"msg_type">> => <<>>,
                    <<"payload">> => AckPayload
                }
            ),
            %% ACK 响应带 in_reply_to（T14 契约），IMBoyMessage schema 装不下，
            %% 故一律退回 JSON 载荷 —— 见 imboy_codec:pb_lossless/1
            {reply, {text, RespBin}, _, hibernate} = websocket_handler:websocket_handle(
                {binary, PbMsg}, State
            ),
            ?assert(byte_size(RespBin) > 0),
            Decoded = imboy_codec:decode(json, RespBin),
            ?assertEqual(<<"CLIENT_ACK_CONFIRM">>, maps:get(<<"type">>, Decoded)),
            ?assertEqual(<<"msg_pb_1">>, maps:get(<<"in_reply_to">>, Decoded))
        end
    ).

%% 测试 protobuf CLIENT_ACK DID 不匹配
protobuf_client_ack_did_mismatch_test_() ->
    ?WITH_MECKS(
        log_mocks() ++
            [
                {auth_ds, [
                    {'current_uid', 1, fun(_State) -> 123 end}
                ]},
                {elib_dt, [
                    {'millisecond', 0, fun() -> 1700000000123 end}
                ]},
                {websocket_ds, [
                    {'select_subprotocol', 1, fun(_) -> <<"imboy-protobuf">> end}
                ]}
            ],
        fun() ->
            State = #{did => <<"did_real">>, current_uid => 123, protocol => protobuf},
            AckPayload = imboy_pb:encode_msg(
                #{msg_direction => 'C2C', msg_id => <<"msg_pb_2">>, did => <<"did_fake">>},
                'PayloadClientAck'
            ),
            PbMsg = imboy_codec:encode(
                protobuf,
                #{
                    <<"id">> => <<"msg_pb_2">>,
                    <<"type">> => <<"CLIENT_ACK">>,
                    %% BE-01 fail-closed 漏斗后 client_ack 无 ContentType 枚举值，
                    %% 真实线上 protobuf 客户端走 encode_ws_msg 自动 JSON 回退；
                    %% 本夹具保留二进制 protobuf ACK 路径覆盖，msg_type 置空串
                    %% （与漏斗合同一致的可编码形态）。
                    <<"msg_type">> => <<>>,
                    <<"payload">> => AckPayload
                }
            ),
            {reply, {text, RespBin}, _, hibernate} = websocket_handler:websocket_handle(
                {binary, PbMsg}, State
            ),
            Decoded = imboy_codec:decode(json, RespBin),
            ?assertEqual(<<"CLIENT_ACK_ERROR">>, maps:get(<<"action">>, Decoded)),
            %% 客户端靠 id / in_reply_to 关联回原消息，reason 说明被拒原因；
            %% 三者任一丢失都会退化成"确认超时→无限重发"
            ?assertEqual(<<"CLIENT_ACK_ERROR">>, maps:get(<<"type">>, Decoded)),
            ?assertEqual(<<"msg_pb_2">>, maps:get(<<"id">>, Decoded)),
            ?assertEqual(<<"msg_pb_2">>, maps:get(<<"in_reply_to">>, Decoded)),
            ?assert(maps:is_key(<<"reason">>, Decoded))
        end
    ).

%% 测试文本 CLIENT_ACK 对 protobuf 客户端返回 binary 帧
text_client_ack_protobuf_response_test_() ->
    ?WITH_MECKS(
        log_mocks() ++
            [
                {auth_ds, [
                    {'current_uid', 1, fun(_State) -> 123 end}
                ]},
                {websocket_logic, [
                    {'cancel_timer', 3, fun(123, <<"did_1">>, <<"msg_t1">>) -> ok end}
                ]},
                {elib_dt, [
                    {'millisecond', 0, fun() -> 1700000000123 end}
                ]},
                {msg_c2c_logic, [
                    {'c2c_client_ack', 3, fun(<<"msg_t1">>, 123, <<"did_1">>) -> ok end}
                ]},
                {websocket_ds, [
                    {'select_subprotocol', 1, fun(_) -> <<"imboy-protobuf">> end}
                ]}
            ],
        fun() ->
            %% protobuf 客户端发送文本格式的 CLIENT_ACK（向后兼容）
            State = #{did => <<"did_1">>, current_uid => 123, protocol => protobuf},
            {reply, {text, RespBin}, _, hibernate} = websocket_handler:websocket_handle(
                {text, <<"CLIENT_ACK,C2C,msg_t1,did_1">>}, State
            ),
            ?assert(byte_size(RespBin) > 0),
            Decoded = imboy_codec:decode(json, RespBin),
            ?assertEqual(<<"CLIENT_ACK_CONFIRM">>, maps:get(<<"type">>, Decoded)),
            ?assertEqual(<<"msg_t1">>, maps:get(<<"in_reply_to">>, Decoded))
        end
    ).

%% ===================================================================
%% Iteration 6: v2 framing 宽容 payload 解码（JSON text / protobuf / CLIENT_ACK text）
%% ===================================================================

%% v2 MSG_C2C 帧，payload 为 UTF-8(JSON) 字符串 —— Dart 客户端主线路径
v2_msg_c2c_json_payload_test_() ->
    ?WITH_MECKS(
        log_mocks() ++
            [
                {auth_ds, [
                    {'current_uid', 1, fun(_State) -> 123 end}
                ]},
                {throttle, [
                    {'check', 2, fun(msg_per_user, _) -> {ok, 59, 60000} end}
                ]},
                {message_ds, [
                    {'decode_websocket_message', 1, fun(Bin) ->
                        jsone:decode(Bin, [{object_format, map}])
                    end},
                    {'convert_v1_to_v2', 1, fun(M) -> M end},
                    {'validate_message', 1, fun(M) -> {ok, M} end},
                    {'inject_sender_device', 2, fun(P, _State) -> P end}
                ]},
                {message_router_logic, [
                    {'route', 5, fun(<<"mid-json-1">>, 123, _Data, <<"C2C">>, _Raw) -> ok end}
                ]}
            ],
        fun() ->
            State = #{
                did => <<"did_json">>,
                current_uid => 123,
                protocol => protobuf,
                framing => v2,
                dtype => <<"ios">>
            },
            JsonBin = jsone:encode(
                #{
                    <<"id">> => <<"mid-json-1">>,
                    <<"type">> => <<"C2C">>,
                    <<"from">> => 111,
                    <<"to">> => 222,
                    <<"payload">> => #{<<"text">> => <<"hi">>}
                },
                [native_utf8]
            ),
            Frame = imboy_codec:wrap_v2_frame(16#20, 0, JsonBin),
            {ok, State2, hibernate} = websocket_handler:websocket_handle({binary, Frame}, State),
            ?assertEqual(State, State2),
            ?assertEqual(1, meck:num_calls(message_router_logic, route, 5))
        end
    ).

%% v2 MSG_C2S 帧，payload 为 "CLIENT_ACK,C2C,msg_1,did_1" 纯文本 —— Dart ACK 上行路径
v2_msg_c2s_text_client_ack_test_() ->
    ?WITH_MECKS(
        log_mocks() ++
            [
                {auth_ds, [
                    {'current_uid', 1, fun(_State) -> 123 end}
                ]},
                {websocket_logic, [
                    {'cancel_timer', 3, fun(123, <<"did_v2">>, <<"msg_v2_1">>) -> ok end}
                ]},
                {elib_dt, [
                    {'millisecond', 0, fun() -> 1700000000123 end}
                ]},
                {msg_c2c_logic, [
                    {'c2c_client_ack', 3, fun(<<"msg_v2_1">>, 123, <<"did_v2">>) -> ok end}
                ]}
            ],
        fun() ->
            State = #{
                did => <<"did_v2">>,
                current_uid => 123,
                protocol => protobuf,
                framing => v2
            },
            AckText = <<"CLIENT_ACK,C2C,msg_v2_1,did_v2">>,
            Frame = imboy_codec:wrap_v2_frame(16#22, 0, AckText),
            {reply, {binary, RespBin}, _, hibernate} = websocket_handler:websocket_handle(
                {binary, Frame}, State
            ),
            %% v2 连接：帧头保留，载荷退回 JSON
            {ok, RespFrame} = imboy_codec:unwrap_v2_frame(RespBin),
            Decoded = imboy_codec:decode(json, imboy_frame:payload(RespFrame)),
            ?assertEqual(<<"CLIENT_ACK_CONFIRM">>, maps:get(<<"type">>, Decoded)),
            ?assertEqual(<<"msg_v2_1">>, maps:get(<<"in_reply_to">>, Decoded))
        end
    ).

%% v2 MSG_C2C 帧，payload 为损坏数据（既非 JSON 也非 protobuf）
%% 【T14/P1-3】不应 crash，且应回 ERROR 帧（原为静默丢弃）
v2_msg_c2c_garbage_payload_replies_error_frame_test_() ->
    ?WITH_MECKS(
        log_mocks() ++
            [
                {auth_ds, [
                    {'current_uid', 1, fun(_State) -> 123 end}
                ]},
                {throttle, [
                    {'check', 2, fun(msg_per_user, _) -> {ok, 59, 60000} end}
                ]}
            ],
        fun() ->
            State = #{
                did => <<"did_bad">>,
                current_uid => 123,
                protocol => protobuf,
                framing => v2
            },
            Garbage = <<16#FF, 16#FE, "not-json-not-pb">>,
            Frame = imboy_codec:wrap_v2_frame(16#20, 0, Garbage),
            {reply, {binary, RespBin}, State2, hibernate} =
                websocket_handler:websocket_handle({binary, Frame}, State),
            ?assertEqual(State, State2),
            {ok, RespFrame, <<>>} = imboy_frame:decode(RespBin),
            %% FRAME_TYPE_ERROR = 0x06
            ?assertEqual(16#06, imboy_frame:type(RespFrame)),
            ?assertEqual(<<"payload_decode_failed">>, imboy_frame:payload(RespFrame))
        end
    ).

%% P17（2026-12-06）：v2 业务帧路径限流器不可用（{error, unavailable}）必须
%% fail-closed 回 service_unavailable 帧——修复前 `_` 通配把 unavailable 与
%% 放行混在一起，限流器故障即静默失去整道 WS 业务门。
v2_rate_limiter_unavailable_replies_service_unavailable_test_() ->
    ?WITH_MECKS(
        log_mocks() ++
            [
                {auth_ds, [
                    {'current_uid', 1, fun(_State) -> 123 end}
                ]},
                {throttle, [
                    {'check', 2, fun(msg_per_user, _) -> {error, unavailable} end}
                ]}
            ],
        fun() ->
            State = #{
                did => <<"did_unavail">>,
                current_uid => 123,
                protocol => protobuf,
                framing => v2
            },
            JsonBin = jsone:encode(
                #{
                    <<"id">> => <<"mid-unavail-1">>,
                    <<"type">> => <<"C2C">>,
                    <<"from">> => 111,
                    <<"to">> => 222,
                    <<"payload">> => #{<<"text">> => <<"hi">>}
                },
                [native_utf8]
            ),
            Frame = imboy_codec:wrap_v2_frame(16#20, 0, JsonBin),
            {reply, {binary, RespBin}, State2, hibernate} =
                websocket_handler:websocket_handle({binary, Frame}, State),
            ?assertEqual(State, State2),
            {ok, RespFrame, <<>>} = imboy_frame:decode(RespBin),
            %% ws_validation_error 的 type=S2C → msg_to_v2_frame_type 映射
            %% MSG_S2C(0x23)（合同：确认类统一走 S2C 管道，非 ERROR 帧）；
            %% ws_reply 对 protobuf 协议走 PayloadS2C 编码，payload 断言用
            %% 语义子串（service_unavailable 只在 action/reason 出现）。
            ?assertEqual(16#23, imboy_frame:type(RespFrame)),
            PayloadBin = imboy_frame:payload(RespFrame),
            ?assertMatch({_, _}, binary:match(PayloadBin, <<"service_unavailable">>))
        end
    ).

%% 【T14/P1-3】未知 v2 帧类型应回 ERROR 帧（原为静默丢弃）
v2_unknown_frame_type_replies_error_frame_test_() ->
    ?WITH_MECKS(
        log_mocks(),
        fun() ->
            State = #{
                did => <<"did_x">>,
                current_uid => 123,
                protocol => protobuf,
                framing => v2
            },
            %% 0xEF 未定义的帧类型
            Frame = imboy_codec:wrap_v2_frame(16#EF, 0, <<"whatever">>),
            {reply, {binary, RespBin}, _, hibernate} =
                websocket_handler:websocket_handle({binary, Frame}, State),
            {ok, RespFrame, <<>>} = imboy_frame:decode(RespBin),
            ?assertEqual(16#06, imboy_frame:type(RespFrame)),
            ?assertEqual(
                <<"unsupported_frame_type:239">>, imboy_frame:payload(RespFrame)
            )
        end
    ).

%% 【T14/P1-5】版本不匹配的帧应回 ERROR 帧（unsupported_version）
v2_bad_version_frame_replies_error_frame_test_() ->
    ?WITH_MECKS(
        log_mocks(),
        fun() ->
            State = #{
                did => <<"did_x">>,
                current_uid => 123,
                protocol => protobuf,
                framing => v2
            },
            %% 手工构造 Ver=3 的帧（Magic 0x4942）
            BadFrame = <<16#4942:16, 3:8, 0:8, 16#20:8, 0:32>>,
            {reply, {binary, RespBin}, _, hibernate} =
                websocket_handler:websocket_handle({binary, BadFrame}, State),
            {ok, RespFrame, <<>>} = imboy_frame:decode(RespBin),
            ?assertEqual(16#06, imboy_frame:type(RespFrame)),
            ?assertEqual(<<"unsupported_version">>, imboy_frame:payload(RespFrame))
        end
    ).

%% 测试 protobuf CLIENT_ACK 不受速率限制
protobuf_client_ack_bypasses_throttle_test_() ->
    ?WITH_MECKS(
        log_mocks() ++
            [
                {auth_ds, [
                    {'current_uid', 1, fun(_State) -> 123 end}
                ]},
                {websocket_logic, [
                    {'cancel_timer', 3, fun(123, <<"did_1">>, <<"msg_th">>) -> ok end}
                ]},
                {elib_dt, [
                    {'millisecond', 0, fun() -> 1700000000123 end}
                ]},
                {msg_c2c_logic, [
                    {'c2c_client_ack', 3, fun(<<"msg_th">>, 123, <<"did_1">>) -> ok end}
                ]},
                {throttle, [
                    %% 速率限制已触发，但 CLIENT_ACK 应绕过
                    {'check', 2, fun(msg_per_user, _) -> {limit_exceeded, 10, 60} end}
                ]},
                {websocket_ds, [
                    {'select_subprotocol', 1, fun(_) -> <<"imboy-protobuf">> end}
                ]}
            ],
        fun() ->
            State = #{did => <<"did_1">>, current_uid => 123, protocol => protobuf},
            AckPayload = imboy_pb:encode_msg(
                #{msg_direction => 'C2C', msg_id => <<"msg_th">>, did => <<"did_1">>},
                'PayloadClientAck'
            ),
            PbMsg = imboy_codec:encode(
                protobuf,
                #{
                    <<"id">> => <<"msg_th">>,
                    <<"type">> => <<"CLIENT_ACK">>,
                    %% BE-01 fail-closed 漏斗后 client_ack 无 ContentType 枚举值，
                    %% 真实线上 protobuf 客户端走 encode_ws_msg 自动 JSON 回退；
                    %% 本夹具保留二进制 protobuf ACK 路径覆盖，msg_type 置空串
                    %% （与漏斗合同一致的可编码形态）。
                    <<"msg_type">> => <<>>,
                    <<"payload">> => AckPayload
                }
            ),
            %% 即使速率限制触发，CLIENT_ACK 也应成功
            {reply, {text, RespBin}, _, hibernate} = websocket_handler:websocket_handle(
                {binary, PbMsg}, State
            ),
            Decoded = imboy_codec:decode(json, RespBin),
            ?assertEqual(<<"CLIENT_ACK_CONFIRM">>, maps:get(<<"type">>, Decoded))
        end
    ).

websocket_info_kick_device_test_() ->
    ?WITH_MECKS(log_mocks(), fun() ->
        State = #{protocol => json},
        ReasonMap = #{<<"reason">> => <<"在其他设备登录"/utf8>>},
        {reply,
            [
                {text, Bin},
                {close, 4000, <<"在其他设备登录"/utf8>>}
            ],
            _State2, hibernate} = websocket_handler:websocket_info(
            {kick_device, ReasonMap}, State
        ),
        Decoded = jsone:decode(Bin, [{object_format, map}]),
        ?assertEqual(<<"S2C">>, maps:get(<<"type">>, Decoded)),
        ?assertEqual(<<"device_kicked">>, maps:get(<<"action">>, Decoded)),
        ?assertEqual(ReasonMap, maps:get(<<"payload">>, Decoded))
    end).

%% ===================================================================
%% M-3b：webrtc 高限额桶收紧——仅 type 前缀不再自选 webrtc_per_user 桶，
%% 须含至少一个合法信令字段（to/sdp/candidate，按路由真实契约）。
%% ===================================================================

webrtc_garbage_prefix_frame_uses_normal_bucket_test_() ->
    ?WITH_MECKS(
        log_mocks() ++
            [
                {auth_ds, [{'current_uid', 1, fun(_) -> 123 end}]},
                {elib_dt, [{'millisecond', 0, fun() -> 1700000000123 end}]},
                {throttle, [
                    %% 反向断言：webrtc 桶被调用即失败
                    {'check', 2, fun
                        (webrtc_per_user, _) ->
                            erlang:error(must_not_use_webrtc_bucket);
                        (msg_per_user, _) ->
                            {limit_exceeded, 10, 60}
                    end}
                ]}
            ],
        fun() ->
            %% 无任何信令字段的 webrtc_ 前缀垃圾帧 → 普通消息桶 → rate_limited
            Msg = jsone:encode(#{<<"type">> => <<"webrtc_x">>, <<"payload">> => <<"junk">>}),
            {reply, {text, Bin}, _, hibernate} = websocket_handler:websocket_handle(
                {text, Msg}, #{current_uid => 123}
            ),
            Decoded = jsone:decode(Bin, [{object_format, map}]),
            ?assertEqual(<<"rate_limited">>, maps:get(<<"action">>, Decoded)),
            ?assertEqual(1, meck:num_calls(throttle, check, 2))
        end
    ).

webrtc_real_signaling_frame_uses_webrtc_bucket_test_() ->
    ?WITH_MECKS(
        log_mocks() ++
            [
                {auth_ds, [{'current_uid', 1, fun(_) -> 123 end}]},
                {throttle, [
                    {'check', 2, fun
                        (webrtc_per_user, _) -> {ok, 239, 60000};
                        (msg_per_user, _) -> erlang:error(must_not_use_msg_bucket)
                    end}
                ]},
                {websocket_logic, [
                    {'decode_message', 1, fun(Bin) ->
                        jsone:decode(Bin, [{object_format, map}])
                    end},
                    {'convert_v1_to_v2', 1, fun(M) -> M end},
                    {'validate_message', 1, fun(M) -> {ok, M} end},
                    {'inject_sender_device', 2, fun(P, _State) -> P end},
                    {'stamp_sender_device', 2, fun(D, _State) -> D end}
                ]},
                {message_router_logic, [
                    {'route', 5, fun(_, _, _, _, _) -> ok end}
                ]}
            ],
        fun() ->
            %% 真实信令帧（含 to 路由字段 + sdp）→ webrtc 高限额桶
            Msg = jsone:encode(#{
                <<"id">> => <<"m_rtc_1">>,
                <<"type">> => <<"webrtc_offer">>,
                <<"to">> => <<"222">>,
                <<"sdp">> => <<"v=0...">>
            }),
            State = #{current_uid => 123},
            ?assertEqual(
                {ok, State, hibernate},
                websocket_handler:websocket_handle({text, Msg}, State)
            ),
            ?assertEqual(1, meck:num_calls(throttle, check, 2))
        end
    ).

malformed_retry_is_denied_without_send_test_() ->
    ?WITH_MECKS(
        log_mocks() ++
            [
                {ack_retry_cache, [
                    {delete_if_value, 2, fun({1, <<"did">>, <<"bad">>}, bad_ref) -> true end},
                    {get, 1, fun(_) -> erlang:error(unexpected_ack_lookup) end}
                ]},
                {message_ds, [
                    {send_next, 6, fun(_, _, _, _, _, _) -> erlang:error(unexpected_send) end}
                ]}
            ],
        fun() ->
            State = #{current_uid => 1},
            Info = {timeout, bad_ref, {[100], {1, <<"did">>, <<"bad">>}, <<"not-json">>}},
            ?assertEqual({ok, State, hibernate}, websocket_handler:websocket_info(Info, State)),
            ?assertEqual(1, meck:num_calls(ack_retry_cache, delete_if_value, 2)),
            ?assertEqual(0, meck:num_calls(ack_retry_cache, get, 1)),
            ?assertEqual(0, meck:num_calls(message_ds, send_next, 6))
        end
    ).

revoked_group_retry_is_denied_without_send_test_() ->
    ?WITH_MECKS(
        log_mocks() ++
            [
                {micro_community_access_repo, [
                    {delivery_allowed_strict, 2, fun(9, 1) -> {ok, false} end}
                ]},
                {ack_retry_cache, [
                    {delete_if_value, 2, fun({1, <<"did">>, <<"revoked">>}, revoked_ref) ->
                        true
                    end},
                    {get, 1, fun(_) -> erlang:error(unexpected_ack_lookup) end}
                ]},
                {message_ds, [
                    {send_next, 6, fun(_, _, _, _, _, _) -> erlang:error(unexpected_send) end}
                ]}
            ],
        fun() ->
            State = #{current_uid => 1},
            Msg = jsone:encode(#{<<"id">> => <<"revoked">>, <<"type">> => <<"C2G">>, <<"to">> => 9}),
            Info = {timeout, revoked_ref, {[100], {1, <<"did">>, <<"revoked">>}, Msg}},
            ?assertEqual({ok, State, hibernate}, websocket_handler:websocket_info(Info, State)),
            ?assertEqual(
                1, meck:num_calls(micro_community_access_repo, delivery_allowed_strict, [9, 1])
            ),
            ?assertEqual(1, meck:num_calls(ack_retry_cache, delete_if_value, 2)),
            ?assertEqual(0, meck:num_calls(message_ds, send_next, 6))
        end
    ).

%% ===================================================================
%% W2-H（RUN chat-multi-20261111）：chat_history_bundle 明文 payload
%% 禁止 sender 设备注入（冻结合同 §4.5 禁止字段 + 256KiB 校验后膨胀）
%%
%% 完整入站路径走真实 decode/convert/validate/inject/stamp，仅在
%% message_router_logic:route（存储边界）捕获 route 前形态。
%% ===================================================================

%% 恰 256KiB 的合法明文 bundle：payload 顶层不得被注入 sender_did/
%% sender_dtype（接收端 sanitizer 按合同 §4.5 拒收），序列化尺寸不得因
%% 注入膨胀超 256KiB；信封顶层设备 stamp 保留（ADR15 绑定不丢失）。
w2h_bundle_skips_payload_injection_test_() ->
    MaxBytes = 256 * 1024,
    Bundle = w2h_sized_bundle(MaxBytes),
    ?assertEqual(MaxBytes, byte_size(jsone:encode(Bundle, [native_utf8]))),
    ?WITH_MECKS(
        log_mocks() ++
            [
                {throttle, [
                    {'check', 2, fun(msg_per_user, _) -> {ok, 59, 60000} end}
                ]},
                {message_router_logic, [
                    {'route', 5, fun(_MsgId, _Uid, Data, _Type, _Raw) ->
                        put(w2h_captured_data, Data),
                        ok
                    end}
                ]}
            ],
        fun() ->
            State = #{did => <<"did_w2h">>, dtype => <<"ios">>, current_uid => 123},
            Msg = jsone:encode(
                #{
                    <<"id">> => <<"msg-bundle-w2h-1">>,
                    <<"type">> => <<"C2C">>,
                    <<"from">> => <<"111">>,
                    <<"to">> => <<"222">>,
                    <<"msg_type">> => <<"chat_history_bundle">>,
                    <<"payload">> => Bundle
                },
                [native_utf8]
            ),
            ?assertEqual(
                {ok, State, hibernate}, websocket_handler:websocket_handle({text, Msg}, State)
            ),
            ?assertEqual(1, meck:num_calls(message_router_logic, route, 5)),
            Data2 = erase(w2h_captured_data),
            %% payload 顶层：合同 §4.5 禁止字段不得出现
            Payload = maps:get(<<"payload">>, Data2),
            ?assertNot(maps:is_key(<<"sender_did">>, Payload)),
            ?assertNot(maps:is_key(<<"sender_dtype">>, Payload)),
            %% 尺寸：恰 256KiB 合法 bundle 落库形态不得超限
            ?assert(byte_size(jsone:encode(Payload, [native_utf8])) =< MaxBytes),
            %% 信封顶层：ADR15 context binding 所需设备信息保留
            ?assertEqual(<<"did_w2h">>, maps:get(<<"sender_did">>, Data2)),
            ?assertEqual(<<"ios">>, maps:get(<<"sender_dtype">>, Data2))
        end
    ).

%% 回归锚：非 bundle 明文消息（text）payload 注入行为不变。
w2h_text_payload_injection_unchanged_test_() ->
    ?WITH_MECKS(
        log_mocks() ++
            [
                {throttle, [
                    {'check', 2, fun(msg_per_user, _) -> {ok, 59, 60000} end}
                ]},
                {message_router_logic, [
                    {'route', 5, fun(_MsgId, _Uid, Data, _Type, _Raw) ->
                        put(w2h_captured_data, Data),
                        ok
                    end}
                ]}
            ],
        fun() ->
            State = #{did => <<"did_w2h">>, dtype => <<"ios">>, current_uid => 123},
            Msg = jsone:encode(
                #{
                    <<"id">> => <<"msg-text-w2h-1">>,
                    <<"type">> => <<"C2C">>,
                    <<"from">> => <<"111">>,
                    <<"to">> => <<"222">>,
                    <<"msg_type">> => <<"text">>,
                    <<"payload">> => #{<<"text">> => <<"hi">>}
                },
                [native_utf8]
            ),
            ?assertEqual(
                {ok, State, hibernate}, websocket_handler:websocket_handle({text, Msg}, State)
            ),
            Data2 = erase(w2h_captured_data),
            %% payload 顶层注入保留（回归锚：W2-H 只跳过 bundle）
            Payload = maps:get(<<"payload">>, Data2),
            ?assertEqual(<<"did_w2h">>, maps:get(<<"sender_did">>, Payload)),
            ?assertEqual(<<"ios">>, maps:get(<<"sender_dtype">>, Payload)),
            %% 信封顶层 stamp 同样在
            ?assertEqual(<<"did_w2h">>, maps:get(<<"sender_did">>, Data2))
        end
    ).

%% 构造序列化后恰为 Target 字节的合法单条 bundle（同
%% test/ds/chat_history_bundle_tests.erl 的 sized_bundle：filler 全 ASCII，
%% 每加 1 字符编码恰好 +1 字节）。
w2h_sized_bundle(Target) ->
    Base = w2h_sized_bundle_payload(0),
    BaseSize = byte_size(jsone:encode(Base, [native_utf8])),
    w2h_sized_bundle_payload(Target - BaseSize).

w2h_sized_bundle_payload(FillerLen) ->
    #{
        <<"bundle_version">> => 1,
        <<"entries">> => [
            #{
                <<"msg_type">> => <<"text">>,
                <<"payload">> => #{<<"filler">> => binary:copy(<<"a">>, FillerLen)}
            }
        ]
    }.

init_device_minute_window_or_missing_scope_test_() ->
    [
        ?WITH_MECKS(
            [
                {cowboy_req, [
                    {'parse_qs', 1, fun(_) -> [] end},
                    {'peer', 1, fun(_) -> {{127, 0, 0, 1}, 12345} end},
                    {'header', 3, fun(_, _, _) -> undefined end},
                    {'parse_header', 2, fun(_, _) -> undefined end},
                    {'reply', 2, fun(Status, Req) -> Req#{status => Status} end}
                ]},
                {throttle, [
                    {'check', 2, fun
                        (throttle_ws_second, _) -> {ok, 9, 1000};
                        (throttle_ws_minute, _) -> MinuteResult
                    end}
                ]},
                {elib_log, [{'warning', 2, fun(_, _) -> ok end}]},
                {websocket_ds, [
                    {'check_subprotocols', 2, fun(_, _) -> error(must_not_upgrade) end}
                ]}
            ],
            fun() ->
                State = #{state_key => v},
                {ok, Req, State} = websocket_handler:init(#{}, State),
                ?assertEqual(ExpectedStatus, maps:get(status, Req)),
                ?assertEqual(2, meck:num_calls(throttle, check, 2)),
                ?assertEqual(0, meck:num_calls(websocket_ds, check_subprotocols, 2)),
                case ExpectedStatus of
                    429 ->
                        ?assertEqual(
                            <<"2">>, maps:get(<<"retry-after">>, maps:get(resp_headers, Req))
                        );
                    503 ->
                        ok
                end
            end
        )
     || {MinuteResult, ExpectedStatus} <- [{{limit_exceeded, 0, 1001}, 429}, {rate_not_set, 503}]
    ].

business_message_missing_scope_returns_unavailable_test_() ->
    ?WITH_MECKS(
        log_mocks() ++
            [
                {auth_ds, [{'current_uid', 1, fun(_) -> 123 end}]},
                {elib_dt, [{'millisecond', 0, fun() -> 1700000000123 end}]},
                {throttle, [{'check', 2, fun(msg_per_user, _) -> rate_not_set end}]},
                {message_router_logic, [
                    {'route', 5, fun(_, _, _, _, _) -> error(must_not_route) end}
                ]}
            ],
        fun() ->
            Msg = jsone:encode(#{<<"type">> => <<"C2C">>, <<"payload">> => #{}}),
            {reply, {text, Bin}, _, hibernate} = websocket_handler:websocket_handle(
                {text, Msg}, #{current_uid => 123}
            ),
            Decoded = jsone:decode(Bin, [{object_format, map}]),
            ?assertEqual(<<"service_unavailable">>, maps:get(<<"action">>, Decoded)),
            ?assertEqual(0, meck:num_calls(message_router_logic, route, 5))
        end
    ).

structured_device_ack_uses_its_own_bounded_scope_test_() ->
    {timeout, 30, fun() ->
        pure_mock_fixture:run(fun() ->
            pure_mock_fixture:with_mocks(
                log_mocks() ++
                    [
                        {auth_ds, [{current_uid, 1, fun(_) -> 123 end}]},
                        {throttle, [
                            {check, 2, fun
                                (device_ack_per_user, 123) -> {limit_exceeded, 600, 60000};
                                (msg_per_user, 123) -> {limit_exceeded, 60, 60000}
                            end}
                        ]}
                    ],
                fun() ->
                    State = #{current_uid => 123, protocol => json},
                    Id = <<"device-receipt-request">>,
                    Payload = #{<<"journal_event_id">> => <<"wal-target">>},
                    Msg = jsone:encode(#{
                        <<"type">> => <<"C2G">>,
                        <<"action">> => <<"device_ack">>,
                        <<"id">> => Id,
                        <<"payload">> => Payload
                    }),
                    {reply, {text, Resp}, _, hibernate} =
                        websocket_handler:websocket_handle({text, Msg}, State),
                    ?assertMatch(
                        #{<<"id">> := Id, <<"action">> := <<"rate_limited">>}, jsone:decode(Resp)
                    ),
                    V2Frame = imboy_codec:wrap_v2_frame(?FRAME_TYPE_MSG_C2G, 0, Msg),
                    {reply, {binary, V2Reply}, _, hibernate} = websocket_handler:websocket_handle(
                        {binary, V2Frame}, State#{framing => v2, protocol => protobuf}
                    ),
                    {ok, DecodedFrame} = imboy_codec:unwrap_v2_frame(V2Reply),
                    ?assertMatch(
                        #{<<"id">> := Id, <<"action">> := <<"rate_limited">>},
                        jsone:decode(imboy_frame:payload(DecodedFrame))
                    ),
                    ?assertEqual(2, meck:num_calls(throttle, check, [device_ack_per_user, 123])),
                    ?assertEqual(0, meck:num_calls(throttle, check, [msg_per_user, 123])),
                    Invalid = jsone:encode(#{
                        <<"type">> => <<"S2C">>,
                        <<"action">> => <<"device_ack">>,
                        <<"id">> => Id,
                        <<"payload">> => Payload
                    }),
                    {reply, {text, _}, _, hibernate} =
                        websocket_handler:websocket_handle({text, Invalid}, State),
                    ?assertEqual(1, meck:num_calls(throttle, check, [msg_per_user, 123]))
                end
            )
        end)
    end}.
