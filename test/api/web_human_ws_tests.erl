-module(web_human_ws_tests).
-include_lib("eunit/include/eunit.hrl").
-include("imboy_frame.hrl").

with_mocks(Fun) ->
    Modules = [
        cowboy_req,
        cors_middleware,
        elib_response,
        auth_ds,
        config_ds,
        throttle,
        token_ds,
        user_ds,
        user_device_ds,
        auth_session_ds,
        elib_log
    ],
    lists:foreach(fun(M) -> meck:new(M, [passthrough, no_link]) end, Modules),
    try
        meck:expect(cowboy_req, method, fun(_) -> <<"GET">> end),
        meck:expect(cowboy_req, binding, fun(_, _, Default) -> Default end),
        meck:expect(cowboy_req, parse_qs, fun(R) -> maps:get(qs, R, []) end),
        meck:expect(cowboy_req, header, fun(K, R) ->
            maps:get(K, maps:get(headers, R, #{}), undefined)
        end),
        meck:expect(cowboy_req, header, fun(K, R, D) ->
            maps:get(K, maps:get(headers, R, #{}), D)
        end),
        meck:expect(cowboy_req, set_resp_header, fun(K, V, R) ->
            R#{resp_headers => (maps:get(resp_headers, R, #{}))#{K => V}}
        end),
        meck:expect(cowboy_req, reply, fun(S, R) -> R#{status => S} end),
        meck:expect(elib_response, error_with_status, fun(R, S, _, _) -> R#{status => S} end),
        meck:expect(cors_middleware, web_origin_allowed, fun(O) ->
            O =:= <<"https://web.example.test">>
        end),
        meck:expect(token_ds, decrypt_web_token, fun
            (<<"synthetic-web">>, <<"tk">>) ->
                {ok, 123, 9999999999, <<"tk">>, <<"trusted-device">>, 2, 456};
            (_, _) ->
                {error, 401, <<"invalid">>, #{}}
        end),
        meck:expect(user_ds, find_by_id, fun(123, _) ->
            #{<<"status">> => 1, <<"account_type">> => 0}
        end),
        meck:expect(user_device_ds, is_active_web, fun(123, <<"trusted-device">>, 456) -> true end),
        meck:expect(auth_session_ds, current_epoch, fun(123) -> {ok, 2} end),
        meck:expect(auth_ds, web_session_valid, fun
            (123, <<"trusted-device">>, 2, 456) -> true;
            (_, _, _, _) -> false
        end),
        meck:expect(config_ds, env, fun(_, Default) -> Default end),
        meck:expect(throttle, check, fun(Scope, <<"trusted-device">>) when
            Scope =:= throttle_ws_second; Scope =:= throttle_ws_minute
        ->
            {ok, 99, 1000}
        end),
        meck:expect(elib_log, internal_log, fun(_, _, _, _) -> ok end),
        meck:expect(elib_log, internal_log, fun(_, _, _, _, _) -> ok end),
        Fun()
    after
        lists:foreach(fun meck:unload/1, lists:reverse(Modules))
    end.

opts() ->
    #{surface => web_human, jwt_purpose => web_human, web_auth => ws, jwt_methods => [<<"GET">>]}.
request(Protocol) ->
    #{
        headers => #{
            <<"origin">> => <<"https://web.example.test">>, <<"sec-websocket-protocol">> => Protocol
        }
    }.
valid_protocol() -> <<"imboy.v2, imboy.auth.c3ludGhldGljLXdlYg">>.

malformed_duplicate_and_oversized_protocols_reject_test() ->
    with_mocks(fun() ->
        Protocols = [
            undefined,
            <<>>,
            <<"imboy.v2">>,
            <<"imboy.auth.c3ludGhldGljLXdlYg">>,
            <<"imboy.v2, imboy.auth.">>,
            <<"imboy.v2, imboy.auth.YQ==">>,
            <<"imboy.v2, imboy.auth.YR">>,
            <<"imboy.v2, imboy.auth.a">>,
            <<"text, imboy.auth.c3ludGhldGljLXdlYg">>,
            <<"imboy.v2, imboy.v2, imboy.auth.c3ludGhldGljLXdlYg">>,
            <<"imboy.v2, imboy.auth.YQ, imboy.auth.YQ">>,
            <<"imboy.v2, imboy.auth.", (binary:copy(<<"A">>, 8192))/binary>>
        ],
        lists:foreach(
            fun(P) ->
                ?assertMatch(
                    {stop, #{status := 400}},
                    auth_middleware_api_v1:execute(request(P), #{handler_opts => opts()})
                )
            end,
            Protocols
        )
    end).

origin_and_multiple_credential_sources_reject_test() ->
    with_mocks(fun() ->
        R = request(valid_protocol()),
        H = maps:get(headers, R),
        lists:foreach(
            fun(Origin) ->
                ?assertMatch(
                    {stop, #{status := 403}},
                    auth_middleware_api_v1:execute(R#{headers => H#{<<"origin">> => Origin}}, #{
                        handler_opts => opts()
                    })
                )
            end,
            [undefined, <<>>, <<"null">>, <<"https://evil.example.test">>]
        ),
        lists:foreach(
            fun(K) ->
                ?assertMatch(
                    {stop, #{status := 400}},
                    auth_middleware_api_v1:execute(R#{qs => [{K, <<"same-synthetic-token">>}]}, #{
                        handler_opts => opts()
                    })
                )
            end,
            [<<"token">>, <<"auth">>, <<"authorization">>, <<"did">>, <<"cos">>]
        ),
        lists:foreach(
            fun(K) ->
                ?assertMatch(
                    {stop, #{status := 400}},
                    auth_middleware_api_v1:execute(
                        R#{headers => H#{K => <<"same-synthetic-token">>}}, #{
                            handler_opts => opts()
                        }
                    )
                )
            end,
            [<<"authorization">>, <<"token">>]
        )
    end).

web_upgrade_reports_authority_outage_as_retryable_test() ->
    with_mocks(fun() ->
        Previous = application:get_env(imboy, journal_lease_tenant),
        meck:new(msg_journal_ws_session, [passthrough, no_link]),
        meck:new(msg_journal_lease_repo, [no_link]),
        try
            application:set_env(imboy, journal_lease_tenant, {dedicated, <<"test-tenant">>}),
            meck:expect(msg_journal_lease_repo, read_web_session, fun(
                123, <<"trusted-device">>, 2, 456, Deadline
            ) when is_integer(Deadline) ->
                {error, unavailable}
            end),
            Req = request(valid_protocol()),
            Env = #{handler_opts => opts()},
            %% auth_ds do_authorization 的 web_reconnect 分支（f2e20b715 起）
            %% 直接调 msg_journal_ws_session:reconnect_http/1——stub 必须挂在
            %% 同一入口；挂在 reconnect/1 上会被 passthrough 绕过，真身
            %% reconnect_lease 随即读 imboy_cache（本套件独立 VM 无 depcache
            %% ETS 表 → badarg）。撤权 {error, revoked} 映射 403
            %% device_revoked（与 503 retryable 形成对照），这是现行
            %% web_reconnect 三值合同 {ok,_}|{error,revoked}|{error,unavailable}。
            Check = fun(Result, Status) ->
                meck:expect(msg_journal_ws_session, reconnect_http, 1, Result),
                ?assertMatch(
                    {stop, #{status := Status}},
                    auth_middleware_api_v1:execute(Req, Env)
                )
            end,
            Check({error, unavailable}, 503),
            meck:expect(msg_journal_ws_session, reconnect_http, fun(
                #{
                    current_uid := 123,
                    current_did := <<"trusted-device">>,
                    device_session_id := 456,
                    journal_session_id := Sid
                } = Identity
            ) when
                byte_size(Sid) =:= 64
            ->
                {ok, Identity#{journal_restricted => true}}
            end),
            ?assertMatch(
                {ok, _, #{handler_opts := #{journal_restricted := true}}},
                auth_middleware_api_v1:execute(Req, Env)
            ),
            Check({error, revoked}, 403),
            ?assertEqual(3, meck:num_calls(msg_journal_ws_session, reconnect_http, '_'))
        after
            meck:unload(msg_journal_lease_repo),
            meck:unload(msg_journal_ws_session),
            case Previous of
                {ok, Value} -> application:set_env(imboy, journal_lease_tenant, Value);
                undefined -> application:unset_env(imboy, journal_lease_tenant)
            end
        end
    end).

trusted_state_only_and_no_auth_subprotocol_echo_test() ->
    with_mocks(fun() ->
        {ok, R, #{handler_opts := State}} = auth_middleware_api_v1:execute(
            request(valid_protocol()), #{handler_opts => opts()}
        ),
        ?assertEqual(<<"imboy.v2">>, maps:get(<<"sec-websocket-protocol">>, maps:get(headers, R))),
        ?assertNot(maps:is_key(<<"authorization">>, maps:get(headers, R))),
        {cowboy_websocket, Upgraded, WS, _} = websocket_handler:init(R, State),
        ?assertEqual(
            <<"imboy.v2">>, maps:get(<<"sec-websocket-protocol">>, maps:get(resp_headers, Upgraded))
        ),
        ?assertEqual(<<"trusted-device">>, maps:get(auth_did, WS)),
        ExpectedSid = binary:encode_hex(
            crypto:hash(
                sha256,
                term_to_binary(
                    {web_wal_receive_v1, 456, <<"synthetic-web">>}
                )
            )
        ),
        ?assertEqual(ExpectedSid, maps:get(journal_session_id, WS)),
        ?assertEqual(123, maps:get(current_uid, WS)),
        ?assertEqual(<<"trusted-device">>, maps:get(did, WS)),
        ?assertEqual(<<"web">>, maps:get(dtype, WS)),
        ?assertEqual(v2, maps:get(framing, WS)),
        ?assert(websocket_ds:session_still_valid(WS)),
        ?assertMatch({ok, _, hibernate}, websocket_handler:websocket_handle(ping, WS)),
        meck:expect(auth_ds, web_session_valid, fun(_, _, _, _) -> false end),
        ?assertNot(websocket_ds:session_still_valid(WS)),
        ?assertMatch(
            {reply, {close, 4001, _}, _}, websocket_handler:websocket_handle({ping, <<>>}, WS)
        ),
        ?assertMatch({ok, #{status := 401}, _}, websocket_handler:init(R, State))
    end).

missing_or_expired_web_state_never_uses_legacy_test() ->
    with_mocks(fun() ->
        R = request(<<"imboy.v2">>),
        lists:foreach(
            fun(S) ->
                ?assertNot(websocket_ds:session_still_valid(S)),
                ?assertMatch({ok, #{status := 401}, _}, websocket_handler:init(R, S))
            end,
            [
                opts(),
                (opts())#{
                    current_uid => 123,
                    current_did => <<"trusted-device">>,
                    session_epoch => 2,
                    device_session_id => 456,
                    token_expire_at => 1
                },
                (opts())#{
                    current_uid => 123,
                    current_did => <<>>,
                    session_epoch => 2,
                    device_session_id => 456,
                    token_expire_at => 9999999999
                },
                (opts())#{
                    current_uid => 123,
                    current_did => <<"trusted-device">>,
                    session_epoch => 0,
                    token_expire_at => 9999999999
                }
            ]
        )
    end).

%% 每种入站分支都必须先过公共会话门，不能以业务流量持续刷新 idle timeout。
expired_or_revoked_web_frames_close_before_dispatch_test() ->
    with_mocks(fun() ->
        meck:new(imboy_codec, [passthrough, no_link]),
        try
            S = active_state(),
            lists:foreach(
                fun({State, SessionValid}) ->
                    meck:expect(auth_ds, web_session_valid, fun(_, _, _, _) -> SessionValid end),
                    lists:foreach(
                        fun(Frame) ->
                            ?assertEqual(
                                {reply, {close, 4001, <<"session_revoked">>}, State},
                                websocket_handler:websocket_handle(Frame, State)
                            )
                        end,
                        inbound_frames()
                    )
                end,
                [
                    {S, false},
                    {S#{token_expire_at => 1}, true},
                    {maps:remove(session_epoch, S), true}
                ]
            ),
            ?assertEqual(0, meck:num_calls(throttle, check, '_')),
            ?assertEqual(0, meck:num_calls(imboy_codec, unwrap_v2_frame, '_')),
            ?assertEqual(0, meck:num_calls(imboy_codec, decode_payload, '_')),
            ?assertEqual(0, meck:num_calls(elib_log, internal_log, '_'))
        after
            meck:unload(imboy_codec)
        end
    end).

active_web_delegates_and_native_dispatch_stays_unchanged_test() ->
    with_mocks(fun() ->
        S = active_state(),
        ?assertEqual(
            {reply, {text, <<"PONG">>}, S, hibernate},
            websocket_handler:websocket_handle({text, <<"PING">>}, S)
        ),
        ?assertEqual(
            {reply, {text, <<"pong">>}, S, hibernate},
            websocket_handler:websocket_handle({text, <<"ping">>}, S)
        ),
        ?assertEqual({ok, S, hibernate}, websocket_handler:websocket_handle(ping, S)),
        ?assertEqual({ok, S, hibernate}, websocket_handler:websocket_handle(pong, S)),
        ?assertEqual({ok, S, hibernate}, websocket_handler:websocket_handle(unknown_frame, S)),
        ?assertEqual(
            {reply, {binary, imboy_frame:heartbeat_pong(7)}, S, hibernate},
            websocket_handler:websocket_handle({binary, imboy_frame:heartbeat_ping(7)}, S)
        ),
        meck:expect(auth_ds, web_session_valid, fun(_, _, _, _) ->
            error(unexpected_native_web_gate)
        end),
        Native = maps:without([surface, jwt_purpose, web_auth], S#{token_expire_at => 1}),
        %% 2026-12-10 属主裁决：大写 PING 与 lowercase 同语义，必须走续租。
        %% 续租成功时回 PONG 且状态原样返回（此块只钉 native 分派结果）。
        ok = meck:new(msg_journal_ws_session, [passthrough, no_link]),
        try
            ok = meck:expect(msg_journal_ws_session, renew_heartbeat, fun(_) ->
                {active, Native}
            end),
            ?assertEqual(
                {reply, {text, <<"PONG">>}, Native, hibernate},
                websocket_handler:websocket_handle({text, <<"PING">>}, Native)
            )
        after
            meck:unload(msg_journal_ws_session)
        end,
        ?assertEqual({ok, Native, hibernate}, websocket_handler:websocket_handle(ping, Native))
    end).

active_state() ->
    (opts())#{
        current_uid => 123,
        current_did => <<"trusted-device">>,
        did => <<"trusted-device">>,
        dtype => <<"web">>,
        session_epoch => 2,
        device_session_id => 456,
        token_expire_at => 9999999999,
        framing => v2,
        protocol => protobuf
    }.

inbound_frames() ->
    [
        ping,
        {ping, <<"synthetic">>},
        pong,
        {pong, <<"synthetic">>},
        {text, <<"ping">>},
        {text, <<"PING">>},
        {text, <<"{\"type\":\"C2C\",\"payload\":\"synthetic\"}">>},
        {text, <<"CLIENT_ACK,C2C,123,trusted-device">>},
        {binary, imboy_frame:encode(?FRAME_TYPE_MSG_C2C, 0, <<"synthetic">>)},
        {binary, imboy_frame:ack(123)},
        {binary, imboy_frame:heartbeat_ping(7)},
        {binary, imboy_frame:encode(?FRAME_TYPE_HEARTBEAT_PING, 0, <<0>>)},
        {binary, <<"malformed-frame">>},
        unknown_frame
    ].

with_outbound_mocks(Fun) ->
    with_mocks(fun() ->
        Modules = [
            user_logic,
            app_version_logic,
            websocket_delivery_guard,
            imboy_codec,
            websocket_logic,
            micro_community_access_logic,
            ack_retry_cache
        ],
        lists:foreach(fun(M) -> meck:new(M, [passthrough, no_link]) end, Modules),
        try
            meck:expect(user_logic, online, fun(_, _, _, _) -> ok end),
            meck:expect(app_version_logic, check, fun(_, _, _) ->
                #{<<"upgrade_type">> => <<"none">>}
            end),
            meck:expect(imboy_codec, encode_ws_msg, fun(_, _, _, _) ->
                {binary, <<"synthetic-wire">>}
            end),
            meck:expect(imboy_codec, wrap_v2_frame, fun imboy_frame:encode/3),
            meck:expect(micro_community_access_logic, delivery_allowed, fun(_, _) -> true end),
            meck:expect(ack_retry_cache, delete_if_value, fun(_, _) -> true end),
            meck:expect(ack_retry_cache, get, fun(_) -> undefined end),
            meck:expect(websocket_logic, send_next, fun(_, _, _, _, _, _) -> ok end),
            Fun()
        after
            lists:foreach(fun meck:unload/1, lists:reverse(Modules))
        end
    end).

invalid_web_init_and_outbound_info_have_no_side_effects_test() ->
    with_outbound_mocks(fun() ->
        S = (active_state())#{vsn => <<"synthetic-version">>},
        Invalid =
            [{S, false}, {S#{token_expire_at => 1}, true}, {S, exception}] ++
                [
                    {maps:remove(K, S), true}
                 || K <- [
                        current_uid, current_did, session_epoch, token_expire_at, device_session_id
                    ]
                ],
        lists:foreach(
            fun({State, SessionValid}) ->
                meck:expect(auth_ds, web_session_valid, fun(_, _, _, _) ->
                    case SessionValid of
                        exception -> error(synthetic_session_failure);
                        _ -> SessionValid
                    end
                end),
                Closed = {reply, {close, 4001, <<"session_revoked">>}, State},
                ?assertEqual(Closed, websocket_handler:websocket_init(State)),
                lists:foreach(
                    fun(Info) ->
                        ?assertEqual(Closed, websocket_handler:websocket_info(Info, State))
                    end,
                    outbound_infos()
                )
            end,
            Invalid
        ),
        ?assertEqual(0, meck:num_calls(user_logic, online, '_')),
        ?assertEqual(0, meck:num_calls(app_version_logic, check, '_')),
        ?assertEqual(0, meck:num_calls(websocket_delivery_guard, run, '_')),
        ?assertEqual(0, meck:num_calls(websocket_delivery_guard, retry, '_')),
        ?assertEqual(0, meck:num_calls(imboy_codec, encode_ws_msg, '_')),
        ?assertEqual(0, meck:num_calls(imboy_codec, wrap_v2_frame, '_')),
        ?assertEqual(0, meck:num_calls(ack_retry_cache, delete_if_value, '_')),
        ?assertEqual(0, meck:num_calls(websocket_logic, send_next, '_'))
    end).

active_web_and_native_init_outbound_preserve_dispatch_and_acl_test() ->
    with_outbound_mocks(fun() ->
        S = (active_state())#{vsn => <<"synthetic-version">>},
        ?assertEqual({ok, S, hibernate}, websocket_handler:websocket_init(S)),
        ?assert(meck:called(user_logic, online, [123, <<"web">>, self(), <<"trusted-device">>])),
        ?assertEqual(1, meck:num_calls(app_version_logic, check, '_')),
        Msg = #{<<"id">> => <<"synthetic-message">>, <<"type">> => <<"C2C">>},
        Expected = {reply, {binary, <<"synthetic-wire">>}, S, hibernate},
        ?assertEqual(Expected, websocket_handler:websocket_info({reply, Msg}, S)),
        meck:expect(micro_community_access_logic, delivery_allowed, fun(_, _) -> false end),
        ?assertEqual({ok, S, hibernate}, websocket_handler:websocket_info({reply, Msg}, S)),
        ?assertEqual(1, meck:num_calls(imboy_codec, encode_ws_msg, '_')),
        meck:expect(micro_community_access_logic, delivery_allowed, fun(_, _) -> true end),
        Bin = jsone:encode(Msg),
        Info =
            {timeout, make_ref(), {
                [100], {123, <<"trusted-device">>, <<"synthetic-message">>}, Bin
            }},
        ?assertMatch({reply, {binary, _}, S, hibernate}, websocket_handler:websocket_info(Info, S)),
        ?assertEqual(1, meck:num_calls(websocket_logic, send_next, '_')),
        meck:expect(auth_ds, web_session_valid, fun(_, _, _, _) ->
            error(unexpected_native_web_gate)
        end),
        Native = maps:without([surface, jwt_purpose, web_auth], S#{
            dtype => <<"ios">>, token_expire_at => 1
        }),
        ?assertEqual({ok, Native, hibernate}, websocket_handler:websocket_init(Native)),
        ?assertEqual(
            {reply, {binary, <<"synthetic-wire">>}, Native, hibernate},
            websocket_handler:websocket_info({reply, Msg}, Native)
        )
    end).

web_wal_offer_obeys_session_tenant_and_recipient_test() ->
    with_outbound_mocks(fun() ->
        S = active_state(),
        Tenant = <<"synthetic-tenant">>,
        Did = <<"trusted-device">>,
        Frame = jsone:encode(#{<<"id">> => <<"synthetic-wal-message">>, <<"type">> => <<"C2C">>}),
        Offer = {journal_c2c_delivery, Tenant, 123, Did, Frame},
        Previous = application:get_env(imboy, journal_lease_tenant),
        try
            ok = application:set_env(imboy, journal_lease_tenant, {dedicated, Tenant}),
            {reply, {binary, Encoded}, S, hibernate} = websocket_handler:websocket_info(Offer, S),
            ?assertMatch(
                {ok, #imboy_frame{type = ?FRAME_TYPE_MSG_C2C, payload = Frame}, <<>>},
                imboy_frame:decode(Encoded)
            ),
            lists:foreach(
                fun(Invalid) ->
                    ?assertEqual({ok, S, hibernate}, websocket_handler:websocket_info(Invalid, S))
                end,
                [
                    setelement(2, Offer, <<"other-tenant">>),
                    setelement(3, Offer, 124),
                    setelement(4, Offer, <<"other-device">>)
                ]
            ),
            meck:expect(micro_community_access_logic, delivery_allowed, fun(_, _) -> false end),
            ?assertEqual({ok, S, hibernate}, websocket_handler:websocket_info(Offer, S)),
            meck:expect(auth_ds, web_session_valid, fun(_, _, _, _) -> false end),
            ?assertEqual(
                {reply, {close, 4001, <<"session_revoked">>}, S},
                websocket_handler:websocket_info(Offer, S)
            ),
            ?assertEqual(1, meck:num_calls(imboy_codec, wrap_v2_frame, '_'))
        after
            case Previous of
                {ok, Old} -> application:set_env(imboy, journal_lease_tenant, Old);
                undefined -> application:unset_env(imboy, journal_lease_tenant)
            end
        end
    end).

outbound_infos() ->
    Ref = make_ref(),
    Msg = #{<<"id">> => <<"synthetic-message">>, <<"type">> => <<"C2C">>},
    Attachment = Msg#{<<"payload">> => #{<<"attachment_id">> => <<"synthetic-attachment">>}},
    Bin = jsone:encode(Attachment),
    TimerKey = {123, <<"trusted-device">>, <<"synthetic-message">>},
    [
        {reply, Msg},
        {reply, Attachment},
        {reply, [{<<"id">>, <<"synthetic-message">>}]},
        {reply, Bin},
        {timeout, Ref, Bin},
        {timeout, Ref, Attachment},
        {timeout, Ref, {[100], TimerKey, Bin}},
        {timeout, Ref, {[100], TimerKey, Attachment}},
        {kick_device, #{<<"reason">> => <<"synthetic-revocation">>}},
        {ack_cancel, 123, <<"trusted-device">>, <<"synthetic-message">>, 1},
        {close, 4000, <<"synthetic-close">>},
        stop,
        unknown_info
    ].

web_outage_only_authorizes_heartbeat_and_wal_receive_test() ->
    with_outbound_mocks(fun() ->
        Modules = [
            msg_journal_lease_repo,
            msg_journal_auth_lease,
            imboy_journal,
            msg_journal_c2c_device_ack
        ],
        [meck:new(M, [non_strict, no_link]) || M <- Modules],
        Keys = [journal_lease_tenant],
        Previous = [{K, application:get_env(imboy, K)} || K <- Keys],
        try
            Tenant = <<"synthetic-tenant">>,
            Did = <<"trusted-device">>,
            S = (active_state())#{
                auth_did => Did,
                journal_session_id => binary:copy(<<"1">>, 64),
                journal_session_lease => test_lease
            },
            R = S#{journal_restricted => true},
            Frame = jsone:encode(#{<<"id">> => <<"wal-receipt">>, <<"type">> => <<"C2C">>}),
            Offer = {journal_c2c_delivery, Tenant, 123, Did, Frame},
            application:set_env(imboy, journal_lease_tenant, {dedicated, Tenant}),
            meck:expect(msg_journal_lease_repo, read_web_session, 5, {error, unavailable}),
            Proof = #{expires_at_ms => erlang:system_time(millisecond) + 10000},
            meck:expect(msg_journal_auth_lease, verify, fun(test_lease, _, web_c2c_receive) ->
                {ok, Proof}
            end),
            meck:expect(imboy_journal, check_session_lease, fun(P, _) when P =:= Proof ->
                {ok, ok, leader}
            end),
            {reply, {binary, Pong}, R, hibernate} = websocket_handler:websocket_handle(
                {binary, imboy_frame:heartbeat_ping(7)}, S
            ),
            ?assertEqual(imboy_frame:heartbeat_pong(7), Pong),
            {reply, {binary, Encoded}, R, hibernate} = websocket_handler:websocket_info(Offer, R),
            ?assertMatch(
                {ok, #imboy_frame{type = ?FRAME_TYPE_MSG_C2C, payload = Frame}, <<>>},
                imboy_frame:decode(Encoded)
            ),
            ?assertEqual(
                {ok, R, hibernate},
                websocket_handler:websocket_info(
                    setelement(4, Offer, <<"foreign-device">>), R
                )
            ),
            ?assertEqual({ok, R, hibernate}, websocket_handler:websocket_info({reply, Frame}, R)),
            meck:expect(
                msg_journal_c2c_device_ack,
                client_ack,
                fun(<<"123">>, 123, #{auth_did := <<"trusted-device">>}) -> ok end
            ),
            ?assertMatch(
                {reply, {binary, _}, R, hibernate},
                websocket_handler:websocket_handle({binary, imboy_frame:ack(123)}, R)
            ),
            ?assertEqual(1, meck:num_calls(msg_journal_c2c_device_ack, client_ack, '_')),
            {reply, {binary, Reject}, R, hibernate} = websocket_handler:websocket_handle(
                {text, <<"CLIENT_ACK,c2g,123,trusted-device">>}, R
            ),
            ?assertEqual(imboy_frame:error_frame(service_unavailable), Reject),
            meck:expect(
                imboy_journal, check_session_lease, 2, {ok, {error, lease_fence_mismatch}, leader}
            ),
            ?assertMatch({reply, {close, 1013, _}, R}, websocket_handler:websocket_info(Offer, R)),
            meck:expect(msg_journal_lease_repo, read_web_session, 5, {error, denied}),
            ?assertMatch({reply, {close, 4001, _}, R}, websocket_handler:websocket_info(Offer, R)),
            ?assertEqual(1, meck:num_calls(imboy_codec, wrap_v2_frame, '_'))
        after
            [meck:unload(M) || M <- Modules],
            lists:foreach(
                fun
                    ({K, {ok, V}}) -> application:set_env(imboy, K, V);
                    ({K, undefined}) -> application:unset_env(imboy, K)
                end,
                Previous
            )
        end
    end).
