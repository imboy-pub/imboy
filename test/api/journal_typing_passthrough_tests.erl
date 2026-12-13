-module(journal_typing_passthrough_tests).
-include_lib("eunit/include/eunit.hrl").

%%%===================================================================
%%% PG30-ACTIONS-24H T-A：journal_restricted（停库）会话对 typing
%%% （action=message_input）C2C 帧的放行与 fail-closed 边界。
%%%
%%% 放行语义：c2c_input 纯内存中继（imboy_syn 定向推送在线会话），
%%% 双在线实时可达；离线/非好友静默丢弃（无 service_unavailable 回执）。
%%% 其余 action 维持 fail-closed（service_unavailable）。
%%%
%%% 参照 websocket_delivery_parse_tests 风格：不启动 imboy app，
%%% 分派链上的外部依赖逐一 meck（纯函数直跑）。
%%%===================================================================

%% C2C typing and the WAL-backed device ACK are admitted.
journal_allowed_action_whitelist_test() ->
    ?assert(message_router_logic:journal_allowed_action(<<"c2c">>, <<"message_input">>)),
    ?assert(message_router_logic:journal_allowed_action(<<"c2c">>, <<"device_ack">>)),
    ?assert(message_router_logic:journal_allowed_action(<<"c2g">>, <<"device_ack">>)),
    ?assert(message_router_logic:journal_allowed_action(<<"c2g">>, <<"message_read">>)),
    ?assert(message_router_logic:journal_allowed_action(<<"c2g">>, <<"message_edit">>)),
    ?assert(message_router_logic:journal_allowed_action(<<"c2g">>, <<"message_revoke">>)),
    ?assert(message_router_logic:journal_allowed_action(<<"c2c">>, <<"message_revoke">>)),
    ?assert(message_router_logic:journal_allowed_action(<<"c2c">>, <<"message_edit">>)),
    ?assert(message_router_logic:journal_allowed_action(<<"c2c">>, <<"message_read">>)),
    ?assertNot(message_router_logic:journal_allowed_action(<<"c2g">>, <<"message_input">>)),
    ?assertNot(message_router_logic:journal_allowed_action(<<"c2c">>, <<>>)),
    ?assertNot(message_router_logic:journal_allowed_action(<<"s2c">>, <<"message_input">>)),
    ?assertNot(message_router_logic:journal_allowed_action(<<"C2C">>, <<"message_input">>)).

%% journal_restricted 会话 + 心跳 active：typing 帧放行，经 c2c_input 内存中继。
restricted_pg_delivery_ack_returns_correlated_retryable_error_test() ->
    State = restricted_state(5),
    Frame = {text, <<"CLIENT_ACK,C2G,group-receipt,did-5">>},
    {reply, {text, Reply}, _, hibernate} = websocket_handler:websocket_handle(Frame, State),
    ?assertMatch(
        #{
            <<"type">> := <<"service_unavailable">>,
            <<"in_reply_to">> := <<"group-receipt">>,
            <<"reason">> := <<"ack_persistence_failed">>
        },
        jsone:decode(Reply)
    ).

restricted_sync_preserves_retry_contract_test_() ->
    [
        ?_test(
            with_frame_mocks(
                fun() ->
                    Request = jsone:encode(#{
                        <<"type">> => <<"C2S">>,
                        <<"id">> => <<"sync-j1">>,
                        <<"from">> => <<"5">>,
                        <<"to">> => To,
                        <<"msg_type">> => <<"text">>,
                        <<"payload">> => #{<<"cursors">> => []}
                    }),
                    {reply, {text, Bin}, _, hibernate} =
                        websocket_handler:websocket_handle({text, Request}, restricted_state(5)),
                    Reply = jsone:decode(Bin),
                    ?assertEqual(Expected, maps:get(<<"action">>, Reply)),
                    case Expected of
                        <<"sync_resp">> ->
                            ?assertEqual(<<"sync-j1">>, maps:get(<<"in_reply_to">>, Reply)),
                            ?assertEqual(
                                #{
                                    <<"error">> => <<"storage_unavailable">>,
                                    <<"retryable">> => true
                                },
                                maps:get(<<"payload">>, Reply)
                            );
                        _ ->
                            ok
                    end
                end,
                #{heartbeat => Heartbeat, friend => true, online => true}
            )
        )
     || {Heartbeat, To, Expected} <- [
            {{active, passthrough}, <<"sync">>, <<"sync_resp">>},
            {unavailable, <<"sync">>, <<"service_unavailable">>},
            {{active, passthrough}, <<"bot_external">>, <<"service_unavailable">>}
        ]
    ].

restricted_typing_frame_is_relayed_test() ->
    with_frame_mocks(
        fun() ->
            State = restricted_state(5),
            Result = websocket_handler:websocket_handle({text, typing_frame()}, State),
            %% typing 是 fire-and-forget：放行后无回执帧
            ?assertMatch({ok, _NewState, hibernate}, Result),
            receive
                {typing_sent, ToId, MsgId, Action, Type} ->
                    ?assertEqual(7, ToId),
                    ?assertEqual(<<"typ-j1">>, MsgId),
                    ?assertEqual(<<"message_input">>, Action),
                    ?assertEqual(<<"c2c">>, Type)
            after 500 ->
                ?assert(false, "typing frame was not relayed under journal restriction")
            end
        end,
        #{heartbeat => {active, passthrough}, friend => true, online => true}
    ).

%% 对端离线：静默丢弃（ok、无回执、无转发）——与既有 c2c_input 语义一致。
restricted_typing_frame_offline_peer_is_silently_dropped_test() ->
    with_frame_mocks(
        fun() ->
            State = restricted_state(5),
            Result = websocket_handler:websocket_handle({text, typing_frame()}, State),
            ?assertMatch({ok, _NewState, hibernate}, Result),
            receive
                typing_unexpected -> ?assert(false, "offline peer must not be relayed")
            after 100 -> ok
            end
        end,
        #{heartbeat => {active, passthrough}, friend => true, online => false}
    ).

%% 非 whitelist action（如 message_read_ack）在 journal_restricted 下仍 fail-closed，
%% 且不得触发心跳/路由。
restricted_non_whitelisted_action_stays_fail_closed_test() ->
    with_frame_mocks(
        fun() ->
            State = restricted_state(5),
            Frame =
                <<
                    "{\"id\":\"rev1\",\"type\":\"C2C\",\"from\":\"5\",\"to\":\"7\","
                    "\"msg_type\":\"custom\",\"action\":\"message_read_ack\","
                    "\"payload\":{}}"
                >>,
            Result = websocket_handler:websocket_handle({text, Frame}, State),
            ?assertMatch({reply, {text, Refusal}, _NewState, hibernate}, Result),
            {reply, {text, RefusalBin}, _, hibernate} = Result,
            ?assert(binary:match(RefusalBin, <<"service_unavailable">>) =/= nomatch),
            receive
                heartbeat_called -> ?assert(false, "non-whitelisted action must not heartbeat")
            after 50 -> ok
            end
        end,
        #{heartbeat => {active, notify}, friend => true, online => true}
    ).

%% 心跳不可用（session lease 失效）：即使 typing 在白名单内也 fail-closed。
restricted_typing_frame_with_dead_heartbeat_stays_fail_closed_test() ->
    with_frame_mocks(
        fun() ->
            State = restricted_state(5),
            Result = websocket_handler:websocket_handle({text, typing_frame()}, State),
            ?assertMatch({reply, {text, Refusal}, _NewState, hibernate}, Result),
            {reply, {text, RefusalBin}, _, hibernate} = Result,
            ?assert(binary:match(RefusalBin, <<"service_unavailable">>) =/= nomatch),
            receive
                typing_unexpected ->
                    ?assert(false, "dead heartbeat must block typing relay")
            after 100 -> ok
            end
        end,
        #{heartbeat => unavailable, friend => true, online => true}
    ).

%% 非受限会话不受影响：普通会话 typing 依旧走注册表分派（回归对照）。
unrestricted_typing_frame_still_routes_test() ->
    with_frame_mocks(
        fun() ->
            State = maps:remove(journal_restricted, restricted_state(5)),
            Result = websocket_handler:websocket_handle({text, typing_frame()}, State),
            ?assertMatch({ok, _NewState, hibernate}, Result),
            receive
                {typing_sent, ToId, _MsgId, _Action, _Type} -> ?assertEqual(7, ToId)
            after 500 -> ?assert(false, "unrestricted typing must still route")
            end
        end,
        #{heartbeat => {active, passthrough}, friend => true, online => true}
    ).

%%%===================================================================
%%% Helpers：纯 meck（不 boot imboy app；分派链其余环节均为纯函数）
%%%===================================================================

with_frame_mocks(Fun, Opts) ->
    SavedCoalesce = application:get_env(imboy, typing_relay_coalesce),
    ok = application:set_env(imboy, typing_relay_coalesce, #{
        min_interval_ms => 0, event_ttl_ms => 0
    }),
    Mocks = [
        msg_journal_ws_session,
        imboy_app,
        imboy_rate_limit,
        friend_ds,
        user_logic,
        imboy_message_helper
    ],
    lists:foreach(fun(M) -> meck:new(M, [non_strict, no_link, passthrough]) end, Mocks),
    try
        ok = meck:expect(imboy_app, accepting_requests, fun() -> true end),
        HeartbeatSpec = maps:get(heartbeat, Opts),
        ok = meck:expect(msg_journal_ws_session, heartbeat, fun(_Status, St) ->
            case HeartbeatSpec of
                unavailable ->
                    unavailable;
                {active, passthrough} ->
                    {active, St};
                {active, notify} ->
                    self() ! heartbeat_called,
                    {active, St}
            end
        end),
        ok = meck:expect(imboy_rate_limit, check, fun(_Bucket, _Uid) -> {ok, 60, 1} end),
        IsFriend = maps:get(friend, Opts),
        ok = meck:expect(friend_ds, is_friend, fun(_From, _To) -> IsFriend end),
        Online = maps:get(online, Opts),
        ok = meck:expect(user_logic, is_online, fun(_Uid) -> Online end),
        ok = meck:expect(imboy_message_helper, encode_and_send, fun(ToId, MsgId, Msg, Type) ->
            self() ! {typing_sent, ToId, MsgId, maps:get(<<"action">>, Msg, <<>>), Type},
            ok
        end),
        Fun()
    after
        lists:foreach(fun(M) -> meck:unload(M) end, Mocks),
        case SavedCoalesce of
            undefined -> application:unset_env(imboy, typing_relay_coalesce);
            {ok, Config} -> application:set_env(imboy, typing_relay_coalesce, Config)
        end
    end.

restricted_state(Uid) ->
    #{
        current_uid => Uid,
        did => <<"did-", (integer_to_binary(Uid))/binary>>,
        dtype => <<"android">>,
        journal_restricted => true,
        protocol => json,
        framing => none
    }.

%% 与客户端真实 wire 形态一致（message_actions.dart:sendInputStatus）：
%% msg_type=custom + 顶层 action=message_input + payload.status。
typing_frame() ->
    <<
        "{\"id\":\"typ-j1\",\"type\":\"C2C\",\"from\":\"5\",\"to\":\"7\","
        "\"msg_type\":\"custom\",\"action\":\"message_input\",\"e2ee\":\"\","
        "\"payload\":{\"status\":\"start\"}}"
    >>.
