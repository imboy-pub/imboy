-module(websocket_connection_flow_SUITE).

%%%===================================================================
%%% @doc
%%% WebSocket 连接流程 Common Test 测试套件
%%%
%%% 通过内嵌的最小 RFC6455 客户端打真实 cowboy websocket_handler：
%%% 独立 ephemeral listener + 真实 token 认证 + 真实消息路由链路。
%%%
%%% 运行方式：
%%%   IMBOY_TEST_CONFIG=$PWD/config/sys.local.config make ct CT_SUITES=websocket_connection_flow
%%%===================================================================

-include_lib("common_test/include/ct.hrl").
-include_lib("eunit/include/eunit.hrl").

-export([
    all/0,
    groups/0,
    init_per_suite/1,
    end_per_suite/1,
    init_per_group/2,
    end_per_group/2,
    %% 连接建立
    establish_connection_with_valid_token_succeeds/1,
    establish_connection_with_invalid_token_fails/1,
    establish_connection_with_expired_token_fails/1,
    establish_connection_without_token_fails/1,
    handshake_without_subprotocol_returns_400/1,
    %% 心跳机制
    heartbeat_keep_connection_alive/1,
    binary_frame_ignored_on_json_connection/1,
    %% 消息收发
    receive_real_time_messages/1,
    receive_confirmed_image/1,
    c2c_to_non_friend_receives_lease_denial/1,
    invalid_json_receives_invalid_json_error/1,
    client_ack_receives_confirm/1,
    %% 断线重连
    reconnection_after_disconnect_succeeds/1,
    reconnection_with_new_token_succeeds/1,
    reconnection_delivers_one_offline_c2c/1,
    %% 并发连接
    multiple_connections_from_same_user/1,
    connection_limit_enforced/1,
    %% 连接清理
    connection_cleanup_on_logout/1,
    abrupt_close_marks_user_offline/1,
    %% R0/D0+D5：WS 准入（真实 handler 层）
    admission_cap_full_rejects_with_503/1,
    admission_slot_released_on_auth_failure/1
]).

-define(WS_GUID, <<"258EAFA5-E914-47DA-95CA-C5AB0DC85B11">>).
-define(LISTENER_REF, ws_flow_test_listener).

%% ===================================================================
%% Suite 回调函数
%% ===================================================================

all() ->
    [
        {group, connection},
        {group, heartbeat},
        {group, message_handling},
        {group, reconnection},
        {group, concurrent_connections},
        {group, cleanup},
        {group, admission}
    ].

groups() ->
    [
        {connection, [], connection_test_cases()},
        {heartbeat, [], heartbeat_test_cases()},
        {message_handling, [], message_test_cases()},
        {reconnection, [], reconnection_test_cases()},
        {concurrent_connections, [], concurrent_test_cases()},
        {cleanup, [], cleanup_test_cases()},
        {admission, [], admission_test_cases()}
    ].

init_per_suite(Config) ->
    ct:log("开始 WebSocket 连接流程测试套件"),
    Config1 = eunit_runner:ct_suite_setup([{msg_store_worker_tick_ms, 1000} | Config]),
    %% 独立 ephemeral listener：不依赖主 HTTP listener 的端口配置
    %% dispatch 须为 {Host, [{Path, Handler, Opts}]} 编译形态（与 imboy_app 一致），
    %% 裸 Path 规则会被当作 Host 匹配失败 → cowboy_router 直接 400
    Dispatch = cowboy_router:compile([{'_', [{"/api/v1/ws", websocket_handler, #{}}]}]),
    {ok, _Pid} = cowboy:start_clear(
        ?LISTENER_REF,
        [{port, 0}],
        #{
            env => #{dispatch => Dispatch},
            max_connections => infinity
        }
    ),
    Port = ranch:get_port(?LISTENER_REF),
    %% 每轮运行独立的手机号前缀（137 + 2 位 run tag），清理只软删本套件用户
    RunTag = io_lib:format("~2..0B", [erlang:phash2(erlang:unique_integer(), 100) rem 100]),
    [{ws_port, Port}, {ws_mobile_prefix, <<"137", (iolist_to_binary(RunTag))/binary>>} | Config1].

end_per_suite(Config) ->
    ct:log("结束 WebSocket 连接流程测试套件"),
    cowboy:stop_listener(?LISTENER_REF),
    cleanup_all_test_data(Config),
    eunit_runner:ct_suite_cleanup(Config).

%% R0/D1：admission 组把单节点准入上限临时压到 1，让真实 handler 走满载
%% 与回滚路径；组结束恢复原值（不污染其他组/其他套件）。
init_per_group(admission, Config) ->
    cleanup_all_test_data(Config),
    SavedCap = application:get_env(imboy, max_ws_connections),
    ok = application:set_env(imboy, max_ws_connections, 1),
    [{saved_max_ws_connections, SavedCap} | Config];
init_per_group(_Group, Config) ->
    cleanup_all_test_data(Config),
    Config.

end_per_group(admission, Config) ->
    case proplists:get_value(saved_max_ws_connections, Config) of
        undefined -> ok = application:unset_env(imboy, max_ws_connections);
        {ok, V} -> ok = application:set_env(imboy, max_ws_connections, V)
    end,
    _ = ws_admission:sweep(),
    meck:unload(),
    ok;
end_per_group(_Group, _Config) ->
    meck:unload(),
    ok.

%% ===================================================================
%% 测试用例定义
%% ===================================================================

connection_test_cases() ->
    [
        establish_connection_with_valid_token_succeeds,
        establish_connection_with_invalid_token_fails,
        establish_connection_with_expired_token_fails,
        establish_connection_without_token_fails,
        handshake_without_subprotocol_returns_400
    ].

heartbeat_test_cases() ->
    [
        heartbeat_keep_connection_alive,
        binary_frame_ignored_on_json_connection
    ].

message_test_cases() ->
    [
        receive_real_time_messages,
        receive_confirmed_image,
        c2c_to_non_friend_receives_lease_denial,
        invalid_json_receives_invalid_json_error,
        client_ack_receives_confirm
    ].

reconnection_test_cases() ->
    [
        reconnection_after_disconnect_succeeds,
        reconnection_with_new_token_succeeds,
        reconnection_delivers_one_offline_c2c
    ].

concurrent_test_cases() ->
    [
        multiple_connections_from_same_user,
        connection_limit_enforced
    ].

cleanup_test_cases() ->
    [
        connection_cleanup_on_logout,
        abrupt_close_marks_user_offline
    ].

admission_test_cases() ->
    [
        admission_cap_full_rejects_with_503,
        admission_slot_released_on_auth_failure
    ].

%% ===================================================================
%% 连接建立测试
%% ===================================================================

establish_connection_with_valid_token_succeeds(Config) ->
    ct:log("测试使用有效 token 建立 WebSocket 连接成功"),
    Port = proplists:get_value(ws_port, Config),
    Uid = create_test_user(Config),
    Did = unique_did(),
    Token = device_token(Uid, Did),

    {ok, WS} = ws_connect(Port, [{<<"token">>, Token}, {<<"did">>, Did}], []),

    %% 101 升级完成后 websocket_init 异步执行上线注册，轮询等待
    true = wait_online(Uid, true),

    ws_close(WS),
    true = wait_online(Uid, false),
    cleanup_user(Uid),
    {comment, "使用有效 token 建立 WebSocket 连接成功"}.

establish_connection_with_invalid_token_fails(Config) ->
    ct:log("测试使用无效 token 建立 WebSocket 连接失败"),
    Port = proplists:get_value(ws_port, Config),
    Uid = create_test_user(Config),
    Did = unique_did(),

    {rejected, 401, Headers, Body} = ws_connect(
        Port, [{<<"token">>, <<"invalid_token_12345">>}, {<<"did">>, Did}], []
    ),

    %% websocket_ds:auth：签名无效 → 401 + x-token-error: invalid + 业务码 706
    <<"invalid">> = proplists:get_value(<<"x-token-error">>, Headers),
    #{<<"code">> := 706} = jsone:decode(Body, [{object_format, map}]),

    %% 拒绝的连接不注册在线状态
    false = user_logic:is_online(Uid),
    cleanup_user(Uid),
    {comment, "无效 token 无法建立 WebSocket 连接"}.

establish_connection_with_expired_token_fails(Config) ->
    ct:log("测试使用过期 token 建立 WebSocket 连接失败"),
    Port = proplists:get_value(ws_port, Config),
    Uid = create_test_user(Config),
    Did = unique_did(),

    %% 自签 exp 在 1 小时前的 JWT（imboy_jwt exp 严格判定，-3600s 必过期）
    JwtKey = config_ds:env(jwt_key, <<>>),
    Now = elib_dt:utc(second),
    ExpiredToken = imboy_jwt:sign(
        #{<<"uid">> => Uid, <<"exp">> => Now - 3600, <<"sub">> => <<"tk">>, <<"did">> => <<>>},
        JwtKey
    ),

    {rejected, 401, Headers, Body} = ws_connect(
        Port, [{<<"token">>, ExpiredToken}, {<<"did">>, Did}], []
    ),

    %% 过期 token 拒绝连接（要求客户端重新登录），业务码 705
    <<"expired">> = proplists:get_value(<<"x-token-error">>, Headers),
    #{<<"code">> := 705} = jsone:decode(Body, [{object_format, map}]),

    cleanup_user(Uid),
    {comment, "过期 token 被拒绝连接"}.

establish_connection_without_token_fails(Config) ->
    ct:log("测试缺少 token 的握手被拒绝"),
    Port = proplists:get_value(ws_port, Config),
    Did = unique_did(),

    %% 真实契约：缺 token 时 parse_authorization_header(undefined) 返回 <<>>，
    %% 与垃圾 token 同走 706 invalid → 401（websocket_ds:auth 的 412 空串分支
    %% 经该路径不可达）
    {rejected, 401, Headers, Body} = ws_connect(Port, [{<<"did">>, Did}], []),
    <<"invalid">> = proplists:get_value(<<"x-token-error">>, Headers),
    #{<<"code">> := 706} = jsone:decode(Body, [{object_format, map}]),

    {comment, "缺少 token 返回 401 token_invalid"}.

handshake_without_subprotocol_returns_400(Config) ->
    ct:log("测试未声明子协议的握手返回 400"),
    Port = proplists:get_value(ws_port, Config),
    Uid = create_test_user(Config),
    Did = unique_did(),
    Token = device_token(Uid, Did),

    %% websocket_ds:check_subprotocols(undefined) → 400：
    %% 服务端要求客户端显式声明 imboy.v2/imboy-protobuf/imboy-json/text 之一
    {rejected, 400, _Headers, _Body} = ws_connect(
        Port, [{<<"token">>, Token}, {<<"did">>, Did}], no_subprotocol
    ),

    cleanup_user(Uid),
    {comment, "未声明子协议返回 400"}.

%% ===================================================================
%% 心跳机制测试
%% ===================================================================

heartbeat_keep_connection_alive(Config) ->
    ct:log("测试应用层心跳保持连接活跃"),
    Port = proplists:get_value(ws_port, Config),
    Uid = create_test_user(Config),

    {ok, WS0} = ws_connect(Port, device_query(Uid, unique_did()), []),

    %% 应用层心跳契约：text "ping" → "pong"，"PING" → "PONG"
    ok = ws_send_text(WS0, <<"ping">>),
    {ok, <<"pong">>, WS1} = recv_text(WS0, 3000),
    ok = ws_send_text(WS1, <<"PING">>),
    {ok, <<"PONG">>, WS2} = recv_text(WS1, 3000),

    ws_close(WS2),
    cleanup_user(Uid),
    {comment, "心跳保持连接活跃成功"}.

binary_frame_ignored_on_json_connection(Config) ->
    ct:log("测试 JSON 协议连接忽略 binary 帧"),
    Port = proplists:get_value(ws_port, Config),
    Uid = create_test_user(Config),

    {ok, WS0} = ws_connect(Port, device_query(Uid, unique_did()), []),

    %% imboy-json 连接收到 binary 帧：忽略不回包，连接保持可用
    ok = ws_send_binary(WS0, <<"not-json-binary">>),
    {error, timeout} = try_recv_text(WS0, 500),

    %% 连接仍存活：心跳照常应答
    ok = ws_send_text(WS0, <<"ping">>),
    {ok, <<"pong">>, WS1} = recv_text(WS0, 3000),

    ws_close(WS1),
    cleanup_user(Uid),
    {comment, "binary 帧被忽略，连接保持活跃"}.

%% ===================================================================
%% 消息收发测试
%% ===================================================================

receive_real_time_messages(Config) ->
    ct:log("测试在线用户实时接收单聊消息"),
    Port = proplists:get_value(ws_port, Config),
    {UidA, UidB} = create_two_friends(Config),

    {ok, WSA0} = ws_connect(
        Port, device_query(UidA, unique_did()), []
    ),
    {ok, WSB0} = ws_connect(
        Port, device_query(UidB, unique_did()), []
    ),
    true = wait_online(UidA, true),
    true = wait_online(UidB, true),

    %% B → A 发送 C2C：必须带 id/type/to/msg_type/created_at/payload
    MsgId = unique_msgid(),
    Msg = #{
        <<"id">> => MsgId,
        <<"type">> => <<"C2C">>,
        <<"from">> => integer_to_binary(UidB),
        <<"to">> => integer_to_binary(UidA),
        <<"msg_type">> => <<"text">>,
        <<"created_at">> => elib_dt:now(),
        <<"payload">> => #{<<"text">> => <<"实时消息"/utf8>>}
    },
    ok = ws_send_text(WSB0, jsone:encode(Msg, [native_utf8])),

    %% A 的连接在投递窗口内收到同 id 的 C2C 帧（跳过在线通知等噪声帧）
    {ok, Frame, WSA} = recv_json_matching(
        WSA0,
        fun(#{<<"id">> := Id, <<"type">> := <<"C2C">>}) -> Id =:= MsgId; (_) -> false end,
        8000
    ),
    #{<<"id">> := MsgId, <<"type">> := <<"C2C">>} = Frame,

    ws_close(WSA),
    ws_close(WSB0),
    cleanup_users([UidA, UidB]),
    {comment, "接收实时消息成功"}.

receive_confirmed_image(Config) ->
    Port = proplists:get_value(ws_port, Config),
    {From, To} = create_two_friends(Config),
    {Key, Size} = c2c_image_ct:confirmed(From, To),
    Sender = device_query(From, unique_did()),
    Recipient = device_query(To, unique_did()),
    {ok, A} = ws_connect(Port, Sender, []),
    {ok, B} = ws_connect(Port, Recipient, []),
    try
        true = wait_online(To, true),
        Id = unique_msgid(),
        Peer = integer_to_binary(To),
        Body = #{<<"uri">> => Key, <<"size">> => Size, <<"width">> => 1,
            <<"height">> => 1, <<"peer_id">> => Peer, <<"client_send_ts">> => elib_dt:millisecond()},
        Msg = #{<<"id">> => Id, <<"from">> => integer_to_binary(From), <<"to">> => Peer,
            <<"type">> => <<"C2C">>, <<"msg_type">> => <<"image">>, <<"payload">> => Body,
            <<"created_at">> => elib_dt:millisecond()},
        ok = ws_send_text(A, jsone:encode(Msg)),
        {ok, #{<<"type">> := <<"C2C_SERVER_ACK">>, <<"conv_seq">> := Seq}, _} =
            recv_json_matching(A, reply_for(Id), 5000),
        Match = fun(M) -> maps:get(<<"id">>, M, undefined) =:= Id end,
        {ok, #{<<"type">> := <<"C2C">>, <<"msg_type">> := <<"image">>, <<"conv_seq">> := Seq,
            <<"payload">> := #{<<"uri">> := Key, <<"size">> := Size}}, _} =
            recv_json_matching(B, Match, 8000),
        {ok, #{<<"list">> := [#{<<"id">> := Id, <<"payload">> := #{<<"uri">> := Key}}]}} =
            device_page(Recipient)
    after
        ws_close(A),
        ws_close(B),
        cleanup_users([From, To])
    end.

c2c_to_non_friend_receives_lease_denial(Config) ->
    ct:log("测试非好友单聊收到租约拒绝回执"),
    Port = proplists:get_value(ws_port, Config),
    [UidA, UidC] = create_n_users(Config, 2),

    {ok, WS0} = ws_connect(
        Port, device_query(UidC, unique_did()), []
    ),
    true = wait_online(UidC, true),

    %% C → A（非好友）：Journal 租约拒发并回 S2C 错误帧给发送方
    MsgId = unique_msgid(),
    Msg = #{
        <<"id">> => MsgId,
        <<"type">> => <<"C2C">>,
        <<"from">> => integer_to_binary(UidC),
        <<"to">> => integer_to_binary(UidA),
        <<"msg_type">> => <<"text">>,
        <<"created_at">> => elib_dt:now(),
        <<"payload">> => #{<<"text">> => <<"hi">>}
    },
    ok = ws_send_text(WS0, jsone:encode(Msg, [native_utf8])),

    {ok, Reply, WS1} = recv_json_matching(
        WS0, fun(Frame) -> maps:get(<<"id">>, Frame, undefined) =:= MsgId end, 5000
    ),
    #{<<"type">> := <<"S2C">>, <<"action">> := <<"service_unavailable">>, <<"id">> := MsgId} = Reply,

    ws_close(WS1),
    cleanup_users([UidA, UidC]),
    {comment, "非好友单聊被拒并收到回执"}.

invalid_json_receives_invalid_json_error(Config) ->
    ct:log("测试非法 JSON 收到 invalid_json 错误帧"),
    Port = proplists:get_value(ws_port, Config),
    Uid = create_test_user(Config),

    {ok, WS0} = ws_connect(Port, device_query(Uid, unique_did()), []),

    ok = ws_send_text(WS0, <<"{this is not json">>),
    {ok, Reply, WS1} = recv_json_matching(
        WS0, fun(#{<<"action">> := <<"invalid_json">>}) -> true; (_) -> false end, 5000
    ),
    #{<<"type">> := <<"S2C">>, <<"action">> := <<"invalid_json">>} = Reply,

    ws_close(WS1),
    cleanup_user(Uid),
    {comment, "非法 JSON 回结构化错误帧"}.

client_ack_receives_confirm(Config) ->
    ct:log("测试 CLIENT_ACK 收到确认回执"),
    Port = proplists:get_value(ws_port, Config),
    {Uid, Sender} = create_two_friends(Config),
    Did = unique_did(),
    {ok, RecipientWS} = ws_connect(Port, device_query(Uid, Did), []),
    {ok, SenderWS} = ws_connect(Port, device_query(Sender, unique_did()), []),
    true = wait_online(Uid, true),
    MsgId = unique_msgid(),
    {ok, #{<<"type">> := <<"C2C_SERVER_ACK">>}, SenderWS1} =
        send_c2c_for_ack(SenderWS, Sender, Uid, MsgId, elib_dt:millisecond(), <<"ct-ack">>),
    Matches = fun
        (#{<<"type">> := <<"C2C">>, <<"id">> := Id}) -> Id =:= MsgId;
        (_) -> false
    end,
    {ok, _, WS0} = recv_json_matching(RecipientWS, Matches, 8000),
    Ack = <<"CLIENT_ACK,C2C,", MsgId/binary, ",", Did/binary>>,
    ok = ws_send_text(WS0, Ack),

    {ok, Reply, WS1} = recv_json_matching(
        WS0,
        fun(#{<<"type">> := <<"CLIENT_ACK_CONFIRM">>, <<"in_reply_to">> := Id}) ->
            Id =:= MsgId;
            (_) -> false
        end,
        5000
    ),
    #{<<"type">> := <<"CLIENT_ACK_CONFIRM">>, <<"in_reply_to">> := MsgId} = Reply,

    ws_close(WS1),
    ws_close(SenderWS1),
    cleanup_users([Uid, Sender]),
    {comment, "CLIENT_ACK 收到确认回执"}.

%% ===================================================================
%% 断线重连测试
%% ===================================================================

reconnection_after_disconnect_succeeds(Config) ->
    ct:log("测试断线后重连成功"),
    Port = proplists:get_value(ws_port, Config),
    Uid = create_test_user(Config),
    Did = unique_did(),
    Token = device_token(Uid, Did),

    {ok, WS1} = ws_connect(Port, [{<<"token">>, Token}, {<<"did">>, Did}], []),
    true = wait_online(Uid, true),
    ws_close(WS1),
    true = wait_online(Uid, false),

    %% 同 token 重连（token 有效期内可复用）
    {ok, WS2} = ws_connect(Port, [{<<"token">>, Token}, {<<"did">>, Did}], []),
    true = wait_online(Uid, true),

    ws_close(WS2),
    cleanup_user(Uid),
    {comment, "断线后重连成功"}.

reconnection_with_new_token_succeeds(Config) ->
    ct:log("测试使用新 token 重连成功"),
    Port = proplists:get_value(ws_port, Config),
    Uid = create_test_user(Config),

    {ok, WS1} = ws_connect(Port, device_query(Uid, unique_did()), []),
    true = wait_online(Uid, true),
    ws_close(WS1),
    true = wait_online(Uid, false),

    {ok, WS2} = ws_connect(Port, device_query(Uid, unique_did()), []),
    true = wait_online(Uid, true),

    ws_close(WS2),
    cleanup_user(Uid),
    {comment, "使用新 token 重连成功"}.

reconnection_delivers_one_offline_c2c(Config) ->
    Port = proplists:get_value(ws_port, Config),
    {Recipient, Sender} = create_two_friends(Config),
    Did = unique_did(),
    RecipientQuery = device_query(Recipient, Did),
    SenderQuery = device_query(Sender, unique_did()),
    {ok, WS0} = ws_connect(Port, RecipientQuery, []),
    {ok, SenderWS0} = ws_connect(Port, SenderQuery, []),
    true = wait_online(Recipient, true),
    ws_close(WS0),
    true = wait_online(Recipient, false),

    MsgId = unique_msgid(),
    Text = <<"offline C2C after disconnect">>,
    CreatedAt = elib_dt:now(millisecond),
    {ok, ServerAck, SenderWS} = send_c2c_for_ack(
        SenderWS0, Sender, Recipient, MsgId, CreatedAt, Text
    ),
    #{
        <<"type">> := <<"C2C_SERVER_ACK">>,
        <<"id">> := MsgId,
        <<"conv_seq">> := Seq,
        <<"server_ts">> := ServerTs
    } = ServerAck,
    #{
        <<"list">> := [#{<<"msg_id">> := MsgId, <<"conv_seq">> := Seq}],
        <<"total">> := 1,
        <<"has_more">> := false,
        <<"next_last_msg_at">> := Cursor
    } =
        await_offline_c2c(Recipient, Did, MsgId, Seq, 50),
    ?assert(is_integer(Seq) andalso Seq > 0),
    ?assertEqual(elib_dt:rfc3339_to(CreatedAt, millisecond), Cursor),

    %% 原生设备的 ACK 记在 Journal，按 msg_handler 使用的同一设备分页核验。
    {ok, #{<<"list">> := [#{<<"id">> := MsgId, <<"conv_seq">> := Seq}],
        <<"total">> := 1, <<"has_more">> := false}} = device_page(RecipientQuery),
    {ok, WS1} = ws_connect(Port, RecipientQuery, []),
    WS2 = verify_offline_c2c_ack(WS1, MsgId, Did, Seq, ServerTs, Text),
    {ok, #{<<"list">> := [], <<"total">> := 0, <<"has_more">> := false,
        <<"next_cursor">> := <<"wal:start">>}} = device_page(RecipientQuery),
    ct:log(
        "重连离线 C2C id=~p conv_seq=~p cursor=~p sender_ack=~p recipient_ack=~p",
        [MsgId, Seq, Cursor, <<"C2C_SERVER_ACK">>, <<"CLIENT_ACK_CONFIRM">>]
    ),
    ws_close(WS2),
    ws_close(SenderWS),
    cleanup_users([Recipient, Sender]).

send_c2c_for_ack(WS, Sender, Recipient, MsgId, CreatedAt, Text) ->
    Msg = #{
        <<"id">> => MsgId,
        <<"type">> => <<"C2C">>,
        <<"from">> => integer_to_binary(Sender),
        <<"to">> => integer_to_binary(Recipient),
        <<"msg_type">> => <<"text">>,
        <<"created_at">> => CreatedAt,
        <<"payload">> => #{<<"text">> => Text}
    },
    ok = ws_send_text(WS, jsone:encode(Msg, [native_utf8])),
    recv_json_matching(WS, reply_for(MsgId), 5000).

await_offline_c2c(Uid, Did, MsgId, Seq, Attempts) ->
    Snapshot = offline_c2c(Uid, Did, 0),
    case Attempts > 1 andalso offline_c2c_snapshot_pending(Snapshot, MsgId, Seq) of
        true ->
            timer:sleep(100),
            await_offline_c2c(Uid, Did, MsgId, Seq, Attempts - 1);
        false ->
            Snapshot
    end.

offline_c2c_snapshot_pending(
    #{<<"list">> := [], <<"total">> := 0, <<"has_more">> := false, <<"next_last_msg_at">> := 0},
    _MsgId,
    _Seq
) ->
    true;
%% 分页读取与计数为独立查询，等待两者一致。
offline_c2c_snapshot_pending(
    #{
        <<"list">> := [#{<<"msg_id">> := MsgId, <<"conv_seq">> := Seq}],
        <<"total">> := 0,
        <<"has_more">> := false
    },
    MsgId,
    Seq
) ->
    true;
offline_c2c_snapshot_pending(_Snapshot, _MsgId, _Seq) ->
    false.

offline_c2c(Uid, Did, Cursor) ->
    #{<<"c2c">> := C2C} = messaging_logic:offline(Uid, 10, Cursor, 0, 0, Did),
    C2C.

device_page(Query) ->
    Token = proplists:get_value(<<"token">>, Query),
    {ok, Identity} = auth_ds:native_journal_identity(<<"Bearer ", Token/binary>>),
    {ok, Auth} = msg_journal_ws_session:authorize_http(Identity),
    msg_journal_c2c_offline:page(Auth, <<"wal:start">>, 10).

reply_for(MsgId) ->
    fun(Frame) -> maps:get(<<"in_reply_to">>, Frame, undefined) =:= MsgId end.

verify_offline_c2c_ack(WS0, MsgId, Did, Seq, ServerTs, Text) ->
    Matches = fun
        (#{<<"type">> := <<"C2C">>, <<"id">> := Id}) -> Id =:= MsgId;
        (_) -> false
    end,
    [FirstDelivery, Retry | _] = elib_retry_config:intervals(<<"pull">>),
    {ok,
        #{
            <<"conv_seq">> := Seq,
            <<"server_ts">> := ServerTs,
            <<"payload">> := #{<<"text">> := Text}
        },
        WS1} =
        recv_json_matching(WS0, Matches, FirstDelivery + 5000),
    ok = ws_send_text(WS1, <<"CLIENT_ACK,C2C,", MsgId/binary, ",", Did/binary>>),
    Reply = reply_for(MsgId),
    {ok, Ack, WS2} = recv_json_matching(
        WS1, fun(Frame) -> Matches(Frame) orelse Reply(Frame) end, 5000
    ),
    #{
        <<"type">> := <<"CLIENT_ACK_CONFIRM">>,
        <<"id">> := MsgId,
        <<"in_reply_to">> := MsgId
    } = Ack,
    %% 观察到下一次重投窗口之后，同一 ID 不应再次出现在 wire 上。
    {error, timeout} = recv_json_matching(WS2, Matches, Retry + 1000),
    WS2.

%% ===================================================================
%% 并发连接测试
%% ===================================================================

multiple_connections_from_same_user(Config) ->
    ct:log("测试同一用户建立多个设备连接"),
    Port = proplists:get_value(ws_port, Config),
    Uid = create_test_user(Config),

    Did1 = unique_did(),
    Did3 = unique_did(),
    {ok, WS1} = ws_connect(Port, device_query(Uid, Did1), []),
    {ok, WS2} = ws_connect(Port, device_query(Uid, unique_did()), []),
    {ok, WS3} = ws_connect(Port, device_query(Uid, Did3), []),

    %% 三台设备同时在线
    3 = wait_online_count(Uid, 3),

    %% 跨设备登录通知（user_server cast_online 契约）：后登录设备上线时，
    %% 先登录的设备应收到 logged_another_device，且 payload.did 指向新设备。
    %% （历史 bug：白名单/黑名单方向写反，通知只发给了刚登录的设备自己）
    {ok, Notice, _WS1b} = recv_json_matching(
        WS1,
        fun(
            #{
                <<"type">> := <<"S2C">>,
                <<"action">> := <<"logged_another_device">>,
                <<"payload">> := #{<<"did">> := D}
            }
        ) ->
            D =:= Did3
        end,
        5000
    ),
    true = is_map(Notice),

    ws_close(WS1),
    ws_close(WS2),
    ws_close(WS3),
    0 = wait_online_count(Uid, 0),
    cleanup_user(Uid),
    {comment, "同一用户建立多个连接成功"}.

connection_limit_enforced(Config) ->
    ct:log("测试同设备握手限流被强制执行"),
    Port = proplists:get_value(ws_port, Config),
    Uid = create_test_user(Config),
    Did = unique_did(),
    Token = device_token(Uid, Did),

    %% throttle_ws：同 did 10/秒 + 22/分钟。25 次快速握手全部落在同一个
    %% 60s 窗口内（远短于 1s），per-minute 上限必然触发至少 3 次 429。
    Results = [
        ws_connect(Port, [{<<"token">>, Token}, {<<"did">>, Did}], [])
     || _ <- lists:seq(1, 25)
    ],
    {Upgraded, Rejected429} = lists:foldl(
        fun
            ({ok, WS}, {U, R}) ->
                {[WS | U], R};
            ({rejected, 429, _, _}, {U, R}) ->
                {U, R + 1};
            ({rejected, Other, _, _}, {U, R}) ->
                ct:log("意外的握手结果: ~p", [Other]),
                {U, R}
        end,
        {[], 0},
        Results
    ),

    ?assert(Rejected429 >= 1),
    ?assert(length(Upgraded) < 25),

    lists:foreach(fun ws_close/1, Upgraded),
    0 = wait_online_count(Uid, 0),
    cleanup_user(Uid),
    {comment, "握手限流被强制执行"}.

%% ===================================================================
%% 连接清理测试
%% ===================================================================

connection_cleanup_on_logout(Config) ->
    ct:log("测试登出时从在线注册表清理连接"),
    Port = proplists:get_value(ws_port, Config),
    Uid = create_test_user(Config),
    Did = unique_did(),
    Token = device_token(Uid, Did),

    {ok, WS0} = ws_connect(Port, [{<<"token">>, Token}, {<<"did">>, Did}], []),
    true = wait_online(Uid, true),

    %% 设备登出后，下一次心跳必须返回会话已撤销的关闭帧。
    {ok, <<"success">>} = auth_logic:logout(Uid, Did),
    true = wait_online(Uid, false),

    ok = ws_send_text(WS0, <<"ping">>),
    {ok, 8, <<4001:16, "session_revoked">>, WS1} = recv_logout_close(WS0),

    ws_close(WS1),
    cleanup_user(Uid),
    {comment, "登出后用户离线，心跳确认会话撤销"}.

abrupt_close_marks_user_offline(Config) ->
    ct:log("测试客户端异常断开后用户标记离线"),
    Port = proplists:get_value(ws_port, Config),
    Uid = create_test_user(Config),

    {ok, {ws, Sock, _}} = ws_connect(Port, device_query(Uid, unique_did()), []),
    true = wait_online(Uid, true),

    %% 不发 close 帧直接断 TCP：cowboy terminate → user_logic:offline
    ok = gen_tcp:close(Sock),
    true = wait_online(Uid, false),

    cleanup_user(Uid),
    {comment, "异常断开后用户被标记离线"}.

%% ===================================================================
%% 辅助函数：测试数据
%% ===================================================================

create_test_user(Config) ->
    Prefix = proplists:get_value(ws_mobile_prefix, Config),
    Mobile = unique_mobile(Prefix),
    Password = <<"Test@123456">>,

    cleanup_user_by_mobile(Mobile),
    {ok, User} = passport_logic:signup(Mobile, Password, <<".@example.com">>, #{}),
    %% signup 返回 JSON integer 形态的 TSID（已是 integer）
    ec_cnv:to_integer(maps:get(<<"uid">>, User)).

create_n_users(Config, N) ->
    lists:map(fun(_) -> create_test_user(Config) end, lists:seq(1, N)).

create_two_friends(Config) ->
    [Uid1, Uid2] = create_n_users(Config, 2),
    MsgId = unique_msgid(),
    Payload = #{<<"msg">> => <<"test">>},
    ok = friend_logic:add_friend(MsgId, Uid1, integer_to_binary(Uid2), Payload, elib_dt:now()),
    ConfirmData = #{
        <<"from">> => #{<<"remark">> => <<>>, <<"tag">> => <<>>},
        <<"to">> => #{<<"remark">> => <<>>, <<"tag">> => <<>>},
        <<"source">> => <<"search">>
    },
    {ok, _, _, _} = friend_logic:confirm_friend(
        MsgId, Uid2, integer_to_binary(Uid1), jsone:encode(ConfirmData)
    ),
    true = friend_ds:is_friend(Uid1, Uid2),
    {Uid1, Uid2}.

unique_mobile(Prefix) ->
    Suffix = erlang:phash2(
        {erlang:system_time(microsecond), erlang:unique_integer([monotonic, positive]), self()},
        1000000
    ),
    list_to_binary(io_lib:format("~s~6..0B", [Prefix, Suffix])).

unique_did() ->
    <<"wsflow_", (integer_to_binary(erlang:unique_integer([positive])))/binary>>.

unique_msgid() ->
    <<"wstest_", (integer_to_binary(erlang:unique_integer([positive])))/binary>>.

cleanup_user(Uid) ->
    user_repo:delete(Uid).

cleanup_users(Uids) ->
    lists:foreach(fun cleanup_user/1, Uids).

cleanup_user_by_mobile(Mobile) ->
    case user_repo:find_by_mobile(Mobile, <<"id">>) of
        #{<<"id">> := Id} when is_integer(Id) ->
            user_repo:delete(Id);
        _ ->
            ok
    end.

%% 按本轮手机号前缀清理（软删），不波及库内其他用户
cleanup_all_test_data(Config) ->
    case proplists:get_value(ws_mobile_prefix, Config) of
        undefined ->
            ok;
        Prefix ->
            Sql = <<"SELECT id FROM \"user\" WHERE mobile LIKE $1">>,
            case elib_pg:query(Sql, [<<Prefix/binary, "%">>]) of
                {ok, Rows} ->
                    lists:foreach(fun(#{<<"id">> := Id}) -> user_repo:delete(Id) end, Rows);
                _ ->
                    ok
            end
    end.

%% ===================================================================
%% 辅助函数：在线状态轮询
%% ===================================================================

wait_online(Uid, Expected) ->
    wait_online(Uid, Expected, 10).

wait_online(_Uid, _Expected, 0) ->
    false;
wait_online(Uid, Expected, N) ->
    case user_logic:is_online(Uid) of
        Expected ->
            true;
        _ ->
            timer:sleep(200),
            wait_online(Uid, Expected, N - 1)
    end.

wait_online_count(Uid, Expected) ->
    wait_online_count(Uid, Expected, 10).

wait_online_count(_Uid, _Expected, 0) ->
    %% 超时未达预期：返回当前实际计数供断言报错展示
    imboy_syn:count_user(_Uid);
wait_online_count(Uid, Expected, N) ->
    case imboy_syn:count_user(Uid) of
        Expected ->
            Expected;
        _ ->
            timer:sleep(200),
            wait_online_count(Uid, Expected, N - 1)
    end.

%% ===================================================================
%% 辅助函数：最小 RFC6455 客户端
%% ===================================================================

%% @doc 发起 WebSocket 握手。子协议固定 imboy-json（除非传 no_subprotocol）。
%% 成功返回 {ok, WS}（含帧缓冲），被 HTTP 层拒绝返回 {rejected, Status, Headers, Body}。
%% ===================================================================
%% R0/D0+D5：WS 准入（真实 handler 层；上限由 init_per_group 压到 1）
%% ===================================================================

%% 第一条连接升级成功后，第二条必须在升级前收到 HTTP 503 + Retry-After；
%% 正常断开释放名额后可再次准入。
admission_cap_full_rejects_with_503(Config) ->
    ct:log("测试 WS 准入满载 503 与断开释放"),
    Port = proplists:get_value(ws_port, Config),
    UidA = create_test_user(Config),
    UidB = create_test_user(Config),
    DidA = unique_did(),
    DidB = unique_did(),

    {ok, WSA} = ws_connect(
        Port, device_query(UidA, DidA), []
    ),
    true = wait_online(UidA, true),

    %% 满载：第二条连接升级前被 503 拒绝（D5 语义）
    {rejected, 503, Headers, Body} = ws_connect(
        Port, device_query(UidB, DidB), []
    ),
    <<"5">> = proplists:get_value(<<"retry-after">>, Headers),
    #{<<"code">> := 503, <<"msg">> := <<"ws_capacity_full">>} =
        jsone:decode(Body, [{object_format, map}]),

    %% 被拒连接未升级：不注册在线状态、不占名额
    false = user_logic:is_online(UidB),

    %% 正常断开 A → terminate 释放名额 → B 可重新准入
    ws_close(WSA),
    true = wait_online(UidA, false),
    {ok, WSB} = ws_connect(
        Port, device_query(UidB, DidB), []
    ),
    ws_close(WSB),
    cleanup_user(UidA),
    cleanup_user(UidB),
    {comment, "满载 503 + Retry-After；断开释放后可重新准入"}.

%% 鉴权失败的握手必须回滚已占用名额：401 之后同预算内立即可成功准入
%%（cap=1 下任何名额泄漏都会表现为本用例的第二步被 503 误拒）。
admission_slot_released_on_auth_failure(Config) ->
    ct:log("测试鉴权失败回滚准入名额"),
    Port = proplists:get_value(ws_port, Config),
    Uid = create_test_user(Config),

    {rejected, 401, _H401, _B401} = ws_connect(
        Port, [{<<"token">>, <<"invalid_token_r0_admission">>}, {<<"did">>, unique_did()}], []
    ),

    {ok, WS} = ws_connect(
        Port, device_query(Uid, unique_did()), []
    ),
    ws_close(WS),
    cleanup_user(Uid),
    {comment, "鉴权失败回滚准入名额"}.

ws_connect(Port, QsPairs, no_subprotocol) ->
    %% 直接不带子协议头构造握手（不可经 <<>> 分支委托——那里会补 imboy-json）
    ws_connect_raw(Port, QsPairs, <<>>);
ws_connect(Port, QsPairs, ExtraHeaders) when ExtraHeaders =:= <<>>; ExtraHeaders =:= [] ->
    ws_connect_raw(Port, QsPairs, <<"Sec-WebSocket-Protocol: imboy-json\r\n">>).

ws_connect_raw(Port, QsPairs, Extra) ->
    {ok, Sock} = gen_tcp:connect("127.0.0.1", Port, [binary, {active, false}, {packet, raw}], 5000),
    Key = base64:encode(crypto:strong_rand_bytes(16)),
    Qs = uri_string:compose_query(QsPairs),
    Request = iolist_to_binary([
        <<"GET /api/v1/ws?", Qs/binary, " HTTP/1.1\r\n">>,
        <<"Host: 127.0.0.1:", (integer_to_binary(Port))/binary, "\r\n">>,
        <<"Upgrade: websocket\r\n">>,
        <<"Connection: Upgrade\r\n">>,
        <<"Sec-WebSocket-Key: ", Key/binary, "\r\n">>,
        <<"Sec-WebSocket-Version: 13\r\n">>,
        Extra,
        <<"\r\n">>
    ]),
    ok = gen_tcp:send(Sock, Request),
    {ok, HeadBin, Rest} = recv_head(Sock, <<>>),
    [StatusLine | HdrLines] = binary:split(HeadBin, <<"\r\n">>, [global]),
    {ok, Status} = parse_status(StatusLine),
    Headers = [parse_header(L) || L <- HdrLines, L =/= <<>>],
    case Status of
        101 ->
            Expected = base64:encode(crypto:hash(sha, <<Key/binary, ?WS_GUID/binary>>)),
            case proplists:get_value(<<"sec-websocket-accept">>, Headers) of
                Expected ->
                    {ok, {ws, Sock, Rest}};
                Other ->
                    ok = gen_tcp:close(Sock),
                    {error, {bad_sec_websocket_accept, Other, Expected}}
            end;
        _ ->
            ContentLength = binary_to_integer(
                proplists:get_value(<<"content-length">>, Headers, <<"0">>)
            ),
            Body = recv_exact(Sock, Rest, ContentLength),
            ok = gen_tcp:close(Sock),
            {rejected, Status, Headers, Body}
    end.

ws_send_text(WS, Payload) ->
    ws_send_frame(WS, 16#1, Payload).

ws_send_binary(WS, Payload) ->
    ws_send_frame(WS, 16#2, Payload).

ws_close(WS) ->
    %% 尽力发送 close 帧后关闭 TCP；对端可能已先行关闭
    try ws_send_frame(WS, 16#8, <<>>) of
        ok -> ok
    catch
        _:_ -> ok
    end,
    {ws, Sock, _} = WS,
    gen_tcp:close(Sock).

ws_send_frame({ws, Sock, _}, Opcode, Payload) ->
    Len = byte_size(Payload),
    LenBits =
        if
            Len =< 125 -> <<1:1, Len:7>>;
            Len =< 65535 -> <<1:1, 126:7, Len:16>>;
            true -> <<1:1, 127:7, Len:64>>
        end,
    Mask = crypto:strong_rand_bytes(4),
    Masked = mask_payload(Payload, Mask),
    Frame = <<1:1, 0:3, Opcode:4, LenBits/binary, Mask/binary, Masked/binary>>,
    ok = gen_tcp:send(Sock, Frame).

mask_payload(Payload, Mask) ->
    mask_payload(Payload, Mask, 0, <<>>).

mask_payload(<<>>, _Mask, _I, Acc) ->
    Acc;
mask_payload(<<B:8, Rest/binary>>, <<M1:8, M2:8, M3:8, M4:8>> = Mask, I, Acc) ->
    M =
        case I rem 4 of
            0 -> M1;
            1 -> M2;
            2 -> M3;
            3 -> M4
        end,
    mask_payload(Rest, Mask, I + 1, <<Acc/binary, (B bxor M):8>>).

%% @doc 收一帧，跳过 ping/pong/close 帧直到 text 帧。
recv_text(WS, Timeout) ->
    case ws_recv_frame(WS, Timeout) of
        {ok, 16#1, Payload, WS2} ->
            {ok, Payload, WS2};
        {ok, _OtherOpcode, _Payload, WS2} ->
            recv_text(WS2, Timeout);
        {error, Reason} ->
            {error, Reason}
    end.

try_recv_text(WS, Timeout) ->
    case recv_text(WS, Timeout) of
        {ok, _Payload, _WS2} = Ok -> Ok;
        {error, Reason} -> {error, Reason}
    end.

recv_json_text(WS, Timeout) ->
    case recv_text(WS, Timeout) of
        {ok, Payload, WS2} ->
            {ok, jsone:decode(Payload, [{object_format, map}]), WS2};
        {error, Reason} ->
            {error, Reason}
    end.

%% @doc 跳过无关帧（在线通知、离线补偿投递等噪声）直到 Pred(JSON) 为 true。
recv_json_matching(WS, Pred, Timeout) ->
    recv_json_matching(WS, Pred, Timeout, erlang:monotonic_time(millisecond) + Timeout).

recv_json_matching(WS, Pred, Timeout, Deadline) ->
    case recv_json_text(WS, Timeout) of
        {ok, Frame, WS2} ->
            case Pred(Frame) of
                true ->
                    {ok, Frame, WS2};
                false ->
                    case Deadline - erlang:monotonic_time(millisecond) of
                        Remaining when Remaining > 0 ->
                            recv_json_matching(WS2, Pred, Remaining, Deadline);
                        _ ->
                            {error, timeout}
                    end
            end;
        {error, Reason} ->
            {error, Reason}
    end.

recv_logout_close(WS) ->
    case ws_recv_frame(WS, 3000) of
        {ok, 1, Text, Next} when Text =/= <<"pong">> -> recv_logout_close(Next);
        Frame -> Frame
    end.

ws_recv_frame({ws, Sock, Buf}, Timeout) ->
    case decode_frame(Buf) of
        {ok, Opcode, Payload, Rest} ->
            {ok, Opcode, Payload, {ws, Sock, Rest}};
        need_more ->
            case gen_tcp:recv(Sock, 0, Timeout) of
                {ok, Data} ->
                    ws_recv_frame({ws, Sock, <<Buf/binary, Data/binary>>}, Timeout);
                {error, Reason} ->
                    {error, Reason}
            end
    end.

%% 服务端 → 客户端帧不带掩码（RFC6455 §5.1）
decode_frame(<<1:1, 0:3, Opcode:4, 0:1, Len:7, Rest/binary>>) when
    Len < 126, byte_size(Rest) >= Len
->
    <<Payload:Len/binary, Buf2/binary>> = Rest,
    {ok, Opcode, Payload, Buf2};
decode_frame(<<1:1, 0:3, Opcode:4, 0:1, 126:7, Len:16, Rest/binary>>) when
    byte_size(Rest) >= Len
->
    <<Payload:Len/binary, Buf2/binary>> = Rest,
    {ok, Opcode, Payload, Buf2};
decode_frame(<<1:1, 0:3, Opcode:4, 0:1, 127:7, Len:64, Rest/binary>>) when
    byte_size(Rest) >= Len
->
    <<Payload:Len/binary, Buf2/binary>> = Rest,
    {ok, Opcode, Payload, Buf2};
decode_frame(_Buf) ->
    need_more.

%% @doc 读取响应头（直到 \r\n\r\n），返回 {ok, Head, 剩余字节缓冲}
recv_head(Sock, Buf) ->
    case binary:split(Buf, <<"\r\n\r\n">>) of
        [Head, Rest] ->
            {ok, Head, Rest};
        _ ->
            {ok, Data} = gen_tcp:recv(Sock, 0, 5000),
            recv_head(Sock, <<Buf/binary, Data/binary>>)
    end.

recv_exact(_Sock, Buf, N) when byte_size(Buf) >= N ->
    <<Body:N/binary, _/binary>> = Buf,
    Body;
recv_exact(Sock, Buf, N) ->
    {ok, Data} = gen_tcp:recv(Sock, 0, 5000),
    recv_exact(Sock, <<Buf/binary, Data/binary>>, N).

parse_status(<<"HTTP/1.1 ", StatusBin:3/binary, _/binary>>) ->
    {ok, binary_to_integer(StatusBin)};
parse_status(<<"HTTP/1.0 ", StatusBin:3/binary, _/binary>>) ->
    {ok, binary_to_integer(StatusBin)}.

parse_header(Line) ->
    [K, V] = binary:split(Line, <<":">>),
    {lower_ascii(K), trim_leading(V)}.

lower_ascii(Bin) ->
    <<
        <<
            (if
                C >= $A, C =< $Z -> C + 32;
                true -> C
            end)
        >>
     || <<C:8>> <= Bin
    >>.

trim_leading(<<" ", Rest/binary>>) ->
    trim_leading(Rest);
trim_leading(Bin) ->
    Bin.

device_query(Uid, Did) ->
    [{<<"token">>, device_token(Uid, Did)}, {<<"did">>, Did}].

device_token(Uid, Did) ->
    {ok, _} = user_device_ds:save(elib_dt:now(), Uid, Did, #{
        <<"cos">> => <<"android">>, <<"dvsn">> => <<"ct">>, <<"dname">> => <<"ct">>
    }),
    {ok, Epoch} = auth_session_ds:current_epoch(Uid),
    #{<<"token">> := Token} = token_ds:issue_device_session(Uid, Did, Epoch),
    Token.
