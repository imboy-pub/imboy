-module(websocket_ds).
-dialyzer({nowarn_function, [auth/4]}).

%%%
% websocket_ds 是 websocket domain service 缩写
%%%
-export([check_subprotocols/2]).
-export([select_subprotocol/1]).
-export([auth/4]).
-export([idle_timeout/1]).
%% Task 10 / LT-04：websocket_handler 心跳点跨模块消费
-export([session_still_valid/1, heartbeat_status/1]).

-include("log.hrl").

%% ===================================================================
%% API
%% ===================================================================

%% @doc 检查WebSocket子协议
%%
%% 验证和选择WebSocket连接支持的子协议
%%
%% @param Subprotocols 子协议列表
%% @param Req0 Cowboy请求对象
%% @returns {ok, any()} | {cowboy_websocket, any()} 处理结果
-spec check_subprotocols(undefined | [binary()], cowboy_req:req()) ->
    {ok, cowboy_req:req()}
    | {cowboy_websocket, cowboy_req:req(), map(), map()}.
check_subprotocols(undefined, Req0) ->
    % HTTP 400 - 请求无效
    Req = cowboy_req:reply(400, Req0),
    {ok, Req};
check_subprotocols([], Req0) ->
    % HTTP 406 - 无法接受
    Req = cowboy_req:reply(406, Req0),
    {ok, Req};
check_subprotocols([_ | _] = SubPt, Req0) ->
    case select_subprotocol(SubPt) of
        undefined ->
            Req = cowboy_req:reply(406, Req0),
            {ok, Req};
        Selected ->
            Req = cowboy_req:set_resp_header(<<"sec-websocket-protocol">>, Selected, Req0),
            {cowboy_websocket, Req, #{}, #{}}
    end.

%% @doc 从客户端支持的子协议列表中选择最佳协议
%% 优先级：imboy.v2 > imboy-protobuf > imboy-json > text
-spec select_subprotocol([binary()] | undefined) -> binary() | undefined.
select_subprotocol(Subprotocols) when is_list(Subprotocols), length(Subprotocols) > 0 ->
    Preferred = [<<"imboy.v2">>, <<"imboy-protobuf">>, <<"imboy-json">>, <<"text">>],
    select_first_match(Preferred, Subprotocols);
select_subprotocol(_) ->
    undefined.

%% @private
-spec select_first_match([binary()], [binary()]) -> binary() | undefined.
select_first_match([], _) ->
    undefined;
select_first_match([P | Rest], Subprotocols) ->
    case lists:member(P, Subprotocols) of
        true -> P;
        false -> select_first_match(Rest, Subprotocols)
    end.

%% @doc WebSocket认证处理
%%
%% 验证WebSocket连接的token，处理认证结果和错误情况
%%
%% @param Token 认证token
%% @param Req Cowboy请求对象
%% @param State 请求状态
%% @param Opt 额外选项
%% @returns any() 认证结果
-spec auth(binary() | undefined, cowboy_req:req(), map(), map()) ->
    {ok, cowboy_req:req(), map()} | {cowboy_websocket, cowboy_req:req(), map(), map()}.
auth(_, Req, #{surface := web_human, journal_restricted := true} = State, Opt) ->
    case msg_journal_ws_session:attach(State) of
        {ok, Verified} -> auth_after(maps:get(current_uid, Verified), Req, Verified, Opt);
        {error, unavailable} -> {ok, cowboy_req:reply(503, Req), State}
    end;
auth(_, Req, #{surface := web_human} = State, Opt) ->
    case session_still_valid(State) of
        true ->
            auth_after(
                maps:get(current_uid, State),
                Req,
                State#{
                    did => maps:get(current_did, State), dtype => <<"web">>, token_type => <<"tk">>
                },
                Opt
            );
        false ->
            {ok, cowboy_req:reply(401, Req), State#{error => 401, msg => <<"web_session_invalid">>}}
    end;
auth(Token, Req, State, Opt) when is_binary(Token) ->
    % ?DEBUG_LOG(["token", Token, token_ds:decrypt_token(Token)]),
    case token_ds:decrypt_token(Token) of
        % Token 有效且未过期（token_ds 已检查过期）
        {ok, Uid, ExpireDAt, <<"tk">>, Did, Ep} ->
            % 将过期时间传递给后续处理，便于提前刷新 Token；
            % Task 10 / LT-04：ep 透传给 auth_device 做 epoch 校验与 State 注入
            State1 = State#{
                token_expire_at => ExpireDAt,
                token_type => <<"tk">>,
                session_epoch => Ep
            },
            Bound = lease_identity(Token, Uid, Did, Ep, ExpireDAt, State1),
            auth_device(Uid, Did, Req, Bound, Opt);
        %% refresh token（356 天有效期）不是 WS 门票：只接受 <<"tk">>，
        %% 与 HTTP 侧 auth_ds:verify_token/1 的既有行为对齐。
        {ok, _Uid, _ExpireDAt, _OtherType, _Did, _Ep} ->
            ok = ?WARN_LOG([ws_refresh_token_rejected]),
            Req2 = cowboy_req:reply(
                401,
                #{
                    <<"content-type">> => <<"application/json">>,
                    <<"x-token-error">> => <<"refresh_not_allowed">>
                },
                <<"{\"code\":901,\"msg\":\"token_refresh_not_allowed\"}">>,
                Req
            ),
            {ok, Req2, State#{error => 901, msg => <<"token_refresh_not_allowed">>}};
        {error, 705, _, _Map} ->
            %% 【安全修复】过期 Token 应该拒绝连接，要求客户端重新登录
            %% 原本用 4401 是非法 HTTP 状态码，cowboy 会静默关闭不发 response；
            %% 改为 401 Unauthorized + 业务码头 X-Token-Error 让客户端区分语义。
            ok = ?WARN_LOG([token_expired_rejected]),
            Req2 = cowboy_req:reply(
                401,
                #{
                    <<"content-type">> => <<"application/json">>,
                    <<"x-token-error">> => <<"expired">>
                },
                <<"{\"code\":705,\"msg\":\"token_expired\"}">>,
                Req
            ),
            {ok, Req2, State#{error => 705, msg => <<"token_expired">>}};
        %% 【修复】所有 decrypt 失败都必须显式 reply，否则 cowboy_handler
        %% 默认合成 204 No Content，诊断极不友好。
        %% 706（签名无效/解码崩溃）→ 401 Unauthorized
        {error, 706, _Msg, _Map} ->
            ok = ?WARN_LOG([token_invalid_rejected]),
            Req2 = cowboy_req:reply(
                401,
                #{
                    <<"content-type">> => <<"application/json">>,
                    <<"x-token-error">> => <<"invalid">>
                },
                <<"{\"code\":706,\"msg\":\"token_invalid\"}">>,
                Req
            ),
            {ok, Req2, State#{error => 706, msg => <<"token_invalid">>}};
        %% 其他未识别错误码也必须 reply，避免 204 回归
        {error, Code, Msg, _Map} ->
            ok = ?WARN_LOG([token_rejected, Code, Msg]),
            Req2 = cowboy_req:reply(
                401,
                #{
                    <<"content-type">> => <<"application/json">>,
                    <<"x-token-error">> => <<"rejected">>
                },
                <<"{\"code\":0,\"msg\":\"token_rejected\"}">>,
                Req
            ),
            {ok, Req2, State#{error => Code, msg => elib_cnv:safe_to_binary(Msg)}}
    end;
auth(_Auth, Req0, State0, _Opt) ->
    % HTTP 412 - 先决条件失败 缺少token参数
    Req1 = cowboy_req:reply(412, Req0),
    {ok, Req1, State0}.

%% ===================================================================
%% Internal Function Definitions
%% ===================================================================

%% The ordinary native parser intentionally normalizes older tokens (including
%% a missing sub). Only explicitly device-bound human access credentials enter
%% the separately enabled lease path; do not promote those legacy defaults.
lease_identity(Token, Uid, Did, Ep, Exp, State) when
    is_binary(Did), byte_size(Did) > 0, is_integer(Ep), Ep > 0
->
    case application:get_env(imboy, journal_lease_tenant) of
        {ok, {dedicated, T}} when is_binary(T), byte_size(T) > 0, byte_size(T) =< 128 ->
            Key = config_ds:env(jwt_key, <<>>),
            case imboy_jwt:verify(Token, Key) of
                {ok, #{
                    <<"sub">> := <<"tk">>,
                    <<"uid">> := Uid,
                    <<"did">> := Did,
                    <<"ep">> := Ep,
                    <<"exp">> := Exp
                }} when byte_size(Key) >= 32 ->
                    State#{
                        auth_did => Did,
                        journal_session_id => binary:encode_hex(crypto:hash(sha256, Token))
                    };
                _ ->
                    State
            end;
        _ ->
            State
    end;
lease_identity(_, _, _, _, _, State) ->
    State.

%% @doc 设备维度校验：token 的 did 权威 + 设备吊销检查
%%
%% did 以 token 为准：header/query 的 did 是"客户端自称"，可任意伪造，
%% 只有 token 未绑定 did（legacy 签发）时才回退到 websocket_handler 解析出的值。
%% did 不可伪造是设备吊销能生效的前提。
%%
%% did 为空的 legacy token 直接放行（无设备身份可比对，强制失效会造成全端登出）。
-spec auth_device(non_neg_integer(), binary(), cowboy_req:req(), map(), map()) ->
    {ok, cowboy_req:req(), map()}
    | {cowboy_websocket, cowboy_req:req(), map(), map()}.
auth_device(Uid, <<>>, Req, State, Opt) ->
    auth_after(Uid, Req, State, Opt);
auth_device(Uid, Did, Req, State, Opt) when is_binary(Did) ->
    Bound = State#{current_uid => Uid, did => Did},
    case native_handshake_status(Uid, Did, State) of
        active ->
            auth_after(Uid, Req, Bound, Opt);
        {revoked, Reason} ->
            device_auth_revoked(Uid, Did, Reason, Req, State);
        unavailable ->
            case msg_journal_ws_session:reconnect(Bound) of
                {ok, Restricted} ->
                    auth_after(Uid, Req, Restricted, Opt);
                {error, unavailable} ->
                    {ok, cowboy_req:reply(503, Req), State#{error => 503}}
            end
    end.

native_handshake_status(Uid, Did, #{journal_session_id := _, session_epoch := Epoch}) ->
    %% Leave time for the Ra proof before the client's WebSocket upgrade deadline.
    Deadline = erlang:monotonic_time(millisecond) + 1000,
    msg_journal_lease_repo:native_handshake_status(Uid, Did, Epoch, Deadline);
native_handshake_status(Uid, Did, State) ->
    Epoch = maps:get(session_epoch, State, undefined),
    case user_device_ds:native_status(Uid, Did) of
        active ->
            case auth_session_ds:epoch_status(Uid, Epoch) of
                revoked -> {revoked, <<"session_revoked">>};
                Status -> Status
            end;
        revoked ->
            {revoked, <<"device_revoked">>};
        unavailable ->
            unavailable
    end.

device_auth_revoked(Uid, Did, Reason, Req, State) ->
    ok = ?WARN_LOG([ws_device_or_session_revoked, Uid, Did, Reason]),
    Req1 = cowboy_req:reply(
        401,
        #{<<"content-type">> => <<"application/json">>, <<"x-token-error">> => Reason},
        jsone:encode(#{<<"code">> => 401, <<"msg">> => Reason}),
        Req
    ),
    {ok, Req1, State#{error => 401, msg => Reason}}.

%% @doc WebSocket认证后的处理
%%
%% 认证成功后设置WebSocket连接的超时时间和用户信息
%%
%% @param Uid 用户ID
%% @param Req Cowboy请求对象
%% @param State 请求状态
%% @param Opt 额外选项
%% @returns {ok, any(), map()} | {cowboy_websocket, any(), map(), map()} WebSocket连接设置
-spec auth_after(non_neg_integer(), cowboy_req:req(), map(), map()) ->
    {ok, cowboy_req:req(), map()}
    | {cowboy_websocket, cowboy_req:req(), map(), map()}.
% auth_after(true, _Uid, Req0, State0, _Opt) ->
%     % elib_log:warning("DeviceID ~p is online", [State0]),
%     % 429 Too Many Requests
%     Req = cowboy_req:reply(429, Req0),
%     {ok, Req, State0};
auth_after(Uid, Req, State, Opt) ->
    Timeout = idle_timeout(Uid),
    {cowboy_websocket, Req, State#{current_uid => Uid}, Opt#{idle_timeout := Timeout}}.

%% @doc 既有 WS 连接的会话重校验（Task 10 / LT-04）。
%%
%% 在心跳点调用：did 绑定会话重新比对该 token 的设备与 epoch 现势，
%% 改密/禁用/全端登出后于下一个心跳失效（冻结时限 = 心跳间隔 + epoch 缓存
%% 60s 上界）；legacy 会话（无 token did / 无 ep）豁免，与握手侧同口径。
%% 该函数只读不踢；关闭由调用方执行。
-spec session_still_valid(map()) -> boolean().
session_still_valid(State) ->
    heartbeat_status(State) =:= active.

-spec heartbeat_status(term()) -> active | revoked | unavailable.
heartbeat_status(#{
    surface := web_human,
    jwt_purpose := web_human,
    web_auth := ws,
    current_uid := Uid,
    current_did := Did,
    session_epoch := Epoch,
    token_expire_at := Exp,
    device_session_id := Row,
    journal_session_lease := _
}) when is_integer(Exp) ->
    case Exp > erlang:system_time(second) of
        false ->
            revoked;
        true ->
            Deadline = erlang:monotonic_time(millisecond) + 1000,
            case msg_journal_lease_repo:read_web_session(Uid, Did, Epoch, Row, Deadline) of
                {ok, _} -> active;
                {error, denied} -> revoked;
                {error, unavailable} -> unavailable
            end
    end;
heartbeat_status(#{surface := web_human} = State) ->
    case web_session_still_valid(State) of
        true -> active;
        false -> revoked
    end;
heartbeat_status(State) when is_map(State) ->
    Did = maps:get(auth_did, State, maps:get(did, State, <<>>)),
    Ep = maps:get(session_epoch, State, undefined),
    case Did =:= <<>> orelse Ep =:= undefined of
        true ->
            active;
        false ->
            Uid = maps:get(current_uid, State, 0),
            case user_device_ds:native_status(Uid, Did) of
                active -> auth_session_ds:epoch_status(Uid, Ep);
                Status -> Status
            end
    end;
heartbeat_status(_) ->
    active.

web_session_still_valid(#{
    jwt_purpose := web_human,
    web_auth := ws,
    current_uid := Uid,
    current_did := Did,
    session_epoch := Ep,
    token_expire_at := Exp,
    device_session_id := DeviceRowId
}) when
    is_integer(Uid),
    Uid > 0,
    is_binary(Did),
    byte_size(Did) > 0,
    is_integer(Ep),
    Ep >= 1,
    is_integer(Exp)
->
    try
        Exp > erlang:system_time(second) andalso
            auth_ds:web_session_valid(Uid, Did, Ep, DeviceRowId) =:= true
    catch
        _:_ -> false
    end;
web_session_still_valid(_) ->
    false.

%% @doc 设置用户WebSocket超时时间
%%
%% 根据用户设置WebSocket连接的空闲超时时间
%%
%% @param Uid 用户ID
%% @returns integer() 超时时间（毫秒）
% 设置用户websocket超时时间，默认60秒
% Cowboy关闭连接空闲180秒（客户端心跳60秒，3倍余量） 默认值为 60000
% GAP-07: 从 config_ds 读取可配置超时，支持管理员通过 /adm/config 热更新
-spec idle_timeout(integer()) -> integer().
idle_timeout(_Uid) ->
    config_ds:env(ws_idle_timeout_ms, 180000).
