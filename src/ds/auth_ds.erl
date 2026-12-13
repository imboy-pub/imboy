-module(auth_ds).

%%%
% auth 领域服务模块
% auth domain service 缩写
%%%

-include("error_code.hrl").

-export([current_uid/1]).
-export([current_did/1]).

%% 认证相关导出函数
-export([verify_sign/2]).
-export([do_verify_sign/4]).
-export([verify_token/1, verify_seat_token/1]).
-export([verify_web_token/1, verify_web_refresh_token/1, web_session_valid/4]).
-export([parse_authorization_header/1, native_journal_identity/1]).
-export([remove_last_forward_slash/1]).
-export([strip_version_prefix/2]).
-export([condition/5]).

-include_lib("eunit/include/eunit.hrl").

-include("log.hrl").

-include_lib("kernel/include/logger.hrl").

-include("common.hrl").

%% ===================================================================
%% API
%% ===================================================================

%% @doc 获取资源服务访问token
%% 生成用于访问资源服务的认证令牌。
%% ===================================================================
%% Internal Function Definitions
%% ===================================================================

%% ===================================================================
%% 认证相关函数
%% ===================================================================

%% @doc 验证请求签名
%% 验证客户端请求的签名是否有效
%%
%% @param Req Cowboy请求对象
%% @param Env 环境变量映射
%% @return {ok, Req, Env} | {stop, Req}
-spec verify_sign(cowboy_req:req(), map()) ->
    {ok, cowboy_req:req(), map()} | {stop, cowboy_req:req()}.
verify_sign(Req, Env) ->
    % app version 1.0.0
    Vsn = cowboy_req:header(<<"vsn">>, Req, <<"0.1.1">>),
    Pkg = cowboy_req:header(<<"pkg">>, Req, <<"pub.imboy.apk">>),
    Did = cowboy_req:header(<<"did">>, Req, <<>>),
    ClientOS = cowboy_req:header(<<"cos">>, Req, <<>>),
    Sign = cowboy_req:header(<<"sign">>, Req),
    Method = cowboy_req:header(<<"method">>, Req),

    PlainText = iolist_to_binary([Did, "|", Vsn, "|", ClientOS, "|", Pkg]),
    SignKeyVsn = cowboy_req:header(<<"sk">>, Req, Vsn),
    Key = request_sign_key(ClientOS, SignKeyVsn, Pkg, maps:get(handler_opts, Env, #{})),

    case do_verify_sign(Sign, PlainText, Key, Method) of
        true ->
            {ok, Req, Env};
        false ->
            Req1 = elib_response:error(Req, <<"签名验证失败，请更新客户端"/utf8>>, ?ERR_SIGNATURE_INVALID),
            {stop, Req1}
    end.

request_sign_key(OS, Version, Package, #{jwt_purpose := rtc_native}) ->
    case application:get_env(imboy, journal_rtc_http_signing_keys, #{}) of
        Keys when is_map(Keys) ->
            case maps:get({Package, OS, Version}, Keys, undefined) of
                Key when is_binary(Key), byte_size(Key) >= 32 -> Key;
                _ -> undefined
            end;
        _ ->
            undefined
    end;
request_sign_key(OS, Version, Package, _) ->
    %% Operator-pinned native signing material is available during PG outages.
    %% Other package/version tuples retain the existing application key lookup.
    case application:get_env(imboy, journal_native_http_signing_keys, #{}) of
        Keys when is_map(Keys) ->
            case maps:get({Package, OS, Version}, Keys, undefined) of
                Key when is_binary(Key), byte_size(Key) >= 32 -> Key;
                undefined -> app_version_ds:sign_key(OS, Version, Package);
                _ -> undefined
            end;
        _ ->
            undefined
    end.

%% @doc 执行签名验证的底层实现
-spec do_verify_sign(binary() | undefined, binary(), binary() | undefined, binary() | undefined) ->
    boolean().
do_verify_sign(undefined, _, _, _Method) ->
    false;
do_verify_sign(_Sign, _, undefined, _Method) ->
    false;
do_verify_sign(Sign, PlainText, Key, <<"sha256">>) ->
    % 常数时间比较，防止逐字节比对泄露时序信息（HMAC 签名校验覆盖几乎所有API请求）
    constant_time_equals(elib_hasher:hmac_sha256(PlainText, Key), Sign);
do_verify_sign(Sign, PlainText, Key, <<"sha512">>) ->
    constant_time_equals(elib_hasher:hmac_sha512(PlainText, Key), Sign);
do_verify_sign(_, _, _, _) ->
    false.

%% crypto:hash_equals/2 对长度不等的入参抛 badarg，且本验证发生在 JWT 门之前，
%% 未捕获的异常会把畸形 sign 变成匿名可触发的 HTTP 500（DEVICE_SIGN_v1 §6 实测）。
%% 长度不等先收敛为 false（⇒ 干净的 902 应答），等长才进常时比较。
constant_time_equals(Expected, Sign) when byte_size(Expected) =:= byte_size(Sign) ->
    crypto:hash_equals(Expected, Sign);
constant_time_equals(_, _) ->
    false.

%% @doc 验证 Token
%% 验证并解析 Authorization 头中的 Token
%%
%% @param Authorization Authorization 头的值
%% @return {ok, UserId} | {error, Code, Msg}
-spec verify_token(binary()) ->
    {ok, integer(), binary()} | {error, integer(), binary()}.
verify_token(Authorization) ->
    case token_ds:decrypt_token(parse_authorization_header(Authorization)) of
        %% 仅个人域保留存量无设备绑定 token 的兼容行为。
        {ok, Id, _ExpireDAt, <<"tk">>, <<>>, _Ep} when is_integer(Id) ->
            {ok, Id, <<>>};
        {ok, Id, _ExpireDAt, <<"tk">>, Did, Ep} when is_integer(Id) ->
            verify_bound_token(Id, Did, Ep);
        {ok, _Id, _ExpireDAt, <<"rtk">>, _Did, _Ep} ->
            {error, ?ERR_TOKEN_REFRESH_NOT_ALLOWED, <<"TOKEN REFRESH NOT ALLOWED"/utf8>>};
        {ok, _Id, _ExpireDAt, _Sub, _Did, _Ep} ->
            {error, ?ERR_TOKEN_INVALID, <<"TOKEN PURPOSE NOT ALLOWED">>};
        {error, Code, Msg, _Map} ->
            {error, Code, Msg}
    end.

%% @doc 坐席凭证仅接受 seat_tk，且必须绑定有效设备与会话 epoch。
-spec verify_seat_token(binary()) ->
    {ok, integer(), binary()} | {error, integer(), binary()}.
verify_seat_token(Authorization) ->
    case token_ds:decrypt_seat_token(parse_authorization_header(Authorization)) of
        {ok, Uid, _ExpiresAt, <<"seat_tk">>, Did, Ep, DeviceRowId} ->
            case web_session_valid(Uid, Did, Ep, DeviceRowId) of
                true -> {ok, Uid, Did};
                false -> {error, ?ERR_TOKEN_INVALID, <<"SEAT WEB SESSION INVALID">>}
            end;
        {ok, Uid, _ExpiresAt, <<"seat_tk">>, Did, Ep} when
            is_integer(Uid), Uid > 0, Did =/= <<>>, is_integer(Ep), Ep >= 1
        ->
            verify_bound_token(Uid, Did, Ep);
        {ok, _Uid, _ExpiresAt, _Sub, _Did, _Ep} ->
            {error, ?ERR_TOKEN_INVALID, <<"TOKEN PURPOSE NOT ALLOWED">>};
        {error, Code, Msg, _} ->
            {error, Code, Msg}
    end.

%% @doc Web 仅接收已绑定服务端 Web 设备的 Human tk/rtk，不使用 legacy 豁免。
-spec verify_web_token(binary()) ->
    {ok, pos_integer(), binary(), pos_integer(), integer(), pos_integer()}
    | {error, integer(), binary()}.
verify_web_token(Authorization) ->
    verify_web_token(Authorization, <<"tk">>).

-spec verify_web_refresh_token(binary()) ->
    {ok, pos_integer(), binary(), pos_integer(), integer(), pos_integer()}
    | {error, integer(), binary()}.
verify_web_refresh_token(Authorization) ->
    verify_web_token(Authorization, <<"rtk">>).

verify_web_token(Authorization, Purpose) ->
    verify_web_token(Authorization, Purpose, false).

verify_web_token(Authorization, Purpose, AllowReconnect) ->
    try token_ds:decrypt_web_token(parse_authorization_header(Authorization), Purpose) of
        {ok, Uid, ExpiresAt, Purpose, Did, Ep, DeviceRowId} when
            is_integer(Uid),
            Uid > 0,
            is_binary(Did),
            byte_size(Did) > 0,
            is_integer(Ep),
            Ep >= 1,
            is_integer(ExpiresAt),
            is_integer(DeviceRowId),
            DeviceRowId > 0
        ->
            case web_session_status(Uid, Did, Ep, DeviceRowId) of
                active ->
                    {ok, Uid, Did, Ep, ExpiresAt, DeviceRowId};
                unavailable when AllowReconnect ->
                    {web_reconnect, Uid, Did, Ep, ExpiresAt, DeviceRowId};
                unavailable ->
                    authority_unavailable();
                revoked ->
                    {error, ?ERR_TOKEN_INVALID, <<"WEB SESSION INVALID">>}
            end;
        {error, Code, Msg, _} ->
            {error, Code, Msg};
        _ ->
            {error, ?ERR_TOKEN_INVALID, <<"TOKEN PURPOSE OR BINDING INVALID">>}
    catch
        _:_ -> {error, ?ERR_TOKEN_INVALID, <<"WEB SESSION INVALID">>}
    end.

web_session_status(Uid, Did, Ep, Row) ->
    case application:get_env(imboy, journal_lease_tenant) of
        {ok, {dedicated, Tenant}} when is_binary(Tenant), Tenant =/= <<>> ->
            case unicode:characters_to_list(Did) of
                Chars when is_list(Chars), length(Chars) =< 128 ->
                    Deadline = erlang:monotonic_time(millisecond) + 1000,
                    case msg_journal_lease_repo:read_web_session(Uid, Did, Ep, Row, Deadline) of
                        {ok, _} -> active;
                        {error, denied} -> revoked;
                        {error, unavailable} -> unavailable
                    end;
                _ ->
                    revoked
            end;
        _ ->
            case web_session_valid(Uid, Did, Ep, Row) of
                true -> active;
                false -> revoked
            end
    end.

%% @doc status=2 为申请注销中，沿现有 Human 签发语义允许；未知态全部拒绝。
-spec web_session_valid(integer(), binary(), term(), term()) -> boolean().
web_session_valid(Uid, Did, Ep, DeviceRowId) when
    is_integer(Uid),
    Uid > 0,
    is_binary(Did),
    byte_size(Did) > 0,
    is_integer(Ep),
    Ep >= 1,
    is_integer(DeviceRowId),
    DeviceRowId > 0
->
    try
        true = length(unicode:characters_to_list(Did)) =< 128,
        User = user_ds:find_by_id(Uid, <<"status,account_type">>),
        Status = maps:get(<<"status">>, User, undefined),
        maps:get(<<"account_type">>, User, undefined) =:= 0 andalso
            (Status =:= 1 orelse Status =:= 2) andalso
            user_device_ds:is_active_web(Uid, Did, DeviceRowId) andalso
            auth_session_ds:current_epoch(Uid) =:= {ok, Ep}
    catch
        _:_ -> false
    end;
web_session_valid(_, _, _, _) ->
    false.

verify_bound_token(Id, Did, Ep) ->
    case user_device_ds:native_status(Id, Did) of
        active ->
            case auth_session_ds:epoch_status(Id, Ep) of
                revoked -> {error, ?ERR_TOKEN_INVALID, <<"会话已吊销，请重新登录"/utf8>>};
                active -> {ok, Id, Did};
                unavailable -> authority_unavailable()
            end;
        revoked ->
            {error, ?ERR_TOKEN_INVALID, <<"设备已被移除，请重新登录"/utf8>>};
        unavailable ->
            authority_unavailable()
    end.

authority_unavailable() ->
    {error, ?ERR_SERVICE_UNAVAILABLE, <<"service_unavailable">>}.

%% @doc 解析 Authorization 头
%% 支持 Bearer 开头的 token，自动截断前缀
%% auth_ds:parse_authorization_header(Auth).
%% @param Authorization Authorization 头的值
%% @return Token 二进制字符串
-spec parse_authorization_header(binary()) -> binary().
parse_authorization_header(Authorization) when is_binary(Authorization) ->
    case Authorization of
        <<"Bearer ", Rest/binary>> ->
            Rest;
        _ ->
            Authorization
    end;
parse_authorization_header(_) ->
    <<>>.

%% @doc 移除路径末尾的正斜杠
%% 删除最后一个正斜杠
%%
%% @param Path 路径
%% @return 处理后的路径
%% @example auth_ds:remove_last_forward_slash(<<"/abc/">>). => <<"/abc">>
-spec remove_last_forward_slash(binary()) -> binary().
remove_last_forward_slash(<<"">>) ->
    <<"/">>;
remove_last_forward_slash(<<"/">>) ->
    <<"/">>;
remove_last_forward_slash(Path) ->
    case binary:last(Path) of
        47 ->
            binary:part(Path, 0, byte_size(Path) - 1);
        _ ->
            Path
    end.

%% @doc 移除路径中的版本前缀
%% 从路径中移除指定的版本前缀
%%
%% @param Path 原始路径
%% @param Prefix 要移除的前缀（如 <<"/v1">>）
%% @return 移除前缀后的路径
%% @example auth_ds:strip_version_prefix(<<"/v1/user/info">>, <<"/v1">>). => <<"/user/info">>
-spec strip_version_prefix(binary(), binary()) -> binary().
strip_version_prefix(Path, Prefix) ->
    PrefixSize = byte_size(Prefix),
    case Path of
        <<Prefix:PrefixSize/binary, Rest/binary>> ->
            Rest;
        _ ->
            Path
    end.

%% @doc 条件判断逻辑
%% 根据路由类型和 Authorization 头决定是否需要验证 Token
%%
%% @param InOptionLi 是否在 option 列表中
%% @param InOpenLi 是否在 open 列表中
%% @param Authorization Authorization 头的值
%% @param Req Cowboy请求对象
%% @param Env 环境变量映射
%% @return {ok, Req, Env} | {stop, Req}
-spec condition(boolean(), boolean(), binary() | undefined, cowboy_req:req(), map()) ->
    {ok, cowboy_req:req(), map()} | {stop, cowboy_req:req()}.
condition(true, _, undefined, Req, Env) ->
    {ok, Req, Env};
condition(true, _, <<>>, Req, Env) ->
    {ok, Req, Env};
condition(true, _, Authorization, Req, Env) ->
    do_authorization(Authorization, Req, Env);
condition(_, true, _, Req, Env) ->
    {ok, Req, Env};
condition(_, _, Authorization, Req, Env) ->
    do_authorization(Authorization, Req, Env).

%% @doc 执行 Token 授权验证
%%
%% @param Authorization Authorization 头的值
%% @param Req Cowboy请求对象
%% @param Env 环境变量映射
%% @return {ok, Req, Env} | {stop, Req}
-spec do_authorization(binary() | undefined, cowboy_req:req(), map()) ->
    {ok, cowboy_req:req(), map()} | {stop, cowboy_req:req()}.
do_authorization(undefined, Req, _Env) ->
    Req1 = elib_response:error_with_status(
        Req, 401, <<"未登录，请先登录"/utf8>>, ?ERR_TOKEN_MISSING
    ),
    {stop, Req1};
do_authorization(Authorization, Req, Env) ->
    RouteOpts = maps:get(handler_opts, Env, #{}),
    Verification =
        case maps:get(jwt_purpose, RouteOpts, human) of
            human -> verify_token(Authorization);
            seat -> verify_seat_token(Authorization);
            web_human -> verify_web_token(Authorization, <<"tk">>, web_lease_route(RouteOpts));
            rtc_native -> verify_rtc_http_token(Authorization);
            _ -> {error, ?ERR_TOKEN_INVALID, <<"TOKEN PURPOSE NOT ALLOWED">>}
        end,
    case Verification of
        {rtc_identity, #{current_uid := Uid} = Identity} ->
            {ok, Req, Env#{
                handler_opts := RouteOpts#{current_uid => Uid, rtc_journal_identity => Identity}
            }};
        {web_reconnect, UserId, Did, Ep, ExpiresAt, DeviceRowId} ->
            Identity = web_journal_identity(Authorization, RouteOpts#{
                current_uid => UserId,
                current_did => Did,
                session_epoch => Ep,
                token_expire_at => ExpiresAt,
                device_session_id => DeviceRowId
            }),
            case msg_journal_ws_session:reconnect_http(Identity) of
                {ok, Restricted} ->
                    {ok, Req, Env#{handler_opts := Restricted}};
                {error, revoked} ->
                    {stop, elib_response:error_with_status(Req, 403, <<"device_revoked">>, 403)};
                {error, unavailable} ->
                    {stop,
                        elib_response:error_with_status(
                            Req, 503, <<"service_unavailable">>, ?ERR_SERVICE_UNAVAILABLE
                        )}
            end;
        {ok, UserId, Did, Ep, ExpiresAt, DeviceRowId} ->
            HandlerOpts = maps:get(handler_opts, Env),
            Verified = HandlerOpts#{
                current_uid => UserId,
                current_did => Did,
                session_epoch => Ep,
                token_expire_at => ExpiresAt,
                device_session_id => DeviceRowId
            },
            Env2 = Env#{handler_opts := web_journal_identity(Authorization, Verified)},
            {ok, Req, Env2};
        {ok, UserId, Did} ->
            #{handler_opts := HandlerOpts} = Env,
            % E2EE-013：把 token 绑定的设备 DID 注入认证上下文，
            % crypto 写端点据此校验设备所有权（不信 body device_id）。
            Env2 = Env#{
                handler_opts := HandlerOpts#{
                    current_uid => UserId,
                    current_did => Did
                }
            },
            {ok, Req, Env2};
        {error, Code, Msg} ->
            Req1 =
                case {maps:get(jwt_purpose, RouteOpts, human), Code} of
                    {_, ?ERR_SERVICE_UNAVAILABLE} ->
                        elib_response:error_with_status(Req, 503, Msg, Code);
                    {web_human, _} ->
                        elib_response:error_with_status(Req, 401, Msg, Code);
                    %% MFS3-F01/F02：token 过期(705)/无效(706)与 401 同属
                    %% 认证边界，必须返回真实 HTTP 401（envelope code 保留
                    %% 原值供客户端细分），否则 客户端的 401 单飞
                    %% 刷新链、imboyapp 的 shouldReLogin 均不触发，
                    %% token 失效无法自动恢复。管理面 /api/adm 走
                    %% adm_auth_middleware（自带 unauthorized_api_response
                    %% 同款 401+code 形态），不受此分支影响。
                    {_, ?ERR_UNAUTHORIZED} ->
                        elib_response:error_with_status(Req, 401, Msg, Code);
                    {_, ?ERR_TOKEN_EXPIRED_REFRESHABLE} ->
                        elib_response:error_with_status(Req, 401, Msg, Code);
                    {_, ?ERR_TOKEN_MALFORMED} ->
                        elib_response:error_with_status(Req, 401, Msg, Code);
                    _ ->
                        elib_response:error(Req, Msg, Code)
                end,
            {stop, Req1}
    end.

web_lease_route(#{surface := web_human, web_auth := ws}) ->
    true;
web_lease_route(#{surface := web_human, web_auth := access, action := Action}) ->
    Action =:= offline orelse Action =:= offline_ack;
web_lease_route(_) ->
    false.

%% Only a verified Web token on the socket or offline ACK route supplies
%% this binding. Request parameters and client frames cannot set it.
web_journal_identity(
    Authorization,
    #{
        surface := web_human,
        jwt_purpose := web_human,
        web_auth := AuthMode,
        current_did := Did,
        device_session_id := Row
    } = State
) when
    AuthMode =:= ws;
    AuthMode =:= access,
    (map_get(action, State) =:= offline orelse
        map_get(action, State) =:= offline_ack)
->
    Raw = parse_authorization_header(Authorization),
    Sid = binary:encode_hex(crypto:hash(sha256, term_to_binary({web_wal_receive_v1, Row, Raw}))),
    State#{auth_did => Did, journal_session_id => Sid, token_type => <<"tk">>};
web_journal_identity(_, State) ->
    State.

%% This identity can only enter the RTC handler. Journal room issuance also
%% requires matching live WS grants and an ordered revocation check.
verify_rtc_http_token(Authorization) ->
    case native_journal_identity(Authorization) of
        {ok, Identity} -> {rtc_identity, Identity};
        Error -> Error
    end.

-spec native_journal_identity(binary() | undefined) ->
    {ok, map()} | {error, integer(), binary()}.
native_journal_identity(Authorization) ->
    Token = parse_authorization_header(Authorization),
    Key = config_ds:env(jwt_key, <<>>),
    case imboy_jwt:verify(Token, Key) of
        {ok,
            #{
                <<"uid">> := Uid,
                <<"did">> := Did,
                <<"ep">> := Epoch,
                <<"sub">> := <<"tk">>,
                <<"exp">> := Exp
            } = Claims} when
            not is_map_key(<<"dsid">>, Claims),
            is_integer(Uid),
            Uid > 0,
            is_binary(Did),
            byte_size(Did) > 0,
            is_integer(Epoch),
            Epoch > 0,
            is_integer(Exp),
            byte_size(Key) >= 32
        ->
            {ok, #{
                current_uid => Uid,
                auth_did => Did,
                journal_session_id => binary:encode_hex(crypto:hash(sha256, Token)),
                token_type => <<"tk">>,
                session_epoch => Epoch,
                token_expire_at => Exp
            }};
        {error, expired} ->
            {error, ?ERR_TOKEN_EXPIRED_REFRESHABLE, <<"请刷新登录令牌"/utf8>>};
        _ ->
            {error, ?ERR_TOKEN_MALFORMED, <<"无效的设备登录令牌"/utf8>>}
    end.

% auth_ds:current_uid(State)
-spec current_uid(map()) -> integer().
current_uid(State) ->
    maps:get(current_uid, State, 0).

%% @doc token 绑定的设备 DID（E2EE-013）；legacy 无绑定 token 返回 <<>>。
% auth_ds:current_did(State)
-spec current_did(map()) -> binary().
current_did(State) ->
    maps:get(current_did, State, <<>>).

%% ===================================================================
%% EUnit tests.
%% ===================================================================
