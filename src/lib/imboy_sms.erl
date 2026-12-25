-module(imboy_sms).

%%% @doc 短信服务模块
%%% 支持极光推送、云极短信等多种短信服务商

-include("log.hrl").

-export([jverification/1]).
-export([filter_mobile/1]).
-export([send/3]).

%% @doc 过滤手机号码前缀
%% 移除 +86 国际区号前缀
%% @param Mobile 手机号码
%% @returns 去除 +86 前缀的手机号
-spec filter_mobile(binary()) -> binary().
filter_mobile(<<"+86", Tail/binary>>) ->
    Tail;
filter_mobile(Mobile) ->
    Mobile.

%% @doc 发送短信
%% @param Mobile 手机号码
%% @param Content 短信内容或验证码
%% @param ServiceProvider 服务提供商（<<"yjsms">> 或 <<"jsms">>）
%% @returns {ok, success} | {error, Reason} | map()
%% @example
%% imboy_sms:send(<<"13800138000">>, <<"123456">>, <<"jsms">>).
-spec send(binary(), binary(), binary()) ->
    {ok, binary() | map()} | {error, term()} | {error, number(), map()}.
send(Mobile, Content, <<"yjsms">>) ->
    Username = require_binary(config_ds:env(yjsms_account, <<>>)),
    Password = require_text(config_ds:env(yjsms_secret, <<>>)),
    URL = require_text(config_ds:env(yjsms_url, <<>>)),
    Ts = elib_dt:millisecond(),
    Headers = [
        {"Content-Type", "application/json"}
    ],
    % MD5(userName + timestamp + MD5(password))
    Sign = elib_hasher:md5(
        <<Username/binary, (integer_to_binary(Ts))/binary, (elib_hasher:md5(Password))/binary>>
    ),
    Data = #{
        <<"userName">> => Username,
        <<"messageList">> => [
            #{
                <<"phone">> => filter_mobile(Mobile),
                <<"content">> => Content
            }
        ],
        <<"timestamp">> => Ts,
        <<"sign">> => Sign
    },
    % ?DEBUG_LOG([Data]),
    {ok, RespMap} = elib_req:post(URL, Data, Headers),
    % RespMap = elib_req:post(URL, Data, Headers),
    ok = ?DEBUG_LOG([RespMap]),
    Code = maps:get(<<"code">>, RespMap),
    case Code of
        0 ->
            {ok, <<"success">>};
        % 1 ->  帐号名为空
        % 1 ->  帐号名为空
        % 1 ->  帐号名为空
        % 1 ->  帐号名为空
        % 1 ->  帐号名为空
        % 1 ->  帐号名为空
        _ ->
            {error, maps:get(<<"message">>, RespMap)}
    end;
% https://docs.jiguang.cn/jsms/server/rest_api_jsms
% 发送单条模板短信 API
% imboy_sms:send(<<"13692177080">>, <<"123456">>).
send(Mobile, Code, <<"jsms">>) ->
    Username = require_binary(config_ds:env(jpush_app_key, <<>>)),
    Password = require_binary(config_ds:env(jpush_master_secret, <<>>)),
    TempId = config_ds:env(jsms_temp_id, <<>>),
    SignId = config_ds:env(jsms_sign_id, <<>>),
    Base64Credentials = base64:encode(<<Username/binary, ":", Password/binary>>),
    URL = <<"https://api.sms.jpush.cn/v1/messages">>,
    Headers = [
        {"Content-Type", "application/json"},
        {"Authorization", "Basic " ++ binary_to_list(Base64Credentials)}
    ],
    % 您的手机验证码：{{code}}，有效期5分钟，请勿泄露。如非本人操作，请忽略此短信。谢谢！
    Data = #{
        <<"temp_id">> => TempId,
        <<"temp_para">> => #{
            <<"code">> => Code
        },
        <<"mobile">> => Mobile,
        % IMBoy
        <<"sign_id">> => SignId
    },
    % ?DEBUG_LOG([Data]),
    % {ok, RespMap} = elib_req:post(URL, Data, Headers),
    RespMap = elib_req:post(URL, Data, Headers),
    ok = ?DEBUG_LOG([RespMap]),
    RespMap;
%% 兜底子句：平台配置错误（如 config 写了 aliyun 但无对应实现）时返回
%% 可控错误而非 function_clause 炸穿调用方 handler（getcode 曾因此 500）。
send(Mobile, _Content, Platform) ->
    _ = ?ERROR_LOG({sms_send_unknown_platform, Platform, Mobile}),
    {error, <<"短信平台未配置"/utf8>>}.

%% @doc 极光验证登录 Token
%% 提交 loginToken，验证后返回加密的手机号码
%% @param Tk 登录 Token
%% @returns {ok, Mobile} | {error, Reason}
%% @example
%% imboy_sms:jverification(LoginToken).
%% @see https://docs.jiguang.cn/jverification/server/rest_api/loginTokenVerify_api
-spec jverification(binary()) -> {ok, binary()} | {error, binary()}.
jverification(Tk) ->
    case application:get_env(imboy, login_test_profile) of
        undefined ->
            URL = <<"https://api.verification.jpush.cn/v1/web/loginTokenVerify">>,
            verify(
                Tk,
                URL,
                config_ds:env(jpush_app_key, <<>>),
                config_ds:env(jpush_master_secret, <<>>),
                fun elib_req:post/3
            );
        {ok, #{
            jverification_url := URL,
            jpush_app_key := Key,
            jpush_master_secret := Secret,
            jverification_rsa_priv_key := Pem
        }} when
            Key =/= <<>>, Secret =/= <<>>, Pem =/= <<>>
        ->
            verify(Tk, URL, Key, Secret, fun test_post/3);
        _ ->
            {error, <<"一键登录认证服务未配置"/utf8>>}
    end.

test_post(Url, Data, Headers) ->
    Request = {binary_to_list(Url), Headers, "application/json", jsone:encode(Data)},
    case
        httpc:request(post, Request, [{autoredirect, false}, {timeout, 10000}], [
            {body_format, binary}
        ])
    of
        {ok, {{_, 200, _}, _, Body}} when is_binary(Body) ->
            try
                {ok, jsone:decode(Body)}
            catch
                _:_ -> {error, invalid_response}
            end;
        _ ->
            {error, unavailable}
    end.

verify(Tk, URL, Username, Password, Post) ->
    Base64Credentials = base64:encode(<<Username/binary, ":", Password/binary>>),
    Headers = [
        {"Content-Type", "application/json"},
        {"Authorization", "Basic " ++ binary_to_list(Base64Credentials)}
    ],
    Data = #{
        <<"loginToken">> => Tk
    },
    case Post(URL, Data, Headers) of
        {ok, RespMap} when is_map(RespMap) ->
            case maps:get(<<"code">>, RespMap, undefined) of
                8000 ->
                    decrypt_jverification_phone(maps:get(<<"phone">>, RespMap, <<>>));
                Code ->
                    _ = ?ERROR_LOG([jverification_failed, Code]),
                    {error, jverification_error_message(Code)}
            end;
        _ ->
            _ = ?ERROR_LOG(jverification_request_failed),
            {error, <<"一键登录认证服务暂时不可用"/utf8>>}
    end.

jverification_error_message(Code) when is_integer(Code) ->
    <<"一键登录认证失败（服务端错误码 "/utf8, (integer_to_binary(Code))/binary, "）"/utf8>>;
jverification_error_message(_) ->
    <<"一键登录认证失败（服务端响应异常）"/utf8>>.

decrypt_jverification_phone(<<>>) ->
    {error, <<"一键登录认证服务暂时不可用"/utf8>>};
decrypt_jverification_phone(Phone) ->
    try
        PemBin = imboy_login_test_config:read(jverification_rsa_priv_key, fun() ->
            config_ds:env(jverification_rsa_priv_key, <<>>)
        end),
        {ok, elib_cipher:rsa_decrypt(Phone, require_binary(PemBin))}
    catch
        _:_ -> {error, <<"一键登录认证服务暂时不可用"/utf8>>}
    end.

-spec require_binary(term()) -> binary().
require_binary(Value) when is_binary(Value) -> Value;
require_binary(_) -> erlang:error(badarg).

-spec require_text(term()) -> binary() | list().
require_text(Value) when is_binary(Value); is_list(Value) -> Value;
require_text(_) -> erlang:error(badarg).
