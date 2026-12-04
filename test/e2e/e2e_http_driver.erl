%% e2e_http_driver — E2E A 轨 HTTP 打点工具（RUN01 E2EINFRA）。
%%
%% 职责（G5PREP e2e-anchor-audit §1 F-1：C 轨 R-17 模式之上的 A 轨薄层）：
%%   * 两认证形态打点：
%%     - ibs_ HMAC：enterprise_internal_signature canonical 真签（IMBOY-INTERNAL-V1；
%%       模板锚=api/internal/v1/manifest.yaml auth_contexts 段，F-6）
%%     - App JWT：Authorization: Bearer 打点（/api/v1 人类面）
%%   * request/5：httpc 单发（真链，不走 cowboy_test 内嵌监听——E2E 主链栈
%%     27310/27311 由外部起栈供给）
%%   * 断言辅助：envelope 码名/HTTP 档位钉点
%%
%% 复用边界：C 轨既有 http 测试架（intbe02_http_support 的签名/信封配方）
%% 以直接调用复用，不复制逻辑。

-module(e2e_http_driver).

-export([
    ibs_headers/4,
    ibs_headers/5,
    app_jwt_headers/1,
    request/4,
    request/5,
    envelope_code/1,
    envelope_msg/1,
    assert_envelope/2
]).

-ifdef(EUNIT).
-include_lib("eunit/include/eunit.hrl").
-endif.

%% @doc ibs_ HMAC 已签头组（真签：enterprise_internal_signature:sign）。
%% Secret 为完整凭证串（prefix.secret）；Extra 追加公共头（如组织头）。
ibs_headers(Secret, Method, Path, Body) ->
    ibs_headers(Secret, Method, Path, Body, #{}).

ibs_headers(Secret, Method, Path, Body, Extra) ->
    [Prefix, SecretPart] = binary:split(Secret, <<".">>),
    Headers0 = maps:merge(
        #{
            <<"x-imboy-credential">> => Prefix,
            <<"x-imboy-timestamp">> => integer_to_binary(erlang:system_time(second)),
            <<"x-imboy-nonce">> => binary:encode_hex(crypto:strong_rand_bytes(24), lowercase),
            <<"content-type">> => <<"application/json">>
        },
        Extra
    ),
    {ok, Signed0} = enterprise_internal_signature:parse(Headers0, erlang:system_time(second)),
    Hex = enterprise_internal_signature:sign(
        SecretPart, Method, Path, <<>>, Body, Signed0#{headers => Headers0}
    ),
    Headers0#{<<"x-imboy-signature">> => <<"sha256=", Hex/binary>>}.

%% @doc App JWT 打点头组（/api/v1 人类面；token 由起栈种子/登录签发供给）。
app_jwt_headers(Token) ->
    #{
        <<"authorization">> => <<"Bearer ", Token/binary>>,
        <<"content-type">> => <<"application/json">>
    }.

%% @doc 真链单发：{HttpStatus, RespHeaders, BodyBinary}。
request(BaseUrl, Method, Path, Headers) ->
    request(BaseUrl, Method, Path, Headers, <<>>).

request(BaseUrl, Method, Path, Headers, Body) ->
    Url = lists:flatten([binary_to_list(BaseUrl), binary_to_list(Path)]),
    Hdrs = [
        {binary_to_list(K), binary_to_list(V)}
     || K := V <- Headers, is_binary(K), is_binary(V)
    ],
    Req = {
        Url,
        Hdrs,
        binary_to_list(Method),
        case Body of
            <<>> -> [];
            B -> [{binary_to_list(<<"content-type">>), "application/json"}, B]
        end
    },
    %% E2E 真链超时：connect 5s / request 15s（重试腿由 loopback receiver
    %% 注入延迟场景时按用例显式放宽）。
    HttpOpts = [{timeout, 15000}, {connect_timeout, 5000}, autoredirect],
    case httpc:request(Method, Req, HttpOpts, [{body_format, binary}]) of
        {ok, {{_Ver, Status, _Reason}, RespHeaders, RespBody}} ->
            {Status, RespHeaders, RespBody};
        {error, Reason} ->
            {error, Reason}
    end.

%% @doc elib_response envelope 码位取值（业务码 integer；缺失返回 -1 哨兵）。
envelope_code(Decoded) when is_map(Decoded) ->
    maps:get(<<"code">>, Decoded, -1).

%% @doc envelope 消息串取值（业务码名 binary；缺失 undefined）。
envelope_msg(Decoded) when is_map(Decoded) ->
    maps:get(<<"msg">>, Decoded, undefined).

%% @doc 断言辅助：envelope code+msg 钉点（Q1 O-2 码名钉死口径）。
assert_envelope(Decoded, {Code, Msg}) when is_map(Decoded) ->
    Code = envelope_code(Decoded),
    Msg = envelope_msg(Decoded),
    ok;
assert_envelope(Decoded, Code) when is_map(Decoded), is_integer(Code) ->
    Code = envelope_code(Decoded),
    ok.
