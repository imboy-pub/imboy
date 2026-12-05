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
    %% 路径与 query 分离签名（canonical 第 6/7 行分别取 path 与 query 原文；
    %% 服务端按同款切分——整串并入 path 会签名失配 → 401）
    {PathPart, QueryPart} =
        case binary:split(Path, <<"?">>) of
            [P, Q] -> {P, Q};
            [P] -> {P, <<>>}
        end,
    [Prefix, SecretPart] = binary:split(Secret, <<".">>),
    Headers0 = maps:merge(
        #{
            <<"x-imboy-credential">> => Prefix,
            <<"x-imboy-timestamp">> => integer_to_binary(erlang:system_time(second)),
            <<"x-imboy-nonce">> => binary:encode_hex(crypto:strong_rand_bytes(24), lowercase),
            %% parse 要求签名头先在（C 轨同款占位 64 hex；真签随后覆盖）
            <<"x-imboy-signature">> => <<"sha256=", (binary:copy(<<"0">>, 64))/binary>>,
            <<"content-type">> => <<"application/json">>
        },
        Extra
    ),
    {ok, Signed0} = enterprise_internal_signature:parse(Headers0, erlang:system_time(second)),
    Hex = enterprise_internal_signature:sign(
        SecretPart, Method, PathPart, QueryPart, Body, Signed0#{headers => Headers0}
    ),
    Headers0#{<<"x-imboy-signature">> => <<"sha256=", Hex/binary>>}.

%% @doc App JWT 打点头组（/api/v1 人类面；token 由起栈种子/登录签发供给）。
app_jwt_headers(Token) ->
    #{
        <<"authorization">> => <<"Bearer ", Token/binary>>,
        <<"content-type">> => <<"application/json">>
    }.

%% @doc 真链单发（gen_tcp 裸 HTTP——与 C 轨 intbe02_http_support 同款传输，
%% httpc 在本环境/栈 VM 出现 invalid_method 判定不做依赖）。
%% 返回 {HttpStatus, RespHeaders, BodyBinary}。
request(BaseUrl, Method, Path, Headers) ->
    request(BaseUrl, Method, Path, Headers, <<>>).

request(BaseUrl, Method, Path, Headers, Body) ->
    <<"http://", Rest/binary>> = BaseUrl,
    {Host, Port} =
        case binary:split(Rest, <<":">>) of
            [H, P] -> {H, binary_to_integer(P)};
            [H] -> {H, 80}
        end,
    HeaderBin =
        iolist_to_binary([
            [[K, <<": ">>, V, <<"\r\n">>] || {K, V} <- maps:to_list(Headers)],
            <<"content-length: ", (integer_to_binary(byte_size(Body)))/binary, "\r\n">>,
            <<"host: ", Host/binary, "\r\n">>,
            <<"connection: close\r\n">>
        ]),
    Req = iolist_to_binary([
        Method, <<" ">>, Path, <<" HTTP/1.1\r\n">>, HeaderBin, <<"\r\n">>, Body
    ]),
    {ok, Socket} = gen_tcp:connect(binary_to_list(Host), Port, [binary, {active, false}], 15000),
    ok = gen_tcp:send(Socket, Req),
    Raw = recv_all(Socket, []),
    ok = gen_tcp:close(Socket),
    parse_response(Raw).

recv_all(Socket, Acc) ->
    case gen_tcp:recv(Socket, 0, 15000) of
        {ok, Data} -> recv_all(Socket, [Data | Acc]);
        {error, closed} -> iolist_to_binary(lists:reverse(Acc))
    end.

parse_response(Raw) ->
    case binary:split(Raw, <<"\r\n\r\n">>) of
        [Head, Body] -> build(Head, Body);
        [HeadOnly] -> build(HeadOnly, <<>>)
    end.

build(Head, Body) ->
    [StatusLine | HeaderLines] = binary:split(Head, <<"\r\n">>, [global]),
    Status =
        case binary:split(StatusLine, <<" ">>, [global]) of
            [_Ver, CodeBin | _] -> binary_to_integer(CodeBin);
            _ -> 0
        end,
    {Status, HeaderLines, Body}.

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
