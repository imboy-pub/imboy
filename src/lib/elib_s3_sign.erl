-module(elib_s3_sign).
%%%
% AWS Signature Version 4 实现（纯 OTP，无第三方依赖）
% 用于 Garage S3 兼容存储的请求签名和 Presigned URL 生成
%
% Garage 使用 path-style URL：endpoint/bucket/key
% 不是 AWS 的 virtual-hosted-style (bucket.endpoint/key)
%%%

-export([presign_put/5, presign_get/4, presign_delete/4, authorization_header/7]).
-export([presign_put_ctx/6, presign_url_at/8]).
-export([presign_signed_url_at/8, authorization_header_extra/8]).
-export([format_date/1, format_amz_date/1]).
-export([client_endpoint/1]).
-export([uri_encode_path/1]).

%% Browser-facing explicit endpoints must be canonical origins with an optional
%% static proxy prefix, which the proxy removes before forwarding to S3.
%% If absent, preserve the previous single-endpoint behavior.
-spec client_endpoint(map()) -> {ok, binary()} | {error, invalid_public_endpoint}.
client_endpoint(Cfg) ->
    case maps:find(public_endpoint, Cfg) of
        error ->
            {ok, maps:get(endpoint, Cfg)};
        {ok, E} ->
            case valid_client_endpoint(E) of
                true -> {ok, E};
                false -> {error, invalid_public_endpoint}
            end
    end.

valid_client_endpoint(E) when is_binary(E), byte_size(E) > 0 ->
    try uri_string:parse(E) of
        #{scheme := Scheme, host := Host, path := Path} = U when
            (Scheme =:= <<"http">> orelse Scheme =:= <<"https">>),
            is_binary(Host),
            byte_size(Host) > 0
        ->
            not maps:is_key(userinfo, U) andalso not maps:is_key(query, U) andalso
                not maps:is_key(fragment, U) andalso valid_origin_port(Scheme, U) andalso
                valid_origin_host(Host) andalso valid_public_prefix(Path) andalso
                uri_string:recompose(U) =:= E;
        _ ->
            false
    catch
        _:_ -> false
    end;
valid_client_endpoint(_) ->
    false.

valid_public_prefix(<<>>) ->
    true;
valid_public_prefix(<<"/", Rest/binary>>) when byte_size(Rest) > 0 ->
    lists:all(fun valid_prefix_segment/1, binary:split(Rest, <<"/">>, [global]));
valid_public_prefix(_) ->
    false.

valid_prefix_segment(<<".">>) ->
    false;
valid_prefix_segment(<<"..">>) ->
    false;
valid_prefix_segment(Segment) when byte_size(Segment) > 0 ->
    re:run(Segment, <<"^[A-Za-z0-9._~-]+$">>, [{capture, none}]) =:= match;
valid_prefix_segment(_) ->
    false.

valid_origin_port(Scheme, U) ->
    case maps:find(port, U) of
        error ->
            true;
        {ok, P} when is_integer(P), P >= 1, P =< 65535 ->
            not ((Scheme =:= <<"http">> andalso P =:= 80) orelse
                (Scheme =:= <<"https">> andalso P =:= 443));
        _ ->
            false
    end.

valid_origin_host(Host) ->
    case inet:parse_address(binary_to_list(Host)) of
        {ok, Address} ->
            case inet:ntoa(Address) of
                Text when is_list(Text) -> list_to_binary(Text) =:= Host;
                {error, einval} -> false
            end;
        _ ->
            valid_origin_dns(Host)
    end.

valid_origin_dns(Host) when byte_size(Host) =< 253 ->
    case re:run(Host, <<"^[0-9.]+$">>, [{capture, none}]) of
        match -> false;
        nomatch -> lists:all(fun valid_origin_label/1, binary:split(Host, <<".">>, [global]))
    end;
valid_origin_dns(_) ->
    false.

valid_origin_label(L) when byte_size(L) >= 1, byte_size(L) =< 63 ->
    re:run(L, <<"^[a-z0-9](?:[a-z0-9-]*[a-z0-9])?$">>, [{capture, none}]) =:= match;
valid_origin_label(_) ->
    false.

%% @doc 生成 presigned PUT URL（Flutter 直传用）
%% Expires 单位：秒，最大 604800（7天）
-spec presign_put(binary(), binary(), binary(), binary(), pos_integer()) -> binary().
presign_put(Endpoint, Bucket, ObjectKey, MimeType, Expires) ->
    presign_url(<<"PUT">>, Endpoint, Bucket, ObjectKey, MimeType, Expires).

%% @doc 冻结签名 Context 的 presigned PUT（V5.5 受控上传，02 §15）。
%%
%% IssuedAt/ExpiresAt 为调用方传入的绝对 UTC 时间（calendar:datetime()）：
%% 签名按 IssuedAt 计算 X-Amz-Date，X-Amz-Expires = 两者差值秒数。
%% 本入口绝不读取当前时钟——同一 Context 重复签名必须产出同一 URL；
%% 时间语义由上层在登记/签发时冻结。ExpiresAt <= IssuedAt 视为无效。
-spec presign_put_ctx(
    binary(), binary(), binary(), binary(), calendar:datetime(), calendar:datetime()
) ->
    {ok, binary()} | {error, invalid_context}.
presign_put_ctx(Endpoint, Bucket, ObjectKey, MimeType, IssuedAt, ExpiresAt) ->
    IssuedSec = calendar:datetime_to_gregorian_seconds(IssuedAt),
    ExpiresSec = calendar:datetime_to_gregorian_seconds(ExpiresAt),
    case ExpiresSec - IssuedSec of
        Diff when Diff > 0, Diff =< 604800 ->
            {ok, presign_url_at(<<"PUT">>, Endpoint, Bucket, ObjectKey, MimeType, IssuedAt, Diff)};
        _ ->
            {error, invalid_context}
    end.

%% @doc presigned URL 生成核心，按 HTTP 方法签名（PUT 上传 / GET 下载）
-spec presign_url(binary(), binary(), binary(), binary(), binary(), pos_integer()) -> binary().
presign_url(Method, Endpoint, Bucket, ObjectKey, MimeType, Expires) ->
    presign_url_at(
        Method, Endpoint, Bucket, ObjectKey, MimeType, calendar:universal_time(), Expires
    ).

presign_url_at(Method, Endpoint, Bucket, ObjectKey, MimeType, Now, Expires) ->
    presign_url_at(Method, Endpoint, Bucket, ObjectKey, MimeType, Now, Expires, garage_config()).

%% 已校验位置快照的签名不再读取可变全局配置。
%% V5 旧语义原样保留（I14）：SignedHeaders=host，Content-Type 仅作 query
%% 参数不参与签名。direct-v1 的签名头绑定走 presign_signed_url_at/8，
%% 不得混用。
presign_url_at(Method, Endpoint, Bucket, ObjectKey, MimeType, Now, Expires, Cfg) ->
    DateStr = format_date(Now),
    AmzDate = format_amz_date(Now),
    Region = maps:get(region, Cfg, <<"garage">>),
    AccessKey = maps:get(access_key, Cfg, <<>>),
    SecretKey = maps:get(secret_key, Cfg, <<>>),

    Credential = <<AccessKey/binary, "/", DateStr/binary, "/", Region/binary, "/s3/aws4_request">>,
    SignedHeaders = <<"host">>,
    Host = host_from_endpoint(Endpoint),

    RawParts = [
        <<"X-Amz-Algorithm=AWS4-HMAC-SHA256">>,
        <<"X-Amz-Credential=", (uri_encode(Credential))/binary>>,
        <<"X-Amz-Date=", AmzDate/binary>>,
        <<"X-Amz-Expires=", (integer_to_binary(Expires))/binary>>,
        <<"X-Amz-SignedHeaders=", SignedHeaders/binary>>
        | case MimeType of
            <<>> -> [];
            _ -> [<<"Content-Type=", (uri_encode(MimeType))/binary>>]
        end
    ],
    %% SigV4 规范：Canonical Query String 必须按字典序排列
    QueryParts = lists:sort(RawParts),
    QueryStr = lists:join(<<"&">>, QueryParts),
    QueryBin = iolist_to_binary(QueryStr),

    %% SigV4 规范：Canonical URI 的路径段必须 URI 编码（保留 '/' 分隔符）。
    %% 否则含空格/中文等字符的文件名签名与实际请求路径不一致 → 403 SignatureDoesNotMatch。
    EncObjectKey = uri_encode_path(ObjectKey),
    CanonicalUri = <<"/", Bucket/binary, "/", EncObjectKey/binary>>,
    CanonicalHeaders = <<"host:", Host/binary, "\n">>,

    CanonicalRequest = iolist_to_binary([
        Method,
        "\n",
        CanonicalUri,
        "\n",
        QueryBin,
        "\n",
        CanonicalHeaders,
        "\n",
        SignedHeaders,
        "\n",
        "UNSIGNED-PAYLOAD"
    ]),

    StringToSign = string_to_sign(AmzDate, DateStr, Region, CanonicalRequest),
    SignKey = signing_key(SecretKey, DateStr, Region, <<"s3">>),
    Sig = binary_to_hex(hmac_sha256(SignKey, StringToSign)),

    <<Endpoint/binary, "/", Bucket/binary, "/", EncObjectKey/binary, "?", QueryBin/binary,
        "&X-Amz-Signature=", Sig/binary>>.

%% @doc direct-v1（step-5 / 协议 §3）：通用 signed-headers presign。
%%
%% ExtraSignedHeaders 为除 host 外要绑定的请求头列表（[{小写名, 值}]），
%% 典型：content-type 与 x-amz-checksum-sha256（原始 32 字节摘要的 Base64，
%% I04——不是 hex 文本）。这些头的值进入 Canonical Headers 参与签名，
%% 客户端 PUT 时必须携带完全一致的头；缺失/换值/换正文都会 Signature 或
%% checksum 校验失败（T05/T06/T07）。payload 恒 UNSIGNED-PAYLOAD。
-spec presign_signed_url_at(
    binary(),
    binary(),
    binary(),
    binary(),
    [{binary(), binary()}],
    calendar:datetime(),
    pos_integer(),
    map()
) -> binary().
presign_signed_url_at(Method, Endpoint, Bucket, ObjectKey, ExtraSignedHeaders, Now, Expires, Cfg) ->
    DateStr = format_date(Now),
    AmzDate = format_amz_date(Now),
    Region = maps:get(region, Cfg, <<"garage">>),
    AccessKey = maps:get(access_key, Cfg, <<>>),
    SecretKey = maps:get(secret_key, Cfg, <<>>),
    Host = host_from_endpoint(Endpoint),

    SignedList = lists:sort([{<<"host">>, Host} | ExtraSignedHeaders]),
    SignedHeaders = lists:join(<<";">>, [Name || {Name, _} <- SignedList]),
    CanonicalHeaders = iolist_to_binary([
        [Name, ":", trim_ws(Value), "\n"]
     || {Name, Value} <- SignedList
    ]),

    Credential = <<AccessKey/binary, "/", DateStr/binary, "/", Region/binary, "/s3/aws4_request">>,
    RawParts = [
        <<"X-Amz-Algorithm=AWS4-HMAC-SHA256">>,
        <<"X-Amz-Credential=", (uri_encode(Credential))/binary>>,
        <<"X-Amz-Date=", AmzDate/binary>>,
        <<"X-Amz-Expires=", (integer_to_binary(Expires))/binary>>,
        <<"X-Amz-SignedHeaders=", (uri_encode(iolist_to_binary(SignedHeaders)))/binary>>
    ],
    QueryBin = iolist_to_binary(lists:join(<<"&">>, lists:sort(RawParts))),

    EncObjectKey = uri_encode_path(ObjectKey),
    CanonicalUri = <<"/", Bucket/binary, "/", EncObjectKey/binary>>,
    CanonicalRequest = iolist_to_binary([
        Method,
        "\n",
        CanonicalUri,
        "\n",
        QueryBin,
        "\n",
        CanonicalHeaders,
        "\n",
        SignedHeaders,
        "\n",
        "UNSIGNED-PAYLOAD"
    ]),

    StringToSign = string_to_sign(AmzDate, DateStr, Region, CanonicalRequest),
    SignKey = signing_key(SecretKey, DateStr, Region, <<"s3">>),
    Sig = binary_to_hex(hmac_sha256(SignKey, StringToSign)),

    <<Endpoint/binary, "/", Bucket/binary, "/", EncObjectKey/binary, "?", QueryBin/binary,
        "&X-Amz-Signature=", Sig/binary>>.

%% @doc 生成 presigned GET URL（附件查看用）
-spec presign_get(binary(), binary(), binary(), pos_integer()) -> binary().
presign_get(Endpoint, Bucket, ObjectKey, Expires) ->
    presign_url(<<"GET">>, Endpoint, Bucket, ObjectKey, <<>>, Expires).

%% @doc 生成 presigned DELETE URL（服务端删除对象用）
%% query 签名仅签 host+方法，规避经 nginx 反代后 Garage 对 header 鉴权
%% "Invalid signature" 的坑（与 head_object 改 presigned GET 同源）。
-spec presign_delete(binary(), binary(), binary(), pos_integer()) -> binary().
presign_delete(Endpoint, Bucket, ObjectKey, Expires) ->
    presign_url(<<"DELETE">>, Endpoint, Bucket, ObjectKey, <<>>, Expires).

%% @doc 生成 Authorization Header（服务端 PUT/DELETE 用）
-spec authorization_header(binary(), binary(), binary(), binary(), binary(), binary(), binary()) ->
    binary().
authorization_header(Method, Bucket, ObjectKey, ContentType, AmzDate, AccessKey, SecretKey) ->
    Cfg = garage_config(),
    Region = maps:get(region, Cfg, <<"garage">>),
    DateStr = binary:part(AmzDate, 0, 8),

    %% x-amz-content-sha256 必须在 SignedHeaders 中（Garage 要求）
    %% Canonical headers 按字典序：content-type < host < x-amz-content-sha256 < x-amz-date
    SignedHeaders =
        case ContentType of
            <<>> -> <<"host;x-amz-content-sha256;x-amz-date">>;
            _ -> <<"content-type;host;x-amz-content-sha256;x-amz-date">>
        end,

    Endpoint = maps:get(endpoint, Cfg, <<"http://127.0.0.1:3900">>),
    Host = host_from_endpoint(Endpoint),

    CanonicalUri = <<"/", Bucket/binary, "/", (uri_encode_path(ObjectKey))/binary>>,
    CanonicalHeaders =
        case ContentType of
            <<>> ->
                <<"host:", Host/binary, "\nx-amz-content-sha256:UNSIGNED-PAYLOAD\nx-amz-date:",
                    AmzDate/binary, "\n">>;
            _ ->
                <<"content-type:", ContentType/binary, "\nhost:", Host/binary,
                    "\nx-amz-content-sha256:UNSIGNED-PAYLOAD\nx-amz-date:", AmzDate/binary, "\n">>
        end,

    CanonicalRequest = iolist_to_binary([
        Method,
        "\n",
        CanonicalUri,
        "\n",
        "\n",
        CanonicalHeaders,
        "\n",
        SignedHeaders,
        "\n",
        "UNSIGNED-PAYLOAD"
    ]),

    StringToSign = string_to_sign(AmzDate, DateStr, Region, CanonicalRequest),
    SignKey = signing_key(SecretKey, DateStr, Region, <<"s3">>),
    Sig = binary_to_hex(hmac_sha256(SignKey, StringToSign)),

    Credential = <<AccessKey/binary, "/", DateStr/binary, "/", Region/binary, "/s3/aws4_request">>,
    <<"AWS4-HMAC-SHA256 Credential=", Credential/binary, ", SignedHeaders=", SignedHeaders/binary,
        ", Signature=", Sig/binary>>.

%% @doc direct-v1（step-5）：带扩展签名头的 Authorization header（服务端
%% 控制请求用，如 CopyObject 的 x-amz-copy-source）。ExtraHeaders 为
%% [{小写名, 值}]；canonical 集合恒含 host/x-amz-content-sha256/x-amz-date，
%% 有 ContentType 时含 content-type。payload 恒 UNSIGNED-PAYLOAD（Copy
%% 无正文；checksum 语义由 grant 的 staging PUT 承担，Copy 依赖
%% copy-source 与 target 的服务端逐字节复制）。
-spec authorization_header_extra(
    binary(),
    binary(),
    binary(),
    binary() | undefined,
    binary(),
    binary(),
    binary(),
    [{binary(), binary()}]
) -> binary().
authorization_header_extra(
    Method,
    Bucket,
    ObjectKey,
    ContentType,
    AmzDate,
    AccessKey,
    SecretKey,
    ExtraHeaders
) ->
    Cfg = garage_config(),
    Region = maps:get(region, Cfg, <<"garage">>),
    DateStr = binary:part(AmzDate, 0, 8),
    Endpoint = maps:get(endpoint, Cfg, <<"http://127.0.0.1:3900">>),
    Host = host_from_endpoint(Endpoint),

    Base =
        case ContentType of
            undefined -> [];
            <<>> -> [];
            CT -> [{<<"content-type">>, CT}]
        end,
    SignedList = lists:sort(
        [
            {<<"host">>, Host},
            {<<"x-amz-content-sha256">>, <<"UNSIGNED-PAYLOAD">>},
            {<<"x-amz-date">>, AmzDate}
        ] ++
            Base ++ ExtraHeaders
    ),
    SignedHeaders = iolist_to_binary(lists:join(<<";">>, [N || {N, _} <- SignedList])),
    CanonicalHeaders = iolist_to_binary([[N, ":", trim_ws(V), "\n"] || {N, V} <- SignedList]),

    CanonicalUri = <<"/", Bucket/binary, "/", (uri_encode_path(ObjectKey))/binary>>,
    CanonicalRequest = iolist_to_binary([
        Method,
        "\n",
        CanonicalUri,
        "\n",
        "\n",
        CanonicalHeaders,
        "\n",
        SignedHeaders,
        "\n",
        "UNSIGNED-PAYLOAD"
    ]),
    StringToSign = string_to_sign(AmzDate, DateStr, Region, CanonicalRequest),
    SignKey = signing_key(SecretKey, DateStr, Region, <<"s3">>),
    Sig = binary_to_hex(hmac_sha256(SignKey, StringToSign)),
    Credential = <<AccessKey/binary, "/", DateStr/binary, "/", Region/binary, "/s3/aws4_request">>,
    <<"AWS4-HMAC-SHA256 Credential=", Credential/binary, ", SignedHeaders=", SignedHeaders/binary,
        ", Signature=", Sig/binary>>.

trim_ws(B) when is_binary(B) ->
    string:trim(B, both, " \t").

%% ===== 内部函数 =====

-spec hmac_sha256(binary(), binary()) -> binary().
hmac_sha256(Key, Data) ->
    crypto:mac(hmac, sha256, Key, Data).

-spec signing_key(binary(), binary(), binary(), binary()) -> binary().
signing_key(SecretKey, Date, Region, Service) ->
    K1 = hmac_sha256(<<"AWS4", SecretKey/binary>>, Date),
    K2 = hmac_sha256(K1, Region),
    K3 = hmac_sha256(K2, Service),
    hmac_sha256(K3, <<"aws4_request">>).

-spec string_to_sign(binary(), binary(), binary(), binary()) -> binary().
string_to_sign(AmzDate, DateStr, Region, CanonicalRequest) ->
    Scope = <<DateStr/binary, "/", Region/binary, "/s3/aws4_request">>,
    Hash = binary_to_hex(crypto:hash(sha256, CanonicalRequest)),
    <<"AWS4-HMAC-SHA256\n", AmzDate/binary, "\n", Scope/binary, "\n", Hash/binary>>.

-spec garage_config() -> map().
garage_config() ->
    application:get_env(imboy, garage, #{}).

%% @doc 从 endpoint 提取 SigV4 签名用 host（保留显式端口，剥离路径前缀）。
%% 支持反代形态的 public endpoint（如 https://api.example.com/s3 →
%% api.example.com）：路径前缀不属于 Host canonical header；反代（nginx
%% location /s3/ → proxy_pass …/ 剥前缀）转发后的 Host 必须与签名 host
%% 一致，Garage 重算签名才能通过。
-spec host_from_endpoint(binary()) -> binary().
host_from_endpoint(Endpoint) ->
    NoScheme =
        case binary:split(Endpoint, <<"://">>) of
            [_, Rest] -> Rest;
            _ -> Endpoint
        end,
    case binary:split(NoScheme, <<"/">>) of
        [Host | _] -> Host;
        [] -> NoScheme
    end.

-spec format_date(calendar:datetime()) -> binary().
format_date({{Y, M, D}, _}) ->
    iolist_to_binary(io_lib:format("~4..0B~2..0B~2..0B", [Y, M, D])).

-spec format_amz_date(calendar:datetime()) -> binary().
format_amz_date({{Y, M, D}, {H, Min, S}}) ->
    iolist_to_binary(
        io_lib:format(
            "~4..0B~2..0B~2..0BT~2..0B~2..0B~2..0BZ", [Y, M, D, H, Min, S]
        )
    ).

-spec binary_to_hex(binary()) -> binary().
binary_to_hex(Bin) ->
    iolist_to_binary([io_lib:format("~2.16.0b", [B]) || <<B>> <= Bin]).

-spec uri_encode(binary()) -> binary().
uri_encode(Bin) ->
    iolist_to_binary([encode_char(C) || <<C>> <= Bin]).

%% @doc 对象 Key 路径编码：逐字节百分号编码，但保留 '/' 分隔符。
%% 用于 SigV4 Canonical URI 与实际请求 URL 的对象路径。
%% ASCII 安全字符（字母/数字/-_.~ 与 '/'）保持原样，对纯 ASCII Key 无任何变化。
-spec uri_encode_path(binary()) -> binary().
uri_encode_path(Bin) ->
    iolist_to_binary([encode_path_char(C) || <<C>> <= Bin]).

encode_path_char($/) -> $/;
encode_path_char(C) -> encode_char(C).

encode_char(C) when C >= $A, C =< $Z -> C;
encode_char(C) when C >= $a, C =< $z -> C;
encode_char(C) when C >= $0, C =< $9 -> C;
encode_char($-) -> $-;
encode_char($_) -> $_;
encode_char($.) -> $.;
encode_char($~) -> $~;
encode_char(C) -> io_lib:format("%~2.16.0B", [C]).
