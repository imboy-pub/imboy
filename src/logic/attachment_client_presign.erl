-module(attachment_client_presign).
-moduledoc "V3 下载直连：Backend 直签 presigned GET（冻结位置快照 → 客户端公网 endpoint）".
%%%
% B01 冻结合同 §1/§2 落点：
%   * presigned GET 由 Backend 直签（elib_s3_sign SigV4，SignedHeaders=host，
%     path-style，region=garage）；
%   * 客户端 endpoint 用 garage 配置的 public_endpoint
%     （IMBOY_GARAGE_PUBLIC_ENDPOINT，回落 IMBOY_GARAGE_ENDPOINT）；
%   * **绝不把容器内部 endpoint（如 http://garage:3900）发给客户端**——
%     解析出的客户端 endpoint 必须是客户端可达形态（带点的 DNS / IP /
%     localhost），裸单标签容器名一律 fail-closed；
%   * 每次签发（mint）由调用方先完成当前 ACL 重验（本模块不做授权，
%     只做冻结位置 → URL 的纯签发 + 信封）；
%   * 响应载荷信封：#{<<"url">>, <<"expires_at">>(unix 秒), <<"method">>}。
%%%

-export([
    mint_frozen/2,
    presign_frozen/2,
    mint_derived/2,
    presign_derived/2,
    envelope/2,
    client_endpoint/1
]).

-define(METHOD, <<"GET">>).

%% @doc 冻结 garage 位置快照 → 直签 GET + 合同信封。调用方必须已重验 ACL。
%% I 至少含 container/key/garage_config（attachment_storage:frozen_location
%% 形状）。Ttl 为正整数秒（调用方按域 TTL 矩阵钳制）。
-spec mint_frozen(map(), pos_integer()) ->
    {ok, #{binary() => binary() | integer()}} | {error, term()}.
mint_frozen(#{container := Bucket, key := Key, garage_config := Cfg} = I, Ttl) when
    is_binary(Bucket), is_binary(Key), is_map(Cfg), is_integer(Ttl), Ttl > 0
->
    case presign_frozen(I, Ttl) of
        {ok, Url, ExpiresAt} -> {ok, envelope(Url, ExpiresAt)};
        {error, _} = Error -> Error
    end;
mint_frozen(_, _) ->
    {error, invalid_signature_context}.

%% @doc 同 mint_frozen/2 但返回 {ok, Url, ExpiresAt}（调用方自拼信封时用）。
-spec presign_frozen(map(), pos_integer()) ->
    {ok, binary(), integer()} | {error, term()}.
presign_frozen(#{container := Bucket, key := Key, garage_config := Cfg}, Ttl) when
    is_binary(Bucket), is_binary(Key), is_map(Cfg), is_integer(Ttl), Ttl > 0
->
    %% 凭据缺失 fail-closed（同 direct-v1 grant 签发语义）。
    AccessKey = maps:get(access_key, Cfg, <<>>),
    SecretKey = maps:get(secret_key, Cfg, <<>>),
    HasCredentials =
        is_binary(AccessKey) andalso byte_size(AccessKey) > 0 andalso
            is_binary(SecretKey) andalso byte_size(SecretKey) > 0,
    case HasCredentials of
        true ->
            case client_endpoint(Cfg) of
                {ok, Endpoint} ->
                    Url = elib_s3_sign:presign_url_at(
                        <<"GET">>,
                        Endpoint,
                        Bucket,
                        Key,
                        <<>>,
                        calendar:universal_time(),
                        Ttl,
                        Cfg
                    ),
                    {ok, Url, expires_at(Ttl)};
                {error, _} = Error ->
                    Error
            end;
        false ->
            {error, signing_credentials_unavailable}
    end;
presign_frozen(_, _) ->
    {error, invalid_signature_context}.

%% @doc 派生工件（attachment_derived_artifact 行）→ 直签 GET + 信封。
%% 与 attachment_edge_redirect:presign_attachment 同一解析链（metadata →
%% frozen_location，非 garage fail-closed），但签客户端 endpoint（Edge
%% 退役后客户端直连形态）。调用方必须已重验 ACL。
-spec mint_derived(integer(), pos_integer()) ->
    {ok, #{binary() => binary() | integer()}} | {error, term()}.
mint_derived(Aid, Ttl) when is_integer(Aid), Aid > 0, is_integer(Ttl), Ttl > 0 ->
    case attachment_derived_artifact:metadata(Aid) of
        {ok, Row} ->
            case attachment_storage:frozen_location(maps:get(<<"path">>, Row), Row) of
                {ok, #{driver := garage} = Location} -> mint_frozen(Location, Ttl);
                _ -> {error, historical_location_unverified}
            end;
        Error ->
            Error
    end;
mint_derived(_, _) ->
    {error, invalid_signature_context}.

%% @doc 派生工件直签 URL（无信封形态）——talk-record 域 edge_target
%% 兜底腿（V3：不再经 attachment_edge_redirect 签内部 URL，统一客户端
%% endpoint 直签；Edge 兑换路径同样取公网可取 URL）。调用方必须已重验 ACL。
-spec presign_derived(integer(), pos_integer()) ->
    {ok, binary(), integer()} | {error, term()}.
presign_derived(Aid, Ttl) when is_integer(Aid), Aid > 0, is_integer(Ttl), Ttl > 0 ->
    case attachment_derived_artifact:metadata(Aid) of
        {ok, Row} ->
            case attachment_storage:frozen_location(maps:get(<<"path">>, Row), Row) of
                {ok, #{driver := garage} = Location} -> presign_frozen(Location, Ttl);
                _ -> {error, historical_location_unverified}
            end;
        Error ->
            Error
    end;
presign_derived(_, _) ->
    {error, invalid_signature_context}.

%% @doc 合同 §1 响应信封：{"url", "expires_at"(unix 秒), "method"}。
-spec envelope(binary(), integer()) -> #{binary() => binary() | integer()}.
envelope(Url, ExpiresAt) when is_binary(Url), is_integer(ExpiresAt) ->
    #{
        <<"url">> => Url,
        <<"expires_at">> => ExpiresAt,
        <<"method">> => ?METHOD
    }.

-spec expires_at(pos_integer()) -> integer().
expires_at(Ttl) -> erlang:system_time(second) + Ttl.

%% @doc 解析客户端可达 endpoint（garage 配置 public_endpoint 优先，回落
%% endpoint），并对「容器内部地址」fail-closed：裸单标签主机名（如 garage）
%% 不可达 → {error, internal_endpoint_not_client_reachable}。
-spec client_endpoint(map()) -> {ok, binary()} | {error, term()}.
client_endpoint(Cfg) when is_map(Cfg) ->
    case elib_s3_sign:client_endpoint(Cfg) of
        {ok, Endpoint} ->
            case client_reachable(Endpoint) of
                true -> {ok, Endpoint};
                false -> {error, internal_endpoint_not_client_reachable}
            end;
        {error, _} = Error ->
            Error
    end;
client_endpoint(_) ->
    {error, invalid_public_endpoint}.

%% endpoint 必须是 canonical origin（elib_s3_sign 已验），主机形态必须是
%% 客户端可达之一：带点 DNS / IP 字面量 / localhost。
client_reachable(Endpoint) when is_binary(Endpoint) ->
    try uri_string:parse(Endpoint) of
        #{host := Host} -> reachable_host(Host);
        _ -> false
    catch
        _:_ -> false
    end;
client_reachable(_) ->
    false.

reachable_host(<<"localhost">>) ->
    true;
reachable_host(Host) when is_binary(Host), byte_size(Host) > 0 ->
    case inet:parse_address(binary_to_list(Host)) of
        {ok, _} -> true;
        {error, _} -> binary:match(Host, <<".">>) =/= nomatch
    end;
reachable_host(_) ->
    false.
