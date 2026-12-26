-module(elib_oss).
%%%
%%% OSS (对象存储服务) 客户端 — Garage S3 兼容后端
%%%
%%% 上传流程：
%%%   服务端上传：upload/2,3 → upload_to_storage/4 → httpc PUT → Garage
%%%   Flutter 直传：presign_put/3 → 返回 presigned PUT URL → Flutter 直接 PUT Garage
%%%
%%% Garage 使用 path-style URL：endpoint/bucket/key
%%%
%%% endpoint 语义（双 endpoint，见 endpoint/0 与 public_endpoint/0）：
%%%   endpoint        服务端自身 S3 调用（confirm HEAD/删除/服务端上传），内网可达即可
%%%   public_endpoint presign/view 等发给客户端的 URL host，必须公网可达；
%%%                  未配置时回落 endpoint（单 endpoint 部署形态）
%%%   env 映射：IMBOY_GARAGE_ENDPOINT / IMBOY_GARAGE_PUBLIC_ENDPOINT（imboy_env）
%%%   出站 presign URL 一律经 client_endpoint/0 守卫：回落值为容器内部
%%%   地址（裸单标签主机名，如 garage）时 fail-closed 拒签——与
%%%   attachment_client_presign:client_endpoint/1（下载路径守卫）同构。
%%%

-include_lib("kernel/include/logger.hrl").
-include("log.hrl").

-export([upload/2, upload/3]).
-export([get_url/1]).
-export([presign_put/3, presign_put_for_key/3, presign_put_for_key/4]).
-export([put_object/4, put_object_ctx/5]).
-export([presign_get_for_key/2, presign_get_for_key/3]).
-export([build_object_key/2, build_object_key/4, owner_of_key/1]).
-export([get_bucket/1, public_base_url/0, public_url_for_key/1]).
-export([object_key_from_url/1]).
-export([endpoint/0, public_endpoint/0, client_endpoint/0, client_endpoint/1]).
-export([garage_config/0, key_prefix/0]).
-export([delete_object/1, delete_object/2, head_object/1, head_object/2, parse_head_response/1]).
-export([object_sha256/2]).
-export([max_file_size/0]).
-export([generate_file_id/0]).
-export([validate_file_id/1]).
-export([get_file_category/1]).
-export([validate_file_type/1]).

-define(MAX_FILE_SIZE, 100 * 1024 * 1024).
-define(FILE_ID_PREFIX, "file").

-define(ALLOWED_TYPES, [
    %% 普通文件按二进制附件存储；扩展名不限制，访问仍由 scope 鉴权。
    <<"application/octet-stream">>,
    <<"application/pdf">>,
    <<"application/msword">>,
    <<"application/vnd.openxmlformats-officedocument.wordprocessingml.document">>,
    <<"application/vnd.ms-excel">>,
    <<"application/vnd.openxmlformats-officedocument.spreadsheetml.sheet">>,
    <<"application/vnd.ms-powerpoint">>,
    <<"application/vnd.openxmlformats-officedocument.presentationml.presentation">>,
    <<"text/plain">>,
    <<"text/csv">>,
    <<"image/jpeg">>,
    <<"image/png">>,
    <<"image/gif">>,
    <<"image/bmp">>,
    <<"image/webp">>,
    <<"image/heic">>,
    <<"image/heif">>,
    <<"video/mp4">>,
    <<"video/avi">>,
    <<"video/quicktime">>,
    <<"video/x-msvideo">>,
    <<"video/x-ms-wmv">>,
    <<"video/x-flv">>,
    <<"audio/mpeg">>,
    <<"audio/mp3">>,
    <<"audio/wav">>,
    <<"audio/flac">>,
    <<"audio/aac">>
]).

%% ===================================================================
%% API 函数
%% ===================================================================

-spec upload(binary(), binary()) -> {ok, binary(), binary()} | {error, term()}.
upload(FileBinary, FileName) ->
    upload(FileBinary, FileName, #{}).

-spec upload(binary(), binary(), map()) -> {ok, binary(), binary()} | {error, term()}.
upload(FileBinary, FileName, Options) ->
    FileSize = byte_size(FileBinary),
    case FileSize > ?MAX_FILE_SIZE of
        true ->
            {error, file_too_large};
        false ->
            MimeType = maps:get(mime_type, Options, guess_mime_type(FileName)),
            case validate_file_type(MimeType) of
                false ->
                    {error, invalid_file_type};
                true ->
                    FileId = generate_file_id(),
                    case upload_to_storage(FileId, FileName, FileBinary, MimeType) of
                        {ok, FileUrl} -> {ok, FileUrl, FileId};
                        {error, Reason} -> {error, Reason}
                    end
            end
    end.

%% @doc 服务端把 binary 直接 PUT 到指定桶（头像迁移等服务端写入场景）。
%% 复用 presign_put 短时签名 URL + httpc PUT，避免重复签名逻辑。
-spec put_object(binary(), binary(), binary(), binary()) -> ok | {error, term()}.
put_object(Bucket, ObjectKey, Bin, MimeType) ->
    Endpoint = endpoint(),
    Url = elib_s3_sign:presign_put(Endpoint, Bucket, ObjectKey, MimeType, 300),
    Req = {binary_to_list(Url), [], binary_to_list(MimeType), Bin},
    case httpc:request(put, Req, [{timeout, 30000}], []) of
        {ok, {{_, S, _}, _, _}} when S >= 200, S < 300 ->
            ok;
        {ok, {{_, S, _}, _, Body}} ->
            {error, {http_status, S, Body}};
        {error, R} ->
            {error, R}
    end.

%% V3-19 退役（C09 全仓唯一化收口）：put_object_from_file/4 与
%% put_object_from_file_ctx/5 已删除——磁盘文件进对象存储的唯一合法路径
%% 是受限 Worker（assembly_io_worker upload：Worker 进程内自算 sha256、
%% presign PUT + checksum 头，正文零过 BEAM，经
%% attachment_worker_port:upload_file 派发）。BEAM 内整文件读入后
%% binary PUT 的服务端写通道不再存在；调用面盘点见
%% evidence/C09/C09-IMPLEMENTATION.md（retire 后 grep 零业务调用）。

%% @doc 冻结签名 Context 的服务端 PUT（V5.5 受控上传，02 §15）。
%%
%% Ctx 必须含绝对 issued_at/expires_at（calendar:datetime()，UTC），由调用方
%% 在登记/签发时冻结后端到端传入；本入口与 elib_s3_sign 均不读取当前时钟。
%% 旧 put_object/4 只保留给不属于 V5 的调用者（from_file 变体已退役）。
-spec put_object_ctx(binary(), binary(), term(), binary(), term()) -> ok | {error, term()}.
put_object_ctx(Bucket, ObjectKey, Bin, MimeType, Ctx) when is_binary(Bin), is_map(Ctx) ->
    case signature_times(Ctx) of
        {ok, IssuedAt, ExpiresAt} ->
            ok = assert_garage_configured(),
            case
                elib_s3_sign:presign_put_ctx(
                    endpoint(), Bucket, ObjectKey, MimeType, IssuedAt, ExpiresAt
                )
            of
                {ok, Url} -> http_put_object(Url, MimeType, Bin);
                {error, invalid_context} -> {error, invalid_signature_context}
            end;
        {error, invalid_context} ->
            {error, invalid_signature_context}
    end;
put_object_ctx(_Bucket, _ObjectKey, _Bin, _MimeType, _Ctx) ->
    {error, invalid_signature_context}.

signature_times(Ctx) ->
    I = maps:get(issued_at, Ctx, undefined),
    E = maps:get(expires_at, Ctx, undefined),
    case is_utc_datetime(I) andalso is_utc_datetime(E) of
        true -> {ok, I, E};
        false -> {error, invalid_context}
    end.

is_utc_datetime({{Y, M, D}, {H, Mi, S}}) when
    is_integer(Y), is_integer(M), is_integer(D), is_integer(H), is_integer(Mi), is_integer(S)
->
    true;
is_utc_datetime(_) ->
    false.

http_put_object(Url, MimeType, Bin) ->
    Req = {binary_to_list(Url), [], binary_to_list(MimeType), Bin},
    case httpc:request(put, Req, [{timeout, 30000}], []) of
        {ok, {{_, S, _}, _, _}} when S >= 200, S < 300 ->
            ok;
        {ok, {{_, S, _}, _, Body}} ->
            {error, {http_status, S, Body}};
        {error, R} ->
            {error, R}
    end.

%% @doc 生成 presigned PUT URL（Flutter 直传，不经 Erlang 代理）。
%% 出站 URL 一律签客户端可达 endpoint（client_endpoint/0 守卫，fail-closed）。
-spec presign_put(binary(), binary(), pos_integer()) ->
    {ok, binary()} | {error, internal_endpoint_not_client_reachable | invalid_public_endpoint}.
presign_put(FileName, MimeType, ExpiresSeconds) ->
    case client_endpoint() of
        {ok, Endpoint} ->
            Cfg = garage_config(),
            Bucket = maps:get(bucket, Cfg, <<"imboy">>),
            FileId = generate_file_id(),
            SafeName = filename:basename(FileName),
            ObjectKey = <<(key_prefix())/binary, FileId/binary, "/", SafeName/binary>>,
            {ok, elib_s3_sign:presign_put(Endpoint, Bucket, ObjectKey, MimeType, ExpiresSeconds)};
        {error, _} = Error ->
            Error
    end.

%% @doc 用指定 ObjectKey 生成 presigned PUT URL（默认私桶，向后兼容入口）
-spec presign_put_for_key(binary(), binary(), pos_integer()) ->
    {ok, binary()} | {error, internal_endpoint_not_client_reachable | invalid_public_endpoint}.
presign_put_for_key(ObjectKey, MimeType, ExpiresSeconds) ->
    presign_put_for_key(default_bucket(), ObjectKey, MimeType, ExpiresSeconds).

%% @doc 指定桶 + ObjectKey 生成 presigned PUT URL（多桶上传链路用）。
%% fail-closed：endpoint 非客户端可达形态 → {error,
%% internal_endpoint_not_client_reachable}，绝不把签给容器内部地址
%% （如 http://garage:3900）的 PUT URL 发给客户端——错误语义与下载路径
%% 守卫（attachment_client_presign:client_endpoint/1）一致。
-spec presign_put_for_key(binary(), binary(), binary(), pos_integer()) ->
    {ok, binary()} | {error, internal_endpoint_not_client_reachable | invalid_public_endpoint}.
presign_put_for_key(Bucket, ObjectKey, MimeType, ExpiresSeconds) ->
    case client_endpoint() of
        {ok, Endpoint} ->
            {ok, elib_s3_sign:presign_put(Endpoint, Bucket, ObjectKey, MimeType, ExpiresSeconds)};
        {error, _} = Error ->
            Error
    end.

%% @doc 生成绑定 uid 的 ObjectKey（向后兼容入口，等价 scope=private）。
-spec build_object_key(integer() | binary(), binary()) -> binary().
build_object_key(Uid, FileName) ->
    build_object_key(Uid, <<"private">>, undefined, FileName).

%% @doc 生成绑定 uid + scope 的 ObjectKey。
%% 不变量：第一段恒为 u<Uid>/（兼容 owner_of_key/1 写归属判定），scope 段、<Ymd>
%% 日期目录一律放其后。各 scope 命名规范见 docs/architecture/resource-access-control.md。
%%   public  -> u<Uid>/avatar/<Ymd>/<hex>.<ext>
%%   private -> u<Uid>/file/<Ymd>/<FileId>/<SafeName>
%%   c2c     -> u<Uid>/c2c/<Ymd>/<FileId>/<SafeName>
%%   group   -> u<Uid>/g<Gid>/<Ymd>/<FileId>/<SafeName>   (Gid 来自 ScopeRef)
-spec build_object_key(integer() | binary(), binary(), binary() | undefined, binary()) -> binary().
build_object_key(Uid, Scope, ScopeRef, FileName) ->
    UidBin = to_bin(Uid),
    Ymd = ymd(),
    Seg = scope_segment(Scope, ScopeRef),
    Prefix = key_prefix(),
    case Scope of
        <<"public">> ->
            %% 头像等公开资源：随机名 + 原扩展名，无内层 FileId 目录
            Ext = to_bin(filename:extension(filename:basename(FileName))),
            Hex = binary:encode_hex(crypto:strong_rand_bytes(8)),
            <<Prefix/binary, "u", UidBin/binary, "/", Seg/binary, "/", Ymd/binary, "/", Hex/binary,
                Ext/binary>>;
        _ ->
            Ts = integer_to_binary(erlang:system_time(millisecond)),
            Rand = binary:encode_hex(crypto:strong_rand_bytes(8)),
            FileId = <<?FILE_ID_PREFIX, "_", Ts/binary, "_", Rand/binary>>,
            SafeName = filename:basename(FileName),
            <<Prefix/binary, "u", UidBin/binary, "/", Seg/binary, "/", Ymd/binary, "/",
                FileId/binary, "/", SafeName/binary>>
    end.

%% @doc scope → object_key 第二段。group 用 g<Gid> 实体段（Gid 取自 ScopeRef）。
-spec scope_segment(binary(), binary() | undefined) -> binary().
scope_segment(<<"public">>, _) ->
    <<"avatar">>;
scope_segment(<<"private">>, _) ->
    <<"file">>;
scope_segment(<<"c2c">>, _) ->
    <<"c2c">>;
%% channel/moment：段名用固定 scope 名（读鉴权走 attachment.scope_ref 字段而非
%% object_key 段名，见 attach_logic:authorize/3）。moment 发帖前 momentId 未知故
%% ScopeRef 可空。此前缺这两子句 → scope_segment(<<"moment"|"channel">>,_)
%% function_clause → presign 生成 object_key 崩溃 → HTTP 500，朋友圈/频道上传全断。
scope_segment(<<"channel">>, _) ->
    <<"channel">>;
scope_segment(<<"moment">>, _) ->
    <<"moment">>;
scope_segment(<<"talk_record">>, _) ->
    %% 面聊记录（T06/T07）：段名固定 scope 名；读鉴权走
    %% talk_record_attachment_adapter 的记录 ACL 链，与段名无关。
    %% 缺此子句 → presign 生成 object_key 崩溃（控制器预集成实测，channel/moment 同款先例）。
    <<"talk_record">>;
scope_segment(<<"org_dm">>, _) ->
    %% 企业单聊附件（T25）：固定段名，桶复用默认私桶；读鉴权走 attachment.scope_ref。
    <<"org_dm">>;
scope_segment(<<"group">>, undefined) ->
    %% 原 to_bin(undefined) function_clause 隐式崩；显式化后语义不变（fail-closed）
    erlang:error(bad_scope_ref);
scope_segment(<<"group">>, ScopeRef) when is_binary(ScopeRef) ->
    <<"g", (to_bin(ScopeRef))/binary>>.

%% @doc 当日 UTC 日期目录 <Ymd>（YYYYMMDD）。
-spec ymd() -> binary().
ymd() ->
    {{Y, M, D}, _} = calendar:universal_time(),
    iolist_to_binary(to_bin(io_lib:format("~4..0w~2..0w~2..0w", [Y, M, D]))).

-spec to_bin(integer() | binary() | unicode:chardata()) -> binary().
to_bin(V) when is_integer(V) -> integer_to_binary(V);
to_bin(V) when is_binary(V) -> V;
%% chars/chardata 列表（filename:extension 的 list 分支、io_lib:format 输出等）。
%% unicode:chardata() 只接受合法字符数据；非法输入由转换函数自身失败关闭。
to_bin(V) when is_list(V) ->
    case unicode:characters_to_binary(V) of
        B when is_binary(B) -> B;
        _ -> erlang:error(badarg)
    end.

%% @doc 从 ObjectKey 反解归属 uid（u<Uid>/... → Uid），用于 confirm 防越权
-spec owner_of_key(binary()) -> {ok, integer()} | {error, invalid_key}.
owner_of_key(<<"u", Rest/binary>>) ->
    case binary:split(Rest, <<"/">>) of
        [UidBin, _] ->
            try
                {ok, binary_to_integer(UidBin)}
            catch
                _:_ -> {error, invalid_key}
            end;
        _ ->
            {error, invalid_key}
    end;
owner_of_key(_) ->
    {error, invalid_key}.

%% @doc 生成短时下载 presigned GET URL（默认私桶，向后兼容入口）
-spec presign_get_for_key(binary(), pos_integer()) ->
    {ok, binary()} | {error, internal_endpoint_not_client_reachable | invalid_public_endpoint}.
presign_get_for_key(ObjectKey, ExpiresSeconds) ->
    presign_get_for_key(default_bucket(), ObjectKey, ExpiresSeconds).

%% @doc 指定桶生成短时下载 presigned GET URL（受限资源读鉴权链路用）。
%% fail-closed 语义同 presign_put_for_key/4（client_endpoint/0 守卫）。
-spec presign_get_for_key(binary(), binary(), pos_integer()) ->
    {ok, binary()} | {error, internal_endpoint_not_client_reachable | invalid_public_endpoint}.
presign_get_for_key(Bucket, ObjectKey, ExpiresSeconds) ->
    case client_endpoint() of
        {ok, Endpoint} ->
            {ok, elib_s3_sign:presign_get(Endpoint, Bucket, ObjectKey, ExpiresSeconds)};
        {error, _} = Error ->
            Error
    end.

%% @doc 单文件最大尺寸（字节），供 confirm 阶段服务端核实真实大小复用
-spec max_file_size() -> pos_integer().
max_file_size() ->
    ?MAX_FILE_SIZE.

%% @doc 向 Garage 发 HEAD 请求核实对象真实存在性、大小与类型。
%% 用于 confirm 阶段不信任客户端自报 size/mime_type 的服务端校验。
-spec head_object(binary()) -> {ok, map()} | {error, not_found | term()}.
head_object(ObjectKey) ->
    head_object(default_bucket(), ObjectKey).

%% @doc 真实字节校验（02 §4 Confirm 合同：HEAD 本身不充分）：GET 完整对象
%% 字节并计算 SHA256 与大小，作为 confirm 的字节级依据。HEAD 只证明元数据，
%% ETag 在 multipart/加密形态也不等于内容 hash。
-spec object_sha256(binary(), binary()) ->
    {ok, Sha256 :: binary(), Size :: non_neg_integer()} | {error, term()}.
object_sha256(Bucket, ObjectKey) ->
    ok = assert_garage_configured(),
    Endpoint = endpoint(),
    Url = elib_s3_sign:presign_get(Endpoint, Bucket, ObjectKey, 60),
    case
        httpc:request(get, {binary_to_list(Url), []}, [{timeout, 60000}], [{body_format, binary}])
    of
        {ok, {{_, 200, _}, _Headers, Body}} when is_binary(Body) ->
            Digest = crypto:hash(sha256, Body),
            Sha = iolist_to_binary([io_lib:format("~2.16.0b", [B]) || B <- binary_to_list(Digest)]),
            {ok, Sha, byte_size(Body)};
        {ok, {{_, 404, _}, _, _}} ->
            {error, not_found};
        {ok, {{_, Code, _}, _, _}} ->
            {error, {http_error, Code}};
        {error, Reason} ->
            {error, Reason}
    end.

%% @doc 指定桶向 Garage 发 HEAD 核实对象（多桶 confirm 链路用）
-spec head_object(binary(), binary()) -> {ok, map()} | {error, not_found | term()}.
head_object(Bucket, ObjectKey) ->
    ok = assert_garage_configured(),
    Cfg = garage_config(),
    Snapshot = #{
        endpoint => maps:get(endpoint, Cfg, <<"http://127.0.0.1:3900">>),
        container => Bucket,
        key => ObjectKey,
        garage_config => Cfg
    },
    case attachment_storage_garage:head_bounded(Snapshot) of
        {ok, Info} -> {ok, maps:with([size, content_type], Info)};
        {error, {storage_status, Status}} -> {error, {http_error, Status}};
        {error, _} = Error -> Error
    end.

%% @doc 解析 HEAD 响应为 {ok, #{size, content_type}}（纯函数，便于单测）
-spec parse_head_response(
    {ok, {{term(), integer(), term()}, [{string(), string()}], term()}} | {error, term()}
) -> {ok, map()} | {error, term()}.
parse_head_response({ok, {{_, Code, _}, Headers, _}}) when Code =:= 200; Code =:= 206 ->
    {ok, #{
        size => head_object_size(Headers),
        content_type => head_bin(Headers, "content-type", <<"application/octet-stream">>)
    }};
parse_head_response({ok, {{_, 404, _}, _, _}}) ->
    {error, not_found};
parse_head_response({ok, {{_, Code, _}, _, _}}) ->
    {error, {http_error, Code}};
parse_head_response({error, Reason}) ->
    {error, Reason}.

%% HTTP 响应头大小写不敏感查找（httpc 通常返回小写键，但兼容混合大小写）
-spec head_lookup([{string(), string()}], string()) -> string() | undefined.
head_lookup(Headers, Key) ->
    LKey = string:lowercase(Key),
    case lists:dropwhile(fun({K, _}) -> string:lowercase(K) =/= LKey end, Headers) of
        [{_, V} | _] -> V;
        [] -> undefined
    end.

-spec head_int([{string(), string()}], string(), integer()) -> integer().
head_int(Headers, Key, Default) ->
    case head_lookup(Headers, Key) of
        undefined ->
            Default;
        V ->
            try
                binary_to_integer(to_bin(string:trim(V)))
            catch
                _:_ -> Default
            end
    end.

%% @doc 对象真实大小：优先取 content-range 的总长（Range 请求返回 206 时），
%% 回退 content-length（完整 200 响应时）。
-spec head_object_size([{string(), string()}]) -> integer().
head_object_size(Headers) ->
    Fallback = head_int(Headers, "content-length", 0),
    case head_lookup(Headers, "content-range") of
        undefined ->
            Fallback;
        Range ->
            %% 形如 "bytes 0-0/22" → 取 "/" 后总长；"bytes 0-0/*" 则回退
            case string:split(Range, "/") of
                [_, Total] ->
                    try
                        binary_to_integer(to_bin(string:trim(Total)))
                    catch
                        _:_ -> Fallback
                    end;
                _ ->
                    Fallback
            end
    end.

-spec head_bin([{string(), string()}], string(), binary()) -> binary().
head_bin(Headers, Key, Default) ->
    case head_lookup(Headers, Key) of
        undefined -> Default;
        V -> to_bin(V)
    end.

%% @doc 物理删除存储桶中的对象
-spec delete_object(binary()) -> ok | {error, term()}.
delete_object(ObjectKey) ->
    delete_object(default_bucket(), ObjectKey).

%% @doc 指定桶物理删除存储对象（多桶孤儿清理/校验失败回滚用）
-spec delete_object(binary(), binary()) -> ok | {error, term()}.
delete_object(Bucket, ObjectKey) ->
    ok = assert_garage_configured(),
    Endpoint = endpoint(),
    %% 用 presigned DELETE（query 签名，仅签 host+方法）替代 header 鉴权：
    %% 经 nginx 反代后 header 鉴权会被 Garage 判 "Invalid signature"（同 head_object 的坑）。
    Url = elib_s3_sign:presign_delete(Endpoint, Bucket, ObjectKey, 60),
    case httpc:request(delete, {binary_to_list(Url), []}, [{timeout, 10000}], []) of
        {ok, {{_, Code, _}, _, _}} when Code =:= 204; Code =:= 200 ->
            ok;
        {ok, {{_, Code, _}, _, Body}} ->
            ?ERROR_LOG(["elib_oss delete_object failed: code=", Code, " body=", Body]),
            {error, {http_error, Code, Body}};
        {error, Reason} ->
            ?ERROR_LOG(["elib_oss delete_object httpc error: ", Reason]),
            {error, Reason}
    end.

%% @doc 获取文件公开 URL（Bucket 公开读时直接访问）
-spec get_url(binary()) -> {ok, binary()}.
get_url(ObjectKey) ->
    Cfg = garage_config(),
    Endpoint = public_endpoint(),
    Bucket = maps:get(bucket, Cfg, <<"imboy">>),
    {ok, public_url(Endpoint, Bucket, ObjectKey)}.

-spec generate_file_id() -> binary().
generate_file_id() ->
    Timestamp = integer_to_binary(erlang:system_time(millisecond)),
    Random = integer_to_binary(rand:uniform(999999)),
    <<?FILE_ID_PREFIX, "_", Timestamp/binary, "_", Random/binary>>.

-spec validate_file_id(binary()) -> ok | {error, binary()}.
validate_file_id(FileId) ->
    case re:run(FileId, <<"^file_[0-9]+_[0-9]+$">>, [{capture, none}]) of
        match -> ok;
        %% capture=none 下 re:run 实际只返 match/nomatch；此分支为 spec 联合
        %% 类型的穷尽性占位（运行时不可达）
        {match, _} -> ok;
        nomatch -> {error, <<"invalid_file_id">>};
        {error, _} -> {error, <<"regex_error">>}
    end.

-spec get_file_category(binary()) -> atom().
get_file_category(<<"application/pdf", _/binary>>) -> document;
get_file_category(<<"application/msword", _/binary>>) -> document;
get_file_category(<<"application/vnd.openxmlformats-officedocument", _/binary>>) -> document;
get_file_category(<<"application/vnd.ms-", _/binary>>) -> document;
get_file_category(<<"text/", _/binary>>) -> document;
get_file_category(<<"image/", _/binary>>) -> image;
get_file_category(<<"video/", _/binary>>) -> video;
get_file_category(<<"audio/", _/binary>>) -> audio;
get_file_category(_Other) -> other.

-spec validate_file_type(binary()) -> boolean().
validate_file_type(MimeType) ->
    lists:member(MimeType, ?ALLOWED_TYPES).

%% ===================================================================
%% 内部函数
%% ===================================================================

-spec upload_to_storage(binary(), binary(), binary(), binary()) -> {ok, binary()} | {error, term()}.
upload_to_storage(FileId, FileName, FileBinary, MimeType) ->
    ok = assert_garage_configured(),
    Cfg = garage_config(),
    Endpoint = maps:get(endpoint, Cfg, <<"http://127.0.0.1:3900">>),
    Bucket = maps:get(bucket, Cfg, <<"imboy">>),
    AccessKey = maps:get(access_key, Cfg, <<>>),
    SecretKey = maps:get(secret_key, Cfg, <<>>),

    SafeName = filename:basename(FileName),
    ObjectKey = <<(key_prefix())/binary, FileId/binary, "/", SafeName/binary>>,
    %% 请求 URL 的对象路径必须与签名 Canonical URI 编码方式一致
    Url =
        <<Endpoint/binary, "/", Bucket/binary, "/",
            (elib_s3_sign:uri_encode_path(ObjectKey))/binary>>,

    Now = calendar:universal_time(),
    AmzDate = elib_s3_sign:format_amz_date(Now),
    AuthHeader = elib_s3_sign:authorization_header(
        <<"PUT">>, Bucket, ObjectKey, MimeType, AmzDate, AccessKey, SecretKey
    ),

    Headers = [
        {"content-type", binary_to_list(MimeType)},
        {"x-amz-date", binary_to_list(AmzDate)},
        {"x-amz-content-sha256", "UNSIGNED-PAYLOAD"},
        {"authorization", binary_to_list(AuthHeader)}
    ],
    case
        httpc:request(
            put,
            {binary_to_list(Url), Headers, binary_to_list(MimeType), FileBinary},
            [{timeout, 30000}],
            []
        )
    of
        {ok, {{_, Code, _}, _, _}} when Code =:= 200; Code =:= 201; Code =:= 204 ->
            %% 返回的 URL 会落库/回传客户端，用客户端可达的 public endpoint；
            %% 服务端后续核实/删除走 head_object/delete_object（internal endpoint）
            {ok, public_url(public_endpoint(), Bucket, ObjectKey)};
        {ok, {{_, Code, _}, _, Body}} ->
            ?ERROR_LOG(["elib_oss upload_to_storage failed: code=", Code, " body=", Body]),
            {error, {http_error, Code}};
        {error, Reason} ->
            ?ERROR_LOG(["elib_oss upload_to_storage httpc error: ", Reason]),
            {error, Reason}
    end.

-spec public_url(binary(), binary(), binary()) -> binary().
public_url(Endpoint, Bucket, ObjectKey) ->
    <<Endpoint/binary, "/", Bucket/binary, "/", ObjectKey/binary>>.

%% @doc garage 配置（已解析环境变量占位）。
%%
%% 敏感值（access_key / secret_key）可配 `{env, <<"VAR">>}` 或
%% `{env, <<"VAR">>, Default}`，运行时从 os:getenv 取 —— 与
%% imboy_llm_registry:resolve_env/1 同语义。**不要把密钥明文写进配置文件**，
%% 即使该文件被 gitignore：轮换和扩散风险都由 env 承担。
-spec garage_config() -> map().
garage_config() ->
    resolve_env(application:get_env(imboy, garage, #{})).

resolve_env(Cfg) ->
    maps:map(fun(_K, V) -> resolve_val(V) end, Cfg).

resolve_val({env, Var}) when is_binary(Var) ->
    env_get(Var, <<>>);
resolve_val({env, Var, Default}) when is_binary(Var) ->
    env_get(Var, Default);
resolve_val(V) ->
    V.

env_get(Var, Default) ->
    case os:getenv(binary_to_list(Var)) of
        false -> Default;
        [] -> Default;
        S -> unicode:characters_to_binary(S)
    end.

%% @doc object key 的**根前缀**（可配，默认无前缀）。
%%
%% 用途：多个环境共用同一个 bucket 时做命名空间隔离（通过独立 bucket 或明确的环境前缀隔离）。
%%
%% ⚠ 只作用于**生成** key 的三处（presign_put/3、build_object_key/4、
%% upload_to_storage/4）；读取类函数（presign_get_for_key/head_object/
%% put_object）收到的 key 已含前缀，绝不能再拼一次。
%% ⚠ 生产保持空前缀：`owner_of_key/1` 的不变量是「第一段恒为 u<Uid>/」，
%% 一旦加前缀该判定就失效（当前 owner_of_key 是 stub，但仍不应依赖这点）。
-spec key_prefix() -> binary().
key_prefix() ->
    %% garage_config() 中 key_prefix 的配置类型为 binary()；
    %% ensure_trailing_slash/1 已处理空前缀，无需不可达的兜底分支。
    ensure_trailing_slash(maps:get(key_prefix, garage_config(), <<>>)).

ensure_trailing_slash(<<>>) ->
    <<>>;
ensure_trailing_slash(P) ->
    case binary:part(P, byte_size(P) - 1, 1) of
        <<"/">> -> P;
        _ -> <<P/binary, "/">>
    end.

%% @doc Garage S3 内部端点（服务端自身 httpc 调用：put_object/head_object/
%% delete_object/upload_to_storage 的请求 URL 与签名 host）。
%% 只需服务运行环境可达（compose 网络内如 http://garage:3900），无需公网可达。
%% 私桶/公桶共用同一 endpoint，仅 bucket 不同
-spec endpoint() -> binary().
endpoint() ->
    maps:get(endpoint, garage_config(), <<"http://127.0.0.1:3900">>).

%% @doc 客户端可达端点（presign PUT/GET、get_url 等对外 URL 生产用）。
%% 未配置 public_endpoint 时回落 endpoint()（单 endpoint 部署形态，
%% 如裸机 https://s3.example.com 直连 Garage）；站在 nginx 反代后的部署
%% （社区版 https://<API_DOMAIN>/s3）显式配置 IMBOY_GARAGE_PUBLIC_ENDPOINT，
%% 服务端内部调用仍走 endpoint()，两侧签名互不干扰。
-spec public_endpoint() -> binary().
public_endpoint() ->
    maps:get(public_endpoint, garage_config(), endpoint()).

%% @doc 出站 presign URL 的客户端可达 endpoint 守卫（A5-P03-2）。
%% 解析顺序与 public_endpoint/0 一致（public_endpoint 优先、回落 endpoint），
%% 但对「容器内部地址」fail-closed：裸单标签主机名（如 garage）客户端不可达
%% → {error, internal_endpoint_not_client_reachable}。IP 字面量 / localhost /
%% 带点域名视为客户端可达（单 endpoint 部署形态保留）——判定与错误原子均与
%% 下载路径守卫 attachment_client_presign:client_endpoint/1 一致；lib 不依赖
%% logic，故守卫在本模块实现（elib_s3_sign:client_endpoint/1 + 同构可达判定）。
-spec client_endpoint() ->
    {ok, binary()} | {error, internal_endpoint_not_client_reachable | invalid_public_endpoint}.
client_endpoint() ->
    client_endpoint(garage_config()).

%% @doc 同 client_endpoint/0，接受已解析的 garage 配置（纯函数，便于单测）。
-spec client_endpoint(term()) ->
    {ok, binary()} | {error, internal_endpoint_not_client_reachable | invalid_public_endpoint}.
client_endpoint(Cfg) when is_map(Cfg) ->
    %% endpoint 缺省与 endpoint/0 的默认对齐（bare eunit / 部分配置形态）
    Cfg1 =
        case maps:is_key(endpoint, Cfg) of
            true -> Cfg;
            false -> Cfg#{endpoint => <<"http://127.0.0.1:3900">>}
        end,
    case elib_s3_sign:client_endpoint(Cfg1) of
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
-spec client_reachable(binary()) -> boolean().
client_reachable(Endpoint) when is_binary(Endpoint) ->
    try uri_string:parse(Endpoint) of
        #{host := Host} -> reachable_host(Host);
        _ -> false
    catch
        _:_ -> false
    end.

-spec reachable_host(term()) -> boolean().
reachable_host(<<"localhost">>) ->
    true;
reachable_host(Host) when is_binary(Host), byte_size(Host) > 0 ->
    case inet:parse_address(binary_to_list(Host)) of
        {ok, _} -> true;
        {error, _} -> binary:match(Host, <<".">>) =/= nomatch
    end;
reachable_host(_) ->
    false.

%% @doc 默认（私有）bucket
-spec default_bucket() -> binary().
default_bucket() ->
    maps:get(bucket, garage_config(), <<"imboy">>).

%% @doc 按 scope 选桶：public → 公开读桶，其余 → 私有桶。
%% bucket 完全由 scope 派生，不落库（见设计文档第 6 节）。
-spec get_bucket(binary()) -> binary().
get_bucket(<<"public">>) ->
    maps:get(public_bucket, garage_config(), <<"imboy-public">>);
get_bucket(_Scope) ->
    default_bucket().

%% @doc 公开资源访问基址（如 https://s3.imboy.pub），客户端直读/可 CDN
-spec public_base_url() -> binary().
public_base_url() ->
    maps:get(public_base_url, garage_config(), <<"https://s3.imboy.pub">>).

%% @doc 由 object_key 拼接公开资源完整 URL（纯字符串，零 DB/网络）
-spec public_url_for_key(binary()) -> binary().
public_url_for_key(ObjectKey) ->
    <<(public_base_url())/binary, "/", ObjectKey/binary>>.

%% @doc 从完整存储 URL 提取 object_key（scheme://host/bucket/<key> → <key>）。
%% 群文件历史行以 file_url 完整 URL 形态出站；客户端 object_key 契约
%% （AssetsService.isObjectKey → view_url 票据签发）要求剥除 scheme/host/
%% bucket 前缀。首段非本桶（bucket/public_bucket）或解析失败返回 undefined，
%% 调用方按无 key 降级。
%% 不走 uri_string:parse：上传侧 file_url 为 raw 拼接（不做百分号编码），
%% 中文文件名等多字节路径会令 uri_string:parse 直接 exit（function_clause）。
-spec object_key_from_url(term()) -> binary() | undefined.
object_key_from_url(Url) when is_binary(Url) ->
    Segments = url_path_segments(Url),
    case Segments of
        [Bucket | KeySegments] when KeySegments =/= [] ->
            Cfg = garage_config(),
            Buckets = [
                maps:get(K, Cfg, <<>>)
             || K <- [bucket, public_bucket]
            ],
            case lists:member(Bucket, Buckets) of
                true ->
                    %% segments 以 "/" 连接，末段不带尾斜杠——与上传侧
                    %% key_prefix()/FileId/SafeName 的真实 key 形态一致
                    lists:foldl(
                        fun(Seg, Acc) -> <<Acc/binary, "/", Seg/binary>> end,
                        hd(KeySegments),
                        tl(KeySegments)
                    );
                false ->
                    undefined
            end;
        _ ->
            undefined
    end;
object_key_from_url(_) ->
    undefined.

%% @doc 剥 scheme://host[:port] 与 query/fragment，仅按 raw 字节切分出
%% 路径段（不含空段），对未编码的 UTF-8 路径安全。
url_path_segments(Url) ->
    Rest =
        case binary:split(Url, <<"://">>) of
            [_Scheme, AfterScheme] -> AfterScheme;
            _ -> Url
        end,
    AfterHost =
        case binary:split(Rest, <<"/">>) of
            [_HostPort, Path] -> Path;
            _ -> <<>>
        end,
    NoFragment =
        case binary:split(AfterHost, <<"#">>) of
            [P0 | _] -> P0;
            _ -> AfterHost
        end,
    NoQuery =
        case binary:split(NoFragment, <<"?">>) of
            [P1 | _] -> P1;
            _ -> NoFragment
        end,
    [S || S <- binary:split(NoQuery, <<"/">>, [global]), S =/= <<>>].

%% @doc 校验 Garage 配置完整性，access_key/secret_key 不得为空
-spec assert_garage_configured() -> ok.
assert_garage_configured() ->
    Cfg = garage_config(),
    case {maps:get(access_key, Cfg, <<>>), maps:get(secret_key, Cfg, <<>>)} of
        {<<>>, _} -> erlang:error({garage_not_configured, access_key_missing});
        {_, <<>>} -> erlang:error({garage_not_configured, secret_key_missing});
        _ -> ok
    end.

-spec guess_mime_type(binary()) -> binary().
guess_mime_type(FileName) ->
    case filename:extension(FileName) of
        <<".pdf">> ->
            <<"application/pdf">>;
        <<".doc">> ->
            <<"application/msword">>;
        <<".docx">> ->
            <<"application/vnd.openxmlformats-officedocument.wordprocessingml.document">>;
        <<".xls">> ->
            <<"application/vnd.ms-excel">>;
        <<".xlsx">> ->
            <<"application/vnd.openxmlformats-officedocument.spreadsheetml.sheet">>;
        <<".ppt">> ->
            <<"application/vnd.ms-powerpoint">>;
        <<".pptx">> ->
            <<"application/vnd.openxmlformats-officedocument.presentationml.presentation">>;
        <<".txt">> ->
            <<"text/plain">>;
        <<".csv">> ->
            <<"text/csv">>;
        <<".jpg">> ->
            <<"image/jpeg">>;
        <<".jpeg">> ->
            <<"image/jpeg">>;
        <<".png">> ->
            <<"image/png">>;
        <<".gif">> ->
            <<"image/gif">>;
        <<".bmp">> ->
            <<"image/bmp">>;
        <<".webp">> ->
            <<"image/webp">>;
        <<".mp4">> ->
            <<"video/mp4">>;
        <<".avi">> ->
            <<"video/x-msvideo">>;
        <<".mov">> ->
            <<"video/quicktime">>;
        <<".wmv">> ->
            <<"video/x-ms-wmv">>;
        <<".flv">> ->
            <<"video/x-flv">>;
        <<".mp3">> ->
            <<"audio/mpeg">>;
        <<".wav">> ->
            <<"audio/wav">>;
        <<".flac">> ->
            <<"audio/flac">>;
        <<".aac">> ->
            <<"audio/aac">>;
        _ ->
            <<"application/octet-stream">>
    end.
