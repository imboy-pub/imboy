-module(attach_download_logic).
%% Download URL rendering and minting for the attachment facade.
%% All restricted views recheck the existing attach_logic authorization.
-export([view_url/2, view_url_with_expiry/2, web_view_url/2, web_view_url_with_expiry/2]).
-export([download/1, download_mint/1, web_download/1]).
-include("log.hrl").

%% 下载 URL 有效期：V3 TTL 封顶（docs/architecture/attachment-s3-ttl-policy-v3
%% 冻结矩阵）——ordinary_private/group/channel/moment/talk_record/web 统一
%% 120s 上限；每次 mint/renew 重验 ACL；已签发 URL 最大剩余窗口 = 120s。
-define(GET_EXPIRES, 120).

%% ===================================================================
%% 读取鉴权 view_url/2 + authorize/2（六分支全就位）
%% ===================================================================

-spec view_url(integer(), binary()) -> {ok, binary()} | {error, forbidden}.
view_url(Uid, ObjectKey) ->
    case view_url_with_expiry(Uid, ObjectKey) of
        {ok, Url, _ExpiresAt} -> {ok, Url};
        {error, _} = Error -> Error
    end.

%% @doc V3 下载直连：view_url 的带过期形态——返回 {ok, Url, ExpiresAt}
%% （ExpiresAt = unix 秒；每次调用即一次 mint，authorize 全量重验）。
%% 受限 scope（group/channel/moment/talk_record/disk 历史行）不再签
%% 下载票据，统一改为 Backend 直签 presigned GET（B01 冻结合同 §1/§2）。
-spec view_url_with_expiry(integer(), binary()) ->
    {ok, binary(), integer()} | {error, forbidden}.
view_url_with_expiry(Uid, ObjectKey) ->
    case attachment_ds:find_by_path(ObjectKey) of
        {ok, Rec} ->
            case attach_logic:authorize(Uid, Rec) of
                true -> authorized_mint_view(Rec, ObjectKey);
                false -> maybe_wait_for_group_projection(
                    Uid, ObjectKey, Rec, fun authorized_mint_view/2
                )
            end;
        {error, not_found} ->
            {error, forbidden};
        {error, Reason} ->
            %% fail-closed：归属查询失败时拒绝签发（不降级放行），
            %% 避免存储/DB 故障成为越权下载入口。
            ?ERROR_LOG([
                "attach_logic:view_url lookup failed (deny), uid=",
                Uid,
                " key=",
                ObjectKey,
                " reason=",
                Reason
            ]),
            {error, forbidden}
    end.

%% Web never treats a legacy record URL as a trusted Garage location.
%% Reuse the same authorization and frozen location as the Native view path.
web_view_url(Uid, ObjectKey) ->
    case web_view_url_with_expiry(Uid, ObjectKey) of
        {ok, Url, _ExpiresAt} -> {ok, Url};
        {error, _} = Error -> Error
    end.

%% @doc V3 下载直连（Web 面）：每次调用 = 一次 mint（authorize 全量重验）。
%% 受限 scope 不再签 web 票据 → 直签 presigned GET（120s，客户端 endpoint）。
-spec web_view_url_with_expiry(integer(), binary()) ->
    {ok, binary(), integer()} | {error, forbidden}.
web_view_url_with_expiry(Uid, ObjectKey) ->
    case attachment_ds:find_by_path(ObjectKey) of
        {ok, Rec} ->
            case attach_logic:authorize(Uid, Rec) of
                true -> web_authorized_mint(Rec, ObjectKey);
                false -> maybe_wait_for_group_projection(
                    Uid, ObjectKey, Rec, fun web_authorized_mint/2
                )
            end;
        _ ->
            {error, forbidden}
    end.

%% A live Journal message can arrive just before its PG anchor transaction
%% commits. One short wait is only a hint, never an authorization decision.
%% Each DB call is independent; no transaction/connection is held by the wait.
maybe_wait_for_group_projection(
    Uid,
    Key,
    #{
        <<"id">> := Id,
        <<"path">> := Key,
        <<"scope">> := <<"group">>,
        <<"scope_ref">> := ScopeRef,
        <<"status">> := 1,
        <<"lifecycle_state">> := <<"live">>,
        <<"anchor_conv_seq">> := null,
        <<"group_file_id">> := null
    },
    Mint
) when is_integer(Id), Id > 0, is_binary(ScopeRef), ScopeRef =/= <<>> ->
    case attachment_ds:group_view_projection_state(Key, Id, ScopeRef, Uid) of
        pending ->
            timer:sleep(500),
            retry_group_view(Uid, Key, Id, ScopeRef, Mint);
        committed ->
            %% Anchor committed after the initial lookup/denial.
            retry_group_view(Uid, Key, Id, ScopeRef, Mint);
        _ ->
            {error, forbidden}
    end;
maybe_wait_for_group_projection(_, _, _, _) ->
    {error, forbidden}.

retry_group_view(Uid, Key, Id, ScopeRef, Mint) ->
    case attachment_ds:find_by_path(Key) of
        {ok, #{
            <<"id">> := Id,
            <<"path">> := Key,
            <<"scope">> := <<"group">>,
            <<"scope_ref">> := ScopeRef,
            <<"status">> := 1,
            <<"lifecycle_state">> := <<"live">>,
            <<"group_file_id">> := null,
            <<"anchor_conv_seq">> := Seq
        } = Current} when is_integer(Seq), Seq > 0 ->
            case attach_logic:authorize(Uid, Current) of
                true -> Mint(Current, Key);
                false -> {error, forbidden}
            end;
        _ -> {error, forbidden}
    end.

web_authorized_mint(
    #{<<"storage_driver">> := <<"garage">>, <<"scope">> := Scope} = Rec, Key
) when
    Scope =:= <<"group">>;
    Scope =:= <<"channel">>;
    Scope =:= <<"moment">>;
    Scope =:= <<"talk_record">>
->
    case trusted_frozen_garage(Key, Rec) of
        {ok, Frozen} ->
            case attachment_client_presign:presign_frozen(Frozen, ?GET_EXPIRES) of
                {ok, Url, ExpiresAt} -> {ok, Url, ExpiresAt};
                {error, _} -> {error, forbidden}
            end;
        _ ->
            {error, forbidden}
    end;
web_authorized_mint(#{<<"storage_driver">> := <<"garage">>} = Rec, Key) ->
    case attachment_storage:frozen_location(Key, Rec) of
        {ok, #{
            driver := garage,
            container := Bucket,
            key := PhysicalKey,
            garage_config := Cfg
        }} ->
            case elib_s3_sign:client_endpoint(Cfg) of
                {ok, Endpoint} ->
                    Url = elib_s3_sign:presign_url_at(
                        <<"GET">>,
                        Endpoint,
                        Bucket,
                        PhysicalKey,
                        <<>>,
                        calendar:universal_time(),
                        ?GET_EXPIRES,
                        Cfg
                    ),
                    case web_attachment_targets:resolve_garage(Url, Bucket, PhysicalKey) of
                        {ok, _} -> {ok, Url, mint_expires_at()};
                        {error, _} = Error -> Error
                    end;
                _ ->
                    {error, forbidden}
            end;
        _ ->
            {error, forbidden}
    end;
web_authorized_mint(_, _) ->
    {error, forbidden}.

%% Called by edge for every Web GET/HEAD. Never fall back to a legacy URL.
web_download(Ticket) ->
    case attachment_download_ticket:verify_web(Ticket, config_ds:env(jwt_key, <<>>)) of
        {ok, Uid, Key} ->
            case attachment_ds:find_by_path(Key) of
                {ok, #{<<"storage_driver">> := <<"garage">>} = Rec} ->
                    case attach_logic:authorize(Uid, Rec) of
                        true ->
                            case trusted_frozen_garage(Key, Rec) of
                                {ok, Frozen} ->
                                    attachment_storage_garage:presign_snapshot(
                                        Frozen, ?GET_EXPIRES
                                    );
                                _ ->
                                    {error, forbidden}
                            end;
                        false ->
                            {error, forbidden}
                    end;
                _ ->
                    {error, forbidden}
            end;
        _ ->
            {error, forbidden}
    end.

trusted_frozen_garage(Key, Rec) ->
    case attachment_storage:frozen_location(Key, Rec) of
        {ok,
            #{
                driver := garage,
                container := Bucket,
                key := PhysicalKey,
                garage_config := Cfg
            } = Frozen} ->
            case elib_s3_sign:client_endpoint(Cfg) of
                {ok, Endpoint} ->
                    case web_attachment_targets:matches_garage(Endpoint, Bucket, PhysicalKey) of
                        true -> {ok, Frozen};
                        false -> {error, forbidden}
                    end;
                _ ->
                    {error, forbidden}
            end;
        _ ->
            {error, forbidden}
    end.

%% Group/channel/moment URLs are checked again on every HTTP read.
%% talk_record（T06/DESIGN §10.3 回听行）：同样逐次续票重验撤销版本——
%% 记录撤权/删除后票据续签即失败，不签发长期直读地址。
%% V3：受限 scope 不再签下载票据（content 票据兑换入口保留为排空窗口
%% 兼容路径），统一 Backend 直签 presigned GET（每次调用=一次 mint）。
authorized_mint_view(#{<<"storage_driver">> := <<"disk">>}, _ObjectKey) ->
    %% disk 历史行：边缘只承载 S3 → 直签链同样隐藏拒绝（V3-20 后不存在）。
    {error, forbidden};
authorized_mint_view(Rec, ObjectKey) ->
    client_mint_view(Rec, ObjectKey).

%% @doc authorize 通过后的直签 mint：garage 冻结位置 → 客户端 endpoint
%% presigned GET；public 资源 → 公开 URL；legacy fastdfs → 既有存储 URL；
%% 其余（旧桶形态）→ elib_oss 公开 endpoint presign。统一 {ok, Url, Exp}。
client_mint_view(#{<<"storage_driver">> := <<"garage">>} = Rec, Key) ->
    case attachment_storage:frozen_location(Key, Rec) of
        {ok, #{driver := garage} = Location} ->
            case attachment_client_presign:presign_frozen(Location, ?GET_EXPIRES) of
                {ok, Url, ExpiresAt} -> {ok, Url, ExpiresAt};
                {error, _} -> {error, forbidden}
            end;
        _ ->
            {error, forbidden}
    end;
client_mint_view(#{<<"scope">> := <<"public">>}, <<"u", _/binary>> = ObjectKey) ->
    {ok, elib_oss:public_url_for_key(ObjectKey), mint_expires_at()};
client_mint_view(Rec, <<"/", _/binary>> = ObjectKey) ->
    %% 旧 go-fastdfs 历史附件：path 以 / 开头，非 Garage object_key。
    Url =
        case maps:get(<<"url">>, Rec, null) of
            null -> ObjectKey;
            <<>> -> ObjectKey;
            U -> U
        end,
    {ok, Url, mint_expires_at()};
client_mint_view(Rec, ObjectKey) ->
    Scope = maps:get(<<"scope">>, Rec, <<"private">>),
    Bucket = elib_oss:get_bucket(Scope),
    case elib_oss:presign_get_for_key(Bucket, ObjectKey, ?GET_EXPIRES) of
        {ok, Url} -> {ok, Url, mint_expires_at()};
        %% A5-P03-2：endpoint 非客户端可达 → 与兄弟分支同口径隐藏拒绝。
        {error, _} -> {error, forbidden}
    end.

%% 公开 URL / legacy URL 无签名过期概念；expires_at 给出统一的重新 mint
%% 节拍上限（与受限 mint 同 TTL，客户端按先到先失效处理）。
mint_expires_at() -> erlang:system_time(second) + ?GET_EXPIRES.

%% V3 下载直连：票据兑换 = 一次 mint（B01 合同 §2——旧 ticket 兑换语义
%% 保留为排空窗口兼容路径：verify 票据 + 当前 ACL 全量重验 + 直签
%% presigned GET，TTL=ordinary 120s）。Edge authorize 回调继续走
%% download/1（内部签名，B13 才随 Edge 退役）。
download_mint(Ticket) ->
    case attachment_download_ticket:verify(Ticket, config_ds:env(jwt_key, <<>>)) of
        {ok, Uid, ObjectKey} -> download_mint_authorized(Uid, ObjectKey);
        _ -> {error, forbidden}
    end.

download_mint_authorized(Uid, ObjectKey) ->
    case attachment_ds:find_by_path(ObjectKey) of
        {ok, Rec} ->
            case attach_logic:authorize(Uid, Rec) of
                true -> authorized_mint_view(Rec, ObjectKey);
                false -> {error, forbidden}
            end;
        _ ->
            {error, forbidden}
    end.

download(Ticket) ->
    case attachment_download_ticket:verify(Ticket, config_ds:env(jwt_key, <<>>)) of
        {ok, Uid, ObjectKey} -> download_authorized(Uid, ObjectKey);
        _ -> {error, forbidden}
    end.

download_authorized(Uid, ObjectKey) ->
    case attachment_ds:find_by_path(ObjectKey) of
        {ok, Rec} ->
            case attach_logic:authorize(Uid, Rec) of
                true -> download_target(Rec, ObjectKey);
                false -> {error, forbidden}
            end;
        _ ->
            {error, forbidden}
    end.
download_target(#{<<"storage_driver">> := <<"disk">>} = Rec, Key) ->
    case attachment_storage:frozen_location(Key, Rec) of
        {ok, I} when is_map(I) -> {ok, {disk, I}};
        _ -> {error, forbidden}
    end;
download_target(Rec, Key) ->
    sign_view(Rec, Key).

%% @doc 鉴权通过后出 URL：public 直读公开 URL（不签名），受限资源签短时 GET。
-spec sign_view(map(), binary()) -> {ok, binary()} | {error, forbidden}.
sign_view(#{<<"storage_driver">> := <<"garage">>} = Rec, Key) ->
    case attachment_storage:frozen_location(Key, Rec) of
        {ok, I} when is_map(I) -> attachment_storage_garage:presign_snapshot(I, ?GET_EXPIRES);
        _ -> {error, forbidden}
    end;
sign_view(#{<<"scope">> := <<"public">>}, <<"u", _/binary>> = ObjectKey) ->
    {ok, elib_oss:public_url_for_key(ObjectKey)};
sign_view(Rec, <<"/", _/binary>> = ObjectKey) ->
    %% 旧 go-fastdfs 历史附件：path 以 / 开头，非 Garage object_key（Garage key 恒为 u<Uid>/）。
    %% Garage 无此对象，签 GET 必 404 → 回退返回存储 url（经 nginx 反代可达）；
    %% url 缺失则用 path 本身（相对 fastdfs URL）。
    Url =
        case maps:get(<<"url">>, Rec, null) of
            null -> ObjectKey;
            <<>> -> ObjectKey;
            U -> U
        end,
    {ok, Url};
sign_view(Rec, ObjectKey) ->
    Scope = maps:get(<<"scope">>, Rec, <<"private">>),
    Bucket = elib_oss:get_bucket(Scope),
    case elib_oss:presign_get_for_key(Bucket, ObjectKey, ?GET_EXPIRES) of
        {ok, Url} -> {ok, Url};
        %% A5-P03-2：endpoint 非客户端可达 → fail-closed（download 链错误口径）。
        {error, _} -> {error, forbidden}
    end.
