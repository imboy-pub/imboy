%%% @doc EB-03R P13 + P12：`eb_asset_port` 的**唯一装配实现**。
%%%
%%% 依据：R0-5——`eb_infra_ports:resolve(asset)` 实测返回
%%% `{error, {not_implemented_yet, asset}}`，而 `eb_asset_port` 契约早已冻结；
%%% 本模块让装配与契约对齐（A11 的装配证据：`resolve(asset)` 返回**模块**）。
%%%
%%% ## 两半职责
%%%
%%%   * **object-store 三件**（`put_private/3` / `stream_content/3` / `delete_private/3`）：
%%%     默认经 Garage adapter 实现；本地替身须显式选择；对象 key 只由实现派生
%%%     （`eb_pg_asset_meta:object_key/3`），调用方拿不到 key / bucket / endpoint / 链接。
%%%   * **metadata 生命周期**（`insert_asset/3` / `fetch_asset/3` / `confirm_asset/3` /
%%%     `cleanup_asset/3`）：下沉到 `eb_pg_asset_meta`（PG）。
%%%
%%% ## 作用域（A11-2）
%%%
%%% 每次调用都先用**请求自己的** `(OrgId, WorkspaceId)` 去取元数据：
%%%   * 元数据不存在或不属于该租户 ⇒ `{error, not_found}`（不区分「不存在」与「不是你的」）；
%%%   * 对象 key 由同一对租户键派生 ⇒ 跨 Org 的同 id 资产必然落在不同 key；
%%%   * 替身 adapter 还会独立校验 key 的租户前缀（`out_of_scope`）——纵深两道。
%%%
%%% ## 错误传播（A11-3）
%%%
%%% 任何底层失败（对象不存在 / payload 非法 / 作用域不符 / SQL 守卫拒绝）都映射为
%%% `{error, Reason}` 元组，**不得静默返回 `{ok, _}`**。
%%%
%%% ## 边界声明
%%%
%%% 生产默认 Garage；测试通过 eb_asset_object_store=stub 显式选择替身。
%%% 实际验收须区分替身合同、真实存储与完整附件旅程。
-module(eb_asset_store).

-moduledoc "eb_asset_port 的唯一装配实现（EB-03R P13 + P12）。".
-behaviour(eb_asset_port).
-behaviour(eb_edge_asset_port).

-include_lib("epgsql/include/epgsql.hrl").

-export([
    put_private/3,
    stream_content/3,
    stream_content_chunked/3,
    check_download/3,
    presign_download/3,
    presign_download_client/3,
    head_content/3,
    delete_private/3,
    insert_asset/3,
    fetch_asset/3,
    confirm_asset/3,
    cleanup_asset/3,
    cleanup_pending_private/5,
    scope_key/3,
    fetch_session/3,
    session_by_client_id/3,
    renew_session/4,
    register_session/6,
    register_direct_session/6,
    bind_direct/8,
    direct_proof/3,
    direct_session_row/1
]).

%% @doc 由作用域派生对象 key（与元数据 `object_key` 同源，单一真源）。
-spec scope_key(integer(), integer(), integer()) -> binary().
scope_key(OrgId, WorkspaceId, AssetId) ->
    eb_pg_asset_meta:object_key(OrgId, WorkspaceId, AssetId).

%% @doc 先原子预留资产记录，再落企业私有对象（status = `pending_confirm`）。
%%
%% `Descriptor` 必含 `id` / `object_hash` / `payload`（bytes）；可选 `mime` /
%% `size_bytes` / `key_version` / `retain_until` / `conversation_id` / `message_id` /
%% `business_identity_id` / `uploaded_by_user_id`。返回摘要**不含** key / 链接。
-spec put_private(integer(), integer(), map()) -> {ok, map()} | {error, term()}.
put_private(OrgId, WorkspaceId, Descriptor) when is_map(Descriptor) ->
    with_object_store(fun(ObjectStore) ->
        eb_pg_exec:with_tenant(OrgId, WorkspaceId, fun() ->
            case {maps:get(id, Descriptor, undefined), maps:get(payload, Descriptor, undefined)} of
                {Id, _} when not is_integer(Id) -> {error, invalid_descriptor};
                {_, Payload} -> put_payload(OrgId, WorkspaceId, Descriptor, Payload, ObjectStore)
            end
        end)
    end);
put_private(_OrgId, _WorkspaceId, _Descriptor) ->
    {error, invalid_descriptor}.

put_payload(OrgId, WorkspaceId, Descriptor, Payload, ObjectStore) ->
    case upload_size(Payload) of
        invalid -> {error, {object_store, invalid_payload}};
        0 -> {error, {object_store, empty_payload}};
        _ -> reserve_and_put(OrgId, WorkspaceId, Descriptor, Payload, ObjectStore)
    end.

upload_size(B) when is_binary(B) -> byte_size(B);
upload_size({upload_spool, Fh, N, H}) when is_pid(Fh), is_integer(N), N >= 0, is_binary(H) -> N;
upload_size(_) -> invalid.

recheck_put(Meta, Identity) ->
    case maps:get(recheck, Meta, undefined) of
        F when is_function(F, 1) -> F(Identity);
        undefined -> ok
    end.

reserve_and_put(OrgId, WorkspaceId, Descriptor, Payload, ObjectStore) ->
    Size =
        case maps:get(size_bytes, Descriptor, undefined) of
            N when is_integer(N) -> N;
            _ -> upload_size(Payload)
        end,
    D = Descriptor#{size_bytes => Size},
    Reservation =
        case maps:get(upload_subject, D, undefined) of
            Subject when is_map(Subject) ->
                eb_pg_asset_meta:reserve_registered_put(OrgId, WorkspaceId, D);
            _ ->
                eb_pg_asset_meta:insert_asset(OrgId, WorkspaceId, D)
        end,
    case Reservation of
        {ok, Row} ->
            %% V5.5（02 §15）：Descriptor 可携带冻结签名 Context
            %% （绝对 issued_at/expires_at），经 Meta 端到端传到对象适配器；
            %% 无 Context 的调用方（非 V5）保持原 Meta 形状。
            Meta0 = maps:with([mime, size_bytes], Row),
            Meta =
                case maps:get(signature_context, Descriptor, undefined) of
                    Ctx when is_map(Ctx) -> Meta0#{signature_context => Ctx};
                    _ -> Meta0
                end,
            CheckedMeta =
                case maps:get(upload_subject, D, undefined) of
                    Subject0 when is_map(Subject0) ->
                        Meta#{
                            recheck => fun(Identity) ->
                                eb_pg_asset_meta:recheck_registered_put(
                                    OrgId, WorkspaceId, D, Identity
                                )
                            end
                        };
                    _ ->
                        Meta
                end,
            write_reserved(Row, Payload, CheckedMeta, ObjectStore);
        {error, _} = Error ->
            Error
    end.

write_reserved(Row, Payload, Meta, ObjectStore) ->
    case put_reserved(ObjectStore, Row, Payload, Meta) of
        ok ->
            {ok, #{
                asset_id => maps:get(id, Row),
                status => maps:get(status, Row),
                storage_ref => maps:get(object_key, Row),
                size_bytes => maps:get(size_bytes, Row)
            }};
        {error, Reason} ->
            %% A failed/uncertain write keeps its reserved pending row for bounded cleanup.
            %% Never replay over, or delete, an object owned by an earlier upload.
            {error, {object_store, Reason}}
    end.

%% @doc 鉴权代理取流：返回**流句柄**（不透明），绝不返回链接或 key。
%%
%% 每次调用都重新按请求自己的 `(OrgId, WorkspaceId)` 取元数据（逐请求鉴权的落点）；
%% 跨 Org / 已 deleted 一律 `{error, not_found}`。
-spec stream_content(integer(), integer(), integer()) -> {ok, term()} | {error, term()}.
stream_content(OrgId, WorkspaceId, AssetId) ->
    eb_pg_exec:with_tenant(OrgId, WorkspaceId, fun() ->
        case eb_pg_asset_meta:fetch_asset(OrgId, WorkspaceId, AssetId) of
            {ok, Row} ->
                case maps:get(status, Row, undefined) of
                    deleted ->
                        {error, not_found};
                    _Other ->
                        read_object(OrgId, WorkspaceId, AssetId, Row)
                end;
            {error, _} = Err ->
                Err
        end
    end).

read_object(OrgId, WorkspaceId, _AssetId, Row) ->
    with_object_store(fun(ObjectStore) ->
        Result =
            case ObjectStore of
                eb_asset_object_stub ->
                    ObjectStore:get(
                        maps:get(object_key, Row), eb_pg_asset_meta:key_prefix(OrgId, WorkspaceId)
                    );
                _ ->
                    read_frozen(Row)
            end,
        case Result of
            {ok, #{bytes := Bytes}} -> {ok, {content_stream, Bytes}};
            {error, Reason} -> {error, {object_store, Reason}}
        end
    end).

%% direct-v1（step-15，协议 §7）：企业 content 受控流式读——正文不整读进
%% BEAM；物理 winner 键解析沿 step-4 reader 兼容（frozen_location）；Range
%% 分块经受控读注入器（416→eof 合同），HEAD 语义由调用方以 size 呈现。
%% 历史行（legacy_unknown/无物理键）回退既有全量 read_frozen（兼容不变）。
-spec stream_content_chunked(integer(), integer(), integer()) ->
    {ok, #{
        read_fun := fun((non_neg_integer(), non_neg_integer()) -> {ok, binary()} | eof),
        size := non_neg_integer(),
        mime => binary()
    }}
    | {error, term()}
    | {fallback_full, term()}.
stream_content_chunked(OrgId, WorkspaceId, AssetId) ->
    eb_pg_exec:with_tenant(OrgId, WorkspaceId, fun() ->
        case eb_pg_asset_meta:fetch_asset(OrgId, WorkspaceId, AssetId) of
            {ok, Row} ->
                case maps:get(status, Row, undefined) of
                    deleted ->
                        {error, not_found};
                    _Other ->
                        case location(Row) of
                            {ok,
                                #{
                                    driver := garage,
                                    namespace := Ns,
                                    container := Container,
                                    key := Key
                                } = I} ->
                                case attachment_storage_garage:head_bounded(Ns, Container, Key) of
                                    {ok, #{size := Size}} ->
                                        {ok, #{
                                            read_fun =>
                                                eb_asset_direct:read_fun_from_snapshot(I),
                                            size => Size,
                                            mime => maps:get(
                                                mime,
                                                Row,
                                                <<"application/octet-stream">>
                                            )
                                        }};
                                    {error, not_found} ->
                                        {error, not_found};
                                    {error, R} ->
                                        {error, {object_store, R}}
                                end;
                            _ ->
                                %% 历史位置/非 garage：回退全量（兼容不变）
                                {fallback_full, read_object(OrgId, WorkspaceId, AssetId, Row)}
                        end
                end;
            {error, _} = Err ->
                Err
        end
    end).

%% @doc V3-17（G17）：精确 winner 的**位置解析**——正文读链切边缘后的
%% BEAM 侧唯一定位入口。与 stream_content 的差异：
%%   * 不读字节（BEAM=0 正文合同），只经 frozen_location 解析物理 winner；
%%   * status 门同 stream_content（deleted → not_found；pending 保持原语义
%%     由调用方 status_gate 把关，本函数仅拦 deleted）；
%%   * 非 garage（disk/stub/legacy）位置 fail-closed：
%%     {error, location_unverified}——边缘只承载 S3，不回退 BEAM 兜底。
-spec check_download(integer(), integer(), integer()) -> ok | {error, term()}.
check_download(OrgId, WorkspaceId, AssetId) ->
    case download_location(OrgId, WorkspaceId, AssetId) of
        {ok, _} -> ok;
        {error, _} = Error -> Error
    end.

%% Confirm uses the frozen location and a byte digest from the isolated worker.
%% The caller receives only the verified length, without storage location details.
-spec head_content(integer(), integer(), integer()) ->
    {ok, #{size := non_neg_integer()}} | {error, term()}.
head_content(OrgId, WorkspaceId, AssetId) ->
    case verified_content_location(OrgId, WorkspaceId, AssetId) of
        {ok, Sha, ExpectedSize, Location} ->
            verify_content_size_and_hash(Location, Sha, ExpectedSize);
        {error, _} = Error ->
            Error
    end.

verified_content_location(OrgId, WorkspaceId, AssetId) ->
    eb_pg_exec:with_tenant(OrgId, WorkspaceId, fun() ->
        case eb_pg_asset_meta:fetch_asset(OrgId, WorkspaceId, AssetId) of
            {ok, #{status := deleted}} ->
                {error, not_found};
            {ok, Row = #{object_hash := Sha, size_bytes := ExpectedSize}} ->
                case download_snapshot(Row) of
                    {ok, #{driver := garage} = Location} -> {ok, Sha, ExpectedSize, Location};
                    _ -> {error, location_unverified}
                end;
            {error, _} = Error ->
                Error;
            _ ->
                {error, location_unverified}
        end
    end).

verify_content_size_and_hash(Location, Sha, ExpectedSize) ->
    case attachment_storage_garage:head_bounded(Location) of
        {ok, #{size := Size}} when Size =:= ExpectedSize ->
            case attachment_worker_port:verify_location(Location, Sha, Size) of
                ok -> {ok, #{size => Size}};
                {error, Reason} -> {error, {object_store, Reason}}
            end;
        {ok, #{size := OtherSize}} ->
            {error, {size_mismatch, ExpectedSize, OtherSize}};
        {error, not_found} ->
            {error, not_found};
        {error, Reason} ->
            {error, {object_store, Reason}}
    end.

-spec presign_download(integer(), integer(), integer()) -> {ok, binary()} | {error, term()}.
presign_download(OrgId, WorkspaceId, AssetId) ->
    case download_location(OrgId, WorkspaceId, AssetId) of
        %% V3 TTL 封顶：EB presign 60s（冻结矩阵 eb/seat/visitor 档上限）。
        {ok, Identity} -> attachment_storage_garage:presign_snapshot(Identity, 60);
        {error, Reason} -> {error, {object_unreadable, Reason}}
    end.

%% V3 下载直连：同一 download_location 解析 → 客户端 endpoint 直签
%% （60s，eb/seat/visitor 档上限），返回合同信封 {url, expires_at, method}。
%% 调用方必须已重验 ACL。
-spec presign_download_client(integer(), integer(), integer()) ->
    {ok, map()} | {error, term()}.
presign_download_client(OrgId, WorkspaceId, AssetId) ->
    case download_location(OrgId, WorkspaceId, AssetId) of
        {ok, Identity} ->
            case attachment_client_presign:mint_frozen(Identity, 60) of
                {ok, Envelope} -> {ok, Envelope};
                {error, _} -> {error, {object_unreadable, location_unverified}}
            end;
        {error, Reason} ->
            {error, {object_unreadable, Reason}}
    end.

-spec download_location(integer(), integer(), integer()) ->
    {ok, #{
        driver := garage,
        key := binary(),
        container := binary(),
        namespace := binary(),
        endpoint := binary(),
        garage_config := map(),
        _ => _
    }}
    | {error, term()}.
download_location(OrgId, WorkspaceId, AssetId) ->
    eb_pg_exec:with_tenant(OrgId, WorkspaceId, fun() ->
        case eb_pg_asset_meta:fetch_asset(OrgId, WorkspaceId, AssetId) of
            {ok, Row = #{status := Status}} when Status =/= deleted ->
                case download_snapshot(Row) of
                    {ok, #{driver := garage} = I} -> {ok, I};
                    _ -> {error, location_unverified}
                end;
            {ok, #{status := deleted}} ->
                {error, not_found};
            {ok, Row} ->
                %% status 字段缺省（历史行）：位置解析照常，状态门由调用方裁决
                case download_snapshot(Row) of
                    {ok, #{driver := garage} = I} -> {ok, I};
                    _ -> {error, location_unverified}
                end;
            {error, _} = Err ->
                Err
        end
    end).

%% Active direct assets have already passed the EB binding gate. Their
%% business key is logical; only the verified ordinary attachment has the bytes.
download_snapshot(#{
    upload_protocol := <<"direct-v1">>,
    object_key := Key,
    object_hash := Hash,
    size_bytes := Size,
    mime := Mime,
    storage_driver := Driver,
    storage_namespace := Namespace,
    storage_container := Bucket,
    storage_locator_sha256 := Digest
}) ->
    case eb_pg_asset_meta:direct_session_row(Key) of
        {ok,
            #{
                <<"file_hash256">> := Hash,
                <<"size">> := Size,
                <<"mime_type">> := Mime,
                <<"storage_driver">> := Driver,
                <<"storage_namespace">> := Namespace,
                <<"storage_container">> := Bucket,
                <<"storage_locator_sha256">> := Digest,
                <<"storage_physical_key">> := Physical
            } = Winner} when
            is_binary(Physical), byte_size(Physical) > 0
        ->
            attachment_storage:frozen_location(Key, Winner);
        _ ->
            {error, location_unverified}
    end;
download_snapshot(#{upload_protocol := <<"direct-v1">>}) ->
    {error, location_unverified};
download_snapshot(Row) ->
    location(Row).

put_reserved(eb_asset_object_stub = Store, Row, Payload, Meta) ->
    Store:put(maps:get(object_key, Row), Payload, Meta);
put_reserved(_, Row, Payload, Meta) ->
    case location(Row) of
        {ok, #{driver := disk}} ->
            %% V3-20 退役：disk root fail-closed（不落盘、不回退）。
            {error, disk_driver_retired};
        {ok, #{driver := garage} = I} ->
            case recheck_put(Meta, I) of
                ok ->
                    attachment_storage_garage:put_snapshot(
                        I, Payload, maps:get(mime, Meta), maps:get(signature_context, Meta, #{})
                    );
                Error ->
                    Error
            end;
        {ok, legacy_unknown} ->
            {error, historical_location_unverified};
        {error, _} = Error ->
            Error
    end.

read_frozen(Row) ->
    case location(Row) of
        {ok, #{driver := Driver} = I} ->
            Mod = attachment_storage:driver_module(atom_to_binary(Driver)),
            %% Verify the physical revision around GET, including same-size
            %% replacements. Confirm must not accept bytes from a stale read.
            %% GET 前后核对物理版本（含同大小替换），确认不得接受过时读取。
            case attachment_storage:head_snapshot(I) of
                {ok, Before} ->
                    case Mod:read_snapshot(I) of
                        {ok, B} ->
                            case attachment_storage:head_snapshot(I) of
                                {ok, Before} -> {ok, #{bytes => B}};
                                {ok, _Changed} -> {error, object_changed_during_read};
                                Error -> Error
                            end;
                        Error ->
                            Error
                    end;
                Error ->
                    Error
            end;
        {ok, legacy_unknown} ->
            case maps:get(status, Row) of
                active ->
                    eb_asset_object_garage:get(
                        maps:get(object_key, Row),
                        eb_pg_asset_meta:key_prefix(
                            maps:get(organization_id, Row), maps:get(workspace_id, Row)
                        )
                    );
                _ ->
                    {error, historical_location_unverified}
            end;
        {error, _} = Error ->
            Error
    end.

location(Row) ->
    Frozen = maps:from_list([
        {
            atom_to_binary(K),
            case maps:get(K, Row, undefined) of
                undefined -> null;
                V -> V
            end
        }
     || K <- [
            storage_driver,
            storage_namespace,
            storage_container,
            storage_locator_sha256,
            storage_physical_key
        ]
    ]),
    attachment_storage:frozen_location(maps:get(object_key, Row), Frozen#{
        <<"mime_type">> => maps:get(mime, Row, <<"application/octet-stream">>)
    }).

%% @doc 仅由 Org policy 触发；不是 uploader 可自主决定的动作。
%% W4-01 入口收口（02 §4）：不再直接删对象——发企业域删除意图
%% （fn_v5_intent_eb_delete 锁后复核 lifecycle/retain/hold/队列查重；
%% 身份缺失 → blocked job 明示，迁移 186），字节由队列 Worker 删；
%% 消息保留期内的资产拒绝（23510→intent_conflict，消息保留权威优先）。
-spec delete_private(integer(), integer(), integer()) -> ok | {error, term()}.
delete_private(OrgId, WorkspaceId, AssetId) ->
    eb_pg_exec:with_tenant(OrgId, WorkspaceId, fun() ->
        elib_pg:with_tx(fun(Conn) ->
            case
                elib_pg:query(
                    Conn,
                    <<"SELECT fn_v5_intent_eb_delete($1,$2,$3,'org policy private delete')">>,
                    [OrgId, WorkspaceId, AssetId]
                )
            of
                {ok, _} ->
                    ok;
                {error, #error{code = <<"23505">>}} ->
                    %% job 已在队列：意图已存在即达成目的
                    ok;
                {error, #error{code = <<"23510">>}} ->
                    {error, intent_conflict};
                {error, #error{code = <<"P0002">>}} ->
                    {error, not_found};
                {error, Reason} ->
                    {error, Reason}
            end
        end)
    end).

%% @doc metadata-only 登记（对象已由受控通道就位时使用）。
-spec insert_asset(integer(), integer(), map()) -> {ok, map()} | {error, term()}.
insert_asset(OrgId, WorkspaceId, Descriptor) ->
    eb_pg_asset_meta:insert_asset(OrgId, WorkspaceId, Descriptor).

%% @doc 读取资产元数据。
-spec fetch_asset(integer(), integer(), integer()) -> {ok, map()} | {error, term()}.
fetch_asset(OrgId, WorkspaceId, AssetId) ->
    eb_pg_asset_meta:fetch_asset(OrgId, WorkspaceId, AssetId).

%% @doc 确认资产（pending_confirm → active）。
-spec confirm_asset(integer(), integer(), integer()) -> {ok, map()} | {error, term()}.
confirm_asset(OrgId, WorkspaceId, AssetId) ->
    eb_pg_asset_meta:confirm_asset(OrgId, WorkspaceId, AssetId).

%% @doc 回收资产元数据（→ deleted）。
-spec cleanup_asset(integer(), integer(), integer()) -> ok | {error, term()}.
cleanup_asset(OrgId, WorkspaceId, AssetId) ->
    eb_pg_asset_meta:cleanup_asset(OrgId, WorkspaceId, AssetId).

with_object_store(Fun) ->
    case application:get_env(imboy, eb_asset_object_store, garage) of
        garage -> Fun(eb_asset_object_garage);
        stub -> Fun(eb_asset_object_stub);
        _ -> {error, invalid_object_store}
    end.

cleanup_pending_private(Org, Ws, Id, Now, Ttl) when
    is_integer(Org), is_integer(Ws), is_integer(Id), is_integer(Now), is_integer(Ttl), Ttl >= 0
->
    case eb_pg_asset_meta:fetch_asset(Org, Ws, Id) of
        {ok, #{status := deleted, pending_object_delete := true, object_key := Key}} ->
            delete_pending_object(Org, Ws, Id, Key);
        {ok, #{status := pending_confirm}} ->
            case eb_pg_asset_meta:claim_pending_cleanup(Org, Ws, Id, Now, Ttl) of
                {ok, Key} -> delete_pending_object(Org, Ws, Id, Key);
                {error, _} = Err -> Err
            end;
        {ok, _} ->
            {error, not_eligible};
        {error, _} = Err ->
            Err
    end;
cleanup_pending_private(_, _, _, _, _) ->
    {error, invalid_cleanup_scope}.

%% W4-01 入口收口（02 §4）：pending 字节回收不再直接删对象——发企业域
%% 删除意图（fn_v5_intent_eb_delete：lifecycle→delete_intent + queue job
%% + 审计；资格 claim CAS 已预检，fn 锁内再复核；身份缺失 → blocked job
%% 明示，迁移 186），字节仅由携带冻结位置快照的队列 Worker 删除。
%% finish 与 fn 同事务同连接：fn 已持该行锁，跨连接 finish 会自等锁超时。
delete_pending_object(Org, Ws, Id, _Key) ->
    elib_pg:with_tx(fun(Conn) ->
        case
            elib_pg:query(
                Conn,
                <<"SELECT fn_v5_intent_eb_delete($1,$2,$3,'pending cleanup')">>,
                [Org, Ws, Id]
            )
        of
            {ok, _} ->
                %% job 已在队列（幂等重放）也照常收口 metadata 终态
                case eb_pg_asset_meta:finish_pending_cleanup_tx(Conn, Org, Ws, Id) of
                    ok -> ok;
                    {error, Reason} -> {error, Reason}
                end;
            {error, Reason} ->
                {error, {intent_failed, Reason}}
        end
    end).

fetch_session(Org, Ws, Id) -> eb_pg_asset_meta:v5_session(Org, Ws, Id).
session_by_client_id(Org, Ws, Cid) -> eb_pg_asset_meta:v5_session_by_cid(Org, Ws, Cid).
renew_session(Org, Ws, Id, Expiry) -> eb_pg_asset_meta:renew_v5(Org, Ws, Id, Expiry).
register_session(Org, Ws, Descriptor, Cid, Registration, Window) ->
    eb_pg_asset_meta:register_session_v5(Org, Ws, Descriptor, Cid, Registration, Window).

register_direct_session(Org, Ws, Descriptor, Cid, Registration, Window) ->
    eb_pg_asset_meta:register_direct_session_v5(Org, Ws, Descriptor, Cid, Registration, Window).

bind_direct(Org, Ws, Asset, Subject, Fence, ReceiptSha, RulesetSha, Expiry) ->
    eb_pg_asset_meta:bind_direct(Org, Ws, Asset, Subject, Fence, ReceiptSha, RulesetSha, Expiry).

direct_proof(Org, Ws, Asset) ->
    eb_pg_asset_meta:direct_proof(Org, Ws, Asset).

%% Preserve the direct-v1 query and decoding behind the assembled asset port.
-spec direct_session_row(binary()) -> {ok, map()} | {error, term()}.
direct_session_row(ObjectKey) ->
    eb_pg_asset_meta:direct_session_row(ObjectKey).
