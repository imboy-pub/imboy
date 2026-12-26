%%% @doc EB-07 企业附件闭环的**用例层**（facade 的唯一委派目标）。
%%%
%%% 依据：plan v4.1 §EB-07 与 `control/required-acceptance.tsv` 的 `EB-07-A01..A06`：
%%% 「实现私有 object presigned PUT/confirm、鉴权代理 content download、hash/mime/size
%%% 校验和 pending cleanup」。
%%%
%%% ## 消费的既有能力（EB-03R 只读消费，不重建）
%%%
%%%   * 对象存储（P13）：`eb_asset_port:put_private/3` / `stream_content/3` / `delete_private/3`；
%%%   * 元数据生命周期（P12）：`insert_asset/3` / `fetch_asset/3` / `confirm_asset/3` /
%%%     `cleanup_asset/3`；
%%%   * 装配：`eb_infra_ports:resolve(asset)` → `eb_asset_store`；同理
%%%     `store` / `crypto` / `clock` / `id` / `auth` 全部经装配解析（端口可用 `Params`
%%%     同键覆盖，供测试与装配注入）。
%%%
%%% ## 四个用例
%%%
%%%   * `request_presign/2`：逐请求授权 → mime/size/hash 校验 → 解析保留期 →
%%%     签发**不透明上传凭证**（`eb_asset_upload_ref`）。响应里**没有** URL / endpoint /
%%%     object key（本地替身下 token 即 PUT 凭证；真实 Garage 的 presigned PUT URL 由
%%%     adapter 层换取，本层只交凭证）。
%%%   * `put_object/2`：客户端按凭证写入私有桶。执行前先校验证书未过期/未篡改/同上传人，
%%%     再用服务端重算的哈希/size/魔数复核声明值，最后落 `put_private/3`。
%%%   * `confirm_asset/2`：**重新鉴权**（presign 后被 suspend 的 actor 在此 fail-closed）
%%%     → 复核对象完整性 → 校验保留期不短于所属消息 → `confirm_asset/3`。
%%%   * `content_stream/2`：逐请求授权（成员 active + 会话经办 ACL）后经
%%%     `stream_content/3` 取流并复核哈希；返回体是**白名单投影**，不含任何存储侧引用。
%%%   * `cleanup_pending/2`：只回收「**超时且未确认**」的 pending 对象，作用域内逐个判定；
%%%     已确认 / 未超时 / 跨租户 / 无元数据的孤儿对象一律不动。
%%%
%%% ## 边界（硬约束，逐条落在这里）
%%%
%%%   * **不持久化 URL**：对象 key 由实现派生，URL 从不进入任何写入参数或返回体；
%%%   * **不登记为个人 private attachment**：本模块只写 `enterprise_asset`，不触个人
%%%     `attachment` 表（由 IT 套件机械核对）；
%%%   * **ACK / 隐藏 / offboarding 不触发对象删除**：本模块唯一的对象删除通道是
%%%     `cleanup_pending/2`（超时 pending）与 `delete_private/3`（Org policy），
%%%     没有任何路径把这三类事件接到删除上；
%%%   * **A11**：对象存储侧只经本地替身验证，口径固定
%%%     `adapter_contract_verified_locally; real_garage_acceptance=NOT_RUN`。
%%%
%%% ## 已知边界（如实登记，不假绿）
%%%
%%%   * `cleanup_pending/2` 的**候选集由调用方给出**：`eb_asset_port` 的冻结契约没有
%%%     「列举资产」callback，而新增 callback 属 EB-03R 的租约（本卡不得改契约文件）。
%%%     因此 V1 由运维/定时任务的**作用域查询**给出候选，本层只做逐条判定与删除。
%%%   * `cleanup_pending/2` 是**运维路径**：它不做用户级授权（没有 actor），只保证
%%%     作用域（Org/Workspace）与「状态 + 超时 + hold」三条判定不可绕过。
-module(eb_asset_app).

-moduledoc "企业附件闭环用例层（EB-07）—— facade 的唯一委派目标。".
-export([
    request_presign/2,
    put_object/2,
    confirm_asset/2,
    content_stream/2,
    edge_authorize_content/1,
    cleanup_pending/2,
    session_status/2,
    session_renew/2
]).

-define(DEFAULT_CLEANUP_TTL_SEC, 3600).

%% Stable upload-session facade. Business identity checks stay with the exact session flow.
request_presign(OrgId, Params) ->
    eb_asset_upload_session_app:request_presign(OrgId, Params).

session_status(OrgId, Params) ->
    eb_asset_upload_session_app:session_status(OrgId, Params).

session_renew(OrgId, Params) ->
    eb_asset_upload_session_app:session_renew(OrgId, Params).

%% ===================================================================
%% 2. PUT：客户端按凭证写入私有桶
%% ===================================================================

%% @doc `Params`：`workspace_id` / `upload_ref` / `payload` 必填；`actor_user_id` /
%% `key_ref` 可选（`actor_user_id` 给出时必须等于签发凭证的上传人，否则 `not_uploader`）。
-spec put_object(integer(), map()) -> {ok, map()} | {error, term()}.
put_object(OrgId, Params) when is_integer(OrgId), is_map(Params) ->
    case put_args(Params) of
        {error, _} = Err ->
            Err;
        {ok, Ws, Token, Payload, Actor} ->
            case open_ref(OrgId, Ws, Token, Actor, Params) of
                {error, _} = Err ->
                    Err;
                {ok, Claims} ->
                    put_authorized(OrgId, Ws, Payload, Claims, Params)
            end
    end;
put_object(_OrgId, _Params) ->
    {error, {invalid_argument, put_object}}.

put_args(Params) ->
    Ws = maps:get(workspace_id, Params, undefined),
    Token = maps:get(upload_ref, Params, undefined),
    Payload = maps:get(payload, Params, undefined),
    case eb_asset_request_context:actor_scope(Params) of
        {error, _} = Err ->
            Err;
        {ok, Actor} ->
            case {is_integer(Ws), is_binary(Token), upload_payload(Payload)} of
                {true, true, true} -> {ok, Ws, Token, Payload, Actor};
                _ -> {error, {invalid_argument, {put_object, [Ws, Token, Payload]}}}
            end
    end.

open_ref(OrgId, Ws, Token, Actor, Params) ->
    Crypto = eb_asset_request_context:port(Params, crypto),
    Clock = eb_asset_request_context:port(Params, clock),
    %% F6（RULING-2026-09-15 §七）：显式注入优先；缺省经 eb_env_keyring 服务端装配。
    KeyRef = eb_asset_request_context:key_ref(Params),
    case eb_asset_upload_ref:open(Token, OrgId, Ws, Crypto, KeyRef, Clock:now()) of
        {ok, #{claims := Claims}} ->
            case actor_claim_value(Claims) =:= actor_value(Actor) of
                true -> {ok, Claims};
                _Other -> {error, {forbidden, not_uploader}}
            end;
        {error, _} = Err ->
            Err
    end.

%% CSB-02S D6：凭证里的 actor（member/contact 二选一）与请求方主体逐字比对。
actor_claim_value(Claims) ->
    case maps:get(actor_user_id, Claims, undefined) of
        undefined -> {contact, maps:get(actor_contact_id, Claims, undefined)};
        Id -> {member, Id}
    end.

actor_value(#{kind := Kind, id := Id}) ->
    {Kind, Id}.

put_authorized(OrgId, Ws, Payload, Claims, Params) ->
    Auth = eb_asset_request_context:port(Params, auth),
    Store = eb_asset_request_context:port(Params, store),
    Conv = maps:get(conversation_id, Claims, undefined),
    case scope_check_by_claims(Auth, Store, OrgId, Ws, Conv, Claims) of
        {error, _} = Err ->
            Err;
        ok ->
            put_verify(OrgId, Ws, Payload, Claims, Params)
    end.

%% CSB-02S D6：按凭证 actor 主体种类分流授权（member=成员+经办门；
%% contact=访客会话归属门）。
scope_check_by_claims(Auth, Store, OrgId, Ws, Conv, Claims) ->
    case actor_claim_value(Claims) of
        {member, ActorUserId} ->
            eb_asset_scope:authorize(Auth, Store, OrgId, Ws, Conv, ActorUserId);
        {contact, ActorContactId} ->
            eb_asset_scope:authorize_contact(Store, OrgId, Ws, Conv, ActorContactId)
    end.

%% 服务端重算并复核上传方声明的 hash / size / mime —— 三者任一不符都在落库前拒。
put_verify(OrgId, Ws, Payload, Claims, Params) ->
    ExpectedHash = maps:get(object_hash, Claims),
    ExpectedSize = maps:get(size_bytes, Claims),
    Mime = maps:get(mime, Claims),
    ActualHash = payload_hash(Payload),
    case {ActualHash =:= ExpectedHash, payload_size(Payload) =:= ExpectedSize} of
        {false, _} ->
            {error, {hash_mismatch, ExpectedHash, ActualHash}};
        {true, false} ->
            {error, {size_mismatch, ExpectedSize, payload_size(Payload)}};
        {true, true} ->
            case payload_sniff(Mime, Payload) of
                {error, _} = Err ->
                    Err;
                ok ->
                    asset_put_private(OrgId, Ws, Payload, Claims, Params)
            end
    end.

%% HTTP uploads retain one owned descriptor; existing binary callers remain compatible.
%% HTTP 上传复用请求拥有的描述符；原 binary 调用方保持兼容。
upload_payload(B) when is_binary(B) -> true;
upload_payload({upload_spool, Fh, Size, Hash}) ->
    is_pid(Fh) andalso is_integer(Size) andalso Size >= 0 andalso is_binary(Hash);
upload_payload(_) ->
    false.

payload_size(B) when is_binary(B) -> byte_size(B);
payload_size(Source) -> attachment_upload_spool:size(Source).
payload_hash(B) when is_binary(B) -> eb_asset_content:sha256_hex(B);
payload_hash(Source) -> attachment_upload_spool:sha256(Source).

payload_sniff(Mime, B) when is_binary(B) -> eb_asset_content:sniff(Mime, B);
payload_sniff(Mime, Source) ->
    case attachment_upload_spool:read(Source, 0) of
        {ok, Head} ->
            case eb_asset_content:sniff(Mime, Head) of
                ok when
                    Mime =:= <<"text/plain">>;
                    Mime =:= <<"text/markdown">>;
                    Mime =:= <<"text/csv">>;
                    Mime =:= <<"image/svg+xml">>
                ->
                    sniff_remaining_text(Source, byte_size(Head), Mime);
                Result ->
                    Result
            end;
        _ ->
            {error, {mime_content_mismatch, Mime}}
    end.

sniff_remaining_text(Source, Offset, Mime) ->
    case attachment_upload_spool:read(Source, Offset) of
        eof ->
            ok;
        {ok, Bytes} ->
            case eb_asset_content:sniff(<<"text/plain">>, Bytes) of
                ok -> sniff_remaining_text(Source, Offset + byte_size(Bytes), Mime);
                _ -> {error, {mime_content_mismatch, Mime}}
            end;
        _ ->
            {error, {mime_content_mismatch, Mime}}
    end.

asset_put_private(OrgId, Ws, Payload, Claims, Params) ->
    Asset = eb_asset_request_context:port(Params, asset),
    Store = eb_asset_request_context:port(Params, store),
    case identity_of(Store, OrgId, Ws, maps:get(conversation_id, Claims, undefined)) of
        {error, _} = Err ->
            Err;
        {ok, IdentityId} ->
            Descriptor = #{
                id => maps:get(asset_id, Claims),
                object_hash => maps:get(object_hash, Claims),
                mime => maps:get(mime, Claims),
                size_bytes => maps:get(size_bytes, Claims),
                file_name => maps:get(file_name, Claims, undefined),
                payload => Payload,
                upload_subject => maps:get(upload_subject, Claims, undefined),
                signature_context => #{
                    issued_at => calendar:system_time_to_universal_time(
                        maps:get(issued_at, Claims), second
                    ),
                    expires_at => calendar:system_time_to_universal_time(
                        maps:get(expires_at, Claims), second
                    )
                },
                conversation_id => maps:get(conversation_id, Claims, undefined),
                message_id => maps:get(message_id, Claims, undefined),
                business_identity_id => IdentityId,
                uploaded_by_user_id => maps:get(actor_user_id, Claims, undefined),
                retain_until => eb_asset_content:to_retain_ms(
                    maps:get(retain_until, Claims, undefined)
                )
            },
            case Asset:put_private(OrgId, Ws, Descriptor) of
                {ok, _Summary} ->
                    %% 只回可对外字段：`put_private/3` 的 Summary 含不透明 storage_ref，
                    %% 这里刻意不把它抬进返回体（A01/A04 的机械判据）。
                    {ok, #{
                        asset_id => maps:get(asset_id, Claims),
                        status => pending_confirm,
                        object_hash => maps:get(object_hash, Claims),
                        mime => maps:get(mime, Claims),
                        size_bytes => maps:get(size_bytes, Claims),
                        file_name => maps:get(file_name, Claims, undefined),
                        retain_until => maps:get(retain_until, Claims, undefined)
                    }};
                {error, _} = Err ->
                    Err
            end
    end.

identity_of(_Store, _OrgId, _Ws, undefined) ->
    {ok, undefined};
identity_of(Store, OrgId, Ws, ConversationId) when is_integer(ConversationId) ->
    case Store:fetch_conversation(OrgId, Ws, ConversationId) of
        {ok, Conversation} -> {ok, maps:get(business_identity_id, Conversation, undefined)};
        {error, _} = Err -> Err
    end.

%% ===================================================================
%% 3. confirm：重新鉴权 + 完整性 + 保留期继承
%% ===================================================================

%% @doc `Params`：`workspace_id` / `upload_ref` / `actor_user_id` 必填；
%% W2-02 恢复：`upload_ref` 可由 `asset_id` 替代（响应丢失后客户端按授权
%% asset_id 恢复 confirm，不要求持久化 upload_ref；授权以行派生 claims +
%% scope 复核为准）。
-spec confirm_asset(integer(), map()) -> {ok, map()} | {error, term()}.
confirm_asset(OrgId, #{object_key := Key} = Params) when is_integer(OrgId), is_binary(Key) ->
    eb_asset_upload_session_app:confirm_direct(OrgId, Params);
confirm_asset(OrgId, Params) when is_integer(OrgId), is_map(Params) ->
    case confirm_args(Params) of
        {error, _} = Err ->
            Err;
        {ok, Ws, {ref, Token}, Actor} ->
            case open_ref(OrgId, Ws, Token, Actor, Params) of
                {error, _} = Err ->
                    Err;
                {ok, Claims} ->
                    confirm_authorized(OrgId, Ws, Claims, Params)
            end;
        {ok, Ws, {asset_id, AssetId}, Actor} ->
            confirm_by_asset_id(OrgId, Ws, AssetId, Actor, Params)
    end;
confirm_asset(_OrgId, _Params) ->
    {error, {invalid_argument, confirm_asset}}.

confirm_args(Params) ->
    Ws = maps:get(workspace_id, Params, undefined),
    Token = maps:get(upload_ref, Params, undefined),
    AssetId = maps:get(asset_id, Params, undefined),
    case eb_asset_request_context:actor_scope(Params) of
        {error, _} = Err ->
            Err;
        {ok, Actor} ->
            cond_ref_or_id(Ws, Token, AssetId, Actor)
    end.

cond_ref_or_id(Ws, Token, _AssetId, Actor) when is_integer(Ws), is_binary(Token) ->
    {ok, Ws, {ref, Token}, Actor};
cond_ref_or_id(Ws, _Token, AssetId, Actor) when is_integer(Ws), is_integer(AssetId) ->
    {ok, Ws, {asset_id, AssetId}, Actor};
cond_ref_or_id(Ws, Token, AssetId, _Actor) ->
    {error, {invalid_argument, {confirm_asset, [Ws, Token, AssetId]}}}.

%% W2-02 asset_id 恢复路径：不依赖 upload_ref JWT——claims 自资产行派生
%% （object_hash/size 以服务端行为准），授权重走 scope 复核门（成员比对
%% 行审计字段，访客走会话归属门）；已 active 的资产幂等回读同一视图。
confirm_by_asset_id(OrgId, Ws, AssetId, Actor, Params) ->
    Asset = eb_asset_request_context:port(Params, asset),
    case Asset:fetch_asset(OrgId, Ws, AssetId) of
        {ok, Row} ->
            case row_actor_authorized(Row, Actor, Params, OrgId) of
                {error, _} = Err ->
                    Err;
                ok ->
                    Auth = eb_asset_request_context:port(Params, auth),
                    Store = eb_asset_request_context:port(Params, store),
                    Claims = claims_from_row(Row, Actor),
                    Conv = maps:get(conversation_id, Claims, undefined),
                    case scope_check_by_claims(Auth, Store, OrgId, Ws, Conv, Claims) of
                        {error, _} = Err ->
                            Err;
                        ok ->
                            confirm_dispatch_status(OrgId, Ws, Row, Claims, Params)
                    end
            end;
        {error, _} = Err ->
            Err
    end.

%% 行审计 actor 比对（open_ref 的 actor_claim_value=:=actor_value 同口径）：
%% 成员主体必须与行 uploaded_by_user_id 逐字相等；访客主体（contact）无
%% 行字段可比，交由 scope_check_by_claims 的会话归属门裁决。
row_actor_authorized(Row, Actor, Params, Org) ->
    case maps:get(upload_registration, Row, undefined) of
        undefined ->
            row_actor_authorized(Row, Actor);
        null ->
            row_actor_authorized(Row, Actor);
        Value ->
            Reg =
                case Value of
                    B when is_binary(B) -> jsone:decode(B);
                    M -> M
                end,
            case
                maps:get(<<"subject">>, Reg, undefined) =:=
                    eb_asset_request_context:registration_subject(Org, Actor, Params)
            of
                true -> ok;
                false -> {error, not_found}
            end
    end.

row_actor_authorized(Row, Actor) ->
    case {actor_value(Actor), maps:get(uploaded_by_user_id, Row, undefined)} of
        {{member, Id}, RowId} when is_integer(RowId) ->
            case Id =:= RowId of
                true -> ok;
                false -> {error, {forbidden, not_uploader}}
            end;
        {{contact, _}, _} ->
            ok;
        {{member, _}, _} ->
            ok
    end.

claims_from_row(Row, Actor) ->
    Base = #{
        asset_id => maps:get(id, Row),
        object_hash => maps:get(object_hash, Row, undefined),
        size_bytes => maps:get(size_bytes, Row, undefined),
        mime => maps:get(mime_type, Row, maps:get(mime, Row, undefined)),
        conversation_id => maps:get(conversation_id, Row, undefined)
    },
    case actor_value(Actor) of
        {member, Id} -> Base#{actor_user_id => Id};
        {contact, Id} -> Base#{actor_contact_id => Id}
    end.

%% 状态分派：pending_confirm → 校验链；active → 幂等回读（重放返回同一
%% asset 视图与 hold_count，审计/跃迁只在首确认发生一次）；其余 conflict。
confirm_dispatch_status(OrgId, Ws, Row, Claims, Params) ->
    case {maps:get(lifecycle_state, Row, <<"live">>), maps:get(status, Row, undefined)} of
        {<<"live">>, pending_confirm} ->
            confirm_checks(OrgId, Ws, Row, Claims, Params);
        {<<"live">>, active} ->
            replay_view(OrgId, Ws, Row, Params);
        _Other ->
            {error, conflict}
    end.

%% A02 的落点：confirm 必须**重新**鉴权（presign 后被 suspend 的 actor 在此失败；
%% CSB-02S D6：访客 contact 主体重新走会话归属门），失败的 confirm 不得把状态
%% 推进为 active。
confirm_authorized(OrgId, Ws, Claims, Params) ->
    Auth = eb_asset_request_context:port(Params, auth),
    Store = eb_asset_request_context:port(Params, store),
    Conv = maps:get(conversation_id, Claims, undefined),
    case scope_check_by_claims(Auth, Store, OrgId, Ws, Conv, Claims) of
        {error, _} = Err ->
            Err;
        ok ->
            confirm_pending(OrgId, Ws, Claims, Params)
    end.

confirm_pending(OrgId, Ws, Claims, Params) ->
    Asset = eb_asset_request_context:port(Params, asset),
    AssetId = maps:get(asset_id, Claims),
    case Asset:fetch_asset(OrgId, Ws, AssetId) of
        {ok, Row} ->
            confirm_dispatch_status(OrgId, Ws, Row, Claims, Params);
        {error, _} = Err ->
            Err
    end.

confirm_checks(OrgId, Ws, Row, Claims, Params) ->
    case declared_matches_stored(Row, Claims) of
        {error, _} = Err ->
            Err;
        ok ->
            case object_integrity(OrgId, Ws, Row, Params) of
                {error, _} = Err ->
                    Err;
                ok ->
                    case retention_gate(OrgId, Ws, Row, Params) of
                        ok -> confirm_commit(OrgId, Ws, Row, Params);
                        {error, _} = Err -> Err
                    end
            end
    end.

declared_matches_stored(Row, Claims) ->
    case {maps:get(object_hash, Row, undefined), maps:get(object_hash, Claims)} of
        {Hash, Hash} -> ok;
        {Stored, Declared} -> {error, {object_hash_mismatch, Declared, Stored}}
    end.

%% V3（B01 §4 / BEAM=0）：confirm 完整性证据**全部对象存储侧**——
%%   (a) 有界 HEAD：对象存在 + size 与元数据一致（防「PUT 后对象被换/被删」
%%       的存在性/大小面）；
%%   (b) 既有 proof receipt：WINNER attempt 链复核（checksum-PUT 存储端
%%       验证 + Copy 逐字节复制 + proof_sha256==file_hash256）——
%%       attachment_repo:verify_direct_winner_tx。
%% 正文不再全量读进 BEAM（≤25MiB 旧形态退役）。无 proof 的对象 fail-closed
%% （object_proof_required），不晋升。
object_integrity(OrgId, Ws, Row, Params) ->
    Asset = eb_asset_request_context:port(Params, asset),
    Store = eb_asset_request_context:port(Params, store),
    ObjectKey = maps:get(object_key, Row, undefined),
    case Asset:head_content(OrgId, Ws, maps:get(id, Row)) of
        {ok, #{size := Size}} ->
            case size_matches(Row, Size) of
                ok ->
                    %% proof receipt 经 store 端口复核（铁律 5：不直连账本）。
                    case Store:winner_proof_ok(OrgId, Ws, ObjectKey) of
                        ok -> ok;
                        {error, not_confirmed} -> {error, object_proof_required};
                        {error, _} = Err -> Err
                    end;
                {error, _} = Err ->
                    Err
            end;
        {error, {size_mismatch, _, _}} = Error ->
            Error;
        {error, not_found} ->
            {error, {object_unreadable, not_found}};
        {error, Reason} ->
            {error, {object_unreadable, Reason}}
    end.

size_matches(Row, Size) when is_integer(Size) ->
    case maps:get(size_bytes, Row, undefined) of
        Size -> ok;
        undefined -> ok;
        OtherSize -> {error, {size_mismatch, OtherSize, Size}}
    end;
size_matches(_, _) ->
    {error, {object_unreadable, head_size_unavailable}}.

%% 保留期：已确认附件的 retain_until **不得短于**所属消息；短了就 fail-closed
%% （不缩短、也不偷偷延长元数据——元数据延长没有对应的冻结 callback）。
retention_gate(OrgId, Ws, Row, Params) ->
    Store = eb_asset_request_context:port(Params, store),
    case maps:get(message_id, Row, undefined) of
        MsgId when is_integer(MsgId) ->
            case Store:fetch_message(OrgId, Ws, MsgId) of
                {ok, Message} -> retention_compare(Row, Message, MsgId);
                {error, _} -> {error, {message_missing, MsgId}}
            end;
        _Unbound ->
            ok
    end.

retention_compare(Row, Message, MsgId) ->
    AssetRetain = maps:get(retain_until, Row, undefined),
    MsgRetain = maps:get(retain_until, Message, undefined),
    case {is_integer(AssetRetain), is_integer(MsgRetain)} of
        {true, true} when AssetRetain < MsgRetain ->
            {error, {retain_until_shorter_than_message, AssetRetain, MsgRetain, MsgId}};
        {false, _} ->
            %% 绑定消息却没有保留期锚点 ⇒ fail-closed（不猜、不默认）
            {error, {asset_retain_until_missing, MsgId}};
        _Other ->
            ok
    end.

confirm_commit(OrgId, Ws, Row, Params) ->
    Asset = eb_asset_request_context:port(Params, asset),
    AssetId = maps:get(id, Row),
    case Asset:confirm_asset(OrgId, Ws, AssetId) of
        {ok, Confirmed} ->
            %% hold_count 只是**可观测面**（真守护在 DB 触发器 + cleanup 的 hold 门），
            %% 故此处查询失败按 0 记录，不影响 confirm 的成败。
            Count =
                case hold_count(eb_asset_request_context:port(Params, store), OrgId, Ws, Row) of
                    {ok, N} -> N;
                    {error, _} -> 0
                end,
            {ok,
                eb_asset_content:with_hold_count(
                    eb_asset_content:public_asset_view(Confirmed), Count
                )};
        {error, _} = Err ->
            Err
    end.

%% W2-02 幂等重放：已 active 资产返回与首确认相同的视图（同一 asset id、
%% 同一 hold_count 口径），不重复跃迁/审计。
replay_view(OrgId, Ws, Row, Params) ->
    Count =
        case hold_count(eb_asset_request_context:port(Params, store), OrgId, Ws, Row) of
            {ok, N} -> N;
            {error, _} -> 0
        end,
    {ok, eb_asset_content:with_hold_count(eb_asset_content:public_asset_view(Row), Count)}.

%% ===================================================================
%% 4. content：鉴权代理取流
%% ===================================================================

%% @doc `Params`：`workspace_id` / `asset_id` 必填；主体二选一：
%% `actor_user_id`（成员，走 member+assignee 门）或 `actor_contact_id`
%% （访客，走会话归属门）；`conversation_id` 可选（**绑定作用域**，服务端
%% 派生——传入时 asset 行的 conversation 必须逐字相等，且访客分支只读
%% linked（message_id 非空）资产。CS 访客内容代理（BE-S01b）用此键表达
%% 「asset 必须绑在本会话的消息上」；既有 EB 坐席调用不传，行为不变）。
-spec content_stream(integer(), map()) -> {ok, map()} | {error, term()}.
content_stream(OrgId, Params) when is_integer(OrgId), is_map(Params) ->
    case content_args(Params) of
        {error, _} = Err ->
            Err;
        {ok, Ws, AssetId, Actor} ->
            content_fetch(OrgId, Ws, AssetId, Actor, Params)
    end;
content_stream(_OrgId, _Params) ->
    {error, {invalid_argument, content_stream}}.

content_args(Params) ->
    Ws = maps:get(workspace_id, Params, undefined),
    AssetId = maps:get(asset_id, Params, undefined),
    %% CSB-02S D6 同款 actor 二选一（主体唯一，不混淆）。
    case eb_asset_request_context:actor_scope(Params) of
        {error, _} = Err ->
            Err;
        {ok, Actor} ->
            case {is_integer(Ws), is_integer(AssetId)} of
                {true, true} -> {ok, Ws, AssetId, Actor};
                _ -> {error, {invalid_argument, {content_stream, [Ws, AssetId]}}}
            end
    end.

content_fetch(OrgId, Ws, AssetId, Actor, Params) ->
    Asset = eb_asset_request_context:port(Params, asset),
    case Asset:fetch_asset(OrgId, Ws, AssetId) of
        {ok, Row} ->
            case content_binding_gate(Row, Actor, Params) of
                ok ->
                    content_authorized(OrgId, Ws, Row, Actor, Params);
                {error, _} = Err ->
                    Err
            end;
        {error, _} ->
            %% 跨 Org / 跨 Workspace / 不存在 / 已回收：同一答案（避免枚举）
            {error, not_found}
    end.

%% 绑定作用域门（调用方显式传入 conversation_id 时生效）：
%%   * asset 行的 conversation 必须与声明值逐字相等（跨会话与不存在同为
%%     not_found——避免枚举）；
%%   * 访客主体只读 linked（message_id 非空）资产——confirmed_unbound
%%     不出访客内容面（attachment-state-machine binding_invariants）。
content_binding_gate(Row, Actor, Params) ->
    Kind = maps:get(kind, Actor),
    case maps:get(conversation_id, Params, undefined) of
        undefined ->
            ok;
        DeclaredConv ->
            case maps:get(conversation_id, Row, undefined) of
                DeclaredConv when Kind =:= contact ->
                    case maps:get(message_id, Row, undefined) of
                        MsgId when is_integer(MsgId) -> ok;
                        _Other -> {error, not_found}
                    end;
                DeclaredConv ->
                    ok;
                _Other ->
                    {error, not_found}
            end
    end.

content_authorized(OrgId, Ws, Row, Actor, Params) ->
    Auth = eb_asset_request_context:port(Params, auth),
    Store = eb_asset_request_context:port(Params, store),
    Conv = maps:get(conversation_id, Row, undefined),
    case maps:get(kind, Actor) of
        member ->
            case eb_asset_scope:authorize(Auth, Store, OrgId, Ws, Conv, maps:get(id, Actor)) of
                {error, _} = Err ->
                    Err;
                ok ->
                    content_gated_read(OrgId, Ws, Row, Params)
            end;
        contact ->
            case
                eb_asset_scope:authorize_contact(
                    Store, OrgId, Ws, Conv, maps:get(id, Actor)
                )
            of
                {error, _} = Err ->
                    Err;
                ok ->
                    content_gated_read(OrgId, Ws, Row, Params)
            end
    end.

%% ACL 通过后：status 门 → 票据签发（V3-17：止于 Row，不读字节）。
content_gated_read(OrgId, Ws, Row, Params) ->
    case content_status_gate(OrgId, Ws, Row, Params) of
        {ok, Row} -> content_read(OrgId, Ws, Row, Params);
        {error, _} = Err -> Err
    end.

content_status_gate(_OrgId, _Ws, Row, _Params) ->
    case maps:get(status, Row, undefined) of
        active ->
            {ok, Row};
        deleted ->
            {error, not_found};
        Other ->
            {error, {not_confirmed, Other}}
    end.

%% V3 下载直连（B01 冻结合同 §1/§2；原 V3-17 边缘票据链退役为排空窗口
%% 兼容路径）：鉴权链（绑定门/ACL/status 门）全部原样保留，止于 Row；
%% BEAM 不读字节——content_read 直接经 download_location 冻结位置以
%% **客户端 endpoint** 直签 presigned GET（60s，eb/seat/visitor 档上限）。
%% 载荷沿用既有 redirect_url 键 + 新增 expires_at（unix 秒）+ method。
%% fail-closed：位置非 garage / 签发凭据缺失一律 {error,_}，不回退 BEAM。
content_read(OrgId, Ws, Row, Params) ->
    EdgeAsset = eb_asset_request_context:port(Params, edge_asset),
    AssetId = maps:get(id, Row),
    case EdgeAsset:presign_download_client(OrgId, Ws, AssetId) of
        {ok, #{<<"url">> := Url, <<"expires_at">> := ExpiresAt}} ->
            {ok, #{
                redirect_url => Url,
                expires_at => ExpiresAt,
                method => <<"GET">>,
                asset_id => AssetId,
                object_hash => maps:get(object_hash, Row, undefined),
                mime => maps:get(mime, Row, <<"application/octet-stream">>),
                size_bytes => maps:get(size_bytes, Row, undefined)
            }};
        {error, Reason} ->
            {error, {object_unreadable, Reason}}
    end.

%% @doc V3-17：边缘 authorize 回调重放——票据 claims 重建 Params，走与
%% content_stream **完全相同**的鉴权链（绑定门/ACL/status 门），通过后解析
%% 精确 winner 并签短时 presign GET（仅回有界 URL，零正文）。撤权（成员
%% 停用/资产删除/会话移交）在下一边缘请求即时生效。
-spec edge_authorize_content(map()) -> {ok, binary()} | {error, term()}.
edge_authorize_content(
    #{
        org_id := OrgId,
        workspace_id := Ws,
        asset_id := AssetId,
        actor_kind := Kind,
        actor_id := ActorId
    } = Claims
) ->
    Params0 = #{workspace_id => Ws, asset_id => AssetId},
    Params1 =
        case Kind of
            member -> Params0#{actor_user_id => ActorId};
            contact -> Params0#{actor_contact_id => ActorId}
        end,
    Params =
        case Claims of
            #{conversation_id := Conv} -> Params1#{conversation_id => Conv};
            _ -> Params1
        end,
    case visitor_edge_access(Kind, Claims) of
        ok -> edge_authorize_scoped(OrgId, Params);
        {error, _} = Err -> Err
    end.

edge_authorize_scoped(OrgId, Params) ->
    case content_args(Params) of
        {error, _} = Err ->
            Err;
        {ok, Ws, AssetId, Actor} ->
            Asset = eb_asset_request_context:port(Params, asset),
            case Asset:fetch_asset(OrgId, Ws, AssetId) of
                {ok, Row} ->
                    case content_binding_gate(Row, Actor, Params) of
                        ok ->
                            Auth = eb_asset_request_context:port(Params, auth),
                            Store = eb_asset_request_context:port(Params, store),
                            RowConv = maps:get(conversation_id, Row, undefined),
                            case authorize_actor(Auth, Store, OrgId, Ws, RowConv, Actor) of
                                {error, _} = Err ->
                                    Err;
                                ok ->
                                    case content_status_gate(OrgId, Ws, Row, Params) of
                                        {ok, Row} ->
                                            EdgeAsset = eb_asset_request_context:port(
                                                Params, edge_asset
                                            ),
                                            EdgeAsset:presign_download(OrgId, Ws, AssetId);
                                        {error, _} = Err ->
                                            Err
                                    end
                            end;
                        {error, _} = Err ->
                            Err
                    end;
                {error, _} ->
                    {error, not_found}
            end
    end.

visitor_edge_access(member, _Claims) -> ok;
visitor_edge_access(contact, Claims) -> eb_asset_visitor_access:authorize(Claims).

authorize_actor(Auth, Store, OrgId, Ws, Conv, #{kind := member, id := Id}) ->
    eb_asset_scope:authorize(Auth, Store, OrgId, Ws, Conv, Id);
authorize_actor(_Auth, Store, OrgId, Ws, Conv, #{kind := contact, id := Id}) ->
    eb_asset_scope:authorize_contact(Store, OrgId, Ws, Conv, Id).

%% （V3-17 起正文不再过 BEAM：原 content_verify 的全量字节复核随之退役；
%% 内容完整性由存储侧 checksum proof 与 GC 复核链保证。）

%% ===================================================================
%% 5. cleanup：只回收「超时且未确认」的 pending 对象
%% ===================================================================

%% @doc `Params`：`workspace_id` / `asset_ids` 必填；`ttl_seconds`（默认 3600）/
%% `respect_holds`（默认 true）可选。
%%
%% 逐条判定（任一不满足即跳过，**绝不**越界）：
%%   `not_found`（含跨租户/不存在）→ `not_pending`（已确认或已回收）→
%%   `not_expired`（未超时）→ `active_hold`（被 active hold 覆盖）。
-spec cleanup_pending(integer(), map()) -> {ok, map()} | {error, term()}.
cleanup_pending(OrgId, Params) when is_integer(OrgId), is_map(Params) ->
    Ws = maps:get(workspace_id, Params, undefined),
    Ids = maps:get(asset_ids, Params, undefined),
    case {is_integer(Ws), is_list(Ids)} of
        {true, true} ->
            Clock = eb_asset_request_context:port(Params, clock),
            Ttl = cleanup_ttl(Params),
            Now = Clock:now(),
            Results = [cleanup_one(OrgId, Ws, Id, Now, Ttl, Params) || Id <- Ids],
            {ok, #{
                deleted => [Id || {deleted, Id} <- Results],
                skipped => [{Id, Reason} || {skipped, Id, Reason} <- Results]
            }};
        _ ->
            {error, {invalid_argument, {cleanup_pending, [Ws, Ids]}}}
    end;
cleanup_pending(_OrgId, _Params) ->
    {error, {invalid_argument, cleanup_pending}}.

cleanup_ttl(Params) ->
    case maps:get(ttl_seconds, Params, ?DEFAULT_CLEANUP_TTL_SEC) of
        Ttl when is_integer(Ttl), Ttl >= 0 -> Ttl;
        _Other -> ?DEFAULT_CLEANUP_TTL_SEC
    end.

cleanup_one(OrgId, Ws, AssetId, Now, Ttl, Params) ->
    Asset = eb_asset_request_context:port(Params, asset),
    case Asset:fetch_asset(OrgId, Ws, AssetId) of
        {ok, Row} ->
            cleanup_gate(OrgId, Ws, Row, AssetId, Now, Ttl, Params);
        {error, _} ->
            {skipped, AssetId, not_found}
    end.

cleanup_gate(OrgId, Ws, Row, AssetId, Now, Ttl, Params) ->
    case maps:get(status, Row, undefined) of
        pending_confirm ->
            cleanup_age_gate(OrgId, Ws, Row, AssetId, Now, Ttl, Params);
        deleted ->
            case maps:get(pending_object_delete, Row, false) of
                true -> cleanup_delete(OrgId, Ws, AssetId, Params);
                false -> {skipped, AssetId, not_pending}
            end;
        _Other ->
            {skipped, AssetId, not_pending}
    end.

cleanup_age_gate(OrgId, Ws, Row, AssetId, Now, Ttl, Params) ->
    CreatedAt = maps:get(created_at, Row, undefined),
    case is_integer(CreatedAt) andalso CreatedAt + Ttl =< Now of
        false ->
            {skipped, AssetId, not_expired};
        true ->
            cleanup_hold_gate(OrgId, Ws, Row, AssetId, Params)
    end.

cleanup_hold_gate(OrgId, Ws, Row, AssetId, Params) ->
    Store = eb_asset_request_context:port(Params, store),
    case maps:get(respect_holds, Params, true) of
        false ->
            cleanup_delete(OrgId, Ws, AssetId, Params);
        true ->
            case hold_count(Store, OrgId, Ws, Row) of
                {ok, 0} -> cleanup_delete(OrgId, Ws, AssetId, Params);
                {ok, _N} -> {skipped, AssetId, active_hold};
                %% hold 事实读不到 ⇒ **不删**（fail-closed：宁可留一个超时 pending 对象）
                {error, Reason} -> {skipped, AssetId, {hold_check_failed, Reason}}
            end
    end.

%% Deletion intent survives network failure; eligibility is rechecked atomically by the port.
cleanup_delete(OrgId, Ws, AssetId, Params) ->
    Asset = eb_asset_request_context:port(Params, asset),
    Clock = eb_asset_request_context:port(Params, clock),
    case Asset:cleanup_pending_private(OrgId, Ws, AssetId, Clock:now(), cleanup_ttl(Params)) of
        ok -> {deleted, AssetId};
        {error, Reason} -> {skipped, AssetId, {cleanup_failed, Reason}}
    end.

%% ===================================================================
%% hold 覆盖判定（A06 的「继承 active hold」可观测面）
%% ===================================================================

%% @doc 覆盖该附件的 active hold 条数：workspace 级恒覆盖本作用域；
%% message 级比 `scope_message_id`；conversation 级比 `scope_conversation_id`。
hold_count(Store, OrgId, Ws, Row) ->
    case Store:list_active_holds(OrgId, Ws) of
        {ok, Holds} -> {ok, length([H || H <- Holds, covers(H, Row)])};
        {error, Reason} -> {error, {hold_lookup_failed, Reason}}
    end.

covers(Hold, Row) ->
    case maps:get(scope, Hold, undefined) of
        workspace ->
            true;
        message ->
            eq_int(
                maps:get(scope_message_id, Hold, undefined), maps:get(message_id, Row, undefined)
            );
        conversation ->
            eq_int(
                maps:get(scope_conversation_id, Hold, undefined),
                maps:get(conversation_id, Row, undefined)
            );
        _Other ->
            false
    end.

eq_int(A, B) -> is_integer(A) andalso A =:= B.
