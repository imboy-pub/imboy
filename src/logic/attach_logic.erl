-module(attach_logic).
-compile([nowarn_deprecated_catch]).
%%%
% 附件业务逻辑层（Garage S3 多桶直传链路 + 统一资源访问控制）
%
% 三条职责：
%   presign/5   按 scope 选桶 + 校验上传权 + 生成绑定 uid 的 presigned PUT URL
%   confirm/5   PUT 成功回调：写归属守卫 + 上传权校验 + HEAD 核实 + 落库(含 scope)
%   view_url/2  读鉴权 authorize/2（六分支）后，public 直读公开 URL，受限资源签短时 GET
%
% 归属两件独立的事：
%   写归属(上传权) = object_key 的 u<Uid>/ 前缀 + can_upload/3 的 scope 权限
%   读归属(访问权) = authorize/2 按 scope 分发（public/private/c2c/group/channel/moment
%                    ；talk_record 经 talk_record_attachment_adapter 记录 ACL 链[T06]）
% 详见 docs/architecture/resource-access-control.md。
%%%

-export([presign/5, presign/6, confirm/5, view_url/2, web_view_url/2, download/1, web_download/1]).
-export([view_url_with_expiry/2, web_view_url_with_expiry/2, download_mint/1]).
-export([reauthorize_upload_session/2, recheck_content_pin/3]).
-export([authorize/2]).
-export([normalize_cipher/1]).

-ifdef(TEST).
%% 纯函数，导出仅为可直接验收「不做套件协商」这一 fail-closed 语义
-export([confirm_v5_tx/8]).
%% 纯测试入口：org_dm 上传权由 hermetic 单测直接验收
-export([can_upload/3]).
-endif.

-include("log.hrl").
%% BUILD-00R：moment 未编译时 moment 附件 scope 走 catch-all fail-closed（false）
-include("generated/imboy_product_features.hrl").

%% 上传 URL 有效期：1 小时（足够单文件上传）
-define(PUT_EXPIRES, 3600).
%% 下载 URL 有效期：V3 TTL 封顶（docs/architecture/attachment-s3-ttl-policy-v3
%% 冻结矩阵）——ordinary_private/group/channel/moment/talk_record/web 统一
%% 120s 上限；每次 mint/renew 重验 ACL；已签发 URL 最大剩余窗口 = 120s。
-define(GET_EXPIRES, 120).

%% Called only by the Disk driver's deferred callback while its OS lock is held.
%% Disk 持有 OS 锁后才执行短事务复核；原 receipt、冻结身份及结果原样传递。
-spec recheck_content_pin(binary(), map(), map()) -> ok | {error, term()}.
recheck_content_pin(Key, Receipt, Identity) ->
    attach_pending_repo:recheck_content_pin(Key, Receipt, Identity).

%% ===================================================================
%% presign：选桶 + 上传权校验 + 生成 PUT URL
%% ===================================================================

-spec presign(integer(), binary(), binary(), binary(), binary() | undefined) ->
    {ok, map()} | {error, term()}.
presign(Uid, FileName, MimeType, Scope, ScopeRef) ->
    presign(Uid, FileName, MimeType, Scope, ScopeRef, undefined).

presign(Uid, FileName, MimeType, Scope, ScopeRef, ClientUploadId) ->
    case elib_oss:validate_file_type(MimeType) of
        false ->
            {error, invalid_file_type};
        true ->
            %% V5 幂等键是 uuid 列（fn_v5_register_pending $5::uuid /
            %% attach_pending.client_upload_id=$1::uuid）：非法形状值一旦直传，
            %% epgsql uuid codec 编码即 badarg、崩掉池内连接（dead_connection
            %% 连锁 503）。入口 fail-closed：非 UUID 一律 400，不触 PG。
            case valid_client_upload_id(ClientUploadId) of
                true ->
                    presign_authorized(Uid, FileName, MimeType, Scope, ScopeRef, ClientUploadId);
                false ->
                    {error, invalid_client_upload_id}
            end
    end.

%% 外部申报的幂等恢复键形状门（undefined=本次登记不带恢复键，放行）。
valid_client_upload_id(undefined) ->
    true;
valid_client_upload_id(Bin) when is_binary(Bin) ->
    Re = <<"^[0-9a-fA-F]{8}-[0-9a-fA-F]{4}-[0-9a-fA-F]{4}-[0-9a-fA-F]{4}-[0-9a-fA-F]{12}$">>,
    try
        nomatch =/= re:run(Bin, Re)
    catch
        _:_ -> false
    end;
valid_client_upload_id(_) ->
    false.

%% V5 恢复合同（AC01 / 02 §12）：登记事务 COMMIT 成功后才签发能力。
%% 登记失败、异常或提交结果未知一律不返回可用 put_url —— 签名器调用 0 次。
%% 同 client_upload_id 重试经 fn_v5_register_pending 幂等返回原登记；
%% 快照不一致由数据库拒绝，恢复走 status 而不是重新签发。
-spec presign_authorized(
    integer(),
    binary(),
    binary(),
    binary(),
    binary() | undefined,
    undefined | binary()
) ->
    {ok, map()} | {error, term()}.
presign_authorized(Uid, FileName, MimeType, Scope, ScopeRef, ClientUploadId) ->
    case can_upload(Uid, Scope, ScopeRef) of
        ok ->
            ObjectKey = elib_oss:build_object_key(Uid, Scope, ScopeRef, FileName),
            Bucket = elib_oss:get_bucket(Scope),
            Registration = #{
                <<"filename">> => FileName,
                <<"mime">> => MimeType,
                <<"scope">> => Scope,
                <<"scope_ref">> =>
                    case ScopeRef of
                        undefined -> null;
                        _ -> ScopeRef
                    end
            },
            RegResult =
                try
                    attach_pending_repo:register_v5(
                        ObjectKey, Bucket, Scope, Uid, ClientUploadId, Registration
                    )
                of
                    {ok, _Session} = OK -> OK;
                    {error, RegReason} -> {error, RegReason}
                catch
                    PClass:PReason ->
                        ?ERROR_LOG([
                            "attach_logic presign register_v5 crashed: ",
                            ObjectKey,
                            PClass,
                            PReason
                        ]),
                        {error, registration_crashed}
                end,
            case RegResult of
                {ok, Session} ->
                    presign_session(Session, ObjectKey, Bucket, MimeType, Scope);
                {error, RegReason2} ->
                    %% fail-closed：无登记对象、无 URL；客户端同 ID 重试恢复。
                    ?ERROR_LOG([
                        "attach_logic presign registration failed (no URL issued): ",
                        ObjectKey,
                        RegReason2
                    ]),
                    {error, registration_failed}
            end;
        {error, _} = E ->
            E
    end.

presign_session(#{client_upload_id := undefined}, ObjectKey, Bucket, MimeType, Scope) ->
    case elib_oss:presign_put_for_key(Bucket, ObjectKey, MimeType, ?PUT_EXPIRES) of
        {ok, PutUrl} ->
            Base = #{
                <<"put_url">> => PutUrl,
                <<"object_key">> => ObjectKey,
                <<"expires_at">> => erlang:system_time(second) + ?PUT_EXPIRES
            },
            {ok, maybe_public_url(Scope, ObjectKey, Base)};
        %% A5-P03-2：endpoint 非客户端可达（未配 public_endpoint 的容器内部
        %% 地址）→ fail-closed，不向客户端签发任何 PUT URL。
        {error, _} = Error ->
            Error
    end;
presign_session(Session, _ProposedKey, _Bucket, MimeType, Scope) ->
    Key = maps:get(object_key, Session),
    State = maps:get(session_state, Session),
    case State of
        <<"confirmed">> ->
            {ok, #{
                <<"object_key">> => Key,
                <<"session_state">> => State,
                <<"client_upload_id">> => maps:get(client_upload_id, Session),
                <<"can_resume">> => false,
                <<"retry_action">> => <<"none">>
            }};
        <<"registered">> ->
            presign_registered(Session, Key, MimeType, Scope);
        _ ->
            {error, session_not_renewable}
    end.

presign_registered(
    #{
        storage_driver := Driver,
        storage_namespace := Ns,
        storage_container := Container,
        storage_locator_sha256 := Digest
    } = Session,
    Key,
    MimeType,
    Scope
) when
    is_binary(Driver),
    is_binary(Ns),
    is_binary(Container),
    is_binary(Digest),
    byte_size(Ns) > 0,
    byte_size(Container) > 0,
    byte_size(Digest) =:= 64
->
    Expiry = maps:get(expires_at, Session),
    Deadline = maps:get(deadline, Session),
    Now = erlang:system_time(second),
    case
        is_integer(Expiry) andalso is_integer(Deadline) andalso Now < Expiry andalso Now < Deadline
    of
        false ->
            {error, session_expired};
        true ->
            Cid = maps:get(client_upload_id, Session),
            %% C10：业务网关能力签发与 gateway 正文通道同步退役——按 register
            %% 冻结位置快照直接签 S3 presigned PUT（统一解析构造快照，driver
            %% 原子化且 endpoint/key/garage_config 齐备；解析 locator 与冻结值
            %% 逐字对照，并发改登记即 fail-closed）。
            case presign_snapshot_for(Key, Digest) of
                {ok, Snapshot} ->
                    case
                        attachment_storage:presign_put_snapshot(Snapshot, MimeType, ?PUT_EXPIRES)
                    of
                        {ok, PutUrl} ->
                            Base = #{
                                <<"put_url">> => PutUrl,
                                <<"object_key">> => Key,
                                <<"expires_at">> => Expiry,
                                <<"transport">> => <<"s3_put">>,
                                <<"client_upload_id">> => Cid,
                                <<"session_state">> => <<"registered">>
                            },
                            {ok, maybe_public_url(Scope, Key, Base)};
                        {error, _} = Err ->
                            Err
                    end;
                {error, _} = LocErr ->
                    LocErr
            end
    end;
presign_registered(_, _, _, _) ->
    {error, historical_location_unverified}.

%% register 冻结位置 → 统一解析快照（session_location 锁行重验 locator 与
%% registry 一致性）；解析 digest 与会话冻结 digest 不一致 = 登记已被并发
%% 改写或位置漂移，fail-closed 不签发（错误形状与位置校验语汇一致）。
presign_snapshot_for(Key, FrozenDigest) ->
    case attachment_storage:session_location(Key) of
        {ok, #{locator_digest := FrozenDigest} = Snapshot} -> {ok, Snapshot};
        _ -> {error, historical_location_unverified}
    end.

%% ===================================================================
%% confirm：写归属守卫 + 上传权校验 + HEAD 核实 + 落库
%% ===================================================================

%% Recovery uses the original declaration, never a caller-supplied replacement scope.
reauthorize_upload_session(Uid, #{
    <<"creator_user_id">> := Uid,
    <<"scope">> := Scope,
    <<"upload_registration">> := #{<<"subject">> := Subject, <<"declaration">> := Declaration}
}) when
    is_integer(Uid), Uid > 0, is_map(Subject), is_map(Declaration)
->
    Expected = #{<<"kind">> => <<"user">>, <<"principal">> => integer_to_binary(Uid)},
    case Subject =:= Expected andalso maps:get(<<"scope">>, Declaration, undefined) =:= Scope of
        true ->
            Ref =
                case maps:get(<<"scope_ref">>, Declaration, undefined) of
                    null -> undefined;
                    V -> V
                end,
            can_upload(Uid, Scope, Ref);
        false ->
            {error, forbidden}
    end;
reauthorize_upload_session(_, _) ->
    {error, forbidden}.

-spec confirm(integer(), binary(), binary(), binary() | undefined, map()) ->
    {ok, map()}
    | {error,
        forbidden_key
        | forbidden
        | upload_not_supported
        | invalid_key
        | object_not_found
        | file_too_large
        | invalid_file_type
        | term()}.
confirm(Uid, ObjectKey, Scope, ScopeRef, Meta) ->
    case elib_oss:owner_of_key(ObjectKey) of
        {ok, Uid} ->
            case can_upload(Uid, Scope, ScopeRef) of
                ok ->
                    %% W2-02：V5 会话（client_upload_id 非空，登记时由
                    %% fn_v5_register_pending 固定）走字节校验 + 原子会话确认；
                    %% 旧客户端 pending（无 V5 列）与无 pending 行保持 legacy。
                    case v5_session(ObjectKey) of
                        {ok, true} -> confirm_registered(Uid, ObjectKey, Scope, ScopeRef, Meta);
                        {ok, false} -> verify_and_save(Uid, ObjectKey, Scope, ScopeRef, Meta);
                        {error, _} = E -> E
                    end;
                {error, _} = E ->
                    E
            end;
        {ok, _Other} ->
            {error, forbidden_key};
        {error, R} ->
            {error, R}
    end.

confirm_registered(Uid, Key, Scope, Ref, Meta) ->
    case attach_pending_repo:status_lookup(Key) of
        {ok, Row} ->
            case session_request_matches(Uid, Scope, Ref, Row) of
                true ->
                    case reauthorize_upload_session(Uid, Row) of
                        ok -> verify_and_save_v5(Uid, Key, Scope, Ref, Meta);
                        {error, _} = E -> E
                    end;
                false ->
                    {error, scope_conflict}
            end;
        {error, _} = E ->
            E
    end.

session_request_matches(Uid, Scope, Ref, #{
    <<"creator_user_id">> := Uid,
    <<"scope">> := Scope,
    <<"upload_registration">> := #{<<"subject">> := Subject, <<"declaration">> := Declaration}
}) when
    is_map(Declaration)
->
    Subject =:= #{<<"kind">> => <<"user">>, <<"principal">> => integer_to_binary(Uid)} andalso
        maps:get(<<"scope">>, Declaration, undefined) =:= Scope andalso
        normalize_ref(maps:get(<<"scope_ref">>, Declaration, undefined)) =:= normalize_ref(Ref);
session_request_matches(_, _, _, _) ->
    false.

%% V5 会话判别：仅 client_upload_id 非空的登记行（迁移 178 列集）；
%% 旧 add/4 写入的 pending 行各 V5 列为 NULL，继续 legacy 链。
v5_session(ObjectKey) ->
    case attach_pending_repo:status_lookup(ObjectKey) of
        {ok, #{<<"session_state">> := State, <<"client_upload_id">> := Cid}} when
            State =:= <<"registered">>; State =:= <<"confirmed">>
        ->
            {ok, Cid =/= null};
        {ok, _} ->
            {ok, false};
        {error, not_found} ->
            {ok, false};
        {error, R} ->
            {error, R}
    end.

%% W2-02 V5 confirm：真实字节校验（02 §4「HEAD 本身不充分」）+ 原子会话确认。
%% 与 legacy 的差异：GET 全量字节算 SHA256/size 对照登记会话的 pin 快照；
%% confirm 事务内持锁重查 upload_content（锁前读数不构成授权）；
%% 读字节前先取 O(1) 首 stat 基线，锁后复核同一对象 stat（防 stat-confirm
%% 窗口覆写）；失败不删对象——pin 保留供同 receipt 重试，物理回收归 W4 GC。
-spec verify_and_save_v5(integer(), binary(), binary(), binary() | undefined, map()) ->
    {ok, map()} | {error, term()}.
verify_and_save_v5(Uid, ObjectKey, Scope, ScopeRef, Meta) ->
    case v5_object_bytes(ObjectKey, Scope) of
        {ok, Sha256, RealSize, RealType, StatCtx} ->
            case v5_meta_guard(Scope, RealType, RealSize, Meta) of
                ok ->
                    do_save_v5(
                        Uid, ObjectKey, Scope, ScopeRef, Meta, RealSize, RealType, Sha256, StatCtx
                    );
                {error, _} = E ->
                    E
            end;
        {error, not_found} ->
            {error, object_not_found};
        {error, _} = E ->
            E
    end.

%% C08（V3-12）：prepare_group_file_confirmation/confirm_group_file_tx 已随
%% group_file multipart 上传链（"登记即绑定"）退役——群文件引用唯一入口是
%% group_file_ds:bind_file（direct-v1 confirmed 逻辑引用）。

%% 读字节前先 head 建首 stat 基线（StatCtx 传 confirm 锁后复核）：
%% [S1, read] 覆写由哈希-pin 对照兜住，[read, 提交] 覆写由 S1/S2 不一致拒绝
%% ——两次 stat 夹逼不留成功口。S1 not_found 与读路径 not_found 同形状
%% （现有 object_not_found 语义不变，仅新增「两次 stat 不一致」拒绝原因）。
v5_object_bytes(Key, _Scope) ->
    case attachment_storage:session_location(Key) of
        {ok, legacy_unknown} ->
            {error, historical_location_unverified};
        {ok, #{driver := garage, mime := Mime} = I} ->
            v5_bytes_with_stat(attachment_storage_garage, I, Mime);
        %% V3-20 退役：disk root 读取面 fail-closed（不回 BEAM、不回 disk）。
        {ok, #{driver := disk}} ->
            {error, disk_driver_retired};
        {error, _} = E ->
            E;
        _ ->
            {error, unsupported_driver}
    end.

v5_bytes_with_stat(DriverMod, I, Mime) ->
    case attachment_storage:head_snapshot(I) of
        {ok, FirstStat} ->
            case DriverMod:read_snapshot(I) of
                {ok, Bytes} ->
                    StatCtx = #{snapshot => I, first_stat => FirstStat},
                    {ok, binary:encode_hex(crypto:hash(sha256, Bytes), lowercase), byte_size(Bytes),
                        Mime, StatCtx};
                {error, _} = E ->
                    E
            end;
        {error, not_found} ->
            {error, not_found};
        {error, _} = E ->
            E
    end.

%% 与 legacy verify_and_save 同口径的白名单/上限/教学复核；V5 失败不删对象。
v5_meta_guard(_Scope, RealType, RealSize, _Meta) ->
    case RealSize > elib_oss:max_file_size() of
        true ->
            {error, file_too_large};
        false ->
            case elib_oss:validate_file_type(RealType) of
                false ->
                    {error, invalid_file_type};
                true ->
                    ok
            end
    end.

-spec do_save_v5(
    integer(),
    binary(),
    binary(),
    binary() | undefined,
    map(),
    non_neg_integer(),
    binary(),
    binary(),
    map()
) ->
    {ok, map()} | {error, term()}.
do_save_v5(Uid, ObjectKey, Scope, ScopeRef, Meta, RealSize, RealType, Sha256, StatCtx) ->
    case group_anchor_msg_id(Scope, Meta) of
        {error, attachment_anchor_required} = E ->
            E;
        AnchorMsgId ->
            case normalize_cipher(maps:get(<<"cipher">>, Meta, undefined)) of
                {error, unsupported_cipher} ->
                    {error, unsupported_cipher};
                Cipher ->
                    do_save_v5_1(
                        Uid,
                        ObjectKey,
                        Scope,
                        ScopeRef,
                        Meta,
                        RealSize,
                        RealType,
                        Cipher,
                        AnchorMsgId,
                        Sha256,
                        StatCtx
                    )
            end
    end.

do_save_v5_1(
    Uid,
    ObjectKey,
    Scope,
    ScopeRef,
    _Meta,
    RealSize,
    RealType,
    Cipher,
    AnchorMsgId,
    Sha256,
    StatCtx
) ->
    Attach = confirm_attach_map(
        ObjectKey, Scope, ScopeRef, RealSize, RealType, Cipher, AnchorMsgId, Sha256
    ),
    Now = elib_dt:now(),
    try
        case
            elib_pg:with_deadlock_retry_tx(fun(Conn) ->
                confirm_v5_tx(Conn, ObjectKey, Scope, Cipher, Now, Uid, Attach, StatCtx)
            end)
        of
            ok ->
                {ok, maybe_public_url(Scope, ObjectKey, confirm_payload(ObjectKey))};
            {error, SaveReason} ->
                ?ERROR_LOG(["attach_logic v5 confirm tx failed: ", ObjectKey, SaveReason]),
                {error, SaveReason}
        end
    catch
        Class:Reason ->
            ?ERROR_LOG(["attach_logic v5 confirm save failed: ", Class, Reason]),
            {error, Reason}
    end.

%% confirm 行：真实字节 hash 落库（file_hash256=服务端 GET 校验值），
%% 其余列与 legacy save/4 同形状（md5 输入回退仅作用于无字节校验的 legacy）。
confirm_attach_map(ObjectKey, Scope, ScopeRef, RealSize, RealType, Cipher, AnchorMsgId, Sha256) ->
    #{
        <<"file_hash256">> => Sha256,
        <<"cipher">> => Cipher,
        <<"mime_type">> => RealType,
        <<"name">> => filename:basename(ObjectKey),
        <<"path">> => ObjectKey,
        <<"url">> => ObjectKey,
        <<"size">> => RealSize,
        <<"scope">> => Scope,
        <<"scope_ref">> => normalize_ref(ScopeRef),
        <<"anchor_msg_id">> => AnchorMsgId
    }.

%% confirm 线性化事务（02 §4）：workspace 资格 → 锁 pending 行重查 pin 与
%% scope → 锁后复核对象 stat（stat-confirm 窗口覆写不可放过）→
%% metadata insert-if-absent → fn_v5_confirm_pending registered→confirmed。
confirm_v5_tx(Conn, ObjectKey, Scope, _Cipher, Now, Uid, Attach, StatCtx) ->
    case attach_scope_target(Scope, maps:get(<<"scope_ref">>, Attach, undefined)) of
        {ok, Target} ->
            ok = workspace_guard:abort_on_error(
                attachment_ds:ensure_upload_scope_tx_retryable(Conn, Target, Uid)
            );
        passthrough ->
            ok
    end,
    case attach_pending_repo:lock_session_tx(Conn, ObjectKey) of
        {ok, not_found} ->
            throw({abort_tx, session_vanished});
        {error, LockReason} ->
            throw({abort_tx, LockReason});
        {ok, Session} ->
            case
                session_request_matches(
                    Uid, Scope, maps:get(<<"scope_ref">>, Attach, undefined), Session
                )
            of
                true -> ok;
                false -> throw({abort_tx, scope_conflict})
            end,
            %% 持锁重查 pin（锁前哈希结果只用于事务外 GET，此处为裁决基准）
            case pin_of(Session) of
                #{<<"sha256">> := PinSha, <<"size_bytes">> := PinSize} ->
                    PinSizeInt = ec_cnv:to_integer(PinSize),
                    case
                        PinSha =:= maps:get(<<"file_hash256">>, Attach) andalso
                            PinSizeInt =:= ec_cnv:to_integer(maps:get(<<"size">>, Attach))
                    of
                        true -> ok;
                        false -> throw({abort_tx, content_hash_mismatch})
                    end;
                _ ->
                    throw({abort_tx, content_not_pinned})
            end,
            %% 锁后二次 stat 复核（W2-02）：首 stat（读字节前）与此刻 head 不
            %% 一致即视为对象在 GET 与提交之间被覆写/删除——按现有
            %% content_hash_mismatch 路径拒绝，不留成功口。stat 不可得
            %% （网络/5xx）同样拒绝（fail-closed）；同 receipt 重试由 pin
            %% 保留语义承接。对象删后 tombstone 语义不变：入口 not_found
            %% 仍在 v5_object_bytes 按既有 object_not_found 返回。
            case storage_stat_unchanged(StatCtx) of
                true -> ok;
                false -> throw({abort_tx, content_hash_mismatch})
            end,
            case maps:get(<<"scope">>, Session, null) of
                PendingScope when PendingScope =/= null, PendingScope =/= Scope ->
                    throw({abort_tx, scope_conflict});
                _ ->
                    ok
            end,
            %% metadata insert-if-absent + scope/cipher 冲突复核 + 首审计一次
            %% （save_confirmed_tx 复用：重放不递增 referer，审计只在首行）
            Location = maps:with(
                [
                    <<"storage_driver">>,
                    <<"storage_namespace">>,
                    <<"storage_container">>,
                    <<"storage_locator_sha256">>
                ],
                Session
            ),
            ok = attachment_ds:save_confirmed_tx_retryable(Conn, Now, Uid, [
                maps:merge(Attach, Location)
            ]),
            case attachment_repo:confirmation_row_tx(Conn, ObjectKey) of
                {ok, #{<<"id">> := Id}} ->
                    case attach_pending_repo:confirm_session_tx(Conn, ObjectKey, Id) of
                        {ok, Id} ->
                            ok;
                        {ok, _OtherId} ->
                            throw({abort_tx, confirm_id_mismatch});
                        {error, ConfirmReason} ->
                            throw({abort_tx, ConfirmReason})
                    end;
                {ok, not_found} ->
                    throw({abort_tx, confirm_row_vanished});
                {error, RowReason} ->
                    throw({abort_tx, RowReason})
            end
    end.

pin_of(#{<<"upload_content">> := Content}) when is_map(Content) -> Content;
pin_of(_) -> #{}.

%% 锁后二次 stat：与首 stat（读字节前 head）对照同一冻结 snapshot I。
%% 任何非「完全一致」结果（覆写、删除、stat 不可得、键证据漂移）一律
%% false——调用方按 content_hash_mismatch 拒绝（fail-closed，不留成功口）。
storage_stat_unchanged(#{snapshot := Snapshot, first_stat := FirstStat}) ->
    case attachment_storage:head_snapshot(Snapshot) of
        {ok, SecondStat} -> stat_equal(FirstStat, SecondStat);
        {error, _} -> false
    end.

%% 键集并集逐键对照：任一键一边缺证据（undefined）一边有值即不一致
%% （缺证据退化仅发生在双方同缺——此时判据退化为 size，如实作为遗留风险上报）。
stat_equal(A, B) ->
    Keys = lists:usort(maps:keys(A) ++ maps:keys(B)),
    lists:all(fun(K) -> maps:get(K, A, undefined) =:= maps:get(K, B, undefined) end, Keys).

%% @doc 服务端 HEAD 核实真实性后落库（真实值覆盖客户端自报值）
-spec verify_and_save(integer(), binary(), binary(), binary() | undefined, map()) ->
    {ok, map()} | {error, term()}.
verify_and_save(Uid, ObjectKey, Scope, ScopeRef, Meta) ->
    Bucket = elib_oss:get_bucket(Scope),
    case elib_oss:head_object(Bucket, ObjectKey) of
        {error, not_found} ->
            {error, object_not_found};
        {error, R} ->
            %% not_found 之外的 HEAD 异常（如 416 空对象/5xx）必须留痕，
            %% 否则上层只看到笼统的"附件落库失败"400，无法定位。
            ?ERROR_LOG(["attach_logic confirm head_object failed: ", Bucket, ObjectKey, R]),
            {error, R};
        {ok, #{size := RealSize, content_type := RealType}} ->
            case RealSize > elib_oss:max_file_size() of
                true ->
                    reject_upload_object(ObjectKey, <<"confirm reject file_too_large">>),
                    {error, file_too_large};
                false ->
                    case elib_oss:validate_file_type(RealType) of
                        false ->
                            reject_upload_object(ObjectKey, <<"confirm reject invalid_file_type">>),
                            {error, invalid_file_type};
                        true ->
                            do_save(Uid, ObjectKey, Scope, ScopeRef, Meta, RealSize, RealType)
                    end
            end
    end.

%% W4-01 入口收口（02 §4/§5，F11）：内容拒绝不再直接删字节——同事务
%% registered→rejected→delete_intent + ready job + 审计（迁移 184），字节由
%% Worker 删；主动拒绝即写权限撤权，不受能力窗限制。无 pending 行（旧客户端
%% 未登记对象）无意图锚点：ERROR 留痕隔离，绝不绕过队列直接删。
-spec reject_upload_object(binary(), binary()) -> ok.
reject_upload_object(ObjectKey, Reason) ->
    case attach_pending_repo:intent_pending_delete(ObjectKey, <<"reject">>, Reason) of
        ok ->
            ok;
        {error, not_found} ->
            ?ERROR_LOG([
                "attach_logic reject: no pending session anchor, bytes isolated "
                "(not deleted, queue-only reclamation): ",
                ObjectKey,
                Reason
            ]),
            ok;
        {error, Reason2} ->
            %% intent 落败（并发 tombstone/锁冲突等）：对象保留，日志留痕；
            %% 绝不回退到直接删字节。
            ?ERROR_LOG([
                "attach_logic reject: pending delete_intent failed, bytes retained: ",
                ObjectKey,
                Reason,
                Reason2
            ]),
            ok
    end.

-spec do_save(
    integer(), binary(), binary(), binary() | undefined, map(), non_neg_integer(), binary()
) ->
    {ok, map()} | {error, term()}.
do_save(Uid, ObjectKey, Scope, ScopeRef, Meta, RealSize, RealType) ->
    case group_anchor_msg_id(Scope, Meta) of
        {error, attachment_anchor_required} = E ->
            E;
        AnchorMsgId ->
            case normalize_cipher(maps:get(<<"cipher">>, Meta, undefined)) of
                {error, unsupported_cipher} ->
                    %% fail-closed：不做套件协商。落库成 null 会把密文对象**标成明文**，
                    %% 那才是真正危险的降级——日后回迁盘点会漏掉它，读取侧也会当明文直读。
                    {error, unsupported_cipher};
                Cipher ->
                    do_save_1(
                        Uid,
                        ObjectKey,
                        Scope,
                        ScopeRef,
                        Meta,
                        RealSize,
                        RealType,
                        Cipher,
                        AnchorMsgId
                    )
            end
    end.

%% 群附件必须在上传前生成消息 ID；其它 scope 不参与群历史边界。
group_anchor_msg_id(<<"group">>, Meta) ->
    case maps:get(<<"anchor_msg_id">>, Meta, undefined) of
        MsgId when is_binary(MsgId), byte_size(MsgId) > 0, byte_size(MsgId) =< 128 -> MsgId;
        _ -> {error, attachment_anchor_required}
    end;
group_anchor_msg_id(_Scope, _Meta) ->
    null.

%% 只接受 null（明文，含全部旧客户端）与冻结的唯一套件名。
%% 与客户端 AttachmentDescriptor.supportedCipher 保持同一个值。
normalize_cipher(undefined) -> null;
normalize_cipher(null) -> null;
normalize_cipher(<<>>) -> null;
normalize_cipher(<<"AES-256-GCM">>) -> <<"AES-256-GCM">>;
normalize_cipher(_) -> {error, unsupported_cipher}.

do_save_1(Uid, ObjectKey, Scope, ScopeRef, Meta, RealSize, RealType, Cipher, AnchorMsgId) ->
    Attach = #{
        %% file_hash256（SHA-256）仅作完整性参考，不作安全边界。
        %% 双读兼容：新客户端传 file_hash256，旧客户端过渡期仍传 md5。
        %% ⚠️ E2EE-061 拍板 ①：cipher 非 NULL 时这里存的是**密文**哈希，
        %% 明文哈希只在客户端加密的 attachment_descriptor 内，永不到达服务端。
        <<"file_hash256">> => maps:get(
            <<"file_hash256">>, Meta, maps:get(<<"md5">>, Meta, <<>>)
        ),
        %% 密文判别位（迁移 00000052）。null = 明文对象，旧客户端语义完全不变。
        <<"cipher">> => Cipher,
        %% mime_type/size 一律采用服务端 HEAD 核实的真实值
        <<"mime_type">> => RealType,
        <<"name">> => filename:basename(ObjectKey),
        %% path/url 存 ObjectKey（受限读取经 view_url 签发，public 直读公开 URL）
        <<"path">> => ObjectKey,
        <<"url">> => ObjectKey,
        <<"size">> => RealSize,
        <<"scope">> => Scope,
        <<"scope_ref">> => normalize_ref(ScopeRef),
        <<"anchor_msg_id">> => AnchorMsgId
    },
    Now = elib_dt:now(),
    try
        SaveResult =
            elib_pg:with_tx(fun(Conn) ->
                %% T7 归档写守卫（A2 收口）：附件转正落库（attachment 元数据写）与
                %% 守卫同事务——scope=group/channel 时按 {group, Ref}/{channel, Ref}
                %% 按 Org/成员 → Workspace 锁序重验资格；archived 拒绝（错误码 980）；
                %% c2c/moment/private/public 为个人域直通（T7 结项：scope 落库不可变
                %% + 读 ACL 恒绑定原 scope，无进 workspace 路径——设计决定非遗漏，
                %% 判定依据详见 workspace_resolver 的 attachment 子句注释）。
                case attach_scope_target(Scope, ScopeRef) of
                    {ok, Target} ->
                        ok = workspace_guard:abort_on_error(
                            attachment_ds:ensure_upload_scope_tx(Conn, Target, Uid)
                        ),
                        attachment_ds:save_confirmed_tx(Conn, Now, Uid, [Attach]);
                    passthrough ->
                        %% W2-02：个人域 confirm 同样 insert-if-absent（重放
                        %% 不递增 referer；真实引用新增仍走 save/4）。
                        case attachment_repo:confirm_if_absent_tx(Conn, Now, Uid, Attach) of
                            {ok, _Id, _First} -> ok;
                            {error, Reason} -> throw({abort_tx, Reason})
                        end
                end
            end),
        case SaveResult of
            {error, SaveReason} ->
                %% 归档拒绝（{980, Msg}）等事务错误原样返回，不吞成 badmatch
                ?ERROR_LOG(["attach_logic confirm save tx failed: ", SaveReason]),
                {error, SaveReason};
            ok ->
                %% #20：转正后销账。放在事务**之后**——销早了若落库失败，
                %% 对象既不在 attachment 表也不在 pending 表，就永久收不回了。
                %% 销账失败也不会误删：attach_pending_repo:list_expired/1 带
                %% `NOT EXISTS (attachment.path = object_key)` 守卫，已转正的对象
                %% 清理器一律不碰。但仍要留痕，残留行会一直被扫到。
                %% 同样必须 try/catch：这段在外层 try 里，pending_remove 抛异常会被
                %% 外层 catch 成 {error, Reason} —— 附件其实**已经落库成功**了，却给
                %% 调用方返回失败，客户端会重试或提示上传失败。销账失败无伤大雅
                %% （list_expired 有 NOT EXISTS 守卫兜底），绝不能反过来污染 confirm 结果。
                _ =
                    try attachment_ds:pending_remove(ObjectKey) of
                        ok ->
                            ok;
                        {error, PendReason} ->
                            ?ERROR_LOG([
                                "attach_logic confirm pending_remove failed: ",
                                ObjectKey,
                                PendReason
                            ])
                    catch
                        PClass:PReason ->
                            ?ERROR_LOG([
                                "attach_logic confirm pending_remove crashed: ",
                                ObjectKey,
                                PClass,
                                PReason
                            ])
                    end,
                %% Step 10：confirm 响应补 attachment_id（字符串，教学契约 TSID；
                %% 保留 object_key 向后兼容；查询失败不阻断——旧字段仍可用）
                {ok, maybe_public_url(Scope, ObjectKey, confirm_payload(ObjectKey))}
        end
    catch
        Class:Reason ->
            ?ERROR_LOG(["attach_logic confirm save failed: ", Class, Reason]),
            {error, Reason}
    end.

%% @doc T7 归档写守卫目标映射：group/channel 附件按 scope_ref 解析目标资源；
%% 其余 scope（c2c/moment/private/public）为个人域直通（T7 结项结论：
%% attachment.scope 落库后不可变、读 ACL 恒绑定原 scope、进群/频道的唯一
%% 途径是上传时即带 group/channel scope——个人域附件不存在落入 workspace
%% 范围的路径，守卫 N/A 是设计决定而非遗漏）。
%% Step 10：confirm 成功 payload = {object_key（兼容保留）, attachment_id（TSID 字符串）}
%% 落库为 upsert（uk path），保存成功后按 path 回读 id；回读失败仅返回旧字段
-spec confirm_payload(binary()) -> map().
confirm_payload(ObjectKey) ->
    Base = #{<<"object_key">> => ObjectKey},
    try attachment_ds:find_by_path(ObjectKey) of
        {ok, #{<<"id">> := AttId}} when is_integer(AttId) ->
            Base#{<<"attachment_id">> => integer_to_binary(AttId)};
        _ ->
            Base
    catch
        _:_ ->
            Base
    end.

-spec attach_scope_target(binary(), binary() | undefined) ->
    {ok, {group | channel, integer() | binary()}} | passthrough.
attach_scope_target(<<"group">>, Ref) when Ref =/= undefined, Ref =/= <<>>, Ref =/= null ->
    {ok, {group, Ref}};
attach_scope_target(<<"channel">>, Ref) when Ref =/= undefined, Ref =/= <<>>, Ref =/= null ->
    {ok, {channel, Ref}};
attach_scope_target(_Scope, _Ref) ->
    passthrough.

%% ===================================================================
%% 上传权校验 can_upload/3（confirm/presign 共用）
%% ===================================================================

-spec can_upload(integer(), binary(), binary() | undefined) ->
    ok | {error, term()}.
can_upload(_Uid, <<"public">>, _ScopeRef) ->
    ok;
can_upload(_Uid, <<"private">>, _ScopeRef) ->
    ok;
can_upload(_Uid, <<"c2c">>, undefined) ->
    {error, forbidden};
can_upload(Uid, <<"c2c">>, ScopeRef) when is_binary(ScopeRef) ->
    case conv_key_vo:c2c_members(ScopeRef) of
        {ok, {A, B}} when Uid =:= A; Uid =:= B -> ok;
        _ -> {error, forbidden}
    end;
can_upload(Uid, <<"group">>, ScopeRef) ->
    case to_int(ScopeRef) of
        {ok, Gid} ->
            case group_member_ds:is_member(Gid, Uid) of
                true -> ok;
                false -> {error, forbidden}
            end;
        error ->
            {error, forbidden}
    end;
%% channel：发帖人须是该频道订阅者（scope_ref=频道 id），与读鉴权
%% authorize/2 同款判定。此前是 upload_not_supported 占位：客户端频道发帖页
%% 标 scope=channel 后 presign 被拒 → 新图发不出去；不标则落库 private，
%% 订阅者 view_url 授权失败（BUG#124）。
can_upload(Uid, <<"channel">>, ScopeRef) ->
    case to_int(ScopeRef) of
        {ok, ChannelId} ->
            case has_channel_attachment_access(Uid, ChannelId) of
                true -> ok;
                false -> {error, forbidden}
            end;
        error ->
            {error, forbidden}
    end;
%% moment：任何登录用户可为自己的动态上传媒体（scope_ref 发帖时未知，
%% 上传放行；真正可见性在读时由 authorize_moment 按帖子 ACL 卡）。
%% 发帖后 moment_logic:create_post 会把这些附件 scope_ref 回填成 momentId。
can_upload(_Uid, <<"moment">>, _ScopeRef) ->
    ok;
%% talk_record（T06/DESIGN §6/§10.1）：上传权走记录域 adapter——scope_ref=
%% record_id，owner 单写入者 + 企业记录组织归属复核；不允许借 private
%% creator 语义绕过记录 ACL。
can_upload(Uid, <<"talk_record">>, ScopeRef) ->
    talk_record_attachment_adapter:can_upload(Uid, ScopeRef);
%% 组织单聊附件（T25）：scope_ref=org_dm:<orgId>:<convId>；调用者须为
%% 当前 active 且非纯 guest 的组织成员并属于该会话。资格门消费成员修订
%% 栅栏与可见起点（失败一律拒绝，不绕回个人域）。
can_upload(Uid, <<"org_dm">>, ScopeRef) ->
    case parse_org_dm_ref(ScopeRef) of
        {ok, Org, Conv} ->
            case org_dm_participant(Uid, Org, Conv) of
                true -> ok;
                false -> {error, forbidden}
            end;
        error ->
            {error, forbidden}
    end;
can_upload(_Uid, _Scope, _ScopeRef) ->
    {error, forbidden}.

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
            case authorize(Uid, Rec) of
                true -> authorized_mint_view(Rec, ObjectKey);
                false -> {error, forbidden}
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
            case authorize(Uid, Rec) of
                true -> web_authorized_mint(Rec, ObjectKey);
                false -> {error, forbidden}
            end;
        _ ->
            {error, forbidden}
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
                    case authorize(Uid, Rec) of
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
            case authorize(Uid, Rec) of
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
            case authorize(Uid, Rec) of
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

%% @doc 读归属鉴权分发：Rec = #{scope, scope_ref, creator_user_id}
-spec authorize(integer(), map()) -> boolean().
authorize(_, #{<<"status">> := Status}) when not is_integer(Status); Status < 0 ->
    false;
authorize(Uid, Rec) ->
    case authorize(maps:get(<<"scope">>, Rec, <<"private">>), Uid, Rec) of
        true -> true;
        false -> authorize_forwarded(Uid, Rec)
    end.

authorize_forwarded(Uid, #{
    <<"status">> := 1, <<"lifecycle_state">> := <<"live">>, <<"path">> := Key
}) ->
    forward_attachment_repo:authorize(Key, Uid);
authorize_forwarded(_, _) ->
    false.

-spec authorize(binary(), integer(), map()) -> boolean().
authorize(<<"public">>, _Uid, _Rec) ->
    true;
authorize(<<"private">>, Uid, Rec) ->
    Uid =:= maps:get(<<"creator_user_id">>, Rec, 0);
authorize(<<"c2c">>, Uid, Rec) ->
    case scope_ref(Rec) of
        ScopeRef when is_binary(ScopeRef) ->
            case conv_key_vo:c2c_members(ScopeRef) of
                {ok, {A, B}} -> Uid =:= A orelse Uid =:= B;
                _ -> false
            end;
        _ ->
            false
    end;
authorize(<<"group">>, Uid, Rec) ->
    case maps:get(<<"path">>, Rec, undefined) of
        ObjectKey when is_binary(ObjectKey), ObjectKey =/= <<>> ->
            attachment_ds:authorize_group_access(ObjectKey, Uid);
        _ ->
            false
    end;
authorize(<<"channel">>, Uid, Rec) ->
    case to_int(scope_ref(Rec)) of
        {ok, ChannelId} -> has_channel_attachment_access(Uid, ChannelId);
        error -> false
    end;
authorize(<<"moment">>, Uid, Rec) ->
    authorize_moment_scope(Uid, Rec);
%% talk_record（T06/DESIGN §10.3 回听行）：记录 ACL → 附件授权链——记录
%% 未删除 +（owner 或活跃 grant）+ 本记录有效 bound 引用，三条件同查；
%% 通用用户附件授权（private 按 creator）不构成旁路。无引用 fail-closed。
authorize(<<"talk_record">>, Uid, Rec) ->
    talk_record_attachment_adapter:authorize(Uid, Rec);
%% 组织单聊附件（T25）：每次签发前重验成员 fence、会话参与人类别与可见起点；
%% 被撤权后重入的成员不得读取 visible_since 之前创建的附件。
authorize(<<"org_dm">>, Uid, Rec) ->
    case {parse_org_dm_ref(scope_ref(Rec)), maps:get(<<"path">>, Rec, undefined)} of
        {{ok, Org, Conv}, Path} when is_binary(Path), Path =/= <<>> ->
            case organization_direct_conversation_access_ds:member(Org, Uid) of
                {ok, #{visible_since := Since}} ->
                    org_dm_attachment_visible(Uid, Org, Conv, Since, Path);
                _ ->
                    false
            end;
        _ ->
            false
    end;
authorize(_Scope, _Uid, _Rec) ->
    false.

%% BUILD-00R：moment 未编译时 scope 走 fail-closed（false），不引用 moment_ds
-ifdef(IMBOY_FEATURE_MOMENT).
-spec authorize_moment_scope(integer(), map() | list()) -> boolean().
authorize_moment_scope(Uid, Rec) ->
    case to_int(scope_ref(Rec)) of
        {ok, MomentId} -> authorize_moment(Uid, MomentId);
        error -> false
    end.

%% @doc 朋友圈动态：先取 Post 再按可见性规则判定（复用 moment_ds 现成 ACL）
-spec authorize_moment(integer(), integer()) -> boolean().
authorize_moment(Uid, MomentId) ->
    case moment_ds:get_post(MomentId) of
        Post when is_map(Post), map_size(Post) > 0 ->
            moment_ds:can_view_post(Uid, Post);
        _ ->
            false
    end.
-else.
-spec authorize_moment_scope(integer(), map() | list()) -> boolean().
authorize_moment_scope(_Uid, _Rec) ->
    false.
-endif.

%% 频道附件必须跟频道正文使用同一权益模型：免费/私有频道保持原有的
%% 「订阅者可访问」语义；付费频道只接受有效购买或频道管理角色，不能因为
%% 历史脏订阅而绕过正文的购买校验。
%% 频道管理角色（创建者/管理员 role>0）在所有类型下都有附件读写权——
%% 与 ensure_channel_content_access 的角色短路一致：创建者发帖不强制先订阅，
%% 否则创建者发语音/图片会在 presign 被 403（BUG：公开频道创建者发语音
%% 「无权向该范围上传」）。
-spec has_channel_attachment_access(integer(), integer()) -> boolean().
has_channel_attachment_access(Uid, ChannelId) ->
    attachment_ds:authorize_channel_scope(ChannelId, Uid) andalso
        has_channel_attachment_entitlement(Uid, ChannelId).

-spec has_channel_attachment_entitlement(integer(), integer()) -> boolean().
has_channel_attachment_entitlement(Uid, ChannelId) ->
    case channel_logic_common:get_user_role(ChannelId, Uid) of
        Role when is_integer(Role), Role > 0 ->
            true;
        _ ->
            case channel_ds:find_by_id(ChannelId, <<"id,access_type,status">>) of
                #{<<"access_type">> := 1} -> paid_channel_attachment_access(Uid, ChannelId);
                #{<<"access_type">> := _} -> channel_subscription_ds:is_subscribed(ChannelId, Uid);
                _ -> false
            end
    end.

-spec paid_channel_attachment_access(integer(), integer()) -> boolean().
paid_channel_attachment_access(Uid, ChannelId) ->
    case channel_logic_common:ensure_channel_content_access(Uid, ChannelId) of
        ok -> true;
        _ -> false
    end.

%% ===================================================================
%% 内部辅助
%% ===================================================================

-spec maybe_public_url(binary(), binary(), map()) -> map().
maybe_public_url(<<"public">>, ObjectKey, Map) ->
    Map#{<<"public_url">> => elib_oss:public_url_for_key(ObjectKey)};
maybe_public_url(_Scope, _ObjectKey, Map) ->
    Map.

parse_org_dm_ref(Ref) when is_binary(Ref) ->
    case binary:split(Ref, <<":">>, [global]) of
        [<<"org_dm">>, OrgBin, ConvBin] ->
            case {positive_decimal(OrgBin), positive_decimal(ConvBin)} of
                {{ok, Org}, {ok, Conv}} -> {ok, Org, Conv};
                _ -> error
            end;
        _ ->
            error
    end;
parse_org_dm_ref(_) ->
    error.

positive_decimal(Bin) when is_binary(Bin), byte_size(Bin) > 0, byte_size(Bin) =< 19 ->
    case re:run(Bin, <<"^[0-9]{1,19}$">>, [{capture, none}]) of
        match ->
            Value = binary_to_integer(Bin),
            case Value > 0 andalso Value =< 16#7fffffffffffffff of
                true -> {ok, Value};
                false -> error
            end;
        nomatch ->
            error
    end;
positive_decimal(_) ->
    error.

org_dm_participant(Uid, Org, Conv) when is_integer(Uid), Uid > 0 ->
    case organization_direct_conversation_access_ds:member(Org, Uid) of
        {ok, #{visible_since := Since}} when Since =/= never ->
            case organization_direct_conversation_repo:conversation_peer(Org, Conv, Uid) of
                {ok, Peer} when is_integer(Peer), Peer > 0 -> true;
                _ -> false
            end;
        _ ->
            false
    end;
org_dm_participant(_, _, _) ->
    false.

org_dm_attachment_visible(Uid, Org, Conv, Since, Path) ->
    case org_dm_participant(Uid, Org, Conv) of
        false ->
            false;
        true ->
            case Since of
                unbounded ->
                    true;
                {since, SinceMs} when is_integer(SinceMs) ->
                    case attachment_ds:find_created_at_ms(Path) of
                        {ok, CreatedMs} when is_integer(CreatedMs) -> CreatedMs >= SinceMs;
                        _ -> false
                    end;
                _ ->
                    false
            end
    end.

-spec scope_ref(map()) -> binary() | undefined.
scope_ref(Rec) ->
    case maps:get(<<"scope_ref">>, Rec, undefined) of
        null -> undefined;
        V -> V
    end.

-spec to_int(binary() | integer() | undefined) -> {ok, integer()} | error.
to_int(I) when is_integer(I) ->
    {ok, I};
to_int(B) when is_binary(B) ->
    try
        {ok, binary_to_integer(B)}
    catch
        _:_ -> error
    end;
to_int(_) ->
    error.

-spec normalize_ref(binary() | undefined) -> binary() | null.
normalize_ref(undefined) -> null;
normalize_ref(<<>>) -> null;
normalize_ref(R) -> R.
