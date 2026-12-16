-module(enterprise_asset_logic).

-moduledoc "企业附件业务逻辑（EPGZ-04 INT-07/08）—— Garage presign → PUT → confirm 流程。".
%%%
% EPGZ-04 INT-07/08 企业附件（Application 域 Garage presign -> PUT -> confirm）。
%
% 链路复用（零新逻辑桩）：presign 纯签名计算（elib_oss:presign_put_for_key
% 复用 lib 层；object key 企业域前缀 eoa/<org>/<app>/ 与个人 u<Uid>/ 物理
% 隔离）；confirm 复用 HEAD 核实模式（elib_oss:head_object，服务端真实值
% 覆盖客户端自报值——与 attach_logic:verify_and_save 同一范式），差异是
% ownership 校验维度从 uid 换成 (org, app)（scope 校验）+ confirm 与
% file.confirmed webhook 事件同事务原子。
%
% 固定非 E2EE：企业托管附件为服务端明文对象（attachment.cipher 恒 null），
% 不触个人附件加密链（attachment_cipher 00000052 的客户端加密语义）。
%%%

-export([presign_tx/3, presign_recovery_tx/3, confirm_tx/3]).

-include("log.hrl").

-define(PUT_EXPIRES, 3600).

%%%===================================================================
%%% INT-07 presign
%%%===================================================================

%% @doc 签发短期上传 URL。
%% Input（atom 键）：
%%   file_name  必填 binary 1..256
%%   mime_type  必填 binary（elib_oss 白名单预检；confirm 以 HEAD 真实值复核）
%%   size_bytes 可选 integer（>0 且 <= 有效上限（min(全局, 应用策略)）预检）
%% 返回 {ok, #{file_id, object_key, put_url, expires_at}}。
-spec presign_tx(any(), map(), map()) -> {ok, map()} | {error, {binary(), term()}}.
presign_tx(Conn, Ctx, Input) when is_map(Input) ->
    Operation = maps:get(operation, Input, undefined),
    ClientUploadId = maps:get(client_upload_id, Input, undefined),
    case {Operation, ClientUploadId} of
        {<<"status">>, _} ->
            presign_status_tx(Conn, Ctx, Input);
        {<<"renew">>, _} ->
            presign_renew_tx(Conn, Ctx, Input);
        %% V5 register：带 client_upload_id 的新会话走失败关闭协议链
        %% （02 §137：内部应用复用 attach_pending 既有 session 表）；
        %% 无 UUID 的旧调用方由服务端补 UUID，同样只返回已登记的稳定结果。
        {_, Cid} when Cid =/= undefined, Cid =/= <<>> ->
            presign_register_v5_tx(Conn, Ctx, Input);
        _ ->
            presign_register_v5_tx(Conn, Ctx, Input#{client_upload_id => elib_uuid:gen_v7()})
    end;
presign_tx(_Conn, _Ctx, _Input) ->
    {error, {<<"invalid_request">>, input_not_map}}.

%%%===================================================================
%%% V5 恢复 API（02 §137/§143）：register 失败关闭、status 只读、renew 单调
%%% 稳定身份在事务内保存；签发一律由 handler COMMIT 分支完成（F19），
%%% 因此本节返回的 map 绝不含 put_url/upload_capability。
%%%===================================================================

v5_snapshot(Ctx, Input) ->
    OrgId = maps:get(organization_id, Ctx),
    {Kind, SubjId} = subject(Ctx),
    Declaration = maps:merge(
        #{
            <<"filename">> => maps:get(file_name, Input, undefined),
            <<"mime">> => maps:get(mime_type, Input, undefined),
            <<"scope">> => <<"enterprise">>,
            <<"org_id">> => OrgId
        },
        %% fn_v5_confirm_pending 交叉核对键：subject.principal 必须与
        %% declaration 内同源主体 id 一致（application/integration_system
        %% 双槽位分别落 application_id / integration_system_id）。
        subject_declaration_key(Kind, SubjId)
    ),
    #{
        <<"subject">> => #{
            <<"kind">> => subject_kind_bin(Kind),
            <<"principal">> => integer_to_binary(SubjId),
            <<"org_id">> => integer_to_binary(OrgId)
        },
        <<"declaration">> => Declaration
    }.

%% R05b：源身份唯一读点（audit_source 单点，设计钉点）——
%% application → {application, AppId}；integration_system → {integration_system, SysId}。
-spec subject(map()) -> {application | integration_system, integer()}.
subject(Ctx) ->
    #{source_kind := Kind, source_id := SubjId} = enterprise_internal_auth:audit_source(Ctx),
    {Kind, SubjId}.

subject_kind_bin(application) -> <<"application">>;
subject_kind_bin(integration_system) -> <<"integration_system">>.

subject_declaration_key(application, AppId) ->
    #{<<"application_id">> => AppId};
subject_declaration_key(integration_system, SysId) ->
    #{<<"integration_system_id">> => SysId}.

%% attachment.info origin 元数据按源槽位（audit_source 同口径）：App 行逐字
%% 保留 origin_application_id；系统行不产该键（不伪造 null App 归属）。
origin_info(application, AppId) ->
    #{
        origin_kind => <<"enterprise_application">>,
        origin_application_id => AppId
    };
origin_info(integration_system, SysId) ->
    #{
        origin_kind => <<"enterprise_integration_system">>,
        origin_integration_system_id => SysId
    }.

presign_register_v5_tx(Conn, Ctx, Input) ->
    OrgId = maps:get(organization_id, Ctx),
    {Kind, SubjId} = subject(Ctx),
    FileName = maps:get(file_name, Input, undefined),
    MimeType = maps:get(mime_type, Input, undefined),
    SizeHint = maps:get(size_bytes, Input, undefined),
    ClientUploadId = maps:get(client_upload_id, Input),
    case enterprise_asset_retention_logic:content_policy_tx(Conn, Ctx, Input) of
        {ok, Policy} ->
            MaxBytes = enterprise_asset_retention_logic:effective_max_bytes(Policy, SizeHint),
            case
                valid_name(FileName) andalso
                    enterprise_asset_retention_logic:mime_allowed(Policy, MimeType) andalso
                    valid_size_hint(SizeHint, MaxBytes) andalso
                    valid_client_upload_id(ClientUploadId)
            of
                true ->
                    ObjectKey = enterprise_asset_repo:build_object_key(
                        Kind, OrgId, SubjId, FileName
                    ),
                    Bucket = elib_oss:get_bucket(<<"enterprise">>),
                    case
                        attach_pending_repo:register_v5_tx(
                            Conn,
                            ObjectKey,
                            Bucket,
                            <<"enterprise">>,
                            0,
                            ClientUploadId,
                            v5_snapshot(Ctx, Input)
                        )
                    of
                        {ok, Registration} ->
                            {ok,
                                stable_registration(
                                    maps:get(object_key, Registration),
                                    maps:get(bucket, Registration),
                                    MimeType,
                                    Registration
                                )};
                        {error, Reason} ->
                            %% 失败关闭：登记失败无任何能力，COMMIT 回滚由
                            %% handler 以业务错误应答（AC01）。
                            {error, {<<"service_unavailable">>, Reason}}
                    end;
                false ->
                    {error, {<<"invalid_request">>, invalid_presign_input}}
            end;
        {error, _} = Err ->
            Err
    end.

%% 只读回查：无能力、跨主体不泄露存在性（02 §137）。
presign_status_tx(Conn, Ctx, Input) ->
    IdOrKey = id_or_key(Input),
    case IdOrKey of
        undefined ->
            {error, {<<"invalid_request">>, missing_session_identity}};
        _ ->
            case attach_pending_repo:status_lookup_tx(Conn, IdOrKey) of
                {ok, Row} ->
                    case v5_subject_matches(Row, subject(Ctx)) of
                        true -> {ok, status_view(Row)};
                        false -> {error, {<<"not_found">>, session_not_found}}
                    end;
                {error, not_found} ->
                    {error, {<<"not_found">>, session_not_found}};
                {error, Reason} ->
                    {error, {<<"service_unavailable">>, Reason}}
            end
    end.

%% renew：单调提交新到期（事务内稳定状态），签发在 handler COMMIT 分支。
presign_renew_tx(Conn, Ctx, Input) ->
    IdOrKey = id_or_key(Input),
    case IdOrKey of
        undefined ->
            {error, {<<"invalid_request">>, missing_session_identity}};
        _ ->
            case attach_pending_repo:status_lookup_tx(Conn, IdOrKey) of
                {ok, #{<<"session_state">> := <<"registered">>} = Row} ->
                    case v5_subject_matches(Row, subject(Ctx)) of
                        false ->
                            {error, {<<"not_found">>, session_not_found}};
                        true ->
                            Deadline = unix_of(maps:get(<<"session_deadline">>, Row)),
                            Now = erlang:system_time(second),
                            case Now >= Deadline of
                                true ->
                                    {error, {<<"gone">>, session_expired}};
                                false ->
                                    Key = maps:get(<<"object_key">>, Row),
                                    NewExpiry = min(Now + ?PUT_EXPIRES, Deadline),
                                    case
                                        attach_pending_repo:renew_capability_tx(
                                            Conn, Key, 0, NewExpiry
                                        )
                                    of
                                        {ok, #{committed_expires_at := Committed}} ->
                                            {ok, #{
                                                <<"object_key">> => Key,
                                                <<"client_upload_id">> =>
                                                    maps:get(<<"client_upload_id">>, Row),
                                                <<"bucket">> => maps:get(<<"bucket">>, Row),
                                                <<"mime_type">> => declared_mime(Row),
                                                <<"session_state">> => <<"registered">>,
                                                <<"deadline">> => Deadline,
                                                <<"expires_at">> => Committed,
                                                <<"renew">> => true
                                            }};
                                        {error, not_renewable} ->
                                            {error, {<<"conflict">>, session_not_renewable}};
                                        {error, Reason} ->
                                            {error, {<<"service_unavailable">>, Reason}}
                                    end
                            end
                    end;
                {ok, #{<<"session_state">> := _Terminal}} ->
                    {error, {<<"conflict">>, session_terminal}};
                {error, not_found} ->
                    {error, {<<"not_found">>, session_not_found}};
                {error, Reason} ->
                    {error, {<<"service_unavailable">>, Reason}}
            end
    end.

%% The idempotency body identifies a committed registration, never its current state.
%% 幂等缓存仅提供原登记身份；当前主体、终态和冻结位置必须在同一锁域重读。
-spec presign_recovery_tx(any(), map(), map()) -> {ok, map()} | {error, {binary(), term()}}.
presign_recovery_tx(Conn, Ctx, Cached) ->
    Key = maps:get(<<"object_key">>, Cached, undefined),
    OrgId = maps:get(organization_id, Ctx),
    {Kind, SubjId} = subject(Ctx),
    case is_binary(Key) andalso enterprise_asset_repo:owned_key(Key, Kind, OrgId, SubjId) of
        false ->
            {error, {<<"resource_not_found">>, session_not_found}};
        true ->
            case enterprise_asset_repo:recovery_session_tx(Conn, Key) of
                {ok, Row} -> recover_session(Ctx, Cached, Row);
                {error, not_found} -> {error, {<<"resource_not_found">>, session_not_found}};
                {error, _} -> {error, {<<"security_gate_closed">>, recovery_unavailable}}
            end
    end.

recover_session(Ctx, Cached, Row) ->
    OrgId = maps:get(organization_id, Ctx),
    {Kind, SubjId} = subject(Ctx),
    ExpectedSubject = #{
        <<"kind">> => subject_kind_bin(Kind),
        <<"principal">> => integer_to_binary(SubjId),
        <<"org_id">> => integer_to_binary(OrgId)
    },
    Registration = maps:get(<<"upload_registration">>, Row, #{}),
    Subject =
        case Registration of
            #{<<"subject">> := S} -> S;
            _ -> undefined
        end,
    case
        Subject =:= ExpectedSubject andalso
            maps:get(<<"scope">>, Row, undefined) =:= <<"enterprise">> andalso
            maps:get(<<"client_upload_id">>, Row, undefined) =:=
                maps:get(<<"client_upload_id">>, Cached)
    of
        false -> {error, {<<"resource_not_found">>, session_not_found}};
        true -> recover_session_state(Ctx, Cached, Row)
    end.

recover_session_state(Ctx, Cached, #{<<"session_state">> := <<"confirmed">>} = Row) ->
    %% Match the established confirm fields and ordinary recovery flags. A GC'd
    %% asset retains its original ID and reports actual life, without a capability.
    %% 复用确认结果及普通恢复字段；已回收 metadata 保留原 ID，并返回真实生命周期。
    Id = maps:get(<<"confirmed_attachment_id">>, Row, null),
    Life = maps:get(<<"asset_lifecycle_state">>, Row, null),
    {Kind, SubjId} = subject(Ctx),
    ScopeRef = enterprise_asset_repo:scope_ref(
        Kind, maps:get(organization_id, Ctx), SubjId
    ),
    case
        is_integer(Id) andalso Id =:= maps:get(<<"asset_id">>, Row, null) andalso
            maps:get(<<"asset_scope">>, Row, null) =:= <<"enterprise">> andalso
            maps:get(<<"asset_scope_ref">>, Row, null) =:= ScopeRef andalso
            lists:member(Life, [<<"live">>, <<"delete_intent">>, <<"deleted">>])
    of
        true ->
            {ok, #{
                <<"file_id">> => Id,
                <<"object_key">> => maps:get(<<"object_key">>, Cached),
                <<"size">> => maps:get(<<"asset_size">>, Row),
                <<"mime_type">> => maps:get(<<"asset_mime_type">>, Row),
                <<"client_upload_id">> => maps:get(<<"client_upload_id">>, Row),
                <<"session_state">> => <<"confirmed">>,
                <<"lifecycle_state">> => Life,
                <<"session_deadline">> => maps:get(<<"deadline">>, Row),
                <<"upload_expires_at">> => maps:get(<<"expires_at">>, Row),
                <<"can_resume">> => false,
                <<"retry_action">> => <<"none">>
            }};
        false ->
            {error, {<<"security_gate_closed">>, confirmation_unavailable}}
    end;
recover_session_state(_Ctx, Cached, #{<<"session_state">> := <<"registered">>} = Row) ->
    Expiry = maps:get(<<"expires_at">>, Row, null),
    Deadline = maps:get(<<"deadline">>, Row, null),
    Now = erlang:system_time(second),
    case maps:get(<<"deletion_pending">>, Row, true) of
        true ->
            {error, {<<"resource_conflict">>, session_not_renewable}};
        false when is_integer(Expiry), is_integer(Deadline), Expiry > Now, Deadline > Now ->
            recover_registered(Cached, Row, Expiry, Deadline);
        false when is_integer(Expiry), is_integer(Deadline) ->
            {error, {<<"gone">>, session_expired}};
        _ ->
            {error, {<<"security_gate_closed">>, recovery_unavailable}}
    end;
recover_session_state(_Ctx, _Cached, #{<<"session_state">> := State}) when
    State =:= <<"rejected">>; State =:= <<"delete_intent">>; State =:= <<"deleted">>
->
    {error, {<<"resource_conflict">>, session_not_renewable}};
recover_session_state(_Ctx, _Cached, #{<<"session_state">> := <<"expired">>}) ->
    {error, {<<"gone">>, session_expired}};
recover_session_state(_Ctx, _Cached, _Row) ->
    {error, {<<"security_gate_closed">>, recovery_unavailable}}.

recover_registered(Cached, Row, Expiry, Deadline) ->
    Key = maps:get(<<"object_key">>, Row),
    case attachment_storage:frozen_location(Key, Row) of
        {ok, Snapshot} when is_map(Snapshot) ->
            %% storage_snapshot：同一锁域内已验证的冻结位置快照（含凭据），
            %% 仅供 handler 在本事务内签发 s3_put 直传 descriptor 使用，
            %% 绝不进入 JSON 响应（响应前由 handler 剥离）。
            Stable = #{
                <<"object_key">> => Key,
                <<"bucket">> => maps:get(<<"bucket">>, Row),
                <<"mime_type">> => declared_mime(Row),
                <<"session_state">> => <<"registered">>,
                <<"client_upload_id">> => maps:get(<<"client_upload_id">>, Row),
                <<"session_deadline">> => Deadline,
                <<"expires_at">> => Expiry,
                <<"storage_snapshot">> => Snapshot
            },
            case maps:get(<<"renew">>, Cached, false) of
                true -> {ok, Stable#{<<"renew">> => true, <<"deadline">> => Deadline}};
                false -> {ok, Stable}
            end;
        {ok, legacy_unknown} ->
            {error, {<<"resource_conflict">>, recovery_unverified}};
        {error, _} ->
            {error, {<<"security_gate_closed">>, recovery_unavailable}}
    end.

id_or_key(Input) ->
    case maps:get(client_upload_id, Input, undefined) of
        undefined -> maps:get(object_key, Input, undefined);
        <<>> -> maps:get(object_key, Input, undefined);
        Cid -> Cid
    end.

valid_client_upload_id(Cid) when is_binary(Cid) ->
    byte_size(Cid) =:= 36 andalso binary:replace(Cid, <<"-">>, <<>>) =/= Cid;
valid_client_upload_id(_) ->
    false.

%% 登记快照里的 subject（R05b：kind + principal 均按 binary 口径比较，
%% 不 parse integer）——授权复核基准。kind 精确隔离 application 与
%% integration_system 槽位；旧行（legacy add 无快照）不泄露，按不匹配处理。
v5_subject_matches(Row, {Kind, SubjId}) ->
    case maps:get(<<"upload_registration">>, Row, undefined) of
        #{<<"subject">> := #{<<"kind">> := K, <<"principal">> := P}} when
            is_binary(K), is_binary(P)
        ->
            K =:= subject_kind_bin(Kind) andalso P =:= integer_to_binary(SubjId);
        _ ->
            false
    end.

declared_mime(Row) ->
    case maps:get(<<"upload_registration">>, Row, undefined) of
        #{<<"declaration">> := #{<<"mime">> := M}} when is_binary(M), byte_size(M) > 0 -> M;
        _ -> <<"application/octet-stream">>
    end.

unix_of(undefined) ->
    0;
unix_of(Bin) when is_binary(Bin) ->
    case
        try
            calendar:rfc3339_to_system_time(binary_to_list(Bin), [{unit, second}])
        catch
            _:_ -> 0
        end
    of
        N when is_integer(N) -> N;
        _ -> 0
    end.

%% 稳定登记结果（无能力）：handler COMMIT 后据此签发。
stable_registration(ObjectKey, Bucket, MimeType, Registration) ->
    #{
        <<"object_key">> => ObjectKey,
        <<"bucket">> => Bucket,
        <<"mime_type">> => MimeType,
        <<"session_state">> => maps:get(session_state, Registration),
        <<"client_upload_id">> => maps:get(client_upload_id, Registration),
        <<"session_deadline">> => maps:get(deadline, Registration),
        <<"expires_at">> => maps:get(expires_at, Registration)
    }.

status_view(Row) ->
    #{<<"session_state">> := State} = Row,
    Deadline = unix_of(maps:get(<<"session_deadline">>, Row)),
    #{
        <<"client_upload_id">> => maps:get(<<"client_upload_id">>, Row, undefined),
        <<"object_key">> => maps:get(<<"object_key">>, Row),
        <<"session_state">> => State,
        <<"session_deadline">> => Deadline,
        <<"upload_expires_at">> => unix_of(maps:get(<<"upload_expires_at">>, Row)),
        <<"can_resume">> => State =:= <<"registered">>,
        <<"retry_action">> =>
            case State of
                <<"registered">> -> <<"resume_same_id">>;
                _ -> <<"none">>
            end
    }.

%% @doc 签发（内容策略通过后）：object key 前缀 + pending 登记 + 返回 URL。
%%%===================================================================
%%% INT-08 confirm
%%%===================================================================

%% @doc HEAD/size/hash/scope 校验后确认。
%% Input（atom 键）：
%%   object_key    必填 binary（必须是本 org/app 域 eoa/ 前缀且已 presign 登记）
%%   file_hash256  可选 binary（64 位小写/大写 hex；SHA-256 完整性参考）
%% 返回 {ok, #{file_id, object_key, size, mime_type}}；
%% 失败 {error, {Code, Detail}}；拒绝只记录意图，字节交既有删除 Worker。
%%
%% 取舍说明：HEAD 核实在调用方事务内执行（网络 IO，上限 10s）——为换
%% attachment 行、pending 销账、file.confirmed 事件的原子性（一期一致性
%% 优先；attach_logic 个人链把 HEAD 放事务外是重试幂等语义，此处 confirm
%% 由幂等键保护重试，等价安全）。
-spec confirm_tx(any(), map(), map()) -> {ok, map()} | {error, {binary(), term()}}.
confirm_tx(Conn, Ctx, Input) when is_map(Input) ->
    OrgId = maps:get(organization_id, Ctx),
    {Kind, SubjId} = subject(Ctx),
    ObjectKey = maps:get(object_key, Input, undefined),
    Hash = maps:get(file_hash256, Input, undefined),
    case is_binary(ObjectKey) andalso ObjectKey =/= <<>> andalso valid_hash(Hash) of
        true ->
            %% 两级裁决（V3-14 同体不可见）：企业域格式坏 → invalid_request；
            %% 格式好但不属于本主体 → resource_not_found（不泄露
            %% key 是否存在/归属）。
            case enterprise_asset_repo:well_formed_key(ObjectKey) of
                false ->
                    {error, {<<"invalid_request">>, invalid_confirm_input}};
                true ->
                    case enterprise_asset_repo:owned_key(ObjectKey, Kind, OrgId, SubjId) of
                        true ->
                            confirm_owned(Conn, Ctx, ObjectKey, Hash);
                        false ->
                            {error, {<<"resource_not_found">>, key_not_visible}}
                    end
            end;
        false ->
            {error, {<<"invalid_request">>, invalid_confirm_input}}
    end;
confirm_tx(_Conn, _Ctx, _Input) ->
    {error, {<<"invalid_request">>, input_not_map}}.

confirm_owned(Conn, Ctx, ObjectKey, Hash) ->
    case enterprise_asset_repo:pending_find_tx(Conn, ObjectKey) of
        {ok, Pending} ->
            case pending_v5(Pending) of
                true ->
                    %% W2-02 V5 会话：字节级校验 + fn_v5_confirm_pending 原子确认
                    confirm_head_v5(Conn, Ctx, ObjectKey, Hash, Pending);
                false ->
                    confirm_head(Conn, Ctx, ObjectKey, Hash)
            end;
        {error, not_found} ->
            %% W2-02 兼容回读：pending 已销账但附件已转正 → 幂等回读同一
            %% file_id（响应丢失恢复，不新建会话）；从未登记 → 稳定
            %% not_presigned 重传指引，绝不静默删除对象。
            {Kind, SubjId} = subject(Ctx),
            case
                enterprise_asset_repo:find_confirmed_kind_tx(
                    Conn,
                    Kind,
                    maps:get(organization_id, Ctx),
                    SubjId,
                    ObjectKey
                )
            of
                {ok, Row} ->
                    {ok, #{
                        <<"file_id">> => maps:get(<<"id">>, Row),
                        <<"object_key">> => maps:get(<<"path">>, Row),
                        <<"size">> => maps:get(<<"size">>, Row),
                        <<"mime_type">> => maps:get(<<"mime_type">>, Row)
                    }};
                {error, not_found} ->
                    {error, {<<"invalid_request">>, not_presigned}}
            end;
        {error, Reason} ->
            {error, {<<"internal_error">>, Reason}}
    end.

%% V5 会话判别：client_upload_id 非空（fn_v5_register_pending 登记行）。
pending_v5(#{<<"client_upload_id">> := Cid}) when Cid =/= null -> true;
pending_v5(_) -> false.

%% V5 confirm：HEAD 仅作 MIME/策略预检，字节裁决以 GET 真实读流为准
%% （02 §4「HEAD 本身不充足」）；读字节前先取 O(1) 首 stat 基线随 StatCtx
%% 下传，confirm_v5_link_tx 锁行后复核同一对象 stat（防 stat-confirm 窗口
%% 覆写）；超限/类型/stat 漂移拒绝不删对象——pin 保留供同 receipt 重试，
%% 物理回收归 W4 GC。
confirm_head_v5(Conn, Ctx, ObjectKey, Hash, Pending) ->
    case attachment_storage:frozen_location(ObjectKey, Pending) of
        {ok, legacy_unknown} ->
            {error, {<<"conflict">>, historical_location_unverified}};
        {ok, #{driver := Driver, mime := RealType} = Snapshot} ->
            %% 首 stat 先于读字节建立基线：[S1, read] 覆写由哈希-pin 对照兜住，
            %% [read, 提交] 覆写由锁后 S2 不一致拒绝。S1 not_found 与读路径
            %% not_found 同形状（现有 object_not_found 语义不变）。
            case attachment_storage:head_snapshot(Snapshot) of
                {ok, FirstStat} ->
                    StatCtx = #{snapshot => Snapshot, first_stat => FirstStat},
                    BytesResult =
                        case Driver of
                            garage -> attachment_storage_garage:read_snapshot(Snapshot);
                            disk -> {error, disk_driver_retired}
                        end,
                    case BytesResult of
                        {ok, Bytes} ->
                            Sha256 = binary:encode_hex(crypto:hash(sha256, Bytes), lowercase),
                            ByteSize = byte_size(Bytes),
                            case
                                enterprise_asset_retention_logic:content_policy_tx(Conn, Ctx, #{})
                            of
                                {ok, Policy} ->
                                    MaxBytes =
                                        enterprise_asset_retention_logic:effective_max_bytes(
                                            Policy, ByteSize
                                        ),
                                    confirm_policy_v5(
                                        Conn,
                                        Ctx,
                                        ObjectKey,
                                        Hash,
                                        ByteSize,
                                        RealType,
                                        Policy,
                                        MaxBytes,
                                        Pending,
                                        Sha256,
                                        StatCtx
                                    );
                                {error, _} = Err ->
                                    Err
                            end;
                        {error, not_found} ->
                            {error, {<<"invalid_request">>, object_not_found}};
                        {error, Reason} ->
                            {error, {<<"internal_error">>, Reason}}
                    end;
                {error, not_found} ->
                    {error, {<<"invalid_request">>, object_not_found}};
                {error, Reason} ->
                    {error, {<<"internal_error">>, Reason}}
            end;
        {error, Reason} ->
            {error, {<<"conflict">>, Reason}}
    end.

confirm_policy_v5(
    Conn, Ctx, ObjectKey, Hash, RealSize, RealType, Policy, MaxBytes, Pending, Sha256, StatCtx
) ->
    MimeOk = enterprise_asset_retention_logic:mime_allowed(Policy, RealType),
    case RealSize > MaxBytes of
        true ->
            {error, {<<"invalid_request">>, file_too_large}};
        false ->
            case MimeOk of
                false ->
                    {error, {<<"invalid_request">>, invalid_file_type}};
                true ->
                    save_confirmed_v5(
                        Conn, Ctx, ObjectKey, Hash, RealSize, RealType, Pending, Sha256, StatCtx
                    )
            end
    end.

save_confirmed_v5(Conn, Ctx, ObjectKey, _Hash, RealSize, RealType, Pending, Sha256, StatCtx) ->
    OrgId = maps:get(organization_id, Ctx),
    {Kind, SubjId} = subject(Ctx),
    ScopeRef = enterprise_asset_repo:scope_ref(Kind, OrgId, SubjId),
    %% V5：file_hash256 以服务端字节校验值为准（客户端声明仅完整性参考）。
    %% origin 元数据按源槽位：application 行保留 origin_application_id（历史
    %% App 事实逐字）；integration_system 行 origin_kind=enterprise_integration_system、
    %% 不产 origin_application_id 键（不伪造 null App 归属，PRD §7.4）。
    InfoMap = maps:merge(
        #{
            scope_ref => ScopeRef,
            file_hash256 => Sha256,
            storage_driver => maps:get(<<"storage_driver">>, Pending),
            storage_namespace => maps:get(<<"storage_namespace">>, Pending),
            storage_container => maps:get(<<"storage_container">>, Pending),
            storage_locator_sha256 => maps:get(<<"storage_locator_sha256">>, Pending)
        },
        origin_info(Kind, SubjId)
    ),
    case enterprise_asset_repo:confirm_save_tx(Conn, ObjectKey, RealType, RealSize, InfoMap) of
        {ok, AttId, First} ->
            %% 持锁重查 pin（锁前读数不构成授权，02 §4）+ 锁后对象 stat 复核
            %% 后原子确认
            case confirm_v5_link_tx(Conn, ObjectKey, AttId, Sha256, RealSize, StatCtx) of
                ok ->
                    case First of
                        true ->
                            case
                                enterprise_asset_retention_logic:register_retention_tx(
                                    Conn, {AttId, OrgId, Kind, SubjId}
                                )
                            of
                                ok ->
                                    case audit_mutation(Conn, Ctx, <<"file.confirmed">>, AttId) of
                                        ok ->
                                            ok = confirm_side_effects(Conn, Ctx, AttId),
                                            {ok, #{
                                                <<"file_id">> => AttId,
                                                <<"object_key">> => ObjectKey,
                                                <<"size">> => RealSize,
                                                <<"mime_type">> => RealType
                                            }};
                                        {error, Reason} ->
                                            {error, {<<"internal_error">>, {audit, Reason}}}
                                    end;
                                {error, Reason} ->
                                    {error, Reason}
                            end;
                        false ->
                            %% 重放：同一 file_id，审计/留存/副作用均已首确认落一次
                            {ok, #{
                                <<"file_id">> => AttId,
                                <<"object_key">> => ObjectKey,
                                <<"size">> => RealSize,
                                <<"mime_type">> => RealType
                            }}
                    end;
                {error, Reason} ->
                    {error, Reason}
            end;
        {error, Reason} ->
            {error, {<<"internal_error">>, Reason}}
    end.

%% confirm 线性化（02 §4）：锁 pending 行重查 pin → 锁后对象 stat 复核 →
%% fn_v5_confirm_pending registered→confirmed（同 id 重放幂等）。失败按企业
%% 稳定码返回，with_idempotency 对 {error, {Code, _}} 统一回滚（插入行一并撤销）。
confirm_v5_link_tx(Conn, ObjectKey, AttId, Sha256, RealSize, StatCtx) ->
    case attach_pending_repo:lock_session_tx(Conn, ObjectKey) of
        {ok, not_found} ->
            {error, {<<"resource_not_found">>, session_vanished}};
        {ok, Session} ->
            case pin_of_session(Session) of
                #{<<"sha256">> := PinSha, <<"size_bytes">> := PinSize} ->
                    case PinSha =:= Sha256 andalso ec_cnv:to_integer(PinSize) =:= RealSize of
                        true -> confirm_v5_stat_and_link(Conn, ObjectKey, AttId, StatCtx);
                        false -> {error, {<<"invalid_request">>, content_hash_mismatch}}
                    end;
                _ ->
                    %% V3-14 S3-only 直传会话：OA 后端本人 PUT 对象存储，无受控
                    %% 网关 pin receipt。裁决依据=事务内真实读流（frozen 位置
                    %% 校验 + 首 stat 基线 + GET 全量读 + sha256，confirm_head_v5
                    %% 已完成）+ 锁后 stat 复核——对象存储真值裁决，严于网关
                    %% 自证 pin 对照；复核不过同样 content_hash_mismatch 拒绝。
                    confirm_v5_stat_and_link(Conn, ObjectKey, AttId, StatCtx)
            end;
        {error, Reason} ->
            {error, {<<"internal_error">>, Reason}}
    end.

%% 锁后二次 stat 复核（W2-02）：首 stat（读字节前 head）与此刻不一致即对象
%% 在 GET 与提交之间被覆写/删除——复用现有 content_hash_mismatch 拒绝形状
%% （with_idempotency 回滚），不留成功口。stat 不可得同样拒绝（fail-closed）；
%% 对象删后 tombstone 语义不变：入口 not_found 仍在 confirm_head_v5 返回。
confirm_v5_stat_and_link(Conn, ObjectKey, AttId, StatCtx) ->
    case storage_stat_unchanged(StatCtx) of
        true ->
            case attach_pending_repo:confirm_session_tx(Conn, ObjectKey, AttId) of
                {ok, AttId} ->
                    ok;
                {ok, _OtherId} ->
                    {error, {<<"resource_conflict">>, confirm_id_mismatch}};
                {error, confirm_conflict} ->
                    {error, {<<"resource_conflict">>, confirm_conflict}};
                {error, Reason} ->
                    {error, {<<"internal_error">>, Reason}}
            end;
        false ->
            {error, {<<"invalid_request">>, content_hash_mismatch}}
    end.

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

pin_of_session(#{<<"upload_content">> := Content}) when is_map(Content) -> Content;
pin_of_session(_) -> #{}.

confirm_head(Conn, Ctx, ObjectKey, Hash) ->
    Bucket = elib_oss:get_bucket(<<"enterprise">>),
    case elib_oss:head_object(Bucket, ObjectKey) of
        {error, not_found} ->
            {error, {<<"invalid_request">>, object_not_found}};
        {error, Reason} ->
            ?ERROR_LOG(["enterprise_asset confirm head failed: ", Bucket, ObjectKey, Reason]),
            {error, {<<"internal_error">>, Reason}};
        {ok, #{size := RealSize, content_type := RealType}} ->
            case enterprise_asset_retention_logic:content_policy_tx(Conn, Ctx, #{}) of
                {ok, Policy} ->
                    MaxBytes = enterprise_asset_retention_logic:effective_max_bytes(
                        Policy, RealSize
                    ),
                    confirm_policy(
                        Conn, Ctx, ObjectKey, Hash, RealSize, RealType, Policy, MaxBytes
                    );
                {error, _} = Err ->
                    Err
            end
    end.

%% @doc confirm 侧内容策略复核（**服务端真实值**）：超有效上限或类型不在策略内
%% 的对象拒绝（与广州期 too_large/invalid_type 同口径）。W4-01 入口收口：
%% 拒绝不再直接删字节——pending 登记（V5 或旧 presign 登记行）发 reject
%% 意图（迁移 184），字节由 Worker 删；无登记行的对象 ERROR 留痕隔离，
%% 绝不绕过队列直接删。
confirm_policy(Conn, Ctx, ObjectKey, Hash, RealSize, RealType, Policy, MaxBytes) ->
    MimeOk = enterprise_asset_retention_logic:mime_allowed(Policy, RealType),
    case RealSize > MaxBytes of
        true ->
            reject_object(Conn, ObjectKey, <<"enterprise confirm reject file_too_large">>),
            {error, {<<"invalid_request">>, file_too_large}};
        false ->
            case MimeOk of
                false ->
                    reject_object(
                        Conn, ObjectKey, <<"enterprise confirm reject invalid_file_type">>
                    ),
                    {error, {<<"invalid_request">>, invalid_file_type}};
                true ->
                    save_confirmed(Conn, Ctx, ObjectKey, Hash, RealSize, RealType)
            end
    end.

-spec reject_object(pid() | any(), binary(), binary()) -> ok.
reject_object(Conn, ObjectKey, Reason) ->
    case attach_pending_repo:intent_pending_delete_tx(Conn, ObjectKey, <<"reject">>, Reason) of
        ok ->
            ok;
        {error, not_found} ->
            ?ERROR_LOG([
                "enterprise_asset reject: no pending session anchor, bytes isolated "
                "(not deleted, queue-only reclamation): ",
                ObjectKey
            ]),
            ok;
        {error, _Reason2} ->
            %% intent 落败：对象保留，日志留痕；绝不回退到直接删字节
            ?ERROR_LOG([
                "enterprise_asset reject: pending delete_intent failed, bytes retained: ",
                ObjectKey,
                Reason
            ]),
            ok
    end.

save_confirmed(Conn, Ctx, ObjectKey, Hash, RealSize, RealType) ->
    OrgId = maps:get(organization_id, Ctx),
    {Kind, SubjId} = subject(Ctx),
    ScopeRef = enterprise_asset_repo:scope_ref(Kind, OrgId, SubjId),
    Info = maps:merge(
        #{scope_ref => ScopeRef},
        origin_info(Kind, SubjId)
    ),
    InfoMap =
        case Hash of
            undefined -> Info#{file_hash256 => <<>>};
            _ -> Info#{file_hash256 => Hash}
        end,
    case enterprise_asset_repo:confirm_save_tx(Conn, ObjectKey, RealType, RealSize, InfoMap) of
        {ok, AttId, First} ->
            ok = enterprise_asset_repo:pending_remove_tx(Conn, ObjectKey),
            %% FULL-02：留存/法务 hold 治理行与附件转正**同事务**登记
            %% （migration 00000140；附件与治理行要么都在、要么都不在）。
            %% W2-02：以下均只在首确认执行一次（重放同一 file_id，不重复
            %% 审计/登记/计量——first audit count=1）。
            case First of
                false ->
                    {ok, #{
                        <<"file_id">> => AttId,
                        <<"object_key">> => ObjectKey,
                        <<"size">> => RealSize,
                        <<"mime_type">> => RealType
                    }};
                true ->
                    case
                        enterprise_asset_retention_logic:register_retention_tx(
                            Conn, {AttId, OrgId, Kind, SubjId}
                        )
                    of
                        ok ->
                            %% INT-BE-03 冻结政策 INT-08=REQUIRED_AUDIT：转正审计与
                            %% 业务写同事务（审计失败 → error → 调用方整体回滚）。
                            case audit_mutation(Conn, Ctx, <<"file.confirmed">>, AttId) of
                                ok ->
                                    ok = confirm_side_effects(Conn, Ctx, AttId),
                                    {ok, #{
                                        <<"file_id">> => AttId,
                                        <<"object_key">> => ObjectKey,
                                        <<"size">> => RealSize,
                                        <<"mime_type">> => RealType
                                    }};
                                {error, Reason} ->
                                    {error, {<<"internal_error">>, {audit, Reason}}}
                            end;
                        {error, Reason} ->
                            {error, Reason}
                    end
            end;
        {error, Reason} ->
            {error, {<<"internal_error">>, Reason}}
    end.

%% @doc INT-BE-03 冻结政策 REQUIRED_AUDIT 审计接线（本模块私有）：调用
%% enterprise_audit_event_repo:append_tx/3 在调用方事务内落审计行；
%% actor_role 恒为 enterprise_application；detail 只放结构化摘要
%% （application/correlation/object_key），无 secret / 无正文。
-spec audit_mutation(any(), map(), binary(), term()) -> ok | {error, term()}.
audit_mutation(Conn, Ctx, Action, ResourceId) ->
    Detail = #{
        <<"correlation_id">> => maps:get(correlation_id, Ctx, null)
    },
    case
        enterprise_audit_event_repo:append_tx(Conn, maps:get(organization_id, Ctx), #{
            resource_type => <<"attachment">>,
            resource_id => ResourceId,
            action => Action,
            actor_user_id => maps:get(principal_user_id, Ctx, undefined),
            actor_role => enterprise_internal_auth:audit_actor_role(Ctx),
            detail => maps:merge(Detail, enterprise_internal_auth:audit_detail(Ctx))
        })
    of
        {ok, _AuditId} -> ok;
        {error, Reason} -> {error, Reason}
    end.

%% @doc confirm 的旁路副作用（聚合计量 + file.confirmed 事件）：与转正同事务。
%% 事件订阅判定/SSRF guard 在 emit 内；guard 拒绝只跳过事件不阻断 confirm。
-spec confirm_side_effects(any(), map(), pos_integer()) -> ok.
confirm_side_effects(Conn, Ctx, AttId) ->
    _ = enterprise_webhook_logic:emit_event_tx(
        Conn,
        Ctx,
        <<"file.confirmed">>,
        #{resource_type => <<"attachment">>, resource_id => AttId}
    ),
    case subject(Ctx) of
        {application, AppId} ->
            case
                enterprise_application_usage_repo:bump_tx(
                    Conn,
                    maps:get(organization_id, Ctx),
                    AppId,
                    <<"file.confirmed">>
                )
            of
                ok ->
                    ok;
                {error, Reason} ->
                    ?ERROR_LOG(["enterprise_asset confirm usage bump failed: ", Reason]),
                    ok
            end;
        {integration_system, _SysId} ->
            %% R05b：系统腿无应用计量（application_id 不充当默认身份/占位，
            %% PRD §7.4；系统腿无应用行可计量）——旁路计量跳过，事件链不受影响。
            ok
    end.

%%%===================================================================
%%% Internal
%%%===================================================================

valid_name(N) when is_binary(N), byte_size(N) > 0, byte_size(N) =< 256 ->
    filename:basename(N) =/= <<>>;
valid_name(_) ->
    false.

%% @doc 尺寸预检（FULL-02 起上限来自**内容策略**：min(全局, 应用配置)）。
valid_size_hint(undefined, _MaxBytes) ->
    true;
valid_size_hint(S, MaxBytes) when is_integer(S), S > 0 ->
    S =< MaxBytes;
valid_size_hint(_, _MaxBytes) ->
    false.

valid_hash(undefined) ->
    true;
valid_hash(H) when is_binary(H), byte_size(H) =:= 64 ->
    HexChars = "0123456789abcdefABCDEF",
    lists:all(fun(C) -> lists:member(C, HexChars) end, binary_to_list(H));
valid_hash(_) ->
    false.
