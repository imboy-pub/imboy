-module(attach_direct_avatar_logic).
%% Avatar publication from a direct-upload session. These entry points retain
%% the application's subject checks before any public alias/storage work.
-export([publish_avatar/3, avatar_preview/2, require_application_session/1]).

%% @doc avatar 业务发布：仅 application 主体的 CONFIRMED 会话可发布。
%% 校验私有 winner 后复制到独立公开桶。只有复制回执与别名一并提交后才返回公开地址。
%% 主体断言（review P1 修复）：Admin 面入口只允许 application 会话——
%% Human 用户会话绝不能经 publish 公开（权限边界：Admin ≠ 读任意用户附件）。
-spec publish_avatar(binary(), binary(), binary()) ->
    {ok, map()} | {error, term()}.
publish_avatar(ObjectKey, AgentRef, _SecretPlaceholder) ->
    case attach_pending_repo:read_direct_session(ObjectKey) of
        {ok, Row = #{<<"direct_state">> := <<"CONFIRMED">>}} ->
            case avatar_subject(Row, ObjectKey) of
                {ok, Principal} ->
                    case avatar_agent_matches(Principal, AgentRef) of
                        true -> publish_avatar_(Row, ObjectKey, AgentRef);
                        false -> {error, not_application_session}
                    end;
                error ->
                    {error, not_application_session}
            end;
        {ok, #{<<"direct_state">> := _}} ->
            {error, not_confirmed};
        {error, R} ->
            {error, R}
    end.

%% V3（B05）：avatar 发布解边缘依赖——不再 gate 在边缘就绪探针；
%% 已发布头像 = 公开 URL 直读（elib_oss:public_url_for_key，公开桶 Website
%% 基址）；alias 状态机保留作簿记。未发布态（pending）按合同给 60s 直签
%% 预览（alias/state 每次重验，attachment_client_presign）。
publish_avatar_(_SessionRow, ObjectKey, AgentRef) ->
    case attachment_avatar_alias_repo:reserve(ObjectKey) of
        {ok, _, #{<<"state">> := <<"legacy_complete">>}} ->
            avatar_result(ObjectKey, AgentRef);
        {ok, _, #{<<"state">> := <<"published">>}} ->
            avatar_result(ObjectKey, AgentRef);
        {ok, Row, #{<<"state">> := <<"unpublished">>}} ->
            publish_avatar_alias(Row, ObjectKey, AgentRef);
        {ok, Row, #{<<"state">> := <<"pending">>}} ->
            %% V3：pending 不再硬失败——未发布预览 60s 直签（fail-closed）。
            avatar_preview_result(Row, ObjectKey, AgentRef);
        {ok, _, #{<<"state">> := <<"revoked">>}} ->
            {error, avatar_alias_revoked};
        {error, _} = Error ->
            Error
    end.

publish_avatar_alias(Row, Key, AgentRef) ->
    Public = maps:get(public_bucket, application:get_env(imboy, garage, #{}), undefined),
    case attachment_storage:frozen_location(Key, Row) of
        {ok, #{namespace := Ns, container := Source, key := Physical} = Location} ->
            case scan_avatar(Row, Key, Physical) of
                ok when is_binary(Public), byte_size(Public) > 0, Public =/= Source ->
                    dispatch_copy(Row, Key, AgentRef, Ns, Location, Public);
                ok ->
                    {error, avatar_bucket_not_private};
                Error ->
                    Error
            end;
        _ ->
            {error, location_unverified}
    end.

dispatch_copy(Row, Key, AgentRef, Ns, #{container := Source, key := Physical}, Public) ->
    case attachment_avatar_alias_repo:begin_copy(Key, Row, Public) of
        {ok, already_complete} ->
            avatar_result(Key, AgentRef);
        {ok, Token} ->
            case attachment_storage_garage:copy_cross(Ns, Source, Physical, Public, Key) of
                {ok, _} ->
                    case attachment_avatar_alias_repo:complete_copy(Key, Row, Token) of
                        {ok, _} -> avatar_result(Key, AgentRef);
                        Error -> Error
                    end;
                {error, _} = Failure ->
                    Id = maps:get(<<"id">>, Row),
                    {error, Reason} = attachment_avatar_publication_repo:finish_copy(
                        Id, Token, Failure
                    ),
                    {error, {publish_failed, Reason}}
            end;
        Error ->
            Error
    end.

avatar_result(ObjectKey, AgentRef) ->
    {ok, #{
        public_url => elib_oss:public_url_for_key(ObjectKey),
        public_key => ObjectKey,
        agent_ref => AgentRef
    }}.

%% @doc V3（B05 / B2+B3 对接）：未发布预览端点语义（Admin avatar_direct
%% op=preview）——alias/actor **每次 mint 重验**（reserve 幂等续预览窗；
%% winner 未确认/主体不符即拒）；published/legacy_complete → 公开 URL 直读；
%% 未发布 → 60s 直签信封（{url, expires_at, method}）。
-spec avatar_preview(binary(), binary()) -> {ok, map()} | {error, term()}.
avatar_preview(ObjectKey, AgentRef) ->
    %% Preview follows the same confirmed application-principal binding as publish.
    case attach_pending_repo:read_direct_session(ObjectKey) of
        {ok, Row = #{<<"direct_state">> := <<"CONFIRMED">>}} ->
            case avatar_subject(Row, ObjectKey) of
                {ok, Principal} ->
                    case avatar_agent_matches(Principal, AgentRef) of
                        true -> avatar_preview_(ObjectKey, AgentRef);
                        false -> {error, not_application_session}
                    end;
                error ->
                    {error, not_application_session}
            end;
        {ok, #{<<"direct_state">> := _}} ->
            {error, not_confirmed};
        {error, R} ->
            {error, R}
    end.

avatar_preview_(ObjectKey, AgentRef) ->
    case attachment_avatar_alias_repo:reserve(ObjectKey) of
        {ok, _, #{<<"state">> := <<"legacy_complete">>}} ->
            avatar_result(ObjectKey, AgentRef);
        {ok, _, #{<<"state">> := <<"published">>}} ->
            avatar_result(ObjectKey, AgentRef);
        {ok, Row, #{<<"state">> := State}} when
            State =:= <<"unpublished">>; State =:= <<"pending">>
        ->
            avatar_preview_result(Row, ObjectKey, AgentRef);
        {ok, _, #{<<"state">> := <<"revoked">>}} ->
            {error, avatar_alias_revoked};
        {error, _} = Error ->
            Error
    end.

%% V3：未发布预览 = 60s 直签（alias/state 每次重验，fail-closed 非 garage）。
avatar_preview_result(Row, ObjectKey, AgentRef) ->
    case attachment_storage:frozen_location(ObjectKey, Row) of
        {ok, #{driver := garage} = Location} ->
            case attachment_client_presign:mint_frozen(Location, 60) of
                {ok, #{<<"url">> := Url, <<"expires_at">> := ExpiresAt}} ->
                    {ok, #{
                        public_url => Url,
                        expires_at => ExpiresAt,
                        preview => true,
                        public_key => ObjectKey,
                        agent_ref => AgentRef
                    }};
                {error, _} ->
                    {error, avatar_alias_pending_requires_reconciliation}
            end;
        _ ->
            {error, location_unverified}
    end.

scan_avatar(Row, ObjectKey, PhysicalKey) ->
    case
        {
            maps:get(<<"lifecycle_state">>, Row, undefined),
            maps:get(<<"mime_type">>, Row, undefined),
            maps:get(<<"file_hash256">>, Row, undefined),
            maps:get(<<"size">>, Row, undefined),
            attachment_storage:frozen_location(ObjectKey, Row)
        }
    of
        {<<"live">>, Mime, Sha, Size, {ok, #{garage_config := Cfg, container := Bucket}}} when
            (Mime =:= <<"image/png">> orelse Mime =:= <<"image/jpeg">> orelse
                Mime =:= <<"image/gif">> orelse Mime =:= <<"image/webp">>),
            is_binary(Sha),
            byte_size(Sha) =:= 64,
            is_integer(Size),
            Size > 0
        ->
            Fence = maps:get(avatar_winner_fence, Row, undefined),
            Nonce = crypto:strong_rand_bytes(32),
            AttemptKey = binary:encode_hex(
                crypto:hash(sha256, term_to_binary({ObjectKey, Fence, Nonce}))
            ),
            Task = #{
                endpoint => maps:get(endpoint, Cfg),
                ak => maps:get(access_key, Cfg),
                sk => maps:get(secret_key, Cfg),
                bucket => Bucket,
                region => maps:get(region, Cfg, <<"garage">>),
                object_key => PhysicalKey,
                attempt_key => AttemptKey,
                mime => Mime,
                secret => crypto:strong_rand_bytes(32)
            },
            case attachment_worker_port:scan_external(Task) of
                {ok, #{verified := true, sha256 := Sha, size := Size}} -> ok;
                {ok, _} -> {error, avatar_proof_mismatch};
                {error, Reason} -> {error, {avatar_scan_failed, Reason}}
            end;
        _ ->
            {error, avatar_not_validatable}
    end.

%% @doc Admin 身份域（avatar_direct）会话主体断言：仅 application 主体会话
%% 可经 Admin 面操作。declare/grant/finalize 等通用函数按 key 寻址不校验
%% 主体——Admin 入口必须先过本断言，防止对 Human 用户会话越权推进/发布。
-spec require_application_session(binary()) ->
    ok | {error, not_application_session | not_found | term()}.
require_application_session(ObjectKey) ->
    case attach_pending_repo:read_direct_session(ObjectKey) of
        {ok, Row} ->
            case avatar_subject(Row, ObjectKey) of
                {ok, _} -> ok;
                error -> {error, not_application_session}
            end;
        {error, R} ->
            {error, R}
    end.

avatar_subject(Row, ObjectKey) ->
    case maps:get(<<"upload_registration">>, Row, #{}) of
        #{
            <<"subject">> := #{
                <<"kind">> := <<"application">>,
                <<"org_id">> := <<"0">>,
                <<"principal">> := Principal
            }
        } when is_binary(Principal), Principal =/= <<>> ->
            Prefix = <<"app", Principal/binary, "/avatar/">>,
            case ObjectKey of
                <<Prefix:(byte_size(Prefix))/binary, _/binary>> -> {ok, Principal};
                _ -> error
            end;
        _ ->
            error
    end.

avatar_agent_matches(Principal, Principal) ->
    true;
avatar_agent_matches(Principal, <<>>) ->
    re:run(
        Principal,
        <<"^[0-9a-f]{8}-[0-9a-f]{4}-4[0-9a-f]{3}-[89ab][0-9a-f]{3}-[0-9a-f]{12}$">>,
        [caseless, {capture, none}]
    ) =:= match;
avatar_agent_matches(_, _) ->
    false.
