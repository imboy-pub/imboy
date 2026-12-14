-module(enterprise_internal_auth).

-export([
    authenticate_signed/5,
    authenticate_signed_tx/6,
    with_signed_authority_tx/7,
    with_unreserved_authority_tx/7,
    with_direct_wal_authority_tx/4,
    organization_target/1,
    direct_pg_authority/0,
    decide/4,
    take_retry_after_seconds/0,
    rate_key/3,
    audit_source/1,
    audit_actor_role/1,
    audit_detail/1
]).

-include("log.hrl").

%% rate_gate → middleware 的 429 Retry-After 通道（进程字典键）。
%% decide/4 的错误返回形态（{error, atom()}，A2 冻结测试按 atom 断言）保持
%% 不变，秒数经此键在同请求进程内传递，take 后即清（见 take_retry_after_seconds/0）。
-define(PD_RETRY_AFTER_SECONDS, {enterprise_internal_auth, retry_after_seconds}).

%%%===================================================================
%%% API
%%%===================================================================

authenticate_signed(Method, Path, Query, Body, Headers) ->
    case enterprise_internal_signature:parse(Headers, erlang:system_time(second)) of
        {ok, Signed} ->
            case
                elib_pg:with_tx(fun(Conn) ->
                    authenticate_signed_tx(Conn, Method, Path, Query, Body, Signed#{
                        headers => Headers
                    })
                end)
            of
                {rollback, _} -> {error, security_gate_closed};
                Result -> Result
            end;
        Error ->
            Error
    end.

%% Deterministic single-domain dispatch (ADR-01, BE03): the credential
%% prefix chosen by signature:parse routes to exactly one credential table.
%% The application branch below is byte-identical to the pre-BE03 chain; the
%% integration_system branch grows in parallel (no A-then-B fallthrough — an
%% unknown domain value fails closed).
authenticate_signed_tx(Conn, Method, Path, Query, Body, Signed) ->
    with_signed_authority_tx(
        Conn,
        Method,
        Path,
        Query,
        Body,
        Signed,
        fun(Ctx, _Secret, _CredentialExpiresAt) -> {ok, Ctx} end
    ).

%% Trusted transaction callback for preparing an encrypted, scoped grant.
%% The verifier never puts signing material into the HTTP authentication context.
%% CredentialExpiresAt is the verified PG row value, separate from the context.
-spec with_signed_authority_tx(
    pid(),
    binary(),
    binary(),
    binary(),
    binary(),
    map(),
    fun((map(), binary(), binary() | null) -> Result)
) -> Result | {error, term()}.
with_signed_authority_tx(Conn, Method, Path, Query, Body, Signed, Use) ->
    case signed_authority_tx(Conn, Method, Path, Query, Body, Signed) of
        {ok, Ctx, Secret, CredentialExpiresAt} ->
            case reserve_signed_nonce_tx(Conn, Ctx, Signed) of
                {ok, Ctx} -> Use(Ctx, Secret, CredentialExpiresAt);
                Error -> Error
            end;
        Error ->
            Error
    end.

%% PG verification for a cold credential grant on the WAL admission path.
%% The send nonce is left unconsumed: the same signed request still has to
%% pass the final Ra append, which is the only step that reserves it. As with
%% with_signed_authority_tx/7, signing material never enters the HTTP context.
-spec with_unreserved_authority_tx(
    pid(),
    binary(),
    binary(),
    binary(),
    binary(),
    map(),
    fun((map(), binary(), binary() | null) -> Result)
) -> Result | {error, term()}.
with_unreserved_authority_tx(Conn, Method, Path, Query, Body, Signed, Use) ->
    case signed_authority_tx(Conn, Method, Path, Query, Body, Signed) of
        {ok, Ctx, Secret, CredentialExpiresAt} -> Use(Ctx, Secret, CredentialExpiresAt);
        Error -> Error
    end.

%% Read the PG authority for cold WAL admission. Only the final Ra append
%% consumes the send nonce. Do not use this callback for a PG business write.
-spec with_direct_wal_authority_tx(pid(), map(), pos_integer(), fun((map()) -> Result)) ->
    Result | {error, term()}.
with_direct_wal_authority_tx(
    Conn,
    #{
        method := <<"POST">> = Method,
        path := Path,
        query := Query,
        body := Body,
        headers := Headers
    },
    Epoch,
    Use
) when
    is_integer(Epoch),
    Epoch > 0,
    is_function(Use, 1),
    (Path =:= <<"/api/internal/v1/messages/direct">> orelse
        (is_binary(Path) andalso byte_size(Path) >= 24 andalso
            binary_part(Path, 0, 24) =:= <<"/api/internal/v1/groups/">>) orelse
        (is_binary(Path) andalso byte_size(Path) >= 26 andalso
            binary_part(Path, 0, 26) =:= <<"/api/internal/v1/channels/">>))
->
    case enterprise_internal_signature:parse(Headers, erlang:system_time(second)) of
        {ok, Signed} ->
            case
                signed_authority_tx(Conn, Method, Path, Query, Body, Signed#{headers => Headers})
            of
                {ok, Ctx, _, _} ->
                    case enterprise_internal_signature_repo:authority_for_revocation_tx(Conn) of
                        {ok, {ra, Epoch}} -> Use(Ctx);
                        _ -> {error, security_gate_closed}
                    end;
                Error ->
                    Error
            end;
        _ ->
            {error, invalid_credential}
    end;
with_direct_wal_authority_tx(_, _, _, _) ->
    {error, invalid_credential}.

signed_authority_tx(Conn, Method, Path, Query, Body, Signed) ->
    case maps:get(credential_domain, Signed, application) of
        application ->
            authenticate_application_tx(Conn, Method, Path, Query, Body, Signed);
        integration_system ->
            authenticate_integration_system_tx(Conn, Method, Path, Query, Body, Signed);
        _UnknownDomain ->
            {error, invalid_credential}
    end.

%% App (ib_int_) domain — the historical chain, verbatim.
authenticate_application_tx(Conn, Method, Path, Query, Body, Signed) ->
    case enterprise_application_credential_repo:find_by_prefix_tx(Conn, maps:get(prefix, Signed)) of
        {ok, Row} ->
            case enterprise_application_credential_repo:signing_secret(Row) of
                {ok, Secret} ->
                    case
                        enterprise_internal_signature:verify(
                            Secret, Method, Path, Query, Body, Signed
                        )
                    of
                        true ->
                            case signed_status_tx(Conn, Row, Signed) of
                                {ok, Ctx} -> {ok, Ctx, Secret, maps:get(<<"expires_at">>, Row)};
                                Error -> Error
                            end;
                        false ->
                            {error, invalid_credential}
                    end;
                {error, _} ->
                    {error, invalid_credential}
            end;
        {error, not_found} ->
            {error, invalid_credential};
        {error, _} ->
            {error, security_gate_closed}
    end.

%% Integration system (ibs_) domain — parallel growth (ADR-01/ADR-10): same
%% HMAC algorithm, its own credential table (enterprise_integration_access_key,
%% AEAD signing_secret), its own status/expiry/system gates. The shared
%% canonical/signature verification makes cross-domain signature replay
%% impossible: the prefix is line 3 of the canonical string and each domain
%% looks its secret up in a physically separate table.
authenticate_integration_system_tx(Conn, Method, Path, Query, Body, Signed) ->
    case enterprise_integration_access_key_repo:find_by_prefix_tx(Conn, maps:get(prefix, Signed)) of
        {ok, Row} ->
            case enterprise_integration_access_key_repo:signing_secret(Row) of
                {ok, Secret} ->
                    case
                        enterprise_internal_signature:verify(
                            Secret, Method, Path, Query, Body, Signed
                        )
                    of
                        true ->
                            %% BE11-c2（E2E09）：Ctx 键名别名——ADR-01 真实
                            %% 认证 Ctx 用 source_id（source-scoped 命名），
                            %% BE11 system 族 logic 按 integration_system_id
                            %% 键读（列名同形）。纯追加别名键，零行为变更。
                            case signed_integration_status_tx(Conn, Row, Method, Path, Signed) of
                                {ok, Ctx} ->
                                    {ok,
                                        Ctx#{
                                            integration_system_id =>
                                                maps:get(source_id, Ctx, undefined)
                                        },
                                        Secret, maps:get(<<"expires_at">>, Row)};
                                Other ->
                                    Other
                            end;
                        false ->
                            %% E2E02 残留诊断：签名字节比对失败（secret 取自 AEAD
                            %% 解密、prefix 命中）——多为 canonical 输入差异
                            %% （组织头/幂等键行）或时间窗；不回显给客户端。
                            ?WARN_LOG([
                                enterprise_internal_auth_diag,
                                #{
                                    stage => ibs_verify_false,
                                    prefix => maps:get(prefix, Signed),
                                    method => Method,
                                    path => Path
                                }
                            ]),
                            {error, invalid_credential}
                    end;
                {error, SignErr} ->
                    %% AEAD 解密失败等——与 not_found 区分（E2E02 残留诊断）
                    ?WARN_LOG([
                        enterprise_internal_auth_diag,
                        #{stage => ibs_signing_secret_error, reason => SignErr}
                    ]),
                    {error, invalid_credential}
            end;
        {error, not_found} ->
            ?WARN_LOG([
                enterprise_internal_auth_diag,
                #{
                    stage => ibs_prefix_not_found,
                    prefix => maps:get(prefix, Signed)
                }
            ]),
            {error, invalid_credential};
        {error, _} ->
            {error, security_gate_closed}
    end.

signed_status_tx(Conn, Row, Signed) ->
    case check_credential_status(Conn, Row, fun check_application/2) of
        {ok, Ctx} ->
            Target = maps:get(<<"x-imboy-organization">>, maps:get(headers, Signed), undefined),
            enterprise_internal_access_repo:resolve_organization_tx(Conn, Ctx, Target);
        Error ->
            Error
    end.

%% ibs_ domain status chain (BE03): reuses the domain-neutral credential
%% status/expiry gates with check_integration_system as the system-level next
%% hop (surgery §A4). SD-01/REV-SD01 org semantics live here:
%%   * X-Imboy-Organization is REQUIRED in the ibs_ branch — missing/empty or
%%     malformed (over 255 bytes, control characters) is rejected right here,
%%     BEFORE binding resolution; canonical line 4 and its default-empty
%%     behaviour stay shared and untouched (requiredness is branch semantics).
%%   * No App-style missing-header fallback to "pick some binding": the
%%     access_repo LIMIT-2 directory-map fallback must never apply to the
%%     system domain (REV-SD01 i).
%%   * The header carries the source-side external_organization_id; binding
%%     resolution (scoped to the authenticated system) maps it to the internal
%%     organization_id, and downstream business logic only ever sees the
%%     resolved internal id in Ctx.
%%   * Routes may declare org_policy => none (org-less integration routes such
%%     as binding initiation, BE02): the header stays mandatory and is only
%%     shape-validated here; binding resolution is skipped and the Ctx carries
%%     no organization_id (route table remains the single source of truth).
signed_integration_status_tx(Conn, Row, Method, Path, Signed) ->
    case check_credential_status(Conn, Row, fun check_integration_system/2) of
        {ok, Ctx} ->
            case organization_target(Signed) of
                {ok, Target} ->
                    resolve_integration_organization(Conn, Ctx, Target, Method, Path);
                {error, _} = Error ->
                    Error
            end;
        Error ->
            Error
    end.

%% X-Imboy-Organization requiredness + shape gate (ibs_ branch only).
%% 1..255 bytes, no control characters (REV-SD01 iv), empty/missing rejected
%% as invalid_request. Judged before any binding lookup.
organization_target(Signed) ->
    Headers = maps:get(headers, Signed),
    case maps:get(<<"x-imboy-organization">>, Headers, undefined) of
        Target when is_binary(Target), Target =/= <<>>, byte_size(Target) =< 255 ->
            case control_free(Target) of
                true -> {ok, Target};
                false -> {error, invalid_request}
            end;
        _ ->
            log_reject(organization_required, invalid_request),
            {error, invalid_request}
    end.

%% The nonce authority the database selects for a direct internal message,
%% read in its own transaction. The API layer only needs the reduced answer:
%% PostgreSQL admits the message, or the gate stays closed. A Journal epoch is
%% consulted through the Journal, never through PostgreSQL.
-spec direct_pg_authority() -> pg | unavailable.
direct_pg_authority() ->
    case elib_pg:with_tx(fun enterprise_internal_signature_repo:authority_tx/1) of
        {ok, pg} -> pg;
        _ -> unavailable
    end.

control_free(<<>>) ->
    true;
control_free(<<C, Rest/binary>>) when C >= 16#20, C =/= 16#7F ->
    control_free(Rest);
control_free(_) ->
    false.

resolve_integration_organization(Conn, Ctx, Target, Method, Path) ->
    case integration_org_policy(Method, Path) of
        binding ->
            enterprise_internal_access_repo:resolve_integration_organization_tx(
                Conn, Ctx, Target
            );
        none ->
            %% Org-less integration route (e.g. binding initiation): the
            %% external org id is the payload of the call, not an existing
            %% attribution — Ctx carries no organization_id yet; the handler
            %% owns the header/body byte-equality check (REV-SD01 ii).
            {ok, Ctx};
        bootstrap ->
            %% BE17 Strategy-A first-sync admission (ADR-000-14 F-3): a usable
            %% binding resolves exactly like the binding policy; a genuinely
            %% unbound (system, external org id) is admitted with an org-less
            %% Ctx carrying the raw external id so the directory sync chain can
            %% run the single-tx bootstrap (org + binding + directory source).
            %% Existing-but-unusable bindings (pending/disabled/revoked/expired)
            %% keep the same boundary denial as before — never revived.
            case enterprise_internal_access_repo:resolve_or_unbound_tx(Conn, Ctx, Target) of
                {error, unbound} ->
                    {ok, Ctx#{external_organization_id => Target}};
                Error ->
                    Error
            end
    end.

%% Route-declared org resolution policy; default binding. The binding-policy
%% default keeps every future ibs_ route fail-closed unless it explicitly
%% opts out via the frozen route registry.
integration_org_policy(Method, Path) ->
    case enterprise_internal_routes:match(Method, Path) of
        {ok, Route} -> maps:get(org_policy, Route, binding);
        {error, not_found} -> binding
    end.

reserve_signed_nonce_tx(Conn, Ctx, Signed) ->
    case
        enterprise_internal_signature_repo:reserve_tx(
            Conn,
            maps:get(source_kind, Ctx, application),
            maps:get(credential_id, Ctx),
            maps:get(nonce, Signed),
            maps:get(seconds, Signed)
        )
    of
        ok ->
            %% Resolve and lock the credential's attribution before touching it,
            %% matching the application -> credential order used by
            %% rotation/revocation. Touch dispatches on the credential domain
            %% (BE03 A7); both tables carry their own last_used_at.
            _ = touch_last_used(Conn, Ctx),
            {ok, Ctx};
        Error ->
            Error
    end.

%% Nonce scope is the (credential_domain, credential_id, nonce) triple
%% (ADR-01 §1.3; migration 00000300). PREP-03 §A.7's "zero schema change"
%% option is factually void: the nonce table's credential_id carried an FK to
%% the App credential table (00000209), which hard-rejects ibs_ key ids
%% (23503 → security_gate_closed) long before any TSID collision question.
%% Recorded as the PREP-03 选型 correction; domain column + guard trigger is
%% the sanctioned ADR-01 form.
touch_last_used(Conn, #{source_kind := integration_system} = Ctx) ->
    enterprise_integration_access_key_repo:touch_last_used_tx(
        Conn, maps:get(credential_id, Ctx)
    );
touch_last_used(Conn, Ctx) ->
    enterprise_application_credential_repo:touch_last_used_tx(
        Conn, maps:get(credential_id, Ctx)
    ).

%% @doc 中间件编排决策（认证链之上的路由/限流/幂等键编排）。
%% AuthFun/0 返回认证链结果（{ok, Ctx} | {error, StableCode}）——运行时
%% 由 enterprise_internal_middleware 注入池化认证；测试可注入直连事务闭包。
%% 返回 {ok, Ctx}（含路由元数据）或 {error, Code}，Code 为本模块内部
%% 内部错误码使用 atom，由 HTTP 适配器统一转换。manifest 的 snake_case **二进制**码由 HTTP 适配器
%% enterprise_internal_middleware:normalize_code/1 归一（见该函数注释）。
-spec decide(binary(), binary(), map(), fun()) -> {ok, map()} | {error, atom()}.
decide(Method, Path, Headers, AuthFun) when is_map(Headers) ->
    case enterprise_internal_routes:match(Method, Path) of
        {error, not_found} ->
            {error, resource_not_found};
        {ok, Route} ->
            case enterprise_internal_signature:present(Headers) of
                true ->
                    case
                        {
                            maps:is_key(<<"authorization">>, Headers),
                            enterprise_internal_signature:parse(Headers, erlang:system_time(second))
                        }
                    of
                        {false, {ok, _}} -> chain(Route, Headers, AuthFun);
                        _ -> {error, invalid_credential}
                    end;
                false ->
                    {error, invalid_credential}
            end
    end.

%% @doc 取出本请求限流拒绝的 Retry-After 秒数（一次性：取后即清）。
%% rate_gate 在 {limited, _} 分支以进程字典暂存换算后的整秒；cowboy 中间件
%% 与认证链在同一请求进程内顺序执行，enterprise_internal_middleware 在回复
%% 429 前调用本函数取值生成 Retry-After 头。取后清除保证 worker 进程复用
%% 不会把上一请求的秒数泄漏给后续无关响应；未限流/已消费时返回 undefined。
-spec take_retry_after_seconds() -> pos_integer() | undefined.
take_retry_after_seconds() ->
    erlang:erase(?PD_RETRY_AFTER_SECONDS).

%%%===================================================================
%%% 认证链
%%%===================================================================

-spec chain(map(), map(), fun()) -> {ok, map()} | {error, atom()}.
chain(Route, Headers, AuthFun) ->
    case AuthFun() of
        {error, Code} ->
            {error, Code};
        {ok, Ctx} ->
            case route_domain_allows(Route, Ctx) of
                true ->
                    rate_gate(Route, Headers, Ctx);
                false ->
                    %% Cross-domain route access fails closed as "route does
                    %% not exist for this credential domain" (no oracle: the
                    %% same code an unmatched path returns). Routes without an
                    %% explicit domain field are application-domain (the 31
                    %% pre-BE03 INT routes are untouched).
                    log_reject(route_domain_mismatch, resource_not_found),
                    {error, resource_not_found}
            end
    end.

%% Route registry carries domain => integration_system on integration routes
%% (BE02+); every route without the field is application-domain. The Ctx
%% source_kind is a server-side authentication product — request-controlled
%% fields can never influence this gate.
route_domain_allows(Route, Ctx) ->
    SourceKind = maps:get(source_kind, Ctx, application),
    case maps:get(domain, Route, application) of
        application_and_integration ->
            SourceKind =:= application orelse SourceKind =:= integration_system;
        Domain ->
            Domain =:= SourceKind
    end.

-spec rate_gate(map(), map(), map()) -> {ok, map()} | {error, atom()}.
rate_gate(#{rate_bucket := Bucket} = Route, Headers, Ctx) ->
    case rate_key(Route, Bucket, Ctx) of
        {ok, Key} ->
            case enterprise_internal_rate:check(Bucket, Key) of
                {ok, _Remaining} ->
                    idempotency_gate(Route, Headers, Ctx);
                {limited, RetryAfterMs} ->
                    rate_limited(RetryAfterMs);
                {error, rate_not_configured} ->
                    %% INV-9：缺配置 fail-closed，绝不放行
                    log_reject(rate_config, security_gate_closed),
                    {error, security_gate_closed}
            end;
        {error, Code} ->
            log_reject(rate_key_missing, Code),
            {error, Code}
    end.

%% 429 Retry-After 头数据源（纯追加，不改变拒绝语义）：
%% throttle 返回毫秒，HTTP delta-seconds 需整秒——向上取整且
%% 至少 1s，避免窗口尾沿发出 Retry-After: 0。
rate_limited(RetryAfterMs) ->
    _ = erlang:put(?PD_RETRY_AFTER_SECONDS, ceil_seconds(RetryAfterMs)),
    {error, rate_limited}.

%% BE12（ADR-08）：限流桶键 =（来源身份, org）双维，派生自服务端认证产物
%% Ctx（请求头/body 的任何声明不经边界验证进不了键空间——负例 #25 根基）。
%% 桶生命周期：throttle ETS scope 每窗口 reset 全清计数（throttle_ets:reset，
%% per_minute 间隔），键至多活一个窗口——「窗口过期回收」形态，无界桶被
%% 结构性排除；enterprise_internal_rate 模块零改动（Key 本就是 term()）。
%%
%% 缺维 fail-closed（对齐 INV-9）：application 域缺 application_id/org、
%% integration 域 binding 路由缺 org（认证链 org 解析后恒有值，此为双保险）
%% ——一律 security_gate_closed，不再落缺省 0 号桶（GAP-04 结构性消灭）。
%% App 实例级路由在解析明确返回 null 时保持单维限流。目录端点会
%% 在业务事务中通过可信目录源解析组织，初次 App 建企时组织尚不存在。
%% 第三方系统仅在路由声明 org_policy=none 时使用单维限流。
-spec rate_key(map(), atom(), map()) -> {ok, term()} | {error, atom()}.
rate_key(Route, Bucket, Ctx) ->
    case maps:get(source_kind, Ctx, application) of
        application -> application_rate_key(Route, Bucket, Ctx);
        integration_system -> integration_rate_key(Route, Bucket, Ctx)
    end.

application_rate_key(Route, Bucket, Ctx) ->
    case {maps:get(application_id, Ctx, null), maps:find(organization_id, Ctx)} of
        {AppId, {ok, OrgId}} when is_integer(AppId), AppId > 0, is_integer(OrgId), OrgId > 0 ->
            {ok,
                {Bucket,
                    <<"application:", (tsid_bin(AppId))/binary, ":", (tsid_bin(OrgId))/binary>>}};
        {AppId, {ok, null}} when is_integer(AppId), AppId > 0 ->
            case maps:get(id, Route, undefined) of
                Id when
                    Id =:= <<"INT-01">>;
                    Id =:= <<"INT-14">>;
                    Id =:= <<"INT-23">>;
                    Id =:= <<"INT-44">>;
                    Id =:= <<"INT-43">>;
                    Id =:= <<"INT-45">>;
                    Id =:= <<"INT-46">>;
                    Id =:= <<"INT-47">>;
                    Id =:= <<"INT-48">>;
                    Id =:= <<"INT-49">>
                ->
                    {ok, {Bucket, <<"application:", (tsid_bin(AppId))/binary>>}};
                <<"INT-24">> ->
                    %% The workspace list requires a resolved organization.
                    {error, organization_boundary_violation};
                _ ->
                    {error, security_gate_closed}
            end;
        _ ->
            {error, security_gate_closed}
    end.

integration_rate_key(Route, Bucket, Ctx) ->
    SysId = maps:get(source_id, Ctx, null),
    OrgId = maps:get(organization_id, Ctx, null),
    if
        is_integer(SysId), SysId > 0, is_integer(OrgId), OrgId > 0 ->
            {ok,
                {Bucket,
                    <<"integration_system:", (tsid_bin(SysId))/binary, ":",
                        (tsid_bin(OrgId))/binary>>}};
        is_integer(SysId), SysId > 0, OrgId =:= null ->
            %% org-less integration 路由：org 维语义性缺席（非认证缺失）。
            %% bootstrap 政策（BE17 首同步）在绑定缺失时同样单维限流。
            case maps:get(org_policy, Route, binding) of
                Policy when Policy =:= none; Policy =:= bootstrap ->
                    {ok, {Bucket, <<"integration_system:", (tsid_bin(SysId))/binary>>}};
                _ ->
                    {error, security_gate_closed}
            end;
        true ->
            {error, security_gate_closed}
    end.

tsid_bin(Id) when is_integer(Id) ->
    integer_to_binary(Id).

%% INV-7 + §11：mutation 必带 Idempotency-Key（INT-14 single_use_code 豁免）。
%% Key 形态：1..128 个可打印 ASCII——空/过长/控制字符 400 invalid_request
%% （enterprise_internal_idempotency:valid_key/1）。
-spec idempotency_gate(map(), map(), map()) -> {ok, map()} | {error, atom()}.
idempotency_gate(#{idempotency := required} = Route, Headers, Ctx) ->
    case maps:get(<<"idempotency-key">>, Headers, undefined) of
        Key when is_binary(Key) ->
            case enterprise_internal_idempotency:valid_key(Key) of
                true ->
                    {ok, finalize_ctx(Route, Ctx)};
                false ->
                    log_reject(idempotency_key_invalid, invalid_request),
                    {error, invalid_request}
            end;
        _ ->
            log_reject(idempotency_key_missing, invalid_request),
            {error, invalid_request}
    end;
idempotency_gate(Route, _Headers, Ctx) ->
    {ok, finalize_ctx(Route, Ctx)}.

-spec finalize_ctx(map(), map()) -> map().
finalize_ctx(Route, Ctx) ->
    Ctx#{
        route_id => maps:get(id, Route),
        rate_bucket => maps:get(rate_bucket, Route),
        idempotency => maps:get(idempotency, Route)
    }.

%%%===================================================================
%%% 认证链各步
%%%===================================================================

%% Credential status/expiry gates are domain-neutral (BE03 surgery §A4): the
%% next hop after expiry is the domain-specific system gate, threaded as a
%% continuation so the App branch keeps its exact historical behaviour.
-spec check_credential_status(any(), map(), fun((any(), map()) -> {ok, map()} | {error, atom()})) ->
    {ok, map()} | {error, atom()}.
check_credential_status(Conn, Row, NextHop) ->
    case maps:get(<<"status">>, Row) of
        <<"active">> ->
            check_credential_expiry(Conn, Row, NextHop);
        _Revoked ->
            %% revoked 与未知状态一律 invalid_credential（无 oracle）
            log_reject(credential_revoked, invalid_credential),
            {error, invalid_credential}
    end.

-spec check_credential_expiry(any(), map(), fun((any(), map()) -> {ok, map()} | {error, atom()})) ->
    {ok, map()} | {error, atom()}.
check_credential_expiry(Conn, Row, NextHop) ->
    case maps:get(<<"expires_at">>, Row) of
        ExpiresAt when is_binary(ExpiresAt), ExpiresAt =/= <<>> ->
            Expired =
                try
                    elib_dt:compare_rfc3339(ExpiresAt, elib_dt:now(), lt) =:= true
                catch
                    _:_ ->
                        %% 无法解析的过期时间：fail-closed 视同过期
                        true
                end,
            case Expired of
                true ->
                    log_reject(credential_expired, credential_expired),
                    {error, credential_expired};
                false ->
                    NextHop(Conn, Row)
            end;
        _NoExpiry ->
            NextHop(Conn, Row)
    end.

-spec check_application(any(), map()) -> {ok, map()} | {error, atom()}.
check_application(Conn, Row) ->
    AppId = maps:get(<<"application_id">>, Row),
    case enterprise_application_repo:find_by_id_tx(Conn, AppId) of
        {ok, #{<<"status">> := <<"active">>} = App} ->
            finalize_auth(Conn, Row, App);
        {ok, _DisabledApp} ->
            log_reject(application_disabled, application_disabled),
            {error, application_disabled};
        {error, not_found} ->
            %% AppId FK 保证存在；缺失即异常态：fail-closed，不给 oracle
            log_reject(application_missing, invalid_credential),
            {error, invalid_credential};
        {error, Reason} ->
            ?ERROR_LOG([
                enterprise_internal_auth_db_error, #{stage => application_lookup, reason => Reason}
            ]),
            {error, invalid_credential}
    end.

-spec finalize_auth(any(), map(), map()) -> {ok, map()} | {error, atom()}.
finalize_auth(_Conn, Row, App) ->
    CredId = maps:get(<<"id">>, Row),
    OrgId = maps:get(<<"organization_id">>, App),
    AppId = maps:get(<<"application_id">>, Row),
    %% BE03: the seven historical App keys stay verbatim (ADR-10 App-path
    %% zero-change contract); source_kind/source_id are appended additions
    %% (source_id == application_id), consumed by the BE12 source-scoped
    %% rate/idempotency/audit layers. Old consumers that never read them are
    %% unaffected.
    {ok, #{
        authentication => hmac,
        organization_id => OrgId,
        application_organization_id => OrgId,
        application_id => AppId,
        credential_id => CredId,
        application_key => maps:get(<<"application_key">>, App, undefined),
        principal_user_id => maps:get(<<"principal_user_id">>, App, null),
        source_kind => application,
        source_id => AppId
    }}.

%% ibs_ domain system gate (surgery §A5): the hosting integration system must
%% be active; anything else fails closed without an oracle (unknown system
%% indistinguishable from DB failure — both invalid_credential).
-spec check_integration_system(any(), map()) -> {ok, map()} | {error, atom()}.
check_integration_system(Conn, Row) ->
    SystemId = maps:get(<<"integration_system_id">>, Row),
    case enterprise_integration_system_repo:find_by_id_tx(Conn, SystemId) of
        {ok, #{<<"status">> := <<"active">>} = _Sys} ->
            finalize_integration_auth(Row);
        {ok, _DisabledSystem} ->
            log_reject(integration_system_disabled, integration_system_disabled),
            {error, integration_system_disabled};
        {error, not_found} ->
            %% FK guarantees existence; missing is an invariant breach:
            %% fail-closed, no oracle (mirrors check_application discipline)
            log_reject(integration_system_missing, invalid_credential),
            {error, invalid_credential};
        {error, Reason} ->
            ?ERROR_LOG([
                enterprise_internal_auth_db_error,
                #{stage => integration_system_lookup, reason => Reason}
            ]),
            {error, invalid_credential}
    end.

%% ibs_ domain finalize (surgery §A6): parallel Ctx, no application_id and no
%% application_organization_id key (no forged 0/null App semantics, PRD §7.4).
%% organization_id is absent here on purpose — it is bound exclusively by the
%% binding-scoped resolution (SD-01) downstream; org-less routes (org_policy
%% => none) legitimately carry no organization_id at all.
-spec finalize_integration_auth(map()) -> {ok, map()} | {error, atom()}.
finalize_integration_auth(Row) ->
    CredId = maps:get(<<"id">>, Row),
    SystemId = maps:get(<<"integration_system_id">>, Row),
    {ok, #{
        authentication => hmac,
        source_kind => integration_system,
        source_id => SystemId,
        credential_id => CredId,
        principal_user_id => null
    }}.

-spec log_reject(atom(), atom()) -> ok.
log_reject(Stage, Code) ->
    ?WARN_LOG([
        enterprise_internal_auth_rejected,
        #{stage => Stage, code => Code}
    ]).

%% 毫秒 → HTTP delta-seconds：向上取整，下限 1（Retry-After: 0 无意义，
%% 且窗口尾沿 0ms 会误导客户端立即重试再撞限流）。
-spec ceil_seconds(non_neg_integer()) -> pos_integer().
ceil_seconds(Ms) when is_integer(Ms), Ms >= 0 ->
    max(1, (Ms + 999) div 1000).

%%%===================================================================
%%% 审计来源归因（BE12 §D：单一 helper，防 N 份拷贝）
%%%===================================================================

%% @doc 审计来源身份（ADR-08/PRD §6.5「审计可回答哪个系统」）。
%% App 行：actor_role 保持 'enterprise_application'、origin_application_id
%% 逐字保留（历史 App 审计事实不得改写，PRD §7.4）；integration 行：新值
%% 'enterprise_integration_system'，不产 origin_application_id 键（不伪造
%% null App 归属）。两侧恒写 source_kind/source_id 双键。
-spec audit_source(map()) ->
    #{
        source_kind := application | integration_system,
        source_id := integer() | null,
        actor_role := binary(),
        origin_application_id => integer() | null
    }.
audit_source(Ctx) when is_map(Ctx) ->
    case maps:get(source_kind, Ctx, application) of
        application ->
            AppId = maps:get(application_id, Ctx, null),
            #{
                source_kind => application,
                source_id => AppId,
                actor_role => <<"enterprise_application">>,
                origin_application_id => AppId
            };
        integration_system ->
            #{
                source_kind => integration_system,
                source_id => maps:get(source_id, Ctx, null),
                actor_role => <<"enterprise_integration_system">>
            }
    end.

%% @doc 审计 actor_role（七字段口径之一，BE12 §D.2 扩展值域）。
-spec audit_actor_role(map()) -> binary().
audit_actor_role(Ctx) ->
    maps:get(actor_role, audit_source(Ctx)).

%% @doc 审计 detail 来源片断（binary 键，调用方 merge 进 Event detail）。
%% App 行含 origin_application_id（逐字保留）+ source 双键（jsonb 追加，
%% 零迁移）；integration 行仅 source 双键。
-spec audit_detail(map()) -> map().
audit_detail(Ctx) ->
    Src = audit_source(Ctx),
    Base = #{
        <<"source_kind">> => atom_to_binary(maps:get(source_kind, Src), utf8),
        <<"source_id">> => maps:get(source_id, Src)
    },
    case maps:find(origin_application_id, Src) of
        {ok, AppId} -> Base#{<<"origin_application_id">> => AppId};
        error -> Base
    end.
