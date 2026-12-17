-module(enterprise_internal_access_repo).
-moduledoc "HMAC authenticated OA integration with live business attribution checks.".
%% Historical Application-domain concern remains for Application business
%% entities and legacy admission tests; the internal HTTP surface itself only
%% authenticates ibs_ system Root credentials.
-define(APP_ORGANIZATION_SQL, <<
    "SELECT o.id FROM organization o,enterprise_application a,"
    "enterprise_application_credential c WHERE o.id=$1 AND a.id=$2 AND c.id=$3 "
    "AND c.application_id=a.id AND o.status='active' AND a.status='active' "
    "AND c.status='active' AND (c.expires_at IS NULL OR c.expires_at>clock_timestamp()) "
    "AND (a.organization_id=o.id OR EXISTS(SELECT 1 FROM enterprise_directory_organization_source s "
    "WHERE s.application_id=a.id AND s.organization_id=o.id AND s.enabled "
    "AND s.authorization_expires_at>clock_timestamp())) FOR SHARE OF o,a,c"
>>).
-define(INTEGRATION_SYSTEM_ORGANIZATION_SQL, <<
    "SELECT o.id FROM organization o,enterprise_integration_system s,"
    "enterprise_integration_access_key c "
    "WHERE o.id=$1 AND s.id=$2 AND c.id=$3 AND c.integration_system_id=s.id "
    "AND o.status='active' AND s.status='active' AND c.status='active' "
    "AND (c.expires_at IS NULL OR c.expires_at>clock_timestamp()) "
    "FOR SHARE OF o,s,c"
>>).

-export([
    organization_tx/2,
    integration_authority_tx/3,
    workspace_tx/4,
    resolve_integration_organization_tx/3,
    resolve_or_unbound_tx/3
]).

%% Keep domain-specific SQL and guards in the selector; execute both through
%% one shared query/result path so the fail-closed contract cannot drift.
organization_tx(Conn, Ctx) ->
    case organization_query(Ctx) of
        {ok, Sql, Params} -> allowed_query(Conn, Sql, Params);
        error -> {error, organization_boundary_violation}
    end.

%% Instance-level system Root (second-round contract): permission is governed
%% only by the credential lifecycle (active system + active unexpired key).
%% Organization is a target/business object, not an authorization boundary;
%% per-organization authorization windows are not consulted here.
organization_query(#{
    authentication := hmac,
    organization_id := Org,
    source_kind := integration_system,
    source_id := SysId,
    credential_id := Cred
}) when
    is_integer(Org), Org > 0, is_integer(SysId), SysId > 0, is_integer(Cred), Cred > 0
->
    {ok, ?INTEGRATION_SYSTEM_ORGANIZATION_SQL, [Org, SysId, Cred]};
%% Historical Application branch (not reachable via the internal HTTP auth
%% chain; retained for Application-domain legacy admission tests).
organization_query(#{
    authentication := hmac,
    organization_id := Org,
    application_id := App,
    credential_id := Cred
}) when
    is_integer(Org), Org > 0, is_integer(App), App > 0, is_integer(Cred), Cred > 0
->
    {ok, ?APP_ORGANIZATION_SQL, [Org, App, Cred]};
organization_query(_) ->
    error.

%% R05 家族（IMBOY_Internal_API_ROOT）：ibs_ 系统凭据事实锁（INT-14 等 ticket 面）。
%% 认证产物已由 system/key 生命周期验证；此处只复核系统仍 active 并钉行。
-spec integration_authority_tx(any(), integer(), integer()) ->
    ok | {error, organization_boundary_violation | term()}.
integration_authority_tx(Conn, SysId, OrgId) ->
    Sql =
        <<
            "SELECT s.id FROM enterprise_integration_system s"
            " WHERE s.id = $1 AND s.status = 'active'"
            " FOR SHARE OF s"
        >>,
    _ = OrgId,
    case elib_pg:query(Conn, Sql, [SysId]) of
        {ok, [_]} -> ok;
        {ok, []} -> {error, organization_boundary_violation};
        {error, _} = Error -> Error
    end.

workspace_tx(Conn, Ctx, WorkspaceId, LockMode) when is_integer(WorkspaceId), WorkspaceId > 0 ->
    case organization_tx(Conn, Ctx) of
        ok ->
            %% Channel mutations later update-lock this row; take that lock before
            %% waiting on idempotency, avoiding concurrent SHARE-to-UPDATE upgrades.
            Lock =
                case LockMode of
                    write -> <<" FOR UPDATE">>;
                    read -> <<" FOR SHARE">>;
                    unlocked -> <<>>
                end,
            Sql = <<
                "SELECT id FROM workspace WHERE id=$1 AND organization_id=$2 "
                "AND status IN ('active','archived')",
                Lock/binary
            >>,
            allowed(elib_pg:query(Conn, Sql, [WorkspaceId, maps:get(organization_id, Ctx)]));
        Error ->
            Error
    end;
workspace_tx(_, _, _, _) ->
    {error, organization_boundary_violation}.

allowed_query(Conn, Sql, Params) ->
    allowed(elib_pg:query(Conn, Sql, Params)).

allowed({ok, [_]}) -> ok;
allowed({ok, []}) -> {error, organization_boundary_violation};
allowed({error, _}) -> {error, security_gate_closed}.

resolve_bound_organization_tx(Conn, Ctx, Org) ->
    Bound = Ctx#{organization_id => Org},
    case organization_tx(Conn, Bound) of
        ok ->
            {ok, Bound};
        Error ->
            log_db_error(#{stage => integration_organization_boundary, reason => Error}),
            Error
    end.

%% ibs_ domain resolution (BE03, SD-01/REV-SD01). The required, shape-checked
%% X-Imboy-Organization value is the SOURCE-SIDE external_organization_id; it
%% is mapped to the internal organization through a binding row scoped to the
%% authenticated system. The binding is identifier mapping only: its enabled,
%% revoked and authorization-expires attributes no longer gate Root access
%% (second-round: caller manages business permissions; uniform Root tier).
%% The mapping must still pin an organization; malformed/all-unmapped values
%% collapse to the same boundary denial (no oracle). The internal org id
%% returned here is the only organization identity that ever enters Ctx.
resolve_integration_organization_tx(Conn, Ctx, ExternalOrgId) when is_binary(ExternalOrgId) ->
    Sql = <<
        "SELECT b.organization_id FROM enterprise_integration_org_binding b "
        "WHERE b.system_id=$1 AND b.external_organization_id=$2 "
        "AND b.organization_id IS NOT NULL "
        "ORDER BY b.organization_id LIMIT 2"
    >>,
    SysId = maps:get(source_id, Ctx),
    case elib_pg:query(Conn, Sql, [SysId, ExternalOrgId]) of
        {ok, [#{<<"organization_id">> := Org}]} when is_integer(Org), Org > 0 ->
            resolve_bound_organization_tx(Conn, Ctx, Org);
        {ok, _} ->
            {error, organization_boundary_violation};
        {error, Reason} ->
            log_db_error(#{stage => integration_organization_resolve, reason => Reason}),
            {error, security_gate_closed}
    end;
resolve_integration_organization_tx(_Conn, _Ctx, _Other) ->
    {error, invalid_request}.

%% BE17 Strategy-A bootstrap admission (ADR-000-14 F-3) for org_policy =>
%% bootstrap routes (INT-43 directory sync). The binding row is an identifier
%% mapping: a row that pins an organization resolves (no authorization window
%% applies); no row at all returns {error, unbound} so the caller may run the
%% first-sync bootstrap. The PK (system_id, external_organization_id) makes
%% >1 rows impossible.
resolve_or_unbound_tx(Conn, Ctx, ExternalOrgId) when is_binary(ExternalOrgId) ->
    Sql = <<
        "SELECT b.organization_id FROM enterprise_integration_org_binding b "
        "WHERE b.system_id=$1 AND b.external_organization_id=$2 "
    >>,
    SysId = maps:get(source_id, Ctx),
    case elib_pg:query(Conn, Sql, [SysId, ExternalOrgId]) of
        {ok, []} ->
            {error, unbound};
        {ok, [Row]} ->
            case is_integer(maps:get(<<"organization_id">>, Row)) of
                true ->
                    resolve_bound_organization_tx(Conn, Ctx, maps:get(<<"organization_id">>, Row));
                false ->
                    {error, organization_boundary_violation}
            end;
        {error, Reason} ->
            log_db_error(#{stage => integration_organization_resolve, reason => Reason}),
            {error, security_gate_closed}
    end;
resolve_or_unbound_tx(_Conn, _Ctx, _Other) ->
    {error, invalid_request}.

%% SQL 故障留痕（只记 stage/错误元组，无凭证无 header 值；对齐 auth 链
%% db_error 日志纪律）。错误恒 fail-closed（security_gate_closed）。
-spec log_db_error(map()) -> ok.
log_db_error(Detail) ->
    logger:warning(#{event => enterprise_internal_access_db_error, detail => Detail}),
    ok.
