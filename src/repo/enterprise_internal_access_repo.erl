-module(enterprise_internal_access_repo).
-moduledoc "HMAC authenticated OA integration with live business attribution checks.".
%% Keep the two domain-specific SQL predicates byte-for-byte explicit while
%% removing duplicated query-construction scaffolding from organization_tx/2.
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
    "enterprise_integration_access_key c,enterprise_integration_org_binding b "
    "WHERE o.id=$1 AND s.id=$2 AND c.id=$3 AND c.integration_system_id=s.id "
    "AND b.system_id=s.id AND b.revoked_at IS NULL "
    "AND b.organization_id=o.id AND b.enabled "
    "AND (b.authorization_expires_at IS NULL OR b.authorization_expires_at>clock_timestamp()) "
    "AND o.status='active' AND s.status='active' AND c.status='active' "
    "AND (c.expires_at IS NULL OR c.expires_at>clock_timestamp()) "
    "FOR SHARE OF o,s,c,b"
>>).

-export([
    organization_tx/2,
    workspace_tx/4,
    resolve_organization_tx/3,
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

%% App (ib_int_) boundary clause — byte-identical to the pre-BE03 behaviour.
organization_query(#{
    authentication := hmac,
    organization_id := Org,
    application_id := App,
    credential_id := Cred
}) when
    is_integer(Org), Org > 0, is_integer(App), App > 0, is_integer(Cred), Cred > 0
->
    {ok, ?APP_ORGANIZATION_SQL, [Org, App, Cred]};
%% Integration system (ibs_) boundary clause (BE03, surgery §A.8): parallel
%% guard clause. BE17 (ADR-000-13/14 F-2, amending ADR-03): binding availability
%% = enabled + not expired + org pinned + active key on an active system.
%% Admin Owner confirmation remains an optional governance/audit path; binding
%% and ownership are independent relations (ADR-000-13 item 8).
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
organization_query(_) ->
    error.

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

%% Organization is business addressing, not a tenant. A signed client may pick
%% only the application's attribution or a live, Admin-configured source map.
resolve_organization_tx(Conn, Ctx, undefined) ->
    case maps:get(application_organization_id, Ctx) of
        Org when is_integer(Org) -> {ok, Ctx#{organization_id => Org}};
        null ->
            case
                elib_pg:query(
                    Conn,
                    <<
                        "SELECT DISTINCT s.organization_id FROM enterprise_directory_organization_source s "
                        "JOIN organization o ON o.id=s.organization_id AND o.status='active' "
                        "WHERE s.application_id=$1 AND s.enabled AND s.authorization_expires_at>clock_timestamp() "
                        "ORDER BY s.organization_id LIMIT 2"
                    >>,
                    [maps:get(application_id, Ctx)]
                )
            of
                {ok, [#{<<"organization_id">> := Org}]} -> {ok, Ctx#{organization_id => Org}};
                {ok, _} -> {ok, Ctx#{organization_id => null}};
                {error, _} -> {error, security_gate_closed}
            end
    end;
resolve_organization_tx(Conn, Ctx, Target) when is_binary(Target) ->
    case elib_tsid:from_binary(Target) of
        {ok, Org} ->
            Bound = Ctx#{organization_id => Org},
            case organization_tx(Conn, Bound) of
                ok -> {ok, Bound};
                Error -> Error
            end;
        error ->
            {error, invalid_request}
    end.

%% ibs_ domain resolution (BE03, SD-01/REV-SD01). The required, shape-checked
%% X-Imboy-Organization value is the SOURCE-SIDE external_organization_id; it
%% is mapped to the internal organization exclusively through a binding row
%% scoped to the authenticated system. There is deliberately no missing-header
%% fallback and no directory-map LIMIT-2 fallback here (REV-SD01 i: the App
%% resolve_organization_tx fallback semantics must never apply to the system
%% domain); any failure collapses to the same boundary denial — unbound,
%% pending (organization unpinned), disabled and expired bindings are
%% indistinguishable from the caller's point of view (negative fixture #7/#10
%% anti-oracle). BE17 (ADR-000-14 F-2): the admin-confirmation precondition is
%% lifted — availability is enabled + not revoked + org pinned + not expired.
%% The internal org id returned here is the only organization identity that
%% ever enters Ctx; the raw header value never touches attribution decisions.
resolve_integration_organization_tx(Conn, Ctx, ExternalOrgId) when is_binary(ExternalOrgId) ->
    Sql = <<
        "SELECT b.organization_id FROM enterprise_integration_org_binding b "
        "WHERE b.system_id=$1 AND b.external_organization_id=$2 "
        "AND b.enabled AND b.revoked_at IS NULL "
        "AND b.organization_id IS NOT NULL "
        "AND (b.authorization_expires_at IS NULL OR b.authorization_expires_at>clock_timestamp()) "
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
%% bootstrap routes (INT-43 directory sync). Three outcomes, one code path:
%%   * a usable binding exists (enabled + not revoked + org pinned + not
%%     expired) -> resolved exactly like resolve_integration_organization_tx;
%%   * NO binding row exists for (system, external org id) -> {error, unbound}:
%%     the caller may run the first-sync bootstrap (single tx org+binding+source
%%     creation); Ctx stays org-less and the caller gets the raw external id;
%%   * a binding row exists but is NOT usable (pending/disabled/revoked/
%%     expired) or the boundary re-check fails -> the same boundary denial as
%%     every other unusable state. Disabled/revoked/expired/pending bindings
%%     are never revived through the bootstrap path (fail-closed, no oracle).
%% The PK (system_id, external_organization_id) makes >1 rows impossible.
resolve_or_unbound_tx(Conn, Ctx, ExternalOrgId) when is_binary(ExternalOrgId) ->
    Sql = <<
        "SELECT b.organization_id,b.enabled,b.revoked_at IS NOT NULL AS revoked,"
        "b.authorization_expires_at FROM enterprise_integration_org_binding b "
        "WHERE b.system_id=$1 AND b.external_organization_id=$2 "
    >>,
    SysId = maps:get(source_id, Ctx),
    case elib_pg:query(Conn, Sql, [SysId, ExternalOrgId]) of
        {ok, []} ->
            {error, unbound};
        {ok, [Row]} ->
            Usable =
                (maps:get(<<"enabled">>, Row) =:= true) andalso
                    (maps:get(<<"revoked">>, Row) =:= false) andalso
                    is_integer(maps:get(<<"organization_id">>, Row)) andalso
                    not expired(maps:get(<<"authorization_expires_at">>, Row)),
            case Usable of
                true ->
                    resolve_bound_organization_tx(
                        Conn, Ctx, maps:get(<<"organization_id">>, Row)
                    );
                false ->
                    {error, organization_boundary_violation}
            end;
        {error, Reason} ->
            log_db_error(#{stage => integration_organization_resolve, reason => Reason}),
            {error, security_gate_closed}
    end;
resolve_or_unbound_tx(_Conn, _Ctx, _Other) ->
    {error, invalid_request}.

expired(ExpiresAt) when is_binary(ExpiresAt), ExpiresAt =/= <<>> ->
    try
        elib_dt:compare_rfc3339(ExpiresAt, elib_dt:now(), lt) =:= true
    catch
        _:_ -> true
    end;
expired(_) ->
    false.

%% SQL 故障留痕（只记 stage/错误元组，无凭证无 header 值；对齐 auth 链
%% db_error 日志纪律）。错误恒 fail-closed（security_gate_closed）。
-spec log_db_error(map()) -> ok.
log_db_error(Detail) ->
    logger:warning(#{event => enterprise_internal_access_db_error, detail => Detail}),
    ok.
