-module(enterprise_application_directory_revision).
-moduledoc "Fence application organization directory changes before the PostgreSQL commit.".

-export([
    prepare_tx/2,
    verified_tx/2,
    verified_target_tx/3,
    key/1,
    prepare_org_availability_tx/1,
    availability_key/0
]).

-spec prepare_tx(epgsql:connection(), pos_integer()) -> ok | {error, security_gate_closed}.
prepare_tx(Conn, AppId) ->
    case enterprise_internal_signature_repo:authority_for_revocation_tx(Conn) of
        {ok, pg} ->
            ok;
        {ok, {ra, Epoch}} ->
            Timeout = application:get_env(imboy_journal, default_timeout, 5000),
            case msg_journal_enterprise_nonce:check_ready_epoch(Epoch, Timeout) of
                ok -> prepare_revision(Conn, AppId);
                Error -> Error
            end;
        _ ->
            {error, security_gate_closed}
    end.

prepare_revision(Conn, AppId) ->
    try
        _ = journal_revision_guard:prepare_tx(Conn, key(AppId), fun revision_value/1),
        case
            elib_pg:query(
                Conn,
                <<"SELECT set_config('imboy.enterprise_application_directory_revision',$1,true)">>,
                [integer_to_binary(AppId)]
            )
        of
            {ok, [_]} -> ok;
            _ -> {error, security_gate_closed}
        end
    catch
        throw:{abort_tx, _} -> {error, security_gate_closed}
    end.

%% Caller uses the same PG transaction for authorization and this read. The
%% marker only supplies a revision, never evidence of organization access.
-spec verified_tx(epgsql:connection(), pos_integer()) -> {ok, pos_integer()} | {error, term()}.
verified_tx(Conn, AppId) ->
    case journal_revision_guard:verified_revision_tx(Conn, key(AppId), fun revision_value/1) of
        {ok, Revision, <<"mapping-v1">>} -> {ok, Revision};
        {error, _} = Error -> Error;
        _ -> {error, security_gate_closed}
    end.

%% Acquire the authoritative PG row locks before taking the directory
%% advisory lock, matching the lock order used by directory configuration.
-spec verified_target_tx(epgsql:connection(), map(), binary() | undefined) ->
    {ok, pos_integer(), pos_integer() | null, non_neg_integer()} | {error, term()}.
verified_target_tx(
    Conn,
    #{
        source_kind := application,
        source_id := AppId,
        application_id := AppId,
        organization_id := Org,
        application_organization_id := Home
    } = Ctx,
    Target
) when
    is_integer(Org), Org > 0
->
    case enterprise_internal_access_repo:organization_tx(Conn, Ctx) of
        ok ->
            case verified_tx(Conn, AppId) of
                {ok, Revision} ->
                    case target_expiry(Conn, AppId, Org, Home, Target) of
                        {ok, Expiry, SelectionRevision} ->
                            {ok, Revision, Expiry, SelectionRevision};
                        Error ->
                            Error
                    end;
                Error ->
                    Error
            end;
        Error ->
            Error
    end;
verified_target_tx(_, _, _) ->
    {error, security_gate_closed}.

target_expiry(_, _, Org, Org, undefined) ->
    {ok, null, 0};
target_expiry(Conn, AppId, Org, null, undefined) ->
    case
        journal_revision_guard:verified_revision_tx(
            Conn, availability_key(), fun availability_value/1
        )
    of
        {ok, Revision, <<"organization-availability-v1">>} ->
            with_selection_revision(mapping_expiry(Conn, AppId, Org, true), Revision);
        _ ->
            {error, security_gate_closed}
    end;
target_expiry(Conn, AppId, Org, Home, Target) when is_binary(Target) ->
    case elib_tsid:from_binary(Target) of
        {ok, Org} when Org =:= Home -> {ok, null, 0};
        {ok, Org} -> with_selection_revision(mapping_expiry(Conn, AppId, Org, false), 0);
        _ -> {error, organization_boundary_violation}
    end;
target_expiry(_, _, _, _, _) ->
    {error, organization_boundary_violation}.

with_selection_revision({ok, Expiry}, Revision) -> {ok, Expiry, Revision};
with_selection_revision(Error, _) -> Error.

mapping_expiry(Conn, AppId, Org, RequireUnique) ->
    Sql = <<
        "SELECT CASE WHEN ($3::boolean AND candidates <> 1) OR NOT isfinite(target_until) THEN NULL "
        "ELSE floor(extract(epoch FROM target_until)*1000)::bigint END AS expiry_ms FROM ("
        "SELECT count(DISTINCT s.organization_id) AS candidates, "
        "max(s.authorization_expires_at) FILTER (WHERE s.organization_id=$2) AS target_until "
        "FROM public.enterprise_directory_organization_source s "
        "JOIN public.organization o ON o.id=s.organization_id AND o.status='active' "
        "WHERE s.application_id=$1 AND s.enabled AND s.authorization_expires_at>clock_timestamp()) AS mapping"
    >>,
    case elib_pg:query(Conn, Sql, [AppId, Org, RequireUnique]) of
        {ok, [#{<<"expiry_ms">> := Expiry}]} when is_integer(Expiry), Expiry > 0 ->
            {ok, Expiry};
        {ok, _} ->
            {error, organization_boundary_violation};
        _ ->
            {error, security_gate_closed}
    end.

-spec key(pos_integer()) -> binary().
key(AppId) when is_integer(AppId), AppId > 0 ->
    <<"enterprise-application-directory:", (integer_to_binary(AppId))/binary>>.

revision_value(_) -> {ok, <<"mapping-v1">>}.

-spec prepare_org_availability_tx(epgsql:connection()) -> pos_integer().
prepare_org_availability_tx(Conn) ->
    journal_revision_guard:prepare_tx(Conn, availability_key(), fun availability_value/1).

-spec availability_key() -> binary().
availability_key() -> <<"enterprise-directory-organization-availability">>.

availability_value(_) -> {ok, <<"organization-availability-v1">>}.
