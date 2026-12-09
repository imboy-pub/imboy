-module(enterprise_integration_org_binding_repo).
-moduledoc "Source-scoped organization bindings and pre-binding replay persistence.".

-export([
    list_tx/6,
    lock_tx/3,
    request_tx/3,
    confirm_tx/6,
    set_enabled_tx/5,
    set_expires_tx/5,
    revoke_tx/4,
    reserve_replay_tx/4,
    finish_replay_tx/4,
    lock_live_credential_tx/3,
    create_auto_tx/4,
    bound_org_ids_tx/2
]).

-include_lib("epgsql/include/epgsql.hrl").

-define(TABLE, "public.enterprise_integration_org_binding").
-define(REPLAY, "public.enterprise_integration_binding_replay").
-define(STATE,
    "(CASE WHEN b.revoked_at IS NOT NULL THEN 'revoked'"
    " WHEN b.confirmed_at IS NULL THEN 'pending'"
    " WHEN NOT b.enabled THEN 'disabled' ELSE 'confirmed' END)"
).

list_tx(C, SystemId, OrgId, State, Page, Size) ->
    Filter =
        <<" FROM ", ?TABLE,
            " b LEFT JOIN public.organization o ON o.id=b.organization_id"
            " WHERE ($1::bigint IS NULL OR b.system_id=$1)"
            " AND ($2::bigint IS NULL OR b.organization_id=$2)"
            " AND ($3::text IS NULL OR ", ?STATE, "=$3)">>,
    Params = [SystemId, OrgId, State],
    Sql = <<
        "SELECT b.system_id,b.external_organization_id,b.organization_id,"
        "o.name AS org_display_name,b.enabled,b.confirmed_at,b.authorization_expires_at,"
        "b.created_at AS requested_at,b.configuration_version,",
        ?STATE,
        " AS binding_state",
        Filter/binary,
        " ORDER BY b.created_at DESC,b.system_id,b.external_organization_id"
        " LIMIT $4 OFFSET $5"
    >>,
    case row(C, <<"SELECT count(*) AS total", Filter/binary>>, Params) of
        {ok, #{<<"total">> := Total}} ->
            case elib_pg:query(C, Sql, Params ++ [Size, (Page - 1) * Size]) of
                {ok, Rows} ->
                    {ok, #{
                        <<"items">> => Rows,
                        <<"total">> => Total,
                        <<"page">> => Page,
                        <<"size">> => Size
                    }};
                {error, _} = Error ->
                    Error
            end;
        {error, _} = Error ->
            Error
    end.

lock_tx(C, SystemId, ExternalId) ->
    row(
        C,
        <<"SELECT * FROM ", ?TABLE,
            " WHERE system_id=$1 AND external_organization_id=$2 FOR UPDATE">>,
        [SystemId, ExternalId]
    ).

%% @doc 该系统名下已确认绑定的组织 id 列表（系统停用时撤本源 grant 的遍历面）。
-spec bound_org_ids_tx(any(), integer()) -> {ok, [integer()]} | {error, term()}.
bound_org_ids_tx(C, SystemId) ->
    case
        elib_pg:query(
            C,
            <<
                "SELECT DISTINCT organization_id FROM ",
                ?TABLE,
                " WHERE system_id=$1 AND organization_id IS NOT NULL"
                " ORDER BY organization_id"
            >>,
            [SystemId]
        )
    of
        {ok, Rows} ->
            {ok, [maps:get(<<"organization_id">>, Row) || Row <- Rows]};
        {error, _} = Error ->
            Error
    end.

request_tx(C, SystemId, ExternalId) ->
    Sql =
        <<"INSERT INTO ", ?TABLE,
            " (system_id,external_organization_id) VALUES ($1,$2)"
            " ON CONFLICT DO NOTHING RETURNING *">>,
    case row(C, Sql, [SystemId, ExternalId]) of
        {ok, Row} ->
            {ok, {inserted, Row}};
        {error, not_found} ->
            case lock_tx(C, SystemId, ExternalId) of
                {ok, Row} -> {ok, {existing, Row}};
                {error, _} = Error -> Error
            end;
        {error, _} = Error ->
            Error
    end.

confirm_tx(C, SystemId, ExternalId, AdmId, OrgId, OwnerId) ->
    case
        update(
            C,
            SystemId,
            ExternalId,
            AdmId,
            <<"organization_id=$4,confirmed_owner_user_id=$5,confirmed_at=clock_timestamp(),enabled=true">>,
            [OrgId, OwnerId]
        )
    of
        {error, #error{code = <<"23505">>}} -> {error, binding_conflict};
        Other -> Other
    end.

set_enabled_tx(C, SystemId, ExternalId, AdmId, Enabled) ->
    update(C, SystemId, ExternalId, AdmId, <<"enabled=$4">>, [Enabled]).

set_expires_tx(C, SystemId, ExternalId, AdmId, Expiry) ->
    update(C, SystemId, ExternalId, AdmId, <<"authorization_expires_at=$4::timestamptz">>, [Expiry]).

revoke_tx(C, SystemId, ExternalId, AdmId) ->
    update(C, SystemId, ExternalId, AdmId, <<"enabled=false,revoked_at=clock_timestamp()">>, []).

reserve_replay_tx(C, SystemId, Key, Digest) ->
    Sql =
        <<"INSERT INTO ", ?REPLAY,
            " AS r "
            "(system_id,idempotency_key,request_digest,expires_at) "
            "VALUES ($1,$2,$3,clock_timestamp()+$4::bigint*interval '1 second')"
            " ON CONFLICT (system_id,idempotency_key) DO UPDATE"
            " SET request_digest=excluded.request_digest,expires_at=excluded.expires_at,response_body=NULL"
            " WHERE r.expires_at <= clock_timestamp() RETURNING request_digest">>,
    case row(C, Sql, [SystemId, Key, Digest, enterprise_internal_idempotency:ttl_seconds()]) of
        {ok, _} -> {ok, fresh};
        {error, not_found} -> existing_replay(C, SystemId, Key, Digest);
        {error, _} = Error -> Error
    end.

existing_replay(C, SystemId, Key, Digest) ->
    Sql =
        <<"SELECT request_digest,response_body FROM ", ?REPLAY,
            " WHERE system_id=$1 AND idempotency_key=$2">>,
    case row(C, Sql, [SystemId, Key]) of
        {ok, #{<<"request_digest">> := Digest, <<"response_body">> := Body}} when Body =/= null ->
            {ok, {replay, Body}};
        {ok, #{<<"request_digest">> := Other}} when Other =/= Digest ->
            {error, idempotency_conflict};
        {ok, _} ->
            {error, incomplete_replay};
        {error, _} = Error ->
            Error
    end.

finish_replay_tx(C, SystemId, Key, Body) ->
    Prune =
        <<"DELETE FROM ", ?REPLAY, " WHERE ctid IN (SELECT ctid FROM ", ?REPLAY,
            " WHERE expires_at <= clock_timestamp() ORDER BY expires_at LIMIT 32 FOR UPDATE SKIP LOCKED)">>,
    case elib_pg:query(C, Prune, []) of
        {ok, _} ->
            row(
                C,
                <<"UPDATE ", ?REPLAY,
                    " SET response_body=$3"
                    " WHERE system_id=$1 AND idempotency_key=$2 RETURNING response_body">>,
                [SystemId, Key, Body]
            );
        {error, _} = Error ->
            Error
    end.

lock_live_credential_tx(C, SystemId, CredentialId) ->
    Sql = <<
        "SELECT s.id FROM public.enterprise_integration_system s "
        "JOIN public.enterprise_integration_access_key c ON c.integration_system_id=s.id "
        "WHERE s.id=$1 AND c.id=$2 AND s.status='active' AND c.status='active'"
        " AND (c.expires_at IS NULL OR c.expires_at>clock_timestamp()) FOR SHARE OF s,c"
    >>,
    case row(C, Sql, [SystemId, CredentialId]) of
        {ok, _} -> ok;
        {error, not_found} -> {error, invalid_credential};
        {error, _} = Error -> Error
    end.

update(C, SystemId, ExternalId, AdmId, Change, Params) ->
    row(
        C,
        <<"UPDATE ", ?TABLE, " SET ", Change/binary,
            ",configured_by_adm_user_id=$3,configuration_version=configuration_version+1,"
            " updated_at=clock_timestamp() WHERE system_id=$1 AND external_organization_id=$2 RETURNING *">>,
        [SystemId, ExternalId, AdmId | Params]
    ).

row(C, Sql, Params) ->
    case elib_pg:query(C, Sql, Params) of
        {ok, [Row]} -> {ok, Row};
        {ok, []} -> {error, not_found};
        {error, _} = Error -> Error
    end.

%% BE17 Strategy-A first-sync bootstrap (ADR-000-14 F-3): create the binding
%% with the internal organization pinned in the same transaction that creates
%% the pending_claim organization and the directory source row. Enabled, no
%% fixed expiry; confirmed_owner_user_id stays NULL (audit-only field under
%% ADR-000-14 F-2). A losing race on the PK surfaces as binding_conflict.
create_auto_tx(C, SystemId, ExternalId, OrgId) ->
    Sql =
        <<"INSERT INTO ", ?TABLE,
            " (system_id,external_organization_id,organization_id,enabled) "
            "VALUES ($1,$2,$3,true) ON CONFLICT DO NOTHING RETURNING *">>,
    case row(C, Sql, [SystemId, ExternalId, OrgId]) of
        {ok, _Row} -> ok;
        {error, not_found} -> {error, binding_conflict};
        {error, _} = Error -> Error
    end.
