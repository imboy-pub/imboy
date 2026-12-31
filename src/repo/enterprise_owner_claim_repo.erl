-module(enterprise_owner_claim_repo).

%% BE17 (ADR-000-14 F-4, GI-24/25/26 INT01-FROZEN): organization owner
%% claim/change/transfer persistence. All writes run inside the caller's
%% transaction; the deferred invariant triggers from migration 00000306
%% arbitrate at COMMIT (claimed domain: exactly one active Human owner and
%% = organization.owner_id; pending domain: zero owners allowed).

-export([
    list_page_tx/5,
    find_for_update_tx/2,
    insert_owner_member_tx/3,
    demote_owner_member_tx/3,
    claim_organization_tx/3,
    is_active_member_tx/3
]).

-spec find_for_update_tx(any(), integer()) -> {ok, map()} | {error, not_found | term()}.
find_for_update_tx(Conn, OrgId) ->
    case
        elib_pg:query(
            Conn,
            <<
                "SELECT id,name,owner_id,owner_claim_status,status FROM organization"
                " WHERE id=$1 FOR UPDATE"
            >>,
            [OrgId]
        )
    of
        {ok, [Row]} -> {ok, Row};
        {ok, []} -> {error, not_found};
        {error, Reason} -> {error, Reason}
    end.

%% Promote the new owner member row. An existing ACTIVE member is promoted
%% in place (role -> owner; mirrors organization_owner_store:promote_target_tx
%% — upsert_active_tx refuses active non-owner rows with role_conflict);
%% an absent/removed row is inserted/re-activated via upsert. Callers run
%% this AFTER demoting the previous owner, so the partial unique index
%% uq_organization_member_single_active_owner sees zero active owners.
-spec insert_owner_member_tx(any(), integer(), integer()) -> ok | {error, term()}.
insert_owner_member_tx(Conn, OrgId, UserId) ->
    case organization_member_repo:find_for_update_tx(Conn, OrgId, UserId, <<"role,status">>) of
        {ok, #{<<"status">> := <<"active">>}} ->
            promote_member_tx(Conn, OrgId, UserId);
        {ok, _Removed} ->
            reactivate_as_owner_tx(Conn, OrgId, UserId);
        {error, not_found} ->
            reactivate_as_owner_tx(Conn, OrgId, UserId);
        {error, Reason} ->
            {error, Reason}
    end.

-spec promote_member_tx(any(), integer(), integer()) -> ok | {error, term()}.
promote_member_tx(Conn, OrgId, UserId) ->
    ok = msg_journal_organization_member_revision:prepare_change_tx(Conn, OrgId, UserId),
    case
        elib_pg:execute(
            Conn,
            <<
                "UPDATE organization_member SET role='owner',"
                "role_source_kind=NULL, role_source_id=NULL,"
                "updated_at=CURRENT_TIMESTAMP WHERE organization_id=$1 AND user_id=$2"
                " AND status='active' AND role IN ('admin','member')"
            >>,
            [OrgId, UserId]
        )
    of
        {ok, 1} -> ok;
        {ok, _} -> {error, owner_membership_not_created};
        {error, Reason} -> {error, Reason}
    end.

-spec reactivate_as_owner_tx(any(), integer(), integer()) -> ok | {error, term()}.
reactivate_as_owner_tx(Conn, OrgId, UserId) ->
    ok = msg_journal_organization_member_revision:prepare_change_tx(Conn, OrgId, UserId),
    case organization_member_repo:upsert_active_tx(Conn, OrgId, UserId, <<"owner">>, null) of
        {ok, changed, _} -> ok;
        {ok, unchanged, _} -> ok;
        {error, Reason} -> {error, Reason};
        _ -> {error, owner_membership_not_created}
    end.

%% Demote the previous owner member row owner -> admin (sanctioned order,
%% organization_owner_store: demote FIRST — the deferred 00000113 guard and
%% the partial unique index both judge at commit / against rows that no longer
%% collide — then promote the new owner, then move the organization.owner_id
%% projection LAST, letting fn_organization_owner_member_sync upsert no-op).
-spec demote_owner_member_tx(any(), integer(), integer()) -> ok | {error, term()}.
demote_owner_member_tx(Conn, OrgId, UserId) ->
    ok = msg_journal_organization_member_revision:prepare_change_tx(Conn, OrgId, UserId),
    %% D-05 写点 #9：Owner 转移降级产物是本地治理 admin，必须挂 local 归属——
    %% 否则产出永久 NULL 归属 admin 行，任何来源的撤销规则都永远够不着它。
    case
        elib_pg:execute(
            Conn,
            <<
                "UPDATE organization_member SET role='admin', role_source_kind='local',"
                " role_source_id=NULL, updated_at=CURRENT_TIMESTAMP"
                " WHERE organization_id=$1 AND user_id=$2"
                " AND role='owner' AND status='active'"
            >>,
            [OrgId, UserId]
        )
    of
        {ok, 1} -> ok;
        {ok, _} -> {error, previous_owner_member_missing};
        {error, Reason} -> {error, Reason}
    end.

%% Pin the new owner projection and flip to claimed in one statement (keeps
%% ck_organization_claim_owner_pair satisfied at every statement boundary).
-spec claim_organization_tx(any(), integer(), integer()) -> {ok, map()} | {error, term()}.
claim_organization_tx(Conn, OrgId, UserId) ->
    case
        elib_pg:query(
            Conn,
            <<
                "UPDATE organization SET owner_id=$2,owner_claim_status='claimed',"
                "updated_at=CURRENT_TIMESTAMP WHERE id=$1"
                " RETURNING id,name,owner_id,owner_claim_status,status"
            >>,
            [OrgId, UserId]
        )
    of
        {ok, [Row]} -> {ok, Row};
        {ok, []} -> {error, not_found};
        {error, Reason} -> {error, Reason}
    end.

-spec is_active_member_tx(any(), integer(), integer()) -> ok | {error, not_found | term()}.
is_active_member_tx(Conn, OrgId, UserId) ->
    case
        elib_pg:query(
            Conn,
            <<
                "SELECT 1 FROM organization_member WHERE organization_id=$1"
                " AND user_id=$2 AND status='active' LIMIT 1"
            >>,
            [OrgId, UserId]
        )
    of
        {ok, [_]} -> ok;
        {ok, []} -> {error, not_found};
        {error, Reason} -> {error, Reason}
    end.

%% 同一快照取总数和当前页。只在该页查当前来源，避免多来源导致重复行；
%% GI-27 只接受唯一的集成系统标记，不能把 application ID 当作系统 ID。
list_page_tx(Conn, Page, Size, Status, Keyword) ->
    Sql = <<
        "WITH filtered AS (SELECT id FROM organization WHERE status='active' "
        "AND ($1::text='' OR owner_claim_status=$1) "
        "AND ($2::text='' OR id::text=$2 OR strpos(lower(name),lower($2))>0)), "
        "paged AS (SELECT id FROM filtered ORDER BY id DESC LIMIT $3 OFFSET $4) "
        "SELECT n.total,o.id,o.name,o.owner_id,o.owner_claim_status,o.created_at,o.updated_at, "
        "m.source_system_id,m.external_user_id,m.claimant_user_id FROM (SELECT count(*) AS total FROM filtered) n "
        "LEFT JOIN paged p ON true LEFT JOIN organization o ON o.id=p.id "
        "LEFT JOIN LATERAL (SELECT min(s.source_id)::text AS source_system_id, "
        "min(s.owner_external_user_id) AS external_user_id, min(u.user_id) AS claimant_user_id "
        "FROM enterprise_directory_organization_source s "
        "JOIN enterprise_source_person u ON u.source_kind=s.source_kind AND u.source_id=s.source_id "
        "AND u.external_user_id=s.owner_external_user_id "
        "WHERE s.organization_id=o.id AND s.enabled AND u.status='active' AND NOT u.binding_retired "
        "AND u.user_id IS NOT NULL HAVING count(*)=1 AND min(s.source_kind)='integration_system') m "
        "ON true ORDER BY o.id DESC"
    >>,
    case elib_pg:query(Conn, Sql, [Status, Keyword, Size, (Page - 1) * Size]) of
        {ok, [#{<<"total">> := Total} | _] = Rows} ->
            Items = [org_view(R) || #{<<"id">> := Id} = R <- Rows, is_integer(Id)],
            {ok, #{
                <<"items">> => Items, <<"total">> => Total, <<"page">> => Page, <<"size">> => Size
            }};
        {error, Reason} ->
            {error, Reason}
    end.

org_view(Row) ->
    Marker =
        case Row of
            #{
                <<"source_system_id">> := Sys,
                <<"external_user_id">> := Ext,
                <<"claimant_user_id">> := U
            } when
                is_binary(Sys), is_binary(Ext), is_integer(U)
            ->
                #{
                    <<"source_system_id">> => Sys,
                    <<"external_user_id">> => Ext,
                    <<"claimant_user_id">> => U
                };
            _ ->
                null
        end,
    Org = maps:without(
        [<<"total">>, <<"source_system_id">>, <<"external_user_id">>, <<"claimant_user_id">>], Row
    ),
    Org#{<<"directory_owner_marker">> => Marker}.
