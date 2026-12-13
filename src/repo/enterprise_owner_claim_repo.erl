-module(enterprise_owner_claim_repo).

%% BE17 (ADR-000-14 F-4, GI-24/25/26 INT01-FROZEN): organization owner
%% claim/change/transfer persistence. All writes run inside the caller's
%% transaction; the deferred invariant triggers from migration 00000306
%% arbitrate at COMMIT (claimed domain: exactly one active Human owner and
%% = organization.owner_id; pending domain: zero owners allowed).

-export([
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
