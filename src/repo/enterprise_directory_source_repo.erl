-module(enterprise_directory_source_repo).
-export([
    sync_binding_projection_tx/5,
    bootstrap_tx/4,
    integration_bootstrap_tx/4,
    claim_evidence_tx/3,
    pending_projections_tx/3,
    login_projections_tx/3,
    lock_source_tx/2,
    authorize_tx/2,
    organization_tx/3,
    save_organization_tx/5,
    department_tx/4,
    save_department_tx/6,
    membership_tx/4,
    membership_spec/1,
    save_membership_tx/7,
    save_offboarding_tx/5,
    authorize_member_tx/4,
    project_member_tx/8,
    department_members_tx/5,
    retire_person_tx/3,
    confirmed_owner_tx/2,
    archive_department_tx/3,
    restore_department_tx/5
]).

sync_binding_projection_tx(Conn, Sys, ExternalId, OrgId, AdmId) ->
    Sql = <<
        "INSERT INTO enterprise_directory_organization_source (integration_system_id,"
        " external_organization_id, organization_id, confirmed_owner_user_id,"
        " enabled, authorization_expires_at, configured_by_adm_user_id)"
        " SELECT system_id,external_organization_id,"
        " organization_id,confirmed_owner_user_id,enabled AND revoked_at IS NULL,"
        " authorization_expires_at,$4 FROM enterprise_integration_org_binding"
        " WHERE system_id=$1 AND external_organization_id=$2 AND organization_id=$3"
        " AND confirmed_at IS NOT NULL AND confirmed_owner_user_id IS NOT NULL"
        " ON CONFLICT (source_kind,source_id,external_organization_id) DO UPDATE SET"
        " enabled=excluded.enabled,authorization_expires_at=excluded.authorization_expires_at,"
        " configured_by_adm_user_id=excluded.configured_by_adm_user_id"
        " WHERE enterprise_directory_organization_source.organization_id=excluded.organization_id"
    >>,
    write(elib_pg:execute(Conn, Sql, [Sys, ExternalId, OrgId, AdmId])).

lock_source_tx(Conn, #{application_id := AppId, credential_id := CredId}) when
    is_integer(AppId), AppId > 0, is_integer(CredId), CredId > 0
->
    one(
        elib_pg:query(
            Conn,
            <<
                "SELECT a.id FROM enterprise_application a "
                "JOIN enterprise_application_credential c ON c.application_id=a.id "
                "WHERE a.id=$1 AND c.id=$2 AND a.status='active' AND c.status='active' "
                "AND (c.expires_at IS NULL OR c.expires_at>clock_timestamp()) "
                "FOR UPDATE OF a FOR SHARE OF c"
            >>,
            [AppId, CredId]
        ),
        invalid_credential
    );
lock_source_tx(Conn, #{source_kind := integration_system, organization_id := OrgId} = Ctx) when
    is_integer(OrgId), OrgId > 0
->
    case organization_repo:find_for_no_key_update_tx(Conn, OrgId) of
        {ok, #{<<"status">> := <<"active">>} = Org} ->
            case enterprise_internal_access_repo:organization_tx(Conn, Ctx) of
                ok -> {ok, Org};
                Error -> Error
            end;
        {ok, _} ->
            {error, organization_boundary_violation};
        {error, not_found} ->
            {error, organization_boundary_violation};
        Error ->
            Error
    end;
lock_source_tx(_, _) ->
    {error, invalid_source_context}.

%% BE17 Strategy-A first-sync bootstrap (ADR-000-13 D-3 / ADR-000-14 F-3).
%% Single transaction: HMAC is already verified by the auth chain; (system,
%% external org id) must be genuinely unbound — an existing binding in ANY
%% state (pending/disabled/revoked/expired) is an explicit failure and is
%% never revived; then create organization(pending_claim) + binding (enabled,
%% org pinned, no fixed expiry) + directory source row in one tx.
integration_bootstrap_tx(Conn, Ctx, Spec, ExternalId) ->
    SysId = maps:get(source_id, Ctx),
    _ = must(claim_absent(binding_absent_tx(Conn, SysId, ExternalId))),
    _ = must(claim_absent(source_absent_tx(Conn, SysId, ExternalId))),
    {ok, Org} = organization_repo:create_unclaimed_tx(Conn, maps:get(<<"name">>, Spec)),
    OrgId = maps:get(<<"id">>, Org),
    _ = must(
        enterprise_integration_org_binding_repo:create_auto_tx(Conn, SysId, ExternalId, OrgId)
    ),
    _ = must(
        bootstrap_source_tx(
            Conn,
            SysId,
            ExternalId,
            OrgId,
            maps:get(<<"owner_external_user_id">>, Spec, null)
        )
    ),
    {ok, Org}.

%% Anti-preemption (D-5 / F-5): any pre-existing binding row blocks bootstrap.
binding_absent_tx(Conn, SysId, ExternalId) ->
    enterprise_integration_org_binding_repo:lock_tx(Conn, SysId, ExternalId).

source_absent_tx(Conn, SysId, ExternalId) ->
    elib_pg:query(
        Conn,
        <<
            "SELECT organization_id FROM enterprise_directory_organization_source "
            "WHERE source_kind='integration_system' AND source_id=$1 "
            "AND external_organization_id=$2 FOR UPDATE"
        >>,
        [SysId, ExternalId]
    ).

claim_absent({error, not_found}) -> ok;
claim_absent({ok, []}) -> ok;
claim_absent({error, Reason}) -> throw({abort_tx, Reason});
claim_absent({ok, [_ | _]}) -> throw({abort_tx, organization_boundary_violation});
claim_absent(_) -> throw({abort_tx, organization_boundary_violation}).

bootstrap_source_tx(Conn, SysId, ExternalId, OrgId, Marker) ->
    write(
        elib_pg:execute(
            Conn,
            <<
                "INSERT INTO enterprise_directory_organization_source "
                "(integration_system_id,external_organization_id,organization_id,enabled,"
                "authorization_expires_at,source_version,owner_external_user_id) "
                "VALUES ($1,$2,$3,true,NULL,0,$4)"
            >>,
            [SysId, ExternalId, OrgId, Marker]
        )
    ).

%% BE17 F-4: trusted claim evidence — the claimant user must map (via
%% enterprise_source_person) to an external identity marked as owner in one of
%% the organization's current directory sources. No marker / no mapping ->
%% fail closed (claim_evidence_required).
claim_evidence_tx(Conn, OrgId, UserId) ->
    case
        elib_pg:query(
            Conn,
            <<
                "SELECT p.user_id FROM enterprise_directory_organization_source s "
                "JOIN enterprise_source_person p ON p.source_kind=s.source_kind "
                "AND p.source_id=s.source_id AND p.external_user_id=s.owner_external_user_id "
                "WHERE s.organization_id=$1 AND s.enabled AND s.owner_external_user_id IS NOT NULL "
                "AND p.user_id=$2 AND p.status='active' AND NOT p.binding_retired LIMIT 1"
            >>,
            [OrgId, UserId]
        )
    of
        {ok, [_]} -> ok;
        {ok, []} -> {error, claim_evidence_required};
        {error, Reason} -> {error, Reason}
    end.

authorize_tx(Conn, #{organization_id := OrgId} = Ctx) ->
    case lock_source_tx(Conn, Ctx) of
        {ok, _} ->
            case enterprise_internal_access_repo:organization_tx(Conn, Ctx) of
                ok -> {ok, #{organization_id => OrgId}};
                Error -> Error
            end;
        Error ->
            Error
    end;
authorize_tx(_, _) ->
    {error, invalid_source_context}.

confirmed_owner_tx(Conn, Owner) ->
    one(
        elib_pg:query(
            Conn,
            <<
                "SELECT id FROM \"user\""
                " WHERE id=$1 AND account_type=0 AND status=1 FOR SHARE"
            >>,
            [Owner]
        ),
        confirmed_human_owner_required
    ).

bootstrap_tx(Conn, Ctx, Source, Spec) ->
    case lock_source_tx(Conn, Ctx) of
        {ok, _} -> bootstrap_authorized_tx(Conn, Ctx, Source, Spec);
        Error -> Error
    end.

bootstrap_authorized_tx(Conn, Ctx, _Source, Spec) ->
    AppId = maps:get(application_id, Ctx),
    ExternalId = maps:get(<<"external_id">>, Spec),
    case
        elib_pg:query(
            Conn,
            <<
                "SELECT authorization_expires_at,confirmed_owner_user_id FROM enterprise_directory_organization_source"
                " WHERE application_id=$1 AND external_organization_id=$2 AND organization_id IS NULL"
                " AND enabled AND authorization_expires_at>clock_timestamp() FOR UPDATE"
            >>,
            [AppId, ExternalId]
        )
    of
        {ok, [#{<<"confirmed_owner_user_id">> := Owner}]} ->
            bootstrap_create_tx(Conn, Ctx, AppId, ExternalId, Owner, Spec);
        {ok, []} ->
            {error, directory_bootstrap_not_authorized};
        Error ->
            Error
    end.

bootstrap_create_tx(Conn, Ctx, AppId, ExternalId, Owner, Spec) ->
    Bootstrap = fun
        ({ok, Value}) -> Value;
        ({error, Reason}) -> throw({abort_tx, Reason})
    end,
    _ = Bootstrap(confirmed_owner_tx(Conn, Owner)),
    _ = Bootstrap(lock_source_tx(Conn, Ctx)),
    case
        Bootstrap(
            elib_pg:query(
                Conn,
                <<
                    "SELECT authorization_expires_at,confirmed_owner_user_id"
                    " FROM enterprise_directory_organization_source WHERE application_id=$1"
                    " AND external_organization_id=$2 AND organization_id IS NULL AND enabled"
                    " AND authorization_expires_at>clock_timestamp() FOR UPDATE"
                >>,
                [AppId, ExternalId]
            )
        )
    of
        [_] -> ok;
        _ -> throw({abort_tx, directory_bootstrap_not_authorized})
    end,
    Org = Bootstrap(
        organization_repo:create_tx(Conn, Owner, maps:get(<<"name">>, Spec), <<"active">>)
    ),
    OrgId = maps:get(<<"id">>, Org),
    case organization_member_repo:upsert_active_tx(Conn, OrgId, Owner, <<"owner">>, null) of
        {ok, changed, _} -> ok;
        {ok, unchanged, _} -> ok;
        {error, Reason} -> throw({abort_tx, Reason});
        _ -> throw({abort_tx, owner_membership_not_created})
    end,
    case
        write(
            elib_pg:execute(
                Conn,
                <<
                    "UPDATE enterprise_directory_organization_source"
                    " SET organization_id=$3 WHERE application_id=$1 AND external_organization_id=$2"
                    " AND organization_id IS NULL"
                >>,
                [AppId, ExternalId, OrgId]
            )
        )
    of
        ok -> {ok, Org};
        {error, WriteReason} -> throw({abort_tx, WriteReason})
    end.

archive_department_tx(Conn, OrgId, DeptId) ->
    case
        elib_pg:query(
            Conn,
            <<
                "SELECT id FROM organization_department"
                " WHERE organization_id=$1 ORDER BY id FOR UPDATE"
            >>,
            [OrgId]
        )
    of
        {ok, _} -> archive_empty_department_tx(Conn, OrgId, DeptId);
        Error -> Error
    end.

archive_empty_department_tx(Conn, OrgId, DeptId) ->
    case
        elib_pg:query(
            Conn,
            <<
                "SELECT id FROM organization_department"
                " WHERE organization_id=$1 AND parent_id=$2 AND status='active'"
                " UNION ALL SELECT user_id FROM organization_department_member WHERE department_id=$2"
            >>,
            [OrgId, DeptId]
        )
    of
        {ok, []} ->
            write(
                elib_pg:execute(
                    Conn,
                    <<
                        "UPDATE organization_department SET status='archived',"
                        " version=version+1,updated_at=CURRENT_TIMESTAMP WHERE id=$1 AND organization_id=$2"
                    >>,
                    [DeptId, OrgId]
                )
            );
        {ok, _} ->
            {error, department_not_empty};
        Error ->
            Error
    end.

restore_department_tx(Conn, OrgId, DeptId, ParentId, Name) ->
    write(
        elib_pg:execute(
            Conn,
            <<
                "UPDATE organization_department SET status='active',"
                " parent_id=$3,name=$4,version=version+1,updated_at=CURRENT_TIMESTAMP"
                " WHERE organization_id=$1 AND id=$2 AND status='archived'"
            >>,
            [OrgId, DeptId, ParentId, Name]
        )
    ).

organization_tx(Conn, Source, ExternalId) ->
    {Kind, SourceId} = enterprise_source_scope:parts(Source),
    one(
        elib_pg:query(
            Conn,
            <<
                "SELECT * FROM enterprise_directory_organization_source"
                " WHERE source_id=$1 AND source_kind=$3 AND external_organization_id=$2"
                " AND enabled AND (authorization_expires_at IS NULL OR authorization_expires_at>clock_timestamp()) FOR UPDATE"
            >>,
            [SourceId, ExternalId, Kind]
        ),
        directory_source_not_configured
    ).

save_organization_tx(Conn, Source, ExternalId, OrgId, Spec) ->
    {Kind, SourceId} = enterprise_source_scope:parts(Source),
    write(
        elib_pg:execute(
            Conn,
            <<
                "UPDATE enterprise_directory_organization_source"
                " SET organization_id=$3,source_version=$4,payload_digest=$5,"
                "owner_external_user_id=$7"
                " WHERE source_id=$1 AND source_kind=$6 AND external_organization_id=$2"
            >>,
            [
                SourceId,
                ExternalId,
                OrgId,
                maps:get(<<"version">>, Spec),
                digest(Spec),
                Kind,
                maps:get(<<"owner_external_user_id">>, Spec, null)
            ]
        )
    ).

department_tx(Conn, Source, OrgId, ExternalId) ->
    {Kind, SourceId} = enterprise_source_scope:parts(Source),
    one(
        elib_pg:query(
            Conn,
            <<
                "SELECT * FROM enterprise_directory_department_source"
                " WHERE source_id=$1 AND source_kind=$4 AND organization_id=$2 AND external_department_id=$3"
                " FOR UPDATE"
            >>,
            [SourceId, OrgId, ExternalId, Kind]
        ),
        not_found
    ).

save_department_tx(Conn, Source, OrgId, ExternalId, DeptId, Spec) ->
    {Kind, SourceId} = enterprise_source_scope:parts(Source),
    write(
        elib_pg:execute(
            Conn,
            <<
                "INSERT INTO enterprise_directory_department_source"
                " (application_id,integration_system_id,organization_id,external_department_id,department_id,source_version,payload_digest)"
                " VALUES (CASE WHEN $7::text='application' THEN $1::bigint ELSE NULL END,CASE WHEN $7='integration_system' THEN $1::bigint ELSE NULL END,$2,$3,$4,$5,$6) ON CONFLICT (source_kind,source_id,organization_id,external_department_id)"
                " DO UPDATE SET source_version=EXCLUDED.source_version,payload_digest=EXCLUDED.payload_digest"
            >>,
            [SourceId, OrgId, ExternalId, DeptId, maps:get(<<"version">>, Spec), digest(Spec), Kind]
        )
    ).

membership_tx(Conn, Source, OrgId, ExternalId) ->
    {Kind, SourceId} = enterprise_source_scope:parts(Source),
    one(
        elib_pg:query(
            Conn,
            <<
                "SELECT * FROM enterprise_directory_membership_source"
                " WHERE source_id=$1 AND source_kind=$4 AND organization_id=$2 AND external_user_id=$3 FOR UPDATE"
            >>,
            [SourceId, OrgId, ExternalId, Kind]
        ),
        not_found
    ).

%% @doc 由 membership_source 行重建 payload Spec（投影回写用）。
%%
%% P06 给 membership source 增了 role 列；但 00000320 之前写入的行其
%% payload_digest 计算时不含 role 键（旧 OA 不传 role）。投影/认领路径只有
%% 行数据、没有原始请求体，若无条件补 role 会算出不同 digest 并触发 00000177
%% 版本守卫/回写篡改来源 digest。因此按 digest 实测选择含/不含 role 的形态：
%% 与存储 digest 匹配的那一形就是当初的来源载荷形。
-spec membership_spec(map()) -> {ok, map()} | {error, source_version_conflict}.
membership_spec(Source) ->
    Base = #{
        <<"version">> => maps:get(<<"source_version">>, Source),
        <<"status">> => maps:get(<<"status">>, Source),
        <<"department_external_ids">> =>
            case maps:get(<<"department_external_ids">>, Source, <<"[]">>) of
                Json when is_binary(Json) -> jsone:decode(Json);
                List when is_list(List) -> List
            end
    },
    WithRole = Base#{<<"role">> => maps:get(<<"role">>, Source, <<"member">>)},
    Stored = maps:get(<<"payload_digest">>, Source, undefined),
    case digest(WithRole) =:= Stored of
        true ->
            {ok, WithRole};
        false ->
            case digest(Base) of
                Stored -> {ok, Base};
                _ -> {error, source_version_conflict}
            end
    end.

login_projections_tx(Conn, Source, ExternalId) ->
    {Kind, SourceId} = enterprise_source_scope:parts(Source),
    elib_pg:query(
        Conn,
        <<
            "SELECT m.*, CASE WHEN $3 = 'integration_system' THEN true ELSE "
            "(o.enabled AND (o.authorization_expires_at IS NULL "
            "OR o.authorization_expires_at>clock_timestamp())) END "
            "AS source_current FROM enterprise_directory_membership_source m "
            "JOIN enterprise_directory_organization_source o USING(source_kind,source_id,organization_id) "
            "WHERE m.source_id=$1 AND m.source_kind=$3 AND m.external_user_id=$2 AND m.status='active' "
            "AND m.projected_user_id IS NULL ORDER BY m.organization_id FOR UPDATE OF o,m"
        >>,
        [SourceId, ExternalId, Kind]
    ).

pending_projections_tx(Conn, Source, ExternalId) ->
    {Kind, SourceId} = enterprise_source_scope:parts(Source),
    elib_pg:query(
        Conn,
        <<
            "SELECT m.* FROM enterprise_directory_membership_source m"
            " JOIN enterprise_directory_organization_source o USING(source_kind,source_id,organization_id)"
            " WHERE m.source_id=$1 AND m.source_kind=$3 AND m.external_user_id=$2 "
            "AND (CASE WHEN $3 = 'integration_system' THEN true ELSE "
            "(o.enabled AND (o.authorization_expires_at IS NULL "
            "OR o.authorization_expires_at>clock_timestamp())) END)"
            " AND m.status='active' AND m.projected_user_id IS NULL"
            " ORDER BY m.organization_id FOR UPDATE OF o,m"
        >>,
        [SourceId, ExternalId, Kind]
    ).

save_membership_tx(Conn, Source, OrgId, ExternalId, Managed, UserId, Spec) ->
    {Kind, SourceId} = enterprise_source_scope:parts(Source),
    write(
        elib_pg:execute(
            Conn,
            <<
                "INSERT INTO enterprise_directory_membership_source"
                " (application_id,integration_system_id,organization_id,external_user_id,managed,source_version,payload_digest,status,"
                "projected_user_id,department_external_ids,role)"
                " VALUES (CASE WHEN $10::text='application' THEN $1::bigint ELSE NULL END,CASE WHEN $10='integration_system' THEN $1::bigint ELSE NULL END,$2,$3,$4,$5,$6,$7,$8,$9::jsonb,$11) ON CONFLICT (source_kind,source_id,organization_id,"
                "external_user_id)"
                " DO UPDATE SET managed=EXCLUDED.managed,source_version=EXCLUDED.source_version,"
                " suspension_member_version=CASE WHEN EXCLUDED.status='removed' THEN NULL"
                " ELSE enterprise_directory_membership_source.suspension_member_version END,"
                " offboarding_member_updated_at=CASE WHEN EXCLUDED.status='removed'"
                " THEN enterprise_directory_membership_source.offboarding_member_updated_at ELSE NULL END,"
                " payload_digest=EXCLUDED.payload_digest,status=EXCLUDED.status,"
                "projected_user_id=EXCLUDED.projected_user_id,"
                " department_external_ids=EXCLUDED.department_external_ids,"
                " role=EXCLUDED.role"
            >>,
            [
                SourceId,
                OrgId,
                ExternalId,
                Managed,
                maps:get(<<"version">>, Spec),
                digest(Spec),
                maps:get(<<"status">>, Spec),
                UserId,
                jsone:encode(maps:get(<<"department_external_ids">>, Spec)),
                Kind,
                maps:get(<<"role">>, Spec, <<"member">>)
            ]
        )
    ).

authorize_member_tx(Conn, Source, OrgId, UserId) ->
    {Kind, SourceId} = enterprise_source_scope:parts(Source),
    case
        one(
            elib_pg:query(
                Conn,
                <<
                    "SELECT m.external_user_id"
                    " FROM enterprise_directory_membership_source m"
                    " JOIN enterprise_directory_organization_source o USING(source_kind,source_id,organization_id)"
                    " JOIN enterprise_source_person p USING(source_kind,source_id,external_user_id)"
                    " WHERE m.source_id=$1 AND m.source_kind=$4 AND m.organization_id=$2 AND p.user_id=$3"
                    " AND m.managed AND o.enabled FOR UPDATE OF o,m"
                >>,
                [SourceId, OrgId, UserId, Kind]
            ),
            directory_membership_not_managed
        )
    of
        {ok, _} -> ok;
        Error -> Error
    end.

save_offboarding_tx(Conn, Source, OrgId, ExternalId, actual_removed) ->
    {Kind, SourceId} = enterprise_source_scope:parts(Source),
    write(
        elib_pg:execute(
            Conn,
            <<
                "UPDATE enterprise_directory_membership_source s"
                " SET offboarding_member_updated_at=m.updated_at FROM organization_member m"
                " WHERE s.source_id=$1 AND s.source_kind=$4 AND s.organization_id=$2 AND s.external_user_id=$3"
                " AND m.organization_id=s.organization_id AND m.user_id=s.projected_user_id"
                " AND m.status='removed' AND m.updated_at IS NOT NULL"
            >>,
            [SourceId, OrgId, ExternalId, Kind]
        )
    );
save_offboarding_tx(Conn, Source, OrgId, ExternalId, RemovedAt) ->
    {Kind, SourceId} = enterprise_source_scope:parts(Source),
    Params = [SourceId, OrgId, ExternalId, RemovedAt, Kind],
    write(
        elib_pg:execute(
            Conn,
            <<
                "UPDATE enterprise_directory_membership_source"
                " SET offboarding_member_updated_at=$4::timestamptz"
                " WHERE source_id=$1 AND source_kind=$5 AND organization_id=$2 AND external_user_id=$3"
            >>,
            Params
        )
    ).

%% D-05 写点 #4（role-aware 投影）+ 写点 #5（恢复后 grant 重导出）。
%% 成员行状态机与既有语义一致；角色收敛统一走 apply_source_role/6：
%%   * 来源 role=admin 且成员 active → grant 本源（member+NULL/来源形才升）；
%%   * 其余（member/removed）→ 撤本源 grant（member 行不动 role）；
%% 最后对 active 行 rederive：恢复任职时由其他来源的活跃 grant 重导出。
project_member_tx(Conn, Scope, OrgId, UserId, Status, Managed, PreviousSource, Role) ->
    case project_member_status_tx(Conn, OrgId, UserId, Status, Managed, PreviousSource) of
        {ok, _} = Ok ->
            project_member_role_tx(Conn, Scope, OrgId, UserId, Status, Role, Ok);
        {error, _} = Error ->
            Error
    end.

project_member_role_tx(Conn, Scope, OrgId, UserId, Status, Role, Ok) ->
    case apply_source_role(Conn, Scope, OrgId, UserId, Status, Role) of
        ok -> maybe_rederive_member(Conn, OrgId, UserId, Status, Ok);
        {error, _} = Error -> Error
    end.

maybe_rederive_member(Conn, OrgId, UserId, <<"active">>, Ok) ->
    case organization_member_role_repo:rederive_tx(Conn, OrgId, UserId) of
        {ok, _} -> Ok;
        {error, Reason} -> {error, Reason}
    end;
maybe_rederive_member(_Conn, _OrgId, _UserId, _Status, Ok) ->
    Ok.

apply_source_role(Conn, Scope, OrgId, UserId, Status, Role) ->
    {Kind, SourceId} = enterprise_source_scope:parts(Scope),
    case {Status, Role} of
        {<<"active">>, <<"admin">>} ->
            grant_source_admin(Conn, OrgId, UserId, Kind, SourceId);
        _ ->
            case
                organization_member_role_repo:revoke_tx(
                    Conn, OrgId, UserId, Kind, SourceId, <<"directory_sync">>
                )
            of
                {ok, _} -> ok;
                {error, Reason} -> {error, Reason}
            end
    end.

%% SEC-13：存量账号的 OA admin 提权走通知/审计；可选 C 时改为本地确认。
grant_source_admin(Conn, OrgId, UserId, Kind, SourceId) ->
    case enterprise_user_notice_repo:admin_requires_local_approval(Conn, UserId) of
        true ->
            enterprise_user_notice_repo:admin_approval_required_tx(
                Conn, OrgId, UserId, Kind, SourceId
            );
        false ->
            case
                organization_member_role_repo:grant_tx(
                    Conn, OrgId, UserId, Kind, SourceId, null
                )
            of
                {ok, granted} ->
                    enterprise_user_notice_repo:existing_admin_granted_tx(
                        Conn, OrgId, UserId, Kind, SourceId
                    );
                {ok, noop} ->
                    ok;
                {error, Reason} ->
                    {error, Reason}
            end
    end.

project_member_status_tx(Conn, OrgId, UserId, Status, Managed, PreviousSource) ->
    PreviousSourceStatus = maps:get(<<"status">>, PreviousSource, undefined),
    RemovedAt = maps:get(<<"offboarding_member_updated_at">>, PreviousSource, null),
    case
        organization_member_repo:find_for_update_tx(
            Conn,
            OrgId,
            UserId,
            <<
                "role,status,role_source_kind,"
                "(extract(epoch FROM updated_at)*1000000)::bigint AS member_version"
            >>
        )
    of
        {ok, #{
            <<"status">> := <<"suspended">>,
            <<"role">> := <<"member">>,
            <<"member_version">> := MemberVersion
        }} when Status =:= <<"removed">>, Managed ->
            case maps:get(<<"suspension_member_version">>, PreviousSource, null) of
                MemberVersion -> {ok, remove};
                _ -> {error, local_membership_conflict}
            end;
        {ok, #{<<"status">> := <<"suspended">>}} ->
            {error, local_membership_conflict};
        {error, not_found} when Status =:= <<"active">> ->
            %% 目录投影建行：归属必须保持 (NULL,NULL)（见 insert_projected_active_tx
            %% 注释——local 归属会永久阻断后续 OA admin 授予）。
            case organization_member_repo:insert_projected_active_tx(Conn, OrgId, UserId) of
                ok -> {ok, true};
                {error, Reason} -> {error, Reason}
            end;
        {error, not_found} ->
            {ok, Managed};
        {ok, #{<<"status">> := <<"active">>}} when Status =:= <<"active">> -> {ok, Managed};
        {ok, #{<<"role">> := <<"member">>, <<"status">> := <<"removed">>}} when
            Status =:= <<"active">>,
            Managed,
            PreviousSourceStatus =:= <<"removed">>,
            RemovedAt =/= null
        ->
            restore_removed_member(Conn, OrgId, UserId, <<"member">>, RemovedAt);
        {ok, #{
            <<"role">> := <<"admin">>,
            <<"status">> := <<"removed">>,
            <<"role_source_kind">> := SourceKind
        }} when
            Status =:= <<"active">>,
            Managed,
            PreviousSourceStatus =:= <<"removed">>,
            RemovedAt =/= null,
            SourceKind =/= <<"local">>
        ->
            %% D-05 恢复任职：被其他来源移除的 admin 行（归属仍为来源形/
            %% NULL）可由原来源恢复；local 归属保持 local_membership_conflict。
            %% 恢复后由 apply_source_role + rederive 继续收敛。
            restore_removed_member(Conn, OrgId, UserId, <<"admin">>, RemovedAt);
        {ok, #{<<"status">> := <<"removed">>}} when Status =:= <<"removed">> -> {ok, Managed};
        {ok, _} when Status =:= <<"removed">>, Managed -> {ok, remove};
        {ok, _} ->
            {error, local_membership_conflict};
        Error ->
            Error
    end.

restore_removed_member(Conn, OrgId, UserId, Role, RemovedAt) ->
    ok = msg_journal_organization_member_revision:prepare_change_tx(Conn, OrgId, UserId),
    case
        elib_pg:execute(
            Conn,
            <<
                "UPDATE organization_member SET status='active',"
                " updated_at=CURRENT_TIMESTAMP WHERE organization_id=$1 AND user_id=$2"
                " AND role=$4 AND status='removed' AND updated_at=$3::timestamptz"
            >>,
            [OrgId, UserId, RemovedAt, Role]
        )
    of
        {ok, 1} -> {ok, true};
        {error, Reason} -> {error, Reason};
        _ -> {error, local_membership_conflict}
    end.

department_members_tx(Conn, Source, OrgId, UserId, DeptIds) ->
    {Kind, SourceId} = enterprise_source_scope:parts(Source),
    case
        elib_pg:query(
            Conn,
            <<
                "SELECT department_id FROM enterprise_directory_department_member_source"
                " WHERE source_id=$1 AND source_kind=$4 AND organization_id=$2 AND user_id=$3 ORDER BY department_id FOR UPDATE"
            >>,
            [SourceId, OrgId, UserId, Kind]
        )
    of
        {ok, Rows} ->
            Existing = [maps:get(<<"department_id">>, Row) || Row <- Rows],
            reconcile_departments(Conn, Source, OrgId, UserId, Existing, DeptIds);
        Error ->
            Error
    end.

reconcile_departments(Conn, Source, OrgId, UserId, Existing, Desired) ->
    {Kind, SourceId} = enterprise_source_scope:parts(Source),
    SourceSystemId =
        case Kind of
            <<"integration_system">> -> SourceId;
            _ -> null
        end,
    lists:foreach(
        fun(DeptId) ->
            case
                organization_department_pg:delete_member_tx(Conn, DeptId, UserId, SourceSystemId)
            of
                {ok, removed} -> ok;
                {ok, not_present} -> ensure_no_admin(Conn, DeptId, UserId);
                {error, Reason} -> throw({abort_tx, Reason})
            end,
            {ok, _} = elib_pg:execute(
                Conn,
                <<
                    "DELETE FROM enterprise_directory_department_member_source"
                    " WHERE source_id=$1 AND source_kind=$4 AND department_id=$2 AND user_id=$3"
                >>,
                [SourceId, DeptId, UserId, Kind]
            )
        end,
        Existing -- Desired
    ),
    lists:foreach(
        fun(DeptId) ->
            case organization_department_pg:insert_member_tx(Conn, OrgId, DeptId, UserId, null) of
                {ok, _, added} ->
                    ok = write(
                        elib_pg:execute(
                            Conn,
                            <<
                                "INSERT INTO enterprise_directory_department_member_source"
                                " (application_id,integration_system_id,organization_id,department_id,user_id) VALUES (CASE WHEN $5::text='application' THEN $1::bigint ELSE NULL END,CASE WHEN $5='integration_system' THEN $1::bigint ELSE NULL END,$2,$3,$4)"
                                " ON CONFLICT (source_kind,source_id,department_id,user_id) DO UPDATE"
                                " SET organization_id=EXCLUDED.organization_id"
                            >>,
                            [SourceId, OrgId, DeptId, UserId, Kind]
                        )
                    );
                {ok, _, already_member} ->
                    ok;
                {error, Reason} ->
                    throw({abort_tx, Reason})
            end
        end,
        Desired
    ),
    ok.

ensure_no_admin(Conn, DeptId, UserId) ->
    case
        elib_pg:query(
            Conn,
            <<
                "SELECT user_id FROM organization_department_member"
                " WHERE department_id=$1 AND user_id=$2 AND is_admin FOR UPDATE"
            >>,
            [DeptId, UserId]
        )
    of
        {ok, []} -> ok;
        {ok, _} -> throw({abort_tx, local_department_admin_conflict});
        {error, Reason} -> throw({abort_tx, Reason})
    end.

retire_person_tx(Conn, Source, ExternalId) ->
    {Kind, SourceId} = enterprise_source_scope:parts(Source),
    case
        elib_pg:query(
            Conn,
            <<
                "SELECT organization_id FROM enterprise_directory_membership_source"
                " WHERE source_id=$1 AND source_kind=$3 AND external_user_id=$2 AND status='active'"
            >>,
            [SourceId, ExternalId, Kind]
        )
    of
        {ok, []} -> ok;
        {ok, _} -> {error, active_source_memberships};
        Error -> Error
    end.

digest(Spec) ->
    {ok, Digest} = enterprise_internal_idempotency:request_digest(
        <<"POST">>, <<"directory">>, Spec
    ),
    Digest.

one({ok, [Row]}, _) -> {ok, Row};
one({ok, []}, Reason) -> {error, Reason};
one({error, Reason}, _) -> {error, Reason}.

write({ok, 1}) -> ok;
write({error, Reason}) -> {error, Reason};
write(Other) -> {error, {unexpected_write_result, Other}}.

must(ok) -> ok;
must({ok, Value}) -> Value;
must({error, Reason}) -> throw({abort_tx, Reason}).
