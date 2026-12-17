-module(enterprise_directory_sync_logic).
-moduledoc "Directory-only incremental sync. Source organization rows are provisioned by trusted configuration; clients"
" cannot nominate an Owner or UID. sync/3 owns the transaction; sync_tx/4 requires its caller to rollback abort_tx"
" and run elib_pg commit actions. Explicit higher source versions may restore removed personnel under R20; retired"
" account bindings cannot be restored. Organization membership removal is recoverable.".
-export([sync/3, sync_tx/4, claim_and_project_tx/4, claim_login_tx/4, validate/1, version/2]).

%% Login proves an identity, not directory write authority. Keep unauthorized
%% memberships pending; only project memberships from a current trusted source.
claim_login_tx(
    Conn, #{source_kind := integration_system, source_id := SysId} = Ctx, ExternalId, UserId
) ->
    %% IMBOY_Internal_API_ROOT R05b/R07：系统源登录投影臂——签发方在环
    %% 校验换 authority_system_tx（system+key+binding pinned org），
    %% claim/projection 走 scope 通用入口。App 臂逐字保留。
    _ = must(
        enterprise_oa_login_repo:authority_system_tx(
            Conn, SysId, maps:get(credential_id, Ctx), maps:get(organization_id, Ctx)
        )
    ),
    Source = {<<"integration_system">>, SysId},
    Person = must(enterprise_source_person_repo:claim_tx(Conn, Source, ExternalId, UserId)),
    Sources = must(enterprise_directory_source_repo:login_projections_tx(Conn, Source, ExternalId)),
    Pending = claim_login_project(Conn, Ctx, ExternalId, Person, Sources, UserId),
    {ok, Person#{<<"projection_pending">> => Pending > 0}};
claim_login_tx(Conn, Ctx, ExternalId, UserId) ->
    AppId = maps:get(application_id, Ctx),
    _ = must(enterprise_oa_login_repo:authority_tx(Conn, AppId, maps:get(credential_id, Ctx))),
    Source = AppId,
    Person = must(enterprise_source_person_repo:claim_tx(Conn, Source, ExternalId, UserId)),
    Sources = must(enterprise_directory_source_repo:login_projections_tx(Conn, Source, ExternalId)),
    Pending = claim_login_project(Conn, Ctx, ExternalId, Person, Sources, UserId),
    {ok, Person#{<<"projection_pending">> => Pending > 0}}.

claim_login_project(Conn, Ctx, ExternalId, Person, Sources, UserId) ->
    lists:foldl(
        fun(Source, Count) ->
            case maps:get(<<"source_current">>, Source) of
                true -> ok;
                false -> fail(source_unavailable)
            end,
            TxCtx = Ctx#{organization_id => maps:get(<<"organization_id">>, Source)},
            case enterprise_directory_source_repo:authorize_tx(Conn, TxCtx) of
                {ok, _} ->
                    project_claim(Conn, Ctx, ExternalId, Person, Source),
                    %% T03 首次进入：投影成功后同事务补默认工作区成员
                    %% （缺失/已有行均 ok 跳过；失败 abort_tx 整体回滚认证写）。
                    ok = organization_first_entry_app:ensure_default_member_tx(
                        Conn, maps:get(<<"organization_id">>, Source), UserId
                    ),
                    Count;
                {error, organization_boundary_violation} ->
                    Count + 1;
                {error, Reason} ->
                    fail(Reason)
            end
        end,
        0,
        Sources
    ).

claim_and_project_tx(
    Conn, #{source_kind := integration_system, source_id := SysId} = Ctx, ExternalId, UserId
) ->
    _ = must(enterprise_directory_source_repo:lock_source_tx(Conn, Ctx)),
    Source = {<<"integration_system">>, SysId},
    Person = must(enterprise_source_person_repo:claim_tx(Conn, Source, ExternalId, UserId)),
    Sources = must(
        enterprise_directory_source_repo:pending_projections_tx(Conn, Source, ExternalId)
    ),
    lists:foreach(
        fun(Projection) ->
            project_claim(Conn, Ctx, ExternalId, Person, Projection),
            ok = organization_first_entry_app:ensure_default_member_tx(
                Conn, maps:get(<<"organization_id">>, Projection), UserId
            )
        end,
        Sources
    ),
    {ok, Person};
claim_and_project_tx(Conn, Ctx, ExternalId, UserId) ->
    _ = must(enterprise_directory_source_repo:lock_source_tx(Conn, Ctx)),
    AppId = maps:get(application_id, Ctx),
    Person = must(enterprise_source_person_repo:claim_tx(Conn, AppId, ExternalId, UserId)),
    Sources = must(
        enterprise_directory_source_repo:pending_projections_tx(Conn, AppId, ExternalId)
    ),
    lists:foreach(
        fun(Source) ->
            project_claim(Conn, Ctx, ExternalId, Person, Source),
            %% T03 首次进入：投影成功后同事务补默认工作区成员（对称挂点）。
            ok = organization_first_entry_app:ensure_default_member_tx(
                Conn, maps:get(<<"organization_id">>, Source), UserId
            )
        end,
        Sources
    ),
    {ok, Person}.

project_claim(Conn, Ctx, ExternalId, Person, Source) ->
    OrgId = maps:get(<<"organization_id">>, Source),
    TxCtx = Ctx#{organization_id => OrgId},
    _ = must(enterprise_directory_source_repo:authorize_tx(Conn, TxCtx)),
    _ = organization(Conn, Source, #{}),
    %% 由行重建 payload Spec（含/不含 role 的形态按存储 digest 实测选择；
    %% P06 前写入的行 digest 不含 role 键，见 membership_spec/1）。
    Spec = must(enterprise_directory_source_repo:membership_spec(Source)),
    must(
        case version(Source, Spec) of
            replay -> ok;
            Other -> {error, {invalid_pending_projection, Other}}
        end
    ),
    save_projection(Conn, TxCtx, ExternalId, Person, Source, Spec),
    _ = must(
        enterprise_audit_event_repo:append_tx(Conn, OrgId, #{
            resource_type => <<"directory_sync">>,
            resource_id => OrgId,
            action => <<"directory.claim_projected">>,
            actor_role => claim_actor_role(Ctx),
            detail => claim_audit_detail(Ctx, Person)
        })
    ),
    _ = must(enterprise_directory_source_repo:authorize_tx(Conn, TxCtx)),
    ok.

claim_actor_role(#{source_kind := integration_system}) -> <<"enterprise_integration_system">>;
claim_actor_role(_) -> <<"directory_source">>.

claim_audit_detail(#{source_kind := integration_system} = Ctx, Person) ->
    #{
        <<"integration_system_id">> => maps:get(source_id, Ctx),
        <<"user_id">> => maps:get(<<"user_id">>, Person)
    };
claim_audit_detail(Ctx, Person) ->
    #{
        <<"application_id">> => maps:get(application_id, Ctx),
        <<"user_id">> => maps:get(<<"user_id">>, Person)
    }.

sync(Ctx, Key, Body) ->
    case validate(Body) of
        ok -> elib_pg:with_tx(fun(Conn) -> sync_tx(Conn, Ctx, Key, Body) end);
        Error -> Error
    end.

sync_tx(Conn, Ctx0, Key, Body) ->
    ok = enterprise_internal_idempotency:serialize_tx(Conn, Ctx0, Key),
    must(validate(Body)),
    %% D-04：域感知预检必须在 admit/锁之前、且以显式 400 拒绝（不能只靠 DB
    %% CHECK —— 23514 会变成 500/静默失败）。
    precheck_role(Ctx0, Body),
    require_admin_change_source(Ctx0, Body),
    case enterprise_internal_idempotency:valid_key(Key) of
        true -> ok;
        false -> fail(invalid_idempotency_key)
    end,
    Ctx = admit(Conn, Ctx0, Body),
    Locked = must(enterprise_directory_source_repo:lock_source_tx(Conn, Ctx)),
    Scope = enterprise_source_scope:from_context(Ctx),
    OrgSpec = maps:get(<<"organization">>, Body),
    ExternalId = maps:get(<<"external_id">>, OrgSpec),
    Source = must(enterprise_directory_source_repo:organization_tx(Conn, Scope, ExternalId)),
    Org = sync_organization(Conn, Ctx, Locked, Source, OrgSpec),
    OrgId = maps:get(<<"id">>, Org),
    TxCtx = Ctx#{organization_id => OrgId},
    _ = must(enterprise_directory_source_repo:authorize_tx(Conn, TxCtx)),
    Digest = must(
        enterprise_internal_idempotency:request_digest(
            <<"POST">>, <<"/api/internal/v1/directory/sync">>, Body
        )
    ),
    case enterprise_internal_idempotency:begin_tx(Conn, TxCtx, <<"directory_sync">>, Key, Digest) of
        {ok, replay, Snapshot} -> {ok, replay, Snapshot};
        {ok, pending} -> fail(idempotency_pending);
        {error, Reason} -> fail(Reason);
        {ok, inserted} -> apply_sync(Conn, TxCtx, Key, Body, Source, Org)
    end.

sync_organization(
    _,
    #{source_kind := integration_system, organization_id := OrgId},
    #{<<"id">> := OrgId} = Org,
    #{<<"organization_id">> := OrgId},
    _
) ->
    Org;
sync_organization(_, #{source_kind := integration_system}, _, _, _) ->
    fail(organization_boundary_violation);
sync_organization(Conn, Ctx, _, #{<<"organization_id">> := null} = Source, Spec) ->
    bootstrap_organization(Conn, Ctx, Source, Spec);
sync_organization(Conn, _, _, Source, Spec) ->
    organization(Conn, Source, Spec).

bootstrap_organization(Conn, Ctx, Source, Spec) ->
    Org = must(enterprise_directory_source_repo:bootstrap_tx(Conn, Ctx, Source, Spec)),
    OrgId = maps:get(<<"id">>, Org),
    _ = must(
        enterprise_audit_event_repo:append_tx(Conn, OrgId, #{
            resource_type => <<"directory_sync">>,
            resource_id => OrgId,
            action => <<"directory.bootstrapped">>,
            actor_role => <<"directory_source">>,
            detail => #{
                <<"application_id">> => maps:get(application_id, Ctx),
                <<"credential_id">> => maps:get(credential_id, Ctx),
                <<"confirmed_owner_user_id">> => maps:get(<<"owner_id">>, Org)
            }
        })
    ),
    Org.

%% BE17 Strategy-A admission (ADR-000-14 F-3). An org-less ibs_ Ctx means the
%% auth chain's bootstrap policy found NO binding for the header external org
%% id. The body external id must equal the header byte-for-byte (SD-01), the
%% credential must still be live, and then either the source is adopted (its
%% binding is boundary-re-checked by the ordinary lock/authorize path) or the
%% single-tx first-sync bootstrap runs: organization(pending_claim) + binding
%% (org pinned, enabled) + directory source. Existing-but-unusable bindings
%% never reach this function (the auth chain already denied them).
admit(Conn, #{external_organization_id := HeaderExt} = Ctx, Body) ->
    OrgSpec = maps:get(<<"organization">>, Body),
    ExternalId = maps:get(<<"external_id">>, OrgSpec),
    case HeaderExt =:= ExternalId of
        false ->
            fail(organization_boundary_violation);
        true ->
            _ = must(
                enterprise_integration_org_binding_repo:lock_live_credential_tx(
                    Conn, maps:get(source_id, Ctx), maps:get(credential_id, Ctx)
                )
            ),
            Scope = enterprise_source_scope:from_context(Ctx),
            case enterprise_directory_source_repo:organization_tx(Conn, Scope, ExternalId) of
                {ok, #{<<"organization_id">> := OrgId}} when is_integer(OrgId) ->
                    Ctx#{organization_id => OrgId};
                {ok, #{<<"organization_id">> := null}} ->
                    fail(organization_boundary_violation);
                {error, directory_source_not_configured} ->
                    bootstrap_integration_org(Conn, Ctx, OrgSpec, ExternalId);
                {error, Reason} ->
                    fail(Reason)
            end
    end;
admit(_Conn, Ctx, _Body) ->
    Ctx.

bootstrap_integration_org(Conn, Ctx, OrgSpec, ExternalId) ->
    Org = must(
        enterprise_directory_source_repo:integration_bootstrap_tx(Conn, Ctx, OrgSpec, ExternalId)
    ),
    OrgId = maps:get(<<"id">>, Org),
    _ = must(
        enterprise_audit_event_repo:append_tx(Conn, OrgId, #{
            resource_type => <<"directory_sync">>,
            resource_id => OrgId,
            action => <<"directory.integration_bootstrapped">>,
            actor_role => <<"enterprise_integration_system">>,
            detail =>
                (enterprise_internal_auth:audit_detail(Ctx))#{
                    <<"credential_id">> => maps:get(credential_id, Ctx),
                    <<"external_organization_id">> => ExternalId,
                    <<"owner_marker">> =>
                        maps:get(<<"owner_external_user_id">>, OrgSpec, null),
                    <<"claim_status">> => <<"pending_claim">>
                }
        })
    ),
    Ctx#{organization_id => OrgId}.

organization(Conn, #{<<"organization_id">> := OrgId}, _) ->
    case must(organization_repo:find_for_update_tx(Conn, OrgId)) of
        #{<<"status">> := <<"active">>} = Org -> Org;
        _ -> fail(organization_not_active)
    end.

prepare_application_mapping(_, _, #{<<"organization_id">> := Org}, Org) ->
    ok;
prepare_application_mapping(Conn, #{source_kind := application, source_id := App}, _, _) ->
    must(enterprise_application_directory_revision:prepare_tx(Conn, App));
prepare_application_mapping(Conn, #{application_id := App}, _, _) when is_integer(App), App > 0 ->
    must(enterprise_application_directory_revision:prepare_tx(Conn, App));
prepare_application_mapping(_, _, _, _) ->
    ok.

apply_sync(Conn, Ctx, Key, Body, Source, Org) ->
    Scope = enterprise_source_scope:from_context(Ctx),
    OrgId = maps:get(organization_id, Ctx),
    Spec = maps:get(<<"organization">>, Body),
    case version(Source, Spec) of
        replay ->
            ok;
        advance ->
            ok = prepare_application_mapping(Conn, Ctx, Source, OrgId),
            ok = update_org_name(Conn, Ctx, OrgId, Spec),
            must(
                enterprise_directory_source_repo:save_organization_tx(
                    Conn, Scope, maps:get(<<"external_id">>, Spec), OrgId, Spec
                )
            );
        {error, Reason} ->
            fail(Reason)
    end,
    Departments = maps:get(<<"departments">>, Body),
    lists:foreach(
        fun(Dept) -> department(Conn, Scope, OrgId, Dept) end,
        order_departments([
            Dept
         || Dept <- Departments, maps:get(<<"status">>, Dept) =:= <<"active">>
        ])
    ),
    %% Person identity spans this source's organizations. Consistent lock
    %% order across their sync batches avoids AB/BA on overlapping people.
    People = lists:keysort(1, [
        {maps:get(<<"external_user_id">>, Person), Person}
     || Person <- maps:get(<<"persons">>, Body)
    ]),
    lists:foreach(fun({_, Person}) -> person(Conn, Ctx, Person) end, People),
    lists:foreach(
        fun(Dept) -> department(Conn, Scope, OrgId, Dept) end,
        lists:reverse(
            order_departments([
                Dept
             || Dept <- Departments,
                maps:get(<<"status">>, Dept) =:= <<"removed">>
            ])
        )
    ),
    Changes = maps:get(<<"department_admin_changes">>, Body, []),
    lists:foreach(
        fun(Change) -> apply_admin_change(Conn, Scope, OrgId, Change) end, lists:sort(Changes)
    ),
    Response = jsone:encode(#{<<"organization_id">> => OrgId, <<"synced">> => true}),
    _ = must(
        enterprise_audit_event_repo:append_tx(Conn, OrgId, #{
            resource_type => <<"directory_sync">>,
            resource_id => OrgId,
            action => <<"directory.synced">>,
            actor_role => sync_actor(Ctx),
            detail => sync_audit_detail(Ctx, Body)
        })
    ),
    _ = must(enterprise_directory_source_repo:authorize_tx(Conn, Ctx)),
    must(
        enterprise_internal_idempotency:complete_tx(
            Conn, Ctx, <<"directory_sync">>, Key, maps:get(<<"id">>, Org), 200, Response
        )
    ),
    {ok, applied, #{resource_id => OrgId, response_code => 200, response_body => Response}}.

apply_admin_change(Conn, Scope, OrgId, #{
    <<"department_external_id">> := DeptExt,
    <<"external_user_id">> := UserExt,
    <<"is_admin">> := Flag
}) ->
    #{<<"department_id">> := DeptId} = must(
        enterprise_directory_source_repo:department_tx(Conn, Scope, OrgId, DeptExt)
    ),
    case must(enterprise_directory_source_repo:membership_tx(Conn, Scope, OrgId, UserExt)) of
        #{<<"status">> := <<"active">>, <<"projected_user_id">> := UserId} when
            is_integer(UserId)
        ->
            set_source_admin(Conn, Scope, OrgId, DeptId, UserId, Flag);
        _ ->
            fail(resource_conflict)
    end.

set_source_admin(Conn, {<<"integration_system">>, SystemId}, OrgId, DeptId, UserId, Flag) ->
    case
        must(
            organization_department_pg:set_source_admin_tx(
                Conn, OrgId, DeptId, UserId, SystemId, Flag
            )
        )
    of
        unchanged ->
            ok;
        changed ->
            _ = must(
                enterprise_audit_event_repo:append_tx(Conn, OrgId, #{
                    resource_type => <<"department_admin">>,
                    resource_id => DeptId,
                    actor_role => <<"enterprise_integration_system">>,
                    action => <<"department_admin.changed">>,
                    detail => #{
                        <<"system_id">> => SystemId, <<"user_id">> => UserId, <<"is_admin">> => Flag
                    }
                })
            ),
            ok
    end.

require_admin_change_source(#{source_kind := integration_system}, _) ->
    ok;
require_admin_change_source(_, #{<<"department_admin_changes">> := [_ | _]}) ->
    fail(directory_only_application_required);
require_admin_change_source(_, _) ->
    ok.

update_org_name(_, #{source_kind := integration_system}, _, _) ->
    %% System labels are imported source data and do not overwrite the shared
    %% local organization name when multiple systems bind the same organization.
    ok;
update_org_name(Conn, _, OrgId, Spec) ->
    _ = must(organization_repo:update_tx(Conn, OrgId, maps:get(<<"name">>, Spec), null, null)),
    ok.

sync_actor(#{source_kind := integration_system}) -> <<"enterprise_integration_system">>;
sync_actor(_) -> <<"directory_source">>.

sync_audit_detail(Ctx, Body) ->
    Base = (enterprise_internal_auth:audit_detail(Ctx))#{
        <<"credential_id">> => maps:get(credential_id, Ctx),
        <<"request_digest">> => digest(Body),
        <<"correlation_id">> => maps:get(correlation_id, Ctx, null)
    },
    case maps:find(application_id, Ctx) of
        {ok, AppId} -> Base#{<<"application_id">> => AppId};
        error -> Base
    end.

order_departments([]) ->
    [];
order_departments(Departments) ->
    ExternalIds = [maps:get(<<"external_id">>, Dept) || Dept <- Departments],
    {Ready, Pending} = lists:partition(
        fun(Dept) ->
            not lists:member(maps:get(<<"parent_external_id">>, Dept), ExternalIds)
        end,
        Departments
    ),
    case Ready of
        [] -> fail(cycle);
        _ -> Ready ++ order_departments(Pending)
    end.

department(Conn, Scope, OrgId, Spec) ->
    ExternalId = maps:get(<<"external_id">>, Spec),
    Existing = enterprise_directory_source_repo:department_tx(Conn, Scope, OrgId, ExternalId),
    case Existing of
        {error, not_found} ->
            create_department(Conn, Scope, OrgId, Spec);
        {ok, Source} ->
            case version(Source, Spec) of
                replay -> ok;
                advance -> update_department(Conn, Scope, OrgId, Source, Spec);
                {error, Reason} -> fail(Reason)
            end;
        {error, Reason} ->
            fail(Reason)
    end.

create_department(Conn, Scope, OrgId, #{<<"status">> := <<"active">>} = Spec) ->
    ParentId = parent(Conn, Scope, OrgId, maps:get(<<"parent_external_id">>, Spec)),
    Dept = must(
        organization_department_pg:insert_department_tx(
            Conn,
            OrgId,
            ParentId,
            maps:get(<<"name">>, Spec),
            null,
            fun() -> elib_tsid:generate(organization_department) end
        )
    ),
    must(
        enterprise_directory_source_repo:save_department_tx(
            Conn,
            Scope,
            OrgId,
            maps:get(<<"external_id">>, Spec),
            maps:get(id, Dept),
            Spec
        )
    );
create_department(_, _, _, _) ->
    fail(department_not_found).

update_department(Conn, Scope, OrgId, Source, Spec) ->
    DeptId = maps:get(<<"department_id">>, Source),
    Dept = must(organization_department_pg:fetch_department_tx(Conn, OrgId, DeptId)),
    apply_department(Conn, Scope, OrgId, Dept, Spec),
    must(
        enterprise_directory_source_repo:save_department_tx(
            Conn,
            Scope,
            OrgId,
            maps:get(<<"external_id">>, Spec),
            DeptId,
            Spec
        )
    ).

apply_department(Conn, Scope, OrgId, Dept, #{<<"status">> := <<"active">>} = Spec) ->
    DeptId = maps:get(id, Dept),
    ParentId = parent(Conn, Scope, OrgId, maps:get(<<"parent_external_id">>, Spec)),
    case maps:get(status, Dept) of
        active ->
            update_active_department(Conn, OrgId, Dept, ParentId, Spec);
        archived ->
            must(
                enterprise_directory_source_repo:restore_department_tx(
                    Conn, OrgId, DeptId, ParentId, maps:get(<<"name">>, Spec)
                )
            )
    end;
apply_department(Conn, _, OrgId, Dept, _) ->
    must(enterprise_directory_source_repo:archive_department_tx(Conn, OrgId, maps:get(id, Dept))).

update_active_department(Conn, OrgId, Dept, ParentId, Spec) ->
    DeptId = maps:get(id, Dept),
    _ = must(
        organization_department_pg:move_in_tx(
            Conn,
            OrgId,
            DeptId,
            ParentId,
            null,
            maps:get(version, Dept)
        )
    ),
    Updated = must(organization_department_pg:fetch_department_tx(Conn, OrgId, DeptId)),
    must(
        organization_department_pg:update_name_tx(
            Conn,
            OrgId,
            DeptId,
            maps:get(<<"name">>, Spec),
            null,
            maps:get(version, Updated)
        )
    ).

parent(_, _, _, null) ->
    null;
parent(Conn, Scope, OrgId, ExternalId) ->
    Source = must(enterprise_directory_source_repo:department_tx(Conn, Scope, OrgId, ExternalId)),
    DeptId = maps:get(<<"department_id">>, Source),
    case must(organization_department_pg:fetch_department_tx(Conn, OrgId, DeptId)) of
        #{status := active} -> DeptId;
        _ -> fail(department_archived)
    end.

person(Conn, Ctx, Spec) ->
    Scope = enterprise_source_scope:from_context(Ctx),
    ExternalId = maps:get(<<"external_user_id">>, Spec),
    Membership = maps:get(<<"membership">>, Spec),
    SourceStatus = maps:get(<<"source_status">>, Spec),
    case SourceStatus of
        <<"removed">> ->
            case maps:get(<<"status">>, Membership) of
                <<"removed">> -> ok;
                _ -> fail(invalid_source_membership_status)
            end;
        _ ->
            ok
    end,
    Person =
        case {SourceStatus, enterprise_source_person_repo:find_tx(Conn, Scope, ExternalId)} of
            {<<"removed">>, {ok, Existing}} ->
                Existing;
            {_, {error, Reason}} when Reason =/= not_found -> fail(Reason);
            _ ->
                must(
                    enterprise_source_person_repo:sync_tx(
                        Conn,
                        Scope,
                        ExternalId,
                        maps:get(<<"display_name">>, Spec),
                        SourceStatus,
                        maps:get(<<"source_version">>, Spec)
                    )
                )
        end,
    membership(Conn, Ctx, ExternalId, Person, Membership),
    case SourceStatus of
        <<"removed">> ->
            must(enterprise_directory_source_repo:retire_person_tx(Conn, Scope, ExternalId)),
            _ = must(
                enterprise_source_person_repo:sync_tx(
                    Conn,
                    Scope,
                    ExternalId,
                    maps:get(<<"display_name">>, Spec),
                    SourceStatus,
                    maps:get(<<"source_version">>, Spec)
                )
            );
        _ ->
            ok
    end.

membership(Conn, Ctx, ExternalId, Person, Spec) ->
    Scope = enterprise_source_scope:from_context(Ctx),
    OrgId = maps:get(organization_id, Ctx),
    Existing = enterprise_directory_source_repo:membership_tx(Conn, Scope, OrgId, ExternalId),
    Source =
        case Existing of
            {error, not_found} ->
                #{
                    <<"source_version">> => 0,
                    <<"managed">> => false,
                    <<"projected_user_id">> => null
                };
            _ ->
                must(Existing)
        end,
    case version(Source, Spec) of
        replay ->
            case
                {maps:get(<<"projected_user_id">>, Source, null), maps:get(<<"user_id">>, Person)}
            of
                {null, UserId} when is_integer(UserId) ->
                    save_projection(Conn, Ctx, ExternalId, Person, Source, Spec);
                _ ->
                    ok
            end;
        {error, Reason} ->
            fail(Reason);
        advance ->
            save_projection(Conn, Ctx, ExternalId, Person, Source, Spec)
    end.

save_projection(Conn, Ctx, ExternalId, Person, Source, Spec) ->
    {Managed, RemovedAt} = project_membership(Conn, Ctx, Person, Source, Spec),
    must(
        enterprise_directory_source_repo:save_membership_tx(
            Conn,
            enterprise_source_scope:from_context(Ctx),
            maps:get(organization_id, Ctx),
            ExternalId,
            Managed,
            maps:get(<<"user_id">>, Person),
            Spec
        )
    ),
    must(
        enterprise_directory_source_repo:save_offboarding_tx(
            Conn,
            enterprise_source_scope:from_context(Ctx),
            maps:get(organization_id, Ctx),
            ExternalId,
            RemovedAt
        )
    ).

project_membership(_, _, #{<<"user_id">> := null}, Source, _) ->
    {maps:get(<<"managed">>, Source), null};
project_membership(Conn, Ctx, #{<<"user_id">> := UserId}, Source, Spec) ->
    OrgId = maps:get(organization_id, Ctx),
    Scope = enterprise_source_scope:from_context(Ctx),
    Status = maps:get(<<"status">>, Spec),
    Managed = maps:get(<<"managed">>, Source),
    case
        must(
            enterprise_directory_source_repo:project_member_tx(
                Conn,
                Scope,
                OrgId,
                UserId,
                Status,
                Managed,
                Source,
                maps:get(<<"role">>, Spec, <<"member">>)
            )
        )
    of
        remove ->
            must(enterprise_directory_member_repo:ensure_unshared_tx(Conn, Scope, OrgId, UserId)),
            must(
                enterprise_directory_source_repo:department_members_tx(
                    Conn, Scope, OrgId, UserId, []
                )
            ),
            _ = must(organization_member_logic:directory_remove_tx(Conn, Ctx, OrgId, UserId)),
            {Managed, actual_removed};
        NewManaged ->
            DeptIds = [
                parent(Conn, Scope, OrgId, ExternalDept)
             || ExternalDept <- maps:get(<<"department_external_ids">>, Spec)
            ],
            must(
                enterprise_directory_source_repo:department_members_tx(
                    Conn, Scope, OrgId, UserId, DeptIds
                )
            ),
            RemovedAt =
                case {Status, maps:get(<<"status">>, Source, undefined)} of
                    {<<"removed">>, <<"removed">>} ->
                        maps:get(<<"offboarding_member_updated_at">>, Source, null);
                    _ ->
                        null
                end,
            {NewManaged, RemovedAt}
    end.

version(#{<<"source_version">> := Current} = Source, Spec) ->
    Incoming = maps:get(<<"version">>, Spec),
    case true of
        _ when Incoming > Current ->
            advance;
        _ when Incoming < Current ->
            {error, stale_source_version};
        _ ->
            case maps:get(<<"payload_digest">>, Source, null) =:= digest(Spec) of
                true -> replay;
                false -> {error, source_version_conflict}
            end
    end.

validate(Body) ->
    try
        keys(maps:remove(<<"department_admin_changes">>, Body), [
            <<"organization">>, <<"departments">>, <<"persons">>
        ]),
        Changes = maps:get(<<"department_admin_changes">>, Body, []),
        bounded(Changes),
        unique(lists:map(fun valid_admin_change/1, Changes)),
        Org = maps:get(<<"organization">>, Body),
        validate_org(Org, Body),
        Departments = maps:get(<<"departments">>, Body),
        Persons = maps:get(<<"persons">>, Body),
        bounded(Departments),
        bounded(Persons),
        lists:foreach(fun valid_department/1, Departments),
        lists:foreach(fun valid_person/1, Persons),
        unique([maps:get(<<"external_id">>, Dept) || Dept <- Departments]),
        unique([maps:get(<<"external_user_id">>, Person) || Person <- Persons]),
        ok
    catch
        _:_ -> {error, invalid_request}
    end.

valid_admin_change(Change) ->
    keys(Change, [<<"department_external_id">>, <<"external_user_id">>, <<"is_admin">>]),
    Dept = maps:get(<<"department_external_id">>, Change),
    User = maps:get(<<"external_user_id">>, Change),
    text(Dept, 256),
    text(User, 256),
    true = is_boolean(maps:get(<<"is_admin">>, Change)),
    {Dept, User}.

valid_department(Dept) ->
    keys(Dept, [
        <<"external_id">>, <<"parent_external_id">>, <<"name">>, <<"version">>, <<"status">>
    ]),
    text(maps:get(<<"external_id">>, Dept), 256),
    text(maps:get(<<"name">>, Dept), 128),
    positive(maps:get(<<"version">>, Dept)),
    status(maps:get(<<"status">>, Dept)),
    case maps:get(<<"parent_external_id">>, Dept) of
        null -> ok;
        Parent -> text(Parent, 256)
    end.

valid_person(Person) ->
    keys(Person, [
        <<"external_user_id">>,
        <<"display_name">>,
        <<"source_status">>,
        <<"source_version">>,
        <<"membership">>
    ]),
    text(maps:get(<<"external_user_id">>, Person), 256),
    text(maps:get(<<"display_name">>, Person), 128),
    positive(maps:get(<<"source_version">>, Person)),
    status(maps:get(<<"source_status">>, Person)),
    Membership = maps:get(<<"membership">>, Person),
    %% P06/D-11：membership.role 可选（member|admin，缺省 member）；
    %% 键集合精确校验——带 role 与不带 role 都是合法形态（digest 随形态）。
    BaseKeys = [<<"version">>, <<"status">>, <<"department_external_ids">>],
    case maps:is_key(<<"role">>, Membership) of
        true ->
            keys(Membership, [<<"role">> | BaseKeys]),
            role(maps:get(<<"role">>, Membership));
        false ->
            keys(Membership, BaseKeys)
    end,
    positive(maps:get(<<"version">>, Membership)),
    status(maps:get(<<"status">>, Membership)),
    Depts = maps:get(<<"department_external_ids">>, Membership),
    bounded(Depts),
    lists:foreach(fun(Dept) -> text(Dept, 256) end, Depts),
    unique(Depts),
    true = maps:get(<<"status">>, Membership) =:= <<"active">> orelse Depts =:= [].

%% BE17 F-4: owner_external_user_id is an OPTIONAL source-declared owner
%% marker inside the directory version; when present it must reference a
%% person external id carried by the same payload (the claim evidence
%% mapping needs a source person row to exist).
validate_org(Org, Body) ->
    Required = [<<"external_id">>, <<"name">>, <<"version">>],
    case maps:is_key(<<"owner_external_user_id">>, Org) of
        true -> keys(Org, [<<"owner_external_user_id">> | Required]);
        false -> keys(Org, Required)
    end,
    text(maps:get(<<"external_id">>, Org), 256),
    text(maps:get(<<"name">>, Org), 200),
    positive(maps:get(<<"version">>, Org)),
    case maps:get(<<"owner_external_user_id">>, Org, null) of
        null ->
            ok;
        Marker ->
            text(Marker, 256),
            Persons = maps:get(<<"persons">>, Body),
            true = lists:member(Marker, [
                maps:get(<<"external_user_id">>, Person)
             || Person <- Persons
            ])
    end.

keys(Map, Keys) -> true = is_map(Map) andalso lists:sort(maps:keys(Map)) =:= lists:sort(Keys).
text(Value, Max) ->
    true = is_binary(Value) andalso byte_size(Value) > 0 andalso byte_size(Value) =< Max,
    true = is_list(unicode:characters_to_list(Value)).
positive(Value) -> true = is_integer(Value) andalso Value > 0 andalso Value =< 9223372036854775807.
status(Value) -> true = Value =:= <<"active">> orelse Value =:= <<"removed">>.
role(Value) -> true = Value =:= <<"member">> orelse Value =:= <<"admin">>.

%% D-04 凭证域权限隔离：application 域一律不得授 admin；显式 400
%% invalid_request（fail → abort_tx → handler sync_error(invalid_request)）。
%% integration_system（ibs_）域可授 admin（D-11），owner 语义两域均已在
%% validate/1 被 role/1 拒绝（只认 member|admin）。
precheck_role(#{source_kind := application}, Body) ->
    case
        lists:any(
            fun(Person) ->
                maps:get(
                    <<"role">>, maps:get(<<"membership">>, Person), <<"member">>
                ) =:= <<"admin">>
            end,
            maps:get(<<"persons">>, Body)
        )
    of
        true -> fail(invalid_request);
        false -> ok
    end;
precheck_role(_, _) ->
    ok.
bounded(List) -> true = is_list(List) andalso length(List) =< 100.
unique(List) -> true = length(List) =:= length(lists:usort(List)).
digest(Spec) ->
    must(enterprise_internal_idempotency:request_digest(<<"POST">>, <<"directory">>, Spec)).
must(ok) -> ok;
must({ok, Value}) -> Value;
must({error, Reason}) -> fail(Reason).
fail(Reason) -> throw({abort_tx, Reason}).
