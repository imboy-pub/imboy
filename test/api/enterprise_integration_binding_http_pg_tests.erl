-module(enterprise_integration_binding_http_pg_tests).
-export([department_admin_wiring/1, workspace_membership_wiring/1]).

-include_lib("eunit/include/eunit.hrl").
-include_lib("epgsql/include/epgsql.hrl").

-define(INTERNAL, <<"/api/internal/v1/integration/bindings">>).
-define(ADMIN, <<"/api/adm/enterprise/integration/bindings">>).
-define(ADM_ID, 983820).

binding_http_test_() ->
    {timeout, 900,
        {setup, fun intbe02_http_support:setup_all/0, fun teardown/1, fun(State) ->
            [
                ?_test(directory_migration_backfill(State)),
                ?_test(replay_ttl(State)),
                ?_test(lifecycle(State)),
                ?_test(disable_revokes_source_grants(State)),
                ?_test(source_topology(State)),
                ?_test(directory_sources(State)),
                ?_test(announcement_targets(State)),
                ?_test(workspace_membership_wiring(State))
            ]
        end}}.

announcement_targets(#{conn := C} = S) ->
    {System, _, _} = system(C, <<"t08-announcement-config">>),
    Org = intbe02_http_support:fixture(org_a, S),
    ok = intbe02_http_support:sql_exec(
        C,
        <<
            "INSERT INTO enterprise_integration_org_binding"
            " (system_id,external_organization_id,organization_id,enabled)"
            " VALUES($1,'t08-announcement-org',$2,true)"
        >>,
        [System, Org]
    ),
    Path = iolist_to_binary([
        "/api/adm/enterprise/integration/systems/",
        integer_to_binary(System),
        "/organizations/",
        integer_to_binary(Org),
        "/announcement-targets"
    ]),
    Admin = admin_headers(C),
    CandidatePath = <<Path/binary, "?candidate_type=group&page=1&size=10">>,
    Candidate = intbe02_http_support:fixture(grp_human, S),
    Foreign = intbe02_http_support:fixture(grp_b, S),
    #{<<"code">> := 0, <<"payload">> := #{<<"items">> := Candidates}} =
        admin_response(S, <<"GET">>, CandidatePath, <<>>, Admin),
    ?assert(lists:any(fun(#{<<"id">> := Id}) -> Id =:= Candidate end, Candidates)),
    ?assertNot(lists:any(fun(#{<<"id">> := Id}) -> Id =:= Foreign end, Candidates)),
    ?assertNotEqual(0, admin_code(S, <<"GET">>, CandidatePath, <<>>, #{})),
    ?assertNotEqual(0, admin_code(S, <<"GET">>, Path, <<>>, #{})),
    #{
        <<"code">> := 0,
        <<"payload">> := #{<<"configuration_version">> := Version, <<"targets">> := []}
    } =
        admin_response(S, <<"GET">>, Path, <<>>, Admin),
    Replace = #{
        <<"expected_version">> => Version,
        <<"targets">> => [#{<<"type">> => <<"organization">>, <<"id">> => integer_to_binary(Org)}]
    },
    ?assertNotEqual(0, admin_code(S, <<"POST">>, Path, Replace, #{})),
    NextVersion = Version + 1,
    ?assertMatch(
        #{
            <<"code">> := 0,
            <<"payload">> := #{
                <<"configuration_version">> := NextVersion,
                <<"targets">> := [#{<<"id">> := Org, <<"available">> := true}]
            }
        },
        admin_response(S, <<"POST">>, Path, Replace, Admin)
    ),
    ?assertMatch(
        #{<<"code">> := 409, <<"msg">> := <<"version_conflict">>},
        admin_response(S, <<"POST">>, Path, Replace, Admin)
    ),
    Clear = #{<<"expected_version">> => NextVersion, <<"targets">> => []},
    ?assertEqual(0, admin_code(S, <<"POST">>, Path, Clear, Admin)),
    ?assertMatch(
        #{<<"code">> := 0, <<"payload">> := #{<<"targets">> := []}},
        admin_response(S, <<"GET">>, Path, <<>>, Admin)
    ).

workspace_membership_wiring(#{conn := C, port := Port} = State) ->
    {System, _, Credential} = system(C, <<"t07-workspace-governance">>),
    Org = intbe02_http_support:fixture(org_a, State),
    Workspace = intbe02_http_support:fixture(ws_a1, State),
    Target = intbe02_http_support:fixture(h_a2, State),
    ExtOrg = <<"t07-governance-org">>,
    ExtUser = <<"t07-active-person">>,
    ok = intbe02_http_support:sql_exec(
        C,
        <<
            "INSERT INTO enterprise_integration_org_binding"
            " (system_id,external_organization_id,organization_id,enabled)"
            " VALUES($1,$2,$3,true)"
        >>,
        [System, ExtOrg, Org]
    ),
    Mapping = elib_tsid:generate(enterprise_external_identity),
    ok = intbe02_http_support:sql_exec(
        C,
        <<
            "INSERT INTO enterprise_external_identity"
            " (id,organization_id,integration_system_id,external_user_id,user_id,status)"
            " VALUES($1,$2,$3,$4,$5,'active')"
        >>,
        [Mapping, Org, System, ExtUser, Target]
    ),
    Path =
        <<"/api/internal/v1/workspaces/", (integer_to_binary(Workspace))/binary,
            "/members/governance">>,
    Request = fun(Action, Key) ->
        Body = jsone:encode(#{<<"action">> => Action, <<"external_user_id">> => ExtUser}),
        Headers = #{
            <<"content-type">> => <<"application/json">>,
            <<"x-imboy-organization">> => ExtOrg,
            <<"idempotency-key">> => Key
        },
        case Action of
            <<"restore">> ->
                enterprise_internal_audit_http_checks:http(
                    C, Port, <<"POST">>, Path, Body, Headers#{signed_credential => Credential}
                );
            _ ->
                Wire = intbe02_http_support:signed_headers(
                    Credential, <<"POST">>, Path, Body, Headers, sha256
                ),
                intbe02_http_support:http(Port, <<"POST">>, Path, Body, Wire)
        end
    end,
    #{status := 200, body := Removed} = Request(<<"suspend">>, <<"t07-suspend">>),
    ?assertMatch(
        #{<<"status">> := <<"removed">>, <<"action">> := <<"suspend">>}, jsone:decode(Removed)
    ),
    #{status := 200, body := Removed, headers := ReplayHeaders} = Request(
        <<"suspend">>, <<"t07-suspend">>
    ),
    ?assertEqual(<<"true">>, header(<<"idempotent-replayed">>, ReplayHeaders)),
    #{status := 200, body := Restored} = Request(<<"restore">>, <<"t07-restore">>),
    ?assertMatch(
        #{<<"status">> := <<"active">>, <<"action">> := <<"restore">>}, jsone:decode(Restored)
    ),
    ?assertMatch(
        #{<<"status">> := <<"active">>},
        intbe02_http_support:one(
            C,
            <<"SELECT status FROM workspace_member WHERE workspace_id=$1 AND user_id=$2">>,
            [Workspace, Target]
        )
    ),
    ok.

teardown(State) ->
    try
        intbe02_http_support:teardown_all(State)
    after
        inttest_marker_db:release(State)
    end.

lifecycle(#{conn := C} = S) ->
    {Sys, Key, Credential} = system(C, <<"be02-lifecycle">>),
    Admin = admin_headers(C),
    assert_existing_system_route(S, Admin, Sys),
    Org = intbe02_http_support:fixture(org_a, S),
    Owner = owner(C, Org),
    Ext = <<"be02-lifecycle-ext">>,
    ?assertEqual(
        <<"invalid_request">>,
        internal_error(begin_binding(S, Credential, Ext, <<"other">>, <<"mismatch">>))
    ),
    ?assertEqual(
        <<"invalid_request">>, internal_error(begin_binding(S, Credential, Ext, Ext, undefined))
    ),
    assert_denied(C, Sys, Key, Ext),
    #{status := 200, body := Pending, headers := Headers} = begin_binding(
        S, Credential, Ext, Ext, <<"idem">>
    ),
    ?assertEqual(undefined, header(<<"idempotent-replayed">>, Headers)),
    #{<<"binding">> := #{<<"binding_state">> := <<"pending">>} = Projection} = jsone:decode(
        Pending
    ),
    ?assertNot(maps:is_key(<<"confirmed_owner_user_id">>, Projection)),
    #{status := 200, body := Pending, headers := ReplayHeaders} = begin_binding(
        S, Credential, Ext, Ext, <<"idem">>
    ),
    ?assertEqual(<<"true">>, header(<<"idempotent-replayed">>, ReplayHeaders)),
    #{status := 200, body := Pending} = begin_binding(S, Credential, Ext, Ext, <<"different-key">>),
    ?assertEqual(
        <<"idempotency_conflict">>,
        internal_error(begin_binding(S, Credential, <<"other">>, <<"other">>, <<"idem">>))
    ),
    assert_denied(C, Sys, Key, Ext),
    [Row] = list_by_system(S, Admin, Sys),
    ?assertMatch(
        #{
            <<"binding_state">> := <<"pending">>,
            <<"organization_id">> := null,
            <<"configuration_version">> := 1
        },
        Row
    ),
    Base = binding_path(Sys, Ext),
    EnablePath = <<Base/binary, "/enable">>,
    ?assertEqual(
        400,
        admin_code(
            S,
            <<"POST">>,
            EnablePath,
            #{<<"enabled">> => true, <<"expected_version">> => 1},
            Admin
        )
    ),
    Confirm = #{
        <<"organization_id">> => integer_to_binary(Org),
        <<"owner_user_id">> => integer_to_binary(Owner),
        <<"expected_version">> => 1
    },
    ConfirmPath = <<Base/binary, "/confirm">>,
    ?assertNotEqual(0, admin_code(S, <<"POST">>, ConfirmPath, Confirm, #{})),
    ?assertEqual(
        403,
        admin_code(
            S,
            <<"POST">>,
            ConfirmPath,
            Confirm#{<<"owner_user_id">> := intbe02_http_support:fixture(h_a1, S)},
            Admin
        )
    ),
    ?assertEqual(0, admin_code(S, <<"POST">>, ConfirmPath, Confirm, Admin)),
    #{organization_id := Org} = resolve(C, Sys, Key, Ext),
    #{status := 200, body := Pending} = begin_binding(S, Credential, Ext, Ext, <<"idem">>),
    ?assertEqual(409, admin_code(S, <<"POST">>, ConfirmPath, Confirm, Admin)),
    ?assertEqual(
        0,
        admin_code(
            S,
            <<"POST">>,
            EnablePath,
            #{<<"enabled">> => false, <<"expected_version">> => 2},
            Admin
        )
    ),
    #{organization_id := Org} = resolve(C, Sys, Key, Ext),
    ?assertEqual(
        0,
        admin_code(
            S,
            <<"POST">>,
            EnablePath,
            #{<<"enabled">> => true, <<"expected_version">> => 3},
            Admin
        )
    ),
    #{organization_id := Org} = resolve(C, Sys, Key, Ext),
    ExpiresPath = <<Base/binary, "/expires">>,
    ?assertEqual(
        0,
        admin_code(
            S,
            <<"POST">>,
            ExpiresPath,
            #{
                <<"authorization_expires_at">> => <<"2020-01-01T00:00:00Z">>,
                <<"expected_version">> => 4
            },
            Admin
        )
    ),
    #{organization_id := Org} = resolve(C, Sys, Key, Ext),
    ?assertEqual(
        0,
        admin_code(
            S,
            <<"POST">>,
            ExpiresPath,
            #{<<"authorization_expires_at">> => null, <<"expected_version">> => 5},
            Admin
        )
    ),
    #{organization_id := Org} = resolve(C, Sys, Key, Ext),
    ?assertEqual(0, admin_code(S, <<"DELETE">>, Base, <<>>, Admin)),
    ?assertEqual(0, admin_code(S, <<"DELETE">>, Base, <<>>, Admin)),
    #{organization_id := Org} = resolve(C, Sys, Key, Ext),
    ?assertEqual(
        <<"resource_conflict">>,
        internal_error(begin_binding(S, Credential, Ext, Ext, <<"after-revoke">>))
    ),
    [Revoked] = list_by_system(S, Admin, Sys),
    ?assertMatch(
        #{<<"binding_state">> := <<"revoked">>, <<"configuration_version">> := 7}, Revoked
    ),
    assert_audit(C, Sys),
    assert_rollback_guard(C, <<"Rollback would erase terminal integration binding state">>).

%% P11 SEC-01（D-05「来源停用=撤本源 grant」）：绑定 disable 与系统停用
%% 都必须立即撤销该来源授予的 admin；owner 行不受影响。
disable_revokes_source_grants(#{conn := C} = S) ->
    Admin = admin_headers(C),
    Org = intbe02_http_support:fixture(org_a, S),
    Owner = owner(C, Org),
    Uid = intbe02_http_support:fixture(h_a1, S),
    %% ① 绑定 disable → 撤 grant + 降 member/NULL
    {Sys1, _Key1, Cred1} = system(C, <<"be02-sec01-bind">>),
    Ext1 = <<"sec01-bind-ext">>,
    ?assertEqual(200, maps:get(status, begin_binding(S, Cred1, Ext1, Ext1, <<"sec01-bind-1">>))),
    ?assertEqual(
        0,
        admin_code(
            S,
            <<"POST">>,
            <<(binding_path(Sys1, Ext1))/binary, "/confirm">>,
            #{
                <<"organization_id">> => integer_to_binary(Org),
                <<"owner_user_id">> => integer_to_binary(Owner),
                <<"expected_version">> => 1
            },
            Admin
        )
    ),
    seed_source_admin(C, Org, Uid, Sys1),
    assert_admin_attributed(C, Org, Uid, Sys1),
    ?assertEqual(
        0,
        admin_code(
            S,
            <<"POST">>,
            <<(binding_path(Sys1, Ext1))/binary, "/enable">>,
            #{<<"enabled">> => false, <<"expected_version">> => 2},
            Admin
        )
    ),
    assert_source_admin_revoked(C, Org, Uid),
    %% ② 系统 disabled → 撤 grant（同一事务）
    {Sys2, _Key2, Cred2} = system(C, <<"be02-sec01-sys">>),
    Ext2 = <<"sec01-sys-ext">>,
    ?assertEqual(200, maps:get(status, begin_binding(S, Cred2, Ext2, Ext2, <<"sec01-sys-1">>))),
    ?assertEqual(
        0,
        admin_code(
            S,
            <<"POST">>,
            <<(binding_path(Sys2, Ext2))/binary, "/confirm">>,
            #{
                <<"organization_id">> => integer_to_binary(Org),
                <<"owner_user_id">> => integer_to_binary(Owner),
                <<"expected_version">> => 1
            },
            Admin
        )
    ),
    seed_source_admin(C, Org, Uid, Sys2),
    assert_admin_attributed(C, Org, Uid, Sys2),
    ok = enterprise_integration_admin_logic:set_system_status(
        Sys2,
        2,
        <<"disabled">>,
        #{account => <<"binding-http-admin">>, adm_user_id => ?ADM_ID}
    ),
    assert_source_admin_revoked(C, Org, Uid),
    ok.

seed_source_admin(C, OrgId, Uid, Sys) ->
    {ok, _} = elib_pg:query(
        C,
        <<
            "UPDATE organization_member SET role='admin',"
            " role_source_kind='integration_system', role_source_id=$3,"
            " status='active', updated_at=CURRENT_TIMESTAMP"
            " WHERE organization_id=$1 AND user_id=$2"
        >>,
        [OrgId, Uid, Sys]
    ),
    {ok, _} = elib_pg:query(
        C,
        <<
            "INSERT INTO organization_member_role_grant"
            " (organization_id,user_id,role,source_kind,source_id)"
            " VALUES ($1,$2,'admin','integration_system',$3)"
            " ON CONFLICT (organization_id,user_id,source_kind,source_id)"
            " WHERE revoked_at IS NULL DO UPDATE SET role='admin'"
        >>,
        [OrgId, Uid, Sys]
    ),
    ok.

assert_admin_attributed(C, OrgId, Uid, Sys) ->
    {ok, #{
        <<"role">> := <<"admin">>,
        <<"role_source_kind">> := <<"integration_system">>,
        <<"role_source_id">> := Sys
    }} = organization_member_role_repo:effective_tx(C, OrgId, Uid),
    ok.

assert_source_admin_revoked(C, OrgId, Uid) ->
    {ok, #{<<"role">> := <<"member">>, <<"role_source_kind">> := null}} =
        organization_member_role_repo:effective_tx(C, OrgId, Uid),
    {ok, []} = organization_member_role_repo:active_grants_tx(C, OrgId, Uid),
    ok.

source_topology(#{conn := C} = S) ->
    {A, KeyA, CredentialA} = system(C, <<"be02-topology-a">>),
    {B, KeyB, CredentialB} = system(C, <<"be02-topology-b">>),
    Admin = admin_headers(C),
    OrgA = intbe02_http_support:fixture(org_a, S),
    OrgB = intbe02_http_support:fixture(org_b, S),
    Shared = <<"external-shared">>,
    Other = <<"external-other">>,
    Duplicate = <<"external-duplicate">>,
    ?assertEqual(200, maps:get(status, begin_binding(S, CredentialA, Shared, Shared, <<"one">>))),
    ?assertEqual(200, maps:get(status, begin_binding(S, CredentialB, Shared, Shared, <<"one">>))),
    ?assertEqual(200, maps:get(status, begin_binding(S, CredentialA, Other, Other, <<"two">>))),
    ?assertEqual(
        200, maps:get(status, begin_binding(S, CredentialA, Duplicate, Duplicate, <<"three">>))
    ),
    confirm(S, Admin, A, Shared, OrgA, 0),
    confirm(S, Admin, B, Shared, OrgA, 0),
    confirm(S, Admin, A, Other, OrgB, 0),
    confirm(S, Admin, A, Duplicate, OrgA, 409),
    #{organization_id := OrgA} = resolve(C, A, KeyA, Shared),
    #{organization_id := OrgA} = resolve(C, B, KeyB, Shared),
    #{organization_id := OrgB} = resolve(C, A, KeyA, Other),
    assert_denied(C, A, KeyA, Duplicate),
    assert_denied(C, B, KeyB, Other),
    assert_denied(C, B, KeyA, Shared),
    ?assertEqual(0, admin_code(S, <<"DELETE">>, binding_path(A, Duplicate), <<>>, Admin)),
    #{<<"n">> := 1} = intbe02_http_support:one(
        C,
        <<
            "SELECT count(*) AS n FROM enterprise_audit_event WHERE resource_id=$1"
            " AND organization_id IS NULL AND action='integration_binding_rejected'"
        >>,
        [A]
    ).

replay_ttl(#{conn := C} = S) ->
    {Sys, _, Credential} = system(C, <<"be02-replay-ttl">>),
    A = <<"ttl-a">>,
    B = <<"ttl-b">>,
    ?assertEqual(200, maps:get(status, begin_binding(S, Credential, A, A, <<"reusable">>))),
    ?assertEqual(200, maps:get(status, begin_binding(S, Credential, A, A, <<"prunable">>))),
    ok = intbe02_http_support:sql_exec(
        C,
        <<
            "UPDATE enterprise_integration_binding_replay SET expires_at=clock_timestamp()-interval '1 hour'"
            " WHERE system_id=$1"
        >>,
        [Sys]
    ),
    #{status := 200, body := Body, headers := Headers} =
        begin_binding(S, Credential, B, B, <<"reusable">>),
    ?assertEqual(undefined, header(<<"idempotent-replayed">>, Headers)),
    ?assertMatch(#{<<"binding">> := #{<<"external_organization_id">> := B}}, jsone:decode(Body)),
    #{<<"n">> := 1} = intbe02_http_support:one(
        C,
        <<"SELECT count(*) AS n FROM enterprise_integration_binding_replay WHERE system_id=$1">>,
        [Sys]
    ),
    assert_rollback_guard(C, <<"Drain active integration binding replay windows before rollback">>).

assert_existing_system_route(S, Admin, Sys) ->
    Id = integer_to_binary(Sys),
    Path = <<"/api/adm/enterprise/integration/systems/", Id/binary>>,
    #{<<"code">> := 0, <<"payload">> := #{<<"id">> := Id}} =
        admin_response(S, <<"GET">>, Path, <<>>, Admin),
    ok.

assert_rollback_guard(C, Message) ->
    {ok, Sql} = file:read_file("priv/migrations/00000302_integration_binding_lifecycle.down.sql"),
    {ok, _, _} = epgsql:squery(C, <<"BEGIN">>),
    try
        Results = epgsql:squery(C, Sql),
        ?assertMatch([{error, #error{message = Message}}], [Error || {error, _} = Error <- Results])
    after
        epgsql:squery(C, <<"ROLLBACK">>)
    end.

assert_audit(C, Sys) ->
    #{<<"n">> := 1} = intbe02_http_support:one(
        C,
        <<
            "SELECT count(*) AS n FROM enterprise_audit_event WHERE resource_id=$1"
            " AND organization_id IS NULL AND action='integration_binding_requested'"
            " AND detail->>'correlation_id'='idem'"
        >>,
        [Sys]
    ),
    #{<<"n">> := 1} = intbe02_http_support:one(
        C,
        <<
            "SELECT count(*) AS n FROM enterprise_audit_event WHERE resource_id=$1"
            " AND action='integration_binding_confirmed' AND detail->>'adm_user_id'=$2"
        >>,
        [Sys, integer_to_binary(?ADM_ID)]
    ),
    #{<<"n">> := 1} = intbe02_http_support:one(
        C,
        <<
            "SELECT count(*) AS n FROM enterprise_audit_event WHERE resource_id=$1"
            " AND action='integration_binding_revoked'"
        >>,
        [Sys]
    ).

resolve(C, Sys, Key, Ext) ->
    Ctx = #{
        authentication => hmac,
        source_kind => integration_system,
        source_id => Sys,
        credential_id => Key
    },
    case enterprise_internal_access_repo:resolve_integration_organization_tx(C, Ctx, Ext) of
        {ok, Bound} -> Bound;
        {error, _} = Error -> Error
    end.

assert_denied(C, Sys, Key, Ext) ->
    ?assertEqual({error, organization_boundary_violation}, resolve(C, Sys, Key, Ext)).

confirm(#{conn := C} = S, Admin, Sys, Ext, Org, ExpectedCode) ->
    Base = binding_path(Sys, Ext),
    ?assertEqual(
        ExpectedCode,
        admin_code(
            S,
            <<"POST">>,
            <<Base/binary, "/confirm">>,
            #{
                <<"organization_id">> => Org,
                <<"owner_user_id">> => owner(C, Org),
                <<"expected_version">> => 1
            },
            Admin
        )
    ).

owner(C, Org) ->
    #{<<"owner_id">> := Owner} = intbe02_http_support:one(
        C, <<"SELECT owner_id FROM organization WHERE id=$1">>, [Org]
    ),
    Owner.

system(C, Name) ->
    {ok, #{<<"id">> := Sys}} = enterprise_integration_ops:create_system_tx(C, Name, Name, null),
    ok = enterprise_integration_ops:set_system_status_cas_tx(C, Sys, 1, <<"active">>),
    Secret = binary:encode_hex(crypto:strong_rand_bytes(32), lowercase),
    {ok, #{key_id := Key, credential := Credential}} =
        enterprise_integration_ops:issue_key_tx(C, Sys, Secret, undefined, null),
    {Sys, Key, Credential}.

admin_headers(C) ->
    ok = intbe02_http_support:sql_exec(
        C,
        <<
            "INSERT INTO adm_user(id,account,password,nickname,role_id)"
            " VALUES($1,'binding-http-admin','synthetic-password','binding',ARRAY[1]::bigint[])"
            " ON CONFLICT (id) DO NOTHING"
        >>,
        [?ADM_ID]
    ),
    Id = integer_to_binary(?ADM_ID),
    {ok, Signature} = adm_session_ds:issue(Id),
    #{<<"cookie">> => <<"adm_user_id=", Id/binary, "; adm_user_sig=", Signature/binary>>}.

begin_binding(#{port := Port}, Credential, HeaderOrg, BodyOrg, Key) ->
    Body = jsone:encode(#{<<"external_organization_id">> => BodyOrg}),
    Headers = #{
        <<"content-type">> => <<"application/json">>, <<"x-imboy-organization">> => HeaderOrg
    },
    WithKey =
        case Key of
            undefined -> Headers;
            _ -> Headers#{<<"idempotency-key">> => Key}
        end,
    Wire = intbe02_http_support:signed_headers(
        Credential, <<"POST">>, ?INTERNAL, Body, WithKey, sha256
    ),
    intbe02_http_support:http(Port, <<"POST">>, ?INTERNAL, Body, Wire).

binding_path(Sys, Ext) ->
    <<?ADMIN/binary, "/", (integer_to_binary(Sys))/binary, "/", Ext/binary>>.

admin_code(S, Method, Path, Body, Headers) ->
    maps:get(<<"code">>, admin_response(S, Method, Path, Body, Headers)).

list_by_system(S, Admin, Sys) ->
    Path = <<?ADMIN/binary, "?system_id=", (integer_to_binary(Sys))/binary>>,
    #{<<"code">> := 0, <<"payload">> := #{<<"items">> := Items}} =
        admin_response(S, <<"GET">>, Path, <<>>, Admin),
    Items.

admin_response(#{port := Port}, Method, Path, Body, Headers) ->
    Resp = intbe02_http_support:http(Port, Method, Path, Body, Headers),
    try jsone:decode(maps:get(body, Resp)) of
        Json -> Json
    catch
        error:badarg ->
            error(
                {admin_response_not_json, Method, Path, maps:get(status, Resp),
                    maps:get(body, Resp)}
            )
    end.

internal_error(#{body := Body}) ->
    #{<<"error">> := #{<<"code">> := Code}} = jsone:decode(Body),
    Code.

header(Key, Headers) ->
    maps:get(Key, Headers, undefined).

directory_migration_backfill(#{conn := C} = S) ->
    Org = intbe02_http_support:fixture(org_a, S),
    Owner = owner(C, Org),
    {ok, _, _} = epgsql:squery(C, <<"BEGIN">>),
    try
        run_directory_migration_305(C, "down"),
        {Sys, _, _} = system(C, <<"be04-pre-migration">>),
        ok = intbe02_http_support:sql_exec(
            C,
            <<
                "INSERT INTO enterprise_integration_org_binding "
                "(system_id,external_organization_id,organization_id,confirmed_owner_user_id,confirmed_at,enabled)"
                " VALUES($1,'pre-existing-confirmed',$2,$3,clock_timestamp(),true)"
            >>,
            [Sys, Org, Owner]
        ),
        ok = intbe02_http_support:sql_exec(
            C,
            <<
                "INSERT INTO enterprise_integration_org_binding (system_id,external_organization_id)"
                " VALUES($1,'pre-existing-pending')"
            >>,
            [Sys]
        ),
        run_directory_migration_305(C, "up"),
        {ok, [
            #{
                <<"external_organization_id">> := <<"pre-existing-confirmed">>,
                <<"organization_id">> := Org,
                <<"confirmed_owner_user_id">> := Owner,
                <<"authorization_expires_at">> := null,
                <<"source_kind">> := <<"integration_system">>,
                <<"source_id">> := Sys,
                <<"application_id">> := null
            }
        ]} = elib_pg:query(
            C,
            <<
                "SELECT external_organization_id,organization_id,confirmed_owner_user_id,"
                " authorization_expires_at,source_kind,source_id,application_id"
                " FROM enterprise_directory_organization_source WHERE integration_system_id=$1"
            >>,
            [Sys]
        )
    after
        {ok, _, _} = epgsql:squery(C, <<"ROLLBACK">>)
    end.

run_directory_migration_305(C, Direction) ->
    {ok, Sql} = file:read_file(
        "priv/migrations/00000305_directory_source_identity_guards." ++ Direction ++ ".sql"
    ),
    Results = epgsql:squery(C, Sql),
    ?assert(is_list(Results)),
    ?assertEqual([], [E || {error, _} = E <- Results]).

department_admin_wiring(#{conn := C} = S) ->
    {System, _, Credential} = system(C, <<"t16-wiring">>),
    Admin = admin_headers(C),
    Org = intbe02_http_support:fixture(org_a, S),
    Ext = <<"t16-wiring-org">>,
    register_directory(S, Admin, System, Credential, Ext, Org),
    Body = directory_body(Ext, <<"T16 wiring department">>, <<"t16-unmapped">>, 1),
    #{status := 200} = directory_sync(S, Credential, Ext, Body, <<"t16-wiring-sync">>),
    #{status := 200, body := Page} = directory_http(
        S,
        Credential,
        Ext,
        <<"GET">>,
        <<"/api/internal/v1/directory/department-admins?external_department_id=shared-dept">>,
        <<>>,
        undefined
    ),
    #{<<"items">> := [], <<"has_more">> := false} = jsone:decode(Page),
    ok.

directory_sources(#{conn := C} = S) ->
    {A, _, CredA} = system(C, <<"be04-system-a">>),
    {B, _, CredB} = system(C, <<"be04-system-b">>),
    Admin = admin_headers(C),
    OrgA = intbe02_http_support:fixture(org_a, S),
    OrgB = intbe02_http_support:fixture(org_b, S),
    Ext = <<"directory-shared">>,
    Other = <<"directory-other">>,
    Person = <<"directory-shared-person">>,
    register_directory(S, Admin, A, CredA, Ext, OrgA),
    register_directory(S, Admin, B, CredB, Ext, OrgA),
    register_directory(S, Admin, A, CredA, Other, OrgB),
    PayloadA = directory_body(Ext, <<"Source A department">>, Person, 1),
    PayloadB = directory_body(Ext, <<"Source B department">>, Person, 1),
    #{status := 200, body := AB} = directory_sync(S, CredA, Ext, PayloadA, <<"same-key">>),
    #{<<"organization_id">> := OrgA, <<"synced">> := true} = jsone:decode(AB),
    #{status := 200} = directory_sync(S, CredB, Ext, PayloadB, <<"same-key">>),
    ?assertEqual(403, maps:get(status, directory_sync(S, CredA, Other, PayloadA, <<"cross-org">>))),
    ?assertEqual(
        403, maps:get(status, directory_sync(S, CredB, Other, PayloadA, <<"unbound-org">>))
    ),
    check_source_projection(C, A, OrgA, Ext),
    check_source_projection(C, B, OrgA, Ext),
    check_directory_read(S, CredA, Ext, <<"Source A department">>, Person),
    check_directory_read(S, CredB, Ext, <<"Source B department">>, Person),
    CrossPath = <<"/api/internal/v1/directory/persons?external_organization_id=", Ext/binary>>,
    ?assertEqual(
        404,
        maps:get(status, directory_http(S, CredA, Other, <<"GET">>, CrossPath, <<>>, undefined))
    ),
    link_and_check_shared_member(S, C, {A, CredA}, {B, CredB}, OrgA, Ext, Person),
    assert_directory_cursor(S, CredA, CredB, Ext, Person),
    verify_two_admin_batch(S, CredA, A, Ext, Person),
    ?assertEqual(0, admin_code(S, <<"DELETE">>, binding_path(A, Ext), <<>>, Admin)),
    %% 第二轮契约：binding 撤销只是标识映射生命周期；Root 访问由凭据生命周期
    %% 决定，目录来源按系统作用域仍可读。
    ?assertEqual(
        200,
        maps:get(
            status,
            directory_http(
                S,
                CredA,
                Ext,
                <<"GET">>,
                <<"/api/internal/v1/directory/organizations">>,
                <<>>,
                undefined
            )
        )
    ),
    check_directory_read(S, CredB, Ext, <<"Source B department">>, Person),
    assert_generated_scope_guards(C, S, A, B, OrgA, Person),
    assert_directory_guarded_down(C).

register_directory(S, Admin, System, Credential, Ext, Org) ->
    #{status := 200} = begin_binding(S, Credential, Ext, Ext, Ext),
    confirm(S, Admin, System, Ext, Org, 0).

check_source_projection(C, System, Org, Ext) ->
    #{
        <<"application_id">> := null,
        <<"source_kind">> := <<"integration_system">>,
        <<"source_id">> := System,
        <<"source_version">> := 1,
        <<"authorization_expires_at">> := null
    } =
        intbe02_http_support:one(
            C,
            <<
                "SELECT application_id,source_kind,source_id,source_version,authorization_expires_at"
                " FROM enterprise_directory_organization_source WHERE integration_system_id=$1"
                " AND organization_id=$2 AND external_organization_id=$3"
            >>,
            [System, Org, Ext]
        ),
    #{<<"n">> := 1} = intbe02_http_support:one(
        C,
        <<
            "SELECT count(*) AS n FROM enterprise_audit_event WHERE organization_id=$1"
            " AND action='directory.synced' AND detail->>'source_id'=$2"
            " AND actor_role='enterprise_integration_system' AND NOT detail?'application_id'"
        >>,
        [Org, integer_to_binary(System)]
    ).

check_directory_read(S, Cred, Ext, DepartmentName, Person) ->
    #{status := 200, body := OrgBody} = directory_http(
        S,
        Cred,
        Ext,
        <<"GET">>,
        <<"/api/internal/v1/directory/organizations">>,
        <<>>,
        undefined
    ),
    #{<<"items">> := [#{<<"external_organization_id">> := Ext}]} = jsone:decode(OrgBody),
    DeptPath = <<"/api/internal/v1/directory/departments?external_organization_id=", Ext/binary>>,
    #{status := 200, body := DeptBody} = directory_http(
        S, Cred, Ext, <<"GET">>, DeptPath, <<>>, undefined
    ),
    #{<<"items">> := [#{<<"name">> := DepartmentName}]} = jsone:decode(DeptBody),
    PersonPath = <<"/api/internal/v1/directory/persons?external_organization_id=", Ext/binary>>,
    #{status := 200, body := PBody} = directory_http(
        S, Cred, Ext, <<"GET">>, PersonPath, <<>>, undefined
    ),
    #{<<"items">> := [#{<<"external_user_id">> := Person}]} = jsone:decode(PBody).

link_and_check_shared_member(S, C, {A, CredA}, {B, CredB}, Org, Ext, Person) ->
    %% Establish links using a trusted fixture. External sync does not claim
    %% Human identities; BE05 supplies the normal verified association flow.
    User = 995021,
    {ok, _} = enterprise_source_person_repo:claim_tx(
        C, {<<"integration_system">>, A}, Person, User
    ),
    BodyA = directory_body(Ext, <<"Source A department">>, Person, 2),
    #{status := 200} = directory_sync(S, CredA, Ext, BodyA, <<"project-a">>),
    check_department_admin_changes(S, C, CredA, A, User, Ext, Person, BodyA),
    #{
        <<"member_status">> := <<"active">>,
        <<"member_version">> := V1,
        <<"can_suspend">> := true
    } = member_read(
        S, CredA, Ext, Person
    ),
    #{status := 200, body := Suspended} =
        member_patch(S, CredA, Ext, Person, <<"suspended">>, V1, <<"suspend-a">>),
    #{<<"member_version">> := V2} = jsone:decode(Suspended),
    #{<<"can_restore">> := true} = member_read(S, CredA, Ext, Person),
    #{status := 200} = member_patch(S, CredA, Ext, Person, <<"active">>, V2, <<"resume-a">>),
    {ok, _} = enterprise_source_person_repo:claim_tx(
        C, {<<"integration_system">>, B}, Person, User
    ),
    BodyB = directory_body(Ext, <<"Source B department">>, Person, 2),
    #{status := 200} = directory_sync(S, CredB, Ext, BodyB, <<"project-b">>),
    #{
        <<"member_version">> := V3,
        <<"can_suspend">> := false,
        <<"can_restore">> := false,
        <<"can_remove">> := false,
        <<"blockers">> := []
    } = member_read(S, CredA, Ext, Person),
    #{status := 409} = member_patch(S, CredA, Ext, Person, <<"suspended">>, V3, <<"shared-block">>),
    #{status := 409} = member_patch(
        S, CredB, Ext, Person, <<"suspended">>, V3, <<"unowned-block">>
    ),
    Removed0 = directory_body(Ext, <<"Source A department">>, Person, 3),
    [P] = maps:get(<<"persons">>, Removed0),
    Removed = Removed0#{
        <<"persons">> => [
            P#{
                <<"source_status">> := <<"removed">>,
                <<"membership">> := #{
                    <<"version">> => 3,
                    <<"status">> => <<"removed">>,
                    <<"department_external_ids">> => []
                }
            }
        ]
    },
    #{status := 409} = directory_sync(S, CredA, Ext, Removed, <<"blocked-removal">>),
    #{<<"status">> := <<"active">>} = intbe02_http_support:one(
        C,
        <<"SELECT status FROM organization_member WHERE organization_id=$1 AND user_id=$2">>,
        [Org, User]
    ),
    #{<<"source_version">> := 2} = intbe02_http_support:one(
        C,
        <<
            "SELECT source_version FROM enterprise_directory_organization_source"
            " WHERE integration_system_id=$1 AND organization_id=$2"
        >>,
        [A, Org]
    ).

assert_directory_cursor(S, CredA, CredB, Ext, Person) ->
    Extra = <<"zz-directory-person">>,
    Input = directory_body(Ext, <<"Source A department">>, Extra, 3),
    #{status := 200} = directory_sync(S, CredA, Ext, Input, <<"cursor-extra-person">>),
    Base =
        <<"/api/internal/v1/directory/persons?external_organization_id=", Ext/binary,
            "&page_size=1">>,
    #{status := 200, body := First} = directory_http(
        S, CredA, Ext, <<"GET">>, Base, <<>>, undefined
    ),
    #{
        <<"items">> := [#{<<"external_user_id">> := Person}],
        <<"has_more">> := true,
        <<"next_cursor">> := Cursor
    } = jsone:decode(First),
    Next = <<Base/binary, "&cursor=", Cursor/binary>>,
    #{status := 200, body := Second} = directory_http(
        S, CredA, Ext, <<"GET">>, Next, <<>>, undefined
    ),
    #{<<"items">> := [#{<<"external_user_id">> := Extra}], <<"has_more">> := false} = jsone:decode(
        Second
    ),
    #{status := 400} = directory_http(S, CredB, Ext, <<"GET">>, Next, <<>>, undefined).

verify_two_admin_batch(#{conn := C} = S, Cred, System, Ext, Person) ->
    Extra = <<"zz-directory-person">>,
    ExtraUser = intbe02_http_support:fixture(h_a3, S),
    {ok, _} = enterprise_source_person_repo:claim_tx(
        C, {<<"integration_system">>, System}, Extra, ExtraUser
    ),
    Body = directory_body(Ext, <<"Source A department">>, Extra, 4),
    Changes = [
        #{
            <<"department_external_id">> => <<"shared-dept">>,
            <<"external_user_id">> => ExternalId,
            <<"is_admin">> => true
        }
     || ExternalId <- [Person, Extra]
    ],
    Grant = Body#{<<"department_admin_changes">> => Changes},
    #{status := 200} = directory_sync(S, Cred, Ext, Grant, <<"grant-two-department-admins">>),
    {ReadCtx, Query} = department_read_fixture(C, System, Ext),
    List = fun() ->
        enterprise_department_admin_read_logic:page(ReadCtx, Query#{<<"page_size">> => <<"2">>})
    end,
    {ok, #{<<"items">> := Admins, <<"has_more">> := false}} = List(),
    ?assertEqual(
        lists:sort([995021, ExtraUser]),
        lists:sort([maps:get(<<"user_id">>, Row) || Row <- Admins])
    ),
    Revoke = Grant#{
        <<"department_admin_changes">> =>
            [Change#{<<"is_admin">> => false} || Change <- Changes]
    },
    #{status := 200} = directory_sync(S, Cred, Ext, Revoke, <<"revoke-two-department-admins">>),
    ?assertMatch({ok, #{<<"items">> := []}}, List()),
    After = #{<<"is_admin">> => false, <<"admin_source_system_id">> => null},
    ?assertEqual(After, department_appointment(C, System, 995021)),
    ?assertEqual(After, department_appointment(C, System, ExtraUser)),
    verify_archived_department_rejects_grant(S, Cred, System, Ext, Grant),
    ?assertEqual(After, department_appointment(C, System, 995021)),
    ?assertEqual(After, department_appointment(C, System, ExtraUser)).

verify_archived_department_rejects_grant(#{conn := C} = S, Cred, System, Ext, Grant) ->
    SetStatus = fun(Status) ->
        intbe02_http_support:sql_exec(
            C,
            <<
                "UPDATE organization_department d SET status=$2"
                " FROM enterprise_directory_department_source s"
                " WHERE s.department_id=d.id AND s.integration_system_id=$1"
                " AND s.external_department_id='shared-dept'"
            >>,
            [System, Status]
        )
    end,
    ok = SetStatus(<<"archived">>),
    try
        AppointmentOnly = Grant#{<<"departments">> => [], <<"persons">> => []},
        #{status := 409} = directory_sync(S, Cred, Ext, AppointmentOnly, <<"archive-admin-reject">>)
    after
        ok = SetStatus(<<"active">>)
    end.

check_department_admin_changes(S, C, Cred, System, User, Ext, Person, Body) ->
    Change = #{
        <<"department_external_id">> => <<"shared-dept">>,
        <<"external_user_id">> => Person,
        <<"is_admin">> => true
    },
    Grant = Body#{<<"department_admin_changes">> => [Change]},
    Revoke = Grant#{<<"department_admin_changes">> => [Change#{<<"is_admin">> => false}]},
    Missing = Change#{<<"external_user_id">> => <<"zz-unmapped-admin-user">>},
    Before = #{<<"is_admin">> => false, <<"admin_source_system_id">> => null},
    Granted = #{<<"is_admin">> => true, <<"admin_source_system_id">> => System},
    Read = fun() -> department_appointment(C, System, User) end,
    AuditCount = fun() ->
        intbe02_http_support:one(
            C,
            <<
                "SELECT count(*) AS n FROM enterprise_audit_event WHERE action='department_admin.changed'"
                " AND detail->>'system_id'=$1 AND detail->>'user_id'=$2"
            >>,
            [integer_to_binary(System), integer_to_binary(User)]
        )
    end,
    ?assertEqual(Before, Read()),
    #{status := 404} = directory_sync(
        S,
        Cred,
        Ext,
        Grant#{<<"department_admin_changes">> => [Change, Missing]},
        <<"invalid-admin">>
    ),
    ?assertEqual(Before, Read()),
    assert_concurrent_admin_grant(S, Cred, Ext, Grant),
    ?assertEqual(Granted, Read()),
    ?assertEqual(#{<<"n">> => 1}, AuditCount()),
    {ReadCtx, ReadQuery} = department_read_fixture(C, System, Ext),
    #{status := 200, body := SignedAdmins} = directory_http(
        S,
        Cred,
        Ext,
        <<"GET">>,
        <<"/api/internal/v1/directory/department-admins?external_department_id=shared-dept">>,
        <<>>,
        undefined
    ),
    #{<<"items">> := [#{<<"user_id">> := User, <<"system_id">> := System}]} =
        jsone:decode(SignedAdmins),
    ?assertMatch(
        {ok, #{
            <<"items">> := [#{<<"source">> := <<"integration_system">>, <<"user_id">> := User}],
            <<"has_more">> := false
        }},
        enterprise_department_admin_read_logic:page(ReadCtx, ReadQuery)
    ),
    #{status := 409} = directory_sync(S, Cred, Ext, Revoke, <<"grant-admin">>),
    #{status := 200} = directory_sync(S, Cred, Ext, Revoke, <<"revoke-admin">>),
    ?assertEqual(Before, Read()),
    #{status := 200} = directory_sync(S, Cred, Ext, Grant, <<"grant-admin">>),
    ?assertEqual(Before, Read()),
    ?assertEqual(#{<<"n">> => 2}, AuditCount()),
    check_department_audit_pages(ReadCtx, ReadQuery, User),
    check_signed_department_audit(S, Cred, Ext, User),
    ok = intbe02_http_support:sql_exec(
        C,
        <<
            "UPDATE organization_department_member dm SET is_admin=true"
            " FROM enterprise_directory_department_source s WHERE s.department_id=dm.department_id"
            " AND s.integration_system_id=$1 AND dm.user_id=$2"
        >>,
        [System, User]
    ),
    #{status := 409} = directory_sync(S, Cred, Ext, Revoke, <<"revoke-local-admin">>),
    ?assertEqual(Before#{<<"is_admin">> => true}, Read()),
    ?assertEqual(#{<<"n">> => 2}, AuditCount()),
    ok = intbe02_http_support:sql_exec(
        C,
        <<
            "UPDATE organization_department_member dm SET is_admin=false"
            " FROM enterprise_directory_department_source s WHERE s.department_id=dm.department_id"
            " AND s.integration_system_id=$1 AND dm.user_id=$2"
        >>,
        [System, User]
    ).

assert_concurrent_admin_grant(S, Cred, Ext, Grant) ->
    Parent = self(),
    Ref = make_ref(),
    Start = fun() ->
        spawn_link(fun() ->
            receive
                {Ref, start} -> ok
            end,
            Parent ! {Ref, directory_sync(S, Cred, Ext, Grant, <<"grant-admin">>)}
        end)
    end,
    Workers = [Start(), Start()],
    lists:foreach(fun(Pid) -> Pid ! {Ref, start} end, Workers),
    Results = [
        receive
            {Ref, Reply} -> Reply
        after 15000 -> error(admin_grant_timeout)
        end
     || _ <- Workers
    ],
    [#{status := 200, body := Accepted}, #{status := 200, body := Accepted}] = Results,
    ?assertEqual(
        [undefined, <<"true">>],
        lists:sort([
            intbe02_http_support:json_header_val(R, <<"idempotent-replayed">>)
         || R <- Results
        ])
    ).

department_read_fixture(C, System, Ext) ->
    #{<<"organization_id">> := Org, <<"credential_id">> := Credential} = intbe02_http_support:one(
        C,
        <<
            "SELECT b.organization_id,c.id AS credential_id"
            " FROM enterprise_integration_org_binding b JOIN enterprise_integration_access_key c"
            " ON c.integration_system_id=b.system_id"
            " WHERE b.system_id=$1 AND b.external_organization_id=$2 AND c.status='active'"
        >>,
        [System, Ext]
    ),
    {
        #{
            authentication => hmac,
            source_kind => integration_system,
            organization_id => Org,
            source_id => System,
            credential_id => Credential
        },
        #{<<"external_department_id">> => <<"shared-dept">>, <<"page_size">> => <<"1">>}
    }.

check_signed_department_audit(S, Cred, Ext, User) ->
    Base =
        <<"/api/internal/v1/directory/department-admins?external_department_id=shared-dept&page_size=1">>,
    Audit = <<Base/binary, "&view=audit">>,
    Get = fun(Path) -> directory_http(S, Cred, Ext, <<"GET">>, Path, <<>>, undefined) end,
    #{status := 200, body := First} = Get(Audit),
    #{
        <<"items">> := [#{<<"user_id">> := User, <<"is_admin">> := false}],
        <<"has_more">> := true,
        <<"next_cursor">> := Cursor
    } = jsone:decode(First),
    #{status := 200, body := Second} = Get(<<Audit/binary, "&cursor=", Cursor/binary>>),
    #{
        <<"items">> := [#{<<"user_id">> := User, <<"is_admin">> := true}],
        <<"has_more">> := false,
        <<"next_cursor">> := null
    } = jsone:decode(Second),
    #{status := 400} = Get(<<Base/binary, "&cursor=", Cursor/binary>>),
    #{status := 401} = intbe02_http_support:http(maps:get(port, S), <<"GET">>, Audit).

check_department_audit_pages(Ctx, Query, User) ->
    Audit = Query#{<<"view">> => <<"audit">>},
    {ok, #{
        <<"items">> := [#{<<"user_id">> := User, <<"is_admin">> := false}],
        <<"has_more">> := true,
        <<"next_cursor">> := Cursor
    }} =
        enterprise_department_admin_read_logic:page(Ctx, Audit),
    ?assertMatch(
        {ok, #{
            <<"items">> := [#{<<"user_id">> := User, <<"is_admin">> := true}],
            <<"has_more">> := false
        }},
        enterprise_department_admin_read_logic:page(Ctx, Audit#{<<"cursor">> => Cursor})
    ),
    ?assertEqual(
        {error, invalid_request},
        enterprise_department_admin_read_logic:page(Ctx, Query#{<<"cursor">> => Cursor})
    ),
    ?assertEqual(
        {error, organization_boundary_violation},
        enterprise_department_admin_read_logic:page(maps:remove(credential_id, Ctx), Audit)
    ).

department_appointment(C, System, User) ->
    intbe02_http_support:one(
        C,
        <<
            "SELECT dm.is_admin,dm.admin_source_system_id FROM organization_department_member dm"
            " JOIN enterprise_directory_department_source s ON s.department_id=dm.department_id"
            " WHERE s.integration_system_id=$1 AND dm.user_id=$2"
        >>,
        [System, User]
    ).

member_read(S, Credential, Ext, ExternalUser) ->
    Path =
        <<"/api/internal/v1/directory/memberships?external_organization_id=", Ext/binary,
            "&external_user_id=", ExternalUser/binary>>,
    #{status := 200, body := Body} = directory_http(
        S, Credential, Ext, <<"GET">>, Path, <<>>, undefined
    ),
    jsone:decode(Body).

member_patch(S, Credential, Ext, ExternalUser, Status, Version, Key) ->
    Path = <<"/api/internal/v1/directory/memberships">>,
    Body = #{
        <<"status">> => Status,
        <<"expected_member_version">> => Version,
        <<"external_organization_id">> => Ext,
        <<"external_user_id">> => ExternalUser
    },
    directory_http(S, Credential, Ext, <<"PATCH">>, Path, jsone:encode(Body), Key).

directory_body(Ext, DepartmentName, Person, Version) ->
    #{
        <<"organization">> => #{
            <<"external_id">> => Ext,
            <<"name">> => <<"Source label">>,
            <<"version">> => Version
        },
        <<"departments">> => [
            #{
                <<"external_id">> => <<"shared-dept">>,
                <<"parent_external_id">> => null,
                <<"name">> => DepartmentName,
                <<"status">> => <<"active">>,
                <<"version">> => Version
            }
        ],
        <<"persons">> => [
            #{
                <<"external_user_id">> => Person,
                <<"display_name">> => <<"Synthetic person">>,
                <<"source_status">> => <<"active">>,
                <<"source_version">> => Version,
                <<"membership">> => #{
                    <<"version">> => Version,
                    <<"status">> => <<"active">>,
                    <<"department_external_ids">> => [<<"shared-dept">>]
                }
            }
        ]
    }.

directory_sync(S, Credential, Ext, Body, Key) ->
    directory_http(
        S,
        Credential,
        Ext,
        <<"POST">>,
        <<"/api/internal/v1/directory/sync">>,
        jsone:encode(Body),
        Key
    ).

directory_http(#{port := Port}, Credential, Ext, Method, Path, Body, Key) ->
    H = #{<<"content-type">> => <<"application/json">>, <<"x-imboy-organization">> => Ext},
    Headers =
        case Key of
            undefined -> H;
            _ -> H#{<<"idempotency-key">> => Key}
        end,
    Wire = intbe02_http_support:signed_headers(Credential, Method, Path, Body, Headers, sha256),
    intbe02_http_support:http(Port, Method, Path, Body, Wire).

assert_generated_scope_guards(C, S, A, B, Org, Person) ->
    App = maps:get(app_a, S),
    ScopeSql = <<
        "INSERT INTO enterprise_source_person "
        "(application_id,integration_system_id,external_user_id) VALUES($1,$2,'invalid-generated-scope')"
    >>,
    ?assertMatch(
        {error, #error{code = <<"23514">>}},
        elib_pg:query(C, ScopeSql, [App, A])
    ),
    ?assertMatch(
        {error, #error{code = <<"23502">>}},
        elib_pg:query(C, ScopeSql, [null, null])
    ),
    ?assertMatch(
        {error, #error{code = <<"23503">>}},
        elib_pg:query(C, ScopeSql, [null, 983821])
    ),
    #{<<"user_id">> := User} = intbe02_http_support:one(
        C,
        <<"SELECT user_id FROM enterprise_source_person WHERE integration_system_id=$1 AND external_user_id=$2">>,
        [A, Person]
    ),
    OrgScopeSql = <<
        "UPDATE enterprise_directory_organization_source SET integration_system_id=$1"
        " WHERE integration_system_id=$2 AND organization_id=$3"
    >>,
    ?assertMatch(
        {error, #error{code = <<"23514">>, message = <<"directory source is immutable">>}},
        elib_pg:query(C, OrgScopeSql, [B, A, Org])
    ),
    PersonScopeSql = <<
        "UPDATE enterprise_source_person SET integration_system_id=$1"
        " WHERE integration_system_id=$2 AND external_user_id=$3"
    >>,
    ?assertMatch(
        {error, #error{code = <<"23514">>, message = <<"source identity key is immutable">>}},
        elib_pg:query(C, PersonScopeSql, [B, A, Person])
    ),
    Identity = enterprise_external_identity_repo:next_id(),
    ok = intbe02_http_support:sql_exec(
        C,
        <<
            "INSERT INTO enterprise_external_identity "
            "(id,organization_id,integration_system_id,external_user_id,user_id,status) "
            "VALUES($1,$2,$3,$4,$5,'active')"
        >>,
        [Identity, Org, A, Person, User]
    ),
    ?assertMatch(
        {error, #error{code = <<"23514">>, message = <<"external identity source is immutable">>}},
        elib_pg:query(
            C,
            <<"UPDATE enterprise_external_identity SET integration_system_id=$1 WHERE id=$2">>,
            [B, Identity]
        )
    ),
    #{<<"source_id">> := A, <<"source_kind">> := <<"integration_system">>} =
        intbe02_http_support:one(
            C,
            <<"SELECT source_kind,source_id FROM enterprise_external_identity WHERE id=$1">>,
            [Identity]
        ).

assert_directory_guarded_down(C) ->
    {ok, Sql} = file:read_file(
        "priv/migrations/00000305_directory_source_identity_guards.down.sql"
    ),
    {ok, _, _} = epgsql:squery(C, <<"BEGIN">>),
    try
        Results = epgsql:squery(C, Sql),
        ?assertMatch([{error, #error{code = <<"23514">>}}], [E || {error, _} = E <- Results])
    after
        epgsql:squery(C, <<"ROLLBACK">>)
    end.
