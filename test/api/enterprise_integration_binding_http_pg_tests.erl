-module(enterprise_integration_binding_http_pg_tests).

-include_lib("eunit/include/eunit.hrl").
-include_lib("epgsql/include/epgsql.hrl").

-define(INTERNAL, <<"/api/internal/v1/integration/bindings">>).
-define(ADMIN, <<"/api/adm/enterprise/integration/bindings">>).
-define(ADM_ID, 983820).

binding_http_test_() ->
    {timeout, 900,
        {setup, fun intbe02_http_support:setup_all/0, fun teardown/1, fun(State) ->
            [?_test(replay_ttl(State)), ?_test(lifecycle(State)), ?_test(source_topology(State))]
        end}}.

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
    assert_denied(C, Sys, Key, Ext),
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
    assert_denied(C, Sys, Key, Ext),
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
    assert_denied(C, Sys, Key, Ext),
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
