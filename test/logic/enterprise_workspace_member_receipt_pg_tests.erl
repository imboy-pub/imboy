-module(enterprise_workspace_member_receipt_pg_tests).

-include_lib("eunit/include/eunit.hrl").

-define(PREFIX, <<"T07_INTTEST">>).
-define(TYPE, <<"workspace_member_governance">>).
-define(ORG, 986601).
-define(OWNER, 986602).
-define(SYSTEM, 986603).
-define(WORKSPACE, 986604).
-define(TARGET, 986605).
-define(CREDENTIAL, 986606).
-define(OTHER_SYSTEM, 986607).

workspace_member_receipt_pg_test_() ->
    case os:getenv("T07_INTTEST_PG_USER") of
        false -> [];
        _ -> {timeout, 900, {setup, fun setup/0, fun inttest_marker_db:release/1, fun tests/1}}
    end.

setup() ->
    ok = elib_tsid:init(#{dc_id => 1, node_id => 9}),
    State = inttest_marker_db:provision(#{
        env_prefix => ?PREFIX,
        candidate_template => true,
        connect_extra => #{codecs => [{epgsql_codec_rfc3339_bin, []}]}
    }),
    Conn = maps:get(conn, State),
    try
        exec(
            Conn,
            <<
                "INSERT INTO \"user\"(id,password,account,reg_ip,reg_cosv)"
                " VALUES ($1,'fixture','t07_receipt_owner','127.0.0.1','fixture')"
            >>,
            [?OWNER]
        ),
        exec(
            Conn,
            <<
                "INSERT INTO organization(id,name,owner_id,status)"
                " VALUES ($1,'T07 fixture',$2,'active')"
            >>,
            [?ORG, ?OWNER]
        ),
        exec(
            Conn,
            <<
                "INSERT INTO enterprise_integration_system(id,name,display_name,status)"
                " VALUES ($1,'t07_receipt_fixture','T07 fixture','active')"
            >>,
            [?SYSTEM]
        ),
        seed_scope(Conn),
        State
    catch
        Class:Reason:Stack ->
            inttest_marker_db:release(State),
            erlang:raise(Class, Reason, Stack)
    end.

tests(#{conn := Conn}) ->
    [
        {"T07 locks only active Human from authenticated workspace/source", fun() ->
            target_scope(Conn)
        end},
        {"rolled back receipt transaction leaves no T07 audit or receipt", fun() ->
            rollback(Conn)
        end},
        {"committed result replays same bytes and leaves exactly one T07 audit row", fun() ->
            replay(Conn)
        end}
    ].

seed_scope(Conn) ->
    exec(
        Conn,
        <<
            "INSERT INTO \"user\"(id,password,account,reg_ip,reg_cosv)"
            " VALUES ($1,'fixture','t07_receipt_target','127.0.0.1','fixture')"
        >>,
        [?TARGET]
    ),
    exec(
        Conn,
        <<
            "INSERT INTO organization_member(organization_id,user_id,role,status)"
            " VALUES ($1,$2,'member','active')"
        >>,
        [?ORG, ?TARGET]
    ),
    exec(
        Conn,
        <<
            "INSERT INTO workspace(id,name,owner_id,organization_id,status)"
            " VALUES ($1,'T07 fixture workspace',$2,$3,'active')"
        >>,
        [?WORKSPACE, ?OWNER, ?ORG]
    ),
    exec(
        Conn,
        <<
            "INSERT INTO enterprise_integration_access_key"
            " (id,integration_system_id,credential_prefix,status,signing_secret_enc)"
            " VALUES ($1,$2,'ibs_986606','active',$3)"
        >>,
        [?CREDENTIAL, ?SYSTEM, crypto:strong_rand_bytes(48)]
    ),
    exec(
        Conn,
        <<
            "INSERT INTO enterprise_integration_org_binding"
            " (system_id,external_organization_id,organization_id,enabled)"
            " VALUES ($1,'t07-org',$2,true)"
        >>,
        [?SYSTEM, ?ORG]
    ),
    exec(
        Conn,
        <<
            "INSERT INTO enterprise_integration_system(id,name,display_name,status)"
            " VALUES ($1,'t07_receipt_other','T07 other source','active')"
        >>,
        [?OTHER_SYSTEM]
    ),
    lists:foreach(
        fun({Source, External, Uid}) ->
            Id = elib_tsid:generate(enterprise_external_identity),
            exec(
                Conn,
                <<
                    "INSERT INTO enterprise_external_identity"
                    " (id,organization_id,integration_system_id,external_user_id,user_id,status)"
                    " VALUES ($1,$2,$3,$4,$5,'active')"
                >>,
                [Id, ?ORG, Source, External, Uid]
            )
        end,
        [
            {?SYSTEM, <<"t07-staff-fixture">>, ?TARGET},
            {?SYSTEM, <<"t07-owner-fixture">>, ?OWNER},
            {?OTHER_SYSTEM, <<"other-source-id">>, ?TARGET}
        ]
    ).

target_scope(Conn) ->
    Ctx = (context())#{authentication => hmac, credential_id => ?CREDENTIAL},
    exec(Conn, <<"BEGIN">>, []),
    try
        ?assertEqual(
            {ok, ?TARGET},
            enterprise_workspace_member_command:lock_active_target_tx(
                Conn, Ctx, ?WORKSPACE, <<"t07-staff-fixture">>
            )
        ),
        ?assertEqual(
            {error, invalid_request},
            enterprise_workspace_member_command:lock_active_target_tx(
                Conn, Ctx, ?WORKSPACE, <<"t07-owner-fixture">>
            )
        ),
        ?assertEqual(
            {error, identity_not_mapped},
            enterprise_workspace_member_command:lock_active_target_tx(
                Conn, Ctx, ?WORKSPACE, <<"other-source-id">>
            )
        ),
        ?assertEqual(
            {error, organization_boundary_violation},
            enterprise_workspace_member_command:lock_active_target_tx(
                Conn, Ctx#{organization_id => ?ORG + 1}, ?WORKSPACE, <<"t07-staff-fixture">>
            )
        ),
        ?assertEqual(
            {error, resource_not_found},
            enterprise_workspace_member_command:lock_active_target_tx(
                Conn, Ctx, ?WORKSPACE + 100, <<"t07-staff-fixture">>
            )
        ),
        ?assertEqual(
            ok,
            enterprise_workspace_member_command:authorize_target_tx(
                Conn, Ctx, ?WORKSPACE, <<"t07-staff-fixture">>, ?TARGET
            )
        ),
        ?assertEqual(
            {error, identity_not_mapped},
            enterprise_workspace_member_command:authorize_target_tx(
                Conn, Ctx, ?WORKSPACE, <<"t07-staff-fixture">>, ?TARGET + 1
            )
        ),
        ?assertEqual(
            {error, organization_boundary_violation},
            enterprise_workspace_member_command:lock_active_target_tx(
                Conn, Ctx#{credential_id => ?CREDENTIAL + 1}, ?WORKSPACE, <<"t07-staff-fixture">>
            )
        ),
        exec(
            Conn,
            <<
                "UPDATE organization_member SET status='suspended'"
                " WHERE organization_id=$1 AND user_id=$2"
            >>,
            [?ORG, ?TARGET]
        ),
        ?assertEqual(
            {error, identity_not_mapped},
            enterprise_workspace_member_command:lock_active_target_tx(
                Conn, Ctx, ?WORKSPACE, <<"t07-staff-fixture">>
            )
        )
    after
        exec(Conn, <<"ROLLBACK">>, [])
    end.

rollback(Conn) ->
    Ctx = context(),
    Key = <<"t07-rollback-fixture">>,
    Digest = digest(<<"remove">>),
    exec(Conn, <<"BEGIN">>, []),
    try
        ?assertEqual(
            {ok, inserted},
            enterprise_internal_idempotency:begin_tx(
                Conn, Ctx, ?TYPE, Key, Digest
            )
        ),
        ?assertMatch(
            {ok, _},
            enterprise_workspace_member_command:complete_tx(
                Conn, Ctx, ?WORKSPACE, ?TARGET, Key, command(remove)
            )
        ),
        ?assertEqual(1, audit_count(Conn))
    after
        exec(Conn, <<"ROLLBACK">>, [])
    end,
    ?assertEqual(0, audit_count(Conn)),
    exec(Conn, <<"BEGIN">>, []),
    try
        ?assertEqual(
            {ok, inserted},
            enterprise_internal_idempotency:begin_tx(
                Conn, Ctx, ?TYPE, Key, Digest
            )
        )
    after
        exec(Conn, <<"ROLLBACK">>, [])
    end.

replay(Conn) ->
    Ctx = context(),
    Key = <<"t07-replay-fixture">>,
    Digest = digest(<<"suspend">>),
    exec(Conn, <<"BEGIN">>, []),
    ?assertEqual(
        {ok, inserted},
        enterprise_internal_idempotency:begin_tx(
            Conn, Ctx, ?TYPE, Key, Digest
        )
    ),
    {ok, Response} = enterprise_workspace_member_command:complete_tx(
        Conn, Ctx, ?WORKSPACE, ?TARGET, Key, command(suspend)
    ),
    exec(Conn, <<"COMMIT">>, []),
    exec(Conn, <<"BEGIN">>, []),
    try
        ?assertMatch(
            {ok, replay, #{response_code := 200, response_body := Response}},
            enterprise_internal_idempotency:begin_tx(Conn, Ctx, ?TYPE, Key, Digest)
        ),
        ?assertEqual(
            {error, digest_conflict},
            enterprise_internal_idempotency:begin_tx(Conn, Ctx, ?TYPE, Key, digest(<<"restore">>))
        ),
        ?assertEqual(1, audit_count(Conn))
    after
        exec(Conn, <<"ROLLBACK">>, [])
    end.

context() ->
    #{organization_id => ?ORG, source_kind => integration_system, source_id => ?SYSTEM}.

command(Action) ->
    #{action => Action, external_user_id => <<"t07-staff-fixture">>}.

digest(Action) ->
    {ok, Digest} = enterprise_internal_idempotency:request_digest(
        <<"POST">>,
        <<"/api/internal/v1/workspaces/986604/members/governance">>,
        jsone:encode(#{<<"action">> => Action, <<"external_user_id">> => <<"t07-staff-fixture">>})
    ),
    Digest.

audit_count(Conn) ->
    {ok, [#{<<"count">> := Count}]} = elib_pg:query(
        Conn,
        <<
            "SELECT count(*) AS count FROM enterprise_audit_event"
            " WHERE organization_id=$1 AND resource_type='workspace' AND resource_id=$2"
        >>,
        [?ORG, ?WORKSPACE]
    ),
    Count.

exec(Conn, Sql, Params) ->
    case elib_pg:query(Conn, Sql, Params) of
        {ok, _} -> ok;
        {error, Error} -> error(Error)
    end.
