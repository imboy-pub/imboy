-module(organization_directory_departure_pg_tests).

-moduledoc """
B-33 real PostgreSQL closure for directory-source organization member removal.

Exercises the live organization_member_logic:directory_remove_tx path (direct
and through enterprise_directory_sync_logic:sync_tx) against a disposable
marker database: admin/member departures, primary owner guard, source scope
authorization, idempotent retries, concurrent duplicate requests, mid-flight
rollback, Journal revision fence/access revocation, audit actor/source
attribution, and the unchanged human removal path.
""".

-include_lib("eunit/include/eunit.hrl").

-define(ORG, 983100).
-define(WS, 983200).
-define(OWNER, 983001).
-define(FENCE, orgdm_departure_fence).
-define(ACCESS, organization_direct_conversation_access_ds).

departure_pg_test_() ->
    {timeout, 900, fun() -> isolated_pg_fixture:run(fun run/0) end}.

run() ->
    elib_tsid:init(#{dc_id => 1, node_id => 1, dc_bits => 3}),
    State = inttest_marker_db:provision(#{
        env_prefix => <<"DIRECTORY_DEPARTURE_INTTEST">>,
        connect_extra => #{codecs => [{epgsql_codec_rfc3339_bin, []}]},
        candidate_template => true
    }),
    try
        application:set_env(imboy, sql_driver, pgsql),
        application:set_env(imboy, postgre_aes_key, crypto:strong_rand_bytes(32)),
        application:set_env(imboy, journal_lease_tenant, {dedicated, <<"orgdm-departure-test">>}),
        ok = setup_pool(State),
        ok = setup_fence(),
        try
            Conn = maps:get(conn, State),
            {Ctx1, Ctx2} = seed(Conn),
            human_removal_path(Conn, Ctx1),
            non_managed_rejection(Conn, Ctx1, Ctx2),
            direct_member_removal(Conn, Ctx1),
            direct_admin_removal(Conn, Ctx1),
            sync_member_removal_and_idempotency(Conn, Ctx1),
            sync_admin_removal(Conn, Ctx1),
            primary_owner_rejected(Conn, Ctx1),
            rollback_mid_failure(Conn, Ctx1),
            concurrent_sync_and_duplicates(Conn, Ctx1),
            audit_attribution(Conn),
            directory_actor_roles(),
            ok
        after
            cleanup_fence()
        end
    after
        release_pool(),
        inttest_marker_db:release(State)
    end.

setup_pool(State) ->
    Server = maps:get(server, State),
    Db = maps:get(db, State),
    #{host := Host, port := Port, username := User, password := Pass} = Server,
    ConnOpts = #{
        host => Host,
        port => Port,
        username => User,
        password => Pass,
        database => Db,
        ssl => false,
        timeout => 10000,
        codecs => [{epgsql_codec_rfc3339_bin, []}]
    },
    {ok, _} = application:ensure_all_started(pooler),
    try_pooler(fun() -> pooler:rm_pool(pgsql) end),
    {ok, _} = pooler:new_pool(#{
        name => pgsql,
        max_count => 8,
        init_count => 2,
        start_mfa => {epgsql, connect, [ConnOpts]}
    }),
    ok.

release_pool() ->
    try_pooler(fun() -> pooler:rm_pool(pgsql) end),
    ok.

try_pooler(Fun) ->
    try
        Fun()
    catch
        _:_ -> ok
    end.

setup_fence() ->
    {module, _} = code:ensure_loaded(imboy_journal),
    ?FENCE = ets:new(?FENCE, [named_table, public, ordered_set]),
    ok = meck:new(imboy_journal, [non_strict, passthrough, no_link]),
    ok = meck:expect(imboy_journal, revision_fence, 3, fun fence/3),
    ok.

cleanup_fence() ->
    try_pooler(fun() -> meck:unload(imboy_journal) end),
    try_pooler(fun() -> ets:delete(?FENCE) end),
    ok.

seed(Conn) ->
    exec(
        Conn,
        <<
            "INSERT INTO \"user\""
            " (id,password,account,account_type,status,reg_ip,reg_cosv) VALUES"
            " (983001,'x','dep-owner',0,1,'127.0.0.1','x'),"
            " (983002,'x','dep-admin-direct',0,1,'127.0.0.1','x'),"
            " (983003,'x','dep-member-direct',0,1,'127.0.0.1','x'),"
            " (983004,'x','dep-admin-sync',0,1,'127.0.0.1','x'),"
            " (983005,'x','dep-member-sync',0,1,'127.0.0.1','x'),"
            " (983006,'x','dep-outsider',0,1,'127.0.0.1','x'),"
            " (983007,'x','dep-human-member',0,1,'127.0.0.1','x'),"
            " (983008,'x','dep-human-admin',0,1,'127.0.0.1','x'),"
            " (983009,'x','dep-human-admin-actor',0,1,'127.0.0.1','x'),"
            " (983010,'x','dep-concurrent-1',0,1,'127.0.0.1','x'),"
            " (983011,'x','dep-rollback',0,1,'127.0.0.1','x'),"
            " (983012,'x','dep-concurrent-2',0,1,'127.0.0.1','x')"
        >>,
        []
    ),
    exec(
        Conn,
        <<
            "INSERT INTO organization (id,name,owner_id,status,branding,settings)"
            " VALUES (983100,'dep-org',983001,'active','{}','{}')"
        >>,
        []
    ),
    exec(
        Conn,
        <<
            "INSERT INTO organization_member"
            " (organization_id,user_id,role,status,role_source_kind,joined_at) VALUES"
            " (983100,983007,'member','active',NULL,now()),"
            " (983100,983008,'admin','active','local',now()),"
            " (983100,983009,'admin','active','local',now())"
        >>,
        []
    ),
    exec(
        Conn,
        <<
            "INSERT INTO workspace (id,name,owner_id,status,organization_id,type)"
            " VALUES (983200,'dep-ws',983001,'active',983100,'project')"
        >>,
        []
    ),
    lists:foreach(
        fun(Uid) ->
            exec(
                Conn,
                <<
                    "INSERT INTO workspace_member (workspace_id,user_id,role,status)"
                    " VALUES (983200,$1,$2,'active')"
                >>,
                [
                    Uid,
                    case Uid of
                        983001 -> <<"owner">>;
                        _ -> <<"member">>
                    end
                ]
            )
        end,
        [983001, 983002, 983003, 983004, 983005, 983007, 983008, 983010, 983011, 983012]
    ),
    {Sys1, Cred1} = create_source(Conn, 983301, 983401, <<"dep-dir-1">>, <<"dep-fixture">>),
    {Sys2, Cred2} = create_source(Conn, 983302, 983402, <<"dep-dir-2">>, <<"dep-fixture-2">>),
    Ctx1 = #{
        source_kind => integration_system,
        source_id => Sys1,
        credential_id => Cred1,
        organization_id => ?ORG,
        authentication => hmac
    },
    Ctx2 = #{
        source_kind => integration_system,
        source_id => Sys2,
        credential_id => Cred2,
        organization_id => ?ORG,
        authentication => hmac
    },
    Body = body(1, [
        person(<<"owner_ext">>, <<"owner">>, 1, <<"active">>, <<"member">>),
        person(<<"admin_direct_ext">>, <<"admin_direct">>, 1, <<"active">>, <<"admin">>),
        person(<<"member_direct_ext">>, <<"member_direct">>, 1, <<"active">>, <<"member">>),
        person(<<"admin_sync_ext">>, <<"admin_sync">>, 1, <<"active">>, <<"member">>),
        person(<<"member_sync_ext">>, <<"member_sync">>, 1, <<"active">>, <<"member">>),
        person(<<"concurrent_1_ext">>, <<"concurrent_1">>, 1, <<"active">>, <<"member">>),
        person(<<"rollback_ext">>, <<"rollback">>, 1, <<"active">>, <<"member">>),
        person(<<"concurrent_2_ext">>, <<"concurrent_2">>, 1, <<"active">>, <<"member">>)
    ]),
    ?assertMatch({ok, applied, _}, sync(Ctx1, <<"seed-v1">>, Body)),
    lists:foreach(
        fun({Ext, Uid}) -> ?assertMatch({ok, _}, claim(Ctx1, Ext, Uid)) end,
        [
            {<<"owner_ext">>, ?OWNER},
            {<<"admin_direct_ext">>, 983002},
            {<<"member_direct_ext">>, 983003},
            {<<"admin_sync_ext">>, 983004},
            {<<"member_sync_ext">>, 983005},
            {<<"concurrent_1_ext">>, 983010},
            {<<"rollback_ext">>, 983011},
            {<<"concurrent_2_ext">>, 983012}
        ]
    ),
    exec(
        Conn,
        <<
            "UPDATE organization_member SET role='admin', role_source_kind='local',"
            " role_source_id=NULL WHERE organization_id=983100 AND user_id=983004"
        >>,
        []
    ),
    exec(
        Conn,
        <<
            "UPDATE enterprise_directory_membership_source SET managed=true"
            " WHERE organization_id=983100 AND external_user_id='owner_ext'"
        >>,
        []
    ),
    ?assertEqual(
        true,
        scalar(
            Conn,
            <<
                "SELECT bool_and(managed) AS value FROM enterprise_directory_membership_source"
                " WHERE organization_id=983100"
            >>,
            []
        )
    ),
    {Ctx1, Ctx2}.

create_source(Conn, SysId, KeyId, Name, ExternalOrg) ->
    Prefix = <<"ibs_", (integer_to_binary(KeyId))/binary>>,
    exec(
        Conn,
        <<
            "INSERT INTO enterprise_integration_system"
            " (id, name, display_name, status) VALUES ($1, $2, $3, 'active')"
        >>,
        [SysId, Name, Name]
    ),
    exec(
        Conn,
        <<
            "INSERT INTO enterprise_integration_access_key"
            " (id, integration_system_id, credential_prefix, signing_secret_enc, status)"
            " VALUES ($1, $2, $3, $4, 'active')"
        >>,
        [KeyId, SysId, Prefix, crypto:strong_rand_bytes(32)]
    ),
    exec(
        Conn,
        <<
            "INSERT INTO enterprise_directory_organization_source"
            " (integration_system_id,external_organization_id,organization_id,enabled,"
            "  authorization_expires_at)"
            " VALUES ($1,$2,983100,true,clock_timestamp()+interval '1 day')"
        >>,
        [SysId, ExternalOrg]
    ),
    {SysId, KeyId}.

body(Version, Persons) ->
    #{
        <<"organization">> => #{
            <<"external_id">> => <<"dep-fixture">>,
            <<"name">> => <<"dep-org">>,
            <<"version">> => Version
        },
        <<"departments">> => [],
        <<"persons">> => Persons
    }.

person(Ext, Name, Version, Status, Role) ->
    #{
        <<"external_user_id">> => Ext,
        <<"display_name">> => Name,
        <<"source_status">> => <<"active">>,
        <<"source_version">> => Version,
        <<"membership">> => #{
            <<"version">> => Version,
            <<"status">> => Status,
            <<"department_external_ids">> => [],
            <<"role">> => Role
        }
    }.

removed_person(Ext, Version, Role) ->
    person(Ext, Ext, Version, <<"removed">>, Role).

sync(Ctx, Key, Body) ->
    elib_pg:with_tx(fun(Conn) ->
        enterprise_directory_sync_logic:sync_tx(Conn, Ctx, Key, Body)
    end).

claim(Ctx, Ext, Uid) ->
    elib_pg:with_tx(fun(Conn) ->
        enterprise_directory_sync_logic:claim_and_project_tx(Conn, Ctx, Ext, Uid)
    end).

direct_remove(Ctx, TargetUid) ->
    elib_pg:with_tx(fun(Conn) ->
        organization_member_logic:directory_remove_tx(Conn, Ctx, ?ORG, TargetUid)
    end).

human_removal_path(Conn, Ctx1) ->
    %% Human member removal keeps actor=uid attribution and directory source
    %% attribution must be absent.
    BeforeHuman = snapshot(Conn, 983007),
    ?assertMatch({ok, _}, organization_member_logic:remove(?OWNER, ?ORG, 983007)),
    assert_removed_state(Conn, 983007),
    assert_fence_inactive(983007),
    HumanEvent = removal_event(983007),
    ?assertEqual(?OWNER, maps:get(<<"actor_user_id">>, HumanEvent)),
    ?assertEqual(<<"human">>, maps:get(<<"actor_role">>, HumanEvent)),
    HumanDetail = maps:get(<<"detail">>, HumanEvent),
    ?assertEqual(false, maps:is_key(<<"source_kind">>, HumanDetail)),
    ?assertNotEqual(BeforeHuman, snapshot(Conn, 983007)),

    %% A non-primary admin still cannot remove an admin.
    BeforeAdmin = snapshot(Conn, 983008),
    ?assertMatch({error, {403, _}}, organization_member_logic:remove(983009, ?ORG, 983008)),
    ?assertEqual(BeforeAdmin, snapshot(Conn, 983008)),

    %% The primary Owner can remove a local admin; audit stays human.
    ?assertMatch({ok, _}, organization_member_logic:remove(?OWNER, ?ORG, 983008)),
    assert_removed_state(Conn, 983008),
    AdminEvent = removal_event(983008),
    ?assertEqual(?OWNER, maps:get(<<"actor_user_id">>, AdminEvent)),
    ?assertEqual(<<"human">>, maps:get(<<"actor_role">>, AdminEvent)),

    %% Primary owner cannot be removed through the human path.
    BeforeOwner = snapshot(Conn, ?OWNER),
    ?assertMatch({error, {409, _}}, organization_member_logic:remove(?OWNER, ?ORG, ?OWNER)),
    ?assertEqual(BeforeOwner, snapshot(Conn, ?OWNER)),
    _ = Ctx1,
    ok.

non_managed_rejection(Conn, Ctx1, Ctx2) ->
    BeforeOutsider = snapshot(Conn, 983006),
    ?assertEqual(
        {error, directory_membership_not_managed},
        direct_remove(Ctx1, 983006)
    ),
    ?assertEqual(BeforeOutsider, snapshot(Conn, 983006)),

    %% App2 is authorized for the org but does not manage App1's member.
    BeforeMember = snapshot(Conn, 983003),
    ?assertEqual(
        {error, directory_membership_not_managed},
        direct_remove(Ctx2, 983003)
    ),
    ?assertEqual(BeforeMember, snapshot(Conn, 983003)),

    %% Revoked credential fails at authorize_tx, before member authorization.
    exec(
        Conn,
        <<
            "UPDATE enterprise_integration_access_key SET status='revoked',"
            " revoked_at=clock_timestamp() WHERE id=$1"
        >>,
        [maps:get(credential_id, Ctx2)]
    ),
    ?assertEqual({error, organization_boundary_violation}, direct_remove(Ctx2, 983003)),
    ?assertEqual(BeforeMember, snapshot(Conn, 983003)),
    ok.

direct_member_removal(Conn, Ctx1) ->
    ?assertMatch({ok, #{role := <<"member">>}}, ?ACCESS:member(?ORG, 983003)),
    ?assertMatch({ok, _}, ?ACCESS:admit(?ORG, ?OWNER, 983003)),
    Result = direct_remove(Ctx1, 983003),
    ?assertMatch({ok, #{status := <<"removed">>, user_id := 983003}}, Result),
    ?assertMatch(
        [#{status := <<"removed">>, workspace_id := 983200}],
        maps:get(affected_workspaces, element(2, Result))
    ),
    assert_removed_state(Conn, 983003),
    assert_fence_inactive(983003),
    assert_access_revoked(983003),
    Event = removal_event(983003),
    assert_directory_audit(Event, 983003, maps:get(source_id, Ctx1)),
    _ = Conn,
    ok.

direct_admin_removal(Conn, Ctx1) ->
    ?assertMatch({ok, #{role := <<"admin">>}}, ?ACCESS:member(?ORG, 983002)),
    ?assertMatch({ok, _}, ?ACCESS:admit(?ORG, ?OWNER, 983002)),
    ?assertMatch({ok, #{status := <<"removed">>}}, direct_remove(Ctx1, 983002)),
    assert_removed_state(Conn, 983002),
    assert_fence_inactive(983002),
    assert_access_revoked(983002),
    assert_directory_audit(removal_event(983002), 983002, maps:get(source_id, Ctx1)),
    ok.

sync_member_removal_and_idempotency(Conn, Ctx1) ->
    BeforeAudits = removal_audit_count(Conn, 983005),
    BeforeState = snapshot(Conn, 983005),
    Body = body(2, [removed_person(<<"member_sync_ext">>, 2, <<"member">>)]),
    ?assertMatch({ok, applied, _}, sync(Ctx1, <<"remove-member-sync">>, Body)),
    assert_removed_state(Conn, 983005),
    assert_fence_inactive(983005),
    assert_access_revoked(983005),
    ?assertEqual(BeforeAudits + 1, removal_audit_count(Conn, 983005)),
    assert_directory_audit(removal_event(983005), 983005, maps:get(source_id, Ctx1)),
    Offboard = offboarding_ts(Conn, <<"member_sync_ext">>),
    ?assert(is_binary(Offboard)),

    %% Same request key replays the stored response; no side effects.
    ?assertMatch(
        {ok, replay, #{response_code := 200}},
        sync(Ctx1, <<"remove-member-sync">>, Body)
    ),
    ?assertEqual(BeforeAudits + 1, removal_audit_count(Conn, 983005)),
    ?assertEqual(Offboard, offboarding_ts(Conn, <<"member_sync_ext">>)),

    %% The same payload under a new key is a version replay, still idempotent.
    ?assertMatch({ok, applied, _}, sync(Ctx1, <<"remove-member-sync-retry">>, Body)),
    ?assertEqual(BeforeAudits + 1, removal_audit_count(Conn, 983005)),
    ?assertEqual(Offboard, offboarding_ts(Conn, <<"member_sync_ext">>)),

    %% A later source version that still reports removed stays idempotent.
    Body3 = body(3, [removed_person(<<"member_sync_ext">>, 3, <<"member">>)]),
    ?assertMatch({ok, applied, _}, sync(Ctx1, <<"remove-member-sync-v3">>, Body3)),
    ?assertEqual(BeforeAudits + 1, removal_audit_count(Conn, 983005)),
    ?assertEqual(Offboard, offboarding_ts(Conn, <<"member_sync_ext">>)),
    assert_removed_state(Conn, 983005),
    ?assertNotEqual(BeforeState, snapshot(Conn, 983005)),
    ok.

sync_admin_removal(Conn, Ctx1) ->
    BeforeAudits = removal_audit_count(Conn, 983004),
    Body = body(4, [removed_person(<<"admin_sync_ext">>, 2, <<"member">>)]),
    ?assertMatch({ok, applied, _}, sync(Ctx1, <<"remove-admin-sync">>, Body)),
    assert_removed_state(Conn, 983004),
    assert_fence_inactive(983004),
    assert_access_revoked(983004),
    ?assertEqual(BeforeAudits + 1, removal_audit_count(Conn, 983004)),
    assert_directory_audit(removal_event(983004), 983004, maps:get(source_id, Ctx1)),
    ok.

primary_owner_rejected(Conn, Ctx1) ->
    BeforeOwner = snapshot(Conn, ?OWNER),
    ?assertMatch({error, {409, _}}, direct_remove(Ctx1, ?OWNER)),
    ?assertEqual(BeforeOwner, snapshot(Conn, ?OWNER)),

    Body = body(5, [removed_person(<<"owner_ext">>, 2, <<"member">>)]),
    BeforeSource = source_version(Conn),
    BeforeSynced = synced_audit_count(Conn),
    ?assertMatch({error, {409, _}}, sync(Ctx1, <<"remove-owner-sync">>, Body)),
    ?assertEqual(BeforeOwner, snapshot(Conn, ?OWNER)),
    ?assertEqual(BeforeSource, source_version(Conn)),
    ?assertEqual(BeforeSynced, synced_audit_count(Conn)),
    ok.

rollback_mid_failure(Conn, Ctx1) ->
    exec(
        Conn,
        <<
            "INSERT INTO project (id,workspace_id,name,owner_id,status)"
            " VALUES (983300,983200,'dep-rollback-project',983011,'active')"
        >>,
        []
    ),
    try
        BeforeState = snapshot(Conn, 983011),
        BeforeSynced = synced_audit_count(Conn),
        BeforeSource = source_version(Conn),
        ?assertMatch(
            {error, {membership_conflict, _}},
            direct_remove(Ctx1, 983011)
        ),
        ?assertEqual(BeforeState, snapshot(Conn, 983011)),
        ?assertEqual(BeforeSynced, synced_audit_count(Conn)),

        Body = body(6, [removed_person(<<"rollback_ext">>, 2, <<"member">>)]),
        ?assertMatch(
            {error, {membership_conflict, _}},
            sync(Ctx1, <<"remove-rollback-sync">>, Body)
        ),
        ?assertEqual(BeforeState, snapshot(Conn, 983011)),
        ?assertEqual(BeforeSynced, synced_audit_count(Conn)),
        ?assertEqual(BeforeSource, source_version(Conn)),
        ok
    after
        exec(Conn, <<"DELETE FROM project WHERE id=983300">>, [])
    end.

concurrent_sync_and_duplicates(Conn, Ctx1) ->
    %% Duplicate requests with the same Idempotency-Key serialize and replay.
    Body1 = body(5, [removed_person(<<"concurrent_1_ext">>, 2, <<"member">>)]),
    Before1 = removal_audit_count(Conn, 983010),
    {R1, R2} = concurrently(
        fun() -> sync(Ctx1, <<"dep-concurrent-key">>, Body1) end,
        fun() -> sync(Ctx1, <<"dep-concurrent-key">>, Body1) end
    ),
    assert_ok_sync(R1),
    assert_ok_sync(R2),
    ?assertEqual(
        1,
        length([R || R <- [R1, R2], element(1, R) =:= ok, element(2, R) =:= applied])
    ),
    ?assertEqual(Before1 + 1, removal_audit_count(Conn, 983010)),
    assert_removed_state(Conn, 983010),
    assert_fence_inactive(983010),

    %% Concurrent requests with distinct keys converge to one removal.
    Body2 = body(6, [removed_person(<<"concurrent_2_ext">>, 2, <<"member">>)]),
    Before2 = removal_audit_count(Conn, 983012),
    {S1, S2} = concurrently(
        fun() -> sync(Ctx1, <<"dep-concurrent-key-a">>, Body2) end,
        fun() -> sync(Ctx1, <<"dep-concurrent-key-b">>, Body2) end
    ),
    assert_ok_sync(S1),
    assert_ok_sync(S2),
    ?assertEqual(Before2 + 1, removal_audit_count(Conn, 983012)),
    assert_removed_state(Conn, 983012),
    assert_fence_inactive(983012),
    ok.

audit_attribution(Conn) ->
    {ok, Events} = organization_direct_conversation_audit:replay_org(?ORG, #{<<"size">> => 100}),
    Directory = [
        E
     || E <- Events,
        maps:get(<<"action">>, E) =:= <<"permission.member_remove">>,
        maps:get(<<"actor_user_id">>, E) =:= null
    ],
    ?assert(length(Directory) >= 6),
    lists:foreach(
        fun(E) ->
            ?assertEqual(<<"enterprise_integration_system">>, maps:get(<<"actor_role">>, E)),
            Detail = maps:get(<<"detail">>, E),
            ?assertEqual(<<"integration_system">>, maps:get(<<"source_kind">>, Detail)),
            ?assert(is_integer(maps:get(<<"source_id">>, Detail))),
            ?assertEqual(<<"ok">>, maps:get(<<"result">>, Detail)),
            ?assertEqual(<<"removed">>, maps:get(<<"to_status">>, Detail))
        end,
        Directory
    ),
    Human = [
        E
     || E <- Events,
        maps:get(<<"action">>, E) =:= <<"permission.member_remove">>,
        maps:get(<<"actor_user_id">>, E) =:= ?OWNER
    ],
    ?assertEqual(2, length(Human)),
    lists:foreach(
        fun(E) ->
            ?assertEqual(<<"human">>, maps:get(<<"actor_role">>, E)),
            ?assertEqual(false, maps:is_key(<<"source_kind">>, maps:get(<<"detail">>, E)))
        end,
        Human
    ),
    %% Nothing writes a synthetic user id (0/owner) for directory removals.
    ?assertEqual(
        0,
        scalar(
            Conn,
            <<
                "SELECT count(*) AS value FROM enterprise_audit_event"
                " WHERE organization_id=983100 AND action='permission.member_remove'"
                " AND actor_role <> 'human' AND actor_user_id IS NOT NULL"
            >>,
            []
        )
    ),
    ok.

directory_actor_roles() ->
    Result = elib_pg:with_tx(fun(Conn) ->
        {ok, _} = organization_direct_conversation_audit:record_tx(
            Conn,
            ?ORG,
            null,
            <<"test.integration_source">>,
            {directory_source, {<<"integration_system">>, 777}},
            null,
            ok,
            null,
            #{}
        ),
        {ok, Rows} = elib_pg:query(
            Conn,
            <<
                "SELECT actor_user_id, actor_role, detail->>'source_kind' AS source_kind,"
                " (detail->>'source_id')::bigint AS source_id"
                " FROM enterprise_audit_event"
                " WHERE organization_id=$1 AND action='test.integration_source'"
                " ORDER BY id DESC LIMIT 1"
            >>,
            [?ORG]
        ),
        throw({abort_tx, {test_rollback, Rows}})
    end),
    ?assertMatch({error, {test_rollback, [_]}}, Result),
    {error, {test_rollback, [Row]}} = Result,
    ?assertEqual(null, maps:get(<<"actor_user_id">>, Row)),
    ?assertEqual(<<"enterprise_integration_system">>, maps:get(<<"actor_role">>, Row)),
    ?assertEqual(<<"integration_system">>, maps:get(<<"source_kind">>, Row)),
    ?assertEqual(777, maps:get(<<"source_id">>, Row)),
    ok.

assert_ok_sync({ok, applied, _}) -> ok;
assert_ok_sync({ok, replay, _}) -> ok;
assert_ok_sync(Other) -> error({unexpected_sync_result, Other}).

concurrently(Fun1, Fun2) ->
    Parent = self(),
    Ref = make_ref(),
    Spawn = fun(Tag, Fun) ->
        spawn(fun() ->
            receive
                {go, Ref} ->
                    Result =
                        try
                            Fun()
                        catch
                            Class:Reason -> {exception, Class, Reason}
                        end,
                    Parent ! {Ref, Tag, Result}
            end
        end)
    end,
    P1 = Spawn(1, Fun1),
    P2 = Spawn(2, Fun2),
    P1 ! {go, Ref},
    P2 ! {go, Ref},
    R1 =
        receive
            {Ref, 1, Result1} -> Result1
        after 30000 -> error(concurrent_worker_1_timeout)
        end,
    R2 =
        receive
            {Ref, 2, Result2} -> Result2
        after 30000 -> error(concurrent_worker_2_timeout)
        end,
    {R1, R2}.

assert_removed_state(Conn, Uid) ->
    ?assertEqual(<<"removed">>, org_member_status(Conn, Uid)),
    ?assertEqual(<<"removed">>, ws_member_status(Conn, Uid)),
    ?assertMatch({error, not_found}, organization_member_repo:find_active(?ORG, Uid, <<"role">>)).

assert_fence_inactive(Uid) ->
    Key = <<
        "organization-member:",
        (integer_to_binary(?ORG))/binary,
        ":",
        (integer_to_binary(Uid))/binary
    >>,
    ?assertMatch([{_, {resolved, _, <<"inactive">>}}], ets:lookup(?FENCE, Key)).

assert_access_revoked(Uid) ->
    ?assertEqual({error, revoked}, ?ACCESS:member(?ORG, Uid)),
    ?assertEqual({error, revoked}, ?ACCESS:admit(?ORG, ?OWNER, Uid)),
    ?assertEqual({error, revoked}, ?ACCESS:deliver(?ORG, Uid, os:system_time(millisecond))),
    ?assertEqual({error, revoked}, ?ACCESS:attachment_member(?ORG, Uid)).

assert_directory_audit(Event, TargetUid, SysId) ->
    ?assertEqual(null, maps:get(<<"actor_user_id">>, Event)),
    ?assertEqual(<<"enterprise_integration_system">>, maps:get(<<"actor_role">>, Event)),
    Detail = maps:get(<<"detail">>, Event),
    ?assertEqual(TargetUid, maps:get(<<"target_user_id">>, Detail)),
    ?assertEqual(TargetUid, maps:get(<<"peer_user_id">>, Detail)),
    ?assertEqual(<<"permission.member_remove">>, maps:get(<<"action">>, Detail)),
    ?assertEqual(<<"ok">>, maps:get(<<"result">>, Detail)),
    ?assertEqual(<<"active">>, maps:get(<<"from_status">>, Detail)),
    ?assertEqual(<<"removed">>, maps:get(<<"to_status">>, Detail)),
    ?assertEqual(<<"integration_system">>, maps:get(<<"source_kind">>, Detail)),
    ?assertEqual(SysId, maps:get(<<"source_id">>, Detail)),
    ok.

removal_event(TargetUid) ->
    {ok, Events} = organization_direct_conversation_audit:replay_org(?ORG, #{<<"size">> => 100}),
    case
        [
            E
         || E <- Events,
            maps:get(<<"action">>, E) =:= <<"permission.member_remove">>,
            maps:get(<<"target_user_id">>, maps:get(<<"detail">>, E), null) =:= TargetUid
        ]
    of
        [Event | _] -> Event;
        [] -> error({missing_removal_audit, TargetUid})
    end.

snapshot(Conn, Uid) ->
    scalar(
        Conn,
        <<
            "SELECT jsonb_build_object("
            "'org_member',(SELECT to_jsonb(m) FROM organization_member m"
            " WHERE organization_id=$1 AND user_id=$2),"
            "'ws_member',(SELECT to_jsonb(w) FROM workspace_member w"
            " WHERE workspace_id=$3 AND user_id=$2),"
            "'member_source',(SELECT to_jsonb(s) FROM enterprise_directory_membership_source s"
            " WHERE organization_id=$1 AND projected_user_id=$2),"
            "'removal_audits',(SELECT count(*) FROM enterprise_audit_event e"
            " WHERE e.organization_id=$1 AND e.action='permission.member_remove'"
            " AND e.detail->>'target_user_id'=$4),"
            "'synced_audits',(SELECT count(*) FROM enterprise_audit_event e"
            " WHERE e.organization_id=$1 AND e.action='directory.synced'),"
            "'source_version',(SELECT max(source_version) FROM enterprise_directory_organization_source"
            " WHERE organization_id=$1)"
            ")::text AS value"
        >>,
        [?ORG, Uid, ?WS, integer_to_binary(Uid)]
    ).

removal_audit_count(Conn, Uid) ->
    scalar(
        Conn,
        <<
            "SELECT count(*) AS value FROM enterprise_audit_event"
            " WHERE organization_id=$1 AND action='permission.member_remove'"
            " AND detail->>'target_user_id'=$2"
        >>,
        [?ORG, integer_to_binary(Uid)]
    ).

synced_audit_count(Conn) ->
    scalar(
        Conn,
        <<
            "SELECT count(*) AS value FROM enterprise_audit_event"
            " WHERE organization_id=$1 AND action='directory.synced'"
        >>,
        [?ORG]
    ).

source_version(Conn) ->
    scalar(
        Conn,
        <<
            "SELECT source_version AS value FROM enterprise_directory_organization_source"
            " WHERE organization_id=$1 AND external_organization_id='dep-fixture'"
        >>,
        [?ORG]
    ).

offboarding_ts(Conn, Ext) ->
    scalar(
        Conn,
        <<
            "SELECT offboarding_member_updated_at::text AS value"
            " FROM enterprise_directory_membership_source"
            " WHERE organization_id=$1 AND external_user_id=$2"
        >>,
        [?ORG, Ext]
    ).

org_member_status(Conn, Uid) ->
    scalar(
        Conn,
        <<"SELECT status AS value FROM organization_member WHERE organization_id=$1 AND user_id=$2">>,
        [?ORG, Uid]
    ).

ws_member_status(Conn, Uid) ->
    scalar(
        Conn,
        <<"SELECT status AS value FROM workspace_member WHERE workspace_id=$1 AND user_id=$2">>,
        [?WS, Uid]
    ).

exec(Conn, Sql, Params) ->
    {ok, _} = elib_pg:query(Conn, Sql, Params),
    ok.

scalar(Conn, Sql, Params) ->
    {ok, [#{<<"value">> := Value}]} = elib_pg:query(Conn, Sql, Params),
    Value.

%% In-memory double of the Journal revision fence (prepare / resolve / read).
fence(_Tenant, {read, Key}, _Timeout) ->
    {ok, fence_state(Key), leader};
fence(_Tenant, {read_many, Keys}, _Timeout) ->
    {ok, {ok, maps:from_list([{Key, fence_state(Key)} || Key <- Keys])}, leader};
fence(_Tenant, {prepare, Key, Revision, <<>>}, _Timeout) ->
    true = ets:insert(?FENCE, {Key, {pending, Revision}}),
    {ok, ok, leader};
fence(_Tenant, {resolve, Key, Revision, Value}, _Timeout) ->
    case ets:lookup(?FENCE, Key) of
        [{_, {pending, Revision}}] ->
            true = ets:insert(?FENCE, {Key, {resolved, Revision, Value}}),
            {ok, ok, leader};
        [{_, {resolved, Revision, Value}}] ->
            {ok, ok, leader};
        _ ->
            {ok, {error, revision_fence_conflict}, leader}
    end;
fence(_Tenant, _Other, _Timeout) ->
    {ok, {error, invalid_revision_fence}, leader}.

fence_state(Key) ->
    case ets:lookup(?FENCE, Key) of
        [{_, State}] -> State;
        [] -> missing
    end.
