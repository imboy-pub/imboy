%% Department appointment provenance on a disposable marker database.
-module(enterprise_department_admin_pg_tests).

-include_lib("eunit/include/eunit.hrl").
-include_lib("epgsql/include/epgsql.hrl").

-define(SUPPORT, intbe02_http_support).
-define(APP, organization_department_app).

department_admin_pg_test_() ->
    {timeout, 900,
        {setup, fun ?SUPPORT:setup_all/0, fun teardown/1, fun(State) ->
            [
                ?_test(local_takeover_and_release(State)),
                ?_test(source_requires_same_organization_binding(State)),
                ?_test(departure_clears_appointment(State)),
                {timeout, 60, ?_test(previous_head_roundtrip())},
                ?_test(scoped_department_admin_reads(State)),
                ?_test(directory_role_does_not_grant_resource_access(State))
            ]
        end}}.

teardown(State) ->
    try
        ?SUPPORT:teardown_all(State)
    after
        inttest_marker_db:release(State)
    end.

local_takeover_and_release(#{conn := Conn} = State) ->
    {Org, Owner, Dept, Uid} = member_fixture(State, <<"takeover">>, h_a1),
    System = source_binding(Conn, Org, Owner, <<"takeover">>),
    ok = seed_appointment(Conn, Dept, Uid, System),
    ?assertEqual(
        #{<<"is_admin">> => true, <<"admin_source_system_id">> => System},
        appointment(Conn, Dept, Uid)
    ),
    ?assertEqual({error, {actor_not_permitted, Uid}}, set_local(Org, Dept, Uid, Uid, true)),
    ?assertEqual(
        #{<<"is_admin">> => true, <<"admin_source_system_id">> => System},
        appointment(Conn, Dept, Uid)
    ),
    ?assertMatch({ok, #{is_admin := true}}, set_local(Org, Dept, Uid, Owner, true)),
    ?assertEqual(
        #{<<"is_admin">> => true, <<"admin_source_system_id">> => null},
        appointment(Conn, Dept, Uid)
    ),
    ?assertMatch({ok, #{idempotent := true}}, set_local(Org, Dept, Uid, Owner, true)),
    ?assertMatch({ok, #{is_admin := false}}, set_local(Org, Dept, Uid, Owner, false)),
    ?assertEqual(
        #{<<"is_admin">> => false, <<"admin_source_system_id">> => null},
        appointment(Conn, Dept, Uid)
    ).

source_requires_same_organization_binding(#{conn := Conn} = State) ->
    {Org, Owner, Dept, Uid} = member_fixture(State, <<"cross-org">>, h_a1),
    OtherOrg = ?SUPPORT:fixture(org_b, State),
    OtherOwner = owner(Conn, OtherOrg),
    System = source_binding(Conn, OtherOrg, OtherOwner, <<"cross-org">>),
    ?assertMatch({ok, #{is_admin := true}}, set_local(Org, Dept, Uid, Owner, true)),
    ?assertMatch(
        {error, #error{code = <<"23503">>}},
        elib_pg:execute(
            Conn,
            <<"UPDATE organization_department_member SET admin_source_system_id=$3 WHERE department_id=$1 AND user_id=$2">>,
            [Dept, Uid, System]
        )
    ),
    ?assertEqual(
        #{<<"is_admin">> => true, <<"admin_source_system_id">> => null},
        appointment(Conn, Dept, Uid)
    ).

departure_clears_appointment(#{conn := Conn} = State) ->
    {Org, Owner, Dept, Uid} = member_fixture(State, <<"departure">>, h_a3),
    System = source_binding(Conn, Org, Owner, <<"departure">>),
    ok = seed_appointment(Conn, Dept, Uid, System),
    ok = ?SUPPORT:sql_exec(
        Conn,
        <<"UPDATE organization_member SET status='removed' WHERE organization_id=$1 AND user_id=$2">>,
        [Org, Uid]
    ),
    ?assertEqual(
        #{<<"is_admin">> => false, <<"admin_source_system_id">> => null},
        appointment(Conn, Dept, Uid)
    ).

scoped_department_admin_reads(#{conn := Conn} = State) ->
    {Org, Owner, Dept, User} = member_fixture(State, <<"admin-reads">>, h_a1),
    System = source_binding(Conn, Org, Owner, <<"admin-reads">>),
    Scope = {<<"integration_system">>, System},
    ok = enterprise_directory_source_repo:sync_binding_projection_tx(
        Conn, System, <<"admin-reads">>, Org, null
    ),
    ok = enterprise_directory_source_repo:save_department_tx(
        Conn, Scope, Org, <<"admin-reads">>, Dept, #{<<"version">> => 1}
    ),
    ok = seed_appointment(Conn, Dept, User, System),
    ?assertMatch(
        {ok, [#{<<"user_id">> := User, <<"system_id">> := System}]},
        enterprise_directory_repo:page_department_admins_tx(Conn, Org, System, Dept, 0, 2)
    ),
    ?assertEqual(
        {ok, []},
        enterprise_directory_repo:page_department_admins_tx(Conn, Org, System, Dept, User, 2)
    ),
    ?assertEqual(
        {ok, []},
        enterprise_directory_repo:page_department_admins_tx(Conn, Org, System + 1, Dept, 0, 2)
    ),
    ?assertMatch({ok, #{is_admin := true}}, set_local(Org, Dept, User, Owner, true)),
    ?assertMatch({ok, #{idempotent := true}}, set_local(Org, Dept, User, Owner, true)),
    ?assertMatch(
        {ok, [#{<<"source">> := <<"local">>, <<"system_id">> := null}]},
        enterprise_directory_repo:page_department_admins_tx(Conn, Org, System, Dept, 0, 2)
    ),
    {ok, [
        #{
            <<"id">> := AuditId,
            <<"actor_user_id">> := Owner,
            <<"system_id">> := null,
            <<"user_id">> := User,
            <<"is_admin">> := true
        }
    ]} =
        enterprise_directory_repo:page_department_admin_audit_tx(Conn, Org, System, Dept, null, 2),
    ?assertEqual(
        {ok, []},
        enterprise_directory_repo:page_department_admin_audit_tx(
            Conn, Org, System, Dept, AuditId, 2
        )
    ),
    ?assertEqual(
        {ok, []},
        enterprise_directory_repo:page_department_admin_audit_tx(
            Conn, Org, System + 1, Dept, null, 2
        )
    ).

previous_head_roundtrip() ->
    State = inttest_marker_db:provision(#{
        env_prefix => <<"INTBE02_INTTEST">>, migration_target => 388
    }),
    Conn = maps:get(conn, State),
    try
        ok = seed_legacy_local_appointment(Conn),
        Config = #{conn => Conn, dir => imboy_migrate:get_scripts_path(), strict => true},
        ok = erlang_migrate:up(Config, 1),
        ?assertEqual({ok, 389, false}, erlang_migrate:version(Config)),
        ?assertEqual(
            #{<<"is_admin">> => true, <<"admin_source_system_id">> => null},
            appointment(Conn, 374003, 374001)
        ),
        ok = erlang_migrate:down(Config, 1),
        ?assertEqual({ok, 388, false}, erlang_migrate:version(Config)),
        ?assertMatch(
            {ok, _, []},
            epgsql:equery(
                Conn,
                <<"SELECT 1 FROM information_schema.columns WHERE table_schema=$1 AND table_name=$2 AND column_name=$3">>,
                [<<"public">>, <<"organization_department_member">>, <<"admin_source_system_id">>]
            )
        ),
        ?assertEqual(
            #{<<"is_admin">> => true},
            ?SUPPORT:one(
                Conn,
                <<"SELECT is_admin FROM organization_department_member WHERE department_id=374003 AND user_id=374001">>
            )
        ),
        ok = erlang_migrate:up(Config, 1),
        System = source_binding(Conn, 374002, 374001, <<"rollback-guard">>),
        ok = seed_appointment(Conn, 374003, 374001, System),
        {error, Reason} = erlang_migrate:down(Config, 1),
        ?assertNotEqual(
            nomatch,
            binary:match(
                iolist_to_binary(io_lib:format("~0p", [Reason])),
                <<"Rollback would convert source appointments into local appointments">>
            )
        ),
        ?assertEqual(
            #{<<"is_admin">> => true, <<"admin_source_system_id">> => System},
            appointment(Conn, 374003, 374001)
        )
    after
        inttest_marker_db:release(State)
    end.

seed_legacy_local_appointment(Conn) ->
    ok = ?SUPPORT:sql_exec(
        Conn,
        <<
            "INSERT INTO \"user\"(id,password,account,reg_ip,reg_cosv)"
            " VALUES(374001,'synthetic','legacy-department-owner','127.0.0.1','synthetic')"
        >>
    ),
    ok = ?SUPPORT:sql_exec(
        Conn,
        <<"INSERT INTO organization(id,name,owner_id,status) VALUES(374002,'legacy',374001,'active')">>
    ),
    ok = ?SUPPORT:sql_exec(
        Conn,
        <<"INSERT INTO organization_department(id,organization_id,name) VALUES(374003,374002,'legacy')">>
    ),
    ?SUPPORT:sql_exec(
        Conn,
        <<
            "INSERT INTO organization_department_member(organization_id,department_id,user_id,is_admin)"
            " VALUES(374002,374003,374001,true)"
        >>
    ).

directory_role_does_not_grant_resource_access(#{conn := Conn, port := Port} = State) ->
    {Org, Owner, Dept, Uid} = member_fixture(State, <<"resource-authorization">>, alice),
    Workspace = integer_to_binary(?SUPPORT:fixture(ws_a1, State)),
    Group = integer_to_binary(?SUPPORT:fixture(grp_human, State)),
    Channel = integer_to_binary(?SUPPORT:fixture(chn_a1, State)),
    Paths = [
        <<"/api/v1/workspaces/", Workspace/binary, "/members">>,
        <<"/api/v1/group/detail?gid=", Group/binary>>,
        <<"/api/v1/channel/", Channel/binary, "/messages">>
    ],
    Device = <<"department-auth-test-device">>,
    Version = <<"dept-auth">>,
    Platform = <<"synthetic">>,
    Package = <<"test.dept">>,
    SignKey = <<"synthetic-department-auth-test-key">>,
    ok = app_version_ds:set_sign_key(Platform, Version, Package, SignKey),
    Signature = elib_hasher:hmac_sha256(
        <<Device/binary, "|", Version/binary, "|", Platform/binary, "|", Package/binary>>,
        SignKey
    ),
    Headers = maps:merge(?SUPPORT:auth(token_ds:encrypt_token(Uid)), #{
        <<"cos">> => Platform,
        <<"vsn">> => Version,
        <<"pkg">> => Package,
        <<"did">> => Device,
        <<"method">> => <<"sha256">>,
        <<"sign">> => Signature
    }),
    CheckNoAccess = fun() ->
        lists:foreach(
            fun(Path) ->
                Response = ?SUPPORT:http(Port, <<"GET">>, Path, undefined, Headers),
                Body = jsone:decode(maps:get(body, Response)),
                ?assertMatch({Path, 403}, {Path, maps:get(<<"code">>, Body)})
            end,
            Paths
        )
    end,
    CheckNoAccess(),
    ?assertMatch({ok, #{is_admin := true}}, set_local(Org, Dept, Uid, Owner, true)),
    ?assertMatch(#{<<"is_admin">> := true}, appointment(Conn, Dept, Uid)),
    OrgBin = integer_to_binary(Org),
    Directory = <<"/api/v1/organizations/", OrgBin/binary, "/directory/departments">>,
    DirectoryResponse = ?SUPPORT:http(Port, <<"GET">>, Directory, undefined, Headers),
    ?assertMatch(#{<<"code">> := 0}, jsone:decode(maps:get(body, DirectoryResponse))),
    CheckNoAccess().

member_fixture(#{conn := Conn} = State, Name, User) ->
    Org = ?SUPPORT:fixture(org_a, State),
    Owner = owner(Conn, Org),
    Uid = ?SUPPORT:fixture(User, State),
    {ok, #{id := Dept}} = ?APP:create_department(Org, #{name => Name, actor_user_id => Owner}),
    {ok, _} = ?APP:add_member(Org, #{department_id => Dept, user_id => Uid, actor_user_id => Owner}),
    {Org, Owner, Dept, Uid}.

owner(Conn, Org) ->
    maps:get(
        <<"owner_id">>,
        ?SUPPORT:one(Conn, <<"SELECT owner_id FROM organization WHERE id=$1">>, [Org])
    ).

source_binding(Conn, Org, Owner, Name) ->
    System = elib_tsid:generate(enterprise_integration_system),
    ok = ?SUPPORT:sql_exec(
        Conn,
        <<"INSERT INTO enterprise_integration_system (id,name,display_name,status) VALUES ($1,$2,$2,'active')">>,
        [System, Name]
    ),
    ok = ?SUPPORT:sql_exec(
        Conn,
        <<
            "INSERT INTO enterprise_integration_org_binding"
            " (system_id,external_organization_id,organization_id,enabled,confirmed_owner_user_id,confirmed_at)"
            " VALUES($1,$2,$3,true,$4,now())"
        >>,
        [System, Name, Org, Owner]
    ),
    System.

seed_appointment(Conn, Dept, Uid, System) ->
    ?SUPPORT:sql_exec(
        Conn,
        <<
            "UPDATE organization_department_member SET is_admin=true,admin_source_system_id=$3"
            " WHERE department_id=$1 AND user_id=$2"
        >>,
        [Dept, Uid, System]
    ).

appointment(Conn, Dept, Uid) ->
    ?SUPPORT:one(
        Conn,
        <<"SELECT is_admin,admin_source_system_id FROM organization_department_member WHERE department_id=$1 AND user_id=$2">>,
        [Dept, Uid]
    ).

set_local(Org, Dept, Uid, Actor, Flag) ->
    ?APP:set_admin(Org, #{
        department_id => Dept, user_id => Uid, actor_user_id => Actor, admin => Flag
    }).
