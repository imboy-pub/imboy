-module(enterprise_announcement_target_scope_repo_pg_tests).

-include_lib("eunit/include/eunit.hrl").

-define(ORG, 986701).
-define(OTHER_ORG, 986702).
-define(OWNER, 986703).
-define(WS, 986704).
-define(ARCHIVED, 986705).
-define(OTHER_WS, 986706).
-define(GROUP, 986707).
-define(CHANNEL, 986708).
-define(OTHER_GROUP, 986709).
-define(ARCHIVED_GROUP, 986710).
-define(DISABLED_CHANNEL, 986711).
-define(SYSTEM, 986712).

target_scope_pg_test_() ->
    case os:getenv("T08_INTTEST_PG_USER") of
        false -> [];
        _ -> {timeout, 900, {setup, fun setup/0, fun inttest_marker_db:release/1, fun tests/1}}
    end.

setup() ->
    State = inttest_marker_db:provision(#{
        env_prefix => <<"T08_INTTEST">>,
        connect_extra => #{codecs => [{epgsql_codec_rfc3339_bin, []}]},
        candidate_template => true
    }),
    Conn = maps:get(conn, State),
    try
        seed(Conn),
        State
    catch
        Class:Reason:Stack ->
            inttest_marker_db:release(State),
            erlang:raise(Class, Reason, Stack)
    end.

seed(Conn) ->
    exec(
        Conn,
        <<
            "INSERT INTO \"user\"(id,password,account,reg_ip,reg_cosv)"
            " VALUES ($1,'fixture','t08_target_owner','127.0.0.1','fixture')"
        >>,
        [?OWNER]
    ),
    exec(
        Conn,
        <<
            "INSERT INTO organization(id,name,owner_id,status)"
            " VALUES ($1,'T08 organization',$3,'active'),($2,'T08 other',$3,'active')"
        >>,
        [?ORG, ?OTHER_ORG, ?OWNER]
    ),
    exec(
        Conn,
        <<
            "INSERT INTO enterprise_integration_system(id,name,display_name,status,configuration_version)"
            " VALUES ($1,'t08_scope_system','T08 system','active',4)"
        >>,
        [?SYSTEM]
    ),
    exec(
        Conn,
        <<
            "INSERT INTO enterprise_integration_org_binding"
            " (system_id,external_organization_id,organization_id,enabled)"
            " VALUES ($1,'t08-active-organization',$2,true),($1,'t08-disabled-organization',$3,false)"
        >>,
        [?SYSTEM, ?ORG, ?OTHER_ORG]
    ),
    exec(
        Conn,
        <<
            "INSERT INTO workspace(id,name,owner_id,organization_id,status)"
            " VALUES ($1,'T08 active',$4,$5,'active'),($2,'T08 archived',$4,$5,'archived'),"
            " ($3,'T08 other',$4,$6,'active')"
        >>,
        [?WS, ?ARCHIVED, ?OTHER_WS, ?OWNER, ?ORG, ?OTHER_ORG]
    ),
    lists:foreach(
        fun({Id, Workspace}) ->
            exec(
                Conn,
                <<
                    "INSERT INTO \"group\"(id,type,join_limit,owner_uid,creator_uid,title,status,scope,workspace_id)"
                    " VALUES ($1,2,3,$2,$2,'T08 group',1,'workspace',$3)"
                >>,
                [Id, ?OWNER, Workspace]
            )
        end,
        [{?GROUP, ?WS}, {?OTHER_GROUP, ?OTHER_WS}, {?ARCHIVED_GROUP, ?ARCHIVED}]
    ),
    exec(
        Conn,
        <<
            "INSERT INTO channel(id,name,creator_uid,workspace_id,scope,status,version)"
            " VALUES ($1,'T08 active',$3,$4,'workspace',1,1),"
            " ($2,'T08 inactive',$3,$4,'workspace',0,1)"
        >>,
        [?CHANNEL, ?DISABLED_CHANNEL, ?OWNER, ?WS]
    ).

tests(#{conn := Conn} = State) ->
    [
        {"identifier mapping and exact configuration version required before writes", fun() ->
            configuration(Conn)
        end},
        {"valid same-organization targets plus empty replacement", fun() -> valid(Conn) end},
        {"cross-organization and unavailable targets reject the whole set", fun() ->
            denied(Conn)
        end},
        {"replace, audit and clear the grants under one version", fun() -> grants(Conn) end},
        {"only one connection can publish a given version", fun() -> concurrent_replace(State) end}
    ].

grants(Conn) ->
    ok = elib_tsid:init(#{dc_id => 1, node_id => 9}),
    exec(Conn, <<"BEGIN">>, []),
    try
        assert_grants(Conn)
    after
        exec(Conn, <<"ROLLBACK">>, [])
    end.

assert_grants(Conn) ->
    Replace = fun(Version, Targets) ->
        enterprise_announcement_targets_admin_logic:replace_tx(
            Conn, ?SYSTEM, ?ORG, {Version, Targets}, #{
                adm_user_id => ?OWNER, account => <<"t08_fixture">>
            }
        )
    end,
    Allowed = fun() ->
        enterprise_announcement_target_grant_repo:allowed_tx(Conn, ?SYSTEM, ?ORG, group, ?GROUP)
    end,
    Targets = [{group, ?GROUP}, {channel, ?CHANNEL}],
    ?assertEqual({ok, false}, Allowed()),
    ?assertMatch({ok, #{<<"configuration_version">> := 5}}, Replace(4, Targets)),
    ?assertEqual({ok, true}, Allowed()),
    ?assertMatch(
        {ok, #{<<"configuration_version">> := 5, <<"targets">> := [_, _]}},
        enterprise_announcement_targets_admin_logic:get_tx(Conn, ?SYSTEM, ?ORG)
    ),
    exec(Conn, <<"UPDATE channel SET status=0 WHERE id=$1">>, [?CHANNEL]),
    ?assertMatch(
        {ok, #{
            <<"targets">> := [
                #{<<"id">> := ?CHANNEL, <<"available">> := false},
                #{<<"id">> := ?GROUP, <<"available">> := true}
            ]
        }},
        enterprise_announcement_targets_admin_logic:get_tx(Conn, ?SYSTEM, ?ORG)
    ),
    exec(Conn, <<"UPDATE channel SET status=1 WHERE id=$1">>, [?CHANNEL]),
    ?assertThrow({rollback, version_conflict}, Replace(4, [])),
    ?assertMatch({ok, #{<<"configuration_version">> := 5}}, Replace(5, lists:reverse(Targets))),
    ?assertMatch({ok, #{<<"configuration_version">> := 6, <<"targets">> := []}}, Replace(5, [])),
    ?assertEqual({ok, false}, Allowed()),
    Sql = <<
        "SELECT detail->>'configuration_version' AS version, detail->>'adm_user_id' AS actor_id FROM enterprise_audit_event"
        " WHERE organization_id=$1 AND resource_id=$2 AND action='announcement_targets_replace'"
        " ORDER BY id"
    >>,
    ActorId = integer_to_binary(?OWNER),
    ?assertEqual(
        {ok, [
            #{<<"version">> => <<"5">>, <<"actor_id">> => ActorId},
            #{<<"version">> => <<"6">>, <<"actor_id">> => ActorId}
        ]},
        elib_pg:query(Conn, Sql, [?ORG, ?SYSTEM])
    ).

concurrent_replace(#{conn := Conn, server := Server, db := Db}) ->
    Opts = maps:merge(
        maps:without([maint_db, connect_extra], Server),
        (maps:get(connect_extra, Server, #{}))#{database => Db, timeout => 10000}
    ),
    {ok, Other} = inttest_marker_db:safe_connect(Opts),
    try
        exec(Conn, <<"BEGIN">>, []),
        exec(Other, <<"BEGIN">>, []),
        exec(Other, <<"SET LOCAL statement_timeout='5s'">>, []),
        Actor = #{adm_user_id => ?OWNER, account => <<"t08_fixture">>},
        Replace = fun(C, Targets) ->
            enterprise_announcement_targets_admin_logic:replace_tx(
                C, ?SYSTEM, ?ORG, {4, Targets}, Actor
            )
        end,
        ?assertMatch({ok, #{<<"configuration_version">> := 5}}, Replace(Conn, [{group, ?GROUP}])),
        Parent = self(),
        {Pid, Monitor} = spawn_monitor(fun() ->
            Parent ! {self(), catch Replace(Other, [{channel, ?CHANNEL}])}
        end),
        exec(Conn, <<"COMMIT">>, []),
        receive
            {Pid, Result} -> ?assertEqual({rollback, version_conflict}, Result)
        after 6000 ->
            error(t08_concurrent_replace_timeout)
        end,
        erlang:demonitor(Monitor, [flush]),
        exec(Other, <<"ROLLBACK">>, []),
        exec(Other, <<"BEGIN">>, []),
        ?assertMatch(
            {ok, #{
                <<"configuration_version">> := 5,
                <<"targets">> := [#{<<"id">> := ?GROUP}]
            }},
            enterprise_announcement_targets_admin_logic:get_tx(Other, ?SYSTEM, ?ORG)
        ),
        exec(Other, <<"COMMIT">>, [])
    after
        exec(Conn, <<"ROLLBACK">>, []),
        epgsql:close(Other)
    end.

configuration(Conn) ->
    exec(Conn, <<"BEGIN">>, []),
    try
        ?assertEqual(
            ok,
            enterprise_announcement_targets_admin_logic:lock_configuration_tx(
                Conn, ?SYSTEM, ?ORG, 4
            )
        ),
        ?assertEqual(
            {error, version_conflict},
            enterprise_announcement_targets_admin_logic:lock_configuration_tx(
                Conn, ?SYSTEM, ?ORG, 3
            )
        ),
        %% A disabled binding is still an identifier mapping, not a Root access gate.
        ?assertEqual(
            ok,
            enterprise_announcement_targets_admin_logic:lock_configuration_tx(
                Conn, ?SYSTEM, ?OTHER_ORG, 4
            )
        ),
        exec(
            Conn,
            <<
                "UPDATE enterprise_integration_org_binding"
                " SET enabled=false, revoked_at=now(), authorization_expires_at=now()-interval '1 day'"
                " WHERE system_id=$1 AND organization_id=$2"
            >>,
            [?SYSTEM, ?ORG]
        ),
        ?assertEqual(
            ok,
            enterprise_announcement_targets_admin_logic:lock_configuration_tx(
                Conn, ?SYSTEM, ?ORG, 4
            )
        ),
        %% No mapping row, or a row that does not pin an organization, fails closed.
        exec(
            Conn,
            <<"DELETE FROM enterprise_integration_org_binding WHERE system_id=$1 AND organization_id=$2">>,
            [?SYSTEM, ?ORG]
        ),
        ?assertEqual(
            {error, not_found},
            enterprise_announcement_targets_admin_logic:lock_configuration_tx(
                Conn, ?SYSTEM, ?ORG, 4
            )
        ),
        exec(
            Conn,
            <<"UPDATE enterprise_integration_org_binding SET organization_id=NULL WHERE system_id=$1 AND organization_id=$2">>,
            [?SYSTEM, ?OTHER_ORG]
        ),
        ?assertEqual(
            {error, not_found},
            enterprise_announcement_targets_admin_logic:lock_configuration_tx(
                Conn, ?SYSTEM, ?OTHER_ORG, 4
            )
        )
    after
        exec(Conn, <<"ROLLBACK">>, [])
    end.

valid(Conn) ->
    exec(Conn, <<"BEGIN">>, []),
    try
        {ok, Rows} = enterprise_announcement_target_scope_repo:validate_tx(
            Conn, ?ORG, [{group, ?GROUP}, {channel, ?CHANNEL}, {organization, ?ORG}]
        ),
        ?assertEqual(
            [?ORG, ?GROUP, ?CHANNEL], lists:sort([maps:get(<<"id">>, Row) || Row <- Rows])
        ),
        ?assert(lists:all(fun(Row) -> maps:get(<<"available">>, Row) end, Rows)),
        ?assertEqual(
            {ok, []}, enterprise_announcement_target_scope_repo:validate_tx(Conn, ?ORG, [])
        )
    after
        exec(Conn, <<"ROLLBACK">>, [])
    end.

denied(Conn) ->
    exec(Conn, <<"BEGIN">>, []),
    try
        lists:foreach(
            fun(Bad) ->
                ?assertEqual(
                    {error, invalid_request},
                    enterprise_announcement_target_scope_repo:validate_tx(
                        Conn, ?ORG, [{group, ?GROUP}, Bad]
                    )
                )
            end,
            [
                {group, ?OTHER_GROUP},
                {group, ?ARCHIVED_GROUP},
                {channel, ?DISABLED_CHANNEL},
                {organization, ?OTHER_ORG}
            ]
        )
    after
        exec(Conn, <<"ROLLBACK">>, [])
    end.

exec(Conn, Sql, Params) ->
    case elib_pg:query(Conn, Sql, Params) of
        {ok, _} -> ok;
        {error, Error} -> error(Error)
    end.
