-module(eb_pg_canonical_projection_pg_tests).

-include_lib("eunit/include/eunit.hrl").
-include("eunit_setup.hrl").

canonical_projection_pg_test_() ->
    {setup, fun setup/0, fun eunit_runner:eunit_cleanup_db/1, fun(_Conn) ->
        {timeout, 60, fun check_projection/0}
    end}.

setup() ->
    case eunit_runner:eunit_setup_with_db() of
        {ok, Conn} ->
            ok = eb_pg_test_fixture:ensure_purge_role(),
            Conn;
        {error, Reason} ->
            error({scratch_pg_required, Reason})
    end.

check_projection() ->
    Scope = eb_pg_test_fixture:new_scope(),
    try
        verify_projection(Scope)
    after
        eb_pg_test_fixture:cleanup(Scope)
    end.

verify_projection(#{org_id := Org, workspace_id := Workspace} = Scope) ->
    AcceptedAt = erlang:system_time(second) - 120,
    First = material(Scope, <<"wal-canonical-first">>, AcceptedAt),
    #{message := #{id := MessageId}} = First,
    Effects = #{audit_id => eb_pg_test_fixture:id(), asset_ids => [], actor_role => <<"seat">>},
    ok = project(Org, Workspace, First, Effects),
    {ok, #{created_at := AcceptedAt}} = eb_pg_store:fetch_message(Org, Workspace, MessageId),
    ok = project(Org, Workspace, First, Effects),
    ?assertEqual(1, eb_pg_test_fixture:count(Org, Workspace, messages)),
    ?assertEqual(1, eb_pg_test_fixture:count(Org, Workspace, audits)),
    ?assertMatch(
        {rollback, {enterprise_canonical_projection_failed, audit_projection_conflict}},
        project(Org, Workspace, First, Effects#{actor_role := <<"other-seat">>})
    ),
    Conflict = material(Scope, <<"wal-canonical-first">>, AcceptedAt),
    ?assertMatch(
        {rollback, {enterprise_canonical_projection_failed, canonical_projection_conflict}},
        project(Org, Workspace, Conflict, Effects)
    ),
    Second = material(Scope, <<"wal-canonical-rollback">>, AcceptedAt),
    #{message := #{id := RolledBackId}} = Second,
    ?assertMatch(
        {rollback, {enterprise_canonical_projection_failed, {sql, <<"23505">>, _}}},
        project(Org, Workspace, Second, Effects)
    ),
    ?assertEqual({error, not_found}, eb_pg_store:fetch_message(Org, Workspace, RolledBackId)),
    ?assertEqual(1, eb_pg_test_fixture:count(Org, Workspace, messages)),
    ?assertEqual(1, eb_pg_test_fixture:count(Org, Workspace, audits)).

material(Scope, ClientId, AcceptedAt) ->
    Org = maps:get(org_id, Scope),
    Workspace = maps:get(workspace_id, Scope),
    Policy = #{
        policy_id => maps:get(policy_id, Scope), policy_version => 1, retention_days => 1095
    },
    Params = #{
        conversation_id => maps:get(conversation_id, Scope),
        message_id => eb_pg_test_fixture:id(),
        client_msg_id => ClientId,
        body => <<"synthetic WAL accepted message">>,
        sender_type => business_identity,
        identity_id => maps:get(sales_identity_id, Scope),
        actor_user_id => maps:get(actor_user_id, Scope),
        key_ref => eb_pg_test_fixture:key_ref(1)
    },
    {ok, Material} = eb_pg_canonical_tx:prepare_accepted_message(
        Org, Workspace, Policy, Params, AcceptedAt
    ),
    Material.

project(Org, Workspace, Material, Effects) ->
    elib_pg:with_tx(fun(Conn) ->
        eb_pg_canonical_tx:project_accepted_in(Conn, Org, Workspace, Material, Effects)
    end).
