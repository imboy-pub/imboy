-module(msg_journal_organization_member_revision_tests).

-include_lib("eunit/include/eunit.hrl").

-define(PENDING_ORG_USER_SQL, <<
    "SELECT EXISTS(SELECT 1 FROM public.enterprise_group_system_mutation_intent",
    " i WHERE i.settled_at IS NULL AND organization_id=$1 AND EXISTS (SELECT 1 ",
    "FROM public.enterprise_group_system_mutation_target t WHERE t.operation_id=i.operation_id ",
    "AND t.user_id=$2)) AS pending"
>>).


pg_internal_authority_prepares_org_dm_revision_with_journal_test() ->
    with_pg_internal_authority({dedicated, <<"synthetic">>}, fun() ->
        ?assertEqual(
            ok, msg_journal_organization_member_revision:prepare_change_tx(self(), 900, 101)
        ),
        ?assertEqual(1, meck:num_calls(elib_pg, query, [self(), ?PENDING_ORG_USER_SQL, [900, 101]])),
        ?assertEqual(
            1,
            meck:num_calls(journal_revision_guard, prepare_tx, [
                self(), <<"organization-member:900:101">>, '_'
            ])
        )
    end).

pg_only_deployment_does_not_require_journal_test() ->
    with_pg_internal_authority(undefined, fun() ->
        ?assertEqual(
            ok, msg_journal_organization_member_revision:prepare_change_tx(self(), 900, 101)
        ),
        ?assertEqual(1, meck:num_calls(elib_pg, query, [self(), ?PENDING_ORG_USER_SQL, [900, 101]])),
        ?assertEqual(0, meck:num_calls(journal_revision_guard, prepare_tx, 3))
    end).

pending_org_user_blocks_both_deployments_test() ->
    lists:foreach(fun(Tenant) ->
        with_pg_internal_authority(Tenant, {ok, [#{<<"pending">> => true}]}, fun() ->
            assert_pending_org_user_blocked()
        end)
    end, [{dedicated, <<"synthetic">>}, undefined]).

pending_org_user_lookup_failure_closes_gate_test() ->
    with_pg_internal_authority({dedicated, <<"synthetic">>}, {error, unavailable}, fun() ->
        assert_pending_org_user_blocked()
    end).

assert_pending_org_user_blocked() ->
    ?assertThrow({abort_tx, security_gate_closed},
        msg_journal_organization_member_revision:prepare_change_tx(self(), 900, 101)),
    ?assertEqual(1, meck:num_calls(elib_pg, query, [self(), ?PENDING_ORG_USER_SQL, [900, 101]])),
    ?assertEqual(0, meck:num_calls(enterprise_internal_signature_repo, authority_for_revocation_tx, 1)),
    ?assertEqual(0, meck:num_calls(journal_revision_guard, prepare_tx, 3)).

with_pg_internal_authority(Tenant, Fun) ->
    with_pg_internal_authority(Tenant, {ok, [#{<<"pending">> => false}]}, Fun).

with_pg_internal_authority(Tenant, PendingResult, Fun) ->
    Mods = [
        organization_member_repo,
        enterprise_internal_signature_repo,
        journal_revision_guard,
        elib_pg
    ],
    Previous = application:get_env(imboy, journal_lease_tenant),
    try
        lists:foreach(fun(M) -> meck:new(M, [non_strict, no_link]) end, Mods),
        meck:expect(organization_member_repo, has_owned_workspace_channels_tx, 2, {ok, false}),
        meck:expect(enterprise_internal_signature_repo, authority_for_revocation_tx, 1, {ok, pg}),
        meck:expect(journal_revision_guard, prepare_tx, 3, 7),
        meck:expect(elib_pg, query, fun(Conn, Sql, Params) ->
            ?assertEqual(self(), Conn),
            case {Sql, Params} of
                {?PENDING_ORG_USER_SQL, [900, 101]} -> PendingResult;
                {<<"SELECT current_setting($1,true) AS prepared">>,
                    [<<"imboy.organization_member_revision_900_101">>]} -> {ok, [#{}]};
                {<<"SELECT set_config($1,'yes',true)">>,
                    [<<"imboy.organization_member_revision_900_101">>]} -> {ok, [#{}]}
            end
        end),
        meck:expect(elib_pg, abort, fun(Failure = {abort_tx, _}) -> throw(Failure) end),
        set_tenant(Tenant),
        Fun()
    after
        set_tenant(
            case Previous of
                {ok, Value} -> Value;
                undefined -> undefined
            end
        ),
        lists:foreach(fun meck:unload/1, Mods)
    end.

set_tenant(undefined) ->
    application:unset_env(imboy, journal_lease_tenant);
set_tenant(Value) ->
    application:set_env(imboy, journal_lease_tenant, Value).
