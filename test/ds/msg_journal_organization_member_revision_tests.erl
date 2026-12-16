-module(msg_journal_organization_member_revision_tests).

-include_lib("eunit/include/eunit.hrl").

pg_internal_authority_prepares_org_dm_revision_with_journal_test() ->
    with_pg_internal_authority({dedicated, <<"synthetic">>}, fun() ->
        ?assertEqual(
            ok, msg_journal_organization_member_revision:prepare_change_tx(self(), 900, 101)
        ),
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
        ?assertEqual(0, meck:num_calls(journal_revision_guard, prepare_tx, 3))
    end).

with_pg_internal_authority(Tenant, Fun) ->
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
        meck:expect(elib_pg, query, 3, {ok, [#{}]}),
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
