-module(msg_journal_lease_revoke_wiring_tests).
-include_lib("eunit/include/eunit.hrl").

%% M04-C wiring. Transient revocations hand the Journal fence rotation off
%% best-effort and never depend on the Journal being available; account
%% authority (ban, approved deletion, hard delete, unban, owner activation)
%% moves the fence synchronously inside the status transaction. The fence
%% itself, on real PostgreSQL, is user_repo_fence_pg_tests' job.
wiring_test_() ->
    Cases = [
        fun bump_publishes_user_fence/0,
        fun bump_in_tx_publishes_user_fence_after_commit/0,
        fun device_delete_publishes_device_fence/0,
        fun denylist_add_publishes_relation_fences_both_ways/0,
        fun denylist_add_failure_skips_rotation/0,
        fun denylist_bot_rotates_synchronously_before_pg/0,
        fun denylist_bot_uncertain_rotation_skips_pg/0,
        fun friend_delete_rotates_both_directions/0,
        fun friend_delete_failure_skips_rotation/0,
        fun friend_delete_without_active_relation_skips_rotation/0,
        fun user_ban_lands_the_revoked_fence_inside_the_transaction/0,
        fun user_unban_releases_the_fence/0,
        fun user_status_write_without_a_transition_leaves_the_fence_alone/0,
        fun user_update_without_a_row_leaves_the_fence_alone/0,
        fun user_ban_whose_fence_does_not_land_is_rolled_back/0,
        fun approve_logout_apply_lands_the_revoked_fence_inside_the_transaction/0,
        fun hard_delete_lands_the_revoked_fence_inside_the_transaction/0,
        fun owner_activation_releases_the_fence_inside_the_transaction/0,
        fun owner_activation_of_an_active_owner_leaves_the_fence_alone/0,
        fun owner_activation_whose_fence_does_not_land_is_rolled_back/0
    ],
    [{atom_to_list(element(2, erlang:fun_info(TestFun, name))),
        pure_mock_fixture:isolated(fun() ->
            false = lists:keymember(imboy, 1, application:which_applications()),
            undefined = whereis(group_journal_activation),
            State = setup(),
            try TestFun() after cleanup(State) end
        end)}
     || TestFun <- Cases].

setup() ->
    ok = meck:new(msg_journal_lease_revoke, [non_strict, no_link]),
    ok = meck:new(elib_pg, [non_strict, no_link]),
    ok = meck:new(imboy_cache, [non_strict, no_link]),
    meck:expect(imboy_cache, invalidate, 1, ok),
    Saved = application:get_env(imboy, journal_lease_tenant),
    Saved.

cleanup(Saved) ->
    lists:foreach(
        fun(M) -> lists:member(M, meck:mocked()) andalso meck:unload(M) end,
        [
            msg_journal_lease_revoke,
            elib_pg,
            imboy_cache,
            user_device_repo,
            olm_identity_repo,
            user_denylist_repo,
            moment_notice_revision,
            friend_repo,
            imboy_journal,
            epgsql,
            msg_journal_enterprise_account_revision,
            user_deletion_request_repo,
            user_deletion_job_repo
        ]
    ),
    restore_tenant(Saved),
    ok.

restore_tenant(undefined) -> application:unset_env(imboy, journal_lease_tenant);
restore_tenant({ok, Value}) -> application:set_env(imboy, journal_lease_tenant, Value).

bump_publishes_user_fence() ->
    application:set_env(imboy, journal_lease_tenant, {dedicated, <<"T">>}),
    meck:expect(elib_pg, with_tx, 1, ok),
    meck:expect(msg_journal_lease_revoke, rotate_user, 1, ok),
    ?assertEqual(ok, auth_session_ds:bump(17)),
    ?assertEqual(1, meck:num_calls(msg_journal_lease_revoke, rotate_user, [17])).

%% The rotation must run in the after-commit hook: a rolled-back password
%% transaction must NOT rotate the fence.
bump_in_tx_publishes_user_fence_after_commit() ->
    application:set_env(imboy, journal_lease_tenant, {dedicated, <<"T">>}),
    Conn = self(),
    meck:expect(epgsql, equery, 3, {ok, 1, 1, [{}]}),
    meck:expect(elib_pg, after_commit, 3, fun(_Conn, _Tag, Fun) -> Fun() end),
    meck:expect(msg_journal_lease_revoke, rotate_user, 1, ok),
    ?assertEqual(ok, auth_session_ds:bump_in_tx(Conn, 18)),
    ?assertEqual(1, meck:num_calls(msg_journal_lease_revoke, rotate_user, [18])).

device_delete_publishes_device_fence() ->
    application:set_env(imboy, journal_lease_tenant, {dedicated, <<"T">>}),
    ok = meck:new(user_device_repo, [non_strict, no_link]),
    ok = meck:new(olm_identity_repo, [non_strict, no_link]),
    meck:expect(user_device_repo, delete, 2, ok),
    meck:expect(olm_identity_repo, delete_by_device, 2, {ok, 0}),
    meck:expect(msg_journal_lease_revoke, rotate_device, 2, ok),
    ?assertEqual(ok, user_device_ds:delete(21, <<"did-x">>)),
    ?assertEqual(1, meck:num_calls(msg_journal_lease_revoke, rotate_device, [21, <<"did-x">>])).

denylist_add_publishes_relation_fences_both_ways() ->
    application:set_env(imboy, journal_lease_tenant, {dedicated, <<"T">>}),
    ok = meck:new(user_denylist_repo, [non_strict, no_link]),
    denylist_tx_fixture(),
    meck:expect(user_denylist_repo, add_tx, 4, {ok, 1}),
    meck:expect(msg_journal_lease_revoke, rotate_relation, 2, ok),
    ?assertEqual({ok, 1}, user_denylist_ds:add(31, 32, <<"2026-12-06">>)),
    ?assertEqual(1, meck:num_calls(msg_journal_lease_revoke, rotate_relation, [31, 32])),
    ?assertEqual(1, meck:num_calls(msg_journal_lease_revoke, rotate_relation, [32, 31])).

denylist_add_failure_skips_rotation() ->
    application:set_env(imboy, journal_lease_tenant, {dedicated, <<"T">>}),
    ok = meck:new(user_denylist_repo, [non_strict, no_link]),
    denylist_tx_fixture(),
    meck:expect(user_denylist_repo, add_tx, 4, {error, pg_down}),
    meck:expect(msg_journal_lease_revoke, rotate_relation, 2, ok),
    ?assertEqual({error, pg_down}, user_denylist_ds:add(31, 32, <<"2026-12-06">>)),
    ?assertEqual(0, meck:num_calls(msg_journal_lease_revoke, rotate_relation, '_')).

denylist_bot_rotates_synchronously_before_pg() ->
    bot_denylist_fixture({ok, ok, leader}),
    meck:expect(user_denylist_repo, add_tx, fun(tx, 31, 32, _) ->
        ?assertEqual(1, meck:num_calls(imboy_journal, set_lease_fence, '_')),
        {ok, 1}
    end),
    ?assertEqual({ok, 1}, user_denylist_ds:add(31, 32, <<"2026-12-06">>)),
    ?assertEqual(0, meck:num_calls(msg_journal_lease_revoke, rotate_relation, '_')).

denylist_bot_uncertain_rotation_skips_pg() ->
    bot_denylist_fixture({timeout, leader}),
    meck:expect(user_denylist_repo, add_tx, 4, {error, unexpected_write}),
    ?assertEqual({error, unavailable}, user_denylist_ds:add(31, 32, <<"2026-12-06">>)),
    ?assertEqual(0, meck:num_calls(user_denylist_repo, add_tx, '_')),
    ?assertEqual(0, meck:num_calls(msg_journal_lease_revoke, rotate_relation, '_')).

bot_denylist_fixture(SetResult) ->
    application:set_env(imboy, journal_lease_tenant, {dedicated, <<"T">>}),
    ok = meck:new(user_denylist_repo, [non_strict, no_link]),
    denylist_tx_fixture(),
    meck:expect(epgsql, equery, fun(tx, _, [31, 32]) -> {ok, [], [{32}]} end),
    ok = meck:new(imboy_journal, [non_strict, no_link]),
    meck:expect(imboy_journal, ensure_lease_versions, fun(
        c2c_send, #{tenant := <<"T">>, actor := 32, subject := 31}, Timeout
    ) when Timeout > 0 ->
        {ok, {ok, #{forward => 17}}, leader}
    end),
    meck:expect(imboy_journal, set_lease_fence, fun(
        {relation, <<"T">>, 32, 31}, 18, active, Timeout
    ) when Timeout > 0 ->
        SetResult
    end).

friend_delete_rotates_both_directions() ->
    ok = meck:new(friend_repo, [non_strict, no_link]),
    denylist_tx_fixture(),
    meck:expect(friend_repo, delete_relationship_tx, 3, {ok, true}),
    meck:expect(msg_journal_lease_revoke, rotate_relation, 2, ok),
    ?assertEqual(ok, friend_ds:delete(31, 32)),
    ?assertEqual(1, meck:num_calls(msg_journal_lease_revoke, rotate_relation, [31, 32])),
    ?assertEqual(1, meck:num_calls(msg_journal_lease_revoke, rotate_relation, [32, 31])).

friend_delete_failure_skips_rotation() ->
    ok = meck:new(friend_repo, [non_strict, no_link]),
    denylist_tx_fixture(),
    meck:expect(friend_repo, delete_relationship_tx, 3, {error, pg_down}),
    meck:expect(msg_journal_lease_revoke, rotate_relation, 2, ok),
    ?assertEqual({error, pg_down}, friend_ds:delete(31, 32)),
    ?assertEqual(0, meck:num_calls(msg_journal_lease_revoke, rotate_relation, '_')).

friend_delete_without_active_relation_skips_rotation() ->
    ok = meck:new(friend_repo, [non_strict, no_link]),
    denylist_tx_fixture(),
    meck:expect(friend_repo, delete_relationship_tx, 3, {ok, false}),
    meck:expect(msg_journal_lease_revoke, rotate_relation, 2, ok),
    ?assertEqual(ok, friend_ds:delete(31, 32)),
    ?assertEqual(0, meck:num_calls(msg_journal_lease_revoke, rotate_relation, '_')).

%% Account authority (ban, approved deletion, hard delete) moves the Journal
%% user fence synchronously, inside the status transaction and after the row
%% lock: the fence entry runs once the status is written, as the last
%% statement before the commit; a fence that does not land rolls it back.
user_ban_lands_the_revoked_fence_inside_the_transaction() ->
    ok = account_authority_fixture(1),
    meck:expect(elib_pg, execute_count, 3, fun(tx, _Sql, _Params) ->
        ?assertEqual(0, meck:num_calls(msg_journal_lease_revoke, revoke_user_tx, '_')),
        {ok, 1}
    end),
    meck:expect(msg_journal_lease_revoke, revoke_user_tx, 1, fun(17) ->
        ?assertEqual(1, meck:num_calls(elib_pg, execute_count, '_')),
        ?assertEqual(
            1, meck:num_calls(msg_journal_enterprise_account_revision, prepare_change_tx, '_')
        ),
        ok
    end),
    ?assertEqual({ok, 1}, user_repo:update(17, #{status => 0})),
    ?assertEqual(1, meck:num_calls(msg_journal_lease_revoke, revoke_user_tx, [17])),
    ?assertEqual(0, meck:num_calls(msg_journal_lease_revoke, release_user_tx, '_')),
    ?assertEqual(0, meck:num_calls(msg_journal_lease_revoke, rotate_user, '_')).

%% Unban (an inactive status written back to a positive one) is the only
%% transition that releases the fence.
user_unban_releases_the_fence() ->
    ok = account_authority_fixture(0),
    meck:expect(elib_pg, execute_count, 3, {ok, 1}),
    ?assertEqual({ok, 1}, user_repo:update(17, #{<<"status">> => 1})),
    ?assertEqual(1, meck:num_calls(msg_journal_lease_revoke, release_user_tx, [17])),
    ?assertEqual(0, meck:num_calls(msg_journal_lease_revoke, revoke_user_tx, '_')).

%% A status write that stays in the active class (1 -> 2, 2 -> 1, 1 -> 1),
%% or one that only changes the account type, touches no fence.
user_status_write_without_a_transition_leaves_the_fence_alone() ->
    ok = account_authority_fixture(1),
    meck:expect(elib_pg, execute_count, 3, {ok, 1}),
    ?assertEqual({ok, 1}, user_repo:update(17, #{<<"status">> => 2})),
    ?assertEqual({ok, 1}, user_repo:update(17, #{<<"status">> => 1})),
    ?assertEqual({ok, 1}, user_repo:update(17, #{account_type => 3})),
    ?assertEqual(0, meck:num_calls(msg_journal_lease_revoke, revoke_user_tx, '_')),
    ?assertEqual(0, meck:num_calls(msg_journal_lease_revoke, release_user_tx, '_')).

%% An update that finds no row has no account to revoke.
user_update_without_a_row_leaves_the_fence_alone() ->
    ok = account_authority_fixture(undefined),
    meck:expect(elib_pg, execute_count, 3, {ok, 0}),
    ?assertEqual({ok, 0}, user_repo:update(17, #{status => 0})),
    ?assertEqual(0, meck:num_calls(msg_journal_lease_revoke, revoke_user_tx, '_')).

%% A fence that does not land fails the status write: the transaction is
%% rolled back and no worker is left behind.
user_ban_whose_fence_does_not_land_is_rolled_back() ->
    ok = account_authority_fixture(1),
    meck:expect(elib_pg, execute_count, 3, {ok, 1}),
    meck:expect(
        msg_journal_lease_revoke,
        revoke_user_tx,
        1,
        meck:raise(throw, {abort_tx, {journal_revocation_unavailable, down}})
    ),
    ?assertEqual(
        {error, {journal_revocation_unavailable, down}},
        user_repo:update(17, #{status => 0})
    ),
    ?assertEqual(0, meck:num_calls(msg_journal_lease_revoke, rotate_user, '_')).

approve_logout_apply_lands_the_revoked_fence_inside_the_transaction() ->
    ok = account_authority_fixture(2),
    ok = meck:new(user_deletion_request_repo, [non_strict, no_link]),
    ok = meck:new(user_deletion_job_repo, [non_strict, no_link]),
    meck:expect(elib_pg, query, 3, fun
        (tx, <<"UPDATE ", _/binary>>, _Params) -> {ok, [#{<<"account">> => <<"acc-19">>}]};
        (tx, _Sql, _Params) -> {ok, []}
    end),
    meck:expect(user_deletion_request_repo, approve_request_tx, 2, {ok, 1}),
    meck:expect(user_deletion_job_repo, ensure_job_tx, 3, {ok, 1}),
    %% Last statement of the transaction: the status write and the deletion
    %% job are done, and nothing touches PostgreSQL after it.
    meck:expect(msg_journal_lease_revoke, revoke_user_tx, 1, fun(19) ->
        ?assertEqual(1, meck:num_calls(user_deletion_job_repo, ensure_job_tx, '_')),
        ?assertEqual(1, meck:num_calls(elib_pg, query, '_')),
        put(queries_at_revoke, meck:num_calls(elib_pg, query, '_')),
        ok
    end),
    ?assertEqual({ok, [#{<<"id">> => 19}]}, user_ds:approve_logout_apply(19)),
    ?assertEqual(1, meck:num_calls(msg_journal_lease_revoke, revoke_user_tx, [19])),
    ?assertEqual(get(queries_at_revoke), meck:num_calls(elib_pg, query, '_')),
    ?assertEqual(0, meck:num_calls(msg_journal_lease_revoke, rotate_user, '_')).

hard_delete_lands_the_revoked_fence_inside_the_transaction() ->
    ok = account_authority_fixture(1),
    %% Every dependent table reads as absent: the fence entry does not depend on them.
    meck:expect(elib_pg, query, 3, {ok, []}),
    %% Last statement of the cascade, under the account row lock.
    meck:expect(msg_journal_lease_revoke, revoke_user_tx, 1, fun(21) ->
        ?assertEqual(
            1, meck:num_calls(msg_journal_enterprise_account_revision, prepare_change_tx, '_')
        ),
        ?assert(meck:num_calls(elib_pg, query, '_') > 0),
        put(queries_at_revoke, meck:num_calls(elib_pg, query, '_')),
        ok
    end),
    ?assertEqual(ok, user_ds:delete_all_related_data(21)),
    ?assertEqual(1, meck:num_calls(msg_journal_lease_revoke, revoke_user_tx, [21])),
    ?assertEqual(get(queries_at_revoke), meck:num_calls(elib_pg, query, '_')).

%% Owner activation writes status 0 -> 1 with its own statement (not through
%% user_repo:update_tx): it is an unban all the same, and the fence is
%% released inside that transaction, after both writes.
owner_activation_releases_the_fence_inside_the_transaction() ->
    ok = owner_activation_fixture({ok, 1}),
    meck:expect(msg_journal_lease_revoke, release_user_tx, 1, fun(77) ->
        ?assertEqual(2, meck:num_calls(elib_pg, execute, '_')),
        ?assertEqual(
            1, meck:num_calls(msg_journal_enterprise_account_revision, prepare_change_tx, '_')
        ),
        ok
    end),
    ?assertMatch(
        {ok, #{<<"owner_user_id">> := 77}},
        organization_owner_activation_logic:activate_by_token(<<"activation-token">>)
    ),
    ?assertEqual(1, meck:num_calls(msg_journal_lease_revoke, release_user_tx, [77])),
    ?assertEqual(0, meck:num_calls(msg_journal_lease_revoke, revoke_user_tx, '_')).

%% An owner that is active already (the CAS finds no row) passes idempotently
%% and touches no fence.
owner_activation_of_an_active_owner_leaves_the_fence_alone() ->
    ok = owner_activation_fixture({ok, 0}),
    ?assertMatch(
        {ok, #{<<"owner_user_id">> := 77}},
        organization_owner_activation_logic:activate_by_token(<<"activation-token">>)
    ),
    ?assertEqual(0, meck:num_calls(msg_journal_lease_revoke, release_user_tx, '_')).

%% A fence that does not land rolls the activation back: the invite is not
%% consumed on its own.
owner_activation_whose_fence_does_not_land_is_rolled_back() ->
    ok = owner_activation_fixture({ok, 1}),
    meck:expect(
        msg_journal_lease_revoke,
        release_user_tx,
        1,
        meck:raise(throw, {abort_tx, {journal_revocation_unavailable, down}})
    ),
    ?assertMatch(
        {error, {500, _}},
        organization_owner_activation_logic:activate_by_token(<<"activation-token">>)
    ).

%% One pending invite for owner 77; the account status CAS answers
%% ActivateResult.
owner_activation_fixture(ActivateResult) ->
    application:set_env(imboy, journal_lease_tenant, {dedicated, <<"T">>}),
    ok = meck:new(msg_journal_enterprise_account_revision, [non_strict, no_link]),
    meck:expect(msg_journal_enterprise_account_revision, prepare_change_tx, 2, ok),
    meck:expect(msg_journal_lease_revoke, release_user_tx, 1, ok),
    meck:expect(elib_pg, with_tx, 1, fun(Work) ->
        try
            Work(tx)
        catch
            throw:{abort_tx, Reason} -> {error, Reason}
        end
    end),
    Digest = organization_invitation:token_digest(<<"activation-token">>),
    ExpiresAt = os:system_time(second) + 3600,
    meck:expect(elib_pg, query, 3, fun
        (tx, <<"SELECT ", _/binary>>, [Digest]) ->
            {ok, [
                #{
                    <<"id">> => 5,
                    <<"status">> => <<"pending">>,
                    <<"organization_id">> => 9,
                    <<"owner_user_id">> => 77,
                    <<"expires_at">> => ExpiresAt
                }
            ]};
        (tx, _Sql, _Params) ->
            {ok, []}
    end),
    meck:expect(elib_pg, execute, 3, fun
        (tx, <<"UPDATE owner_activation_invite", _/binary>>, _Params) -> {ok, 1};
        (tx, <<"UPDATE \"user\"", _/binary>>, _Params) -> ActivateResult
    end),
    ok.

%% PreviousStatus is what the locked status read returns (undefined: no row).
account_authority_fixture(PreviousStatus) ->
    application:set_env(imboy, journal_lease_tenant, {dedicated, <<"T">>}),
    ok = meck:new(msg_journal_enterprise_account_revision, [non_strict, no_link]),
    meck:expect(msg_journal_enterprise_account_revision, prepare_change_tx, 2, ok),
    meck:expect(elib_pg, with_tx, 1, fun(Work) ->
        try
            Work(tx)
        catch
            throw:{abort_tx, Reason} -> {error, Reason}
        end
    end),
    meck:expect(elib_pg, query, 3, fun
        (tx, <<"SELECT status FROM", _/binary>>, _Params) when PreviousStatus =:= undefined ->
            {ok, []};
        (tx, <<"SELECT status FROM", _/binary>>, _Params) ->
            {ok, [#{<<"status">> => PreviousStatus}]};
        (tx, _Sql, _Params) ->
            {ok, []}
    end),
    meck:expect(msg_journal_lease_revoke, revoke_user_tx, 1, ok),
    meck:expect(msg_journal_lease_revoke, release_user_tx, 1, ok),
    meck:expect(msg_journal_lease_revoke, rotate_user, 1, ok),
    ok.

denylist_tx_fixture() ->
    ok = meck:new(epgsql, [non_strict, no_link]),
    meck:expect(epgsql, equery, 3, {ok, [], []}),
    ok = meck:new(moment_notice_revision, [non_strict, no_link]),
    meck:expect(moment_notice_revision, prepare_deny_tx, 3, ok),
    meck:expect(moment_notice_revision, prepare_unfriend_tx, 3, ok),
    meck:expect(elib_pg, with_tx, fun(Work) ->
        try
            Work(tx)
        catch
            throw:{abort_tx, Reason} -> {error, Reason}
        end
    end).
