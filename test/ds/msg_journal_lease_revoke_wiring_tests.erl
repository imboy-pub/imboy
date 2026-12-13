-module(msg_journal_lease_revoke_wiring_tests).
-include_lib("eunit/include/eunit.hrl").

%% M04-C wiring: the PG revocation entries must hand the Journal fence
%% rotation off best-effort — the revocation result itself never depends on
%% the Journal being available.
wiring_test_() ->
    {foreach, fun setup/0, fun cleanup/1, [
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
        fun user_ban_publishes_user_fence_after_commit/0,
        fun user_unban_logout_request_and_account_type_skip_rotation/0,
        fun user_ban_rolled_back_or_failed_skips_rotation/0,
        fun approve_logout_apply_publishes_user_fence_after_commit/0,
        fun hard_delete_publishes_user_fence_after_commit/0
    ]}.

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

%% Account authority loss (ban, approved deletion, hard delete) joins the
%% M04-C revocation entries. The hand-off stays bound to the transaction: a
%% rolled-back or failed status change never rotates the fence.
user_ban_publishes_user_fence_after_commit() ->
    ok = account_authority_fixture(true),
    meck:expect(elib_pg, execute_count, 3, {ok, 1}),
    ?assertEqual({ok, 1}, user_repo:update(17, #{status => 0})),
    ?assertEqual(1, meck:num_calls(msg_journal_lease_revoke, rotate_user, [17])).

user_unban_logout_request_and_account_type_skip_rotation() ->
    ok = account_authority_fixture(true),
    meck:expect(elib_pg, execute_count, 3, {ok, 1}),
    ?assertEqual({ok, 1}, user_repo:update(17, #{<<"status">> => 1})),
    ?assertEqual({ok, 1}, user_repo:update(17, #{<<"status">> => 2})),
    ?assertEqual({ok, 1}, user_repo:update(17, #{account_type => 3})),
    ?assertEqual(0, meck:num_calls(elib_pg, after_commit, '_')),
    ?assertEqual(0, meck:num_calls(msg_journal_lease_revoke, rotate_user, '_')).

user_ban_rolled_back_or_failed_skips_rotation() ->
    %% The commit actions never run: the transaction rolls back.
    ok = account_authority_fixture(false),
    meck:expect(elib_pg, execute_count, 3, {ok, 1}),
    ?assertEqual({ok, 1}, user_repo:update(17, #{status => -1})),
    ?assertEqual(1, meck:num_calls(elib_pg, after_commit, '_')),
    meck:expect(elib_pg, execute_count, 3, {error, pg_down}),
    ?assertEqual({error, pg_down}, user_repo:update(17, #{status => 0})),
    ?assertEqual(1, meck:num_calls(elib_pg, after_commit, '_')),
    ?assertEqual(0, meck:num_calls(msg_journal_lease_revoke, rotate_user, '_')).

approve_logout_apply_publishes_user_fence_after_commit() ->
    ok = account_authority_fixture(true),
    ok = meck:new(user_deletion_request_repo, [non_strict, no_link]),
    ok = meck:new(user_deletion_job_repo, [non_strict, no_link]),
    meck:expect(elib_pg, query, 3, {ok, [#{<<"account">> => <<"acc-19">>}]}),
    meck:expect(user_deletion_request_repo, approve_request_tx, 2, {ok, 1}),
    meck:expect(user_deletion_job_repo, ensure_job_tx, 3, {ok, 1}),
    ?assertEqual({ok, [#{<<"id">> => 19}]}, user_ds:approve_logout_apply(19)),
    ?assertEqual(1, meck:num_calls(msg_journal_lease_revoke, rotate_user, [19])).

hard_delete_publishes_user_fence_after_commit() ->
    ok = account_authority_fixture(true),
    %% Every dependent table reads as absent: the hand-off does not depend on them.
    meck:expect(elib_pg, query, 3, {ok, []}),
    ?assertEqual(ok, user_ds:delete_all_related_data(21)),
    ?assertEqual(1, meck:num_calls(msg_journal_lease_revoke, rotate_user, [21])).

account_authority_fixture(RunCommitActions) ->
    application:set_env(imboy, journal_lease_tenant, {dedicated, <<"T">>}),
    ok = meck:new(msg_journal_enterprise_account_revision, [non_strict, no_link]),
    meck:expect(msg_journal_enterprise_account_revision, prepare_change_tx, 2, ok),
    meck:expect(elib_pg, with_tx, 1, fun(Work) -> Work(self()) end),
    meck:expect(elib_pg, after_commit, 3, fun
        (_Conn, {journal_lease_revoke, _Uid}, Action) when RunCommitActions -> Action();
        (_Conn, _Id, _Action) -> ok
    end),
    %% The binding itself (one commit action that hands off rotate_user/1) is
    %% pinned by msg_journal_lease_revoke_tests:after_commit_binding_test/0;
    %% here the recorder shows which call sites bind it and when it fires.
    meck:expect(msg_journal_lease_revoke, rotate_user_after_commit, 2, fun(Conn, Uid) ->
        elib_pg:after_commit(Conn, {journal_lease_revoke, Uid}, fun() ->
            msg_journal_lease_revoke:rotate_user(Uid)
        end)
    end),
    meck:expect(msg_journal_lease_revoke, rotate_user, 1, ok).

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
