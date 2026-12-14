-module(user_repo_fence_pg_tests).
%%%
% 账号状态与 Journal 用户围栏的同步迁移：真实 PG + journal_fence_fake。
% 被测路径：user_repo:update/2 → update_tx/3 → msg_journal_lease_revoke:revoke_user_tx/1。
% 围栏必须在状态事务提交之前落地；落不下则事务回滚、状态不变。
%%%
-include_lib("eunit/include/eunit.hrl").
-include("eunit_setup.hrl").

-define(TENANT, <<"fence-pg">>).

%% 封禁：围栏落成 revoked；落地那一刻，另一条连接看到的还是旧状态（提交之前）。
ban_lands_the_revoked_fence_before_the_status_commits_test_() ->
    with_account(fun(Uid) ->
        record_publishes(Uid),
        ?assertEqual({ok, 1}, user_repo:update(Uid, #{status => 0})),
        ?assertEqual({1, revoked}, journal_fence_fake:fence(fence_key(Uid))),
        ?assertMatch([{publish, _, 1, revoked, ok, 1}], publishes()),
        ?assertEqual(0, status(Uid))
    end).

%% 围栏落不下（终态错误）：事务回滚，状态不变，也不留下围栏。
fence_that_does_not_land_rolls_the_status_back_test_() ->
    with_account(fun(Uid) ->
        ok = journal_fence_fake:fail_with({ok, {error, lease_capacity_exceeded}, leader}),
        ?assertEqual(
            {error, {journal_revocation_unavailable, lease_capacity_exceeded}},
            user_repo:update(Uid, #{status => 0})
        ),
        ?assertEqual(1, status(Uid)),
        ?assertEqual(none, journal_fence_fake:fence(fence_key(Uid)))
    end).

%% 解封：围栏在更高的版本上恢复成 active。
unban_reactivates_the_fence_one_version_higher_test_() ->
    with_account(fun(Uid) ->
        {ok, 1} = user_repo:update(Uid, #{status => 0}),
        record_publishes(Uid),
        ?assertEqual({ok, 1}, user_repo:update(Uid, #{status => 1})),
        ?assertEqual({2, active}, journal_fence_fake:fence(fence_key(Uid))),
        ?assertMatch(
            [
                {publish, _, 1, active, {error, stale_lease_fence}, _},
                {publish, _, 2, active, ok, _}
            ],
            publishes()
        ),
        ?assertEqual(1, status(Uid))
    end).

%% 不改变活跃状态的状态写入（申请注销 2、再写回 1、只改账号类型）不碰围栏。
status_write_without_a_transition_leaves_the_fence_alone_test_() ->
    with_account(fun(Uid) ->
        ?assertEqual({ok, 1}, user_repo:update(Uid, #{<<"status">> => 2})),
        ?assertEqual({ok, 1}, user_repo:update(Uid, #{<<"status">> => 1})),
        ?assertEqual({ok, 1}, user_repo:update(Uid, #{account_type => 3})),
        ?assertEqual(0, journal_fence_fake:calls()),
        ?assertEqual(none, journal_fence_fake:fence(fence_key(Uid)))
    end).

%% 重复封禁：围栏保持 revoked，不报错。
repeated_ban_keeps_the_fence_revoked_test_() ->
    with_account(fun(Uid) ->
        ?assertEqual({ok, 1}, user_repo:update(Uid, #{status => 0})),
        ?assertEqual({ok, 1}, user_repo:update(Uid, #{status => -1})),
        ?assertEqual({ok, 1}, user_repo:update(Uid, #{status => 0})),
        ?assertEqual({1, revoked}, journal_fence_fake:fence(fence_key(Uid))),
        ?assertEqual(0, status(Uid))
    end).

%% 并发封禁/解封：行锁把每次写入排成一条顺序，没有一次失败，终态与最后一次写入一致。
concurrent_ban_and_unban_end_where_the_last_write_did_test_() ->
    with_account(fun(Uid) ->
        Parent = self(),
        Workers = [
            spawn_link(fun() ->
                Results = [
                    user_repo:update(Uid, #{status => S})
                 || S <- lists:flatten([[0, 1] || _ <- lists:seq(1, Round)])
                ],
                Parent ! {worker, self(), Results}
            end)
         || Round <- lists:seq(1, 4)
        ],
        Results = [
            receive
                {worker, P, R} -> R
            end
         || P <- Workers
        ],
        ?assertEqual(20, length([ok || {ok, 1} <- lists:append(Results)])),
        ?assertEqual({ok, 1}, user_repo:update(Uid, #{status => 0})),
        ?assertMatch({_, revoked}, journal_fence_fake:fence(fence_key(Uid))),
        ?assertEqual({ok, 1}, user_repo:update(Uid, #{status => 1})),
        ?assertMatch({_, active}, journal_fence_fake:fence(fence_key(Uid)))
    end).

%% 没有配置 Journal 租约：没有可吊销的东西，状态照常写入，也不碰 Journal。
no_lease_tenant_needs_no_journal_test_() ->
    with_account(fun(Uid) ->
        application:unset_env(imboy, journal_lease_tenant),
        ok = journal_fence_fake:fail_with({error, {journal_unavailable, down}}),
        ?assertEqual({ok, 1}, user_repo:update(Uid, #{status => 0})),
        ?assertEqual(0, status(Uid)),
        ?assertEqual(0, journal_fence_fake:calls())
    end).

%% 瞬时轮换（改密、登出）的第二阶段不能把被封账号的围栏恢复成 active。
transient_rotation_cannot_reactivate_a_banned_account_test_() ->
    with_account(fun(Uid) ->
        {ok, 1} = user_repo:update(Uid, #{status => 0}),
        ok = msg_journal_lease_revoke:rotate_scopes_sync([{user, Uid}]),
        ?assertEqual({1, revoked}, journal_fence_fake:fence(fence_key(Uid))),
        {ok, 1} = user_repo:update(Uid, #{status => 1}),
        ?assertEqual({2, active}, journal_fence_fake:fence(fence_key(Uid))),
        ok = msg_journal_lease_revoke:rotate_scopes_sync([{user, Uid}]),
        ?assertEqual({4, active}, journal_fence_fake:fence(fence_key(Uid)))
    end).

%% 账号硬删：围栏在提交之前落成 revoked；删除还没提交，那一刻另一条连接
%% 仍然能看到账号行。
hard_delete_lands_the_revoked_fence_before_the_row_is_gone_test_() ->
    with_account(fun(Uid) ->
        record_publishes(Uid),
        ?assertEqual(ok, user_ds:delete_all_related_data(Uid)),
        ?assertEqual({1, revoked}, journal_fence_fake:fence(fence_key(Uid))),
        ?assertMatch([{publish, _, 1, revoked, ok, 1}], publishes()),
        ?assertEqual(undefined, status(Uid))
    end).

%% ===================================================================
%% Internal
%% ===================================================================

fence_key(Uid) -> {user, ?TENANT, Uid}.

%% A real account (status 1), the lease tenant configured and the Journal
%% stand-in installed; the account is removed afterwards.
with_account(Body) ->
    ?TEST_WITH_DB(fun() ->
        Uid = elib_tsid:generate(user),
        Suffix = integer_to_binary(Uid),
        {ok, Uid} = user_repo:create(#{
            <<"uid">> => Uid,
            <<"nickname">> => <<"fence">>,
            <<"account">> => <<"fence_", Suffix/binary>>,
            <<"mobile">> => <<"13", Suffix/binary>>,
            <<"email">> => <<"fence_", Suffix/binary, "@example.com">>,
            <<"password">> => <<"password123">>,
            <<"created_at">> => elib_dt:millisecond()
        }),
        Ambient = application:get_env(imboy, journal_lease_tenant),
        application:set_env(imboy, journal_lease_tenant, {dedicated, ?TENANT}),
        ok = journal_fence_fake:install(),
        try
            Body(Uid)
        after
            journal_fence_fake:uninstall(),
            %% The cleanup itself must not need the Journal.
            application:unset_env(imboy, journal_lease_tenant),
            _ = user_ds:delete_all_related_data(Uid),
            restore_tenant(Ambient)
        end
    end).

restore_tenant(undefined) -> application:unset_env(imboy, journal_lease_tenant);
restore_tenant({ok, Value}) -> application:set_env(imboy, journal_lease_tenant, Value).

status(Uid) ->
    maps:get(<<"status">>, user_repo:find_by_id(Uid, <<"status">>), undefined).

%% Every publish of the test, in order: what was published and the status a
%% different connection saw at that moment.
record_publishes(Uid) ->
    Parent = self(),
    ok = journal_fence_fake:observe(fun(Key, Version, Status, Reply) ->
        Parent ! {publish, Key, Version, Status, Reply, status_elsewhere(Uid)}
    end),
    [].

publishes() ->
    receive
        {publish, _, _, _, _, _} = Publish -> [Publish | publishes()]
    after 0 ->
        []
    end.

%% The caller may be inside the status transaction, so read from another
%% process (its own pooled connection).
status_elsewhere(Uid) ->
    Parent = self(),
    Ref = make_ref(),
    spawn(fun() -> Parent ! {Ref, status(Uid)} end),
    receive
        {Ref, Value} -> Value
    after 5000 -> timeout
    end.
