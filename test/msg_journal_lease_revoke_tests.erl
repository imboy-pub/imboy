-module(msg_journal_lease_revoke_tests).
-include_lib("eunit/include/eunit.hrl").
-export([wal_drill/1]).

%% Without a lease tenant there is no Journal lease infrastructure: every
%% entry point is a no-op (no worker, no journal traffic, nothing to abort).
no_tenant_noop_test() ->
    Previous = application:get_env(imboy, journal_lease_tenant),
    application:unset_env(imboy, journal_lease_tenant),
    try
        ?assertEqual(ok, msg_journal_lease_revoke:rotate_user(1)),
        ?assertEqual(ok, msg_journal_lease_revoke:rotate_device(1, <<"d">>)),
        ?assertEqual(ok, msg_journal_lease_revoke:rotate_relation(1, 2)),
        ?assertEqual(
            {error, tenant_unavailable},
            msg_journal_lease_revoke:rotate_key_sync({user, 1}, 1000)
        ),
        ?assertEqual({ok, undefined}, msg_journal_lease_revoke:revoke_user_sync(1, 1000)),
        ?assertEqual({ok, undefined}, msg_journal_lease_revoke:release_user_sync(1, 1000)),
        ?assertEqual(ok, msg_journal_lease_revoke:revoke_user_tx(1)),
        ?assertEqual(ok, msg_journal_lease_revoke:release_user_tx(1))
    after
        restore_tenant(Previous)
    end.

%% The transaction entries on the Journal stand-in (journal_fence_fake keeps
%% the WAL machine's own CAS semantics).

%% A ban lands one revoked fence and stops there — no restore — so the
%% account stays revoked until it is unbanned; a release finds the fence one
%% version higher, or leaves an account that was never banned where it is.
sync_entries_land_exactly_one_fence_test() ->
    with_tenant(<<"T">>, fun() ->
        ok = journal_fence_fake:install(),
        try
            ?assertEqual({ok, 1}, msg_journal_lease_revoke:revoke_user_sync(7, 1000)),
            ?assertEqual({1, revoked}, journal_fence_fake:fence({user, <<"T">>, 7})),
            ?assertEqual(1, journal_fence_fake:calls()),
            ?assertEqual({ok, 2}, msg_journal_lease_revoke:release_user_sync(7, 1000)),
            ?assertEqual(3, journal_fence_fake:calls()),
            ?assertEqual({2, active}, journal_fence_fake:fence({user, <<"T">>, 7})),
            ?assertEqual({ok, 2}, msg_journal_lease_revoke:release_user_sync(7, 1000)),
            ?assertEqual(5, journal_fence_fake:calls()),
            ?assertEqual({2, active}, journal_fence_fake:fence({user, <<"T">>, 7}))
        after
            journal_fence_fake:uninstall()
        end
    end).

%% No attempt cap: with 20 earlier rotations behind it (fence at version 41)
%% the next revocation of the account still lands — a cap of 16 probes used
%% to give up here and leave the account's old proofs valid. Past 32 the
%% landing probes in steps, so a long-lived account costs a bounded number
%% of Ra commands under its row lock, not one per earlier version.
sync_entries_have_no_attempt_cap_test() ->
    with_tenant(<<"T">>, fun() ->
        ok = journal_fence_fake:install(),
        try
            User = {user, <<"T">>, 8},
            [ok = publish(User, V) || V <- lists:seq(3, 41, 2)],
            Seeded = journal_fence_fake:calls(),
            ?assertEqual({ok, 64}, msg_journal_lease_revoke:revoke_user_sync(8, 5000)),
            %% 32 stale probes one version apart, then the landing one step up.
            ?assertEqual(33, journal_fence_fake:calls() - Seeded),
            ?assertEqual({64, revoked}, journal_fence_fake:fence(User)),
            Old = {user, <<"T">>, 9},
            [ok = publish(Old, V) || V <- lists:seq(2, 2000)],
            Before = journal_fence_fake:calls(),
            ?assertEqual({ok, 2016}, msg_journal_lease_revoke:revoke_user_sync(9, 5000)),
            %% 32 + 62 probes for an account with 2000 earlier versions.
            ?assertEqual(94, journal_fence_fake:calls() - Before),
            ?assertEqual({2016, revoked}, journal_fence_fake:fence(Old)),
            Device = {device, <<"T">>, 8, <<"d">>},
            [ok = publish(Device, V) || V <- lists:seq(3, 41, 2)],
            ok = msg_journal_lease_revoke:rotate_key_sync({device, 8, <<"d">>}, 5000),
            ?assertEqual({43, active}, journal_fence_fake:fence(Device))
        after
            journal_fence_fake:uninstall()
        end
    end).

%% A Journal that cannot take the fence fails the transaction entries
%% closed: a terminal reason at once, an unknown outcome once the deadline
%% has passed — and revoke_user_tx/1, release_user_tx/1 abort the
%% transaction either way.
sync_entries_fail_closed_test() ->
    with_tenant(<<"T">>, fun() ->
        ok = journal_fence_fake:install(),
        try
            ok = journal_fence_fake:fail_with({ok, {error, lease_capacity_exceeded}, leader}),
            ?assertEqual(
                {error, lease_capacity_exceeded},
                msg_journal_lease_revoke:revoke_user_sync(9, 1000)
            ),
            ?assertThrow(
                {abort_tx, {journal_revocation_unavailable, lease_capacity_exceeded}},
                msg_journal_lease_revoke:revoke_user_tx(9)
            ),
            ?assertThrow(
                {abort_tx, {journal_revocation_unavailable, lease_capacity_exceeded}},
                msg_journal_lease_revoke:release_user_tx(9)
            ),
            ok = journal_fence_fake:fail_with({error, {journal_unavailable, down}}),
            Started = erlang:monotonic_time(millisecond),
            ?assertEqual(
                {error, {rotation_deadline, {journal_unavailable, down}}},
                msg_journal_lease_revoke:revoke_user_sync(9, 150)
            ),
            %% Retried on the same version until the deadline; never landed.
            ?assert(journal_fence_fake:calls() >= 1),
            ?assertEqual(none, journal_fence_fake:fence({user, <<"T">>, 9})),
            ?assert(erlang:monotonic_time(millisecond) - Started >= 150)
        after
            journal_fence_fake:uninstall()
        end
    end).

publish(Key, Version) ->
    {ok, ok, leader} = imboy_journal:set_lease_fence(Key, Version, active, 0),
    ok.

with_tenant(Tenant, Fun) ->
    Previous = application:get_env(imboy, journal_lease_tenant),
    application:set_env(imboy, journal_lease_tenant, {dedicated, Tenant}),
    try
        Fun()
    after
        restore_tenant(Previous)
    end.

restore_tenant(undefined) -> application:unset_env(imboy, journal_lease_tenant);
restore_tenant({ok, Value}) -> application:set_env(imboy, journal_lease_tenant, Value).

%% M04-C: revocations publish Journal lease fence rotations against the real
%% single-node Ra, and real message appends are the proof. PostgreSQL is a
%% stand-in here (account_pg_fixture/0): real PG is exercised by
%% user_repo_fence_pg_tests and the wiring suites. This drill owns the fence
%% semantics end to end, including the production ban path
%% (user_repo:update_tx/3) and its failure and restart cases.
fence_rotation_semantics_test_() ->
    {timeout, 90, fun() ->
        Paths = [filename:absname(P) || P <- code:get_path(), filelib:is_dir(P)],
        Opts = #{connection => standard_io, args => ["+S", "2", "-pa" | lists:reverse(Paths)]},
        Dir = filename:join(
            imboy_eunit_tmp:root(),
            "imboy-revoke-" ++ os:getpid() ++ "-" ++
                integer_to_list(erlang:unique_integer([positive]))
        ),
        ok = file:make_dir(Dir),
        try
            {ok, Peer, _} = peer:start_link(Opts),
            try
                ok = peer:call(Peer, ?MODULE, wal_drill, [Dir], 80000)
            after
                peer:stop(Peer)
            end
        after
            ok = file:del_dir_r(Dir)
        end
    end}.

wal_drill(Dir) ->
    ok = file:set_cwd(Dir),
    ok = application:load(imboy_journal),
    ok = application:set_env(imboy_journal, data_dir, filename:join(Dir, "journal")),
    {ok, _} = application:ensure_all_started(imboy_journal),
    Tenant = <<"tests">>,
    ok = application:set_env(imboy, journal_lease_tenant, {dedicated, Tenant}),
    ok = application:set_env(imboy, jwt_key, crypto:strong_rand_bytes(32)),
    Sender = 1001,
    Peer1 = 1002,
    Did = <<"sender-device">>,
    Partition = msg_journal_writer:c2c_partition_key(Sender, Peer1),
    Epoch = 900,
    {ok, {ok, _}, _Leader} = imboy_journal:activate_partition_cutover(
        Partition, Tenant, Epoch, 1, 43, 42, 5000
    ),
    ok = account_pg_fixture(),
    {Cache, Metric, CacheSync} = policy_cache_fixture(),
    try
        ok = config_ds:warm_policy_values(),
        {ok, false} = imboy_policy:cached_configured_encryption_required(),
        #{epoch := Epoch} =
            lists:foldl(
                fun(Leg, State) -> Leg(State) end,
                #{
                    sender => Sender,
                    peer => Peer1,
                    did => Did,
                    partition => Partition,
                    epoch => Epoch
                },
                [
                    fun rotation_leg/1,
                    fun cas_escalation_leg/1,
                    fun heartbeat_leg/1,
                    fun journal_error_leg/1,
                    fun repeated_rotation_leg/1,
                    fun production_ban_leg/1,
                    fun journal_down_ban_leg/1,
                    fun journal_restart_leg/1,
                    fun high_version_leg/1,
                    fun bot_to_banned_leg/1,
                    fun restore_guard_leg/1
                ]
            )
    after
        [gen_server:stop(Pid) || Pid <- [CacheSync, Metric, Cache]],
        meck:unload(elib_pg),
        meck:unload(msg_journal_enterprise_account_revision)
    end,
    ok.

%% The live Backend supervises both cache workers before issuing leases.
%% This peer starts Journal only, so give it the real local policy cache,
%% warmed against the same synthetic PG defaults as the lease-repo fixture.
policy_cache_fixture() ->
    ok = application:set_env(imboy, dsync_enabled, false),
    ok = application:set_env(imboy, cluster_nodes, []),
    ok = application:set_env(imboy, cache_fenced_namespaces, []),
    {ok, _} = application:ensure_all_started(syn),
    syn:add_node_to_scopes([imboy_cache]),
    {ok, Cache} = imboy_cache:start_link([{depcache_memory_max, 64}]),
    {ok, Metric} = elib_metric:start_link(),
    {ok, CacheSync} = imboy_cache_sync:start_link(),
    wait_policy_cache_ready(100),
    {Cache, Metric, CacheSync}.

wait_policy_cache_ready(0) ->
    error(policy_cache_not_ready);
wait_policy_cache_ready(N) ->
    case imboy_cache_sync:status() of
        ready -> ok;
        _ ->
            timer:sleep(25),
            wait_policy_cache_ready(N - 1)
    end.

%% --- rotation invalidates in-flight proofs, future issuance survives ---
rotation_leg(
    #{sender := Sender, peer := Peer, did := Did, partition := Partition, epoch := Epoch} = S
) ->
    Proof0 = leased(issue_lease(Sender, Did, Peer)),
    {ok, new, Partition, 1} = append(Sender, Peer, <<"m-1">>, Did, Epoch, Proof0),
    ok = msg_journal_lease_revoke:rotate_key_sync({user, Sender}, 10000),
    {error, lease_fence_mismatch} = append(Sender, Peer, <<"m-2">>, Did, Epoch, Proof0),
    %% Re-issue binds the rotated actor version; the pipeline recovers.
    Proof1 = leased(issue_lease(Sender, Did, Peer)),
    #{versions := #{actor := RotatedUserV}} = Proof1,
    true = RotatedUserV >= 2,
    {ok, new, Partition, 2} = append(Sender, Peer, <<"m-2">>, Did, Epoch, Proof1),
    %% --- device scope shape and rotation ---
    ok = msg_journal_lease_revoke:rotate_key_sync({device, Sender, Did}, 10000),
    {error, lease_fence_mismatch} = append(Sender, Peer, <<"m-3">>, Did, Epoch, Proof1),
    Proof2 = leased(issue_lease(Sender, Did, Peer)),
    {ok, new, Partition, 3} = append(Sender, Peer, <<"m-3">>, Did, Epoch, Proof2),
    %% --- relation scope shape (both directions of the pair) ---
    ok = msg_journal_lease_revoke:rotate_key_sync({relation, Sender, Peer}, 10000),
    ok = msg_journal_lease_revoke:rotate_key_sync({relation, Peer, Sender}, 10000),
    {error, lease_fence_mismatch} = append(Sender, Peer, <<"m-4">>, Did, Epoch, Proof2),
    Proof3 = leased(issue_lease(Sender, Did, Peer)),
    {ok, new, Partition, 4} = append(Sender, Peer, <<"m-4">>, Did, Epoch, Proof3),
    S#{proof => Proof3, seq => 4}.

%% --- CAS escalation from a manually advanced version ---
cas_escalation_leg(
    #{
        sender := Sender,
        peer := Peer,
        did := Did,
        partition := Partition,
        epoch := Epoch,
        proof := Proof3
    } = S
) ->
    #{versions := #{actor := V3}} = Proof3,
    {ok, ok, _} = imboy_journal:set_lease_fence({user, tenant(), Sender}, V3 + 3, active, 5000),
    ok = msg_journal_lease_revoke:rotate_key_sync({user, Sender}, 10000),
    {error, lease_fence_mismatch} = append(Sender, Peer, <<"m-5">>, Did, Epoch, Proof3),
    Proof4 = leased(issue_lease(Sender, Did, Peer)),
    #{versions := #{actor := V4}} = Proof4,
    %% Each successful rotation advances the fence by two versions: the landed
    %% revoked probe (Seen+1) and the active restore (Seen+2).
    true = V4 =:= V3 + 5,
    {ok, new, Partition, 5} = append(Sender, Peer, <<"m-5">>, Did, Epoch, Proof4),
    S#{proof => Proof4, seq => 5, actor_version => V4}.

%% --- session lease heartbeat keeps failing (WS 1013 close path) after rotation ---
heartbeat_leg(#{sender := Sender, did := Did} = S) ->
    RecipientState = session_state(Sender, Did),
    {ok, SessionLease} = with_lease_repo_mock(fun() ->
        msg_journal_auth_lease:issue(RecipientState, ordinary_session, 300, 10000)
    end),
    WithLease = RecipientState#{journal_session_lease => SessionLease},
    {ok, DebugProof} = msg_journal_auth_lease:verify(
        SessionLease, RecipientState, ordinary_session
    ),
    {ok, ok, _} = imboy_journal:check_session_lease(DebugProof, 5000),
    {active, _Restricted} = msg_journal_ws_session:heartbeat(unavailable, WithLease),
    ok = msg_journal_lease_revoke:rotate_key_sync({user, Sender}, 10000),
    unavailable = msg_journal_ws_session:heartbeat(unavailable, WithLease),
    S.

%% --- terminal and journal-down errors never retry-loop in the sync path ---
journal_error_leg(#{sender := Sender, did := Did, peer := Peer} = S) ->
    ok = meck:new(imboy_journal, [non_strict, no_link, passthrough]),
    try
        check_journal_errors(Sender, Did, Peer)
    after
        ok = meck:unload(imboy_journal)
    end,
    S.

check_journal_errors(Sender, Did, Peer) ->
    meck:expect(imboy_journal, set_lease_fence, 4, {error, {journal_unavailable, down}}),
    {error, {journal_unavailable, down}} =
        msg_journal_lease_revoke:rotate_key_sync({user, Sender}, 1500),
    meck:expect(
        imboy_journal,
        set_lease_fence,
        4,
        {ok, {error, lease_capacity_exceeded}, leader}
    ),
    {error, lease_capacity_exceeded} =
        msg_journal_lease_revoke:rotate_key_sync({user, Sender}, 1500),
    ok = meck:reset(imboy_journal),
    %% The async entry points return immediately (revocation not blocked).
    T0 = erlang:monotonic_time(millisecond),
    ok = msg_journal_lease_revoke:rotate_user(Sender),
    ok = msg_journal_lease_revoke:rotate_device(Sender, Did),
    ok = msg_journal_lease_revoke:rotate_relation(Sender, Peer),
    true = erlang:monotonic_time(millisecond) - T0 < 200,
    %% Keep the terminal error installed until all three workers have hit it.
    %% Otherwise a delayed worker can rotate the real fence in the next leg.
    Keys = [
        {user, tenant(), Sender},
        {device, tenant(), Sender, Did},
        {relation, tenant(), Sender, Peer}
    ],
    lists:foreach(
        fun(Key) ->
            ok = meck:wait(imboy_journal, set_lease_fence, [Key, 1, revoked, '_'], 5000)
        end,
        Keys
    ).

%% --- idempotent rotation: repeated calls keep advancing the fence ---
repeated_rotation_leg(
    #{
        sender := Sender,
        peer := Peer,
        did := Did,
        partition := Partition,
        epoch := Epoch,
        seq := Seq
    } = S
) ->
    #{actor_version := V4} = S,
    ok = msg_journal_lease_revoke:rotate_key_sync({user, Sender}, 10000),
    ok = msg_journal_lease_revoke:rotate_key_sync({user, Sender}, 10000),
    Proof5 = leased(issue_lease(Sender, Did, Peer)),
    #{versions := #{actor := V6}} = Proof5,
    true = V6 =:= V4 + 6,
    Next = Seq + 1,
    {ok, new, Partition, Next} = append(Sender, Peer, <<"m-6">>, Did, Epoch, Proof5),
    S#{proof => Proof5, seq => Next}.

%% --- the production ban path: user_repo:update_tx/3 on real Ra ---
%% The ban returns with the fence already revoked and nothing left to run
%% after a commit: from that moment a pre-ban proof is rejected by real
%% appends and the account cannot be issued a new lease (T1, T3).
production_ban_leg(#{epoch := Epoch, peer := Peer} = S) ->
    User = 1003,
    Did = <<"banned-device">>,
    Partition = msg_journal_writer:c2c_partition_key(User, Peer),
    {ok, {ok, _}, _} = imboy_journal:activate_partition_cutover(
        Partition, tenant(), Epoch, 1, 43, 42, 5000
    ),
    Proof = leased(issue_lease(User, Did, Peer)),
    {ok, new, Partition, 1} = append(User, Peer, <<"p-1">>, Did, Epoch, Proof),
    {ok, 1} = user_repo:update_tx(tx, User, #{status => 0}),
    {error, lease_fence_mismatch} = append(User, Peer, <<"p-2">>, Did, Epoch, Proof),
    {ok, {error, lease_fence_mismatch}, _} = imboy_journal:check_c2c_lease(Proof, 5000),
    {error, fence_rejected} = issue_lease(User, Did, Peer),
    %% Still revoked when the same ban is written again (AC4).
    committed_status(User, 0),
    {ok, 1} = user_repo:update_tx(tx, User, #{status => 0}),
    {error, lease_fence_mismatch} = append(User, Peer, <<"p-2">>, Did, Epoch, Proof),
    S#{
        banned => User,
        banned_did => Did,
        banned_proof => Proof,
        banned_partition => Partition
    }.

%% --- a Journal that cannot take the fence fails the ban outright (T2, T7) ---
journal_down_ban_leg(S) ->
    User = 1007,
    ok = meck:new(imboy_journal, [non_strict, no_link, passthrough]),
    try
        meck:expect(
            imboy_journal, set_lease_fence, 4, {ok, {error, lease_capacity_exceeded}, leader}
        ),
        try user_repo:update_tx(tx, User, #{status => 0}) of
            {ok, 1} -> error({ban_committed_without_fence, User})
        catch
            throw:{abort_tx, {journal_revocation_unavailable, lease_capacity_exceeded}} -> ok
        end
    after
        meck:unload(imboy_journal)
    end,
    S.

%% --- revoked is replicated state: it survives a Journal restart (T5) ---
journal_restart_leg(
    #{
        epoch := Epoch,
        peer := Peer,
        banned := User,
        banned_did := Did,
        banned_proof := Proof,
        banned_partition := Partition
    } = S
) ->
    ok = application:stop(imboy_journal),
    {ok, _} = application:ensure_all_started(imboy_journal),
    Check = fun() -> imboy_journal:check_c2c_lease(Proof, 5000) end,
    {ok, {error, lease_fence_mismatch}, _} = await(Check),
    {error, lease_fence_mismatch} = append(User, Peer, <<"p-2">>, Did, Epoch, Proof),
    {error, fence_rejected} = issue_lease(User, Did, Peer),
    %% --- unban: the old proof stays invalid, a newly issued one works (T9, T10) ---
    {ok, 1} = user_repo:update_tx(tx, User, #{status => 1}),
    {error, lease_fence_mismatch} = append(User, Peer, <<"p-3">>, Did, Epoch, Proof),
    Proof2 = leased(issue_lease(User, Did, Peer)),
    %% ban landed 2 (revoked), unban 3 (active)
    #{versions := #{actor := 3}} = Proof2,
    {ok, new, Partition, 2} = append(User, Peer, <<"p-3">>, Did, Epoch, Proof2),
    S.

%% --- an account with a long rotation history is still banned (T8, AC3) ---
%% The fence sits at 41: the ninth rotation of an account and beyond used to
%% be dropped by the probe cap, leaving its pre-ban proofs valid.
high_version_leg(#{epoch := Epoch, peer := Peer} = S) ->
    User = 1004,
    Did = <<"old-device">>,
    Partition = msg_journal_writer:c2c_partition_key(User, Peer),
    {ok, {ok, _}, _} = imboy_journal:activate_partition_cutover(
        Partition, tenant(), Epoch, 1, 43, 42, 5000
    ),
    [ok = fence({user, tenant(), User}, V) || V <- lists:seq(3, 41, 2)],
    Proof = leased(issue_lease(User, Did, Peer)),
    #{versions := #{actor := 41}} = Proof,
    {ok, new, Partition, 1} = append(User, Peer, <<"h-1">>, Did, Epoch, Proof),
    {ok, 1} = user_repo:update_tx(tx, User, #{status => 0}),
    {error, lease_fence_mismatch} = append(User, Peer, <<"h-2">>, Did, Epoch, Proof),
    {error, fence_rejected} = issue_lease(User, Did, Peer),
    %% The ban landed at 64, past 32 stale replies: a second revocation is
    %% idempotent right there.
    {ok, 64} = msg_journal_lease_revoke:revoke_user_sync(User, 5000),
    S.

%% --- Bot as sender, banned account as recipient (T4): the cached Bot grant
%% does not get through, and no new one can be issued ---
bot_to_banned_leg(#{epoch := Epoch} = S) ->
    Bot = 3001,
    Banned = 1005,
    Did = <<"bot-http:v1">>,
    Partition = msg_journal_writer:c2c_partition_key(Bot, Banned),
    {ok, {ok, _}, _} = imboy_journal:activate_partition_cutover(
        Partition, tenant(), Epoch, 1, 43, 42, 5000
    ),
    BotProof = leased(issue_lease(Bot, Did, Banned)),
    #{versions := #{subject := 1}} = BotProof,
    {ok, ok, _} = imboy_journal:check_c2c_lease(BotProof, 5000),
    {ok, new, Partition, 1} = append(Bot, Banned, <<"b-1">>, Did, Epoch, BotProof),
    {ok, 1} = user_repo:update_tx(tx, Banned, #{status => 0}),
    {ok, {error, lease_fence_mismatch}, _} = imboy_journal:check_c2c_lease(BotProof, 5000),
    {error, lease_fence_mismatch} = append(Bot, Banned, <<"b-2">>, Did, Epoch, BotProof),
    {error, fence_rejected} = issue_lease(Bot, Did, Banned),
    %% The ban is scoped to that account: another recipient is not affected,
    %% and the proof of an unrelated account keeps passing.
    Other = 1008,
    OtherPartition = msg_journal_writer:c2c_partition_key(Bot, Other),
    {ok, {ok, _}, _} = imboy_journal:activate_partition_cutover(
        OtherPartition, tenant(), Epoch, 1, 43, 42, 5000
    ),
    {ok, new, OtherPartition, 1} =
        append(Bot, Other, <<"b-3">>, Did, Epoch, leased(issue_lease(Bot, Did, Other))),
    #{proof := Proof} = S,
    {ok, ok, _} = imboy_journal:check_c2c_lease(Proof, 5000),
    S.

%% --- the second phase of a transient rotation cannot undo a ban (R2) ---
restore_guard_leg(#{epoch := Epoch, peer := Peer} = S) ->
    User = 1006,
    Did = <<"guard-device">>,
    Partition = msg_journal_writer:c2c_partition_key(User, Peer),
    {ok, {ok, _}, _} = imboy_journal:activate_partition_cutover(
        Partition, tenant(), Epoch, 1, 43, 42, 5000
    ),
    Proof = leased(issue_lease(User, Did, Peer)),
    {ok, 1} = user_repo:update_tx(tx, User, #{status => 0}),
    committed_status(User, 0),
    %% Logout / password change on the banned account (the worker body of
    %% rotate_user/1): phase 1 lands, phase 2 sees the account inactive and
    %% leaves the fence revoked.
    ok = msg_journal_lease_revoke:rotate_scopes_sync([{user, User}]),
    {error, lease_fence_mismatch} = append(User, Peer, <<"g-2">>, Did, Epoch, Proof),
    {error, fence_rejected} = issue_lease(User, Did, Peer),
    {ok, 1} = user_repo:update_tx(tx, User, #{status => 1}),
    committed_status(User, 1),
    {error, lease_fence_mismatch} = append(User, Peer, <<"g-2">>, Did, Epoch, Proof),
    Proof2 = leased(issue_lease(User, Did, Peer)),
    #{versions := #{actor := 3}} = Proof2,
    {ok, new, Partition, 1} = append(User, Peer, <<"g-2">>, Did, Epoch, Proof2),
    %% The same transient rotation on the active account restores as before.
    ok = msg_journal_lease_revoke:rotate_scopes_sync([{user, User}]),
    #{versions := #{actor := 5}} = leased(issue_lease(User, Did, Peer)),
    S.

%% Stand-in for the PostgreSQL side of user_repo:update_tx/3 and of the
%% account check in the transient restore: the row-lock prepare, the status
%% read and the status UPDATE. Everything between them — the fence landing —
%% is the real code on the real Ra group. The status lives in the application
%% environment because the transient rotation runs in another process.
account_pg_fixture() ->
    ok = meck:new(elib_pg, [non_strict, no_link]),
    ok = meck:new(msg_journal_enterprise_account_revision, [non_strict, no_link]),
    meck:expect(msg_journal_enterprise_account_revision, prepare_change_tx, 2, ok),
    meck:expect(elib_pg, with_tx, 1, fun(Work) -> Work(tx) end),
    %% Absent persisted settings mean the deployment defaults, just as the
    %% lease-repo fixture's empty profile/capabilities lists do.
    meck:expect(elib_pg, query, 2, fun(
        <<"SELECT key, decode", _/binary>>,
        [_AesKey, [<<"product_profile">>, <<"capabilities">>, <<"features">>]]
    ) ->
        {ok, []}
    end),
    meck:expect(elib_pg, query, 3, fun
        (tx, <<"SELECT status FROM", _/binary>>, [Uid]) ->
            Statuses = application:get_env(imboy, drill_account_status, #{}),
            {ok, [#{<<"status">> => maps:get(Uid, Statuses, 1)}]};
        (tx, _Sql, _Params) ->
            {ok, []}
    end),
    meck:expect(elib_pg, execute_count, 3, fun(tx, _Sql, _Params) -> {ok, 1} end),
    meck:expect(elib_pg, abort, 1, fun({abort_tx, _} = Failure) -> erlang:throw(Failure) end),
    ok.

%% The status a commit of the last write leaves behind.
committed_status(Uid, Status) ->
    Statuses = application:get_env(imboy, drill_account_status, #{}),
    ok = application:set_env(imboy, drill_account_status, Statuses#{Uid => Status}).

tenant() ->
    {ok, {dedicated, Tenant}} = application:get_env(imboy, journal_lease_tenant),
    Tenant.

fence(Key, Version) ->
    {ok, ok, _} = imboy_journal:set_lease_fence(Key, Version, active, 5000),
    ok.

%% After a restart the Ra group needs a moment before it answers again.
await(Fun) ->
    await(Fun, erlang:monotonic_time(millisecond) + 10000).

await(Fun, Deadline) ->
    Result = Fun(),
    NotReady =
        lists:member(element(1, Result), [timeout, not_started, member_not_ready]) orelse
            element(1, Result) =:= error,
    case NotReady andalso erlang:monotonic_time(millisecond) < Deadline of
        true ->
            timer:sleep(100),
            await(Fun, Deadline);
        false ->
            Result
    end.

leased({ok, _Lease, Proof}) -> Proof.

issue_lease(Uid, Did, Peer) ->
    State = sender_state(Uid, Did),
    with_lease_repo_mock(fun() -> msg_journal_c2c_lease_cache:prepare(State, Peer, 10000) end).

append(From, To, MsgId, Did, Epoch, Proof) ->
    msg_journal_writer:append_context_with_lease(context(From, To, MsgId, Did), Epoch, Proof, 5000).

%% append_context_with_lease/4 takes the pre-encode context map (the writer
%% owns msg_journal_c2c_event:encode/1).
context(From, To, MsgId, Did) ->
    Stamp = <<"2026-12-06T00:12:00.123Z">>,
    #{
        msg_id => MsgId,
        from_id => From,
        to_id => To,
        msg_type => <<"text">>,
        action => <<>>,
        e2ee => null,
        payload_json => <<"{\"text\":\"hello\"}">>,
        sender_did => Did,
        created_at => Stamp,
        server_ts => Stamp,
        accepted_at => Stamp,
        expire_at => null,
        reply_to_msg_id => null,
        reply_to_from_id => null,
        reply_snippet => null
    }.

sender_state(Uid, Did) ->
    #{
        current_uid => Uid,
        auth_did => Did,
        token_type => <<"tk">>,
        session_epoch => 1,
        journal_session_id => binary:copy(<<"c">>, 64),
        token_expire_at => erlang:system_time(second) + 3600
    }.

session_state(Uid, Did) ->
    sender_state(Uid, Did).

with_lease_repo_mock(Fun) ->
    ok = meck:new(msg_journal_lease_repo, [non_strict, no_link]),
    meck:expect(msg_journal_lease_repo, read, 5, fun(_, _, _, _, _) ->
        {ok, #{now_ms => erlang:system_time(millisecond), profile => [], capabilities => []}}
    end),
    Result = Fun(),
    ok = meck:unload(msg_journal_lease_repo),
    Result.
