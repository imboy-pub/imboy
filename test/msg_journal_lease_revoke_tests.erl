-module(msg_journal_lease_revoke_tests).
-include_lib("eunit/include/eunit.hrl").
-export([wal_drill/1]).

%% Without a lease tenant there is no Journal lease infrastructure: the
%% rotation entry points must be a no-op (no worker, no journal traffic).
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
        )
    after
        restore_tenant(Previous)
    end.

restore_tenant(undefined) -> application:unset_env(imboy, journal_lease_tenant);
restore_tenant({ok, Value}) -> application:set_env(imboy, journal_lease_tenant, Value).

%% The transaction-bound hand-off registers exactly one commit action keyed by
%% the account, and fails closed outside a transaction instead of rotating.
after_commit_binding_test() ->
    Previous = application:get_env(imboy, journal_lease_tenant),
    application:unset_env(imboy, journal_lease_tenant),
    try
        Conn = self(),
        ?assertThrow(
            {abort_tx, transaction_context_missing},
            msg_journal_lease_revoke:rotate_user_after_commit(Conn, 18)
        ),
        put(elib_pg_commit_actions, {Conn, #{}}),
        ok = msg_journal_lease_revoke:rotate_user_after_commit(Conn, 18),
        {Conn, #{{journal_lease_revoke, 18} := Action}} = get(elib_pg_commit_actions),
        %% Without a lease tenant the rotation is the documented no-op.
        ?assertEqual(ok, Action()),
        %% Re-registering in the same transaction keeps a single action.
        ok = msg_journal_lease_revoke:rotate_user_after_commit(Conn, 18),
        {Conn, Actions} = get(elib_pg_commit_actions),
        ?assertEqual(1, map_size(Actions)),
        erase(elib_pg_commit_actions)
    after
        restore_tenant(Previous)
    end.

%% M04-C: revocation entries publish Journal lease fence rotations against
%% the real single-node Ra (real PG is exercised by the wiring suites and
%% the M05 chain drill; this drill owns the fence semantics end to end).
fence_rotation_semantics_test_() ->
    {timeout, 60, fun() ->
        Paths = [filename:absname(P) || P <- code:get_path(), filelib:is_dir(P)],
        Opts = #{connection => standard_io, args => ["+S", "2", "-pa" | lists:reverse(Paths)]},
        Dir = filename:join(
            "/tmp",
            "imboy-revoke-" ++ os:getpid() ++ "-" ++
                integer_to_list(erlang:unique_integer([positive]))
        ),
        ok = file:make_dir(Dir),
        try
            {ok, Peer, _} = peer:start_link(Opts),
            try
                ok = peer:call(Peer, ?MODULE, wal_drill, [Dir], 50000)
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
    {ok, {ok, Mapping}, _Leader} = imboy_journal:activate_partition_cutover(
        Partition, Tenant, Epoch, 1, 43, 42, 5000
    ),

    %% --- rotation invalidates in-flight proofs, future issuance survives ---
    Proof0 = issue_lease(Sender, Did, Peer1),
    {ok, new, Partition, 1} = msg_journal_writer:append_context_with_lease(
        context(Sender, Peer1, <<"m-1">>), Epoch, Proof0, 5000
    ),
    ok = msg_journal_lease_revoke:rotate_key_sync({user, Sender}, 10000),
    {error, lease_fence_mismatch} = msg_journal_writer:append_context_with_lease(
        context(Sender, Peer1, <<"m-2">>), Epoch, Proof0, 5000
    ),
    %% Re-issue binds the rotated actor version; the pipeline recovers.
    Proof1 = issue_lease(Sender, Did, Peer1),
    #{versions := #{actor := RotatedUserV}} = Proof1,
    true = RotatedUserV >= 2,
    {ok, new, Partition, 2} = msg_journal_writer:append_context_with_lease(
        context(Sender, Peer1, <<"m-2">>), Epoch, Proof1, 5000
    ),

    %% --- device scope shape and rotation ---
    ok = msg_journal_lease_revoke:rotate_key_sync({device, Sender, Did}, 10000),
    {error, lease_fence_mismatch} = msg_journal_writer:append_context_with_lease(
        context(Sender, Peer1, <<"m-3">>), Epoch, Proof1, 5000
    ),
    Proof2 = issue_lease(Sender, Did, Peer1),
    {ok, new, Partition, 3} = msg_journal_writer:append_context_with_lease(
        context(Sender, Peer1, <<"m-3">>), Epoch, Proof2, 5000
    ),

    %% --- relation scope shape (both directions of the pair) ---
    ok = msg_journal_lease_revoke:rotate_key_sync({relation, Sender, Peer1}, 10000),
    ok = msg_journal_lease_revoke:rotate_key_sync({relation, Peer1, Sender}, 10000),
    {error, lease_fence_mismatch} = msg_journal_writer:append_context_with_lease(
        context(Sender, Peer1, <<"m-4">>), Epoch, Proof2, 5000
    ),
    Proof3 = issue_lease(Sender, Did, Peer1),
    {ok, new, Partition, 4} = msg_journal_writer:append_context_with_lease(
        context(Sender, Peer1, <<"m-4">>), Epoch, Proof3, 5000
    ),

    %% --- CAS escalation from a manually advanced version ---
    #{versions := #{actor := V3}} = Proof3,
    {ok, ok, _} = imboy_journal:set_lease_fence({user, Tenant, Sender}, V3 + 3, active, 5000),
    ok = msg_journal_lease_revoke:rotate_key_sync({user, Sender}, 10000),
    {error, lease_fence_mismatch} = msg_journal_writer:append_context_with_lease(
        context(Sender, Peer1, <<"m-5">>), Epoch, Proof3, 5000
    ),
    Proof4 = issue_lease(Sender, Did, Peer1),
    #{versions := #{actor := V4}} = Proof4,
    %% Each successful rotation advances the fence by two versions: the landed
    %% revoked probe (Seen+1) and the active restore (Seen+2).
    true = V4 =:= V3 + 5,
    {ok, new, Partition, 5} = msg_journal_writer:append_context_with_lease(
        context(Sender, Peer1, <<"m-5">>), Epoch, Proof4, 5000
    ),

    %% --- session lease heartbeat keeps failing (WS 1013 close path) after rotation ---
    RecipientState = session_state(Sender, Did),
    {ok, SessionLease} = with_lease_repo_mock(fun() ->
        msg_journal_auth_lease:issue(RecipientState, ordinary_session, 300, 10000)
    end),
    WithLease = RecipientState#{journal_session_lease => SessionLease},
    {ok, DebugProof} = msg_journal_auth_lease:verify(
        SessionLease, RecipientState, ordinary_session
    ),
    io:format("DEBUG session check: ~p~nproof=~p~n", [
        imboy_journal:check_session_lease(DebugProof, 5000), DebugProof
    ]),
    {active, _Restricted} = msg_journal_ws_session:heartbeat(unavailable, WithLease),
    ok = msg_journal_lease_revoke:rotate_key_sync({user, Sender}, 10000),
    unavailable = msg_journal_ws_session:heartbeat(unavailable, WithLease),

    %% --- terminal and journal-down errors never retry-loop in the sync path ---
    ok = meck:new(imboy_journal, [non_strict, no_link, passthrough]),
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
    %% The async entry points return immediately (revocation not blocked).
    T0 = erlang:monotonic_time(millisecond),
    ok = msg_journal_lease_revoke:rotate_user(Sender),
    ok = msg_journal_lease_revoke:rotate_device(Sender, Did),
    ok = msg_journal_lease_revoke:rotate_relation(Sender, Peer1),
    true = erlang:monotonic_time(millisecond) - T0 < 200,
    ok = meck:unload(imboy_journal),

    %% --- idempotent rotation: repeated calls keep advancing the fence ---
    ok = msg_journal_lease_revoke:rotate_key_sync({user, Sender}, 10000),
    ok = msg_journal_lease_revoke:rotate_key_sync({user, Sender}, 10000),
    Proof5 = issue_lease(Sender, Did, Peer1),
    #{versions := #{actor := V6}} = Proof5,
    true = V6 =:= V4 + 6,
    {ok, new, Partition, 6} = msg_journal_writer:append_context_with_lease(
        context(Sender, Peer1, <<"m-6">>), Epoch, Proof5, 5000
    ),

    %% --- banned account: the subject fence rejects every proof that targets
    %% the account, including a Bot grant issued while it was active ---
    Bot = 3001,
    Banned = 1003,
    BannedPartition = msg_journal_writer:c2c_partition_key(Bot, Banned),
    {ok, {ok, _}, _} = imboy_journal:activate_partition_cutover(
        BannedPartition, Tenant, Epoch, 1, 43, 42, 5000
    ),
    BotProof = issue_lease(Bot, <<"bot-http:v1">>, Banned),
    #{versions := #{subject := SubjectV}} = BotProof,
    true = SubjectV =:= 1,
    {ok, ok, _} = imboy_journal:check_c2c_lease(BotProof, 5000),
    {ok, new, BannedPartition, 1} = msg_journal_writer:append_context_with_lease(
        context(Bot, Banned, <<"b-1">>, <<"bot-http:v1">>), Epoch, BotProof, 5000
    ),
    ok = msg_journal_lease_revoke:rotate_key_sync({user, Banned}, 10000),
    {ok, {error, lease_fence_mismatch}, _} = imboy_journal:check_c2c_lease(BotProof, 5000),
    {error, lease_fence_mismatch} = msg_journal_writer:append_context_with_lease(
        context(Bot, Banned, <<"b-2">>, <<"bot-http:v1">>), Epoch, BotProof, 5000
    ),
    %% The rotation is scoped to that account: proofs of other accounts keep working.
    {ok, new, Partition, 7} = msg_journal_writer:append_context_with_lease(
        context(Sender, Peer1, <<"m-7">>), Epoch, Proof5, 5000
    ),
    ok.

%% append_context_with_lease/4 takes the pre-encode context map (the writer
%% owns msg_journal_c2c_event:encode/1).
context(From, To, MsgId) ->
    context(From, To, MsgId, <<"sender-device">>).

context(From, To, MsgId, Did) ->
    Stamp = <<"2026-12-06T00:00:00.123Z">>,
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

issue_lease(Uid, Did, Peer) ->
    State = sender_state(Uid, Did),
    {ok, _Lease, Proof} = with_lease_repo_mock(fun() ->
        msg_journal_c2c_lease_cache:prepare(State, Peer, 10000)
    end),
    Proof.

with_lease_repo_mock(Fun) ->
    ok = meck:new(msg_journal_lease_repo, [non_strict, no_link]),
    meck:expect(msg_journal_lease_repo, read, 5, fun(_, _, _, _, _) ->
        {ok, #{now_ms => erlang:system_time(millisecond), profile => [], capabilities => []}}
    end),
    Result = Fun(),
    ok = meck:unload(msg_journal_lease_repo),
    Result.
