-module(msg_journal_m05_chain_tests).
-include_lib("eunit/include/eunit.hrl").
-export([chain_drill/1]).

%% M05: full-chain verification of the Journal-owned C2C slice against the
%% real single-node Ra — Validation → Lease → Append → Ra quorum commit →
%% COMMITTED → SERVER_ACK → Online Delivery (incl. the M04-B recipient
%% wiring) → revocation (M04-C) → idempotency/retry → sequence. The PG
%% projection pipeline and the PG facts gate are covered by
%% msg_journal_m05_lease_pg_tests and the M06 card; the full release E2E
%% belongs to M09.
chain_test_() ->
    {timeout, 90, fun() ->
        Paths = [filename:absname(P) || P <- code:get_path(), filelib:is_dir(P)],
        Opts = #{connection => standard_io, args => ["+S", "2", "-pa" | lists:reverse(Paths)]},
        Dir = filename:join(
            imboy_eunit_tmp:root(),
            "imboy-m05-" ++ os:getpid() ++ "-" ++
                integer_to_list(erlang:unique_integer([positive]))
        ),
        ok = file:make_dir(Dir),
        try
            {ok, Peer, _} = peer:start_link(Opts),
            try
                ok = peer:call(Peer, ?MODULE, chain_drill, [Dir], 80000)
            after
                peer:stop(Peer)
            end
        after
            ok = file:del_dir_r(Dir)
        end
    end}.

chain_drill(Dir) ->
    ok = file:set_cwd(Dir),
    ok = application:load(imboy_journal),
    ok = application:set_env(imboy_journal, enabled, true),
    ok = application:set_env(imboy_journal, data_dir, filename:join(Dir, "journal")),
    {ok, _} = application:ensure_all_started(imboy_journal),
    ok = imboy_syn:init(),
    Tenant = <<"m05">>,
    ok = application:set_env(imboy, journal_lease_tenant, {dedicated, Tenant}),
    ok = application:set_env(imboy, journal_lease_ttl_seconds, 3600),
    ok = application:set_env(imboy, jwt_key, crypto:strong_rand_bytes(32)),

    %% Periphery mocks: the chain under test is route→lease→append→ack→
    %% delivery. PG staging/archiving, billing and the async pool are mocked
    %% so the zero-PG-write negative assertion is a runtime fact, and the
    %% Journal facts read is mocked (the real PG gate has its own suite).
    Mecked = [
        msg_rate_logic,
        billing_meter,
        elib_async,
        msg_store_worker,
        msg_store_repo,
        msg_c2c_repo,
        personal_message_order_repo,
        ai_agent_reply,
        msg_journal_lease_repo,
        elib_pg
    ],
    lists:foreach(fun(M) -> ok = meck:new(M, [non_strict, no_link]) end, Mecked),
    meck:expect(msg_rate_logic, check_and_record, 1, ok),
    meck:expect(billing_meter, meter, 2, ok),
    meck:expect(elib_async, async, 1, fun(Fun) -> Fun() end),
    meck:expect(msg_journal_lease_repo, read, 5, fun(_, _, _, _, _) ->
        {ok, #{now_ms => erlang:system_time(millisecond), profile => [], capabilities => []}}
    end),
    %% The same synthetic PG defaults feed the real local policy cache.
    %% Do not replace policy validation or the Ra lease checks with mocks.
    meck:expect(elib_pg, query, 2, fun(
        <<"SELECT key, decode", _/binary>>,
        [_AesKey, [<<"product_profile">>, <<"capabilities">>, <<"features">>]]
    ) ->
        {ok, []}
    end),
    try
        with_policy_cache(fun() -> run_chain(Tenant) end)
    after
        lists:foreach(
            fun(M) ->
                case lists:member(M, meck:mocked()) of
                    true -> ok = meck:unload(M);
                    false -> ok
                end
            end,
            [ra | Mecked]
        )
    end.

%% imboy_syn:init/0 above already starts syn and creates the cache scope.
%% As in the lease-revocation drill, the Journal peer also needs the actual
%% local Backend cache and generation metadata before lease issuance.
with_policy_cache(Fun) ->
    Keys = [dsync_enabled, cluster_nodes, cache_fenced_namespaces],
    Saved = [{K, application:get_env(imboy, K)} || K <- Keys],
    try
        ok = application:set_env(imboy, dsync_enabled, false),
        ok = application:set_env(imboy, cluster_nodes, []),
        ok = application:set_env(imboy, cache_fenced_namespaces, []),
        {ok, Cache} = imboy_cache:start_link([{depcache_memory_max, 64}]),
        try
            {ok, Metric} = elib_metric:start_link(),
            try
                {ok, CacheSync} = imboy_cache_sync:start_link(),
                try
                    wait_policy_cache_ready(100),
                    ok = config_ds:warm_policy_values(),
                    {ok, false} = imboy_policy:cached_configured_encryption_required(),
                    Fun()
                after
                    gen_server:stop(CacheSync)
                end
            after
                gen_server:stop(Metric)
            end
        after
            gen_server:stop(Cache)
        end
    after
        lists:foreach(fun({K, V}) -> restore_fixture_env(K, V) end, Saved)
    end.

restore_fixture_env(Key, undefined) -> application:unset_env(imboy, Key);
restore_fixture_env(Key, {ok, Value}) -> application:set_env(imboy, Key, Value).

wait_policy_cache_ready(0) ->
    error(policy_cache_not_ready);
wait_policy_cache_ready(N) ->
    case imboy_cache_sync:status() of
        ready -> ok;
        _ ->
            timer:sleep(25),
            wait_policy_cache_ready(N - 1)
    end.

run_chain(Tenant) ->
    Sender = 2001,
    Peer1 = 2002,
    Did = <<"m05-device">>,
    Partition = msg_journal_writer:c2c_partition_key(Sender, Peer1),
    Epoch = 700,
    {ok, {ok, _Mapping}, _} = imboy_journal:activate_partition_cutover(
        Partition, Tenant, Epoch, 1, 43, 42, 5000
    ),
    SenderState = state(Sender, Did),
    ok = imboy_syn:join(Peer1, <<"desktop">>, self(), <<"receiver-did">>),

    %% --- 1. plain text full chain: Validation → Lease → Append → COMMITTED →
    %%        SERVER_ACK → Online Delivery (G-1 last leg) ---
    Ack1 = send(Sender, Peer1, Did, <<"m05-1">>),
    #{<<"conv_seq">> := Conv1} = Ack1,
    true = is_integer(Conv1) andalso Conv1 > 0,
    Frame1 = recv_offer(),
    %% The recipient consumes the offer only with a signed session grant:
    %% issue a real one against the drill journal (fence seeding + quorum).
    RecipientState0 = recipient_state(Peer1, <<"receiver-did">>),
    {ok, RecipientLease} = msg_journal_auth_lease:issue(
        RecipientState0, ordinary_session, 300, 10000
    ),
    RecipientState = RecipientState0#{journal_session_lease => RecipientLease},
    {reply, {text, Frame1}, _RState1, hibernate} =
        websocket_handler:websocket_info(
            {journal_c2c_delivery, Tenant, Peer1, <<"receiver-did">>, Frame1},
            RecipientState
        ),
    #{<<"id">> := <<"m05-1">>, <<"payload">> := #{<<"text">> := <<"hello-1">>}} =
        jsone:decode(Frame1, [{object_format, map}]),

    %% --- 8. sender DID binding on the committed event (read back from WAL;
    %%        get_event returns the submitted event shape, atom keys) ---
    EventId = event_id_for(Sender, Did, <<"m05-1">>),
    {ok, {ok, Stored1}, _} = imboy_journal:get_event(EventId, 5000),
    #{partition_key := Partition, producer_id := ProducerBin} = Stored1,
    ?assertEqual(integer_to_binary(Sender), ProducerBin),
    Row1 = jsone:decode(maps:get(payload, Stored1), [{object_format, map}]),
    #{<<"sender_did">> := Did, <<"from_id">> := Sender, <<"to_id">> := Peer1} = Row1,

    %% --- 5. sequence monotonic across sends ---
    Ack2 = send(Sender, Peer1, Did, <<"m05-2">>),
    #{<<"conv_seq">> := Conv2} = Ack2,
    true = Conv2 > Conv1,
    _Frame2 = recv_offer(),

    %% --- 7. duplicate request: same MsgId + same client payload (only the
    %%        server stamps vary) → conflict → WAL same_request check →
    %%        duplicate ack with the ORIGINAL conv_seq, no re-billing ---
    BillingBefore = meck:num_calls(billing_meter, meter, '_'),
    {reply, AckDup} = send_reply(Sender, Peer1, Did, <<"m05-2">>),
    #{<<"conv_seq">> := Conv2, <<"type">> := <<"C2C_SERVER_ACK">>} = AckDup,
    ?assertEqual(BillingBefore, meck:num_calls(billing_meter, meter, '_')),
    no_offer(),

    %% --- 4. timeout → outcome_unknown → safe retry resolves ---
    %% Deterministic timeout at the ra seam (a real 1 ms timeout can win on a
    %% warm single-node leader, which is itself proof of commit-safety).
    ok = meck:new(ra, [passthrough, no_link]),
    meck:expect(ra, process_command, 3, fun(Leader, Cmd, T) ->
        case {erlang:get(m05_inject_eid), Cmd} of
            {Id, {append_if_owner_and_lease, _Ep, _Proof, #{event_id := Id}}} when
                Id =/= undefined
            ->
                erlang:erase(m05_inject_eid),
                {timeout, server};
            _ ->
                meck:passthrough([Leader, Cmd, T])
        end
    end),
    erlang:put(m05_inject_eid, event_id_for(Sender, Did, <<"m05-4">>)),
    {ok, _Lease, ProofTerm} = msg_journal_c2c_lease_cache:get(SenderState, Peer1, 10000),
    Ctx4 = context(Sender, Peer1, <<"m05-4">>),
    {error, outcome_unknown} = msg_journal_writer:append_context_with_lease(
        Ctx4, Epoch, ProofTerm, 5000
    ),
    erlang:erase(m05_inject_eid),
    ok = meck:unload(ra),
    {reply, Ack4} = send_reply(Sender, Peer1, Did, <<"m05-4">>),
    #{<<"conv_seq">> := Conv4} = Ack4,
    true = Conv4 > Conv2,
    _Frame4 = recv_offer(),

    %% --- 6. revocation (M04-C): rotate → cached lease send fails closed →
    %%        cache self-heal → re-issue → send recovers ---
    ok = msg_journal_lease_revoke:rotate_key_sync({user, Sender}, 10000),
    R6a = send_reply_sticky(Sender, Peer1, Did, <<"m05-6a">>),
    {reply, #{<<"action">> := <<"service_unavailable">>}} = R6a,
    no_offer(),
    Ack6 = send(Sender, Peer1, Did, <<"m05-6b">>),
    #{<<"conv_seq">> := Conv6} = Ack6,
    true = Conv6 > Conv4,
    _Frame6 = recv_offer(),

    %% --- 2. Both E2EE default-OFF ingress and explicitly enabled downstream
    %%        Journal context fail closed (no billing, delivery or event). ---
    SeqBefore = seq_head(Partition),
    BillingBeforeE2ee = meck:num_calls(billing_meter, meter, '_'),
    {reply, #{
        <<"action">> := <<"policy_violation">>,
        <<"payload">> := #{<<"reason">> := <<"e2ee_disabled">>}
    }} = send_reply_e2ee(Sender, Peer1, Did, <<"m05-7-disabled">>),
    ?assertEqual(SeqBefore, seq_head(Partition)),
    ?assertEqual(BillingBeforeE2ee, meck:num_calls(billing_meter, meter, '_')),
    no_offer(),
    with_e2ee_enabled(fun() ->
        {reply, #{<<"action">> := <<"service_unavailable">>}} =
            send_reply_e2ee(Sender, Peer1, Did, <<"m05-7">>),
        ?assertEqual(SeqBefore, seq_head(Partition)),
        ?assertEqual(BillingBeforeE2ee, meck:num_calls(billing_meter, meter, '_')),
        no_offer()
    end),
    ?assertEqual(
        {error, <<"e2ee_disabled">>},
        imboy_policy:validate_e2ee_frame(<<"text">>, <<>>, #{})
    ),

    %% --- 3. forged client DID cannot enter the accepted event ---
    {reply, #{<<"action">> := <<"service_unavailable">>}} =
        send_reply_forged_did(Sender, Peer1, Did, <<"m05-8">>),
    ?assertEqual(SeqBefore, seq_head(Partition)),
    no_offer(),

    %% --- 9. unowned partitions are rejected before any write ---
    ?assertEqual(unowned, msg_c2c_logic:journal_cutover_route(3001, 3002)),

    %% --- 10. negative: zero PG staging / no double-write / no legacy side
    %%         effects on the Journal owner path ---
    lists:foreach(
        fun(M) -> ?assertEqual(0, meck:num_calls(M, '_', '_')) end,
        [
            msg_store_worker,
            msg_store_repo,
            msg_c2c_repo,
            personal_message_order_repo,
            ai_agent_reply
        ]
    ),

    ok.

%% The product build and default switch are unchanged. Simulate only an
%% enabled deployment in this isolated peer, using the actual policy cache:
%% absent persisted features fall back to the explicit application env.
with_e2ee_enabled(Fun) ->
    Previous = application:get_env(imboy, features),
    ok = meck:new(imboy_feature, [passthrough, no_link]),
    try
        ok = meck:expect(imboy_feature, compiled, fun
            (e2ee) -> true;
            (Feature) -> meck:passthrough([Feature])
        end),
        %% The default runtime switch still denies, even with the compiled
        %% feature bit simulated true.
        {error, <<"e2ee_disabled">>} =
            imboy_policy:validate_e2ee_frame(<<"text">>, <<>>, #{}),
        ok = application:set_env(imboy, features, #{e2ee => true}),
        ok = imboy_policy:validate_e2ee_frame(<<"text">>, <<>>, #{}),
        Fun()
    after
        restore_fixture_env(features, Previous),
        ok = meck:unload(imboy_feature)
    end.

%% ------------------------------------------------------------------
%% Harness
%% ------------------------------------------------------------------

send(Uid, PeerUid, Did, MsgId) ->
    {reply, Ack} = send_reply(Uid, PeerUid, Did, MsgId),
    Ack.

%% Drive the real entry point with a fresh lease cache and collect the async
%% SERVER_ACK reply.
send_reply(Uid, PeerUid, Did, MsgId) ->
    ok = msg_journal_c2c_lease_cache:clear(),
    Data = data(Uid, PeerUid, Did, MsgId, #{<<"e2ee">> => null}),
    ok = msg_c2c_logic:c2c(MsgId, Uid, Data),
    ack().

%% Keeps the process-dictionary lease cache: exercises the stale cached
%% lease after a fence rotation (production WS behaviour).
send_reply_sticky(Uid, PeerUid, Did, MsgId) ->
    Data = data(Uid, PeerUid, Did, MsgId, #{<<"e2ee">> => null}),
    %% The rejected send replies synchronously (no async ack follows).
    case msg_c2c_logic:c2c(MsgId, Uid, Data) of
        ok -> ack();
        {reply, _} = Direct -> Direct
    end.

send_reply_e2ee(Uid, PeerUid, Did, MsgId) ->
    ok = msg_journal_c2c_lease_cache:clear(),
    Data = data(Uid, PeerUid, Did, MsgId, #{<<"e2ee">> => #{<<"v">> => 3, <<"ct">> => <<"x">>}}),
    %% Rejected in-chain: the reply IS the expected service_unavailable s2c.
    case msg_c2c_logic:c2c(MsgId, Uid, Data) of
        ok -> ack();
        {reply, _} = Direct -> Direct
    end.

send_reply_forged_did(Uid, PeerUid, Did, MsgId) ->
    ok = msg_journal_c2c_lease_cache:clear(),
    Data = data(Uid, PeerUid, Did, MsgId, #{<<"e2ee">> => null}),
    %% The handler stamps the SERVER-authenticated did into Data; a client
    %% lying inside its own payload must not change the accepted event.
    Forged = Data#{
        <<"payload">> =>
            (maps:get(<<"payload">>, Data))#{<<"sender_did">> => <<"forged-device">>}
    },
    case msg_c2c_logic:c2c(MsgId, Uid, Forged) of
        ok -> ack();
        {reply, _} = Direct -> Direct
    end.

ack() ->
    receive
        {journal_commit_ack, Ack} -> {reply, Ack};
        {reply, Ack} -> {reply, Ack}
    after 15000 -> error(no_ack)
    end.

recv_offer() ->
    receive
        {journal_c2c_delivery, _Tenant, _Uid, _Did, Frame} -> Frame
    after 15000 -> error(no_offer)
    end.

no_offer() ->
    receive
        {journal_c2c_delivery, _, _, _, _} -> error(unexpected_delivery)
    after 50 -> ok
    end.

%% Tolerate both list shapes: main journal returns {ok, List, Leader}, the
%% cutover-era dep returns {ok, {RaIndex, List}, Leader}.
seq_head(Partition) ->
    case imboy_journal:list_partitions() of
        {ok, Partitions, _} when is_list(Partitions) ->
            head_of(Partitions, Partition);
        {ok, {_Index, Partitions}, _} when is_list(Partitions) ->
            head_of(Partitions, Partition)
    end.

head_of(Partitions, Partition) ->
    {Partition, Seq} = lists:keyfind(Partition, 1, Partitions),
    Seq.

event_id_for(From, Did, MsgId) ->
    iolist_to_binary([
        <<"c2c:">>,
        integer_to_binary(From),
        <<":">>,
        integer_to_binary(byte_size(Did)),
        <<":">>,
        Did,
        <<":">>,
        integer_to_binary(byte_size(MsgId)),
        <<":">>,
        MsgId
    ]).

%% append_context_with_lease/4 takes the pre-encode context map (the writer
%% owns msg_journal_c2c_event:encode/1).
context(From, To, MsgId) ->
    Stamp = <<"2026-12-06T00:00:00.123Z">>,
    #{
        msg_id => MsgId,
        from_id => From,
        to_id => To,
        msg_type => <<"text">>,
        action => <<>>,
        e2ee => null,
        payload_json => <<"{\"text\":\"hello-n\"}">>,
        sender_did => <<"m05-device">>,
        created_at => Stamp,
        server_ts => Stamp,
        accepted_at => Stamp,
        expire_at => null,
        reply_to_msg_id => null,
        reply_to_from_id => null,
        reply_snippet => null
    }.

data(Uid, PeerUid, Did, MsgId, Overlays) ->
    State = state(Uid, Did),
    %% A client retry of the same MsgId carries the SAME client-supplied
    %% created_at (only the server stamps vary) — same_request relies on it.
    Base = #{
        <<"to">> => integer_to_binary(PeerUid),
        <<"payload">> => #{
            <<"text">> => text_for(MsgId),
            <<"peer_id">> => integer_to_binary(PeerUid),
            <<"sender_did">> => Did,
            <<"sender_dtype">> => <<"ios">>
        },
        <<"created_at">> => client_created_at(MsgId),
        <<"msg_type">> => <<"text">>,
        <<"action">> => <<>>,
        <<"e2ee">> => null,
        <<"sender_did">> => Did,
        journal_auth_context => State
    },
    maps:merge(Base, Overlays).

text_for(<<"m05-1">>) -> <<"hello-1">>;
text_for(<<"m05-2">>) -> <<"hello-2">>;
text_for(_) -> <<"hello-n">>.

client_created_at(MsgId) ->
    1733000000000 + (erlang:phash2(MsgId) rem 1000000).

state(Uid, Did) ->
    #{
        current_uid => Uid,
        auth_did => Did,
        token_type => <<"tk">>,
        session_epoch => 1,
        journal_session_id => binary:copy(<<"m">>, 64),
        token_expire_at => erlang:system_time(second) + 3600
    }.

recipient_state(Uid, Did) ->
    state(Uid, Did).
