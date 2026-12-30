-module(joint).
-export([pin/1, supply/4, sign_member/1]).
-export([snapshot_installed/4]).
-include_lib("eunit/include/eunit.hrl").
-define(V, imboy_journal_decision_machine).
-export([run/0, init/1, version/0, apply/3, overview/1]).
run() ->
    ok = native_journal_binding(),
    ok = ensure_distribution(),
    Suffix = integer_to_list(erlang:unique_integer([positive])),
    SystemName = list_to_atom("journal_quorum_system_" ++ Suffix),
    ClusterName = list_to_atom("journal_quorum_cluster_" ++ Suffix),
    BaseDir = filename:join(os:getenv("RUN_DIR"), "imboy-journal-quorum-" ++ Suffix),
    LocalNode = node(),
    Peer1Name = list_to_atom("joint1509_peer_a_" ++ Suffix),
    Peer2Name = list_to_atom("joint1509_peer_b_" ++ Suffix),
    {ok, Peer1, Node1} = start_peer(Peer1Name),
    {ok, Peer2, Node2} = start_peer(Peer2Name),
    Members = [{ClusterName, LocalNode}, {ClusterName, Node1}, {ClusterName, Node2}],
    try
        ok = ensure_ra_system_local(SystemName, filename:join(BaseDir, "local")),
        ok = ensure_ra_system_remote(Node1, SystemName, filename:join(BaseDir, "peer-a")),
        ok = ensure_ra_system_remote(Node2, SystemName, filename:join(BaseDir, "peer-b")),
        deadline_quorum(SystemName, Members)
    after
        _ =
            try
                ra_system:stop(SystemName)
            catch
                _:_ -> ok
            end,
        _ =
            try
                peer:stop(Peer1)
            catch
                _:_ -> ok
            end,
        _ =
            try
                peer:stop(Peer2)
            catch
                _:_ -> ok
            end,
        _ = file:del_dir_r(BaseDir)
    end.

deadline_quorum(SystemName, Members) ->
    Name = journal_deadline_quorum,
    [Server | _] = Voters = [{Name, N} || {_, N} <- Members],
    {ok, Peer, _} = peer_start(blue),
    Public = peer:call(Peer, client66, setup, []),
    D = {<<"lab">>, <<"t">>, <<"line">>},
    Partition = <<"c2c:1:2">>,
    K = {<<"pg">>, Partition},
    ReadBase = #{
        tenant => <<"t">>,
        actor => 2,
        subject => 1,
        device => <<"fixture">>,
        session => <<"session">>
    },
    Req1 = #{kind => read, target => [<<"owner-1">>], request_id => <<"read-1">>, content => <<>>},
    {ok, #{partition_key := PartitionB} = Mut1} = imboy_journal_c2c_mutation:event(
        1, Req1, ReadBase
    ),
    K2 = {<<"pg">>, PartitionB},
    KeysAll = [K, K2],
    Config = #{
        name => Name,
        required_consumers => [<<"pg">>],
        projection_authority => {D, Public},
        projection_deadline => true
    },
    {ok, Started, []} = ra:start_cluster(SystemName, Name, {module, ?V, Config}, Voters),
    ?assertEqual(3, length(Started)),
    [
        io:format("loaded ~p ~p ~p~n", [
            N, rpc:call(N, code, which, [ra_log_wal]), rpc:call(N, joint, version, [])
        ])
     || {_, N} <- Voters
    ],
    {ok, Db} = epgsql:connect(#{
        host => {local, os:getenv("SOCK") ++ "/.s.PGSQL.5432"},
        port => 0,
        username => "postgres",
        database => "imboy_pg30_isolated",
        timeout => 3000
    }),
    Keys = [rpc:call(N, joint, pin, [V]) || V = {_, N} <- Voters],
    [KA, KB, KC] = Keys,
    Enroll = lists:flatten(
        io_lib:format(
            "~s/psql -X -v consumer=pg -v partition=~s -v deployment=lab -v tenant=t -v lineage=line -v authority=~s -v member_a=~s -v member_b=~s -v member_c=~s -f '~s/witness/enroll.sql' >enroll.log 2>&1 && echo ok",
            [
                os:getenv("LAB_BIN"),
                binary_to_list(Partition)
                | [binary:encode_hex(X) || X <- [Public, KA, KB, KC]] ++ [os:getenv("M")]
            ]
        )
    ),

    {ok, _} = application:ensure_all_started(ssl),
    reg(imboy_journal_cluster, server_id, {ok, Server}),
    {ok, Der} = file:read_file("client.der"),
    FP = binary:encode_hex(crypto:hash(sha256, Der), lowercase),
    {ok, LS} = gen_tcp:listen(0, [{ip, {127, 0, 0, 1}}]),
    {ok, Port} = inet:port(LS),
    gen_tcp:close(LS),
    Ops = [
        <<"overview">>,
        <<"projection_submit">>,
        <<"read_partition_page">>,
        <<"projection_progress">>,
        <<"projection_witness">>,
        <<"projection_binding">>,
        <<"verify_c2c_mutation">>,
        <<"c2c_projected_read_source_positions">>
    ],
    ok = application:set_env(imboy_journal, transport, #{
        enabled => true,
        port => Port,
        listen_ip => {127, 0, 0, 1},
        certfile => "server.pem",
        keyfile => "server.key",
        cacertfile => "ca.pem",
        roles => #{FP => <<"coordinator">>},
        role_ops => #{<<"coordinator">> => Ops}
    }),
    {ok, _} = imboy_journal_transport:start_link(),
    Pins = maps:from_list(lists:zip(Voters, Keys)),
    {ok, 1} = epgsql:equery(
        Db, "INSERT INTO public.msg_journal_projector_scope VALUES ('pg',$1,'lab','t','line')", [
            Partition
        ]
    ),
    "ok" = string:trim(os:cmd(Enroll)),
    {ok, 1} = epgsql:equery(
        Db, "INSERT INTO public.msg_journal_projector_scope VALUES ('pg',$1,'lab','t','line')", [
            PartitionB
        ]
    ),
    EnrollB = lists:flatten(
        io_lib:format(
            "~s/psql -X -v consumer=pg -v partition=~s -v deployment=lab -v tenant=t -v lineage=line -v authority=~s -v member_a=~s -v member_b=~s -v member_c=~s -f '~s/witness/enroll.sql' >enroll-b.log 2>&1 && echo ok",
            [
                os:getenv("LAB_BIN"),
                binary_to_list(PartitionB)
                | [binary:encode_hex(X) || X <- [Public, KA, KB, KC]] ++ [os:getenv("M")]
            ]
        )
    ),
    "ok" = string:trim(os:cmd(EnrollB)),
    Query = {?V, progress, [K]},
    SigInv = peer:call(Peer, client66, start, [Port, {D, Public}, K, Pins, KeysAll], 10000),
    {ok, PeerB, _} = peer_start(green),
    ok = peer:call(PeerB, client66, setup_shared, []),
    SigInv = peer:call(PeerB, client66, start, [Port, {D, Public}, K2, Pins, KeysAll], 10000),
    [ok = rpc:call(N, joint, supply, [{D, Public}, Pins, KeysAll, SigInv]) || {_, N} <- Voters],
    {ok, Hash} = peer:call(Peer, msg_journal_projection_supply, preflight, []),
    [
        {ok, Hash} = rpc:call(N, imboy_journal_member_receipt, preflight, [V])
     || V = {_, N} <- Voters
    ],
    {ok, Hash} = peer:call(PeerB, msg_journal_projection_supply, preflight, []),
    IA = peer:call(Peer, client66, instance, []),
    IB = peer:call(PeerB, client66, instance, []),
    true = IA =/= IB,
    Parent = self(),
    [
        spawn(fun() -> Parent ! {booted, P0, peer:call(P0, client66, boot, [], 8000)} end)
     || P0 <- [Peer, PeerB]
    ],
    [
        receive
            {booted, P1, ok} -> P1
        after 12000 -> error(boot_timeout)
        end
     || _ <- [1, 2]
    ],
    Await = fun
        Loop(_, 0) ->
            error(gate_timeout);
        Loop(F, N) ->
            case F() of
                true ->
                    ok;
                _ ->
                    timer:sleep(100),
                    Loop(F, N - 1)
            end
    end,
    ok = Await(
        fun() ->
            peer:call(Peer, client66, granted, [K]) andalso
                peer:call(PeerB, client66, granted, [K2])
        end,
        90
    ),
    false = peer:call(Peer, client66, granted, [K2]),
    false = peer:call(PeerB, client66, granted, [K]),
    {ok, _, [{IA, 1, HA}]} = epgsql:equery(
        Db,
        "SELECT instance_id,epoch,handoff_id FROM msg_journal_projector_owner WHERE partition_key=$1",
        [Partition]
    ),
    {ok, _, [{IB, 1, HB}]} = epgsql:equery(
        Db,
        "SELECT instance_id,epoch,handoff_id FROM msg_journal_projector_owner WHERE partition_key=$1",
        [PartitionB]
    ),
    Q2 = {?V, progress, [K2]},
    {ok, {_, {active, {IA, 1, HA}, 0}, 0, 0, 0}, _} = ra:consistent_query(Server, Query, 3000),
    {ok, {_, {active, {IB, 1, HB}, 0}, 0, 0, 0}, _} = ra:consistent_query(Server, Q2, 3000),
    io:format("PARTITIONS distinct=true owners_distinct=true scoped_grants=true~n"),
    P = Partition,
    Run = fun(C) -> ra:process_command(Server, C, 5000) end,
    {ok, {ok, _}, _} = Run({activate_partition_cutover, P, <<"t">>, 1, 1, 1, 0}),
    {ok, 1} = epgsql:equery(
        Db,
        "INSERT INTO public.msg_journal_c2c_cutover(partition_key,cutover_epoch,journal_start_seq,conv_start_seq,legacy_high_water_seq,state,activated_at) VALUES($1,1,1,1,0,'active',clock_timestamp())",
        [P]
    ),
    SignProof = fun(Base) ->
        {ok, {ok, Vs}, _} = Run({ensure_lease_versions, c2c_send, Base}),
        Now = erlang:system_time(millisecond),
        Base#{
            aud => c2c_send, versions => Vs, issued_at_ms => Now - 50, expires_at_ms => Now + 60000
        }
    end,
    Send = SignProof(ReadBase#{actor := 1, subject := 2}),
    [
        begin
            Msg = <<"owner-", (integer_to_binary(Seq))/binary>>,
            Ts = elib_dt:now(),
            {ok, #{event_id := Id} = Encoded} = msg_journal_c2c_event:encode(#{
                from_id => 1,
                to_id => 2,
                msg_id => Msg,
                sender_did => <<"fixture">>,
                msg_type => <<"text">>,
                action => <<"message">>,
                payload_json => <<"{}">>,
                created_at => Ts,
                server_ts => Ts,
                accepted_at => Ts
            }),
            E = Encoded#{event_type => <<"message.c2c.accepted">>},
            {ok, {ok, committed, Id, P, Seq}, _} = Run({append_if_owner_and_lease, 1, Send, E}),
            SrcEvent = peer:call(Peer, client66, read_page, [P, Seq]),
            SrcAuth = peer:call(Peer, client66, auth, []),
            ok = peer:call(Peer, client66, held_callback, [P, SrcEvent, SrcAuth], 20000),
            ok = peer:call(Peer, client66, project, [P], 25000)
        end
     || Seq <- [1, 2]
    ],
    {ok, {_, {active, {IA, 1, HA}, 2}, 2, 0, 2}, _} = ra:consistent_query(Server, Query, 3000),
    {ok, _, [{2}]} = epgsql:equery(
        Db,
        "SELECT count(*) FROM public.msg_store_staging WHERE msg_id IN ('owner-1','owner-2')",
        []
    ),
    {ok, 2} = epgsql:equery(
        Db,
        "INSERT INTO public.enterprise_message_origin(id,conversation_kind,organization_id,application_id,sender_kind,msg_row_id,msg_id,origin_kind) SELECT CASE msg_id WHEN 'owner-1' THEN 90005 ELSE 90006 END,'direct',90003,90004,'application',id,msg_id,'enterprise_application' FROM public.msg_store_staging WHERE msg_id IN ('owner-1','owner-2')",
        []
    ),
    io:format("SOURCE staging=2 real_projection=true enterprise_fixture_bound=true~n"),
    {ok, {ok, committed, _, PartitionB, 1}, _} = Run(
        {append_c2c_mutation, 1, Req1, SignProof(ReadBase), Mut1}
    ),
    OldAuth = peer:call(PeerB, client66, auth, []),
    OldPage = peer:call(PeerB, client66, read_page, [PartitionB, 1]),
    #{partition_seq := 1} = OldPage,
    ok = peer:call(PeerB, client66, pause_plan, [], 10000),
    ok = peer:call(Peer, client66, replan_key, [K2, OldAuth, 2], 10000),
    ok = Await(fun() -> peer:call(Peer, client66, granted, [K2]) end, 110),
    {error, projection_admission_failed} = peer:call(
        PeerB, client66, held_callback, [PartitionB, OldPage, OldAuth], 20000
    ),
    Counts = fun() ->
        epgsql:equery(
            Db,
            "SELECT (SELECT count(*) FROM msg_read WHERE msg_id IN ('owner-1','owner-2')),(SELECT count(*) FROM bot_delivery WHERE event_type='message.enterprise.read'),(SELECT last_partition_seq FROM msg_journal_projector_checkpoint WHERE partition_key=$1)",
            [PartitionB]
        )
    end,
    {ok, _, [{0, 0, 0}]} = Counts(),
    {ok, {_, {active, {IA, 2, <<"2">>}, 0}, 0, 0, 1}, _} = ra:consistent_query(Server, Q2, 3000),
    CurrentAuth = peer:call(Peer, client66, auth, []),
    ok = peer:call(Peer, client66, held_callback, [PartitionB, OldPage, CurrentAuth], 20000),
    ok = peer:call(Peer, client66, project, [PartitionB], 25000),
    {ok, _, [{1, 1, 1}]} = Counts(),
    {ok, {_, {active, {IA, 2, <<"2">>}, 1}, 1, 0, 1}, _} = ra:consistent_query(Server, Q2, 3000),
    io:format(
        "PRELOCK stale_old_callback_refused=true read_outbox_unchanged=true new_owner_once=true J=1 R=0~n"
    ),
    Req2 = Req1#{target := [<<"owner-2">>], request_id := <<"read-2">>},
    {ok, #{partition_key := PartitionB} = Mut2} = imboy_journal_c2c_mutation:event(
        1, Req2, ReadBase
    ),
    {ok, {ok, committed, _, PartitionB, 2}, _} = Run(
        {append_c2c_mutation, 1, Req2, SignProof(ReadBase), Mut2}
    ),
    {ok, _, []} = epgsql:squery(
        Db,
        "CREATE FUNCTION public.fixture_block_outbox() RETURNS trigger LANGUAGE plpgsql SECURITY DEFINER SET search_path=pg_catalog AS $$ BEGIN IF NEW.event_type='message.enterprise.read' THEN PERFORM pg_advisory_xact_lock(530413808); END IF; RETURN NEW; END $$"
    ),
    {ok, _, []} = epgsql:squery(
        Db,
        "CREATE TRIGGER fixture_block_outbox AFTER INSERT ON public.bot_delivery FOR EACH ROW EXECUTE FUNCTION public.fixture_block_outbox()"
    ),
    {ok, _, [_]} = epgsql:equery(Db, "SELECT pg_advisory_lock(530413808)", []),
    HeldAuth = peer:call(Peer, client66, auth, []),
    HeldPage = peer:call(Peer, client66, read_page, [PartitionB, 2]),
    spawn(fun() ->
        Parent !
            {held,
                peer:call(Peer, client66, held_callback, [PartitionB, HeldPage, HeldAuth], 22000)}
    end),
    Blocking = fun(Role) ->
        {ok, _, [{B0}]} = epgsql:equery(
            Db,
            "SELECT EXISTS(SELECT FROM pg_stat_activity WHERE usename=$1 AND pg_backend_pid()=ANY(pg_blocking_pids(pid)))",
            [Role]
        ),
        B0
    end,
    ok = Await(fun() -> Blocking(<<"imboy">>) end, 45),
    ok = peer:call(Peer, client66, pause_plan, [], 10000),
    %% Re-start successor controller on the new three-generation plan. Its
    %% PG freeze must wait for the actual outbox transaction's owner row lock.
    ok = peer:call(PeerB, client66, replan_key, [K2, HeldAuth, 3], 10000),
    ok = Await(
        fun() ->
            {ok, _, [{B0}]} = epgsql:equery(
                Db,
                "SELECT EXISTS(SELECT FROM pg_stat_activity w JOIN pg_stat_activity a ON a.pid=ANY(pg_blocking_pids(w.pid)) WHERE w.usename='lab_w' AND a.usename='imboy')",
                []
            ),
            B0
        end,
        45
    ),
    busy = peer:call(PeerB, client66, grant_status, [K2], 3000),
    {ok, _, [{1, 1, 1}]} = Counts(),
    {ok, {_, {active, {IA, 2, <<"2">>}, 1}, 1, 0, 2}, _} = ra:consistent_query(Server, Q2, 3000),
    io:format(
        "HELD old_real_outbox_tx=true freeze_waits_on_old_tx=true new_coordinator_busy=true unchanged=true~n"
    ),
    {ok, _, [{true}]} = epgsql:equery(Db, "SELECT pg_advisory_unlock(530413808)", []),
    receive
        {held, ok} -> ok
    after 22000 -> error(held_result_missing)
    end,
    ok = Await(fun() -> peer:call(PeerB, client66, granted, [K2]) end, 150),
    {error, projection_admission_failed} = peer:call(
        Peer, client66, held_callback, [PartitionB, HeldPage, HeldAuth], 20000
    ),
    ok = peer:call(PeerB, client66, project, [PartitionB], 25000),
    {ok, _, [{2, 2, 2}]} = Counts(),
    {ok, {_, {active, {IB, 3, <<"3">>}, 2}, 2, 0, 2}, _} = ra:consistent_query(Server, Q2, 3000),
    {ok, _, [{2}]} = epgsql:equery(
        Db,
        "SELECT count(*) FROM public.msg_read r JOIN public.bot_delivery b ON b.xmin=r.xmin JOIN public.msg_journal_projector_decision d ON d.commit_xid::text=r.xmin::text WHERE r.msg_id IN ('owner-1','owner-2') AND b.status='pending' AND b.event_type='message.enterprise.read' AND d.partition_key=$1",
        [PartitionB]
    ),
    {ok, {released, _, _, _} = Terminal, _} = ra:consistent_query(
        Server, {?V, publication, [K2]}, 3000
    ),
    [local(V, {?V, publication, [K2]}, Terminal, 150) || V <- Voters],
    io:format(
        "FINISH held_old_write_once=true takeover_recovered_once=true old_retry_refused=true reads=2 outbox=2 P=2 J=2 R=0~n"
    ),
    peer:stop(PeerB),
    peer:stop(Peer),
    epgsql:close(Db),
    true.
peer_start(Slot) ->
    {ok, P, nonode@nohost} = peer:start_link(#{
        connection => standard_io, args => native_client_args(Slot)
    }),
    ok = native_client_binding(P, Slot),
    {ok, P, isolated}.

-include("../../joint_common.hrl").
