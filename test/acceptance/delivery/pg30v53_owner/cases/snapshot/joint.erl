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
    Proof = #{tenant => <<"t">>, actor => 12, device => <<"phone">>, session => <<"s">>},
    Target = <<"c2c:11:1:d:3:src">>,
    {ok, Ack = #{partition_key := Partition}} = imboy_journal_c2c_receipt:event(Target, Proof),
    K = {<<"pg">>, Partition},
    Config = #{
        name => Name,
        required_consumers => [<<"pg">>],
        projection_authority => {D, Public},
        projection_deadline => true
    },
    Cfgs = [
        begin
            UId = ra:new_uid(atom_to_binary(Name)),
            #{
                id => Id,
                uid => UId,
                cluster_name => Name,
                log_init_args => #{uid => UId, min_snapshot_interval => 1},
                initial_members => Voters,
                machine => {module, ?V, Config}
            }
        end
     || Id <- Voters
    ],
    {ok, Started, []} = ra:start_cluster(SystemName, Cfgs),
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
        <<"projection_binding">>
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
    Query = {?V, progress, [K]},
    SigInv = peer:call(Peer, client66, start, [Port, {D, Public}, K, Pins], 10000),
    {ok, PeerB, _} = peer_start(green),
    ok = peer:call(PeerB, client66, setup_shared, []),
    SigInv = peer:call(PeerB, client66, start, [Port, {D, Public}, K, Pins], 10000),
    [ok = rpc:call(N, joint, supply, [{D, Public}, Pins, K, SigInv]) || {_, N} <- Voters],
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
    Grants = fun() ->
        {
            peer:call(Peer, client66, granted, [K], 3000),
            peer:call(PeerB, client66, granted, [K], 3000)
        }
    end,
    ok = Await(
        fun() ->
            case Grants() of
                {true, false} -> true;
                {false, true} -> true;
                _ -> false
            end
        end,
        80
    ),
    {Winner, Loser, Inst} =
        case Grants() of
            {true, false} -> {Peer, PeerB, IA};
            {false, true} -> {PeerB, Peer, IB}
        end,
    {ok, _, [{Inst, 1, H}]} = epgsql:equery(
        Db, "SELECT instance_id,epoch,handoff_id FROM msg_journal_projector_owner", []
    ),
    {ok, {_, {active, {Inst, 1, H}, 0}, 0, 0, 0}, _} = ra:consistent_query(Server, Query, 3000),
    {ok, _, [{4}]} = epgsql:equery(
        Db, "SELECT count(*)::int FROM pg_stat_activity WHERE usename IN ('lab_r','lab_w')", []
    ),
    io:format("COMPETE distinct_instances=true grants=1 live_scram_connections=4 generation=1~n"),
    P = <<"c2c:11:12">>,
    Run = fun(C) -> ra:process_command(Server, C, 5000) end,
    {ok, {ok, _}, _} = Run({activate_partition_cutover, P, <<"t">>, 1, 1, 1, 0}),
    Message = #{
        event_type => <<"message.c2c.accepted">>,
        event_id => Target,
        idempotency_key => Target,
        schema_version => 1,
        partition_key => P,
        producer_id => <<"11">>,
        payload => iolist_to_binary(
            json:encode(#{
                <<"msg_id">> => <<"src">>,
                <<"from_id">> => 11,
                <<"to_id">> => 12,
                <<"sender_did">> => <<"d">>
            })
        )
    },
    SignProof = fun(Aud, Base) ->
        {ok, {ok, Vs}, _} = Run({ensure_lease_versions, Aud, Base}),
        Now = erlang:system_time(millisecond),
        Base#{aud => Aud, versions => Vs, issued_at_ms => Now - 50, expires_at_ms => Now + 60000}
    end,
    {ok, {ok, committed, Target, P, 1}, _} = Run(
        {append_if_owner_and_lease, 1,
            SignProof(c2c_send, Proof#{actor := 11, device := <<"d">>, subject => 12}), Message}
    ),
    {ok, {ok, committed, _, Partition, 1}, New} = Run(
        {append_c2c_device_ack, Target, SignProof(session, Proof), Ack}
    ),
    io:format("ACK accepted=true~n"),
    {error, not_projection_owner} = peer:call(Loser, client66, project, [Partition], 10000),
    {ok, {_, {active, {Inst, 1, H}, 0}, 0, 0, 1}, _} = ra:consistent_query(Server, Query, 3000),
    {ok, _, [{0}]} = epgsql:equery(
        Db, "SELECT count(*)::int FROM public.msg_journal_projector_decision", []
    ),
    ok = peer:call(Winner, client66, project, [Partition], 10000),
    Wait = fun
        Loop(0) ->
            error(no_release);
        Loop(N) ->
            case ra:consistent_query(New, {?V, publication, [K]}, 2000) of
                {ok, {released, _, _, _} = Done, _} ->
                    Done;
                _ ->
                    timer:sleep(100),
                    Loop(N - 1)
            end
    end,
    Terminal = Wait(90),
    {ok, {_, {active, {Inst, 1, H}, 1}, 1, 1, 1}, _} = ra:consistent_query(Server, Query, 3000),
    [local(V, {?V, publication, [K]}, Terminal, 150) || V <- Voters],
    {ok, _, [{1, true}]} = epgsql:equery(
        Db, "SELECT count(*)::int,bool_and(released) FROM msg_journal_projection_witness", []
    ),
    {ok, _, [{4}]} = epgsql:equery(
        Db, "SELECT count(*)::int FROM pg_stat_activity WHERE usename IN ('lab_r','lab_w')", []
    ),
    {ok, _, [{1}]} = epgsql:equery(
        Db,
        "SELECT count(*)::int FROM public.c2c_device_receipt a JOIN public.msg_journal_projector_decision d ON a.xmin::text=d.commit_xid::text WHERE a.user_id=12 AND a.target_event_id=$1 AND d.epoch=1",
        [Target]
    ),
    io:format("BUSINESS device_ack=1 same_transaction=true~n"),
    {error, not_projection_owner} = peer:call(Loser, client66, project, [Partition], 10000),
    {ok, _, [{1, 1}]} = epgsql:equery(
        Db,
        "SELECT count(*),(SELECT count(*) FROM msg_journal_projector_decision) FROM c2c_device_receipt",
        []
    ),
    {ok, {_, {active, {Inst, 1, H}, 1}, 1, 1, 1}, _} = ra:consistent_query(Server, Query, 3000),
    {ok, _, PriorLeader} = ra:consistent_query(Server, Query, 3000),
    #{last_applied := BeforeSnapshot} = ra:key_metrics(PriorLeader),
    {ok, ok, Leader} = ra:process_command(PriorLeader, snapshot, 10000),
    Index = BeforeSnapshot + 1,
    true = is_integer(Index) andalso Index > 0,
    io:format("SNAPSHOT requested_min_index=~B~n", [Index]),
    ok = Await(
        fun() ->
            lists:all(
                fun(V = {_, N}) ->
                    case rpc:call(N, ra, key_metrics, [V]) of
                        #{snapshot_index := SI} when SI >= Index -> true;
                        _ -> false
                    end
                end,
                Voters
            )
        end,
        150
    ),
    {ok, Terminal, Leader} = ra:consistent_query(Leader, {?V, publication, [K]}, 3000),
    {_, LN} = Leader,
    ok = rpc:call(LN, ra, stop_server, [SystemName, Leader], 10000),
    Choose = fun
        Loop(0) ->
            error(no_new_leader);
        Loop(N) ->
            case
                [
                    V
                 || V = {_, VN} <- Voters,
                    V =/= Leader,
                    #{state := leader} <- [rpc:call(VN, ra, key_metrics, [V])]
                ]
            of
                [NewLeader] ->
                    NewLeader;
                _ ->
                    timer:sleep(50),
                    Loop(N - 1)
            end
    end,
    NewLeader = Choose(200),
    {ok, Terminal, NewLeader} = ra:consistent_query(NewLeader, {?V, publication, [K]}, 3000),
    {ok, {_, {active, {Inst, 1, H}, 1}, 1, 1, 1}, _} = ra:consistent_query(NewLeader, Query, 3000),
    ok = rpc:call(LN, ra, restart_server, [SystemName, Leader], 10000),
    [local(V, {?V, publication, [K]}, Terminal, 150) || V <- Voters],
    [
        begin
            66 = rpc:call(VN, ?V, version, []),
            #{snapshot_index := SI2} = rpc:call(VN, ra, key_metrics, [V]),
            true = SI2 >= Index
        end
     || V = {_, VN} <- Voters
    ],
    [ok = rpc:call(VN, ra, stop_server, [SystemName, V], 10000) || V = {_, VN} <- Voters],
    [undefined = rpc:call(VN, erlang, whereis, [Name]) || {_, VN} <- Voters],
    [ok = rpc:call(VN, ra, restart_server, [SystemName, V], 10000) || V = {_, VN} <- Voters],
    ok = Await(
        fun() ->
            case
                [
                    V
                 || V = {_, VN} <- Voters,
                    #{state := leader} <- [rpc:call(VN, ra, key_metrics, [V])]
                ]
            of
                [_] -> true;
                _ -> false
            end
        end,
        100
    ),
    [FullLeader] = [
        V
     || V = {_, VN} <- Voters, #{state := leader} <- [rpc:call(VN, ra, key_metrics, [V])]
    ],
    {ok, Terminal, FullLeader} = ra:consistent_query(FullLeader, {?V, publication, [K]}, 3000),
    [local(V, {?V, publication, [K]}, Terminal, 150) || V <- Voters],
    [
        begin
            #{snapshot_index := SI3} = rpc:call(VN, ra, key_metrics, [V]),
            true = SI3 >= Index
        end
     || V = {_, VN} <- Voters
    ],
    {ok, {_, {active, {Inst, 1, H}, 1}, 1, 1, 1}, _} = ra:consistent_query(FullLeader, Query, 3000),
    io:format("RESTART all_three_stopped=true snapshot_recovered=true J=1 R=1~n"),
    MsgId2 = <<"two">>,
    Target2 = <<"c2c:11:1:d:3:two">>,
    {ok, Ack2 = #{partition_key := Partition}} = imboy_journal_c2c_receipt:event(Target2, Proof),
    M2 = Message#{
        event_id => Target2,
        idempotency_key => Target2,
        payload => iolist_to_binary(
            json:encode(#{
                <<"msg_id">> => MsgId2,
                <<"from_id">> => 11,
                <<"to_id">> => 12,
                <<"sender_did">> => <<"d">>
            })
        )
    },
    {ok, {ok, committed, Target2, P, 2}, _} = Run(
        {append_if_owner_and_lease, 1,
            SignProof(c2c_send, Proof#{actor := 11, device := <<"d">>, subject => 12}), M2}
    ),
    {ok, {ok, committed, _, Partition, 2}, _} = Run(
        {append_c2c_device_ack, Target2, SignProof(session, Proof), Ack2}
    ),
    {error, not_projection_owner} = peer:call(Loser, client66, project, [Partition], 10000),
    {ok, {_, {active, {Inst, 1, H}, 1}, 1, 1, 2}, _} = ra:consistent_query(FullLeader, Query, 3000),
    {ok, _, [{1}]} = epgsql:equery(
        Db, "SELECT count(*) FROM public.msg_journal_projector_decision", []
    ),
    ok = peer:call(Winner, client66, project, [Partition], 10000),
    Done = Wait(90),
    [local(V, {?V, publication, [K]}, Done, 150) || V <- Voters],
    {ok, {_, {active, {Inst, 1, H}, 2}, 2, 2, 2}, _} = ra:consistent_query(FullLeader, Query, 3000),
    {ok, _, [{2, 2, 2}]} = epgsql:equery(
        Db,
        "SELECT count(*),(SELECT count(*) FROM msg_journal_projector_decision),(SELECT count(*) FROM msg_journal_projection_witness WHERE released) FROM c2c_device_receipt",
        []
    ),
    io:format(
        "FINISH snapshots=3 leader_changed=true restarted=true stale_refused=true unique_effects=2 J=2 R=2~n"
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
