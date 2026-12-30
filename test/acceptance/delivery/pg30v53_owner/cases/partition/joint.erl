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
        deadline_quorum(SystemName, Members, [{Node1, Peer1}, {Node2, Peer2}])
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

deadline_quorum(SystemName, Members, PeerMap) ->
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
    io:format("ROUND generation=1 two_live=true exclusive=true effects=1 J=1 R=1~n"),
    %% Isolate the current test leader in both directions using test-node-only
    %% distribution cookie preferences. The controller-to-peer standard-I/O link remains independent.
    {ok, _, OldLeader} = ra:consistent_query(Server, Query, 3000),
    case OldLeader =:= Server of
        true -> ok;
        false -> ok = ra:transfer_leadership(OldLeader, Server)
    end,
    ok = Await(
        fun() ->
            case ra:members(Server) of
                {ok, _, Server} -> true;
                _ -> false
            end
        end,
        150
    ),
    Cookie = erlang:get_cookie(),
    Block = list_to_atom("test_partition_" ++ integer_to_list(erlang:unique_integer([positive]))),
    [
        begin
            true = peer:call(PIO, erlang, set_cookie, [node(), Cookie]),
            true = erlang:set_cookie(N, Block),
            _ = erlang:disconnect_node(N)
        end
     || {N, PIO} <- PeerMap
    ],
    %% Verify neither isolated endpoint lists the other; majority links remain.
    ok = Await(
        fun() ->
            not lists:any(
                fun({N, PIO}) ->
                    lists:member(N, nodes()) orelse
                        lists:member(node(), peer:call(PIO, erlang, nodes, [], 3000))
                end,
                PeerMap
            )
        end,
        50
    ),
    {MajorityNode, MajorityPeer} = hd(PeerMap),
    MServer = {Name, MajorityNode},
    Failed = ra:consistent_query(Server, Query, 1000),
    case Failed of
        {ok, _, _} -> error(isolated_leader_still_serving);
        _ -> ok
    end,
    %% Use the independently reachable majority, not the isolated process, to read the persisted prefix.
    ok = Await(
        fun() ->
            case peer:call(MajorityPeer, ra, consistent_query, [MServer, Query, 1500], 3000) of
                {ok, {_, {active, {Inst, 1, H}, 1}, 1, 1, 1}, _} -> true;
                _ -> false
            end
        end,
        80
    ),
    io:format("PARTITION two_way=true old_minority_no_consensus=true majority_prefix=true~n"),
    timer:sleep(10500),
    {ok, _, [{true}]} = epgsql:equery(
        Db, "SELECT lease_until<clock_timestamp() FROM msg_journal_projector_owner", []
    ),
    [
        begin
            true = peer:call(PIO, erlang, set_cookie, [node(), Cookie]),
            true = erlang:set_cookie(N, Cookie),
            true = net_kernel:connect_node(N)
        end
     || {N, PIO} <- PeerMap
    ],
    [local(V, {?V, publication, [K]}, Terminal, 150) || V <- Voters],
    Prev = peer:call(Winner, client66, auth, []),
    ok = peer:call(Winner, client66, pause_plan, [], 10000),
    ok = peer:call(Loser, client66, replan, [Prev, 2], 10000),
    ok = Await(fun() -> peer:call(Loser, client66, granted, [K], 3000) end, 110),
    NewI = peer:call(Loser, client66, instance, []),
    {ok, _, [{NewI, 2, <<"2">>}]} = epgsql:equery(
        Db, "SELECT instance_id,epoch,handoff_id FROM msg_journal_projector_owner", []
    ),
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
    {error, not_projection_owner} = peer:call(Winner, client66, project, [Partition], 10000),
    {ok, {_, {active, {NewI, 2, <<"2">>}, 1}, 1, 1, 2}, _} = ra:consistent_query(
        Server, Query, 3000
    ),
    ok = peer:call(Loser, client66, project, [Partition], 10000),
    {ok, {released, _, _, _} = Done2, _} = ra:consistent_query(
        Server, {?V, publication, [K]}, 3000
    ),
    [local(V, {?V, publication, [K]}, Done2, 150) || V <- Voters],
    {ok, {_, {active, {NewI, 2, <<"2">>}, 2}, 2, 2, 2}, _} = ra:consistent_query(
        Server, Query, 3000
    ),
    {ok, _, [{2, 2, 2}]} = epgsql:equery(
        Db,
        "SELECT count(*),(SELECT count(*) FROM msg_journal_projector_decision),(SELECT count(*) FROM msg_journal_projection_witness WHERE released) FROM c2c_device_receipt",
        []
    ),
    io:format(
        "FINISH partition_healed=true old_expired=true stale_refused=true unique_effects=2 J=2 R=2~n"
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
