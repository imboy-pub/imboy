-module(joint).
-export([pin/1, supply/4, sign_member/1, validate_vector/3]).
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
    {ok, _, []} = epgsql:squery(
        Db,
        "CREATE FUNCTION public.fixture_block_reserve() RETURNS trigger LANGUAGE plpgsql SECURITY DEFINER SET search_path=pg_catalog AS $$ BEGIN IF OLD.phase='FROZEN' AND NEW.phase='HANDOFF' THEN PERFORM pg_advisory_xact_lock(530413919); END IF; RETURN NEW; END $$"
    ),
    {ok, _, []} = epgsql:squery(
        Db,
        "CREATE TRIGGER fixture_block_reserve BEFORE UPDATE ON public.msg_journal_projector_owner FOR EACH ROW EXECUTE FUNCTION public.fixture_block_reserve()"
    ),
    _ = lists:foldl(
        fun(E, {Old, Next}) ->
            Prev = peer:call(Old, client66, auth, []),
            OldI = peer:call(Old, client66, instance, []),
            NextI = peer:call(Next, client66, instance, []),
            true = OldI =/= NextI,
            PrevSeq = E - 1,
            MsgId = iolist_to_binary(io_lib:format("s~2..0B", [E])),
            T = <<"c2c:11:1:d:3:", MsgId/binary>>,
            {ok, AckE = #{partition_key := Partition}} = imboy_journal_c2c_receipt:event(T, Proof),
            M1 = Message#{
                event_id => T,
                idempotency_key => T,
                payload => iolist_to_binary(
                    json:encode(#{
                        <<"msg_id">> => MsgId,
                        <<"from_id">> => 11,
                        <<"to_id">> => 12,
                        <<"sender_did">> => <<"d">>
                    })
                )
            },
            {ok, {ok, committed, T, P, E}, _} = Run(
                {append_if_owner_and_lease, 1,
                    SignProof(c2c_send, Proof#{actor := 11, device := <<"d">>, subject => 12}), M1}
            ),
            {ok, {ok, committed, _, Partition, E}, _} = Run(
                {append_c2c_device_ack, T, SignProof(session, Proof), AckE}
            ),
            OldH0 = maps:get(handoff, Prev),
            Actor = {OldI, PrevSeq, OldH0},
            {ok, _, [{Until}]} = epgsql:equery(
                Db,
                "SELECT floor(extract(epoch from lease_until)*1000)::bigint FROM msg_journal_projector_owner",
                []
            ),
            %% Negative vector signed by this disposable fixture root only. It is never
            %% submitted while the owner is live; the pure production validator checks
            %% the exact event/sequence and signature against the current Ra state.
            Payload =
                {imboy_publish_v1, D, K, Actor,
                    {commit, Actor, <<"delayed-negative-vector">>, PrevSeq, E,
                        maps:get(event_id, AckE), E},
                    Until},
            {ok, Seed} = file:read_file(os:getenv("SOCK") ++ "/root.seed"),
            Signature = crypto:sign(eddsa, none, term_to_binary(Payload, [deterministic]), [
                Seed, ed25519
            ]),
            {ok, ok, _} = ra:consistent_query(
                Server, {joint, validate_vector, [Payload, Signature]}, 3000
            ),
            ok = peer:call(Old, client66, pause_plan, [], 10000),
            {ok, _, [_]} = epgsql:equery(Db, "SELECT pg_advisory_lock(530413919)", []),
            ok = peer:call(Next, client66, replan, [Prev, E], 10000),
            Locked = fun() ->
                {ok, _, [{B0}]} = epgsql:equery(
                    Db,
                    "SELECT EXISTS(SELECT FROM pg_stat_activity WHERE usename='lab_w' AND pg_backend_pid()=ANY(pg_blocking_pids(pid)))",
                    []
                ),
                B0
            end,
            ok = Await(Locked, 50),
            OldH = maps:get(handoff, Prev),
            {ok, _, [{<<"FROZEN">>, OldI, PrevSeq, OldH}]} = epgsql:equery(
                Db, "SELECT phase,instance_id,epoch,handoff_id FROM msg_journal_projector_owner", []
            ),
            {ok, {_, {frozen, {OldI, PrevSeq, OldH}, PrevSeq}, PrevSeq, PrevSeq, E}, _} = ra:consistent_query(
                Server, Query, 3000
            ),
            {error, owned_projection_unconfirmed} = peer:call(
                Old, client66, project, [Partition], 10000
            ),
            {error, owned_projection_unconfirmed} = peer:call(
                Next, client66, project, [Partition], 10000
            ),
            {ok, {error, invalid_publication}, _} = Run({projection_publish, Payload, Signature}),
            {ok, _, [{PrevSeq, PrevSeq}]} = epgsql:equery(
                Db,
                "SELECT count(*),(SELECT count(*) FROM msg_journal_projector_decision) FROM c2c_device_receipt",
                []
            ),
            {ok, {_, {frozen, {OldI, PrevSeq, OldH}, PrevSeq}, PrevSeq, PrevSeq, E}, _} = ra:consistent_query(
                Server, Query, 3000
            ),
            io:format(
                "FROZEN previous_epoch=~B reserve_blocked=true pending=true both_rejected=true J=~B R=~B~n",
                [PrevSeq, PrevSeq, PrevSeq]
            ),
            {ok, _, [{true}]} = epgsql:equery(Db, "SELECT pg_advisory_unlock(530413919)", []),
            ok = Await(fun() -> peer:call(Next, client66, granted, [K], 3000) end, 110),
            ok = peer:call(Old, client66, restart_plan, [], 10000),
            Handoff = integer_to_binary(E),
            {ok, _, [{NextI, E, Handoff}]} = epgsql:equery(
                Db, "SELECT instance_id,epoch,handoff_id FROM msg_journal_projector_owner", []
            ),
            {ok, {_, {active, {NextI, E, Handoff}, PrevSeq}, PrevSeq, PrevSeq, E}, _} = ra:consistent_query(
                Server, Query, 3000
            ),
            OldI = peer:call(Old, client66, instance, []),
            NextI = peer:call(Next, client66, instance, []),
            false = peer:call(Old, client66, granted, [K], 3000),
            {ok, {error, invalid_publication}, _} = Run({projection_publish, Payload, Signature}),
            {ok, {_, {active, {NextI, E, Handoff}, PrevSeq}, PrevSeq, PrevSeq, E}, _} = ra:consistent_query(
                Server, Query, 3000
            ),
            io:format(
                "DELAYED old_vector_valid_before_freeze=true frozen_rejected=true active_successor_rejected=true J=~B R=~B head=~B~n",
                [PrevSeq, PrevSeq, E]
            ),
            {error, not_projection_owner} = peer:call(Old, client66, project, [Partition], 10000),
            {ok, _, [{PrevSeq}]} = epgsql:equery(
                Db, "SELECT count(*) FROM msg_journal_projector_decision", []
            ),
            ok = peer:call(Next, client66, project, [Partition], 10000),
            End = Wait(90),
            {ok, {_, {active, {NextI, E, Handoff}, E}, E, E, E}, _} = ra:consistent_query(
                Server, Query, 3000
            ),
            [local(V, {?V, publication, [K]}, End, 150) || V <- Voters],
            {error, not_projection_owner} = peer:call(Old, client66, project, [Partition], 10000),
            {ok, _, [{E, E, E}]} = epgsql:equery(
                Db,
                "SELECT count(*),(SELECT count(*) FROM msg_journal_projector_decision),(SELECT count(*) FROM msg_journal_projection_witness WHERE released) FROM c2c_device_receipt",
                []
            ),
            {ok, _, [{1}]} = epgsql:equery(
                Db,
                "SELECT count(*)::int FROM public.c2c_device_receipt a JOIN public.msg_journal_projector_decision d ON a.xmin::text=d.commit_xid::text WHERE a.user_id=12 AND a.target_event_id=$1 AND d.epoch=$2 AND d.instance_id=$3",
                [T, E, NextI]
            ),
            io:format("ROUND generation=~B two_live=true exclusive=true effects=~B J=~B R=~B~n", [
                E, E, E, E
            ]),
            {Next, Old}
        end,
        {Winner, Loser},
        [2]
    ),
    io:format("FINISH rotations=1 two_live_instances=true single_effect_each=true J=2 R=2~n"),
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
validate_vector(Payload, Signature, State) ->
    imboy_journal_projection_decision:validate_publication(
        #{machine_version => 66, index => 100000}, Payload, {Signature, State}
    ).

-include("../../joint_common.hrl").
