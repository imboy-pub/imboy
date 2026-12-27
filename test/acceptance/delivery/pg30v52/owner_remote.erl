-module(owner_remote).
-export([init/1, run/0, run_expiry/0, start_slot/4, slot_request/1, pool_connection/0]).
-define(K, {<<"postgres-projector-v1">>, <<"c2c:1:2">>}).
-define(D, {<<"lab">>, <<"t">>, <<"line1">>}).
-define(R, msg_journal_projection_remote).

run() -> run(fun exercise/3).
run_expiry() -> run(fun expiry/3).

run(Exercise) ->
    {ok, _} = application:ensure_all_started(ssl),
    {Pub, Priv} = crypto:generate_key(eddsa, ed25519),
    Root = {?D, Pub},
    {ok, Peer, _} = peer:start_link(#{
        connection => standard_io,
        env => [{"POSTGRES_PASSWORD", false}],
        args => ["-no_dot_erlang", "+S", "2:2"]
    }),
    try
        Paths = [filename:absname(P) || P <- code:get_path()],
        true = peer:call(Peer, code, set_path, [Paths, cache]),
        io:format("owner_stage=setup~n"),
        setup(Peer, Root),
        io:format("owner_stage=slots~n"),
        Exercise(Peer, Root, Priv)
    after
        peer:stop(Peer)
    end.

setup(Peer, Root) ->
    ok = peer:call(Peer, application, load, [imboy_journal]),
    {ok, Client} = file:read_file("client.der"),
    Fingerprint = binary:encode_hex(crypto:hash(sha256, Client), lowercase),
    {ok, L} = gen_tcp:listen(0, [{ip, {127, 0, 0, 1}}]),
    {ok, Port} = inet:port(L),
    ok = gen_tcp:close(L),
    Base = #{port => Port, cacertfile => "ca.pem"},
    Ops = [
        <<"verify_c2c_mutation">>,
        <<"projection_progress">>,
        <<"projection_submit">>,
        <<"read_partition_page">>,
        <<"overview">>,
        <<"list_partitions">>
    ],
    Server = Base#{
        enabled => true,
        certfile => "server.pem",
        keyfile => "server.key",
        roles => #{Fingerprint => <<"fixture">>},
        role_ops => #{<<"fixture">> => Ops}
    },
    ok = peer:call(Peer, application, set_env, [imboy_journal, transport, Server]),
    case os:getenv("PG30_TEST_SIGNED_DEADLINE") of
        "1" ->
            ok = peer:call(Peer, application, set_env, [imboy_journal, projection_deadline, true]);
        false ->
            ok
    end,
    ok = peer:call(Peer, application, set_env, [imboy_journal, projection_authority, Root]),
    case os:getenv("PG30_TEST_SIGNED_DEADLINE") of
        "1" -> ok = application:set_env(imboy_journal, projection_deadline, true);
        false -> ok
    end,
    application:set_env(imboy_journal, projection_authority, Root),
    ok = peer:call(Peer, application, set_env, [imboy_journal, required_consumers, [element(1, ?K)]]),
    {ok, _} = peer:call(Peer, application, ensure_all_started, [imboy_journal], 20000),
    undefined = whereis(imboy_journal_cluster),
    application:set_env(imboy, journal_transport_remote, Base#{
        host => "127.0.0.1",
        server_name => "localhost",
        certfile => "client.pem",
        keyfile => "client.key"
    }),
    persistent_term:put({msg_journal_route, mode}, remote),
    {ok, _} = msg_journal_transport_client:start_link(),
    ready(Root, {none, 0, 0, 0}, 50).

context(Root, Priv) ->
    Writer = connect("imboy_journal_decision_coordinator"),
    Reader = connect("imboy_journal_decision_reader"),
    {ok, [], []} = epgsql:squery(Reader, "SET default_transaction_read_only=on"),
    #{
        server => remote,
        authority => Root,
        writer => Writer,
        reader => Reader,
        sign => fun(Data) -> crypto:sign(eddsa, none, Data, [Priv, ed25519]) end
    }.

%% Standalone red control. Do not mix this partition with the handoff rehearsal.
expiry(Peer, Root, Priv) ->
    {ok, Server} = peer:call(Peer, imboy_journal_cluster, server_id, []),
    {ok, #{effective_machine_version := 63}, _} =
        peer:call(Peer, ra, member_overview, [Server, 5000], 10000),
    {ok, Config} = application:get_env(imboy, journal_transport_remote),
    Blue = slot("BLUE", Config, Root, Priv, {none, 0, 0, 0}),
    try
        S = {Peer, Server},
        {I, _} = ask(Blue, identity),
        Actor = {I, 1, <<"expiry">>},
        Auth = grant(Actor, Root),
        {ok, {ok, _}, _} = command(
            S, {activate_partition_cutover, element(2, ?K), <<"t">>, 1, 1, 1, 0}
        ),
        _ = append_message(S, 1, 2, <<"expiry-1">>, 1),
        ok = ask(Blue, {expiry_install, Auth}),
        ok = ask(Blue, {commit_only, ?K, Auth}),
        delayed_checkpoint(context(Root, Priv), Actor)
    after
        peer:stop(Blue)
    end.

delayed_checkpoint(#{authority := Root, reader := Reader, sign := Sign} = Ctx, Actor) ->
    Before = {ok, {Root, {active, Actor, 0}, 0, 0, 1}, remote},
    Before = ?R:progress(?K),
    Ref = make_ref(),
    Delayed = fun(Bytes) ->
        Sig = Sign(Bytes),
        true = grant_live(Reader, Actor),
        Payload = binary_to_term(Bytes, [safe]),
        case os:getenv("PG30_TEST_SIGNED_DEADLINE") of
            "1" ->
                {imboy_projection_v2, ?D, ?K, Actor, {commit, Actor, _, 0, 1, _, 1}, Until} =
                    Payload,
                {ok, _, [{Until}]} = epgsql:equery(
                    Reader,
                    "SELECT public.fn_msg_journal_reader_deadline($1,$2)",
                    tuple_to_list(?K)
                ),
                true = crypto:verify(eddsa, none, Bytes, Sig, [element(2, Root), ed25519]);
            false ->
                ok
        end,
        self() ! {Ref, Payload, Sig},
        timer:sleep(4100),
        false = grant_live(Reader, Actor),
        Sig
    end,
    {error, decision_fence} = msg_journal_decision_relay:step(Ctx#{sign => Delayed}, ?K),
    Before = ?R:progress(?K),
    Cmd =
        receive
            {Ref, Payload, Signature} -> {Payload, Signature}
        after 0 -> error(no_command)
        end,
    false = grant_live(Reader, Actor),
    io:format("lease_stage=relay_refused_expired~n"),
    case {submit(Cmd), ?R:progress(?K)} of
        {{ok, {error, decision_rejected}, remote}, Before} ->
            false = grant_live(Reader, Actor),
            io:format("lease_stage=journal_refused_expired~n");
        {{ok, {ok, checkpointed, 1}, remote}, {ok, {Root, {active, Actor, 1}, 1, _, 1}, remote}} ->
            false = grant_live(Reader, Actor),
            io:format("lease_stage=expired_checkpoint_advanced~n")
    end.

grant_live(Reader, {I, E, H}) ->
    {ok, _, [{I, E, H, 1, Live}]} = epgsql:equery(
        Reader,
        "SELECT o.instance_id,o.epoch,o.handoff_id,p.last_partition_seq,"
        "public.fn_msg_journal_reader_live(o.consumer_id,o.partition_key) "
        "FROM public.msg_journal_projector_owner o JOIN public.msg_journal_projector_checkpoint p "
        "USING(consumer_id,partition_key) WHERE o.consumer_id=$1 AND o.partition_key=$2 AND o.phase='ACTIVE'",
        tuple_to_list(?K)
    ),
    Live.

exercise(Peer, Root, Priv) ->
    {ok, Server} = peer:call(Peer, imboy_journal_cluster, server_id, []),
    63 = peer:call(Peer, imboy_journal_decision_machine, version, []),
    {ok, #{effective_machine_version := 63}, _} = peer:call(
        Peer, ra, member_overview, [Server, 5000], 10000
    ),
    {ok, Config} = application:get_env(imboy, journal_transport_remote),
    Ctx = context(Root, Priv),
    Blue = slot("BLUE", Config, Root, Priv, {none, 0, 0, 0}),
    {Node, Old} =
        try
            Green = slot("GREEN", Config, Root, Priv, {none, 0, 0, 0}),
            try
                Plan = rotate({Peer, Server}, Ctx, Priv, Blue, Green),
                {peer:call(Blue, erlang, node, []), Plan}
            after
                peer:stop(Green)
            end
        after
            peer:stop(Blue)
        end,
    {ok, {Root, Frozen, 5, 0, 5}, remote} = restart_blue(Node, Old, Config, Root, Priv, Ctx),
    Managed = slot("BLUE", Config, Root, Priv, {Frozen, 5, 0, 5}),
    try
        {I, _} = ask(Managed, identity),
        Auth = grant({I, 7, <<"managed-seven">>}, Root),
        {error, plan_rejected} = peer:call(Managed, pg30_slot_authority, sync, []),
        save_private("managed.config.plan", {atom_to_list(Node), ?K, none, Auth}),
        ok = peer:call(Managed, pg30_slot_authority, sync, [], 65000),
        ok = ask(Managed, run),
        ok = msg_journal_decision_relay:transition(Ctx, ?K, freeze, Auth, 0)
    after
        peer:stop(Managed)
    end.

save_private(File, Term) ->
    ok = file:write_file(File, io_lib:format("~tp.~n", [Term]), [exclusive]).

configure_controller({{frozen, _, _}, _, _, _}, Root, Priv) ->
    save_private("managed.config", #{
        node => atom_to_list(node()),
        root => Root,
        key => Priv,
        port => list_to_integer(os:getenv("FIXTURE_PORT")),
        writer => os:getenv("FIXTURE_WRITER"),
        reader => os:getenv("FIXTURE_READER")
    }),
    ok = application:set_env(imboy, projection_fixture_file, filename:absname("managed.config")),
    ok = application:set_env(imboy, supervised_projection_controller, pg30_slot_authority),
    application:set_env(imboy, projection_controller, pg30_slot_authority);
configure_controller(_, _, _) ->
    application:set_env(imboy, projection_controller, owner_fixture).

restart_blue(Node, Old, Config, Root, Priv, Ctx) ->
    Previous = actor(Old),
    Expected = {{active, Previous, 5}, 5, 0, 5},
    New = slot("BLUE", Config, Root, Priv, Expected),
    try
        'pg30_owner_BLUE@127.0.0.1' = Node = peer:call(New, erlang, node, []),
        {I, _} = ask(New, identity),
        true = I =/= element(1, Previous),
        {error, projector_identity_mismatch} = ask(New, {install, none, Old}),
        {error, stale_renewal} = ask(New, {renew, Old, 120000}),
        {error, not_projection_owner} = ask(New, run),
        {ok, {Root, {active, Previous, 5}, 5, 0, 5}, remote} = ?R:progress(?K),
        Next = {I, 6, <<"restart-six">>},
        Auth = grant(Next, Root),
        ok = ask(New, {install, Old, Auth}),
        ok = ask(New, run),
        denied = ask(New, {deny, Old, 5, <<"stale">>}),
        io:format("owner_stage=freeze~n"),
        ok = msg_journal_decision_relay:transition(Ctx, ?K, freeze, Auth, 0),
        {ok, {Root, {frozen, Next, 5}, 5, 0, 5}, remote} = ?R:progress(?K)
    after
        peer:stop(New)
    end.

slot(Label, Config, Root, Priv, Expected) ->
    {ok, P, _} = peer:start_link(#{
        connection => standard_io,
        args => [
            "-no_dot_erlang",
            "+S",
            "2:2",
            "-name",
            "pg30_owner_" ++ Label ++ "@127.0.0.1",
            "-start_epmd",
            "false",
            "-dist_listen",
            "false"
        ]
    }),
    true = peer:call(P, code, set_path, [[filename:absname(X) || X <- code:get_path()], cache]),
    Lib = os:getenv("FIXTURE_" ++ Label),
    case Lib of
        false ->
            ok;
        _ ->
            [Dir] = filelib:wildcard(Lib ++ "/imboy-*/ebin"),
            true = peer:call(P, code, replace_path, [imboy, Dir]),
            lists:foreach(
                fun(Mod) ->
                    {module, Mod} = peer:call(P, code, ensure_loaded, [Mod]),
                    Dir = filename:dirname(peer:call(P, code, which, [Mod]))
                end,
                [msg_journal_projector, msg_journal_transport_client, message_ds]
            )
    end,
    ok = peer:call(P, ?MODULE, start_slot, [Config, Root, Priv, Expected], 20000),
    P.

start_slot(Config, Root, Priv, Expected) ->
    ok = application:load(imboy_journal),
    {ok, _} = application:ensure_all_started(ssl),
    case os:getenv("PG30_TEST_SIGNED_DEADLINE") of
        "1" -> ok = application:set_env(imboy_journal, projection_deadline, true);
        false -> ok
    end,
    application:set_env(imboy_journal, projection_authority, Root),
    application:set_env(imboy_journal, required_consumers, [element(1, ?K)]),
    application:set_env(imboy, journal_transport_remote, Config),
    application:set_env(imboy, projector_callback, msg_journal_c2c_projector_callback),
    application:set_env(imboy, projector_poll_interval_ms, 30000),
    application:set_env(imboy, projection_grant_provider, msg_journal_grant_coordinator),
    persistent_term:put({msg_journal_route, mode}, remote),
    Parent = self(),
    spawn(fun() ->
        true = register(owner_fixture, self()),
        {ok, _} = msg_journal_transport_client:start_link(),
        ready(Root, Expected, 50),
        undefined = whereis(imboy_journal_cluster),
        ok = configure_controller(Expected, Root, Priv),
        ok = application:set_env(imboy, sql_driver, pgsql),
        {ok, _} = application:ensure_all_started(pooler),
        {ok, _} = pooler:new_pool(#{
            name => pgsql,
            init_count => 1,
            max_count => 1,
            start_mfa => {?MODULE, pool_connection, []}
        }),
        ok = elib_tsid:init(#{dc_id => 0, node_id => 1}),
        spawn_link(fun() ->
            {ok, _} = supervisor:start_link(?MODULE, []),
            Parent ! ready,
            receive
                stop -> ok
            end
        end),
        loop(connect("imboy"), Root, Priv)
    end),
    receive
        ready -> ok
    after 15000 -> error(slot_timeout)
    end.

slot_request(Req) -> gen_server:call(owner_fixture, Req, 15000).
ask(P, Req) -> peer:call(P, ?MODULE, slot_request, [Req], 20000).

init([]) ->
    Ids =
        [msg_journal_projector] ++
            [M || {ok, M} <- [application:get_env(imboy, supervised_projection_controller)]] ++
            [msg_journal_grant_coordinator, msg_journal_owned_lane],
    Specs = [
        Spec
     || #{id := Id} = Spec <- imboy_sup:journal_projector_specs(), lists:member(Id, Ids)
    ],
    Ids = [Id || #{id := Id} <- Specs],
    {ok, {#{strategy => one_for_one}, Specs}}.

loop(Conn, Root, Priv) ->
    receive
        {'$gen_call', {Caller, _} = From, {projection_context, Root, Pid, I}} ->
            Caller = whereis(msg_journal_grant_coordinator),
            Pid = whereis(msg_journal_projector),
            #{instance := I} = msg_journal_projector:status(),
            gen_server:reply(From, {ok, context(Root, Priv)}),
            loop(Conn, Root, Priv);
        {'$gen_call', From, Req} ->
            #{instance := I, managed := true, callback_is_owned := true} = msg_journal_projector:status(),
            Reply = slot_op(Req, I, Conn),
            gen_server:reply(From, Reply),
            loop(Conn, Root, Priv)
    end.

slot_op(identity, I, Conn) ->
    true = is_pid(Conn),
    {I, elib_pg:with_conn(fun backend/1)};
slot_op({expiry_install, Auth}, _, _) ->
    msg_journal_grant_coordinator:install(?K, none, Auth, 4000);
slot_op({install, Prev, Auth}, _, _) ->
    msg_journal_grant_coordinator:install(?K, Prev, Auth, 60000);
slot_op({renew, Auth, TTL}, _, _) ->
    msg_journal_grant_coordinator:renew(?K, Auth, TTL);
slot_op({install_read, K, Auth}, _, _) ->
    msg_journal_grant_coordinator:install(K, none, Auth, 60000);
slot_op({commit_only, K, #{instance := I} = Auth}, I, _) ->
    msg_journal_projector:project_owned_once(remote, K, Auth);
slot_op({takeover, K, Prev, Next}, _, _) ->
    msg_journal_grant_coordinator:install(K, Prev, Next, 60000);
slot_op({run_read, K}, _, _) ->
    msg_journal_projector:run_partition_once(element(2, K));
slot_op(run, _, _) ->
    msg_journal_projector:run_partition_once(element(2, ?K));
slot_op({deny, Auth, N, Id}, _, Conn) ->
    {error, {error, error, <<"55000">>, _, _, _}} = admit(Conn, Auth, N, Id),
    denied.

pool_connection() -> {ok, connect("imboy")}.

compete(Root, Blue, Green, BI, GI) ->
    K = {element(1, ?K), <<"c2c:3:4">>},
    Plans = [
        {Blue, grant({BI, 1, <<"race-b">>}, Root)}, {Green, grant({GI, 1, <<"race-g">>}, Root)}
    ],
    Parent = self(),
    Ref = make_ref(),
    Workers = [
        spawn_link(fun() ->
            receive
                Ref -> Parent ! {Ref, Auth, ask(Peer, {install_read, K, Auth})}
            end
        end)
     || {Peer, Auth} <- Plans
    ],
    [Pid ! Ref || Pid <- Workers],
    Results = [
        receive
            {Ref, Auth, Result} -> {Result, Auth}
        after 22000 -> error(race_timeout)
        end
     || _ <- Workers
    ],
    [{ok, Winner}, {{error, installation_requires_reconciliation}, Loser}] = lists:sort(Results),
    Owner = actor(Winner),
    {ok, {Root, {active, Owner, 0}, 0, 0, 0}, remote} = ?R:progress(K),
    {error, {error, error, <<"55000">>, _, _, _}} =
        admit(connect("imboy"), K, Loser, 0, <<"race">>),
    {ok, {Root, {active, Owner, 0}, 0, 0, 0}, remote} = ?R:progress(K),
    Winner.

rotate(S, #{authority := Root} = Ctx, Priv, Blue, Green) ->
    {BI, BP} = ask(Blue, identity),
    {GI, GP} = ask(Green, identity),
    true = BI =/= GI,
    Race = compete(Root, Blue, Green, BI, GI),
    A = {BI, 1, <<"one">>},
    B = {GI, 2, <<"two">>},
    C = {BI, 3, <<"three">>},
    true = BP =/= GP,
    AuthA = grant(A, Root),
    AuthB = grant(B, Root),
    AuthC = grant(C, Root),
    AuthD = grant({GI, 4, <<"four">>}, Root),
    Last = {BI, 5, <<"five">>},
    AuthE = grant(Last, Root),
    {ok, {ok, _}, _} = command(
        S, {activate_partition_cutover, element(2, ?K), <<"t">>, 1, 1, 1, 0}
    ),
    roundtrip(S, Ctx, Priv, AuthA, AuthB, none, Blue, Green),
    check_renewal(Blue, Green, Root, AuthA),
    denied = ask(Blue, {deny, Race, 1, <<"foreign">>}),
    RaceSlot =
        case maps:get(instance, Race) of
            BI -> Blue;
            GI -> Green
        end,
    Concurrent = fun() -> independent_partition(S, Root, RaceSlot, Race) end,
    roundtrip(S, Ctx#{parallel => Concurrent}, Priv, AuthB, AuthA, AuthA, Green, Blue),
    roundtrip(S, Ctx, Priv, AuthC, AuthB, AuthB, Blue, Green),
    {error, stale_renewal} = ask(Blue, {renew, AuthA, 180000}),
    %% Same blue identity, stale generation, otherwise legal next sequence.
    denied = ask(Blue, {deny, AuthA, 3, <<"4">>}),
    %% Bound this fixture to one full round per default transport rate window.
    timer:sleep(1100),
    roundtrip(S, Ctx, Priv, AuthD, AuthC, AuthC, Green, Blue),
    roundtrip(S, Ctx, Priv, AuthE, AuthD, AuthD, Blue, Green),
    {ok, _, [
        {1, BP, BI, 1},
        {2, GP, GI, 2},
        {3, BP, BI, 3},
        {4, GP, GI, 4},
        {5, BP, BI, 5}
    ]} =
        epgsql:equery(connect("pg30_bootstrap"), "SELECT * FROM fixture_audit ORDER BY seq", []),
    {ok, _, [{5}]} = epgsql:equery(
        connect("pg30_bootstrap"),
        "SELECT count(*) FROM public.msg_store_staging s JOIN public.msg_journal_projector_decision d "
        "ON s.conv_seq=d.through_seq AND s.xmin::text=d.commit_xid::text "
        "WHERE s.msg_id='owner-'||s.conv_seq AND s.from_id=1 AND s.to_id=2",
        []
    ),
    read_outbox(S, Root, Blue, Green, BI),
    AuthE.

check_renewal(Blue, Green, Root, Auth) ->
    Id = actor(Auth),
    Db = connect("pg30_bootstrap"),
    SQL =
        "SELECT instance_id,epoch,handoff_id,extract(epoch from lease_until)::float8,p.last_partition_seq "
        "FROM public.msg_journal_projector_owner o JOIN public.msg_journal_projector_checkpoint p "
        "USING(consumer_id,partition_key) WHERE o.partition_key='c2c:1:2'",
    Read = fun() ->
        {ok, _, [{I, E, H, Deadline, 1}]} = epgsql:equery(Db, SQL, []),
        Id = {I, E, H},
        Deadline
    end,
    Before = Read(),
    {error, stale_renewal} = ask(Green, {renew, Auth, 120000}),
    {error, stale_renewal} = ask(Blue, {renew, Auth#{handoff => <<"wrong">>}, 120000}),
    Before = Read(),
    ok = ask(Blue, {renew, Auth, 120000}),
    true = Read() > Before,
    {ok, {Root, {active, Id, 1}, 1, 0, 1}, remote} = ?R:progress(?K),
    epgsql:close(Db).

ready(_, _, 0) ->
    error(remote_unavailable);
ready(Root, {Owner, J, R, Head} = Expected, N) ->
    case ?R:progress(?K) of
        {ok, {Root, Owner, J, R, Head}, remote} ->
            ok;
        _ ->
            timer:sleep(100),
            ready(Root, Expected, N - 1)
    end.

connect(Role) ->
    {ok, Conn} = epgsql:connect(
        "127.0.0.1",
        case Role of
            "imboy" -> "imboy";
            _ -> "pg30_bootstrap"
        end,
        os:getenv("POSTGRES_PASSWORD"),
        #{
            port => list_to_integer(os:getenv("FIXTURE_PORT")),
            database => "imboy_pg30_isolated",
            codecs => [{epgsql_codec_rfc3339_bin, []}],
            timeout => 5000
        }
    ),
    {ok, [], []} = epgsql:squery(Conn, "SET ROLE " ++ Role),
    Conn.

backend(Conn) ->
    {ok, _, [{Pid}]} = epgsql:equery(Conn, "SELECT pg_backend_pid()", []),
    Pid.

grant({I, E, H}, Root) ->
    #{
        authority => Root,
        instance => I,
        epoch => E,
        handoff => H,
        capability => binary:encode_hex(crypto:strong_rand_bytes(32))
    }.

actor(#{instance := I, epoch := E, handoff := H}) -> {I, E, H}.

admit(Conn, Auth, N, Id) -> admit(Conn, ?K, Auth, N, Id).

admit(Conn, {Consumer, Part}, Auth, N, Id) ->
    {I, E, H} = actor(Auth),
    epgsql:equery(
        Conn,
        "SELECT public.fn_msg_journal_owner_admit($8,$9,$1,$2,$3,$4,$5,$6,$7,'lab','t','line1')",
        [I, E, H, N, N + 1, maps:get(capability, Auth), Id, Consumer, Part]
    ).

append_message(S, From, To, Msg, Next) ->
    Ts = elib_dt:now(),
    {ok, #{event_id := Id} = Encoded} = msg_journal_c2c_event:encode(#{
        from_id => From,
        to_id => To,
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
    {ok, {ok, committed, Id, _, Next}, _} = command(
        S, {append_if_owner_and_lease, 1, proof(S, From, To), E}
    ),
    Id.

independent_partition(S, Root, Peer, Auth) ->
    K = {element(1, ?K), <<"c2c:3:4">>},
    Actor = actor(Auth),
    {ok, {ok, _}, _} = command(S, {activate_partition_cutover, element(2, K), <<"t">>, 1, 1, 1, 0}),
    _ = append_message(S, 3, 4, <<"parallel-1">>, 1),
    ok = ask(Peer, {run_read, K}),
    {ok, {Root, {active, Actor, 1}, 1, 0, 1}, remote} = ?R:progress(K),
    {ok, _, [{1}]} = epgsql:equery(
        connect("pg30_bootstrap"),
        "SELECT count(*) FROM public.msg_store_staging s JOIN public.msg_journal_projector_decision d "
        "ON s.xmin::text=d.commit_xid::text WHERE s.msg_id='parallel-1' AND d.partition_key='c2c:3:4' "
        "AND d.instance_id=$1 AND d.through_seq=1",
        [element(1, Actor)]
    ),
    ok.

held_admission(#{writer := W, parallel := Concurrent}, Prev, Id) ->
    Old = connect("imboy"),
    {I, E, H} = actor(Prev),
    {ok, [], []} = epgsql:squery(Old, "BEGIN"),
    try
        {ok, _, [{1}]} = admit(Old, Prev, 1, Id),
        ok = Concurrent(),
        {ok, [], []} = epgsql:squery(W, "SET lock_timeout='150ms'"),
        {error, {error, error, <<"55P03">>, _, _, _}} = epgsql:equery(
            W,
            "SELECT public.fn_msg_journal_owner_transition('postgres-projector-v1','c2c:1:2','freeze',$1,$2,$3,0,$4)",
            [I, E, H, maps:get(capability, Prev)]
        )
    after
        {ok, [], []} = epgsql:squery(Old, "ROLLBACK"),
        epgsql:close(Old),
        {ok, [], []} = epgsql:squery(W, "RESET lock_timeout")
    end.

roundtrip(S, #{authority := Root} = Ctx, Priv, Auth, Denied, Prev, Conn, OtherConn) ->
    Owner = actor(Auth),
    Other = actor(Denied),
    N = maps:get(epoch, Auth) - 1,
    Next = N + 1,
    io:format("owner_stage=generation_~B~n", [Next]),
    Msg = <<"owner-", (integer_to_binary(Next))/binary>>,
    Id = append_message(S, 1, 2, Msg, Next),
    {error, projector_identity_mismatch} = ask(OtherConn, {install, Prev, Auth}),
    Delayed = signed(Priv, Other, {commit, Other, Id, N, Next, Id, Next}),
    {ok, {error, owner_required}, _} =
        command(S, {checkpoint, element(1, ?K), element(2, ?K), Next}),
    case N of
        1 ->
            {ok, PageBefore, _} = peer:call(
                OtherConn, ?R, page, [remote, element(2, ?K), Next, 5000], 10000
            ),
            [#{event_id := Id, partition_seq := Next}] =
                case PageBefore of
                    {ok, Es} -> Es;
                    Es -> Es
                end,
            held_admission(Ctx, Prev, Id),
            ok = msg_journal_decision_relay:transition(Ctx, ?K, freeze, Prev, 0),
            {ok, {Root, {frozen, Other, N}, N, 0, Next}, remote} = ?R:progress(?K),
            {ok, {error, decision_rejected}, remote} = submit(Delayed),
            denied = ask(OtherConn, {deny, Prev, N, Id}),
            {ok, {Root, {frozen, Other, N}, N, 0, Next}, remote} = ?R:progress(?K),
            ok = msg_journal_decision_relay:transition(Ctx, ?K, freeze, Prev, 0),
            ok = msg_journal_decision_relay:transition(Ctx, ?K, reserve, Auth, 0),
            ok = msg_journal_decision_relay:transition(Ctx, ?K, reserve, Auth, 0),
            {ok, {Root, {installed, Owner, N}, N, 0, Next}, remote} = ?R:progress(?K),
            denied = ask(Conn, {deny, Auth, N, Id}),
            denied = ask(OtherConn, {deny, Prev, N, Id}),
            {ok, {error, decision_rejected}, remote} = submit(Delayed),
            {ok, {Root, {installed, Owner, N}, N, 0, Next}, remote} = ?R:progress(?K);
        _ ->
            ok
    end,
    ok = ask(Conn, {install, Prev, Auth}),
    {ok, {Root, {active, Owner, N}, N, 0, Next}, remote} = ?R:progress(?K),
    {ok, Page, _} = ?R:page(remote, <<"c2c:1:2">>, Next, 5000),
    [#{event_id := Id, partition_seq := Next, partition_key := <<"c2c:1:2">>}] =
        case Page of
            {ok, Events} -> Events;
            Events -> Events
        end,
    {error, not_projection_owner} = ask(OtherConn, run),
    {ok, {error, decision_rejected}, remote} = submit(Delayed),
    {ok, {Root, {active, Owner, N}, N, 0, Next}, remote} = ?R:progress(?K),
    denied = ask(OtherConn, {deny, Denied, N, Id}),
    denied = ask(OtherConn, {deny, Auth#{instance => element(1, Other)}, N, Id}),
    ok = ask(Conn, run),
    {error, _} = msg_journal_decision_relay:step_owned(Ctx, ?K, Denied),
    ok = ask(Conn, run),
    true = msg_journal_decision_relay:caught_up(Ctx, ?K, Auth),
    false = msg_journal_decision_relay:caught_up(Ctx, ?K, Denied),
    {ok, {Root, {active, Owner, Next}, Next, 0, Next}, remote} = ?R:progress(?K).

signed(Priv, Actor, Op) ->
    Payload = {imboy_projection_v1, ?D, ?K, Actor, Op},
    Sig = crypto:sign(eddsa, none, term_to_binary(Payload, [deterministic]), [Priv, ed25519]),
    {Payload, Sig}.

submit({Payload, Sig}) -> ?R:submit(Payload, Sig).

command({Peer, Server}, Cmd) ->
    peer:call(Peer, ra, process_command, [Server, Cmd, 5000], 10000).

proof(S, A, B) ->
    I = #{
        tenant => <<"t">>,
        actor => A,
        subject => B,
        device => <<"fixture">>,
        session => <<"session">>
    },
    {ok, {ok, V}, _} = command(S, {ensure_lease_versions, c2c_send, I}),
    Now = erlang:system_time(millisecond),
    I#{aud => c2c_send, versions => V, issued_at_ms => Now, expires_at_ms => Now + 60000}.

read_outbox(S, Root, Blue, Green, BI) ->
    io:format("owner_stage=outbox~n"),
    Conn = connect("pg30_bootstrap"),
    {ok, 1} = epgsql:equery(
        Conn,
        "INSERT INTO public.enterprise_message_origin "
        "(id,conversation_kind,organization_id,application_id,sender_kind,msg_row_id,msg_id,origin_kind) "
        "SELECT 90005,'direct',90003,90004,'application',id,msg_id,'enterprise_application' FROM public.msg_store_staging WHERE msg_id='owner-1'",
        []
    ),
    Proof = proof(S, 2, 1),
    Req = #{kind => read, target => [<<"owner-1">>], request_id => <<"read-1">>, content => <<>>},
    {ok, #{partition_key := P} = Event} = imboy_journal_c2c_mutation:event(1, Req, Proof),
    {ok, {ok, committed, _, P, 1}, _} = command(S, {append_c2c_mutation, 1, Req, Proof, Event}),
    K = {element(1, ?K), P},
    Auth = grant({BI, 1, <<"read">>}, Root),
    ok = ask(Blue, {install_read, K, Auth}),
    {error, not_projection_owner} = ask(Green, {run_read, K}),
    {error, owned_projection_unconfirmed} = ask(Blue, {run_read, K}),
    {ok, {Root, {active, {BI, 1, <<"read">>}, 0}, 0, 0, 1}, remote} = ?R:progress(K),
    outbox_counts(Conn, 1, 0),
    %% Stop at the real PG commit boundary, without killing either node.
    ok = ask(Blue, {commit_only, K, Auth}),
    outbox_counts(Conn, 2, 1),
    {ok, {Root, {active, {BI, 1, <<"read">>}, 0}, 0, 0, 1}, remote} = ?R:progress(K),
    {GI, _} = ask(Green, identity),
    Successor = {GI, 2, <<"read-recover">>},
    Next = grant(Successor, Root),
    ok = ask(Green, {takeover, K, Auth, Next}),
    ok = ask(Green, {takeover, K, Auth, Next}),
    {error, not_projection_owner} = ask(Blue, {run_read, K}),
    ok = ask(Green, {run_read, K}),
    ok = ask(Green, {run_read, K}),
    outbox_counts(Conn, 2, 1),
    {ok, {Root, {active, Successor, 1}, 1, 0, 1}, remote} = ?R:progress(K),
    {ok, _, [{1}]} = epgsql:equery(
        Conn,
        "SELECT count(*) FROM public.msg_read r "
        "JOIN public.bot_delivery b ON b.xmin=r.xmin JOIN public.msg_journal_projector_decision d "
        "ON d.commit_xid::text=r.xmin::text WHERE r.msg_id='owner-1' AND b.status='pending' "
        "AND b.event_type='message.enterprise.read' AND b.ewh_owner_application_id=90004 "
        "AND d.partition_key='c2cmut:2:1' AND d.instance_id=$1",
        [BI]
    ).

outbox_counts(Conn, Attempts, N) ->
    {ok, _, [{Attempts, true, N, N, N, N}]} = epgsql:equery(
        Conn,
        "SELECT last_value,is_called,(SELECT count(*) FROM public.msg_read WHERE msg_id='owner-1'),"
        "(SELECT count(*) FROM public.bot_delivery WHERE event_type='message.enterprise.read'),"
        "(SELECT count(*) FROM public.msg_journal_projector_decision WHERE partition_key='c2cmut:2:1'),"
        "(SELECT last_partition_seq FROM public.msg_journal_projector_checkpoint WHERE partition_key='c2cmut:2:1') "
        "FROM public.fixture_outbox_attempt",
        []
    ).
