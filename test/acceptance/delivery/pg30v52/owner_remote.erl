-module(owner_remote).
-export([run/0, start_slot/3, slot_request/1]).
-define(K, {<<"postgres-projector-v1">>, <<"c2c:1:2">>}).
-define(D, {<<"lab">>, <<"t">>, <<"line1">>}).
-define(R, msg_journal_projection_remote).

run() ->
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
        exercise(Peer, Root, Priv)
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
    ok = peer:call(Peer, application, set_env, [imboy_journal, projection_authority, Root]),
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
    ready(Root, 50).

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

exercise(Peer, Root, Priv) ->
    {ok, Server} = peer:call(Peer, imboy_journal_cluster, server_id, []),
    {ok, Config} = application:get_env(imboy, journal_transport_remote),
    Blue = slot(Config, Root, Priv),
    try
        Green = slot(Config, Root, Priv),
        try
            rotate({Peer, Server}, context(Root, Priv), Priv, Blue, Green)
        after
            peer:stop(Green)
        end
    after
        peer:stop(Blue)
    end.

slot(Config, Root, Priv) ->
    {ok, P, _} = peer:start_link(#{
        connection => standard_io, args => ["-no_dot_erlang", "+S", "2:2"]
    }),
    true = peer:call(P, code, set_path, [[filename:absname(X) || X <- code:get_path()], cache]),
    ok = peer:call(P, ?MODULE, start_slot, [Config, Root, Priv], 20000),
    P.

start_slot(Config, Root, Priv) ->
    {ok, _} = application:ensure_all_started(ssl),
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
        ready(Root, 50),
        undefined = whereis(imboy_journal_cluster),
        {ok, _} = msg_journal_grant_coordinator:start_link(context(Root, Priv)),
        {ok, _} = msg_journal_projector:start_link(),
        {ok, _} = msg_journal_owned_lane:start_link(),
        Conn = connect("v5_app_runtime"),
        Parent ! ready,
        loop(Conn)
    end),
    receive
        ready -> ok
    after 15000 -> error(slot_timeout)
    end.

slot_request(Req) -> gen_server:call(owner_fixture, Req, 15000).
ask(P, Req) -> peer:call(P, ?MODULE, slot_request, [Req], 20000).

loop(Conn) ->
    receive
        {'$gen_call', From, Req} ->
            #{instance := I, managed := true, callback_is_owned := true} = msg_journal_projector:status(),
            Reply = slot_op(Req, I, Conn),
            gen_server:reply(From, Reply),
            loop(Conn)
    end.

slot_op(identity, I, Conn) ->
    {I, backend(Conn)};
slot_op({install, Prev, Auth}, _, _) ->
    msg_journal_grant_coordinator:install(?K, Prev, Auth, 60000);
slot_op(run, _, _) ->
    msg_journal_projector:run_partition_once(element(2, ?K));
slot_op({deny, Auth, N, Id}, _, Conn) ->
    {error, {error, error, <<"55000">>, _, _, _}} = admit(Conn, Auth, N, Id),
    denied;
slot_op({commit, #{instance := I} = Auth, N, Id}, I, Conn) ->
    Next = N + 1,
    {ok, [], []} = epgsql:squery(Conn, "BEGIN"),
    {ok, _, [_]} = admit(Conn, Auth, N, Id),
    {ok, 1} = epgsql:equery(
        Conn,
        "UPDATE public.msg_journal_projector_checkpoint SET last_partition_seq=$1 WHERE consumer_id='postgres-projector-v1' AND partition_key='c2c:1:2'",
        [Next]
    ),
    {ok, [], []} = epgsql:squery(Conn, "COMMIT"),
    ok.

rotate(S, #{authority := Root} = Ctx, Priv, Blue, Green) ->
    {BI, BP} = ask(Blue, identity),
    {GI, GP} = ask(Green, identity),
    true = BI =/= GI,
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
    roundtrip(S, Ctx, Priv, AuthA, AuthB, none, Blue, Green),
    roundtrip(S, Ctx, Priv, AuthB, AuthA, AuthA, Green, Blue),
    roundtrip(S, Ctx, Priv, AuthC, AuthB, AuthB, Blue, Green),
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
        epgsql:equery(connect("postgres"), "SELECT * FROM fixture_audit ORDER BY seq", []),
    io:format("owner_stage=freeze~n"),
    ok = msg_journal_decision_relay:transition(Ctx, ?K, freeze, AuthE, 0),
    {ok, {Root, {frozen, Last, 5}, 5, 5, 5}, remote} = ?R:progress(?K),
    ok.

ready(_, 0) ->
    error(remote_unavailable);
ready(Root, N) ->
    case ?R:progress(?K) of
        {ok, {Root, none, 0, 0, 0}, remote} ->
            ok;
        _ ->
            timer:sleep(100),
            ready(Root, N - 1)
    end.

connect(Role) ->
    {ok, Conn} = epgsql:connect(
        "127.0.0.1",
        "postgres",
        os:getenv("POSTGRES_PASSWORD"),
        #{
            port => list_to_integer(os:getenv("FIXTURE_PORT")),
            database => "postgres",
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

admit(Conn, Auth, N, Id) ->
    {I, E, H} = actor(Auth),
    epgsql:equery(
        Conn,
        "SELECT public.fn_msg_journal_owner_admit('postgres-projector-v1','c2c:1:2',$1,$2,$3,$4,$5,$6,$7,'lab','t','line1')",
        [I, E, H, N, N + 1, maps:get(capability, Auth), Id]
    ).

roundtrip(S, #{authority := Root} = Ctx, Priv, Auth, Denied, Prev, Conn, OtherConn) ->
    Owner = actor(Auth),
    Other = actor(Denied),
    N = maps:get(epoch, Auth) - 1,
    Next = N + 1,
    io:format("owner_stage=generation_~B~n", [Next]),
    Id = integer_to_binary(Next),
    E = #{
        event_id => Id,
        partition_key => <<"c2c:1:2">>,
        schema_version => 1,
        payload => <<"synthetic">>,
        idempotency_key => Id,
        event_type => <<"message.created">>
    },
    {Peer, Server} = S,
    {ok, {ok, committed, Id, _, Next}, _} = peer:call(
        Peer, ra, process_command, [Server, {append, E}, 5000], 10000
    ),
    {error, projector_identity_mismatch} = ask(OtherConn, {install, Prev, Auth}),
    ok = ask(Conn, {install, Prev, Auth}),
    {ok, {Root, {active, Owner, N}, N, N, Next}, remote} = ?R:progress(?K),
    {ok, Page, _} = ?R:page(remote, <<"c2c:1:2">>, Next, 5000),
    [#{event_id := Id, partition_seq := Next, partition_key := <<"c2c:1:2">>}] =
        case Page of
            {ok, Events} -> Events;
            Events -> Events
        end,
    {error, not_projection_owner} = ask(OtherConn, run),
    Op = fun(A) -> {commit, A, Id, N, Next, Id, Next} end,
    {ok, {error, decision_rejected}, remote} = send(Priv, Other, Op(Other)),
    {ok, {Root, {active, Owner, N}, N, N, Next}, remote} = ?R:progress(?K),
    denied = ask(OtherConn, {deny, Denied, N, Id}),
    denied = ask(OtherConn, {deny, Auth#{instance => element(1, Other)}, N, Id}),
    ok = ask(Conn, {commit, Auth, N, Id}),
    {error, _} = msg_journal_decision_relay:step_owned(Ctx, ?K, Denied),
    ok = ask(Conn, run),
    true = msg_journal_decision_relay:caught_up(Ctx, ?K, Auth),
    false = msg_journal_decision_relay:caught_up(Ctx, ?K, Denied),
    {ok, {Root, {active, Owner, Next}, Next, Next, Next}, remote} = ?R:progress(?K).

send(Priv, Actor, Op) ->
    Payload = {imboy_projection_v1, ?D, ?K, Actor, Op},
    Sig = crypto:sign(eddsa, none, term_to_binary(Payload, [deterministic]), [Priv, ed25519]),
    ?R:submit(Payload, Sig).
