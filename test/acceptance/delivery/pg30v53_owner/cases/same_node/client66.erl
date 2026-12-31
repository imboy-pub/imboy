-module(client66).
-export([
    init/1,
    setup/0,
    setup_shared/0,
    instance/0,
    auth/0,
    pin/0,
    use_pin/1,
    pause_plan/0,
    replan/2,
    restart_plan/0,
    start/4, start/5,
    boot/0,
    crash/0,
    granted/1,
    project/1
]).
setup() ->
    true = erlang:is_alive(),
    non_existing = code:which(ra),
    {Pub, Priv} = crypto:generate_key(eddsa, ed25519),
    Path = filename:join(os:getenv("SOCK"), "root.seed"),
    ok = file:write_file(Path, Priv, [exclusive]),
    ok = file:change_mode(Path, 8#400),
    ok = application:set_env(imboy_journal, authority_seed_file, Path),
    persistent_term:put(sign, fun(M) -> crypto:sign(eddsa, none, M, [Priv, ed25519]) end),
    Pub.
%% Test-only second independent BEAM, sharing the same synthetic deployment root.
%% The two signed plans bind distinct live projector identities and handoff IDs.
setup_shared() ->
    true = erlang:is_alive(),
    non_existing = code:which(ra),
    Path = filename:join(os:getenv("SOCK"), "root.seed"),
    {ok, Priv} = file:read_file(Path),
    ok = application:set_env(imboy_journal, authority_seed_file, Path),
    persistent_term:put(slot, "green"),
    persistent_term:put(sign, fun(M) -> crypto:sign(eddsa, none, M, [Priv, ed25519]) end),
    ok.
instance() ->
    #{instance := I} = msg_journal_projector:status(),
    I.
start(Port, Root, K, Pins) -> start(Port, Root, K, Pins, new).
start(Port, Root, K, Pins, OldPin) ->
    {ok, _} = application:ensure_all_started(ssl),
    persistent_term:put({msg_journal_route, mode}, remote),
    ok = application:set_env(imboy, journal_transport_remote, #{
        host => "127.0.0.1",
        server_name => "localhost",
        port => Port,
        certfile => "client.pem",
        keyfile => "client.key",
        cacertfile => "ca.pem"
    }),
    {ok, T} = msg_journal_transport_client:start_link(),
    unlink(T),
    ok = application:set_env(imboy_journal, projection_authority, Root),
    ok = application:set_env(imboy_journal, projection_deadline, true),
    ok = application:set_env(imboy, projection_controller, msg_journal_projection_supply),
    ok = application:set_env(imboy, projection_grant_provider, msg_journal_grant_coordinator),
    Sign = persistent_term:get(sign),
    Inv = term_to_binary({imboy_inventory_v1, Root, Pins, [K]}, [deterministic]),
    Sig = Sign(Inv),
    Cfg = #{
        member_pins => Pins,
        recovery_keys => [K],
        inventory_signature => Sig,
        signer => {module, imboy_journal_local_signer},
        connections => {module, msg_journal_projection_pg}
    },
    Sock = os:getenv("SOCK"),
    ok = application:set_env(imboy, projection_pg, #{
        socket => Sock ++ "/.s.PGSQL.5432",
        database => "imboy_pg30_isolated",
        writer => {"lab_w", Sock ++ "/w.pass"},
        reader => {"lab_r", Sock ++ "/r.pass"}
    }),
    ok = application:set_env(imboy, projection_supply, Cfg),
    {ok, _} = application:ensure_all_started(pooler),
    ok = application:set_env(imboy, sql_driver, plan_app),
    Args = #{
        host => {local, Sock ++ "/.s.PGSQL.5432"},
        port => 0,
        username => "lab_app",
        database => "imboy_pg30_isolated",
        timeout => 3000
    },
    {ok, _} = pooler:new_pool(#{
        name => plan_app, init_count => 1, max_count => 2, start_mfa => {epgsql, connect, [Args]}
    }),
    ok = application:set_env(imboy_journal, required_consumers, [<<"pg">>]),
    ok = application:set_env(imboy, projector_consumer_id, <<"pg">>),
    ok = application:set_env(imboy, projector_callback, msg_journal_c2c_projector_callback),
    ok = application:set_env(imboy, projector_poll_interval_ms, 25000),
    {ok, P} = msg_journal_projector:start_link(),
    unlink(P),
    #{instance := I} = msg_journal_projector:status(),
    Auth = #{
        instance => I,
        authority => Root,
        capability => binary:encode_hex(crypto:strong_rand_bytes(32)),
        epoch => 1,
        handoff => list_to_binary(persistent_term:get(slot, "blue"))
    },
    persistent_term:put(plan_auth, Auth),
    persistent_term:put(plan_context, {Root, K, crypto:hash(sha256, Inv)}),
    Payload = term_to_binary({imboy_plan_v1, crypto:hash(sha256, Inv), K, none, Auth, 9000}, [
        deterministic
    ]),
    File = <<(Sign(Payload))/binary, Payload/binary>>,
    Path = Sock ++ "/plan-" ++ persistent_term:get(slot, "blue") ++ ".etf",
    case OldPin of
        new ->
            ok = file:write_file(Path, File, [exclusive]),
            ok = file:change_mode(Path, 8#400),
            ok = application:set_env(imboy, projection_plan, #{
                file => Path, sha256 => crypto:hash(sha256, File)
            });
        #{file := _, sha256 := _} ->
            ok = application:set_env(imboy, projection_plan, OldPin)
    end,
    {ok, S} = msg_journal_projection_supply:start_link(),
    unlink(S),
    Sig.
boot() ->
    {ok, P} = supervisor:start_link(?MODULE, []),
    unlink(P),
    persistent_term:put(coord_sup, P),
    {ok, L} = msg_journal_owned_lane:start_link(),
    unlink(L),
    ok.
init([]) ->
    {ok,
        {{one_for_one, 3, 30}, [
            #{id => coord, start => {msg_journal_grant_coordinator, start_link, []}}
        ]}}.
crash() ->
    P = whereis(msg_journal_grant_coordinator),
    Ref = monitor(process, P),
    exit(P, kill),
    receive
        {'DOWN', Ref, process, P, killed} -> ok
    after 3000 -> error(not_killed)
    end.
granted(K) ->
    try
        {_, _, G} = sys:get_state(msg_journal_grant_coordinator),
        maps:is_key(K, G)
    catch
        _:_ -> false
    end.
project(Part) -> msg_journal_projector:run_partition_once(Part).

%% Test deployment orchestrator; each signed test plan pins the real instance.
auth() -> persistent_term:get(plan_auth).
pause_plan() ->
    ok = supervisor:terminate_child(persistent_term:get(coord_sup), coord),
    case whereis(msg_journal_projection_supply) of
        undefined -> ok;
        S -> gen_server:stop(S)
    end,
    true = is_pid(whereis(msg_journal_projector)),
    true = is_pid(whereis(msg_journal_owned_lane)),
    ok.
restart_plan() ->
    {ok, S} = msg_journal_projection_supply:start_link(),
    unlink(S),
    {ok, _} = supervisor:restart_child(persistent_term:get(coord_sup), coord),
    ok.
replan(Prev, E) ->
    ok = pause_plan(),
    {Root, K, Inv} = persistent_term:get(plan_context),
    I = instance(),
    Auth = #{
        instance => I,
        authority => Root,
        capability => binary:encode_hex(crypto:strong_rand_bytes(32)),
        epoch => E,
        handoff => integer_to_binary(E)
    },
    Payload = term_to_binary({imboy_plan_v1, Inv, K, Prev, Auth, 9000}, [deterministic]),
    Sign = persistent_term:get(sign),
    File = <<(Sign(Payload))/binary, Payload/binary>>,
    Path =
        os:getenv("SOCK") ++ "/plan-" ++ persistent_term:get(slot, "blue") ++ "-" ++
            integer_to_list(E) ++ ".etf",
    ok = file:write_file(Path, File, [exclusive]),
    ok = file:change_mode(Path, 8#400),
    ok = application:set_env(imboy, projection_plan, #{
        file => Path, sha256 => crypto:hash(sha256, File)
    }),
    persistent_term:put(plan_auth, Auth),
    ok = restart_plan().

pin() ->
    {ok, P} = application:get_env(imboy, projection_plan),
    P.
use_pin(Pin) ->
    ok = pause_plan(),
    ok = application:set_env(imboy, projection_plan, Pin),
    ok = restart_plan().
