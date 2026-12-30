-module(client66).
-export([
    init/1, setup/0, setup_shared/0, instance/0, start/5, boot/0, crash/0, granted/1, project/1
]).
setup() ->
    nonode@nohost = node(),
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
    nonode@nohost = node(),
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
start(Port, Root, K, Pins, Keys) ->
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
    Inv = term_to_binary({imboy_inventory_v1, Root, Pins, Keys}, [deterministic]),
    Sig = Sign(Inv),
    Cfg = #{
        member_pins => Pins,
        recovery_keys => Keys,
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
    Payload = term_to_binary({imboy_plan_v1, crypto:hash(sha256, Inv), K, none, Auth, 9000}, [
        deterministic
    ]),
    File = <<(Sign(Payload))/binary, Payload/binary>>,
    Path = Sock ++ "/plan-" ++ persistent_term:get(slot, "blue") ++ ".etf",
    ok = file:write_file(Path, File, [exclusive]),
    ok = file:change_mode(Path, 8#400),
    ok = application:set_env(imboy, projection_plan, #{
        file => Path, sha256 => crypto:hash(sha256, File)
    }),
    {ok, S} = msg_journal_projection_supply:start_link(),
    unlink(S),
    Sig.
boot() ->
    {ok, P} = supervisor:start_link(?MODULE, []),
    unlink(P),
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
