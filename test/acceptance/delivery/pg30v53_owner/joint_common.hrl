%% Shared identical test scaffolding; candidate-specific assertions remain in each case.
snapshot_installed(#{index := N}, _, _, _) ->
    persistent_term:put(installed_at, N),
    [].

init(C) -> ?V:init(C).

version() -> ?V:version().

overview(S) -> ?V:overview(S).

apply(_, pad, S) -> {S, ok};
apply(#{index := N}, compact, S) -> {S, N, [{release_cursor, N, S}]};
apply(M, C, S) -> ?V:apply(M, C, S).

native_client_args(Slot) ->
    Root = os:getenv(
        case Slot of
            blue -> "OWN_BLUE_RELEASE";
            green -> "OWN_GREEN_RELEASE"
        end
    ),
    Deps = [
        X
     || X <- filelib:wildcard(filename:join(Root, "lib/*/ebin")),
        not lists:any(
            fun(Prefix) -> lists:prefix(Prefix, filename:basename(filename:dirname(X))) end,
            ["ra-"]
        )
    ],
    true = length(Deps) > 10,
    ["+S", "2", "-pa", os:getenv("OWN_DRIVER_BEAM")] ++ lists:append([["-pa", X] || X <- Deps]).

native_journal_binding() ->
    Root = os:getenv("OWN_BLUE_RELEASE"),
    66 = imboy_journal_decision_machine:version(),
    [
        begin
            {module, M} = code:ensure_loaded(M),
            File = code:which(M),
            true = lists:prefix(Root ++ "/lib/", File),
            {ok, Bytes} = file:read_file(File),
            io:format("BINDING slot=journal module=~p sha256=~s~n", [
                M, binary:encode_hex(crypto:hash(sha256, Bytes), lowercase)
            ])
        end
     || M <- [
            imboy_journal_decision_machine,
            imboy_journal_decision_v66,
            imboy_journal_member_receipt,
            imboy_journal_witness_wire
        ]
    ],
    ok.

native_client_binding(Peer, Slot) ->
    Root = os:getenv(
        case Slot of
            blue -> "OWN_BLUE_RELEASE";
            green -> "OWN_GREEN_RELEASE"
        end
    ),
    non_existing = peer:call(Peer, code, which, [ra]),
    undefined = peer:call(Peer, erlang, whereis, [imboy_journal_cluster]),
    Apps = peer:call(Peer, application, which_applications, []),
    false = lists:keymember(imboy_journal, 1, Apps),
    [
        begin
            {module, M} = peer:call(Peer, code, ensure_loaded, [M]),
            File = peer:call(Peer, code, which, [M]),
            true = lists:prefix(Root ++ "/lib/", File),
            {ok, Bytes} = peer:call(Peer, file, read_file, [File]),
            io:format(
                "BINDING slot=~p module=~p sha256=~s~n",
                [Slot, M, binary:encode_hex(crypto:hash(sha256, Bytes), lowercase)]
            )
        end
     || M <- [
            msg_journal_projector,
            msg_journal_grant_coordinator,
            msg_journal_owned_lane,
            msg_journal_decision_relay,
            msg_journal_projection_supply,
            msg_journal_projection_pg,
            msg_journal_member_receipt,
            msg_journal_projection_witness,
            msg_journal_witness_transport,
            msg_journal_c2c_projector_callback,
            imboy_journal_local_signer
        ]
    ],
    ok.

reg(Name, Expected, Reply) ->
    register(
        Name,
        spawn(fun Loop() ->
            receive
                {'$gen_call', From, Expected} ->
                    gen_server:reply(From, Reply),
                    Loop()
            end
        end)
    ).

pin(_) ->
    {Pub, Priv} = crypto:generate_key(eddsa, ed25519),
    Path = filename:join(os:getenv("SOCK"), atom_to_list(node()) ++ ".seed"),
    ok = file:write_file(Path, Priv, [exclusive]),
    ok = file:change_mode(Path, 8#400),
    ok = application:set_env(imboy_journal, member_seed_file, Path),
    Pub.

sign_member(Bytes) -> (persistent_term:get(signer))(Bytes).

supply(Root, Pins, K, Sig) when is_tuple(K) -> supply(Root, Pins, [K], Sig);
supply(Root, Pins, Authorized, Sig) ->
    ok = application:set_env(imboy_journal, projection_authority, Root),
    application:set_env(imboy_journal, member_receipt, #{
        member_pins => Pins,
        recovery_keys => Authorized,
        inventory_signature => Sig,
        sign => {module, imboy_journal_local_signer}
    }).

local(_, _, _, 0) ->
    error(no_local_state);
local(L, Q, X, N) ->
    case ra:local_query(L, Q, 2000) of
        {ok, {_, X}, _} ->
            ok;
        Other ->
            case N of
                1 -> io:format("DIAG ~p ~P~n", [ra:key_metrics(L), Other, 4]);
                _ -> ok
            end,
            timer:sleep(30),
            local(L, Q, X, N - 1)
    end.

ensure_distribution() ->
    case node() of
        nonode@nohost ->
            %% GitHub-hosted Erlang test VMs may not have EPMD started yet.
            _ = os:cmd("epmd -daemon"),
            timer:sleep(100),
            case net_kernel:start(['v53joint1509@127.0.0.1', longnames]) of
                {ok, _Pid} -> ok;
                {error, {already_started, _Pid}} -> ok;
                {error, Reason} -> {error, {distribution_start_failed, Reason}}
            end;
        _ ->
            ok
    end.

start_peer(Name) ->
    Paths = code:get_path(),
    PathArgs = lists:append([["-pa", Path] || Path <- Paths]),
    Args =
        [
            "+S",
            "2:2",
            "+SDcpu",
            "1",
            "+SDio",
            "1",
            "-setcookie",
            atom_to_list(erlang:get_cookie())
        ] ++ PathArgs,
    OverlayArgs =
        case os:getenv("PG30_TEST_RA_OVERLAY_DIR") of
            false -> [];
            Dir -> ["-pa", Dir]
        end,
    peer:start_link(#{
        name => Name,
        host => "127.0.0.1",
        longnames => true,
        connection => standard_io,
        args => Args ++ OverlayArgs,
        wait_boot => 15000
    }).

ensure_ra_system_local(SystemName, DataDir) ->
    {ok, _} = application:ensure_all_started(ra),
    ok = filelib:ensure_dir(filename:join(DataDir, ".keep")),
    Config = ra_system_config(SystemName, DataDir),
    case ra_system:start(Config) of
        {ok, _Pid} -> ok;
        {error, {already_started, _Pid}} -> ok;
        {error, Reason} -> error({local_ra_system_start_failed, Reason})
    end.

ensure_ra_system_remote(Node, SystemName, DataDir) ->
    {ok, _} = rpc:call(Node, application, ensure_all_started, [ra], 10000),
    ok = rpc:call(Node, filelib, ensure_dir, [filename:join(DataDir, ".keep")]),
    Config = ra_system_config(SystemName, DataDir),
    case rpc:call(Node, ra_system, start, [Config], 10000) of
        {ok, _Pid} -> ok;
        {error, {already_started, _Pid}} -> ok;
        Other -> error({remote_ra_system_start_failed, Node, Other})
    end.

ra_system_config(SystemName, DataDir) ->
    #{
        name => SystemName,
        names => ra_system:derive_names(SystemName),
        data_dir => filename:absname(DataDir),
        wal_data_dir => filename:join(filename:absname(DataDir), "wal"),
        wal_sync_method => datasync
    }.
