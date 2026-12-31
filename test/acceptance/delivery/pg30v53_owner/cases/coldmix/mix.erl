-module(mix).
-export([run/1, boot/3]).
boot(Mode, Nodes, Dir) ->
    logger:set_primary_config(level, critical),
    process_flag(trap_exit, true),
    {ok, _} = application:ensure_all_started(ra),
    Root = {{<<"lab">>, <<"tenant">>, <<"line">>}, <<1:256>>},
    Policy =
        case Mode of
            legacy -> [];
            no_deadline -> [{projection_authority, Root}];
            full -> [{projection_authority, Root}, {projection_deadline, true}]
        end,
    Opts = [
        {mode, cluster},
        {cluster_name, own16},
        {ra_system, own16_sys},
        {cluster_members, Nodes},
        {cluster_seed_node, hd(Nodes)},
        {cluster_bootstrap_timeout, 6000},
        {cluster_allow_bootstrap, true},
        {data_dir, Dir},
        {required_consumers, [<<"pg">>]}
    ],
    [ok = application:set_env(imboy_journal, K, V) || {K, V} <- Opts ++ Policy],
    case imboy_journal_cluster:start_link() of
        {ok, Pid} ->
            unlink(Pid),
            ok;
        E ->
            E
    end.
run(Mode) ->
    Current = os:getenv("OWN_CURRENT_JOURNAL_BEAM"),
    Old = os:getenv("OWN_OLD_BEAM"),
    Args =
        [
            "+S",
            "2",
            "-kernel",
            "inet_dist_use_interface",
            "{127,0,0,1}",
            "-setcookie",
            atom_to_list(erlang:get_cookie())
        ] ++
            lists:append([
                ["-pa", filename:absname(D)]
             || D <- code:get_path(), filename:absname(D) =/= Current
            ]),
    Start = fun(N, Beam) ->
        peer:start_link(#{
            name => list_to_atom("own16_" ++ N ++ os:getpid()),
            host => "127.0.0.1",
            longnames => true,
            connection => standard_io,
            args => Args ++ ["-pa", Beam]
        })
    end,
    {ok, A, NA} = Start("a", Current),
    {ok, B, NB} = Start("b", Old),
    Ns = [node(), NA, NB],
    Dir = fun(K) -> filename:absname(atom_to_list(Mode) ++ K) end,
    try
        ok = peer:call(A, mix, boot, [full, Ns, Dir("a")]),
        ok = peer:call(B, mix, boot, [full, Ns, Dir("b")]),
        {_, _, _, 66} = peer:call(A, imboy_journal_cluster, bootstrap_config, [own16_sys, own16]),
        {_, _, _, 65} = peer:call(B, imboy_journal_cluster, bootstrap_config, [own16_sys, own16]),
        non_existing = peer:call(B, code, which, [imboy_journal_member_receipt]),
        non_existing = peer:call(B, code, which, [imboy_journal_decision_v66]),
        65 = peer:call(B, imboy_journal_decision_machine, version, []),
        66 = peer:call(A, imboy_journal_decision_machine, version, []),
        {error, {cluster_bootstrap_config_mismatch, NB}} = boot(full, Ns, Dir("seed")),
        [
            begin
                false = rpc:call(N, imboy_journal_cluster, admission_ready, [own16]),
                undefined = rpc:call(N, ra_directory, uid_of, [own16_sys, own16])
            end
         || N <- Ns
        ],
        io:format("~p offers=66,66,65 mismatch_refused=true admitted=0 persisted_members=0~n", [
            Mode
        ])
    after
        peer:stop(B),
        peer:stop(A)
    end.
