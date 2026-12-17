-module(imboy_cluster_tests).
-export([distribution_payload_echo/1]).
-include_lib("eunit/include/eunit.hrl").
-include("eunit_setup.hrl").

%% No application/DB boot or dial-out is needed to verify the resolved node list.
cluster_config_env_precedence_test_() ->
    {timeout, 20, ?_test(pure_mock_fixture:run(fun cluster_config_env_precedence/0))}.

cluster_config_env_precedence() ->
    SavedApp = application:get_env(imboy, cluster_nodes),
    SavedEnv = [{Key, os:getenv(Key)} || Key <- ["IMBOY_CLUSTER_NODES", "CLUSTER_NODES"]],
    try
        os:putenv("CLUSTER_NODES", "legacy1@cluster.example,legacy2@cluster.example"),
        Legacy = ['legacy1@cluster.example', 'legacy2@cluster.example'],
        Config = ['configured@cluster.example'],
        lists:foreach(
            fun({Raw, Configured, Expected}) ->
                case Raw of
                    false -> os:unsetenv("IMBOY_CLUSTER_NODES");
                    _ -> os:putenv("IMBOY_CLUSTER_NODES", Raw)
                end,
                application:set_env(imboy, cluster_nodes, Configured),
                ?assertEqual(Expected, imboy_cluster:get_cluster_nodes_from_config())
            end,
            [
                {"[]", [], []},
                {false, [], Legacy},
                {"", [], Legacy},
                {false, Config, Config}
            ]
        )
    after
        case SavedApp of
            undefined -> application:unset_env(imboy, cluster_nodes);
            {ok, AppValue} -> application:set_env(imboy, cluster_nodes, AppValue)
        end,
        lists:foreach(
            fun
                ({Key, false}) -> os:unsetenv(Key);
                ({Key, EnvValue}) -> os:putenv(Key, EnvValue)
            end,
            SavedEnv
        )
    end.

init_without_cluster_nodes_returns_ok_test_() ->
    ?TEST_WITH_APP(fun() ->
        application:set_env(imboy, cluster_nodes, []),
        try
            ?assertEqual(ok, imboy_cluster:init())
        after
            application:unset_env(imboy, cluster_nodes)
        end
    end).

init_with_current_node_config_returns_ok_test_() ->
    ?TEST_WITH_APP(fun() ->
        application:set_env(imboy, cluster_nodes, [node()]),
        try
            ?assertEqual(ok, imboy_cluster:init())
        after
            application:unset_env(imboy, cluster_nodes)
        end
    end).

join_cluster_empty_list_test_() ->
    ?TEST_SIMPLE(fun() ->
        ?assertEqual({error, empty_cluster_nodes}, imboy_cluster:join_cluster([]))
    end).

join_cluster_current_node_only_returns_no_nodes_connected_test_() ->
    ?TEST_SIMPLE(fun() ->
        ?assertEqual({error, no_nodes_connected}, imboy_cluster:join_cluster([node()]))
    end).

get_cluster_nodes_returns_list_test_() ->
    ?TEST_SIMPLE(fun() ->
        ?assert(is_list(imboy_cluster:get_cluster_nodes()))
    end).

ping_nodes_returns_node_status_pairs_test_() ->
    ?TEST_SIMPLE(fun() ->
        lists:foreach(
            fun({ClusterNode, Status}) ->
                ?assert(is_atom(ClusterNode)),
                ?assert(lists:member(Status, [pong, pang]))
            end,
            imboy_cluster:ping_nodes()
        )
    end).

handle_node_info_valid_updates_cache_test_() ->
    ?TEST_WITH_APP(fun() ->
        run_with_mocks(
            [
                {imboy_cache, [
                    {'set', 3, fun(Key, Value, TTL) ->
                        ?assertEqual({cluster_node_info, 'node1@host'}, Key),
                        ?assertEqual(300, TTL),
                        ?assertEqual('node1@host', maps:get(node, Value)),
                        ok
                    end}
                ]}
            ],
            fun() ->
                NodeInfo = #{
                    node => 'node1@host',
                    timestamp => {1704, 0, 0},
                    version => "1.0.0",
                    status => online,
                    capabilities => [cache, cluster]
                },
                ?assertEqual(ok, imboy_cluster:handle_node_info(NodeInfo))
            end
        )
    end).

handle_node_info_missing_fields_returns_error_test_() ->
    ?TEST_SIMPLE(fun() ->
        ?assertEqual(
            {error, missing_required_fields},
            imboy_cluster:handle_node_info(#{
                node => 'node1@host',
                version => "1.0.0"
            })
        )
    end).

handle_node_info_invalid_node_name_returns_error_test_() ->
    ?TEST_SIMPLE(fun() ->
        ?assertEqual(
            {error, invalid_node_name},
            imboy_cluster:handle_node_info(#{
                node => <<"not_an_atom">>,
                timestamp => {1704, 0, 0},
                version => "1.0.0",
                status => online
            })
        )
    end).

handle_node_info_accepts_extra_fields_test_() ->
    ?TEST_WITH_APP(fun() ->
        run_with_mocks(
            [
                {imboy_cache, [
                    {'set', 3, fun(_Key, _Value, _TTL) -> ok end}
                ]}
            ],
            fun() ->
                ?assertEqual(
                    ok,
                    imboy_cluster:handle_node_info(#{
                        node => test@host,
                        timestamp => {0, 0, 0},
                        version => "1.0",
                        status => online,
                        extra_field => <<"value">>
                    })
                )
            end
        )
    end).

handle_node_info_empty_map_returns_error_test_() ->
    ?TEST_SIMPLE(fun() ->
        ?assertEqual({error, missing_required_fields}, imboy_cluster:handle_node_info(#{}))
    end).

%% ⚠️ eunit 不解释 {Desc, fun} 返回的 {setup,...} spec（探针实证），
%% ?WITH_MECKS 包在 {Desc, fun} 体内或 TestFun 返回字面量 = 静默空转。
%% 此 helper 立即执行等价语义：setup → 执行断言 → cleanup，使断言真实生效
%% （simple fun 与 generator 同进程，Self 哨兵可用）。
run_with_mocks(MockConfigs, TestFun) ->
    lists:foreach(
        fun({Module, Expectations}) ->
            case meck_helper:setup_mock(Module, Expectations) of
                {ok, _} -> ok;
                {error, Reason} -> erlang:error({mock_setup_failed, Module, Reason})
            end
        end,
        MockConfigs
    ),
    try
        TestFun()
    after
        lists:foreach(
            fun({Module, _}) -> meck_helper:cleanup_mock(Module) end,
            MockConfigs
        )
    end.

%% OTP-20557 regression guard: a large RPC payload forces Erlang Distribution
%% to fragment the message. peer:call/5 uses peer's alternative control channel,
%% so the payload must use erpc over the actual Erlang Distribution connection.
distribution_fragmented_payload_rpc_roundtrip_test_() ->
    {timeout, 45, fun() ->
        Suffix = integer_to_list(erlang:unique_integer([positive])),
        OriginName = list_to_atom("imboy_otp_origin_" ++ Suffix ++ "@127.0.0.1"),
        PeerName = list_to_atom("imboy_otp_peer_" ++ Suffix ++ "@127.0.0.1"),
        Cookie = list_to_atom("imboy_otp_cookie_" ++ Suffix),
        ok = ensure_epmd_started(),
        %% Use long names over loopback: some hosts resolve their short hostname
        %% to a fake-IP proxy address, which makes local erl_dist fail even
        %% though both nodes listen locally. 127.0.0.1 keeps this a real
        %% Erlang distribution roundtrip without depending on hostname DNS.
        {ok, _NetKernel} = net_kernel:start([OriginName, longnames]),
        try
            true = erlang:set_cookie(node(), Cookie),
            Paths = [filename:absname(P) || P <- code:get_path(), filelib:is_dir(P)],
            Opts = #{
                name => PeerName,
                connection => standard_io,
                args => [
                    "+S", "2", "-setcookie", atom_to_list(Cookie), "-pa" | lists:reverse(Paths)
                ]
            },
            {ok, Peer, PeerNode} = peer:start_link(Opts),
            try
                true = net_kernel:connect_node(PeerNode),
                {ok, _} = application:ensure_all_started(crypto),
                Payload = binary:copy(<<16#A5>>, 2 * 1024 * 1024),
                Returned = erpc:call(
                    PeerNode, ?MODULE, distribution_payload_echo, [Payload], 30000
                ),
                %% Assert the complete 2 MiB binary returns over Distribution.
                %% A length/hash-only response would not prove the reverse payload path.
                ?assertEqual(Payload, Returned),
                ?assertEqual(
                    crypto:hash(sha256, Payload),
                    crypto:hash(sha256, Returned)
                )
            after
                peer:stop(Peer)
            end
        after
            net_kernel:stop()
        end
    end}.

ensure_epmd_started() ->
    Epmd =
        case os:find_executable("epmd") of
            false ->
                filename:join([
                    code:root_dir(),
                    "erts-" ++ erlang:system_info(version),
                    "bin",
                    "epmd"
                ]);
            Path ->
                Path
        end,
    case filelib:is_regular(Epmd) of
        true ->
            _ = os:cmd(Epmd ++ " -daemon"),
            timer:sleep(100),
            ok;
        false ->
            {error, {epmd_not_found, Epmd}}
    end.

distribution_payload_echo(Payload) when is_binary(Payload) ->
    Payload.
