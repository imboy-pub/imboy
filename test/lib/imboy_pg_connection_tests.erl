-module(imboy_pg_connection_tests).

-include_lib("eunit/include/eunit.hrl").
-include_lib("epgsql/include/epgsql.hrl").
-include("eunit_setup.hrl").

connect_sets_statement_timeout_test_() ->
    ?WITH_MECKS(
        [
            {config_ds, [
                {'env', 2, fun(statement_timeout_ms, _) -> 2500 end}
            ]},
            {epgsql, [
                {'connect', 1, fun(_) -> {ok, self()} end},
                {'squery', 2, fun(_, Sql) ->
                    case iolist_to_binary(Sql) of
                        <<"SET statement_timeout TO 2500">> -> {ok, [], []};
                        <<"SELECT pg_catalog.to_tsvector(", _/binary>> -> {ok, [], []}
                    end
                end}
            ]}
        ],
        fun() ->
            ?assertEqual({ok, self()}, imboy_pg_connection:connect(#{})),
            [{_, {epgsql, squery, [_, Setup]}, _}, {_, {epgsql, squery, [_, Warmup]}, _}] =
                [Call || {_, {epgsql, squery, _}, _} = Call <- meck:history(epgsql)],
            ?assertEqual(<<"SET statement_timeout TO 2500">>, iolist_to_binary(Setup)),
            ?assertNotEqual(
                nomatch, binary:match(Warmup, <<"n.nspname = 'public' AND c.cfgname = 'jiebacfg'">>)
            )
        end
    ).

connect_rejects_unconfigured_session_test_() ->
    ?WITH_MECKS(
        [
            {config_ds, [
                {'env', 2, fun(statement_timeout_ms, _) -> 15000 end}
            ]},
            {epgsql, [
                {'connect', 1, fun(_) -> {ok, self()} end},
                {'squery', 2, fun(_, _) -> {error, denied} end},
                {'close', 1, fun(_) -> ok end}
            ]}
        ],
        fun() ->
            ?assertEqual(
                {error, {statement_timeout_setup_failed, denied}},
                imboy_pg_connection:connect(#{})
            ),
            ?assertEqual(1, meck:num_calls(epgsql, close, 1))
        end
    ).

warmup_timeout_preserves_connection_test_() ->
    with_warmup_error(#error{severity = error, code = <<"57014">>}, fun() ->
        ?assertEqual({ok, self()}, imboy_pg_connection:connect(#{})),
        ?assertEqual(0, meck:num_calls(epgsql, close, 1))
    end).

warmup_transport_error_closes_connection_test_() ->
    with_warmup_error(closed, fun() ->
        ?assertEqual(
            {error, {search_warmup_connection_failed, closed}},
            imboy_pg_connection:connect(#{})
        ),
        ?assertEqual(1, meck:num_calls(epgsql, close, 1))
    end).

with_warmup_error(Reason, Check) ->
    ?WITH_MECKS(
        [
            {config_ds, [{'env', 2, fun(statement_timeout_ms, _) -> 100 end}]},
            {epgsql, [
                {'connect', 1, fun(_) -> {ok, self()} end},
                {'squery', 2, fun
                    (_, <<"SELECT pg_catalog.to_tsvector(", _/binary>>) -> {error, Reason};
                    (_, [<<"SET statement_timeout TO ">>, <<"100">>]) -> {ok, [], []}
                end},
                {'close', 1, fun(_) -> ok end}
            ]}
        ],
        Check
    ).

%% ===================================================================
%% R6（2026-12-16）：端口探测 + 有界退避。纯 meck 夹具（不依赖应用启动）。
%% ===================================================================

probe_key(Host, Port) -> {imboy_pg_connection, pg_probe_state, Host, Port}.

with_probe_mocks(GenTcpConnect, EpgsqlConnect, TestFun) ->
    {setup,
        fun() ->
            meck:new(gen_tcp, [no_link, passthrough, unstick]),
            meck:new(epgsql, [no_link, passthrough]),
            meck:expect(gen_tcp, connect, GenTcpConnect),
            meck:expect(gen_tcp, close, fun(_S) -> ok end),
            meck:expect(epgsql, connect, EpgsqlConnect),
            meck:expect(epgsql, squery, fun(_C, _Sql) -> {ok, [], []} end),
            meck:expect(epgsql, close, fun(_C) -> ok end),
            ok
        end,
        fun(_) ->
            meck:unload(gen_tcp),
            meck:unload(epgsql),
            ok
        end,
        fun(_S) -> ?_test((TestFun)()) end}.

connect_skips_epgsql_when_pg_port_closed_test_() ->
    Host = <<"a4-probe-closed-host">>,
    Port = 54391,
    with_probe_mocks(
        fun(_H, _P, _O, _T) -> {error, econnrefused} end,
        fun(_O) -> meck:exception(error, epgsql_must_not_be_called_when_port_closed) end,
        fun() ->
            Ret = imboy_pg_connection:connect(#{host => Host, port => Port}),
            ?assertEqual({error, {pg_unreachable, binary_to_list(Host), Port}}, Ret),
            ?assertEqual(1, meck:num_calls(gen_tcp, connect, 4)),
            ?assertEqual(0, meck:num_calls(epgsql, connect, 1)),
            %% 退避到期时刻之后的紧重试走 probe_gate 快速失败：不再探测
            Ret2 = imboy_pg_connection:connect(#{host => Host, port => Port}),
            ?assertEqual({error, {pg_unreachable, binary_to_list(Host), Port}}, Ret2),
            ?assertEqual(1, meck:num_calls(gen_tcp, connect, 4)),
            persistent_term:erase(probe_key(Host, Port))
        end
    ).

connect_backs_off_then_recovers_after_pg_returns_test_() ->
    Host = <<"a4-probe-recover-host">>,
    Port = 54392,
    with_probe_mocks(
        fun(_H, _P, _O, _T) -> {error, econnrefused} end,
        fun(_O) -> {ok, self()} end,
        fun() ->
            ?assertMatch(
                {error, {pg_unreachable, _, _}},
                imboy_pg_connection:connect(#{host => Host, port => Port})
            ),
            %% 退避到期（gate 逐出紧重试是设计行为）后再探测：PG 已回，恢复 epgsql 正常路径并清状态
            timer:sleep(700),
            meck:expect(gen_tcp, connect, fun(_H, _P, _O, _T) -> {ok, probe_socket} end),
            ?assertEqual({ok, self()}, imboy_pg_connection:connect(#{host => Host, port => Port})),
            %% 模块把 binary host 归一为 list 作探测状态键
            {State, _Interval, Streak, _Due} =
                persistent_term:get(probe_key(binary_to_list(Host), Port), undefined),
            ?assertEqual(true, State),
            ?assertEqual(0, Streak),
            persistent_term:erase(probe_key(binary_to_list(Host), Port))
        end
    ).

connect_probes_proplist_endpoint_form_test_() ->
    Host = "a4-probe-proplist-host",
    Port = 54393,
    with_probe_mocks(
        fun(_H, _P, _O, _T) -> {error, ehostunreach} end,
        fun(_O) -> {ok, self()} end,
        fun() ->
            %% proplist 形状的连接参数同样被探测拦截（pooler MFA Args 兼容）
            ?assertEqual(
                {error, {pg_unreachable, Host, Port}},
                imboy_pg_connection:connect([{host, Host}, {port, Port}])
            ),
            ?assertEqual(0, meck:num_calls(epgsql, connect, 1)),
            persistent_term:erase(probe_key(Host, Port))
        end
    ).

connect_without_endpoint_keeps_legacy_path_test_() ->
    with_probe_mocks(
        fun(_H, _P, _O, _T) -> meck:exception(error, probe_must_not_run_without_endpoint) end,
        fun(_O) -> {ok, self()} end,
        fun() ->
            %% 无 host/port（既有夹具形状）：不探测，保持既有 epgsql 行为
            ?assertEqual({ok, self()}, imboy_pg_connection:connect(#{})),
            ?assertEqual(0, meck:num_calls(gen_tcp, connect, 4))
        end
    ).
