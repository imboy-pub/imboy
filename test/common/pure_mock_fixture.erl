-module(pure_mock_fixture).
-export([run/1, isolated/1, with_mocks/2, start_peer/0, call/2]).

%% Standard-I/O peer transport creates no distributed node or application listener.
run(TestFun) when is_function(TestFun, 0) ->
    Peer = start_peer(),
    try
        call(Peer, TestFun)
    after
        peer:stop(Peer)
    end.

%% Keep VM startup outside EUnit's per-case timer. Each case still owns a
%% fresh peer, and EUnit stops it even when the test process times out.
isolated(TestFun) when is_function(TestFun, 0) ->
    {setup, fun start_peer/0, fun peer:stop/1, fun(Peer) ->
        fun() -> call(Peer, TestFun) end
    end}.

start_peer() ->
    Paths = [filename:absname(P) || P <- code:get_path()],
    {ok, Peer, _} = peer:start(#{
        connection => standard_io,
        args => ["-no_dot_erlang", "+S", "2:2", "+SDio", "1"],
        wait_boot => 10000
    }),
    try
        true = peer:call(Peer, code, set_path, [Paths, cache], 20000),
        Peer
    catch
        Class:Reason:Stack ->
            peer:stop(Peer),
            erlang:raise(Class, Reason, Stack)
    end.

call(Peer, TestFun) ->
    peer:call(Peer, erlang, apply, [TestFun, []], 20000).

with_mocks(Configs, TestFun) ->
    false = lists:keymember(imboy, 1, application:which_applications()),
    Guards = [{M, []} || M <- [elib_pg, elib_tsid], not lists:keymember(M, 1, Configs)],
    All = Guards ++ Configs,
    Modules = [M || {M, _} <- All],
    Existing = meck:mocked(),
    [] = [M || M <- Modules, lists:member(M, Existing)],
    Env = application:get_all_env(imboy),
    application:set_env(imboy, sql_driver, pgsql),
    application:set_env(imboy, dsync_enabled, false),
    try
        lists:foreach(
            fun({M, Expectations}) ->
                {module, M} = code:ensure_loaded(M),
                Exports = M:module_info(exports),
                ok = meck:new(M, mock_options(M, Exports, Expectations)),
                %% Undef can be caught without a meck history entry. Export explicit
                %% throwing guards so cleanup detects even swallowed undeclared calls.
                lists:foreach(
                    fun({F, Arity}) ->
                        case
                            F =:= module_info orelse
                                lists:any(
                                    fun({Name, A, _}) -> Name =:= F andalso A =:= Arity end,
                                    Expectations
                                )
                        of
                            true ->
                                ok;
                            false ->
                                ok = meck:expect(
                                    M,
                                    F,
                                    Arity,
                                    meck:raise(error, {undeclared_mock_call, M, F, Arity})
                                )
                        end
                    end,
                    Exports
                ),
                lists:foreach(
                    fun({F, Arity, Fun}) ->
                        ok = meck:expect(M, F, Arity, Fun)
                    end,
                    Expectations
                )
            end,
            All
        ),
        erlang:apply(TestFun, [])
    after
        cleanup(All, Env)
    end.

%% Strict passthrough mocks already export every original function, so meck can
%% update expectations without recompiling the mock on each guard installation.
%% Every passthrough is replaced below before TestFun runs; no original function
%% becomes callable. Keep the old path for dynamic exports or missing debug info.
%% 严格模式复用完整导出表，逐个安装同样的拒绝规则时无需反复编译；
%% 测试体运行前全部透传均被覆盖。动态导出或缺调试信息时保留原路径。
mock_options(Module, Exports, Expectations) ->
    DeclaredExports = lists:all(
        fun({Function, Arity, _}) -> lists:member({Function, Arity}, Exports) end,
        Expectations
    ),
    case DeclaredExports andalso not code:is_sticky(Module) of
        true ->
            case beam_lib:chunks(code:which(Module), [abstract_code]) of
                {ok, {Module, [{abstract_code, {raw_abstract_v1, _}}]}} ->
                    [passthrough, no_link];
                _ ->
                    [non_strict, no_link]
            end;
        false ->
            [non_strict, no_link]
    end.

cleanup(Configs, Env) ->
    Modules = [M || {M, _} <- Configs],
    Declared = fun(M, F, Args) ->
        lists:any(
            fun({Name, Arity, _}) -> Name =:= F andalso Arity =:= length(Args) end,
            proplists:get_value(M, Configs)
        )
    end,
    Unexpected = lists:any(
        fun(M) ->
            case lists:member(M, meck:mocked()) of
                false ->
                    false;
                true ->
                    lists:any(
                        fun(Entry) ->
                            {Mod, F, Args} = element(2, Entry),
                            not Declared(Mod, F, Args)
                        end,
                        meck:history(M)
                    )
            end
        end,
        Modules
    ),
    %% 明细在 unload 之前取证（unload 后 history 为空，诊断失效）
    UnexpectedDetail = unexpected_history(Modules, Declared),
    lists:foreach(
        fun(M) ->
            case lists:member(M, meck:mocked()) of
                true -> ok = meck:unload(M);
                false -> ok
            end
        end,
        Modules
    ),
    lists:foreach(
        fun({K, _}) -> application:unset_env(imboy, K) end,
        application:get_all_env(imboy)
    ),
    lists:foreach(fun({K, V}) -> application:set_env(imboy, K, V) end, Env),
    %% fail-closed 且可诊断：erlang:error 直接带未声明调用明细（模块+调用+结果），
    %% 不再退化成不可定位的 `false = true`。
    case Unexpected of
        false -> ok;
        true -> erlang:error({undeclared_mock_calls, UnexpectedDetail})
    end,
    ok.

%% 未声明调用明细：[{模块, 调用三元组, 结果}, ...]（截取前 20 条防日志爆炸）。
unexpected_history(Modules, Declared) ->
    lists:append(
        [
            unexpected_module_history(M, Declared)
         || M <- Modules,
            lists:member(M, meck:mocked())
        ]
    ).

unexpected_module_history(M, Declared) ->
    unexpected_entries(M, lists:sublist(meck:history(M), 20), Declared, []).

unexpected_entries(_M, [], _Declared, Acc) ->
    lists:reverse(Acc);
unexpected_entries(M, [Entry | Rest], Declared, Acc) ->
    {Mod, F, Args} = element(2, Entry),
    case Declared(Mod, F, Args) of
        true ->
            unexpected_entries(M, Rest, Declared, Acc);
        false ->
            unexpected_entries(M, Rest, Declared, [
                {M, element(2, Entry), element(3, Entry)} | Acc
            ])
    end.
