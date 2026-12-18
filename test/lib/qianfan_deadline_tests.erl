-module(qianfan_deadline_tests).
-include_lib("eunit/include/eunit.hrl").

%% Each case owns a separate VM, real depcache server and dependency guard.
%% Only outbound HTTP is mocked; no credentials or external network are used.
qianfan_deadlines_test_() ->
    [
        {Name, {timeout, 20, fun() -> pure_mock_fixture:run(Test) end}}
     || {Name, Test} <- [
            {"finite requests do not wait on a legacy depcache loader", fun memo_lock/0},
            {"a suspended cache read respects a 50ms deadline", fun read_deadline/0},
            {"a suspended cache write cannot start late chat HTTP", fun write_deadline/0},
            {"caller death reclaims a blocked cache worker and admission", fun caller_death/0},
            {"a real cached token skips OAuth HTTP", fun cache_hit/0},
            {"a failed cache write preserves the acquired token", fun cache_write_failure/0},
            {"disabled guards preserve legacy memo singleflight", fun disabled_memo/0},
            {"cold token refreshes remain bounded by provider admission", fun cold_admission/0}
        ]
    ].

with_qianfan(Timeout, Test) ->
    Config =
        case Timeout of
            infinity ->
                false;
            _ ->
                #{
                    {llm, <<"qianfan">>} => #{
                        timeout_ms => Timeout,
                        max_in_flight => 1,
                        circuit => false
                    }
                }
        end,
    ok = application:set_env(imboy, dependency_guards, Config),
    ok = application:set_env(imboy, dsync_enabled, false),
    ok = application:set_env(imboy, qianfan, #{
        api_key => <<"test-only">>,
        secret_key => <<"test-only">>,
        auth_access_key => <<"test-only">>,
        auth_secret_key => <<"test-only">>
    }),
    {ok, _} = application:ensure_all_started(crypto),
    {ok, Cache} = depcache:start_link(imboy_cache, #{memory_max => 10}),
    unlink(Cache),
    {ok, Guard} = imboy_dependency_guard:start_link(),
    unlink(Guard),
    ok = meck:new(elib_req, [passthrough, no_link]),
    mock_http(fun() -> ok end),
    try
        Test(Cache)
    after
        meck:unload(elib_req),
        case is_process_alive(Cache) of
            true ->
                _ = catch sys:resume(Cache),
                gen_server:stop(Cache);
            false ->
                ok
        end,
        gen_server:stop(Guard)
    end.

mock_http(OnOAuth) ->
    HTTP = fun(URL, _, _, Timeout) ->
        %% Cache helpers must never make HTTP calls or lose caller-local state.
        ?assertEqual(self(), get(qianfan_original_caller)),
        ?assert(Timeout > 0 andalso Timeout =< 30000),
        case binary:match(URL, <<"/oauth/2.0/token?">>) of
            nomatch ->
                ?assertNotEqual(nomatch, binary:match(URL, <<"access_token=test-token">>)),
                {ok, #{<<"result">> => <<"test reply">>}};
            _ ->
                OnOAuth(),
                {ok, #{<<"access_token">> => <<"test-token">>}}
        end
    end,
    ok = meck:expect(elib_req, post, HTTP),
    ok = meck:expect(elib_req, post, fun(URL, Data, Headers) ->
        HTTP(URL, Data, Headers, 30000)
    end).

chat() ->
    put(qianfan_original_caller, self()),
    try
        imboy_llm_qianfan:chat(
            1, [#{<<"role">> => <<"user">>, <<"content">> => <<"test message">>}], #{}
        )
    after
        erase(qianfan_original_caller)
    end.

success() ->
    {ok, #{<<"result">> => <<"test reply">>}}.

start_chat() ->
    Parent = self(),
    spawn_monitor(fun() ->
        Start = erlang:monotonic_time(millisecond),
        Result = chat(),
        Parent ! {chat_result, self(), Result, erlang:monotonic_time(millisecond) - Start}
    end).

chat_result(Caller) ->
    receive
        {chat_result, Caller, Result, Elapsed} -> {Result, Elapsed}
    after 1000 ->
        error(chat_did_not_finish)
    end.

await_down(Pid, Monitor) ->
    receive
        {'DOWN', Monitor, process, Pid, _} -> ok
    after 300 ->
        error({process_not_reclaimed, Pid})
    end.

memo_loader() ->
    Parent = self(),
    {Loader, Monitor} = spawn_monitor(fun() ->
        depcache:memo(
            fun() ->
                Parent ! {loader_started, self()},
                receive
                    release -> <<"test-token">>
                end
            end,
            qianfan_access_token,
            2591997,
            imboy_cache
        )
    end),
    receive
        {loader_started, Loader} -> {Loader, Monitor}
    after 1000 ->
        error(loader_did_not_start)
    end.

memo_lock() ->
    with_qianfan(200, fun(_) ->
        {Loader, LoaderMonitor} = memo_loader(),
        {Caller, CallerMonitor} = start_chat(),
        try
            {Result, Elapsed} = chat_result(Caller),
            ?assertEqual(success(), Result),
            ?assert(Elapsed < 200),
            ?assert(is_process_alive(Loader)),
            ?assertEqual(2, meck:num_calls(elib_req, post, '_'))
        after
            Loader ! release,
            exit(Caller, kill),
            await_down(Caller, CallerMonitor),
            await_down(Loader, LoaderMonitor)
        end
    end).

%% Invalidating a dependency keeps the token's ETS entry until its next read.
%% That read calls depcache:flush/2 synchronously. Suspending the real server
%% therefore makes public imboy_cache:get/1 block without mocking the cache.
suspend_read(Cache) ->
    ok = imboy_cache:set(qianfan_access_token, <<"stale">>, 3600, [qianfan_test_dependency]),
    ok = depcache:flush(qianfan_test_dependency, imboy_cache),
    ok = sys:suspend(Cache).

cache_worker(Cache, Operation) ->
    cache_worker(Cache, Operation, erlang:monotonic_time(millisecond) + 1000).

cache_worker(Cache, Operation, Deadline) ->
    {messages, Messages} = process_info(Cache, messages),
    Pids = [
        Pid
     || {'$gen_call', {Pid, _}, Request} <- Messages,
        cache_request(Operation, Request)
    ],
    case Pids of
        [Pid | _] ->
            Pid;
        [] ->
            case erlang:monotonic_time(millisecond) < Deadline of
                true ->
                    receive
                    after 1 -> ok
                    end,
                    cache_worker(Cache, Operation, Deadline);
                false ->
                    error({cache_did_not_block, Operation})
            end
    end.

cache_request(read, {flush, qianfan_access_token}) -> true;
cache_request(read, {flush, qianfan_access_token, _}) -> true;
cache_request(read, {get_checked, qianfan_access_token, _}) -> true;
cache_request(write, {set, qianfan_access_token, _, _, _}) -> true;
cache_request(write, {set, qianfan_access_token, _, _, _, _, _}) -> true;
cache_request(_, _) -> false.

read_deadline() ->
    with_qianfan(50, fun(Cache) ->
        suspend_read(Cache),
        {Caller, CallerMonitor} = start_chat(),
        try
            Worker = cache_worker(Cache, read),
            WorkerMonitor = monitor(process, Worker),
            {Result, Elapsed} = chat_result(Caller),
            ?assertEqual({error, timeout}, Result),
            ?assert(Elapsed >= 40 andalso Elapsed < 250),
            await_down(Worker, WorkerMonitor),
            ?assertEqual(0, meck:num_calls(elib_req, post, '_')),
            resume_and_check_http(Cache, 0)
        after
            exit(Caller, kill),
            await_down(Caller, CallerMonitor)
        end
    end).

write_deadline() ->
    with_qianfan(50, fun(Cache) ->
        mock_http(fun() -> sys:suspend(Cache) end),
        {Caller, CallerMonitor} = start_chat(),
        try
            Worker = cache_worker(Cache, write),
            WorkerMonitor = monitor(process, Worker),
            {Result, Elapsed} = chat_result(Caller),
            ?assertEqual({error, timeout}, Result),
            ?assert(Elapsed >= 40 andalso Elapsed < 250),
            await_down(Worker, WorkerMonitor),
            ?assertEqual(1, meck:num_calls(elib_req, post, '_')),
            resume_and_check_http(Cache, 1)
        after
            exit(Caller, kill),
            await_down(Caller, CallerMonitor)
        end
    end).

resume_and_check_http(Cache, Count) ->
    ok = sys:resume(Cache),
    %% The synchronous barrier drains requests queued before the resume.
    {ok, _} = gen_server:call(Cache, get_tables),
    receive
    after 20 -> ok
    end,
    ?assertEqual(Count, meck:num_calls(elib_req, post, '_')).

caller_death() ->
    with_qianfan(5000, fun(Cache) ->
        suspend_read(Cache),
        {Caller, CallerMonitor} = start_chat(),
        Worker = cache_worker(Cache, read),
        WorkerMonitor = monitor(process, Worker),
        {links, [Bridge]} = process_info(Worker, links),
        BridgeMonitor = monitor(process, Bridge),
        exit(Caller, kill),
        await_down(Caller, CallerMonitor),
        await_down(Worker, WorkerMonitor),
        await_down(Bridge, BridgeMonitor),
        ?assertMatch(
            #{in_flight := 0}, imboy_dependency_guard:status({llm, <<"qianfan">>})
        ),
        resume_and_check_http(Cache, 0)
    end).

cache_hit() ->
    with_qianfan(1000, fun(_) ->
        ok = imboy_cache:set(qianfan_access_token, <<"test-token">>, 3600),
        mock_http(fun() -> error(unexpected_oauth) end),
        ?assertEqual(success(), chat()),
        ?assertEqual(1, meck:num_calls(elib_req, post, '_'))
    end).

cache_write_failure() ->
    with_qianfan(1000, fun(Cache) ->
        mock_http(fun() -> gen_server:stop(Cache) end),
        ?assertEqual(success(), chat()),
        ?assertEqual(false, is_process_alive(Cache)),
        ?assertEqual(2, meck:num_calls(elib_req, post, '_'))
    end).

disabled_memo() ->
    with_qianfan(infinity, fun(_) ->
        {Loader, LoaderMonitor} = memo_loader(),
        {Caller, CallerMonitor} = start_chat(),
        try
            receive
                {chat_result, Caller, _, _} -> error(legacy_memo_did_not_wait)
            after 30 -> ok
            end,
            ?assertEqual(0, meck:num_calls(elib_req, post, '_')),
            Loader ! release,
            {Result, _} = chat_result(Caller),
            ?assertEqual(success(), Result),
            ?assertEqual(1, meck:num_calls(elib_req, post, ['_', '_', '_'])),
            ?assertEqual(0, meck:num_calls(elib_req, post, ['_', '_', '_', '_']))
        after
            Loader ! release,
            exit(Caller, kill),
            await_down(Caller, CallerMonitor),
            await_down(Loader, LoaderMonitor)
        end
    end).

cold_admission() ->
    with_qianfan(1000, fun(_) ->
        Parent = self(),
        mock_http(fun() ->
            Parent ! {oauth_started, self()},
            receive
                release -> ok
            end
        end),
        {Caller, CallerMonitor} = start_chat(),
        try
            receive
                {oauth_started, Caller} -> ok
            after 500 -> error(oauth_did_not_start)
            end,
            ?assertEqual({error, {dependency_overloaded, {llm, <<"qianfan">>}}}, chat()),
            receive
                {oauth_started, _} -> error(unadmitted_oauth)
            after 0 -> ok
            end,
            Caller ! release,
            {Result, _} = chat_result(Caller),
            ?assertEqual(success(), Result),
            ?assertEqual(2, meck:num_calls(elib_req, post, '_'))
        after
            exit(Caller, kill),
            await_down(Caller, CallerMonitor)
        end
    end).
