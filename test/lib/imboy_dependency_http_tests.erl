-module(imboy_dependency_http_tests).
-include_lib("eunit/include/eunit.hrl").

http_guards_test_() ->
    [
        {Name, {timeout, 20, fun() -> pure_mock_fixture:run(Test) end}}
     || {Name, Test} <- [
            {"JPush closes a connection opened after its deadline", fun late_connection/0},
            {"push response phases share one budget and cancel the stream", fun shared_budget/0},
            {"slow chunked Gun responses obey an absolute deadline", fun slow_gun_body/0},
            {"Gun push responses have a finite body limit", fun oversized_gun_body/0},
            {"LLM providers have independent circuits", fun provider_isolation/0}
        ]
    ].

with_guard(Config, Fun) ->
    ok = application:set_env(imboy, dependency_guards, Config),
    {ok, _} = application:ensure_all_started(fuse),
    {ok, Guard} = imboy_dependency_guard:start_link(),
    unlink(Guard),
    try
        Fun()
    after
        gen_server:stop(Guard),
        application:stop(fuse),
        application:unset_env(imboy, dependency_guards),
        persistent_term:erase({imboy_dependency_guard, incarnation})
    end.

policy(Timeout) ->
    #{
        timeout_ms => Timeout,
        max_in_flight => 2,
        failure_limit => 1,
        window_ms => 1000,
        reset_ms => 10000
    }.

late_connection() ->
    with_guard(#{push_jpush => policy(30)}, fun() ->
        Conn = spawn(fun() ->
            receive
                stop -> ok
            end
        end),
        ok = meck:new(gun, [passthrough, no_link]),
        ok = meck:expect(gun, open, fun(_, _, _) ->
            timer:sleep(60),
            {ok, Conn}
        end),
        ok = meck:expect(gun, close, fun(Pid) ->
            Pid ! stop,
            ok
        end),
        try
            ?assertEqual(
                {error, timeout},
                push_provider_jpush_http:post(
                    <<"https://late.example/push">>, [], <<"{}">>
                )
            ),
            ?assertEqual(1, meck:num_calls(gun, close, [Conn])),
            ?assertEqual(0, meck:num_calls(gun, post, '_')),
            ?assertEqual(
                {error, {circuit_open, push_jpush}},
                push_provider_jpush_http:post(<<"https://late.example/push">>, [], <<"{}">>)
            ),
            ?assertEqual(1, meck:num_calls(gun, open, '_'))
        after
            meck:unload(gun),
            exit(Conn, kill)
        end
    end).

shared_budget() ->
    with_guard(#{push_jpush => policy(180)}, fun() ->
        Conn = spawn(fun() ->
            receive
                stop -> ok
            end
        end),
        Stream = make_ref(),
        ok = meck:new(gun, [passthrough, no_link]),
        ok = meck:expect(gun, open, fun(_, _, _) -> {ok, Conn} end),
        ok = meck:expect(gun, await_up, fun(_, _) -> {ok, http2} end),
        ok = meck:expect(gun, post, fun(_, _, _, _) -> Stream end),
        ok = meck:expect(gun, await, fun(_, _, Wait) ->
            case get({?MODULE, response_phase}) of
                undefined ->
                    put({?MODULE, response_phase}, body),
                    ?assert(Wait =< 180),
                    timer:sleep(100),
                    {response, nofin, 200, []};
                body ->
                    ?assert(Wait > 0 andalso Wait < 120),
                    {error, timeout}
            end
        end),
        ok = meck:expect(gun, cancel, fun(_, _) -> ok end),
        ok = meck:expect(gun, flush, fun(_) -> ok end),
        try
            ?assertEqual(
                {error, timeout},
                push_provider_jpush_http:post(
                    <<"https://budget.example/push">>, [], <<"{}">>
                )
            ),
            ?assertEqual(1, meck:num_calls(gun, cancel, [Conn, Stream]))
        after
            erase({?MODULE, response_phase}),
            meck:unload(gun),
            exit(Conn, kill)
        end
    end).

gun_transport_classification_test() ->
    lists:foreach(
        fun(Reason) -> ?assert(imboy_dependency_http:failure({error, Reason})) end,
        [
            {down, {shutdown, econnrefused}},
            {down, normal},
            {connection_error, closed},
            {stream_error, timeout}
        ]
    ),
    ?assertNot(imboy_dependency_http:failure({error, {stream_error, cancelled}})),
    ?assertNot(imboy_dependency_http:failure({error, {http_status, 429}})).

slow_gun_body() ->
    with_guard(#{push_jpush => policy(120)}, fun() ->
        with_http_server(fun slow_chunks/1, fun(Conn) ->
            Started = erlang:monotonic_time(millisecond),
            ?assertEqual({error, timeout}, guarded_body(Conn)),
            Elapsed = erlang:monotonic_time(millisecond) - Started,
            ?assert(Elapsed >= 80),
            ?assert(Elapsed < 400),
            ?assertEqual(
                {error, {circuit_open, push_jpush}},
                imboy_dependency_http:run(push_jpush, fun(_) -> unexpected_call end)
            )
        end)
    end).

oversized_gun_body() ->
    with_guard(#{push_jpush => policy(1000)}, fun() ->
        with_http_server(
            fun(Socket) ->
                Data = binary:copy(<<"x">>, 1048577),
                gen_tcp:send(Socket, [
                    <<"HTTP/1.1 200 OK\r\nContent-Length: 1048577\r\n\r\n">>, Data
                ])
            end,
            fun(Conn) ->
                ?assertEqual({error, response_too_large}, guarded_body(Conn))
            end
        )
    end).

guarded_body(Conn) ->
    imboy_dependency_http:run(push_jpush, fun(Deadline) ->
        Stream = gun:post(Conn, <<"/push">>, [], <<>>),
        try
            {response, nofin, 200, _} = gun:await(
                Conn, Stream, imboy_dependency_http:timeout(Deadline, 1000)
            ),
            imboy_dependency_http:await_body(Conn, Stream, Deadline, 1000)
        after
            gun:cancel(Conn, Stream),
            gun:flush(Stream)
        end
    end).

with_http_server(Respond, Test) ->
    {ok, Listener} = gen_tcp:listen(0, [binary, {active, false}, {ip, {127, 0, 0, 1}}]),
    {ok, {_, Port}} = inet:sockname(Listener),
    Server = spawn(fun() ->
        {ok, Socket} = gen_tcp:accept(Listener, 2000),
        try
            {ok, _} = gen_tcp:recv(Socket, 0, 2000),
            Respond(Socket)
        after
            gen_tcp:close(Socket)
        end
    end),
    {ok, _} = application:ensure_all_started(gun),
    {ok, Conn} = gun:open({127, 0, 0, 1}, Port, #{
        transport => tcp, protocols => [http], retry => 0
    }),
    try
        {ok, http} = gun:await_up(Conn, 2000),
        Test(Conn)
    after
        gun:close(Conn),
        exit(Server, kill),
        gen_tcp:close(Listener)
    end.

slow_chunks(Socket) ->
    ok = gen_tcp:send(Socket, <<"HTTP/1.1 200 OK\r\nTransfer-Encoding: chunked\r\n\r\n">>),
    slow_chunks(Socket, 40).

slow_chunks(Socket, 0) ->
    gen_tcp:send(Socket, <<"0\r\n\r\n">>);
slow_chunks(Socket, N) ->
    timer:sleep(15),
    case gen_tcp:send(Socket, <<"1\r\nx\r\n">>) of
        ok -> slow_chunks(Socket, N - 1);
        {error, _} -> ok
    end.

provider_isolation() ->
    A = {llm, <<"a">>},
    B = {llm, <<"b">>},
    with_guard(#{A => policy(1000), B => policy(1000)}, fun() ->
        ok = meck:new(elib_req, [passthrough, no_link]),
        ok = meck:expect(elib_req, post, fun(Url, _, _, Timeout) ->
            ?assert(Timeout > 0 andalso Timeout =< 1000),
            case Url of
                <<"https://a.example/chat/completions">> ->
                    {error, 503, #{}};
                <<"https://b.example/chat/completions">> ->
                    {ok, #{<<"choices">> => [#{<<"message">> => #{<<"content">> => <<"ok">>}}]}}
            end
        end),
        Base = #{api_key => <<"test-only">>, model => <<"test">>},
        Messages = [#{<<"role">> => <<"user">>, <<"content">> => <<"hi">>}],
        OptsA = Base#{base_url => <<"https://a.example">>, dependency_guard => A},
        OptsB = Base#{base_url => <<"https://b.example">>, dependency_guard => B},
        try
            ?assertEqual({error, {503, #{}}}, imboy_llm_openai:chat(1, Messages, OptsA)),
            ?assertEqual({error, {circuit_open, A}}, imboy_llm_openai:chat(1, Messages, OptsA)),
            ?assertEqual(
                {ok, #{<<"result">> => <<"ok">>}},
                imboy_llm_openai:chat(1, Messages, OptsB)
            ),
            ?assertEqual(2, meck:num_calls(elib_req, post, '_'))
        after
            meck:unload(elib_req)
        end
    end).
