%% e2e_loopback_receiver — E2E webhook 回环接收 mock（RUN01 E2EINFRA③）。
%%
%% 职责（E2E09 重试腿 + 主链投递观测；监听 127.0.0.1:27390）：
%%   * gen_tcp accept 环（无 httpd/inets 依赖——栈 VM 曾现 httpd code path
%%     undef；本实现只依赖 kernel/stdlib）
%%   * 记录投递信封（method/path/headers/body/at_ms 到达序）到 ETS
%%   * 场景注入：ok | {fail_n, N}（N 次 500 后回 200）| {delay_ms, Ms}
%%   * backend 仓 test/ 侧；生命周期归 E2E 车道管理
-module(e2e_loopback_receiver).

-export([start/0, start/1, stop/0, deliveries/0, delivery_count/0, inject/1, reset/0]).

-define(TAB, e2e_loopback_deliveries).
-define(SCEN, e2e_loopback_scenario).
-define(DEFAULT_PORT, 27390).

start() ->
    start(#{}).

start(Opts) ->
    Port = maps:get(port, Opts, ?DEFAULT_PORT),
    fresh_tables(),
    Parent = self(),
    Listener =
        spawn_link(fun() ->
            {ok, L} = gen_tcp:listen(
                Port, [
                    binary,
                    {packet, raw},
                    {active, false},
                    {reuseaddr, true},
                    {ip, {127, 0, 0, 1}}
                ]
            ),
            Parent ! {listener_ready, self()},
            accept_loop(L, Parent)
        end),
    receive
        {listener_ready, Listener} -> ok;
        {'EXIT', Listener, Reason} -> erlang:error({listener_exit, Reason})
    after 5000 ->
        exit(Listener, kill),
        erlang:error(listener_timeout)
    end,
    persistent_term:put({?MODULE, listener}, Listener),
    {ok, #{port => Port, listener => Listener}}.

stop() ->
    case persistent_term:get({?MODULE, listener}, undefined) of
        undefined ->
            ok;
        Pid ->
            unlink(Pid),
            catch exit(Pid, kill),
            persistent_term:erase({?MODULE, listener}),
            catch ets:delete(?TAB),
            catch ets:delete(?SCEN),
            ok
    end.

deliveries() ->
    case ets:info(?TAB) of
        undefined ->
            [];
        _ ->
            [{seq, Last}] = ets:lookup(?TAB, seq),
            case Last of
                0 -> [];
                _ -> [ets:lookup_element(?TAB, K, 2) || K <- lists:seq(0, Last - 1)]
            end
    end.

delivery_count() ->
    length(deliveries()).

inject(Scenario) ->
    ets:insert(?SCEN, {scenario, Scenario}),
    ok.

reset() ->
    inject(ok),
    ets:delete_all_objects(?TAB),
    ets:insert(?TAB, {seq, 0}),
    ok.

%%%===================================================================
%%% Internal
%%%===================================================================

accept_loop(L, Parent) ->
    case gen_tcp:accept(L) of
        {ok, Sock} ->
            Handler = spawn_link(fun() -> conn_loop(Sock, Parent) end),
            gen_tcp:controlling_process(Sock, Handler),
            accept_loop(L, Parent);
        {error, closed} ->
            ok;
        {error, _} ->
            accept_loop(L, Parent)
    end.

conn_loop(Sock, _Parent) ->
    process_flag(trap_exit, true),
    case gen_tcp:recv(Sock, 0, 15000) of
        {ok, Head0} ->
            case binary:split(Head0, <<"\r\n\r\n">>) of
                [Head, Body0] ->
                    serve(Head, Body0, Sock);
                [HeadOnly] ->
                    %% 头已到、体未尽：按 content-length 读完
                    Len = content_length(HeadOnly),
                    {ok, Body0} = gen_tcp:recv(Sock, Len, 15000),
                    serve(HeadOnly, Body0, Sock)
            end;
        {error, closed} ->
            ok
    end.

serve(Head, Body, Sock) ->
    [StatusLine | HeaderLines] = binary:split(Head, <<"\r\n">>, [global]),
    [Method, Path | _] = binary:split(StatusLine, <<" ">>, [global]),
    record_delivery(Method, Path, HeaderLines, Body),
    Code =
        case take_scenario() of
            ok ->
                200;
            {fail_n, 1} ->
                ets:insert(?SCEN, {scenario, ok}),
                500;
            {fail_n, N} ->
                ets:insert(?SCEN, {scenario, {fail_n, N - 1}}),
                500;
            {delay_ms, Ms} ->
                timer:sleep(Ms),
                200
        end,
    RespBody =
        case Code of
            200 -> <<"{\"ok\":true}">>;
            _ -> <<"{\"ok\":false}">>
        end,
    gen_tcp:send(
        Sock,
        iolist_to_binary([
            <<"HTTP/1.1 ">>,
            integer_to_binary(Code),
            <<" OK\r\n">>,
            <<"content-type: application/json\r\n">>,
            <<"content-length: ">>,
            integer_to_binary(byte_size(RespBody)),
            <<"\r\n">>,
            <<"connection: close\r\n\r\n">>,
            RespBody
        ])
    ),
    gen_tcp:close(Sock),
    ok.

content_length(Head) ->
    case re:run(Head, "content-length: (\\d+)", [{capture, [1], binary}]) of
        {match, [V]} -> binary_to_integer(V);
        _ -> 0
    end.

record_delivery(Method, Path, HeaderLines, Body) ->
    [{seq, N}] = ets:lookup(?TAB, seq),
    ets:insert(?TAB, {seq, N + 1}),
    ets:insert(
        ?TAB,
        {N, #{
            seq => N,
            at_ms => erlang:system_time(millisecond),
            method => Method,
            path => Path,
            headers => HeaderLines,
            body => Body
        }}
    ).

take_scenario() ->
    case ets:info(?SCEN) of
        undefined -> ok;
        _ -> ets:lookup_element(?SCEN, scenario, 2)
    end.

fresh_tables() ->
    catch ets:delete(?TAB),
    catch ets:delete(?SCEN),
    ets:new(?TAB, [named_table, public, set]),
    ets:new(?SCEN, [named_table, public, set]),
    ets:insert(?SCEN, {scenario, ok}),
    ets:insert(?TAB, {seq, 0}),
    ok.
