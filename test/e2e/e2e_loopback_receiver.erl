%% e2e_loopback_receiver — E2E webhook 回环接收 mock（RUN01 E2EINFRA）。
%%
%% 职责（E2E09 重试腿 + 主链投递观测；监听 127.0.0.1:27390）：
%%   * 记录投递信封（method/path/headers/body/到达时刻）到 ETS（真到达语义）
%%   * 可注入失败/超时场景供重试腿：
%%     - ok            ：恒 200（清场景）
%%     - {fail_n, N}   ：接下来 N 次响应 500，其后回 200
%%     - {delay_ms, Ms}：每次响应前延迟 Ms（超时腿；driver 默认 15s 窗）
%%   * inets httpd 标准自定义模块（do/1；零新增依赖）
%%   * backend 仓 test/ 侧，不触产品码；生命周期归 E2E 车道（起栈卡）管理
-module(e2e_loopback_receiver).

-export([
    start/0,
    start/1,
    stop/0,
    port/0,
    deliveries/0,
    delivery_count/0,
    inject/1,
    reset/0,
    do/1
]).

-include_lib("inets/include/httpd.hrl").

-define(TAB, e2e_loopback_deliveries).
-define(SCEN, e2e_loopback_scenario).
-define(DEFAULT_PORT, 27390).
-define(LISTENER_KEY, {e2e_loopback_receiver, httpd_pid}).

%% @doc 缺省 27390 起。
start() ->
    start(#{}).

start(Opts) ->
    Port = maps:get(port, Opts, ?DEFAULT_PORT),
    fresh_tables(),
    Spec = [
        {port, Port},
        {bind_address, "127.0.0.1"},
        {profile, interactive},
        {server_name, "e2e_loopback_receiver"},
        {max_sessions, 16},
        {accept, {1, 64}},
        {modules, [?MODULE]}
    ],
    case inets:start() of
        ok -> ok;
        {error, already_started} -> ok
    end,
    case httpd:start_link(Spec) of
        {ok, Pid} ->
            persistent_term:put(?LISTENER_KEY, Pid),
            {ok, #{port => Port, pid => Pid}};
        {error, Reason} ->
            {error, Reason}
    end.

stop() ->
    case persistent_term:get(?LISTENER_KEY, undefined) of
        undefined ->
            ok;
        Pid ->
            ok = httpd:stop(Pid),
            persistent_term:erase(?LISTENER_KEY),
            try
                ets:delete(?TAB)
            catch
                _:_ -> ok
            end,
            try
                ets:delete(?SCEN)
            catch
                _:_ -> ok
            end,
            ok
    end.

port() ->
    ?DEFAULT_PORT.

%% @doc 投递信封（到达序）：#{seq, at_ms, method, path, headers, body}。
deliveries() ->
    case ets:info(?TAB) of
        undefined ->
            [];
        _ ->
            [{seq, Last}] = ets:lookup(?TAB, seq),
            [ets:lookup_element(?TAB, K, 2) || K <- lists:seq(0, erlang:max(Last - 1, 0))]
    end.

delivery_count() ->
    length(deliveries()).

%% @doc 注入场景：ok | {fail_n, N} | {delay_ms, Ms}。
inject(Scenario) ->
    ets:insert(?SCEN, {scenario, Scenario}),
    ok.

reset() ->
    inject(ok),
    ets:delete_all_objects(?TAB),
    ets:insert(?TAB, {seq, 0}),
    ok.

%%%===================================================================
%%% httpd do/1 回调：记录 → 按场景回码
%%%===================================================================

do(#mod{method = Method, request_uri = Uri, parsed_header = Headers} = Mod) ->
    record_delivery(Method, Uri, Headers, Mod#mod.entity_body),
    Head = [{content_type, "application/json"}],
    case take_scenario() of
        ok ->
            {proceed, [{response, {response, Head, <<"{\"ok\":true}">>}}]};
        {fail_n, N} when N =< 1 ->
            ets:insert(?SCEN, {scenario, ok}),
            {proceed, [{response, {response, Head, <<"{\"ok\":false}">>}}]};
        {fail_n, N} ->
            ets:insert(?SCEN, {scenario, {fail_n, N - 1}}),
            {proceed, [{response, {500, <<"server error">>}}]};
        {delay_ms, Ms} ->
            timer:sleep(Ms),
            {proceed, [{response, {response, Head, <<"{\"ok\":true}">>}}]}
    end.

%%%===================================================================
%%% Internal
%%%===================================================================

fresh_tables() ->
    try
        ets:delete(?TAB)
    catch
        _:_ -> ok
    end,
    try
        ets:delete(?SCEN)
    catch
        _:_ -> ok
    end,
    ets:new(?TAB, [named_table, public, set]),
    ets:new(?SCEN, [named_table, public, set]),
    ets:insert(?SCEN, {scenario, ok}),
    ets:insert(?TAB, {seq, 0}),
    ok.

record_delivery(Method, Uri, Headers, Body) ->
    [{seq, N}] = ets:lookup(?TAB, seq),
    ets:insert(?TAB, {seq, N + 1}),
    Delivery = #{
        seq => N,
        at_ms => erlang:system_time(millisecond),
        method => Method,
        path => Uri,
        headers => Headers,
        body => Body
    },
    ets:insert(?TAB, {N, Delivery}).

take_scenario() ->
    case ets:info(?SCEN) of
        undefined -> ok;
        _ -> ets:lookup_element(?SCEN, scenario, 2)
    end.
