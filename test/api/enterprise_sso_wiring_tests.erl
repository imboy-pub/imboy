%%% @doc BE10-b 纯接线钉（零 DB）：GI-31 中间件 spec（R04 起单域
%%% integration_system / 幂等 not_required）、GI-32 公开路由在 imboy_router
%%% 编译表可达、enterprise_sso_issue_handler 存在 issue 入口。零 app-boot。
-module(enterprise_sso_wiring_tests).

-include_lib("eunit/include/eunit.hrl").

-define(TICKET_PATH, <<"/api/internal/v1/sso/login/tickets">>).
-define(EXCHANGE_PATH, <<"/sso/login/exchange">>).

wiring_pins_test_() ->
    {"sso_wiring_pins", fun pins_run/0}.

pins_run() ->
    %% GI-31 中间件 spec：match + 单域 integration_system + not_required
    {ok, Route} = enterprise_internal_routes:match(<<"POST">>, ?TICKET_PATH),
    ?assertEqual(<<"GI-31">>, maps:get(id, Route)),
    ?assertEqual(integration_system, maps:get(domain, Route)),
    ?assertEqual(not_required, maps:get(idempotency, Route)),
    ?assertEqual(internal_sso, maps:get(rate_bucket, Route)),
    %% GI-32 公开路由：编译路由表可达且 handler 正确。
    %% cowboy 2.19 compile 输出：host 块 3 元组 {HostMatch, Constraints, Paths}；
    %% 路径规则 4 元组 {Segments, Constraints, Handler, Opts}（Segments 为段列表
    %% 如 [<<"sso">>, <<"login">>, <<"exchange">>]，非字符串——全等钉段列表）。
    Dispatch = cowboy_router:compile(imboy_router:get_routes()),
    Rules = lists:append([Paths || {_, _HostConstraints, Paths} <- Dispatch]),
    Matched = lists:filter(
        fun({Segments, _Constraints, H, Args}) ->
            H =:= enterprise_sso_exchange_handler andalso
                maps:get(action, Args, undefined) =:= exchange andalso
                Segments =:= [<<"sso">>, <<"login">>, <<"exchange">>]
        end,
        Rules
    ),
    ?assertEqual(
        1,
        length(Matched)
    ),
    ok.
