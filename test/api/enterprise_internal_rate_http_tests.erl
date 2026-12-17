%% enterprise_internal_rate_http_tests
%% Q08 / AC19-4.3 — 429 rate_limited + Retry-After 的真 HTTP 正反例。
%%
%% 背景（Q08 调查 §1 AC19-4.3 缺口）：限流此前只有单元层覆盖
%% （enterprise_internal_rate_tests 的 fail-closed 语义 + enterprise_internal_pg_tests
%% 的 take_retry_after 一次性取值），没有任何**真 HTTP 触达 429** 的用例。
%% R10（IMBOY_Internal_API_ROOT）清理：internal 面凭证域只剩 ibs_ 系统凭据；
%% 本套件改用 intbe02_sso_support 的系统凭据 + 组织绑定真 HTTP：
%%   1) 第 1 次放行（200，自检载荷含 integration_system_id/organization_id）；
%%   2) 第 2 次 429 + 信封 error.code = rate_limited；
%%   3) Retry-After 头存在、为整数秒且 >= 1（rate_gate 的 ceil+下限 1s 语义）；
%%   4) 限流窗口内第 3 次仍 429（持续拒绝，非一次性）；
%%   5) 另一（system, org）桶同刻不受牵连（桶键为认证产物双维）。
%%
%% 配置恢复：用例结束恢复 setup_all 注入的原始限流值（10000/min），避免
%% 同 VM 后续套件被 1/min 策略影响；配置更新保留已有计数，不重建 scope。
-module(enterprise_internal_rate_http_tests).

-include_lib("eunit/include/eunit.hrl").

-define(SAVED_RATES, #{internal_read => 10000, internal_write => 10000, internal_sso => 10000}).
-define(SYS_ID, 995901).
-define(ORG_B, 995102).
-define(OTHER_EXT_ORG, <<"r10-rate-other-org">>).

rate_http_test_() ->
    {timeout, 90,
        {setup, fun intbe02_sso_support:setup_all/0, fun teardown_marker/1, fun(
            S
        ) ->
            {timeout, 90, fun() -> run(S) end}
        end}}.

run(#{conn := C} = S) ->
    %% 同一集成系统绑定第二个组织，构成同 system 不同 org 的独立限流桶。
    ok = intbe02_http_support:sql_exec(
        C,
        <<
            "INSERT INTO enterprise_integration_org_binding"
            " (system_id, external_organization_id, organization_id, enabled)"
            " VALUES ($1,$2,$3,true)"
            " ON CONFLICT (system_id, external_organization_id) DO NOTHING"
        >>,
        [?SYS_ID, ?OTHER_EXT_ORG, ?ORG_B]
    ),
    try
        application:set_env(imboy, enterprise_internal_rate_limits, #{
            internal_read => 1, internal_write => 1, internal_sso => 1
        }),
        first_request_passes(S),
        second_request_429_with_retry_after(S),
        third_request_still_limited(S),
        other_scope_not_affected(S),
        io:format("Q08_RATE_HTTP_RESULT=ok~n")
    after
        application:set_env(imboy, enterprise_internal_rate_limits, ?SAVED_RATES)
    end.

first_request_passes(S) ->
    R = get_application(S, #{}),
    ?assertEqual(200, maps:get(status, R), first_request),
    Json = jsone:decode(maps:get(body, R)),
    ?assertEqual(?SYS_ID, maps:get(<<"integration_system_id">>, Json)),
    ?assertEqual(995101, maps:get(<<"organization_id">>, Json)),
    ?assertEqual(<<"hmac">>, maps:get(<<"authentication">>, Json)).

second_request_429_with_retry_after(S) ->
    R = get_application(S, #{}),
    ?assertEqual(429, maps:get(status, R), second_request),
    Json = jsone:decode(maps:get(body, R)),
    ?assertEqual(
        <<"rate_limited">>, maps:get(<<"code">>, maps:get(<<"error">>, Json)), second_request
    ),
    RetryAfter = intbe02_http_support:json_header_val(R, <<"retry-after">>),
    ?assert(is_binary(RetryAfter), "429 必须携带 Retry-After 头"),
    Seconds = binary_to_integer(RetryAfter),
    ?assert(is_integer(Seconds) andalso Seconds >= 1, "Retry-After 必须是 >=1 的整秒").

third_request_still_limited(S) ->
    R = get_application(S, #{}),
    ?assertEqual(429, maps:get(status, R), third_request),
    ?assert(is_binary(intbe02_http_support:json_header_val(R, <<"retry-after">>))).

%% 桶键 = (source_id, organization_id)：同系统绑定的另一组织不受影响。
other_scope_not_affected(S) ->
    R = get_application(S, #{
        <<"x-imboy-organization">> => ?OTHER_EXT_ORG
    }),
    ?assertEqual(200, maps:get(status, R), other_org_scope),
    Json = jsone:decode(maps:get(body, R)),
    ?assertEqual(?ORG_B, maps:get(<<"organization_id">>, Json)).

get_application(S, Extra) ->
    Sso = maps:get(sso, S),
    Headers = maps:merge(
        intbe02_sso_support:sys_headers(S), Extra
    ),
    intbe02_http_support:http(
        maps:get(port, S),
        <<"GET">>,
        <<"/api/internal/v1/application">>,
        #{},
        Headers
    ).

%% This fixture owns its disposable marker; release it even if HTTP cleanup fails.
teardown_marker(State) ->
    try
        intbe02_sso_support:teardown_all(State)
    after
        inttest_marker_db:release(State)
    end.
