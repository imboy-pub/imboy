%%% @doc P08a：INT-45..48 directory source 读族（organizations/departments/
%%% persons/memberships）参数级真实 HTTP 集成测试（A1-d 缺口四 op 矩阵 0）。
%%%
%%% 断言基准 = handler/logic 实际行为（enterprise_directory_handler +
%%% enterprise_directory_source_read_logic + enterprise_directory_member_logic）：
%%%  * INT-45（幂等 not_required）：valid → 200 空页形（App 域 org=0 全量
%%%    语义，harness 无 source 种子行）+ **Cache-Control: no-store 头**；
%%%    page_size **字符串形态** ^[1-9][0-9]*$（"0"/"abc" → 400，非整数
%%%    parse 路径）；未知 query 键 → 400；**重复同名 query 键 → 400**；
%%%    垃圾 cursor → 400；
%%%  * INT-46：external_organization_id 必填（缺 → 400）；status 枚举
%%%    active/removed（bogus → 400）；page_size "0" → 400；
%%%  * INT-47：external_organization_id 必填；source_status/membership_status
%%%    枚举 active/removed；projection_status 枚举 unlinked/pending/
%%%    projected/removed/retired（bogus → 400）；
%%%  * INT-48：external_organization_id+external_user_id 双必填（缺 → 400）；
%%%    未知目标 → 404 resource_not_found。
%%%
%%% 载体：R07 腿迁移 sso 系统腿（intapi-sso-ext-org）；source 行集空=合法正例形态。
%%% 执行：`IMBOYENV=test INTBE02_INTTEST_PG_USER=.. INTBE02_INTTEST_PG_PASSWORD=..
%%% make eunit t=enterprise_directory_source_read_param_http_tests`。
-module(enterprise_directory_source_read_param_http_tests).

-include_lib("eunit/include/eunit.hrl").

-define(P_ORGS, <<"/api/internal/v1/directory/organizations">>).
-define(P_DEPTS, <<"/api/internal/v1/directory/departments">>).
-define(P_PERSONS, <<"/api/internal/v1/directory/persons">>).
-define(P_MEMBERS, <<"/api/internal/v1/directory/memberships">>).

%%%===================================================================
%%% Suite
%%%===================================================================

directory_source_read_matrix_test_() ->
    {timeout, 900, {setup, fun setup/0, fun teardown/1, fun build_cases/1}}.

setup() ->
    %% R07 腿迁移（IMBOY_Internal_API_ROOT）：App 凭证腿已删 → sso 系统腿
    intbe02_sso_support:setup_all().

teardown(State) ->
    intbe02_http_support:teardown_all(State).

build_cases(State) ->
    ok = intbe02_http_support:cover(<<"INT-45">>, State),
    ok = intbe02_http_support:cover(<<"INT-46">>, State),
    ok = intbe02_http_support:cover(<<"INT-47">>, State),
    ok = intbe02_http_support:cover(<<"INT-48">>, State),
    [
        %% ---- INT-45 organizations ----
        {<<"INT-45-PARAM-001 valid -> 200 empty page + no-store header">>, fun() ->
            t45_valid(State)
        end},
        {<<"INT-45-PARAM-002 page_size \"0\" -> 400 (string shape)">>, fun() ->
            t45_ps_zero(State)
        end},
        {<<"INT-45-PARAM-003 page_size \"abc\" -> 400">>, fun() ->
            t45_ps_abc(State)
        end},
        {<<"INT-45-PARAM-004 unknown query key -> 400">>, fun() ->
            t45_unknown_qs(State)
        end},
        {<<"INT-45-PARAM-005 duplicate query key -> 400">>, fun() ->
            t45_dup_qs(State)
        end},
        {<<"INT-45-PARAM-006 garbage cursor -> 400">>, fun() ->
            t45_bad_cursor(State)
        end},

        %% ---- INT-46 departments ----
        {<<"INT-46-PARAM-001 unknown external org -> 404 (resource locator)">>, fun() ->
            t46_valid(State)
        end},
        {<<"INT-46-PARAM-002 missing external_organization_id -> 400">>, fun() ->
            t46_missing_org(State)
        end},
        {<<"INT-46-PARAM-003 status bogus -> 400">>, fun() ->
            t46_bad_status(State)
        end},
        {<<"INT-46-PARAM-004 unknown ext org + status=removed -> 404">>, fun() ->
            t46_status_removed(State)
        end},
        {<<"INT-46-PARAM-005 page_size \"0\" -> 400">>, fun() ->
            t46_ps_zero(State)
        end},

        %% ---- INT-47 persons ----
        {<<"INT-47-PARAM-001 unknown external org -> 404 (resource locator)">>, fun() ->
            t47_valid(State)
        end},
        {<<"INT-47-PARAM-002 missing external_organization_id -> 400">>, fun() ->
            t47_missing_org(State)
        end},
        {<<"INT-47-PARAM-003 source_status bogus -> 400">>, fun() ->
            t47_bad_source_status(State)
        end},
        {<<"INT-47-PARAM-004 projection_status bogus -> 400">>, fun() ->
            t47_bad_projection(State)
        end},
        {<<"INT-47-PARAM-005 unknown ext org + projection filter -> 404">>, fun() ->
            t47_projection_ok(State)
        end},

        %% ---- INT-48 memberships ----
        {<<"INT-48-PARAM-001 missing external_organization_id -> 400">>, fun() ->
            t48_missing_org(State)
        end},
        {<<"INT-48-PARAM-002 missing external_user_id -> 400">>, fun() ->
            t48_missing_user(State)
        end},
        {<<"INT-48-PARAM-003 unknown target -> 404 resource_not_found">>, fun() ->
            t48_unknown(State)
        end},
        {<<"INT-48-PARAM-004 unknown query key -> 400">>, fun() ->
            t48_unknown_qs(State)
        end}
    ].

%%%===================================================================
%%% INT-45
%%%===================================================================

t45_valid(State) ->
    R = get_qs(State, ?P_ORGS, <<"">>),
    ?assertEqual(200, maps:get(status, R), {case_id, <<"INT-45-PARAM-001">>, r, R}),
    Json = json(R),
    lists:foreach(
        fun(Key) -> ?assert(maps:is_key(Key, Json), {field_missing, Key}) end,
        [<<"items">>, <<"page_size">>, <<"has_more">>, <<"next_cursor">>]
    ),
    ?assertEqual(50, maps:get(<<"page_size">>, Json)),
    Headers = maps:get(headers, R),
    ?assertEqual(<<"no-store">>, maps:get(<<"cache-control">>, Headers), {hdr, Headers}),
    ok.

t45_ps_zero(State) ->
    %% 字符串形态校验（^[1-9][0-9]*$）："0" 不合法
    R = get_qs(State, ?P_ORGS, <<"?page_size=0">>),
    ?assertEqual(400, maps:get(status, R), {case_id, <<"INT-45-PARAM-002">>, r, R}),
    ?assertEqual(<<"invalid_request">>, error_code(R)),
    ok.

t45_ps_abc(State) ->
    R = get_qs(State, ?P_ORGS, <<"?page_size=abc">>),
    ?assertEqual(400, maps:get(status, R), {case_id, <<"INT-45-PARAM-003">>, r, R}),
    ?assertEqual(<<"invalid_request">>, error_code(R)),
    ok.

t45_unknown_qs(State) ->
    R = get_qs(State, ?P_ORGS, <<"?foo=1">>),
    ?assertEqual(400, maps:get(status, R), {case_id, <<"INT-45-PARAM-004">>, r, R}),
    ?assertEqual(<<"invalid_request">>, error_code(R)),
    ok.

t45_dup_qs(State) ->
    %% 重复同名 query 参数 → 400（handler parse_qs 折叠检测）
    R = get_qs(State, ?P_ORGS, <<"?page_size=1&page_size=2">>),
    ?assertEqual(400, maps:get(status, R), {case_id, <<"INT-45-PARAM-005">>, r, R}),
    ?assertEqual(<<"invalid_request">>, error_code(R)),
    ok.

t45_bad_cursor(State) ->
    R = get_qs(State, ?P_ORGS, <<"?cursor=garbage-cursor-not-signed">>),
    ?assertEqual(400, maps:get(status, R), {case_id, <<"INT-45-PARAM-006">>, r, R}),
    ?assertEqual(<<"invalid_request">>, error_code(R)),
    ok.

%%%===================================================================
%%% INT-46
%%%===================================================================

%% 真值（r1 HTTP 实证）：external_organization_id 为资源定位（source 表
%% 无行 → 404 而非空页；正例留给 P08b sync 卡读后验）
t46_valid(State) ->
    R = get_qs(State, ?P_DEPTS, <<"?external_organization_id=intapi-sso-ext-org">>),
    ?assertEqual(404, maps:get(status, R), {case_id, <<"INT-46-PARAM-001">>, r, R}),
    ?assertEqual(<<"resource_not_found">>, error_code(R)),
    ok.

t46_missing_org(State) ->
    R = get_qs(State, ?P_DEPTS, <<"">>),
    ?assertEqual(400, maps:get(status, R), {case_id, <<"INT-46-PARAM-002">>, r, R}),
    ?assertEqual(<<"invalid_request">>, error_code(R)),
    ok.

t46_bad_status(State) ->
    Qs = <<"?external_organization_id=intapi-sso-ext-org&status=bogus">>,
    R = get_qs(State, ?P_DEPTS, Qs),
    ?assertEqual(400, maps:get(status, R), {case_id, <<"INT-46-PARAM-003">>, r, R}),
    ?assertEqual(<<"invalid_request">>, error_code(R)),
    ok.

t46_status_removed(State) ->
    Qs = <<"?external_organization_id=intapi-sso-ext-org&status=removed">>,
    R = get_qs(State, ?P_DEPTS, Qs),
    ?assertEqual(404, maps:get(status, R), {case_id, <<"INT-46-PARAM-004">>, r, R}),
    ok.

t46_ps_zero(State) ->
    Qs = <<"?external_organization_id=intapi-sso-ext-org&page_size=0">>,
    R = get_qs(State, ?P_DEPTS, Qs),
    ?assertEqual(400, maps:get(status, R), {case_id, <<"INT-46-PARAM-005">>, r, R}),
    ?assertEqual(<<"invalid_request">>, error_code(R)),
    ok.

%%%===================================================================
%%% INT-47
%%%===================================================================

t47_valid(State) ->
    R = get_qs(State, ?P_PERSONS, <<"?external_organization_id=intapi-sso-ext-org">>),
    ?assertEqual(404, maps:get(status, R), {case_id, <<"INT-47-PARAM-001">>, r, R}),
    ?assertEqual(<<"resource_not_found">>, error_code(R)),
    ok.

t47_missing_org(State) ->
    R = get_qs(State, ?P_PERSONS, <<"">>),
    ?assertEqual(400, maps:get(status, R), {case_id, <<"INT-47-PARAM-002">>, r, R}),
    ?assertEqual(<<"invalid_request">>, error_code(R)),
    ok.

t47_bad_source_status(State) ->
    Qs = <<"?external_organization_id=intapi-sso-ext-org&source_status=bogus">>,
    R = get_qs(State, ?P_PERSONS, Qs),
    ?assertEqual(400, maps:get(status, R), {case_id, <<"INT-47-PARAM-003">>, r, R}),
    ?assertEqual(<<"invalid_request">>, error_code(R)),
    ok.

t47_bad_projection(State) ->
    Qs = <<"?external_organization_id=intapi-sso-ext-org&projection_status=bogus">>,
    R = get_qs(State, ?P_PERSONS, Qs),
    ?assertEqual(400, maps:get(status, R), {case_id, <<"INT-47-PARAM-004">>, r, R}),
    ?assertEqual(<<"invalid_request">>, error_code(R)),
    ok.

t47_projection_ok(State) ->
    Qs = <<"?external_organization_id=intapi-sso-ext-org&projection_status=projected">>,
    R = get_qs(State, ?P_PERSONS, Qs),
    ?assertEqual(404, maps:get(status, R), {case_id, <<"INT-47-PARAM-005">>, r, R}),
    ok.

%%%===================================================================
%%% INT-48
%%%===================================================================

t48_missing_org(State) ->
    R = get_qs(State, ?P_MEMBERS, <<"?external_user_id=ext-u-1">>),
    ?assertEqual(400, maps:get(status, R), {case_id, <<"INT-48-PARAM-001">>, r, R}),
    ?assertEqual(<<"invalid_request">>, error_code(R)),
    ok.

t48_missing_user(State) ->
    R = get_qs(State, ?P_MEMBERS, <<"?external_organization_id=intapi-sso-ext-org">>),
    ?assertEqual(400, maps:get(status, R), {case_id, <<"INT-48-PARAM-002">>, r, R}),
    ?assertEqual(<<"invalid_request">>, error_code(R)),
    ok.

t48_unknown(State) ->
    Qs = <<"?external_organization_id=intapi-sso-ext-org&external_user_id=nobody-x">>,
    R = get_qs(State, ?P_MEMBERS, Qs),
    ?assertEqual(404, maps:get(status, R), {case_id, <<"INT-48-PARAM-003">>, r, R}),
    ?assertEqual(<<"resource_not_found">>, error_code(R)),
    ok.

t48_unknown_qs(State) ->
    Qs = <<"?external_organization_id=o&external_user_id=u&foo=1">>,
    R = get_qs(State, ?P_MEMBERS, Qs),
    ?assertEqual(400, maps:get(status, R), {case_id, <<"INT-48-PARAM-004">>, r, R}),
    ?assertEqual(<<"invalid_request">>, error_code(R)),
    ok.

%%%===================================================================
%%% Helpers
%%%===================================================================

get_qs(State, Path, Qs) ->
    Headers = intbe02_sso_support:sys_headers(State),
    intbe02_http_support:http(
        maps:get(port, State), <<"GET">>, <<Path/binary, Qs/binary>>, #{}, Headers
    ).

error_code(R) ->
    Error = maps:get(<<"error">>, jsone:decode(maps:get(body, R))),
    maps:get(<<"code">>, Error).

json(R) ->
    jsone:decode(maps:get(body, R)).
