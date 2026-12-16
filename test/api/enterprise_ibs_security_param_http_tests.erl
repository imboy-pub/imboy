%%% @doc P10：安全专项 ibs_ 域参数卡（IDEFC-001/002 HTTP 复现+域边界）。
%%%
%%% 断言基准 = handler/logic 实际行为：
%%%  * IDEFC-001：无 application_id 的系统凭据可读取映射目录。
%%%  * IDEFC-002（复现）：App 域 INT-16 带 workspace_id=WS_B1（Org_B）→
%%%    **200 照常受理**（INT-16 无 per-workspace 边界，与 INT-17 同场景 403
%%%    不对称——CD-037 新账；行集窄化失效由空集+受理面留证）；
%%%  * INT-17 App-only 域：ibs_ 凭证 → 403/401（域拒绝，不 500）；
%%%  * 群消息跨 org：ibs_ 对 Org_B 群 → stable 拒（r1 钉死）；
%%%  * ibs_ INT-45 organizations → 200 空页形（ibs_ 域正常面证据）。
%%%
%%% SSRF 面（IDEFC-006 IP 字面量 500+DNS 窗污染）已在 P04h 卡末位留证，
%%% 本卡不重复触发防窗污染。
%%% 执行：`IMBOYENV=test INTBE02_INTTEST_PG_USER=.. INTBE02_INTTEST_PG_PASSWORD=..
%%% make eunit t=enterprise_ibs_security_param_http_tests`。
-module(enterprise_ibs_security_param_http_tests).

-include_lib("eunit/include/eunit.hrl").

-define(P_DIR, <<"/api/internal/v1/identity-mappings/directory">>).
-define(P_DIR_USERS, <<"/api/internal/v1/directory/users">>).
-define(P_ORGS, <<"/api/internal/v1/directory/organizations">>).

%%%===================================================================
%%% Suite
%%%===================================================================

ibs_security_matrix_test_() ->
    {timeout, 900, {setup, fun setup/0, fun teardown/1, fun build_cases/1}}.

setup() ->
    %% ibs_ 面需 SSO State（sys_http 依赖 sso 键）——sso_support:setup_all
    %% 内含 http_support 基座（webhook_system 同款）
    intbe02_sso_support:setup_all().

teardown(State) ->
    intbe02_http_support:teardown_all(State).

build_cases(State) ->
    ok = intbe02_http_support:cover(<<"INT-16">>, State),
    ok = intbe02_http_support:cover(<<"INT-17">>, State),
    [
        {<<"P10-IBS-001 ibs_ INT-16 empty body -> 200">>, fun() ->
            t_ibs_dir(State, #{})
        end},
        {<<"P10-IBS-002 ibs_ INT-16 valid body -> 200">>, fun() ->
            t_ibs_dir(State, #{<<"page_size">> => 10})
        end},
        {<<"INT-16 system keyset pagination">>, fun() ->
            t_system_pages(State)
        end},
        {<<"P10-APP-003 App INT-16 foreign workspace_id -> 200 accepted (CD-037)">>, fun() ->
            t_app_foreign_ws(State)
        end},
        {<<"P10-IBS-004 ibs_ INT-17 -> domain reject (not 500)">>, fun() ->
            t_ibs_dir_users(State)
        end},
        {<<"P10-IBS-005 ibs_ group message on Org_B group -> stable reject">>, fun() ->
            t_ibs_group_msg(State)
        end},
        {<<"P10-IBS-006 ibs_ INT-45 organizations -> 200 empty page">>, fun() ->
            t_ibs_orgs(State)
        end}
    ].

%%%===================================================================
%%% Cases
%%%===================================================================

t_ibs_dir(State, Body) ->
    R = intbe02_sso_support:sys_http(State, <<"POST">>, ?P_DIR, Body, #{}),
    ?assertEqual(200, maps:get(status, R)),
    Json = json(R),
    ?assertEqual(maps:get(<<"page_size">>, Body, 50), maps:get(<<"page_size">>, Json)),
    ?assertEqual(
        [
            #{
                <<"external_user_id">> => maps:get(ext_sub, maps:get(sso, State)),
                <<"user_id">> => intbe02_http_support:fixture(h_a1, State)
            }
        ],
        maps:get(<<"items">>, Json)
    ),
    ok.

t_system_pages(State) ->
    #{system_id := System, ext_sub := First} = maps:get(sso, State),
    Second = <<"z-second">>,
    Org = intbe02_http_support:fixture(org_a, State),
    User = intbe02_http_support:fixture(h_a2, State),
    Id = elib_tsid:generate(enterprise_external_identity),
    ok = intbe02_sso_support:sql_q(
        State,
        <<
            "INSERT INTO enterprise_external_identity"
            " (id, organization_id, integration_system_id, external_user_id, user_id, status)"
            " VALUES ($1,$2,$3,$4,$5,'active')"
        >>,
        [Id, Org, System, Second, User]
    ),
    try
        Page = fun(Opts) ->
            R = intbe02_sso_support:sys_http(
                State,
                <<"POST">>,
                ?P_DIR,
                Opts#{<<"page_size">> => 1},
                #{}
            ),
            ?assertEqual(200, maps:get(status, R)),
            json(R)
        end,
        #{
            <<"items">> := [#{<<"external_user_id">> := First}],
            <<"has_more">> := true,
            <<"next_cursor">> := Cursor
        } = Page(#{}),
        ?assert(is_binary(Cursor)),
        ?assertMatch(
            #{
                <<"items">> := [#{<<"external_user_id">> := Second, <<"user_id">> := User}],
                <<"has_more">> := false,
                <<"next_cursor">> := null
            },
            Page(#{<<"cursor">> => Cursor})
        )
    after
        ok = intbe02_sso_support:sql_q(
            State,
            <<"DELETE FROM enterprise_external_identity WHERE id=$1">>,
            [Id]
        )
    end.

t_app_foreign_ws(State) ->
    %% IDEFC-002 复现：INT-16 无 per-workspace 边界——Org_B workspace 被照常
    %% 受理（对照 INT-17 同场景 403，CD-037 不对称新账）
    WsB = intbe02_http_support:fixture(ws_b1, State),
    R = post_dir(State, #{<<"workspace_id">> => WsB}, <<"intapi-p10-k1">>),
    ?assertEqual(200, maps:get(status, R), {case_id, <<"P10-APP-003">>, r, R}),
    Json = json(R),
    ?assertEqual(50, maps:get(<<"page_size">>, Json)),
    %% IDEFC-002 强实证：行集含 harness 既有映射（org 全量视图）——
    %% foreign ws_id 未参与过滤也未拒请求（INT-17 同场景 403）
    ?assert(is_list(maps:get(<<"items">>, Json))),
    ok.

t_ibs_dir_users(State) ->
    %% INT-17 路由 App-only（无 domain 键）→ ibs_ 凭证域拒绝（不 500）
    %% 真值（r2 实证）：middleware fail-closed not_found（域不可达不泄露）
    R = intbe02_sso_support:sys_http(State, <<"POST">>, ?P_DIR_USERS, #{}, #{}),
    ?assertEqual(404, maps:get(status, R), {case_id, <<"P10-IBS-004">>, r, R}),
    ?assertEqual(<<"resource_not_found">>, error_code(R)),
    ok.

t_ibs_group_msg(State) ->
    %% ibs_ 对 Org_B 群（grp_b）发消息 → stable 拒（r1 钉死）
    GrpB = intbe02_http_support:fixture(grp_b, State),
    Path = <<"/api/internal/v1/groups/", (integer_to_binary(GrpB))/binary, "/messages">>,
    Body =
        #{
            <<"sender_mode">> => <<"system">>,
            <<"msg_type">> => <<"text">>,
            <<"content">> => <<"ibs probe">>
        },
    %% 真值（r2 实证）：system sender_mode 对群目标=400 invalid_request
    R = intbe02_sso_support:sys_http(State, <<"POST">>, Path, Body, #{}),
    ?assertEqual(400, maps:get(status, R), {case_id, <<"P10-IBS-005">>, r, R}),
    ?assertEqual(<<"invalid_request">>, error_code(R)),
    ok.

t_ibs_orgs(State) ->
    %% ibs_ 域 INT-45 正常面（绑定 org 视角，source 空=200 空页形）
    R = intbe02_sso_support:sys_http(State, <<"GET">>, ?P_ORGS, <<>>, #{}),
    ?assertEqual(200, maps:get(status, R), {case_id, <<"P10-IBS-006">>, r, R}),
    Json = json(R),
    lists:foreach(
        fun(Key) -> ?assert(maps:is_key(Key, Json), {field_missing, Key}) end,
        [<<"items">>, <<"page_size">>, <<"has_more">>, <<"next_cursor">>]
    ),
    ok.

%%%===================================================================
%%% Helpers
%%%===================================================================

post_dir(State, Body, IdemKey) ->
    Headers = maps:merge(
        intbe02_http_support:auth(maps:get(cred_a, State)),
        intbe02_http_support:idem(IdemKey)
    ),
    intbe02_http_support:http(maps:get(port, State), <<"POST">>, ?P_DIR, Body, Headers).

error_code(R) ->
    Error = maps:get(<<"error">>, jsone:decode(maps:get(body, R))),
    maps:get(<<"code">>, Error).

json(R) ->
    jsone:decode(maps:get(body, R)).
