%%% @doc P10：安全专项 ibs_ 域参数卡（IDEFC-001/002 HTTP 复现+域边界）。
%%%
%%% 断言基准 = handler/logic 实际行为（R02/R04/R05 现行合同）：
%%%  * IDEFC-001：无 application_id 的 ibs_ 系统凭据可读取映射目录（页含预期映射）。
%%%  * IDEFC-002（R04 翻转）：App 域旧凭证调 INT-16 → 401 invalid_credential
%%%    拒绝（旧应用凭证已退役，无回退）；ibs_ 域 INT-16 按凭证源 scope 分页。
%%%  * INT-17 域：R04 起统一 integration_system，ibs_ 调用 → 200 分页页形。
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
        {<<"P10-APP-003 App INT-16 -> 401 invalid_credential (retired domain)">>, fun() ->
            t_app_foreign_ws(State)
        end},
        {<<"P10-IBS-004 ibs_ INT-17 -> 200 page shape">>, fun() ->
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
    ExtSub = maps:get(ext_sub, maps:get(sso, State)),
    User = intbe02_http_support:fixture(h_a1, State),
    Items = maps:get(<<"items">>, Json),
    ?assert(
        lists:any(
            fun(Item) ->
                maps:get(<<"external_user_id">>, Item) =:= ExtSub andalso
                    maps:get(<<"user_id">>, Item) =:= User
            end,
            Items
        )
    ),
    ok.

t_system_pages(State) ->
    #{system_id := System, ext_sub := First} = maps:get(sso, State),
    Second = <<"z-second">>,
    Org = intbe02_http_support:fixture(org_a, State),
    %% R05：sso_support 已为 h_a1/h_a2/h_a3/prin_a 建同源映射（uq_eesp_source_user），
    %% 分页二号行使用未占用的 org owner 用户 995001。
    User = 995001,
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
                State, <<"POST">>, ?P_DIR, Opts#{<<"page_size">> => 1}, #{}
            ),
            ?assertEqual(200, maps:get(status, R)),
            json(R)
        end,
        ExtIds = collect_dir_pages(Page, #{}, 20, []),
        ?assertEqual(length(ExtIds), length(lists:usort(ExtIds))),
        ?assert(lists:member(First, ExtIds)),
        ?assert(lists:member(Second, ExtIds))
    after
        ok = intbe02_sso_support:sql_q(
            State,
            <<"DELETE FROM enterprise_external_identity WHERE id=$1">>,
            [Id]
        )
    end.

collect_dir_pages(_Page, _Opts, 0, _Acc) ->
    erlang:error(dir_pages_exceeded);
collect_dir_pages(Page, Opts, Left, Acc) ->
    Json = Page(Opts),
    Items = maps:get(<<"items">>, Json),
    ?assertEqual(1, length(Items)),
    Acc2 = [maps:get(<<"external_user_id">>, hd(Items)) | Acc],
    case maps:get(<<"has_more">>, Json) of
        true ->
            ?assert(is_binary(maps:get(<<"next_cursor">>, Json))),
            collect_dir_pages(
                Page, Opts#{<<"cursor">> => maps:get(<<"next_cursor">>, Json)}, Left - 1, Acc2
            );
        false ->
            ?assertEqual(null, maps:get(<<"next_cursor">>, Json)),
            Acc2
    end.

t_app_foreign_ws(State) ->
    %% R04：旧应用凭证域退役——ib_int_ 调 internal 面一律 401 invalid_credential
    WsB = intbe02_http_support:fixture(ws_b1, State),
    R = post_dir(State, #{<<"workspace_id">> => WsB}, <<"intapi-p10-k1">>),
    ?assertEqual(401, maps:get(status, R), {case_id, <<"P10-APP-003">>, r, R}),
    ?assertEqual(<<"invalid_credential">>, error_code(R)),
    ok.

t_ibs_dir_users(State) ->
    %% R04：INT-17 统一 integration_system 域，ibs_ 可正常分页读取
    R = intbe02_sso_support:sys_http(State, <<"POST">>, ?P_DIR_USERS, #{}, #{}),
    ?assertEqual(200, maps:get(status, R), {case_id, <<"P10-IBS-004">>, r, R}),
    Json = json(R),
    lists:foreach(
        fun(Key) -> ?assert(maps:is_key(Key, Json), {field_missing, Key}) end,
        [<<"items">>, <<"page_size">>, <<"has_more">>, <<"next_cursor">>]
    ),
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
