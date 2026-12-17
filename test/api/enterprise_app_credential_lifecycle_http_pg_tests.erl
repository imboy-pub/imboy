-module(enterprise_app_credential_lifecycle_http_pg_tests).
-export([run/1]).

-include_lib("eunit/include/eunit.hrl").

-define(SUP, intbe02_http_support).

-define(ORG, 995101).
-define(KEY, <<"intbe05-retired-domain">>).
-define(PRIN, 995014).
-define(SECRET, <<"intbe05_retired_domain_secret_0123456789">>).

%% R10（IMBOY_Internal_API_ROOT）：原应用凭证生命周期 HTTP 套件（签发/轮换/
%% 撤销后 ib_int_ 可调用 internal 面）已被 R01 冻结契约取代：
%%   * internal 面 ibs_-only；历史 active 应用凭证行一律 401 invalid_credential
%%     （无兼容、无回退）；
%%   * 管理端应用凭证签发/轮换/撤销入口已删除，路由表不再注册
%%     /applications/:application_id/credentials 族与旧 directory issue 路由。
%% 本套件保留真实 HTTP 拒绝断言，供 gate `IMBOY_ADMIN_GOVERNANCE_PG_CHECK`
%% 复用同一 marker 库。

run(State) ->
    eunit:test(cases(State), [verbose]).

app_credential_lifecycle_http_pg_test_() ->
    {setup, fun ?SUP:setup_all/0, fun teardown/1, fun cases/1}.

teardown(State) ->
    try
        ?SUP:teardown_all(State)
    after
        inttest_marker_db:release(State)
    end.

cases(State) ->
    [
        {timeout, 300, fun() -> legacy_active_credential_rejected(State) end},
        {timeout, 120, fun() -> lifecycle_routes_and_ops_removed() end}
    ].

legacy_active_credential_rejected(State) ->
    {ok, App} = elib_pg:with_conn(fun(C) ->
        enterprise_application_repo:create_tx(
            C, ?ORG, ?KEY, <<"intbe05 retired domain app"/utf8>>, ?PRIN
        )
    end),
    AppId = maps:get(<<"id">>, App),
    {ok, #{credential_id := CredId, credential := Full}} = elib_pg:with_conn(fun(C) ->
        legacy_app_credential_fixture:issue_tx(C, ?ORG, AppId, ?SECRET)
    end),
    %% 行仍可为 active（模拟旧库回放/测试种子）——认证仍必须在域门 fail-closed。
    Status = one(
        <<
            "SELECT status FROM enterprise_application_credential"
            " WHERE organization_id = $1 AND id = $2"
        >>,
        [?ORG, CredId]
    ),
    ?assertEqual(<<"active">>, Status),
    R = internal_response(State, Full),
    ?assertEqual(401, maps:get(status, R)),
    Json = jsone:decode(maps:get(body, R)),
    ?assertMatch(#{<<"error">> := #{<<"code">> := <<"invalid_credential">>}}, Json).

lifecycle_routes_and_ops_removed() ->
    {module, enterprise_internal_ops} = code:ensure_loaded(enterprise_internal_ops),
    {module, enterprise_admin_governance_logic} = code:ensure_loaded(
        enterprise_admin_governance_logic
    ),
    ?assertNot(erlang:function_exported(enterprise_internal_ops, issue_credential_tx, 4)),
    ?assertNot(erlang:function_exported(enterprise_internal_ops, issue_credential_tx, 5)),
    ?assertNot(erlang:function_exported(enterprise_internal_ops, rotate_credential_tx, 3)),
    ?assertNot(erlang:function_exported(enterprise_internal_ops, revoke_credential_tx, 3)),
    ?assertNot(erlang:function_exported(enterprise_internal_ops, list_credentials, 2)),
    ?assertNot(erlang:function_exported(enterprise_internal_ops, application_status_tx, 3)),
    ?assertNot(erlang:function_exported(enterprise_admin_governance_logic, issue_credential, 4)),
    ?assertNot(erlang:function_exported(enterprise_admin_governance_logic, rotate_credential, 4)),
    ?assertNot(erlang:function_exported(enterprise_admin_governance_logic, revoke_credential, 4)),
    ?assertNot(erlang:function_exported(enterprise_admin_governance_logic, list_credentials, 2)),
    Routes = [
        to_bin(P)
     || {_Host, Rs} <- imboy_router:get_routes(), {P, _H, _S} <- Rs
    ],
    ?assertEqual(
        [],
        [
            P
         || P <- Routes,
            binary:match(P, <<"/applications/">>) =/= nomatch,
            binary:match(P, <<"/credentials">>) =/= nomatch
        ]
    ),
    ?assertEqual(
        false,
        lists:member(
            <<"/api/adm/enterprise/directory/applications/:application_id/credentials">>,
            Routes
        )
    ).

internal_response(State, FullCredential) ->
    R = ?SUP:http(
        maps:get(port, State),
        <<"GET">>,
        <<"/api/internal/v1/application">>,
        <<>>,
        ?SUP:auth(FullCredential)
    ),
    Body = maps:get(body, R),
    ?assert(binary:match(Body, FullCredential) =:= nomatch),
    R.

one(Sql, Params) ->
    case elib_pg:query(Sql, Params) of
        {ok, [Row | _]} ->
            case maps:values(Row) of
                [Value | _] -> Value;
                [] -> undefined
            end;
        {ok, []} ->
            undefined;
        {error, Reason} ->
            erlang:error({intbe05_sql_failed, Sql, Reason})
    end.

to_bin(P) when is_binary(P) -> P;
to_bin(P) when is_list(P) -> unicode:characters_to_binary(P).
