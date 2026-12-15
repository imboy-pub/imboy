%%% @doc OPEN-02：`GET /api/v1/organizations/:organization_id/default-workspace`
%%% 调用者 active 组织成员校验的真实 HTTP/JWT/PG 闭环套件
%%% （organization_directory_http_support 同款 harness）。
%%%
%%% 覆盖验收：
%%%   * active 组织成员（role=member 与 owner）GET → 成功信封 code=0，
%%%     payload 含 organization_id / default_workspace_id /
%%%     single_active_workspace 布尔；
%%%   * 非成员（outsider，真实存在但不属于该组织）→ 业务错误码 403
%%%     （HTTP 200 信封口径，与组织其他接口一致），响应不含
%%%     default_workspace_id / single_active_workspace 字段；
%%%   * suspended / removed 成员 → 同形 403；
%%%   * 不存在的组织（任意外部用户）→ 与 outsider 同形 403（不泄露存在性）；
%%%   * 无凭证 → 401（auth_middleware Human JWT 门既有行为）。
%%%
%%% 只读无写入：被测端点全 GET 只读路径；套件自身对 marker 库只做种子
%%% INSERT（workspace + organization_default_workspace）与 HTTP 只读断言。
-module(organization_default_workspace_http_pg_tests).

-include_lib("eunit/include/eunit.hrl").

-define(SUP, organization_directory_http_support).
-define(FORBIDDEN_MSG, <<"仅 Organization 成员可执行该操作"/utf8>>).

orgdw_http_pg_test_() ->
    {setup, fun setup/0, fun ?SUP:teardown_all/1, fun cases/1}.

setup() ->
    State = ?SUP:setup_all(),
    try
        seed_default_workspace(State)
    catch
        Class:Reason:Stack ->
            _ = catch ?SUP:teardown_all(State),
            erlang:raise(Class, Reason, Stack)
    end.

cases(State) ->
    [
        {timeout, 300, fun() -> active_member_reads_default_workspace(State) end},
        {timeout, 300, fun() -> outsider_forbidden_no_leak(State) end},
        {timeout, 300, fun() -> suspended_and_removed_forbidden(State) end},
        {timeout, 300, fun() -> missing_org_same_shape_403(State) end},
        {timeout, 300, fun() -> unauthenticated_is_401(State) end}
    ].

%% ===================================================================
%% 种子：主 Org 一个 active workspace + 显式默认关系（单 active → true）
%% ===================================================================

seed_default_workspace(State) ->
    S = maps:get(scope, State),
    Org = maps:get(org_id, S),
    Owner = maps:get(owner_user_id, S),
    WsId = organization_directory_fixture:id(),
    ok = ?SUP:sql_exec(
        <<
            "INSERT INTO workspace (id, name, owner_id, organization_id, status)"
            " VALUES ($1, $2, $3, $4, 'active')"
        >>,
        [WsId, <<"orgdw-open02-ws">>, Owner, Org]
    ),
    ok = ?SUP:sql_exec(
        <<
            "INSERT INTO organization_default_workspace (organization_id, workspace_id)"
            " VALUES ($1, $2)"
        >>,
        [Org, WsId]
    ),
    State#{default_workspace_id => WsId}.

%% ===================================================================
%% active 组织成员（role=member 与 owner）→ 成功信封 code=0
%% ===================================================================

active_member_reads_default_workspace(State) ->
    S = maps:get(scope, State),
    Org = maps:get(org_id, S),
    WsId = maps:get(default_workspace_id, State),
    lists:foreach(
        fun(UidKey) ->
            Uid = maps:get(UidKey, S),
            R = ?SUP:http(State, <<"GET">>, org_path(Org), #{headers => ?SUP:bearer(Uid)}),
            ?assertEqual(200, maps:get(status, R), {UidKey, maps:get(body, R)}),
            Json = maps:get(json, R),
            ?assertEqual(0, maps:get(<<"code">>, Json), {UidKey, maps:get(body, R)}),
            Payload = maps:get(<<"payload">>, Json),
            ?assertEqual(Org, maps:get(<<"organization_id">>, Payload), {UidKey, Payload}),
            ?assertEqual(
                WsId, maps:get(<<"default_workspace_id">>, Payload), {UidKey, Payload}
            ),
            ?assertEqual(
                true, maps:get(<<"single_active_workspace">>, Payload), {UidKey, Payload}
            ),
            ?assert(is_boolean(maps:get(<<"single_active_workspace">>, Payload)))
        end,
        [m_root, owner_user_id]
    ).

%% ===================================================================
%% 非成员 outsider → 403 且不泄露 default workspace 字段
%% ===================================================================

outsider_forbidden_no_leak(State) ->
    S = maps:get(scope, State),
    Org = maps:get(org_id, S),
    Outsider = maps:get(other_member, S),
    R = ?SUP:http(State, <<"GET">>, org_path(Org), #{headers => ?SUP:bearer(Outsider)}),
    assert_forbidden(R, outsider).

%% ===================================================================
%% suspended / removed 成员 → 同形 403
%% ===================================================================

suspended_and_removed_forbidden(State) ->
    S = maps:get(scope, State),
    Org = maps:get(org_id, S),
    lists:foreach(
        fun(UidKey) ->
            Uid = maps:get(UidKey, S),
            R = ?SUP:http(State, <<"GET">>, org_path(Org), #{headers => ?SUP:bearer(Uid)}),
            assert_forbidden(R, UidKey)
        end,
        [m_suspended, m_removed]
    ).

%% ===================================================================
%% 不存在的组织（任意外部用户）→ 与 outsider 同形 403（不泄露存在性）
%% ===================================================================

missing_org_same_shape_403(State) ->
    S = maps:get(scope, State),
    Org = maps:get(org_id, S),
    Outsider = maps:get(other_member, S),
    Existing = ?SUP:http(State, <<"GET">>, org_path(Org), #{headers => ?SUP:bearer(Outsider)}),
    assert_forbidden(Existing, existing_outsider),
    Missing = missing_org_id(S),
    MissingResp = ?SUP:http(
        State, <<"GET">>, org_path(Missing), #{headers => ?SUP:bearer(Outsider)}
    ),
    assert_forbidden(MissingResp, missing_org),
    %% 同形：除时间戳 sv_ts 外整个信封逐字段相等。
    ?assertEqual(
        maps:without([<<"sv_ts">>], maps:get(json, Existing)),
        maps:without([<<"sv_ts">>], maps:get(json, MissingResp))
    ).

%% ===================================================================
%% 无凭证 401（auth_middleware Human JWT 门）
%% ===================================================================

unauthenticated_is_401(State) ->
    S = maps:get(scope, State),
    R = ?SUP:http(State, <<"GET">>, org_path(maps:get(org_id, S)), #{
        headers => ?SUP:device_headers()
    }),
    ?assertEqual(401, maps:get(status, R), maps:get(body, R)).

%% ===================================================================
%% helpers
%% ===================================================================

org_path(Org) ->
    <<"/api/v1/organizations/", (integer_to_binary(Org))/binary, "/default-workspace">>.

missing_org_id(S) ->
    %% 与种子空间同量级但不存在的 id（随机 TSID 碰撞概率可忽略）。
    Candidate = organization_directory_fixture:id(),
    case Candidate =/= maps:get(org_id, S) of
        true -> Candidate;
        false -> Candidate + 1
    end.

assert_forbidden(R, Label) ->
    Body = maps:get(body, R),
    ?assertEqual(200, maps:get(status, R), {Label, Body}),
    Json = maps:get(json, R),
    ?assertEqual(403, maps:get(<<"code">>, Json), {Label, Body}),
    ?assertEqual(?FORBIDDEN_MSG, maps:get(<<"msg">>, Json), {Label, Body}),
    ?assertEqual(#{}, maps:get(<<"payload">>, Json), {Label, Body}),
    ?assertEqual(nomatch, binary:match(Body, <<"default_workspace_id">>), {Label, Body}),
    ?assertEqual(nomatch, binary:match(Body, <<"single_active_workspace">>), {Label, Body}).
