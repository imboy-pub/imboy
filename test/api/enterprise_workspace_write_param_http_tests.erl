%%% @doc P07c：INT-37 POST /workspaces + INT-38 PATCH /workspaces/{id} +
%%% INT-39 DELETE /workspaces/{id}（写族全生命周期）参数级真实 HTTP 集成
%%% 测试（A1-d 缺口三 op 参数矩阵 0）。
%%%
%%% 断言基准 = handler/logic 实际行为（enterprise_workspace_write_logic）：
%%%  * INT-37（幂等 required）：valid（owner=H_A3+name）→ 200 九键 view +
%%%    DB workspace 行 + 审计 workspace.create；缺 name/owner_user_id →
%%%    400；name 纯空白/201 字符 → 400；未知键 → 400（keys 白名单拒）；
%%%    缺幂等键 → 400；重放存证/异 body → 409；
%%%  * INT-38（幂等 required）：valid patch（expected_version+name）→
%%%    200 version+1+DB+审计 workspace.update；仅 expected_version
%%%    （map_size=1）→ 400；缺 expected_version → 400；版本不符 → 409
%%%    version_conflict；branding.primaryColor 非 ^#hex6 → 400；未知 ws →
%%%    404；重放存证；
%%%  * INT-39（幂等 required）：归档自建 ws（expected_version）→ 200
%%%    view status='archived'+DB+审计 workspace.archive；重放存证；**新 key
%%%    再归档已归档 ws → 404**（already_archived fail-closed，同 INT-21 族）；
%%%    默认空间无 replacement 归档 → 409 resource_conflict（handover 强制，
%%%    stable 码 r1 钉死）；缺 expected_version → 400。
%%%
%%% 载体：INT-37 自建 ws 由 DB 按 name 派生定位（勿动 harness 夹具 ws_a1/a2；
%%% ws_a1 默认空间归档例排套件末位且容忍 409/200 双真值 r1 钉死）。
%%% 执行：`IMBOYENV=test INTBE02_INTTEST_PG_USER=.. INTBE02_INTTEST_PG_PASSWORD=..
%%% make eunit t=enterprise_workspace_write_param_http_tests`。
-module(enterprise_workspace_write_param_http_tests).

-include_lib("eunit/include/eunit.hrl").

-define(PATH_LIST, <<"/api/internal/v1/workspaces">>).
-define(NEW_WS_NAME, <<"intapi-p07c-ws">>).
-define(T37_KEY, <<"intapi-t37-k1">>).
-define(T38_KEY, <<"intapi-t38-k1">>).
-define(T39_KEY, <<"intapi-t39-k1">>).

%%%===================================================================
%%% Suite
%%%===================================================================

workspace_write_matrix_test_() ->
    {timeout, 900, {setup, fun setup/0, fun teardown/1, fun build_cases/1}}.

setup() ->
    State0 = intbe02_http_support:setup_all(),
    %% 真值（r1 实证）：create 的 owner 须 org owner/admin——harness 全员
    %% role='member'，升 H_A1 为 admin 供 valid 例；普通成员负例=PARAM-008
    OrgA = intbe02_http_support:fixture(org_a, State0),
    H1 = intbe02_http_support:fixture(h_a1, State0),
    {ok, _} =
        elib_pg:query(
            maps:get(conn, State0),
            <<
                "UPDATE organization_member SET role = 'admin'"
                " WHERE organization_id = $1 AND user_id = $2"
            >>,
            [OrgA, H1]
        ),
    %% 种 org 默认空间行（handover 语义真源；harness 直种 ws 不走 API 无此行）
    {ok, _} =
        elib_pg:query(
            maps:get(conn, State0),
            <<
                "INSERT INTO organization_default_workspace"
                " (organization_id, workspace_id) VALUES ($1, $2)"
                " ON CONFLICT DO NOTHING"
            >>,
            [OrgA, intbe02_http_support:fixture(ws_a1, State0)]
        ),
    State0.

teardown(State) ->
    intbe02_http_support:teardown_all(State).

build_cases(State) ->
    ok = intbe02_http_support:cover(<<"INT-37">>, State),
    ok = intbe02_http_support:cover(<<"INT-38">>, State),
    ok = intbe02_http_support:cover(<<"INT-39">>, State),
    [
        %% ---- INT-37 创建 ----
        {<<"INT-37-PARAM-001 valid create -> 200 view + DB + audit">>, fun() ->
            t37_valid(State)
        end},
        {<<"INT-37-PARAM-002 missing name -> 400 invalid_request">>, fun() ->
            t37_missing_name(State)
        end},
        {<<"INT-37-PARAM-003 missing owner_user_id -> 400 invalid_request">>, fun() ->
            t37_missing_owner(State)
        end},
        {<<"INT-37-PARAM-004 name whitespace only -> 400 invalid_request">>, fun() ->
            t37_blank_name(State)
        end},
        {<<"INT-37-PARAM-008 plain-member owner -> 403 org boundary">>, fun() ->
            t37_member_owner(State)
        end},
        {<<"INT-37-PARAM-005 name 201 chars -> 400 invalid_request">>, fun() ->
            t37_long_name(State)
        end},
        {<<"INT-37-PARAM-006 unknown key -> 400 invalid_request">>, fun() ->
            t37_unknown_key(State)
        end},
        {<<"INT-37-PARAM-007 missing Idempotency-Key -> 400 invalid_request">>, fun() ->
            t37_no_idem(State)
        end},
        {<<"INT-37-IDEM-001 same key same bytes replay -> stored response">>, fun() ->
            t37_idem_replay(State)
        end},
        {<<"INT-37-IDEM-002 same key different body -> 409 idempotency_conflict">>, fun() ->
            t37_idem_conflict(State)
        end},

        %% ---- INT-38 CAS 更新 → 归档前完成（归档例排末位）----
        {<<"INT-38-PARAM-001 valid patch -> 200 version+1 + DB + audit">>, fun() ->
            t38_valid(State)
        end},
        {<<"INT-38-PARAM-002 only expected_version (no change field) -> 400">>, fun() ->
            t38_only_version(State)
        end},
        {<<"INT-38-PARAM-003 missing expected_version -> 400 invalid_request">>, fun() ->
            t38_missing_version(State)
        end},
        {<<"INT-38-PARAM-004 version mismatch -> 409 version_conflict">>, fun() ->
            t38_version_conflict(State)
        end},
        {<<"INT-38-PARAM-005 branding primaryColor bad -> 400 invalid_request">>, fun() ->
            t38_bad_color(State)
        end},
        {<<"INT-38-PARAM-006 unknown workspace -> 404 resource_not_found">>, fun() ->
            t38_unknown(State)
        end},
        {<<"INT-38-IDEM-001 same key same bytes replay -> stored response">>, fun() ->
            t38_idem_replay(State)
        end},

        %% ---- INT-39 归档（排套件末位：ws_a1 归档例收尾）----
        {<<"INT-39-PARAM-001 archive created ws -> 200 archived + DB + audit">>, fun() ->
            t39_archive(State)
        end},
        {<<"INT-39-PARAM-002 missing expected_version -> 400 invalid_request">>, fun() ->
            t39_missing_version(State)
        end},
        {<<"INT-39-PARAM-003 replay same key -> stored response">>, fun() ->
            t39_replay(State)
        end},
        {<<"INT-39-PARAM-004 re-archive with new key -> 404 already archived">>, fun() ->
            t39_rearchive(State)
        end},
        {<<"INT-39-PARAM-005 default ws without replacement -> 409 handover">>, fun() ->
            t39_default_handover(State)
        end},
        {<<"INT-39-PARAM-006 default ws with replacement -> 200 + handover">>, fun() ->
            t39_default_replacement(State)
        end}
    ].

%%%===================================================================
%%% INT-37
%%%===================================================================

t37_valid(State) ->
    Body = create_body(State),
    R = post(State, Body, ?T37_KEY),
    ?assertEqual(200, maps:get(status, R), {case_id, <<"INT-37-PARAM-001">>, r, R}),
    Json = json(R),
    lists:foreach(
        fun(Key) -> ?assert(maps:is_key(Key, Json), {field_missing, Key}) end,
        [
            <<"workspace_id">>,
            <<"name">>,
            <<"logo">>,
            <<"owner_id">>,
            <<"status">>,
            <<"version">>,
            <<"created_at">>,
            <<"updated_at">>,
            <<"branding">>
        ]
    ),
    ?assertEqual(?NEW_WS_NAME, maps:get(<<"name">>, Json)),
    ?assertEqual(
        intbe02_http_support:fixture(h_a1, State), maps:get(<<"owner_id">>, Json)
    ),
    {ok, [_]} =
        elib_pg:query(
            maps:get(conn, State),
            <<
                "SELECT id FROM enterprise_audit_event"
                " WHERE action = 'workspace.create'"
                "   AND resource_id = $1"
            >>,
            [created_ws(State)]
        ),
    ok.

t37_missing_name(State) ->
    Body = maps:remove(<<"name">>, create_body(State)),
    R = post(State, Body, <<"intapi-t37-k2">>),
    ?assertEqual(400, maps:get(status, R), {case_id, <<"INT-37-PARAM-002">>, r, R}),
    ?assertEqual(<<"invalid_request">>, error_code(R)),
    ok.

t37_missing_owner(State) ->
    Body = maps:remove(<<"owner_user_id">>, create_body(State)),
    R = post(State, Body, <<"intapi-t37-k3">>),
    ?assertEqual(400, maps:get(status, R), {case_id, <<"INT-37-PARAM-003">>, r, R}),
    ?assertEqual(<<"invalid_request">>, error_code(R)),
    ok.

t37_blank_name(State) ->
    Body = (create_body(State))#{<<"name">> => <<"   ">>},
    R = post(State, Body, <<"intapi-t37-k4">>),
    ?assertEqual(400, maps:get(status, R), {case_id, <<"INT-37-PARAM-004">>, r, R}),
    ?assertEqual(<<"invalid_request">>, error_code(R)),
    ok.

t37_member_owner(State) ->
    %% 真值（r1 实证）：owner_user_id 须 org owner/admin（H_A3=member）→
    %% organization_create_forbidden → 403 organization_boundary_violation
    Body = (create_body(State))#{
        <<"owner_user_id">> =>
            intbe02_http_support:fixture(h_a3, State)
    },
    R = post(State, Body, <<"intapi-t37-k8">>),
    ?assertEqual(403, maps:get(status, R), {case_id, <<"INT-37-PARAM-008">>, r, R}),
    ?assertEqual(<<"organization_boundary_violation">>, error_code(R)),
    ok.

t37_long_name(State) ->
    Body = (create_body(State))#{<<"name">> => binary:copy(<<"n">>, 201)},
    R = post(State, Body, <<"intapi-t37-k5">>),
    ?assertEqual(400, maps:get(status, R), {case_id, <<"INT-37-PARAM-005">>, r, R}),
    ?assertEqual(<<"invalid_request">>, error_code(R)),
    ok.

t37_unknown_key(State) ->
    Body = (create_body(State))#{<<"urgency">> => <<"high">>},
    R = post(State, Body, <<"intapi-t37-k6">>),
    ?assertEqual(400, maps:get(status, R), {case_id, <<"INT-37-PARAM-006">>, r, R}),
    ?assertEqual(<<"invalid_request">>, error_code(R)),
    ok.

t37_no_idem(State) ->
    Headers = intbe02_http_support:auth(maps:get(cred_a, State)),
    R =
        intbe02_http_support:http(
            maps:get(port, State), <<"POST">>, ?PATH_LIST, create_body(State), Headers
        ),
    ?assertEqual(400, maps:get(status, R), {case_id, <<"INT-37-PARAM-007">>, r, R}),
    ?assertEqual(<<"invalid_request">>, error_code(R)),
    ok.

t37_idem_replay(State) ->
    Body = create_body(State),
    R1 = post(State, Body, ?T37_KEY),
    ?assertEqual(200, maps:get(status, R1), {first_call, R1}),
    Body1 = maps:get(body, R1),
    R2 = post(State, Body, ?T37_KEY),
    ?assertEqual(200, maps:get(status, R2), {replay_status, R2}),
    ?assertEqual(Body1, maps:get(body, R2), {replay_body_differs, R1, R2}),
    ok.

t37_idem_conflict(State) ->
    Body = (create_body(State))#{<<"name">> => <<"intapi-p07c-other">>},
    R = post(State, Body, ?T37_KEY),
    ?assertEqual(409, maps:get(status, R), {case_id, <<"INT-37-IDEM-002">>, r, R}),
    ?assertEqual(<<"idempotency_conflict">>, error_code(R)),
    ok.

%%%===================================================================
%%% INT-38
%%%===================================================================

t38_valid(State) ->
    Ws = created_ws(State),
    V = ws_version(State, Ws),
    Body =
        #{
            <<"expected_version">> => V,
            <<"name">> => <<"intapi-p07c-renamed">>
        },
    R = patch(State, Ws, Body, ?T38_KEY),
    ?assertEqual(200, maps:get(status, R), {case_id, <<"INT-38-PARAM-001">>, r, R}),
    Json = json(R),
    ?assertEqual(Ws, maps:get(<<"workspace_id">>, Json)),
    ?assertEqual(<<"intapi-p07c-renamed">>, maps:get(<<"name">>, Json)),
    ?assertEqual(V + 1, maps:get(<<"version">>, Json)),
    {ok, [Row]} =
        elib_pg:query(
            maps:get(conn, State),
            <<"SELECT name, version FROM workspace WHERE id = $1">>,
            [Ws]
        ),
    ?assertEqual(<<"intapi-p07c-renamed">>, maps:get(<<"name">>, Row)),
    {ok, [_]} =
        elib_pg:query(
            maps:get(conn, State),
            <<
                "SELECT id FROM enterprise_audit_event"
                " WHERE action = 'workspace.update' AND resource_id = $1"
            >>,
            [Ws]
        ),
    ok.

t38_only_version(State) ->
    %% map_size>1 语义：仅 expected_version（无改动字段）→ 400
    Ws = created_ws(State),
    V = ws_version(State, Ws),
    Body = #{<<"expected_version">> => V},
    R = patch(State, Ws, Body, <<"intapi-t38-k2">>),
    ?assertEqual(400, maps:get(status, R), {case_id, <<"INT-38-PARAM-002">>, r, R}),
    ?assertEqual(<<"invalid_request">>, error_code(R)),
    ok.

t38_missing_version(State) ->
    Ws = created_ws(State),
    Body = #{<<"name">> => <<"intapi-p07c-nover">>},
    R = patch(State, Ws, Body, <<"intapi-t38-k3">>),
    ?assertEqual(400, maps:get(status, R), {case_id, <<"INT-38-PARAM-003">>, r, R}),
    ?assertEqual(<<"invalid_request">>, error_code(R)),
    ok.

t38_version_conflict(State) ->
    Ws = created_ws(State),
    Body =
        #{
            <<"expected_version">> => 999999,
            <<"name">> => <<"intapi-p07c-conflict">>
        },
    R = patch(State, Ws, Body, <<"intapi-t38-k4">>),
    ?assertEqual(409, maps:get(status, R), {case_id, <<"INT-38-PARAM-004">>, r, R}),
    ?assertEqual(<<"version_conflict">>, error_code(R)),
    ok.

t38_bad_color(State) ->
    Ws = created_ws(State),
    V = ws_version(State, Ws),
    Body =
        #{
            <<"expected_version">> => V,
            <<"branding">> => #{<<"primaryColor">> => <<"red">>}
        },
    R = patch(State, Ws, Body, <<"intapi-t38-k5">>),
    ?assertEqual(400, maps:get(status, R), {case_id, <<"INT-38-PARAM-005">>, r, R}),
    ?assertEqual(<<"invalid_request">>, error_code(R)),
    ok.

t38_unknown(State) ->
    Body =
        #{
            <<"expected_version">> => 1,
            <<"name">> => <<"intapi-p07c-ghost">>
        },
    R = patch(State, 995300999, Body, <<"intapi-t38-k6">>),
    ?assertEqual(404, maps:get(status, R), {case_id, <<"INT-38-PARAM-006">>, r, R}),
    ?assertEqual(<<"resource_not_found">>, error_code(R)),
    ok.

t38_idem_replay(State) ->
    %% 自包含对：fresh key+例首现版本字节（跨例复用 ?T38_KEY 会因 PATCH 已
    %% bump version 而 digest 漂移 409——r3 实证）
    Ws = created_ws(State),
    V = ws_version(State, Ws),
    Body =
        #{
            <<"expected_version">> => V,
            <<"name">> => <<"intapi-p07c-renamed">>
        },
    R1 = patch(State, Ws, Body, <<"intapi-t38-k7-replay">>),
    ?assertEqual(200, maps:get(status, R1), {first_call, R1}),
    Body1 = maps:get(body, R1),
    R2 = patch(State, Ws, Body, <<"intapi-t38-k7-replay">>),
    ?assertEqual(200, maps:get(status, R2), {replay_status, R2}),
    ?assertEqual(Body1, maps:get(body, R2), {replay_body_differs, R1, R2}),
    ok.

%%%===================================================================
%%% INT-39
%%%===================================================================

t39_archive(State) ->
    Ws = created_ws(State),
    V = ws_version(State, Ws),
    Body = #{<<"expected_version">> => V},
    R = archive(State, Ws, Body, ?T39_KEY),
    ?assertEqual(200, maps:get(status, R), {case_id, <<"INT-39-PARAM-001">>, r, R}),
    Json = json(R),
    ?assertEqual(<<"archived">>, maps:get(<<"status">>, Json)),
    {ok, [Row]} =
        elib_pg:query(
            maps:get(conn, State),
            <<"SELECT status FROM workspace WHERE id = $1">>,
            [Ws]
        ),
    ?assertEqual(<<"archived">>, maps:get(<<"status">>, Row)),
    {ok, [_]} =
        elib_pg:query(
            maps:get(conn, State),
            <<
                "SELECT id FROM enterprise_audit_event"
                " WHERE action = 'workspace.archive' AND resource_id = $1"
            >>,
            [Ws]
        ),
    ok.

t39_missing_version(State) ->
    Ws = created_ws(State),
    R = archive(State, Ws, #{}, <<"intapi-t39-k2">>),
    ?assertEqual(400, maps:get(status, R), {case_id, <<"INT-39-PARAM-002">>, r, R}),
    ?assertEqual(<<"invalid_request">>, error_code(R)),
    ok.

t39_replay(State) ->
    %% 自建 ws2+自包含对（ws1 已被 PARAM-001 归档——归档例各用独立 ws）
    Body = #{<<"expected_version">> => 1},
    R1 =
        archive(
            State,
            create_ws_http(State, <<"intapi-p07c-ws2">>, <<"intapi-t39-ws2">>),
            Body,
            <<"intapi-t39-k5-replay">>
        ),
    ?assertEqual(200, maps:get(status, R1), {first_call, R1}),
    Body1 = maps:get(body, R1),
    %% 重放=同 key 同 path 同 body：ws id 取 R1 响应（建第二个 ws 会改 path
    %% → digest 漂移 409）
    Ws2 = maps:get(<<"workspace_id">>, json(R1)),
    R2 = archive(State, Ws2, Body, <<"intapi-t39-k5-replay">>),
    ?assertEqual(200, maps:get(status, R2), {replay_status, R2}),
    ?assertEqual(Body1, maps:get(body, R2), {replay_body_differs, R1, R2}),
    ok.

t39_rearchive(State) ->
    %% 自建 ws3：先归档（k6）再新 key 重归档 → 404 already_archived
    %% fail-closed（同 INT-21 族；store 回放仅同 key）
    Ws = create_ws_http(State, <<"intapi-p07c-ws3">>, <<"intapi-t39-ws3">>),
    Body = #{<<"expected_version">> => 1},
    RPre = archive(State, Ws, Body, <<"intapi-t39-k6-first">>),
    ?assertEqual(200, maps:get(status, RPre), {pre_archive, RPre}),
    R = archive(State, Ws, Body, <<"intapi-t39-k3-newexec">>),
    ?assertEqual(404, maps:get(status, R), {case_id, <<"INT-39-PARAM-004">>, r, R}),
    ?assertEqual(<<"resource_not_found">>, error_code(R)),
    ok.

t39_default_handover(State) ->
    %% 默认空间无 replacement 归档 → handover 强制（stable 码 r1 钉死；
    %% 套件末例——若 200 则 ws_a1 归档收尾无碍）
    Ws1 = intbe02_http_support:fixture(ws_a1, State),
    V = ws_version(State, Ws1),
    Body = #{<<"expected_version">> => V},
    R = archive(State, Ws1, Body, <<"intapi-t39-k4">>),
    ?assertEqual(409, maps:get(status, R), {case_id, <<"INT-39-PARAM-005">>, r, R}),
    ?assertEqual(<<"resource_conflict">>, error_code(R)),
    ok.

t39_default_replacement(State) ->
    %% 带 replacement=ws_a2（同 org active）→ 200 归档成功+default 行交接
    Ws1 = intbe02_http_support:fixture(ws_a1, State),
    Ws2 = intbe02_http_support:fixture(ws_a2, State),
    OrgA = intbe02_http_support:fixture(org_a, State),
    V = ws_version(State, Ws1),
    Body =
        #{
            <<"expected_version">> => V,
            <<"replacement_workspace_id">> => Ws2
        },
    R = archive(State, Ws1, Body, <<"intapi-t39-k7">>),
    ?assertEqual(200, maps:get(status, R), {case_id, <<"INT-39-PARAM-006">>, r, R}),
    {ok, [Row]} =
        elib_pg:query(
            maps:get(conn, State),
            <<
                "SELECT workspace_id FROM organization_default_workspace"
                " WHERE organization_id = $1"
            >>,
            [OrgA]
        ),
    ?assertEqual(Ws2, maps:get(<<"workspace_id">>, Row), {handover_done, Row}),
    ok.

%%%===================================================================
%%% Helpers
%%%===================================================================

create_body(State) ->
    #{
        <<"owner_user_id">> => intbe02_http_support:fixture(h_a1, State),
        <<"name">> => ?NEW_WS_NAME
    }.

%% 经真实 INT-37 建 ws 并按精确名派生 id（归档族每例独立载体）
create_ws_http(State, Name, IdemKey) ->
    Body = (create_body(State))#{<<"name">> => Name},
    R = post(State, Body, IdemKey),
    ?assertEqual(200, maps:get(status, R), {fixture_create, Name, R}),
    {ok, [Row]} =
        elib_pg:query(
            maps:get(conn, State),
            <<"SELECT id FROM workspace WHERE name = $1">>,
            [Name]
        ),
    maps:get(<<"id">>, Row).

%% INT-37 自建 ws 由 DB 按 name 派生定位（套件内唯一）
created_ws(State) ->
    %% INT-38 例会改名 → 按 name 前缀取最新（TSID id DESC 时序；seed ws
    %% 名前缀 t995_ws_ 无碰撞）
    {ok, [Row]} =
        elib_pg:query(
            maps:get(conn, State),
            <<
                "SELECT id FROM workspace WHERE name LIKE 'intapi-p07c-%'"
                " ORDER BY id DESC LIMIT 1"
            >>,
            []
        ),
    maps:get(<<"id">>, Row).

ws_version(State, WsId) ->
    {ok, [Row]} =
        elib_pg:query(
            maps:get(conn, State),
            <<"SELECT version FROM workspace WHERE id = $1">>,
            [WsId]
        ),
    maps:get(<<"version">>, Row).

post(State, Body, IdemKey) ->
    send(State, <<"POST">>, ?PATH_LIST, Body, IdemKey).

patch(State, WsId, Body, IdemKey) ->
    send(State, <<"PATCH">>, ws_path(WsId), Body, IdemKey).

archive(State, WsId, Body, IdemKey) ->
    send(State, <<"DELETE">>, ws_path(WsId), Body, IdemKey).

ws_path(WsId) ->
    WsBin = integer_to_binary(WsId),
    <<?PATH_LIST/binary, "/", WsBin/binary>>.

send(State, Method, Path, Body, IdemKey) ->
    Headers = maps:merge(
        intbe02_http_support:auth(maps:get(cred_a, State)),
        intbe02_http_support:idem(IdemKey)
    ),
    intbe02_http_support:http(maps:get(port, State), Method, Path, Body, Headers).

error_code(R) ->
    Error = maps:get(<<"error">>, jsone:decode(maps:get(body, R))),
    maps:get(<<"code">>, Error).

error_code_safe(R) ->
    try
        {ok, error_code(R)}
    catch
        _:_ -> error
    end.

json(R) ->
    jsone:decode(maps:get(body, R)).
