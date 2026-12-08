%%% @doc P07d：INT-40 POST /channels + INT-41 PATCH /channels/{id} + INT-42
%%% DELETE /channels/{id}（频道写族）参数级真实 HTTP 集成测试（A1-d 缺口）。
%%%
%%% 断言基准 = handler/logic 实际行为（enterprise_channel_write_logic +
%%% channel_ds/channel_repo）：
%%%  * INT-40（幂等 required）：valid → 200 十四键 view + DB channel 行
%%%    （scope='workspace' status=1）+ 审计 channel.create；缺 name/creator
%%%    → 400；name 201 字符 → 400；creator 非 org 成员（H_B1 属 Org_B）→
%%%    403 organization_boundary_violation；未知 workspace → 409（非 active
%%%    判定路径 resource_conflict，r1 钉死）；缺幂等键 → 400；重放存证/
%%%    异 body → 409；
%%%  * INT-41（幂等 required）：valid patch（expected_version+description）
%%%    → 200+DB+审计 channel.update；仅 expected_version → 400；缺 version
%%%    → 400；版本不符 → 409 version_conflict；avatar 321 字符 → 400；
%%%    未知频道 → 404；重放存证（自包含对，bytes 例内冻结）；
%%%  * INT-42（幂等 required）：归档（expected_version）→ 200 status=0+
%%%    DB+审计 channel.archive；缺 version → 400；重放存证（自建第二频道
%%%    自包含对）；新 key 重归档 → 404（状态门 fail-closed，自建第三频道）。
%%%
%%% 载体：creator=H_A1（org 成员；max_channels 默认 20/creator，chn_a1 已占
%%% 1，配额余量足）；自建频道由 name 精确派生。
%%% 执行：`IMBOYENV=test INTBE02_INTTEST_PG_USER=.. INTBE02_INTTEST_PG_PASSWORD=..
%%% make eunit t=enterprise_channel_write_param_http_tests`。
-module(enterprise_channel_write_param_http_tests).

-include_lib("eunit/include/eunit.hrl").

-define(PATH_LIST, <<"/api/internal/v1/channels">>).
-define(T40_KEY, <<"intapi-t40-k1">>).

%%%===================================================================
%%% Suite
%%%===================================================================

channel_write_matrix_test_() ->
    {timeout, 900, {setup, fun setup/0, fun teardown/1, fun build_cases/1}}.

setup() ->
    intbe02_http_support:setup_all().

teardown(State) ->
    intbe02_http_support:teardown_all(State).

build_cases(State) ->
    ok = intbe02_http_support:cover(<<"INT-40">>, State),
    ok = intbe02_http_support:cover(<<"INT-41">>, State),
    ok = intbe02_http_support:cover(<<"INT-42">>, State),
    [
        %% ---- INT-40 创建 ----
        {<<"INT-40-PARAM-001 valid create -> 200 view + DB + audit">>, fun() ->
            t40_valid(State)
        end},
        {<<"INT-40-PARAM-002 missing name -> 400 invalid_request">>, fun() ->
            t40_missing_name(State)
        end},
        {<<"INT-40-PARAM-003 missing creator_user_id -> 400 invalid_request">>, fun() ->
            t40_missing_creator(State)
        end},
        {<<"INT-40-PARAM-004 name 201 chars -> 400 invalid_request">>, fun() ->
            t40_long_name(State)
        end},
        {<<"INT-40-PARAM-005 foreign-org creator -> 403 org boundary">>, fun() ->
            t40_foreign_creator(State)
        end},
        {<<"INT-40-PARAM-006 unknown workspace -> 403 org boundary">>, fun() ->
            t40_unknown_ws(State)
        end},
        {<<"INT-40-PARAM-007 missing Idempotency-Key -> 400 invalid_request">>, fun() ->
            t40_no_idem(State)
        end},
        {<<"INT-40-IDEM-001 same key same bytes replay -> stored response">>, fun() ->
            t40_idem_replay(State)
        end},
        {<<"INT-40-IDEM-002 same key different body -> 409 idempotency_conflict">>, fun() ->
            t40_idem_conflict(State)
        end},

        %% ---- INT-41 CAS 更新（归档例之前）----
        {<<"INT-41-PARAM-001 valid patch -> 200 + DB + audit">>, fun() ->
            t41_valid(State)
        end},
        {<<"INT-41-PARAM-002 only expected_version -> 400 invalid_request">>, fun() ->
            t41_only_version(State)
        end},
        {<<"INT-41-PARAM-003 missing expected_version -> 400 invalid_request">>, fun() ->
            t41_missing_version(State)
        end},
        {<<"INT-41-PARAM-004 version mismatch -> 409 version_conflict">>, fun() ->
            t41_version_conflict(State)
        end},
        {<<"INT-41-PARAM-005 avatar 321 chars -> 400 invalid_request">>, fun() ->
            t41_long_avatar(State)
        end},
        {<<"INT-41-PARAM-006 unknown channel -> 404 resource_not_found">>, fun() ->
            t41_unknown(State)
        end},
        {<<"INT-41-IDEM-001 same key same bytes replay -> stored response">>, fun() ->
            t41_idem_replay(State)
        end},

        %% ---- INT-42 归档 ----
        {<<"INT-42-PARAM-001 archive -> 200 archived + DB + audit">>, fun() ->
            t42_archive(State)
        end},
        {<<"INT-42-PARAM-002 missing expected_version -> 400 invalid_request">>, fun() ->
            t42_missing_version(State)
        end},
        {<<"INT-42-PARAM-003 replay same key -> stored response">>, fun() ->
            t42_replay(State)
        end},
        {<<"INT-42-PARAM-004 re-archive with new key -> 404">>, fun() ->
            t42_rearchive(State)
        end},
        {<<"INT-42-PARAM-005 unknown channel -> 404 resource_not_found">>, fun() ->
            t42_unknown(State)
        end}
    ].

%%%===================================================================
%%% INT-40
%%%===================================================================

t40_valid(State) ->
    Body = create_body(State),
    R = post(State, Body, ?T40_KEY),
    ?assertEqual(200, maps:get(status, R), {case_id, <<"INT-40-PARAM-001">>, r, R}),
    Json = json(R),
    lists:foreach(
        fun(Key) -> ?assert(maps:is_key(Key, Json), {field_missing, Key}) end,
        [
            <<"workspace_id">>,
            <<"name">>,
            <<"description">>,
            <<"avatar">>,
            <<"creator_uid">>,
            <<"visibility">>,
            <<"access_type">>,
            <<"join_policy">>,
            <<"status">>,
            <<"subscriber_count">>,
            <<"version">>,
            <<"created_at">>,
            <<"updated_at">>,
            <<"channel_id">>
        ]
    ),
    ?assertEqual(<<"intapi-p07d-chn">>, maps:get(<<"name">>, Json)),
    Chn = maps:get(<<"channel_id">>, Json),
    {ok, [Row]} =
        elib_pg:query(
            maps:get(conn, State),
            <<"SELECT status, scope, creator_uid FROM channel WHERE id = $1">>,
            [Chn]
        ),
    ?assertEqual(1, maps:get(<<"status">>, Row)),
    ?assertEqual(<<"workspace">>, maps:get(<<"scope">>, Row)),
    {ok, [_]} =
        elib_pg:query(
            maps:get(conn, State),
            <<
                "SELECT id FROM enterprise_audit_event"
                " WHERE action = 'channel.create' AND resource_id = $1"
            >>,
            [Chn]
        ),
    ok.

t40_missing_name(State) ->
    Body = maps:remove(<<"name">>, create_body(State)),
    R = post(State, Body, <<"intapi-t40-k2">>),
    ?assertEqual(400, maps:get(status, R), {case_id, <<"INT-40-PARAM-002">>, r, R}),
    ?assertEqual(<<"invalid_request">>, error_code(R)),
    ok.

t40_missing_creator(State) ->
    Body = maps:remove(<<"creator_user_id">>, create_body(State)),
    R = post(State, Body, <<"intapi-t40-k3">>),
    ?assertEqual(400, maps:get(status, R), {case_id, <<"INT-40-PARAM-003">>, r, R}),
    ?assertEqual(<<"invalid_request">>, error_code(R)),
    ok.

t40_long_name(State) ->
    Body = (create_body(State))#{<<"name">> => binary:copy(<<"c">>, 201)},
    R = post(State, Body, <<"intapi-t40-k4">>),
    ?assertEqual(400, maps:get(status, R), {case_id, <<"INT-40-PARAM-004">>, r, R}),
    ?assertEqual(<<"invalid_request">>, error_code(R)),
    ok.

t40_foreign_creator(State) ->
    %% creator 须本 org 成员——H_B1 属 Org_B → 403 organization_boundary
    %% H_B1=995021（Org_B 成员；基架无 h_b1 fixture 子句，宏值直用）
    Body =
        (create_body(State))#{<<"creator_user_id">> => 995021},
    R = post(State, Body, <<"intapi-t40-k5">>),
    ?assertEqual(403, maps:get(status, R), {case_id, <<"INT-40-PARAM-005">>, r, R}),
    ?assertEqual(<<"organization_boundary_violation">>, error_code(R)),
    ok.

t40_unknown_ws(State) ->
    %% 真值（r1 HTTP 实证+代码链）：未知 ws 先撞边界（workspace_tx 跨 org 归
    %% 组织边界）→ 403 organization_boundary_violation；409 resource_conflict
    %% 仅现存但非 active 的 ws 可达（与 INT-17/28 同链）
    Body = (create_body(State))#{<<"workspace_id">> => 995300999},
    R = post(State, Body, <<"intapi-t40-k6">>),
    ?assertEqual(403, maps:get(status, R), {case_id, <<"INT-40-PARAM-006">>, r, R}),
    ?assertEqual(<<"organization_boundary_violation">>, error_code(R)),
    ok.

t40_no_idem(State) ->
    Headers = intbe02_http_support:auth(maps:get(cred_a, State)),
    R =
        intbe02_http_support:http(
            maps:get(port, State), <<"POST">>, ?PATH_LIST, create_body(State), Headers
        ),
    ?assertEqual(400, maps:get(status, R), {case_id, <<"INT-40-PARAM-007">>, r, R}),
    ?assertEqual(<<"invalid_request">>, error_code(R)),
    ok.

t40_idem_replay(State) ->
    Body = create_body(State),
    R1 = post(State, Body, ?T40_KEY),
    ?assertEqual(200, maps:get(status, R1), {first_call, R1}),
    Body1 = maps:get(body, R1),
    R2 = post(State, Body, ?T40_KEY),
    ?assertEqual(200, maps:get(status, R2), {replay_status, R2}),
    ?assertEqual(Body1, maps:get(body, R2), {replay_body_differs, R1, R2}),
    ok.

t40_idem_conflict(State) ->
    Body = (create_body(State))#{<<"name">> => <<"intapi-p07d-other">>},
    R = post(State, Body, ?T40_KEY),
    ?assertEqual(409, maps:get(status, R), {case_id, <<"INT-40-IDEM-002">>, r, R}),
    ?assertEqual(<<"idempotency_conflict">>, error_code(R)),
    ok.

%%%===================================================================
%%% INT-41
%%%===================================================================

t41_valid(State) ->
    Chn = created_chn(State),
    V = chn_version(State, Chn),
    Body =
        #{
            <<"expected_version">> => V,
            <<"description">> => <<"intapi-p07d-desc">>
        },
    R = patch(State, Chn, Body, <<"intapi-t41-k1">>),
    ?assertEqual(200, maps:get(status, R), {case_id, <<"INT-41-PARAM-001">>, r, R}),
    Json = json(R),
    ?assertEqual(Chn, maps:get(<<"channel_id">>, Json)),
    ?assertEqual(<<"intapi-p07d-desc">>, maps:get(<<"description">>, Json)),
    {ok, [Row]} =
        elib_pg:query(
            maps:get(conn, State),
            <<"SELECT description FROM channel WHERE id = $1">>,
            [Chn]
        ),
    ?assertEqual(<<"intapi-p07d-desc">>, maps:get(<<"description">>, Row)),
    {ok, [_]} =
        elib_pg:query(
            maps:get(conn, State),
            <<
                "SELECT id FROM enterprise_audit_event"
                " WHERE action = 'channel.update' AND resource_id = $1"
            >>,
            [Chn]
        ),
    ok.

t41_only_version(State) ->
    Chn = created_chn(State),
    V = chn_version(State, Chn),
    Body = #{<<"expected_version">> => V},
    R = patch(State, Chn, Body, <<"intapi-t41-k2">>),
    ?assertEqual(400, maps:get(status, R), {case_id, <<"INT-41-PARAM-002">>, r, R}),
    ?assertEqual(<<"invalid_request">>, error_code(R)),
    ok.

t41_missing_version(State) ->
    Chn = created_chn(State),
    Body = #{<<"description">> => <<"no-ver">>},
    R = patch(State, Chn, Body, <<"intapi-t41-k3">>),
    ?assertEqual(400, maps:get(status, R), {case_id, <<"INT-41-PARAM-003">>, r, R}),
    ?assertEqual(<<"invalid_request">>, error_code(R)),
    ok.

t41_version_conflict(State) ->
    Chn = created_chn(State),
    Body =
        #{
            <<"expected_version">> => 999999,
            <<"description">> => <<"conflict">>
        },
    R = patch(State, Chn, Body, <<"intapi-t41-k4">>),
    ?assertEqual(409, maps:get(status, R), {case_id, <<"INT-41-PARAM-004">>, r, R}),
    ?assertEqual(<<"version_conflict">>, error_code(R)),
    ok.

t41_long_avatar(State) ->
    Chn = created_chn(State),
    V = chn_version(State, Chn),
    Body =
        #{
            <<"expected_version">> => V,
            <<"avatar">> => binary:copy(<<"a">>, 321)
        },
    R = patch(State, Chn, Body, <<"intapi-t41-k5">>),
    ?assertEqual(400, maps:get(status, R), {case_id, <<"INT-41-PARAM-005">>, r, R}),
    ?assertEqual(<<"invalid_request">>, error_code(R)),
    ok.

t41_unknown(State) ->
    Body =
        #{
            <<"expected_version">> => 1,
            <<"description">> => <<"ghost">>
        },
    R = patch(State, 995300999, Body, <<"intapi-t41-k6">>),
    ?assertEqual(404, maps:get(status, R), {case_id, <<"INT-41-PARAM-006">>, r, R}),
    ?assertEqual(<<"resource_not_found">>, error_code(R)),
    ok.

t41_idem_replay(State) ->
    %% 自包含对（bytes 例内冻结；跨例 description 已变）
    Chn = created_chn(State),
    V = chn_version(State, Chn),
    Body =
        #{
            <<"expected_version">> => V,
            <<"description">> => <<"intapi-p07d-desc">>
        },
    R1 = patch(State, Chn, Body, <<"intapi-t41-k7-replay">>),
    ?assertEqual(200, maps:get(status, R1), {first_call, R1}),
    Body1 = maps:get(body, R1),
    R2 = patch(State, Chn, Body, <<"intapi-t41-k7-replay">>),
    ?assertEqual(200, maps:get(status, R2), {replay_status, R2}),
    ?assertEqual(Body1, maps:get(body, R2), {replay_body_differs, R1, R2}),
    ok.

%%%===================================================================
%%% INT-42
%%%===================================================================

t42_archive(State) ->
    Chn = created_chn(State),
    V = chn_version(State, Chn),
    Body = #{<<"expected_version">> => V},
    R = archive(State, Chn, Body, <<"intapi-t42-k1">>),
    ?assertEqual(200, maps:get(status, R), {case_id, <<"INT-42-PARAM-001">>, r, R}),
    Json = json(R),
    ?assertEqual(0, maps:get(<<"status">>, Json)),
    {ok, [Row]} =
        elib_pg:query(
            maps:get(conn, State),
            <<"SELECT status FROM channel WHERE id = $1">>,
            [Chn]
        ),
    ?assertEqual(0, maps:get(<<"status">>, Row)),
    {ok, [_]} =
        elib_pg:query(
            maps:get(conn, State),
            <<
                "SELECT id FROM enterprise_audit_event"
                " WHERE action = 'channel.archive' AND resource_id = $1"
            >>,
            [Chn]
        ),
    ok.

t42_missing_version(State) ->
    Chn = created_chn(State),
    R = archive(State, Chn, #{}, <<"intapi-t42-k2">>),
    ?assertEqual(400, maps:get(status, R), {case_id, <<"INT-42-PARAM-002">>, r, R}),
    ?assertEqual(<<"invalid_request">>, error_code(R)),
    ok.

t42_replay(State) ->
    %% 自包含对：建第二频道+例内冻结 bytes（主频道已被 PARAM-001 归档）
    Chn = create_chn_http(State, <<"intapi-p07d-chn2">>, <<"intapi-t42-ws2">>),
    V = chn_version(State, Chn),
    Body = #{<<"expected_version">> => V},
    R1 = archive(State, Chn, Body, <<"intapi-t42-k3-replay">>),
    ?assertEqual(200, maps:get(status, R1), {first_call, R1}),
    Body1 = maps:get(body, R1),
    R2 = archive(State, Chn, Body, <<"intapi-t42-k3-replay">>),
    ?assertEqual(200, maps:get(status, R2), {replay_status, R2}),
    ?assertEqual(Body1, maps:get(body, R2), {replay_body_differs, R1, R2}),
    ok.

t42_rearchive(State) ->
    %% 自建第三频道：先归档再新 key 重归档 → 状态门 404
    Chn = create_chn_http(State, <<"intapi-p07d-chn3">>, <<"intapi-t42-ws3">>),
    V = chn_version(State, Chn),
    Body = #{<<"expected_version">> => V},
    RPre = archive(State, Chn, Body, <<"intapi-t42-k4-first">>),
    ?assertEqual(200, maps:get(status, RPre), {pre_archive, RPre}),
    R = archive(State, Chn, Body, <<"intapi-t42-k4-newexec">>),
    ?assertEqual(404, maps:get(status, R), {case_id, <<"INT-42-PARAM-004">>, r, R}),
    ?assertEqual(<<"resource_not_found">>, error_code(R)),
    ok.

t42_unknown(State) ->
    Body = #{<<"expected_version">> => 1},
    R = archive(State, 995300999, Body, <<"intapi-t42-k5">>),
    ?assertEqual(404, maps:get(status, R), {case_id, <<"INT-42-PARAM-005">>, r, R}),
    ?assertEqual(<<"resource_not_found">>, error_code(R)),
    ok.

%%%===================================================================
%%% Helpers
%%%===================================================================

create_body(State) ->
    #{
        <<"workspace_id">> => intbe02_http_support:fixture(ws_a1, State),
        <<"creator_user_id">> => intbe02_http_support:fixture(h_a1, State),
        <<"name">> => <<"intapi-p07d-chn">>,
        <<"description">> => <<"intapi created">>
    }.

created_chn(State) ->
    %% name 不被本套件改写 → 精确派生稳定
    {ok, [Row]} =
        elib_pg:query(
            maps:get(conn, State),
            <<
                "SELECT id FROM channel WHERE name = 'intapi-p07d-chn'"
                " ORDER BY id DESC LIMIT 1"
            >>,
            []
        ),
    maps:get(<<"id">>, Row).

chn_version(State, ChnId) ->
    {ok, [Row]} =
        elib_pg:query(
            maps:get(conn, State),
            <<"SELECT version FROM channel WHERE id = $1">>,
            [ChnId]
        ),
    maps:get(<<"version">>, Row).

%% 经真实 INT-40 建频道并按精确名派生 id（归档族每例独立载体）
create_chn_http(State, Name, IdemKey) ->
    Body = (create_body(State))#{<<"name">> => Name},
    R = post(State, Body, IdemKey),
    ?assertEqual(200, maps:get(status, R), {fixture_create, Name, R}),
    {ok, [Row]} =
        elib_pg:query(
            maps:get(conn, State),
            <<"SELECT id FROM channel WHERE name = $1 ORDER BY id DESC LIMIT 1">>,
            [Name]
        ),
    maps:get(<<"id">>, Row).

post(State, Body, IdemKey) ->
    send(State, <<"POST">>, ?PATH_LIST, Body, IdemKey).

patch(State, ChnId, Body, IdemKey) ->
    send(State, <<"PATCH">>, chn_path(ChnId), Body, IdemKey).

archive(State, ChnId, Body, IdemKey) ->
    send(State, <<"DELETE">>, chn_path(ChnId), Body, IdemKey).

chn_path(ChnId) ->
    ChnBin = integer_to_binary(ChnId),
    <<?PATH_LIST/binary, "/", ChnBin/binary>>.

send(State, Method, Path, Body, IdemKey) ->
    Headers = maps:merge(
        intbe02_http_support:auth(maps:get(cred_a, State)),
        intbe02_http_support:idem(IdemKey)
    ),
    intbe02_http_support:http(maps:get(port, State), Method, Path, Body, Headers).

error_code(R) ->
    Error = maps:get(<<"error">>, jsone:decode(maps:get(body, R))),
    maps:get(<<"code">>, Error).

json(R) ->
    jsone:decode(maps:get(body, R)).
