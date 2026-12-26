%% INT-65 参数级真实 HTTP 矩阵（POST /api/internal/v1/workspaces/{id}/members/governance）。
%%
%% R05c（IMBOY_Internal_API_ROOT）：工作区成员治理命令的参数语义——
%% 恰好双键（action+external_user_id）信封、action 四值、NUL 拒、
%% 未映射身份 422、未知工作区 404、主 Owner 目标不可治理 400、
%% 幂等 required（缺键 400 / 同键重放 / 同键异体 409）、无应用参数语义
%% （application_id 作为多余键拒绝）、审计行按 integration 系统口径。
%%
%% 载体：intbe02_sso_support 种子系统 + harness ws_a1（Owner 取自 DB，
%% 成员 H_A1/H_A2/H_A3/PRIN_A）；治理目标 ext_h2→H_A2（套件尾例复位
%% active）。owner 负例在 setup 种 OWNER_A 映射（源内唯一，不碰既有行）。
%% 执行：`IMBOYENV=test EUNIT_CONFIG=config/sys.intapi-test.config
%% gmake eunit t=enterprise_workspace_governance_param_http_tests`。
-module(enterprise_workspace_governance_param_http_tests).

-include_lib("eunit/include/eunit.hrl").

-define(KEY_SUSPEND, <<"wg-param-suspend-k1">>).
-define(GHOST_WS, 995300999).

%%%===================================================================
%%% Suite
%%%===================================================================

workspace_governance_matrix_test_() ->
    {timeout, 900, {setup, fun setup/0, fun teardown/1, fun build_cases/1}}.

setup() ->
    State0 = intbe02_sso_support:setup_all(),
    ok = intbe02_http_support:cover(<<"INT-65">>, State0),
    #{conn := C} = State0,
    %% owner 不可治理负例载体：本源新映射工作区 Owner（active_human_snapshot
    %% 命中 workspace.owner_id → invalid_request 分支）
    Ws1 = intbe02_http_support:fixture(ws_a1, State0),
    {ok, [Owner]} =
        elib_pg:query(C, <<"SELECT owner_id FROM workspace WHERE id = $1">>, [Ws1]),
    ok = intbe02_http_support:sql_exec(
        C,
        <<
            "INSERT INTO enterprise_external_identity"
            " (id,organization_id,integration_system_id,external_user_id,user_id,status)"
            " VALUES($1,$2,$3,$4,$5,'active')"
        >>,
        [
            elib_tsid:generate(enterprise_external_identity),
            intbe02_http_support:fixture(org_a, State0),
            sso_system_id(State0),
            <<"wg-param-ext-owner">>,
            maps:get(<<"owner_id">>, Owner)
        ]
    ),
    State0.

teardown(State) ->
    intbe02_http_support:teardown_all(State).

build_cases(State) ->
    [
        {<<"INT-65-PARAM-001 valid suspend -> 200 removed + DB + integration audit">>, fun() ->
            t65_suspend(State)
        end},
        {<<"INT-65-PARAM-002 missing Idempotency-Key -> 400 invalid_request">>, fun() ->
            t65_no_idem(State)
        end},
        {<<"INT-65-PARAM-003 missing action -> 400 invalid_request">>, fun() ->
            t65_missing_action(State)
        end},
        {<<"INT-65-PARAM-004 unknown action -> 400 invalid_request">>, fun() ->
            t65_unknown_action(State)
        end},
        {<<"INT-65-PARAM-005 extra application_id key -> 400 invalid_request">>, fun() ->
            t65_application_key(State)
        end},
        {<<"INT-65-PARAM-006 NUL in external_user_id -> 400 invalid_request">>, fun() ->
            t65_nul_id(State)
        end},
        {<<"INT-65-PARAM-007 unmapped external_user_id -> 422 identity_not_mapped">>, fun() ->
            t65_unmapped(State)
        end},
        {<<"INT-65-PARAM-008 unknown workspace -> 404 resource_not_found">>, fun() ->
            t65_unknown_workspace(State)
        end},
        {<<"INT-65-PARAM-009 workspace owner target -> 400 invalid_request">>, fun() ->
            t65_owner_target(State)
        end},
        {<<"INT-65-IDEM-001 same key same bytes -> stored response replayed">>, fun() ->
            t65_idem_replay(State)
        end},
        {<<"INT-65-IDEM-002 same key different body -> 409 idempotency_conflict">>, fun() ->
            t65_idem_conflict(State)
        end},
        {<<"INT-65-PARAM-010 valid restore -> 200 active + DB restored">>, fun() ->
            t65_restore(State)
        end}
    ].

%%%===================================================================
%%% Cases
%%%===================================================================

t65_suspend(State) ->
    R = send(State, suspend_body(), ?KEY_SUSPEND),
    ?assertEqual(200, maps:get(status, R), {case_id, <<"INT-65-PARAM-001">>, r, R}),
    Json = json(R),
    Ws = intbe02_http_support:fixture(ws_a1, State),
    Ext = ext_target(),
    ?assertEqual(Ws, maps:get(<<"workspace_id">>, Json)),
    ?assertEqual(Ext, maps:get(<<"external_user_id">>, Json)),
    ?assertEqual(<<"suspend">>, maps:get(<<"action">>, Json)),
    ?assertEqual(<<"removed">>, maps:get(<<"status">>, Json)),
    #{conn := C} = State,
    Uid = intbe02_http_support:fixture(h_a2, State),
    {ok, [Row]} =
        elib_pg:query(
            C,
            <<"SELECT status FROM workspace_member WHERE workspace_id = $1 AND user_id = $2">>,
            [Ws, Uid]
        ),
    ?assertEqual(<<"removed">>, maps:get(<<"status">>, Row)),
    SysId = sso_system_id(State),
    {ok, [Audit]} =
        elib_pg:query(
            C,
            <<
                "SELECT actor_role, detail FROM enterprise_audit_event"
                " WHERE action = 'workspace.member.governed' AND resource_id = $1"
                "   AND detail->>'user_id' = $2"
            >>,
            [Ws, integer_to_binary(Uid)]
        ),
    ?assertEqual(<<"enterprise_integration_system">>, maps:get(<<"actor_role">>, Audit)),
    %% 池连接仅装时间戳 codec：jsonb 列回文本，需解码
    Detail = jsone:decode(maps:get(<<"detail">>, Audit)),
    ?assertEqual(<<"integration_system">>, maps:get(<<"source_kind">>, Detail)),
    ?assertEqual(SysId, maps:get(<<"source_id">>, Detail)),
    ?assertNot(maps:is_key(<<"origin_application_id">>, Detail)),
    ?assertNot(maps:is_key(<<"application_id">>, Detail)),
    ok.

t65_no_idem(State) ->
    R = intbe02_sso_support:sys_http(State, <<"POST">>, path(State), suspend_body(), #{}),
    ?assertEqual(400, maps:get(status, R), {case_id, <<"INT-65-PARAM-002">>, r, R}),
    ?assertEqual(<<"invalid_request">>, error_code(R)),
    ok.

t65_missing_action(State) ->
    R = send(State, #{<<"external_user_id">> => ext_target()}, <<"wg-param-k3">>),
    ?assertEqual(400, maps:get(status, R), {case_id, <<"INT-65-PARAM-003">>, r, R}),
    ?assertEqual(<<"invalid_request">>, error_code(R)),
    ok.

t65_unknown_action(State) ->
    Body = #{<<"action">> => <<"kick">>, <<"external_user_id">> => ext_target()},
    R = send(State, Body, <<"wg-param-k4">>),
    ?assertEqual(400, maps:get(status, R), {case_id, <<"INT-65-PARAM-004">>, r, R}),
    ?assertEqual(<<"invalid_request">>, error_code(R)),
    ok.

t65_application_key(State) ->
    %% 无应用参数语义：application_id 是本命令信封外的未知键（恰好双键）
    Body = (suspend_body())#{<<"application_id">> => 995900001},
    R = send(State, Body, <<"wg-param-k5">>),
    ?assertEqual(400, maps:get(status, R), {case_id, <<"INT-65-PARAM-005">>, r, R}),
    ?assertEqual(<<"invalid_request">>, error_code(R)),
    ok.

t65_nul_id(State) ->
    Body = (suspend_body())#{<<"external_user_id">> => <<"wg-param-nul", 0, "id">>},
    R = send(State, Body, <<"wg-param-k6">>),
    ?assertEqual(400, maps:get(status, R), {case_id, <<"INT-65-PARAM-006">>, r, R}),
    ?assertEqual(<<"invalid_request">>, error_code(R)),
    ok.

t65_unmapped(State) ->
    Body = (suspend_body())#{<<"external_user_id">> => <<"wg-param-no-such-person">>},
    R = send(State, Body, <<"wg-param-k7">>),
    ?assertEqual(422, maps:get(status, R), {case_id, <<"INT-65-PARAM-007">>, r, R}),
    ?assertEqual(<<"identity_not_mapped">>, error_code(R)),
    ok.

t65_unknown_workspace(State) ->
    R = send_workspace(State, ?GHOST_WS, suspend_body(), <<"wg-param-k8">>),
    ?assertEqual(404, maps:get(status, R), {case_id, <<"INT-65-PARAM-008">>, r, R}),
    ?assertEqual(<<"resource_not_found">>, error_code(R)),
    ok.

t65_owner_target(State) ->
    %% 主 Owner 不可被本命令治理：映射命中 workspace.owner_id → invalid_request
    Body = (suspend_body())#{<<"external_user_id">> => <<"wg-param-ext-owner">>},
    R = send(State, Body, <<"wg-param-k9">>),
    ?assertEqual(400, maps:get(status, R), {case_id, <<"INT-65-PARAM-009">>, r, R}),
    ?assertEqual(<<"invalid_request">>, error_code(R)),
    ok.

t65_idem_replay(State) ->
    %% 同键同字节重放（PARAM-001 已写收据；期间无同键异体消费）
    R1 = send(State, suspend_body(), ?KEY_SUSPEND),
    ?assertEqual(200, maps:get(status, R1), {replay_status, R1}),
    ?assertEqual(<<"true">>, replayed(R1)),
    Json = json(R1),
    ?assertEqual(<<"suspend">>, maps:get(<<"action">>, Json)),
    ?assertEqual(<<"removed">>, maps:get(<<"status">>, Json)),
    ok.

t65_idem_conflict(State) ->
    %% 同键异体：restore 语义换体 → 摘要漂移 409（收据阶段判定，不触目标）
    Body = (suspend_body())#{<<"action">> => <<"restore">>},
    R = send(State, Body, ?KEY_SUSPEND),
    ?assertEqual(409, maps:get(status, R), {case_id, <<"INT-65-IDEM-002">>, r, R}),
    ?assertEqual(<<"idempotency_conflict">>, error_code(R)),
    ok.

t65_restore(State) ->
    %% 套件收尾：治理目标复位 active（harness 夹具卫生）
    Body = (suspend_body())#{<<"action">> => <<"restore">>},
    R = send(State, Body, <<"wg-param-restore-k1">>),
    ?assertEqual(200, maps:get(status, R), {case_id, <<"INT-65-PARAM-010">>, r, R}),
    Json = json(R),
    ?assertEqual(<<"restore">>, maps:get(<<"action">>, Json)),
    ?assertEqual(<<"active">>, maps:get(<<"status">>, Json)),
    #{conn := C} = State,
    Ws = intbe02_http_support:fixture(ws_a1, State),
    Uid = intbe02_http_support:fixture(h_a2, State),
    {ok, [Row]} =
        elib_pg:query(
            C,
            <<"SELECT status FROM workspace_member WHERE workspace_id = $1 AND user_id = $2">>,
            [Ws, Uid]
        ),
    ?assertEqual(<<"active">>, maps:get(<<"status">>, Row)),
    ok.

%%%===================================================================
%%% Helpers
%%%===================================================================

ext_target() ->
    intbe02_http_support:fixture(ext_h2, x).

suspend_body() ->
    #{
        <<"action">> => <<"suspend">>,
        <<"external_user_id">> => ext_target()
    }.

path(State) ->
    Ws = integer_to_binary(intbe02_http_support:fixture(ws_a1, State)),
    <<"/api/internal/v1/workspaces/", Ws/binary, "/members/governance">>.

send(State, Body, Key) ->
    send_workspace(State, intbe02_http_support:fixture(ws_a1, State), Body, Key).

send_workspace(State, WsId, Body, Key) ->
    Ws = integer_to_binary(WsId),
    Path = <<"/api/internal/v1/workspaces/", Ws/binary, "/members/governance">>,
    intbe02_sso_support:sys_http(State, <<"POST">>, Path, Body, intbe02_http_support:idem(Key)).

sso_system_id(State) ->
    maps:get(system_id, maps:get(sso, State)).

replayed(R) ->
    intbe02_http_support:json_header_val(R, <<"idempotent-replayed">>).

error_code(R) ->
    Error = maps:get(<<"error">>, jsone:decode(maps:get(body, R))),
    maps:get(<<"code">>, Error).

json(R) ->
    jsone:decode(maps:get(body, R)).
