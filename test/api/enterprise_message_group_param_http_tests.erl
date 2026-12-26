%%% @doc INT-10 POST /api/internal/v1/groups/{group_id}/messages 参数级真实
%%% HTTP 集成测试（P04d：群写口；A1-d 缺口 INT-10 HTTP 参数负例 0）。
%%%
%%% 断言基准 = handler/logic 实际行为（enterprise_message_logic 群分支）：
%%%  * 群边界四真值：非群成员 human sender → 403 organization_boundary_violation；
%%%    system 态无目标 grant → 403 organization_boundary_violation；
%%%    群不存在/跨 org → 404 resource_not_found；ws 非 active → 404
%%%    resource_not_found（workspace_not_active）；
%%%  * body 语义与 INT-09 共用（INV-5/BE08/content 界 smoke）；
%%%  * INT-10 body 无 recipient_user_id 键——出现被静默忽略 → 200（无
%%%    白名单拒单的对照真值）；
%%%  * 成功=200 骨架 + msg_c2g 行（from_id=human uid / system 影子账号）；
%%%  * 幂等 digest 按具体群路径（handler group_path）——同 key 换 group_id
%%%    → 409 idempotency_conflict。
%%%
%%% R08（IMBOY_Internal_API_ROOT）：R04 应用凭证域退役后全链走 ibs_ 系统腿
%%% ——setup 换 intbe02_sso_support:setup_all/0（系统 995901 绑定 org_a），
%%% 请求头换 sys_headers/1；映射 ext_sub→H_A1（grp_human 成员）、
%%% ext_h2→H_A2（非成员负例）。种子：grp_human 目标 grant（系统发送正例）
%%% 与 WS_A1 无 grant 对照群 995305（403 负例）。非数字 group_id 的中间件
%%% 真值以首跑实证后钉死（INT-56 CD-025 先例：无 TSID 形校验则落查无）。
%%% 执行：`IMBOYENV=test EUNIT_CONFIG=config/sys.intapi-test.config
%%% make eunit t=enterprise_message_group_param_http_tests`。
-module(enterprise_message_group_param_http_tests).

-include_lib("eunit/include/eunit.hrl").

-define(NO_GRANT_GRP, 995305).

%%%===================================================================
%%% Suite
%%%===================================================================

message_group_param_matrix_test_() ->
    {timeout, 900, {setup, fun setup/0, fun teardown/1, fun build_cases/1}}.

setup() ->
    State0 = intbe02_sso_support:setup_all(),
    #{conn := C} = State0,
    SysId = sso_system_id(State0),
    OrgA = intbe02_http_support:fixture(org_a, State0),
    Grp = intbe02_http_support:fixture(grp_human, State0),
    ok = enterprise_announcement_target_grant_repo:replace_tx(
        C, SysId, OrgA, [{group, Grp}]
    ),
    ok = seed_no_grant_group(
        C,
        intbe02_http_support:fixture(ws_a1, State0),
        intbe02_http_support:fixture(h_a1, State0)
    ),
    State0.

teardown(State) ->
    intbe02_sso_support:teardown_all(State).

build_cases(State) ->
    ok = intbe02_http_support:cover(<<"INT-10">>, State),
    [
        %% ---- 正例 + 副作用 ----
        {<<"INT-10-PARAM-001 human member text -> 200 + msg_c2g(from=H_A1)">>, fun() ->
            t_valid_human(State)
        end},
        {<<"INT-10-PARAM-002 system text -> 200 + msg_c2g(from=shadow account)">>, fun() ->
            t_valid_system(State)
        end},

        %% ---- 群边界 ----
        {<<"INT-10-PARAM-003 non-member human sender -> 403 organization_boundary_violation">>,
            fun() -> t_non_member_sender(State) end},
        {<<"INT-10-PARAM-004 system mode without target grant -> 403 boundary, no row">>, fun() ->
            t_system_mode_no_grant(State)
        end},
        {<<"INT-10-PARAM-005 unknown group -> 404 resource_not_found">>, fun() ->
            t_unknown_group(State)
        end},
        {<<"INT-10-PARAM-006 non-numeric group_id -> middleware/handler truth">>, fun() ->
            t_non_numeric_group(State)
        end},
        {<<"INT-10-PARAM-007 archived workspace -> 404 workspace_not_active">>, fun() ->
            t_archived_workspace(State)
        end},

        %% ---- body 语义 smoke（与 INT-09 共用逻辑）----
        {<<"INT-10-PARAM-008 recipient_user_id key silently ignored -> 200">>, fun() ->
            t_recipient_key_ignored(State)
        end},
        {<<"INT-10-PARAM-009 human mode missing sender_user_id -> 400">>, fun() ->
            t_human_no_sender(State)
        end},
        {<<"INT-10-PARAM-010 content 4001B -> 400 invalid_request">>, fun() ->
            t_content_too_long(State)
        end},
        {<<"INT-10-PARAM-011 forbidden as_user_id -> 400 (INV-5)">>, fun() ->
            t_forbidden_as_user(State)
        end},

        %% ---- 幂等（digest 含群路径）----
        {<<"INT-10-IDEM-001 same key same body replay -> stored response, no second row">>, fun() ->
                t_idem_replay(State)
            end},
        {<<"INT-10-IDEM-002 same key different group path -> 409 idempotency_conflict">>, fun() ->
            t_idem_conflict_group_path(State)
        end}
    ].

%%%===================================================================
%%% Cases
%%%===================================================================

t_valid_human(State) ->
    Grp = intbe02_http_support:fixture(grp_human, State),
    Body = human_body(State),
    R = post(State, Grp, Body, <<"intapi-t10-k1">>),
    ?assertEqual(200, maps:get(status, R), {case_id, <<"INT-10-PARAM-001">>, r, R}),
    Json = json(R),
    MsgId = maps:get(<<"msg_id">>, Json),
    ?assertEqual(<<"human">>, maps:get(<<"sender_kind">>, Json)),
    FromUid = intbe02_http_support:fixture(h_a1, State),
    {ok, [Row]} =
        elib_pg:query(
            maps:get(conn, State),
            <<"SELECT from_id FROM msg_c2g WHERE msg_id = $1">>,
            [MsgId]
        ),
    ?assertEqual(FromUid, maps:get(<<"from_id">>, Row)),
    {ok, [Origin]} =
        elib_pg:query(
            maps:get(conn, State),
            <<
                "SELECT sender_kind, sender_user_id, application_id, integration_system_id"
                " FROM enterprise_message_origin WHERE msg_id = $1"
            >>,
            [MsgId]
        ),
    ?assertEqual(<<"human">>, maps:get(<<"sender_kind">>, Origin)),
    ?assertEqual(FromUid, maps:get(<<"sender_user_id">>, Origin)),
    ?assertEqual(null, maps:get(<<"application_id">>, Origin)),
    ?assertEqual(sso_system_id(State), maps:get(<<"integration_system_id">>, Origin)),
    ok.

t_valid_system(State) ->
    Grp = intbe02_http_support:fixture(grp_human, State),
    Body = group_body(State, <<"system text to group">>),
    R = post(State, Grp, Body, <<"intapi-t10-k2">>),
    ?assertEqual(200, maps:get(status, R), {case_id, <<"INT-10-PARAM-002">>, r, R}),
    Json = json(R),
    MsgId = maps:get(<<"msg_id">>, Json),
    SysId = sso_system_id(State),
    ?assertEqual(<<"system">>, maps:get(<<"sender_kind">>, Json)),
    ?assertEqual(SysId, maps:get(<<"integration_system_id">>, Json)),
    ?assertEqual(<<"integration_system">>, maps:get(<<"origin_kind">>, Json)),
    ?assertEqual(null, maps:get(<<"origin_application_id">>, Json)),
    {ok, [Row]} =
        elib_pg:query(
            maps:get(conn, State),
            <<"SELECT from_id FROM msg_c2g WHERE msg_id = $1">>,
            [MsgId]
        ),
    {ok, [Shadow]} =
        elib_pg:query(
            maps:get(conn, State),
            <<"SELECT id FROM \"user\" WHERE account = $1">>,
            [<<"esys_", (integer_to_binary(SysId))/binary>>]
        ),
    ?assertEqual(maps:get(<<"id">>, Shadow), maps:get(<<"from_id">>, Row)),
    {ok, [Origin]} =
        elib_pg:query(
            maps:get(conn, State),
            <<
                "SELECT origin_kind, sender_kind, sender_user_id, application_id,"
                " integration_system_id"
                " FROM enterprise_message_origin WHERE msg_id = $1"
            >>,
            [MsgId]
        ),
    ?assertEqual(<<"integration_system">>, maps:get(<<"origin_kind">>, Origin)),
    ?assertEqual(<<"system">>, maps:get(<<"sender_kind">>, Origin)),
    ?assertEqual(null, maps:get(<<"sender_user_id">>, Origin)),
    ?assertEqual(null, maps:get(<<"application_id">>, Origin)),
    ?assertEqual(SysId, maps:get(<<"integration_system_id">>, Origin)),
    ok.

t_non_member_sender(State) ->
    %% EXT_H2↔H_A2 有映射但非 grp_human 成员 → 403 边界（零新行）
    Grp = intbe02_http_support:fixture(grp_human, State),
    Body = (human_body(State))#{
        <<"sender_user_id">> => intbe02_http_support:fixture(ext_h2, State)
    },
    {ok, Before} =
        elib_pg:query(
            maps:get(conn, State), <<"SELECT msg_id FROM msg_c2g">>, []
        ),
    R = post(State, Grp, Body, <<"intapi-t10-k3">>),
    ?assertEqual(403, maps:get(status, R), {case_id, <<"INT-10-PARAM-003">>, r, R}),
    ?assertEqual(<<"organization_boundary_violation">>, error_code(R)),
    {ok, After} =
        elib_pg:query(
            maps:get(conn, State), <<"SELECT msg_id FROM msg_c2g">>, []
        ),
    ?assertEqual(length(Before), length(After), {denied_should_not_insert, After}),
    ok.

t_system_mode_no_grant(State) ->
    %% R08：system 发送须当前系统在该组织上有目标 grant——无 grant 群
    %% （995305，WS_A1 active、status=1、scope=workspace）→ 403 boundary，
    %% 零落库。
    Body = group_body(State, <<"system try">>),
    {ok, Before} =
        elib_pg:query(maps:get(conn, State), <<"SELECT msg_id FROM msg_c2g">>, []),
    R = post(State, ?NO_GRANT_GRP, Body, <<"intapi-t10-k4">>),
    ?assertEqual(403, maps:get(status, R), {case_id, <<"INT-10-PARAM-004">>, r, R}),
    ?assertEqual(<<"organization_boundary_violation">>, error_code(R)),
    {ok, After} =
        elib_pg:query(maps:get(conn, State), <<"SELECT msg_id FROM msg_c2g">>, []),
    ?assertEqual(length(Before), length(After), {denied_should_not_insert, After}),
    ok.

t_unknown_group(State) ->
    R = post(State, 995300999, group_body(State, <<"x">>), <<"intapi-t10-k5">>),
    ?assertEqual(404, maps:get(status, R), {case_id, <<"INT-10-PARAM-005">>, r, R}),
    ?assertEqual(<<"resource_not_found">>, error_code(R)),
    ok.

t_non_numeric_group(State) ->
    %% 真值（r1 实证）：非数字 group_id 被 400 invalid_request 拦
    %% （群 handler guard is_integer(GroupId), GroupId > 0 生效；与
    %% INT-56 CD-025 无守卫直落 404 形成对照）
    R = post(State, <<"not-a-tsid">>, group_body(State, <<"x">>), <<"intapi-t10-k6">>),
    ?assertEqual(400, maps:get(status, R), {case_id, <<"INT-10-PARAM-006">>, r, R}),
    ?assertEqual(<<"invalid_request">>, error_code(R)),
    ok.

t_archived_workspace(State) ->
    %% 临时群挂 WS_A2，归档 WS_A2 → 404 workspace_not_active（用后恢复）
    C = maps:get(conn, State),
    WsA2 = intbe02_http_support:fixture(ws_a2, State),
    OwnerA = intbe02_http_support:fixture(h_a1, State),
    TmpGrp = 995302,
    %% 表形镜像 intbe02_http_support:seed_group（"group" 表，status 整型；
    %% 整型列走字符串拼接——42P18 indeterminate_datatype 先例）
    GrpSql =
        iolist_to_binary([
            <<
                "INSERT INTO \"group\" (id, type, join_limit, owner_uid, creator_uid,"
                " member_max, member_count, title, status, scope, workspace_id,"
                " created_at, updated_at) VALUES ("
            >>,
            integer_to_binary(TmpGrp),
            <<", 2, 3, ">>,
            integer_to_binary(OwnerA),
            <<", ">>,
            integer_to_binary(OwnerA),
            <<", 500, 1, 'intapi-t10-archived', 1, 'workspace', ">>,
            integer_to_binary(WsA2),
            <<", CURRENT_TIMESTAMP, CURRENT_TIMESTAMP) ON CONFLICT (id) DO NOTHING">>
        ]),
    {ok, _} = elib_pg:query(C, GrpSql, []),
    {ok, _} =
        elib_pg:query(
            C, <<"UPDATE workspace SET status = 'archived' WHERE id = $1">>, [WsA2]
        ),
    try
        R = post(State, TmpGrp, group_body(State, <<"x">>), <<"intapi-t10-k7">>),
        ?assertEqual(404, maps:get(status, R), {case_id, <<"INT-10-PARAM-007">>, r, R}),
        ?assertEqual(<<"resource_not_found">>, error_code(R))
    after
        {ok, _} =
            elib_pg:query(
                C, <<"UPDATE workspace SET status = 'active' WHERE id = $1">>, [WsA2]
            )
    end,
    ok.

t_recipient_key_ignored(State) ->
    %% INT-10 body 无 recipient 键；handler 无白名单（params_to_input 全收）
    %% 群分支不读 recipient_user_id → 静默忽略 200
    Grp = intbe02_http_support:fixture(grp_human, State),
    Body = (human_body(State))#{
        <<"recipient_user_id">> => intbe02_http_support:fixture(ext_h2, State)
    },
    R = post(State, Grp, Body, <<"intapi-t10-k8">>),
    ?assertEqual(200, maps:get(status, R), {case_id, <<"INT-10-PARAM-008">>, r, R}),
    ok.

t_human_no_sender(State) ->
    Grp = intbe02_http_support:fixture(grp_human, State),
    Body = (group_body(State, <<"x">>))#{<<"sender_mode">> => <<"human">>},
    R = post(State, Grp, Body, <<"intapi-t10-k9">>),
    ?assertEqual(400, maps:get(status, R), {case_id, <<"INT-10-PARAM-009">>, r, R}),
    ?assertEqual(<<"invalid_request">>, error_code(R)),
    ok.

t_content_too_long(State) ->
    Grp = intbe02_http_support:fixture(grp_human, State),
    Body = group_body(State, binary:copy(<<"c">>, 4001)),
    R = post(State, Grp, Body, <<"intapi-t10-k10">>),
    ?assertEqual(400, maps:get(status, R), {case_id, <<"INT-10-PARAM-010">>, r, R}),
    ?assertEqual(<<"invalid_request">>, error_code(R)),
    ok.

t_forbidden_as_user(State) ->
    Grp = intbe02_http_support:fixture(grp_human, State),
    Body = (group_body(State, <<"x">>))#{<<"as_user_id">> => 995011},
    R = post(State, Grp, Body, <<"intapi-t10-k11">>),
    ?assertEqual(400, maps:get(status, R), {case_id, <<"INT-10-PARAM-011">>, r, R}),
    ?assertEqual(<<"invalid_request">>, error_code(R)),
    ok.

t_idem_replay(State) ->
    %% 重放 PARAM-001 的 key+字节同 body（存证响应原样回放，零新行）
    Grp = intbe02_http_support:fixture(grp_human, State),
    R1 = post(State, Grp, human_body(State), <<"intapi-t10-k1">>),
    ?assertEqual(200, maps:get(status, R1), {first_call, R1}),
    Body1 = maps:get(body, R1),
    R2 = post(State, Grp, human_body(State), <<"intapi-t10-k1">>),
    ?assertEqual(200, maps:get(status, R2), {replay_status, R2}),
    ?assertEqual(Body1, maps:get(body, R2), {replay_body_differs, R1, R2}),
    MsgId = maps:get(<<"msg_id">>, json(R1)),
    {ok, Rows} =
        elib_pg:query(
            maps:get(conn, State),
            <<"SELECT msg_id FROM msg_c2g WHERE msg_id = $1">>,
            [MsgId]
        ),
    ?assertEqual(1, length(Rows), {replay_should_not_insert, Rows}),
    ok.

t_idem_conflict_group_path(State) ->
    %% digest 按具体群路径：同 key 换目标群（grp_b=WS_B1）→ conflict。
    %% 注意 grp_b 属 Org_B（跨 org 应用面）——若 truth=403 边界则改断言；
    %% 首跑实证后钉死。
    GrpB = intbe02_http_support:fixture(grp_b, State),
    Body = group_body(State, <<"system text to group">>),
    R = post(State, GrpB, Body, <<"intapi-t10-k2">>),
    ?assertEqual(409, maps:get(status, R), {case_id, <<"INT-10-IDEM-002">>, r, R}),
    ?assertEqual(<<"idempotency_conflict">>, error_code(R)),
    ok.

%%%===================================================================
%%% Helpers
%%%===================================================================

%% system 态最小合法群 body（ibs_ 源；目标授权由 setup 种）
group_body(_State, Content) ->
    #{
        <<"sender_mode">> => <<"system">>,
        <<"msg_type">> => <<"text">>,
        <<"content">> => Content
    }.

%% human 态（EXT_SUB↔H_A1；grp_human 唯一成员）
human_body(State) ->
    (group_body(State, <<"member text to group">>))#{
        <<"sender_mode">> => <<"human">>,
        <<"sender_user_id">> => sso_ext_sub(State)
    }.

post(State, GroupId, Body, IdemKey) ->
    GrpBin =
        case GroupId of
            N when is_integer(N) -> integer_to_binary(N);
            B when is_binary(B) -> B
        end,
    Path = <<"/api/internal/v1/groups/", GrpBin/binary, "/messages">>,
    intbe02_sso_support:sys_http(
        State, <<"POST">>, Path, Body, intbe02_http_support:idem(IdemKey)
    ).

sso_system_id(State) ->
    maps:get(system_id, maps:get(sso, State)).

sso_ext_sub(State) ->
    maps:get(ext_sub, maps:get(sso, State)).

%% 无 grant 对照群（WS_A1 active、status=1、scope=workspace——只缺 system grant）
seed_no_grant_group(C, WsA1, OwnerUid) ->
    Sql =
        iolist_to_binary([
            <<
                "INSERT INTO \"group\" (id, type, join_limit, owner_uid, creator_uid,"
                " member_max, member_count, title, status, scope, workspace_id,"
                " created_at, updated_at) VALUES ("
            >>,
            integer_to_binary(?NO_GRANT_GRP),
            <<", 2, 3, ">>,
            integer_to_binary(OwnerUid),
            <<", ">>,
            integer_to_binary(OwnerUid),
            <<", 500, 1, 'intapi-t10-nogrant', 1, 'workspace', ">>,
            integer_to_binary(WsA1),
            <<", CURRENT_TIMESTAMP, CURRENT_TIMESTAMP) ON CONFLICT (id) DO NOTHING">>
        ]),
    {ok, _} = elib_pg:query(C, Sql, []),
    ok.

error_code(R) ->
    Error = maps:get(<<"error">>, jsone:decode(maps:get(body, R))),
    maps:get(<<"code">>, Error).

json(R) ->
    jsone:decode(maps:get(body, R)).
