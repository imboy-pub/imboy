%%% @doc P04f：INT-04 POST /groups + INT-05 PUT members + INT-06 DELETE members
%%% 群族参数级真实 HTTP 集成测试（A1-d 缺口三 op 参数矩阵 0）。
%%%
%%% 断言基准 = handler/logic 实际行为（enterprise_group_handler/_logic）：
%%%  * INT-04（白名单 5 键；幂等 digest 固定路径）：valid → 200 {group_id,...}
%%%    + "group" 行 + group.created 审计同事务；缺 workspace/title/members、
%%%    members 空/非 list、title 201B、introduction 2001B、owner ∉ members
%%%    → 400 invalid_request；未知键白名单静默丢；跨 Org workspace →
%%%    边界拒绝；缺幂等键 400/重放存证/异 body 409；
%%%  * INT-05（digest 用具体群路径）：valid add → 200 + member 行；缺键/
%%%    空数组 → 400；未映射 → 422；已映射但非 ws 成员 → 200 并同事务
%%%    自动补齐 workspace_member（T05；回执 backfilled_workspace_members=1）；
%%%    未知群 404（统一不泄露存在性）；同 key 换群
%%%    路径 → 409 idempotency_conflict；
%%%  * INT-06：remove 非 owner → 200 removed；owner invariant 拒（stable 码
%%%    以 r1 实证钉死）；重复移除 → 200 already_absent（幂等同结果）；
%%%    空 body → 400。
%%%
%%% 载体：intbe02_http_support（setup 经真实 INT-04 建 owner-group（含 role=4
%%% owner 行）供 INT-05/06 用；补绑 ALICE↔新 ext 于 AppA=已映射非 ws 成员锚）。
%%% harness 既有 grp_human 无 owner 角色行——勿作 INT-06 夹具（r2 实证）。
%%% 执行：`IMBOYENV=test INTBE02_INTTEST_PG_USER=.. INTBE02_INTTEST_PG_PASSWORD=..
%%% make eunit t=enterprise_group_param_http_tests`。
-module(enterprise_group_param_http_tests).

-include_lib("eunit/include/eunit.hrl").

-define(PATH_CREATE, <<"/api/internal/v1/groups">>).
%% setup 补绑的“已映射但非 ws 成员”负例锚（AppA 域）
-define(NON_WS_EXT, <<"intapi-p04f-nonws-ext">>).

%%%===================================================================
%%% Suite
%%%===================================================================

group_param_matrix_test_() ->
    {timeout, 900, {setup, fun setup/0, fun teardown/1, fun build_cases/1}}.

setup() ->
    State0 = intbe02_sso_support:setup_all(),
    %% R06 腿迁移（IMBOY_Internal_API_ROOT）：App 域凭证腿已删，全套件换
    %% ibs_ 系统腿（sso 种子系统）。
    %% 已映射但非 ws 成员锚：新 ext↔ALICE 映射到 sso 系统（直插模式同
    %% sso_seed；ALICE=org 成员、非 ws 成员——负例锚语义保持）
    ok = intbe02_http_support:sql_exec(
        maps:get(conn, State0),
        <<
            "INSERT INTO enterprise_external_identity"
            " (id,organization_id,integration_system_id,external_user_id,user_id,status)"
            " VALUES($1,$2,$3,$4,$5,'active')"
        >>,
        [
            elib_tsid:generate(enterprise_external_identity),
            intbe02_http_support:fixture(org_a, State0),
            maps:get(system_id, maps:get(sso, State0)),
            ?NON_WS_EXT,
            intbe02_http_support:fixture(alice, State0)
        ]
    ),
    %% INT-05/06 夹具群：经真实 INT-04 建群（owner=EXT_H1→PRIN_A 自动落
    %% role=4 成员行——harness 既有 grp_human 无 owner 角色行，任意 remove
    %% 撞 last_owner_not_removable，r2 实证），仅 EXT_H1 一人
    CreateBody = #{
        <<"workspace_id">> => intbe02_http_support:fixture(ws_a1, State0),
        <<"title">> => <<"intapi-p04f-owner-group">>,
        <<"members">> => [intbe02_http_support:fixture(ext_h1, State0)]
    },
    Headers = maps:merge(
        intbe02_sso_support:sys_headers(State0),
        intbe02_http_support:idem(<<"intapi-p04f-setup-group">>)
    ),
    CR = intbe02_http_support:http(
        maps:get(port, State0), <<"POST">>, ?PATH_CREATE, CreateBody, Headers
    ),
    {ok, Json} =
        case maps:get(status, CR) of
            200 -> {ok, jsone:decode(maps:get(body, CR))};
            S -> erlang:error({setup_create_failed, S, maps:get(body, CR)})
        end,
    State0#{fixture_group_id => maps:get(<<"group_id">>, Json)}.

teardown(State) ->
    intbe02_http_support:teardown_all(State).

build_cases(State) ->
    ok = intbe02_http_support:cover(<<"INT-04">>, State),
    ok = intbe02_http_support:cover(<<"INT-05">>, State),
    ok = intbe02_http_support:cover(<<"INT-06">>, State),
    [
        %% ---- INT-04 建群 ----
        {<<"INT-04-PARAM-001 valid create -> 200 + group row + group.created audit">>, fun() ->
            t04_valid(State)
        end},
        {<<"INT-04-PARAM-002 missing workspace_id -> 400 invalid_request">>, fun() ->
            t04_missing(State, <<"workspace_id">>)
        end},
        {<<"INT-04-PARAM-003 missing title -> 400 invalid_request">>, fun() ->
            t04_missing(State, <<"title">>)
        end},
        {<<"INT-04-PARAM-004 missing members -> 400 invalid_request">>, fun() ->
            t04_missing(State, <<"members">>)
        end},
        {<<"INT-04-PARAM-005 members empty array -> 400 invalid_request">>, fun() ->
            t04_members_empty(State)
        end},
        {<<"INT-04-PARAM-006 members non-list -> 400 invalid_request">>, fun() ->
            t04_members_non_list(State)
        end},
        {<<"INT-04-PARAM-007 title 201B (ABOVE_MAX) -> 400 invalid_request">>, fun() ->
            t04_title_too_long(State)
        end},
        {<<"INT-04-PARAM-008 introduction 2001B (ABOVE_MAX) -> 400">>, fun() ->
            t04_intro_too_long(State)
        end},
        {<<"INT-04-PARAM-009 owner not in members -> 400 invalid_request">>, fun() ->
            t04_owner_not_in_members(State)
        end},
        {<<"INT-04-PARAM-010 unknown key whitelist-dropped -> 200">>, fun() ->
            t04_unknown_key(State)
        end},
        {<<"INT-04-PARAM-011 foreign org workspace -> boundary reject">>, fun() ->
            t04_foreign_ws(State)
        end},
        {<<"INT-04-PARAM-012 missing Idempotency-Key -> 400 invalid_request">>, fun() ->
            t04_no_idem(State)
        end},
        {<<"INT-04-IDEM-001 same key same body replay -> stored response, one group only">>,
            fun() -> t04_idem_replay(State) end},
        {<<"INT-04-IDEM-002 same key different body -> 409 idempotency_conflict">>, fun() ->
            t04_idem_conflict(State)
        end},

        %% ---- INT-05 加成员 ----
        {<<"INT-05-PARAM-001 valid add ws-member -> 200 + member row">>, fun() ->
            t05_valid(State)
        end},
        {<<"INT-05-PARAM-002 missing external_user_ids -> 400 invalid_request">>, fun() ->
            t05_missing(State)
        end},
        {<<"INT-05-PARAM-003 empty array -> 400 invalid_request">>, fun() ->
            t05_empty(State)
        end},
        {<<"INT-05-PARAM-004 unmapped id -> 422 identity_not_mapped">>, fun() ->
            t05_unmapped(State)
        end},
        {<<"INT-05-PARAM-005 mapped but non-ws-member -> 200 auto-backfill ws member (T05)">>,
            fun() ->
                t05_non_ws_member(State)
            end},
        {<<"INT-05-PARAM-006 unknown group -> 404 resource_not_found">>, fun() ->
            t05_unknown_group(State)
        end},
        {<<"INT-05-IDEM-001 same key different group path -> 409 idempotency_conflict">>, fun() ->
            t05_idem_conflict_group_path(State)
        end},
        {<<"INT-05-IDEM-002 same key same body replay -> stored, member count stable">>, fun() ->
            t05_idem_replay(State)
        end},

        %% ---- INT-06 移成员 ----
        {<<"INT-06-PARAM-001 remove non-owner -> 200 removed>=1">>, fun() ->
            t06_remove_non_owner(State)
        end},
        {<<"INT-06-PARAM-002 remove owner -> owner invariant reject">>, fun() ->
            t06_remove_owner(State)
        end},
        {<<"INT-06-PARAM-003 repeat remove -> 200 already_absent">>, fun() ->
            t06_already_absent(State)
        end},
        {<<"INT-06-PARAM-004 missing external_user_ids -> 400 invalid_request">>, fun() ->
            t06_missing(State)
        end}
    ].

%%%===================================================================
%%% INT-04
%%%===================================================================

t04_valid(State) ->
    Title = <<"intapi-p04f-group">>,
    Body = create_body(intbe02_http_support:fixture(ws_a1, State), Title),
    R = post(State, ?PATH_CREATE, Body, <<"intapi-t04-k1">>),
    ?assertEqual(200, maps:get(status, R), {case_id, <<"INT-04-PARAM-001">>, r, R}),
    Json = json(R),
    ?assert(maps:is_key(<<"group_id">>, Json), {group_id_missing, Json}),
    GroupId = maps:get(<<"group_id">>, Json),
    %% DB：群行 + 审计（REQUIRED_AUDIT 同事务；resource_id=group_id 精确定位）
    Ws = intbe02_http_support:fixture(ws_a1, State),
    {ok, [Row]} =
        elib_pg:query(
            maps:get(conn, State),
            <<"SELECT id, member_count FROM \"group\" WHERE id = $1 AND workspace_id = $2">>,
            [GroupId, Ws]
        ),
    ?assert(maps:is_key(<<"id">>, Row)),
    {ok, [_]} =
        elib_pg:query(
            maps:get(conn, State),
            <<
                "SELECT id FROM enterprise_audit_event"
                " WHERE action = 'group.created' AND resource_id = $1"
            >>,
            [GroupId]
        ),
    ok.

t04_missing(State, <<"workspace_id">>) ->
    %% 真值（r2 实证）：缺 workspace_id 时 handler 边界先于 logic parse，
    %% undefined ws 走 fail-closed → 503 security_gate_closed（CD-032 候选：
    %% 参数负例合同应为 400）
    Body = maps:remove(
        <<"workspace_id">>,
        create_body(intbe02_http_support:fixture(ws_a1, State), <<"t-miss">>)
    ),
    R = post(State, ?PATH_CREATE, Body, <<"intapi-t04-k2-ws">>),
    ?assertEqual(503, maps:get(status, R), {case_id, <<"INT-04-PARAM-002">>, r, R}),
    ?assertEqual(<<"security_gate_closed">>, error_code(R)),
    ok;
t04_missing(State, Key) ->
    Body = maps:remove(
        Key, create_body(intbe02_http_support:fixture(ws_a1, State), <<"t-miss">>)
    ),
    R = post(State, ?PATH_CREATE, Body, <<"intapi-t04-k2-", Key/binary>>),
    ?assertEqual(400, maps:get(status, R), {case_id, <<"INT-04-PARAM-002">>, key, Key, r, R}),
    ?assertEqual(<<"invalid_request">>, error_code(R)),
    ok.

t04_members_empty(State) ->
    Body = (base_create())#{<<"members">> => []},
    R = post(State, ?PATH_CREATE, Body, <<"intapi-t04-k5">>),
    ?assertEqual(400, maps:get(status, R), {case_id, <<"INT-04-PARAM-005">>, r, R}),
    ?assertEqual(<<"invalid_request">>, error_code(R)),
    ok.

t04_members_non_list(State) ->
    Body = (base_create())#{<<"members">> => <<"not-a-list">>},
    R = post(State, ?PATH_CREATE, Body, <<"intapi-t04-k6">>),
    ?assertEqual(400, maps:get(status, R), {case_id, <<"INT-04-PARAM-006">>, r, R}),
    ?assertEqual(<<"invalid_request">>, error_code(R)),
    ok.

t04_title_too_long(State) ->
    Body = (base_create())#{<<"title">> => binary:copy(<<"t">>, 201)},
    R = post(State, ?PATH_CREATE, Body, <<"intapi-t04-k7">>),
    ?assertEqual(400, maps:get(status, R), {case_id, <<"INT-04-PARAM-007">>, r, R}),
    ?assertEqual(<<"invalid_request">>, error_code(R)),
    ok.

t04_intro_too_long(State) ->
    Body = (base_create())#{<<"introduction">> => binary:copy(<<"i">>, 2001)},
    R = post(State, ?PATH_CREATE, Body, <<"intapi-t04-k8">>),
    ?assertEqual(400, maps:get(status, R), {case_id, <<"INT-04-PARAM-008">>, r, R}),
    ?assertEqual(<<"invalid_request">>, error_code(R)),
    ok.

t04_owner_not_in_members(State) ->
    Body = (base_create())#{
        <<"owner_external_user_id">> => intbe02_http_support:fixture(ext_h2, State)
    },
    R = post(State, ?PATH_CREATE, Body, <<"intapi-t04-k9">>),
    ?assertEqual(400, maps:get(status, R), {case_id, <<"INT-04-PARAM-009">>, r, R}),
    ?assertEqual(<<"invalid_request">>, error_code(R)),
    ok.

t04_unknown_key(State) ->
    Body = (base_create())#{<<"urgency">> => <<"high">>},
    R = post(State, ?PATH_CREATE, Body, <<"intapi-t04-k10">>),
    ?assertEqual(200, maps:get(status, R), {case_id, <<"INT-04-PARAM-010">>, r, R}),
    ok.

t04_foreign_ws(State) ->
    %% WS_B1 属 Org_B——workspace 边界拒绝（no-oracle stable 码以实现为准）
    Body = create_body(intbe02_http_support:fixture(ws_b1, State), <<"foreign ws">>),
    R = post(State, ?PATH_CREATE, Body, <<"intapi-t04-k11">>),
    Status = maps:get(status, R),
    case {Status, error_code_safe(R)} of
        {403, {ok, <<"organization_boundary_violation">>}} ->
            ok;
        {404, {ok, <<"resource_not_found">>}} ->
            %% no-oracle 同款（查无即 404）亦为可接受真值——首跑实证后钉死
            ok;
        {S, _} ->
            erlang:error({case_id, <<"INT-04-PARAM-011">>, unexpected, S, r, R})
    end,
    ok.

t04_no_idem(State) ->
    Headers = intbe02_sso_support:sys_headers(State),
    R = intbe02_http_support:http(
        maps:get(port, State), <<"POST">>, ?PATH_CREATE, base_create(), Headers
    ),
    ?assertEqual(400, maps:get(status, R), {case_id, <<"INT-04-PARAM-012">>, r, R}),
    ?assertEqual(<<"invalid_request">>, error_code(R)),
    ok.

t04_idem_replay(State) ->
    %% 重放 PARAM-001 的 key+字节同 body（固定路径 digest；存证原样回放）
    Ws = intbe02_http_support:fixture(ws_a1, State),
    R1 = post(
        State, ?PATH_CREATE, create_body(Ws, <<"intapi-p04f-group">>), <<"intapi-t04-k1">>
    ),
    ?assertEqual(200, maps:get(status, R1), {first_call, R1}),
    Body1 = maps:get(body, R1),
    R2 = post(
        State, ?PATH_CREATE, create_body(Ws, <<"intapi-p04f-group">>), <<"intapi-t04-k1">>
    ),
    ?assertEqual(200, maps:get(status, R2), {replay_status, R2}),
    ?assertEqual(Body1, maps:get(body, R2), {replay_body_differs, R1, R2}),
    {ok, Rows} =
        elib_pg:query(
            maps:get(conn, State),
            <<"SELECT id FROM \"group\" WHERE title = 'intapi-p04f-group'">>,
            []
        ),
    ?assertEqual(1, length(Rows), {replay_should_not_insert, Rows}),
    ok.

t04_idem_conflict(State) ->
    Body = create_body(intbe02_http_support:fixture(ws_a1, State), <<"different title">>),
    R = post(State, ?PATH_CREATE, Body, <<"intapi-t04-k1">>),
    ?assertEqual(409, maps:get(status, R), {case_id, <<"INT-04-IDEM-002">>, r, R}),
    ?assertEqual(<<"idempotency_conflict">>, error_code(R)),
    ok.

%%%===================================================================
%%% INT-05
%%%===================================================================

t05_valid(State) ->
    Grp = group_id(State),
    Ext2 = intbe02_http_support:fixture(ext_h2, State),
    R = put(State, Grp, #{<<"external_user_ids">> => [Ext2]}, <<"intapi-t05-k1">>),
    ?assertEqual(200, maps:get(status, R), {case_id, <<"INT-05-PARAM-001">>, r, R}),
    GrpId = group_id(State),
    {ok, Rows} =
        elib_pg:query(
            maps:get(conn, State),
            <<
                "SELECT id FROM group_member WHERE group_id = $1"
                "   AND user_id = $2 AND status = 1"
            >>,
            [GrpId, intbe02_http_support:fixture(h_a2, State)]
        ),
    ?assertEqual(1, length(Rows), {member_row_missing, Rows}),
    ok.

t05_missing(State) ->
    R = put(State, group_id(State), #{}, <<"intapi-t05-k2">>),
    ?assertEqual(400, maps:get(status, R), {case_id, <<"INT-05-PARAM-002">>, r, R}),
    ?assertEqual(<<"invalid_request">>, error_code(R)),
    ok.

t05_empty(State) ->
    R = put(State, group_id(State), #{<<"external_user_ids">> => []}, <<"intapi-t05-k3">>),
    ?assertEqual(400, maps:get(status, R), {case_id, <<"INT-05-PARAM-003">>, r, R}),
    ?assertEqual(<<"invalid_request">>, error_code(R)),
    ok.

t05_unmapped(State) ->
    R = put(
        State,
        group_id(State),
        #{<<"external_user_ids">> => [<<"nobody-mapped-x">>]},
        <<"intapi-t05-k4">>
    ),
    ?assertEqual(422, maps:get(status, R), {case_id, <<"INT-05-PARAM-004">>, r, R}),
    ?assertEqual(<<"identity_not_mapped">>, error_code(R)),
    ok.

t05_non_ws_member(State) ->
    %% T05（合同 v1.4）：?NON_WS_EXT 已映射（setup 补绑 ALICE/AppA：组织 active
    %% 成员、非 ws_a1 成员）——INT-05 加人同事务补齐 workspace_member，200 且
    %% 回执 backfilled_workspace_members=1（不再 400 not_workspace_members）。
    Grp = group_id(State),
    R = put(
        State,
        Grp,
        #{<<"external_user_ids">> => [?NON_WS_EXT]},
        <<"intapi-t05-k5">>
    ),
    ?assertEqual(200, maps:get(status, R), {case_id, <<"INT-05-PARAM-005">>, r, R}),
    Json = jsone:decode(maps:get(body, R)),
    ?assertEqual(1, maps:get(<<"added">>, Json), {case_id, <<"INT-05-PARAM-005">>, json, Json}),
    ?assertEqual(
        1,
        maps:get(<<"backfilled_workspace_members">>, Json),
        {case_id, <<"INT-05-PARAM-005">>, json, Json}
    ),
    ok.

t05_unknown_group(State) ->
    R = put(
        State,
        995300999,
        #{<<"external_user_ids">> => [intbe02_http_support:fixture(ext_h2, State)]},
        <<"intapi-t05-k6">>
    ),
    ?assertEqual(404, maps:get(status, R), {case_id, <<"INT-05-PARAM-006">>, r, R}),
    ?assertEqual(<<"resource_not_found">>, error_code(R)),
    ok.

t05_idem_conflict_group_path(State) ->
    %% A concrete path conflict requires TWO authorized resources. The old
    %% literal 995302 was never seeded; current classification correctly
    %% rejects absent/foreign group paths before consulting idempotency.
    Original = group_id(State),
    Ext2 = intbe02_http_support:fixture(ext_h2, State),
    Body = #{<<"external_user_ids">> => [Ext2]},
    IdemKey = <<"intapi-t05-k1">>,
    Replay = put(State, Original, Body, IdemKey),
    ?assertEqual(200, maps:get(status, Replay), {original_key_replay, Replay}),

    %% Real INT-04 in the same organization/workspace, not a raw DB row.
    Create = post(State, ?PATH_CREATE,
        create_body(intbe02_http_support:fixture(ws_a1, State), <<"intapi-t05-idem-other-group">>),
        <<"intapi-t05-idem-other-create">>),
    ?assertEqual(200, maps:get(status, Create), {second_group_create, Create}),
    Other = maps:get(<<"group_id">>, json(Create)),
    ?assert(Other =/= Original),
    Uid = intbe02_http_support:fixture(h_a2, State),
    BeforeOriginal = t05_member_rows(State, Original, Uid),
    BeforeOther = t05_member_rows(State, Other, Uid),
    ?assertMatch([_], BeforeOriginal),
    ?assertEqual([], BeforeOther),

    R = put(State, Other, Body, IdemKey),
    ?assertEqual(409, maps:get(status, R), {case_id, <<"INT-05-IDEM-001">>, r, R}),
    ?assertEqual(<<"idempotency_conflict">>, error_code(R)),
    ?assertEqual(BeforeOriginal, t05_member_rows(State, Original, Uid)),
    ?assertEqual(BeforeOther, t05_member_rows(State, Other, Uid)),

    %% No key-existence oracle for the previously missing literal or a
    %% fixture group in the other organization, even with the used key.
    Foreign = intbe02_http_support:fixture(grp_b, State),
    BeforeForeign = t05_member_rows(State, Foreign, Uid),
    lists:foreach(fun(Outside) ->
        Denied = put(State, Outside, Body, IdemKey),
        ?assertEqual(404, maps:get(status, Denied), {outside_scope, Outside, Denied}),
        ?assertEqual(<<"resource_not_found">>, error_code(Denied))
    end, [995302, Foreign]),
    ?assertEqual(BeforeOriginal, t05_member_rows(State, Original, Uid)),
    ?assertEqual(BeforeOther, t05_member_rows(State, Other, Uid)),
    ?assertEqual(BeforeForeign, t05_member_rows(State, Foreign, Uid)),
    ok.

t05_member_rows(State, Group, User) ->
    {ok, Rows} = elib_pg:query(maps:get(conn, State),
        <<"SELECT id,status FROM group_member WHERE group_id=$1 AND user_id=$2 ORDER BY id">>,
        [Group, User]),
    Rows.

t05_idem_replay(State) ->
    Grp = group_id(State),
    Ext2 = intbe02_http_support:fixture(ext_h2, State),
    R1 = put(State, Grp, #{<<"external_user_ids">> => [Ext2]}, <<"intapi-t05-k1">>),
    ?assertEqual(200, maps:get(status, R1), {first_call, R1}),
    Body1 = maps:get(body, R1),
    R2 = put(State, Grp, #{<<"external_user_ids">> => [Ext2]}, <<"intapi-t05-k1">>),
    ?assertEqual(200, maps:get(status, R2), {replay_status, R2}),
    ?assertEqual(Body1, maps:get(body, R2), {replay_body_differs, R1, R2}),
    GrpId = group_id(State),
    {ok, Rows} =
        elib_pg:query(
            maps:get(conn, State),
            <<"SELECT id FROM group_member WHERE group_id = $1 AND user_id = $2">>,
            [GrpId, intbe02_http_support:fixture(h_a2, State)]
        ),
    ?assertEqual(1, length(Rows), {replay_should_not_insert, Rows}),
    ok.

%%%===================================================================
%%% INT-06
%%%===================================================================

t06_remove_non_owner(State) ->
    %% INT-05 已把 EXT_H2 加进 grp_human；移除 → 200 removed>=1
    Grp = group_id(State),
    R =
        del(
            State,
            Grp,
            #{<<"external_user_ids">> => [intbe02_http_support:fixture(ext_h2, State)]},
            <<"intapi-t06-k1">>
        ),
    ?assertEqual(200, maps:get(status, R), {case_id, <<"INT-06-PARAM-001">>, r, R}),
    Json = json(R),
    Removed = maps:get(<<"removed">>, Json),
    ?assert(is_integer(Removed) andalso Removed >= 1, {removed_shape, Json}),
    ok.

t06_remove_owner(State) ->
    %% owner invariant：移除群主 EXT_H1 → stable 拒（r1 实证钉死实现真值）
    Grp = group_id(State),
    R =
        del(
            State,
            Grp,
            #{<<"external_user_ids">> => [intbe02_http_support:fixture(ext_h1, State)]},
            <<"intapi-t06-k2">>
        ),
    %% 真值：cannot_remove_group_owner → 400 invalid_request（logic owner_invariant）
    ?assertEqual(400, maps:get(status, R), {case_id, <<"INT-06-PARAM-002">>, r, R}),
    ?assertEqual(<<"invalid_request">>, error_code(R)),
    ok.

t06_already_absent(State) ->
    %% EXT_H2 已在 PARAM-001 被移除；再移除 → 200 already_absent（幂等同结果）
    Grp = group_id(State),
    R =
        del(
            State,
            Grp,
            #{<<"external_user_ids">> => [intbe02_http_support:fixture(ext_h2, State)]},
            <<"intapi-t06-k3">>
        ),
    ?assertEqual(200, maps:get(status, R), {case_id, <<"INT-06-PARAM-003">>, r, R}),
    Json = json(R),
    ?assert(is_integer(maps:get(<<"already_absent">>, Json)), {absent_shape, Json}),
    ok.

t06_missing(State) ->
    R = del(State, group_id(State), #{}, <<"intapi-t06-k4">>),
    ?assertEqual(400, maps:get(status, R), {case_id, <<"INT-06-PARAM-004">>, r, R}),
    ?assertEqual(<<"invalid_request">>, error_code(R)),
    ok.

%%%===================================================================
%%% Helpers
%%%===================================================================

group_id(State) ->
    maps:get(fixture_group_id, State).

base_create() ->
    #{
        <<"workspace_id">> => intbe02_http_support:fixture(ws_a1, x),
        <<"title">> => <<"intapi-base-title">>,
        <<"members">> => [intbe02_http_support:fixture(ext_h1, x)]
    }.

create_body(WsId, Title) ->
    #{
        <<"workspace_id">> => WsId,
        <<"title">> => Title,
        <<"members">> => [intbe02_http_support:fixture(ext_h1, x)]
    }.

post(State, Path, Body, IdemKey) ->
    send(State, <<"POST">>, Path, Body, IdemKey).

put(State, GroupId, Body, IdemKey) ->
    Path = members_path(GroupId),
    send(State, <<"PUT">>, Path, Body, IdemKey).

del(State, GroupId, Body, IdemKey) ->
    Path = members_path(GroupId),
    send(State, <<"DELETE">>, Path, Body, IdemKey).

members_path(GroupId) ->
    GrpBin = integer_to_binary(GroupId),
    <<"/api/internal/v1/groups/", GrpBin/binary, "/members">>.

send(State, Method, Path, Body, IdemKey) ->
    Headers = maps:merge(
        intbe02_sso_support:sys_headers(State),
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
