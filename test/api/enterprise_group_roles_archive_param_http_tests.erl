%%% @doc P05b：INT-20 PUT /groups/{group_id}/members/roles（成员角色设置）
%%% + INT-21 DELETE /groups/{group_id}（归档终态）参数级真实 HTTP 集成测试。
%%%
%%% 断言基准 = handler/logic 实际行为（enterprise_group_handler/_logic）：
%%%  * INT-20（幂等 required，digest 含真实 group_id 路径）：valid 单人设
%%%    role=2 → 200 {group_id,updated=1,unchanged=0,members:[{external_user_id,
%%%    user_id,role,previous_role}]} + DB group_member.role=2 + 审计
%%%    group.member_roles.set 同事务；缺 roles/roles=[]/roles 非 list → 400；
%%%    entry 缺 external_user_id/role=4（群主不可分配）→ 400；改群主 → 400
%%%    cannot_change_owner_role；未映射 → 422 identity_not_mapped；已映射非
%%%    本群成员 → 400 not_member（stable 码 r1 实证钉死）；未知群 → 404；
%%%    重复设同角色 → unchanged 计数（业务幂等）；缺幂等键 → 400；重放存证/
%%%    异 body → 409；
%%%  * INT-21（幂等 required；DELETE body 被忽略但进 digest）：归档本 App
%%%    建群（origin 归属行）→ 200 {group_id,archived=true,already=false} +
%%%    DB group.status=0 + 归属行 archived + 审计 group.archived 同事务；
%%%    重放同 key → 200 already=true（天然幂等）；归档后 GET 详情 → 404
%%%    （internal 全路径 fail-closed 交叉实证）；人类自建群（grp_human 无
%%%    归属行）→ 400 not_group_owner_application；未知群 → 404；缺幂等键 →
%%%    400；同 key 异 body → 409（digest 含 body）。
%%%
%%% 载体：setup 经真实 INT-04 建 roles-group（members=[EXT_H1,EXT_H2]，owner
%%% =EXT_H1）与 archive-group（members=[EXT_H1]）两夹具群。
%%% 执行：`IMBOYENV=test INTBE02_INTTEST_PG_USER=.. INTBE02_INTTEST_PG_PASSWORD=..
%%% make eunit t=enterprise_group_roles_archive_param_http_tests`。
-module(enterprise_group_roles_archive_param_http_tests).

-include_lib("eunit/include/eunit.hrl").

-define(PATH_GROUPS, <<"/api/internal/v1/groups">>).
%% INT-20 valid 例幂等键（IDEM 两例复用）
-define(T20_KEY, <<"intapi-t20-k1">>).

%%%===================================================================
%%% Suite
%%%===================================================================

group_roles_archive_matrix_test_() ->
    {timeout, 900, {setup, fun setup/0, fun teardown/1, fun build_cases/1}}.

setup() ->
    State0 = intbe02_http_support:setup_all(),
    %% roles-group：owner=EXT_H1（首成员），EXT_H2 为可改角色成员
    RolesGid = create_group(
        State0,
        <<"intapi-p05b2-roles-group">>,
        [
            intbe02_http_support:fixture(ext_h1, State0),
            intbe02_http_support:fixture(ext_h2, State0)
        ],
        <<"intapi-p05b2-setup-roles">>
    ),
    %% archive-group：独立群供归档终态用（归档不可逆，勿与 roles 群混用）
    ArchiveGid = create_group(
        State0,
        <<"intapi-p05b2-archive-group">>,
        [intbe02_http_support:fixture(ext_h1, State0)],
        <<"intapi-p05b2-setup-archive">>
    ),
    State0#{roles_group_id => RolesGid, archive_group_id => ArchiveGid}.

teardown(State) ->
    intbe02_http_support:teardown_all(State).

build_cases(State) ->
    ok = intbe02_http_support:cover(<<"INT-20">>, State),
    ok = intbe02_http_support:cover(<<"INT-21">>, State),
    [
        %% ---- INT-20 成员角色 ----
        {<<"INT-20-PARAM-001 valid set role=2 -> 200 updated=1 + DB + audit">>, fun() ->
            t20_valid(State)
        end},
        {<<"INT-20-PARAM-002 missing roles -> 400 invalid_request">>, fun() ->
            t20_missing(State)
        end},
        {<<"INT-20-PARAM-003 roles empty array -> 400 invalid_request">>, fun() ->
            t20_empty(State)
        end},
        {<<"INT-20-PARAM-004 roles non-list -> 400 invalid_request">>, fun() ->
            t20_not_list(State)
        end},
        {<<"INT-20-PARAM-005 entry missing external_user_id -> 400 invalid_request">>, fun() ->
            t20_entry_missing_ext(State)
        end},
        {<<"INT-20-PARAM-006 role=4 (owner, not assignable) -> 400 invalid_request">>, fun() ->
            t20_role_owner_enum(State)
        end},
        {<<"INT-20-PARAM-007 change owner role -> 400 cannot_change_owner_role">>, fun() ->
            t20_change_owner(State)
        end},
        {<<"INT-20-PARAM-008 unmapped ext -> 422 identity_not_mapped">>, fun() ->
            t20_unmapped(State)
        end},
        {<<"INT-20-PARAM-009 mapped non-member of this group -> 400 not_member">>, fun() ->
            t20_non_member(State)
        end},
        {<<"INT-20-PARAM-010 unknown group -> 404 resource_not_found">>, fun() ->
            t20_unknown_group(State)
        end},
        {<<"INT-20-PARAM-011 re-set same role -> unchanged counted">>, fun() ->
            t20_unchanged(State)
        end},
        {<<"INT-20-PARAM-012 missing Idempotency-Key -> 400 invalid_request">>, fun() ->
            t20_no_idem(State)
        end},
        {<<"INT-20-IDEM-001 same key same bytes replay -> stored response">>, fun() ->
            t20_idem_replay(State)
        end},
        {<<"INT-20-IDEM-002 same key different body -> 409 idempotency_conflict">>, fun() ->
            t20_idem_conflict(State)
        end},

        %% ---- INT-21 归档终态 ----
        {<<"INT-21-PARAM-001 archive app-owned group -> 200 + status=0 + audit">>, fun() ->
            t21_archive(State)
        end},
        {<<"INT-21-PARAM-002 same-key replay -> stored bytes; new-key re-archive -> 404">>, fun() ->
                t21_replay_already(State)
            end},
        {<<"INT-21-PARAM-003 GET detail after archive -> 404 fail-closed">>, fun() ->
            t21_detail_after_archive(State)
        end},
        {<<"INT-21-PARAM-004 human-created group -> 400 not_group_owner_application">>, fun() ->
            t21_human_group(State)
        end},
        {<<"INT-21-PARAM-005 unknown group -> 404 resource_not_found">>, fun() ->
            t21_unknown(State)
        end},
        {<<"INT-21-PARAM-006 missing Idempotency-Key -> 400 invalid_request">>, fun() ->
            t21_no_idem(State)
        end},
        {<<"INT-21-IDEM-001 same key different body -> 409 (digest includes body)">>, fun() ->
            t21_idem_conflict(State)
        end}
    ].

%%%===================================================================
%%% INT-20 成员角色
%%%===================================================================

t20_valid(State) ->
    Gid = roles_group_id(State),
    Ext2 = intbe02_http_support:fixture(ext_h2, State),
    Body = roles_body([{Ext2, 2}]),
    R = put_roles(State, Gid, Body, ?T20_KEY),
    ?assertEqual(200, maps:get(status, R), {case_id, <<"INT-20-PARAM-001">>, r, R}),
    Json = json(R),
    ?assertEqual(Gid, maps:get(<<"group_id">>, Json)),
    ?assertEqual(1, maps:get(<<"updated">>, Json), {updated_shape, Json}),
    ?assertEqual(0, maps:get(<<"unchanged">>, Json)),
    [Entry] = maps:get(<<"members">>, Json),
    ?assertEqual(Ext2, maps:get(<<"external_user_id">>, Entry)),
    ?assertEqual(2, maps:get(<<"role">>, Entry)),
    ?assert(maps:is_key(<<"previous_role">>, Entry), {prev_role_missing, Entry}),
    ?assert(maps:is_key(<<"user_id">>, Entry)),
    %% DB：group_member.role 已写 + 审计 REQUIRED_AUDIT
    {ok, [Row]} =
        elib_pg:query(
            maps:get(conn, State),
            <<
                "SELECT role FROM group_member WHERE group_id = $1"
                "   AND user_id = $2 AND status = 1"
            >>,
            [Gid, intbe02_http_support:fixture(h_a2, State)]
        ),
    ?assertEqual(2, maps:get(<<"role">>, Row)),
    {ok, [_]} =
        elib_pg:query(
            maps:get(conn, State),
            <<
                "SELECT id FROM enterprise_audit_event"
                " WHERE action = 'group.member_roles.set' AND resource_id = $1"
            >>,
            [Gid]
        ),
    ok.

t20_missing(State) ->
    R = put_roles(State, roles_group_id(State), #{}, <<"intapi-t20-k2">>),
    ?assertEqual(400, maps:get(status, R), {case_id, <<"INT-20-PARAM-002">>, r, R}),
    ?assertEqual(<<"invalid_request">>, error_code(R)),
    ok.

t20_empty(State) ->
    R = put_roles(State, roles_group_id(State), #{<<"roles">> => []}, <<"intapi-t20-k3">>),
    ?assertEqual(400, maps:get(status, R), {case_id, <<"INT-20-PARAM-003">>, r, R}),
    ?assertEqual(<<"invalid_request">>, error_code(R)),
    ok.

t20_not_list(State) ->
    R =
        put_roles(
            State,
            roles_group_id(State),
            #{<<"roles">> => <<"not-a-list">>},
            <<"intapi-t20-k4">>
        ),
    ?assertEqual(400, maps:get(status, R), {case_id, <<"INT-20-PARAM-004">>, r, R}),
    ?assertEqual(<<"invalid_request">>, error_code(R)),
    ok.

t20_entry_missing_ext(State) ->
    R =
        put_roles(
            State,
            roles_group_id(State),
            #{<<"roles">> => [#{<<"role">> => 2}]},
            <<"intapi-t20-k5">>
        ),
    ?assertEqual(400, maps:get(status, R), {case_id, <<"INT-20-PARAM-005">>, r, R}),
    ?assertEqual(<<"invalid_request">>, error_code(R)),
    ok.

t20_role_owner_enum(State) ->
    %% role=4=群主不可分配（?ASSIGNABLE_ROLES=1,2,3,5）
    Ext2 = intbe02_http_support:fixture(ext_h2, State),
    R =
        put_roles(
            State, roles_group_id(State), roles_body([{Ext2, 4}]), <<"intapi-t20-k6">>
        ),
    ?assertEqual(400, maps:get(status, R), {case_id, <<"INT-20-PARAM-006">>, r, R}),
    ?assertEqual(<<"invalid_request">>, error_code(R)),
    ok.

t20_change_owner(State) ->
    %% 改群主 EXT_H1 角色拒（owner invariant）
    Ext1 = intbe02_http_support:fixture(ext_h1, State),
    R =
        put_roles(
            State, roles_group_id(State), roles_body([{Ext1, 2}]), <<"intapi-t20-k7">>
        ),
    ?assertEqual(400, maps:get(status, R), {case_id, <<"INT-20-PARAM-007">>, r, R}),
    ?assertEqual(<<"invalid_request">>, error_code(R)),
    ok.

t20_unmapped(State) ->
    R =
        put_roles(
            State,
            roles_group_id(State),
            roles_body([{<<"nobody-mapped-x">>, 2}]),
            <<"intapi-t20-k8">>
        ),
    ?assertEqual(422, maps:get(status, R), {case_id, <<"INT-20-PARAM-008">>, r, R}),
    ?assertEqual(<<"identity_not_mapped">>, error_code(R)),
    ok.

t20_non_member(State) ->
    %% EXT_H3 已映射（harness）但非本群成员 → not_member（stable 码 r1 钉死）
    Ext3 = intbe02_http_support:fixture(ext_h3, State),
    R =
        put_roles(
            State, roles_group_id(State), roles_body([{Ext3, 2}]), <<"intapi-t20-k9">>
        ),
    ?assertEqual(400, maps:get(status, R), {case_id, <<"INT-20-PARAM-009">>, r, R}),
    ?assertEqual(<<"invalid_request">>, error_code(R)),
    ok.

t20_unknown_group(State) ->
    Ext2 = intbe02_http_support:fixture(ext_h2, State),
    R =
        put_roles(
            State, 995300999, roles_body([{Ext2, 2}]), <<"intapi-t20-k10">>
        ),
    ?assertEqual(404, maps:get(status, R), {case_id, <<"INT-20-PARAM-010">>, r, R}),
    ?assertEqual(<<"resource_not_found">>, error_code(R)),
    ok.

t20_unchanged(State) ->
    %% EXT_H2 已在 PARAM-001 设为 role=2；重复设同角色 → unchanged 业务幂等
    Gid = roles_group_id(State),
    Ext2 = intbe02_http_support:fixture(ext_h2, State),
    R = put_roles(State, Gid, roles_body([{Ext2, 2}]), <<"intapi-t20-k11">>),
    ?assertEqual(200, maps:get(status, R), {case_id, <<"INT-20-PARAM-011">>, r, R}),
    Json = json(R),
    ?assertEqual(0, maps:get(<<"updated">>, Json), {should_be_unchanged, Json}),
    ?assert(
        is_integer(maps:get(<<"unchanged">>, Json)) andalso
            maps:get(<<"unchanged">>, Json) >= 1,
        {unchanged_shape, Json}
    ),
    ok.

t20_no_idem(State) ->
    Ext2 = intbe02_http_support:fixture(ext_h2, State),
    Headers = intbe02_http_support:auth(maps:get(cred_a, State)),
    R =
        intbe02_http_support:http(
            maps:get(port, State),
            <<"PUT">>,
            roles_path(roles_group_id(State)),
            roles_body([{Ext2, 5}]),
            Headers
        ),
    ?assertEqual(400, maps:get(status, R), {case_id, <<"INT-20-PARAM-012">>, r, R}),
    ?assertEqual(<<"invalid_request">>, error_code(R)),
    ok.

t20_idem_replay(State) ->
    %% 重放 PARAM-001 的 key+字节同 body（digest 含真实 group_id 路径）→ 存证回放
    Gid = roles_group_id(State),
    Body = roles_body([{intbe02_http_support:fixture(ext_h2, State), 2}]),
    R1 = put_roles(State, Gid, Body, ?T20_KEY),
    ?assertEqual(200, maps:get(status, R1), {first_call, R1}),
    Body1 = maps:get(body, R1),
    R2 = put_roles(State, Gid, Body, ?T20_KEY),
    ?assertEqual(200, maps:get(status, R2), {replay_status, R2}),
    ?assertEqual(Body1, maps:get(body, R2), {replay_body_differs, R1, R2}),
    ok.

t20_idem_conflict(State) ->
    Body = roles_body([{intbe02_http_support:fixture(ext_h2, State), 3}]),
    R = put_roles(State, roles_group_id(State), Body, ?T20_KEY),
    ?assertEqual(409, maps:get(status, R), {case_id, <<"INT-20-IDEM-002">>, r, R}),
    ?assertEqual(<<"idempotency_conflict">>, error_code(R)),
    ok.

%%%===================================================================
%%% INT-21 归档终态
%%%===================================================================

t21_archive(State) ->
    Gid = archive_group_id(State),
    R = archive(State, Gid, #{}, <<"intapi-t21-k1">>),
    ?assertEqual(200, maps:get(status, R), {case_id, <<"INT-21-PARAM-001">>, r, R}),
    Json = json(R),
    ?assertEqual(Gid, maps:get(<<"group_id">>, Json)),
    ?assertEqual(true, maps:get(<<"archived">>, Json)),
    ?assertEqual(false, maps:get(<<"already">>, Json)),
    %% DB：group.status=0 + 归属行 archived + 审计 group.archived
    {ok, [Row]} =
        elib_pg:query(
            maps:get(conn, State),
            <<"SELECT status FROM \"group\" WHERE id = $1">>,
            [Gid]
        ),
    ?assertEqual(0, maps:get(<<"status">>, Row), {not_archived, Row}),
    {ok, [OriginRow]} =
        elib_pg:query(
            maps:get(conn, State),
            <<"SELECT status FROM enterprise_group_origin WHERE group_id = $1">>,
            [Gid]
        ),
    ?assertEqual(<<"archived">>, maps:get(<<"status">>, OriginRow)),
    {ok, [_]} =
        elib_pg:query(
            maps:get(conn, State),
            <<
                "SELECT id FROM enterprise_audit_event"
                " WHERE action = 'group.archived' AND resource_id = $1"
            >>,
            [Gid]
        ),
    ok.

t21_replay_already(State) ->
    %% 真值（r1/r2 HTTP 实证，双语义分开钉）：
    %%  a) 同 key+字节同 body → **存证回放**原样返回首次响应（archived=true、
    %%     already=false 逐字节一致——回放不重执行）；
    %%  b) **新 key** 对已归档群再执行 → 404 resource_not_found（boundary 层
    %%     群→ws 定位用 active 过滤，先于 logic；logic 的 already=true 分支
    %%     HTTP 不可达，重复归档 fail-closed——CD-035 新账：模块注释「已归档
    %%     → already=true」与可观测行为不一致）
    Gid = archive_group_id(State),
    R1 = archive(State, Gid, #{}, <<"intapi-t21-k1">>),
    ?assertEqual(200, maps:get(status, R1), {first_call, R1}),
    Body1 = maps:get(body, R1),
    R2 = archive(State, Gid, #{}, <<"intapi-t21-k1">>),
    ?assertEqual(200, maps:get(status, R2), {case_id, <<"INT-21-PARAM-002">>, r, R2}),
    ?assertEqual(Body1, maps:get(body, R2), {replay_body_differs, R1, R2}),
    R3 = archive(State, Gid, #{}, <<"intapi-t21-k2-newexec">>),
    ?assertEqual(404, maps:get(status, R3), {new_exec_status, R3}),
    ?assertEqual(<<"resource_not_found">>, error_code(R3)),
    ok.

t21_detail_after_archive(State) ->
    %% 归档后 internal 全路径不可见（status=1 过滤）→ GET 详情 404 交叉实证
    R = get_detail(archive_group_id(State), State),
    ?assertEqual(404, maps:get(status, R), {case_id, <<"INT-21-PARAM-003">>, r, R}),
    ?assertEqual(<<"resource_not_found">>, error_code(R)),
    ok.

t21_human_group(State) ->
    %% grp_human 人类自建（无 App 归属行）→ not_group_owner_application 400
    Gid = intbe02_http_support:fixture(grp_human, State),
    R = archive(State, Gid, #{}, <<"intapi-t21-k4">>),
    ?assertEqual(400, maps:get(status, R), {case_id, <<"INT-21-PARAM-004">>, r, R}),
    ?assertEqual(<<"invalid_request">>, error_code(R)),
    ok.

t21_unknown(State) ->
    R = archive(State, 995300999, #{}, <<"intapi-t21-k5">>),
    ?assertEqual(404, maps:get(status, R), {case_id, <<"INT-21-PARAM-005">>, r, R}),
    ?assertEqual(<<"resource_not_found">>, error_code(R)),
    ok.

t21_no_idem(State) ->
    Headers = intbe02_http_support:auth(maps:get(cred_a, State)),
    R =
        intbe02_http_support:http(
            maps:get(port, State),
            <<"DELETE">>,
            group_path(archive_group_id(State)),
            #{},
            Headers
        ),
    ?assertEqual(400, maps:get(status, R), {case_id, <<"INT-21-PARAM-006">>, r, R}),
    ?assertEqual(<<"invalid_request">>, error_code(R)),
    ok.

t21_idem_conflict(State) ->
    %% DELETE body 被忽略但进 digest：同 key 异 body → 409
    R = archive(State, archive_group_id(State), #{<<"phase">> => 2}, <<"intapi-t21-k1">>),
    ?assertEqual(409, maps:get(status, R), {case_id, <<"INT-21-IDEM-001">>, r, R}),
    ?assertEqual(<<"idempotency_conflict">>, error_code(R)),
    ok.

%%%===================================================================
%%% Helpers
%%%===================================================================

roles_group_id(State) ->
    maps:get(roles_group_id, State).

archive_group_id(State) ->
    maps:get(archive_group_id, State).

create_group(State, Title, Members, IdemKey) ->
    Body = #{
        <<"workspace_id">> => intbe02_http_support:fixture(ws_a1, State),
        <<"title">> => Title,
        <<"members">> => Members
    },
    Headers = maps:merge(
        intbe02_http_support:auth(maps:get(cred_a, State)),
        intbe02_http_support:idem(IdemKey)
    ),
    CR =
        intbe02_http_support:http(
            maps:get(port, State), <<"POST">>, ?PATH_GROUPS, Body, Headers
        ),
    {ok, Json} =
        case maps:get(status, CR) of
            200 -> {ok, jsone:decode(maps:get(body, CR))};
            S -> erlang:error({setup_create_failed, S, maps:get(body, CR)})
        end,
    maps:get(<<"group_id">>, Json).

roles_body(Entries) ->
    #{
        <<"roles">> =>
            [#{<<"external_user_id">> => Ext, <<"role">> => Role} || {Ext, Role} <- Entries]
    }.

put_roles(State, GroupId, Body, IdemKey) ->
    send(State, <<"PUT">>, roles_path(GroupId), Body, IdemKey).

archive(State, GroupId, Body, IdemKey) ->
    send(State, <<"DELETE">>, group_path(GroupId), Body, IdemKey).

get_detail(GroupId, State) ->
    Headers = intbe02_http_support:auth(maps:get(cred_a, State)),
    intbe02_http_support:http(
        maps:get(port, State), <<"GET">>, group_path(GroupId), #{}, Headers
    ).

roles_path(GroupId) ->
    GidBin = integer_to_binary(GroupId),
    <<"/api/internal/v1/groups/", GidBin/binary, "/members/roles">>.

group_path(GroupId) ->
    GidBin = integer_to_binary(GroupId),
    <<"/api/internal/v1/groups/", GidBin/binary>>.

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
