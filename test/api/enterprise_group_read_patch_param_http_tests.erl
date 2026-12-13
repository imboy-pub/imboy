%%% @doc P05b：INT-17 POST /directory/users（目录用户分页）+ INT-18 GET
%%% /groups/{group_id}（群详情）+ INT-19 PATCH /groups/{group_id}（群元数据）
%%% 参数级真实 HTTP 集成测试（A1-d 缺口三 op 参数矩阵 0）。
%%%
%%% 断言基准 = handler/logic 实际行为（enterprise_directory_handler/_logic、
%%% enterprise_group_handler/_logic）：
%%%  * INT-17（幂等 not_required）：valid 默认页 → 200 {items,page_size=50,
%%%    has_more,next_cursor}（item 键 user_id/external_user_id/member_role/
%%%    member_status，LEFT JOIN 可 null）；page_size 0/101/垃圾 cursor/
%%%    workspace_id 负数 → 400 invalid_request；own workspace → 200 ws_filter
%%%    绑定页形；foreign workspace（Org_B）→ 边界拒（stable 码以 r1 实证钉死）；
%%%  * INT-18（幂等 not_required）：INT-04 建群详情 → 200 七键 + origin
%%%    {application_id,workspace_id,status,mine=true} + owner role=4 成员行；
%%%    harness grp_human（无 enterprise_group_origin 行）→ origin=null 真值；
%%%    未知群 → 404 resource_not_found；非数字 group_id → 400（middleware
%%%    白名单收敛）；归档群（status=0，临时 995303 挂 WS_A2，用后恢复）→
%%%    404（locate 恒过滤 status=1）；
%%%  * INT-19（幂等 required，digest 用具体群路径）：valid title 更新 → 200
%%%    {group_id,title,introduction,updated=true} + DB 行更新 + 审计
%%%    group.updated（detail.title_changed）同事务；空 body（双缺）→ 400
%%%    empty_update；title 201B/introduction 2001B/title=null → 400；未知键
%%%    allowlist 静默丢 → 200；缺幂等键 → 400；同 key 字节同 body 重放存证/
%%%    异 body → 409 idempotency_conflict。
%%%
%%% 载体：setup 经真实 INT-04 建 patch-group（title=intapi-p05b-patch-group，
%%% owner=EXT_H1 自动落 role=4 行）存 patch_group_id。
%%% 执行：`IMBOYENV=test INTBE02_INTTEST_PG_USER=.. INTBE02_INTTEST_PG_PASSWORD=..
%%% make eunit t=enterprise_group_read_patch_param_http_tests`。
-module(enterprise_group_read_patch_param_http_tests).

-include_lib("eunit/include/eunit.hrl").

-define(PATH_DIRECTORY_USERS, <<"/api/internal/v1/directory/users">>).
-define(PATH_GROUP_PREFIX, <<"/api/internal/v1/groups/">>).
%% INT-18 归档负例临时群（挂 WS_A2，用后物理删除恢复现场）
-define(TEMP_ARCHIVED_GID, 995303).
%% INT-19 valid 例幂等键（IDEM 两例复用）
-define(T19_KEY, <<"intapi-t19-k1">>).
-define(T19_NEW_TITLE, <<"intapi-p05b-new-title">>).

%%%===================================================================
%%% Suite
%%%===================================================================

group_read_patch_matrix_test_() ->
    {timeout, 900, {setup, fun setup/0, fun teardown/1, fun build_cases/1}}.

setup() ->
    State0 = intbe02_http_support:setup_all(),
    %% 夹具群经真实 INT-04 建（owner=EXT_H1 自动落 role=4 成员行；r2 实证
    %% harness grp_human 无 owner 角色行，勿作 INT-19 夹具）
    CreateBody = #{
        <<"workspace_id">> => intbe02_http_support:fixture(ws_a1, State0),
        <<"title">> => <<"intapi-p05b-patch-group">>,
        <<"members">> => [intbe02_http_support:fixture(ext_h1, State0)]
    },
    Headers = maps:merge(
        intbe02_http_support:auth(maps:get(cred_a, State0)),
        intbe02_http_support:idem(<<"intapi-p05b-setup-group">>)
    ),
    CR = intbe02_http_support:http(
        maps:get(port, State0), <<"POST">>, ?PATH_GROUP_PREFIX, CreateBody, Headers
    ),
    {ok, Json} =
        case maps:get(status, CR) of
            200 -> {ok, jsone:decode(maps:get(body, CR))};
            S -> erlang:error({setup_create_failed, S, maps:get(body, CR)})
        end,
    State0#{patch_group_id => maps:get(<<"group_id">>, Json)}.

teardown(State) ->
    intbe02_http_support:teardown_all(State).

build_cases(State) ->
    ok = intbe02_http_support:cover(<<"INT-17">>, State),
    ok = intbe02_http_support:cover(<<"INT-18">>, State),
    ok = intbe02_http_support:cover(<<"INT-19">>, State),
    [
        %% ---- INT-17 目录用户分页 ----
        {<<"INT-17-PARAM-001 valid defaults -> 200 page_size=50 + page shape">>, fun() ->
            t17_valid(State)
        end},
        {<<"INT-17-PARAM-002 page_size 0 -> 400 invalid_request">>, fun() ->
            t17_ps_zero(State)
        end},
        {<<"INT-17-PARAM-003 page_size 101 -> 400 invalid_request">>, fun() ->
            t17_ps_over(State)
        end},
        {<<"INT-17-PARAM-004 garbage cursor -> 400 invalid_request">>, fun() ->
            t17_bad_cursor(State)
        end},
        {<<"INT-17-PARAM-005 workspace_id negative -> 400 invalid_request">>, fun() ->
            t17_ws_negative(State)
        end},
        {<<"INT-17-PARAM-006 own workspace_id -> 200 ws_filter page">>, fun() ->
            t17_own_ws(State)
        end},
        {<<"INT-17-PARAM-007 foreign workspace -> boundary reject">>, fun() ->
            t17_foreign_ws(State)
        end},

        %% ---- INT-18 群详情 ----
        {<<"INT-18-PARAM-001 INT-04 group detail -> 200 + origin.mine=true + owner row">>, fun() ->
            t18_patch_group(State)
        end},
        {<<"INT-18-PARAM-002 harness group (no origin row) -> 200 + origin=null">>, fun() ->
            t18_human_group(State)
        end},
        {<<"INT-18-PARAM-003 unknown group -> 404 resource_not_found">>, fun() ->
            t18_unknown(State)
        end},
        {<<"INT-18-PARAM-004 non-numeric group_id -> 400 invalid_request">>, fun() ->
            t18_non_numeric(State)
        end},
        {<<"INT-18-PARAM-005 archived group -> 404 resource_not_found">>, fun() ->
            t18_archived(State)
        end},

        %% ---- INT-19 群元数据更新 ----
        {<<"INT-19-PARAM-001 valid title -> 200 updated + DB + audit group.updated">>, fun() ->
            t19_valid(State)
        end},
        {<<"INT-19-PARAM-002 empty body (no title/introduction) -> 400 invalid_request">>, fun() ->
            t19_empty_body(State)
        end},
        {<<"INT-19-PARAM-003 title 201B (ABOVE_MAX) -> 400 invalid_request">>, fun() ->
            t19_title_too_long(State)
        end},
        {<<"INT-19-PARAM-004 introduction 2001B (ABOVE_MAX) -> 400 invalid_request">>, fun() ->
            t19_intro_too_long(State)
        end},
        {<<"INT-19-PARAM-005 title null -> 400 invalid_request">>, fun() ->
            t19_title_null(State)
        end},
        {<<"INT-19-PARAM-006 unknown keys allowlist-dropped -> 200">>, fun() ->
            t19_unknown_keys(State)
        end},
        {<<"INT-19-PARAM-007 missing Idempotency-Key -> 400 invalid_request">>, fun() ->
            t19_no_idem(State)
        end},
        {<<"INT-19-IDEM-001 same key same bytes replay -> stored response">>, fun() ->
            t19_idem_replay(State)
        end},
        {<<"INT-19-IDEM-002 same key different body -> 409 idempotency_conflict">>, fun() ->
            t19_idem_conflict(State)
        end}
    ].

%%%===================================================================
%%% INT-17 目录用户分页
%%%===================================================================

t17_valid(State) ->
    R = post_dir(State, #{}, <<"intapi-t17-k1">>),
    ?assertEqual(200, maps:get(status, R), {case_id, <<"INT-17-PARAM-001">>, r, R}),
    Json = json(R),
    lists:foreach(
        fun(Key) -> ?assert(maps:is_key(Key, Json), {field_missing, Key}) end,
        [<<"items">>, <<"page_size">>, <<"has_more">>, <<"next_cursor">>]
    ),
    ?assertEqual(50, maps:get(<<"page_size">>, Json)),
    ?assert(is_list(maps:get(<<"items">>, Json)), {items_shape, Json}),
    ok.

t17_ps_zero(State) ->
    R = post_dir(State, #{<<"page_size">> => 0}, <<"intapi-t17-k2">>),
    ?assertEqual(400, maps:get(status, R), {case_id, <<"INT-17-PARAM-002">>, r, R}),
    ?assertEqual(<<"invalid_request">>, error_code(R)),
    ok.

t17_ps_over(State) ->
    R = post_dir(State, #{<<"page_size">> => 101}, <<"intapi-t17-k3">>),
    ?assertEqual(400, maps:get(status, R), {case_id, <<"INT-17-PARAM-003">>, r, R}),
    ?assertEqual(<<"invalid_request">>, error_code(R)),
    ok.

t17_bad_cursor(State) ->
    R =
        post_dir(State, #{<<"cursor">> => <<"garbage-cursor-not-signed">>}, <<"intapi-t17-k4">>),
    ?assertEqual(400, maps:get(status, R), {case_id, <<"INT-17-PARAM-004">>, r, R}),
    ?assertEqual(<<"invalid_request">>, error_code(R)),
    ok.

t17_ws_negative(State) ->
    R = post_dir(State, #{<<"workspace_id">> => -1}, <<"intapi-t17-k5">>),
    ?assertEqual(400, maps:get(status, R), {case_id, <<"INT-17-PARAM-005">>, r, R}),
    ?assertEqual(<<"invalid_request">>, error_code(R)),
    ok.

t17_own_ws(State) ->
    Ws = intbe02_http_support:fixture(ws_a1, State),
    R = post_dir(State, #{<<"workspace_id">> => Ws}, <<"intapi-t17-k6">>),
    ?assertEqual(200, maps:get(status, R), {case_id, <<"INT-17-PARAM-006">>, r, R}),
    Json = json(R),
    lists:foreach(
        fun(Key) -> ?assert(maps:is_key(Key, Json), {field_missing, Key}) end,
        [<<"items">>, <<"page_size">>, <<"has_more">>, <<"next_cursor">>]
    ),
    ItemKeys = [
        <<"user_id">>,
        <<"external_user_id">>,
        <<"member_role">>,
        <<"member_status">>
    ],
    lists:foreach(
        fun(Item) ->
            lists:foreach(
                fun(Key) -> ?assert(maps:is_key(Key, Item), {item_field_missing, Key}) end,
                ItemKeys
            )
        end,
        maps:get(<<"items">>, Json)
    ),
    ok.

t17_foreign_ws(State) ->
    %% WS_B1 属 Org_B——workspace 业务归属校验拒。真值（r1 实证+代码链钉死）：
    %% workspace_tx 跨 org → organization_boundary_violation → reply 403
    WsB = intbe02_http_support:fixture(ws_b1, State),
    R = post_dir(State, #{<<"workspace_id">> => WsB}, <<"intapi-t17-k7">>),
    ?assertEqual(403, maps:get(status, R), {case_id, <<"INT-17-PARAM-007">>, r, R}),
    ?assertEqual(<<"organization_boundary_violation">>, error_code(R)),
    ok.

%%%===================================================================
%%% INT-18 群详情
%%%===================================================================

t18_patch_group(State) ->
    Gid = patch_group_id(State),
    R = get_detail(State, Gid),
    ?assertEqual(200, maps:get(status, R), {case_id, <<"INT-18-PARAM-001">>, r, R}),
    Json = json(R),
    lists:foreach(
        fun(Key) -> ?assert(maps:is_key(Key, Json), {field_missing, Key}) end,
        [
            <<"group_id">>,
            <<"workspace_id">>,
            <<"title">>,
            <<"owner_user_id">>,
            <<"member_count">>,
            <<"members">>,
            <<"origin">>
        ]
    ),
    ?assertEqual(Gid, maps:get(<<"group_id">>, Json)),
    ?assertEqual(<<"intapi-p05b-patch-group">>, maps:get(<<"title">>, Json)),
    %% INT-04 建群落 enterprise_group_origin 行 → origin.mine=true（App 调用方）
    Origin = maps:get(<<"origin">>, Json),
    ?assert(is_map(Origin), {origin_shape, Origin}),
    ?assertEqual(true, maps:get(<<"mine">>, Origin), {origin_mine, Origin}),
    ?assertEqual(maps:get(app_a, State), maps:get(<<"application_id">>, Origin)),
    %% owner=EXT_H1 → H_A1 role=4 status=1 成员行
    OwnerUid = intbe02_http_support:fixture(h_a1, State),
    [OwnerRow] =
        [M || M <- maps:get(<<"members">>, Json), maps:get(<<"user_id">>, M) =:= OwnerUid],
    ?assertEqual(4, maps:get(<<"role">>, OwnerRow), {owner_role, OwnerRow}),
    ?assertEqual(1, maps:get(<<"status">>, OwnerRow), {owner_status, OwnerRow}),
    ok.

t18_human_group(State) ->
    %% grp_human（harness 种群，无 enterprise_group_origin 行）→ origin=null 真值
    Gid = intbe02_http_support:fixture(grp_human, State),
    R = get_detail(State, Gid),
    ?assertEqual(200, maps:get(status, R), {case_id, <<"INT-18-PARAM-002">>, r, R}),
    Json = json(R),
    ?assertEqual(Gid, maps:get(<<"group_id">>, Json)),
    ?assertEqual(null, maps:get(<<"origin">>, Json), {origin_should_be_null, Json}),
    ok.

t18_unknown(State) ->
    R = get_detail(State, 995300999),
    ?assertEqual(404, maps:get(status, R), {case_id, <<"INT-18-PARAM-003">>, r, R}),
    ?assertEqual(<<"resource_not_found">>, error_code(R)),
    ok.

t18_non_numeric(State) ->
    %% middleware 白名单收敛：非法段 400（不进 handler）
    Headers = intbe02_http_support:auth(maps:get(cred_a, State)),
    R =
        intbe02_http_support:http(
            maps:get(port, State), <<"GET">>, <<?PATH_GROUP_PREFIX/binary, "abc">>, #{}, Headers
        ),
    ?assertEqual(400, maps:get(status, R), {case_id, <<"INT-18-PARAM-004">>, r, R}),
    ?assertEqual(<<"invalid_request">>, error_code(R)),
    ok.

t18_archived(State) ->
    %% 归档群（status=0）对 internal 路径不可见（locate 恒过滤 status=1）→ 404。
    %% 临时群 995303 挂 WS_A2；整型列字面量拼接（参数化整型撞 42P18）；用后删除。
    Conn = maps:get(conn, State),
    OwnerBin = integer_to_binary(intbe02_http_support:fixture(h_a1, State)),
    Ws2Bin = integer_to_binary(intbe02_http_support:fixture(ws_a2, State)),
    InsertSql =
        <<"INSERT INTO \"group\" (id, type, join_limit, owner_uid, creator_uid, ",
            "introduction, title, status, member_count, scope, workspace_id, ",
            "created_at, updated_at) VALUES (995303, 2, 3, ", OwnerBin/binary, ", ",
            OwnerBin/binary, ", '', 'intapi-p05b-archived', 0, 0, 'workspace', ", Ws2Bin/binary,
            ", NOW(), NOW())">>,
    {ok, _} = elib_pg:query(Conn, InsertSql, []),
    try
        R = get_detail(State, ?TEMP_ARCHIVED_GID),
        ?assertEqual(404, maps:get(status, R), {case_id, <<"INT-18-PARAM-005">>, r, R}),
        ?assertEqual(<<"resource_not_found">>, error_code(R))
    after
        {ok, _} =
            elib_pg:query(
                Conn, <<"DELETE FROM \"group\" WHERE id = 995303">>, []
            )
    end,
    ok.

%%%===================================================================
%%% INT-19 群元数据更新
%%%===================================================================

t19_valid(State) ->
    Gid = patch_group_id(State),
    Body = #{<<"title">> => ?T19_NEW_TITLE},
    R = patch(State, Gid, Body, ?T19_KEY),
    ?assertEqual(200, maps:get(status, R), {case_id, <<"INT-19-PARAM-001">>, r, R}),
    Json = json(R),
    ?assertEqual(Gid, maps:get(<<"group_id">>, Json)),
    ?assertEqual(?T19_NEW_TITLE, maps:get(<<"title">>, Json)),
    ?assertEqual(true, maps:get(<<"updated">>, Json)),
    ?assert(maps:is_key(<<"introduction">>, Json), {intro_missing, Json}),
    %% DB：行已更新 + 审计 group.updated（REQUIRED_AUDIT 同事务）
    {ok, [Row]} =
        elib_pg:query(
            maps:get(conn, State),
            <<"SELECT title, introduction FROM \"group\" WHERE id = $1">>,
            [Gid]
        ),
    ?assertEqual(?T19_NEW_TITLE, maps:get(<<"title">>, Row)),
    {ok, [_]} =
        elib_pg:query(
            maps:get(conn, State),
            <<
                "SELECT id FROM enterprise_audit_event"
                " WHERE action = 'group.updated' AND resource_id = $1"
                "   AND detail->>'title_changed' = 'true'"
            >>,
            [Gid]
        ),
    ok.

t19_empty_body(State) ->
    %% title/introduction 双缺 → empty_update 拒（不产生无意义写入）
    R = patch(State, patch_group_id(State), #{}, <<"intapi-t19-k2">>),
    ?assertEqual(400, maps:get(status, R), {case_id, <<"INT-19-PARAM-002">>, r, R}),
    ?assertEqual(<<"invalid_request">>, error_code(R)),
    ok.

t19_title_too_long(State) ->
    Body = #{<<"title">> => binary:copy(<<"t">>, 201)},
    R = patch(State, patch_group_id(State), Body, <<"intapi-t19-k3">>),
    ?assertEqual(400, maps:get(status, R), {case_id, <<"INT-19-PARAM-003">>, r, R}),
    ?assertEqual(<<"invalid_request">>, error_code(R)),
    ok.

t19_intro_too_long(State) ->
    Body = #{<<"introduction">> => binary:copy(<<"i">>, 2001)},
    R = patch(State, patch_group_id(State), Body, <<"intapi-t19-k4">>),
    ?assertEqual(400, maps:get(status, R), {case_id, <<"INT-19-PARAM-004">>, r, R}),
    ?assertEqual(<<"invalid_request">>, error_code(R)),
    ok.

t19_title_null(State) ->
    %% title=null → invalid_group_meta → 400 invalid_request
    Body = #{<<"title">> => null},
    R = patch(State, patch_group_id(State), Body, <<"intapi-t19-k5">>),
    ?assertEqual(400, maps:get(status, R), {case_id, <<"INT-19-PARAM-005">>, r, R}),
    ?assertEqual(<<"invalid_request">>, error_code(R)),
    ok.

t19_unknown_keys(State) ->
    %% workspace_id/members/owner_external_user_id 已知但非 allowlist → 静默丢
    Body = #{
        <<"title">> => <<"intapi-p05b-allowlist-title">>,
        <<"workspace_id">> => intbe02_http_support:fixture(ws_a2, State),
        <<"members">> => [intbe02_http_support:fixture(ext_h2, State)],
        <<"owner_external_user_id">> => intbe02_http_support:fixture(ext_h2, State)
    },
    R = patch(State, patch_group_id(State), Body, <<"intapi-t19-k6">>),
    ?assertEqual(200, maps:get(status, R), {case_id, <<"INT-19-PARAM-006">>, r, R}),
    Json = json(R),
    ?assertEqual(true, maps:get(<<"updated">>, Json)),
    %% ws/members 未被改写：群仍挂 ws_a1、成员数不变（仅 EXT_H1 一人）
    {ok, [Row]} =
        elib_pg:query(
            maps:get(conn, State),
            <<
                "SELECT g.workspace_id, g.member_count FROM \"group\" g"
                " WHERE g.id = $1"
            >>,
            [patch_group_id(State)]
        ),
    ?assertEqual(
        intbe02_http_support:fixture(ws_a1, State), maps:get(<<"workspace_id">>, Row)
    ),
    ?assertEqual(1, maps:get(<<"member_count">>, Row), {members_mutated, Row}),
    ok.

t19_no_idem(State) ->
    Headers = intbe02_http_support:auth(maps:get(cred_a, State)),
    R =
        intbe02_http_support:http(
            maps:get(port, State),
            <<"PATCH">>,
            group_path(patch_group_id(State)),
            #{<<"title">> => <<"intapi-p05b-noidem">>},
            Headers
        ),
    ?assertEqual(400, maps:get(status, R), {case_id, <<"INT-19-PARAM-007">>, r, R}),
    ?assertEqual(<<"invalid_request">>, error_code(R)),
    ok.

t19_idem_replay(State) ->
    Gid = patch_group_id(State),
    Body = #{<<"title">> => <<"intapi-p05b-replay-title">>},
    Key = <<"intapi-p05b-replay-key">>,
    Conn = maps:get(conn, State),
    #{
        <<"revision">> := BeforeRevision,
        <<"audits">> := BeforeAudits,
        <<"total_notices">> := BeforeNotices
    } = edit_effects(Conn, Gid),
    ok = meck:new(msg_store_ds, [passthrough]),
    R1 =
        try
            ok = meck:expect(msg_store_ds, enqueue, fun
                (<<"s2c">>, _, _) -> {error, fixture_worker_unavailable};
                (Type, Id, Extra) -> meck:passthrough([Type, Id, Extra])
            end),
            Response = patch(State, Gid, Body, Key),
            ?assert(meck:called(msg_store_ds, enqueue, [<<"s2c">>, '_', '_'])),
            Response
        after
            meck:unload(msg_store_ds)
        end,
    ?assertEqual(200, maps:get(status, R1), {first_call, R1}),
    Body1 = maps:get(body, R1),
    Effects =
        #{
            <<"revision">> := Revision,
            <<"notices">> := 1,
            <<"audits">> := Audits,
            <<"total_notices">> := TotalNotices
        } =
        edit_effects(Conn, Gid),
    ?assert(binary_to_integer(Revision) > binary_to_integer(BeforeRevision)),
    ?assertEqual(BeforeAudits + 1, Audits),
    ?assertEqual(BeforeNotices + 1, TotalNotices),
    R2 = patch(State, Gid, Body, Key),
    ?assertEqual(200, maps:get(status, R2), {replay_status, R2}),
    ?assertEqual(Body1, maps:get(body, R2), {replay_body_differs, R1, R2}),
    ?assertEqual(Effects, edit_effects(Conn, Gid)),
    ok.

edit_effects(Conn, Gid) ->
    {ok, [Result]} = elib_pg:query(
        Conn,
        <<"SELECT g.group_edit_revision::text AS revision, ",
            "(SELECT count(*) FROM msg_store_staging s WHERE s.action='group_edit' ",
            "AND s.payload->>'group_edit_revision'=g.group_edit_revision::text ",
            "AND s.payload->>'gid'=g.id::text) AS notices, ",
            "(SELECT count(*) FROM msg_store_staging s WHERE s.action='group_edit' ",
            "AND s.payload->>'gid'=g.id::text) AS total_notices, ",
            "(SELECT count(*) FROM enterprise_audit_event a WHERE a.action='group.updated' ",
            "AND a.resource_id=g.id) AS audits ", "FROM public.\"group\" g WHERE g.id=$1">>,
        [Gid]
    ),
    Result.

t19_idem_conflict(State) ->
    %% 同 key 异 body（digest 冲突）→ 409
    Body = #{<<"title">> => <<"intapi-p05b-conflict-title">>},
    R = patch(State, patch_group_id(State), Body, ?T19_KEY),
    ?assertEqual(409, maps:get(status, R), {case_id, <<"INT-19-IDEM-002">>, r, R}),
    ?assertEqual(<<"idempotency_conflict">>, error_code(R)),
    ok.

%%%===================================================================
%%% Helpers
%%%===================================================================

patch_group_id(State) ->
    maps:get(patch_group_id, State).

post_dir(State, Body, IdemKey) ->
    send(State, <<"POST">>, ?PATH_DIRECTORY_USERS, Body, IdemKey).

get_detail(State, GroupId) ->
    Headers = intbe02_http_support:auth(maps:get(cred_a, State)),
    intbe02_http_support:http(
        maps:get(port, State), <<"GET">>, group_path(GroupId), #{}, Headers
    ).

patch(State, GroupId, Body, IdemKey) ->
    send(State, <<"PATCH">>, group_path(GroupId), Body, IdemKey).

group_path(GroupId) ->
    GidBin = integer_to_binary(GroupId),
    <<?PATH_GROUP_PREFIX/binary, GidBin/binary>>.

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
