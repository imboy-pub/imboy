-module(group_creation_recovery_pg_tests).
-include_lib("eunit/include/eunit.hrl").
-include("eunit_setup.hrl").

%%%===================================================================
%%% @doc
%%% W04.b（channel-group-ux-v2.2）：真实 PostgreSQL 上验证工作区建群
%%% `group_logic:workspace_add_tx/4` 在初始成员入群失败时整体回滚。
%%%
%%% mock 套件（group_logic_tests / group_scope_tests）已覆盖
%%% 业务中止及异常返回引发 badmatch 时，事务包装均回滚并返回错误；
%%% 本套件在真实 PG 上证明同一事务语义：DS 层
%%% ensure_workspace_membership 对非 active workspace_member 抛
%%% {abort_tx, workspace_membership_required} 后，已插入的群行随事务回滚，
%%% 不留半成品群；对照组（成员资格存在）正常落库。
%%%
%%% W04.b（§6.4 C1）扩展：resource_create_receipt 受理合同——首受理同事务
%%% （初始名+成员+receipt+持久通知入队）、重放不重效（J23.b/c）、
%%% recover_only 只查零副作用（§6.4 恢复状态表）、成员失败全回滚（J23.a）、
%%% 解散删除标识与 7d 服务端过期窗口（J24.b）、规范等价/冲突（J24.c）。
%%% 规范摘要纯函数性质单测不依赖 DB。
%%%
%%% v2.2 验收（J23.a/b/c 命名 case，另见文件底部「J23 验收向量」节）：
%%%   - J23.a 提交前崩溃（事务内 exit 注入）与通知/receipt 入队失败注入
%%%     → 全回滚、同键可首次受理；
%%%   - J23.b 并发同键重放 → 单一逻辑受理结果（accepted+replayed）；
%%%   - J23.c 固定效果/消息身份复算 + staging UNIQUE 重复入队兜底。
%%%
%%% DB 不可用时按 TEST_WITH_DB 惯例 skip（PG-absent 运行不得计为通过）。
%%%===================================================================

%% Each case creates a fresh synthetic aggregate. Once an actual group is
%% Journal-owned, physical DELETE of its PG rows is deliberately fenced.
%% The owned test database lifecycle disposes those durable rows; do not
%% bypass authority, reuse identities, or silently ignore failed deletes.
new_fixture() ->
    #{
        org_id => elib_tsid:generate(organization),
        creator_uid => elib_tsid:generate(user),
        member_uid => elib_tsid:generate(user),
        outsider_uid => elib_tsid:generate(user),
        member2_uid => elib_tsid:generate(user),
        ws_id => elib_tsid:generate(workspace)
    }.

fixture_account(Uid) ->
    <<"w04b-pg-", (integer_to_binary(Uid))/binary>>.

seed_test_rows() ->
    Fixture = new_fixture(),
    Uids = [maps:get(Key, Fixture) || Key <- [creator_uid, member_uid, outsider_uid, member2_uid]],
    Accounts = [fixture_account(Uid) || Uid <- Uids],
    lists:foreach(
        fun({Sql, Params}) -> {ok, _} = elib_pg:execute(Sql, Params) end,
        [
            {
                <<
                    "INSERT INTO \"user\" (id, account, nickname, password, reg_ip, reg_cosv) VALUES ",
                    "($1,$5,$5,'w04b-synthetic','127.0.0.1','w04b-synthetic'),",
                    "($2,$6,$6,'w04b-synthetic','127.0.0.1','w04b-synthetic'),",
                    "($3,$7,$7,'w04b-synthetic','127.0.0.1','w04b-synthetic'),",
                    "($4,$8,$8,'w04b-synthetic','127.0.0.1','w04b-synthetic')"
                >>,
                Uids ++ Accounts
            },
            {<<"INSERT INTO organization (id, name, owner_id) VALUES ($1,'w04b-pg-org',$2)">>, [
                maps:get(org_id, Fixture), maps:get(creator_uid, Fixture)
            ]},
            {
                <<"INSERT INTO workspace (id, name, owner_id, organization_id, status, branding) ",
                    "VALUES ($1,'w04b-pg-ws',$2,$3,'active','{}'::jsonb)">>,
                [maps:get(ws_id, Fixture), maps:get(creator_uid, Fixture), maps:get(org_id, Fixture)]
            },
            %% 组织成员行：资源谓词要求 workspace 归属 org 时用户为 active
            %% organization_member。owner（CREATOR_UID）由
            %% trg_organization_owner_member_sync 自动同步，这里只补 MEMBER_UID；
            %% OUTSIDER_UID 仍然故意缺席两级成员表。
            {<<"INSERT INTO organization_member (organization_id, user_id, status) VALUES ($1,$2,'active')">>,
                [maps:get(org_id, Fixture), maps:get(member_uid, Fixture)]},
            {<<"INSERT INTO organization_member (organization_id, user_id, status) VALUES ($1,$2,'active')">>,
                [maps:get(org_id, Fixture), maps:get(member2_uid, Fixture)]},
            %% 初始成员只有 MEMBER_UID/MEMBER2_UID 有 active 资格；OUTSIDER_UID 故意缺席。
            {<<"INSERT INTO workspace_member (workspace_id, user_id, status) VALUES ($1,$2,'active'),($1,$3,'active'),($1,$4,'active')">>,
                [
                    maps:get(ws_id, Fixture), maps:get(creator_uid, Fixture), maps:get(member_uid, Fixture), maps:get(member2_uid, Fixture)
                ]}
        ]
    ),
    Fixture.

scoped_group_count(Fixture) ->
    case
        elib_pg:query(
            <<"SELECT COUNT(*) AS cnt FROM \"group\" WHERE workspace_id = $1">>,
            [maps:get(ws_id, Fixture)]
        )
    of
        {ok, [#{<<"cnt">> := Cnt}]} -> Cnt;
        Other -> error({scoped_group_count_failed, Other})
    end.

%%%===================================================================
%%% 用例
%%%===================================================================

workspace_member_failure_rolls_back_creation_test_() ->
    ?TEST_WITH_DB_TIMEOUT(30, fun() ->
        Fixture = seed_test_rows(),
        begin
            %% 对照组：资格齐全的初始成员 → 建群成功并落库。
            {ok, Gid} = group_logic:add(
                0, maps:get(creator_uid, Fixture), 2, [integer_to_binary(maps:get(member_uid, Fixture))], {<<"workspace">>, maps:get(ws_id, Fixture)}
            ),
            ?assertMatch(
                {ok, [#{<<"id">> := Gid, <<"scope">> := <<"workspace">>}]},
                elib_pg:query(
                    <<"SELECT id, scope FROM \"group\" WHERE id = $1">>, [Gid]
                )
            ),
            ?assertMatch(
                {ok, [_, _]},
                elib_pg:query(
                    <<"SELECT user_id FROM group_member WHERE group_id = $1 ORDER BY user_id">>,
                    [Gid]
                )
            ),
            BaseCount = scoped_group_count(Fixture),
            ?assertEqual(1, BaseCount),

            %% 失败组：OUTSIDER_UID 无 workspace_member 资格 → DS 层
            %% throw({abort_tx, workspace_membership_required})，整个建群事务回滚；
            %% add/5 公开合同把中止原因包装为 {409, 二进制文案}。
            ?assertMatch(
                {error, {409, _}},
                group_logic:add(
                    0,
                    maps:get(creator_uid, Fixture),
                    2,
                    [integer_to_binary(maps:get(outsider_uid, Fixture))],
                    {<<"workspace">>, maps:get(ws_id, Fixture)}
                )
            ),
            %% 前一成功群仍在，失败群未落库（群行数不变，无半成品）。
            ?assertEqual(BaseCount, scoped_group_count(Fixture)),
            ?assertMatch(
                {ok, []},
                elib_pg:query(
                    <<"SELECT id FROM \"group\" WHERE workspace_id = $1 AND id <> $2">>,
                    [maps:get(ws_id, Fixture), Gid]
                )
            ),

            %% 混合成员集：资格成员 + 无资格成员 → 首个失败即回滚，
            %% 资格成员也不落任何新群的群成员行。
            ?assertMatch(
                {error, {409, _}},
                group_logic:add(
                    0,
                    maps:get(creator_uid, Fixture),
                    2,
                    [integer_to_binary(maps:get(member_uid, Fixture)), integer_to_binary(maps:get(outsider_uid, Fixture))],
                    {<<"workspace">>, maps:get(ws_id, Fixture)}
                )
            ),
            ?assertEqual(BaseCount, scoped_group_count(Fixture)),
            %% 回滚后资格成员与无资格成员都不落任何新群的群成员行。
            {ok, []} = elib_pg:query(
                <<"SELECT user_id FROM group_member WHERE user_id IN ($1, $2) ",
                    "AND group_id <> $3">>,
                [maps:get(member_uid, Fixture), maps:get(outsider_uid, Fixture), Gid]
            )
        end
    end).

%%%===================================================================
%%% W04.b（channel-group-ux v2.2 §6.4 C1）：受理回执合同
%%%===================================================================

%% 规范载荷摘要纯函数：确定性、64hex、字段敏感性（顺序/去重语义由
%% normalize 端到端用例覆盖）。
canonical_digest_properties_test_() ->
    ?TEST_SIMPLE(fun() ->
        Base = #{
            title => <<"  规范名  ">>,
            scope => <<"workspace">>,
            workspace_id => 42,
            members => [2, 3, 5]
        },
        D1 = resource_create_receipt_repo:canonical_group_digest(Base),
        D2 = resource_create_receipt_repo:canonical_group_digest(Base),
        ?assertEqual(D1, D2),
        ?assertMatch({match, _}, re:run(D1, "^[0-9a-f]{64}$")),
        %% 敏感性：标题/scope/workspace 任一变化即不同摘要
        ?assertNotEqual(
            D1,
            resource_create_receipt_repo:canonical_group_digest(Base#{title => <<"其他名">>})
        ),
        ?assertNotEqual(
            D1,
            resource_create_receipt_repo:canonical_group_digest(Base#{scope => <<"personal">>})
        ),
        ?assertNotEqual(
            D1,
            resource_create_receipt_repo:canonical_group_digest(Base#{workspace_id => 43})
        ),
        %% personal 的 workspace_id 段为空：0 与任意值同摘要（不在规范形式内）
        ?assertEqual(
            resource_create_receipt_repo:canonical_group_digest(Base#{
                scope => <<"personal">>, workspace_id => 0
            }),
            resource_create_receipt_repo:canonical_group_digest(Base#{
                scope => <<"personal">>, workspace_id => 999
            })
        ),
        %% sha256_hex 确定性与小写
        ?assertEqual(
            resource_create_receipt_repo:sha256_hex(<<>>),
            <<"e3b0c44298fc1c149afbf4c8996fb92427ae41e4649b934ca495991b7852b855">>
        )
    end).

%% J04.b / J23.b：首受理（同事务初始名+成员+receipt+通知）→ 重放同 ID 同
%% 载荷不重效（资源/成员/回执行/通知计数全不变）；顺序不同+重复成员不构成
%% 新意图；真实载荷变化才 request_id_conflict。
receipt_first_accept_replay_conflict_test_() ->
    ?TEST_WITH_DB_TIMEOUT(60, fun() ->
        Fixture = seed_test_rows(),
        begin
            Members = [integer_to_binary(maps:get(member_uid, Fixture)), integer_to_binary(maps:get(member2_uid, Fixture))],
            {ok, Gid, accepted} = group_logic:add_with_receipt(
                0,
                maps:get(creator_uid, Fixture),
                2,
                Members,
                {<<"workspace">>, maps:get(ws_id, Fixture)},
                <<"req-acc-1">>,
                <<"W04b初始名"/utf8>>,
                false
            ),
            %% J04.b：初始名与成员同事务落库
            ?assertMatch(
                {ok, [#{<<"title">> := <<"W04b初始名"/utf8>>, <<"scope">> := <<"workspace">>}]},
                elib_pg:query(
                    <<"SELECT title, scope FROM \"group\" WHERE id = $1">>, [Gid]
                )
            ),
            {ok, MemberRows} = elib_pg:query(
                <<"SELECT user_id FROM group_member WHERE group_id = $1 ORDER BY user_id">>,
                [Gid]
            ),
            ?assertEqual(3, length(MemberRows)),
            %% receipt 已受理且未删除、未过期
            ?assertMatch(
                {ok, [#{<<"resource_id">> := Gid, <<"resource_deleted">> := false}]},
                receipt_row(Fixture, <<"req-acc-1">>)
            ),
            %% 初始成员各一份持久通知（效果身份计数=成员数）
            N1 = msg_effect_count(Fixture, Gid),
            ?assertEqual(length(Members), N1),

            %% J23.b：重放（响应丢失场景）——同 ID 同载荷
            ?assertEqual(
                {ok, Gid, replayed},
                group_logic:add_with_receipt(
                    0,
                    maps:get(creator_uid, Fixture),
                    2,
                    Members,
                    {<<"workspace">>, maps:get(ws_id, Fixture)},
                    <<"req-acc-1">>,
                    <<"W04b初始名"/utf8>>,
                    false
                )
            ),
            ?assertEqual(1, scoped_group_count(Fixture)),
            ?assertEqual(3, group_member_count(Gid)),
            ?assertEqual(1, receipt_count(Fixture)),
            %% 不重复通知（J23.c 业务邀请仅一份；staging/promoted 联合计数）
            ?assertEqual(N1, msg_effect_count(Fixture, Gid)),

            %% J24.c：顺序不同 + 重复成员 → 规范等价，仍是 replayed
            ?assertEqual(
                {ok, Gid, replayed},
                group_logic:add_with_receipt(
                    0,
                    maps:get(creator_uid, Fixture),
                    2,
                    [integer_to_binary(maps:get(member2_uid, Fixture)), integer_to_binary(maps:get(member_uid, Fixture)), integer_to_binary(maps:get(member_uid, Fixture))],
                    {<<"workspace">>, maps:get(ws_id, Fixture)},
                    <<"req-acc-1">>,
                    <<"W04b初始名"/utf8>>,
                    false
                )
            ),
            ?assertEqual(N1, msg_effect_count(Fixture, Gid)),

            %% J24.c：同键真实载荷变化（成员集不同）→ conflict，不剥键不换键
            ?assertEqual(
                {error, request_id_conflict},
                group_logic:add_with_receipt(
                    0,
                    maps:get(creator_uid, Fixture),
                    2,
                    [integer_to_binary(maps:get(outsider_uid, Fixture))],
                    {<<"workspace">>, maps:get(ws_id, Fixture)},
                    <<"req-acc-1">>,
                    <<"W04b初始名"/utf8>>,
                    false
                )
            ),
            ?assertEqual(1, scoped_group_count(Fixture)),
            ?assertEqual(N1, msg_effect_count(Fixture, Gid))
        end
    end).

%% §6.4 恢复状态表：recover_only 只查——未知键 create_not_accepted 且零
%% 副作用（不新增占位/资源/通知）；同键随后仍可首次受理（迟到请求仍可
%% 首次受理一次）；已知键只查返回同 ID replayed；只查载荷变化同样 conflict。
receipt_recover_only_semantics_test_() ->
    ?TEST_WITH_DB_TIMEOUT(60, fun() ->
        Fixture = seed_test_rows(),
        begin
            %% 未知键只查：create_not_accepted + 零副作用
            ?assertEqual(
                {error, create_not_accepted},
                group_logic:add_with_receipt(
                    0,
                    maps:get(creator_uid, Fixture),
                    2,
                    [integer_to_binary(maps:get(member_uid, Fixture))],
                    {<<"workspace">>, maps:get(ws_id, Fixture)},
                    <<"req-ro-1">>,
                    <<"只查名"/utf8>>,
                    true
                )
            ),
            ?assertEqual(0, receipt_count(Fixture)),
            ?assertEqual(0, scoped_group_count(Fixture)),

            %% 同键正常提交：迟到场景仍可首次受理一次
            {ok, Gid, accepted} = group_logic:add_with_receipt(
                0,
                maps:get(creator_uid, Fixture),
                2,
                [integer_to_binary(maps:get(member_uid, Fixture))],
                {<<"workspace">>, maps:get(ws_id, Fixture)},
                <<"req-ro-1">>,
                <<"只查名"/utf8>>,
                false
            ),
            ?assertEqual(1, receipt_count(Fixture)),

            %% 已知键只查：同 ID replayed（无新资源/通知）
            N1 = msg_effect_count(Fixture, Gid),
            ?assertEqual(
                {ok, Gid, replayed},
                group_logic:add_with_receipt(
                    0,
                    maps:get(creator_uid, Fixture),
                    2,
                    [integer_to_binary(maps:get(member_uid, Fixture))],
                    {<<"workspace">>, maps:get(ws_id, Fixture)},
                    <<"req-ro-1">>,
                    <<"只查名"/utf8>>,
                    true
                )
            ),
            ?assertEqual(1, scoped_group_count(Fixture)),
            ?assertEqual(N1, msg_effect_count(Fixture, Gid)),

            %% 只查路径同样拒绝载荷漂移
            ?assertEqual(
                {error, request_id_conflict},
                group_logic:add_with_receipt(
                    0,
                    maps:get(creator_uid, Fixture),
                    2,
                    [integer_to_binary(maps:get(member_uid, Fixture))],
                    {<<"workspace">>, maps:get(ws_id, Fixture)},
                    <<"req-ro-1">>,
                    <<"别的名"/utf8>>,
                    true
                )
            )
        end
    end).

%% J23.a：提交前失败（成员资格不足）→ 资源/成员/receipt/通知全部回滚，
%% 同键之后仍可首次受理。
receipt_member_failure_rolls_back_receipt_test_() ->
    ?TEST_WITH_DB_TIMEOUT(60, fun() ->
        Fixture = seed_test_rows(),
        begin
            ?assertMatch(
                {error, {409, _}},
                group_logic:add_with_receipt(
                    0,
                    maps:get(creator_uid, Fixture),
                    2,
                    [integer_to_binary(maps:get(outsider_uid, Fixture))],
                    {<<"workspace">>, maps:get(ws_id, Fixture)},
                    <<"req-fail-1">>,
                    <<"失败名"/utf8>>,
                    false
                )
            ),
            %% 全回滚：无资源、无 receipt、无通知副作用
            ?assertEqual(0, scoped_group_count(Fixture)),
            ?assertEqual(0, receipt_count(Fixture)),
            %% 同键可再次首次受理
            {ok, Gid, accepted} = group_logic:add_with_receipt(
                0,
                maps:get(creator_uid, Fixture),
                2,
                [integer_to_binary(maps:get(member_uid, Fixture))],
                {<<"workspace">>, maps:get(ws_id, Fixture)},
                <<"req-fail-1">>,
                <<"失败名"/utf8>>,
                false
            ),
            ?assertMatch(
                {ok, [#{<<"resource_id">> := Gid}]}, receipt_row(Fixture, <<"req-fail-1">>)
            ),
            ?assertEqual(1, msg_effect_count(Fixture, Gid))
        end
    end).

%% J24.b：删除例外与 7d 服务端时钟——解散同事务置位 resource_deleted，
%% 重放/只查不复活对象、不泄露内容；服务端受理年龄独立决定完整结果，
%% 过 7d 只给核对元信息（create_recovery_expired），receipt 仍阻止重建。
receipt_delete_and_expiry_window_test_() ->
    ?TEST_WITH_DB_TIMEOUT(60, fun() ->
        Fixture = seed_test_rows(),
        begin
            {ok, Gid, accepted} = group_logic:add_with_receipt(
                0,
                maps:get(creator_uid, Fixture),
                2,
                [integer_to_binary(maps:get(member_uid, Fixture))],
                {<<"workspace">>, maps:get(ws_id, Fixture)},
                <<"req-del-1">>,
                <<"待删名"/utf8>>,
                false
            ),
            %% Capture the exact pre-dissolution mode; missing post-dissolution
            %% cutover rows must never reclassify an owned group as legacy.
            OriginalEpoch = receipt_dissolution_prestate(Fixture, Gid),
            %% Journal-owned: dissolution commits to Ra before asynchronous PG
            %% projection; both replay paths must already deny immediately.
            ok = group_logic:dissolve(maps:get(creator_uid, Fixture), Gid),
            %% 删除例外优先：重放/只查都不复活、不泄露（错误≠首次创建）
            ?assertEqual(
                {error, {create_resource_unavailable, Gid}},
                group_logic:add_with_receipt(
                    0,
                    maps:get(creator_uid, Fixture),
                    2,
                    [integer_to_binary(maps:get(member_uid, Fixture))],
                    {<<"workspace">>, maps:get(ws_id, Fixture)},
                    <<"req-del-1">>,
                    <<"待删名"/utf8>>,
                    false
                )
            ),
            ?assertEqual(
                {error, {create_resource_unavailable, Gid}},
                group_logic:add_with_receipt(
                    0,
                    maps:get(creator_uid, Fixture),
                    2,
                    [integer_to_binary(maps:get(member_uid, Fixture))],
                    {<<"workspace">>, maps:get(ws_id, Fixture)},
                    <<"req-del-1">>,
                    <<"待删名"/utf8>>,
                    true
                )
            ),

            %% Still require the actual receipt deletion marker, with the
            %% owned group tombstone and exact projected dissolution event.
            Retained = assert_receipt_dissolved(Fixture, Gid, OriginalEpoch),

            %% 7d 窗口：服务端受理年龄（fixture 注入 8d 前）独立判定过期
            {ok, Gid2, accepted} = group_logic:add_with_receipt(
                0,
                maps:get(creator_uid, Fixture),
                2,
                [integer_to_binary(maps:get(member_uid, Fixture))],
                {<<"workspace">>, maps:get(ws_id, Fixture)},
                <<"req-exp-1">>,
                <<"过期名"/utf8>>,
                false
            ),
            {ok, _} = elib_pg:execute(
                <<"UPDATE resource_create_receipt SET server_accepted_at = ",
                    "CURRENT_TIMESTAMP - INTERVAL '8 days' ",
                    "WHERE uid = $1 AND request_id = $2">>,
                [maps:get(creator_uid, Fixture), <<"req-exp-1">>]
            ),
            {error, {create_recovery_expired, Gid2}} = group_logic:add_with_receipt(
                0,
                maps:get(creator_uid, Fixture),
                2,
                [integer_to_binary(maps:get(member_uid, Fixture))],
                {<<"workspace">>, maps:get(ws_id, Fixture)},
                <<"req-exp-1">>,
                <<"过期名"/utf8>>,
                false
            ),
            %% 过窗只查：仍禁止重建，只给核对 ID
            {error, {create_recovery_expired, Gid2}} = group_logic:add_with_receipt(
                0,
                maps:get(creator_uid, Fixture),
                2,
                [integer_to_binary(maps:get(member_uid, Fixture))],
                {<<"workspace">>, maps:get(ws_id, Fixture)},
                <<"req-exp-1">>,
                <<"过期名"/utf8>>,
                true
            ),
            %% Only the new resource is live; an owned dissolved resource
            %% retains its tombstone instead of physically deleting the row.
            ?assertEqual(2, receipt_count(Fixture)),
            ?assertEqual(1 + Retained, scoped_group_count(Fixture)),
            ?assertMatch({ok, [#{<<"id">> := Gid2}]}, elib_pg:query(
                <<"SELECT id FROM public.\"group\" WHERE workspace_id=$1 AND status=1">>,
                [maps:get(ws_id, Fixture)]))
        end
    end).

%%%===================================================================
%%% J23 验收向量（v2.2 验收 Backend 车道，J23.a/b/c 命名 case）
%%% 崩溃/失败注入采用仓内既有先例：meck_helper 直接 setup/cleanup
%%%（guard 只对测试侧调用者生效，常驻 worker 打进来的调用 passthrough），
%%% 事务语义断言全部落在真实 PG 上。
%%%===================================================================

%% J23.a（提交前崩溃）：事务体内 receipt 占位之后的非业务运行时崩溃
%%（exit 经 meck group_repo:update_by_id_tx 注入）→ with_conn 归一为
%% {db_exception, exit, _} 并 ROLLBACK：资源/成员/receipt/通知全部消失，
%% 同键随后仍可首次受理一次。
j23a_crash_mid_tx_rolls_back_all_and_key_reusable_test_() ->
    ?TEST_WITH_DB_TIMEOUT(60, fun() ->
        Fixture = seed_test_rows(),
        try
            {ok, _} = meck_helper:setup_mock(group_repo, [
                {'update_by_id_tx', 3, fun(_C, _Gid0, _D0) ->
                    exit({j23a_crash_injected, title_update})
                end}
            ]),
            ?assertEqual(
                {error, <<"群创建失败，请稍后重试"/utf8>>},
                group_logic:add_with_receipt(
                    0,
                    maps:get(creator_uid, Fixture),
                    2,
                    [integer_to_binary(maps:get(member_uid, Fixture))],
                    {<<"workspace">>, maps:get(ws_id, Fixture)},
                    <<"req-j23a-crash">>,
                    <<"崩溃名"/utf8>>,
                    false
                )
            ),
            %% 全回滚：无资源、无 receipt、无任何通知效果（staging∪msg_s2c）
            ?assertEqual(0, scoped_group_count(Fixture)),
            ?assertEqual(0, receipt_count(Fixture)),
            ?assertEqual(0, receipt_notify_effect_count(Fixture)),

            %% 注入移除后同键可首次受理（占位行已随事务消失）
            meck_helper:cleanup_mock(group_repo),
            {ok, Gid, accepted} = group_logic:add_with_receipt(
                0,
                maps:get(creator_uid, Fixture),
                2,
                [integer_to_binary(maps:get(member_uid, Fixture))],
                {<<"workspace">>, maps:get(ws_id, Fixture)},
                <<"req-j23a-crash">>,
                <<"崩溃名"/utf8>>,
                false
            ),
            ?assertEqual(1, scoped_group_count(Fixture)),
            ?assertMatch(
                {ok, [#{<<"resource_id">> := Gid, <<"resource_deleted">> := false}]},
                receipt_row(Fixture, <<"req-j23a-crash">>)
            ),
            ?assertEqual(1, receipt_notify_effect_count(Fixture))
        after
            meck_helper:cleanup_mock(group_repo)
        end
    end).

%% J23.a（通知入队失败）：通知 staging 失败（meck
%% msg_store_repo:stage_s2c_tx 注入 {error,_}）→ 逻辑层 throw
%% {abort_tx, receipt_notify_stage_failed} → 已插入的群/成员/receipt
%% 占位全部随事务回滚；同键随后可首次受理且通知恰好一份。
j23a_notify_stage_failure_rolls_back_receipt_test_() ->
    ?TEST_WITH_DB_TIMEOUT(60, fun() ->
        Fixture = seed_test_rows(),
        try
            {ok, _} = meck_helper:setup_mock(msg_store_repo, [
                {'stage_s2c_tx', 7, fun(
                    _C, _Mid, _Act, _Pld, _Fid, _Tid, _Cat
                ) ->
                    {error, j23a_stage_injected}
                end}
            ]),
            ?assertEqual(
                {error, <<"群创建失败，请稍后重试"/utf8>>},
                group_logic:add_with_receipt(
                    0,
                    maps:get(creator_uid, Fixture),
                    2,
                    [integer_to_binary(maps:get(member_uid, Fixture))],
                    {<<"workspace">>, maps:get(ws_id, Fixture)},
                    <<"req-j23a-notify">>,
                    <<"入队失败名"/utf8>>,
                    false
                )
            ),
            ?assertEqual(0, scoped_group_count(Fixture)),
            ?assertEqual(0, receipt_count(Fixture)),
            ?assertEqual(0, receipt_notify_effect_count(Fixture)),

            %% 注入移除后同键可首次受理
            meck_helper:cleanup_mock(msg_store_repo),
            {ok, Gid, accepted} = group_logic:add_with_receipt(
                0,
                maps:get(creator_uid, Fixture),
                2,
                [integer_to_binary(maps:get(member_uid, Fixture))],
                {<<"workspace">>, maps:get(ws_id, Fixture)},
                <<"req-j23a-notify">>,
                <<"入队失败名"/utf8>>,
                false
            ),
            ?assertEqual(1, scoped_group_count(Fixture)),
            ?assertEqual(1, receipt_count(Fixture)),
            %% 每个初始成员恰好一份持久通知效果
            ?assertEqual(1, msg_effect_count(Fixture, Gid))
        after
            meck_helper:cleanup_mock(msg_store_repo)
        end
    end).

%% J23.b（并发重放）：同键两进程并发首次受理——advisory xact lock 在
%% 触碰 receipt/资源锁之前串行化，后到者在事务内命中已提交占位走重放。
%% 不变量：恰好一个资源、一份 receipt、每成员恰好一份通知；结果集合
%% 恰为 {accepted, replayed}（不可能双 accepted）。
j23b_concurrent_same_key_single_acceptance_test_() ->
    ?TEST_WITH_DB_TIMEOUT(60, fun() ->
        Fixture = seed_test_rows(),
        begin
            Uid = maps:get(creator_uid, Fixture),
            RequestId = <<"req-j23b-race">>,
            Members = [integer_to_binary(maps:get(member_uid, Fixture)), integer_to_binary(maps:get(member2_uid, Fixture))],
            Fun = fun() ->
                group_logic:add_with_receipt(
                    0, Uid, 2, Members,
                    {<<"workspace">>, maps:get(ws_id, Fixture)},
                    RequestId, <<"并发名"/utf8>>, false
                )
            end,
            Results = resource_receipt_race_fixture:run(Uid, <<"create_group">>, RequestId, Fun),

            %% 两个调用都不崩、都返回完整三元组
            ?assert(
                lists:all(
                    fun
                        ({ok, _, _}) -> true;
                        (_) -> false
                    end,
                    Results
                )
            ),
            %% 恰好一个 accepted + 一个 replayed
            ?assertEqual(1, length([ok || {ok, _, accepted} <- Results])),
            ?assertEqual(1, length([ok || {ok, _, replayed} <- Results])),
            [{ok, GidA, _}, {ok, GidB, _}] = Results,
            ?assertEqual(GidA, GidB),

            %% 单一逻辑受理结果：一资源/一 receipt/每成员一份通知
            ?assertEqual(1, scoped_group_count(Fixture)),
            ?assertEqual(1, receipt_count(Fixture)),
            ?assertEqual(2, msg_effect_count(Fixture, GidA)),
            %% The genuine nested-connection guard remains in force.
            ?assertEqual({error, nested_connection_unsupported},
                elib_pg:with_tx(fun(_) -> elib_pg:query(<<"SELECT 1">>, []) end))
        end
    end).

%% J23.c（固定消息/效果身份 + 崩溃恢复重投安全网）：
%%  1. 受理提交后，通知 MsgId 由逻辑效果身份确定派生且可独立复算
%%     （"s2c-" ++ hex(sha256(EffectKey|ToUid)[0:16])）——恢复重投永远
%%     投递同一身份，接收方按 msg_id 去重即得一份邀请；
%%  2. 同一 MsgId 的意外重复入队（新事务/新连接，模拟崩溃后重复恢复）
%%     被 staging UNIQUE(type,msg_id) 兜底拒绝，不产生第二份效果；
%%  3. 已提交未响应重放不再入队（效果计数不变）。
j23c_fixed_effect_identity_and_duplicate_stage_rejected_test_() ->
    ?TEST_WITH_DB_TIMEOUT(60, fun() ->
        Fixture = seed_test_rows(),
        begin
            Members = [integer_to_binary(maps:get(member_uid, Fixture)), integer_to_binary(maps:get(member2_uid, Fixture))],
            {ok, Gid, accepted} = group_logic:add_with_receipt(
                0,
                maps:get(creator_uid, Fixture),
                2,
                Members,
                {<<"workspace">>, maps:get(ws_id, Fixture)},
                <<"req-j23c-id">>,
                <<"身份名"/utf8>>,
                false
            ),

            %% 1. 效果身份复算：staging∪msg_s2c 的 msg_id 集合 == 派生集合
            EffectKey = <<"create_group|req-j23c-id|group_member_join">>,
            ExpectedIds =
                [expected_receipt_msg_id(EffectKey, M) || M <- [maps:get(member_uid, Fixture), maps:get(member2_uid, Fixture)]],
            ?assertEqual(
                lists:sort(ExpectedIds), lists:sort(receipt_effect_msg_ids(Fixture, Gid))
            ),

            %% 2. 重复入队兜底：同一 MsgId 再走一次独立事务 staging → 唯一
            %% 约束拒绝（紧跟首受理执行，规避 worker 晋升+延迟清理窗口）
            DuplicateRes = elib_pg:with_tx(fun(Conn) ->
                msg_store_repo:stage_s2c_tx(
                    Conn,
                    hd(ExpectedIds),
                    <<"group_member_join">>,
                    #{<<"gid">> => Gid},
                    maps:get(creator_uid, Fixture),
                    maps:get(member_uid, Fixture),
                    elib_dt:now()
                )
            end),
            ?assertMatch({error, _}, DuplicateRes),
            ?assertEqual(2, msg_effect_count(Fixture, Gid)),

            %% 3. 重放（响应丢失场景）零新效果
            ?assertEqual(
                {ok, Gid, replayed},
                group_logic:add_with_receipt(
                    0,
                    maps:get(creator_uid, Fixture),
                    2,
                    Members,
                    {<<"workspace">>, maps:get(ws_id, Fixture)},
                    <<"req-j23c-id">>,
                    <<"身份名"/utf8>>,
                    false
                )
            ),
            ?assertEqual(2, msg_effect_count(Fixture, Gid))
        end
    end).

%%%===================================================================
%%% J23 辅助
%%%===================================================================

%% 固定效果身份 → 稳定 MsgId（J23.c）：镜像
%% msg_s2c_ds:deterministic_msg_id/2 的派生合同（sha256 前 16 字节小写
%% hex，前缀 "s2c-"）。派生规则变化时本用例按验收意图失败（身份固定
%% 是 J23.c 的验收点，接收端按 msg_id 去重依赖其跨崩溃/重投稳定）。
expected_receipt_msg_id(EffectKey, ToUid) ->
    ToBin = integer_to_binary(ToUid),
    <<Head:16/binary, _/binary>> = crypto:hash(sha256, <<EffectKey/binary, $|, ToBin/binary>>),
    <<"s2c-", (string:lowercase(binary:encode_hex(Head)))/binary>>.

%% 受理通知效果的 msg_id 集合（J23.c）：staging 与已晋升两侧按 msg_id
%% 去重联合——与 worker 晋升/清理进度无关，只取决于效果身份本身。
receipt_effect_msg_ids(Fixture, Gid) ->
    GidBin = integer_to_binary(Gid),
    case
        elib_pg:query(
            <<"SELECT DISTINCT msg_id FROM (",
                "SELECT msg_id FROM msg_store_staging WHERE from_id = $1 ",
                "AND action = 'group_member_join' AND payload->>'gid' = $2 ", "UNION ",
                "SELECT msg_id FROM msg_s2c WHERE from_id = $1 ",
                "AND action = 'group_member_join' AND payload->>'gid' = $2", ") ids">>,
            [maps:get(creator_uid, Fixture), GidBin]
        )
    of
        {ok, Rows} -> [M || #{<<"msg_id">> := M} <- Rows];
        Other -> error({receipt_effect_msg_ids_failed, Other})
    end.

%% 提交前失败向量（J23.a）：本夹具创作者名下不得残留任何
%% group_member_join 通知效果（staging∪msg_s2c 联合去重计数）。
receipt_notify_effect_count(Fixture) ->
    case
        elib_pg:query(
            <<"SELECT COUNT(DISTINCT msg_id) AS cnt FROM (",
                "SELECT msg_id FROM msg_store_staging WHERE from_id = $1 ",
                "AND action = 'group_member_join' ", "UNION ",
                "SELECT msg_id FROM msg_s2c WHERE from_id = $1 ",
                "AND action = 'group_member_join'", ") effects">>,
            [maps:get(creator_uid, Fixture)]
        )
    of
        {ok, [#{<<"cnt">> := Cnt}]} -> Cnt;
        Other -> error({receipt_notify_effect_count_failed, Other})
    end.

%%%===================================================================
%%% W04.b 辅助
%%%===================================================================

%% The unowned PG path must mark/delete synchronously. For an owned group
%% the projector commits all three facts together; wait only on that exact
%% group and receipt, never synthesize state or force a projector.
receipt_dissolution_prestate(Fixture, Gid) ->
    Uid = maps:get(creator_uid, Fixture),
    case receipt_dissolution_state(Uid, Gid) of
        #{<<"epoch">> := Epoch, <<"resource_deleted">> := false,
          <<"status">> := 1, <<"dissolution_epoch">> := null}
          when Epoch =:= null; is_integer(Epoch), Epoch > 0 -> Epoch;
        Other -> error({unexpected_receipt_dissolution_prestate, Other})
    end.

assert_receipt_dissolved(Fixture, Gid, null) ->
    Uid = maps:get(creator_uid, Fixture),
    case receipt_dissolution_state(Uid, Gid) of
        #{<<"epoch">> := null, <<"resource_deleted">> := true,
          <<"status">> := null, <<"dissolution_epoch">> := null} -> 0;
        Other -> error({unexpected_unowned_receipt_dissolution, Other})
    end;
assert_receipt_dissolved(Fixture, Gid, Epoch) when is_integer(Epoch), Epoch > 0 ->
    Uid = maps:get(creator_uid, Fixture),
    await_receipt_dissolution(Uid, Gid, Epoch,
        erlang:monotonic_time(millisecond) + 15000),
    1.

await_receipt_dissolution(Uid, Gid, Epoch, Deadline) ->
    true = erlang:monotonic_time(millisecond) < Deadline,
    State = receipt_dissolution_state(Uid, Gid),
    case erlang:monotonic_time(millisecond) < Deadline of
        true -> ok;
        false -> error({receipt_dissolution_projection_timeout, State})
    end,
    case State of
        #{<<"epoch">> := Epoch, <<"resource_deleted">> := true, <<"status">> := -1,
          <<"dissolution_epoch">> := Epoch, <<"actor">> := Uid,
          <<"event_id">> := EventId, <<"partition_seq">> := Seq}
          when is_binary(EventId), byte_size(EventId) > 0, is_integer(Seq), Seq > 0 -> ok;
        #{<<"epoch">> := Epoch, <<"resource_deleted">> := false,
          <<"status">> := 1, <<"dissolution_epoch">> := null} = Pending ->
            case erlang:monotonic_time(millisecond) < Deadline of
                true -> timer:sleep(50), await_receipt_dissolution(Uid, Gid, Epoch, Deadline);
                false -> error({receipt_dissolution_projection_timeout, Pending})
            end;
        Other -> error({receipt_dissolution_projection_inconsistent, Other})
    end.

receipt_dissolution_state(Uid, Gid) ->
    Sql = <<"SELECT r.resource_deleted,g.status,c.cutover_epoch AS epoch,",
        "d.cutover_epoch AS dissolution_epoch,d.actor_uid AS actor,d.event_id,d.partition_seq ",
        "FROM public.resource_create_receipt r ",
        "LEFT JOIN public.\"group\" g ON g.id=r.resource_id ",
        "LEFT JOIN public.msg_journal_c2g_cutover c ON c.group_id=r.resource_id ",
        "LEFT JOIN public.msg_journal_c2g_dissolution d ON d.group_id=r.resource_id ",
        "WHERE r.uid=$1 AND r.operation='create_group' AND r.request_id='req-del-1' ",
        "AND r.resource_id=$2">>,
    case elib_pg:query(Sql, [Uid, Gid]) of
        {ok, [Row]} -> Row;
        Other -> error({receipt_dissolution_read_failed, Other})
    end.

receipt_row(Fixture, RequestId) ->
    elib_pg:query(
        <<"SELECT resource_id, resource_deleted FROM resource_create_receipt ",
            "WHERE uid = $1 AND request_id = $2">>,
        [maps:get(creator_uid, Fixture), RequestId]
    ).

receipt_count(Fixture) ->
    case
        elib_pg:query(
            <<"SELECT COUNT(*) AS cnt FROM resource_create_receipt WHERE uid = $1">>,
            [maps:get(creator_uid, Fixture)]
        )
    of
        {ok, [#{<<"cnt">> := Cnt}]} -> Cnt;
        Other -> error({receipt_count_failed, Other})
    end.

group_member_count(Gid) ->
    case
        elib_pg:query(
            <<"SELECT COUNT(*) AS cnt FROM group_member WHERE group_id = $1">>, [Gid]
        )
    of
        {ok, [#{<<"cnt">> := Cnt}]} -> Cnt;
        Other -> error({group_member_count_failed, Other})
    end.

%% 固定效果身份计数（J23.c）：staging（msg_store_staging）与已晋升
%% （msg_s2c）两侧按 msg_id 去重联合计数——worker 晋升后 staging 行保留
%%（processed_at 标记、延迟清理），两侧并存的同一效果身份只计一次；
%% (action, payload->>gid, from_id) 定位本用例创建的 group_member_join。
msg_effect_count(Fixture, Gid) ->
    GidBin = integer_to_binary(Gid),
    case
        elib_pg:query(
            <<"SELECT COUNT(DISTINCT msg_id) AS cnt FROM (",
                "SELECT msg_id FROM msg_store_staging WHERE from_id = $1 ",
                "AND action = 'group_member_join' AND payload->>'gid' = $2 ", "UNION ALL ",
                "SELECT msg_id FROM msg_s2c WHERE from_id = $1 ",
                "AND action = 'group_member_join' AND payload->>'gid' = $2", ") effects">>,
            [maps:get(creator_uid, Fixture), GidBin]
        )
    of
        {ok, [#{<<"cnt">> := Cnt}]} -> Cnt;
        Other -> error({msg_effect_count_failed, Other})
    end.
