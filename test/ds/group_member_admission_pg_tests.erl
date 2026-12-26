%%% @doc T05a（ENT48H-RUN1）真库 focused 套件：group_member_admission_ds
%%% 原子建群加人 / 工作区成员自动补齐共享原语（合同 T05-contract.v1_4）。
%%%
%%% 覆盖（冻结合同逐条）：
%%%   ① 自动补齐：非 workspace_member 的本 org active Human → admit 补
%%%      workspace_member(role=member,status=active) 一行；重复 admit 幂等
%%%   ② 混批全有或全无：合法+被拒候选混批 → batch_member_rejected 完整清单，
%%%      workspace_member 行数前后不变（零残留）
%%%   ③ 拒绝语义：guest / removed / 跨企业 / 非 Human / 非本 org 逐原子
%%%   ④ 容量：member_max 预检不足 → {error, {group_capacity_reached, Uids}}
%%%   ⑤ evaluate 只读（行数不变）且与 admit 失败清单一致
%%%   ⑥ 并发：双 PG 连接同批 admit 串行化恰好一行；admit vs 既有
%%%      lock_inviter_tx（频道讨论群）并发无死锁（v1_2 channel_binding_lock）
%%%   ⑦ 注入写入失败零残留（Journal prepare/INSERT 中断 → 回滚后零残留）
%%%   ⑧(v1_4) 锁序：organization 最先——admit vs 目录离场（org 锁 →
%%%      remove_organization_memberships_tx）双向无 40P01；admit vs 加入路径
%%%      （org SHARE → ws FOR UPDATE → 成员 upsert）双向无 40P01
%%%   ⑨(v1_4) workspace_organization_changed 防御分支（锁下重读不一致）
%%%   ⑩(v1_3/v1_4) restore_removed：removed(member) 恢复恰一行；不带选项仍拒；
%%%      guest/owner 非 active 仍拒；违规组合 invalid_request；
%%%      restore_authorize 通过/拒绝/缺回调 + NOWAIT 55P03 锁证明
%%%
%%% 隔离：inttest_marker_db 一次性 marker 库（env 前缀 T05A_ADMIT）。数据用例
%%% 一律 BEGIN/ROLLBACK 自清理。elib_tsid:init/1 直接初始化（无 app boot）。
-module(group_member_admission_pg_tests).

-include_lib("eunit/include/eunit.hrl").
-include_lib("epgsql/include/epgsql.hrl").

-define(PREFIX, <<"T05A_ADMIT">>).

%% 夹具 ID（985 段独立；marker 库一次性，段号仅防套件间阅读混淆）
-define(ORG_A, 985101).
-define(ORG_B, 985102).
-define(OWNER_A, 985001).
-define(H_A1, 985011).
-define(H_A2, 985012).
-define(H_A3, 985013).
-define(H_A4, 985014).
-define(H_A5, 985015).
-define(H_A6, 985016).
-define(H_B1, 985021).
-define(AGENT_A, 985031).

-define(H_A7, 985017).
-define(H_A8, 985018).
-define(H_A9, 985019).
-define(H_A10, 985020).
-define(WS_A1, 985201).
-define(G_A1, 985301).
-define(G_FULL, 985302).
-define(CH_G1, 985401).

%%%===================================================================
%%% Fixture
%%%===================================================================

group_member_admission_pg_test_() ->
    case env_ready() of
        true -> {timeout, 900, {setup, fun setup/0, fun cleanup/1, fun cases/1}};
        false -> []
    end.

env_ready() ->
    ready(os:getenv("T05A_ADMIT_PG_USER")) andalso
        ready(os:getenv("T05A_ADMIT_PG_PASSWORD")).

ready(V) when is_list(V) -> V =/= "";
ready(_) -> false.

setup() ->
    ok = elib_tsid:init(#{dc_id => 1, node_id => 8}),
    {ok, _} = application:ensure_all_started(throttle),
    %% eunit VM 无 app PG 池：workspace_guard 的 autocommit 归属解析
    %%（elib_pg:one → query_ro seam）不可用（BE06 d01 同款）——套件级 mock
    %% resolver 恒等返回 {workspace, WsId} → {ok, WsId}（语义等价真实解析；
    %% 守卫的 archived 判定与 admission 的行锁仍走真实 FOR UPDATE）。
    ok = meck:new(workspace_resolver, [passthrough, no_link]),
    ok = meck:expect(workspace_resolver, resolve_workspace, fun({workspace, WsId}) ->
        {ok, WsId}
    end),
    %% journal 修订守卫的 lease tenant 是 app boot 产物（eunit VM 无该进程）：
    %% seam mock revision_fence（fence 通信面）；prepare/lock_tx 仍走真库。
    ok = meck:new(imboy_journal, [passthrough, no_link]),
    ok = meck:expect(imboy_journal, revision_fence, fun(_Tenant, Op, _To) ->
        case Op of
            %% resolve_pending 读：无 pending 修订（marker 库隔离，无历史行）
            {read, _} -> {ok, missing, done};
            _ -> {ok, ok, done}
        end
    end),
    %% guard:tenant() 从 env 取 lease 租约进程；占位 self()（fence 通信已被
    %% 上方 seam mock 承接，不再真通信）。
    ok = application:set_env(imboy, journal_lease_tenant, {dedicated, self()}),
    State =
        inttest_marker_db:provision(#{
            env_prefix => ?PREFIX,
            connect_extra => #{codecs => [{epgsql_codec_rfc3339_bin, []}]},
            candidate_template => true
        }),
    C = maps:get(conn, State),
    ok = exec(C, <<"BEGIN">>),
    try
        seed_matrix(C),
        ok = exec(C, <<"COMMIT">>)
    catch
        Class:Reason:Stack ->
            _ = exec_quiet(C, <<"ROLLBACK">>),
            inttest_marker_db:release(State),
            erlang:raise(Class, {fixture_seed_failed, Reason}, Stack)
    end,
    State.

cleanup(State) ->
    _ = application:unset_env(imboy, journal_lease_tenant),
    meck:unload(workspace_resolver),
    meck:unload(imboy_journal),
    inttest_marker_db:release(State),
    ok.

cases(State) ->
    [
        {"admit_backfills_ws_member", with_tx(State, fun t01_admit_backfills_ws_member/1)},
        {"repeat_admit_idempotent", with_tx(State, fun t02_repeat_admit_idempotent/1)},
        {"mixed_batch_all_or_nothing", with_tx(State, fun t03_mixed_batch_all_or_nothing/1)},
        {"reject_atoms", with_tx(State, fun t04_reject_atoms/1)},
        {"capacity_reached", with_tx(State, fun t05_capacity_reached/1)},
        {"evaluate_read_only_and_matches_admit",
            with_tx(State, fun t06_evaluate_read_only_and_matches_admit/1)},
        {"concurrent_admit_serialize",
            {timeout, 120, fun() ->
                t07_concurrent_admit_serialize(State)
            end}},
        {"concurrent_channel_binding_no_deadlock",
            {timeout, 120, fun() ->
                t08_concurrent_channel_binding_no_deadlock(State)
            end}},
        {"write_failure_no_residue", with_tx(State, fun t09_write_failure_no_residue/1)},
        {"restore_removed_semantics", with_tx(State, fun t10_restore_removed_semantics/1)},
        {"restore_authorize_hook",
            {timeout, 120, fun() ->
                t11_restore_authorize_hook(State)
            end}},
        {"workspace_organization_changed",
            {timeout, 120, fun() ->
                t12_workspace_organization_changed(State)
            end}},
        {"concurrent_vs_directory_remove_no_deadlock",
            {timeout, 120, fun() ->
                t13_concurrent_vs_directory_remove_no_deadlock(State)
            end}},
        {"concurrent_vs_join_path_no_deadlock",
            {timeout, 120, fun() ->
                t14_concurrent_vs_join_path_no_deadlock(State)
            end}}
    ].

%% 延迟执行（BE06_INTTEST 同款 ?_test 包装）。
with_tx(State, TestFun) ->
    ?_test(begin
        C = conn(State),
        ok = exec(C, <<"BEGIN">>),
        %% 直连 BEGIN（非 elib_pg:with_tx）时 Journal 守卫的 after_commit
        %% 依赖进程字典事务上下文（BE06 d01 同款种子）。
        put(elib_pg_commit_actions, {C, #{}}),
        try
            TestFun(State),
            ok
        after
            exec_quiet(C, <<"ROLLBACK">>),
            erase(elib_pg_commit_actions)
        end
    end).

%%%===================================================================
%%% Seed（985 段独立夹具）
%%%===================================================================

seed_matrix(C) ->
    lists:foreach(fun(Uid) -> seed_user(C, Uid) end, [
        ?OWNER_A,
        ?H_A1,
        ?H_A2,
        ?H_A3,
        ?H_A4,
        ?H_A5,
        ?H_A6,
        ?H_B1,
        ?AGENT_A,
        ?H_A7,
        ?H_A8,
        ?H_A9,
        ?H_A10
    ]),
    seed_agent_flag(C, ?AGENT_A),
    seed_org(C, ?ORG_A, ?OWNER_A),
    seed_org(C, ?ORG_B, ?H_B1),
    seed_org_member(C, ?ORG_A, ?H_A1),
    seed_org_member(C, ?ORG_A, ?H_A2),
    seed_org_member(C, ?ORG_A, ?H_A3),
    seed_org_member(C, ?ORG_A, ?H_A4),
    seed_org_member(C, ?ORG_A, ?H_A6),
    seed_org_member(C, ?ORG_A, ?AGENT_A),
    %% v1_4 并发用例的干净目标：org active、无 workspace_member 行
    seed_org_member(C, ?ORG_A, ?H_A7),
    seed_org_member(C, ?ORG_A, ?H_A8),
    seed_org_member(C, ?ORG_A, ?H_A9),
    seed_org_member(C, ?ORG_A, ?H_A10),
    seed_workspace(C, ?WS_A1, ?ORG_A, ?OWNER_A),
    seed_ws_member(C, ?WS_A1, ?OWNER_A),
    seed_ws_member(C, ?WS_A1, ?H_A1),
    seed_ws_guest(C, ?WS_A1, ?H_A2),
    seed_ws_removed_member(C, ?WS_A1, ?H_A3),
    seed_ws_removed_guest(C, ?WS_A1, ?H_A6),
    seed_human_group(C, ?G_A1, ?WS_A1, ?OWNER_A, 1000),
    seed_human_group(C, ?G_FULL, ?WS_A1, ?OWNER_A, 1),
    seed_group_member(C, ?G_A1, ?OWNER_A),
    seed_group_member(C, ?G_FULL, ?OWNER_A),
    seed_group_channel_link(C, ?CH_G1, ?G_A1),
    ok.

seed_user(C, Uid) ->
    exec_params(
        C,
        <<
            "INSERT INTO \"user\"(id,password,account,reg_ip,reg_cosv) "
            "VALUES ($1,'synthetic',$2,'127.0.0.1','t05a') ON CONFLICT DO NOTHING"
        >>,
        [Uid, <<"t05a_u", (integer_to_binary(Uid))/binary>>]
    ).

%% Agent 标记：user.account_type=1（00000027 词表 0=human 1=ai_agent）
seed_agent_flag(C, Uid) ->
    exec_params(C, <<"UPDATE \"user\" SET account_type = 1 WHERE id = $1">>, [Uid]).

seed_org(C, OrgId, OwnerUid) ->
    exec_params(
        C,
        <<
            "INSERT INTO organization (id, name, owner_id, status, branding, settings, "
            "created_at, updated_at) VALUES ($1, 't05a-org', $2, 'active', '{}'::jsonb, "
            "'{}'::jsonb, CURRENT_TIMESTAMP, CURRENT_TIMESTAMP)"
        >>,
        [OrgId, OwnerUid]
    ).

seed_org_member(C, OrgId, Uid) ->
    exec_params(
        C,
        <<
            "INSERT INTO organization_member (organization_id, user_id, role, status, "
            "joined_at, created_at, updated_at) VALUES ($1, $2, 'member', 'active', "
            "CURRENT_TIMESTAMP, CURRENT_TIMESTAMP, CURRENT_TIMESTAMP)"
        >>,
        [OrgId, Uid]
    ).

seed_workspace(C, WsId, OrgId, OwnerUid) ->
    exec_params(
        C,
        <<
            "INSERT INTO workspace (id, name, owner_id, status, organization_id, "
            "created_at, updated_at) VALUES ($1, $2, $3, 'active', $4, "
            "CURRENT_TIMESTAMP, CURRENT_TIMESTAMP)"
        >>,
        [WsId, <<"t05a-ws-", (integer_to_binary(WsId))/binary>>, OwnerUid, OrgId]
    ).

ws_member_sql() ->
    <<
        "INSERT INTO workspace_member (workspace_id, user_id, role, status, "
        "joined_at, created_at, updated_at) VALUES ($1, $2, $3, $4, "
        "CURRENT_TIMESTAMP, CURRENT_TIMESTAMP, CURRENT_TIMESTAMP)"
    >>.

seed_ws_member(C, WsId, Uid) ->
    exec_params(C, ws_member_sql(), [WsId, Uid, <<"member">>, <<"active">>]).

seed_ws_guest(C, WsId, Uid) ->
    exec_params(C, ws_member_sql(), [WsId, Uid, <<"guest">>, <<"active">>]).

%% removed(member) 行：restore_removed 显式恢复用例夹具
seed_ws_removed_member(C, WsId, Uid) ->
    exec_params(C, ws_member_sql(), [WsId, Uid, <<"member">>, <<"removed">>]).

%% removed(guest) 行：恢复拒绝用例夹具（不恢复、不改角色）
seed_ws_removed_guest(C, WsId, Uid) ->
    exec_params(C, ws_member_sql(), [WsId, Uid, <<"guest">>, <<"removed">>]).

seed_human_group(C, Gid, WsId, OwnerUid, Max) ->
    exec_params(
        C,
        <<
            "INSERT INTO \"group\" (id, type, join_limit, owner_uid, creator_uid, "
            "introduction, title, status, member_count, member_max, scope, workspace_id, "
            "created_at, updated_at) VALUES ($1, 2, 3, $2, $2, '', 't05a-group', 1, 1, "
            "$4, 'workspace', $3, CURRENT_TIMESTAMP, CURRENT_TIMESTAMP)"
        >>,
        [Gid, OwnerUid, WsId, Max]
    ).

seed_group_member(C, Gid, Uid) ->
    exec_params(
        C,
        <<
            "INSERT INTO group_member (id, group_id, user_id, role, is_join, join_mode, "
            "status, created_at, updated_at) VALUES ($1, $2, $3, 4, true, 't05a', 1, "
            "CURRENT_TIMESTAMP, CURRENT_TIMESTAMP) ON CONFLICT DO NOTHING"
        >>,
        [elib_tsid:generate(group_member), Gid, Uid]
    ).

%% 频道讨论群绑定（channel.discussion_group_id → group.id，lock_group_tx 的
%% 判定面；00000166）。channel 行按 00000003 最小必需列插入。
seed_group_channel_link(C, ChId, Gid) ->
    exec_params(
        C,
        <<
            "INSERT INTO channel (id, name, creator_uid, status, created_at, "
            "updated_at) VALUES ($1, 't05a-ch', $2, 1, CURRENT_TIMESTAMP, "
            "CURRENT_TIMESTAMP) ON CONFLICT (id) DO NOTHING"
        >>,
        [ChId, ?OWNER_A]
    ),
    exec_params(
        C,
        <<"UPDATE channel SET discussion_group_id = $2 WHERE id = $1">>,
        [ChId, Gid]
    ).

%%%===================================================================
%%% ①–⑦ 用例
%%%===================================================================

opts() -> #{scope => app_jwt}.

%% ① H_A4（本 org active、无 ws 行）→ admit 补 member/active 一行。
t01_admit_backfills_ws_member(State) ->
    C = conn(State),
    {ok, [?H_A4], [?H_A4]} =
        group_member_admission_ds:admit_batch_tx(C, ?WS_A1, undefined, [?H_A4], opts()),
    {ok, _, [{<<"member">>, <<"active">>}]} =
        epgsql:equery(
            C,
            "SELECT role, status FROM workspace_member WHERE workspace_id=$1 AND user_id=$2",
            [?WS_A1, ?H_A4]
        ),
    ok.

%% ① 重复 admit 幂等：已有行不重复写（第二返回 backfill=[]）。
t02_repeat_admit_idempotent(State) ->
    C = conn(State),
    {ok, [?H_A4], [?H_A4]} =
        group_member_admission_ds:admit_batch_tx(C, ?WS_A1, undefined, [?H_A4], opts()),
    {ok, [?H_A4], []} =
        group_member_admission_ds:admit_batch_tx(C, ?WS_A1, undefined, [?H_A4], opts()),
    {ok, _, [{1}]} =
        epgsql:equery(
            C,
            "SELECT count(*)::int FROM workspace_member WHERE workspace_id=$1 AND user_id=$2",
            [?WS_A1, ?H_A4]
        ),
    ok.

%% ② 合法（H_A4）+ 被拒（guest H_A2）混批 → batch_member_rejected 完整清单，
%% ws 行数前后不变（零残留）。
t03_mixed_batch_all_or_nothing(State) ->
    C = conn(State),
    {ok, _, [{Before}]} = ws_count(C),
    ?assertMatch(
        {error, {batch_member_rejected, [{?H_A2, member_guest_denied}]}},
        group_member_admission_ds:admit_batch_tx(C, ?WS_A1, undefined, [?H_A4, ?H_A2], opts())
    ),
    {ok, _, [{Before}]} = ws_count(C),
    ok.

ws_count(C) ->
    epgsql:equery(
        C, "SELECT count(*)::int FROM workspace_member WHERE workspace_id=$1", [?WS_A1]
    ).

%% ③ 逐原子：guest / removed(ws) / 跨企业 / Agent / 非本 org / org removed。
t04_reject_atoms(State) ->
    C = conn(State),
    %% guest（ws role=guest，AC-G1-2 不升级）
    ?assertMatch(
        {error, {batch_member_rejected, [{?H_A2, member_guest_denied}]}},
        group_member_admission_ds:admit_batch_tx(C, ?WS_A1, undefined, [?H_A2], opts())
    ),
    %% removed（ws 行 removed 且不带 restore 选项，不复活）
    ?assertMatch(
        {error, {batch_member_rejected, [{?H_A3, member_removed_not_revivable}]}},
        group_member_admission_ds:admit_batch_tx(C, ?WS_A1, undefined, [?H_A3], opts())
    ),
    %% 跨企业（ORG_B active 成员 H_B1）
    ?assertMatch(
        {error, {batch_member_rejected, [{?H_B1, member_cross_organization}]}},
        group_member_admission_ds:admit_batch_tx(C, ?WS_A1, undefined, [?H_B1], opts())
    ),
    %% 非 Human（account_type=1 Agent，本 org active）
    ?assertMatch(
        {error, {batch_member_rejected, [{?AGENT_A, member_not_human}]}},
        group_member_admission_ds:admit_batch_tx(C, ?WS_A1, undefined, [?AGENT_A], opts())
    ),
    %% 非本 org active 成员（H_A5 有 user 行、无任何 org 行）
    ?assertMatch(
        {error, {batch_member_rejected, [{?H_A5, member_not_active_org_member}]}},
        group_member_admission_ds:admit_batch_tx(C, ?WS_A1, undefined, [?H_A5], opts())
    ),
    %% org removed（已离职不复活）：H_A4 临时 removed 行验证（ROLLBACK 清理）
    exec_params(C, org_member_sql(), [?ORG_A, ?H_A4, <<"removed">>]),
    ?assertMatch(
        {error, {batch_member_rejected, [{?H_A4, member_removed_not_revivable}]}},
        group_member_admission_ds:admit_batch_tx(C, ?WS_A1, undefined, [?H_A4], opts())
    ),
    ok.

org_member_sql() ->
    <<
        "UPDATE organization_member SET status = $3, updated_at = CURRENT_TIMESTAMP "
        "WHERE organization_id = $1 AND user_id = $2"
    >>.

%% ④ G_FULL member_max=1（owner 已占）→ 新增 1 即满 → group_capacity_reached。
t05_capacity_reached(State) ->
    C = conn(State),
    ?assertMatch(
        {error, {group_capacity_reached, [?H_A1]}},
        group_member_admission_ds:admit_batch_tx(C, ?WS_A1, ?G_FULL, [?H_A1], opts())
    ),
    %% evaluate 同判（同错误通道）
    ?assertMatch(
        {error, {group_capacity_reached, [?H_A1]}},
        group_member_admission_ds:evaluate_batch_tx(C, ?WS_A1, ?G_FULL, [?H_A1], opts())
    ),
    ok.

%% ⑤⑥ evaluate 只读 + 与 admit 失败清单一致（v1_1 read_only_evaluation）。
t06_evaluate_read_only_and_matches_admit(State) ->
    C = conn(State),
    {ok, _, [{Before}]} = ws_count(C),
    %% evaluate：H_A4 eligible+will_join；H_A2 guest 拒；行数不变（零写入）
    {ok, Eval} =
        group_member_admission_ds:evaluate_batch_tx(
            C, ?WS_A1, undefined, [?H_A4, ?H_A2], opts()
        ),
    ?assertEqual([?H_A4], maps:get(eligible, Eval)),
    ?assertEqual([?H_A4], maps:get(will_join_workspace, Eval)),
    ?assertEqual([], maps:get(already_group_member, Eval)),
    ?assertEqual([{?H_A2, member_guest_denied}], maps:get(rejected, Eval)),
    {ok, _, [{Before}]} = ws_count(C),
    %% admit 同夹具失败清单与 evaluate rejected 一致
    ?assertMatch(
        {error, {batch_member_rejected, [{?H_A2, member_guest_denied}]}},
        group_member_admission_ds:admit_batch_tx(C, ?WS_A1, undefined, [?H_A4, ?H_A2], opts())
    ),
    ok.

%% ⑥ 并发：双连接同批 admit 同一 uid（无 ws 行、Gid 群容量充足）——
%% organization SHARE（可重入）+ workspace 行 FOR UPDATE 串行化整个准入 →
%% 恰好一方真实补行，COMMIT 后合计恰好一行。
%% 真并发：两个 worker 进程各持一条连接、各跑自己的 BEGIN…COMMIT；父进程
%% 发令后起跑，阻塞方待先方提交后继续（同进程顺序调用两连接会自锁超时）。
t07_concurrent_admit_serialize(State) ->
    {ok, ConnA, ConnB} = two_conns(State),
    try
        Admit = fun(C) ->
            group_member_admission_ds:admit_batch_tx(C, ?WS_A1, undefined, [?H_A4], opts())
        end,
        {RA, RB} = parallel2(
            fun() -> tx_commit(ConnA, Admit) end,
            fun() -> tx_commit(ConnB, Admit) end,
            both
        ),
        ?assertMatch({ok, {ok, [?H_A4], _}}, RA),
        ?assertMatch({ok, {ok, [?H_A4], _}}, RB),
        {ok, {ok, [?H_A4], BackA}} = RA,
        {ok, {ok, [?H_A4], BackB}} = RB,
        %% 串行化后恰好一方真实补行
        ?assertEqual(1, length(BackA) + length(BackB)),
        {ok, _, [{1}]} =
            epgsql:equery(
                ConnA,
                "SELECT count(*)::int FROM workspace_member WHERE workspace_id=$1 AND user_id=$2",
                [?WS_A1, ?H_A4]
            ),
        ok
    after
        epgsql:close(ConnA),
        epgsql:close(ConnB)
    end.

%% ⑥(v1_2 channel_binding_lock)：频道讨论群（G_A1 绑 CH_G1）双连接并发——
%% 一条走 admit_batch_tx（org → ws → wm → 绑定 → 群行），一条走既有
%% lock_inviter_tx 路径（绑定 → 群行 → 邀请者成员行）；两者都完成、无 40P01。
t08_concurrent_channel_binding_no_deadlock(State) ->
    {ok, ConnA, ConnB} = two_conns(State),
    try
        {RA, RB} = parallel2(
            fun() ->
                tx_rollback(ConnA, fun(C) ->
                    group_member_admission_ds:admit_batch_tx(C, ?WS_A1, ?G_A1, [?H_A4], opts())
                end)
            end,
            fun() ->
                tx_rollback(ConnB, fun(C) ->
                    group_member_repo:lock_inviter_tx(C, ?G_A1, ?H_A1)
                end)
            end,
            both
        ),
        %% 无 40P01：两侧都成功返回（lock_inviter_tx 对非成员返回 {ok, []}）
        ?assertMatch({ok, {ok, _, _}}, RA),
        ?assertMatch({ok, {ok, _}}, RB),
        ok
    after
        epgsql:close(ConnA),
        epgsql:close(ConnB)
    end.

%% ⑦ 注入写入失败零残留：admit 内 Journal prepare 成功、INSERT 前注入异常
%%（meck elib_pg:execute 对 ws INSERT 致错）→ 上层 with_tx 回滚后 ws 行不存在。
%% 目标 H_A7（干净 org active 成员）：t07 已 COMMIT H_A4 的 ws 行，不再可复用。
t09_write_failure_no_residue(State) ->
    C = conn(State),
    ok = exec(C, <<"BEGIN">>),
    ok = meck:new(elib_pg, [passthrough, no_link]),
    try
        ok =
            meck:expect(elib_pg, execute, fun(Conn2, Sql, Params) ->
                case is_ws_member_insert(Sql) of
                    true ->
                        {error, #error{
                            severity = error, code = <<"XX000">>, message = <<"injected">>
                        }};
                    false ->
                        meck:passthrough([Conn2, Sql, Params])
                end
            end),
        Crash =
            try
                group_member_admission_ds:admit_batch_tx(C, ?WS_A1, undefined, [?H_A7], opts()),
                no_crash
            catch
                error:{admission_backfill_failed, _} -> injected_crash;
                Class2:Reason2 -> {unexpected, Class2, Reason2}
            end,
        ?assertEqual(injected_crash, Crash)
    after
        meck:unload(elib_pg)
    end,
    exec_quiet(C, <<"ROLLBACK">>),
    %% 回滚后零残留：无 ws 行（admit 本身不写群行）
    {ok, _, [{0}]} =
        epgsql:equery(
            C,
            "SELECT count(*)::int FROM workspace_member WHERE workspace_id=$1 AND user_id=$2",
            [?WS_A1, ?H_A7]
        ),
    ok.

%%%===================================================================
%%% ⑩(v1_3/v1_4) restore_removed + restore_authorize
%%%===================================================================

internal_opts() -> #{scope => internal}.

%% v1_3：带选项时 removed(member) 行恢复 active 且恰一行；guest(active) 与
%% removed(guest) 仍拒（不恢复、不改角色）；不带选项 removed(member) 仍拒。
t10_restore_removed_semantics(State) ->
    C = conn(State),
    RestoreOpts = #{
        scope => internal,
        restore_removed => true,
        restore_authorize => fun(_Conn, _Uid) -> ok end
    },
    %% removed(member) H_A3：恢复成功（upsert_active_tx 显式恢复通道）
    {ok, [?H_A3], [?H_A3]} =
        group_member_admission_ds:admit_batch_tx(C, ?WS_A1, undefined, [?H_A3], RestoreOpts),
    {ok, _, [{<<"member">>, <<"active">>}]} =
        epgsql:equery(
            C,
            "SELECT role, status FROM workspace_member WHERE workspace_id=$1 AND user_id=$2",
            [?WS_A1, ?H_A3]
        ),
    {ok, _, [{1}]} =
        epgsql:equery(
            C,
            "SELECT count(*)::int FROM workspace_member WHERE workspace_id=$1 AND user_id=$2",
            [?WS_A1, ?H_A3]
        ),
    %% 不带选项：removed(member) 仍拒——用独立事务内新建的 removed 行验证
    %% （H_A7：org active、无 ws 行；本用例事务回滚后不影响后续并发用例）。
    exec_params(C, ws_member_sql(), [?WS_A1, ?H_A7, <<"member">>, <<"removed">>]),
    ?assertMatch(
        {error, {batch_member_rejected, [{?H_A7, member_removed_not_revivable}]}},
        group_member_admission_ds:admit_batch_tx(C, ?WS_A1, undefined, [?H_A7], internal_opts())
    ),
    %% active guest（H_A2）带选项仍拒（不升级 guest）
    ?assertMatch(
        {error, {batch_member_rejected, [{?H_A2, member_guest_denied}]}},
        group_member_admission_ds:admit_batch_tx(C, ?WS_A1, undefined, [?H_A2], RestoreOpts)
    ),
    %% removed(guest)（H_A6）带选项仍拒（不恢复、不改角色）
    ?assertMatch(
        {error, {batch_member_rejected, [{?H_A6, member_removed_not_revivable}]}},
        group_member_admission_ds:admit_batch_tx(C, ?WS_A1, undefined, [?H_A6], RestoreOpts)
    ),
    %% 违规组合 fail-closed：app_jwt / Gid 给定 + restore_removed
    ?assertMatch(
        {error, {invalid_request, restore_removed_not_allowed}},
        group_member_admission_ds:admit_batch_tx(
            C, ?WS_A1, undefined, [?H_A3], #{scope => app_jwt, restore_removed => true}
        )
    ),
    ?assertMatch(
        {error, {invalid_request, restore_removed_not_allowed}},
        group_member_admission_ds:admit_batch_tx(
            C, ?WS_A1, ?G_A1, [?H_A3], #{scope => internal, restore_removed => true}
        )
    ),
    ok.

%% v1_4 restore_authorize：通过 / 拒绝 / 缺回调三例；NOWAIT 55P03 证明回调
%% 在三把锁（org SHARE / ws / wm）全拿到后才被调用。
t11_restore_authorize_hook(State) ->
    CSeed = conn(State),
    put(elib_pg_commit_actions, {CSeed, #{}}),
    {ok, ConnB} = inttest_marker_db:safe_connect(#{
        host => os:getenv("T05A_ADMIT_PG_HOST", "127.0.0.1"),
        port => list_to_integer(os:getenv("T05A_ADMIT_PG_PORT", "5432")),
        username => os:getenv("T05A_ADMIT_PG_USER"),
        password => os:getenv("T05A_ADMIT_PG_PASSWORD"),
        database => maps:get(db, State),
        codecs => [{epgsql_codec_rfc3339_bin, []}]
    }),
    try
        C = conn(State),
        ok = exec(C, <<"BEGIN">>),
        %% 缺回调：restore_removed=true 无 authorize → 稳定拒
        ?assertMatch(
            {error, {batch_member_rejected, [{?H_A3, member_restore_requires_authorization}]}},
            group_member_admission_ds:admit_batch_tx(
                C, ?WS_A1, undefined, [?H_A3], #{scope => internal, restore_removed => true}
            )
        ),
        %% 回调拒绝：uid 以回调 Reason 入拒绝清单
        DenyAuth = fun(_Conn, _Uid) -> {error, not_authorized_by_source} end,
        ?assertMatch(
            {error, {batch_member_rejected, [{?H_A3, not_authorized_by_source}]}},
            group_member_admission_ds:admit_batch_tx(
                C,
                ?WS_A1,
                undefined,
                [?H_A3],
                #{scope => internal, restore_removed => true, restore_authorize => DenyAuth}
            )
        ),
        %% NOWAIT 证明：回调触发时 admit 事务已持有 ws 行 FOR UPDATE——
        %% 回调内用第二连接对同一行 FOR UPDATE NOWAIT 应得 55P03。
        PassAuth = fun(_Conn, _Uid) ->
            %% epgsql 对 PG 错误返回 {error, #error{}}（NOWAIT 55P03 不抛异常）
            Probe =
                case
                    epgsql:equery(
                        ConnB,
                        "SELECT status FROM workspace WHERE id=$1 FOR UPDATE NOWAIT",
                        [?WS_A1]
                    )
                of
                    {ok, _, _} -> got_lock_unexpectedly;
                    {error, #error{code = <<"55P03">>}} -> lock_held;
                    {error, _Other} -> other
                end,
            ?assertEqual(lock_held, Probe),
            ok
        end,
        {ok, _, _} =
            group_member_admission_ds:admit_batch_tx(
                C,
                ?WS_A1,
                undefined,
                [?H_A3],
                #{
                    scope => internal,
                    restore_removed => true,
                    restore_authorize => PassAuth
                }
            ),
        %% 恢复终态：active member 恰一行
        {ok, _, [{<<"member">>, <<"active">>}]} =
            epgsql:equery(
                C,
                "SELECT role, status FROM workspace_member WHERE workspace_id=$1 AND user_id=$2",
                [?WS_A1, ?H_A3]
            ),
        exec_quiet(C, <<"ROLLBACK">>)
    after
        exec_quiet(ConnB, <<"ROLLBACK">>)
    end.

%% v1_4 workspace_organization_changed：无锁读与锁下重读之间 org_id 被并发
%% 迁移 → 冻结错误（防御分支）。
t12_workspace_organization_changed(State) ->
    {ok, ConnA, ConnB} = two_conns(State),
    put(elib_pg_commit_actions, {ConnB, #{}}),
    try
        %% B 先改 ws 归属（未提交，持有 ws 行锁）
        {ok, _, _} = epgsql:equery(ConnB, "BEGIN", []),
        {ok, _} =
            epgsql:equery(
                ConnB,
                "UPDATE workspace SET organization_id=$1 WHERE id=$2",
                [?ORG_B, ?WS_A1]
            ),
        Parent = self(),
        A = spawn(fun() ->
            Res =
                try
                    {ok, _, _} = epgsql:equery(ConnA, "BEGIN", []),
                    group_member_admission_ds:admit_batch_tx(
                        ConnA, ?WS_A1, undefined, [?H_A4], opts()
                    )
                catch
                    Class:Reason -> {crash, Class, Reason}
                end,
            Parent ! {t12, Res}
        end),
        %% 等 A 过无锁读 + org SHARE，阻塞在 ws FOR UPDATE
        timer:sleep(500),
        {ok, _, _} = epgsql:equery(ConnB, "COMMIT", []),
        Res =
            receive
                {t12, R} -> R
            after 10000 -> timeout_waiting_admit
            end,
        ?assertMatch({error, {workspace_organization_changed, ?WS_A1}}, Res),
        %% A 侧收尾
        exec_quiet(ConnA, <<"ROLLBACK">>),
        _ = A,
        %% 复原 ws 归属（B 提交已生效，必须还原供后续用例/会话）
        {ok, _, _} = epgsql:equery(ConnB, "BEGIN", []),
        {ok, _} =
            epgsql:equery(
                ConnB,
                "UPDATE workspace SET organization_id=$1 WHERE id=$2",
                [?ORG_A, ?WS_A1]
            ),
        {ok, _, _} = epgsql:equery(ConnB, "COMMIT", []),
        ok
    after
        exec_quiet(ConnA, <<"ROLLBACK">>),
        exec_quiet(ConnB, <<"ROLLBACK">>)
    end.

%% ⑧(v1_4 锁序)：admit vs 目录离场（组织行锁 → remove_organization_memberships_tx）
%% 同一成员真并发——两个方向（admit 先手 / 目录离场先手）各用一名干净 org
%% active 成员（H_A7/H_A8，无 ws 行）起跑；无 40P01，终态自洽：
%% remove 命中（返回非空行）⇒ removed 行；未命中（[]）⇒ admit 的 active 行。
t13_concurrent_vs_directory_remove_no_deadlock(State) ->
    {ok, ConnA, ConnB} = two_conns(State),
    try
        lists:foreach(
            fun({Uid, First}) ->
                Admit = fun(C) ->
                    group_member_admission_ds:admit_batch_tx(
                        C, ?WS_A1, undefined, [Uid], opts()
                    )
                end,
                Remove = fun(C) ->
                    {ok, _, _} = epgsql:equery(
                        C, "SELECT id FROM organization WHERE id=$1 FOR UPDATE", [?ORG_A]
                    ),
                    workspace_ds:remove_organization_memberships_tx(C, ?ORG_A, Uid)
                end,
                {RA, RB} = parallel2(
                    fun() -> tx_commit(ConnA, Admit) end,
                    fun() -> tx_commit(ConnB, Remove) end,
                    First
                ),
                {ok, {ok, [Uid], _}} = RA,
                {ok, RemovedRows} = RB,
                ?assert(is_list(RemovedRows)),
                {ok, _, [{Status}]} =
                    epgsql:equery(
                        ConnA,
                        "SELECT status FROM workspace_member WHERE workspace_id=$1 AND user_id=$2",
                        [?WS_A1, Uid]
                    ),
                case RemovedRows of
                    [] -> ?assertEqual(<<"active">>, Status);
                    [_ | _] -> ?assertEqual(<<"removed">>, Status)
                end
            end,
            [{?H_A7, a}, {?H_A8, b}]
        ),
        ok
    after
        epgsql:close(ConnA),
        epgsql:close(ConnB)
    end.

%% ⑧(v1_4 锁序)：admit vs 加入路径（org SHARE → workspace FOR UPDATE → 成员
%% upsert）同一成员真并发——两个方向（H_A9/H_A10）：双方都成功、无 40P01，
%% 恰一方真正插入，终态恰一行 active。
t14_concurrent_vs_join_path_no_deadlock(State) ->
    {ok, ConnA, ConnB} = two_conns(State),
    try
        lists:foreach(
            fun({Uid, First}) ->
                Admit = fun(C) ->
                    group_member_admission_ds:admit_batch_tx(
                        C, ?WS_A1, undefined, [Uid], opts()
                    )
                end,
                Join = fun(C) ->
                    {ok, _, _} = epgsql:equery(
                        C, "SELECT id FROM organization WHERE id=$1 FOR SHARE", [?ORG_A]
                    ),
                    {ok, _, _} = epgsql:equery(
                        C, "SELECT id FROM workspace WHERE id=$1 FOR UPDATE", [?WS_A1]
                    ),
                    workspace_member_repo:upsert_active_tx(C, ?WS_A1, Uid, <<"member">>, null)
                end,
                {RA, RB} = parallel2(
                    fun() -> tx_commit(ConnA, Admit) end,
                    fun() -> tx_commit(ConnB, Join) end,
                    First
                ),
                {ok, {ok, [Uid], AdmitBack}} = RA,
                {ok, {ok, JoinStatus, _JoinMeta}} = RB,
                JoinInserted =
                    case JoinStatus of
                        changed -> 1;
                        _ -> 0
                    end,
                ?assertEqual(1, length(AdmitBack) + JoinInserted),
                {ok, _, [{ActiveCount}]} =
                    epgsql:equery(
                        ConnA,
                        "SELECT count(*)::int FROM workspace_member"
                        " WHERE workspace_id=$1 AND user_id=$2 AND status='active'",
                        [?WS_A1, Uid]
                    ),
                ?assertEqual(1, ActiveCount)
            end,
            [{?H_A9, a}, {?H_A10, b}]
        ),
        ok
    after
        epgsql:close(ConnA),
        epgsql:close(ConnB)
    end.

%%%===================================================================
%%% Helpers
%%%===================================================================

%% 双 worker 真并发：两进程各等 go 令后执行 Fun；First = a | b 时先发一侧、
%% 120ms 后再发另一侧（构造先手顺序）；both 同时发。30s 未回传视为阻塞。
parallel2(FunA, FunB, First) ->
    Parent = self(),
    Ref = make_ref(),
    Worker = fun(Tag, Fun) ->
        receive
            {go, Ref} ->
                R =
                    try
                        {ok, Fun()}
                    catch
                        Class:Reason:Stack -> {crash, Class, Reason, Stack}
                    end,
                Parent ! {done, Ref, Tag, R}
        end
    end,
    PA = spawn(fun() -> Worker(a, FunA) end),
    PB = spawn(fun() -> Worker(b, FunB) end),
    try
        case First of
            a ->
                PA ! {go, Ref},
                timer:sleep(120),
                PB ! {go, Ref};
            b ->
                PB ! {go, Ref},
                timer:sleep(120),
                PA ! {go, Ref};
            both ->
                PA ! {go, Ref},
                PB ! {go, Ref}
        end,
        RA =
            receive
                {done, Ref, a, X} -> X
            after 30000 -> {timeout, a}
            end,
        RB =
            receive
                {done, Ref, b, Y} -> Y
            after 30000 -> {timeout, b}
            end,
        {RA, RB}
    after
        exit(PA, kill),
        exit(PB, kill)
    end.

%% worker 事务（提交）：独立进程内 BEGIN → Fun(Conn) → COMMIT；异常 → ROLLBACK 并重抛。
tx_commit(Conn, Fun) ->
    put(elib_pg_commit_actions, {Conn, #{}}),
    try
        {ok, _, _} = epgsql:equery(Conn, "BEGIN", []),
        try
            Result = Fun(Conn),
            {ok, _, _} = epgsql:equery(Conn, "COMMIT", []),
            Result
        catch
            Class:Reason:Stack ->
                _ = epgsql:equery(Conn, "ROLLBACK", []),
                erlang:raise(Class, Reason, Stack)
        end
    after
        erase(elib_pg_commit_actions)
    end.

%% worker 事务（回滚）：用于只需证明并发无死锁、不改夹具状态的用例。
tx_rollback(Conn, Fun) ->
    put(elib_pg_commit_actions, {Conn, #{}}),
    try
        {ok, _, _} = epgsql:equery(Conn, "BEGIN", []),
        try
            Result = Fun(Conn),
            _ = epgsql:equery(Conn, "ROLLBACK", []),
            Result
        catch
            Class:Reason:Stack ->
                _ = epgsql:equery(Conn, "ROLLBACK", []),
                erlang:raise(Class, Reason, Stack)
        end
    after
        erase(elib_pg_commit_actions)
    end.

%% f 步注入目标识别：workspace_member 的 INSERT SQL（admission backfill 专用）。
is_ws_member_insert(Sql) when is_binary(Sql) ->
    case binary:match(Sql, <<"INSERT INTO workspace_member">>) of
        nomatch -> false;
        _ -> true
    end;
is_ws_member_insert(_) ->
    false.

%% 双真实 PG 连接（并发用例）：marker 库连接参数按 inttest_marker_db 的
%% <PREFIX>_PG_* env 约定重建（与 provision 同源），db 名取 State；
%% 连接走 safe_connect（worker 进程包裹，eunit 进程直连 sock 启动不可靠）。
two_conns(State) ->
    Opts = #{
        host => os:getenv("T05A_ADMIT_PG_HOST", "127.0.0.1"),
        port => list_to_integer(os:getenv("T05A_ADMIT_PG_PORT", "5432")),
        username => os:getenv("T05A_ADMIT_PG_USER"),
        password => os:getenv("T05A_ADMIT_PG_PASSWORD"),
        database => maps:get(db, State),
        codecs => [{epgsql_codec_rfc3339_bin, []}]
    },
    {ok, ConnA} = inttest_marker_db:safe_connect(Opts),
    {ok, ConnB} = inttest_marker_db:safe_connect(Opts),
    {ok, ConnA, ConnB}.

conn(State) -> maps:get(conn, State).

exec(C, IoData) ->
    Sql = iolist_to_binary(IoData),
    case epgsql:equery(C, Sql, []) of
        {ok, _, _} -> ok;
        {ok, _} -> ok;
        {error, Reason} -> erlang:error({sql_error, Reason, Sql})
    end.

exec_params(C, Sql, Params) ->
    case epgsql:equery(C, Sql, Params) of
        {ok, _, _} -> ok;
        {ok, _} -> ok;
        {error, Reason} -> erlang:error({sql_error, Reason, Params, Sql})
    end.

exec_quiet(C, Sql) ->
    try
        exec(C, Sql)
    catch
        _:_ -> ok
    end.
