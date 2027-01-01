-module(group_member_admission_ds).

-moduledoc "企业群准入共享原语（T05）：同事务准入 + 工作区成员自动补齐。".
%%%
% group_member_admission_ds 是「原子建群加人 / 工作区成员自动补齐」的共享
% 准入原语（T05；合同 T05-contract.v1_4 接口冻结稿，A 线 T07/T11/T12 复用）。
%
% 接口（冻结）：
%   admit_batch_tx(Conn, WsId, GidOrUndefined, Uids, #{scope => internal | app_jwt})
%     -> {ok, AdmittedUids, BackfilledUids} | {error, {CodeAtom, Detail}}
%   evaluate_batch_tx(Conn, WsId, GidOrUndefined, Uids, Opts)
%     -> {ok, Eval} | {error, {CodeAtom, Detail}}
%   Eval = #{eligible => [Uid], will_join_workspace => [Uid],
%            already_group_member => [Uid], rejected => [{Uid, Reason}]}
%
% 全局锁序（T05-contract.v1_4，全链唯一，与存量路径一致防死锁）：
%   1. organization 行 FOR SHARE   （最先——目录离场/加入编排器同序，
%                                   organization_join_orchestrator /
%                                   organization_member_logic:directory_remove_tx）
%   2. workspace 行 FOR UPDATE     （workspace_guard:ensure_writable_tx，
%                                   archived → 拒）
%   3. workspace_member 批行 FOR UPDATE
%   4. 频道讨论群绑定              （micro_community_access_repo:lock_group_tx，
%                                   仅 Gid 给定时；既有邀请路径
%                                   group_member_repo:lock_inviter_tx/3 的顺序是
%                                   绑定 → 群行 → 邀请者成员行，本原语先取绑定
%                                   锁保证调用方 admit 后复用邀请路径不逆序）
%   5. group 行 FOR UPDATE         （容量预检权威位，仅 Gid 给定时）
%
% 调用方约束（硬性）：调用方**可以**事先持有 organization 行锁（任意强度，
% 同事务重入），但不得事先持有 workspace / workspace_member / 频道绑定 /
% 群行锁——admit_batch_tx / evaluate_batch_tx 必须是调用事务里第一个触达
% 这四级锁的步骤（否则与步骤 3/4/5 逆序，死锁风险）。Gid 为 undefined
%（建群前）时不涉及 4/5。
%
% 步骤（先校验全批、后统一写入；任何拒绝/异常由调用方 with_tx 整体回滚，
% 零残留）：
%   0. 无锁读 workspace 行取 organization_id（无行 → workspace_not_found）；
%      organization FOR SHARE（无行 → workspace_not_found，fail-closed）；
%   a. workspace_guard:ensure_writable_tx（archived → workspace_archived 拒）；
%      随后在锁下重读 organization_id 并与先读比较——不一致 → 冻结错误
%      workspace_organization_changed（防御分支，归属在锁窗口内被并发迁移）；
%   b. 逐 uid：organization_member active 且属本 org（跨企 / removed / 无行拒）；
%   c. 逐 uid：user.account_type=0 且 status=1（Agent/Bot/system/禁用拒）；
%   d. 批读 workspace_member FOR UPDATE：无行 → 待补；removed → 拒（不复活）；
%      guest → 拒（不升级 guest，AC-G1-2）；
%   e. 容量预检（Gid 给定）：群行 FOR UPDATE，active 群成员数 + 新增
%      （eligible − already_group_member）≤ member_max；写入路径后续仍由
%      ensure_capacity_tx/activate_member_tx 权威复检兜底并发；
%   f. 补缺（仅 admit）：Journal 修订守卫 prepare 先行，INSERT
%      workspace_member(role='member', status='active')
%      ON CONFLICT (workspace_id, user_id) DO NOTHING——只对真实新增行计
%      backfill。
%
% 显式恢复（T05 v1_3 D-C-11 + v1_4 restore_authorize 重验钩子）：
%   Opts.restore_removed => true（**仅当 scope=internal 且 Gid=undefined**，
%   即工作区成员显式治理；建群/加人的自动补齐路径**永不**设置它）：
%   removed 且 role=member → 视为「待恢复」，计入 eligible 与
%   will_join_workspace；写路径走 msg_journal_workspace_member_revision:
%   upsert_active_tx/5（对已存在 removed 行 ON CONFLICT DO UPDATE
%   status='active'，仓内既有显式恢复通道；触发器对恢复 active 不受限）。
%   removed 且 role=owner|guest → 仍拒（member_removed_not_revivable，不恢复
%   不改角色）。不带该选项：removed 一律拒（与 T03「有行即跳过」一致）。
%   Opts.restore_authorize => fun(Conn, Uid) -> ok | {error, Reason}：
%   对「允许恢复」的每个 uid，在步骤 1–3 的锁全部拿到之后、任何写入之前
%   调用；返回 {error, Reason} → 该 uid 以 Reason 进入拒绝清单；要求恢复却
%   缺回调 → 以 member_restore_requires_authorization 拒绝。回调在组织行
%   FOR SHARE 下重读来源映射（目录映射写入方同样先锁组织行，无竞态）。
%   违规组合（restore_removed 与 scope=app_jwt 或 Gid 给定并存）→
%   {error, {invalid_request, restore_removed_not_allowed}}（fail-closed）。
%   Q2 保守口径：准入函数不做权限判定——显式治理的调用方必须已通过自己的
%   权限校验，restore_authorize 是事务内重验钩子而非权限判定本体。
%
% 错误（Detail 冻结原子，T05-contract v1_4 error_result）：
%   {error, {workspace_archived, WsId}}                       —— a（980 语义）
%   {error, {workspace_not_found, WsId}}                      —— ws/org 行不存在
%   {error, {workspace_organization_changed, WsId}}           —— 锁下重读不一致
%   {error, {group_capacity_reached, Uids}}                   —— e（全批拒绝）
%   {error, {invalid_request, restore_removed_not_allowed}}   —— v1_3 组合门
%   {error, {batch_member_rejected, [{Uid, Reason}]}}         —— b/c/d 完整失败清单
%   Reason ∈ member_not_active_org_member | member_cross_organization |
%            member_guest_denied | member_removed_not_revivable |
%            member_not_human | member_restore_requires_authorization | <回调 Reason>
%
% already_group_member 的写路径语义：按 already_member 成功处理（不重复加、
% 不占容量新增）；Q2 保守口径：本原语只做成员资格校验与工作区补齐，不改变
% 任何权限判定——调用方须已通过既有建群/加人权限校验。
%%%

-export([admit_batch_tx/5, evaluate_batch_tx/5]).

-include_lib("epgsql/include/epgsql.hrl").
-include("error_code.hrl").

%% ===================================================================
%% API functions
%% ===================================================================

%% @doc 评估（只读）：执行步骤 0–e 全部读取/校验/取锁，不做 f 的任何写入
%%（workspace_member 行数前后不变）。rejected 可非空（部分成功投影，
%% A 线 T11 选人消费）；0/a/e 级全局失败仍走 {error, _} 通道。
-spec evaluate_batch_tx(any(), pos_integer(), pos_integer() | undefined, [pos_integer()], map()) ->
    {ok, map()} | {error, {atom(), term()}}.
evaluate_batch_tx(Conn, WsId, Gid, Uids, Opts) ->
    case check_opts(Opts, Gid) of
        ok ->
            Restore = restore_removed(Opts),
            Auth = restore_authorize(Opts),
            case evaluate(Conn, WsId, Gid, dedupe(Uids), Restore, Auth) of
                {ok, {WsOrgId, Eligible, WillJoin, Already, Rejected, Revive}} ->
                    {ok, #{
                        eligible => Eligible,
                        %% 「待补/待恢复工作区成员」= 新补行 + restore_removed 恢复
                        will_join_workspace => WillJoin ++ Revive,
                        already_group_member => Already,
                        rejected => Rejected,
                        organization_id => WsOrgId
                    }};
                {error, _} = Err ->
                    Err
            end;
        {error, _} = Err ->
            Err
    end.

%% @doc 准入（写）：evaluate + 补缺写入（f）。读写共用 evaluate 判定（防漂移）。
%% 全批全有或全无：rejected 非空 → {error, {batch_member_rejected, 清单}}；
%% 容量不足 → {error, {group_capacity_reached, Uids}}；通过 → 补齐 ws 行并
%% 返回 {ok, AdmittedUids, BackfilledUids}（already_group_member 计入
%% AdmittedUids，幂等成功）。
-spec admit_batch_tx(any(), pos_integer(), pos_integer() | undefined, [pos_integer()], map()) ->
    {ok, [pos_integer()], [pos_integer()]} | {error, {atom(), term()}}.
admit_batch_tx(Conn, WsId, Gid, Uids, Opts) ->
    case check_opts(Opts, Gid) of
        ok ->
            Restore = restore_removed(Opts),
            Auth = restore_authorize(Opts),
            case evaluate(Conn, WsId, Gid, dedupe(Uids), Restore, Auth) of
                {ok, {_WsOrgId, Eligible, WillJoin, _Already, [], Revive}} ->
                    Backfilled = write_membership(Conn, WsId, WillJoin, Revive),
                    {ok, Eligible, Backfilled};
                {ok, {_, _, _, _, Rejected, _}} ->
                    {error, {batch_member_rejected, Rejected}};
                {error, {group_capacity_reached, _}} = Err ->
                    Err;
                {error, _} = Err ->
                    Err
            end;
        {error, _} = Err ->
            Err
    end.

%% ===================================================================
%% 评估核心（0–e；admit/evaluate 共用）
%% ===================================================================

%% v1_4 锁序 0→1→2：无锁读 org_id → organization FOR SHARE → workspace
%% FOR UPDATE（guard）→ 锁下重读 org_id 比对（防锁窗口内归属迁移）。
-spec evaluate(
    any(),
    pos_integer(),
    pos_integer() | undefined,
    [pos_integer()],
    boolean(),
    undefined | fun((any(), pos_integer()) -> ok | {error, term()})
) ->
    {ok, tuple()} | {error, {atom(), term()}}.
evaluate(Conn, WsId, Gid, Uids, Restore, Auth) ->
    case ws_org_read_tx(Conn, WsId) of
        {ok, OrgId0} ->
            case org_share_tx(Conn, WsId, OrgId0) of
                ok ->
                    case ensure_writable(Conn, WsId) of
                        ok ->
                            case ws_org_recheck_tx(Conn, WsId, OrgId0) of
                                ok ->
                                    eval_members(Conn, WsId, OrgId0, Gid, Uids, Restore, Auth);
                                {error, _} = Err ->
                                    Err
                            end;
                        {error, _} = Err ->
                            Err
                    end;
                {error, _} = Err ->
                    Err
            end;
        {error, _} = Err ->
            Err
    end.

%% 步骤 0（无锁读）：ws 行不存在 → workspace_not_found。
-spec ws_org_read_tx(any(), pos_integer()) ->
    {ok, pos_integer()} | {error, {workspace_not_found, pos_integer()}}.
ws_org_read_tx(Conn, WsId) ->
    Sql = <<"SELECT organization_id FROM workspace WHERE id = $1">>,
    case elib_pg:query(Conn, Sql, [WsId]) of
        {ok, [#{<<"organization_id">> := OrgId} | _]} when is_integer(OrgId) ->
            {ok, OrgId};
        {ok, _} ->
            {error, {workspace_not_found, WsId}};
        {error, Reason} ->
            erlang:error({admission_ws_read_failed, Reason})
    end.

%% v1_4 锁序 1：organization 行 FOR SHARE（目录链同序，可重入）；
%% org 行不存在 → workspace_not_found（fail-closed，不泄露细节）。
-spec org_share_tx(any(), pos_integer(), pos_integer()) ->
    ok | {error, {workspace_not_found, pos_integer()}}.
org_share_tx(Conn, WsId, OrgId) ->
    Sql = <<"SELECT id FROM organization WHERE id = $1 FOR SHARE">>,
    case elib_pg:query(Conn, Sql, [OrgId]) of
        {ok, [_ | _]} ->
            ok;
        {ok, []} ->
            {error, {workspace_not_found, WsId}};
        {error, Reason} ->
            erlang:error({admission_org_lock_failed, Reason})
    end.

%% v1_4 锁序 2：workspace 行 FOR UPDATE（archived → 拒；SEC-03 fail-closed
%% 503 归一 atom 码，不静默放行）。
-spec ensure_writable(any(), pos_integer()) -> ok | {error, {atom(), pos_integer()}}.
ensure_writable(Conn, WsId) ->
    case workspace_guard:ensure_writable_tx(Conn, {workspace, WsId}) of
        ok ->
            ok;
        {error, {?ERR_WORKSPACE_ARCHIVED, _Msg}} ->
            {error, {workspace_archived, WsId}};
        {error, {503, _Msg}} ->
            {error, {workspace_guard_failed, WsId}}
    end.

%% 锁下重读 organization_id 与先读比对（防御分支：锁窗口内归属被并发迁移）。
-spec ws_org_recheck_tx(any(), pos_integer(), pos_integer()) ->
    ok | {error, {workspace_organization_changed, pos_integer()}}.
ws_org_recheck_tx(Conn, WsId, OrgId0) ->
    Sql = <<"SELECT organization_id FROM workspace WHERE id = $1">>,
    case elib_pg:query(Conn, Sql, [WsId]) of
        {ok, [#{<<"organization_id">> := OrgId1} | _]} when OrgId1 =:= OrgId0 ->
            ok;
        {ok, _} ->
            {error, {workspace_organization_changed, WsId}};
        {error, Reason} ->
            erlang:error({admission_ws_read_failed, Reason})
    end.

%% 步骤 3（workspace_member 批行）之后：b/c/d 三步校验 + restore 授权重验；
%% Gid 给定时再走锁序 4（频道讨论群绑定）与锁序 5（群行容量）。
-spec eval_members(
    any(),
    pos_integer(),
    pos_integer(),
    pos_integer() | undefined,
    [pos_integer()],
    boolean(),
    undefined | fun((any(), pos_integer()) -> ok | {error, term()})
) ->
    {ok, tuple()} | {error, {atom(), term()}}.
eval_members(Conn, WsId, OrgId, Gid, Uids, Restore, Auth) ->
    {OkUids, Rejected0} = validate_org_and_human(Conn, OrgId, Uids, [], []),
    {WsActive, WillJoin, ReviveCand, Rejected1} =
        validate_workspace_rows(Conn, WsId, OkUids, Restore, [], [], [], Rejected0),
    %% v1_4：restore_authorize 在 org+ws+wm 三锁全拿到后、任何写入前调用
    {Revive, Rejected2} = authorize_revive(Conn, ReviveCand, Auth, Rejected1),
    %% 显式恢复（restore_removed）的 uid 同样计入 eligible：它们将被准入为
    %% active 成员（写路径经 revive_removed 走 upsert_active_tx，不重插行）。
    Eligible = WsActive ++ WillJoin ++ Revive,
    case Gid of
        undefined ->
            {ok, {OrgId, Eligible, WillJoin, [], Rejected2, Revive}};
        _ ->
            eval_group_scope(Conn, OrgId, Gid, dedupe(Uids), Eligible, WillJoin, Rejected2)
    end.

%% 锁序 4：频道讨论群绑定（先于群行锁）；锁序 5：群行 FOR UPDATE + 容量预检
%% + already 判定。恢复集（Revive）不参与群容量——恢复只影响 ws 行。
-spec eval_group_scope(
    any(),
    pos_integer(),
    pos_integer(),
    [pos_integer()],
    [pos_integer()],
    [pos_integer()],
    [{pos_integer(), atom()}]
) ->
    {ok, tuple()} | {error, {atom(), term()}}.
eval_group_scope(Conn, OrgId, Gid, AllUids, Eligible, WillJoin, Rejected) ->
    ok = micro_community_access_repo:lock_group_tx(Conn, Gid),
    GroupSql = <<"SELECT member_max FROM \"group\" WHERE id = $1 FOR UPDATE">>,
    case elib_pg:query(Conn, GroupSql, [Gid]) of
        {ok, [#{<<"member_max">> := Max} | _]} when is_integer(Max), Max >= 0 ->
            already_then_capacity(Conn, OrgId, Gid, Max, AllUids, Eligible, WillJoin, Rejected);
        {ok, _} ->
            {error, {group_not_found, Gid}};
        {error, Reason} ->
            erlang:error({admission_group_lock_failed, Reason})
    end.

-spec already_then_capacity(
    any(),
    pos_integer(),
    pos_integer(),
    non_neg_integer(),
    [pos_integer()],
    [pos_integer()],
    [pos_integer()],
    [{pos_integer(), atom()}]
) ->
    {ok, tuple()} | {error, {atom(), term()}}.
already_then_capacity(Conn, OrgId, Gid, Max, AllUids, Eligible, WillJoin, Rejected) ->
    {ok, Already} = group_already_active_tx(Conn, Gid, Eligible),
    Newcomers = Eligible -- Already,
    CountSql = <<"SELECT count(*)::int AS n FROM group_member WHERE group_id = $1 AND status = 1 AND public.fn_msg_journal_c2g_current_member(group_id,user_id)">>,
    {ok, [#{<<"n">> := ActiveCount}]} = elib_pg:query(Conn, CountSql, [Gid]),
    case ActiveCount + length(Newcomers) =< Max of
        true ->
            {ok, {OrgId, Eligible, WillJoin, Already, Rejected, []}};
        false ->
            {error, {group_capacity_reached, AllUids}}
    end.

%% ===================================================================
%% b/c/d 步校验
%% ===================================================================

%% b. org_member：本 org active ✓；removed → member_removed_not_revivable；
%%    无行（查他 org active 行区分跨企）→ member_cross_organization |
%%    member_not_active_org_member。c. user：account_type=0 且 status=1。
-spec validate_org_and_human(any(), pos_integer(), [pos_integer()], [pos_integer()], [
    {pos_integer(), atom()}
]) ->
    {[pos_integer()], [{pos_integer(), atom()}]}.
validate_org_and_human(_Conn, _OrgId, [], OkAcc, RejAcc) ->
    {lists:reverse(OkAcc), lists:reverse(RejAcc)};
validate_org_and_human(Conn, OrgId, [Uid | Rest], OkAcc, RejAcc) ->
    case org_member_reason(Conn, OrgId, Uid) of
        ok -> validate_org_and_human(Conn, OrgId, Rest, [Uid | OkAcc], RejAcc);
        Reason -> validate_org_and_human(Conn, OrgId, Rest, OkAcc, [{Uid, Reason} | RejAcc])
    end.

-spec org_member_reason(any(), pos_integer(), pos_integer()) -> ok | atom().
org_member_reason(Conn, OrgId, Uid) ->
    SelfSql =
        <<
            "SELECT status FROM organization_member "
            "WHERE organization_id = $1 AND user_id = $2"
        >>,
    case elib_pg:query(Conn, SelfSql, [OrgId, Uid]) of
        {ok, [#{<<"status">> := <<"active">>} | _]} ->
            human_reason(Conn, Uid);
        {ok, [#{<<"status">> := <<"removed">>} | _]} ->
            member_removed_not_revivable;
        {ok, []} ->
            cross_org_reason(Conn, OrgId, Uid);
        {ok, _} ->
            member_not_active_org_member;
        {error, Reason} ->
            erlang:error({admission_org_member_read_failed, Reason})
    end.

-spec cross_org_reason(any(), pos_integer(), pos_integer()) -> atom().
cross_org_reason(Conn, OrgId, Uid) ->
    OtherSql =
        <<
            "SELECT 1 FROM organization_member "
            "WHERE user_id = $1 AND organization_id <> $2 AND status = 'active' LIMIT 1"
        >>,
    case elib_pg:query(Conn, OtherSql, [Uid, OrgId]) of
        {ok, []} -> member_not_active_org_member;
        {ok, [_ | _]} -> member_cross_organization;
        {error, Reason} -> erlang:error({admission_org_member_read_failed, Reason})
    end.

-spec human_reason(any(), pos_integer()) -> ok | atom().
human_reason(Conn, Uid) ->
    Sql = <<"SELECT account_type, status FROM \"user\" WHERE id = $1">>,
    case elib_pg:query(Conn, Sql, [Uid]) of
        {ok, [#{<<"account_type">> := 0, <<"status">> := 1} | _]} ->
            ok;
        {ok, _} ->
            member_not_human;
        {error, Reason} ->
            erlang:error({admission_user_read_failed, Reason})
    end.

%% d. 批读 workspace_member FOR UPDATE：无行 → 待补；removed → 拒（不复活）；
%%    guest → 拒（不升级 guest）。T05 v1_3 restore_removed：removed 且
%%    role=member → 待恢复候选（owner/guest 非 active 仍拒）。
-spec validate_workspace_rows(
    any(),
    pos_integer(),
    [pos_integer()],
    boolean(),
    [pos_integer()],
    [pos_integer()],
    [pos_integer()],
    [{pos_integer(), atom()}]
) ->
    {[pos_integer()], [pos_integer()], [pos_integer()], [{pos_integer(), atom()}]}.
validate_workspace_rows(_Conn, _WsId, [], _Restore, ActiveAcc, JoinAcc, ReviveAcc, RejAcc) ->
    {
        lists:reverse(ActiveAcc),
        lists:reverse(JoinAcc),
        lists:reverse(ReviveAcc),
        lists:reverse(RejAcc)
    };
validate_workspace_rows(Conn, WsId, [Uid | Rest], Restore, ActiveAcc, JoinAcc, ReviveAcc, RejAcc) ->
    Sql =
        <<
            "SELECT role, status FROM workspace_member "
            "WHERE workspace_id = $1 AND user_id = $2 FOR UPDATE"
        >>,
    case elib_pg:query(Conn, Sql, [WsId, Uid]) of
        {ok, [#{<<"status">> := <<"active">>, <<"role">> := <<"guest">>} | _]} ->
            validate_workspace_rows(Conn, WsId, Rest, Restore, ActiveAcc, JoinAcc, ReviveAcc, [
                {Uid, member_guest_denied} | RejAcc
            ]);
        {ok, [#{<<"status">> := <<"removed">>, <<"role">> := <<"member">>} | _]} when Restore ->
            validate_workspace_rows(
                Conn, WsId, Rest, Restore, ActiveAcc, JoinAcc, [Uid | ReviveAcc], RejAcc
            );
        {ok, [#{<<"status">> := <<"removed">>} | _]} ->
            validate_workspace_rows(Conn, WsId, Rest, Restore, ActiveAcc, JoinAcc, ReviveAcc, [
                {Uid, member_removed_not_revivable} | RejAcc
            ]);
        {ok, [_Row | _]} ->
            validate_workspace_rows(
                Conn, WsId, Rest, Restore, [Uid | ActiveAcc], JoinAcc, ReviveAcc, RejAcc
            );
        {ok, []} ->
            %% 无行 → 待补（计入 eligible；写路径补 member/active 行）
            validate_workspace_rows(
                Conn, WsId, Rest, Restore, ActiveAcc, [Uid | JoinAcc], ReviveAcc, RejAcc
            );
        {error, Reason} ->
            erlang:error({admission_ws_member_read_failed, Reason})
    end.

%% v1_4 restore_authorize 重验钩子：三锁全拿到后、任何写入前逐 uid 调用。
%% 缺回调 → member_restore_requires_authorization；{error, Reason} → 以
%% Reason 入拒绝清单；ok → 进入恢复集。
-spec authorize_revive(
    any(),
    [pos_integer()],
    undefined | fun((any(), pos_integer()) -> ok | {error, term()}),
    [{pos_integer(), atom()}]
) ->
    {[pos_integer()], [{pos_integer(), atom()}]}.
authorize_revive(_Conn, [], _Auth, RejAcc) ->
    {[], lists:reverse(RejAcc)};
authorize_revive(Conn, [Uid | Rest], undefined, RejAcc) ->
    authorize_revive(Conn, Rest, undefined, [
        {Uid, member_restore_requires_authorization} | RejAcc
    ]);
authorize_revive(Conn, [Uid | Rest], Auth, RejAcc) ->
    case Auth(Conn, Uid) of
        ok ->
            {Revive, RejAcc2} = authorize_revive(Conn, Rest, Auth, RejAcc),
            {[Uid | Revive], RejAcc2};
        {error, Reason} ->
            authorize_revive(Conn, Rest, Auth, [{Uid, Reason} | RejAcc])
    end.

%% ===================================================================
%% f 步写入（仅 admit）
%% ===================================================================

-spec write_membership(any(), pos_integer(), [pos_integer()], [pos_integer()]) ->
    [pos_integer()].
write_membership(Conn, WsId, WillJoin, Revive) ->
    [Uid || Uid <- WillJoin, backfill_new(Conn, WsId, Uid)] ++
        [Uid || Uid <- Revive, revive_removed(Conn, WsId, Uid)].

%% 新补行：INSERT ... ON CONFLICT DO NOTHING（自动路径永不恢复既有行）。
-spec backfill_new(any(), pos_integer(), pos_integer()) -> boolean().
backfill_new(Conn, WsId, Uid) ->
    %% Journal 修订守卫先行（与 T03 organization_first_entry_app /
    %% upsert_active_tx 同款 prepare_change_tx）：仅当工作区存在
    %% journal_feed_owned 频道时 prepare 修订并 set_config
    %% imboy.workspace_member_revision（无 feed 频道时为 no-op）。
    %% 不能用裸 prepare_tx：它不设 revision 上下文（有 feed 频道时 INSERT 会
    %% 撞 00000346 触发器 55000），且在无 Journal 租户环境的测试/部署里
    %% tenant() 直接 throw journal_tenant_unavailable。
    ok = msg_journal_workspace_member_revision:prepare_change_tx(Conn, WsId, Uid),
    Now = elib_dt:now(),
    Sql =
        <<
            "INSERT INTO workspace_member "
            "(workspace_id, user_id, role, status, joined_at, created_at, updated_at) "
            "VALUES ($1, $2, 'member', 'active', $3, $3, $3) "
            "ON CONFLICT (workspace_id, user_id) DO NOTHING"
        >>,
    case elib_pg:execute(Conn, Sql, [WsId, Uid, Now]) of
        {ok, 1} -> true;
        {ok, _} -> false;
        {error, Reason} -> erlang:error({admission_backfill_failed, Reason})
    end.

%% 显式恢复（T05 v1_3；仅 restore_removed 显式治理通道）：
%% upsert_active_tx 对已存在 removed 行 ON CONFLICT DO UPDATE status='active'
%%（仓内既有显式恢复通道）；role 恒 member（owner/guest 已在校验层拒）。
-spec revive_removed(any(), pos_integer(), pos_integer()) -> boolean().
revive_removed(Conn, WsId, Uid) ->
    case
        msg_journal_workspace_member_revision:upsert_active_tx(
            Conn, WsId, Uid, <<"member">>, null
        )
    of
        {ok, changed, _} -> true;
        {ok, _Other, _} -> false;
        {error, Reason} -> erlang:error({admission_revive_failed, Reason})
    end.

%% ===================================================================
%% helpers
%% ===================================================================

-spec group_already_active_tx(any(), pos_integer(), [pos_integer()]) ->
    {ok, [pos_integer()]} | {error, term()}.
group_already_active_tx(_Conn, _Gid, []) ->
    {ok, []};
group_already_active_tx(Conn, Gid, Uids) ->
    Sql =
        <<
            "SELECT user_id FROM group_member "
            "WHERE group_id = $1 AND status = 1 AND public.fn_msg_journal_c2g_current_member(group_id,user_id) AND user_id IN ",
            (in_clause(Uids, 2))/binary
        >>,
    case elib_pg:query(Conn, Sql, [Gid | Uids]) of
        {ok, Rows} -> {ok, [Uid || #{<<"user_id">> := Uid} <- Rows]};
        {error, Reason} -> {error, Reason}
    end.

-spec in_clause([pos_integer()], pos_integer()) -> binary().
in_clause(Uids, StartPh) ->
    Phs = [<<"$", (integer_to_binary(StartPh + I))/binary>> || I <- lists:seq(0, length(Uids) - 1)],
    Joined = iolist_to_binary(lists:join(<<", ">>, Phs)),
    <<"(", Joined/binary, ")">>.

-spec dedupe([term()]) -> [term()].
dedupe(Uids) ->
    lists:usort(Uids).

%% scope 合法性 + restore_removed 组合门（T05 v1_3 fail-closed）：
%% restore_removed 仅允许 scope=internal 且 Gid=undefined（工作区成员显式
%% 治理，A 线 T07）；建群/加人的自动补齐路径永不恢复。
-spec check_opts(map(), pos_integer() | undefined) -> ok | {error, {atom(), term()}}.
check_opts(#{scope := Scope} = Opts, Gid) when Scope =:= internal; Scope =:= app_jwt ->
    case restore_removed(Opts) of
        true when Scope =:= internal, Gid =:= undefined ->
            ok;
        true ->
            {error, {invalid_request, restore_removed_not_allowed}};
        false ->
            ok
    end;
check_opts(#{scope := _Bad}, _Gid) ->
    {error, {invalid_scope, badarg}};
check_opts(_Other, _Gid) ->
    {error, {invalid_scope, missing}}.

-spec restore_removed(map()) -> boolean().
restore_removed(#{restore_removed := true}) ->
    true;
restore_removed(_) ->
    false.

-spec restore_authorize(map()) -> undefined | fun((any(), pos_integer()) -> ok | {error, term()}).
restore_authorize(#{restore_authorize := Auth}) when is_function(Auth, 2) ->
    Auth;
restore_authorize(_) ->
    undefined.
