-module(group_member_ds).
-dialyzer({nowarn_function, [update_statistics/2]}).
%%%
% group_member_ds 是群组成员数据服务层
% 封装群组成员的数据操作和事务管理
%%%

-include("log.hrl").
-include("common.hrl").
-include_lib("epgsql/include/epgsql.hrl").

-export([active_generation_id/2]).
-export([active_generation_id_tx/3]).
-export([list_member/2]).
-export([list_members/1]).
-export([member_uids_tx/2]).
-export([list_members_with_info/1]).
-export([add_member/2]).
-export([join_group/5, authorize_journal_rejoin_tx/4]).
%% F-1：已 cutover 普通群的 join 入口 —— Journal admission 暂存（事务内）
-export([journal_group_epoch/1, stage_member_admission_tx/5]).
-export([leave/4]).
%% E2EE-2026-012：workspace_logic.remove_member_tx 级联关闭世代（跨模块消费）
-export([close_history_generation/4]).
-export([close_group_history_generations/3]).
-export([alias/4]).
-export([update_role/4]).
-export([update_role/5]).
-export([update_active_role_tx/4]).
-export([update_mute/4]).
-export([get_member_info/3]).
-export([find_by_gid_and_uid/3]).
-export([is_member/2, is_receipt_member/2]).
-export([check_admin/2]).
-export([list_same_group/2]).
-export([count_by_uid/1]).
-export([page_by_gid/4]).
-export([page_with_user_info/3]).
-export([update_remark/3]).

%% ===================================================================
%% API functions
%% ===================================================================

%% @doc 兼容旧测试接口：获取群成员列表
-spec list_members(integer()) -> {ok, list(map())} | {error, any()}.
list_members(Gid) ->
    list_member(Gid, []).

%% @doc 兼容旧测试接口：获取群成员列表（包含用户信息）
-spec list_members_with_info(integer()) -> {ok, list(map())} | {error, any()}.
list_members_with_info(Gid) ->
    list_member(Gid, []).

%% @doc 兼容旧逻辑接口：检查是否为群成员
-spec is_member(integer(), integer()) -> boolean().
is_member(Gid, Uid) ->
    case group_member_repo:find(Gid, Uid, <<"id">>) of
        #{<<"id">> := _Id} -> true;
        _ -> false
    end.

%% Current resource receipt access is separate from historical membership.
-spec is_receipt_member(integer(), integer()) -> boolean().
is_receipt_member(Gid, Uid) ->
    group_member_repo:receipt_member_current(Gid, Uid).

%% @doc 兼容旧测试接口：添加群成员（事务内复用 join_group）
-spec add_member(integer(), integer()) -> ok | {error, any()}.
add_member(Gid, Uid) ->
    case
        elib_pg:with_tx(fun(Conn) ->
            join_group(Conn, <<"invite">>, Uid, Gid, #{role => 1})
        end)
    of
        {ok, _UidSum} ->
            ok;
        {error, Reason} ->
            {error, Reason}
    end.

%% @doc 获取群成员列表（包含用户信息）
%% @param Gid 群组ID
%% @param MemberUids 用户ID列表（可选，空列表表示获取所有成员）
%% @return {ok, Rows} | {error, Reason}
-spec list_member(integer(), list()) -> {ok, list(map())} | {error, any()}.
list_member(Gid, []) ->
    GMTb = group_member_repo:tablename(),
    UserTb = user_repo:tablename(),
    Active = msg_journal_c2g_cutover_repo:active_member_sql(<<"gm.group_id">>, <<"gm.user_id">>),
    % P1-7b: gm.* 改为显式列（group_member 全列，无敏感字段）
    Column =
        <<
            "u.nickname,u.account,u.avatar,u.sign, gm.id,gm.group_id,gm.user_id,gm.invite_code,gm.alias,gm.description,"
            "gm.role,gm.is_join,gm.join_mode,gm.status,gm.updated_at,gm.created_at,gm.remark,gm.mute_until,"
            "gm.category_id"
        >>,
    Sql =
        <<"SELECT ", Column/binary, " FROM ", GMTb/binary, " gm LEFT JOIN ", UserTb/binary,
            " u ON u.id = gm.user_id WHERE gm.group_id = $1 AND gm.status = 1 AND ", Active/binary,
            " ORDER BY id DESC LIMIT $2">>,
    elib_pg:query(Sql, [Gid, 50000]);
list_member(Gid, MemberUids) when length(MemberUids) > 0 ->
    GMTb = group_member_repo:tablename(),
    UserTb = user_repo:tablename(),
    Active = msg_journal_c2g_cutover_repo:active_member_sql(<<"gm.group_id">>, <<"gm.user_id">>),
    % P1-7b: gm.* 改为显式列（group_member 全列，无敏感字段）
    Column =
        <<
            "u.nickname,u.account,u.avatar,u.sign, gm.id,gm.group_id,gm.user_id,gm.invite_code,gm.alias,gm.description,"
            "gm.role,gm.is_join,gm.join_mode,gm.status,gm.updated_at,gm.created_at,gm.remark,gm.mute_until,"
            "gm.category_id"
        >>,
    % $1 已由 group_id 占用；成员筛选参数必须从 $2 开始。
    % 旧实现从 $1 开始，导致 SQL 占位符数量小于 Params，epgsql 在生产
    % 直接抛出 lists:zip([], Params, fail)，群成员邀请返回 500。
    Placeholders = iolist_to_binary(
        lists:join(
            <<",">>,
            [
                <<"$", (integer_to_binary(I))/binary>>
             || I <- lists:seq(2, length(MemberUids) + 1)
            ]
        )
    ),
    Sql =
        <<"SELECT ", Column/binary, " FROM ", GMTb/binary, " gm LEFT JOIN ", UserTb/binary,
            " u ON u.id = gm.user_id WHERE gm.group_id = $1 AND gm.status = 1 AND ", Active/binary,
            " AND gm.user_id IN (", Placeholders/binary, ")">>,
    elib_pg:query(Sql, [Gid | MemberUids]);
list_member(_Gid, _) ->
    {ok, []}.

%% @doc 用户加入群组（事务版本）
%% @param Conn 数据库连接
%% @param JoinMode 加入模式: <<"invite">> 邀请, <<"apply">> 申请, <<"qrcode">> 二维码
%% @param Uid 用户ID
%% @param Gid 群组ID
%% @param OptData 选项数据
%% @return {ok, UidSum}；容量检查失败返回 {error, Reason}，批量调用方须中止
%%   整批事务。资格校验与 upsert/统计 DB 失败 throw({abort_tx, Reason}) 回滚。
-spec join_group(pid(), binary(), integer(), integer(), map()) ->
    {ok, integer()} | {error, term()}.
join_group(Conn, JoinMode, Uid, Gid, OptData) ->
    ok = ensure_join_authorization(Conn, Gid, OptData),
    Role = maps:get(role, OptData, 1),
    % T5（双体验 v2.5.2）：Group Member ⊆ Workspace Member 应用层同事务校验。
    % scope=workspace 的群，加入者必须是同 workspace 的 active workspace_member，
    % 否则 throw({abort_tx, workspace_membership_required}) 整体回滚
    % （调用方 with_tx 返回 {error, workspace_membership_required}）。
    % DB 触发器 trg_group_member_ws_subset（00000077，DEFERRABLE）是第二道兜底。
    % scope=personal / 群不存在 → 跳过校验，既有行为零变化。
    ok = ensure_workspace_membership(Conn, Gid, Uid),
    case micro_community_access_ds:eligible_tx(Conn, Gid, Uid) of
        true -> ok;
        false -> throw({abort_tx, discussion_access_denied})
    end,
    %% Capacity is enforced under the authoritative group row lock. All concurrent
    %% joiners serialize here; count active membership rows, not the cached counter.
    case group_member_repo:ensure_capacity_tx(Conn, Gid, Uid) of
        ok -> join_group_after_capacity(Conn, JoinMode, Uid, Gid, Role);
        {error, _} = Error -> Error
    end.

join_group_after_capacity(Conn, JoinMode, Uid, Gid, Role) ->
    JoinMode2 = elib_str:trunc(JoinMode, 100),
    case group_member_repo:upsert_active(Conn, Gid, Uid, Role, JoinMode2) of
        {ok, false} ->
            {ok, 0};
        {ok, true} ->
            %% E2EE-2026-012 §7.4（Task 8/LT-03）：新激活/重入 → 开启新世代，
            %% start_seq=锁内计数器下一值；与 staging 接受对同一 msg_store_seq 行加锁。
            %% ON CONFLICT DO NOTHING：已在 open 世代时幂等（重复 join 不新建世代）。
            ok = open_history_generation(Conn, Gid, Uid),
            case update_statistics(Conn, Gid) of
                {ok, UidSum} ->
                    ok = elib_pg:after_commit(
                        Conn,
                        {group_members, Gid},
                        %% 缓存失效尽力而为：sync 不可用时 group_ds:join 内
                        %% invalidate 返回 {error,_}，不得判为提交后失败
                        %% （否则成员写入成功却向调用方报 403，MC join 实证）。
                        fun() ->
                            _ = group_ds:join(Uid, Gid),
                            ok
                        end
                    ),
                    {ok, UidSum};
                {error, Reason} ->
                    throw({abort_tx, {group_statistics_failed, Reason}})
            end;
        {error, Reason} ->
            throw({abort_tx, {group_member_upsert_failed, Reason}})
    end.

%% QR redemption has already verified its signed invitation. Keep the PG
%% scope/policy checks under the normal locks before staging a WAL rejoin.
-spec authorize_journal_rejoin_tx(pid(), pos_integer(), pos_integer(), pos_integer()) ->
    unowned | {ok, pos_integer(), pos_integer()} | {self_read_candidate, pos_integer()} | {error, term()}.
authorize_journal_rejoin_tx(Conn, Gid, Uid, Issuer) ->
    ok = workspace_guard:abort_on_error(workspace_guard:ensure_writable_tx(Conn, {group, Gid})),
    ok = micro_community_access_repo:lock_group_tx(Conn, Gid),
    case msg_journal_c2g_cutover_repo:dissolution_epoch_tx(Conn, Gid) of
        unowned ->
            unowned;
        {ok, Epoch} ->
            ok = ensure_join_authorization(Conn, Gid, #{invite_issuer => Issuer}),
            ok = ensure_workspace_membership(Conn, Gid, Uid),
            case micro_community_access_ds:eligible_tx(Conn, Gid, Uid) of
                true ->
                    case ordinary_rejoin_capacity(Conn, Gid, Uid, Epoch) of
                        {error, journal_rejoin_requires_ordinary_member} when Uid =:= Issuer ->
                            %% The same issuer is already locked as a current member.
                            %% This tag never provides capacity for a rejoin or writes.
                            privileged_self_read_candidate(Conn, Gid, Uid, Epoch);
                        Result ->
                            Result
                    end;
                false -> {error, discussion_access_denied}
            end
    end.

%% Only the documented privileged roles are eligible for this read-only
%% exception. Undefined and guest roles preserve the previous denial.
privileged_self_read_candidate(Conn, Gid, Uid, Epoch) ->
    Sql = <<"SELECT role FROM public.group_member WHERE group_id=$1 AND user_id=$2 ",
        "AND status=1 AND role IN (3,4,5)">>,
    case elib_pg:query(Conn, Sql, [Gid, Uid]) of
        {ok, [#{<<"role">> := Role}]} when Role =:= 3; Role =:= 4; Role =:= 5 ->
            {self_read_candidate, Epoch};
        {ok, _} -> {error, journal_rejoin_requires_ordinary_member};
        {error, _} = Error -> Error
    end.

ordinary_rejoin_capacity(Conn, Gid, Uid, Epoch) ->
    %% A retained pre-cutover admin row must never be reactivated with its
    %% old privileges. Role-changing readmission requires its own projection.
    Sql =
        <<"SELECT g.member_max FROM public.\"group\" g ",
            "JOIN public.group_member gm ON gm.group_id=g.id AND gm.user_id=$2 ",
            "WHERE g.id=$1 AND g.status=1 AND gm.status=1 AND gm.role=1">>,
    case elib_pg:query(Conn, Sql, [Gid, Uid]) of
        {ok, [#{<<"member_max">> := Max}]} when is_integer(Max), Max > 0 -> {ok, Epoch, Max};
        {ok, _} -> {error, journal_rejoin_requires_ordinary_member};
        {error, _} = Error -> Error
    end.

%% ===================================================================
%% F-1：已 cutover 普通群的成员加入（Journal admission）
%% 成员权威在 Journal：PG 只暂存 intent（含邀请授权/工作区资格/容量预留），
%% WAL set_group_member 与投影行由 logic 层在事务提交后落地。
%% ===================================================================

%% 只读探测（query_ro seam，无独立提交）：群是否已 cutover 及其权威世代。
%% fence 读不到 = PG 不可达，调用方必须显式拒绝（不得当作 unowned 直写）。
-spec journal_group_epoch(pos_integer()) ->
    {ok, pos_integer()} | unowned | {error, term()}.
journal_group_epoch(Gid) ->
    case msg_journal_c2g_cutover_repo:committed_fence(Gid) of
        {ok, #{<<"cutover_epoch">> := Epoch}} when is_integer(Epoch), Epoch > 0 ->
            {ok, Epoch};
        {ok, _} ->
            unowned;
        {error, _} = Error ->
            Error
    end.

%% 事务内暂存单个目标成员的 admission intent。授权/资格检查与
%% authorize_journal_rejoin_tx 同序同锁（群行锁经 capacity_tx 持有）；
%% Journal 状态决定路径：absent → WAL+投影；active 无行 → 仅投影
%% （先前尝试的 WAL 已落地，收敛窗口）；其余显式合同错误，绝不静默。
%% 返回 intent：{Uid, Capacity, Token, NeedsWal}。
-spec stage_member_admission_tx(pid(), pos_integer(), pos_integer(), pos_integer(), map()) ->
    {ok, {pos_integer(), pos_integer(), binary(), boolean()}}
    | {ok, already_member}
    | {error, term()}.
stage_member_admission_tx(Conn, Gid, Epoch, Uid, OptData) ->
    ok = ensure_join_authorization(Conn, Gid, OptData),
    ok = ensure_workspace_membership(Conn, Gid, Uid),
    case micro_community_access_ds:eligible_tx(Conn, Gid, Uid) of
        true ->
            FaceToFace = maps:get(face2face_admission, OptData, false) =:= true,
            stage_member_admission_authorized_tx(Conn, Gid, Epoch, Uid, FaceToFace);
        false ->
            {error, discussion_access_denied}
    end.

stage_member_admission_authorized_tx(Conn, Gid, Epoch, Uid, FaceToFace) ->
    case msg_journal_c2g_member_admission_repo:has_member_row_tx(Conn, Gid, Uid) of
        none -> stage_member_admission_absent_tx(Conn, Gid, Epoch, Uid, FaceToFace);
        current -> {ok, already_member};
        revoked_retained -> {error, group_member_requires_rejoin};
        {error, _} = Error -> Error
    end.

stage_member_admission_absent_tx(Conn, Gid, Epoch, Uid, FaceToFace) ->
    case admission_journal_status(Gid, Epoch, Uid) of
        {ok, {ok, absent}, _} ->
            stage_reserved_admission_tx(Conn, Gid, Epoch, Uid, true, FaceToFace);
        {ok, {ok, active, _}, _} ->
            %% WAL 已落地而投影未落（崩溃窗口）：暂存 intent 供收敛，仅投影。
            stage_reserved_admission_tx(Conn, Gid, Epoch, Uid, false, FaceToFace);
        {ok, {ok, revoked, _}, _} ->
            {error, group_member_requires_rejoin};
        _ ->
            %% Journal 权威不可达：显式拒绝（合同错误码，不静默）。
            {error, group_member_admission_unavailable}
    end.

stage_reserved_admission_tx(Conn, Gid, Epoch, Uid, NeedsWal, FaceToFace) ->
    case msg_journal_c2g_member_admission_repo:capacity_tx(Conn, Gid, Uid) of
        {ok, Capacity} ->
            Stage =
                case FaceToFace of
                    true ->
                        msg_journal_c2g_member_admission_repo:stage_face2face_tx(
                            Conn, Gid, Epoch, Uid, Capacity
                        );
                    false ->
                        msg_journal_c2g_member_admission_repo:stage_tx(
                            Conn, Gid, Epoch, Uid, Capacity
                        )
                end,
            case Stage of
                {ok, Token} -> {ok, {Uid, Capacity, Token, NeedsWal}};
                {error, _} = Error -> Error
            end;
        {error, _} = Error ->
            Error
    end.

admission_journal_status(Gid, Epoch, Uid) ->
    case application:get_env(imboy, journal_lease_tenant) of
        {ok, {dedicated, Tenant}} when is_binary(Tenant), byte_size(Tenant) > 0 ->
            msg_journal_route_group_read:group_member_status(
                Gid, Tenant, Epoch, Uid, admission_timeout()
            );
        _ ->
            {error, journal_tenant_unavailable}
    end.

admission_timeout() ->
    msg_journal_projector:timeout_ms().

%% API/QR callers carry server-resolved authorization, never raw client fields.
%% Internal creation/workspace flows already authorize their own transaction.
ensure_join_authorization(Conn, Gid, #{invite_issuer := Issuer}) ->
    require_join_authorization(group_member_repo:lock_inviter_tx(Conn, Gid, Issuer));
ensure_join_authorization(Conn, Gid, #{public_self_join := true}) ->
    require_join_authorization(group_member_repo:lock_public_join_policy_tx(Conn, Gid));
ensure_join_authorization(_Conn, _Gid, _Options) ->
    ok.

require_join_authorization({ok, [_ | _]}) -> ok;
require_join_authorization(_) -> throw({abort_tx, invalid_group_invitation}).

%% ===================================================================
%% E2EE-2026-012 群历史世代开关（Task 8 / LT-03）
%% ===================================================================

%% @doc 开启新世代：start_seq = 锁内计数器下一值（join/rejoin，§7.4）。
%% 与 staging 接受对同一 msg_store_seq 行加锁（无自增 upsert），
%% 重复 join（已有 open 世代）幂等：ON CONFLICT DO NOTHING。
%% @doc W09.b（§6.7）：成员当前 active 世代 id（end_seq IS NULL，取最大
%% generation_no）；无 open 世代（已退群/从未入群）返回 0。
-spec active_generation_id(integer(), integer()) -> non_neg_integer().
active_generation_id(Gid, Uid) ->
    Sql =
        <<
            "SELECT id FROM public.group_member_generation "
            "WHERE group_id = $1 AND user_id = $2 AND end_seq IS NULL "
            "ORDER BY generation_no DESC LIMIT 1"
        >>,
    case elib_pg:one(Sql, [Gid, Uid]) of
        {ok, #{<<"id">> := Id}} when is_integer(Id), Id > 0 -> Id;
        _ -> 0
    end.

%% W09.c（§6.7）：同业务事务内的成员世代读取——旧写 pin/delete 入口在
%% 事务内绑定"写入时 active 世代"，读取与行写入同一 Conn 同一快照。
%% 查不到 active 世代返回 0（旧行仅可绑定核实为 active 的当前世代）。
-spec active_generation_id_tx(pid(), integer(), integer()) -> non_neg_integer().
active_generation_id_tx(Conn, Gid, Uid) ->
    Sql =
        <<
            "SELECT id FROM public.group_member_generation "
            "WHERE group_id = $1 AND user_id = $2 AND end_seq IS NULL "
            "ORDER BY generation_no DESC LIMIT 1"
        >>,
    case elib_pg:query(Conn, Sql, [Gid, Uid]) of
        {ok, [#{<<"id">> := Id}]} when is_integer(Id), Id > 0 -> Id;
        {ok, []} -> 0;
        {error, Reason} -> throw({abort_tx, {active_generation_id, Reason}});
        _ -> throw({abort_tx, {active_generation_id, invalid_result}})
    end.

%% gen_no 取该成员历史最大值+1；首代为 1。
-spec open_history_generation(pid(), integer(), integer()) -> ok.
open_history_generation(Conn, Gid, Uid) ->
    ConvKey = msg_archive_ds:conv_key_c2g(Gid),
    Sql =
        <<"WITH lock_row AS (",
            "  INSERT INTO public.msg_store_seq (conv_key, seq) VALUES ($1, 0) ",
            "  ON CONFLICT (conv_key) DO UPDATE SET seq = public.msg_store_seq.seq ",
            "  RETURNING seq", "), gen AS (",
            "  SELECT COALESCE(MAX(generation_no), 0) + 1 AS next_no ",
            "  FROM public.group_member_generation WHERE group_id = $2 AND user_id = $3", ") ",
            "INSERT INTO public.group_member_generation ",
            "  (group_id, user_id, generation_no, start_seq) ",
            "SELECT $2, $3, gen.next_no, lock_row.seq + 1 FROM lock_row, gen ",
            "ON CONFLICT DO NOTHING">>,
    case elib_pg:execute(Conn, Sql, [ConvKey, Gid, Uid]) of
        {ok, _} -> ok;
        {error, Reason} -> throw({abort_tx, {generation_open_failed, Reason}})
    end.

%% @doc 关闭当前 open 世代：end_seq = 锁内计数器当前值 = 成员实际可见的最后 seq
%% （leave/admin_remove/workspace_remove）。入群后零消息即离开时计数器仍为
%% start_seq-1，世代为空区间（end_seq=start_seq-1，CHECK 允许）。
%% 无 open 世代（异常态）时静默 ok——授权读取侧已 fail-closed，不阻塞离开流程。
-spec close_history_generation(pid(), integer(), integer(), binary()) -> ok.
close_history_generation(Conn, Gid, Uid, Reason) ->
    ConvKey = msg_archive_ds:conv_key_c2g(Gid),
    Sql =
        <<"WITH lock_row AS (",
            "  INSERT INTO public.msg_store_seq (conv_key, seq) VALUES ($1, 0) ",
            "  ON CONFLICT (conv_key) DO UPDATE SET seq = public.msg_store_seq.seq ",
            "  RETURNING seq", ") ", "UPDATE public.group_member_generation g ",
            "SET end_seq = lock_row.seq, close_reason = $2, updated_at = now() ", "FROM lock_row ",
            "WHERE g.group_id = $3 AND g.user_id = $4 AND g.end_seq IS NULL">>,
    case elib_pg:execute(Conn, Sql, [ConvKey, Reason, Gid, Uid]) of
        {ok, _} -> ok;
        {error, Reason2} -> throw({abort_tx, {generation_close_failed, Reason2}})
    end.

%% @doc 群解散时在同一序列锁下关闭该群全部 open 世代。
-spec close_group_history_generations(pid(), integer(), binary()) -> ok.
close_group_history_generations(Conn, Gid, Reason) ->
    ConvKey = msg_archive_ds:conv_key_c2g(Gid),
    Sql =
        <<"WITH lock_row AS (",
            "  INSERT INTO public.msg_store_seq (conv_key, seq) VALUES ($1, 0) ",
            "  ON CONFLICT (conv_key) DO UPDATE SET seq = public.msg_store_seq.seq ",
            "  RETURNING seq", ") ", "UPDATE public.group_member_generation g ",
            "SET end_seq = lock_row.seq, close_reason = $2, updated_at = now() ", "FROM lock_row ",
            "WHERE g.group_id = $3 AND g.end_seq IS NULL">>,
    case elib_pg:execute(Conn, Sql, [ConvKey, Reason, Gid]) of
        {ok, _} -> ok;
        {error, Reason2} -> throw({abort_tx, {generation_close_failed, Reason2}})
    end.

%% @doc T5：workspace 群成员子集校验（同事务）
%% 目标群 scope=workspace 时，加入者须为同 workspace 的 active workspace_member；
%% personal 群 / 群不存在 → 直接放行（走既有流程，零行为变化）。
%% 失败用 throw({abort_tx, ...}) 让外层 with_tx 回滚并返回
%% {error, workspace_membership_required}（应用层 409；DB 触发器是第二道兜底）。
-spec ensure_workspace_membership(pid(), integer(), integer()) -> ok.
ensure_workspace_membership(Conn, Gid, Uid) ->
    case
        elib_pg:query(
            Conn,
            <<"SELECT workspace_id FROM \"group\" WHERE id = $1 AND scope = 'workspace'">>,
            [Gid]
        )
    of
        {ok, [#{<<"workspace_id">> := WsId} | _]} when WsId =/= null ->
            %% V3-F3（wp8 验收轮补齐）：归档工作区禁止新入群（980 写守卫同语义）
            case elib_pg:query(Conn, <<"SELECT status FROM workspace WHERE id = $1">>, [WsId]) of
                {ok, [#{<<"status">> := <<"archived">>} | _]} ->
                    throw({abort_tx, 980});
                _ ->
                    ok
            end,
            case
                elib_pg:query(
                    Conn,
                    <<"SELECT role FROM workspace_member",
                        " WHERE workspace_id = $1 AND user_id = $2 AND status = 'active'">>,
                    [WsId, Uid]
                )
            of
                {ok, [_ | _]} ->
                    ok;
                {ok, []} ->
                    throw({abort_tx, workspace_membership_required});
                {error, Reason} ->
                    ?ERROR_LOG([workspace_membership_check_failed, Gid, Uid, Reason]),
                    throw({abort_tx, {workspace_membership_check_failed, Reason}})
            end;
        {ok, []} ->
            %% personal 群（或群行不存在——由后续既有流程给出"群不存在"语义）
            ok;
        {error, Reason2} ->
            ?ERROR_LOG([group_scope_check_failed, Gid, Reason2]),
            throw({abort_tx, {group_scope_check_failed, Reason2}})
    end.

%% @doc 用户离开群组（事务版本）
%% @param Conn 数据库连接
%% @param Uid 用户ID
%% @param Gid 群组ID
%% @param CurrentUid 当前操作用户ID
%% @return {ok, UidSum, MemberInfo} 真实删除 | {ok, absent} 成员行不存在（重复退群/踢人）| {error, Reason}
-spec leave(pid(), integer(), integer(), integer()) ->
    {ok, integer(), map()} | {ok, absent} | {error, any()}.
leave(Conn, Uid, Gid, CurrentUid) ->
    ok = micro_community_access_repo:lock_group_tx(Conn, Gid),
    case group_member_repo:find_tx(Conn, Gid, Uid, <<"*">>) of
        {ok, GM} -> leave_found_member(Conn, Uid, Gid, CurrentUid, GM);
        {error, _} = Error -> Error
    end.

delete_member_for_leave(Conn, Sql, Id) ->
    case elib_pg:execute(Conn, Sql, [Id]) of
        {ok, _} ->
            ok;
        {error, #error{code = <<"55000">>, message = <<"Journal group authority is fenced">>}} ->
            elib_pg:abort({rollback, journal_group_authority_fenced});
        {error, Reason} ->
            elib_pg:abort({rollback, {group_member_delete_failed, Reason}})
    end.

leave_found_member(Conn, Uid, Gid, CurrentUid, GM) ->
    case maps:size(GM) of
        0 ->
            %% Q05/F07：成员行不存在时显式返回 {ok, absent}，供 logic 层
            %% 区分"真实删除"与"重复请求"——避免重复 publish 通知全群。
            {ok, absent};
        _ ->
            GMTb = group_member_repo:tablename(),
            Id = maps:get(<<"id">>, GM, 0),

            % 删除成员
            Sql = <<"DELETE FROM ", GMTb/binary, " WHERE id = $1">>,
            ok = delete_member_for_leave(Conn, Sql, Id),

            %% E2EE-2026-012 §7.4（Task 8/LT-03）：主动退群/管理员移除都关闭
            %% 当前 open 世代（end_seq=锁内计数器当前值）；与 staging 接受同锁序。
            CloseReason =
                case CurrentUid == Uid of
                    true -> <<"leave">>;
                    false -> <<"admin_remove">>
                end,
            ok = close_history_generation(Conn, Gid, Uid, CloseReason),

            _ = log_leave(Conn, Uid, Gid, CurrentUid, GM),

            % 更新群组统计
            case update_statistics(Conn, Gid) of
                {ok, UidSum} ->
                    {ok, UidSum, GM};
                {error, Reason} ->
                    {error, Reason}
            end
    end.

log_leave(Conn, Uid, Gid, CurrentUid, GM) ->
    {ok, Body} = jsone_encode:encode(GM, [native_utf8]),
    Type =
        case CurrentUid =:= Uid of
            true -> 200;
            false -> 202
        end,
    group_log_repo:add(Conn, #{
        type => Type,
        option_uid => CurrentUid,
        group_id => Gid,
        body => Body,
        created_at => elib_dt:now()
    }).

-spec member_uids_tx(pid(), integer()) -> {ok, [integer()]} | {error, term()}.
member_uids_tx(Conn, Gid) ->
    case group_member_repo:member_uids_tx(Conn, Gid) of
        {ok, Rows} -> {ok, [maps:get(<<"user_id">>, Row) || Row <- Rows]};
        {error, _} = Error -> Error
    end.

%% @doc 设置群成员昵称/别名
%% @param Uid 用户ID
%% @param Gid 群组ID
%% @param Alias 别名
%% @param Description 描述
%% @return ok
-spec alias(integer(), integer(), binary(), binary()) -> ok | {error, any()}.
alias(Uid, Gid, Alias, Description) ->
    case
        workspace_guard:write_tx({group, Gid}, fun(Conn) ->
            ok = micro_community_access_repo:lock_group_tx(Conn, Gid),
            ok = msg_journal_c2g_cutover_repo:ensure_pg_owner_tx(Conn, Gid),
            Data = #{alias => Alias, description => Description, updated_at => elib_dt:now()},
            Tb = group_member_repo:tablename(),
            Sql = <<"group_id = $1 AND user_id = $2 AND status = 1">>,
            case elib_pg:update(Conn, Tb, Data, Sql, [Gid, Uid]) of
                {ok, 1} -> ok;
                {ok, _} -> {error, not_found};
                {error, _} = Error -> Error
            end
        end)
    of
        {rollback, unavailable} -> {error, unavailable};
        Result -> Result
    end.

%% @doc 更新群组统计信息
%% @param Conn 数据库连接（可选）
%% @param Gid 群组ID
%% @return {ok, MemberCount} | {error, Reason}
%% P0 修复（方案 B；真源 priv/migrations/00000079_user_id_sum_removal.up.sql）：
%% user_id_sum（成员 TSID 算术和）已随迁移 00000079 退役——原 SUM 绑定回写
%% 约 85 人即 {integer_overflow,int8} 崩连接（加/退群 500、大群冻结）。
%% 现仅维护 member_count；建群幂等去重已整体废弃（P0 终局决策）。
-spec update_statistics(pid() | undefined, integer()) -> {ok, integer()} | {error, any()}.
update_statistics(undefined, Gid) ->
    elib_pg:with_tx(fun(Conn) -> update_statistics(Conn, Gid) end);
update_statistics(Conn, Gid) ->
    GMTb = group_member_repo:tablename(),
    SqlCount =
        <<"SELECT COUNT(*) as member_count FROM ", GMTb/binary,
            " WHERE group_id = $1 AND status > -1">>,
    case elib_pg:query(Conn, SqlCount, [Gid]) of
        {ok, [#{<<"member_count">> := MemberCount}]} ->
            GroupTb = group_repo:tablename(),
            {ok, _} = elib_pg:update(
                Conn,
                GroupTb,
                #{
                    member_count => ec_cnv:to_integer(MemberCount),
                    updated_at => elib_dt:now()
                },
                <<"id = $1">>,
                [Gid]
            ),
            {ok, ec_cnv:to_integer(MemberCount)};
        {error, Reason} ->
            {error, Reason}
    end.

%% @doc 查找群成员
%% @param Gid 群组ID
%% @param Uid 用户ID
%% @param Column 要查询的列名
%% @return map() 成员信息，未找到返回空map
-spec find_by_gid_and_uid(integer(), integer(), binary()) -> map().
find_by_gid_and_uid(Gid, Uid, Column) ->
    group_member_repo:find(Gid, Uid, Column).

%% @doc 检查用户是否为群管理员
%% @param Uid 用户ID
%% @param Gid 群组ID
%% @return boolean() true=是管理员，false=不是管理员
-spec check_admin(integer(), integer()) -> boolean().
check_admin(Uid, Gid) ->
    case group_member_repo:find(Gid, Uid, <<"role">>) of
        #{<<"role">> := Role} when Role >= 3 -> true;
        _ -> false
    end.

%% @doc 更新群成员禁言状态
%% @param Conn 数据库连接
%% @param Gid 群组ID
%% @param UserId 用户ID
%% @param MuteUntil 禁言到期时间戳（null 表示取消禁言）
%% @return ok | {error, Reason}
-spec update_mute(pid() | undefined, integer(), integer(), integer() | null) -> ok | {error, any()}.
update_mute(undefined, Gid, UserId, MuteUntil) ->
    elib_pg:with_tx(fun(Conn) -> update_mute(Conn, Gid, UserId, MuteUntil) end);
update_mute(Conn, Gid, UserId, MuteUntil) ->
    GMTb = group_member_repo:tablename(),
    Now = elib_dt:now(),
    FixedMuteUntil =
        case MuteUntil of
            null -> null;
            Value when is_integer(Value), Value >= 0 -> elib_dt:to_rfc3339(Value, millisecond);
            Value -> Value
        end,
    Data = #{mute_until => FixedMuteUntil, updated_at => Now},

    case
        elib_pg:update(Conn, GMTb, Data, <<"group_id = $1 AND user_id = $2 AND status = 1">>, [
            Gid, UserId
        ])
    of
        {ok, 1} -> ok;
        {ok, _} -> {error, target_not_group_member};
        {error, Reason} -> {error, Reason}
    end.

%% @doc 获取群成员信息
%% @param Gid 群组ID
%% @param UserId 用户ID
%% @param Column 要查询的列名，可以是单个列名或列名列表
%% @return {ok, MemberInfo} | {error, Reason}
-spec get_member_info(integer(), integer(), binary() | list()) -> {ok, map()} | {error, any()}.
get_member_info(Gid, UserId, Column) ->
    case group_member_repo:find_result(Gid, UserId, Column) of
        {ok, MemberInfo} when map_size(MemberInfo) =:= 0 -> {error, not_found};
        Result -> Result
    end.

%% @doc 更新群成员角色
%% @param Conn 数据库连接（可选）
%% @param Gid 群组ID
%% @param UserId 用户ID
%% @param Role 角色值（1-普通成员，2-管理员，3-群主）
%% @param UpdatedAt 更新时间
%% @return ok | {error, Reason}
-spec update_role(pid() | undefined, integer(), integer(), binary() | integer()) ->
    ok | {rollback, term()} | {error, any()}.
update_role(undefined, Gid, UserId, Role) ->
    elib_pg:with_tx(fun(Conn) -> update_role(Conn, Gid, UserId, Role, elib_dt:now()) end);
update_role(Conn, Gid, UserId, Role) ->
    Now = elib_dt:now(),
    update_role(Conn, Gid, UserId, Role, Now).

%% @doc 更新群成员角色（带时间参数）
%% @param Conn 数据库连接
%% @param Gid 群组ID
%% @param UserId 用户ID
%% @param Role 角色值（1-普通成员，2-管理员，3-群主）
%% @param UpdatedAt 更新时间
%% @return ok | {error, Reason}
-spec update_role(pid(), integer(), integer(), binary() | integer(), binary()) ->
    ok | {error, any()}.
update_role(Conn, Gid, UserId, Role, UpdatedAt) ->
    GMTb = group_member_repo:tablename(),
    Data = #{role => Role, updated_at => UpdatedAt},
    case
        elib_pg:update(Conn, GMTb, Data, <<"group_id = $1 AND user_id = $2 AND status = 1">>, [
            Gid, UserId
        ])
    of
        {ok, 1} -> ok;
        {ok, _} -> {error, target_not_group_member};
        {error, Reason} -> {error, Reason}
    end.

%% A transfer must update exactly one active member, on the ownership transaction's Conn.
%% The UPDATE locks the row and rechecks status after a concurrent leave/deactivation.
-spec update_active_role_tx(pid(), integer(), integer(), integer()) -> ok | {error, term()}.
update_active_role_tx(Conn, Gid, UserId, Role) ->
    Tb = group_member_repo:tablename(),
    Data = #{role => Role, updated_at => elib_dt:now()},
    case
        elib_pg:update(Conn, Tb, Data, <<"group_id = $1 AND user_id = $2 AND status = 1">>, [
            Gid, UserId
        ])
    of
        {ok, 1} -> ok;
        {ok, _} -> {error, <<"群成员已变更，请刷新后重试"/utf8>>};
        {error, _} = Error -> Error
    end.

%% G3: group_member_handler 不应直调 group_member_repo
-spec list_same_group(integer(), integer()) -> [integer()].
list_same_group(UidA, UidB) -> group_member_repo:list_same_group(UidA, UidB).

%% G3: adm_user_handler 不应直调 group_member_repo
-spec count_by_uid(integer()) -> non_neg_integer().
count_by_uid(Uid) -> group_member_repo:count_by_uid(Uid).

%% G3: adm_group_handler 不应直调 group_member_repo
-spec page_by_gid(integer(), pos_integer(), pos_integer(), binary()) ->
    {ok, map()} | {error, term()}.
page_by_gid(Gid, Page, Size, Column) -> group_member_repo:page_by_gid(Gid, Page, Size, Column).

%% @doc 更新群成员备注
%% @param Gid 群组ID
%% @param Uid 用户ID
%% @param Remark 备注
%% @return {ok, Count} | {error, Reason}
-spec update_remark(integer(), integer(), binary()) -> {ok, integer()} | {error, any()}.
update_remark(Gid, Uid, Remark) ->
    Tb = group_member_repo:tablename(),
    %% BUG-006（API 验收 2026-12-19）：elib_pg_sql:update 的 WhereSql 是「不含
    %% WHERE 关键字的拼接片段」（模块自身拼 WHERE），原调用多传一个前缀 →
    %% "WHERE WHERE group_id = ..." SQL 语法错 → 群备注写恒「更新失败」。
    elib_pg:update(Tb, #{<<"remark">> => Remark}, <<"group_id = $1 AND user_id = $2">>, [
        Gid, Uid
    ]).

%% @doc 分页查询群成员（含用户基本信息 JOIN user 表）
%% @param Gid 群组ID
%% @param Page 页码
%% @param Size 每页大小
%% @return {ok, map()} | _
-spec page_with_user_info(integer(), pos_integer(), pos_integer()) -> {ok, map()} | {error, term()}.
page_with_user_info(Gid, Page, Size) ->
    UTb = user_repo:tablename(),
    MTb = group_member_repo:tablename(),
    Active = msg_journal_c2g_cutover_repo:current_member_sql(<<"gm.group_id">>, <<"gm.user_id">>),
    Tb =
        <<UTb/binary, " u JOIN (SELECT gm.* FROM ", MTb/binary, " gm WHERE gm.status=1 AND ",
            Active/binary, ") m ON u.id = m.user_id ",
            "LEFT JOIN public.msg_journal_c2g_cutover gc ON gc.group_id=m.group_id">>,
    Fields =
        <<
            "u.nickname, u.avatar, u.account, u.sign, m.id, m.user_id, m.group_id, "
            "m.alias, m.invite_code, m.description, m.role, m.is_join, m.join_mode, "
            "m.status, m.mute_until, m.updated_at, m.created_at, "
            "gc.cutover_epoch::text AS journal_member_epoch, "
            "COALESCE((SELECT MAX(r.member_version) FROM public.msg_journal_c2g_member_rejoin r "
            "WHERE r.group_id=m.group_id AND r.cutover_epoch=gc.cutover_epoch "
            "AND r.user_id=m.user_id),1)::text AS journal_member_version"
        >>,
    Where = #{<<"m.group_id">> => Gid},
    case elib_pg:page_with_total(Tb, Fields, Where, <<"m.id desc">>, Page, Size) of
        {ok, #{list := Rows} = Result} ->
            {ok, Result#{list := [roster_tenure(Row) || Row <- Rows]}};
        Error ->
            Error
    end.

%% A group without a cutover has no Journal tenure, including no baseline version.
roster_tenure(#{<<"journal_member_epoch">> := Epoch} = Row) when is_binary(Epoch) -> Row;
roster_tenure(Row) -> maps:without([<<"journal_member_epoch">>, <<"journal_member_version">>], Row).

%% ===================================================================
%% Internal Function Definitions
%% ===================================================================
