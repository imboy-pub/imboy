-module(workspace_member_repo).
-moduledoc "Workspace 成员仓储 / workspace member repository。".
%%%
% workspace_member_repo 是 workspace_member repository 缩写
% 工作区成员数据仓库层（迁移 00000076，双体验 v2.5.2 WP3/T4）
%
% 表结构：workspace_member(workspace_id, user_id, role owner|member|guest,
%   invited_by, joined_at, status active|removed, timestamps)
%   复合主键 (workspace_id, user_id) 即唯一约束；无独立 id 列（不产 TSID）。
% 术语：工作区成员（Workspace Member）≠ 群成员（Group Member）/频道订阅者（Channel Subscriber）。
%%%

-export([tablename/0]).
-export([insert_member_tx/3]).
-export([upsert_active_tx/5]).
-export([find/3]).
-export([find_tx/4]).
-export([
    direct_active_tx/3,
    find_raw_tx/4,
    lock_channel_membership_scope_tx/2,
    list_channel_workspace_members_tx/2
]).
-export([list_by_workspace/2]).
-export([page_by_workspace/4]).
-export([count_by_role/2]).
-export([count_by_role_tx/3]).
-export([update_role_tx/4]).
-export([remove_tx/3]).
-export([list_active_workspace_groups_of_user/3]).
-export([owned_projects_of_user/3]).
-export([unfinished_tasks_of_user/3]).
-export([remove_channels_tx/3, lock_departure_channel_roles_tx/3]).
-export([disable_group_member_tx/2]).
-export([lock_organization_memberships_tx/3, owned_groups_of_user/3]).

-ifdef(EUNIT).
-include_lib("eunit/include/eunit.hrl").
-endif.
-include_lib("kernel/include/logger.hrl").
-include("log.hrl").

%% ===================================================================
%% API functions
%% ===================================================================

-spec tablename() -> binary().
tablename() ->
    elib_pg_sql:public_tablename(<<"workspace_member">>).

%% @doc 事务内插入工作区成员（Template 初始化：Owner 记录）
%% PK (workspace_id,user_id) 冲突由调用方幂等逻辑前置规避。
-spec insert_member_tx(any(), integer(), map()) -> ok | {error, term()}.
insert_member_tx(Conn, WsId, Data0) ->
    Tb = tablename(),
    Data = Data0#{<<"workspace_id">> => WsId},
    {Sql, Params} = elib_pg_sql:insert(Tb, Data),
    case elib_pg:execute(Conn, Sql, Params) of
        {ok, _Count} -> ok;
        {error, _} = Err -> Err
    end.

%% @doc 事务内幂等邀请：插入或恢复 active（ON CONFLICT DO UPDATE）
%% 返回 {ok, changed} 表示状态真实变化；{ok, unchanged} 表示已是目标状态
%% （active 且角色相同 → 幂等；active 但角色不同 → 按调用方策略拒绝，不静默改角色）。
-spec upsert_active_tx(any(), integer(), integer(), binary(), integer() | null) ->
    {ok, changed | unchanged | role_conflict, map()} | {error, term()}.
upsert_active_tx(Conn, WsId, Uid, Role, InvitedBy) ->
    Tb = tablename(),
    Now = elib_dt:now(),
    %% 先取现行行：active+同角色 → unchanged；active+不同角色 → role_conflict
    case find_raw_tx(Conn, WsId, Uid, <<"role,status">>) of
        #{<<"status">> := <<"active">>, <<"role">> := Role} ->
            {ok, unchanged, #{}};
        #{<<"status">> := <<"active">>} ->
            {ok, role_conflict, #{}};
        _ ->
            Sql =
                <<"INSERT INTO ", Tb/binary,
                    " (workspace_id, user_id, role, invited_by, joined_at, status, created_at, updated_at)",
                    " VALUES ($1, $2, $3, $4, $5, 'active', $6, $6)",
                    " ON CONFLICT (workspace_id, user_id) DO UPDATE",
                    " SET role = EXCLUDED.role, invited_by = EXCLUDED.invited_by,",
                    "     joined_at = EXCLUDED.joined_at, status = 'active', updated_at = EXCLUDED.updated_at">>,
            case elib_pg:execute(Conn, Sql, [WsId, Uid, Role, InvitedBy, Now, Now]) of
                {ok, 1} -> {ok, changed, #{}};
                {error, Reason} -> {error, Reason}
            end
    end.

%% Mutations must inspect stored roles, including suspended parents. Filtering
%% them out would make ON CONFLICT overwrite an existing owner's role.
find_raw_tx(Conn, WsId, Uid, Column) ->
    Sql =
        <<"SELECT ", Column/binary, " FROM ", (tablename())/binary,
            " WHERE workspace_id=$1 AND user_id=$2 FOR UPDATE">>,
    case elib_pg:query(Conn, Sql, [WsId, Uid]) of
        {ok, [Row | _]} -> Row;
        {ok, []} -> #{};
        {error, Reason} -> throw({abort_tx, Reason})
    end.

%% @doc 查询工作区成员行（自动提交连接；空 map = 无记录）
-spec find(integer(), integer(), binary()) -> map().
find(WsId, Uid, Column) ->
    Tb = tablename(),
    Access = organization_resource_access_repo:workspace_predicate_sql(<<"$1">>, <<"$2">>),
    Sql =
        <<"SELECT ", Column/binary, " FROM ", Tb/binary,
            " WHERE workspace_id = $1 AND user_id = $2 AND ", Access/binary>>,
    case elib_pg:one(Sql, [WsId, Uid]) of
        {ok, Row} -> Row;
        _ -> #{}
    end.

-spec direct_active_tx(pid(), pos_integer(), pos_integer()) -> {ok, boolean()} | {error, term()}.
direct_active_tx(Conn, Workspace, User) ->
    Sql =
        <<"SELECT EXISTS (SELECT 1 FROM public.workspace_member m ",
            "WHERE m.workspace_id=$1 AND m.user_id=$2 AND m.status='active') AS active">>,
    case elib_pg:query(Conn, Sql, [Workspace, User]) of
        {ok, [#{<<"active">> := Active}]} when is_boolean(Active) -> {ok, Active};
        {error, _} = Error -> Error;
        _ -> {error, invalid_workspace_membership_snapshot}
    end.

-spec lock_channel_membership_scope_tx(pid(), pos_integer()) ->
    {ok, boolean()} | {error, term()}.
lock_channel_membership_scope_tx(Conn, Workspace) ->
    Sql = <<"SELECT id FROM public.workspace WHERE id=$1 FOR UPDATE">>,
    case elib_pg:query(Conn, Sql, [Workspace]) of
        {ok, [_]} ->
            FeedSql =
                <<"SELECT EXISTS (SELECT 1 FROM public.channel WHERE workspace_id=$1 ",
                    "AND scope='workspace' AND journal_feed_owned) AS owned">>,
            case elib_pg:query(Conn, FeedSql, [Workspace]) of
                {ok, [#{<<"owned">> := true}]} ->
                    {ok, true};
                {ok, [#{<<"owned">> := false}]} ->
                    journal_cs_parent_repo:owned_tx(Conn, workspace, Workspace);
                {error, _} = Error ->
                    Error;
                _ ->
                    {error, invalid_workspace_feed_ownership}
            end;
        {ok, _} ->
            {ok, false};
        {error, _} = Error ->
            Error
    end.

-spec list_channel_workspace_members_tx(pid(), pos_integer()) -> {ok, [map()]} | {error, term()}.
list_channel_workspace_members_tx(Conn, Channel) ->
    Sql =
        <<"SELECT w.id AS workspace_id,m.user_id FROM public.channel c ",
            "JOIN public.workspace w ON w.id=c.workspace_id ",
            "JOIN public.workspace_member m ON m.workspace_id=w.id AND m.status='active' ",
            "WHERE c.id=$1 AND c.scope='workspace' ORDER BY m.user_id">>,
    elib_pg:query(Conn, Sql, [Channel]).

%% @doc 事务内查询工作区成员行
-spec find_tx(any(), integer(), integer(), binary()) -> map().
find_tx(Conn, WsId, Uid, Column) ->
    Tb = tablename(),
    Access = organization_resource_access_repo:workspace_predicate_sql(<<"$1">>, <<"$2">>),
    Sql =
        <<"SELECT ", Column/binary, " FROM ", Tb/binary,
            " WHERE workspace_id = $1 AND user_id = $2 AND ", Access/binary>>,
    case elib_pg:query(Conn, Sql, [WsId, Uid]) of
        {ok, [Row | _]} -> Row;
        _ -> #{}
    end.

%% @doc 工作区成员预览（Overview 用，JOIN user，稳定排序 role 主序）
-spec list_by_workspace(integer(), non_neg_integer()) -> {ok, [map()]} | {error, term()}.
list_by_workspace(WsId, Limit) ->
    Tb = tablename(),
    UTb = user_repo:tablename(),
    Sql =
        <<"SELECT wm.workspace_id, wm.user_id, wm.role, wm.joined_at,",
            " u.nickname, u.avatar, u.account", " FROM ", Tb/binary, " wm", " LEFT JOIN ",
            UTb/binary, " u ON u.id = wm.user_id",
            " WHERE wm.workspace_id = $1 AND wm.status = 'active'",
            " ORDER BY wm.joined_at ASC, wm.user_id ASC LIMIT $2">>,
    elib_pg:query(Sql, [WsId, Limit]).

%% @doc 工作区成员分页列表（成员管理页）
-spec page_by_workspace(integer(), integer(), integer(), binary()) -> {ok, map()} | {error, term()}.
page_by_workspace(WsId, Page, Size, Column) ->
    Tb = tablename(),
    Offset = (Page - 1) * Size,
    CountSql =
        <<"SELECT COUNT(*) AS count FROM ", Tb/binary,
            " WHERE workspace_id = $1 AND status = 'active'">>,
    Total =
        case elib_pg:one(CountSql, [WsId]) of
            {ok, #{<<"count">> := C}} -> C;
            _ -> 0
        end,
    DataSql =
        <<"SELECT ", Column/binary, " FROM ", Tb/binary, " wm", " LEFT JOIN ",
            (user_repo:tablename())/binary, " u ON u.id = wm.user_id",
            " WHERE wm.workspace_id = $1 AND wm.status = 'active'",
            " ORDER BY wm.joined_at ASC, wm.user_id ASC LIMIT $2 OFFSET $3">>,
    case elib_pg:query(DataSql, [WsId, Size, Offset]) of
        {ok, Items} ->
            TotalPage =
                case Total > 0 of
                    true -> ((Total - 1) div Size) + 1;
                    false -> 0
                end,
            {ok, #{
                list => Items, page => Page, size => Size, total => Total, total_page => TotalPage
            }};
        {error, Reason} ->
            {error, Reason}
    end.

%% @doc 统计某角色 active 成员数（最后 Owner 保护用）
-spec count_by_role(integer(), binary()) -> non_neg_integer().
count_by_role(WsId, Role) ->
    Tb = tablename(),
    Sql =
        <<"SELECT COUNT(*) AS count FROM ", Tb/binary,
            " WHERE workspace_id = $1 AND role = $2 AND status = 'active'">>,
    case elib_pg:one(Sql, [WsId, Role]) of
        {ok, #{<<"count">> := Count}} -> Count;
        _ -> 0
    end.

%% @doc 事务内统计 active 角色数；调用方须先锁定 workspace 行。
-spec count_by_role_tx(any(), integer(), binary()) -> non_neg_integer().
count_by_role_tx(Conn, WsId, Role) ->
    Tb = tablename(),
    Sql =
        <<"SELECT COUNT(*) AS count FROM ", Tb/binary,
            " WHERE workspace_id = $1 AND role = $2 AND status = 'active'">>,
    %% 最后 Owner 保护必须在事务同快照上计数，走 query(Conn, ...)：elib_pg:execute
    %% 是 parse+execute_batch 透传（行 = 原生 tuple），map 键匹配永失败 → 恒返 0
    %% → Owner 保护永不触发。query 走 equery + rows_to_maps 返回 map 行。
    case elib_pg:query(Conn, Sql, [WsId, Role]) of
        {ok, [#{<<"count">> := Count} | _]} -> Count;
        _ -> 0
    end.

%% @doc 事务内改角色（最后 Owner 保护由 logic 层锁内判定）
-spec update_role_tx(any(), integer(), integer(), binary()) -> ok | {error, term()}.
update_role_tx(Conn, WsId, Uid, Role) ->
    Tb = tablename(),
    Now = elib_dt:now(),
    Sql =
        <<"UPDATE ", Tb/binary, " SET role = $1, updated_at = $2",
            " WHERE workspace_id = $3 AND user_id = $4 AND status = 'active'">>,
    case elib_pg:execute(Conn, Sql, [Role, Now, WsId, Uid]) of
        {ok, 1} -> ok;
        {ok, _} -> {error, member_not_active};
        {error, Reason} -> {error, Reason}
    end.

%% @doc 事务内移除工作区成员（软删 status=removed）
%% 移除保护触发器 trg_workspace_member_remove_guard（00000077，可延迟）
%% 要求同事务先禁用下属 active 群成员，否则 COMMIT 拒绝——本函数只写父关系。
-spec remove_tx(any(), integer(), integer()) -> ok | {error, term()}.
remove_tx(Conn, WsId, Uid) ->
    Tb = tablename(),
    Sql =
        <<"UPDATE ", Tb/binary, " SET status = 'removed', updated_at = CURRENT_TIMESTAMP",
            " WHERE workspace_id = $1 AND user_id = $2 AND status = 'active'">>,
    case elib_pg:execute(Conn, Sql, [WsId, Uid]) of
        {ok, 1} -> ok;
        {ok, _} -> {error, member_not_active};
        {error, Reason} -> {error, Reason}
    end.

%% @doc 事务内列出用户在该工作区仍 active 的下属 workspace 群成员行
%% （移除流程的"受影响资源清单"来源；W0 下属关系 = scope='workspace' 群）
-spec list_active_workspace_groups_of_user(any(), integer(), integer()) ->
    {ok, [map()]} | {error, term()}.
list_active_workspace_groups_of_user(Conn, WsId, Uid) ->
    Sql =
        <<"SELECT gm.id AS gm_id, gm.group_id, g.title", " FROM group_member gm",
            " JOIN \"group\" g ON g.id = gm.group_id",
            " WHERE g.workspace_id = $1 AND g.scope = 'workspace'",
            " AND gm.user_id = $2 AND gm.status = 1",
            " AND (NOT EXISTS (SELECT 1 FROM public.msg_journal_c2g_parent_authority_intent pending",
            " JOIN public.msg_journal_c2g_cutover cutover ON cutover.group_id=pending.group_id",
            " AND cutover.cutover_epoch=pending.cutover_epoch",
            " WHERE pending.group_id=gm.group_id AND pending.state IN ('held','ready'))",
            " OR public.fn_msg_journal_c2g_current_member(gm.group_id,gm.user_id))",
            " ORDER BY gm.group_id ASC">>,
    case elib_pg:query(Conn, Sql, [WsId, Uid]) of
        {ok, Rows} -> {ok, Rows};
        {error, Reason} -> {error, Reason}
    end.

%% @doc 移除冲突检查①：用户在本工作区仍为 Owner 的项目（W0：project.owner_id）
-spec owned_projects_of_user(any(), integer(), integer()) -> {ok, [map()]} | {error, term()}.
owned_projects_of_user(Conn, WsId, Uid) ->
    Sql =
        <<"SELECT id, name FROM project", " WHERE workspace_id = $1 AND owner_id = $2",
            " ORDER BY id ASC">>,
    case elib_pg:query(Conn, Sql, [WsId, Uid]) of
        {ok, Rows} -> {ok, Rows};
        {error, Reason} -> {error, Reason}
    end.

%% @doc 移除冲突检查②：用户在本工作区未完成的任务（status != done）
-spec unfinished_tasks_of_user(any(), integer(), integer()) -> {ok, [map()]} | {error, term()}.
unfinished_tasks_of_user(Conn, WsId, Uid) ->
    Sql =
        <<"SELECT t.id, t.title, t.status, t.project_id", " FROM project_task t",
            " JOIN project p ON p.id = t.project_id",
            " WHERE p.workspace_id = $1 AND t.assignee_id = $2", " AND t.status <> 'done'",
            " ORDER BY t.id ASC">>,
    case elib_pg:query(Conn, Sql, [WsId, Uid]) of
        {ok, Rows} -> {ok, Rows};
        {error, Reason} -> {error, Reason}
    end.

-spec lock_departure_channel_roles_tx(pid(), pos_integer(), pos_integer()) ->
    {ok, [map()]} | {error, term()}.
lock_departure_channel_roles_tx(Conn, WsId, Uid) ->
    case elib_pg:query(Conn, <<"SELECT id FROM workspace WHERE id = $1 FOR UPDATE">>, [WsId]) of
        {ok, [_]} ->
            elib_pg:query(
                Conn,
                <<
                    "SELECT ca.channel_id FROM channel_admin ca JOIN channel c ON c.id = ca.channel_id"
                    " WHERE c.workspace_id = $1 AND c.scope = 'workspace' AND ca.user_id = $2"
                    " ORDER BY ca.channel_id"
                >>,
                [WsId, Uid]
            );
        {ok, []} ->
            {error, workspace_not_found};
        {error, _} = Error ->
            Error
    end.

%% @doc 撤销工作区频道资格；与父成员移除使用同一事务。保留频道及消息。
%% RETURNING 清单也包含仅有管理员资格的频道，供提交后清理投递缓存。
-spec remove_channels_tx(any(), integer(), integer()) -> {ok, [map()]} | {error, term()}.
remove_channels_tx(Conn, WsId, Uid) ->
    ensure_channel_handover_tx(Conn, WsId, Uid),
    Sql = <<
        "WITH subscriptions AS ("
        " UPDATE channel_subscription cs SET status = 0"
        " FROM channel c WHERE cs.channel_id = c.id AND c.workspace_id = $1"
        " AND c.scope = 'workspace' AND cs.user_id = $2 AND cs.status = 1"
        " RETURNING cs.channel_id),"
        " counts AS (UPDATE channel c SET subscriber_count = GREATEST(0, c.subscriber_count - 1),"
        " updated_at = CURRENT_TIMESTAMP FROM subscriptions s WHERE c.id = s.channel_id"
        " RETURNING c.id),"
        " admins AS (DELETE FROM channel_admin ca USING channel c"
        " WHERE ca.channel_id = c.id AND c.workspace_id = $1 AND c.scope = 'workspace'"
        " AND ca.user_id = $2 RETURNING ca.channel_id)"
        " SELECT channel_id, bool_or(admin_removed) AS admin_removed FROM ("
        " SELECT channel_id, false AS admin_removed FROM subscriptions UNION ALL"
        " SELECT channel_id, true AS admin_removed FROM admins) affected"
        " GROUP BY channel_id ORDER BY channel_id"
    >>,
    elib_pg:query(Conn, Sql, [WsId, Uid]).

ensure_channel_handover_tx(Conn, WsId, Uid) ->
    Sql = <<
        "SELECT id, name FROM channel WHERE workspace_id = $1"
        " AND scope = 'workspace' AND creator_uid = $2 AND status = 1 ORDER BY id"
    >>,
    case elib_pg:query(Conn, Sql, [WsId, Uid]) of
        {ok, []} -> ok;
        {ok, Channels} -> throw({abort_tx, {membership_conflict, #{owned_channels => Channels}}});
        {error, Reason} -> throw({abort_tx, Reason})
    end.

-spec disable_group_member_tx(any(), integer()) -> ok | {error, term()}.
disable_group_member_tx(Conn, MemberId) ->
    Sql = <<"UPDATE group_member SET status = 0, updated_at = CURRENT_TIMESTAMP WHERE id = $1">>,
    case elib_pg:execute(Conn, Sql, [MemberId]) of
        {ok, 1} -> ok;
        {ok, _} -> {error, member_not_active};
        {error, Reason} -> {error, Reason}
    end.

%% 退出只撤销目标组织内的资格；包括已归档工作区，防止恢复后重新获得权限。
-spec lock_organization_memberships_tx(any(), integer(), integer()) ->
    {ok, [map()]} | {error, term()}.
lock_organization_memberships_tx(Conn, OrgId, Uid) ->
    Sql = <<
        "SELECT w.id AS workspace_id, w.owner_id FROM workspace w"
        " JOIN workspace_member wm ON wm.workspace_id = w.id"
        " WHERE w.organization_id = $1 AND wm.user_id = $2 AND wm.status = 'active'"
        " ORDER BY w.id FOR UPDATE OF w, wm"
    >>,
    elib_pg:query(Conn, Sql, [OrgId, Uid]).

-spec owned_groups_of_user(any(), integer(), integer()) -> {ok, [map()]} | {error, term()}.
owned_groups_of_user(Conn, WsId, Uid) ->
    Sql = <<
        "SELECT id, title FROM \"group\" WHERE workspace_id = $1"
        " AND scope = 'workspace' AND owner_uid = $2 AND status = 1 ORDER BY id"
    >>,
    elib_pg:query(Conn, Sql, [WsId, Uid]).
