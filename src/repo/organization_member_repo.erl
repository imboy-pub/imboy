-module(organization_member_repo).

-moduledoc "Organization 治理成员关系仓储 —— 与 workspace_member 相互独立。".
%% Organization 治理成员关系。它与 workspace_member 相互独立：
%% Workspace 可以邀请不属于其 Organization 的外部用户。

-export([
    tablename/0,
    find_active/3,
    find_active_tx/4,
    find_active_for_share_tx/4,
    find_for_update_tx/4,
    find_organization_for_share_tx/3,
    find_organization_for_no_key_update_tx/3,
    has_owned_workspace_channels_tx/2,
    active_channel_users_tx/3,
    page_by_organization/4,
    member_workspaces/2,
    upsert_active_tx/5,
    insert_projected_active_tx/3,
    update_role_tx/4,
    remove_tx/3
]).

-spec tablename() -> binary().
tablename() ->
    elib_pg_sql:public_tablename(<<"organization_member">>).

-spec has_owned_workspace_channels_tx(pid(), pos_integer()) -> {ok, boolean()} | {error, term()}.
has_owned_workspace_channels_tx(Conn, Organization) ->
    case
        elib_pg:query(
            Conn,
            <<"SELECT id FROM public.organization WHERE id=$1 FOR NO KEY UPDATE">>,
            [Organization]
        )
    of
        {ok, [_]} -> owned_workspace_channels_tx(Conn, Organization);
        {ok, []} -> {ok, false};
        {error, _} = Error -> Error
    end.

owned_workspace_channels_tx(Conn, Organization) ->
    Sql =
        <<"SELECT EXISTS (SELECT 1 FROM public.workspace w ",
            "JOIN public.channel c ON c.workspace_id=w.id AND c.scope='workspace' ",
            "WHERE w.organization_id=$1 AND c.journal_feed_owned) AS owned">>,
    case elib_pg:query(Conn, Sql, [Organization]) of
        {ok, [#{<<"owned">> := true}]} ->
            {ok, true};
        {ok, [#{<<"owned">> := false}]} ->
            journal_cs_parent_repo:owned_tx(Conn, organization, Organization);
        {error, _} = Error ->
            Error;
        _ ->
            {error, invalid_organization_channel_ownership}
    end.

-spec active_channel_users_tx(pid(), pos_integer(), pos_integer()) ->
    {ok, [map()]} | {error, term()}.
active_channel_users_tx(Conn, Organization, Channel) ->
    Sql =
        <<"SELECT m.user_id FROM public.organization_member m ",
            "JOIN public.channel c ON c.id=$2 WHERE m.organization_id=$1 AND m.status='active' AND (",
            "m.user_id=c.creator_uid OR EXISTS (SELECT 1 FROM public.channel_admin a ",
            "WHERE a.channel_id=c.id AND a.user_id=m.user_id) OR ",
            "EXISTS (SELECT 1 FROM public.channel_subscription s WHERE s.channel_id=c.id AND s.user_id=m.user_id ",
            "AND s.status=1) OR EXISTS (SELECT 1 FROM public.workspace_member w ",
            "WHERE w.workspace_id=c.workspace_id AND w.user_id=m.user_id AND w.status='active') OR ",
            "EXISTS (SELECT 1 FROM public.channel_message p WHERE p.channel_id=c.id AND p.author_id=m.user_id)) ",
            "ORDER BY m.user_id">>,
    elib_pg:query(Conn, Sql, [Organization, Channel]).

-spec find_active(integer(), integer(), binary()) -> {ok, map()} | {error, not_found | term()}.
find_active(OrgId, Uid, Columns) when
    is_integer(OrgId), is_integer(Uid), is_binary(Columns)
->
    find_active_with(fun elib_pg:query/2, OrgId, Uid, Columns).

-spec find_active_tx(any(), integer(), integer(), binary()) ->
    {ok, map()} | {error, not_found | term()}.
find_active_tx(Conn, OrgId, Uid, Columns) when
    is_integer(OrgId), is_integer(Uid), is_binary(Columns)
->
    find_active_with(fun(Sql, Params) -> elib_pg:query(Conn, Sql, Params) end, OrgId, Uid, Columns).

%% @doc 写组织级资源前锁定成员行，使撤权更新等待当前事务结束。
-spec find_active_for_share_tx(any(), integer(), integer(), binary()) ->
    {ok, map()} | {error, not_found | term()}.
find_active_for_share_tx(Conn, OrgId, Uid, Columns) when
    is_integer(OrgId), is_integer(Uid), is_binary(Columns)
->
    find_active_with(
        fun(Sql, Params) -> elib_pg:query(Conn, <<Sql/binary, " FOR SHARE">>, Params) end,
        OrgId,
        Uid,
        Columns
    ).

-spec find_for_update_tx(any(), integer(), integer(), binary()) ->
    {ok, map()} | {error, not_found | term()}.
find_for_update_tx(Conn, OrgId, Uid, Columns) when
    is_integer(OrgId), is_integer(Uid), is_binary(Columns)
->
    Sql =
        <<"SELECT ", Columns/binary, " FROM ", (tablename())/binary,
            " WHERE organization_id = $1 AND user_id = $2 FOR UPDATE">>,
    one_tx(Conn, Sql, [OrgId, Uid]).

%% @doc 读路径以 FOR SHARE 锁住 Organization 行，稳定校验生命周期与主 Owner。
-spec find_organization_for_share_tx(any(), integer(), binary()) ->
    {ok, map()} | {error, not_found | term()}.
find_organization_for_share_tx(Conn, OrgId, Columns) when
    is_integer(OrgId), is_binary(Columns)
->
    Sql = <<"SELECT ", Columns/binary, " FROM organization WHERE id = $1 FOR SHARE">>,
    one_tx(Conn, Sql, [OrgId]).

%% @doc 成员写路径以 FOR NO KEY UPDATE 锁住 Organization 行（与后续 fence 同强度）。
-spec find_organization_for_no_key_update_tx(any(), integer(), binary()) ->
    {ok, map()} | {error, not_found | term()}.
find_organization_for_no_key_update_tx(Conn, OrgId, Columns) when
    is_integer(OrgId), is_binary(Columns)
->
    %% 组织行成员写路径（邀请接受/邀请码加入）之后会进入
    %% fn_organization_channel_member_fence / prepare_change_tx，二者均对该行
    %% 取 FOR NO KEY UPDATE；若这里先取 FOR SHARE 再升级会与并发事务形成
    %% 40P01 锁升级死锁。统一从组织行锁序起点取同强度锁。
    Sql =
        <<"SELECT ", Columns/binary, " FROM organization WHERE id = $1 FOR NO KEY UPDATE">>,
    one_tx(Conn, Sql, [OrgId]).

-spec page_by_organization(integer(), integer(), integer(), binary()) ->
    {ok, map()} | {error, term()}.
page_by_organization(OrgId, Page, Size, Columns) ->
    Tb = tablename(),
    CountSql =
        <<"SELECT COUNT(*) AS count FROM ", Tb/binary,
            " WHERE organization_id = $1 AND status = 'active'">>,
    case elib_pg:one(CountSql, [OrgId]) of
        {ok, #{<<"count">> := Total}} ->
            Offset = (Page - 1) * Size,
            DataSql =
                <<"SELECT ", Columns/binary, " FROM ", Tb/binary, " om", " LEFT JOIN ",
                    (user_repo:tablename())/binary, " u ON u.id = om.user_id",
                    " WHERE om.organization_id = $1 AND om.status = 'active'",
                    " ORDER BY CASE om.role WHEN 'owner' THEN 1 WHEN 'admin' THEN 2 ELSE 3 END,",
                    " om.joined_at ASC, om.user_id ASC LIMIT $2 OFFSET $3">>,
            case elib_pg:query(DataSql, [OrgId, Size, Offset]) of
                {ok, Items} ->
                    TotalPage =
                        case Total of
                            0 -> 0;
                            _ -> ((Total - 1) div Size) + 1
                        end,
                    {ok, #{
                        list => Items,
                        page => Page,
                        size => Size,
                        total => Total,
                        total_page => TotalPage
                    }};
                {error, Reason} ->
                    {error, Reason}
            end;
        {error, Reason} ->
            {error, Reason};
        Other ->
            {error, {unexpected_count_result, Other}}
    end.

%% @doc 一批成员在该 Organization 内的**有权 Workspace**（计划 §5.2：成员详情
%% 必须含有权 Workspace 信息）。
%%
%% 判定口径：workspace_member.status='active' ∧ workspace.status='active'
%% ∧ workspace.organization_id = 目标 Org（跨 Org 的 Workspace 授权不算数——
%% 本接口回答的是"在本企业内有权的工作区"）。
%% 一次查完整页（user_id = ANY($1)），不在上层做 N+1；返回按 user_id 分组的
%% 列表，缺省空列表。
-spec member_workspaces(integer(), [integer()]) ->
    {ok, #{integer() => [map()]}} | {error, term()}.
member_workspaces(_OrgId, []) ->
    {ok, #{}};
member_workspaces(OrgId, UserIds) when is_integer(OrgId), OrgId > 0 ->
    Sql =
        <<"SELECT wm.user_id, w.id, w.name FROM ", (workspace_member_tablename())/binary,
            " wm JOIN ", (workspace_tablename())/binary, " w ON w.id = wm.workspace_id",
            " WHERE wm.user_id = ANY($1::bigint[]) AND wm.status = 'active'",
            " AND w.status = 'active' AND w.organization_id = $2", " ORDER BY w.id ASC">>,
    case elib_pg:query(Sql, [UserIds, OrgId]) of
        {ok, Rows} ->
            {ok, grouping_workspaces(Rows)};
        {error, Reason} ->
            {error, Reason}
    end.

-spec grouping_workspaces([map()]) -> #{integer() => [map()]}.
grouping_workspaces(Rows) ->
    Reversed =
        lists:foldl(
            fun(Row, Acc) ->
                Uid = maps:get(<<"user_id">>, Row),
                Item = #{
                    <<"id">> => maps:get(<<"id">>, Row), <<"name">> => maps:get(<<"name">>, Row)
                },
                Acc#{Uid => [Item | maps:get(Uid, Acc, [])]}
            end,
            #{},
            Rows
        ),
    %% SQL 已按 w.id ASC 返回，foldl 前插后每组成员是倒序——这里恢复升序，
    %% 让出站顺序与 SQL 一致（前端按 workspace id 升序展示，稳定可断言）。
    maps:map(fun(_Uid, Items) -> lists:reverse(Items) end, Reversed).

-spec workspace_member_tablename() -> binary().
workspace_member_tablename() ->
    elib_pg_sql:public_tablename(<<"workspace_member">>).

-spec workspace_tablename() -> binary().
workspace_tablename() ->
    elib_pg_sql:public_tablename(<<"workspace">>).

%% @doc 幂等邀请或恢复。active 同角色不写库；active 异角色交给角色接口处理。
-spec upsert_active_tx(any(), integer(), integer(), binary(), integer() | null) ->
    {ok, changed | unchanged | role_conflict, map()} | {error, term()}.
upsert_active_tx(Conn, OrgId, Uid, Role, InvitedBy) ->
    ok = msg_journal_organization_member_revision:prepare_change_tx(Conn, OrgId, Uid),
    case find_for_update_tx(Conn, OrgId, Uid, <<"role,status">>) of
        {ok, #{<<"status">> := <<"active">>, <<"role">> := Role}} ->
            {ok, unchanged, #{}};
        {ok, #{<<"status">> := <<"active">>}} ->
            {ok, role_conflict, #{}};
        {ok, _Removed} ->
            activate_tx(Conn, OrgId, Uid, Role, InvitedBy);
        {error, not_found} ->
            activate_tx(Conn, OrgId, Uid, Role, InvitedBy);
        {error, Reason} ->
            {error, Reason}
    end.

%% @doc 本地角色变更（管理端角色调整接口）。D-05 写点 #1：本地决定一律挂
%% `role_source_kind='local', role_source_id=NULL`（防复活不变量——若只写
%% role 而留 NULL 归属，下一拍目录同步可把本地撤销的 admin 重新授回）。
-spec update_role_tx(any(), integer(), integer(), binary()) -> ok | {error, term()}.
update_role_tx(Conn, OrgId, Uid, Role) ->
    ok = msg_journal_organization_member_revision:prepare_change_tx(Conn, OrgId, Uid),
    Sql =
        <<"UPDATE ", (tablename())/binary,
            " SET role = $1, role_source_kind = 'local', role_source_id = NULL,"
            " updated_at = CURRENT_TIMESTAMP",
            " WHERE organization_id = $2 AND user_id = $3 AND status = 'active'"
            " AND role <> 'owner'">>,
    execute_one(Conn, Sql, [Role, OrgId, Uid]).

-spec remove_tx(any(), integer(), integer()) -> ok | {error, term()}.
remove_tx(Conn, OrgId, Uid) ->
    ok = msg_journal_organization_member_revision:prepare_change_tx(Conn, OrgId, Uid),
    Sql =
        <<"UPDATE ", (tablename())/binary,
            " SET status = 'removed', updated_at = CURRENT_TIMESTAMP",
            " WHERE organization_id = $1 AND user_id = $2 AND status = 'active'">>,
    execute_one(Conn, Sql, [OrgId, Uid]).

-spec find_active_with(fun((binary(), list()) -> term()), integer(), integer(), binary()) ->
    {ok, map()} | {error, not_found | term()}.
find_active_with(Query, OrgId, Uid, Columns) ->
    Sql =
        <<"SELECT ", Columns/binary, " FROM ", (tablename())/binary,
            " WHERE organization_id = $1 AND user_id = $2 AND status = 'active' LIMIT 1">>,
    case Query(Sql, [OrgId, Uid]) of
        {ok, [Row | _]} -> {ok, Row};
        {ok, []} -> {error, not_found};
        {error, Reason} -> {error, Reason}
    end.

-spec activate_tx(any(), integer(), integer(), binary(), integer() | null) ->
    {ok, changed, map()} | {error, term()}.
activate_tx(Conn, OrgId, Uid, Role, InvitedBy) ->
    %% D-05 写点 #2（邀请/恢复）：本地治理写入挂 local 归属；owner 行豁免
    %% （(NULL,NULL) —— 00000113 触发器与 owner 写点同口径）。
    Sql =
        <<"INSERT INTO ", (tablename())/binary,
            " (organization_id,user_id,role,invited_by,joined_at,status,role_source_kind,"
            " role_source_id,created_at,updated_at)",
            " VALUES ($1,$2,$3,$4,CURRENT_TIMESTAMP,'active',"
            " CASE WHEN $3::text = 'owner' THEN NULL ELSE 'local' END,NULL,"
            " CURRENT_TIMESTAMP,CURRENT_TIMESTAMP)",
            " ON CONFLICT (organization_id,user_id) DO UPDATE SET",
            " role = EXCLUDED.role, invited_by = EXCLUDED.invited_by,",
            " joined_at = EXCLUDED.joined_at, status = 'active', updated_at = EXCLUDED.updated_at,",
            " role_source_kind = CASE WHEN EXCLUDED.role = 'owner' THEN NULL ELSE 'local' END,",
            " role_source_id = NULL">>,
    case elib_pg:execute(Conn, Sql, [OrgId, Uid, Role, InvitedBy]) of
        {ok, 1} -> {ok, changed, #{}};
        {error, Reason} -> {error, Reason};
        Other -> {error, {unexpected_write_result, Other}}
    end.

%% @doc 目录投影的首次建行/恢复行（D-05 写点 #4 的成员行半边）。
%% 归属必须保持 (NULL,NULL)：OA 建出的 member 行不属于本地治理，后续
%% role=admin 的授予必须能把它升为 admin（local 归属会永久阻断，见
%% 防复活不变量）；既有行的 role/归属一律不动，角色变化由 grant/revoke 收敛。
-spec insert_projected_active_tx(any(), integer(), integer()) -> ok | {error, term()}.
insert_projected_active_tx(Conn, OrgId, Uid) ->
    ok = msg_journal_organization_member_revision:prepare_change_tx(Conn, OrgId, Uid),
    Sql =
        <<"INSERT INTO ", (tablename())/binary,
            " (organization_id,user_id,role,joined_at,status,created_at,updated_at)",
            " VALUES ($1,$2,'member',CURRENT_TIMESTAMP,'active',CURRENT_TIMESTAMP,CURRENT_TIMESTAMP)",
            " ON CONFLICT (organization_id,user_id) DO UPDATE SET",
            " status = 'active', updated_at = CURRENT_TIMESTAMP", " WHERE ", (tablename())/binary,
            ".role <> 'owner'">>,
    case elib_pg:execute(Conn, Sql, [OrgId, Uid]) of
        {ok, _} -> ok;
        {error, Reason} -> {error, Reason}
    end.

-spec one_tx(any(), binary(), list()) -> {ok, map()} | {error, not_found | term()}.
one_tx(Conn, Sql, Params) ->
    case elib_pg:query(Conn, Sql, Params) of
        {ok, [Row | _]} -> {ok, Row};
        {ok, []} -> {error, not_found};
        {error, Reason} -> {error, Reason}
    end.

-spec execute_one(any(), binary(), list()) -> ok | {error, term()}.
execute_one(Conn, Sql, Params) ->
    case elib_pg:execute(Conn, Sql, Params) of
        {ok, 1} -> ok;
        {ok, _} -> {error, member_not_active};
        {error, Reason} -> {error, Reason}
    end.
