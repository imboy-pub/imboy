%%% @doc Organization member role attribution + multi-source admin grant ledger
%%% （OA Zero-Touch V2 / P06；DECISIONS D-05/D-16）。
%%%
%%% 事实模型：
%%%  * `organization_member.role` 是**有效角色**（权限判定唯一事实源）；
%%%  * `role_source_kind/role_source_id` 是该有效角色的**归属投影**：
%%%    `('local',NULL)`=本地治理决定（防 OA 复活），
%%%    `('application'|'integration_system',SourceId)`=某一目录来源授予，
%%%    `(NULL,NULL)`=尚未归属的普通 member / owner 行（迁移兼容形态）；
%%%  * `organization_member_role_grant` 是**多来源授权事实账本**（append-only；
%%%    本地决定从不入账）。活跃行部分唯一，撤销=打 revoked_at。
%%%
%%% 规则（冻结原文见 DECISIONS D-05）：
%%%  * 授予=upsert 活跃 grant + **仅当** role='member' 且归属 NULL/来源形时
%%%    升 admin 并归属本源；已 admin→仅记账；本地归属一律不动；
%%%  * 撤销（离职投影 removed / 来源撤回）=撤本源 grant + **仅当归属=本源**：
%%%    有其他活跃 grant → 归属转移到 (granted_at, source_kind, source_id) 升序
%%%    最早者；无 → role='member' 且归属置 NULL（可被未来来源重授）；
%%%  * 恢复任职=rederive：仅 role='member' 且归属 NULL/来源形时由活跃 grant
%%%    重导出 admin；local 归属保持；
%%%  * Owner 行永不动：所有 member 侧 UPDATE 均带 `role<>'owner'`（或
%%%    role='member'/'admin' 精确谓词）；归属匹配才写（CAS）。
%%%
%%% 并发：调用方必须已持有组织行锁（sync/provision/consume 均为
%%% `enterprise_directory_source_repo:lock_source_tx/2` 的 org FOR NO KEY UPDATE
%%% 窗口）；本模块再以 member 行 FOR UPDATE + grant 部分唯一索引 + CAS 收敛。
-module(organization_member_role_repo).

-export([grant_tx/6, revoke_tx/6, rederive_tx/3, effective_tx/3, active_grants_tx/3]).
-export([revoke_source_tx/5]).

-define(KINDS, [<<"application">>, <<"integration_system">>]).

%%%===================================================================
%%% API
%%%===================================================================

%% @doc 授予某来源的 admin（幂等：活跃 grant 已存在则不重写 granted_at）。
%% 返回 {ok, granted | noop} —— noop=行不可动（owner/本地归属/已 admin）。
-spec grant_tx(any(), integer(), integer(), binary(), integer(), integer() | null) ->
    {ok, granted | noop} | {error, term()}.
grant_tx(Conn, OrgId, UserId, SourceKind, SourceId, GrantedBy) ->
    with_source(SourceKind, SourceId, fun(Kind, Sid) ->
        case upsert_grant(Conn, OrgId, UserId, Kind, Sid, GrantedBy) of
            ok -> promote(Conn, OrgId, UserId, Kind, Sid);
            {error, _} = Error -> Error
        end
    end).

%% @doc 撤销某来源的 admin grant（幂等）。仅当有效角色归属=本源时才降级/
%% 转移；不动 local 归属、不动 owner 行。
%% 返回 {ok, noop | transferred | demoted}。
-spec revoke_tx(any(), integer(), integer(), binary(), integer(), binary() | null) ->
    {ok, noop | transferred | demoted} | {error, term()}.
revoke_tx(Conn, OrgId, UserId, SourceKind, SourceId, Reason) ->
    with_source(SourceKind, SourceId, fun(Kind, Sid) ->
        case revoke_grant(Conn, OrgId, UserId, Kind, Sid, Reason) of
            {ok, 0} ->
                {ok, noop};
            {ok, _} ->
                demote_or_transfer(Conn, OrgId, UserId, Kind, Sid);
            {error, _} = Error ->
                Error
        end
    end).

%% @doc 由活跃 grant 重导出有效角色（恢复任职/来源恢复后调用）。local 归属
%% 与已有 admin 一律保持；无活跃 grant 不动。
-spec rederive_tx(any(), integer(), integer()) -> {ok, noop | granted} | {error, term()}.
rederive_tx(Conn, OrgId, UserId) ->
    case lock_member(Conn, OrgId, UserId) of
        {ok, #{<<"role">> := <<"member">>} = Member} ->
            case maps:get(<<"role_source_kind">>, Member, null) of
                <<"local">> ->
                    {ok, noop};
                _ ->
                    case next_grant(Conn, OrgId, UserId) of
                        {ok, Kind, Sid} -> promote(Conn, OrgId, UserId, Kind, Sid);
                        none -> {ok, noop}
                    end
            end;
        {ok, _} ->
            {ok, noop};
        {error, not_found} ->
            {ok, noop};
        {error, _} = Error ->
            Error
    end.

%% @doc 读有效角色与归属（测试/诊断入口；不加锁）。
-spec effective_tx(any(), integer(), integer()) ->
    {ok, map()} | {error, not_found | term()}.
effective_tx(Conn, OrgId, UserId) ->
    member_row_result(
        elib_pg:query(
            Conn,
            <<
                "SELECT role, role_source_kind, role_source_id, status"
                " FROM organization_member WHERE organization_id=$1 AND user_id=$2"
            >>,
            [OrgId, UserId]
        )
    ).

%% @doc 活跃 grant 列表（测试/诊断入口；按转移排序键升序）。
-spec active_grants_tx(any(), integer(), integer()) -> {ok, [map()]} | {error, term()}.
active_grants_tx(Conn, OrgId, UserId) ->
    elib_pg:query(
        Conn,
        <<
            "SELECT source_kind, source_id, role, granted_at FROM organization_member_role_grant"
            " WHERE organization_id=$1 AND user_id=$2 AND revoked_at IS NULL"
            " ORDER BY granted_at ASC, source_kind ASC, source_id ASC"
        >>,
        [OrgId, UserId]
    ).

%% @doc 来源停用/撤销：撤该来源在本组织的**全部**活跃 grant，并逐成员按
%% 其余活跃 grant 转移/降级（owner 行与 local 归属不动）。D-05「来源停用=
%% 撤本源 grant」的批量入口（绑定 disable/revoke、系统停用）。
%% 返回 {ok, AffectedMemberCount}。
-spec revoke_source_tx(any(), integer(), binary(), integer(), binary()) ->
    {ok, non_neg_integer()} | {error, term()}.
revoke_source_tx(Conn, OrgId, SourceKind, SourceId, Reason) ->
    with_source(SourceKind, SourceId, fun(Kind, Sid) ->
        case revoke_all_grants(Conn, OrgId, Kind, Sid, Reason) of
            {ok, UserIds} ->
                rederive_revoked(Conn, OrgId, Kind, Sid, UserIds);
            {error, _} = Error ->
                Error
        end
    end).

%%%===================================================================
%%% Internal — 账本
%%%===================================================================

with_source(SourceKind, SourceId, Fun) when
    is_integer(SourceId), SourceId > 0, is_binary(SourceKind)
->
    case lists:member(SourceKind, ?KINDS) of
        true -> Fun(SourceKind, SourceId);
        false -> {error, invalid_source}
    end;
with_source(_, _, _) ->
    {error, invalid_source}.

%% 活跃 grant upsert：已存在则保持首次 granted_at（转移排序键稳定）。
upsert_grant(Conn, OrgId, UserId, Kind, Sid, GrantedBy) ->
    case
        elib_pg:execute(
            Conn,
            <<
                "INSERT INTO organization_member_role_grant"
                " (organization_id,user_id,role,source_kind,source_id,granted_by)"
                " VALUES ($1,$2,'admin',$3,$4,$5)"
                " ON CONFLICT (organization_id,user_id,source_kind,source_id)"
                " WHERE revoked_at IS NULL DO UPDATE SET role='admin'"
            >>,
            [OrgId, UserId, Kind, Sid, GrantedBy]
        )
    of
        {ok, _} -> ok;
        {error, Reason} -> {error, Reason}
    end.

revoke_grant(Conn, OrgId, UserId, Kind, Sid, Reason) ->
    Params = [OrgId, UserId, Kind, Sid] ++ [Reason],
    elib_pg:execute(
        Conn,
        <<
            "UPDATE organization_member_role_grant"
            " SET revoked_at=clock_timestamp(), revoked_reason=$5"
            " WHERE organization_id=$1 AND user_id=$2 AND source_kind=$3 AND source_id=$4"
            " AND revoked_at IS NULL"
        >>,
        Params
    ).

revoke_all_grants(Conn, OrgId, Kind, Sid, Reason) ->
    case
        elib_pg:query(
            Conn,
            <<
                "UPDATE organization_member_role_grant"
                " SET revoked_at=clock_timestamp(), revoked_reason=$4"
                " WHERE organization_id=$1 AND source_kind=$2 AND source_id=$3"
                " AND revoked_at IS NULL"
                " RETURNING user_id"
            >>,
            [OrgId, Kind, Sid, Reason]
        )
    of
        {ok, Rows} ->
            {ok, lists:usort([maps:get(<<"user_id">>, Row) || Row <- Rows])};
        {error, Reason2} ->
            {error, Reason2}
    end.

%% 逐成员转移/降级；owner 行与本地归属由 demote_or_transfer 的 CAS 保护。
rederive_revoked(Conn, OrgId, Kind, Sid, UserIds) ->
    lists:foldl(
        fun
            (_Uid, {error, _} = Error) ->
                Error;
            (Uid, {ok, Count}) ->
                case demote_or_transfer(Conn, OrgId, Uid, Kind, Sid) of
                    {ok, _} -> {ok, Count + 1};
                    {error, _} = Error -> Error
                end
        end,
        {ok, 0},
        UserIds
    ).

%%%===================================================================
%%% Internal — 有效角色投影（CAS）
%%%===================================================================

%% 升 admin：仅 member 且归属 NULL/来源形；否则仅记账（noop）。
promote(Conn, OrgId, UserId, Kind, Sid) ->
    ok = msg_journal_organization_member_revision:prepare_change_tx(Conn, OrgId, UserId),
    case
        elib_pg:execute(
            Conn,
            <<
                "UPDATE organization_member"
                " SET role='admin', role_source_kind=$3, role_source_id=$4,"
                " updated_at=CURRENT_TIMESTAMP"
                " WHERE organization_id=$1 AND user_id=$2 AND status='active'"
                " AND role='member'"
                " AND (role_source_kind IS NULL OR role_source_kind<>'local')"
            >>,
            [OrgId, UserId, Kind, Sid]
        )
    of
        {ok, 1} -> {ok, granted};
        {ok, _} -> {ok, noop};
        {error, Reason} -> {error, Reason}
    end.

demote_or_transfer(Conn, OrgId, UserId, Kind, Sid) ->
    case lock_member(Conn, OrgId, UserId) of
        {ok, #{<<"role">> := <<"owner">>}} ->
            {ok, noop};
        {ok, #{<<"role">> := <<"admin">>} = Member} ->
            case
                {
                    maps:get(<<"role_source_kind">>, Member, null),
                    maps:get(<<"role_source_id">>, Member, null)
                }
            of
                {Kind, Sid} ->
                    case next_grant(Conn, OrgId, UserId) of
                        {ok, NextKind, NextId} ->
                            retarget(Conn, OrgId, UserId, Kind, Sid, NextKind, NextId);
                        none ->
                            demote(Conn, OrgId, UserId, Kind, Sid);
                        {error, _} = Error ->
                            Error
                    end;
                _ ->
                    {ok, noop}
            end;
        {ok, _} ->
            {ok, noop};
        {error, not_found} ->
            {ok, noop};
        {error, _} = Error ->
            Error
    end.

retarget(Conn, OrgId, UserId, OldKind, OldId, NewKind, NewId) ->
    case
        elib_pg:execute(
            Conn,
            <<
                "UPDATE organization_member"
                " SET role_source_kind=$3, role_source_id=$4, updated_at=CURRENT_TIMESTAMP"
                " WHERE organization_id=$1 AND user_id=$2 AND role='admin'"
                " AND role_source_kind=$5 AND role_source_id=$6"
            >>,
            [OrgId, UserId, NewKind, NewId, OldKind, OldId]
        )
    of
        {ok, 1} -> {ok, transferred};
        {ok, _} -> {ok, noop};
        {error, Reason} -> {error, Reason}
    end.

%% 无剩余 grant：降回 member 且归属置 NULL（未来来源可再授；本地降级路径
%% 才写 'local'，见 D-05 防复活不变量）。
demote(Conn, OrgId, UserId, Kind, Sid) ->
    ok = msg_journal_organization_member_revision:prepare_change_tx(Conn, OrgId, UserId),
    case
        elib_pg:execute(
            Conn,
            <<
                "UPDATE organization_member"
                " SET role='member', role_source_kind=NULL, role_source_id=NULL,"
                " updated_at=CURRENT_TIMESTAMP"
                " WHERE organization_id=$1 AND user_id=$2 AND role='admin'"
                " AND role_source_kind=$3 AND role_source_id=$4"
            >>,
            [OrgId, UserId, Kind, Sid]
        )
    of
        {ok, 1} -> {ok, demoted};
        {ok, _} -> {ok, noop};
        {error, Reason} -> {error, Reason}
    end.

%%%===================================================================
%%% Internal — 查询
%%%===================================================================

lock_member(Conn, OrgId, UserId) ->
    member_row_result(
        elib_pg:query(
            Conn,
            <<
                "SELECT role, role_source_kind, role_source_id, status"
                " FROM organization_member WHERE organization_id=$1 AND user_id=$2 FOR UPDATE"
            >>,
            [OrgId, UserId]
        )
    ).

member_row_result({ok, [Row | _]}) -> {ok, Row};
member_row_result({ok, []}) -> {error, not_found};
member_row_result({error, Reason}) -> {error, Reason}.

next_grant(Conn, OrgId, UserId) ->
    case
        elib_pg:query(
            Conn,
            <<
                "SELECT source_kind, source_id FROM organization_member_role_grant"
                " WHERE organization_id=$1 AND user_id=$2 AND revoked_at IS NULL"
                " ORDER BY granted_at ASC, source_kind ASC, source_id ASC LIMIT 1"
            >>,
            [OrgId, UserId]
        )
    of
        {ok, [Row | _]} ->
            {ok, maps:get(<<"source_kind">>, Row), maps:get(<<"source_id">>, Row)};
        {ok, []} ->
            none;
        {error, Reason} ->
            {error, Reason}
    end.
