-module(enterprise_group_source_grant_repo).

-moduledoc "企业群来源授权仓储层（T04 群来源归属）。".
%%%
% enterprise_group_source_grant_repo 是企业群 **来源授权** 仓储
% （表由 migration 00000380 建立；对齐 enterprise_group_origin 00000140 纪律：
% 行禁止物理删除，撤权走 status='revoked' 软撤）。
%
% 授权三态：
%   creator —— 建群同事务写入（每群每来源至多一行，uq_egsg 兜底）；
%   manage  —— 显式管理授权（含读）；
%   send    —— 发信授权（消费方为系统消息白名单，本 repo 只供原语）。
%
% 撤权即时生效语义：can_manage_tx / can_read_tx / page_by_source_tx 恒在
% 调用方事务内现查 status='active'，无任何缓存通道——revoke_tx 提交后，
% 后续请求事务即刻不可见授权。
%
% 域口径（C0 决策 D-T04-1）：本 repo 的判定原语只服务 integration_system
% （ibs_）域收紧；application（ib_int_）域行为保持现状（origin 表判定不变），
% 不在本 repo 内做 App 域判定。
%%%

-export([
    tablename/0,
    register_creator_tx/6,
    grant_tx/7,
    revoke_tx/5,
    can_manage_tx/5,
    can_read_tx/5,
    page_by_source_tx/6
]).

-include_lib("epgsql/include/epgsql.hrl").

-define(COLUMNS, <<
    "group_id, organization_id, workspace_id, source_kind, source_id, grant_kind,"
    " status, revoked_at, created_at, updated_at"
>>).

-define(MANAGE_KINDS, <<"('creator'::text, 'manage'::text)">>).

%% ===================================================================
%% API functions
%% ===================================================================

-spec tablename() -> binary().
tablename() ->
    elib_pg_sql:public_tablename(<<"enterprise_group_source_grant">>).

%% @doc 事务内登记 creator 行（INT-04 建群同事务；每群每来源至多一行）。
%% SourceKind = <<"application">> | <<"integration_system">>。
%% 重复登记同一 (group_id, source_kind, source_id, creator) → {error, already_exists}
%%（uq_egsg 冲突归一；建群每群只发生一次，属程序错误防御）。
-spec register_creator_tx(any(), pos_integer(), integer(), integer(), binary(), pos_integer()) ->
    {ok, map()} | {error, already_exists | term()}.
register_creator_tx(Conn, GroupId, OrgId, WsId, SourceKind, SourceId) when
    is_integer(GroupId),
    GroupId > 0,
    is_integer(OrgId),
    is_integer(WsId),
    is_binary(SourceKind),
    is_integer(SourceId)
->
    Sql =
        <<"INSERT INTO ", (tablename())/binary,
            " (group_id, organization_id, workspace_id, source_kind, source_id,"
            " grant_kind, status, created_at)",
            " VALUES ($1, $2, $3, $4, $5, 'creator', 'active', NOW())", " RETURNING ",
            ?COLUMNS/binary>>,
    case elib_pg:query(Conn, Sql, [GroupId, OrgId, WsId, SourceKind, SourceId]) of
        {ok, [Row | _]} ->
            {ok, Row};
        {ok, []} ->
            {error, insert_empty_result};
        {error, #error{code = <<"23505">>}} ->
            {error, already_exists};
        {error, Reason} ->
            {error, Reason}
    end.

%% @doc 事务内显式授权（幂等 upsert）：
%%   * 无行 → INSERT active（created）；
%%   * 已有 active 行 → 不改行（already_active）；
%%   * 已有 revoked 行 → 置回 active、清 revoked_at（reactivated）。
%% GrantKind = <<"manage">> | <<"send">>（creator 行只经 register_creator_tx 写入，
%% 本原语禁止伪造 creator——错误入参归一 invalid_grant_kind）。
-spec grant_tx(any(), pos_integer(), integer(), integer(), binary(), pos_integer(), binary()) ->
    {ok, created | already_active | reactivated} | {error, invalid_grant_kind | term()}.
grant_tx(Conn, GroupId, OrgId, WsId, SourceKind, SourceId, GrantKind) when
    is_integer(GroupId),
    GroupId > 0,
    is_integer(OrgId),
    is_integer(WsId),
    is_binary(SourceKind),
    is_integer(SourceId),
    is_binary(GrantKind)
->
    case GrantKind of
        <<"creator">> ->
            {error, invalid_grant_kind};
        <<"manage">> ->
            grant_upsert(Conn, GroupId, OrgId, WsId, SourceKind, SourceId, GrantKind);
        <<"send">> ->
            grant_upsert(Conn, GroupId, OrgId, WsId, SourceKind, SourceId, GrantKind);
        _ ->
            {error, invalid_grant_kind}
    end.

grant_upsert(Conn, GroupId, OrgId, WsId, SourceKind, SourceId, GrantKind) ->
    Sql =
        <<"INSERT INTO ", (tablename())/binary,
            " (group_id, organization_id, workspace_id, source_kind, source_id,"
            " grant_kind, status, created_at)", " VALUES ($1, $2, $3, $4, $5, $6, 'active', NOW())",
            " ON CONFLICT (group_id, source_kind, source_id, grant_kind) DO UPDATE",
            " SET status = 'active', revoked_at = NULL, updated_at = NOW()", " WHERE ",
            (tablename())/binary, ".status <> 'active'", " RETURNING ", ?COLUMNS/binary>>,
    case elib_pg:query(Conn, Sql, [GroupId, OrgId, WsId, SourceKind, SourceId, GrantKind]) of
        {ok, [Row | _]} ->
            case maps:get(<<"status">>, Row) of
                <<"active">> ->
                    %% RETURNING 行不区分 insert 与 update：以 updated_at 是否为
                    %% null 归一——首插行 updated_at 恒 null，恢复行必非 null。
                    case maps:get(<<"updated_at">>, Row) of
                        null -> {ok, created};
                        _ -> {ok, reactivated}
                    end;
                _ ->
                    {error, grant_state_unexpected}
            end;
        {ok, []} ->
            {ok, already_active};
        {error, Reason} ->
            {error, Reason}
    end.

%% @doc 事务内撤销授权（幂等）：active → revoked（revoked_at=NOW()）；
%% 已 revoked → 不改行。返回 {ok, revoked | already_revoked}。
%% 本原语可撤 creator/manage/send 任一行（撤 creator 即失去建群归因判定，
%% 与撤权即时生效语义一致）。
-spec revoke_tx(any(), pos_integer(), binary(), pos_integer(), binary()) ->
    {ok, revoked | already_revoked} | {error, term()}.
revoke_tx(Conn, GroupId, SourceKind, SourceId, GrantKind) when
    is_integer(GroupId),
    GroupId > 0,
    is_binary(SourceKind),
    is_integer(SourceId),
    is_binary(GrantKind)
->
    Sql =
        <<"UPDATE ", (tablename())/binary,
            " SET status = 'revoked', revoked_at = NOW(), updated_at = NOW()",
            " WHERE group_id = $1 AND source_kind = $2 AND source_id = $3"
            " AND grant_kind = $4 AND status = 'active'", " RETURNING group_id">>,
    case elib_pg:query(Conn, Sql, [GroupId, SourceKind, SourceId, GrantKind]) of
        {ok, [_ | _]} ->
            {ok, revoked};
        {ok, []} ->
            {ok, already_revoked};
        {error, Reason} ->
            {error, Reason}
    end.

%% @doc 管理权判定（现查 status='active'）：creator 或 manage 任一 active 行
%% 即 true。OrgId 必须同行钉死（跨 org 隔离）。撤权提交后下一事务即 false。
-spec can_manage_tx(any(), pos_integer(), integer(), binary(), pos_integer()) ->
    {ok, boolean()} | {error, term()}.
can_manage_tx(Conn, GroupId, OrgId, SourceKind, SourceId) ->
    can_tx(Conn, GroupId, OrgId, SourceKind, SourceId, ?MANAGE_KINDS).

%% @doc 读权判定（现查 status='active'）：creator 或 manage 任一 active 行
%% 即 true（读权与管理权同域：T06 INT-18/27 消费；send 不含读权）。
-spec can_read_tx(any(), pos_integer(), integer(), binary(), pos_integer()) ->
    {ok, boolean()} | {error, term()}.
can_read_tx(Conn, GroupId, OrgId, SourceKind, SourceId) ->
    can_tx(Conn, GroupId, OrgId, SourceKind, SourceId, ?MANAGE_KINDS).

can_tx(Conn, GroupId, OrgId, SourceKind, SourceId, Kinds) when
    is_integer(GroupId),
    GroupId > 0,
    is_integer(OrgId),
    is_binary(SourceKind),
    is_integer(SourceId)
->
    Sql =
        <<"SELECT EXISTS (SELECT 1 FROM ", (tablename())/binary,
            " WHERE group_id = $1 AND organization_id = $2 AND source_kind = $3"
            " AND source_id = $4 AND grant_kind IN ", Kinds/binary,
            " AND status = 'active') AS allowed">>,
    case elib_pg:query(Conn, Sql, [GroupId, OrgId, SourceKind, SourceId]) of
        {ok, [Row | _]} ->
            {ok, maps:get(<<"allowed">>, Row)};
        {ok, []} ->
            {ok, false};
        {error, Reason} ->
            {error, Reason}
    end.

%% @doc 来源作用域行集分页（T06 INT-26 系统行集原语）：本 (org, source) 名下
%% creator|manage 授权行（现查 active）join 群/ws active，keyset 与
%% enterprise_group_repo:internal_signature_page_tx 同形
%%（Pivot = undefined | {CreatedAt, Id}；返回行键同 group_view）。
-spec page_by_source_tx(any(), integer(), binary(), pos_integer(), term(), pos_integer()) ->
    {ok, [map()]} | {error, term()}.
page_by_source_tx(Conn, OrgId, SourceKind, SourceId, Pivot, Limit) when
    is_integer(OrgId), is_binary(SourceKind), is_integer(SourceId), is_integer(Limit)
->
    {Keyset, Params} =
        case Pivot of
            undefined -> {<<>>, []};
            {Created, Id} -> {<<" AND (g.created_at,g.id)<($4,$5)">>, [Created, Id]}
        end,
    LimitPh = integer_to_binary(4 + length(Params)),
    Sql = <<
        "SELECT g.id,g.workspace_id,g.title,g.member_count,g.status,g.created_at "
        "FROM public.\"group\" g "
        "JOIN ",
        (tablename())/binary,
        " o ON o.group_id=g.id "
        "AND o.organization_id=$1 AND o.source_kind=$2 AND o.source_id=$3 "
        "AND o.grant_kind IN ",
        ?MANAGE_KINDS/binary,
        " AND o.status='active' "
        "JOIN public.workspace w ON w.id=g.workspace_id "
        "AND w.organization_id=$1 AND w.status='active' "
        "WHERE g.scope='workspace' AND g.status=1",
        Keyset/binary,
        " ORDER BY g.created_at DESC,g.id DESC LIMIT $",
        LimitPh/binary
    >>,
    elib_pg:query(Conn, Sql, [OrgId, SourceKind, SourceId] ++ Params ++ [Limit]);
page_by_source_tx(_Conn, _OrgId, _SourceKind, _SourceId, _Pivot, _Limit) ->
    {error, invalid_page_args}.
