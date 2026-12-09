%%% @doc enterprise_directory_pending_link 仓储（OA Zero-Touch V2 / P06；
%%% DECISIONS D-17）。
%%%
%%% C 态（员工手机号已有 IMBoy 账号但 person 未 claim）的配对账本：
%%% OA 仅**备料**（ext_id ↔ user 断言，零授权效力），由员工本人短信登录
%%% 成功收尾的旁路事务消费成真实 claim + 投影。
%%%
%%% 并发/刷新纪律（D-17 C1/第 9 条）：
%%%  * 活跃行部分唯一：`(source_kind,source_id,external_user_id)` 与
%%%    `(source_kind,source_id,user_id)` 各一条（WHERE consumed_at IS NULL）；
%%%  * 重复 provision 一律原地刷新（续期 expires_at / 改 mobile_canonical），
%%%    禁 DELETE+INSERT（活跃唯一约束下会造窗口）；
%%%  * 消费以 `UPDATE ... WHERE consumed_at IS NULL` 行数作 CAS 门。
-module(enterprise_directory_pending_link_repo).

-export([
    upsert_tx/6,
    active_for_user_tx/2,
    lock_active_tx/2,
    mark_consumed_tx/2,
    membership_orgs_tx/4
]).

%% @doc 写入/刷新一条活跃配对（C 态 provision 调用；事务内）。
%% 先按 (source,user) 刷新（同人换 external_id 时重钉），否则按
%% (source,external_id) 插入/更新。expires_at 每次刷新为 now+30d。
-spec upsert_tx(any(), binary(), integer(), binary(), integer(), binary()) ->
    ok | {error, term()}.
upsert_tx(Conn, SourceKind, SourceId, ExternalId, UserId, MobileCanonical) ->
    RefreshSql =
        <<
            "UPDATE enterprise_directory_pending_link"
            " SET external_user_id=$4, mobile_canonical=$5,"
            " expires_at=clock_timestamp() + interval '30 days'"
            " WHERE source_kind=$1 AND source_id=$2 AND user_id=$3"
            " AND consumed_at IS NULL"
        >>,
    case
        elib_pg:execute(Conn, RefreshSql, [
            SourceKind, SourceId, UserId, ExternalId, MobileCanonical
        ])
    of
        {ok, 0} ->
            InsertSql =
                <<
                    "INSERT INTO enterprise_directory_pending_link"
                    " (source_kind,source_id,external_user_id,user_id,mobile_canonical,expires_at)"
                    " VALUES ($1,$2,$3,$4,$5,clock_timestamp() + interval '30 days')"
                    " ON CONFLICT (source_kind,source_id,external_user_id) WHERE consumed_at IS NULL"
                    " DO UPDATE SET user_id=EXCLUDED.user_id,"
                    " mobile_canonical=EXCLUDED.mobile_canonical,"
                    " expires_at=EXCLUDED.expires_at"
                >>,
            case
                elib_pg:execute(Conn, InsertSql, [
                    SourceKind, SourceId, ExternalId, UserId, MobileCanonical
                ])
            of
                {ok, _} -> ok;
                {error, Reason} -> {error, Reason}
            end;
        {ok, _} ->
            ok;
        {error, Reason} ->
            {error, Reason}
    end.

%% @doc 该 user 名下全部**未过期**活跃配对（消费入口；不锁）。
-spec active_for_user_tx(any(), integer()) -> {ok, [map()]} | {error, term()}.
active_for_user_tx(Conn, UserId) ->
    elib_pg:query(
        Conn,
        <<
            "SELECT id, source_kind, source_id, external_user_id, user_id, mobile_canonical,"
            " requested_at, expires_at"
            " FROM enterprise_directory_pending_link"
            " WHERE user_id=$1 AND consumed_at IS NULL AND expires_at > clock_timestamp()"
            " ORDER BY id"
        >>,
        [UserId]
    ).

%% @doc 消费事务内锁定并复核一行（C1：FOR UPDATE + consumed_at IS NULL）。
-spec lock_active_tx(any(), integer()) -> {ok, map()} | {error, not_found | term()}.
lock_active_tx(Conn, Id) ->
    case
        elib_pg:query(
            Conn,
            <<
                "SELECT id, source_kind, source_id, external_user_id, user_id"
                " FROM enterprise_directory_pending_link"
                " WHERE id=$1 AND consumed_at IS NULL AND expires_at > clock_timestamp()"
                " FOR UPDATE"
            >>,
            [Id]
        )
    of
        {ok, [Row | _]} -> {ok, Row};
        {ok, []} -> {error, not_found};
        {error, Reason} -> {error, Reason}
    end.

%% @doc CAS 标记已消费（行数=0 表示并发已消费/已过期，静默放弃）。
-spec mark_consumed_tx(any(), integer()) -> ok | {error, term()}.
mark_consumed_tx(Conn, Id) ->
    case
        elib_pg:execute(
            Conn,
            <<
                "UPDATE enterprise_directory_pending_link"
                " SET consumed_at=clock_timestamp(), consume_status='consumed'"
                " WHERE id=$1 AND consumed_at IS NULL"
            >>,
            [Id]
        )
    of
        {ok, _} -> ok;
        {error, Reason} -> {error, Reason}
    end.

%% @doc 该 person 在本来源下登记过的组织（审计落点；通常 1 个）。
-spec membership_orgs_tx(any(), binary(), integer(), binary()) ->
    {ok, [integer()]} | {error, term()}.
membership_orgs_tx(Conn, SourceKind, SourceId, ExternalId) ->
    case
        elib_pg:query(
            Conn,
            <<
                "SELECT DISTINCT organization_id FROM enterprise_directory_membership_source"
                " WHERE source_kind=$1 AND source_id=$2 AND external_user_id=$3"
                " ORDER BY organization_id"
            >>,
            [SourceKind, SourceId, ExternalId]
        )
    of
        {ok, Rows} -> {ok, [maps:get(<<"organization_id">>, R) || R <- Rows]};
        {error, Reason} -> {error, Reason}
    end.
