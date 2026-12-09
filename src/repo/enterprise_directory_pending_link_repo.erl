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

-include_lib("epgsql/include/epgsql.hrl").

-export([
    upsert_tx/6,
    active_for_user_tx/2,
    lock_active_tx/2,
    mark_consumed_tx/2,
    membership_orgs_tx/4,
    live_for_person_tx/4
]).

%% @doc 写入/刷新一条活跃配对（C 态 provision 调用；事务内）。
%%
%% 跨键重指（同 person 换 user / 同 user 换 person）必须**就地**完成且两个
%% 活跃唯一键（(source,ext) / (source,user)）同时收敛：先按两个键锁活跃行，
%% 单命中则原地改写；两行同时命中=把两个配对并成一个的歧义，按
%% `{error, identity_conflict}` 逐人结局返回（整批不 500、绝不静默跨指）；
%% 写路径仍以 SAVEPOINT 收敛并发 23505（不同 org 同一来源的并发写）。
-spec upsert_tx(any(), binary(), integer(), binary(), integer(), binary()) ->
    ok | {error, identity_conflict | term()}.
upsert_tx(Conn, SourceKind, SourceId, ExternalId, UserId, MobileCanonical) ->
    case lock_active_pair_tx(Conn, SourceKind, SourceId, ExternalId, UserId) of
        {ok, []} ->
            insert_pair(Conn, SourceKind, SourceId, ExternalId, UserId, MobileCanonical);
        {ok, [Row]} ->
            refresh_pair(Conn, Row, ExternalId, UserId, MobileCanonical);
        {ok, _Multiple} ->
            %% 两个不同活跃配对将被合并：归属歧义，交由调用方 itemize。
            {error, identity_conflict};
        {error, Reason} ->
            {error, Reason}
    end.

lock_active_pair_tx(Conn, SourceKind, SourceId, ExternalId, UserId) ->
    elib_pg:query(
        Conn,
        <<
            "SELECT id, external_user_id, user_id FROM enterprise_directory_pending_link"
            " WHERE source_kind=$1 AND source_id=$2 AND consumed_at IS NULL"
            " AND (external_user_id=$3 OR user_id=$4)"
            " ORDER BY id FOR UPDATE"
        >>,
        [SourceKind, SourceId, ExternalId, UserId]
    ).

refresh_pair(Conn, Row, ExternalId, UserId, MobileCanonical) ->
    Id = maps:get(<<"id">>, Row),
    with_pair_savepoint(Conn, fun() ->
        elib_pg:execute(
            Conn,
            <<
                "UPDATE enterprise_directory_pending_link"
                " SET external_user_id=$2, user_id=$3, mobile_canonical=$4,"
                " expires_at=clock_timestamp() + interval '30 days'"
                " WHERE id=$1"
            >>,
            [Id, ExternalId, UserId, MobileCanonical]
        )
    end).

insert_pair(Conn, SourceKind, SourceId, ExternalId, UserId, MobileCanonical) ->
    with_pair_savepoint(Conn, fun() ->
        elib_pg:execute(
            Conn,
            <<
                "INSERT INTO enterprise_directory_pending_link"
                " (source_kind,source_id,external_user_id,user_id,mobile_canonical,expires_at)"
                " VALUES ($1,$2,$3,$4,$5,clock_timestamp() + interval '30 days')"
                " ON CONFLICT (source_kind,source_id,external_user_id) WHERE consumed_at IS NULL"
                " DO UPDATE SET user_id=EXCLUDED.user_id,"
                " mobile_canonical=EXCLUDED.mobile_canonical,"
                " expires_at=EXCLUDED.expires_at"
            >>,
            [SourceKind, SourceId, ExternalId, UserId, MobileCanonical]
        )
    end).

%% 配对写 SAVEPOINT：唯一键竞态只回滚该条写，并归一为逐人 identity_conflict。
with_pair_savepoint(Conn, Fun) ->
    case elib_pg:execute(Conn, <<"SAVEPOINT pending_link_pair">>, []) of
        {ok, _} ->
            case Fun() of
                {ok, _} ->
                    case elib_pg:execute(Conn, <<"RELEASE SAVEPOINT pending_link_pair">>, []) of
                        {ok, _} -> ok;
                        {error, Reason} -> {error, Reason}
                    end;
                {error, Reason} ->
                    _ = elib_pg:execute(Conn, <<"ROLLBACK TO SAVEPOINT pending_link_pair">>, []),
                    case is_unique_violation(Reason) of
                        true -> {error, identity_conflict};
                        false -> {error, Reason}
                    end
            end;
        {error, Reason} ->
            {error, Reason}
    end.

is_unique_violation(#error{code = <<"23505">>}) -> true;
is_unique_violation({pgsql_error, #{code := <<"23505">>}}) -> true;
is_unique_violation({error, Inner}) -> is_unique_violation(Inner);
is_unique_violation(_) -> false.

%% @doc 消费前复核来源存活：系统 active 且该 person 至少一个登记组织仍启用。
%% 绑定 disable/revoke 会翻 organization_source.enabled；系统停用看 status。
%% 不存活 → 配对留活跃等过期/恢复，绝不产生 claim（撤销 containment）。
-spec live_for_person_tx(any(), binary(), integer(), binary()) ->
    {ok, boolean()} | {error, term()}.
live_for_person_tx(Conn, <<"integration_system">>, SourceId, ExternalId) ->
    Sql =
        <<
            "SELECT ("
            "  EXISTS (SELECT 1 FROM enterprise_integration_system s"
            "          WHERE s.id=$1 AND s.status='active')"
            "  AND EXISTS ("
            "    SELECT 1 FROM enterprise_directory_membership_source ms"
            "    JOIN enterprise_directory_organization_source os"
            "      ON os.source_kind=ms.source_kind AND os.source_id=ms.source_id"
            "     AND os.organization_id=ms.organization_id"
            "    WHERE ms.source_kind='integration_system' AND ms.source_id=$1"
            "      AND ms.external_user_id=$2 AND ms.status='active'"
            "      AND os.enabled"
            "      AND (os.authorization_expires_at IS NULL"
            "           OR os.authorization_expires_at>clock_timestamp()))"
            ") AS v"
        >>,
    case elib_pg:query(Conn, Sql, [SourceId, ExternalId]) of
        {ok, [Row]} -> {ok, maps:get(<<"v">>, Row) =:= true};
        {error, Reason} -> {error, Reason}
    end;
live_for_person_tx(_Conn, _Kind, _SourceId, _ExternalId) ->
    %% pending-link 写入面仅 integration_system（INT-57 仅 ibs_）；保守拒绝。
    {ok, false}.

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
