-module(group_member_repo).
-moduledoc "群组成员仓储层 / group member repository。".
%%%
% group_member_repo 是 group_member repository 缩写
% 群组成员数据仓库层，提供群组成员信息的基础数据库操作
%%%
-export([tablename/0]).
-export([add/1]).
-export([add/2]).
-export([upsert_active/5]).
-export([ensure_capacity_tx/3]).
-export([find_rejoined_card/2, receipt_member_current/2]).
-export([find/3, find_result/3]).
-export([find_tx/4, member_uids_tx/2]).
-export([lock_inviter_tx/3, lock_public_join_policy_tx/2, ensure_join_capacity_tx/3]).
-export([list_same_group/2]).
% -export ([list_same_group/2]).
-export([list_by_gid/2, list_by_gid/3]).
-export([list_active_relation_uids/1]).
%% Q05/F07：解散接收者快照须与删除同事务同快照（不走 member_uids 缓存）。
-export([list_by_gid_tx/4]).
-export([list_authorized_public_keys/3]).
%% 真库回归直接执行生产 SQL，避免 mock 只验证字符串形状。
-export([authorized_public_keys_sql/0]).
-export([page_by_gid/4]).
-export([count_by_uid/1]).
-export([list_by_uid/2, list_by_uid/3]).

-ifdef(EUNIT).
-include_lib("eunit/include/eunit.hrl").
-endif.
-include_lib("kernel/include/logger.hrl").
-include("log.hrl").

%% ===================================================================
%% API
%% ===================================================================

%% @doc 获取群组成员表的表名
%% @return 返回群组成员表的完整表名
-spec tablename() -> binary().
tablename() ->
    elib_pg_sql:public_tablename(<<"group_member">>).

%% @doc 添加群组成员
%% @param Data 包含群组成员信息的map
%% @return {ok, integer()} | {error, Reason}
-spec add(map()) -> {ok, integer()} | {error, term()}.
add(Data) ->
    Tb = tablename(),
    Id = elib_tsid:generate(group_member),
    Data2 = Data#{<<"id">> => Id},
    {Sql, Params} = elib_pg_sql:insert(Tb, Data2),
    case elib_pg:query(Sql, Params) of
        {ok, _Count} -> {ok, Id};
        {error, _} = Err -> Err
    end.

%% @doc 添加群组成员（使用连接）
%% @param Conn 数据库连接
%% @param Data 包含群组成员信息的map
%% @return {ok, integer()} | {error, Reason}
-spec add(any(), map()) -> {ok, integer()} | {error, term()}.
add(Conn, Data) ->
    Tb = tablename(),
    Id = elib_tsid:generate(group_member),
    Data2 = Data#{<<"id">> => Id},
    {Sql, Params} = elib_pg_sql:insert(Tb, Data2),
    case elib_pg:query(Conn, Sql, Params) of
        {ok, _Count} -> {ok, Id};
        {error, _} = Err -> Err
    end.

%% @doc 幂等激活群成员关系；已被工作区级移除的成员仅在显式入群时恢复
-spec upsert_active(any(), integer(), integer(), integer(), binary()) ->
    {ok, boolean()} | {error, term()}.
upsert_active(Conn, Gid, Uid, Role, JoinMode) ->
    Tb = tablename(),
    Id = elib_tsid:generate(group_member),
    Now = elib_dt:now(),
    Sql =
        <<"INSERT INTO ", Tb/binary,
            " (id, group_id, user_id, role, is_join, join_mode, status, created_at, updated_at) ",
            "VALUES ($1, $2, $3, $4, true, $5, 1, $6, $6) ",
            "ON CONFLICT (group_id, user_id) DO UPDATE ",
            "SET role = EXCLUDED.role, is_join = true, join_mode = EXCLUDED.join_mode, ",
            "status = 1, updated_at = EXCLUDED.updated_at ", "WHERE ", Tb/binary,
            ".status <> 1 RETURNING 1 AS changed">>,
    case elib_pg:query(Conn, Sql, [Id, Gid, Uid, Role, JoinMode, Now]) of
        {ok, []} -> {ok, false};
        {ok, [_ | _]} -> {ok, true};
        {error, Reason} -> {error, Reason}
    end.

%% Serialize membership activations on the authoritative group row and enforce DB member_max.
-spec ensure_capacity_tx(any(), integer(), integer()) -> ok | {error, term()}.
ensure_capacity_tx(Conn, Gid, Uid) ->
    GroupTb = group_repo:tablename(),
    MemberTb = tablename(),
    GroupSql =
        <<"SELECT member_max FROM ", GroupTb/binary, " WHERE id = $1 AND status = 1 FOR UPDATE">>,
    case elib_pg:query(Conn, GroupSql, [Gid]) of
        %% Defensive zero handling; the production CHECK requires member_max > 0.
        {ok, [#{<<"member_max">> := Max}]} when is_integer(Max), Max >= 0 ->
            Sql =
                <<"SELECT COUNT(*) AS active_count, ",
                    "COUNT(*) FILTER (WHERE user_id = $2) AS self_count ", "FROM ", MemberTb/binary,
                    " WHERE group_id = $1 AND status = 1">>,
            case elib_pg:query(Conn, Sql, [Gid, Uid]) of
                {ok, [#{<<"active_count">> := Count, <<"self_count">> := SelfCount}]} ->
                    case SelfCount > 0 orelse Count < Max of
                        true -> ok;
                        false -> {error, group_capacity_reached}
                    end;
                {error, Reason} ->
                    {error, {group_capacity_check_failed, Reason}};
                _ ->
                    {error, group_capacity_check_failed}
            end;
        {ok, []} ->
            {error, group_not_found};
        {error, Reason} ->
            {error, {group_capacity_lock_failed, Reason}};
        _ ->
            {error, group_capacity_lock_failed}
    end.

%% @doc 查找群组成员
%% @param Gid 群组ID
%% @param Uid 用户ID
%% @param Column 要查询的列名，支持多个列用逗号分隔，或使用 "*" 查询所有列
%% @return Map 查询成功返回成员信息map，未找到返回空map
%% @example group_member_repo:find(6, 1, <<"*">>).
-spec find(integer(), integer(), binary()) -> map().
find(Gid, Uid, Column) ->
    case find_result(Gid, Uid, Column) of
        {ok, Row} -> Row;
        _ -> #{}
    end.

-spec find_result(integer(), integer(), binary() | list()) -> {ok, map()} | {error, term()}.
find_result(Gid, Uid, Column) ->
    elib_pg:one(find_sql(Column), [Gid, Uid]).

-spec find_tx(pid(), integer(), integer(), binary()) -> {ok, map()} | {error, term()}.
find_tx(Conn, Gid, Uid, Column) ->
    case elib_pg:query(Conn, find_sql(Column), [Gid, Uid]) of
        {ok, [Row | _]} -> {ok, Row};
        {ok, []} -> {ok, #{}};
        {error, _} = Error -> Error
    end.

%% Keep inviter revocation serialized with the authorized membership write.
lock_inviter_tx(Conn, Gid, Uid) ->
    %% Preserve the established channel -> group order for discussion groups.
    ok = micro_community_access_repo:lock_group_tx(Conn, Gid),
    GroupTb = group_repo:tablename(),
    case
        elib_pg:query(
            Conn,
            <<"SELECT id FROM ", GroupTb/binary, " WHERE id = $1 AND status = 1 FOR UPDATE">>,
            [Gid]
        )
    of
        {ok, [_ | _]} ->
            Sql = <<(find_sql(<<"gm.id">>))/binary, " FOR SHARE OF gm">>,
            elib_pg:query(Conn, Sql, [Gid, Uid]);
        Other ->
            Other
    end.

lock_public_join_policy_tx(Conn, Gid) ->
    ok = micro_community_access_repo:lock_group_tx(Conn, Gid),
    Tb = group_repo:tablename(),
    elib_pg:query(
        Conn,
        <<"SELECT id FROM ", Tb/binary,
            " WHERE id = $1 AND status = 1 AND type = 1 AND join_limit = 1 FOR UPDATE">>,
        [Gid]
    ).

%% Keep the existing entry point on the same active-membership capacity contract.
-spec ensure_join_capacity_tx(pid(), integer(), integer()) -> ok | {error, term()}.
ensure_join_capacity_tx(Conn, Gid, Uid) ->
    ensure_capacity_tx(Conn, Gid, Uid).

%% Creation receipts disclose the current resource, not a historical tenure.
%% Keep all legacy/history predicates unchanged; require the exact projected
%% current generation and, when owned, its authoritative Ra authorization.
-spec receipt_member_current(integer(), integer()) -> boolean().
receipt_member_current(Gid, Uid) when
    is_integer(Gid), Gid > 0, is_integer(Uid), Uid > 0
->
    Entitlement = micro_community_access_repo:predicate_sql(<<"gm.group_id">>, <<"gm.user_id">>),
    Active = msg_journal_c2g_cutover_repo:current_member_sql(<<"gm.group_id">>, <<"gm.user_id">>),
    Sql =
        <<"SELECT COALESCE(gc.cutover_epoch,0) AS epoch, ",
            "COALESCE((SELECT max(r.member_version) FROM public.msg_journal_c2g_member_rejoin r ",
            "WHERE r.group_id=gm.group_id AND r.user_id=gm.user_id ",
            "AND r.cutover_epoch=gc.cutover_epoch),1) AS member_version, ",
            "(g.scope='workspace' OR EXISTS (SELECT 1 FROM public.channel c ",
            "WHERE c.discussion_group_id=g.id)) AS parent_required ",
            "FROM public.group_member gm JOIN public.\"group\" g ON g.id=gm.group_id ",
            "LEFT JOIN public.msg_journal_c2g_cutover gc ON gc.group_id=g.id ",
            "WHERE gm.group_id=$1 AND gm.user_id=$2 AND gm.status=1 AND g.status=1 AND ",
            Entitlement/binary, " AND ", Active/binary>>,
    case elib_pg:query(Sql, [Gid, Uid]) of
        {ok, [#{<<"epoch">> := Epoch, <<"member_version">> := Version,
                <<"parent_required">> := Parent}]}
          when is_integer(Epoch), Epoch >= 0, is_integer(Version), Version > 0,
               is_boolean(Parent) ->
            case msg_journal_c2g_cutover_repo:current_member(Gid, Uid, Epoch, Version) of
                ok -> receipt_parent_current(Gid, Uid, Epoch, Version, Parent);
                {error, _} -> false
            end;
        _ -> false
    end;
receipt_member_current(_, _) -> false.

receipt_parent_current(_, _, 0, 1, _) -> true;
receipt_parent_current(_, _, _, _, false) -> true;
receipt_parent_current(Gid, Uid, Epoch, Version, true) ->
    %% A current read-only parent grant is sufficient. A held, missing,
    %% expired or changed-tenure parent must not disclose receipt content.
    case application:get_env(imboy, journal_lease_tenant) of
        {ok, {dedicated, Tenant}} when is_binary(Tenant), byte_size(Tenant) > 0 ->
            Timeout = application:get_env(imboy_journal, default_timeout, 5000),
            try msg_journal_route_group_read:check_group_parent_authority(
                Tenant, Gid, Epoch, Uid, Timeout) of
                {ok, {ok, Revision, Version}, _} when is_integer(Revision), Revision > 0 -> true;
                _ -> false
            catch
                Class:_ ->
                    ?LOG_WARNING("Group receipt parent authority unavailable: ~p", [Class]),
                    false
            end;
        _ -> false
    end.

%% QR card only: permit the existing ordinary member row after the new
%% generation is projected and verified against Ra. This does not grant role
%% privileges through the general-purpose member lookup.
-spec find_rejoined_card(pos_integer(), pos_integer()) -> map().
find_rejoined_card(Gid, Uid) ->
    {_Columns, Joins, Active} = group_history_access_repo:history_window_sql(),
    Entitlement = micro_community_access_repo:predicate_sql(<<"gmg.group_id">>, <<"$2">>),
    Sql =
        <<"SELECT gm.id,gm.group_id,gm.user_id,gm.alias,gm.description,gm.role,gm.is_join,",
            "gm.join_mode,gm.status,gm.updated_at,gm.created_at,gm.remark,gm.mute_until,gm.category_id,",
            "cutover.cutover_epoch::text AS journal_member_epoch,",
            "history_window.member_version::text AS journal_member_version ",
            "FROM public.group_member_generation gmg ",
            "JOIN public.group_member gm ON gm.group_id=gmg.group_id AND gm.user_id=gmg.user_id ",
            "JOIN public.\"group\" grp ON grp.id=gm.group_id AND grp.status=1 ", Joins/binary,
            "WHERE gmg.group_id=$1 AND gmg.user_id=$2 AND gmg.end_seq IS NULL ",
            "AND gm.status=1 AND gm.role=1 AND history_window.member_version>2 ", "AND ",
            Entitlement/binary, " AND ", Active/binary>>,
    case elib_pg:query(Sql, [Gid, Uid]) of
        {ok, [
            #{<<"journal_member_epoch">> := Epoch, <<"journal_member_version">> := Version} = Card
        ]} when
            is_binary(Epoch), is_binary(Version)
        ->
            case
                msg_journal_c2g_cutover_repo:current_member(
                    Gid, Uid, binary_to_integer(Epoch), binary_to_integer(Version)
                )
            of
                ok -> Card;
                {error, _} -> #{}
            end;
        _ ->
            #{}
    end.

find_sql(Column) ->
    Tb = tablename(),
    Entitlement = micro_community_access_repo:predicate_sql(<<"gm.group_id">>, <<"gm.user_id">>),
    Active = msg_journal_c2g_cutover_repo:active_member_sql(<<"gm.group_id">>, <<"gm.user_id">>),
    % use index uk_Gid_Uid
    % 使用安全的参数化查询，避免SQL注入
    <<"SELECT ", Column/binary, " FROM ", Tb/binary,
        " gm WHERE gm.group_id = $1 AND gm.user_id = $2 AND gm.status = 1 AND ", Entitlement/binary,
        " AND ", Active/binary>>.

%% A durable notice snapshots every eligible recipient in the business transaction.
-spec member_uids_tx(pid(), integer()) -> {ok, [map()]} | {error, term()}.
member_uids_tx(Conn, Gid) ->
    Tb = tablename(),
    Entitlement = active_member_entitlement(),
    elib_pg:query(
        Conn,
        <<"SELECT gm.user_id FROM ", Tb/binary, " gm WHERE gm.group_id = $1 AND gm.status = 1 AND ",
            Entitlement/binary>>,
        [Gid]
    ).

%% Cache relation facts only; group_ds rechecks live ACL on every use.
-spec list_active_relation_uids(integer()) -> {ok, [map()]} | {error, term()}.
list_active_relation_uids(Gid) ->
    Tb = tablename(),
    Active = msg_journal_c2g_cutover_repo:current_member_sql(<<"gm.group_id">>, <<"gm.user_id">>),
    elib_pg:query(
        <<"SELECT gm.user_id FROM ", Tb/binary, " gm WHERE gm.group_id=$1 AND gm.status=1 AND ",
            Active/binary, " LIMIT 10000">>,
        [Gid]
    ).

%% @doc 查询群组成员列表（使用默认限制10000）
%% @param Gid 群组ID
%% @param Column 要查询的列名，支持多个列用逗号分隔
%% @return {ok, Rows} 查询成功返回map列表 | {error, Reason} 查询失败
-spec list_by_gid(integer(), binary()) -> {ok, list(map())} | {error, any()}.
list_by_gid(Gid, Column) ->
    list_by_gid(Gid, Column, 10000).

%% @doc 查询群组成员列表（指定限制数量）
%% @param Gid 群组ID
%% @param Column 要查询的列名，支持多个列用逗号分隔
%% @param Limit 查询结果数量限制
%% @return {ok, Rows} 查询成功返回map列表 | {error, Reason} 查询失败
-spec list_by_gid(integer(), binary(), integer()) -> {ok, list(map())} | {error, any()}.
list_by_gid(Gid, Column, Limit) ->
    Tb = tablename(),
    Entitlement = active_member_entitlement(),
    Where =
        <<" gm WHERE gm.group_id = $1 AND gm.status = 1 AND ", Entitlement/binary, " LIMIT $2">>,
    Sql = <<"SELECT ", Column/binary, " FROM ", Tb/binary, Where/binary>>,
    elib_pg:query(Sql, [Gid, Limit]).

%% @doc 查询群组成员列表（事务内版本：在指定连接的快照上读取）
%% Q05/F07：群解散的接收者快照与成员审计共用本函数——读取发生在
%% DELETE 之前、同一事务快照内，消除 1 小时 member_uids 缓存的
%% stale/折空窗口（快照后入群者收不到通知、缓存抖动通知整体丢失）。
%% @param Conn 事务连接
%% @param Gid 群组ID
%% @param Column 要查询的列名，支持多个列用逗号分隔
%% @param Limit 查询结果数量限制
%% @return {ok, Rows} 查询成功返回map列表 | {error, Reason} 查询失败
-spec list_by_gid_tx(pid(), integer(), binary(), integer()) ->
    {ok, list(map())} | {error, any()}.
list_by_gid_tx(Conn, Gid, Column, Limit) ->
    Tb = tablename(),
    Entitlement = active_member_entitlement(),
    Where =
        <<" gm WHERE gm.group_id = $1 AND gm.status = 1 AND ", Entitlement/binary, " LIMIT $2">>,
    Sql = <<"SELECT ", Column/binary, " FROM ", Tb/binary, Where/binary>>,
    elib_pg:query(Conn, Sql, [Gid, Limit]).

%% @doc 在一个数据库快照内校验 active 群和 active 调用者，并读取 active
%% 成员的设备公钥。LATERAL 子查询依赖授权行，未授权时不会物化整群成员。
%% Limit 由调用方传入“业务上限 + 1”，用于可靠检测结果截断。
-spec list_authorized_public_keys(integer(), integer(), pos_integer()) ->
    {ok, list(map())} | {error, any()}.
list_authorized_public_keys(Gid, CurrentUid, Limit) ->
    elib_pg:query(authorized_public_keys_sql(), [Gid, CurrentUid, Limit]).

-spec authorized_public_keys_sql() -> binary().
authorized_public_keys_sql() ->
    Caller = msg_journal_c2g_cutover_repo:active_member_sql(<<"grp.id">>, <<"caller.user_id">>),
    Recipient = msg_journal_c2g_cutover_repo:active_member_sql(<<"gm.group_id">>, <<"gm.user_id">>),
    <<"WITH authorized_group AS MATERIALIZED ( ", "SELECT grp.id FROM public.\"group\" grp ",
        "JOIN public.group_member caller ON caller.group_id = grp.id ",
        "AND caller.user_id = $2 AND caller.status = 1 ", "WHERE grp.id = $1 AND grp.status = 1 ",
        "AND NOT EXISTS(SELECT 1 FROM public.channel mc WHERE mc.discussion_group_id=grp.id) ",
        "AND ", Caller/binary, " ", "), recipient_snapshot AS MATERIALIZED ( ",
        "SELECT recipient.user_id FROM authorized_group ", "CROSS JOIN LATERAL ( ",
        "SELECT gm.user_id FROM public.group_member gm ",
        "WHERE gm.group_id = authorized_group.id AND gm.status = 1 AND ", Recipient/binary,
        " LIMIT $3 ", ") recipient ", "), recipient_guard AS MATERIALIZED ( ",
        "SELECT count(*) AS member_count FROM recipient_snapshot ", ") ",
        "SELECT authorized_group.id AS authorized_group_id, ",
        "recipient_guard.member_count >= $3 AS member_overflow, ",
        "key_rows.user_id, key_rows.device_id, key_rows.device_type, ",
        "key_rows.public_key, key_rows.key_id, key_rows.last_active_at ",
        "FROM authorized_group CROSS JOIN recipient_guard ", "LEFT JOIN LATERAL ( ",
        "SELECT recipient.user_id, device.device_id, device.device_type, ",
        "device.public_key, device.key_id, device.last_active_at ",
        "FROM recipient_snapshot recipient ", "CROSS JOIN LATERAL ( ",
        "SELECT ud.device_id, ud.device_type, ud.public_key, ud.key_id, ",
        "ud.last_active_at FROM public.user_device ud ",
        "WHERE ud.user_id = recipient.user_id AND ud.status = 1 ",
        "AND ud.public_key IS NOT NULL AND ud.public_key <> '' ", "LIMIT $3 ", ") device ",
        "WHERE recipient_guard.member_count < $3 ", "LIMIT $3 ", ") key_rows ON TRUE">>.

active_member_entitlement() ->
    Entitlement = micro_community_access_repo:predicate_sql(<<"gm.group_id">>, <<"gm.user_id">>),
    Active = msg_journal_c2g_cutover_repo:active_member_sql(<<"gm.group_id">>, <<"gm.user_id">>),
    <<Entitlement/binary, " AND ", Active/binary>>.

%% @doc 分页查询群组成员列表
%% @param Gid 群组ID
%% @param Page 页码（从1开始）
%% @param Size 每页大小
%% @param Column 要查询的列名，支持多个列用逗号分隔
%% @return {ok, #{list => Rows, page => Page, size => Size, total => Total, total_page => TotalPage}}
-spec page_by_gid(integer(), integer(), integer(), binary()) -> {ok, map()} | {error, any()}.
page_by_gid(Gid, Page, Size, Column) ->
    Tb = tablename(),
    Entitlement = active_member_entitlement(),
    % 计算偏移量
    Offset = (Page - 1) * Size,
    % 查询总数
    CountSql =
        <<"SELECT COUNT(*) as count FROM ", Tb/binary,
            " AS gm WHERE gm.group_id = $1 AND gm.status = 1 AND ", Entitlement/binary>>,
    Total =
        case elib_pg:one(CountSql, [Gid]) of
            {ok, #{<<"count">> := C}} -> C;
            _ -> 0
        end,
    % 查询数据
    % nickname/avatar 存在于 user 表（group_member 无此二列，也无 joined_at），
    % 需 LEFT JOIN user 并以 created_at AS joined_at 保持 API 字段兼容。
    DataSql =
        <<"SELECT ", Column/binary, " FROM ", Tb/binary, " AS gm",
            " LEFT JOIN \"user\" AS u ON u.id = gm.user_id",
            " WHERE gm.group_id = $1 AND gm.status = 1 AND ", Entitlement/binary,
            " ORDER BY gm.role DESC, gm.created_at ASC LIMIT $2 OFFSET $3">>,
    case elib_pg:query(DataSql, [Gid, Size, Offset]) of
        {ok, Items} ->
            TotalPage =
                case Total > 0 of
                    true -> ((Total - 1) div Size) + 1;
                    false -> 0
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
    end.

%% @doc 统计用户加入的群组数量
%% @param Uid 用户ID
%% @return non_neg_integer() 群组数量
-spec count_by_uid(integer()) -> non_neg_integer().
count_by_uid(Uid) ->
    Tb = tablename(),
    Entitlement = micro_community_access_repo:predicate_sql(<<"gm.group_id">>, <<"gm.user_id">>),
    Sql =
        <<"SELECT COUNT(*) as count FROM ", Tb/binary,
            " gm WHERE gm.user_id = $1 AND gm.status = 1 AND ", Entitlement/binary>>,
    case elib_pg:one(Sql, [Uid]) of
        {ok, #{<<"count">> := Count}} -> Count;
        _ -> 0
    end.

%% @doc 查询用户加入的群组列表（使用默认限制10000）
%% @param Uid 用户ID
%% @param Column 要查询的列名，支持多个列用逗号分隔
%% @return {ok, Rows} 查询成功返回map列表 | {error, Reason} 查询失败
-spec list_by_uid(integer(), binary()) -> {ok, list(map())} | {error, any()}.
list_by_uid(Uid, Column) ->
    list_by_uid(Uid, Column, 10000).

%% @doc 查询用户加入的群组列表（指定限制数量）
%% @param Uid 用户ID
%% @param Column 要查询的列名，支持多个列用逗号分隔
%% @param Limit 查询结果数量限制
%% @return {ok, Rows} 查询成功返回map列表 | {error, Reason} 查询失败
-spec list_by_uid(integer(), binary(), integer()) -> {ok, list(map())} | {error, any()}.
list_by_uid(Uid, Column, Limit) ->
    Tb = tablename(),
    % use index i_Uid_Status
    Entitlement = micro_community_access_repo:predicate_sql(<<"gm.group_id">>, <<"gm.user_id">>),
    Sql =
        <<"SELECT ", Column/binary, " FROM ", Tb/binary,
            " gm WHERE gm.user_id=$1 AND gm.status=1 AND ", Entitlement/binary, " LIMIT $2">>,
    elib_pg:query(Sql, [Uid, Limit]).

%% @doc 查询两个用户共同加入的群组ID列表
%% @param Uid1 用户1的ID
%% @param Uid2 用户2的ID
%% @return GroupIds 群组ID列表，任一用户ID为0或无共同群组时返回空列表
%% @example group_member_repo:list_same_group(108, 25).
-spec list_same_group(integer(), integer()) -> [integer()].
list_same_group(0, _) ->
    [];
list_same_group(_, 0) ->
    [];
list_same_group(Uid1, Uid2) ->
    First = msg_journal_c2g_cutover_repo:active_member_sql(<<"gm1.group_id">>, <<"gm1.user_id">>),
    Second = msg_journal_c2g_cutover_repo:active_member_sql(<<"gm2.group_id">>, <<"gm2.user_id">>),
    Sql =
        <<"SELECT gm1.group_id FROM public.group_member gm1 ",
            "WHERE gm1.user_id=$1 AND gm1.status=1 AND ", First/binary,
            " AND EXISTS (SELECT 1 FROM public.group_member gm2 ",
            "WHERE gm2.group_id=gm1.group_id AND gm2.user_id=$2 AND gm2.status=1 AND ",
            Second/binary, ")">>,
    case elib_pg:query(Sql, [Uid1, Uid2]) of
        {ok, []} ->
            [];
        {ok, Rows} ->
            [Gid || #{<<"group_id">> := Gid} <- Rows]
    end.
% T2 = elib_dt:microsecond(),
    % {T2-T1, Res}.

%% ===================================================================
%% Internal Function Definitions
%% ===================================================================
