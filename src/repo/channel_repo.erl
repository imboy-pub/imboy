-module(channel_repo).
%%%
% channel_repo 是 channel repository 缩写
% 频道数据仓库层，提供频道数据的基础数据库操作
%%%
%% Internal persistence detail for the channel_content domain.

-export([
    exists_for_role_tx/2,
    feed_owner_tx/3,
    feed_status_tx/2,
    mark_feed_owned_tx/2,
    set_feed_status_context_tx/2
]).
-export([lock_feed_parent_tx/2, workspace_owned_feeds_tx/2, set_workspace_feed_status_context_tx/2]).
-export([tablename/0, owned_feed_ids_after/2]).
-export([add/1]).
-export([add/2]).
-export([find_by_id/2]).
-export([find_by_id_tx/3]).
-export([find_by_id_with_price/1]).
-export([find_by_custom_id/1]).
-export([find_ids_by_avatar/1]).
-export([list_by_ids/2]).
-export([list_by_ids_since/2, list_by_ids_since/3]).
-export([list_subscribed/2, list_subscribed/3, list_subscribed_keyset/4]).
-export([list_managed/1, list_managed/2, list_managed_keyset/4, count_managed_tx/2]).
-export([update/2]).
-export([
    internal_find_tx/3, internal_write_find_tx/4, internal_creator_tx/4, internal_creator_org_tx/3
]).
-export([internal_page_tx/4]).
-export([update_tx/3]).
-export([delete/1]).
-export([delete_tx/2]).
-export([archive_tx/3]).
-export([restore_tx/3]).
-export([increment_subscribers/2]).
-export([increment_subscribers/3]).
-export([list_workspace_channels/2]).
-export([list_workspace_channels/3, workspace_channel_page/4, workspace_channel_page/5]).
-export([search/3]).
-export([list_discover/2]).
% 统计相关
-export([get_reaction_count/1]).
-export([has_viewed_message/2]).
-export([insert_message_view/4]).
-export([insert_message_view_tx/5]).
-export([insert_reaction/5]).
-export([insert_reaction_tx/6]).
-export([delete_reaction/4]).
-export([delete_reaction_tx/5]).
-export([list_user_reactions/2]).
-export([get_daily_stats/2]).

-ifdef(EUNIT).
-include_lib("eunit/include/eunit.hrl").
-endif.
-include_lib("kernel/include/logger.hrl").
-include("log.hrl").

%% ===================================================================
%% API functions
%% ===================================================================

%% @doc 获取频道表的表名
%% @return 返回频道表的完整表名
-spec tablename() -> binary().
tablename() ->
    elib_pg_sql:public_tablename(<<"channel">>).

%% @doc 添加新频道
%% @param Data 包含频道信息的map
%% @return {ok, ChannelId} | {error, Reason}
-spec add(map()) -> {ok, integer()} | {error, term()}.
add(Data) ->
    Tb = tablename(),
    Id = elib_tsid:generate(channel),
    Data2 = Data#{<<"id">> => Id},
    {Sql, Params} = elib_pg_sql:insert(Tb, Data2),
    case elib_pg:query(Sql, Params) of
        {ok, _Count} -> {ok, Id};
        {error, _} = Err -> Err
    end.

%% @doc 添加新频道（使用连接）
%% @param Conn 数据库连接
%% @param Data 包含频道信息的map
%% @return {ok, ChannelId} | {error, Reason}
-spec add(any(), map()) -> {ok, integer()} | {error, term()}.
add(Conn, Data) ->
    Tb = tablename(),
    Id = elib_tsid:generate(channel),
    Data2 = Data#{<<"id">> => Id},
    {Sql, Params} = elib_pg_sql:insert(Tb, Data2),
    case elib_pg:query(Conn, Sql, Params) of
        {ok, _Count} -> {ok, Id};
        {error, _} = Err -> Err
    end.

%% @doc 根据频道ID查找频道信息
%% @param ChannelId 频道ID
%% @param Column 要查询的列名
%% @return Row | {error, Reason}
-spec find_by_id(integer() | binary(), binary()) -> map() | {error, any()}.
find_by_id(ChannelId, Column) when is_list(ChannelId); is_binary(ChannelId) ->
    find_by_id(ec_cnv:to_integer(ChannelId), Column);
find_by_id(ChannelId, Column) ->
    Tb = tablename(),
    {Sql, Params} = elib_pg_sql:build_select(Tb, Column, #{id => ChannelId, status => 1}, #{
        limit => 1
    }),
    case elib_pg:one(Sql, Params) of
        {ok, Row} -> Row;
        {error, Reason} -> {error, Reason}
    end.

%% @doc 事务内按 id 查找频道（R3-5：授权判定与写操作同事务同 Conn）。
%% 语义与 find_by_id/2 一致（含 status = 1 过滤），只是读本事务快照。
-spec find_by_id_tx(any(), integer() | binary(), binary()) -> map() | {error, any()}.
find_by_id_tx(Conn, ChannelId, Column) ->
    Tb = tablename(),
    {Sql, Params} = elib_pg_sql:build_select(Tb, Column, #{id => ChannelId, status => 1}, #{
        limit => 1
    }),
    %% 事务内同快照走 query(Conn, ...)：elib_pg:execute 是 parse+execute_batch
    %% 透传（行 = 原生 tuple，无列名可转 map），而 query 走 equery + rows_to_maps
    %% 返回 map 行——与本函数 spec 和上层 map 键匹配一致。epgsql 行形态差异的
    %% 取证见 PR-W4-A01 be-06 重裁决（elib_pg_tests 钉值 {ok,1,[{42}]}）。
    case elib_pg:query(Conn, Sql, Params) of
        {ok, [Row | _]} -> Row;
        {ok, []} -> #{};
        {error, Reason} -> {error, Reason}
    end.

%% @doc 查找频道详情并 LEFT JOIN channel_price（付费频道价格）
%% @param ChannelId 频道ID（integer 或 binary）
%% @return map() | {error, Reason}
-spec find_by_id_with_price(integer() | binary()) -> map() | {error, any()}.
find_by_id_with_price(ChannelId) when is_list(ChannelId); is_binary(ChannelId) ->
    find_by_id_with_price(ec_cnv:to_integer(ChannelId));
find_by_id_with_price(ChannelId) ->
    Tb = tablename(),
    PriceTb = elib_pg_sql:public_tablename(<<"channel_price">>),
    %% price 在 DB 以「元」存储（numeric 10,2），前端期望「分」，乘 100 转换
    Sql =
        <<
            "SELECT c.*, ",
            "COALESCE(ROUND(cp.price * 100)::int, 0) AS price, ",
            "COALESCE(cp.currency, 'CNY') AS currency, ",
            "COALESCE(ROUND(cp.original_price * 100)::int, 0) AS original_price, ",
            "COALESCE(cp.subscription_type, 1) AS subscription_type ",
            "FROM ",
            Tb/binary,
            " c ",
            "LEFT JOIN ",
            PriceTb/binary,
            " cp ON cp.channel_id = c.id AND cp.status = 1 ",
            "WHERE c.id = $1 AND c.status = 1 LIMIT 1"
        >>,
    case elib_pg:one(Sql, [ChannelId]) of
        {ok, Row} -> Row;
        {error, Reason} -> {error, Reason}
    end.

%% @doc 根据自定义ID查找频道
%% @param CustomId 自定义ID
%% @return Row | {error, Reason}
-spec find_by_custom_id(binary()) -> map() | {error, any()}.
find_by_custom_id(CustomId) ->
    Tb = tablename(),
    Sql = <<"SELECT * FROM ", Tb/binary, " WHERE custom_id = $1 AND status = 1 LIMIT 1">>,
    case elib_pg:one(Sql, [CustomId]) of
        {ok, Row} -> Row;
        {error, Reason} -> {error, Reason}
    end.

%% @doc 按头像对象键反查活跃频道 id（V5 前存量频道头像 scope=private 读侧兼容用）。
-spec find_ids_by_avatar(binary()) -> {ok, list(integer())} | {error, any()}.
find_ids_by_avatar(AvatarPath) when is_binary(AvatarPath), AvatarPath =/= <<>> ->
    Tb = tablename(),
    Sql = <<"SELECT id FROM ", Tb/binary, " WHERE avatar = $1 AND status = 1">>,
    case elib_pg:query(Sql, [AvatarPath]) of
        {ok, Rows} -> {ok, [maps:get(<<"id">>, Row) || Row <- Rows]};
        {error, Reason} -> {error, Reason}
    end;
find_ids_by_avatar(_) ->
    {ok, []}.

%% @doc 根据频道ID列表批量查询频道信息
%% @param Ids 频道ID列表
%% @param Column 要查询的列名
%% @return {ok, Rows} | {error, Reason}
-spec list_by_ids(list(integer() | binary()), binary()) -> {ok, list(map())} | {error, any()}.
list_by_ids(Ids, Column) when length(Ids) > 0 ->
    Tb = tablename(),
    {Sql, Params} = elib_pg_sql:build_select(Tb, Column, #{id => {in, Ids}, status => 1}, #{}),
    elib_pg:query(Sql, Params);
list_by_ids([], _Column) ->
    {ok, []}.

%% @doc 查询指定 ID 列表中 updated_at > Since 的频道（增量同步）
-spec list_by_ids_since(list(integer()), integer() | binary()) ->
    {ok, list(map())} | {error, any()}.
list_by_ids_since(Ids, Since) when length(Ids) > 0 ->
    Tb = tablename(),
    Placeholders = iolist_to_binary(
        lists:join(
            <<",">>,
            [<<"$", (integer_to_binary(I))/binary>> || I <- lists:seq(1, length(Ids))]
        )
    ),
    NextIdx = length(Ids) + 1,
    SinceTs = normalize_since_param(Since),
    Sql =
        <<"SELECT * FROM ", Tb/binary, " WHERE id IN (", Placeholders/binary,
            ")"
            " AND updated_at > $", (integer_to_binary(NextIdx))/binary,
            " AND status = 1"
            " ORDER BY updated_at DESC">>,
    elib_pg:query(Sql, Ids ++ [SinceTs]);
list_by_ids_since([], _Since) ->
    {ok, []}.

%% User sync rechecks both subscription and parent in its final read statement.
list_by_ids_since([], _Since, _Uid) ->
    {ok, []};
list_by_ids_since(Ids, Since, Uid) when is_integer(Uid), Uid > 0 ->
    Access = organization_resource_access_repo:resource_predicate_sql(
        <<"c.scope">>, <<"c.workspace_id">>, <<"$3">>
    ),
    Sql =
        <<"SELECT c.* FROM ", (tablename())/binary, " c JOIN ",
            (channel_subscription_repo:tablename())/binary,
            " s ON s.channel_id=c.id "
            "WHERE c.id=ANY($1::bigint[]) AND c.updated_at>$2::timestamptz "
            "AND c.status=1 AND s.user_id=$3 AND s.status=1 AND ", Access/binary,
            " ORDER BY c.updated_at DESC,c.id DESC">>,
    elib_pg:query(Sql, [Ids, normalize_since_param(Since), Uid]).

%% @doc 查询用户订阅的频道列表
%% @param Uid 用户ID
%% @param Column 要查询的列名（channel 表列，逗号分隔、不含空格；逐列自动补 c. 前缀）
%% @return {ok, Rows} | {error, Reason}
-spec list_subscribed(integer(), binary()) -> {ok, list(map())} | {error, any()}.
list_subscribed(Uid, Column) ->
    list_subscribed(Uid, Column, <<>>).

%% W07.a（C2 已订阅频道）：可选服务端 q（授权交集内 name ILIKE）。q 为空
%% 时 SQL 与参数逐字节同旧路径——旧 List 消费者全量形状/排序零变化。
-spec list_subscribed(integer(), binary(), binary()) ->
    {ok, list(map())} | {error, any()}.
list_subscribed(Uid, Column, Q) ->
    Tb = tablename(),
    SubTb = channel_subscription_repo:tablename(),
    AdminTb = channel_admin_repo:tablename(),
    %% 三表 join 下同名列（如 created_at 同存于 channel / channel_admin）必须带
    %% c. 前缀消歧；Column 支持 <<"*">>（→ c.*）或逗号分隔列清单（→ c.col1, c.col2）
    Columns = iolist_to_binary(
        lists:join(<<", ">>, [
            <<"c.", C/binary>>
         || C <- binary:split(Column, <<",">>, [global])
        ])
    ),
    Access = organization_resource_access_repo:resource_predicate_sql(
        <<"c.scope">>, <<"c.workspace_id">>, <<"$1">>
    ),
    {QSql, Params} = name_q_clause(Q, 2),
    Sql =
        % BUG#123: 三表 join 下裸 * 会展开为 c.*+s.*+a.* 全部列，
        % epgsql 重复键覆盖导致返回行 id 非频道 id；必须限定 c. 前缀
        <<"SELECT ", Columns/binary,
            ", "
            "COALESCE(a.role, 0) as user_role, "
            "true as is_subscribed "
            "FROM ", Tb/binary,
            " c "
            "INNER JOIN ", SubTb/binary,
            " s ON c.id = s.channel_id "
            "LEFT JOIN ", AdminTb/binary,
            " a ON c.id = a.channel_id AND a.user_id = s.user_id "
            "WHERE s.user_id = $1 AND s.status = 1 AND c.status = 1 AND ", Access/binary,
            QSql/binary,
            " "
            "ORDER BY s.is_pinned DESC, s.subscribed_at DESC">>,
    elib_pg:query(Sql, [Uid | Params]).

%% Quota usage counts retained managed channels, including temporarily hidden parents.
-spec count_managed_tx(any(), integer()) -> {ok, non_neg_integer()} | {error, term()}.
count_managed_tx(Conn, Uid) ->
    Sql =
        <<"SELECT COUNT(*) AS count FROM ", (tablename())/binary, " c JOIN ",
            (channel_admin_repo:tablename())/binary,
            " a ON a.channel_id=c.id WHERE a.user_id=$1 AND c.status=1">>,
    case elib_pg:query(Conn, Sql, [Uid]) of
        {ok, [#{<<"count">> := N}]} when is_integer(N), N >= 0 -> {ok, N};
        {error, Reason} -> {error, Reason};
        Other -> {error, {invalid_count_result, Other}}
    end.

%% @doc 查询用户管理的频道列表
%% @param Uid 用户ID
%% @return {ok, Rows} | {error, Reason}
-spec list_managed(integer()) -> {ok, list(map())} | {error, any()}.
list_managed(Uid) ->
    list_managed(Uid, <<>>).

%% W07.a（C2 我管理频道）：可选服务端 q（管理角色交集内 name ILIKE）。
%% 管理集合不是订阅集合，不创建订阅/清未读。
-spec list_managed(integer(), binary()) -> {ok, list(map())} | {error, any()}.
list_managed(Uid, Q) ->
    Tb = tablename(),
    AdminTb = channel_admin_repo:tablename(),
    Access = organization_resource_access_repo:resource_predicate_sql(
        <<"c.scope">>, <<"c.workspace_id">>, <<"$1">>
    ),
    {QSql, Params} = name_q_clause(Q, 2),
    Sql = <<
        "SELECT c.*, a.role as user_role, true as is_subscribed "
        "FROM ",
        Tb/binary,
        " c "
        "INNER JOIN ",
        AdminTb/binary,
        " a ON c.id = a.channel_id "
        "WHERE a.user_id = $1 AND c.status = 1 AND ",
        Access/binary,
        QSql/binary,
        " "
        "ORDER BY a.role DESC, c.created_at DESC"
    >>,
    elib_pg:query(Sql, [Uid | Params]).

%% W07.b（C2 已订阅频道 cursor 协议）：keyset 分页，稳定排序 s.id DESC
%% （channel_subscription.id BIGINT PK，重新激活复用 id → 稳定）；q 为
%% 授权交集内 c.name ILIKE（$4）；投影含 cursor_id（=s.id，作下一页上界）。
%% 注意 ?CHANNEL_SAFE_COLUMNS 在 channel_logic_message 定义，此处直接以
%% 同一列清单内联（列变更时两处需同改——以逻辑层 spec 注释提示）。
-spec list_subscribed_keyset(integer(), integer(), pos_integer(), binary()) ->
    {ok, list(map())} | {error, any()}.
list_subscribed_keyset(Uid, BeforeId, Limit, Q) ->
    Tb = tablename(),
    SubTb = channel_subscription_repo:tablename(),
    AdminTb = channel_admin_repo:tablename(),
    Access = organization_resource_access_repo:resource_predicate_sql(
        <<"c.scope">>, <<"c.workspace_id">>, <<"$1">>
    ),
    {QSql, Params} = name_q_clause(Q, 4),
    Sql =
        <<
            "SELECT sel.id,sel.name,sel.description,sel.avatar,sel.custom_id,"
            "sel.creator_uid,sel.subscriber_count,sel.is_verified,sel.tags,"
            "sel.visibility,sel.access_type,sel.join_policy,sel.created_at,"
            "sel.updated_at,sel.cursor_id,COALESCE(a.role, 0) AS user_role,"
            "true AS is_subscribed "
            "FROM (SELECT c.*, s.id AS cursor_id FROM ",
            Tb/binary,
            " c INNER JOIN ",
            SubTb/binary,
            " s ON c.id = s.channel_id ",
            "WHERE s.user_id = $1 AND s.status = 1 AND c.status = 1 AND ",
            Access/binary,
            " AND s.id < $2",
            QSql/binary,
            " ORDER BY s.id DESC LIMIT $3) sel ",
            "LEFT JOIN ",
            AdminTb/binary,
            " a ON a.channel_id = sel.id AND a.user_id = $1",
            " ORDER BY sel.cursor_id DESC"
        >>,
    elib_pg:query(Sql, [Uid, BeforeId, Limit | Params]).

%% W07.b（C2 我管理频道 cursor 协议）：keyset 分页，稳定排序 c.id DESC；
%% cursor_id=c.id。
-spec list_managed_keyset(integer(), integer(), pos_integer(), binary()) ->
    {ok, list(map())} | {error, any()}.
list_managed_keyset(Uid, BeforeId, Limit, Q) ->
    Tb = tablename(),
    AdminTb = channel_admin_repo:tablename(),
    Access = organization_resource_access_repo:resource_predicate_sql(
        <<"c.scope">>, <<"c.workspace_id">>, <<"$1">>
    ),
    {QSql, Params} = name_q_clause(Q, 4),
    Sql =
        <<
            "SELECT c.*, a.role AS user_role, true AS is_subscribed, c.id AS cursor_id "
            "FROM ",
            Tb/binary,
            " c INNER JOIN ",
            AdminTb/binary,
            " a ON c.id = a.channel_id ",
            "WHERE a.user_id = $1 AND c.status = 1 AND ",
            Access/binary,
            " AND c.id < $2",
            QSql/binary,
            " ORDER BY c.id DESC LIMIT $3"
        >>,
    elib_pg:query(Sql, [Uid, BeforeId, Limit | Params]).

%% W07.a：q 子句构造。空 q → {<<>>, []}（SQL 逐字节同旧路径）；非空 →
%% {" AND c.name ILIKE $N", [pattern]}（trim + 64 截断 + escape_like）。
-spec name_q_clause(binary(), pos_integer()) -> {binary(), [binary()]}.
name_q_clause(Q, _N) when is_binary(Q), Q =:= <<>> ->
    {<<>>, []};
name_q_clause(Q, N) when is_binary(Q) ->
    Q2 = elib_str:trunc(string:trim(Q), 64),
    case Q2 of
        <<>> ->
            {<<>>, []};
        _ ->
            Pattern = <<"%", (elib_pg:escape_like(Q2))/binary, "%">>,
            NBin = elib_cnv:safe_to_binary(N),
            {<<" AND c.name ILIKE $", NBin/binary>>, [Pattern]}
    end.

%% @doc 工作区频道列表（双体验 v2.5.2 T5：scope 严格分区）
%% 命中部分索引 i_channel_scope_ws（00000077）；personal 列表接口不受影响。
%% 默认 active：调用方不传 status 时与引入过滤前的行为逐字节一致。
-spec list_workspace_channels(integer(), integer()) -> {ok, list(map())} | {error, any()}.
list_workspace_channels(WorkspaceId, Limit) ->
    list_workspace_channels(WorkspaceId, Limit, <<"active">>).

%% @doc 工作区频道列表（带归档可见性过滤；GZAPP-05 治理面用）。
%%
%% status = active（默认）| archived | all；未知值一律折叠为 active——
%% 过滤意图不能靠拼 SQL 字符串表达（原实现把 status 子句写死在 SQL 里，
%% 归档频道在任何公开面都不可枚举，归档后「恢复」入口因此不可达）。
%% 三个分支都是常量片段，不接受外部拼接。
-spec list_workspace_channels(integer(), integer(), binary()) ->
    {ok, list(map())} | {error, any()}.
list_workspace_channels(WorkspaceId, Limit, Status) ->
    Tb = tablename(),
    StatusSql =
        case Status of
            <<"all">> -> <<"">>;
            <<"archived">> -> <<"AND c.status = 0 ">>;
            _ -> <<"AND c.status = 1 ">>
        end,
    Sql = <<
        "SELECT c.* FROM ",
        Tb/binary,
        " c "
        "WHERE c.workspace_id = $1 AND c.scope = 'workspace' ",
        StatusSql/binary,
        "ORDER BY c.created_at DESC, c.id DESC LIMIT $2"
    >>,
    elib_pg:query(Sql, [WorkspaceId, Limit]).

%% Keyset pages use immutable ID order; legacy lists retain created_at ordering.
workspace_channel_page(WsId, Cursor, Limit, Status) ->
    workspace_channel_page(WsId, Cursor, Limit, Status, <<>>).

%% W07.a（C2 工作区频道目录）：可选服务端 q（目录授权内 name ILIKE，$5）。
workspace_channel_page(WsId, Cursor, Limit, Status, Q) ->
    {QSql, Params} = name_q_clause(Q, 5),
    Sql = <<
        "SELECT c.* FROM channel c WHERE c.workspace_id=$1 AND c.scope='workspace' "
        "AND ($2::bigint=0 OR c.id<$2) "
        "AND ($3::text='all' OR c.status=CASE WHEN $3='archived' THEN 0 ELSE 1 END) ",
        QSql/binary,
        " ORDER BY c.id DESC LIMIT $4"
    >>,
    elib_pg:query(Sql, [WsId, Cursor, Status, Limit | Params]).

%% @doc 更新频道信息
%% @param ChannelId 频道ID
%% @param Data 要更新的数据
%% @return {ok, Count} | {error, Reason}
-spec update(integer(), map()) -> {ok, non_neg_integer()} | {error, any()}.
update(ChannelId, Data) ->
    Tb = tablename(),
    UpdateData = maps:without([<<"id">>], Data),
    elib_pg:update(Tb, UpdateData, <<"id = $1">>, [ChannelId]).

%% @doc 事务内更新频道信息（归档写守卫同事务，DS 层 workspace_guard:write_tx 调用）
-spec update_tx(any(), integer(), map()) -> {ok, non_neg_integer()} | {error, any()}.
update_tx(Conn, ChannelId, Data) ->
    Tb = tablename(),
    UpdateData = maps:without([<<"id">>], Data),
    {Sql, Params} = elib_pg_sql:update(Tb, UpdateData, <<"id = $1">>, [ChannelId]),
    elib_pg:execute_count(Conn, Sql, Params).

-spec feed_owner_tx(pid(), pos_integer(), read | lock) -> {ok, [map()]} | {error, term()}.
feed_owner_tx(Conn, Channel, Mode) ->
    Query = <<"SELECT journal_feed_owned FROM public.channel WHERE id=$1">>,
    Sql =
        case Mode of
            read -> Query;
            lock -> <<Query/binary, " FOR UPDATE">>
        end,
    elib_pg:query(Conn, Sql, [Channel]).

-spec owned_feed_ids_after(non_neg_integer(), pos_integer()) -> {ok, [map()]} | {error, term()}.
owned_feed_ids_after(After, Limit) ->
    elib_pg:query(
        <<
            "SELECT id FROM public.channel WHERE journal_feed_owned AND status=1 "
            "AND id>$1 ORDER BY id LIMIT $2"
        >>,
        [After, Limit]
    ).

-spec feed_status_tx(pid(), pos_integer()) -> {ok, [map()]} | {error, term()}.
feed_status_tx(Conn, Channel) ->
    Sql =
        <<"SELECT CASE WHEN c.status=1 AND (c.scope='personal' OR ",
            "(c.scope='workspace' AND w.status='active')) THEN 1 ELSE 0 END AS status,",
            "c.scope,c.visibility,c.access_type,w.organization_id,c.workspace_id ",
            "FROM public.channel c LEFT JOIN public.workspace w ON w.id=c.workspace_id WHERE c.id=$1">>,
    elib_pg:query(Conn, Sql, [Channel]).

lock_feed_parent_tx(Conn, Channel) ->
    OrgSql =
        <<"SELECT o.id FROM public.channel c JOIN public.workspace w ON w.id=c.workspace_id ",
            "JOIN public.organization o ON o.id=w.organization_id ",
            "WHERE c.id=$1 AND c.scope='workspace' FOR UPDATE OF o">>,
    case elib_pg:query(Conn, OrgSql, [Channel]) of
        {ok, _} -> lock_feed_workspace_tx(Conn, Channel);
        {error, _} = Error -> Error
    end.

lock_feed_workspace_tx(Conn, Channel) ->
    %% Advance the row version without invoking the existing status mutation guards.
    Sql =
        <<"UPDATE public.workspace w SET version=w.version FROM public.channel c ",
            "WHERE w.id=c.workspace_id AND c.id=$1 AND c.scope='workspace' ",
            "RETURNING w.id,w.organization_id">>,
    elib_pg:query(Conn, Sql, [Channel]).

workspace_owned_feeds_tx(Conn, Workspace) ->
    Sql =
        <<"SELECT c.id FROM public.workspace w JOIN public.channel c ON c.workspace_id=w.id ",
            "WHERE w.id=$1 AND c.scope='workspace' AND c.journal_feed_owned ORDER BY c.id FOR UPDATE OF w">>,
    elib_pg:query(Conn, Sql, [Workspace]).

set_workspace_feed_status_context_tx(Conn, Workspace) ->
    set_feed_context_tx(Conn, <<"imboy.workspace_feed_status_change">>, Workspace).

-spec set_feed_status_context_tx(pid(), pos_integer()) -> ok | {error, term()}.
set_feed_status_context_tx(Conn, Channel) ->
    set_feed_context_tx(Conn, <<"imboy.channel_feed_status_change">>, Channel).

set_feed_context_tx(Conn, Setting, Resource) ->
    Sql = <<"SELECT set_config($1,$2,true) AS resource">>,
    Id = integer_to_binary(Resource),
    case elib_pg:query(Conn, Sql, [Setting, Id]) of
        {ok, [#{<<"resource">> := Id}]} -> ok;
        {error, _} = Error -> Error;
        _ -> {error, invalid_channel_feed_status_context}
    end.

-spec mark_feed_owned_tx(pid(), pos_integer()) -> {ok, non_neg_integer()} | {error, term()}.
mark_feed_owned_tx(Conn, Channel) ->
    Sql =
        <<"UPDATE public.channel SET journal_feed_owned=true WHERE id=$1 AND NOT journal_feed_owned">>,
    elib_pg:execute_count(Conn, Sql, [Channel]).

-spec exists_for_role_tx(pid(), pos_integer()) -> {ok, boolean()} | {error, term()}.
exists_for_role_tx(Conn, ChannelId) ->
    Tb = tablename(),
    Sql = <<"SELECT status FROM ", Tb/binary, " WHERE id = $1">>,
    case elib_pg:query(Conn, Sql, [ChannelId]) of
        {ok, []} -> {ok, false};
        {ok, [#{<<"status">> := Status}]} when is_integer(Status) -> {ok, Status >= 0};
        {error, _} = Error -> Error;
        _ -> {error, invalid_channel_lifecycle}
    end.

%% @doc 删除频道（软删除）
%% @param ChannelId 频道ID
%% @return {ok, Count} | {error, Reason}
-spec delete(integer()) -> {ok, non_neg_integer()} | {error, any()}.
delete(ChannelId) ->
    elib_pg:with_tx(fun(Conn) -> delete_tx(Conn, ChannelId) end).

%% @doc 事务内软删频道（归档写守卫同事务）
-spec delete_tx(any(), integer()) -> {ok, non_neg_integer()} | {error, any()}.
delete_tx(Conn, ChannelId) ->
    ok = workspace_guard:abort_on_error(
        micro_community_binding_repo:guard_channel_tx(Conn, ChannelId)
    ),
    Tb = tablename(),
    {Sql, Params} = elib_pg_sql:update(Tb, #{status => -1}, <<"id = $1 AND status <> -1">>, [
        ChannelId
    ]),
    elib_pg:execute_count(Conn, Sql, Params).

%% @doc 事务内归档频道（GZAPP-02/G4：复用 status 软删列语义——
%% 归档= status 1→0（禁用），与删除（→-1）区分、可经 restore_tx 恢复；
%% WHERE 带 status=1 前置条件，0 行更新 = 已归档/已删除（幂等裁决在 DS/Logic）。
-spec archive_tx(any(), integer(), binary()) -> {ok, non_neg_integer()} | {error, any()}.
archive_tx(Conn, ChannelId, Now) ->
    Sql =
        <<"UPDATE ", (tablename())/binary,
            " SET status = 0, updated_at = $1 WHERE id = $2 AND status = 1">>,
    elib_pg:execute_count(Conn, Sql, [Now, ChannelId]).

%% @doc 事务内恢复频道（GZAPP-02/G4：status 0→1；WHERE 限定 status=0——
%% 已删除（-1）的频道不可恢复，0 行更新 = 非归档态（active/已删除））。
-spec restore_tx(any(), integer(), binary()) -> {ok, non_neg_integer()} | {error, any()}.
restore_tx(Conn, ChannelId, Now) ->
    Sql =
        <<"UPDATE ", (tablename())/binary,
            " SET status = 1, updated_at = $1 WHERE id = $2 AND status = 0">>,
    elib_pg:execute_count(Conn, Sql, [Now, ChannelId]).

%% @doc 增减订阅者数量
%% @param ChannelId 频道ID
%% @param Delta 变化量（正数增加，负数减少）
%% @return {ok, Count} | {error, Reason}
-spec increment_subscribers(integer(), integer()) -> {ok, non_neg_integer()} | {error, any()}.
increment_subscribers(ChannelId, Delta) ->
    Tb = tablename(),
    Op =
        case true of
            _ when Delta > 0 -> <<"+">>;
            _ -> <<"-">>
        end,
    DeltaAbs = abs(Delta),
    Sql =
        <<"UPDATE ", Tb/binary, " SET subscriber_count = subscriber_count ", Op/binary,
            " $1, "
            "updated_at = CURRENT_TIMESTAMP "
            "WHERE id = $2 AND status = 1">>,
    elib_pg:execute_count(Sql, [DeltaAbs, ChannelId]).

-spec increment_subscribers(any(), integer(), integer()) ->
    {ok, non_neg_integer()} | {error, any()}.
increment_subscribers(Conn, ChannelId, Delta) ->
    Tb = tablename(),
    Op =
        case true of
            _ when Delta > 0 -> <<"+">>;
            _ -> <<"-">>
        end,
    DeltaAbs = abs(Delta),
    Sql =
        <<"UPDATE ", Tb/binary, " SET subscriber_count = subscriber_count ", Op/binary,
            " $1, "
            "updated_at = CURRENT_TIMESTAMP "
            "WHERE id = $2 AND status = 1">>,
    elib_pg:execute_count(Conn, Sql, [DeltaAbs, ChannelId]).

%% @doc 搜索频道
%% @param Keyword 搜索关键词
%% @param Limit 返回数量限制
%% @param Column 要查询的列名
%% @return {ok, Rows} | {error, Reason}
-spec search(binary(), integer(), binary()) -> {ok, list(map())} | {error, any()}.
search(Keyword, Limit, Column) ->
    Tb = tablename(),
    Pattern = <<"%", Keyword/binary, "%">>,
    Sql =
        <<"SELECT ", Column/binary, " FROM ", Tb/binary,
            %% GZAPP-02/G5：企业频道内部化——搜索面排除 workspace scope
            %% G-C02：私有频道（visibility=1）不进公开搜索结果，
            %% 与 list_discover/2 同口径（迁移 00000072：0 public / 1 private）
            " WHERE status = 1 AND visibility = 0 AND scope <> 'workspace' ",
            "AND (name LIKE $1 OR description LIKE $1 OR custom_id LIKE $1) "
            "ORDER BY subscriber_count DESC LIMIT $2">>,
    elib_pg:query(Sql, [Pattern, Limit]).

%% @doc 获取发现频道列表（推荐频道）
%% 返回公开的、活跃的频道，按订阅数和创建时间排序
%% @param Limit 返回数量限制
%% @param Column 要查询的列名
%% @return {ok, Rows} | {error, Reason}
-spec list_discover(integer(), binary()) -> {ok, list(map())} | {error, any()}.
list_discover(Limit, Column) ->
    Tb = tablename(),
    Sql =
        <<"SELECT ", Column/binary, " FROM ", Tb/binary,
            % visibility=0 表示公开频道
            %% GZAPP-02/G5：企业频道内部化——发现面排除 workspace scope
            " WHERE status = 1 AND visibility = 0 AND scope <> 'workspace' ",
            "ORDER BY subscriber_count DESC, created_at DESC LIMIT $1">>,
    elib_pg:query(Sql, [Limit]).

%% ===================================================================
%% 统计相关函数
%% ===================================================================

%% @doc 获取频道反应总数
-spec get_reaction_count(integer()) -> {ok, integer()}.
get_reaction_count(ChannelId) ->
    Sql = <<"SELECT COUNT(*) FROM channel_reaction WHERE channel_id = $1">>,
    case elib_pg:one(Sql, [ChannelId]) of
        {ok, #{<<"count">> := Count}} -> {ok, Count};
        _ -> {ok, 0}
    end.

%% @doc 检查用户是否已阅读消息
-spec has_viewed_message(integer(), integer()) -> boolean().
has_viewed_message(MessageId, UserId) ->
    Sql = <<"SELECT 1 FROM channel_message_view WHERE message_id = $1 AND user_id = $2 LIMIT 1">>,
    case elib_pg:one(Sql, [MessageId, UserId]) of
        {ok, _} -> true;
        _ -> false
    end.

%% @doc 插入消息阅读记录
-spec insert_message_view(integer(), integer(), integer(), integer()) ->
    {ok, integer()} | {error, term()}.
insert_message_view(ChannelId, MessageId, UserId, ViewedAt) ->
    Id = elib_tsid:generate(channel_message_view),
    Sql = <<
        "INSERT INTO channel_message_view (id, channel_id, message_id, user_id, viewed_at) "
        "VALUES ($1, $2, $3, $4, $5) "
        "ON CONFLICT (message_id, user_id) DO NOTHING"
    >>,
    case elib_pg:execute(Sql, [Id, ChannelId, MessageId, UserId, ViewedAt]) of
        {ok, _Count} -> {ok, Id};
        {error, _} = Err -> Err
    end.

%% @doc 事务内插入消息阅读记录（派生读写：archived 时由守卫 skip，不落库）
-spec insert_message_view_tx(any(), integer(), integer(), integer(), binary()) ->
    {ok, integer()} | {error, term()}.
insert_message_view_tx(Conn, ChannelId, MessageId, UserId, ViewedAt) ->
    Id = elib_tsid:generate(channel_message_view),
    Sql = <<
        "INSERT INTO channel_message_view (id, channel_id, message_id, user_id, viewed_at) "
        "VALUES ($1, $2, $3, $4, $5) "
        "ON CONFLICT (message_id, user_id) DO NOTHING"
    >>,
    case elib_pg:execute(Conn, Sql, [Id, ChannelId, MessageId, UserId, ViewedAt]) of
        {ok, _Count} -> {ok, Id};
        {error, _} = Err -> Err
    end.

%% @doc 插入消息反应
-spec insert_reaction(integer(), integer(), integer(), binary(), integer()) ->
    {ok, integer()} | {error, term()}.
insert_reaction(ChannelId, MessageId, UserId, ReactionType, CreatedAt) ->
    Id = elib_tsid:generate(channel),
    Sql = <<
        "INSERT INTO channel_reaction (id, channel_id, message_id, user_id, reaction_type, created_at) "
        "VALUES ($1, $2, $3, $4, $5, $6) "
        "ON CONFLICT (message_id, user_id, reaction_type) DO NOTHING"
    >>,
    case elib_pg:execute(Sql, [Id, ChannelId, MessageId, UserId, ReactionType, CreatedAt]) of
        {ok, _Count} -> {ok, Id};
        {error, _} = Err -> Err
    end.

%% @doc 事务内插入消息反应（归档写守卫同事务）
-spec insert_reaction_tx(any(), integer(), integer(), integer(), binary(), binary()) ->
    {ok, integer()} | {error, term()}.
insert_reaction_tx(Conn, ChannelId, MessageId, UserId, ReactionType, CreatedAt) ->
    Id = elib_tsid:generate(channel),
    Sql = <<
        "INSERT INTO channel_reaction (id, channel_id, message_id, user_id, reaction_type, created_at) "
        "VALUES ($1, $2, $3, $4, $5, $6) "
        "ON CONFLICT (message_id, user_id, reaction_type) DO NOTHING"
    >>,
    case elib_pg:execute(Conn, Sql, [Id, ChannelId, MessageId, UserId, ReactionType, CreatedAt]) of
        {ok, _Count} -> {ok, Id};
        {error, _} = Err -> Err
    end.

%% @doc 批量查询用户对一组消息已添加的反应（避免 N+1）
%% 返回行形如 #{<<"message_id">> => Mid, <<"reaction_type">> => <<"like">>}
-spec list_user_reactions(integer(), [integer()]) -> {ok, [map()]} | {error, term()}.
%% 不加 is_list(MessageIds) 守卫：对已声明 [integer()] 的参数做冗余守卫细化
%% 触发 Gradualizer pick_value(none()) 崩溃（崩溃家族配方 b'，2026-10-04）；
%% [] 短路子句保留（子句分裂无毒）。非列表入参由 ANY($2) 绑定报 {error, _}。
list_user_reactions(_UserId, []) ->
    {ok, []};
list_user_reactions(UserId, MessageIds) ->
    Sql = <<
        "SELECT message_id, reaction_type FROM channel_reaction "
        "WHERE user_id = $1 AND message_id = ANY($2)"
    >>,
    elib_pg:query(Sql, [UserId, MessageIds]).

%% @doc 删除消息反应
-spec delete_reaction(integer(), integer(), integer(), binary()) ->
    {ok, non_neg_integer()} | {error, term()}.
delete_reaction(ChannelId, MessageId, UserId, ReactionType) ->
    Sql = <<
        "DELETE FROM channel_reaction "
        "WHERE channel_id = $1 AND message_id = $2 AND user_id = $3 AND reaction_type = $4"
    >>,
    elib_pg:execute_count(Sql, [ChannelId, MessageId, UserId, ReactionType]).

%% @doc 事务内删除消息反应（归档写守卫同事务）
-spec delete_reaction_tx(any(), integer(), integer(), integer(), binary()) ->
    {ok, non_neg_integer()} | {error, term()}.
delete_reaction_tx(Conn, ChannelId, MessageId, UserId, ReactionType) ->
    Sql = <<
        "DELETE FROM channel_reaction "
        "WHERE channel_id = $1 AND message_id = $2 AND user_id = $3 AND reaction_type = $4"
    >>,
    elib_pg:execute_count(Conn, Sql, [ChannelId, MessageId, UserId, ReactionType]).

%% @doc 获取频道每日统计数据
-spec get_daily_stats(integer(), integer()) -> {ok, list(map())} | {error, term()}.
get_daily_stats(ChannelId, Days) ->
    Sql = <<
        "SELECT channel_id, stats_date, new_subscribers, unsubscribers, net_subscribers, "
        "messages_count, total_views, total_reactions, active_viewers "
        "FROM channel_stats_daily "
        "WHERE channel_id = $1 AND stats_date >= CURRENT_DATE - INTERVAL '1 day' * $2 "
        "ORDER BY stats_date DESC"
    >>,
    elib_pg:query(Sql, [ChannelId, Days]).

%% ===================================================================
%% Internal Function Definitions
%% ===================================================================

-spec normalize_since_param(integer() | binary() | term()) -> binary().
normalize_since_param(Since) when is_integer(Since), Since >= 0 ->
    elib_dt:to_rfc3339(Since, millisecond);
normalize_since_param(SinceBin) when is_binary(SinceBin), SinceBin =/= <<>> ->
    case elib_type:is_numeric(SinceBin) of
        true ->
            elib_dt:to_rfc3339(binary_to_integer(SinceBin), millisecond);
        false ->
            SinceBin
    end;
normalize_since_param(_) ->
    <<"1970-01-01T00:00:00Z">>.

%% ===================================================================
%% V2.1 Internal 只读面（INT-30/31 adapter）
%% ===================================================================

%% @doc INT-31 详情定位（channel W 须经 workspace 归属 Org；scope=workspace
%% AND status=1 强制——plan §6.2/§10.2）。跨 Org / 个人频道 / 非 status=1 /
%% 不存在 → {error, not_found}（同体，不泄露存在性）。
-spec internal_find_tx(any(), integer(), integer()) ->
    {ok, map()} | {error, not_found | term()}.
internal_find_tx(Conn, OrgId, ChannelId) when
    is_integer(OrgId), is_integer(ChannelId), ChannelId > 0
->
    Sql =
        <<"SELECT c.id, c.workspace_id, c.name, c.description,",
            " c.subscriber_count, c.version, c.created_at FROM ", (tablename())/binary, " c",
            " JOIN workspace w ON w.id = c.workspace_id",
            " WHERE c.id = $1 AND w.organization_id = $2",
            " AND w.status = 'active' AND c.scope = 'workspace' AND c.status = 1", " LIMIT 1">>,
    case elib_pg:query(Conn, Sql, [ChannelId, OrgId]) of
        {ok, [Row | _]} -> {ok, Row};
        {ok, []} -> {error, not_found};
        {error, Reason} -> {error, Reason}
    end.

%% @doc INT-30 keyset 列表（workspace_id 必填由 handler 校验后传入；
%% scope=workspace AND status=1 强制过滤）。排序 created_at DESC, id DESC。
%% Grant 覆盖判定由 handler 经 boundary enforce（INT-30，workspace kind）
%% 承担，本查询不重复覆盖谓词。
-spec internal_page_tx(
    any(), integer(), undefined | {binary(), integer()}, pos_integer()
) -> {ok, [map()]} | {error, term()}.
internal_page_tx(Conn, WsId, Pivot, Limit) when
    is_integer(WsId), is_integer(Limit), Limit > 0
->
    {KeysetClause, Params0} =
        case Pivot of
            undefined ->
                {<<>>, []};
            {CreatedAt, Id} ->
                {<<" AND (c.created_at, c.id) < ($2, $3)">>, [CreatedAt, Id]}
        end,
    Sql =
        <<"SELECT c.id, c.workspace_id, c.name, c.subscriber_count, c.version, c.created_at",
            " FROM ", (tablename())/binary, " c",
            " WHERE c.workspace_id = $1 AND c.scope = 'workspace' AND c.status = 1",
            KeysetClause/binary, " ORDER BY c.created_at DESC, c.id DESC", " LIMIT $",
            (integer_to_binary(2 + length(Params0)))/binary>>,
    case elib_pg:query(Conn, Sql, [WsId] ++ Params0 ++ [Limit]) of
        {ok, Rows} -> {ok, Rows};
        {error, Reason} -> {error, Reason}
    end.

%% Organization-scoped lookup includes archived rows only for authorized idempotent replay.
internal_write_find_tx(Conn, Org, Id, Lock) ->
    Suffix =
        case Lock of
            true -> <<" FOR UPDATE OF c">>;
            false -> <<>>
        end,
    Sql = <<
        "SELECT c.id,c.workspace_id,c.name,c.description,c.avatar,c.creator_uid,"
        "c.visibility,c.access_type,c.join_policy,c.status,c.subscriber_count,c.version,"
        "c.created_at,c.updated_at FROM ",
        (tablename())/binary,
        " c JOIN workspace w ON w.id=c.workspace_id WHERE c.id=$1 "
        "AND w.organization_id=$2 AND c.scope='workspace'",
        Suffix/binary
    >>,
    case elib_pg:query(Conn, Sql, [Id, Org]) of
        {ok, [Row]} -> {ok, Row};
        {ok, []} -> {error, not_found};
        {error, R} -> {error, R}
    end.

%% Lock Organization qualification before Workspace, matching organization governance order.
internal_creator_org_tx(Conn, Org, Uid) ->
    case
        elib_pg:query(
            Conn,
            <<"SELECT owner_id FROM organization WHERE id=$1 AND status='active' FOR SHARE">>,
            [Org]
        )
    of
        {ok, [#{<<"owner_id">> := Uid}]} ->
            ok;
        {ok, [_]} ->
            case
                elib_pg:query(
                    Conn,
                    <<
                        "SELECT user_id FROM organization_member WHERE organization_id=$1 "
                        "AND user_id=$2 AND status='active' FOR SHARE"
                    >>,
                    [Org, Uid]
                )
            of
                {ok, [_]} -> ok;
                {ok, []} -> {error, forbidden};
                {error, R} -> {error, R}
            end;
        {ok, []} ->
            {error, forbidden};
        {error, R} ->
            {error, R}
    end.

%% Parent Workspace is already locked; lock active member and Human account next.
internal_creator_tx(Conn, _Org, Ws, Uid) ->
    Sql = <<
        "SELECT wm.role FROM workspace_member wm JOIN \"user\" u ON u.id=wm.user_id "
        "WHERE wm.workspace_id=$1 AND wm.user_id=$2 AND wm.status='active' "
        "AND wm.role IN ('owner','member') AND u.status=1 FOR SHARE OF wm,u"
    >>,
    case elib_pg:query(Conn, Sql, [Ws, Uid]) of
        {ok, [_]} -> ok;
        {ok, []} -> {error, forbidden};
        {error, R} -> {error, R}
    end.
