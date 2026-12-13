-module(channel_admin_repo).
%%%
% channel_admin_repo 是 channel_admin repository 缩写
% 频道管理员数据仓库层
%%%

-export([tablename/0]).
-export([find_tx/3, get_role_tx/3]).
-export([role_snapshot_tx/3, posting_users_tx/2]).
-export([add/1]).
-export([add/2]).
-export([find/2]).
-export([list_by_channel/1]).
-export([delete/2]).
-export([delete_tx/3]).
-export([is_admin/2]).
-export([get_role/2]).
-export([update_role/3]).
-export([update_role_tx/4]).

-ifdef(EUNIT).
-include_lib("eunit/include/eunit.hrl").
-endif.
-include_lib("kernel/include/logger.hrl").
-include("log.hrl").

%% ===================================================================
%% API functions
%% ===================================================================

%% @doc 获取频道管理员表的表名
-spec tablename() -> binary().
tablename() ->
    elib_pg_sql:public_tablename(<<"channel_admin">>).

-spec posting_users_tx(pid(), pos_integer()) -> {ok, [map()]} | {error, term()}.
posting_users_tx(Conn, Channel) ->
    Sql =
        <<"SELECT user_id FROM public.channel_admin WHERE channel_id=$1 AND role BETWEEN 1 AND 3 ",
            "UNION SELECT creator_uid AS user_id FROM public.channel WHERE id=$1 ORDER BY user_id">>,
    elib_pg:query(Conn, Sql, [Channel]).

-spec role_snapshot_tx(pid(), pos_integer(), pos_integer()) -> {ok, 0..3} | {error, term()}.
role_snapshot_tx(Conn, ChannelId, Uid) ->
    Tb = tablename(),
    Parent = organization_resource_access_repo:workspace_predicate_sql(
        <<"c.workspace_id">>, <<"$2">>
    ),
    Sql =
        <<"SELECT CASE WHEN c.scope='workspace' AND NOT ", Parent/binary,
            " THEN 0 ELSE coalesce(a.role,CASE WHEN c.creator_uid=$2 THEN 3 ELSE 0 END) END AS role ",
            "FROM public.channel c LEFT JOIN ", Tb/binary,
            " a ON a.channel_id=c.id AND a.user_id=$2 ", "WHERE c.id=$1">>,
    case elib_pg:query(Conn, Sql, [ChannelId, Uid]) of
        {ok, []} -> {ok, 0};
        {ok, [#{<<"role">> := Role}]} when is_integer(Role), Role >= 0, Role =< 3 -> {ok, Role};
        {error, _} = Error -> Error;
        _ -> {error, invalid_channel_admin_role}
    end.

%% @doc 添加管理员
-spec add(map()) -> {ok, integer()} | {error, term()}.
add(Data) ->
    Tb = tablename(),
    Id = elib_tsid:generate(channel_admin),
    Data2 = Data#{<<"id">> => Id},
    {Sql, Params} = elib_pg_sql:insert(Tb, Data2),
    case elib_pg:query(Sql, Params) of
        {ok, _Count} -> {ok, Id};
        {error, _} = Err -> Err
    end.

%% @doc 添加管理员（使用连接）
-spec add(any(), map()) -> {ok, integer()} | {error, term()}.
add(Conn, Data) ->
    Tb = tablename(),
    Id = elib_tsid:generate(channel_admin),
    Data2 = Data#{<<"id">> => Id},
    {Sql, Params} = elib_pg_sql:insert(Tb, Data2),
    case elib_pg:query(Conn, Sql, Params) of
        {ok, _Count} -> {ok, Id};
        {error, _} = Err -> Err
    end.

%% @doc 查找管理员记录
-spec find(integer(), integer()) -> map() | #{}.
find(ChannelId, Uid) ->
    case lookup_admin(ChannelId, Uid) of
        {ok, Row} -> Row;
        {error, _} -> #{}
    end.

lookup_admin(ChannelId, Uid) ->
    Tb = tablename(),
    Sql = <<"SELECT * FROM ", Tb/binary, " WHERE channel_id = $1 AND user_id = $2 LIMIT 1">>,
    elib_pg:one(Sql, [ChannelId, Uid]).

%% @doc 事务内查找管理员记录（R3-5：授权判定与写操作同事务同 Conn）。
%% 语义与 find/2 一致（无行返回 #{}），只是读的是本事务快照。
-spec find_tx(any(), integer(), integer()) -> map().
find_tx(Conn, ChannelId, Uid) ->
    Tb = tablename(),
    Sql = <<"SELECT * FROM ", Tb/binary, " WHERE channel_id = $1 AND user_id = $2 LIMIT 1">>,
    %% 事务内快照读（R3-5）：elib_pg:query/3 首参为 Conn，直接用本事务连接。
    case elib_pg:query(Conn, Sql, [ChannelId, Uid]) of
        {ok, [Row | _]} -> Row;
        _ -> #{}
    end.

%% @doc 事务内角色读取（镜像 get_role/2 的双源：管理员行优先）。
-spec get_role_tx(any(), integer(), integer()) -> integer().
get_role_tx(Conn, ChannelId, Uid) ->
    Admin = find_tx(Conn, ChannelId, Uid),
    maps:get(<<"role">>, Admin, 0).

%% @doc 查询频道的管理员列表
-spec list_by_channel(integer()) -> {ok, list(map())} | {error, any()}.
list_by_channel(ChannelId) ->
    Tb = tablename(),
    UTb = user_repo:tablename(),
    Sql = <<
        "SELECT ca.*, u.nickname, u.avatar "
        "FROM ",
        Tb/binary,
        " ca LEFT JOIN ",
        UTb/binary,
        " u ON u.id = ca.user_id "
        "WHERE ca.channel_id = $1 ORDER BY ca.role DESC"
    >>,
    elib_pg:query(Sql, [ChannelId]).

%% @doc 删除管理员
-spec delete(integer(), integer()) -> {ok, non_neg_integer()} | {error, any()}.
delete(ChannelId, Uid) ->
    Tb = tablename(),
    Sql = <<"DELETE FROM ", Tb/binary, " WHERE channel_id = $1 AND user_id = $2">>,
    elib_pg:execute_count(Sql, [ChannelId, Uid]).

%% @doc 事务内删除管理员（归档写守卫同事务，DS 层 write_tx 调用）
-spec delete_tx(any(), integer(), integer()) -> {ok, non_neg_integer()} | {error, any()}.
delete_tx(Conn, ChannelId, Uid) ->
    Tb = tablename(),
    Sql = <<"DELETE FROM ", Tb/binary, " WHERE channel_id = $1 AND user_id = $2">>,
    elib_pg:execute_count(Conn, Sql, [ChannelId, Uid]).

%% @doc 检查用户是否为频道管理员
-spec is_admin(integer(), integer()) -> boolean().
is_admin(ChannelId, Uid) ->
    Admin = find(ChannelId, Uid),
    map_size(Admin) > 0.

%% @doc 获取用户在频道的角色
%% @return 0: 非管理员 1: 编辑 2: 管理员 3: 创建者
-spec get_role(integer(), integer()) -> integer() | {error, term()}.
get_role(ChannelId, Uid) ->
    case lookup_admin(ChannelId, Uid) of
        {ok, Row} -> maps:get(<<"role">>, Row, 0);
        {error, _} = Error -> Error
    end.

%% @doc 更新管理员角色
-spec update_role(integer(), integer(), integer()) -> {ok, non_neg_integer()} | {error, any()}.
update_role(ChannelId, Uid, Role) ->
    Tb = tablename(),
    elib_pg:update(Tb, #{role => Role}, <<"channel_id = $1 AND user_id = $2">>, [ChannelId, Uid]).

%% @doc 事务内更新管理员角色（归档写守卫同事务）
-spec update_role_tx(any(), integer(), integer(), integer()) ->
    {ok, non_neg_integer()} | {error, any()}.
update_role_tx(Conn, ChannelId, Uid, Role) ->
    Tb = tablename(),
    {Sql, Params} =
        elib_pg_sql:update(Tb, #{role => Role}, <<"channel_id = $1 AND user_id = $2">>, [
            ChannelId, Uid
        ]),
    elib_pg:execute_count(Conn, Sql, Params).

%% ===================================================================
%% Internal Function Definitions
%% ===================================================================
