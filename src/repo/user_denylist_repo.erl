-module(user_denylist_repo).
%%%
% user_denylist 相关操作都放到该模块，存储库模块
% user_denylist related operations are put in this module, repository module
% 用户黑名单数据仓库层，提供用户黑名单信息的基础数据库操作
%%%

-export([tablename/0]).
-export([
    add/3,
    remove/2
]).
-export([in_denylist/2, add_tx/4, remove_tx/3, pair_denied_tx/3]).
-export([
    count_for_uid/1,
    page_for_uid/3
]).

-include_lib("eunit/include/eunit.hrl").

-include("log.hrl").
-include_lib("kernel/include/logger.hrl").
-include("common.hrl").

%% ===================================================================
%% API
%% ===================================================================

%% @doc 获取用户黑名单表的表名
%% @return 返回用户黑名单表的完整表名
-spec tablename() -> binary().
tablename() ->
    elib_pg_sql:public_tablename(<<"user_denylist">>).

%% @doc 统计用户黑名单数量
%% @param Uid 用户ID
%% @return Count 黑名单数量
%% @example user_denylist_repo:count_for_uid(107).
-spec count_for_uid(integer()) -> non_neg_integer().
count_for_uid(Uid) ->
    % user_id 是 bigint 类型，需要传入 integer
    elib_pg:pluck_value(tablename(), <<"count(*) as count">>, #{user_id => Uid}, #{}, 0).

%% @doc 分页查询用户黑名单
%% @param Uid 用户ID
%% @param Limit 查询结果数量限制
%% @param Offset 查询结果偏移量
%% @return {ok, Rows} 查询成功返回黑名单用户列表 | {error, Reason} 查询失败
%% @example user_denylist_repo:page_for_uid(1, 10, 0).
-spec page_for_uid(integer(), integer(), integer()) -> {ok, list(map())} | {error, any()}.
page_for_uid(Uid, Limit, Offset) when
    is_integer(Uid),
    Uid > 0,
    is_integer(Limit),
    Limit > 0,
    Limit =< 100,
    is_integer(Offset),
    Offset >= 0
->
    % Source = <<"JSON_UNQUOTE(json_extract(f.setting, '$.source')) AS source">>,
    Source = <<"f.setting::jsonb->>'source' AS source">>,
    Column =
        <<
            "d.denied_user_id, d.created_at, u.nickname, u.avatar, u.account, u.sign, f.remark,f.tag, u.gender,"
            " u.region,",
            Source/binary
        >>,

    UserTable = elib_pg_sql:public_tablename(<<"user">>),
    UserFTable = elib_pg_sql:public_tablename(<<"user_friend">>),
    %% A block survives unfriend. Keep profiles scoped to the owner's friend row.
    Tb = tablename(),
    Sql = <<
        "SELECT ",
        Column/binary,
        " FROM ",
        Tb/binary,
        " AS d ",
        "LEFT JOIN ",
        UserFTable/binary,
        " AS f ON f.from_user_id = d.user_id ",
        "AND f.to_user_id = d.denied_user_id ",
        "LEFT JOIN ",
        UserTable/binary,
        " AS u ON u.id = f.to_user_id ",
        "WHERE d.user_id = $1 ORDER BY d.created_at DESC, d.id DESC LIMIT $2 OFFSET $3"
    >>,
    case elib_pg:query(Sql, [Uid, Limit, Offset]) of
        {ok, Rows} ->
            {ok, [maps:filter(fun(_, V) -> V =/= null end, Row) || Row <- Rows]};
        {error, _} = Error ->
            Error
    end;
page_for_uid(_Uid, _Limit, _Offset) ->
    {error, invalid_params}.

%% @doc 添加用户到黑名单
%% @param Uid 用户ID
%% @param DeniedUserId 被加入黑名单的用户ID
%% @param Now 创建时间
%% @return {ok, Id} 添加成功返回记录ID
-spec add(integer(), integer(), binary()) -> {ok, integer()} | {error, any()}.
add(Uid, DeniedUserId, Now) ->
    insert(Uid, DeniedUserId, Now, fun elib_pg:execute/2).

-spec add_tx(pid(), integer(), integer(), binary()) -> {ok, integer()} | {error, term()}.
add_tx(Conn, Uid, DeniedUserId, Now) ->
    insert(Uid, DeniedUserId, Now, fun(Sql, Params) -> elib_pg:execute(Conn, Sql, Params) end).

insert(Uid, DeniedUserId, Now, Execute) ->
    Id = elib_tsid:generate(user_denylist),
    {Sql, Params} = elib_pg_sql:insert(tablename(), #{
        id => Id,
        user_id => Uid,
        denied_user_id => DeniedUserId,
        created_at => Now
    }),
    case Execute(Sql, Params) of
        {ok, _Count} -> {ok, Id};
        {error, _} = Err -> Err
    end.

%% @doc 从黑名单移除用户
%% @param Uid 用户ID
%% @param DeniedUid 被移除黑名单的用户ID
%% @return ok 移除成功 | {error, Reason} 移除失败
-spec remove(Uid :: integer(), DeniedUid :: integer()) -> ok | {error, any()}.
remove(Uid, DeniedUid) ->
    delete(Uid, DeniedUid, fun elib_pg:execute/2).

-spec remove_tx(pid(), integer(), integer()) -> ok | {error, term()}.
remove_tx(Conn, Uid, DeniedUid) ->
    delete(Uid, DeniedUid, fun(Sql, Params) -> elib_pg:execute(Conn, Sql, Params) end).

delete(Uid, DeniedUid, Execute) ->
    Tb = tablename(),
    Sql = <<"DELETE FROM ", Tb/binary, " WHERE user_id = $1 AND denied_user_id = $2">>,
    case Execute(Sql, [Uid, DeniedUid]) of
        {ok, _} -> ok;
        {error, Reason} -> {error, Reason}
    end.

-spec pair_denied_tx(pid(), pos_integer(), pos_integer()) -> {ok, boolean()} | {error, term()}.
pair_denied_tx(Conn, A, B) ->
    Tb = tablename(),
    Sql =
        <<"SELECT EXISTS (SELECT 1 FROM ", Tb/binary,
            " WHERE (user_id = $1 AND denied_user_id = $2)",
            " OR (user_id = $2 AND denied_user_id = $1)) AS denied">>,
    case elib_pg:query(Conn, Sql, [A, B]) of
        {ok, [#{<<"denied">> := Denied}]} when is_boolean(Denied) -> {ok, Denied};
        {error, _} = Error -> Error;
        _ -> {error, invalid_denylist_snapshot}
    end.

%% @doc 检查用户是否在黑名单中
%% @param Uid 用户ID
%% @param DeniedUid 被检查的用户ID
%% @return Count 在黑名单中返回1，否则返回0
%% @example user_denylist_repo:in_denylist(107, 62913).
%% @example user_denylist_repo:in_denylist(4, 1).
-spec in_denylist(integer(), integer()) -> integer().
in_denylist(Uid, DeniedUid) ->
    case
        elib_pg:pluck(
            tablename(),
            <<"count(*) as count">>,
            #{user_id => Uid, denied_user_id => DeniedUid},
            #{}
        )
    of
        {ok, Count} when is_integer(Count), Count >= 0 -> Count;
        {error, _} -> erlang:error(denylist_read_unavailable);
        _ -> erlang:error(denylist_read_unavailable)
    end.

%% ===================================================================
%% Internal Function Definitions
%% ===================================================================

%

%% ===================================================================
%% EUnit tests.
%% ===================================================================
