-module(msg_s2c_repo).
%%%
% msg_s2c_repo 是 msg_s2c repository 缩写
% 系统到用户消息数据仓库层，提供S2C消息的基础数据库操作
%%%

-include("log.hrl").

-export([tablename/0]).
-export([read/2]).
-export([read_msg/4]).
-export([write_msg/9, write_msg/10, insert_journal_notice_tx/6]).
-export([delete_msg/1]).
-export([delete_msg/2]).
-export([count_by_to_id/1]).
-export([delete_by_msg_id_and_to_id/2]).
-export([delete_by_msg_ids_and_to_id/2]).
-export([delete_overflow_msg/2]).

%% ===================================================================
%% API functions
%% ===================================================================

%% @doc 获取S2C消息表的表名
%% @return 返回S2C消息表的完整表名
-spec tablename() -> binary().
tablename() ->
    elib_pg_sql:public_tablename(<<"msg_s2c">>).

%% @doc 兼容旧入口：按接收者读取离线 S2C 消息
-spec read(integer(), integer()) -> {ok, list(map())} | {error, any()}.
read(ToUid, Limit) ->
    Column = <<
        "id, payload, from_id, to_id,\n"
        "        created_at, server_ts, msg_id, msg_type, action, e2ee"
    >>,
    Where = <<"WHERE to_id = $1">>,
    read_msg(Where, [ToUid], Column, Limit).

-spec read_msg(binary(), list(), binary(), integer()) -> {ok, list(map())} | {error, any()}.
read_msg(Where, Vals, Column, Limit) ->
    Tb = tablename(),
    % use index i_ToId
    % 动态计算 LIMIT 参数索引，并构建完整 SQL
    LimitIndex = length(Vals) + 1,
    Sql =
        <<"SELECT ", Column/binary, " FROM ", Tb/binary, " ", Where/binary,
            " ORDER BY id ASC LIMIT $", (integer_to_binary(LimitIndex))/binary>>,
    elib_pg:query(Sql, Vals ++ [Limit]).

%% @doc 写入S2C离线消息
%% @param CreatedAt 消息创建时间（RFC3339 binary）
%% @param Id 消息唯一ID
%% @param Payload 消息载荷（JSON binary）
%% @param FromId 发送者用户ID（integer，对应 bigint 列）
%% @param ToId 接收者用户ID（integer，对应 bigint 列）
%% @param ServerTS 服务器时间戳（RFC3339 binary）
%% @param Action S2C消息指令（如 notify, revoke, edit 等）
%% @param MsgType 消息类型（可选，默认为空）
%% @param E2EE 端到端加密信息（JSON map 或 null，S2C 消息通常为 null）
%% @return {ok, Result} | {error, Reason}
-spec write_msg(
    binary(), binary(), binary(), integer(), integer(), binary(), binary(), binary(), map() | null
) -> {ok, any()} | {error, any()}.
write_msg(CreatedAt, Id, Payload, FromId, ToId, ServerTS, Action, MsgType, E2EE) ->
    %% from_id 和 to_id 是 bigint 类型，需要传入 integer
    write_msg(
        elib_tsid:generate(msg_s2c),
        CreatedAt,
        Id,
        Payload,
        FromId,
        ToId,
        ServerTS,
        Action,
        MsgType,
        E2EE
    ).

%% staging 的固定主键和 created_at 让 worker 重试幂等，不生成重复通知行。
-spec write_msg(
    integer(),
    binary(),
    binary(),
    binary(),
    integer(),
    integer(),
    binary(),
    binary(),
    binary(),
    map() | binary() | null
) ->
    {ok, integer()} | {error, term()}.
write_msg(GenId, CreatedAt, Id, Payload, FromId, ToId, ServerTS, Action, MsgType, E2EE) ->
    Data = #{
        id => GenId,
        payload => Payload,
        from_id => FromId,
        to_id => ToId,
        created_at => CreatedAt,
        server_ts => ServerTS,
        msg_id => Id,
        action => Action,
        msg_type =>
            case MsgType of
                <<>> -> <<>>;
                _ -> MsgType
            end,
        e2ee =>
            case E2EE of
                <<>> -> null;
                null -> null;
                % map 需要 encode
                Map when is_map(Map) -> jsone:encode(Map, [native_utf8]);
                % 已经是 JSON binary（避免双重编码）
                Bin when is_binary(Bin) -> Bin;
                _ -> null
            end
    },
    {Sql, Params} = elib_pg_sql:insert(tablename(), Data),
    Same =
        <<" ON CONFLICT (id,created_at) DO UPDATE SET id=EXCLUDED.id WHERE ",
            "msg_s2c.msg_id=EXCLUDED.msg_id AND msg_s2c.to_id=EXCLUDED.to_id ",
            "AND msg_s2c.from_id=EXCLUDED.from_id AND msg_s2c.action=EXCLUDED.action ",
            "AND msg_s2c.payload=EXCLUDED.payload AND msg_s2c.msg_type=EXCLUDED.msg_type ",
            "AND msg_s2c.e2ee IS NOT DISTINCT FROM EXCLUDED.e2ee ",
            "AND msg_s2c.server_ts IS NOT DISTINCT FROM EXCLUDED.server_ts RETURNING id">>,
    case elib_pg:query(<<Sql/binary, Same/binary>>, Params) of
        {ok, [_]} -> {ok, GenId};
        {ok, []} -> {error, staging_identity_conflict};
        {error, _} = Err -> Err
    end.

-spec delete_msg(integer() | binary()) -> {ok, non_neg_integer()} | {error, term()}.
delete_msg(Id) when is_integer(Id) ->
    Where = <<"WHERE id = $1">>,
    delete_msg(Where, [Id]);
delete_msg(Id) ->
    Where = <<"WHERE msg_id = $1">>,
    delete_msg(Where, [Id]).

-spec delete_msg(binary(), list()) -> {ok, non_neg_integer()} | {error, term()}.
delete_msg(Where, Val) when is_list(Val) ->
    Tb = tablename(),
    Sql = <<"DELETE FROM ", Tb/binary, " ", Where/binary>>,
    elib_pg:execute_count(Sql, Val);
delete_msg(Where, Val) ->
    Tb = tablename(),
    Sql = <<"DELETE FROM ", Tb/binary, " ", Where/binary>>,
    elib_pg:execute_count(Sql, [Val]).

% msg_s2c_repo:count_by_to_id(1).
-spec count_by_to_id(integer()) -> non_neg_integer().
count_by_to_id(ToUid) ->
    % use index i_ToId
    % to_id 是 bigint 类型，需要传入 integer，不能转换成 binary
    elib_pg:pluck_value(tablename(), <<"count(*)">>, #{to_id => ToUid}, #{}, 0).

-spec delete_overflow_msg(integer(), integer()) -> ok.
delete_overflow_msg(ToUid, Limit) ->
    Tb = tablename(),
    Where = <<" WHERE to_id = $1 ORDER BY id ASC LIMIT $2">>,
    Sql = <<"SELECT id FROM ", Tb/binary, Where/binary>>,
    case elib_pg:query(Sql, [ToUid, Limit]) of
        {ok, []} ->
            ok;
        {ok, Rows} ->
            _ = [delete_msg(Id) || #{<<"id">> := Id} <- Rows],
            ok
    end.

% 根据消息ID和接收者ID删除特定系统消息
-spec delete_by_msg_id_and_to_id(binary(), integer()) ->
    ok | {ok, non_neg_integer()} | {error, term()}.
delete_by_msg_id_and_to_id(MsgId, ToUid) ->
    Where = <<"WHERE msg_id = $1 AND to_id = $2">>,
    delete_msg(Where, [MsgId, ToUid]).

%% @doc 批量删除多个消息ID（使用安全的参数化查询）
%% @param MsgIds 消息ID列表
%% @param ToUid 接收者用户ID
%% @return {ok, Count} | {error, Reason}
-spec delete_by_msg_ids_and_to_id(list(binary()), integer()) -> {ok, integer()} | {error, any()}.
delete_by_msg_ids_and_to_id(MsgIds, ToUid) when is_list(MsgIds), length(MsgIds) > 0 ->
    Tb = tablename(),
    {InClause, InParams} = elib_pg_sql:in(<<"msg_id">>, MsgIds, 2),
    WhereClause = <<"to_id = $1 AND ", InClause/binary>>,
    Sql = <<"DELETE FROM ", Tb/binary, " WHERE ", WhereClause/binary>>,
    elib_pg:execute_count(Sql, [ToUid | InParams]);
delete_by_msg_ids_and_to_id([], _ToUid) ->
    {ok, 0}.

%% ===================================================================
%% Internal Function Definitions
%% ===================================================================

%% The Journal projector serializes each partition and checkpoints this write
%% in the same transaction, so a retry cannot insert the occurrence again.
-spec insert_journal_notice_tx(pid(), binary(), integer(), pos_integer(), binary(), map()) -> ok.
insert_journal_notice_tx(Conn, MsgId, From, To, Action, Payload) ->
    Table = tablename(),
    Sql =
        <<"INSERT INTO ", Table/binary,
            " (id,msg_id,from_id,to_id,action,payload) VALUES ($1,$2,$3,$4,$5,$6)">>,
    case
        elib_pg:execute_count(Conn, Sql, [
            elib_tsid:generate(msg_s2c), MsgId, From, To, Action, jsone:encode(Payload)
        ])
    of
        {ok, 1} -> ok;
        Other -> elib_pg:abort({rollback, {recipient_notice_insert_failed, Other}})
    end.
