-module(msg_read_repo).
-moduledoc "消息已读回执数据仓库层 / message read receipt repository。".
%%%
% msg_read_repo 是消息已读回执数据仓库层
% 提供消息已读状态的基础数据库操作
%%%

-export([tablename/0]).
-export([save_read/5, save_read_batch_tx/6]).
-export([get_read_status/2]).
-export([delete_read_records/2]).

%% ===================================================================
%% API functions
%% ===================================================================

%% @doc 获取消息已读表的表名
%% @return 返回消息已读表的完整表名
-spec tablename() -> binary().
tablename() ->
    elib_pg_sql:public_tablename(<<"msg_read">>).

%% @doc 保存消息已读记录
%% 使用 INSERT ... ON CONFLICT DO NOTHING 确保幂等性
%% @param MsgId 消息ID
%% @param FromUid 发送者用户ID（整数）
%% @param ToUid 接收者用户ID（整数）
%% @param ToDid 接收者设备ID（binary）
%% @param ReadAt 已读时间（RFC3339 binary）
%% @return ok | {error, Reason}
-spec save_read(binary(), integer(), integer(), binary(), binary()) -> ok | {error, term()}.
save_read(MsgId, FromUid, ToUid, ToDid, ReadAt) ->
    result(elib_pg:execute_count(insert_read_sql(), [[MsgId], FromUid, ToUid, ToDid, ReadAt])).

-spec save_read_batch_tx(pid(), [binary()], integer(), integer(), binary(), binary()) ->
    ok | {error, term()}.
save_read_batch_tx(Conn, MsgIds, FromUid, ToUid, ToDid, ReadAt) ->
    result(elib_pg:execute_count(Conn, insert_read_sql(), [MsgIds, FromUid, ToUid, ToDid, ReadAt])).

insert_read_sql() ->
    Tb = tablename(),
    %% 注意：msg_read 表没有 id 列；主键约束实际是
    %% uk_msg_read_msg_to_did_created (msg_id, to_uid, to_did, created_at)。
    %% 旧 SQL 同时写 id 列与 ON CONFLICT (msg_id, to_uid, to_did)，导致：
    %%   - 写 id 触发 SQLSTATE 42703 column "id" of relation "msg_read" does not exist
    %%   - 三列冲突子句也对不上唯一约束
    %% 这里去掉 id 列、对齐唯一约束的四列子句。
    %% 【MSG-P2-6】三列去重（msg_id, to_uid, to_did）：两次独立上报时间戳不同会
    %% 绕过四列唯一约束产生重复已读行。msg_read 是 hypertable（按 created_at 分区），
    %% 唯一索引必须含分区列，无法直接建三列唯一约束，故用 WHERE NOT EXISTS 应用层
    %% 去重；ON CONFLICT 兜住同时间戳的并发竞态。
    [
        <<"INSERT INTO ">>,
        Tb,
        <<" (msg_id, from_uid, to_uid, to_did, read_at, created_at)">>,
        %% $4 同时出现在 SELECT 列表（无类型上下文，推断为 text）与
        %% WHERE 比较（列类型 varchar），PG 报 42P08 ambiguous_parameter →
        %% save_read 对真库从未成功过（eunit mock 了 repo 未暴露）。
        %% 显式 ::varchar 对齐两处推断；$5 只出现在 SELECT 列表、由插入目标列
        %% 单一推断为 timestamptz，勿加 cast（epgsql 对 binary 参数按 cast
        %% 类型编码，RFC3339 binary 按 timestamptz 编码会崩，见附近的人事故）。
        <<" SELECT ids.msg_id, $2, $3, $4::varchar, $5, $5 FROM unnest($1::varchar[]) ids(msg_id)">>,
        <<" WHERE NOT EXISTS (SELECT 1 FROM ">>,
        Tb,
        <<" WHERE msg_id = ids.msg_id AND to_uid = $3 AND to_did = $4)">>,
        <<" ON CONFLICT (msg_id, to_uid, to_did, created_at) DO NOTHING">>
    ].

result({ok, _Count}) -> ok;
result({error, Reason}) -> {error, Reason}.

%% @doc 获取消息的已读状态
%% 返回指定消息的已读记录列表
%% @param MsgId 消息ID
%% @param FromUid 发送者用户ID（整数）
%% @return {ok, list(map())} | {error, Reason}
-spec get_read_status(binary(), integer()) -> {ok, list(map())} | {error, term()}.
get_read_status(MsgId, FromUid) ->
    Tb = tablename(),
    Sql =
        <<"SELECT to_uid, to_did, read_at FROM ", Tb/binary,
            " WHERE msg_id = $1 AND from_uid = $2 ORDER BY read_at ASC">>,
    case elib_pg:query(Sql, [MsgId, FromUid]) of
        {ok, Rows} -> {ok, Rows};
        {error, Reason} -> {error, Reason}
    end.

%% @doc 删除已读记录（用于清理或隐私保护）
%% @param MsgId 消息ID
%% @param ToUid 接收者用户ID（整数）
%% @return {ok, Count} | {error, Reason}
-spec delete_read_records(binary(), integer()) -> {ok, non_neg_integer()} | {error, term()}.
delete_read_records(MsgId, ToUid) ->
    Tb = tablename(),
    Sql = <<"DELETE FROM ", Tb/binary, " WHERE msg_id = $1 AND to_uid = $2">>,
    case elib_pg:execute_count(Sql, [MsgId, ToUid]) of
        {ok, Count} -> {ok, Count};
        {error, Reason} -> {error, Reason}
    end.

%% ===================================================================
%% Internal Function Definitions
%% ===================================================================
