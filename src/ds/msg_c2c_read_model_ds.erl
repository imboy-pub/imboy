-module(msg_c2c_read_model_ds).
-moduledoc "C2C read-model counters and committed-sequence projection.".

-export([count_unread_since/2, count_unread_since/3, pg_committed_seq/1]).

-spec count_unread_since(integer(), binary() | undefined) -> non_neg_integer().
count_unread_since(ToId, undefined) ->
    msg_c2c_repo:count_unread_since(ToId);
count_unread_since(ToId, Since) ->
    msg_c2c_repo:count_unread_since(ToId, Since).

%% @doc 按设备统计未确认消息数（T03/P0-1）；DID 为空退回 uid 语义。
-spec count_unread_since(integer(), binary() | undefined, binary()) -> non_neg_integer().
count_unread_since(ToId, Since, DID) when is_binary(DID), DID =/= <<>> ->
    msg_c2c_repo:count_unread_since(ToId, Since, DID);
count_unread_since(ToId, Since, _DID) ->
    count_unread_since(ToId, Since).

%% GAP-4（M08 冻结稿 §2）：offline 响应级 committed_seq（PG msg_store 会话 max，
%% L3 owner——该路径 PG 停机时本就不可用）。
-spec pg_committed_seq(integer()) -> non_neg_integer().
pg_committed_seq(Uid) ->
    msg_c2c_repo:max_committed_seq(Uid).
