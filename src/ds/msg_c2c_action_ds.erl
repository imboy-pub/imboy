-module(msg_c2c_action_ds).
-moduledoc "C2C offline mutation and action-receipt domain service.".

-include_lib("kernel/include/logger.hrl").
-include("chat.hrl").
-include("log.hrl").

-export([
    revoke_offline_msg/5,
    revoke_offline_msg/9,
    commit_offline_revoke/5,
    edit_offline_msg/5,
    read_offline_msg/5,
    history_actions/3,
    accept_action/6,
    commit_action/7,
    replay_action/6,
    consume_action/6
]).

%%
%% @param Payload 撤回消息的新内容
%% @param NowTs 当前时间戳
%% @param MsgId 原消息ID
%% @param FromId 发送方用户ID
%% @param ToId 接收方用户ID
%% @returns ok | {error, Reason}
-spec revoke_offline_msg(binary(), binary() | integer(), binary(), integer(), integer()) ->
    ok | {error, any()}.
revoke_offline_msg(Payload, NowTs, MsgId, FromId, ToId) ->
    % 存储消息
    _ = msg_c2c_ds:write_msg(NowTs, MsgId, Payload, FromId, ToId, NowTs),
    msg_c2c_repo:update_payload_by_msg_id(MsgId, Payload).

%% @doc 撤回离线消息（v2.0 格式，支持 msg_type 和 action）
%%
%% 处理消息撤回操作，支持显式传递 msg_type 和 action 参数
%%
%% @param Payload 撤回消息的新内容（不包含 msg_type/action）
%% @param NowTs 当前时间戳
%% @param MsgId 撤回通知消息ID（新插入的通知行）
%% @param OriginalMsgId 被撤回的原消息ID（离线队列中原文行）
%% @param FromId 发送方用户ID
%% @param ToId 接收方用户ID
%% @param MsgType 消息类型（custom, text 等）
%% @param Action 操作类型（message_revoke_ack 等）
%% @param E2EE 端到端加密信息
%% @returns ok | {error, Reason}
-spec revoke_offline_msg(
    map(),
    binary() | integer(),
    binary(),
    binary(),
    integer(),
    integer(),
    binary(),
    binary(),
    map() | null
) -> ok | {error, any()}.
revoke_offline_msg(Payload, NowTs, MsgId, OriginalMsgId, FromId, ToId, MsgType, Action, E2EE) ->
    % 将 Action 包含在 Payload 中（因为 write_msg/8 不支持单独的 Action 参数）
    PayloadWithAction = Payload#{<<"action">> => Action},
    PayloadBin = imboy_message_helper:encode_json(PayloadWithAction),
    Timestamp = elib_dt:to_rfc3339(NowTs),
    case
        msg_c2c_repo:revoke_offline_atomic(
            Timestamp,
            MsgId,
            OriginalMsgId,
            {PayloadBin, 120000},
            FromId,
            ToId,
            Timestamp,
            MsgType,
            E2EE
        )
    of
        {ok, _, _} -> ok;
        {error, _} = Error -> Error
    end.

-spec commit_offline_revoke(binary(), binary(), integer(), integer(), integer()) ->
    {ok, new | duplicate, map()} | {error, term()}.
commit_offline_revoke(MsgId, OriginalMsgId, FromId, ToId, WindowMs) ->
    Now = elib_dt:now(microsecond),
    msg_c2c_repo:revoke_offline_atomic(
        Now, MsgId, OriginalMsgId, {<<"{}">>, WindowMs}, FromId, ToId, Now, <<"custom">>, null
    ).

%% @doc 编辑离线消息
%% @returns ok | {error, Reason}
-spec edit_offline_msg(binary(), binary() | integer(), binary(), integer(), integer()) ->
    ok | {error, any()}.
edit_offline_msg(Payload, _NowTs, MsgId, FromId, ToId) ->
    % 使用 elib_pg:update/4 + {raw, ...} 安全地更新 payload
    case
        elib_pg:update(
            msg_c2c_repo:tablename(),
            #{payload => Payload},
            <<"msg_id = $1 AND from_id = $2 AND to_id = $3">>,
            [MsgId, FromId, ToId]
        )
    of
        {ok, _} ->
            ok;
        {error, Reason} ->
            ?LOG_ERROR("Failed to edit msg_c2c payload for msg_id ~p: ~p", [MsgId, Reason]),
            {error, Reason}
    end.

%% @doc 存储离线已读回执消息
%%
%% 当发送者离线时，将已读回执存储为离线消息
%%
%% @param MsgId 消息ID
%% @param FromId 发送者用户ID（接收已读通知）
%% @param ToId 接收者用户ID（发送已读回执）
%% @param ReadAt 已读时间（RFC3339 binary）
%% @param Action 操作类型（message_read）
%% @returns ok | {error, Reason}
-spec read_offline_msg(binary(), integer(), integer(), binary(), binary()) -> ok | {error, any()}.
read_offline_msg(MsgId, FromId, ToId, ReadAt, Action) ->
    % 构建已读通知 payload
    % 将 Action 包含在 Payload 中
    Payload = #{
        <<"action">> => Action,
        <<"read_at">> => elib_dt:rfc3339_to(ReadAt, millisecond)
    },
    PayloadBin = jsone:encode(Payload, [native_utf8]),

    % 存储到 msg_c2c 表
    % 【MSG-P2-2】NowTs 在函数内生成，重试必然产生新 created_at，
    % 旁路 staging 幂等层会落重复行，改用 (msg_id, to_id) 判重写入
    NowTs = elib_dt:now(),
    write_msg_once(NowTs, MsgId, PayloadBin, FromId, ToId, NowTs, <<"custom">>, null).

%% @doc 按 (msg_id, to_id) 判重写入（MSG-P2-2，撤回/已读旁路写点专用）
%% 与 write_msg/8 相同的时间戳转换，落库走 msg_c2c_repo:write_msg_if_absent；
%% 低频通知行，不做溢出采样检查。
-spec write_msg_once(
    binary() | integer(),
    binary(),
    binary(),
    integer(),
    integer(),
    binary() | integer(),
    binary(),
    map() | null
) -> ok | {error, term()}.
write_msg_once(CreatedAt, Id, Payload, From, To, ServerTS, MsgType, E2EE) ->
    CreatedAt2 = elib_dt:to_rfc3339(CreatedAt),
    ServerTS2 = elib_dt:to_rfc3339(ServerTS),
    msg_c2c_repo:write_msg_if_absent(CreatedAt2, Id, Payload, From, To, ServerTS2, MsgType, E2EE).

-spec history_actions(pos_integer(), non_neg_integer(), pos_integer()) ->
    {ok, [{pos_integer(), map() | null}], non_neg_integer(), boolean()} | {error, term()}.
history_actions(CurrentUid, After, Limit) ->
    c2c_action_feed_repo:page(CurrentUid, After, Limit).

-spec accept_action(binary(), binary(), integer(), integer(), binary(), binary() | null) ->
    ok | {error, term()}.
accept_action(RequestId, OriginalMsgId, ActorUid, PeerUid, Action, ContentHash) ->
    case
        c2c_action_receipt_repo:accept(
            RequestId, OriginalMsgId, ActorUid, PeerUid, Action, ContentHash
        )
    of
        {ok, _} -> ok;
        {error, _} = Error -> Error
    end.

-spec commit_action(
    binary(), binary(), integer(), integer(), binary(), integer(), binary() | {binary(), binary()}
) ->
    {ok, new | duplicate, map()} | {error, term()}.
commit_action(RequestId, Original, Actor, Peer, Action, WindowMs, Content) ->
    c2c_action_receipt_repo:commit_action(
        RequestId, Original, Actor, Peer, Action, WindowMs, Content
    ).

-spec replay_action(binary(), binary(), integer(), integer(), binary(), binary()) ->
    {ok, map()} | {error, term()}.
replay_action(RequestId, Original, Actor, Peer, Action, Content) ->
    c2c_action_receipt_repo:replay_action(RequestId, Original, Actor, Peer, Action, Content).

-spec consume_action(binary(), binary(), integer(), binary(), binary() | null, map()) ->
    ok | {error, term()}.
consume_action(RequestId, OriginalMsgId, AckUid, Action, ContentHash, Payload) ->
    c2c_action_receipt_repo:consume(
        RequestId,
        OriginalMsgId,
        AckUid,
        Action,
        ContentHash,
        imboy_message_helper:encode_json(Payload)
    ).

%% G3: messaging_logic wrapper
