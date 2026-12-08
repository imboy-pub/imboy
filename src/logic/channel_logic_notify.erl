-module(channel_logic_notify).
-compile([nowarn_deprecated_catch]).

-include("log.hrl").

-export([notify_channel_update/2]).
-export([notify_channel_deleted/2]).
-export([notify_channel_subscribed/2]).
-export([notify_channel_unsubscribed/2]).
-export([notify_channel_unread_count/3]).
-export([broadcast_channel_message/2]).
-export([notify_message_deleted/2]).
-export([notify_message_revoked/4]).
-export([notify_message_edited/4]).
-export([notify_invitation_created/2]).
-export([notify_invitation_accepted/3]).
-export([notify_order_paid/2]).
-export([notify_order_refunded/3]).
%% ENT-BE-01：频道治理 admin 角色变更 best-effort 系统通知
-export([notify_admin_added/3]).
-export([notify_admin_removed/2]).
-export([notify_admin_role_updated/3]).

-spec notify_channel_update(integer(), map()) -> ok.
notify_channel_update(ChannelId, Channel) ->
    Action = <<"channel_updated">>,
    SubscriberUids = subscriber_uids_safe(ChannelId, Action),
    Payload = #{<<"channel_id">> => ChannelId, <<"channel">> => Channel},
    send_safe(SubscriberUids, Action, Payload, no_save).

-spec notify_channel_deleted(integer(), list(integer())) -> ok.
notify_channel_deleted(ChannelId, SubscriberUids) ->
    Action = <<"channel_deleted">>,
    Payload = #{<<"channel_id">> => ChannelId},
    send_safe(SubscriberUids, Action, Payload, save).

-spec notify_channel_subscribed(integer(), integer()) -> ok.
notify_channel_subscribed(ChannelId, Uid) ->
    Action = <<"channel_subscribed">>,
    Payload = #{<<"channel_id">> => ChannelId},
    send_safe([Uid], Action, Payload, no_save).

-spec notify_channel_unsubscribed(integer(), integer()) -> ok.
notify_channel_unsubscribed(ChannelId, Uid) ->
    Action = <<"channel_unsubscribed">>,
    Payload = #{<<"channel_id">> => ChannelId},
    send_safe([Uid], Action, Payload, no_save).

-spec notify_channel_unread_count(integer(), integer(), integer()) -> ok.
notify_channel_unread_count(ChannelId, Uid, UnreadCount) ->
    Action = <<"channel_unread_count">>,
    Payload = #{
        <<"channel_id">> => ChannelId,
        <<"unread_count">> => erlang:max(UnreadCount, 0)
    },
    send_safe([Uid], Action, Payload, no_save).

-spec broadcast_channel_message(integer(), map()) -> ok.
broadcast_channel_message(ChannelId, Message) ->
    Action = <<"channel_message">>,
    SubscriberUids = subscriber_uids_safe(ChannelId, Action),
    Payload = Message#{
        <<"channel_id">> => ChannelId,
        <<"type">> => <<"CHANNEL">>
    },
    send_safe(SubscriberUids, Action, Payload, fanout_save_mode(SubscriberUids)).

-spec notify_message_deleted(integer(), integer()) -> ok.
notify_message_deleted(ChannelId, MessageId) ->
    Action = <<"channel_message_deleted">>,
    SubscriberUids = subscriber_uids_safe(ChannelId, Action),
    Payload = #{
        <<"channel_id">> => ChannelId,
        <<"message_id">> => MessageId
    },
    send_safe(SubscriberUids, Action, Payload, save).

-spec notify_message_revoked(integer(), integer(), integer(), binary()) -> ok.
notify_message_revoked(ChannelId, MessageId, RevokedBy, RevokedAt) ->
    Action = <<"channel_message_revoked">>,
    SubscriberUids = subscriber_uids_safe(ChannelId, Action),
    Payload = #{
        <<"channel_id">> => ChannelId,
        <<"message_id">> => MessageId,
        <<"revoked_by">> => RevokedBy,
        <<"revoked_at">> => RevokedAt
    },
    send_safe(SubscriberUids, Action, Payload, save).

-spec notify_message_edited(integer(), integer(), binary(), binary()) -> ok.
notify_message_edited(ChannelId, MessageId, Content, EditedAt) ->
    Action = <<"channel_message_edited">>,
    SubscriberUids = subscriber_uids_safe(ChannelId, Action),
    Payload = #{
        <<"channel_id">> => ChannelId,
        <<"message_id">> => MessageId,
        <<"content">> => Content,
        <<"edited_at">> => EditedAt
    },
    send_safe(SubscriberUids, Action, Payload, save).

-spec notify_invitation_created(integer(), integer()) -> ok.
notify_invitation_created(ChannelId, InviteeUid) ->
    Action = <<"channel_invitation_created">>,
    Payload = #{<<"channel_id">> => ChannelId},
    send_safe([InviteeUid], Action, Payload, save).

-spec notify_invitation_accepted(integer(), integer(), integer()) -> ok.
notify_invitation_accepted(ChannelId, InviterUid, InviteeUid) ->
    Action1 = <<"channel_invitation_accepted">>,
    Payload1 = #{<<"channel_id">> => ChannelId, <<"invitee_uid">> => InviteeUid},
    send_safe([InviterUid], Action1, Payload1, no_save),
    Action2 = <<"channel_subscribed">>,
    Payload2 = #{<<"channel_id">> => ChannelId},
    send_safe([InviteeUid], Action2, Payload2, no_save).

-spec notify_order_paid(integer(), integer()) -> ok.
notify_order_paid(ChannelId, Uid) ->
    Action = <<"channel_order_paid">>,
    Payload = #{<<"channel_id">> => ChannelId},
    send_safe([Uid], Action, Payload, no_save),
    Action2 = <<"channel_subscribed">>,
    send_safe([Uid], Action2, Payload, no_save).

%% G-C01：退款反向同步 S2C（与 order_paid 成对的兄弟函数）。
%% 镜像 order_paid 的订阅者投递模式：只投递给订单买家（退订后的原订阅者），
%% no_save 只推在线；payload 合同：channel_id 整数 / order_no binary /
%% refund_at 毫秒时间戳。由退款 finalize 成功路径触发；
%% CAS 失败/重复退款路径不 emit（见 channel_logic_order:do_refund_finalize）。
-spec notify_order_refunded(integer(), binary(), integer()) -> ok.
notify_order_refunded(ChannelId, OrderNo, Uid) ->
    Action = <<"channel_order_refunded">>,
    Payload = #{
        <<"channel_id">> => ChannelId,
        <<"order_no">> => OrderNo,
        <<"refund_at">> => elib_dt:millisecond()
    },
    send_safe([Uid], Action, Payload, no_save).

%% ===================================================================
%% ENT-BE-01：频道治理 admin 角色变更通知（best-effort，仅成功路径接线）
%% 语义与 channel_deleted / invitation_created 同类：目标用户的治理地位
%% 发生持久变化，save 模式保证离线用户上线后可从 S2C 离线库补收。
%% 只通知直接受影响的目标用户，不广播给全体订阅者（避免噪音），
%% 也不是持久审计时间线（审计走 log_channel_action / 既有日志面）。
%% ===================================================================

-spec notify_admin_added(integer(), integer(), integer()) -> ok.
notify_admin_added(ChannelId, NewAdminUid, Role) ->
    Action = <<"channel_admin_added">>,
    Payload = #{<<"channel_id">> => ChannelId, <<"role">> => Role},
    send_safe([NewAdminUid], Action, Payload, save).

-spec notify_admin_removed(integer(), integer()) -> ok.
notify_admin_removed(ChannelId, AdminUid) ->
    Action = <<"channel_admin_removed">>,
    Payload = #{<<"channel_id">> => ChannelId},
    send_safe([AdminUid], Action, Payload, save).

-spec notify_admin_role_updated(integer(), integer(), integer()) -> ok.
notify_admin_role_updated(ChannelId, TargetUid, Role) ->
    Action = <<"channel_admin_role_updated">>,
    Payload = #{<<"channel_id">> => ChannelId, <<"role">> => Role},
    send_safe([TargetUid], Action, Payload, save).

-spec send_safe(term(), binary(), map(), save | no_save) -> ok.
send_safe(Uids, Action, Payload, SaveMode) when is_list(Uids) ->
    NormalizedUids = normalize_uids(Uids),
    UidCount = length(NormalizedUids),
    case NormalizedUids of
        [] ->
            ok;
        _ ->
            try
                case msg_s2c_ds:send(0, NormalizedUids, Action, <<>>, null, Payload, SaveMode) of
                    ok ->
                        ok;
                    {error, SendReason} ->
                        ?WARN_LOG([
                            channel_logic_notify_send_failed,
                            Action,
                            {uid_count, UidCount},
                            SendReason
                        ]),
                        ok
                end
            catch
                error:{case_clause, Other} ->
                    ?WARN_LOG([
                        channel_logic_notify_send_unexpected, Action, {uid_count, UidCount}, Other
                    ]),
                    ok;
                _:Reason ->
                    ?ERROR_LOG([
                        channel_logic_notify_send_crashed, Action, {uid_count, UidCount}, Reason
                    ]),
                    ok
            end
    end;
send_safe(Uids, Action, _Payload, _SaveMode) ->
    ?ERROR_LOG([channel_logic_notify_invalid_uids, Action, Uids]),
    ok.

%% @doc 频道内容消息写扩散抑制：订阅者数超过阈值时改用 no_save（只推在线），
%% 离线订阅者靠打开频道时按 cursor 拉历史 + unread_count 角标（机制已存在）。
%% 仅适用于内容消息（channel_message）；撤回/编辑/删除等状态通知恒 save，
%% 离线端必须能感知撤回。
%% ponytail: 阈值门控写扩散；枚举 SubscriberUids 本身仍是 O(N)，
%% 百万级需改 per-channel pub/sub topic，留待压测后
-spec fanout_save_mode(list(integer())) -> save | no_save.
fanout_save_mode(SubscriberUids) ->
    case application:get_env(imboy, channel_fanout_save_threshold, 0) of
        Threshold when is_integer(Threshold), Threshold > 0 ->
            case length(SubscriberUids) > Threshold of
                true -> no_save;
                false -> save
            end;
        _ ->
            save
    end.

-spec subscriber_uids_safe(integer(), binary()) -> list(integer()).
subscriber_uids_safe(ChannelId, Action) ->
    try channel_ds:subscriber_uids(ChannelId) of
        Uids when is_list(Uids) ->
            Uids;
        Other ->
            ?WARN_LOG([channel_logic_notify_subscriber_lookup_unexpected, Action, ChannelId, Other]),
            []
    catch
        _:Reason ->
            ?ERROR_LOG([channel_logic_notify_subscriber_lookup_crashed, Action, ChannelId, Reason]),
            []
    end.

-spec normalize_uids(list()) -> list(integer()).
normalize_uids(Uids) ->
    ValidUids = [Uid || Uid <- Uids, is_integer(Uid), Uid > 0],
    case length(ValidUids) =:= length(Uids) of
        true ->
            ValidUids;
        false ->
            ?WARN_LOG([
                channel_logic_notify_filtered_invalid_uids,
                {raw_count, length(Uids)},
                {valid_count, length(ValidUids)}
            ]),
            ValidUids
    end.
