-module(channel_logic_notify).
-compile([nowarn_deprecated_catch]).

-include("log.hrl").

-export([notify_channel_update/2]).
-export([notify_channel_subscribed/2]).
-export([notify_channel_unsubscribed/2]).
-export([notify_channel_unread_count/3]).
-export([notify_invitation_accepted/3]).
-export([notify_order_paid/2]).
-export([notify_order_refunded/3]).
%% ENT-BE-01：频道治理 admin 角色变更 best-effort 系统通知

-spec notify_channel_update(integer(), map()) -> ok.
notify_channel_update(ChannelId, Channel) ->
    Action = <<"channel_updated">>,
    SubscriberUids = subscriber_uids_safe(ChannelId, Action),
    Payload = #{<<"channel_id">> => ChannelId, <<"channel">> => Channel},
    send_ephemeral(SubscriberUids, Action, Payload).

-spec notify_channel_subscribed(integer(), integer()) -> ok.
notify_channel_subscribed(ChannelId, Uid) ->
    Action = <<"channel_subscribed">>,
    Payload = #{<<"channel_id">> => ChannelId},
    send_ephemeral([Uid], Action, Payload).

-spec notify_channel_unsubscribed(integer(), integer()) -> ok.
notify_channel_unsubscribed(ChannelId, Uid) ->
    Action = <<"channel_unsubscribed">>,
    Payload = #{<<"channel_id">> => ChannelId},
    send_ephemeral([Uid], Action, Payload).

-spec notify_channel_unread_count(integer(), integer(), integer()) -> ok.
notify_channel_unread_count(ChannelId, Uid, UnreadCount) ->
    Action = <<"channel_unread_count">>,
    Payload = #{
        <<"channel_id">> => ChannelId,
        <<"unread_count">> => erlang:max(UnreadCount, 0)
    },
    send_ephemeral([Uid], Action, Payload).

-spec notify_invitation_accepted(integer(), integer(), integer()) -> ok.
notify_invitation_accepted(ChannelId, InviterUid, InviteeUid) ->
    Action1 = <<"channel_invitation_accepted">>,
    Payload1 = #{<<"channel_id">> => ChannelId, <<"invitee_uid">> => InviteeUid},
    send_ephemeral([InviterUid], Action1, Payload1),
    Action2 = <<"channel_subscribed">>,
    Payload2 = #{<<"channel_id">> => ChannelId},
    send_ephemeral([InviteeUid], Action2, Payload2).

-spec notify_order_paid(integer(), integer()) -> ok.
notify_order_paid(ChannelId, Uid) ->
    Action = <<"channel_order_paid">>,
    Payload = #{<<"channel_id">> => ChannelId},
    send_ephemeral([Uid], Action, Payload),
    Action2 = <<"channel_subscribed">>,
    send_ephemeral([Uid], Action2, Payload).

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
    send_ephemeral([Uid], Action, Payload).

-spec send_ephemeral(list(), binary(), map()) -> ok.
send_ephemeral(Uids, Action, Payload) ->
    NormalizedUids = normalize_uids(Uids),
    UidCount = length(NormalizedUids),
    case NormalizedUids of
        [] ->
            ok;
        _ ->
            try
                case msg_s2c_ds:send(0, NormalizedUids, Action, <<>>, null, Payload, no_save) of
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
