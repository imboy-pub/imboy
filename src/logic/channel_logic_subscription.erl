-module(channel_logic_subscription).
-moduledoc "频道内容订阅/申请业务逻辑（internal）。".
-compile([nowarn_deprecated_catch]).
-include("error_code.hrl").
%% Internal channel_content subscription/application logic.

-export([subscribe/2]).
-export([unsubscribe/2]).
-export([
    get_subscribed_channels/1, get_subscribed_channels/2,
    get_subscribed_channels_cursor/4
]).
-export([get_managed_channels/1, get_managed_channels/2, get_managed_channels_cursor/4]).
-export([get_unread_summary/1]).
-export([get_subscribers/3]).
-export([remove_subscriber/3]).
-export([is_subscribed/2]).

-define(CHANNEL_CACHE_KEY(ChannelId), {channel, ChannelId}).
-define(CHANNEL_SUBS_KEY(ChannelId), {channel_subs, ChannelId}).

%% 用户侧出站安全列白名单（P1-7b 宽列治理）：替代 <<"*">>，
%% 防止 channel 表未来新增敏感列随行自动泄漏进 payload。
%% 内部状态列 status（审核/软删）不下发；与 channel_logic_message.erl
%% 中的 ?CHANNEL_SAFE_COLUMNS 保持一致，新增列前必须评估敏感性。
-define(CHANNEL_SAFE_COLUMNS, <<
    "id,name,description,avatar,custom_id,creator_uid,subscriber_count,"
    "is_verified,tags,visibility,access_type,join_policy,created_at,updated_at"
>>).

-spec subscribe(integer(), binary()) -> ok | {error, binary() | {integer(), binary()}}.
subscribe(Uid, ChannelIdBin) ->
    ChannelId = decode_positive_id(ChannelIdBin),
    case ChannelId of
        0 ->
            {error, <<"频道不存在"/utf8>>};
        _ ->
            case channel_ds:find_by_id(ChannelId, <<"id,access_type,join_policy,status">>) of
                {error, _} ->
                    {error, <<"频道不存在"/utf8>>};
                Channel when is_map(Channel), map_size(Channel) =:= 0 ->
                    % 零行查询经 elib_pg:one 解包为空 map：与 show/messages 的
                    % not-found 语义对齐（spec：未知频道折叠为 code 1 频道不存在）。
                    {error, <<"频道不存在"/utf8>>};
                Channel when is_map(Channel) ->
                    case precheck_subscribe_writable(ChannelId, Channel) of
                        ok -> subscribe_by_join_policy(Uid, ChannelId, Channel);
                        {error, _PrecheckReason} = PrecheckError -> PrecheckError
                    end;
                _Unexpected ->
                    {error, <<"频道不存在"/utf8>>}
            end
    end.

%% G-C13（subscribe 腿）：channel.status≠1（禁用/删除）拒绝订阅——与
%% ensure_channel_content_access / create_order 的 status 口径一致
%% （workspace 归档另由 980 守卫把守）。
-spec precheck_subscribe_writable(integer(), map()) ->
    ok | {error, binary() | {integer(), binary()}}.
precheck_subscribe_writable(ChannelId, Channel) ->
    case maps:get(<<"status">>, Channel, 1) of
        1 ->
            %% T7 归档写守卫（R3 #11）：订阅写前置检查
            channel_logic_common:guard_channel_writable(ChannelId);
        _ ->
            {error, <<"频道已禁用或删除"/utf8>>}
    end.

%% 按 join_policy 走订阅流程：底层 upsert_active 保证幂等，
%% 避免先 is_subscribed 再 subscribe 的 TOCTOU 竞态
-spec subscribe_by_join_policy(integer(), integer(), map()) ->
    ok | {error, binary() | {integer(), binary()}}.
subscribe_by_join_policy(Uid, ChannelId, Channel) ->
    JoinPolicy = maps:get(<<"join_policy">>, Channel, 0),
    case JoinPolicy of
        1 ->
            %% G-C12：付费频道（access_type=1）不得借邀请通道直连落免费订阅行
            join_private_with_guard(Uid, ChannelId, Channel);
        2 ->
            {error, {?ERR_CHANNEL_JOIN_POLICY_UNAVAILABLE, <<"该加入策略暂未开放"/utf8>>}};
        3 ->
            %% jp=3 走 subscribe_paid_channel：has_purchased 是唯一权益门，
            %% access_type=1 属正常付费组合，不做 G-C12 复查。
            subscribe_paid_channel(Uid, ChannelId);
        _ ->
            %% G-C12：付费频道（access_type=1）不得从免费 join_policy 直连
            %% 落免费订阅行——DB CHECK（迁移 00000072
            %% chk_channel_no_free_purchase）只拦「免费+购买」方向，
            %% 「付费+免费」组合无 DB 防线；内容读取另有 has_purchased 门
            %% （权益不泄漏），但放行会污染订阅行口径（订阅列表/通知面）。
            join_free_with_guard(Uid, ChannelId, Channel)
    end.

-spec join_private_with_guard(integer(), integer(), map()) ->
    ok | {error, binary() | {integer(), binary()}}.
join_private_with_guard(Uid, ChannelId, Channel) ->
    case paid_channel_direct_guard(Channel) of
        ok -> subscribe_private_channel(Uid, ChannelId);
        {error, _GuardReason} = GuardError -> GuardError
    end.

-spec join_free_with_guard(integer(), integer(), map()) ->
    ok | {error, binary() | {integer(), binary()}}.
join_free_with_guard(Uid, ChannelId, Channel) ->
    case paid_channel_direct_guard(Channel) of
        ok -> do_free_join(Uid, ChannelId);
        {error, _GuardReason} = GuardError -> GuardError
    end.

-spec do_free_join(integer(), integer()) -> ok | {error, binary() | {integer(), binary()}}.
do_free_join(Uid, ChannelId) ->
    case channel_ds:subscribe(ChannelId, Uid) of
        ok ->
            channel_logic_notify:notify_channel_subscribed(ChannelId, Uid),
            ok;
        {error, {Code, _} = Coded} when is_integer(Code) ->
            %% 归档守卫（980）等稳定错误码保留 tuple 供 handler envelope 映射
            {error, Coded};
        {error, Reason} ->
            {error, elib_cnv:safe_to_binary(Reason)}
    end.

-spec paid_channel_direct_guard(map()) -> ok | {error, {integer(), binary()}}.
paid_channel_direct_guard(Channel) ->
    case maps:get(<<"access_type">>, Channel, 0) of
        1 ->
            {error, {?ERR_CHANNEL_PURCHASE_REQUIRED, <<"付费频道需要先购买"/utf8>>}};
        _ ->
            ok
    end.

-spec subscribe_private_channel(integer(), integer()) ->
    ok | {error, binary() | {integer(), binary()}}.
subscribe_private_channel(Uid, ChannelId) ->
    case channel_invitation_ds:is_invited(ChannelId, Uid) of
        true ->
            case channel_invitation_ds:find_pending_by_channel_and_invitee(ChannelId, Uid) of
                {ok, Invitation} when is_map(Invitation) ->
                    InvId = maps:get(<<"id">>, Invitation),
                    case channel_invitation_ds:accept(InvId, Uid) of
                        ok ->
                            case channel_ds:subscribe(ChannelId, Uid) of
                                ok ->
                                    channel_logic_notify:notify_channel_subscribed(ChannelId, Uid),
                                    ok;
                                {error, {Code, _} = Coded} when is_integer(Code) ->
                                    %% 归档守卫（980）等稳定错误码保留 tuple 供 handler envelope 映射
                                    {error, Coded};
                                {error, Reason} ->
                                    {error, elib_cnv:safe_to_binary(Reason)}
                            end;
                        {error, not_found_or_expired} ->
                            %% race: invitation already accepted, ensure subscribed
                            case channel_ds:subscribe(ChannelId, Uid) of
                                ok ->
                                    channel_logic_notify:notify_channel_subscribed(ChannelId, Uid),
                                    ok;
                                {error, {Code, _} = Coded} when is_integer(Code) ->
                                    %% 归档守卫（980）等稳定错误码保留 tuple 供 handler envelope 映射
                                    {error, Coded};
                                {error, Reason} ->
                                    {error, elib_cnv:safe_to_binary(Reason)}
                            end;
                        {error, {Code, _} = Coded} when is_integer(Code) ->
                            %% 邀请 accept 的同事务守卫（980）保留 tuple 透传
                            {error, Coded};
                        {error, Reason} ->
                            {error, elib_cnv:safe_to_binary(Reason)}
                    end;
                {error, not_found} ->
                    {error, {?ERR_CHANNEL_INVITATION_REQUIRED, <<"邀请不存在或已过期"/utf8>>}};
                {error, _} ->
                    {error, <<"邀请状态暂不可用，请稍后重试"/utf8>>}
            end;
        false ->
            {error, {?ERR_CHANNEL_INVITATION_REQUIRED, <<"私有频道需要邀请才能订阅"/utf8>>}};
        {error, _} ->
            {error, <<"邀请状态暂不可用，请稍后重试"/utf8>>}
    end.

-spec subscribe_paid_channel(integer(), integer()) ->
    ok | {error, binary() | {integer(), binary()}}.
subscribe_paid_channel(Uid, ChannelId) ->
    case channel_order_ds:has_purchased(ChannelId, Uid) of
        true ->
            case channel_ds:subscribe(ChannelId, Uid) of
                ok ->
                    channel_logic_notify:notify_channel_subscribed(ChannelId, Uid),
                    ok;
                {error, {Code, _} = Coded} when is_integer(Code) ->
                    %% 归档守卫（980）等稳定错误码保留 tuple 供 handler envelope 映射
                    {error, Coded};
                {error, Reason} ->
                    {error, elib_cnv:safe_to_binary(Reason)}
            end;
        {error, {Code, _} = Coded} when is_integer(Code) ->
            {error, Coded};
        {error, Reason} ->
            {error, elib_cnv:safe_to_binary(Reason)};
        false ->
            {error, {?ERR_CHANNEL_PURCHASE_REQUIRED, <<"付费频道需要先购买"/utf8>>}}
    end.

-spec unsubscribe(integer(), binary()) -> ok | {error, binary() | {integer(), binary()}}.
unsubscribe(Uid, ChannelIdBin) ->
    ChannelId = decode_positive_id(ChannelIdBin),
    case ChannelId of
        0 ->
            {error, <<"频道不存在"/utf8>>};
        _ ->
            %% T7 归档写守卫（R3 #11）：退订写前置检查
            case channel_logic_common:guard_channel_writable(ChannelId) of
                {error, Reason0} ->
                    {error, Reason0};
                ok ->
                    case channel_ds:unsubscribe(ChannelId, Uid) of
                        ok ->
                            channel_logic_notify:notify_channel_unsubscribed(ChannelId, Uid),
                            ok;
                        {error, {Code, _} = Coded} when is_integer(Code) ->
                            %% 归档守卫（980）等稳定错误码保留 tuple 供 handler envelope 映射
                            {error, Coded};
                        {error, Reason} ->
                            {error, elib_cnv:safe_to_binary(Reason)};
                        Unexpected ->
                            {error, elib_cnv:safe_to_binary(Unexpected)}
                    end
            end
    end.

-spec get_subscribed_channels(integer()) -> {ok, list(map())} | {error, binary()}.
get_subscribed_channels(Uid) ->
    get_subscribed_channels(Uid, <<>>).

%% W07.a（C2 已订阅频道）：可选服务端 q（订阅交集内 name ILIKE）。
-spec get_subscribed_channels(integer(), binary()) ->
    {ok, list(map())} | {error, binary()}.
get_subscribed_channels(Uid, Q) ->
    case channel_ds:list_subscribed(Uid, ?CHANNEL_SAFE_COLUMNS, Q) of
        {ok, Channels} when is_list(Channels) ->
            {ok, [channel_logic_common:channel_transfer(C) || C <- Channels, is_map(C)]};
        {ok, UnexpectedChannels} ->
            {error, elib_cnv:safe_to_binary(UnexpectedChannels)};
        {error, Reason} ->
            {error, elib_cnv:safe_to_binary(Reason)};
        Unexpected ->
            {error, elib_cnv:safe_to_binary(Unexpected)}
    end.

-spec get_managed_channels(integer()) -> {ok, list(map())} | {error, binary()}.
get_managed_channels(Uid) ->
    get_managed_channels(Uid, <<>>).

%% W07.a（C2 我管理频道）：可选服务端 q（管理交集内 name ILIKE）。
-spec get_managed_channels(integer(), binary()) ->
    {ok, list(map())} | {error, binary()}.
get_managed_channels(Uid, Q) ->
    case channel_ds:list_managed(Uid, Q) of
        {ok, Channels} when is_list(Channels) ->
            {ok, [channel_logic_common:channel_transfer(C) || C <- Channels, is_map(C)]};
        {ok, UnexpectedChannels} ->
            {error, elib_cnv:safe_to_binary(UnexpectedChannels)};
        {error, Reason} ->
            {error, elib_cnv:safe_to_binary(Reason)};
        Unexpected ->
            {error, elib_cnv:safe_to_binary(Unexpected)}
    end.

%% W07.b（C2 已订阅频道 cursor 协议）：s.id DESC keyset 游标页。
%% rows 走 channel_transfer；upper=本页末行 cursor_id（s.id）。
-spec get_subscribed_channels_cursor(integer(), integer(), pos_integer(), binary()) ->
    {ok, #{list := [map()], has_more := boolean(), upper := integer()}} | {error, binary()}.
get_subscribed_channels_cursor(Uid, BeforeId, Limit, Q) ->
    case channel_ds:list_subscribed_keyset(Uid, BeforeId, Limit + 1, Q) of
        {ok, Rows} -> cursor_rows(Rows, Limit);
        {error, Reason} -> {error, elib_cnv:safe_to_binary(Reason)}
    end.

%% W07.b（C2 我管理频道 cursor 协议）：c.id DESC keyset 游标页。
-spec get_managed_channels_cursor(integer(), integer(), pos_integer(), binary()) ->
    {ok, #{list := [map()], has_more := boolean(), upper := integer()}} | {error, binary()}.
get_managed_channels_cursor(Uid, BeforeId, Limit, Q) ->
    case channel_ds:list_managed_keyset(Uid, BeforeId, Limit + 1, Q) of
        {ok, Rows} -> cursor_rows(Rows, Limit);
        {error, Reason} -> {error, elib_cnv:safe_to_binary(Reason)}
    end.

-spec cursor_rows([map()], pos_integer()) ->
    {ok, #{list := [map()], has_more := boolean(), upper := integer()}}.
cursor_rows(Rows, Limit) ->
    Page = [channel_logic_common:channel_transfer(R) || R <- lists:sublist(Rows, Limit)],
    HasMore = length(Rows) > Limit,
    Upper =
        case {HasMore, lists:reverse(Page)} of
            {true, [Last | _]} -> maps:get(<<"cursor_id">>, Last);
            _ -> 0
        end,
    {ok, #{list => Page, has_more => HasMore, upper => Upper}}.

-spec get_unread_summary(integer()) -> {ok, map()} | {error, binary()}.
get_unread_summary(Uid) ->
    TotalUnread = channel_subscription_ds:count_unread(Uid),
    UnreadChannels = channel_subscription_ds:count_unread_channels(Uid),
    case channel_subscription_ds:list_unread_by_uid(Uid) of
        {ok, Rows} when is_list(Rows) ->
            ChannelUnreadList = [
                #{
                    <<"channel_id">> => ChannelId,
                    <<"unread_count">> => UnreadCount
                }
             || #{
                    <<"channel_id">> := ChannelId,
                    <<"unread_count">> := UnreadCount
                } <- Rows,
                is_integer(ChannelId),
                ChannelId > 0,
                is_integer(UnreadCount),
                UnreadCount > 0
            ],
            {ok, #{
                <<"total_unread">> => TotalUnread,
                <<"unread_channels">> => UnreadChannels,
                <<"channels">> => ChannelUnreadList
            }};
        {error, Reason} ->
            {error, elib_cnv:safe_to_binary(Reason)};
        _Unexpected ->
            %% 仓库契约异常时也必须返回业务错误，不能让未读汇总接口
            %% 因 case_clause 崩溃，客户端会把它误判成网络断线。
            {error, <<"频道未读数据异常"/utf8>>}
    end.

-spec get_subscribers(binary(), integer(), integer()) -> {ok, list(map())} | {error, binary()}.
get_subscribers(ChannelIdBin, Cursor, Limit) ->
    ChannelId = decode_positive_id(ChannelIdBin),
    case ChannelId of
        0 ->
            {error, <<"频道不存在"/utf8>>};
        _ ->
            case channel_subscription_ds:list_by_channel(ChannelId, Cursor, Limit) of
                {ok, Subscribers} when is_list(Subscribers) ->
                    {ok, [S || S <- Subscribers, is_map(S)]};
                {ok, UnexpectedSubscribers} ->
                    {error, elib_cnv:safe_to_binary(UnexpectedSubscribers)};
                {error, Reason} ->
                    {error, elib_cnv:safe_to_binary(Reason)};
                Unexpected ->
                    {error, elib_cnv:safe_to_binary(Unexpected)}
            end
    end.

-spec remove_subscriber(integer(), integer() | binary(), integer()) -> ok | {error, binary()}.
remove_subscriber(Uid, ChannelId, TargetUid) when is_binary(ChannelId) ->
    case decode_positive_id(ChannelId) of
        0 ->
            {error, <<"频道不存在"/utf8>>};
        DecodedChannelId ->
            remove_subscriber(Uid, DecodedChannelId, TargetUid)
    end;
remove_subscriber(Uid, ChannelId, TargetUid) ->
    StartMs = elib_dt:millisecond(),
    TargetRole = channel_logic_common:get_user_role(ChannelId, TargetUid),
    case channel_logic_common:get_user_role(ChannelId, Uid) of
        Role when Role >= 2, TargetRole < Role ->
            Result = elib_pg:with_tx(fun(Conn) ->
                _ = channel_ds:lock_discussion_tx(Conn, ChannelId),
                Change =
                    case channel_subscription_ds:delete(Conn, ChannelId, TargetUid) of
                        {ok, Affected} when Affected > 0 ->
                            ok = channel_ds:revoke_discussion_tx(Conn, ChannelId, TargetUid),
                            case channel_ds:increment_subscribers(Conn, ChannelId, -1) of
                                {ok, _} ->
                                    changed;
                                {error, Reason} ->
                                    throw({abort_tx, Reason})
                            end;
                        {ok, 0} ->
                            ok = channel_ds:revoke_discussion_tx(Conn, ChannelId, TargetUid),
                            noop;
                        {error, Reason} ->
                            throw({abort_tx, Reason})
                    end,
                ok = elib_pg:after_commit(
                    Conn,
                    {channel_subscribers, ChannelId},
                    fun() -> flush_remove_subscriber_cache(ChannelId) end
                ),
                Change
            end),
            case Result of
                changed ->
                    %% ENT-BE-01：踢出成功（changed）best-effort 通知被踢用户，
                    %% 复用 channel_unsubscribed 动作（与自主退订同语义：客户端
                    %% 将频道移出列表）；noop 幂等路径不发（未发生实际移除）。
                    channel_logic_notify:notify_channel_unsubscribed(ChannelId, TargetUid),
                    channel_logic_common:log_channel_action(
                        Uid,
                        ChannelId,
                        undefined,
                        <<"remove_subscriber">>,
                        <<"changed">>,
                        StartMs
                    ),
                    ok;
                noop ->
                    channel_logic_common:log_channel_action(
                        Uid,
                        ChannelId,
                        undefined,
                        <<"remove_subscriber">>,
                        <<"noop">>,
                        StartMs
                    ),
                    ok;
                {error, _} ->
                    channel_logic_common:log_channel_action(
                        Uid,
                        ChannelId,
                        undefined,
                        <<"remove_subscriber">>,
                        <<"error">>,
                        StartMs
                    ),
                    {error, <<"移除订阅者失败"/utf8>>}
            end;
        _ ->
            channel_logic_common:log_channel_action(
                Uid,
                ChannelId,
                undefined,
                <<"remove_subscriber">>,
                <<"denied">>,
                StartMs
            ),
            {error, <<"无权限操作，需要管理员及以上权限"/utf8>>}
    end.

%% @doc 检查用户是否已订阅指定频道
-spec is_subscribed(integer(), integer()) -> boolean().
is_subscribed(ChannelId, Uid) ->
    channel_ds:is_subscribed(ChannelId, Uid).

-spec decode_positive_id(term()) -> integer().
decode_positive_id(Value) ->
    try ec_cnv:to_integer(Value) of
        Id when is_integer(Id), Id > 0 ->
            Id;
        _ ->
            0
    catch
        _:_ -> 0
    end.

-spec flush_remove_subscriber_cache(integer()) -> ok.
flush_remove_subscriber_cache(ChannelId) ->
    imboy_cache:invalidate(?CHANNEL_SUBS_KEY(ChannelId)),
    imboy_cache:invalidate(?CHANNEL_CACHE_KEY(ChannelId)),
    ok.
