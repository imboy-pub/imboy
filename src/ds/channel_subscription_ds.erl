-module(channel_subscription_ds).
-moduledoc "频道订阅数据服务（G3 架构治理）。".
%%%
% channel_subscription_ds — G3 架构治理
% G3: thin DS wrapper for channel subscriptions
%%%

-include("log.hrl").

%% ==================== API ====================
-export([list_by_uid/1]).
%% G3 thin wrappers for channel_logic_*
-export([is_subscribed/2]).
-export([subscription_status/2]).
-export([count_unread/1]).
-export([count_unread_channels/1]).
-export([list_unread_by_uid/1]).
-export([list_by_channel/3]).
-export([activate_tx/3, delete/3, prepare_workspace_departure_tx/3]).
-export([clear_unread/2]).
-export([list_unread_counts_by_channel/1]).
-export([page/5]).

%% @doc 查询用户订阅列表（pass-through 到 repo）
-spec list_by_uid(integer()) -> {ok, list(map())} | {error, any()}.
list_by_uid(Uid) ->
    channel_subscription_repo:list_by_uid(Uid).

-spec is_subscribed(integer(), integer()) -> boolean().
is_subscribed(ChannelId, Uid) -> channel_subscription_repo:is_subscribed(ChannelId, Uid).

-spec subscription_status(integer(), integer()) -> {ok, boolean()} | {error, term()}.
subscription_status(ChannelId, Uid) ->
    channel_subscription_repo:subscription_status(ChannelId, Uid).

-spec count_unread(integer()) -> integer().
count_unread(Uid) -> channel_subscription_repo:count_unread(Uid).

-spec count_unread_channels(integer()) -> integer().
count_unread_channels(Uid) -> channel_subscription_repo:count_unread_channels(Uid).

-spec list_unread_by_uid(integer()) -> {ok, list(map())} | {error, any()}.
list_unread_by_uid(Uid) -> channel_subscription_repo:list_unread_by_uid(Uid).

-spec list_by_channel(integer(), integer(), integer()) -> {ok, list(map())} | {error, any()}.
list_by_channel(ChannelId, Cursor, Limit) ->
    channel_subscription_repo:list_by_channel(ChannelId, Cursor, Limit).

-spec delete(epgsql:connection(), integer(), integer()) -> {ok, integer()} | {error, any()}.
delete(Conn, ChannelId, Uid) ->
    ok = msg_journal_channel_cutover:prepare_audience_change_tx(Conn, ChannelId),
    channel_subscription_repo:delete(Conn, ChannelId, Uid).

-spec activate_tx(epgsql:connection(), pos_integer(), pos_integer()) ->
    {ok, boolean()} | {error, term()}.
activate_tx(Conn, Channel, User) ->
    ok = msg_journal_channel_cutover:prepare_audience_change_tx(Conn, Channel),
    channel_subscription_repo:upsert_active(Conn, Channel, User).

-spec prepare_workspace_departure_tx(epgsql:connection(), pos_integer(), pos_integer()) -> ok.
prepare_workspace_departure_tx(Conn, Workspace, User) ->
    case channel_subscription_repo:workspace_subscribed_channels_tx(Conn, Workspace, User) of
        {ok, Channels} ->
            lists:foreach(
                fun(#{<<"id">> := Channel}) ->
                    ok = msg_journal_channel_cutover:prepare_audience_change_tx(Conn, Channel)
                end,
                Channels
            );
        {error, Reason} ->
            elib_pg:abort({abort_tx, Reason})
    end.

-spec clear_unread(integer(), integer()) ->
    {ok, non_neg_integer()} | skipped | {error, any()}.
clear_unread(ChannelId, Uid) ->
    case
        workspace_guard:write_tx_or_skip({channel, ChannelId}, fun(Conn) ->
            channel_subscription_repo:clear_unread_tx(Conn, ChannelId, Uid)
        end)
    of
        {written, Result} -> Result;
        skipped -> skipped;
        {error, _} = Error -> Error
    end.

-spec list_unread_counts_by_channel(integer()) -> {ok, list(map())} | {error, any()}.
list_unread_counts_by_channel(ChannelId) ->
    channel_subscription_repo:list_unread_counts_by_channel(ChannelId).

-spec page(binary(), map(), binary(), pos_integer(), pos_integer()) ->
    {ok, map()} | {error, term()}.
page(Column, Where, Order, Page, Size) ->
    Tb = channel_subscription_repo:tablename(),
    elib_pg:page_with_total(Tb, Column, Where, Order, Page, Size).
