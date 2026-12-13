-module(channel_message_ds).
-moduledoc "频道消息数据服务（G3）—— logic 层不应直调 channel_message_repo。".
%%%
% channel_message_ds — G3 架构治理：channel_logic_message 不应直调 channel_message_repo
% G3: thin DS wrapper for channel messages
%%%

-include("log.hrl").

%% ==================== API ====================
-export([find_by_id/1, stage_publish_notice/3, stage_feed_notice/5, feed_notices/4]).
-export([list_by_channel/3, list_by_channel_page/3]).
-export([update/2]).
-export([update_checked/3, delete_checked/2]).
-export([delete/1]).
-export([revoke/3, revoke_for_moderation/3]).
-export([get_stats/1]).
-export([page/5]).
-export([list_pinned/1]).

-spec find_by_id(integer()) -> map() | {error, any()}.
find_by_id(MessageId) -> channel_message_repo:find_by_id(MessageId).

-spec list_by_channel(integer(), integer(), integer()) -> {ok, list(map())} | {error, any()}.
list_by_channel(ChannelId, Cursor, Limit) ->
    channel_message_repo:list_by_channel(ChannelId, Cursor, Limit).

list_by_channel_page(ChannelId, Cursor, Limit) ->
    channel_message_repo:list_by_channel_page(ChannelId, Cursor, Limit).

-spec update(integer(), map()) -> {ok, integer()} | {error, any()}.
update(MessageId, Data) ->
    case reference_change(Data) of
        true ->
            {error, channel_reference_update_unsupported};
        false ->
            workspace_guard:write_tx({channel_message, MessageId}, fun(Conn) ->
                channel_message_repo:update_tx(Conn, MessageId, Data)
            end)
    end.

update_checked(
    MessageId,
    #{content := Content, edited_at := At, moderation_version := Version} = Data,
    Expected
) ->
    case reference_change(Data) of
        true ->
            {error, channel_reference_update_unsupported};
        false ->
            Details = #{
                <<"content">> => Content,
                <<"edited_at">> => At,
                <<"channel_edit_revision">> => Version
            },
            write_with_notice(MessageId, <<"channel_message_edited">>, Details, fun(Conn) ->
                channel_message_repo:update_checked_tx(Conn, MessageId, Data, Expected)
            end)
    end;
update_checked(_, _, _) ->
    {error, invalid_channel_edit}.

%% Text and pin updates cannot replace or resurrect attachment references.
reference_change(Data) ->
    lists:any(
        fun(K) -> maps:is_key(K, Data) end,
        [payload, status, revoked, <<"payload">>, <<"status">>, <<"revoked">>]
    ).

delete_checked(MessageId, Content) ->
    write_with_notice(MessageId, <<"channel_message_deleted">>, #{}, fun(Conn) ->
        channel_message_repo:delete_checked_tx(Conn, MessageId, Content)
    end).

-spec delete(integer()) -> {ok, integer()} | {error, any()}.
delete(MessageId) ->
    write_with_notice(MessageId, <<"channel_message_deleted">>, #{}, fun(Conn) ->
        channel_message_repo:delete_tx(Conn, MessageId)
    end).

write_with_notice(MessageId, Action, Details, Write) ->
    Transaction = fun(Work) -> workspace_guard:write_tx({channel_message, MessageId}, Work) end,
    write_with_notice(MessageId, Action, Details, Write, Transaction).

write_with_notice(MessageId, Action, Details, Write, Transaction) ->
    Result = Transaction(fun(Conn) ->
        case Write(Conn) of
            {ok, [ChannelId]} ->
                ok = stage_message_notice(Conn, ChannelId, MessageId, Action, Details),
                {ok, 1};
            {ok, []} ->
                {ok, 0};
            {error, _} = Error ->
                Error
        end
    end),
    case Result of
        {error, {after_commit_failed, {ok, 1} = Written, Failures}} ->
            ?WARN_LOG({channel_message_notification_deferred, Action, MessageId, Failures}),
            Written;
        Other ->
            Other
    end.

-spec stage_publish_notice(pid(), pos_integer(), pos_integer()) -> ok.
stage_publish_notice(Conn, ChannelId, MessageId) ->
    stage_message_notice(Conn, ChannelId, MessageId, <<"channel_message">>, #{}).

stage_message_notice(Conn, ChannelId, MessageId, Action, Details) ->
    case channel_subscription_repo:list_by_channel_tx(Conn, ChannelId) of
        {ok, Rows} ->
            stage_message_notice_to(Conn, ChannelId, MessageId, Action, Details, Rows);
        {error, Reason} ->
            throw({abort_tx, Reason})
    end.

%% The committed audience is authoritative for who may receive the action.
%% Protected delivery also rechecks current access before exposing content.
-spec stage_feed_notice(pid(), pos_integer(), pos_integer(), pos_integer(), map()) -> ok.
stage_feed_notice(
    Conn,
    Channel,
    Message,
    Accepted,
    #{
        <<"kind">> := Kind,
        <<"actor_id">> := Actor,
        <<"recipients">> := Rows
    } = Event
) when is_list(Rows) ->
    {Action, Details} = feed_notice_details(Kind, Actor, elib_dt:to_rfc3339(Accepted), Event),
    Eligible = [Row || Row <- Rows, feed_entitled_at(Row, Accepted)],
    stage_message_notice_to(Conn, Channel, Message, Action, Details, Eligible);
stage_feed_notice(_, _, _, _, _) ->
    elib_pg:abort({rollback, invalid_channel_feed_audience}).

%% Match the projection transaction’s notice identity for every committed feed event.
-spec feed_notices(pos_integer(), pos_integer(), pos_integer(), map()) -> [map()].
feed_notices(
    Channel,
    Message,
    Accepted,
    #{
        <<"kind">> := Kind,
        <<"actor_id">> := Actor,
        <<"recipients">> := Rows
    } = Event
) when
    is_list(Rows)
->
    {Action, Details} = feed_notice_details(Kind, Actor, elib_dt:to_rfc3339(Accepted), Event),
    Key = notice_key(Action, Message, Details),
    Payload = Details#{<<"channel_id">> => Channel, <<"message_id">> => Message},
    [
        #{
            <<"msg_id">> => msg_s2c_ds:deterministic_msg_id(Key, Uid),
            <<"to_id">> => Uid,
            <<"from_id">> => 0,
            <<"action">> => Action,
            <<"payload">> => maps:merge(Payload, Fields)
        }
     || {Uid, Fields} <- lists:usort([
            notice_recipient(Action, Row)
         || Row <- Rows, feed_entitled_at(Row, Accepted)
        ])
    ].

feed_entitled_at(#{<<"valid_until_ms">> := null}, _) ->
    true;
feed_entitled_at(#{<<"valid_until_ms">> := Until}, Accepted) when is_integer(Until), Until >= 0 ->
    Until > Accepted;
feed_entitled_at(_, _) ->
    elib_pg:abort({rollback, invalid_channel_feed_entitlement}).

feed_notice_details(<<"publish">>, _, _, _) ->
    {<<"channel_message">>, #{}};
feed_notice_details(<<"edit">>, _, At, #{<<"content">> := Content, <<"revision">> := Revision}) ->
    {<<"channel_message_edited">>, #{
        <<"content">> => Content,
        <<"edited_at">> => At,
        <<"channel_edit_revision">> => Revision
    }};
feed_notice_details(<<"revoke">>, Actor, At, _) ->
    {<<"channel_message_revoked">>, #{<<"revoked_by">> => Actor, <<"revoked_at">> => At}};
feed_notice_details(<<"delete">>, _, _, _) ->
    {<<"channel_message_deleted">>, #{}}.

stage_message_notice_to(Conn, Channel, Message, Action, Details, Rows) ->
    Recipients = lists:usort([notice_recipient(Action, Row) || Row <- Rows]),
    Payload = Details#{<<"channel_id">> => Channel, <<"message_id">> => Message},
    Key = notice_key(Action, Message, Details),
    case msg_s2c_ds:send_tx(Conn, 0, Recipients, Action, Payload, Key) of
        ok -> ok;
        {error, Reason} -> throw({abort_tx, Reason})
    end.

notice_recipient(Action, #{<<"user_id">> := Uid, <<"activation_version">> := Generation}) when
    is_integer(Uid),
    Uid > 0,
    is_integer(Generation),
    Generation >= 0,
    (Action =:= <<"channel_message_edited">> orelse Action =:= <<"channel_message">>)
->
    {Uid, #{<<"channel_edit_recipient">> => Uid, <<"channel_edit_generation">> => Generation}};
notice_recipient(Action, #{<<"user_id">> := Uid}) when
    is_integer(Uid),
    Uid > 0,
    (Action =:= <<"channel_message_deleted">> orelse Action =:= <<"channel_message_revoked">>)
->
    {Uid, #{<<"channel_delete_recipient">> => Uid}};
notice_recipient(_, _) ->
    throw({abort_tx, invalid_channel_message_recipient}).

notice_key(<<"channel_message">>, MessageId, _) ->
    <<"channel-message-publish:", (integer_to_binary(MessageId))/binary>>;
notice_key(<<"channel_message_deleted">>, MessageId, _) ->
    <<"channel-message-delete:", (integer_to_binary(MessageId))/binary>>;
notice_key(<<"channel_message_revoked">>, MessageId, _) ->
    <<"channel-message-revoke:", (integer_to_binary(MessageId))/binary>>;
notice_key(<<"channel_message_edited">>, MessageId, #{<<"channel_edit_revision">> := Version}) ->
    <<"channel-message-edit:", (integer_to_binary(MessageId))/binary, ":", Version/binary>>.

-spec revoke(integer(), integer(), binary()) -> {ok, non_neg_integer()} | {error, any()}.
revoke(MessageId, RevokedBy, RevokedAt) ->
    Transaction = fun(Work) -> workspace_guard:write_tx({channel_message, MessageId}, Work) end,
    revoke_with_notice(MessageId, RevokedBy, RevokedAt, Transaction).

%% Platform moderation can remove reported content from archived channels.
-spec revoke_for_moderation(integer(), integer(), binary()) ->
    {ok, non_neg_integer()} | {error, any()}.
revoke_for_moderation(MessageId, RevokedBy, RevokedAt) ->
    revoke_with_notice(MessageId, RevokedBy, RevokedAt, fun elib_pg:with_tx/1).

revoke_with_notice(MessageId, RevokedBy, RevokedAt, Transaction) ->
    Details = #{<<"revoked_by">> => RevokedBy, <<"revoked_at">> => RevokedAt},
    Write = fun(Conn) -> channel_message_repo:revoke_tx(Conn, MessageId, RevokedBy, RevokedAt) end,
    write_with_notice(MessageId, <<"channel_message_revoked">>, Details, Write, Transaction).

%% G3: channel_logic_stats 不应直调 channel_message_repo:tablename()
-spec get_stats(integer()) -> {ok, non_neg_integer(), non_neg_integer()} | {error, term()}.
get_stats(ChannelId) ->
    Tb = channel_message_repo:tablename(),
    Sql = <<
        "SELECT COUNT(*) as total_messages, COALESCE(SUM(view_count), 0) as total_views "
        "FROM ",
        Tb/binary,
        " WHERE channel_id = $1 AND status = 1"
    >>,
    case elib_pg:one(Sql, [ChannelId]) of
        {ok, #{<<"total_messages">> := TotalMsgs0, <<"total_views">> := TotalViews0}} ->
            case {stats_count(TotalMsgs0), stats_count(TotalViews0)} of
                {{ok, TotalMsgs}, {ok, TotalViews}} -> {ok, TotalMsgs, TotalViews};
                _ -> {error, invalid_channel_message_stats}
            end;
        {error, _} = Error ->
            Error;
        _ ->
            {error, invalid_channel_message_stats}
    end.

%% SUM(bigint) is PostgreSQL numeric, returned as exact integer text by epgsql.
%% Keep arbitrary precision; malformed counts must not look like empty statistics.
stats_count(Value) when is_integer(Value), Value >= 0 ->
    {ok, Value};
stats_count(Value) when is_binary(Value) ->
    try binary_to_integer(Value) of
        Count when Count >= 0 -> {ok, Count};
        _ -> {error, invalid_count}
    catch
        error:badarg -> {error, invalid_count}
    end;
stats_count(_) ->
    {error, invalid_count}.

-spec page(binary(), map(), binary(), pos_integer(), pos_integer()) ->
    {ok, map()} | {error, term()}.
page(Column, Where, Order, Page, Size) ->
    Tb = channel_message_repo:tablename(),
    elib_pg:page_with_total(Tb, Column, Where, Order, Page, Size).

-spec list_pinned(integer()) -> {ok, list(map())} | {error, any()}.
list_pinned(ChannelId) -> channel_message_repo:list_pinned(ChannelId).
