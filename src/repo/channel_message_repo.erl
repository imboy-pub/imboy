-module(channel_message_repo).
-export([update_checked_tx/4, delete_checked_tx/3]).
-export([feed_message_origin/4]).
-export([
    project_feed_tx/6, allocate_update_seq_tx/2, advance_author_view_tx/4, increment_all_unread_tx/3
]).
%%%
% channel_message_repo 是 channel_message repository 缩写
% 频道消息数据仓库层
%%%
%% Internal persistence detail for the channel_content domain.

-export([tablename/0]).
-export([add/1]).
-export([add/2]).
-export([add_with_request_id/2]).
-export([add_with_request_id/3]).
-export([find_by_id/1]).
-export([list_by_channel/3, list_by_channel_page/3]).
-export([update/2]).
-export([update_tx/3]).
-export([delete/1]).
-export([delete_tx/2]).
-export([revoke/3]).
-export([revoke_tx/4]).
-export([increment_view_count/1]).
-export([list_pinned/1]).

-ifdef(EUNIT).
-include_lib("eunit/include/eunit.hrl").
-endif.
-include_lib("kernel/include/logger.hrl").
-include("log.hrl").

%% ===================================================================
%% API functions
%% ===================================================================

%% @doc 获取频道消息表的表名
-spec tablename() -> binary().
tablename() ->
    elib_pg_sql:public_tablename(<<"channel_message">>).

%% @doc 添加频道消息
-spec add(map()) -> {ok, integer()} | {error, term()}.
add(Data) ->
    Tb = tablename(),
    Id = elib_tsid:generate(channel_message),
    Data2 = Data#{<<"id">> => Id},
    {Sql, Params} = elib_pg_sql:insert(Tb, Data2),
    case elib_pg:query(Sql, Params) of
        {ok, _Count} -> {ok, Id};
        {error, _} = Err -> Err
    end.

%% @doc 添加频道消息（使用连接）
-spec add(any(), map()) -> {ok, integer()} | {error, term()}.
add(Conn, Data) ->
    Tb = tablename(),
    Id = elib_tsid:generate(channel_message),
    Data2 = Data#{<<"id">> => Id},
    {Sql, Params} = elib_pg_sql:insert(Tb, Data2),
    case elib_pg:execute(Conn, Sql, Params) of
        {ok, _Count} -> {ok, Id};
        {error, _} = Err -> Err
    end.

%% @doc 使用客户端 request_id 幂等添加频道消息。
%% 同一作者、频道和 request_id 的同内容重试返回原消息；内容不一致拒绝复用。
-spec add_with_request_id(map(), binary()) ->
    {ok, integer(), inserted | duplicate} | {error, term()}.
add_with_request_id(Data, RequestId) ->
    Tb = tablename(),
    Id = elib_tsid:generate(channel_message),
    Data2 = Data#{<<"id">> => Id, request_id => RequestId},
    {Sql0, Params} = elib_pg_sql:insert(Tb, Data2),
    Sql = iolist_to_binary([
        Sql0,
        <<
            " ON CONFLICT (author_id, channel_id, request_id) "
            "WHERE request_id IS NOT NULL DO NOTHING"
        >>
    ]),
    case elib_pg:execute(Sql, Params) of
        {ok, Count} when Count > 0 ->
            {ok, Id, inserted};
        {ok, 0} ->
            find_idempotent_message(Tb, Data, RequestId);
        {error, _} = Err ->
            Err
    end.

%% @doc 使用客户端 request_id 幂等添加频道消息（事务连接版，T7 归档写守卫
%% 同事务接入用——channel_ds:publish_message 包 with_tx 后走本版本）
-spec add_with_request_id(any(), map(), binary()) ->
    {ok, integer(), inserted | duplicate} | {error, term()}.
add_with_request_id(Conn, Data, RequestId) ->
    Tb = tablename(),
    Id = elib_tsid:generate(channel_message),
    Data2 = Data#{<<"id">> => Id, request_id => RequestId},
    {Sql0, Params} = elib_pg_sql:insert(Tb, Data2),
    Sql = iolist_to_binary([
        Sql0,
        <<
            " ON CONFLICT (author_id, channel_id, request_id) "
            "WHERE request_id IS NOT NULL DO NOTHING"
        >>
    ]),
    case elib_pg:execute(Conn, Sql, Params) of
        {ok, Count} when Count > 0 ->
            {ok, Id, inserted};
        {ok, 0} ->
            find_idempotent_message_tx(Conn, Tb, Data, RequestId);
        {error, _} = Err ->
            Err
    end.

%% 事务连接版幂等回查（与 add_with_request_id/3 配套）
find_idempotent_message_tx(Conn, Tb, Data, RequestId) ->
    Sql = <<
        "SELECT id FROM ",
        Tb/binary,
        " WHERE author_id = $1 AND channel_id = $2 AND request_id = $3",
        "   AND content = $4 AND msg_type = $5 AND payload = $6::jsonb",
        " LIMIT 1"
    >>,
    Params = [
        maps:get(author_id, Data),
        maps:get(channel_id, Data),
        RequestId,
        maps:get(content, Data),
        maps:get(msg_type, Data),
        maps:get(payload, Data)
    ],
    case elib_pg:query(Conn, Sql, Params) of
        {ok, [#{<<"id">> := MessageId} | _]} ->
            {ok, MessageId, duplicate};
        {ok, []} ->
            {error, request_id_conflict};
        {error, Reason} ->
            {error, Reason}
    end.

find_idempotent_message(Tb, Data, RequestId) ->
    Sql = <<
        "SELECT id FROM ",
        Tb/binary,
        " WHERE author_id = $1 AND channel_id = $2 AND request_id = $3",
        "   AND content = $4 AND msg_type = $5 AND payload = $6::jsonb",
        " LIMIT 1"
    >>,
    Params = [
        maps:get(author_id, Data),
        maps:get(channel_id, Data),
        RequestId,
        maps:get(content, Data),
        maps:get(msg_type, Data),
        maps:get(payload, Data)
    ],
    case elib_pg:query(Sql, Params) of
        {ok, [#{<<"id">> := MessageId} | _]} ->
            {ok, MessageId, duplicate};
        {ok, []} ->
            {error, request_id_conflict};
        {error, Reason} ->
            {error, Reason}
    end.

%% @doc 根据ID查找消息
-spec find_by_id(integer()) -> map() | {error, any()}.
find_by_id(MessageId) ->
    Tb = tablename(),
    Sql = <<"SELECT * FROM ", Tb/binary, " WHERE id = $1 AND status = 1 LIMIT 1">>,
    case elib_pg:one(Sql, [MessageId]) of
        {ok, Row} -> Row;
        {error, Reason} -> {error, Reason}
    end.

%% Include removed rows: the target identity remains immutable after removal.
-spec feed_message_origin(pos_integer(), pos_integer(), binary(), binary()) ->
    {ok, map()} | {error, term()}.
feed_message_origin(Channel, Message, Consumer, Partition) ->
    Sql =
        <<"SELECT m.author_id, floor(extract(epoch FROM m.created_at)*1000)::bigint AS created_at_ms, ",
            "m.status,m.revoked,coalesce(p.last_partition_seq,0) AS projected_seq ",
            "FROM public.channel_message m LEFT JOIN public.msg_journal_projector_checkpoint p ",
            "ON p.consumer_id=$3 AND p.partition_key=$4 WHERE m.channel_id=$1 AND m.id=$2">>,
    case elib_pg:query(Sql, [Channel, Message, Consumer, Partition]) of
        {ok, [
            #{
                <<"author_id">> := Actor,
                <<"created_at_ms">> := Created,
                <<"status">> := Status,
                <<"revoked">> := Revoked,
                <<"projected_seq">> := Position
            }
        ]} when
            is_integer(Actor), Actor > 0, is_integer(Created), Created > 0
        ->
            {ok, #{
                author => Actor,
                created_at_ms => Created,
                state => feed_origin_state(Status, Revoked),
                position => Position
            }};
        {ok, []} ->
            {error, channel_feed_message_origin_missing};
        {error, _} = Error ->
            Error;
        _ ->
            {error, invalid_channel_feed_message_origin}
    end.

feed_origin_state(1, false) -> active;
feed_origin_state(1, true) -> revoked;
feed_origin_state(_, _) -> deleted.

%% @doc 分页获取频道消息
%% @param ChannelId 频道ID
%% @param Cursor 游标（上一页最后一条消息的时间戳），0 表示获取最新
%% @param Limit 每页数量
-spec list_by_channel(integer(), integer(), integer()) -> {ok, list(map())} | {error, any()}.
list_by_channel(ChannelId, 0, Limit) ->
    % 获取最新消息
    Tb = tablename(),
    Sql =
        <<"SELECT * FROM ", Tb/binary,
            " WHERE channel_id = $1 AND status = 1 "
            "ORDER BY created_at DESC LIMIT $2">>,
    elib_pg:query(Sql, [ChannelId, Limit]);
list_by_channel(ChannelId, Cursor, Limit) ->
    Tb = tablename(),
    Sql =
        <<"SELECT * FROM ", Tb/binary,
            " WHERE channel_id = $1 AND status = 1 AND created_at < $2 "
            "ORDER BY created_at DESC LIMIT $3">>,
    CursorTs = elib_dt:to_rfc3339(Cursor),
    elib_pg:query(Sql, [ChannelId, CursorTs, Limit]).

%% Precise DB timestamp projection is private cursor material, not model time.
list_by_channel_page(ChannelId, Cursor, Limit) ->
    Tb = tablename(),
    Select = <<
        "SELECT *,to_char(created_at AT TIME ZONE 'UTC',"
        "'YYYY-MM-DD\"T\"HH24:MI:SS.US\"Z\"') AS cursor_at FROM ",
        Tb/binary,
        " WHERE channel_id=$1 AND status=1"
    >>,
    {Boundary, Params} =
        case Cursor of
            0 ->
                {<<>>, [ChannelId, Limit + 1]};
            {legacy, LegacyAt} ->
                {<<" AND created_at < $2::timestamptz ">>, [ChannelId, LegacyAt, Limit + 1]};
            {At, Id} ->
                {<<" AND (created_at,id) < ($2::timestamptz,$3::bigint) ">>, [
                    ChannelId, At, binary_to_integer(Id), Limit + 1
                ]}
        end,
    Sql = iolist_to_binary([
        Select,
        Boundary,
        " ORDER BY created_at DESC,id DESC LIMIT $",
        integer_to_list(length(Params))
    ]),
    elib_pg:query(Sql, Params).

%% @doc 获取频道置顶消息
-spec list_pinned(integer()) -> {ok, list(map())} | {error, any()}.
list_pinned(ChannelId) ->
    Tb = tablename(),
    Sql =
        <<"SELECT * FROM ", Tb/binary,
            " WHERE channel_id = $1 AND status = 1 AND is_pinned = true "
            "ORDER BY created_at DESC">>,
    elib_pg:query(Sql, [ChannelId]).

%% @doc 更新消息
-spec update(integer(), map()) -> {ok, non_neg_integer()} | {error, any()}.
update(MessageId, Data) ->
    Tb = tablename(),
    UpdateData = versioned_update(maps:without([<<"id">>], Data)),
    elib_pg:update(Tb, UpdateData, <<"id = $1">>, [MessageId]).

%% @doc 事务内更新频道消息（置顶/编辑；归档写守卫同事务，DS 层 write_tx 调用）
-spec update_tx(any(), integer(), map()) -> {ok, non_neg_integer()} | {error, any()}.
update_tx(Conn, MessageId, Data) ->
    Tb = tablename(),
    UpdateData = versioned_update(maps:without([<<"id">>], Data)),
    {Sql, Params} = elib_pg_sql:update(Tb, UpdateData, <<"id = $1">>, [MessageId]),
    elib_pg:execute_count(Conn, Sql, Params).

update_checked_tx(Conn, MessageId, Data, Expected) ->
    Where = <<
        "id = $1 AND content = $2 AND updated_at IS NOT DISTINCT FROM $3 "
        "AND moderation_version = $4 "
        "AND status = 1 AND revoked = false"
    >>,
    Values = [
        MessageId,
        maps:get(<<"content">>, Expected),
        maps:get(<<"updated_at">>, Expected, null),
        maps:get(<<"moderation_version">>, Expected, <<>>)
    ],
    {Sql, Params} = elib_pg_sql:update(tablename(), versioned_update(Data), Where, Values),
    updated_channel(Conn, iolist_to_binary([Sql, <<" RETURNING channel_id">>]), Params).

delete_checked_tx(Conn, MessageId, #{content := Content, version := Version}) ->
    delete_where_tx(
        Conn,
        <<"id = $1 AND content = $2 AND moderation_version = $3 AND status = 1">>,
        [MessageId, Content, Version]
    );
delete_checked_tx(Conn, MessageId, Content) ->
    delete_where_tx(Conn, <<"id = $1 AND content = $2 AND status = 1">>, [MessageId, Content]).

delete_where_tx(Conn, Predicate, Params) ->
    Table = tablename(),
    Sql =
        <<"UPDATE ", Table/binary, " SET status = -1 WHERE ", Predicate/binary,
            " RETURNING channel_id">>,
    updated_channel(Conn, Sql, Params).

updated_channel(Conn, Sql, Params) ->
    case elib_pg:query(Conn, Sql, Params) of
        {ok, [#{<<"channel_id">> := ChannelId}]} -> {ok, [ChannelId]};
        {ok, []} -> {ok, []};
        {error, _} = Error -> Error
    end.

versioned_update(Data) ->
    case maps:is_key(content, Data) orelse maps:is_key(<<"content">>, Data) of
        true ->
            Version = maps:get(
                moderation_version,
                Data,
                maps:get(
                    <<"moderation_version">>,
                    Data,
                    binary:encode_hex(crypto:strong_rand_bytes(16), lowercase)
                )
            ),
            (maps:remove(<<"moderation_version">>, Data))#{moderation_version => Version};
        false ->
            Data
    end.

%% @doc 删除消息（软删除）
-spec delete(integer()) -> {ok, non_neg_integer()} | {error, any()}.
delete(MessageId) ->
    Tb = tablename(),
    elib_pg:update(Tb, #{status => -1}, <<"id = $1">>, [MessageId]).

%% @doc 事务内软删频道消息（归档写守卫同事务）
-spec delete_tx(pid(), integer()) -> {ok, [pos_integer()]} | {error, term()}.
delete_tx(Conn, MessageId) ->
    delete_where_tx(Conn, <<"id = $1 AND status <> -1">>, [MessageId]).

%% @doc 撤回消息（幂等）
%% @param MessageId 消息ID
%% @param RevokedBy 撤回人ID
%% @param RevokedAt 撤回时间（RFC3339）
-spec revoke(integer(), integer(), binary()) -> {ok, non_neg_integer()} | {error, any()}.
revoke(MessageId, RevokedBy, RevokedAt) ->
    Tb = tablename(),
    Sql =
        <<"UPDATE ", Tb/binary,
            " SET revoked = true, revoked_by = $2, revoked_at = $3, updated_at = $3 "
            "WHERE id = $1 AND status = 1 AND revoked = false">>,
    elib_pg:execute_count(Sql, [MessageId, RevokedBy, RevokedAt]).

%% @doc 事务内撤回频道消息（归档写守卫同事务）
-spec revoke_tx(any(), integer(), integer(), binary()) ->
    {ok, [pos_integer()]} | {error, any()}.
revoke_tx(Conn, MessageId, RevokedBy, RevokedAt) ->
    Tb = tablename(),
    Sql =
        <<"UPDATE ", Tb/binary,
            " SET revoked = true, revoked_by = $2, revoked_at = $3, updated_at = $3 "
            "WHERE id = $1 AND status = 1 AND revoked = false RETURNING channel_id">>,
    updated_channel(Conn, Sql, [MessageId, RevokedBy, RevokedAt]).

%% The caller owns the ordered projector transaction and persists its
%% checkpoint in the same transaction as these changes.
-spec project_feed_tx(pid(), pos_integer(), pos_integer(), pos_integer(), binary(), map()) ->
    ok | already_projected.
project_feed_tx(
    Conn,
    Channel,
    Message,
    Actor,
    At,
    #{
        <<"kind">> := <<"publish">>,
        <<"content">> := Content,
        <<"msg_type">> := MsgType,
        <<"message_payload">> := Body,
        <<"author_name">> := Name,
        <<"author_avatar">> := Avatar
    } = Event
) when is_binary(Content), is_binary(MsgType), is_map(Body), is_binary(Name), is_binary(Avatar) ->
    Digest = crypto:hash(
        sha256,
        term_to_binary({Channel, Message, Actor, At, Event}, [deterministic, {minor_version, 2}])
    ),
    Row = #{
        id => Message,
        channel_id => Channel,
        author_id => Actor,
        author_name => Name,
        author_avatar => Avatar,
        content => Content,
        msg_type => MsgType,
        payload => jsone:encode(Body, [native_utf8]),
        created_at => At,
        updated_at => At,
        journal_publish_sha256 => Digest,
        request_id => maps:get(<<"client_request_id">>, Event, null)
    },
    project_publish_row(Conn, Channel, Message, Actor, Digest, Row);
project_feed_tx(Conn, Channel, Message, _Actor, At, #{
    <<"kind">> := <<"edit">>, <<"content">> := Content, <<"revision">> := Revision
}) when is_binary(Content), is_binary(Revision), byte_size(Revision) =:= 32 ->
    Sql =
        <<"UPDATE public.channel_message SET content=$3, edited_at=$4, updated_at=$4, ",
            "moderation_version=$5 WHERE channel_id=$1 AND id=$2 AND status=1 AND revoked=false">>,
    require_feed_write(elib_pg:execute_count(Conn, Sql, [Channel, Message, Content, At, Revision]));
project_feed_tx(Conn, Channel, Message, Actor, At, #{<<"kind">> := <<"revoke">>}) ->
    Sql =
        <<"UPDATE public.channel_message SET revoked=true, revoked_by=$3, revoked_at=$4, ",
            "updated_at=$4 WHERE channel_id=$1 AND id=$2 AND status=1 AND revoked=false">>,
    require_feed_write(elib_pg:execute_count(Conn, Sql, [Channel, Message, Actor, At]));
project_feed_tx(Conn, Channel, Message, _Actor, At, #{<<"kind">> := <<"delete">>}) ->
    Sql =
        <<"UPDATE public.channel_message SET status=-1, updated_at=$3 ",
            "WHERE channel_id=$1 AND id=$2 AND status<>-1">>,
    require_feed_write(elib_pg:execute_count(Conn, Sql, [Channel, Message, At]));
project_feed_tx(_, _, _, _, _, _) ->
    elib_pg:abort({rollback, invalid_channel_feed_operation}).

project_publish_row(Conn, Channel, Message, Actor, Digest, Row) ->
    Sql = <<"SELECT journal_publish_sha256 FROM public.channel_message WHERE id=$1 FOR UPDATE">>,
    case elib_pg:query(Conn, Sql, [Message]) of
        {ok, []} ->
            Seq =
                case allocate_update_seq_tx(Conn, Channel) of
                    {ok, Value} ->
                        Value;
                    {error, Reason} ->
                        elib_pg:abort({rollback, {channel_publish_sequence_failed, Reason}})
                end,
            {Insert, Params} = elib_pg_sql:insert(tablename(), Row#{update_seq => Seq}),
            require_feed_write(elib_pg:execute_count(Conn, Insert, Params)),
            ok = increment_all_unread_tx(Conn, Channel, Actor),
            advance_author_view_tx(Conn, Channel, Actor, Seq);
        {ok, [#{<<"journal_publish_sha256">> := Digest}]} ->
            already_projected;
        {ok, _} ->
            elib_pg:abort({rollback, channel_publish_projection_conflict});
        {error, Reason} ->
            elib_pg:abort({rollback, {channel_publish_projection_lookup_failed, Reason}})
    end.

require_feed_write({ok, 1}) -> ok;
require_feed_write(Result) -> elib_pg:abort({rollback, {channel_feed_projection_failed, Result}}).

%% @doc 增加阅读量
-spec increment_view_count(integer()) -> {ok, non_neg_integer()} | {error, any()}.
increment_view_count(MessageId) ->
    Tb = tablename(),
    Sql = <<"UPDATE ", Tb/binary, " SET view_count = view_count + 1 WHERE id = $1">>,
    elib_pg:execute_count(Sql, [MessageId]).

%% ===================================================================
%% Internal Function Definitions
%% ===================================================================

%% W08：发布事务内取每频道下一个发布序号（channel 行锁串行化并发发帖）。
-spec allocate_update_seq_tx(any(), integer()) -> {ok, integer()} | {error, any()}.
allocate_update_seq_tx(Conn, ChannelId) ->
    Sql =
        <<
            "UPDATE channel SET publish_seq = publish_seq + 1 "
            "WHERE id = $1 RETURNING publish_seq"
        >>,
    case elib_pg:query(Conn, Sql, [ChannelId]) of
        {ok, [#{<<"publish_seq">> := Seq}]} when is_integer(Seq) -> {ok, Seq};
        {ok, [#{<<"publish_seq">> := Seq}]} -> {ok, elib_cnv:safe_to_integer(Seq)};
        {ok, []} -> {error, channel_not_found};
        {error, _} = Err -> Err
    end.

%% W08：作者自己的新发布不计其未查看——同事务推进其激活订阅 view_seq。
-spec advance_author_view_tx(any(), integer(), integer(), integer()) -> ok.
advance_author_view_tx(Conn, ChannelId, AuthorId, UpdateSeq) ->
    Tb = channel_subscription_repo:tablename(),
    Sql =
        <<"UPDATE ", Tb/binary,
            " SET view_seq = GREATEST(view_seq, $1) "
            "WHERE channel_id = $2 AND user_id = $3 AND status = 1">>,
    case elib_pg:execute(Conn, Sql, [UpdateSeq, ChannelId, AuthorId]) of
        {ok, _} -> ok;
        {error, Reason} -> throw({abort_tx, {author_view_advance_failed, Reason}})
    end.

%% W08：与发布同事务的订阅者未读累加（计划 §6.8：计数/水位变更必须
%% 与发帖同事务，消除事务外累加窗口）。
-spec increment_all_unread_tx(any(), integer(), integer()) -> ok.
increment_all_unread_tx(Conn, ChannelId, AuthorId) ->
    Tb = channel_subscription_repo:tablename(),
    Sql =
        <<"UPDATE ", Tb/binary,
            " SET unread_count = unread_count + 1 "
            "WHERE channel_id = $1 AND status = 1 AND user_id <> $2">>,
    case elib_pg:execute(Conn, Sql, [ChannelId, AuthorId]) of
        {ok, _} -> ok;
        {error, Reason} -> throw({abort_tx, {unread_increment_failed, Reason}})
    end.
