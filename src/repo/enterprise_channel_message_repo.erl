-module(enterprise_channel_message_repo).

-moduledoc "企业频道消息仓储（V3-23 INT-50）—— 企业频道代发/指定员工发送的真源。".
%%%
% enterprise_channel_message_repo 是企业频道消息（migration 00000241 新表
% enterprise_channel_message）的仓储层。
%
% 行语义与 msg_c2c/msg_c2g 同族：
%   * msg_id 为业务消息 ID（uuidv7 binary），UNIQUE；
%   * e2ee 恒 NULL（企业托管非 E2EE，DB CHECK ck_ecm_non_e2ee 强制）；
%   * scope 边界（org/workspace/channel status=1）由 logic 层经
%     channel_repo:internal_find_tx fail-closed 校验后写入，本表不重复
%     组织树 JOIN（写入前已定界）；
%   * 审计/origin/webhook 事件沿用 enterprise_message_logic:finish_accept
%     同事务收尾（msg_channel resource type）。
%%%

-export([
    insert_tx/7,
    project_pg_feed_tx/7,
    project_tx/9,
    find_tx/2,
    count_for_channel_tx/2,
    system_sender_names/2
]).

%%%===================================================================
%%% API
%%%===================================================================

%% @doc 事务内插入频道消息行。FromId 为 human 解析 uid 或 application
%% principal uid（与 msg_c2c/msg_c2g 的 from_id 语义一致）。
-spec insert_tx(any(), pos_integer(), pos_integer(), pos_integer(), binary(), binary(), map()) ->
    {ok, pos_integer()} | {error, term()}.
insert_tx(Conn, ChannelId, OrgId, FromId, MsgId, MsgType, Payload) ->
    RowId = elib_tsid:generate(enterprise_channel_message),
    Sql =
        <<
            %% accepted 时刻与 server_ts 同事务 PG 时钟（NOW()，R03/D04 口径）。
            "INSERT INTO enterprise_channel_message"
            " (id, channel_id, organization_id, from_id, msg_id, msg_type, payload,"
            "  e2ee, server_ts, created_at)"
            " VALUES ($1,$2,$3,$4,$5,$6,$7::jsonb,NULL,NOW(),NOW())"
        >>,
    case
        elib_pg:query(Conn, Sql, [
            RowId, ChannelId, OrgId, FromId, MsgId, MsgType, jsone:encode(Payload)
        ])
    of
        {ok, _} -> {ok, RowId};
        {error, Reason} -> {error, Reason}
    end.

%% PG-owned announcements share the canonical channel row ID and sequence.
%% Journal-only digest columns stay NULL on this path.
-spec project_pg_feed_tx(
    pid(), pos_integer(), pos_integer(), pos_integer(), binary(), binary(), map()
) ->
    ok | {error, term()}.
project_pg_feed_tx(Conn, RowId, Channel, Author, Name, Content, #{type := Type, body := Body}) ->
    case channel_message_repo:allocate_update_seq_tx(Conn, Channel) of
        {ok, Seq} ->
            Data = #{
                id => RowId,
                channel_id => Channel,
                author_id => Author,
                author_name => feed_author_name(Name),
                author_avatar => <<>>,
                content => Content,
                msg_type => Type,
                payload => jsone:encode(Body, [native_utf8]),
                update_seq => Seq,
                created_at => elib_dt:now()
            },
            {Sql, Params} = elib_pg_sql:insert(channel_message_repo:tablename(), Data),
            case elib_pg:execute_count(Conn, Sql, Params) of
                {ok, 1} ->
                    ok = channel_message_repo:increment_all_unread_tx(Conn, Channel, Author),
                    channel_message_repo:advance_author_view_tx(Conn, Channel, Author, Seq);
                {error, _} = Error ->
                    Error;
                _ ->
                    {error, channel_feed_insert_failed}
            end;
        {error, _} = Error ->
            Error
    end.

%% The generic feed label has a smaller column than the system display name.
%% Keep the original registration snapshot in the message payload.
feed_author_name(Name) ->
    Characters = unicode:characters_to_list(Name),
    unicode:characters_to_binary(lists:sublist(Characters, 200)).

-spec project_tx(
    pid(),
    pos_integer(),
    pos_integer(),
    pos_integer(),
    pos_integer(),
    binary(),
    binary(),
    map(),
    binary()
) ->
    ok | {error, term()}.
project_tx(Conn, Row, Channel, Org, Actor, Id, Type, Payload, At) ->
    Sql = <<
        "INSERT INTO enterprise_channel_message (id,channel_id,organization_id,from_id,msg_id,msg_type,payload,"
        "e2ee,server_ts,created_at) VALUES ($1,$2,$3,$4,$5,$6,$7::jsonb,NULL,$8,$8) ON CONFLICT DO NOTHING RETURNING id"
    >>,
    Params = [Row, Channel, Org, Actor, Id, Type, jsone:encode(Payload), At],
    case elib_pg:query(Conn, Sql, Params) of
        {ok, [#{<<"id">> := Row}]} -> ok;
        {ok, []} -> verify_projected(Conn, Params);
        {error, _} = Error -> Error;
        _ -> {error, enterprise_channel_projection_conflict}
    end.

verify_projected(Conn, Params) ->
    Sql = <<
        "SELECT id FROM enterprise_channel_message WHERE id=$1 AND channel_id=$2 AND organization_id=$3 "
        "AND from_id=$4 AND msg_id=$5 AND msg_type=$6 AND payload=$7::jsonb AND server_ts=$8 AND created_at=$8"
    >>,
    case elib_pg:query(Conn, Sql, Params) of
        {ok, [_]} -> ok;
        {ok, []} -> {error, enterprise_channel_projection_conflict};
        {error, _} = Error -> Error
    end.

%% @doc 按业务消息 ID 读回行（幂等登记 fetch_row_id_tx / 断言用）。
-spec find_tx(any(), binary()) -> {ok, map()} | {error, not_found}.
find_tx(Conn, MsgId) when is_binary(MsgId) ->
    Sql =
        <<
            "SELECT id, channel_id, organization_id, from_id, msg_id, msg_type,"
            " payload::text AS payload, e2ee, server_ts, created_at"
            " FROM enterprise_channel_message WHERE msg_id = $1 LIMIT 1"
        >>,
    case elib_pg:query(Conn, Sql, [MsgId]) of
        {ok, [Row | _]} -> {ok, Row};
        {ok, []} -> {error, not_found};
        {error, _} -> {error, not_found}
    end;
find_tx(_Conn, _MsgId) ->
    {error, not_found}.

%% @doc 频道消息计数（断言/诊断用）。
-spec count_for_channel_tx(any(), pos_integer()) ->
    {ok, non_neg_integer()} | {error, term()}.
count_for_channel_tx(Conn, ChannelId) when is_integer(ChannelId) ->
    Sql = <<"SELECT COUNT(*) AS n FROM enterprise_channel_message WHERE channel_id = $1">>,
    case elib_pg:query(Conn, Sql, [ChannelId]) of
        {ok, [#{<<"n">> := N} | _]} -> {ok, N};
        {ok, []} -> {ok, 0};
        {error, Reason} -> {error, Reason}
    end.

%% Read the signed sender snapshot for canonical message rows in one batch.
-spec system_sender_names(pos_integer(), [pos_integer()]) -> {ok, [map()]} | {error, term()}.
system_sender_names(ChannelId, Ids) ->
    Sql = <<
        "SELECT source.id, source.payload->'origin'->>'system_display_name' AS system_sender_name"
        " FROM enterprise_channel_message source JOIN channel_message feed"
        " ON feed.id=source.id AND feed.channel_id=source.channel_id AND feed.author_id=source.from_id"
        " WHERE source.channel_id=$1 AND source.id=ANY($2::bigint[])"
        " AND source.payload->'origin'->>'kind'='integration_system'"
        " AND source.payload->'origin'->>'sender_kind'='system'"
    >>,
    elib_pg:query(Sql, [ChannelId, Ids]).
