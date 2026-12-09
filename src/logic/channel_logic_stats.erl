-module(channel_logic_stats).
-compile([nowarn_deprecated_catch]).

-export([get_channel_stats/2]).
-export([get_channel_stats_admin/1]).
-export([record_message_view/3]).
-export([add_reaction/4]).
-export([remove_reaction/4]).
-export([list_message_reactions/1]).
-export([get_daily_stats/3]).

-spec get_channel_stats(integer(), binary()) -> {ok, map()} | {error, binary()}.
get_channel_stats(Uid, ChannelIdBin) ->
    ChannelId = decode_positive_id(ChannelIdBin),
    case ChannelId of
        0 ->
            {error, <<"频道不存在"/utf8>>};
        _ ->
            case channel_logic_common:ensure_channel_content_access(Uid, ChannelId) of
                {error, Reason} ->
                    {error, Reason};
                ok ->
                    fetch_channel_stats(ChannelId, ChannelIdBin)
            end
    end.

%% @doc 管理后台统计：跳过频道订阅者访问校验（adm 侧已做管理员鉴权，
%% 管理员通常无频道角色，走 ensure_channel_content_access 恒被拒）。
-spec get_channel_stats_admin(binary()) -> {ok, map()} | {error, binary()}.
get_channel_stats_admin(ChannelIdBin) ->
    ChannelId = decode_positive_id(ChannelIdBin),
    case ChannelId of
        0 ->
            {error, <<"频道不存在"/utf8>>};
        _ ->
            fetch_channel_stats(ChannelId, ChannelIdBin)
    end.

fetch_channel_stats(ChannelId, ChannelIdBin) ->
    case channel_ds:find_by_id(ChannelId, <<"id,name,subscriber_count">>) of
        {error, _} ->
            {error, <<"频道不存在"/utf8>>};
        Channel when is_map(Channel) ->
            case get_message_stats(ChannelId) of
                {ok, TotalMessages, TotalViews} ->
                    case channel_ds:get_reaction_count(ChannelId) of
                        {ok, Reactions} ->
                            Stats = #{
                                <<"channel_id">> => ChannelIdBin,
                                <<"subscriber_count">> => maps:get(
                                    <<"subscriber_count">>, Channel, 0
                                ),
                                <<"total_messages">> => TotalMessages,
                                <<"total_views">> => TotalViews,
                                <<"total_reactions">> => Reactions
                            },
                            {ok, Stats};
                        {error, Reason} ->
                            {error, elib_cnv:safe_to_binary(Reason)};
                        UnexpectedReactions ->
                            {error, elib_cnv:safe_to_binary(UnexpectedReactions)}
                    end;
                {error, Reason} ->
                    {error, elib_cnv:safe_to_binary(Reason)};
                UnexpectedStats ->
                    {error, elib_cnv:safe_to_binary(UnexpectedStats)}
            end;
        _Unexpected ->
            {error, <<"频道不存在"/utf8>>}
    end.

-spec get_message_stats(integer()) ->
    {ok, non_neg_integer(), non_neg_integer()} | {error, term()}.
get_message_stats(ChannelId) ->
    channel_message_ds:get_stats(ChannelId).

-spec record_message_view(integer(), binary(), binary()) ->
    ok | {error, binary() | {integer(), binary()}}.
record_message_view(Uid, ChannelIdBin, MessageIdBin) ->
    ChannelId = channel_logic_common:resolve_channel_id(ChannelIdBin),
    MessageId = decode_positive_id(MessageIdBin),
    case ChannelId of
        0 ->
            {error, <<"频道不存在"/utf8>>};
        _ when MessageId =:= 0 ->
            {error, <<"消息不存在"/utf8>>};
        _ ->
            case channel_logic_common:ensure_channel_content_access(Uid, ChannelId) of
                ok ->
                    case ensure_message_in_channel(MessageId, ChannelId) of
                        {error, Reason} ->
                            {error, Reason};
                        ok ->
                            case channel_ds:has_viewed_message(MessageId, Uid) of
                                true ->
                                    ok;
                                false ->
                                    Now = elib_dt:now(),
                                    case
                                        channel_ds:insert_message_view(
                                            ChannelId, MessageId, Uid, Now
                                        )
                                    of
                                        {ok, _} ->
                                            ok;
                                        %% 稳定错误码原样透传（archived 时 DS 已 skip 返回 ok）
                                        {error, {Code, Msg}} when is_integer(Code) ->
                                            {error, {Code, Msg}};
                                        {error, Reason} ->
                                            {error, elib_cnv:safe_to_binary(Reason)};
                                        Unexpected ->
                                            {error, elib_cnv:safe_to_binary(Unexpected)}
                                    end;
                                {error, Reason} ->
                                    {error, elib_cnv:safe_to_binary(Reason)};
                                Unexpected ->
                                    {error, elib_cnv:safe_to_binary(Unexpected)}
                            end
                    end;
                {error, Reason} ->
                    {error, elib_cnv:safe_to_binary(Reason)}
            end
    end.

-spec add_reaction(integer(), binary(), binary(), binary()) ->
    ok | {error, binary() | {integer(), binary()}}.
add_reaction(Uid, ChannelIdBin, MessageIdBin, ReactionType) ->
    ChannelId = channel_logic_common:resolve_channel_id(ChannelIdBin),
    MessageId = decode_positive_id(MessageIdBin),
    case ChannelId of
        0 ->
            {error, <<"频道不存在"/utf8>>};
        _ when MessageId =:= 0 ->
            {error, <<"消息不存在"/utf8>>};
        _ ->
            case channel_logic_common:ensure_channel_content_access(Uid, ChannelId) of
                ok ->
                    %% T7 归档写守卫（R3 #10 收口）：reaction 写已由上游
                    %% ensure_channel_content_access 的 status≠1 门拒绝归档/删除
                    %% 频道（2026-12-08 G-C13 收尾行为核验；channel_repo 反应写
                    %% 事务本身无 status 守卫，勿据此旧注释误判 DS 层有防线）。
                    do_add_reaction(ChannelId, MessageId, Uid, ReactionType);
                {error, Reason} ->
                    {error, elib_cnv:safe_to_binary(Reason)}
            end
    end.

do_add_reaction(ChannelId, MessageId, Uid, ReactionType) ->
    case ensure_message_in_channel(MessageId, ChannelId) of
        {error, Reason} ->
            {error, Reason};
        ok ->
            Now = elib_dt:now(),
            case
                channel_ds:insert_reaction(
                    ChannelId, MessageId, Uid, ReactionType, Now
                )
            of
                {ok, _} -> ok;
                %% 稳定错误码（980 等）原样透传供 handler envelope 映射
                {error, {Code, Msg}} when is_integer(Code) -> {error, {Code, Msg}};
                {error, Reason} -> reaction_error(Reason);
                Unexpected -> {error, elib_cnv:safe_to_binary(Unexpected)}
            end
    end.

-spec remove_reaction(integer(), binary(), binary(), binary()) ->
    ok | {error, binary() | {integer(), binary()}}.
remove_reaction(Uid, ChannelIdBin, MessageIdBin, ReactionType) ->
    ChannelId = channel_logic_common:resolve_channel_id(ChannelIdBin),
    MessageId = decode_positive_id(MessageIdBin),
    case ChannelId of
        0 ->
            {error, <<"频道不存在"/utf8>>};
        _ when MessageId =:= 0 ->
            {error, <<"消息不存在"/utf8>>};
        _ ->
            case channel_logic_common:ensure_channel_content_access(Uid, ChannelId) of
                ok ->
                    %% T7 归档写守卫（R3 #10 收口）：归档/删除拒绝见上游内容门
                    %% （ensure_channel_content_access status≠1，同 add_reaction）。
                    do_remove_reaction(ChannelId, MessageId, Uid, ReactionType);
                {error, Reason} ->
                    {error, elib_cnv:safe_to_binary(Reason)}
            end
    end.

do_remove_reaction(ChannelId, MessageId, Uid, ReactionType) ->
    case ensure_message_in_channel(MessageId, ChannelId) of
        {error, Reason} ->
            {error, Reason};
        ok ->
            case channel_ds:delete_reaction(ChannelId, MessageId, Uid, ReactionType) of
                {ok, _} -> ok;
                %% 稳定错误码（980 等）原样透传供 handler envelope 映射
                {error, {Code, Msg}} when is_integer(Code) -> {error, {Code, Msg}};
                {error, Reason} -> reaction_error(Reason);
                Unexpected -> {error, elib_cnv:safe_to_binary(Unexpected)}
            end
    end.

reaction_error(dead_connection) ->
    {error, {503, <<"服务暂时不可用，请稍后重试"/utf8>>}};
reaction_error(no_connection) ->
    {error, {503, <<"服务暂时不可用，请稍后重试"/utf8>>}};
reaction_error({db_exception, _Class, _Reason}) ->
    {error, {503, <<"服务暂时不可用，请稍后重试"/utf8>>}};
reaction_error(Reason) ->
    {error, elib_cnv:safe_to_binary(Reason)}.

%% @doc 消息反应列表：数据源与写入侧同表（channel_reaction），按类型聚合。
%% 此前误走 msg_reaction_ds（msg_reaction 表，msg_type='channel' 恒空）。
-spec list_message_reactions(integer()) -> {ok, list(map())} | {error, binary()}.
list_message_reactions(MessageId) ->
    Sql = <<
        "SELECT reaction_type, COUNT(*) AS cnt FROM channel_reaction "
        "WHERE message_id = $1 GROUP BY reaction_type ORDER BY cnt DESC, reaction_type"
    >>,
    case elib_pg:query(Sql, [MessageId]) of
        {ok, Rows} -> {ok, Rows};
        {error, Reason} -> {error, elib_cnv:safe_to_binary(Reason)}
    end.

%% @doc IDOR 防御：校验 MessageId 确实属于 ChannelId，防止调用者用自己有权访问
%% 的频道 A 的 ChannelId，配合猜测/枚举到的另一频道 B 的 MessageId，对 B 里
%% 自己无权访问的消息插入反应/浏览记录（channel_ds:insert_reaction /
%% insert_message_view 本身不做归属校验，需要调用方在此收口）。
%% 参考 get_message_reactions/3、channel_logic_message:revoke_message/3
%% 已有的同款校验模式。
-spec ensure_message_in_channel(integer(), integer()) -> ok | {error, binary()}.
ensure_message_in_channel(MessageId, ChannelId) ->
    case channel_message_ds:find_by_id(MessageId) of
        #{<<"channel_id">> := MsgChannelId} when MsgChannelId =:= ChannelId ->
            ok;
        _ ->
            {error, <<"消息不属于该频道"/utf8>>}
    end.

-spec get_daily_stats(integer(), binary(), integer()) -> {ok, list(map())} | {error, binary()}.
get_daily_stats(Uid, ChannelIdBin, Days) ->
    ChannelId = decode_positive_id(ChannelIdBin),
    case ChannelId of
        0 ->
            {error, <<"频道不存在"/utf8>>};
        _ ->
            case channel_logic_common:ensure_channel_content_access(Uid, ChannelId) of
                {error, Reason} ->
                    {error, Reason};
                ok ->
                    case channel_ds:get_daily_stats(ChannelId, Days) of
                        {ok, Stats} when is_list(Stats) ->
                            {ok, [S || S <- Stats, is_map(S)]};
                        {ok, UnexpectedStats} ->
                            {error, elib_cnv:safe_to_binary(UnexpectedStats)};
                        {error, Reason} ->
                            {error, elib_cnv:safe_to_binary(Reason)};
                        Unexpected ->
                            {error, elib_cnv:safe_to_binary(Unexpected)}
                    end
            end
    end.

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
