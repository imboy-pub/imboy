-module(channel_logic_common).
-moduledoc "频道 logic 公共函数 —— 事务内角色读取（R3-5）、编辑时间窗、归档写守卫（T7）等。".
-dialyzer({nowarn_function, [ensure_channel_content_access/2]}).
-compile([nowarn_deprecated_catch]).

-export([channel_transfer/1]).
-export([resolve_channel_id/1]).
-export([decode_positive_id/1]).
-export([get_user_role/2]).
-export([get_user_role_tx/3]).
-export([ensure_channel_content_access/2]).
-export([channel_revoke_window_seconds/0]).
-export([channel_edit_window_seconds/0]).
-export([log_channel_action/6]).
-export([guard_channel_writable/1]).
-export([guard_channel_status_writable/1]).

-include("log.hrl").
-include("error_code.hrl").

-spec channel_transfer(map()) -> map().
channel_transfer(Channel) when is_map(Channel) ->
    Channel.

-spec resolve_channel_id(binary()) -> integer().
resolve_channel_id(ChannelIdBin) ->
    case decode_positive_id(ChannelIdBin) of
        ChannelId when ChannelId > 0 ->
            ChannelId;
        _ ->
            resolve_custom_channel_id(ChannelIdBin)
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

-spec resolve_custom_channel_id(binary()) -> integer().
resolve_custom_channel_id(ChannelIdBin) ->
    try channel_ds:find_by_custom_id(ChannelIdBin) of
        Channel when is_map(Channel) ->
            case maps:get(<<"id">>, Channel, 0) of
                ChannelId when is_integer(ChannelId), ChannelId > 0 ->
                    ChannelId;
                _ ->
                    0
            end;
        _ ->
            0
    catch
        _:_ -> 0
    end.

-spec get_user_role(integer(), integer()) -> integer().
get_user_role(ChannelId, Uid) ->
    case channel_admin_ds:get_role(ChannelId, Uid) of
        Role when is_integer(Role), Role > 0 ->
            Role;
        _ ->
            case channel_ds:find_by_id(ChannelId, <<"*">>) of
                #{<<"creator_uid">> := CreatorUid} when CreatorUid =:= Uid ->
                    3;
                #{<<"owner_id">> := OwnerUid} when OwnerUid =:= Uid ->
                    3;
                _ ->
                    0
            end
    end.

%% @doc 事务内角色读取（R3-5）：与 get_user_role/2 同口径（管理员行优先，
%% 其次 creator_uid/owner_id 视同角色 3），只是两次读都走传入的 Conn。
%% 供归档/恢复的授权判定与写操作同事务。
-spec get_user_role_tx(any(), integer(), integer()) -> integer().
get_user_role_tx(Conn, ChannelId, Uid) ->
    case channel_admin_ds:get_role_tx(Conn, ChannelId, Uid) of
        Role when is_integer(Role), Role > 0 ->
            Role;
        _ ->
            case channel_ds:find_by_id_tx(Conn, ChannelId, <<"*">>) of
                #{<<"creator_uid">> := CreatorUid} when CreatorUid =:= Uid ->
                    3;
                #{<<"owner_id">> := OwnerUid} when OwnerUid =:= Uid ->
                    3;
                _ ->
                    0
            end
    end.

-spec ensure_channel_content_access(integer(), integer()) -> ok | {error, binary()}.
ensure_channel_content_access(Uid, ChannelId) ->
    case channel_ds:find_by_id(ChannelId, <<"id,access_type,visibility,status">>) of
        {error, _} ->
            {error, <<"频道不存在"/utf8>>};
        Channel when is_map(Channel), map_size(Channel) =:= 0 ->
            {error, <<"频道不存在"/utf8>>};
        Channel when is_map(Channel) ->
            Status = maps:get(<<"status">>, Channel, 1),
            case Status =/= 1 of
                true ->
                    {error, <<"频道已禁用或删除"/utf8>>};
                false ->
                    Role = get_user_role(ChannelId, Uid),
                    case Role > 0 of
                        true ->
                            ok;
                        false ->
                            ensure_channel_content_access_by_fields(
                                Uid,
                                ChannelId,
                                maps:get(<<"access_type">>, Channel, 0),
                                maps:get(<<"visibility">>, Channel, 0)
                            )
                    end
            end;
        _ ->
            {error, <<"频道不存在"/utf8>>}
    end.

-spec ensure_channel_content_access_by_fields(integer(), integer(), integer(), integer()) ->
    ok | {error, binary()}.
ensure_channel_content_access_by_fields(Uid, ChannelId, AccessType, Visibility) ->
    case AccessType of
        1 ->
            HasPurchased = channel_order_ds:has_purchased(ChannelId, Uid),
            %% 付费频道的订单购买是唯一权益来源；不能因为历史脏订阅或其他
            %% 订阅写入路径存在，就把付费内容免费放行。
            case HasPurchased of
                true -> ok;
                {error, Reason} -> {error, elib_cnv:safe_to_binary(Reason)};
                _ -> {error, <<"付费频道需要先购买"/utf8>>}
            end;
        _ ->
            case Visibility of
                1 ->
                    case channel_subscription_ds:is_subscribed(ChannelId, Uid) of
                        true -> ok;
                        _ -> {error, <<"私有频道仅限订阅用户访问"/utf8>>}
                    end;
                _ ->
                    ok
            end
    end.

-spec channel_revoke_window_seconds() -> non_neg_integer().
channel_revoke_window_seconds() ->
    case application:get_env(imboy, channel_revoke_window_seconds) of
        {ok, Value} when is_integer(Value), Value >= 0 ->
            Value;
        _ ->
            120
    end.

%% @doc 频道消息编辑时间窗（秒），<=0 表示不限制；默认 24 小时
-spec channel_edit_window_seconds() -> integer().
channel_edit_window_seconds() ->
    case application:get_env(imboy, channel_edit_window_seconds) of
        {ok, Value} when is_integer(Value) ->
            Value;
        _ ->
            86400
    end.

-spec log_channel_action(integer(), integer(), integer() | undefined, binary(), term(), integer()) ->
    ok.
log_channel_action(Uid, ChannelId, MessageId, Action, Result, StartMs) ->
    CostMs = erlang:max(0, elib_dt:millisecond() - StartMs),
    ?INFO_LOG([
        channel_action,
        {uid, Uid},
        {channel_id, ChannelId},
        {message_id, MessageId},
        {action, Action},
        {result, result_tag(Result)},
        {cost_ms, CostMs}
    ]),
    ok.

-spec result_tag(term()) -> binary().
result_tag(ok) ->
    <<"ok">>;
result_tag(changed) ->
    <<"changed">>;
result_tag(noop) ->
    <<"noop">>;
result_tag(<<"changed">>) ->
    <<"changed">>;
result_tag(<<"noop">>) ->
    <<"noop">>;
result_tag(<<"error">>) ->
    <<"error">>;
result_tag(<<"denied">>) ->
    <<"denied">>;
result_tag({error, _}) ->
    <<"error">>;
result_tag(_) ->
    <<"unknown">>.

%% @doc T7 归档写守卫（R3 #9-13）：channel→workspace 前置检查。
%% W0 最小可行接入：这些写路径 repo 自动提交，无法与业务写同事务，
%% 存在"检查-写窗口"（检查通过后、写提交前归档的竞态最多漏拦一次写）；
%% 残留风险已列 WP4 报告。失败返回 {error, {980, Msg}} 元组形态，
%% 各 handler 已有 is_integer(Code) 分支透传 envelope code；
%% personal 频道由 resolver 直通（零行为变化）。
-spec guard_channel_writable(integer()) -> ok | {error, {integer(), binary()}}.
guard_channel_writable(ChannelId) ->
    case workspace_guard:ensure_writable({channel, ChannelId}) of
        ok ->
            ok;
        {error, {Code, Msg}} when is_integer(Code) ->
            {error, {Code, Msg}}
    end.

%% @doc G-C13（2026-12-08 四链路复审）归档频道内容写守卫：channel.status 门。
%% 与 do_publish_message 既有 status 门同口径——仅 status=1 放行，
%% 归档(0)/删除(-1) 频道一律拒绝内容写。personal 频道不在
%% workspace_guard 射程内（resolver 直通），必须由本守卫收口；
%% workspace-scope 频道的工作区归档门仍由各 DS 写事务的
%% workspace_guard:write_tx 承接（980 透传臂已存在），此处不重复前置。
%% 错误形状与 guard_channel_writable 一致（{error, {980, Msg}} 元组，
%% handler 既有 is_integer(Code) 臂透传 envelope code）。status 读失败
%% fail-closed 拒绝（与 workspace_guard SEC-03 同原则）。
-spec guard_channel_status_writable(integer()) -> ok | {error, {integer(), binary()}}.
guard_channel_status_writable(ChannelId) ->
    case channel_ds:find_by_id(ChannelId, <<"status">>) of
        #{<<"status">> := 1} ->
            ok;
        _ ->
            {error, {?ERR_WORKSPACE_ARCHIVED, <<"频道已归档或删除，写操作被拒绝"/utf8>>}}
    end.
