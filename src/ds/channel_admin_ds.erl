-module(channel_admin_ds).
-moduledoc "频道管理员数据服务（G3）—— logic 层不应直调 channel_admin_repo。".
%%%
% channel_admin_ds — G3 架构治理：channel_logic_message/common 不应直调 channel_admin_repo
% G3: thin DS wrapper for channel admins
%%%

-include("log.hrl").

%% ==================== API ====================
-export([add/1]).
-export([get_role_tx/3, stage_removal_tx/4]).
-export([add/2]).
-export([delete/2]).
-export([list_by_channel/1]).
-export([update_role/3]).
-export([get_role/2]).
-export([find/2]).
-export([page/5]).

-spec add(map()) -> {ok, integer()} | {error, any()}.
add(Data) ->
    %% T7 归档写守卫（R3 #13 收口）：添加频道管理员与守卫同事务
    %% （{channel, Id} → workspace 行锁）；create_channel 事务内路径用 add/2。
    ChannelId = maps:get(channel_id, Data, 0),
    #{user_id := Uid, role := Role} = Data,
    Action = <<"channel_admin_added">>,
    write_with_notice(ChannelId, Uid, Action, #{<<"role">> => Role}, fun(Conn) ->
        channel_admin_repo:add(Conn, Data)
    end).

-spec add(epgsql:connection(), map()) -> {ok, integer()} | {error, any()}.
add(Conn, Data) -> channel_admin_repo:add(Conn, Data).

-spec delete(integer(), integer()) -> {ok, integer()} | {error, any()}.
delete(ChannelId, AdminUid) ->
    %% T7 归档写守卫（R3 #13 收口）：移除频道管理员与守卫同事务
    Action = <<"channel_admin_removed">>,
    write_with_notice(ChannelId, AdminUid, Action, #{}, fun(Conn) ->
        channel_admin_repo:delete_tx(Conn, ChannelId, AdminUid)
    end).

-spec list_by_channel(integer()) -> {ok, list(map())} | {error, any()}.
list_by_channel(ChannelId) -> channel_admin_repo:list_by_channel(ChannelId).

-spec update_role(integer(), integer(), integer()) -> {ok, integer()} | {error, any()}.
update_role(ChannelId, Uid, Role) ->
    %% T7 归档写守卫（R3 #13 收口）：管理员角色变更与守卫同事务
    Action = <<"channel_admin_role_updated">>,
    write_with_notice(ChannelId, Uid, Action, #{<<"role">> => Role}, fun(Conn) ->
        channel_admin_repo:update_role_tx(Conn, ChannelId, Uid, Role)
    end).

write_with_notice(ChannelId, Uid, Action, Fields, Write) ->
    Preflight = fun(Conn) -> workspace_guard:ensure_writable_tx(Conn, {channel, ChannelId}) end,
    Result = workspace_journal_lifecycle:change_channel(
        ChannelId, {admin_role, Uid, Action, Fields}, {source_first, Preflight}, fun(Conn) ->
            Revision = channel_admin_revision:prepare_tx(Conn, ChannelId, Uid),
            case Write(Conn) of
                {ok, Count} = Written when Count > 0 ->
                    ok = ensure_posting_eligibility(Conn, ChannelId, Uid, Fields),
                    ok = stage_role_notice(Conn, ChannelId, Uid, Action, Fields, Revision),
                    Written;
                Other ->
                    Other
            end
        end
    ),
    case Result of
        {error, {after_commit_failed, Written, Failures}} ->
            ?WARN_LOG({channel_admin_notice_delivery_deferred, Action, ChannelId, Failures}),
            Written;
        Other ->
            Other
    end.

ensure_posting_eligibility(Conn, ChannelId, Uid, #{<<"role">> := Role}) when Role > 0 ->
    case channel_admin_repo:role_snapshot_tx(Conn, ChannelId, Uid) of
        {ok, Role} -> ok;
        {ok, _} -> elib_pg:abort({abort_tx, channel_parent_authority_required});
        {error, Reason} -> elib_pg:abort({abort_tx, Reason})
    end;
ensure_posting_eligibility(_, _, _, _) ->
    ok.

-spec get_role(integer(), integer()) -> integer() | {error, any()}.
get_role(ChannelId, Uid) -> channel_admin_repo:get_role(ChannelId, Uid).

-spec find(integer(), integer()) -> map() | {error, any()}.
find(ChannelId, Uid) -> channel_admin_repo:find(ChannelId, Uid).

%% @doc 事务内角色读取（R3-5：供归档/恢复的授权判定在写事务内复用）。
-spec get_role_tx(any(), integer(), integer()) -> integer().
get_role_tx(Conn, ChannelId, Uid) ->
    channel_admin_repo:get_role_tx(Conn, ChannelId, Uid).

-spec page(binary(), map(), binary(), pos_integer(), pos_integer()) ->
    {ok, map()} | {error, term()}.
page(Column, Where, Order, Page, Size) ->
    Tb = channel_admin_repo:tablename(),
    elib_pg:page_with_total(Tb, Column, Where, Order, Page, Size).

-spec stage_removal_tx(any(), pos_integer(), pos_integer(), pos_integer()) -> ok.
stage_removal_tx(Conn, ChannelId, Uid, Revision) ->
    stage_role_notice(Conn, ChannelId, Uid, <<"channel_admin_removed">>, #{}, Revision).

stage_role_notice(Conn, ChannelId, Uid, Action, Fields, Revision) ->
    Key = integer_to_binary(Revision),
    Payload = Fields#{<<"channel_id">> => ChannelId, <<"role_revision">> => Key},
    case msg_s2c_ds:send_tx(Conn, 0, [Uid], Action, Payload, <<"channel-admin:", Key/binary>>) of
        ok -> ok;
        {error, Reason} -> throw({abort_tx, Reason})
    end.
