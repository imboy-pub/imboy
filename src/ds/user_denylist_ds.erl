-module(user_denylist_ds).
%%%
% user_denylist_ds 是用户黑名单数据服务层
% 封装用户黑名单的数据操作
%%%

-include("log.hrl").
-include("common.hrl").

%% ==================== API ====================

-export([count_for_uid/1]).
-export([page_for_uid/3]).
-export([add/3]).
-export([remove/2]).
-export([in_denylist/2]).

%% ===================================================================
%% API Functions
%% ===================================================================

%% @doc 统计用户黑名单数量
%% @param Uid 用户ID
%% @return integer() 黑名单数量
-spec count_for_uid(integer()) -> integer().
count_for_uid(Uid) ->
    user_denylist_repo:count_for_uid(Uid).

%% @doc 获取用户黑名单分页数据
%% @param Uid 用户ID
%% @param Size 每页大小
%% @param Offset 偏移量
%% @return {ok, list(map())} | {error, any()}
-spec page_for_uid(integer(), integer(), integer()) -> {ok, list(map())} | {error, any()}.
page_for_uid(Uid, Size, Offset) ->
    user_denylist_repo:page_for_uid(Uid, Size, Offset).

%% @doc 添加黑名单
%% @param Uid 用户ID
%% @param DeniedUserId 被拉黑的用户ID
%% @param CreatedAt 创建时间
%% @return {ok, integer()} | {error, any()}
-spec add(integer(), integer(), binary()) -> {ok, integer()} | {error, any()}.
add(Uid, DeniedUserId, CreatedAt) ->
    case
        write_with_deny_fence(Uid, DeniedUserId, fun(Conn) ->
            Timeout = deny_fence_timeout(),
            case msg_journal_bot_lease:rotate_block_pair_tx(Conn, Uid, DeniedUserId, Timeout) of
                {ok, Kind} ->
                    case user_denylist_repo:add_tx(Conn, Uid, DeniedUserId, CreatedAt) of
                        {ok, _} = Ok -> {Kind, Ok};
                        {error, _} = Error -> Error
                    end;
                {error, _} = Error ->
                    Error
            end
        end)
    of
        {ordinary, Ok} ->
            %% Ordinary conversations keep their existing best-effort rotation.
            msg_journal_lease_revoke:rotate_relation(Uid, DeniedUserId),
            msg_journal_lease_revoke:rotate_relation(DeniedUserId, Uid),
            Ok;
        {bot, Ok} ->
            Ok;
        Error ->
            Error
    end.

deny_fence_timeout() ->
    case application:get_env(imboy_journal, default_timeout, 5000) of
        N when is_integer(N), N > 0 -> N;
        _ -> 5000
    end.

%% @doc 移除黑名单
%% @param Uid 用户ID
%% @param DeniedUserId 被移除的用户ID
%% @return ok | {error, any()}
-spec remove(integer(), integer()) -> ok | {error, any()}.
remove(Uid, DeniedUserId) ->
    write_with_deny_fence(Uid, DeniedUserId, fun(Conn) ->
        user_denylist_repo:remove_tx(Conn, Uid, DeniedUserId)
    end).

write_with_deny_fence(A, B, Write) ->
    Result = elib_pg:with_tx(fun(Conn) ->
        ok = moment_notice_revision:prepare_deny_tx(Conn, A, B),
        case Write(Conn) of
            {error, Reason} -> throw({abort_tx, Reason});
            Written -> Written
        end
    end),
    case Result of
        {error, {after_commit_failed, Written, Failures}} ->
            ?WARN_LOG({deny_fence_resolution_deferred, A, B, Failures}),
            Written;
        Other ->
            Other
    end.

%% @doc 检查用户是否在黑名单中
%% @param Uid 用户ID
%% @param DeniedUserId 待检查的用户ID
%% @return integer() 1 表示在黑名单中，0 表示不在
-spec in_denylist(integer(), integer()) -> integer().
in_denylist(Uid, DeniedUserId) ->
    user_denylist_repo:in_denylist(Uid, DeniedUserId).

%% ===================================================================
%% Internal Functions
%% ===================================================================
