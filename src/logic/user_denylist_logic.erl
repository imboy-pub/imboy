-module(user_denylist_logic).

-moduledoc "user_denylist 业务逻辑模块 / business logic module。".
%%%
% user_denylist 业务逻辑模块
% user_denylist business logic module
%%%

-export([
    add/2,
    add/3,
    remove/2
]).
-export([page/3]).
-export([in_denylist/2]).
-export([blocked_between/2]).

-include_lib("eunit/include/eunit.hrl").
-include_lib("kernel/include/logger.hrl").
-include("common.hrl").

%% ===================================================================
%% API
%% ===================================================================

%% @doc 黑名单分页列表
%% 获取用户黑名单的分页数据
%% @param Uid 用户ID
%% @param Page 页码
%% @param Size 每页大小
%% @return map() 包含 total、page、size、list 的分页结果
-spec page(integer(), integer(), integer()) -> map().
page(Uid, Page, Size) when Page > 0 ->
    Offset = (Page - 1) * Size,
    Total = user_denylist_ds:count_for_uid(Uid),
    case user_denylist_ds:page_for_uid(Uid, Size, Offset) of
        {ok, []} ->
            #{total => Total, page => Page, size => Size, list => []};
        {ok, Items0} ->
            Items2 = [
                #{
                    <<"denied_user_id">> => maps:get(<<"denied_user_id">>, Row),
                    <<"created_at">> => maps:get(<<"created_at">>, Row, <<>>),
                    <<"nickname">> => maps:get(<<"nickname">>, Row, <<>>),
                    <<"avatar">> => maps:get(<<"avatar">>, Row, <<>>),
                    <<"account">> => maps:get(<<"account">>, Row, <<>>),
                    <<"sign">> => maps:get(<<"sign">>, Row, <<>>),
                    <<"remark">> => maps:get(<<"remark">>, Row, <<>>),
                    <<"tag">> => maps:get(<<"tag">>, Row, <<>>),
                    <<"gender">> => maps:get(<<"gender">>, Row, 0),
                    <<"region">> => maps:get(<<"region">>, Row, <<>>),
                    <<"source">> => maps:get(<<"source">>, Row, <<>>)
                }
             || Row <- Items0
            ],
            #{total => Total, page => Page, size => Size, list => Items2};
        _ ->
            #{total => Total, page => Page, size => Size, list => []}
    end.

%% @doc 添加黑名单
%% 将用户添加到黑名单
%% @param Uid 当前用户ID
%% @param DeniedUserId 被拉黑的用户ID
%% @return binary() 操作时间戳
-spec add(integer(), integer()) -> {ok, binary()} | {error, term()}.
%% BUG-008（API 验收 2026-12-19）：原 DS 失败路径 erlang:error(denylist_write_failed)
%% 直接崩请求进程 → HTTP 500 空 body。修复：改为错误返回值，由 handler
%% 落错误信封；缓存失效只在成功路径执行。
add(Uid, DeniedUserId) ->
    Now = elib_dt:now(),
    case user_denylist_ds:add(Uid, DeniedUserId, Now) of
        {ok, _} ->
            ok = invalidate_after_denylist_write(Uid, DeniedUserId),
            {ok, Now};
        {error, Reason} ->
            ?LOG_ERROR([denylist_write_failed, Uid, DeniedUserId, Reason]),
            {error, {denylist_write_failed, Reason}}
    end.

%% @doc 兼容旧入口：保留 remark 参数
-spec add(integer(), integer(), binary()) -> {ok, binary()} | {error, term()}.
add(Uid, DeniedUserId, _Remark) ->
    add(Uid, DeniedUserId).

%% @doc 移除黑名单
%% 将用户从黑名单中移除
%% @param Uid 当前用户ID
%% @param DeniedUserId 被移除的用户ID
%% @return ok | {error, term()}
-spec remove(integer(), integer()) -> ok | {error, term()}.
remove(Uid, DeniedUserId) ->
    case user_denylist_ds:remove(Uid, DeniedUserId) of
        ok ->
            ok = invalidate_after_denylist_write(Uid, DeniedUserId),
            ok;
        {error, Reason} ->
            ?LOG_ERROR([denylist_remove_failed, Uid, DeniedUserId, Reason]),
            {error, {denylist_write_failed, Reason}}
    end.

%% @doc 检查用户是否在黑名单中
%% 检查指定用户是否在当前用户的黑名单中
%% @param Uid 当前用户ID
%% @param DeniedUserId 待检查的用户ID
%% @return integer() 1 表示在黑名单中，0 表示不在
-spec in_denylist(integer(), integer()) -> integer().
in_denylist(Uid, DeniedUserId) ->
    Key = {in_denylist, Uid, DeniedUserId},
    Fun = fun() ->
        try
            user_denylist_ds:in_denylist(Uid, DeniedUserId)
        catch
            error:denylist_read_unavailable -> imboy_cache:uncached(1)
        end
    end,
    % 缓存10天
    imboy_cache:memo(Fun, Key, 864000).

%% @doc B-01：双向拉黑判定——任一方向存在拉黑即 true。
%% 用于邀请类点对点接触的撮合门（频道邀请/工作区邀请，与好友申请同级）：
%% 无论拉黑方向性矩阵最终取哪个选项，「存在拉黑关系就不撮合直接邀请」
%% 在三个选项下语义一致，故先行接线、不依赖矩阵拍板。
%% 与 check_relationship3 一样，无法确认黑名单时拒绝；未知结果零 TTL，
%% 不把临时 DB 故障保留成长期权限缓存（对齐 B-01 测试矩阵口径）。
%% 矩阵拍板后此处并入 user_block_decision 单点判定。
-spec blocked_between(integer(), integer()) -> boolean().
blocked_between(UidA, UidB) ->
    try
        in_denylist(UidA, UidB) > 0 orelse in_denylist(UidB, UidA) > 0
    catch
        _:_ -> true
    end.

%% ===================================================================
%% Internal Function Definitions
%% ===================================================================

%% B-01: both add and remove clear the cached deny state and its related
%% relationship result in the existing order. This is after the durable
%% write/fences; observe cache sync failure without retrying the mutation.
-spec invalidate_after_denylist_write(integer(), integer()) -> ok.
invalidate_after_denylist_write(Uid, DeniedUserId) ->
    CacheResult = imboy_cache:invalidate({in_denylist, Uid, DeniedUserId}),
    _ = friend_ds:invalidate_cache(Uid, DeniedUserId),
    case CacheResult of
        ok ->
            ok;
        {error, sync_unavailable} ->
            logger:warning(#{event => denylist_cache_sync_unavailable_after_write})
    end.

%% ===================================================================
%% EUnit tests.
%% ===================================================================
