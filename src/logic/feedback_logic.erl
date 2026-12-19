-module(feedback_logic).

%%%
% feedback 业务逻辑模块
% feedback business logic module
%%%

-export([write/3]).
-export([add/10]).
-export([page/5]).
-export([page_reply/7]).
-export([remove/2]).

-include("log.hrl").
-include("common.hrl").

%% ===================================================================
%% API
%% ===================================================================

%% @doc 新增用户反馈
-spec add(
    integer(),
    binary(),
    binary(),
    binary(),
    binary(),
    binary(),
    binary(),
    binary(),
    binary(),
    binary()
) ->
    ok | {ok, non_neg_integer()}.
add(Uid, Did, COS, COSV, AppVsn, Type, Rating, ContactDetail, Body, Attach) ->
    feedback_ds:add(Uid, Did, COS, COSV, AppVsn, Type, Rating, ContactDetail, Body, Attach).

%% @doc 删除用户反馈
-spec remove(integer(), integer()) -> ok.
remove(Uid, FeedbackId) ->
    feedback_ds:remove(Uid, FeedbackId).

%% @doc 分页查询反馈列表
-spec page(binary(), map(), binary(), pos_integer(), pos_integer()) ->
    {ok, map()} | {error, term()}.
page(Column, Where, Order, Page, Size) ->
    feedback_ds:page(Column, Where, Order, Page, Size).

%% @doc 分页查询反馈回复列表（仅反馈提交者本人可查看）
-spec page_reply(integer(), integer(), binary(), map(), binary(), pos_integer(), pos_integer()) ->
    {ok, map()} | {error, term()}.
page_reply(CurrentUid, FeedbackId, Column, Where, Order, Page, Size) ->
    case feedback_ds:find_owner(FeedbackId) of
        {ok, CurrentUid} ->
            feedback_ds:page_reply(Column, Where, Order, Page, Size);
        {ok, _OtherUid} ->
            {error, forbidden};
        {error, not_found} ->
            {error, not_found}
    end.

%% ===================================================================
%% EUnit tests.
%% ===================================================================

write(Op, Uid, #{<<"id">> := Id, <<"content">> := Body}) when
    (Op =:= change orelse Op =:= reply),
    is_integer(Uid),
    Uid > 0,
    is_integer(Id),
    Id > 0,
    Id =< 9223372036854775807,
    is_binary(Body)
->
    case string:trim(Body) of
        <<>> -> {error, invalid};
        _ -> feedback_ds:write(Op, Uid, Id, Body)
    end;
write(_, _, _) ->
    {error, invalid}.
