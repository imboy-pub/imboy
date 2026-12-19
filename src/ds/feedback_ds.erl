-module(feedback_ds).
-moduledoc "反馈领域服务模块 / feedback domain service。".
-dialyzer({nowarn_function, [add/10]}).
%%%
% feedback 领域服务模块
% feedback domain service 缩写
%%%

%% @doc 新增用户反馈
%% 添加用户反馈，通过 MD5 去重避免重复提交
%% @param Uid 用户ID
%% @param Did 设备ID
%% @param COS 客户端操作系统
%% @param COSV 客户端操作系统版本
%% @param AppVsn 应用版本
%% @param Type 反馈类型
%% @param Rating 评分
%% @param ContactDetail 联系方式
%% @param Body 反馈内容
%% @param Attach 附件信息
%% @returns ok | {ok, non_neg_integer()}
-export([write/4]).
-export([add/10]).
-export([page/5]).
-export([page_reply/5]).
-export([find_owner/1]).

%% @doc 删除用户反馈
%% 软删除反馈，将状态更新为 -1
%% @param Uid 用户ID
%% @param FeedbackId 反馈ID
%% @returns ok
-export([remove/2]).

%% @doc 添加反馈回复
%% 为反馈添加回复，并更新反馈状态
%% @param Data 回复数据映射
%% @returns ok
-export([add_reply/1]).

-include_lib("eunit/include/eunit.hrl").
-include("log.hrl").
-include_lib("kernel/include/logger.hrl").
-include("common.hrl").

%% ===================================================================
%% API
%% ===================================================================

%%% add方法
%%% 新增用户反馈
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
    ok | {ok, non_neg_integer()} | {error, any()}.
% feedback_ds:add(Uid, Did, COS, COSV, AppVsn, ContactDetail, Body, Attach)
add(Uid, Did, COS, COSV, AppVsn, Type, Rating, ContactDetail, Body, Attach) ->
    FeedbackMd5 = elib_hasher:md5(
        elib_cnv:implode("", [
            Uid, Did, AppVsn, Type, Body
        ])
    ),

    % 使用安全的参数化查询，避免SQL注入
    Count = elib_pg:pluck_value(
        <<"feedback">>,
        <<"count(*)">>,
        #{<<"feedback_md5">> => FeedbackMd5},
        #{},
        0
    ),
    case true of
        _ when Count > 0 ->
            ok;
        _ ->
            case
                feedback_repo:add(
                    Uid,
                    Did,
                    COS,
                    COSV,
                    AppVsn,
                    Type,
                    Rating,
                    ContactDetail,
                    Body,
                    Attach,
                    FeedbackMd5
                )
            of
                % BUG#134（生产实证 8/13+8/16 四次 500 空 body）：
                % feedback_repo:add 成功契约是 ok（repo 单测锁定），此前 case 只
                % 匹配 {ok, _}，ok 命中 case_clause → 进程崩溃 → cowboy 500 →
                % INSERT 已提交但客户端「操作失败」。两个成功形态都放行。
                ok ->
                    ok;
                {ok, _} ->
                    ok;
                {error, Reason} ->
                    ?ERROR_LOG([feedback_add_failed, Uid, Reason]),
                    % 失败必须向上传递：此前吞错无条件返回 ok，handler 无法
                    % 感知插入失败 → 客户端假成功「你的反馈问题我们已经收到了」，
                    % 数据实际从未入库（CHECK 约束/DB 错误被静默）。
                    {error, Reason}
            end
    end.

-spec remove(integer(), integer()) -> ok.
remove(Uid, FeedbackId) ->
    % 状态: -1 删除  0 禁用  1 启用 (待回复）  2 已回复  3 已完结（不允许回复了）
    % 使用安全的参数化查询，避免SQL注入
    Where = <<"user_id = $1 AND id = $2">>,
    case
        elib_pg:update(
            feedback_repo:tablename(),
            #{
                <<"status">> => -1,
                <<"updated_at">> => elib_dt:now()
            },
            Where,
            [Uid, FeedbackId]
        )
    of
        {ok, _} -> ok;
        {error, Reason} -> ?ERROR_LOG([feedback_status_update_failed, Uid, FeedbackId, Reason])
    end,
    % feedback_repo:delete(Uid, FeedbackId),
    % Key = {user_device_name, Uid, FeedbackId},
    % imboy_cache:flush(Key),
    ok.

% feedback_ds:add_reply(#{feedback_id => 1, feedback_reply_pid => 0, replier_user_id => 1, replier_name => <<"sss">>,
% body => "", created_at => elib_dt:now()})
-spec add_reply(map()) -> ok.
add_reply(Data0) ->
    FeedbackId = maps:get(<<"feedback_id">>, Data0),
    % feedback_reply.id 无库级默认值，必须显式生成 TSID
    Data = Data0#{
        <<"id">> => elib_tsid:generate(feedback_reply),
        <<"status">> => 1
    },
    Tb = feedback_reply_repo:tablename(),
    {Sql, Params} = elib_pg_sql:insert(Tb, Data, <<"">>),
    case elib_pg:execute(Sql, Params) of
        {ok, _} -> ok;
        {error, Reason1} -> ?ERROR_LOG([feedback_reply_add_failed, FeedbackId, Reason1])
    end,
    % 使用安全的参数化查询，避免SQL注入
    case
        elib_pg:update(
            feedback_repo:tablename(),
            #{
                <<"status">> => 2,
                <<"reply_count">> => {raw, <<"reply_count + 1">>},
                <<"updated_at">> => elib_dt:now()
            },
            <<"id = $1">>,
            [FeedbackId]
        )
    of
        {ok, _} -> ok;
        {error, Reason2} -> ?ERROR_LOG([feedback_status_update_failed, FeedbackId, Reason2])
    end,
    ok.

%% @doc 分页查询反馈列表
%% @param Column 查询列
%% @param Where 过滤条件
%% @param Order 排序
%% @param Page 页码
%% @param Size 每页大小
%% @return {ok, map()} | {error, term()}
-spec page(binary(), map(), binary(), pos_integer(), pos_integer()) ->
    {ok, map()} | {error, term()}.
page(Column, Where, Order, Page, Size) ->
    Tb = feedback_repo:tablename(),
    elib_pg:page_with_total(Tb, Column, Where, Order, Page, Size).

%% @doc 分页查询反馈回复列表
%% @param Column 查询列
%% @param Where 过滤条件
%% @param Order 排序
%% @param Page 页码
%% @param Size 每页大小
%% @return {ok, map()} | {error, term()}
-spec page_reply(binary(), map(), binary(), pos_integer(), pos_integer()) ->
    {ok, map()} | {error, term()}.
page_reply(Column, Where, Order, Page, Size) ->
    Tb = feedback_reply_repo:tablename(),
    elib_pg:page_with_total(Tb, Column, Where, Order, Page, Size).

%% @doc 查询反馈提交者，供上层做归属校验
-spec find_owner(integer()) -> {ok, integer()} | {error, not_found}.
find_owner(FeedbackId) ->
    feedback_repo:find_owner(FeedbackId).

%% ===================================================================
%% Internal Function Definitions
%% ===================================================================-

%

%% ===================================================================
%% EUnit tests.
%% ===================================================================

write(change, Uid, Id, Body) ->
    feedback_repo:change(Uid, Id, Body);
write(reply, Uid, Id, Body) ->
    feedback_repo:reply(Uid, Id, Body, elib_tsid:generate(feedback_reply)).
