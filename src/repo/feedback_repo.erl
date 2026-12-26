-module(feedback_repo).
-moduledoc "feedback 存储库模块 / repository。".
%%%
% feedback 相关操作都放到该模块，存储库模块
% feedback related operations are put in this module, repository module
% 用户反馈数据仓库层，提供用户反馈信息的基础数据库操作
%%%

-export([change/3, reply/4]).
-export([tablename/0]).

-export([add/11]).
-export([delete/2]).
-export([find_owner/1]).

-include_lib("eunit/include/eunit.hrl").
-include("log.hrl").
-include_lib("kernel/include/logger.hrl").
-include("common.hrl").

%% ===================================================================
%% API functions
%% ===================================================================

%% @doc 获取用户反馈表的表名
%% @return 返回用户反馈表的完整表名
-spec tablename() -> binary().
tablename() ->
    elib_pg_sql:public_tablename(<<"feedback">>).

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
    binary(),
    binary()
) ->
    ok | {error, any()}.
% feedback_repo:add(Uid, Did, COS, COSV, AppVsn, ContactDetail, Body, Attach, FeedbackMd5)
add(Uid, Did, COS, COSV, AppVsn, Type, Rating, ContactDetail, Body, Attach, FeedbackMd5) ->
    Id = elib_tsid:generate(feedback),
    Data = #{
        <<"id">> => Id,
        % 用户ID (整型)
        <<"user_id">> => Uid,
        % 设备ID (字符串)
        <<"device_id">> => Did,
        % 客户端操作系统 (字符串)
        <<"client_operating_system">> => COS,
        % 系统版本 (字符串)
        <<"client_operating_system_vsn">> => COSV,
        % 应用版本 (字符串)
        <<"app_vsn">> => AppVsn,
        % 反馈类型 (字符串)
        <<"type">> => Type,
        % 评分 (原始数值，需保留类型)
        <<"rating">> => Rating,
        % 联系方式 (字符串)
        <<"contact_detail">> => ContactDetail,
        % 反馈内容 (字符串)
        <<"body">> => Body,
        % 附件信息 (JSON字符串)
        <<"attach">> => Attach,
        % MD5校验值 (字符串)
        <<"feedback_md5">> => FeedbackMd5,
        % 状态 (整型 1-有效)
        <<"status">> => 1,
        % 创建时间 (使用原生时间函数)
        <<"created_at">> => elib_dt:now()
    },
    {Sql, Params} = elib_pg_sql:insert(tablename(), Data),
    case elib_pg:query(Sql, Params) of
        {ok, _} ->
            ok;
        {error, Reason} ->
            ?ERROR_LOG({feedback_insert_failed, Uid, Reason}),
            {error, Reason}
    end.

-spec delete(integer(), binary()) -> ok | {error, any()}.
delete(Uid, FeedbackId) ->
    Tb = tablename(),
    % 状态: -1 删除  0 禁用  1 启用 (待回复）  2 已回复  3 已完结（不允许回复了）
    Sql = <<"DELETE FROM ", Tb/binary, " WHERE status = 1 AND user_id = $1 AND id = $2">>,
    case elib_pg:execute(Sql, [Uid, FeedbackId]) of
        {ok, _} -> ok;
        {error, Reason} -> {error, Reason}
    end.

%% @doc 查询反馈提交者，供上层做归属校验
%% @param FeedbackId 反馈ID
%% @return {ok, UserId} | {error, not_found}
-spec find_owner(integer()) -> {ok, integer()} | {error, not_found}.
find_owner(FeedbackId) ->
    Tb = tablename(),
    Sql = <<"SELECT user_id FROM ", Tb/binary, " WHERE id = $1">>,
    case elib_pg:one(Sql, [FeedbackId]) of
        {ok, #{<<"user_id">> := UserId}} -> {ok, UserId};
        _ -> {error, not_found}
    end.

%% ===================================================================
%% Internal Function Definitions
%% ===================================================================

%

%% ===================================================================
%% EUnit tests.
%% ===================================================================

%% Keep the duplicate key consistent with feedback_ds:add/10.
change(Uid, Id, Body) ->
    Sql = <<
        "UPDATE public.feedback SET body=$3,updated_at=clock_timestamp(),"
        " feedback_md5=md5(concat(user_id,device_id,app_vsn,type,$3::text))"
        " WHERE user_id=$1 AND id=$2 AND status=1"
    >>,
    write_result(elib_pg:execute(Sql, [Uid, Id, Body])).

%% Lock the owner row and append atomically. A failed insert rolls back the counter.
reply(Uid, Id, Body, ReplyId) ->
    Sql = <<
        "WITH target AS (UPDATE public.feedback SET reply_count=reply_count+1,"
        " updated_at=clock_timestamp() WHERE user_id=$1 AND id=$2 AND status IN (1,2)"
        " RETURNING id,user_id) INSERT INTO public.feedback_reply"
        " (id,feedback_id,replier_user_id,body) SELECT $3,id,user_id,$4 FROM target"
    >>,
    write_result(elib_pg:execute(Sql, [Uid, Id, ReplyId, Body])).

write_result({ok, 1}) -> ok;
write_result({ok, 0}) -> {error, forbidden};
write_result({error, {error, error, <<"23505">>, unique_violation, _, _}}) -> {error, duplicate};
write_result({error, Reason}) -> {error, Reason}.
