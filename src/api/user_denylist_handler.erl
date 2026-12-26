-module(user_denylist_handler).

-moduledoc "user_denylist 控制器 / controller。".
%%%
% user_denylist 控制器模块
% user_denylist controller module
%%%
-behaviour(cowboy_rest).

-export([init/2]).

-include_lib("eunit/include/eunit.hrl").

-include_lib("kernel/include/logger.hrl").

-include("common.hrl").
-include("error_code.hrl").

%% ===================================================================
%% API
%% ===================================================================

-spec init(cowboy_req:req(), map()) -> {ok, cowboy_req:req(), map()}.
init(Req0, State0) ->
    % ?DEBUG_LOG(State),
    Action = maps:get(action, State0),
    State = maps:remove(action, State0),
    Req1 =
        case Action of
            add ->
                add(Req0, State);
            remove ->
                remove(Req0, State);
            page ->
                page(Req0, State);
            false ->
                Req0
        end,
    {ok, Req1, State}.

%% ===================================================================
%% Internal Function Definitions
%% ===================================================================

%% @doc 黑名单分页列表
%% 获取用户的黑名单列表（分页）
%%
%% @param Req0 Cowboy请求对象，包含分页参数
%% @param State 状态映射，包含 current_uid
%% @return 返回包含黑名单列表的响应
%% @end
-spec page(cowboy_req:req(), map()) -> cowboy_req:req().
page(Req0, State) ->
    CurrentUid = auth_ds:current_uid(State),
    {Page, Size} = elib_param:page(Req0),
    Payload = user_denylist_logic:page(CurrentUid, Page, Size),
    elib_response:success(Req0, Payload).

%% @doc 添加黑名单
%% 将用户添加到黑名单
%%
%% @param Req0 Cowboy请求对象，包含目标用户ID
%% @param State 状态映射，包含 current_uid
%% @return 返回包含黑名单信息的响应
%% @end
-spec add(cowboy_req:req(), map()) -> cowboy_req:req().
add(Req0, State) ->
    CurrentUid = auth_ds:current_uid(State),

    PostVals = elib_param:post(Req0),
    DeniedUserId = maps:get(<<"denied_user_id">>, PostVals, ""),

    DeniedUserId2 = elib_cnv:safe_to_integer(DeniedUserId),
    case DeniedUserId2 > 0 of
        false ->
            elib_response:error(Req0, <<"目标用户ID不合法"/utf8>>);
        true ->
            %% BUG-008（API 验收 2026-12-19）：logic 层 DS 失败改为错误元组返回
            %% （不再崩请求进程），此处落服务器错误信封。
            case user_denylist_logic:add(CurrentUid, DeniedUserId2) of
                {ok, CreatedAt} ->
                    elib_response:success(
                        Req0,
                        #{
                            <<"user_id">> => CurrentUid,
                            <<"denied_user_id">> => DeniedUserId2,
                            <<"created_at">> => CreatedAt
                        }
                    );
                {error, Reason} ->
                    ?LOG_ERROR([denylist_add_failed, CurrentUid, DeniedUserId2, Reason]),
                    elib_response:error(
                        Req0,
                        <<"黑名单操作失败，请稍后重试"/utf8>>,
                        ?ERR_SERVER_ERROR
                    )
            end
    end.

%% @doc 移除黑名单
%% 将用户从黑名单中移除
%%
%% @param Req0 Cowboy请求对象，包含目标用户ID
%% @param State 状态映射，包含 current_uid
%% @return 返回成功响应
%% @end
-spec remove(cowboy_req:req(), map()) -> cowboy_req:req().
remove(Req0, State) ->
    CurrentUid = auth_ds:current_uid(State),

    PostVals = elib_param:post(Req0),
    DeniedUserId = maps:get(<<"denied_user_id">>, PostVals, ""),
    DeniedUserId2 = elib_cnv:safe_to_integer(DeniedUserId),

    case DeniedUserId2 > 0 of
        false ->
            elib_response:error(Req0, <<"目标用户ID不合法"/utf8>>);
        true ->
            %% BUG-008（API 验收 2026-12-19）：remove 失败同 add 落错误信封
            case user_denylist_logic:remove(CurrentUid, DeniedUserId2) of
                ok ->
                    elib_response:success(Req0);
                {error, Reason} ->
                    ?LOG_ERROR([denylist_remove_failed, CurrentUid, DeniedUserId2, Reason]),
                    elib_response:error(
                        Req0,
                        <<"黑名单操作失败，请稍后重试"/utf8>>,
                        ?ERR_SERVER_ERROR
                    )
            end
    end.

%% ===================================================================
%% EUnit tests.
%% ===================================================================
