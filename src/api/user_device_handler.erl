-module(user_device_handler).
-dialyzer({nowarn_function, [format_error/1]}).

%%%
% user_device 控制器模块
% user_device controller module
%
% 提供以下 API：
% - GET  /v1/user_device/page - 获取设备档案列表（数据库）
% - POST /v1/user_device/change_name - 修改设备名称
% - POST /v1/user_device/delete - 删除设备
% - GET  /v1/user_device/sessions - 获取活跃会话列表（内存）
% - POST /v1/user_device/check_login - 检查登录冲突
% - POST /v1/user_device/kick - 踢出指定设备
% - POST /v1/user_device/kick-others - 踢出所有其他设备
%%%
-behaviour(cowboy_handler).

-export([init/2]).
-export([handle_action/3]).

-ifdef(TEST).
-export([delete_dispatch/2]).
-endif.

% 导入错误消息函数
-import(imboy_error, [error_msg/1]).

-include_lib("eunit/include/eunit.hrl").

-include("log.hrl").
-include("common.hrl").
-include("error_code.hrl").

%% ===================================================================
%% API
%% ===================================================================

-spec init(cowboy_req:req(), map()) -> {ok, cowboy_req:req(), map()}.
init(Req0, State0) ->
    Action = maps:get(action, State0),
    State = maps:remove(action, State0),
    Req1 = handle_action(Action, Req0, State),
    {ok, Req1, State}.

%% @doc Action 分发处理
-spec handle_action(atom() | false, cowboy_req:req(), map()) -> cowboy_req:req().
handle_action(page, Req, State) -> page(Req, State);
handle_action(change_name, Req, State) -> change_name(Req, State);
handle_action(delete, Req, State) -> delete(Req, State);
handle_action(sessions, Req, State) -> sessions(Req, State);
handle_action(check_login, Req, State) -> check_login(Req, State);
handle_action(kick, Req, State) -> kick(Req, State);
handle_action(kick_others, Req, State) -> kick_others(Req, State);
handle_action(push_register, Req, State) -> push_register(Req, State);
handle_action(push_unregister, Req, State) -> push_unregister(Req, State);
handle_action(false, Req, _State) -> Req.

%% ===================================================================
%% Internal Function Definitions
%% ===================================================================

%% @doc 设备分页列表
%% 获取用户的设备列表（分页）
%%
%% @param Req0 Cowboy请求对象，包含分页参数
%% @param State 状态映射，包含 current_uid
%% @return 返回包含设备列表的响应
%% @end
-spec page(cowboy_req:req(), map()) -> cowboy_req:req().
page(Req0, State) ->
    CurrentUid = auth_ds:current_uid(State),
    {Page, Size} = elib_param:page(Req0),
    Payload = user_device_logic:page(CurrentUid, Page, Size),
    elib_response:success(Req0, Payload).

%% @doc 修改设备名称
%% 修改设备的显示名称
%%
%% @param Req0 Cowboy请求对象，包含设备ID和新名称
%% @param State 状态映射，包含 current_uid
%% @return 返回成功响应
%% @end
-spec change_name(cowboy_req:req(), map()) -> cowboy_req:req().
change_name(Req0, State) ->
    CurrentUid = auth_ds:current_uid(State),
    PostVals = elib_param:post(Req0),
    % ?DEBUG_LOG(PostVals),
    DID = maps:get(<<"did">>, PostVals, <<"">>),
    Name = maps:get(<<"name">>, PostVals, <<"">>),
    user_device_logic:change_name(CurrentUid, DID, Name),
    elib_response:success(Req0).

%% @doc 删除设备
%% 删除指定的设备
%%
%% @param Req0 Cowboy请求对象，包含设备ID
%% @param State 状态映射，包含 current_uid
%% @return 返回成功响应
%% @end
-spec delete(cowboy_req:req(), map()) -> cowboy_req:req().
delete(Req0, State) ->
    CurrentUid = auth_ds:current_uid(State),
    PostVals = elib_param:post(Req0),
    % ?DEBUG_LOG(PostVals),
    DID = maps:get(<<"did">>, PostVals, <<"">>),
    Allowed =
        case maps:get(surface, State, undefined) of
            web_human ->
                is_binary(DID) andalso DID =/= <<>> andalso
                    maps:get(current_did, State, undefined) =:= DID;
            _ ->
                true
        end,
    case delete_dispatch(Allowed, PostVals) of
        legacy_delete ->
            user_device_logic:delete(CurrentUid, DID),
            elib_response:success(Req0);
        stale_target ->
            elib_response:error_with_status(
                Req0,
                409,
                <<"设备状态无法确认，请刷新设备列表"/utf8>>,
                #{<<"reason">> => <<"device_revocation_target_stale">>},
                ?ERR_CONFLICT
            );
        invalid_web_device ->
            elib_response:error(Req0, <<"Invalid Web device">>, ?ERR_BAD_REQUEST)
    end.

%% The old DID-only path has no generation comparison. A request carrying
%% the new field expresses an exact selection, even if its value is empty or
%% malformed. Refuse it until the managed handler can honor that selection.
%% No durable attempt has been made, so this must not report pending.
-spec delete_dispatch(boolean(), map()) -> invalid_web_device | stale_target | legacy_delete.
delete_dispatch(false, _PostVals) ->
    invalid_web_device;
delete_dispatch(true, #{<<"revocation_target">> := _}) ->
    stale_target;
delete_dispatch(true, _PostVals) ->
    legacy_delete.

%% ===================================================================
%% Device Session Actions
%% ===================================================================

%% @doc 获取活跃会话列表
%% GET /v1/user_device/sessions
-spec sessions(cowboy_req:req(), map()) -> cowboy_req:req().
sessions(Req0, State) ->
    Uid = auth_ds:current_uid(State),
    case user_device_logic:get_active_devices(Uid) of
        {ok, Devices} ->
            elib_response:success(Req0, #{
                <<"devices">> => Devices,
                <<"count">> => length(Devices)
            });
        {error, Reason} ->
            elib_response:error(Req0, format_error(Reason), ?ERR_INTERNAL_SERVER_ERROR)
    end.

%% @doc 检查登录冲突
%% POST /v1/user_device/check_login
%% Body: {"device_type": "ios"}
%% 请求体经 elib_param:post 解析（1MiB 上限 + 坏 JSON/非对象 JSON 兜底 #{}），
%% 与同文件其余 action 同一 seam；坏输入由 validate_device_type 判 false → 400，
%% 不再裸 jsone:decode crash 500（G-01）。
-spec check_login(cowboy_req:req(), map()) -> cowboy_req:req().
check_login(Req0, State) ->
    Uid = auth_ds:current_uid(State),
    Data = elib_param:post(Req0),
    DType = maps:get(<<"device_type">>, Data, <<>>),

    case user_device_logic:validate_device_type(DType) of
        false ->
            elib_response:error(Req0, error_msg(?ERR_BAD_REQUEST), ?ERR_BAD_REQUEST);
        true ->
            case user_device_logic:check_login_conflict(Uid, DType) of
                {ok, no_conflict} ->
                    elib_response:success(Req0, #{
                        <<"conflict">> => false,
                        <<"message">> => <<"没有冲突，可以登录"/utf8>>
                    });
                {ok, conflict, ConflictInfo} ->
                    elib_response:success(Req0, #{
                        <<"conflict">> => true,
                        <<"conflict_device">> => ConflictInfo,
                        <<"message">> => error_msg(?ERR_DEVICE_TYPE_CONFLICT)
                    });
                {error, Reason} ->
                    elib_response:error(Req0, format_error(Reason), ?ERR_INTERNAL_SERVER_ERROR)
            end
    end.

%% @doc 踢出指定设备
%% POST /v1/user_device/kick
%% Body: {"device_type": "ios", "device_id": "device-123"}
-spec kick(cowboy_req:req(), map()) -> cowboy_req:req().
kick(Req0, State) ->
    Uid = auth_ds:current_uid(State),
    Data = elib_param:post(Req0),
    DType = maps:get(<<"device_type">>, Data, <<>>),
    DID = maps:get(<<"device_id">>, Data, <<>>),

    case {user_device_logic:validate_device_type(DType), byte_size(DID) > 0} of
        {false, _} ->
            elib_response:error(Req0, error_msg(?ERR_BAD_REQUEST), ?ERR_BAD_REQUEST);
        {_, false} ->
            elib_response:error(Req0, error_msg(?ERR_BAD_REQUEST), ?ERR_BAD_REQUEST);
        {true, true} ->
            case user_device_logic:kick_device(Uid, DType, DID) of
                ok ->
                    elib_response:success(Req0, #{<<"message">> => <<"设备已踢出"/utf8>>});
                {error, Reason} ->
                    elib_response:error(Req0, format_error(Reason), ?ERR_DEVICE_NOT_FOUND)
            end
    end.

%% @doc 踢出所有其他设备
%% POST /v1/user_device/kick-others
%% Body: {"device_type": "ios", "device_id": "current-device"}
-spec kick_others(cowboy_req:req(), map()) -> cowboy_req:req().
kick_others(Req0, State) ->
    Uid = auth_ds:current_uid(State),
    Data = elib_param:post(Req0),
    DType = maps:get(<<"device_type">>, Data, <<>>),
    DID = maps:get(<<"device_id">>, Data, <<>>),

    case {user_device_logic:validate_device_type(DType), byte_size(DID) > 0} of
        {false, _} ->
            elib_response:error(Req0, error_msg(?ERR_BAD_REQUEST), ?ERR_BAD_REQUEST);
        {_, false} ->
            elib_response:error(Req0, error_msg(?ERR_BAD_REQUEST), ?ERR_BAD_REQUEST);
        {true, true} ->
            case user_device_logic:kick_all_other_devices(Uid, {DType, DID}) of
                ok ->
                    elib_response:success(Req0, #{<<"message">> => <<"其他设备已踢出"/utf8>>});
                {error, Reason} ->
                    elib_response:error(Req0, format_error(Reason), ?ERR_INTERNAL_SERVER_ERROR)
            end
    end.

%% ===================================================================
%% Push Token Actions
%% ===================================================================

%% @doc 注册推送 Token
%% POST /v1/push/register
%% Body: {"device_id": "...", "device_type": "android|ios|web",
%%         "platform": "fcm|apns|web_push|jpush", "token": "..."}
%%
%% EPGZ-07 F3：device_type 非空 + 双字段值域在 handler 层校验，
%% 非法值返回 400 而非穿透到 DB CHECK 炸 500。值域与
%% push_token 表 chk_push_token_device_type / chk_push_token_platform
%%（含本期扩展的 'jpush'）保持一致。
-spec push_register(cowboy_req:req(), map()) -> cowboy_req:req().
push_register(Req0, State) ->
    Uid = auth_ds:current_uid(State),
    PostVals = elib_param:post(Req0),
    DeviceId = maps:get(<<"device_id">>, PostVals, <<>>),
    DeviceType = maps:get(<<"device_type">>, PostVals, <<>>),
    Platform = maps:get(<<"platform">>, PostVals, <<>>),
    Token = maps:get(<<"token">>, PostVals, <<>>),
    case valid_push_register_params(DeviceId, DeviceType, Platform, Token) of
        false ->
            elib_response:error(Req0, error_msg(?ERR_BAD_REQUEST), ?ERR_BAD_REQUEST);
        true ->
            case
                push_notification_logic:register_token(Uid, DeviceId, DeviceType, Platform, Token)
            of
                ok ->
                    elib_response:success(Req0);
                {error, _Reason} ->
                    elib_response:error(
                        Req0, error_msg(?ERR_INTERNAL_SERVER_ERROR), ?ERR_INTERNAL_SERVER_ERROR
                    )
            end
    end.

%% @doc push_register 参数校验：四字段非空 + device_type/platform 值域
%% 值域对齐 push_token 表 CHECK 约束（platform 含 EPGZ-07 扩展的 jpush）
valid_push_register_params(DeviceId, DeviceType, Platform, Token) ->
    non_empty(DeviceId) andalso non_empty(Token) andalso
        lists:member(DeviceType, [<<"android">>, <<"ios">>, <<"web">>]) andalso
        lists:member(Platform, [<<"fcm">>, <<"apns">>, <<"web_push">>, <<"jpush">>]).

non_empty(Bin) when is_binary(Bin) ->
    byte_size(Bin) > 0;
non_empty(_) ->
    false.

%% @doc 注销推送 Token
%% POST /v1/push/unregister
%% Body: {"device_id": "..."}
-spec push_unregister(cowboy_req:req(), map()) -> cowboy_req:req().
push_unregister(Req0, State) ->
    Uid = auth_ds:current_uid(State),
    PostVals = elib_param:post(Req0),
    DeviceId = maps:get(<<"device_id">>, PostVals, <<>>),
    case byte_size(DeviceId) > 0 of
        false ->
            elib_response:error(Req0, error_msg(?ERR_BAD_REQUEST), ?ERR_BAD_REQUEST);
        true ->
            push_notification_logic:unregister_token(Uid, DeviceId),
            elib_response:success(Req0)
    end.

%% @doc 格式化错误消息
-spec format_error(term()) -> binary().
format_error(Reason) when is_binary(Reason) ->
    Reason;
format_error(Reason) when is_list(Reason) ->
    iolist_to_binary(Reason);
format_error(Reason) ->
    iolist_to_binary(io_lib:format("~p", [Reason])).

%% ===================================================================
%% EUnit tests.
%% ===================================================================
