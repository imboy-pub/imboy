-module(message_router_logic).

-moduledoc "消息路由模块 —— 消息分发编排。".
%%%
% 消息路由模块
% 负责将 WebSocket 消息路由到对应的业务逻辑模块
% 当前作为 messaging_logic 的内部 WebSocket 路由器
%%%

-include("log.hrl").
-include("chat.hrl").

%% ===================================================================
%% API 导出
%% ===================================================================
-export([route/5]).
-export([journal_allowed_action/2]).

%% ===================================================================
%% API 函数
%% ===================================================================

%% @doc 统一消息路由入口
%%
%% 将 WebSocket 接收到的消息路由到对应的业务逻辑模块。
%% 根据 Action 字段决定是路由 action 消息还是普通消息。
%%
%% @param MsgId 消息ID
%% @param CurrentUid 当前用户ID
%% @param Data 解码后的消息数据（已包含 sender_did/sender_dtype）
%% @param Type 消息流向类型 (C2C/C2G/C2S/S2C/webrtc_*)
%% @param OriginalMsg 原始消息 JSON（用于 WebRTC 等特殊处理）
%% @return ok | {reply, map()}
%% @end
-spec route(binary(), integer(), map(), binary(), binary()) ->
    ok | {reply, map()} | {close, 1012, binary()}.
route(MsgId, CurrentUid, Data, Type, OriginalMsg) ->
    Action = maps:get(<<"action">>, Data, <<>>),
    Ack =
        lists:member(cowboy_bstr:to_lower(Type), [<<"c2c">>, <<"c2g">>]) andalso
            lists:member(Action, [
                <<"message_revoke_ack">>, <<"message_edit_ack">>, <<"message_read_ack">>
            ]),
    case imboy_app:accepting_requests() orelse Ack of
        true -> route_accepted(MsgId, CurrentUid, Data, Type, OriginalMsg);
        false -> {close, 1012, <<"service_restart">>}
    end.

%% Only actions with a PG-independent handler may enter through a
%% journal-restricted connection. The WebSocket verifies its live lease first.
-spec journal_allowed_action(binary(), binary()) -> boolean().
journal_allowed_action(<<"c2c">>, <<"message_input">>) -> true;
journal_allowed_action(<<"c2c">>, <<"device_ack">>) -> true;
journal_allowed_action(<<"c2c">>, <<"message_revoke">>) -> true;
journal_allowed_action(<<"c2c">>, <<"message_read">>) -> true;
journal_allowed_action(<<"c2c">>, <<"message_edit">>) -> true;
journal_allowed_action(<<"c2c">>, <<"journal_message_revoke">>) -> true;
journal_allowed_action(<<"c2c">>, <<"journal_message_edit">>) -> true;
journal_allowed_action(<<"c2g">>, <<"device_ack">>) -> true;
%% The C2G read/revoke/edit actions are admitted through the ordered WAL
%% (msg_journal_c2g_action: Ra-only admission, fail-closed on Ra
%% unavailability), so a journal-restricted socket may issue them while
%% PostgreSQL is stopped — that is the entire point of the lane.
journal_allowed_action(<<"c2g">>, <<"message_read">>) -> true;
journal_allowed_action(<<"c2g">>, <<"message_revoke">>) -> true;
journal_allowed_action(<<"c2g">>, <<"message_edit">>) -> true;
journal_allowed_action(<<"c2g">>, <<"journal_message_read">>) -> true;
journal_allowed_action(<<"c2g">>, <<"journal_message_revoke">>) -> true;
journal_allowed_action(<<"c2g">>, <<"journal_message_edit">>) -> true;
%% Terminal deletes are ordered by the Journal, so a journal-restricted socket
%% may issue them while PostgreSQL is stopped.
journal_allowed_action(<<"s2c">>, <<"C2C_DEL_EVERYONE">>) -> true;
journal_allowed_action(<<"s2c">>, <<"C2G_DEL_FOR_ME">>) -> true;
journal_allowed_action(<<"s2c">>, <<"C2G_DEL_EVERYONE">>) -> true;
journal_allowed_action(_, _) -> false.

%% Which S2C actions have a Journal entry. The rest keep their existing handler.
journal_s2c_delete(<<"C2C_DEL_EVERYONE">>) -> true;
journal_s2c_delete(<<"C2G_DEL_FOR_ME">>) -> true;
journal_s2c_delete(<<"C2G_DEL_EVERYONE">>) -> true;
journal_s2c_delete(_) -> false.

route_accepted(MsgId, CurrentUid, Data, Type, OriginalMsg) ->
    %% v2.0: action 在顶层
    Action = maps:get(<<"action">>, Data, <<>>),
    TypeLower = cowboy_bstr:to_lower(Type),

    case {TypeLower, Action} of
        {<<"s2c">>, _} ->
            %% S2C 由 msg_s2c_logic 基于 action 自己分发
            route_normal_message(MsgId, CurrentUid, Data, Type, OriginalMsg);
        {_, ActionBin} when is_binary(ActionBin), ActionBin =/= <<>> ->
            %% action 消息（撤销、编辑等）
            ActionLower = cowboy_bstr:to_lower(ActionBin),
            route_action_message(ActionLower, MsgId, CurrentUid, Data, Type);
        _ ->
            %% 普通消息（无 action）
            route_normal_message(MsgId, CurrentUid, Data, Type, OriginalMsg)
    end.

%% ===================================================================
%% 内部函数
%% ===================================================================

%% @doc 路由普通消息（无 action）
%%
%% 根据 Type 字段分发到对应的 logic 模块。
%%
%% @private
-spec route_normal_message(binary(), integer(), map(), binary(), binary()) -> ok | {reply, map()}.
route_normal_message(MsgId, CurrentUid, Data, Type, _OriginalMsg) ->
    case cowboy_bstr:to_lower(Type) of
        <<"c2c">> ->
            %% 单聊消息
            msg_c2c_logic:c2c(MsgId, CurrentUid, Data);
        <<"c2g">> ->
            %% 群聊消息
            msg_c2g_logic:c2g(MsgId, CurrentUid, Data);
        <<"c2s">> ->
            %% 客户端到服务端消息（请求、查询等）
            msg_c2s_logic:c2s(MsgId, CurrentUid, Data);
        <<"s2c">> ->
            %% 服务端到客户端消息（通常客户端不应主动发送）
            %% 但某些场景下客户端可能触发 S2C 操作（如删除消息）
            Action = maps:get(<<"action">>, Data, <<>>),
            case journal_s2c_delete(Action) of
                true ->
                    %% 删除意图在 Journal 落定，PostgreSQL 只负责随后投影；
                    %% 停机期间入口、投递与拒绝判定都不依赖数据库。
                    msg_journal_s2c_delete:handle(Action, MsgId, CurrentUid, Data);
                false ->
                    msg_s2c_logic:s2c(Action, MsgId, CurrentUid, Data)
            end;
        <<"webrtc_", _Event/binary>> ->
            %% Only the session-bound WebSocket handler can authorize RTC.
            {reply, message_ds:assemble_s2c(MsgId, <<"service_unavailable">>, <<>>)};
        _ ->
            %% 未知消息类型
            _ = ?WARN_LOG({unknown_message_type, Type, MsgId, CurrentUid}),
            ok
    end.

%% @doc 路由 action 消息
%%
%% 根据 Type 和 Action 分发到对应的处理函数。
%%
%% 支持的 action：
%% - message_revoke: 消息撤销
%% - message_revoke_ack: 撤销确认
%% - message_edit: 消息编辑
%% - message_edit_ack: 编辑确认
%%
%% @private
-spec route_action_message(binary(), binary(), integer(), map(), binary()) -> ok | {reply, map()}.
route_action_message(Action, MsgId, CurrentUid, Data, Type) ->
    TypeLower = cowboy_bstr:to_lower(Type),

    case TypeLower of
        <<"c2c">> ->
            route_c2c_action(Action, MsgId, CurrentUid, Data);
        <<"c2g">> ->
            route_c2g_action(Action, MsgId, CurrentUid, Data);
        _ ->
            %% 不支持的消息类型
            _ = ?WARN_LOG({unsupported_action_type, TypeLower, Action, MsgId}),
            {reply, message_ds:assemble_s2c(MsgId, <<"invalid_message_type">>, <<>>)}
    end.

%% @doc 路由 C2C action 消息（查表 dispatch，action 注册见 imboy_ws_action_registry）
%%
%% @private
-spec route_c2c_action(binary(), binary(), integer(), map()) -> ok | {reply, map()}.
route_c2c_action(Action, MsgId, CurrentUid, Data) ->
    route_action(<<"c2c">>, Action, MsgId, CurrentUid, Data).

%% @doc 路由 C2G action 消息（查表 dispatch，action 注册见 imboy_ws_action_registry）
%%
%% @private
-spec route_c2g_action(binary(), binary(), integer(), map()) -> ok | {reply, map()}.
route_c2g_action(Action, MsgId, CurrentUid, Data) ->
    route_action(<<"c2g">>, Action, MsgId, CurrentUid, Data).

%% @doc 按 {Type, Action} 查注册表分派到对应 {Module, Function}；
%% 未注册则回 unknown_action。内置 action 由 imboy_ws_action_registry 启动注册，
%% 插件可通过 imboy_ws_action_registry:register/3 扩展。
%%
%% @private
-spec route_action(binary(), binary(), binary(), integer(), map()) -> ok | {reply, map()}.
route_action(Type, Action, MsgId, CurrentUid, Data) ->
    case imboy_ws_action_registry:lookup(Type, Action) of
        {ok, {Module, Function}} ->
            Module:Function(MsgId, CurrentUid, Data);
        undefined ->
            %% 注册表未启动（单元测试）或 action 未注册——回退内置映射
            case imboy_ws_action_registry:builtin_lookup(Type, Action) of
                {ok, {Module, Function}} ->
                    Module:Function(MsgId, CurrentUid, Data);
                undefined ->
                    _ = ?WARN_LOG({unknown_action, Type, Action, MsgId}),
                    {reply, message_ds:assemble_s2c(MsgId, <<"unknown_action">>, <<>>)}
            end
    end.
