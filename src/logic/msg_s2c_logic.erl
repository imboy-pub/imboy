-module(msg_s2c_logic).

%%%
%  msg_c2c 业务逻辑模块
%%%

-export([s2c/4]).
-export([s2c_client_ack/3]).

-include("chat.hrl").
-include("log.hrl").

%% ===================================================================
%% API
%% ===================================================================

%% 系统消息
-spec s2c(binary(), binary(), integer() | binary(), map()) -> ok | {reply, map()}.
s2c(Action, MsgId, CurrentUid, Data) when
    Action =:= <<"C2C_DEL_EVERYONE">>; Action =:= <<"C2G_DEL_EVERYONE">>;
    Action =:= <<"C2G_DEL_FOR_ME">>
->
    msg_journal_s2c_delete:route(Action, MsgId, CurrentUid, Data);
%% ===================================================================
%% E2EE 密钥变更确认
%% ===================================================================

%% @doc E2EE 密钥变更确认
%% 好友确认已收到并更新密钥
s2c(<<"e2ee_key_changed_ack">>, MsgId, CurrentUid, Data) ->
    Payload = maps:get(<<"payload">>, Data),
    FromUid = ec_cnv:to_integer(maps:get(<<"uid">>, Payload, <<"0">>)),
    KeyId = maps:get(<<"key_id">>, Payload, <<>>),

    % 记录确认日志
    ok = ?INFO_LOG([
        e2ee_key_changed_ack,
        #{
            from_uid => FromUid,
            acknowledged_by => CurrentUid,
            key_id => KeyId
        }
    ]),

    % 返回确认（套用统一消息信封：id/type/action/payload/server_ts 必需顶层字段）
    {reply, #{
        <<"id">> => MsgId,
        <<"type">> => <<"S2C">>,
        <<"action">> => <<"e2ee_key_changed_ack">>,
        <<"payload">> => #{
            <<"status">> => <<"acknowledged">>,
            <<"uid">> => FromUid
        },
        <<"server_ts">> => elib_dt:millisecond()
    }};
%% 兜底：未注册的 S2C action 返回 unknown_action（与 message_router_logic
%% 的 route_action 兜底语义对齐），避免 function_clause 被外层 catch
%% 误报为 invalid_json、把客户端排障引向完全错误的方向
s2c(Action, MsgId, _CurrentUid, _Data) ->
    _ = ?WARN_LOG({unknown_s2c_action, Action, MsgId}),
    {reply, message_ds:assemble_s2c(MsgId, <<"unknown_action">>, <<>>)}.

%% 客户端确认S2C投递消息
-spec s2c_client_ack(binary(), integer(), binary()) -> ok | {error, binary()}.
s2c_client_ack(MsgId, CurrentUid, DID) ->
    msg_ack_logic:client_ack(<<"s2c">>, MsgId, CurrentUid, DID).

%% ===================================================================
%% Internal Function Definitions
%% ===================================================================
