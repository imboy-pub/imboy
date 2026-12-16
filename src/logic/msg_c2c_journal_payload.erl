-module(msg_c2c_journal_payload).

%%%
% msg_c2c_journal_payload 是 C2C Journal 受理面（msg_c2c_logic:journal_text_context/4、
% journal_plain_text/3）判定客户端帧是否为可受理形态时用到的纯函数：
%
%   * journal_payload_text/1 —— 正文键三选一（text / content / quote_text 互斥）；
%   * conversation_context_keys/1 —— 组织直聊会话键（B 线 T22）：两键同在且合法
%     → 事件上下文键；两键都无 → #{}；其余组合 → error（调用方 fail-closed）；
%   * is_ok_reply_reference/1 —— 引用目标键形态（{ok, 非空 binary} 才算有效）。
%
% 从 msg_c2c_logic 原样迁出（文件行数棘轮：既超限文件只许缩）；不触库、不读写 Journal。
%%%

-export([journal_payload_text/1, conversation_context_keys/1, is_ok_reply_reference/1]).

%% 正文键：普通 text 消息为 text/content 二选一；quote 消息为 quote_text
%% （三键互斥，两键及以上并存视为不支持形态）。
journal_payload_text(Payload) ->
    case
        {
            maps:find(<<"text">>, Payload),
            maps:find(<<"content">>, Payload),
            maps:find(<<"quote_text">>, Payload)
        }
    of
        {{ok, Value}, error, error} -> Value;
        {error, {ok, Value}, error} -> Value;
        {error, error, {ok, Value}} -> Value;
        _ -> undefined
    end.

conversation_context_keys(Data) ->
    case
        {
            maps:find(<<"conversation_kind">>, Data),
            maps:find(<<"conversation_id">>, Data)
        }
    of
        {error, error} ->
            #{};
        {{ok, Kind}, {ok, Id}} when
            Kind =:= <<"organization_direct">>, is_integer(Id), Id > 0
        ->
            #{conversation_kind => Kind, conversation_id => Id};
        _ ->
            error
    end.

is_ok_reply_reference({ok, Id}) -> is_binary(Id) andalso byte_size(Id) > 0;
is_ok_reply_reference(_) -> false.
