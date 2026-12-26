-module(msg_c2c_journal_payload).

%%%
% msg_c2c_journal_payload 是 C2C Journal 受理面（msg_c2c_logic:journal_text_context/4、
% journal_plain_text/3）判定客户端帧是否为可受理形态时用到的纯函数：
%
%   * journal_payload_text/1 —— 正文键三选一（text / content / quote_text 互斥）；
%   * conversation_context_keys/1 —— 组织直聊会话键（B 线 T22）：两键同在且合法
%     → 事件上下文键；两键都无 → #{}；其余组合 → error（调用方 fail-closed）；
%   * is_ok_reply_reference/1 —— 引用目标键形态（{ok, 非空 binary} 才算有效）。
%   * valid_talk_record_card/1 —— #325 面聊记录卡片（T17 分享卡）受理形态：
%     content/title 非空、record_id 非空十进制数字串（受理面与投递回放面
%     msg_journal_c2c_delivery 的 card_eligible 共用这一份契约）。
%
% 从 msg_c2c_logic 原样迁出（文件行数棘轮：既超限文件只许缩）；不触库、不读写 Journal。
%%%

-export([
    journal_payload_text/1,
    conversation_context_keys/1,
    is_ok_reply_reference/1,
    valid_talk_record_card/1
]).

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

%% #325 面聊记录卡片（T17 分享卡）的受理形态，与客户端
%% talk_record_card_sender.dart 逐键对齐：content/title 为非空二进制
%% （content 同时是 journal_payload_text 的正文键），record_id 为非空
%% 十进制数字串。接收端打开记录仍走受控路由的 ACL 复核，卡片定位
%% 数据本身不携带任何授权凭证。引用/焚毁元数据键的排除由调用方
%% （msg_c2c_logic:journal_text_context 的 CardAdmitted 门）裁定。
valid_talk_record_card(Payload) ->
    Title = maps:get(<<"title">>, Payload, <<>>),
    is_binary(Title) andalso byte_size(Title) > 0 andalso
        decimal_digits(maps:get(<<"record_id">>, Payload, <<>>)).

decimal_digits(B) when is_binary(B), byte_size(B) > 0 ->
    B =:= <<<<C>> || <<C>> <= B, C >= $0, C =< $9>>;
decimal_digits(_) ->
    false.
