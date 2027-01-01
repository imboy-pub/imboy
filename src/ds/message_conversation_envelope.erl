-module(message_conversation_envelope).

%%%
% message_conversation_envelope 是 message_ds 信封面上与「会话上下文键」相关的纯函数
% （B 线 T22：组织直聊的 conversation_kind / conversation_id 随消息走）：
%
%   * maybe_carry_conversation_keys/2 —— 客户端上行帧解码成 Data 时透传两个会话键；
%   * enrich/2 —— 离线信封在 encode_websocket_message/1 白名单之后补 sender_did
%     与会话上下文键（都是「没有就不补」）。
%
% 从 message_ds 原样迁出（文件行数棘轮：既超限文件只许缩）；不触库、不发消息。
%%%

-export([maybe_carry_conversation_keys/2, enrich/2, with_group_timeline/3]).

maybe_carry_conversation_keys(Msg, Decoded) ->
    Decoded1 =
        case maps:find(<<"conversation_kind">>, Msg) of
            {ok, Kind} -> Decoded#{<<"conversation_kind">> => Kind};
            error -> Decoded
        end,
    case maps:find(<<"conversation_id">>, Msg) of
        {ok, Id} -> Decoded1#{<<"conversation_id">> => Id};
        error -> Decoded1
    end.

%% @doc 离线信封在 encode_websocket_message/1 白名单之后的补键。
%% 与 with_sender_device/2 同一原则：**没有就不补**——补 <<>> 会让接收侧
%% 把「服务端没提供」误判成「设备 ID 是空串」，两者失败语义不同。
%% 旧行（迁移 48 之前落库）与非 C2C 类型的列值为 null，走不补分支。
-spec enrich(map(), map()) -> map().
enrich(Envelope, Row) ->
    WithSender =
        case maps:get(<<"sender_did">>, Row, null) of
            Did when is_binary(Did), Did =/= <<>> -> Envelope#{<<"sender_did">> => Did};
            _ -> Envelope
        end,
    maybe_conversation_envelope(WithSender, Row).

maybe_conversation_envelope(Envelope, Row) ->
    case
        {maps:get(<<"conversation_kind">>, Row, null), maps:get(<<"conversation_id">>, Row, null)}
    of
        {Kind, Id} when is_binary(Kind), Kind =/= <<>>, is_integer(Id), Id > 0 ->
            Envelope#{
                <<"conversation_kind">> => Kind,
                <<"conversation_id">> => integer_to_binary(Id)
            };
        _ ->
            Envelope
    end.


%% Reconnect push uses the recipient timeline's authoritative sequence, not
%% a value in the message payload. Preserve the same positive millisecond
%% creation fact as live WAL delivery; no fabricated timestamp on old rows.
-spec with_group_timeline(map(), pos_integer(), map()) -> map().
with_group_timeline(Msg, Seq, Row2) ->
    GroupMsg = Msg#{<<"conv_seq">> => Seq},
    case maps:get(<<"created_at">>, Row2, null) of
        Created when is_integer(Created), Created > 0 ->
            GroupMsg#{<<"created_at">> => Created};
        _ ->
            GroupMsg
    end.
