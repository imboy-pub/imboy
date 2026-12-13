-module(bot_logic).

%%%
% bot_logic 是 Bot 业务逻辑模块
% 处理 Bot 注册、管理、搜索、消息发送等业务逻辑
%%%

-export([register/1]).
-export([get/1]).
-export([update/3]).
-export([set_status/3]).
-export([admin_set_status/2]).
-export([list_mine/2]).
-export([search/3]).
-export([send_direct/3]).
-export([send_group_message/3]).

-include("log.hrl").
-include("imboy_const.hrl").

%% ===================================================================
%% API
%% ===================================================================

%% @doc 注册 Bot
%% Data 键：name(必填), username(必填), owner_uid(必填), description, avatar,
%%          webhook_url, commands, permissions, events, is_public
%% 自动生成 api_token 和 verify_token
-spec register(map()) -> {ok, map()} | {error, binary()}.
register(#{name := _Name, username := _Username} = Data) ->
    %% BOT-01：events 白名单——未知事件类型拒绝注册（向前兼容靠白名单升版）
    case valid_events(maps:get(events, Data, <<"[]">>)) of
        false ->
            {error, <<"events contains unknown subscription type">>};
        true ->
            do_register(Data)
    end.

do_register(#{name := _Name, username := _Username, owner_uid := OwnerUid} = Data) ->
    %% 验证所有者用户存在
    case user_repo:find_by_id(OwnerUid, <<"id, status">>) of
        #{<<"id">> := _} when OwnerUid > 0 ->
            ApiToken = gen_token(),
            VerifyToken = gen_token(),
            FullData = Data#{api_token => ApiToken, verify_token => VerifyToken},
            case bot_ds:create(FullData) of
                {ok, #{<<"user_id">> := BotUid}} ->
                    {ok, #{
                        <<"user_id">> => BotUid,
                        <<"api_token">> => ApiToken,
                        <<"verify_token">> => VerifyToken
                    }};
                {error, _} = Err ->
                    Err
            end;
        _ ->
            {error, <<"用户不存在或已停用"/utf8>>}
    end.

%% @doc 获取 Bot 信息
-spec get(integer()) -> {ok, map()} | {error, binary()}.
get(BotId) ->
    case bot_repo:find(BotId) of
        {ok, Bot} ->
            %% 过滤敏感字段，不返回 api_token/verify_token
            Safe = maps:with(
                [
                    <<"user_id">>,
                    <<"name">>,
                    <<"username">>,
                    <<"description">>,
                    <<"avatar">>,
                    <<"owner_uid">>,
                    <<"webhook_url">>,
                    <<"commands">>,
                    <<"permissions">>,
                    <<"events">>,
                    <<"is_public">>,
                    <<"status">>,
                    <<"created_at">>,
                    <<"updated_at">>
                ],
                Bot
            ),
            {ok, Safe};
        {error, notfound} ->
            {error, <<"Bot 不存在"/utf8>>};
        {error, Reason} ->
            {error, elib_cnv:safe_to_binary(Reason)}
    end.

%% @doc 更新 Bot 信息（仅属主可操作）
-spec update(integer(), map(), integer()) -> {ok, map()} | {error, binary()}.
update(BotId, Data, ActorUid) when is_integer(BotId), is_map(Data), is_integer(ActorUid) ->
    case bot_repo:find(BotId) of
        {ok, Bot} ->
            case ensure_owner(Bot, ActorUid) of
                ok ->
                    case bot_repo:update(BotId, Data) of
                        {ok, _} -> {ok, #{<<"user_id">> => BotId}};
                        {error, Reason} -> {error, elib_cnv:safe_to_binary(Reason)}
                    end;
                {error, _} = Err ->
                    Err
            end;
        {error, notfound} ->
            {error, <<"Bot 不存在"/utf8>>};
        {error, Reason} ->
            {error, elib_cnv:safe_to_binary(Reason)}
    end.

%% @doc 启用/停用 Bot（仅属主可操作；status 1=active, 0=disabled, -1=deleted）
-spec set_status(integer(), -1 | 0 | 1, integer()) -> {ok, map()} | {error, binary()}.
set_status(BotId, Status, ActorUid) ->
    case bot_repo:find(BotId) of
        {ok, Bot} ->
            case ensure_owner(Bot, ActorUid) of
                ok ->
                    do_set_status(BotId, Status);
                {error, _} = Err ->
                    Err
            end;
        {error, notfound} ->
            {error, <<"Bot 不存在"/utf8>>};
        {error, Reason} ->
            {error, elib_cnv:safe_to_binary(Reason)}
    end.

%% @doc 管理端启停（平台处置权，无属主校验；供 adm_bot_handler）
-spec admin_set_status(integer(), -1 | 0 | 1) -> {ok, map()} | {error, binary()}.
admin_set_status(BotId, Status) ->
    case bot_repo:find(BotId) of
        {ok, _Bot} ->
            do_set_status(BotId, Status);
        {error, notfound} ->
            {error, <<"Bot 不存在"/utf8>>};
        {error, Reason} ->
            {error, elib_cnv:safe_to_binary(Reason)}
    end.

-spec do_set_status(integer(), -1 | 0 | 1) -> {ok, map()} | {error, binary()}.
do_set_status(BotId, Status) ->
    case bot_repo:set_status(BotId, Status) of
        {ok, _} ->
            {ok, #{<<"user_id">> => BotId, <<"status">> => Status}};
        {error, Reason} ->
            {error, elib_cnv:safe_to_binary(Reason)}
    end.

%% @doc 列出我的 Bot
-spec list_mine(integer(), integer()) -> {ok, map()} | {error, binary()}.
list_mine(OwnerUid, Page) ->
    Page1 = max(1, Page),
    case bot_repo:page_by_owner(Page1, 20, OwnerUid) of
        {ok, Result} -> {ok, Result};
        {error, Reason} -> {error, elib_cnv:safe_to_binary(Reason)}
    end.

%% @doc 搜索公开 Bot
-spec search(binary(), pos_integer(), pos_integer()) -> {ok, map()} | {error, binary()}.
search(Keyword, Page, Size) ->
    case bot_repo:search(Keyword, Page, Size) of
        {ok, Result} -> {ok, Result};
        {error, Reason} -> {error, elib_cnv:safe_to_binary(Reason)}
    end.

%% @doc Bot 单聊以 Ra 授权版本及提交回执作为受理依据。
-spec send_direct(binary(), pos_integer(), map()) ->
    {ok, map()}
    | {error,
        denied
        | unavailable
        | rate_limited
        | invalid_message_id
        | invalid_message_payload
        | idempotency_conflict}.
send_direct(Token, ToUid, Body) ->
    case maps:get(<<"payload">>, Body, #{}) of
        Payload when is_map(Payload); is_binary(Payload) -> send_direct_valid(Token, ToUid, Body);
        _ -> {error, invalid_message_payload}
    end.

send_direct_valid(Token, ToUid, Body) ->
    case direct_identity(Body) of
        {ok, MsgId, CreatedAt} ->
            case msg_journal_bot_lease:authorize(Token, ToUid, direct_timeout()) of
                {ok, BotId, Proof} ->
                    send_direct_authorized(MsgId, BotId, ToUid, Body, CreatedAt, Proof);
                {error, _} = Error ->
                    Error
            end;
        {error, _} = Error ->
            Error
    end.

direct_identity(Body) ->
    Id =
        case maps:find(<<"msg_id">>, Body) of
            error -> elib_uuid:gen_v7();
            {ok, Supplied} -> Supplied
        end,
    case Id of
        <<A:8/binary, "-", B:4/binary, "-", C:4/binary, "-", D:4/binary, "-", E:12/binary>> ->
            decode_direct_identity(<<A/binary, B/binary, C/binary, D/binary, E/binary>>);
        _ ->
            {error, invalid_message_id}
    end.

decode_direct_identity(Hex) ->
    Latest = erlang:system_time(millisecond) + 300000,
    try binary:decode_hex(Hex) of
        <<Millis:48, 7:4, _:12, 2:2, _:62>> = Uuid when
            Millis > 0, Millis =< Latest
        ->
            <<A:8/binary, B:4/binary, C:4/binary, D:4/binary, E:12/binary>> =
                binary:encode_hex(Uuid, lowercase),
            Id = <<A/binary, "-", B/binary, "-", C/binary, "-", D/binary, "-", E/binary>>,
            {ok, Id, elib_dt:to_rfc3339(Millis, millisecond, "Z")};
        _ ->
            {error, invalid_message_id}
    catch
        error:badarg -> {error, invalid_message_id}
    end.

send_direct_authorized(MsgId, BotId, ToUid, Body, CreatedAt, Proof) ->
    case agent_rate_limiter:allow(BotId, BotId) of
        allow ->
            Data = #{
                <<"payload">> => maps:get(<<"payload">>, Body, #{}),
                <<"created_at">> => CreatedAt,
                <<"msg_type">> => maps:get(<<"msg_type">>, Body, <<"text">>)
            },
            direct_commit_result(MsgId, msg_c2c_logic:send_bot(MsgId, BotId, ToUid, Data, Proof));
        {deny, _} ->
            {error, rate_limited}
    end.

direct_commit_result(MsgId, ok) ->
    receive
        {journal_commit_ack, #{<<"id">> := MsgId, <<"conv_seq">> := Seq}} when
            is_integer(Seq), Seq > 0
        ->
            {ok, #{<<"msg_id">> => MsgId, <<"conv_seq">> => Seq}}
    after 0 ->
        {error, unavailable}
    end;
direct_commit_result(_, {reply, #{<<"action">> := <<"rate_limited">>}}) ->
    {error, rate_limited};
direct_commit_result(_, {reply, #{<<"action">> := <<"idempotency_conflict">>}}) ->
    {error, idempotency_conflict};
direct_commit_result(_, {reply, _}) ->
    {error, unavailable}.

direct_timeout() ->
    case application:get_env(imboy_journal, default_timeout, 5000) of
        N when is_integer(N), N > 0 -> N;
        _ -> 5000
    end.

%% @doc Bot 以自身身份向 reply context 锁定的群发送纯文本消息。
-spec send_group_message(integer(), integer(), binary()) -> {ok, map()} | {error, binary()}.
send_group_message(BotId, GroupId, Text) when
    is_integer(BotId), is_integer(GroupId), is_binary(Text), Text =/= <<>>
->
    case bot_repo:find(BotId) of
        {ok, #{<<"status">> := 1}} ->
            MsgId = elib_uuid:gen_v7(),
            Content = elib_str:replace_single_quote(Text),
            Data = #{
                <<"to">> => integer_to_binary(GroupId),
                <<"msg_type">> => <<"text">>,
                <<"payload">> => #{<<"content">> => Content, <<"text">> => Content},
                <<"created_at">> => elib_dt:millisecond()
            },
            group_send_result(MsgId, msg_c2g_logic:c2g(MsgId, BotId, Data));
        {ok, _} ->
            {error, <<"Bot 已停用"/utf8>>};
        {error, notfound} ->
            {error, <<"Bot 不存在"/utf8>>};
        {error, Reason} ->
            {error, elib_cnv:safe_to_binary(Reason)}
    end;
send_group_message(_, _, _) ->
    {error, <<"消息内容不能为空"/utf8>>}.

group_send_result(MsgId, ok) ->
    receive
        {reply, #{<<"id">> := MsgId, <<"type">> := <<"C2G_SERVER_ACK">>}} ->
            {ok, #{<<"msg_id">> => MsgId}};
        {reply, #{<<"id">> := MsgId}} ->
            {error, <<"消息发送失败"/utf8>>}
    after 0 ->
        {error, <<"消息发送失败"/utf8>>}
    end;
group_send_result(_, _) ->
    {error, <<"消息发送失败"/utf8>>}.

%% ===================================================================
%% Internal
%% ===================================================================

%% @doc 校验操作者是 Bot 属主
-spec ensure_owner(map(), integer()) -> ok | {error, binary()}.
ensure_owner(#{<<"owner_uid">> := OwnerUid}, ActorUid) when ActorUid =:= OwnerUid ->
    ok;
ensure_owner(_, _) ->
    {error, <<"无权操作此 Bot"/utf8>>}.

%% @doc 生成随机 token（24 字节强随机 → 48 位小写 hex）
-spec gen_token() -> binary().
gen_token() ->
    string:lowercase(binary:encode_hex(crypto:strong_rand_bytes(24))).

%% ===================================================================
%% BOT-01：事件订阅白名单
%% ===================================================================

-define(ALLOWED_EVENTS, [<<"message.c2c">>, <<"message.c2g_mention">>]).

%% @doc events（JSON 数组文本）全量必须在白名单内；空数组合法。
-spec valid_events(binary()) -> boolean().
valid_events(EventsBin) when is_binary(EventsBin), EventsBin =/= <<>> ->
    try jsone:decode(EventsBin) of
        List when is_list(List) ->
            lists:all(fun(E) -> lists:member(E, ?ALLOWED_EVENTS) end, List);
        _ ->
            false
    catch
        _:_ -> false
    end;
valid_events(_) ->
    false.
