-module(channel_webhook_handler).
%%%
% 频道 incoming webhook 处理器 / Channel incoming webhook handler
%
% 管理端点（JWT 认证，State 携带 current_uid）：
%   POST /api/v1/channel/:channel_id/webhook/create
%   POST /api/v1/channel/:channel_id/webhook/:webhook_id/disable
%   GET  /api/v1/channel/:channel_id/webhook/list
%
% 入站端点（token 即凭证，无 JWT）：
%   POST /api/v1/webhook/channel/:token   body: {"text": "..."}（总量上限见 read_raw_body）
% 入站路由由 auth_middleware_api_v1 按 `/api/v1/webhook/channel/` 前缀放行，
% token 校验和限流在 channel_webhook_logic:incoming/3 完成。
%   应答：200 {"ok":true} | 400 | 404（无效/停用统一 404）| 429 限流
%%%

-behaviour(cowboy_handler).

-export([init/2]).

-ifdef(TEST).
-export([read_raw_body/2]).
-endif.

%% read_raw_body 总量上限：cowboy 的 length 是单次读取窗口非总量上限，
%% 递归累加须有总量守卫防匿名 OOM。8MB 远超合理 webhook 报文（text < 1MB）。
-define(MAX_RAW_BODY_BYTES, 8 * 1048576).

-spec init(cowboy_req:req(), map()) -> {ok, cowboy_req:req(), map()}.
init(Req0, State0) ->
    Action = maps:get(action, State0),
    State = maps:remove(action, State0),
    %% T5（双体验 v2.5.2）：JWT 管理端点（create/disable/list，:channel_id 路由）
    %% 前置 Workspace 边界——非工作区成员稳定 403；personal 频道零行为变化。
    %% incoming（token 免 JWT 机器入口）不在此守卫：无用户上下文，
    %% 归档/边界按 channel.scope 行级条件由 T7 统一实现（R3 #7 已记录）。
    Req1 =
        case Action of
            incoming ->
                incoming(Req0);
            _ ->
                case
                    workspace_resolver:guard_channel_binding(
                        Req0, maps:get(current_uid, State, 0)
                    )
                of
                    ok ->
                        case Action of
                            create -> create(Req0, State);
                            disable -> disable(Req0, State);
                            rotate -> rotate(Req0, State);
                            list -> list(Req0, State)
                        end;
                    {error, {403, Msg}} ->
                        elib_response:error(Req0, Msg, 403);
                    %% 边界守卫 DB 异常 fail-closed（503，不吞异常放行）
                    {error, {503, Msg}} ->
                        elib_response:error(Req0, Msg, 503)
                end
        end,
    {ok, Req1, State}.

%% ===================================================================
%% 管理端点
%% ===================================================================

-spec create(cowboy_req:req(), map()) -> cowboy_req:req().
create(Req0, State) ->
    Uid = maps:get(current_uid, State),
    PostVals = elib_param:post(Req0),
    ChannelIdBin = binding_or_empty(channel_id, Req0),
    Name = maps:get(<<"name">>, PostVals, <<>>),
    case channel_webhook_logic:create(Uid, ChannelIdBin, Name) of
        {ok, Webhook} ->
            elib_response:success(Req0, Webhook);
        {error, Msg} ->
            elib_response:error(Req0, Msg)
    end.

-spec disable(cowboy_req:req(), map()) -> cowboy_req:req().
disable(Req0, State) ->
    Uid = maps:get(current_uid, State),
    ChannelIdBin = binding_or_empty(channel_id, Req0),
    WebhookIdBin = binding_or_empty(webhook_id, Req0),
    case channel_webhook_logic:disable(Uid, ChannelIdBin, WebhookIdBin) of
        ok ->
            elib_response:success(Req0, #{});
        {error, Msg} ->
            elib_response:error(Req0, Msg)
    end.

%% WH-02：轮换 token（新 token 一次返回；旧 token 宽限窗内仍可用）
rotate(Req0, State) ->
    Uid = maps:get(current_uid, State),
    ChannelIdBin = binding_or_empty(channel_id, Req0),
    WebhookIdBin = binding_or_empty(webhook_id, Req0),
    case channel_webhook_logic:rotate(Uid, ChannelIdBin, WebhookIdBin) of
        {ok, Webhook} ->
            Token = maps:get(<<"token">>, Webhook, <<>>),
            elib_response:success(Req0, #{
                <<"webhook_id">> => maps:get(<<"id">>, Webhook, <<>>),
                <<"token">> => Token,
                <<"grace_secs">> => maps:get(<<"grace_secs">>, Webhook, 600)
            });
        {error, Msg} ->
            elib_response:error(Req0, Msg)
    end.

-spec list(cowboy_req:req(), map()) -> cowboy_req:req().
list(Req0, State) ->
    Uid = maps:get(current_uid, State),
    ChannelIdBin = binding_or_empty(channel_id, Req0),
    case channel_webhook_logic:list(Uid, ChannelIdBin) of
        {ok, Webhooks} ->
            elib_response:success(Req0, #{list => Webhooks});
        {error, Msg} ->
            elib_response:error(Req0, Msg)
    end.

%% ===================================================================
%% 入站端点（免认证，token 即凭证）
%% ===================================================================

-spec incoming(cowboy_req:req()) -> cowboy_req:req().
incoming(Req0) ->
    Token = binding_or_empty(token, Req0),
    {RawBody, Req1} = read_raw_body(Req0),
    Text = extract_text(RawBody),
    case channel_webhook_logic:incoming(Token, Text, client_ip(Req0)) of
        ok ->
            reply_json(200, <<"{\"ok\":true}">>, Req1);
        {error, rate_limited} ->
            reply_json(429, <<"{\"ok\":false,\"error\":\"rate_limited\"}">>, Req1);
        {error, not_found} ->
            reply_json(404, <<"{\"ok\":false,\"error\":\"not_found\"}">>, Req1);
        %% PG30 审计 D4：存储故障不得伪装 404（调用方会误判 token 失效而轮换）
        {error, storage_unavailable} ->
            reply_json(503, <<"{\"ok\":false,\"error\":\"storage_unavailable\"}">>, Req1);
        %% T7 归档写守卫：workspace 频道所属工作区已归档（稳定错误码 workspace_archived）
        {error, workspace_archived} ->
            reply_json(409, <<"{\"ok\":false,\"error\":\"workspace_archived\"}">>, Req1);
        {error, _Msg} ->
            %% text 为空/发布失败等：不细分泄露内部原因
            reply_json(400, <<"{\"ok\":false,\"error\":\"bad_request\"}">>, Req1)
    end.

%% ===================================================================
%% Internal
%% ===================================================================

%% @doc 提取来源 IP（CF-Connecting-IP > X-Real-IP > X-Forwarded-For > peer），
%% 供入站限流按 IP 维度计数（security-review H1/M1）
-spec client_ip(cowboy_req:req()) -> binary().
client_ip(Req) ->
    case login_attempt_ds:extract_real_ip(cowboy_req:headers(Req)) of
        {ok, Ip} ->
            Ip
    end.

%% @doc 读取完整原始报文（1MB/5s 上限，复刻 payment_callback_handler 范式）
-spec read_raw_body(cowboy_req:req()) -> {binary(), cowboy_req:req()}.
read_raw_body(Req0) ->
    read_raw_body(Req0, <<>>).

-spec read_raw_body(cowboy_req:req(), binary()) -> {binary(), cowboy_req:req()}.
read_raw_body(Req0, Acc) when byte_size(Acc) >= ?MAX_RAW_BODY_BYTES ->
    %% 超总量上限：停止累加返回已读部分，extract_text 得空 → 发布失败 → 400。
    {Acc, Req0};
read_raw_body(Req0, Acc) ->
    case cowboy_req:read_body(Req0, #{length => 1048576, period => 5000}) of
        {ok, Data, Req1} ->
            {<<Acc/binary, Data/binary>>, Req1};
        {more, Data, Req1} ->
            read_raw_body(Req1, <<Acc/binary, Data/binary>>)
    end.

%% @doc 解析 body JSON 提取 text 字段；非法 JSON / 非 binary text 一律空
-spec extract_text(binary()) -> binary().
extract_text(<<>>) ->
    <<>>;
extract_text(RawBody) ->
    try jsone:decode(RawBody, [{object_format, map}]) of
        #{<<"text">> := Text} when is_binary(Text) -> Text;
        _ -> <<>>
    catch
        _:_ -> <<>>
    end.

-spec reply_json(non_neg_integer(), binary(), cowboy_req:req()) -> cowboy_req:req().
reply_json(Status, Body, Req) ->
    cowboy_req:reply(
        Status,
        #{<<"content-type">> => <<"application/json; charset=utf-8">>},
        Body,
        Req
    ).

-spec binding_or_empty(atom(), cowboy_req:req()) -> binary().
binding_or_empty(Key, Req0) ->
    case cowboy_req:binding(Key, Req0) of
        undefined -> <<>>;
        Val -> Val
    end.
