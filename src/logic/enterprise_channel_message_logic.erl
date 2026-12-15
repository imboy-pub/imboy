-module(enterprise_channel_message_logic).

-moduledoc "企业 OA 代发企业频道消息业务逻辑（V3-23 INT-50）—— 频道会话（S3）。".
%%%
% enterprise_channel_message_logic 是 INT-50
% `POST /api/internal/v1/channels/{channel_id}/messages` 的业务逻辑层。
%
% 骨架复用 enterprise_message_logic（SPEC §5 B4）：
%   * sender 解析      = enterprise_message_logic:resolve_sender/3
%   * payload 构造     = enterprise_message_logic:build_payload/5
%     （白名单 text|file|image|link_card|business_action_card 与 S1/S2 同源）
%   * 受理收尾         = enterprise_message_logic:finish_accept/7
%     （origin 账本 kind=channel + 审计 message.enterprise.accepted
%     + webhook 事件同事务；audit/webhook resource_type=<<"msg_channel">>）
%
% 频道目标校验（fail-closed，不泄露存在性——对齐 INT-31 只读口径
% channel_repo:internal_find_tx）：跨 Org / 个人频道 / 非 scope=workspace /
% 非 status=1 / archived Workspace 一律 resource_not_found。
%
% sender 订阅要求（对齐 INT-10 sender_constraints 语义）：
%   application 模式 —— principal 主体，无订阅要求；
%   human 模式      —— 必须是目标频道 active 订阅者（status=1），
%                      否则 organization_boundary_violation。
%
% 不做离线推送：频道消息可见性是订阅者拉取面（与人工 channel 链一致），
% push_notification_logic 无频道形态，V3-23 不扩推送面（偏差已登记）。
%%%

-export([attach_system_senders/2]).

-export([channel_tx/4, prepare_channel_tx/4]).

%%%===================================================================
%%% INT-50 channel
%%%===================================================================

%% @doc OA 代发企业频道消息。
%% Input（atom 键）与 INT-09/10 同源：
%%   sender_mode 必填 application | human；human 必填 sender_user_id；
%%   msg_type ∈ 白名单；content / object_key / 卡片字段按类型必填。
%% 返回 {ok, #{msg_id, webhook_resource_id, sender_kind, sender_user_id,
%% origin_kind, origin_application_id, accepted_at}}；
%% 失败 {error, {Code, Detail}}。
-spec channel_tx(any(), map(), integer(), map()) -> {ok, map()} | {error, {binary(), term()}}.
channel_tx(Conn, Ctx, ChannelId, Input) ->
    case prepare_channel_tx(Conn, Ctx, ChannelId, Input) of
        {ok, #{
            sender_kind := Kind,
            sender_uid := Sender,
            msg_type := Type,
            payload := Payload,
            origin_extra := Extra
        }} ->
            MsgId = next_msg_id(),
            Org = maps:get(organization_id, Ctx),
            case
                enterprise_channel_message_repo:insert_tx(
                    Conn, ChannelId, Org, Sender, MsgId, Type, Payload
                )
            of
                {ok, RowId} ->
                    case
                        project_system_feed(
                            Conn, Kind, ChannelId, RowId, Sender, Type, Payload, Extra
                        )
                    of
                        ok ->
                            enterprise_message_logic:finish_accept(
                                Conn, Ctx, Kind, Sender, <<"msg_channel">>, RowId, MsgId, Extra
                            );
                        {error, _} = FeedError ->
                            FeedError
                    end;
                {error, Reason} ->
                    {error, {<<"internal_error">>, Reason}}
            end;
        Error ->
            Error
    end.

%% authorize_tx holds the channel row lock through the source and feed writes.
project_system_feed(Conn, <<"system">>, Channel, Row, Sender, Type, Payload, Extra) ->
    case channel_repo:feed_owner_tx(Conn, Channel, read) of
        {ok, [#{<<"journal_feed_owned">> := false}]} ->
            case
                enterprise_channel_message_repo:project_pg_feed_tx(
                    Conn,
                    Row,
                    Channel,
                    Sender,
                    maps:get(display_name, Extra),
                    system_feed_content(Payload),
                    #{type => Type, body => Payload}
                )
            of
                ok -> ok;
                {error, Reason} -> {error, {<<"internal_error">>, Reason}}
            end;
        _ ->
            {error, {<<"security_gate_closed">>, channel_feed_not_pg_owned}}
    end;
project_system_feed(_, _, _, _, _, _, _, _) ->
    ok.

system_feed_content(#{<<"text">> := Text}) ->
    markdown_text(Text);
system_feed_content(#{<<"link_card">> := #{<<"title">> := Title, <<"url">> := Url} = Card}) ->
    Description = maps:get(<<"description">>, Card, <<>>),
    iolist_to_binary([
        markdown_text(Title), <<"\n\n">>, markdown_text(Description), <<"\n\n<">>, Url, <<">">>
    ]);
system_feed_content(#{<<"business_action_card">> := #{<<"title">> := Title} = Card}) ->
    Description = maps:get(<<"description">>, Card, <<>>),
    iolist_to_binary([markdown_text(Title), <<"\n\n">>, markdown_text(Description)]);
system_feed_content(_) ->
    <<>>.

markdown_text(Text) ->
    iolist_to_binary([markdown_byte(Byte) || <<Byte>> <= Text]).

markdown_byte(Byte) ->
    case lists:member(Byte, "\\`*_{}[]<>()#+-.!|>~") of
        true -> [$\\, Byte];
        false -> Byte
    end.

-spec prepare_channel_tx(any(), map(), integer(), map()) ->
    {ok, map()} | {error, {binary(), term()}}.
prepare_channel_tx(Conn, Ctx, ChannelId, Input) when
    is_map(Input), is_integer(ChannelId), ChannelId > 0
->
    OrgId = maps:get(organization_id, Ctx),
    case enterprise_message_logic:resolve_sender(Conn, Ctx, Input) of
        {ok, SenderKind, SenderUid, Extra} ->
            case channel_repo:internal_find_tx(Conn, OrgId, ChannelId) of
                {ok, #{<<"workspace_id">> := Workspace}} ->
                    case sender_channel_authorized(Conn, Ctx, SenderKind, SenderUid, ChannelId) of
                        ok ->
                            case
                                prepare_channel_payload(
                                    Conn, Ctx, Input, SenderKind, SenderUid, ChannelId, Extra
                                )
                            of
                                {ok, Prepared} -> {ok, Prepared#{workspace_id => Workspace}};
                                Error -> Error
                            end;
                        {error, _} = E ->
                            E
                    end;
                {error, not_found} ->
                    {error, {<<"resource_not_found">>, channel_not_found}};
                {error, Reason} ->
                    {error, {<<"internal_error">>, Reason}}
            end;
        {error, _} = E ->
            E
    end;
prepare_channel_tx(_Conn, _Ctx, _ChannelId, _Input) ->
    {error, {<<"invalid_request">>, input_not_map}}.

prepare_channel_payload(Conn, Ctx, Input, SenderKind, SenderUid, ChannelId, Extra) ->
    case enterprise_message_logic:build_payload(Conn, Ctx, Input, SenderKind, SenderUid, Extra) of
        {ok, MsgType, Payload} ->
            {ok, #{
                sender_kind => SenderKind,
                sender_uid => SenderUid,
                channel_id => ChannelId,
                msg_type => MsgType,
                payload => Payload,
                origin_extra => Extra
            }};
        Error ->
            Error
    end.

%%%===================================================================
%%% sender 订阅边界
%%%===================================================================

sender_channel_authorized(_Conn, _Ctx, <<"application">>, _SenderUid, _ChannelId) ->
    ok;
sender_channel_authorized(Conn, Ctx, <<"system">>, _SenderUid, ChannelId) ->
    case enterprise_announcement_send_scope:authorize_tx(Conn, Ctx, channel, ChannelId) of
        ok ->
            ok;
        {error, denied} ->
            {error, {<<"organization_boundary_violation">>, system_group_scope_denied}};
        {error, Reason} ->
            {error, {<<"internal_error">>, Reason}}
    end;
sender_channel_authorized(Conn, _Ctx, <<"human">>, SenderUid, ChannelId) ->
    %% 事务连接上读（与业务写同一快照；SQL 口径同
    %% channel_subscription_repo:subscription_status/2，status=1 active）。
    Sql =
        <<
            "SELECT 1 FROM channel_subscription"
            " WHERE channel_id = $1 AND user_id = $2 AND status = 1 LIMIT 1"
        >>,
    case elib_pg:query(Conn, Sql, [ChannelId, SenderUid]) of
        {ok, [_ | _]} ->
            ok;
        {ok, []} ->
            {error, {<<"organization_boundary_violation">>, sender_not_channel_subscriber}};
        {error, Reason} ->
            {error, {<<"internal_error">>, Reason}}
    end.

next_msg_id() ->
    elib_uuid:gen_v7().

%% Called only after the standard channel content access check.
attach_system_senders(ChannelId, {ok, #{list := Messages} = Page}) ->
    {ok, Page#{list := attach_sender_names(ChannelId, Messages)}};
attach_system_senders(ChannelId, {ok, Messages}) when is_list(Messages) ->
    {ok, attach_sender_names(ChannelId, Messages)};
attach_system_senders(ChannelId, {ok, Message}) when is_map(Message) ->
    [Result] = attach_sender_names(ChannelId, [Message]),
    {ok, Result}.

attach_sender_names(_ChannelId, []) ->
    [];
attach_sender_names(ChannelId, Messages) ->
    Ids = [Id || #{<<"id">> := Id} <- Messages, is_integer(Id)],
    Senders =
        try enterprise_channel_message_repo:system_sender_names(ChannelId, Ids) of
            {ok, Rows} ->
                maps:from_list([
                    {Id, Name}
                 || #{<<"id">> := Id, <<"system_sender_name">> := Name} <- Rows,
                    is_binary(Name),
                    byte_size(Name) > 0
                ]);
            {error, _} ->
                #{}
        catch
            error:_ -> #{};
            exit:_ -> #{}
        end,
    [attach_sender_name(Message, Senders) || Message <- Messages].

attach_sender_name(#{<<"id">> := Id} = Message, Senders) ->
    case maps:find(Id, Senders) of
        {ok, Name} -> Message#{<<"system_sender_name">> => Name};
        error -> Message
    end;
attach_sender_name(Message, _Senders) ->
    Message.
