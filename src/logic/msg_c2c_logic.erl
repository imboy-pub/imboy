-module(msg_c2c_logic).
%%%
%  msg_c2c 业务逻辑模块
%%%

-export([c2c/3]).
-export([send_bot/5]).
-export([prepare_journal_lease/3]).
-export([c2c/4]).
-export([c2c_client_ack/3]).
-export([c2c_revoke/3]).
-export([c2c_revoke_ack/3]).
-export([c2c_edit/3]).
-export([c2c_edit_ack/3]).
-export([c2c_read/3]).
-export([c2c_read_ack/3]).
-export([c2c_input/3]).
-export([extract_reply_info/1]).
%% 透明 AI 豁免明文门（导出供 EUnit 直测）
-export([validate_agent_peer_c2c_write/5]).
%% BE-04:LOCAL:03 服务端可信时间窗唯一判定点；== 窗内，> 过期；含低可信回退。
-export([trusted_window_decision/2]).
-export([journal_cutover_route/2]).
-export([journal_text_context/4, journal_org_attachment_context/4]).
-ifdef(TEST).
-export([trusted_window_decision/3, journal_plain_text/3]).
-endif.

-include("chat.hrl").
-include("log.hrl").
-include("error_code.hrl").

%% 抑制 Dialyzer 警告 - 内部辅助函数
-dialyzer(
    {nowarn_function, [
        c2c/3, c2c/4, c2c_send/5, prepare_c2c_data/2
    ]}
).

%% ===================================================================
%% API
%% ===================================================================

%% 单聊消息
-spec c2c(binary(), integer(), Data :: map()) -> ok | {reply, Msg :: map()}.
c2c(MsgId, CurrentUid, Data) ->
    case imboy_policy:validate_e2ee_frame(
        maps:get(<<"msg_type">>, Data, <<>>),
        maps:get(<<"action">>, Data, <<>>),
        maps:get(<<"e2ee">>, Data, null)
    ) of
        ok -> c2c_checked(MsgId, CurrentUid, Data);
        {error, Reason} -> msg_journal_send_reply:policy_violation(MsgId, Reason)
    end.

c2c_checked(MsgId, CurrentUid, Data) ->
    To = maps:get(<<"to">>, Data),
    ToId = ec_cnv:to_integer(To),

    %% 消息级限流（金钱 DoS/刷屏兜底）：超限自动禁言 → 拒发该条；语义由 check_and_record 内聚承载。
    case msg_rate_logic:check_and_record(CurrentUid) of
        {error, muted} ->
            {reply, message_ds:assemble_s2c(MsgId, <<"rate_limited">>, To)};
        _ ->
            c2c_send(MsgId, CurrentUid, To, ToId, Data)
    end.

%% The trusted Bot authority supplies this proof separately from the message.
%% Check it before touching the cutover or looking up a retry receipt.
-spec send_bot(binary(), pos_integer(), pos_integer(), map(), map()) -> ok | {reply, map()}.
send_bot(
    MsgId,
    BotId,
    Peer,
    #{<<"payload">> := _, <<"created_at">> := _} = Data,
    #{aud := c2c_send, actor := BotId, subject := Peer, device := Device} = Proof
) when
    is_binary(MsgId),
    byte_size(MsgId) > 0,
    byte_size(MsgId) =< 50,
    is_integer(BotId),
    BotId > 0,
    is_integer(Peer),
    Peer > 0,
    BotId =/= Peer
->
    To = integer_to_binary(Peer),
    Timeout = journal_timeout(),
    case Device =:= msg_journal_bot_lease:device() andalso bot_lease_active(Proof, Timeout) of
        false ->
            journal_c2c_unavailable(MsgId, To);
        true ->
            case msg_rate_logic:check_and_record(BotId) of
                {error, muted} ->
                    {reply, message_ds:assemble_s2c(MsgId, <<"rate_limited">>, To)};
                _ ->
                    send_bot_wal(
                        MsgId,
                        BotId,
                        Peer,
                        To,
                        Data#{<<"to">> => To, <<"sender_did">> => Device},
                        Proof,
                        Timeout
                    )
            end
    end;
send_bot(MsgId, _, _, _, _) ->
    journal_c2c_unavailable(MsgId, <<>>).

bot_lease_active(Proof, Timeout) ->
    case msg_journal_route_ops:check_c2c_lease(Proof, Timeout) of
        {ok, ok, _} -> true;
        _ -> false
    end.

send_bot_wal(MsgId, BotId, Peer, To, Data, Proof, Timeout) ->
    case journal_text_context(MsgId, BotId, Peer, Data) of
        {ok, Context, Event} ->
            case bot_cutover(BotId, Peer, Timeout) of
                {ok, Mapping} ->
                    commit_bot_wal(MsgId, To, Context, Event, Mapping, Proof, Timeout);
                {error, _} ->
                    journal_c2c_unavailable(MsgId, To)
            end;
        {error, _} ->
            journal_c2c_unavailable(MsgId, To)
    end.

bot_cutover(BotId, Peer, Timeout) ->
    case journal_cutover_route(BotId, Peer) of
        {journal, Mapping} -> {ok, Mapping};
        unowned -> msg_journal_c2c_cutover:ensure(BotId, Peer, Timeout);
        unavailable -> {error, unavailable}
    end.

commit_bot_wal(MsgId, To, Context, Event, Mapping, Proof, Timeout) ->
    case append_owned_c2c(Context, Mapping, Proof, Timeout) of
        {ok, new, Partition, JournalSeq} ->
            {FromId, ToId} = {maps:get(from_id, Context), maps:get(to_id, Context)},
            {MsgType, Payload} = {maps:get(msg_type, Context), maps:get(payload_json, Context)},
            push_notification_logic:maybe_push_for_c2c(FromId, ToId, MsgType, Payload),
            journal_c2c_committed(new, Context, To, Partition, JournalSeq, Event, Mapping);
        {ok, duplicate, Partition, JournalSeq} ->
            %% Ra returns the original receipt for a duplicate. Recheck authority
            %% before exposing it in case revocation raced with the retry.
            case bot_lease_active(Proof, Timeout) of
                true ->
                    journal_c2c_committed(
                        duplicate, Context, To, Partition, JournalSeq, Event, Mapping
                    );
                false ->
                    journal_c2c_unavailable(MsgId, To)
            end;
        {error, idempotency_conflict} ->
            {reply, message_ds:assemble_s2c(MsgId, <<"idempotency_conflict">>, To)};
        {error, _} ->
            journal_c2c_unavailable(MsgId, To)
    end.

append_owned_c2c(Context, #{cutover_epoch := Epoch}, Proof, Timeout) ->
    msg_journal_writer:append_context_with_lease(Context, Epoch, Proof, Timeout).

-spec c2c_send(binary(), integer(), binary(), integer(), map()) -> ok | {reply, map()}.
c2c_send(MsgId, CurrentUid, To, ToId, Data) ->
    case organization_direct_conversation_message_logic:owns_frame(Data) of
        true ->
            organization_direct_conversation_message_logic:send(
                MsgId, CurrentUid, To, ToId, Data
            );
        false ->
            Attachment = lists:member(maps:get(<<"msg_type">>, Data, <<>>), [
                <<"image">>, <<"file">>
            ]),
            Allowed = not Attachment orelse msg_c2c_image_logic:admit(CurrentUid, ToId, Data),
            case Allowed andalso journal_cutover_route(CurrentUid, ToId) of
                {journal, Mapping} ->
                    journal_owned_c2c_send(MsgId, CurrentUid, To, ToId, Data, Mapping);
                unowned ->
                    send_personal_with_new_cutover(MsgId, CurrentUid, To, ToId, Data);
                _ ->
                    journal_c2c_unavailable(MsgId, To)
            end
    end.

send_personal_with_new_cutover(MsgId, _Uid, To, _Peer, #{journal_only := true}) ->
    journal_c2c_unavailable(MsgId, To);
send_personal_with_new_cutover(MsgId, Uid, To, Peer, Data) ->
    Auth = maps:get(journal_auth_context, Data, #{}),
    Timeout = journal_timeout(),
    case
        {
            maps:get(<<"msg_type">>, Data, <<>>),
            maps:get(<<"action">>, Data, <<>>),
            maps:get(<<"e2ee">>, Data, null),
            Auth
        }
    of
        {Type, <<>>, null, #{current_uid := Uid}} when
            Type =:= <<"text">>;
            Type =:= <<"quote">>;
            Type =:= <<"image">>;
            Type =:= <<"file">>;
            Type =:= <<"talk_record_card">>
        ->
            case msg_journal_c2c_lease_cache:get(Auth, Peer, Timeout) of
                {ok, _, _} ->
                    case msg_journal_c2c_cutover:ensure(Uid, Peer, Timeout) of
                        {ok, Mapping} ->
                            journal_owned_c2c_send(MsgId, Uid, To, Peer, Data, Mapping);
                        {error, _} ->
                            journal_c2c_unavailable(MsgId, To)
                    end;
                {error, Reason} ->
                    msg_journal_send_reply:lease_unavailable(MsgId, To, Reason)
            end;
        _ ->
            journal_c2c_unavailable(MsgId, To)
    end.

%% Only an explicitly activated Journal cutover can accept reliable writes.
journal_cutover_route(CurrentUid, ToId) ->
    Partition = msg_journal_writer:c2c_partition_key(CurrentUid, ToId),
    case msg_journal_route_lease:partition_cutover(Partition, journal_timeout()) of
        {ok, {ok, unowned}, _Leader} ->
            unowned;
        {ok, {ok, Mapping}, _Leader} when is_map(Mapping) ->
            {journal, Mapping};
        {ok, {error, _Reason}, _Leader} ->
            unavailable;
        {timeout, _ServerId} ->
            unavailable;
        {error, _Reason} ->
            unavailable;
        _ ->
            unavailable
    end.

-spec c2c(binary(), integer(), binary(), map() | binary()) -> ok | {reply, map()}.
c2c(MsgId, CurrentUid, To, Payload) ->
    PayloadMap = compat_payload_map(Payload),
    Data = #{
        <<"to">> => To,
        <<"payload">> => PayloadMap,
        <<"created_at">> => elib_dt:now(),
        <<"msg_type">> => maps:get(<<"msg_type">>, PayloadMap, <<>>),
        <<"action">> => maps:get(<<"action">>, PayloadMap, <<>>),
        <<"e2ee">> => maps:get(<<"e2ee">>, PayloadMap, null)
    },
    c2c(MsgId, CurrentUid, Data).

%% Pre-issue a bounded per-peer lease while PostgreSQL is healthy.
%% Flutter calls this when opening a conversation; the lease is local to this
%% authenticated WebSocket process and is consumed by the Journal-owned route.
-spec prepare_journal_lease(binary(), integer(), map()) -> ok | {reply, map()}.
prepare_journal_lease(MsgId, CurrentUid, Data) ->
    To = maps:get(<<"to">>, Data, <<>>),
    Peer = ec_cnv:to_integer(To),
    Auth = maps:get(journal_auth_context, Data, #{}),
    case {maps:get(current_uid, Auth, 0) =:= CurrentUid, Peer > 0} of
        {true, true} ->
            case msg_journal_c2c_lease_cache:prepare(Auth, Peer, journal_timeout()) of
                {ok, _Lease, _Proof} ->
                    self() ! {reply, message_policy:build_server_ack(MsgId, elib_dt:millisecond())},
                    ok;
                {error, Reason} ->
                    logger:warning("Journal C2C lease preparation failed: ~p", [Reason]),
                    {reply, message_ds:assemble_s2c(MsgId, <<"service_unavailable">>, To)}
            end;
        _ ->
            {reply, message_ds:assemble_s2c(MsgId, <<"service_unavailable">>, To)}
    end.

journal_timeout() ->
    case application:get_env(imboy_journal, default_timeout, 5000) of
        N when is_integer(N), N > 0 -> N;
        _ -> 5000
    end.

%% Personal attachments have already passed the Direct V1 check in c2c_send/5.
%% Unsupported classes never fall through to the PostgreSQL writer.
journal_owned_c2c_send(MsgId, CurrentUid, To, ToId, Data, Mapping) ->
    case journal_context(MsgId, CurrentUid, ToId, Data) of
        {ok, Context, Event} ->
            Auth = maps:get(journal_auth_context, Data, #{}),
            Timeout = journal_timeout(),
            case msg_journal_c2c_lease_cache:get(Auth, ToId, Timeout) of
                {ok, _Lease, Proof} ->
                    case append_owned_c2c(Context, Mapping, Proof, Timeout) of
                        {ok, new, Partition, JournalSeq} ->
                            MsgType = maps:get(<<"msg_type">>, Data, <<>>),
                            Payload = maps:get(<<"payload">>, Data, <<>>),
                            push_notification_logic:maybe_push_for_c2c(
                                CurrentUid, ToId, MsgType, Payload
                            ),
                            journal_c2c_committed(
                                new, Context, To, Partition, JournalSeq, Event, Mapping
                            );
                        {ok, duplicate, Partition, JournalSeq} ->
                            journal_c2c_committed(
                                duplicate, Context, To, Partition, JournalSeq, Event, Mapping
                            );
                        {error, outcome_unknown} ->
                            journal_c2c_unavailable(MsgId, To);
                        {error, lease_fence_mismatch} = Mismatch ->
                            %% M04-C：围栏在受理点被轮换/撤权（缓存 proof 版本已过期）。清除该会话两级
                            %% per-peer 缓存，下一次发送在 PG 健康时重签新版本 proof；绝不回退 legacy writer（fail-closed 不变）。
                            msg_journal_c2c_lease_cache:clear(Auth, ToId),
                            logger:warning("Journal C2C append fence mismatch: ~p", [Mismatch]),
                            journal_c2c_unavailable(MsgId, To);
                        {error, Reason} ->
                            logger:warning("Journal C2C append rejected: ~p", [Reason]),
                            journal_c2c_unavailable(MsgId, To)
                    end;
                {error, Reason} ->
                    msg_journal_send_reply:lease_unavailable(MsgId, To, Reason)
            end;
        {error, Reason} ->
            logger:warning("Journal C2C message class rejected: ~p", [Reason]),
            journal_c2c_unavailable(MsgId, To)
    end.

%% PG30 quote/burn 白名单扩展：文本正文之外，允许两类会话富元数据进 journal payload——
%%  * reply_to（引用回复，msg_type=text 带 reply_to 或 msg_type=quote）；
%%  * expire_secs（阅后即焚时长，顶层键，期限由 prepare_c2c_data 在接受事务
%%    内基于服务端 accepted_at 计算为绝对 expire_at，投影端原样落列，时点不随投影漂移）。
%% 引用同会话校验：journal 受理路径不查 PG（停库场景无 PG 可用，受理契约本就是 WAL-only），
%% reply_to_from_id/reply_snippet 置 null 透传 reply_to_msg_id；引用摘要由客户端 payload
%% 自带（quote_msg 等键），同会话完整性由 PG 读取面 visible_reply_snippet_sql 的会话配对约束兜底。
journal_text_context(_, _, _, #{<<"msg_type">> := Type}) when
    Type =:= <<"image">>; Type =:= <<"file">>
->
    {error, unsupported_journal_c2c_message};
journal_text_context(MsgId, CurrentUid, ToId, Data) ->
    journal_context(MsgId, CurrentUid, ToId, Data).

%% The organization-specific caller must have independently admitted the
%% exact scoped attachment proof before constructing this Journal context.
-spec journal_org_attachment_context(binary(), integer(), integer(), map()) ->
    {ok, map(), map()} | {error, term()}.
journal_org_attachment_context(
    MsgId, CurrentUid, ToId,
    #{<<"conversation_kind">> := <<"organization_direct">>,
      <<"conversation_id">> := Conv, <<"msg_type">> := Type} = Data
) when is_integer(Conv), Conv > 0, (Type =:= <<"image">> orelse Type =:= <<"file">>) ->
    journal_context(MsgId, CurrentUid, ToId, Data);
journal_org_attachment_context(_, _, _, _) ->
    {error, unsupported_journal_c2c_message}.

journal_context(MsgId, CurrentUid, ToId, Data) ->
    {From, Payload, MsgType, Action, E2EE, Timestamps} = prepare_c2c_data(CurrentUid, Data),
    PayloadMap = compat_payload_map(Payload),
    {JournalPayload, CanonicalPayload} =
        case maps:take(<<"client_send_ts">>, PayloadMap) of
            {_, Body} -> {Body, Body};
            error -> {PayloadMap, Payload}
        end,
    PayloadJson = message_policy:encode_payload(CanonicalPayload),
    SenderDid = maps:get(<<"sender_did">>, Data, <<>>),
    Reply = reply_reference(Data, MsgType, Payload),
    #{
        now_ts := ServerTs, now_ms := ServerMs,
        created_at_rfc := CreatedAt,
        accepted_at_rfc := AcceptedAt,
        expire_at_rfc := ExpireAt
    } = Timestamps,
    ValidReply = Reply =:= none orelse msg_c2c_journal_payload:is_ok_reply_reference(Reply),
    ValidBody = valid_journal_body(MsgType, JournalPayload, Data, ToId, SenderDid, Reply, ExpireAt),
    ConversationKeys = msg_c2c_journal_payload:conversation_context_keys(Data),
    case
        ConversationKeys =/= error andalso is_integer(ServerMs) andalso
            ValidBody andalso Action =:= <<>> andalso E2EE =:= null andalso
            ValidReply andalso
            is_binary(SenderDid) andalso byte_size(SenderDid) > 0
    of
        true ->
            {ReplyToMsgId, ReplyToFromId, ReplySnippet} =
                case Reply of
                    {ok, Id} -> {Id, null, null};
                    none -> {null, null, null}
                end,
            Context0 = #{
                msg_id => MsgId,
                from_id => From,
                to_id => ToId,
                msg_type => MsgType,
                action => Action,
                e2ee => null,
                payload_json => PayloadJson,
                sender_did => SenderDid,
                created_at => CreatedAt,
                server_ts => ServerTs,
                accepted_at => AcceptedAt,
                expire_at => ExpireAt,
                reply_to_msg_id => ReplyToMsgId,
                reply_to_from_id => ReplyToFromId,
                reply_snippet => ReplySnippet
            },
            Context = maps:merge(Context0, ConversationKeys),
            case msg_journal_c2c_event:encode(Context) of
                {ok, Event} -> {ok, Context#{server_ts_ms => ServerMs}, Event};
                {error, _} = Error -> Error
            end;
        false ->
            {error, unsupported_journal_c2c_message}
    end.

valid_journal_body(<<"talk_record_card">>, Body, Data, Peer, Did, none, null) ->
    maps:get(<<"expire_secs">>, Data, undefined) =:= undefined andalso
        msg_c2c_journal_payload:valid_talk_record_card(Body) andalso
        journal_plain_text(validation_payload(Body, Data), Peer, Did);
valid_journal_body(Type, _, _, _, _, none, null) when Type =:= <<"image">>; Type =:= <<"file">> ->
    true;
valid_journal_body(Type, Body, Data, Peer, Did, _, _) when
    Type =:= <<"text">>; Type =:= <<"quote">>
->
    journal_plain_text(validation_payload(Body, Data), Peer, Did);
valid_journal_body(_, _, _, _, _, _, _) ->
    false.

%% Forward metadata is generated by msg_forward_logic after source and target
%% checks. Keep it in the event, but never admit these keys from a client frame.
validation_payload(Payload, #{server_forward := true}) ->
    maps:without([<<"forwarded">>, <<"original_msg_id">>, <<"original_type">>], Payload);
validation_payload(Payload, _) ->
    Payload.

-spec journal_plain_text(map(), integer(), term()) -> boolean().
journal_plain_text(Payload, ToId, SenderDid) ->
    Text = msg_c2c_journal_payload:journal_payload_text(Payload),
    Allowed = [
        <<"text">>,
        <<"content">>,
        <<"peer_id">>,
        <<"sender_did">>,
        <<"sender_dtype">>,
        %% quote/burn 白名单扩展：引用与阅后即焚元数据键（payload 回声形态，
        %% 权威值在信封顶层 reply_to/expire_secs，由 journal_text_context 消费）。
        <<"reply_to">>,
        <<"expire_secs">>,
        <<"burn">>,
        <<"burn_after_ms">>,
        <<"quote_msg">>,
        <<"quote_msg_author_name">>,
        <<"quote_text">>,
        %% #325 面聊记录卡片定位键（受控形态校验在 valid_talk_record_card）。
        <<"record_id">>,
        <<"title">>
    ],
    Peer = maps:get(<<"peer_id">>, Payload, integer_to_binary(ToId)),
    PeerMatches = Peer =:= ToId orelse Peer =:= integer_to_binary(ToId),
    is_binary(Text) andalso byte_size(Text) > 0 andalso
        map_size(maps:without(Allowed, Payload)) =:= 0 andalso PeerMatches andalso
        maps:get(<<"sender_did">>, Payload, SenderDid) =:= SenderDid andalso
        is_binary(maps:get(<<"sender_dtype">>, Payload, <<>>)).

journal_c2c_committed(Kind, #{msg_id := MsgId, server_ts_ms := ServerMs} = Context, To,
    Partition, JournalSeq, Event, Mapping) when is_integer(ServerMs) ->
    case
        msg_journal_c2c_sequence:map(
            JournalSeq,
            maps:get(journal_start_seq, Mapping),
            maps:get(conv_start_seq, Mapping)
        )
    of
        {ok, ConvSeq} ->
            Ack = message_policy:build_server_ack(MsgId, ServerMs),
            self() ! {journal_commit_ack, Ack#{<<"conv_seq">> => ConvSeq}},
            _ =
                case Kind of
                    new ->
                        case maps:get(msg_type, Context, undefined) of
                            <<"image">> ->
                                msg_journal_projector:file_committed(Partition, JournalSeq);
                            <<"file">> ->
                                msg_journal_projector:file_committed(Partition, JournalSeq);
                            _ ->
                                ok
                        end,
                        _ = billing_meter:meter(<<"messages_sent">>, 1),
                        DeliveryMapping = #{
                            <<"partition_key">> => Partition,
                            <<"cutover_epoch">> => maps:get(cutover_epoch, Mapping),
                            <<"journal_start_seq">> => maps:get(journal_start_seq, Mapping),
                            <<"conv_start_seq">> => maps:get(conv_start_seq, Mapping)
                        },
                        _ = elib_async:async(fun() ->
                            Result = msg_journal_c2c_delivery:after_append(
                                {ok, new, Partition, JournalSeq}, Event, DeliveryMapping
                            ),
                            log_journal_delivery_result(Result)
                        end);
                    duplicate ->
                        %% A duplicate only restores the original SERVER_ACK. It
                        %% never allocates a new sequence or repeats billing.
                        ok
                end,
            ok;
        {error, Reason} ->
            logger:error("Committed Journal C2C sequence mapping failed: ~p", [Reason]),
            journal_c2c_unavailable(MsgId, To)
    end.

-spec log_journal_delivery_result(term()) -> ok.
log_journal_delivery_result({error, Reason}) ->
    logger:warning("Journal C2C online delivery failed: ~p", [Reason]);
log_journal_delivery_result(_) ->
    ok.

journal_c2c_unavailable(MsgId, To) ->
    {reply, message_ds:assemble_s2c(MsgId, <<"service_unavailable">>, To)}.

%% ===================================================================
%% Internal Functions
%% ===================================================================

-spec compat_payload_map(map() | binary()) -> map().
compat_payload_map(Payload) when is_map(Payload) ->
    Payload;
compat_payload_map(Payload) when is_binary(Payload) ->
    try jsone:decode(Payload, [{object_format, map}]) of
        Map when is_map(Map) ->
            Map;
        _ ->
            #{<<"body">> => Payload}
    catch
        _:_ ->
            #{<<"body">> => Payload}
    end.

%% 透明 AI 豁免（2026-09-09）：AI 助手按产品设计绝不进入端到端加密会话
%% （docs/explanation/ai-companion-flutter-ui.md「E2EE 红线」），与 agent 的
%% C2C 会话是产品在广场透明卡明示的明文通道。required/compliance 部署的
%% 明文门仅在「先拒了明文 且 对端确实是启用中的 agent」时放行——明文部署
%% 与密文消息零额外开销，真人会话 fail-closed 语义不变。
%% 覆盖发送（stage_and_send_c2c）与明文编辑（do_c2c_edit）两条用户链。
-spec validate_agent_peer_c2c_write(integer(), binary(), binary(), term(), term()) ->
    ok | {error, binary()}.
validate_agent_peer_c2c_write(ToId, MsgType, Action, E2EE, PayloadJson) ->
    case imboy_policy:validate_message_write(<<"C2C">>, MsgType, Action, E2EE, PayloadJson) of
        ok ->
            ok;
        {error, <<"encrypted_message_required">>} = Deny ->
            case ai_agent_ds:is_agent(ToId) of
                {true, _} -> ok;
                false -> Deny
            end;
        Deny ->
            Deny
    end.

%% @doc 准备单聊消息数据
%% @private
-spec prepare_c2c_data(integer(), map()) ->
    {integer(), binary() | map(), binary(), binary(), map() | null, map()}.
prepare_c2c_data(CurrentUid, Data) ->
    NowTs = elib_dt:now(),
    NowMS = elib_dt:rfc3339_to(NowTs, millisecond),
    From = CurrentUid,
    Payload = maps:get(<<"payload">>, Data),
    CreatedAt = maps:get(<<"created_at">>, Data),
    CreatedAtRfc = elib_dt:to_rfc3339(CreatedAt),

    % v2.0: 从顶层提取字段
    MsgType = maps:get(<<"msg_type">>, Data, <<>>),
    Action = maps:get(<<"action">>, Data, <<>>),
    % map() | null
    E2EE = maps:get(<<"e2ee">>, Data, null),

    % R03/D04：首次持久接受时间——进入接受事务前取一次服务端时钟（UTC），
    % 同一次发送内 staging 与 reply 直写两路复用同一值；重复请求由
    % staging UNIQUE(type, msg_id) 收敛为 duplicate，不会重新赋值。
    AcceptedAtRfc = elib_dt:to_rfc3339(elib_dt:millisecond(), millisecond, "Z"),

    % R05-A：自毁绝对期限在接受事务内决定——基于可信接受时间（而非客户端
    % created_at）计算 expire_at = accepted_at + expire_secs；非法/未带
    % expire_secs 时为 null（不自毁，旧语义）。期限随 staging 行同事务落库，
    % 修复"staging 无列 → worker 转正前 UPDATE 打 0 行 → deadline 丢失"。
    ExpireSecs = maps:get(<<"expire_secs">>, Data, undefined),
    ExpireAtRfc =
        case msg_burn_logic:valid_expire_secs(ExpireSecs) of
            true when is_integer(ExpireSecs), ExpireSecs > 0 ->
                msg_burn_logic:calc_expire_at(AcceptedAtRfc, ExpireSecs);
            _ ->
                null
        end,

    Timestamps = #{
        now_ts => NowTs,
        now_ms => NowMS,
        created_at_rfc => CreatedAtRfc,
        accepted_at_rfc => AcceptedAtRfc,
        expire_at_rfc => ExpireAtRfc
    },
    {From, Payload, MsgType, Action, E2EE, Timestamps}.

%% @doc 备份并发送单聊消息
%% @private
-spec c2c_client_ack(binary(), integer(), binary()) -> ok | {error, binary()}.
c2c_client_ack(MsgId, CurrentUid, Did) ->
    msg_ack_logic:client_ack(<<"c2c">>, MsgId, CurrentUid, Did).

%% Existing C2C facade: action policy and transactional outcomes live together.
c2c_revoke(MsgId, CurrentUid, Data) ->
    msg_c2c_message_actions:c2c_revoke(MsgId, CurrentUid, Data).

c2c_revoke_ack(MsgId, CurrentUid, Data) ->
    msg_c2c_message_actions:c2c_revoke_ack(MsgId, CurrentUid, Data).

c2c_edit(MsgId, CurrentUid, Data) ->
    msg_c2c_message_actions:c2c_edit(MsgId, CurrentUid, Data).

c2c_edit_ack(MsgId, CurrentUid, Data) ->
    msg_c2c_message_actions:c2c_edit_ack(MsgId, CurrentUid, Data).

trusted_window_decision(Message, WindowMs) ->
    msg_c2c_message_actions:trusted_window_decision(Message, WindowMs).

-ifdef(TEST).
trusted_window_decision(Message, WindowMs, NowMs) ->
    msg_c2c_message_actions:trusted_window_decision(Message, WindowMs, NowMs).
-endif.

%% ===================================================================
%% 消息已读回执功能
%% ===================================================================

%% @doc 客户端发送消息已读回执
%% 接收者阅读消息后，向发送者发送已读通知
%% @param MsgId 消息ID
%% @param CurrentUid 当前用户ID（接收者）
%% @param Data 消息数据
%% @return ok | {reply, Msg :: map()}
-spec c2c_read(binary(), integer(), Data :: map()) -> ok | {reply, Msg :: map()}.
c2c_read(MsgId, CurrentUid, Data) ->
    To = maps:get(<<"to">>, Data),
    From = maps:get(<<"from">>, Data),
    % 发送者ID
    ToId = ec_cnv:to_integer(To),
    % 接收者ID（自己）
    FromId = ec_cnv:to_integer(From),

    % 检查是否是发给自己的消息（不能对自己发送已读回执）
    case CurrentUid =:= FromId of
        true when CurrentUid =:= ToId ->
            % 发给自己的消息，不需要已读回执
            ErrorMsg = message_ds:assemble_s2c(MsgId, <<"invalid_operation">>, To),
            {reply, ErrorMsg};
        true ->
            % 正常的已读回执
            % 检查好友关系
            {IsFriend, InDenylist} = friend_ds:check_relationship(ToId, CurrentUid),
            case {IsFriend, InDenylist} of
                {true, false} ->
                    handle_read_receipt(MsgId, To, ToId, From, FromId, CurrentUid, Data);
                {_, InDenylist2} when
                    InDenylist2 =:= true orelse
                        (is_integer(InDenylist2) andalso InDenylist2 > 0)
                ->
                    ErrorMsg = message_ds:assemble_s2c(MsgId, <<"in_denylist">>, To),
                    {reply, ErrorMsg};
                {false, _} ->
                    ErrorMsg = message_ds:assemble_s2c(MsgId, <<"not_a_friend">>, To),
                    {reply, ErrorMsg}
            end;
        false ->
            % 权限错误：from 字段不匹配当前用户
            ErrorMsg = message_ds:assemble_s2c(MsgId, <<"permission_denied">>, To),
            {reply, ErrorMsg}
    end.

%% @doc 处理已读回执的内部逻辑
%% @private
-spec handle_read_receipt(binary(), binary(), integer(), binary(), integer(), integer(), map()) ->
    ok | {reply, map()}.
handle_read_receipt(MsgId, To, ToId, From, _FromId, CurrentUid, Data) ->
    NowMs = elib_dt:millisecond(),
    Payload = maps:get(<<"payload">>, Data, #{}),
    ReadAt = maps:get(<<"read_at">>, Payload, NowMs),

    % 从 Data 中获取设备ID（通过 WebSocket 注入的 sender_did）
    ToDid = maps:get(<<"sender_did">>, Payload, <<>>),

    %% 【契约修复】客户端现役形态（buildReadReceiptItem）payload.msg_ids
    %% 是被读消息 id 批量，顶层 id 只是回执自身的新 Xid。此前实现忽略
    %% msg_ids：save_read 存了回执自身 id、转发通知也丢弃 msg_ids，而接收方
    %% _handleReadAction 只认 payload.msg_ids → C2C 已读状态从未生效。
    %% 批量优先；无 msg_ids 的单条形态回落顶层 MsgId（旧契约兼容）。
    MsgIds =
        case maps:get(<<"msg_ids">>, Payload, []) of
            [_ | _] = L -> [ec_cnv:to_binary(I) || I <- L];
            _ -> [MsgId]
        end,

    % 保存已读记录到数据库（逐条；任一失败按失败处理）
    ReadAtRfc = elib_dt:to_rfc3339(ReadAt),
    Results = [msg_read_ds:save_read(Id, ToId, CurrentUid, ToDid, ReadAtRfc) || Id <- MsgIds],
    case [R || R <- Results, R =/= ok] of
        [] ->
            %% V3-24 G-4：企业托管行已读事件（按 origin 归属解析，Human 消息
            %% 零外发；独立小事务，失败只留痕不阻断已读主链）。
            enterprise_webhook_logic:emit_read_for(MsgIds),
            % 【T18/MSG-P1-6】已读状态同步给阅读者自己的其他设备（多端未读数一致）。
            % save 落 msg_s2c：离线设备按 per-device 送达语义（T03）重连后仍可拉到；
            % 阅读设备自身也会收到并 ACK（客户端按已读状态幂等忽略），单设备用户
            % 全端 ACK 后该行随即被清理。新增 S2C action，旧客户端按未知 action 忽略。
            ReadSyncPayload = #{
                % msg_id 保留单值形态兼容旧消费者
                <<"msg_id">> => MsgId,
                <<"msg_ids">> => MsgIds,
                <<"peer">> => To,
                <<"read_at">> => ReadAt
            },
            case
                msg_s2c_ds:send(
                    0, [CurrentUid], <<"message_read_sync">>, <<>>, null, ReadSyncPayload, save
                )
            of
                {error, _} ->
                    {reply, message_ds:assemble_s2c(MsgId, <<"internal_error">>, To)};
                ok ->
                    % 构建已读回执消息（v2.0 格式）；msg_ids 必须回带——
                    % 发送方客户端按 payload.msg_ids 标记 seen
                    ReadPayload = #{
                        <<"read_at">> => ReadAt,
                        <<"msg_ids">> => MsgIds
                    },

                    ReadAckMsg = #{
                        <<"id">> => MsgId,
                        <<"type">> => <<"C2C">>,
                        <<"from">> => From,
                        <<"to">> => To,
                        <<"msg_type">> => <<"custom">>,
                        <<"action">> => <<"message_read_ack">>,
                        <<"payload">> => ReadPayload,
                        <<"server_ts">> => NowMs
                    },

                    % 构建发送给发送者的已读通知
                    ReadNotifyMsg = #{
                        <<"id">> => MsgId,
                        <<"type">> => <<"C2C">>,
                        % 发送者
                        <<"from">> => From,
                        % 发送给发送者
                        <<"to">> => From,
                        <<"msg_type">> => <<"custom">>,
                        <<"action">> => <<"message_read">>,
                        <<"payload">> => ReadPayload,
                        <<"server_ts">> => NowMs
                    },

                    % 判断发送者是否在线
                    case user_logic:is_online(ToId) of
                        true ->
                            % 在线：直接发送已读通知
                            case
                                msg_operation_ds:register_read_notice(
                                    MsgId, CurrentUid, ToId, ReadPayload
                                )
                            of
                                ok ->
                                    imboy_message_helper:encode_and_send(
                                        ToId, MsgId, ReadNotifyMsg, <<"c2c">>
                                    ),
                                    {reply, ReadAckMsg};
                                {error, _} ->
                                    {reply,
                                        message_ds:assemble_s2c(MsgId, <<"internal_error">>, To)}
                            end;
                        false ->
                            % 离线：逐条存储离线已读通知
                            %（原实现只存顶层回执 id；另删除无用的 jsone:encode 死计算）
                            _ = [
                                msg_c2c_ds:read_offline_msg(
                                    Id, ToId, CurrentUid, ReadAtRfc, <<"message_read">>
                                )
                             || Id <- MsgIds
                            ],
                            {reply, ReadAckMsg}
                    end
            end;
        [Reason | _] ->
            ok = ?ERROR_LOG(
                "[C2C_READ_FAILED] MsgIds=~p, FromUid=~p, ToUid=~p, Reason=~p~n",
                [MsgIds, CurrentUid, ToId, Reason]
            ),
            ErrorMsg = message_ds:assemble_s2c(MsgId, <<"internal_error">>, To),
            {reply, ErrorMsg}
    end.

%% @doc 客户端确认已读回执
%% 发送者确认收到已读回执
%% @param MsgId 消息ID
%% @param CurrentUid 当前用户ID（发送者）
%% @param Data 消息数据
%% @return ok
-spec c2c_read_ack(binary(), integer(), Data :: map()) -> ok.
c2c_read_ack(MsgId, CurrentUid, Data) ->
    Payload = maps:get(<<"payload">>, Data),
    ReadAt = maps:get(<<"read_at">>, Payload),
    ok = ?DEBUG_LOG([<<"c2c_read_ack">>, MsgId, CurrentUid, ReadAt]),
    % 已读状态已在 c2c_read/3 中持久化，这里只做回执送达确认，不重复写库。
    ok.

%% @doc 输入状态（typing）转发：fire-and-forget
%% 好友且在线 → 直发（encode_and_send，不落库不重试不回执）；
%% 离线/非好友 → 静默丢弃（typing 是瞬态信号，无补投语义）。
%% 此前该 action 无路由：客户端 JSON 形态被 route_action 判 unknown、
%% 0x25 二进制形态被 v2 分派回 unsupported_frame_type，typing 从未生效。
-spec c2c_input(binary(), integer(), map()) -> ok.
c2c_input(MsgId, CurrentUid, Data) ->
    To = maps:get(<<"to">>, Data, <<>>),
    ToId = ec_cnv:to_integer(To),
    case typing_coalesce_gate(CurrentUid, ToId, Data) of
        pass ->
            IsFriend = ToId > 0 andalso friend_ds:is_friend(ToId, CurrentUid),
            case IsFriend andalso user_logic:is_online(ToId) of
                true when ToId > 0 ->
                    Msg = Data#{
                        <<"from">> => ec_cnv:to_binary(CurrentUid),
                        <<"server_ts">> => elib_dt:millisecond()
                    },
                    imboy_message_helper:encode_and_send(ToId, MsgId, Msg, [0], []),
                    ok;
                false ->
                    ok
            end;
        drop ->
            ok
    end.

%% ===================================================================
%% Typing relay coalesce contract (PG30-ACTIONS-24H residual #3)
%% ===================================================================

%% Parameterized coalescing for the pure in-memory typing relay. The relay is
%% an enhancement signal: every gate failure degrades to the legacy direct
%% pass-through (fail-open), never to an error.
%%
%% Config: {imboy, typing_relay_coalesce, #{
%%     min_interval_ms => 1000,  %% per-(from,to) minimum forwarding interval;
%%                               %% a second input inside the window is dropped.
%%                               %% 0 = pass-through (legacy behavior).
%%     event_ttl_ms => 5000      %% an input whose client-provided <<"ts">> is
%%                               %% older than now - ttl is dropped (stale
%%                               %% retry-storm protection). 0 = unchecked.
%% }}
typing_coalesce_gate(FromUid, ToId, Data) ->
    #{min_interval_ms := MinIntervalMs, event_ttl_ms := EventTtlMs} =
        application:get_env(
            imboy,
            typing_relay_coalesce,
            #{min_interval_ms => 1000, event_ttl_ms => 5000}
        ),
    Now = elib_dt:millisecond(),
    case stale_client_timestamp(maps:get(<<"ts">>, Data, undefined), Now, EventTtlMs) of
        drop ->
            drop;
        pass ->
            coalesce_window(FromUid, ToId, Now, MinIntervalMs)
    end.

stale_client_timestamp(_Ts, _Now, Ttl) when Ttl =< 0 ->
    pass;
stale_client_timestamp(Ts, Now, Ttl) when is_integer(Ts), Ts > 0 ->
    case Now - Ts > Ttl of
        true -> drop;
        false -> pass
    end;
stale_client_timestamp(_, _, _) ->
    pass.

%% Node-local window table (set, public, per (FromUid,ToId) last forwarded ms).
%% Multi-node deployments coalesce per node — acceptable for a signal this
%% lossy; no external dependency, atomic on the ETS insert.
coalesce_window(_FromUid, _ToId, _Now, MinIntervalMs) when MinIntervalMs =< 0 ->
    pass;
coalesce_window(FromUid, ToId, Now, MinIntervalMs) ->
    Tab = ensure_coalesce_table(),
    Key = {FromUid, ToId},
    case ets:lookup(Tab, Key) of
        [{Key, LastMs}] when Now - LastMs < MinIntervalMs ->
            drop;
        _ ->
            true = ets:insert(Tab, {Key, Now}),
            pass
    end.

ensure_coalesce_table() ->
    case ets:whereis(typing_coalesce_window) of
        undefined ->
            ets:new(typing_coalesce_window, [
                named_table, set, public, {read_concurrency, false}
            ]);
        Tab ->
            Tab
    end.

%% ===================================================================
%% Internal Function Definitions
%% ===================================================================

reply_reference(Data, MsgType, Payload) ->
    case maps:get(<<"reply_to">>, Data, undefined) of
        undefined when MsgType =:= <<"quote">> ->
            legacy_quote_reference(Payload);
        undefined ->
            none;
        #{<<"msg_id">> := Id} when is_binary(Id), byte_size(Id) > 0, byte_size(Id) =< 50 ->
            {ok, Id};
        _ ->
            invalid
    end.

legacy_quote_reference(#{<<"quote_msg">> := #{<<"id">> := Id}}) when
    is_binary(Id), byte_size(Id) > 0, byte_size(Id) =< 50
->
    {ok, Id};
legacy_quote_reference(Bin) when is_binary(Bin) ->
    case jsone:try_decode(Bin, [{object_format, map}]) of
        {ok, Payload, <<>>} when is_map(Payload) -> legacy_quote_reference(Payload);
        _ -> none
    end;
legacy_quote_reference(_Payload) ->
    none.

reply_snippet(Source) ->
    case maps:get(<<"e2ee">>, Source, null) of
        Value when Value =:= null; Value =:= undefined; Value =:= <<>> ->
            extract_snippet_plain(Source);
        _ ->
            <<"[encrypted]"/utf8>>
    end.

%% @doc 从消息数据中提取引用回复信息
%% @param Data 消息数据
%% @return {ReplyToMsgId, ReplyToFromId, ReplySnippet}
-spec extract_reply_info(map()) -> {binary(), integer(), binary()}.
extract_reply_info(Data) ->
    case maps:get(<<"reply_to">>, Data, undefined) of
        undefined ->
            {<<>>, 0, <<>>};
        ReplyTo when is_map(ReplyTo) ->
            ReplyToMsgId = maps:get(<<"msg_id">>, ReplyTo, <<>>),
            ReplyToFromIdBin = maps:get(<<"from_id">>, ReplyTo, <<>>),
            ReplyToFromId = ec_cnv:to_integer(ReplyToFromIdBin),

            % 从被引用的消息中提取摘要
            ReplySnippet =
                case ReplyToMsgId of
                    <<>> ->
                        <<>>;
                    _ ->
                        case msg_c2c_ds:find_msg_by_id(ReplyToMsgId) of
                            {ok, OriginalMsg} ->
                                reply_snippet(OriginalMsg);
                            _ ->
                                <<>>
                        end
                end,
            {ReplyToMsgId, ReplyToFromId, ReplySnippet};
        _ ->
            {<<>>, 0, <<>>}
    end.

%% Only plain messages can contribute a server-side quote preview.
extract_snippet_plain(OriginalMsg) ->
    Payload = maps:get(<<"payload">>, OriginalMsg, <<>>),
    Content =
        try jsone:decode(Payload) of
            PayloadMap when is_map(PayloadMap) ->
                maps:get(<<"content">>, PayloadMap, maps:get(<<"text">>, PayloadMap, <<>>));
            Plain when is_binary(Plain) -> Plain;
            _ ->
                <<>>
        catch
            _:_ -> Payload
        end,
    case is_binary(Content) andalso unicode:characters_to_list(Content) of
        Chars when is_list(Chars) ->
            {Prefix, Rest} = lists:split(min(length(Chars), 50), Chars),
            unicode:characters_to_binary(
                case Rest of
                    [] -> Prefix;
                    _ -> Prefix ++ "..."
                end
            );
        _ ->
            <<>>
    end.
