-module(msg_c2c_message_actions).
%% Single-chat message edit and revoke lifecycle; C2C send and delivery remain in msg_c2c_logic.
-export([c2c_revoke/3, c2c_revoke_ack/3, c2c_edit/3, c2c_edit_ack/3]).
-export([trusted_window_decision/2]).
-ifdef(TEST).
-export([trusted_window_decision/3]).
-endif.

-include("chat.hrl").
-include("log.hrl").
-include("error_code.hrl").

-dialyzer({nowarn_function, [c2c_revoke/3]}).

% 2分钟
-define(REVOKE_TIMEOUT_MS, 120000).

%% 客户端撤回消息 for c2c
-spec c2c_revoke(binary(), integer(), Data :: map()) -> ok | {reply, Msg :: map()}.
c2c_revoke(MsgId, CurrentUid, Data) ->
    To = maps:get(<<"to">>, Data),
    From = maps:get(<<"from">>, Data),
    OriginalMsgId =
        case encrypted_edit_target(Data) of
            {ok, EncryptedOriginalMsgId} ->
                EncryptedOriginalMsgId;
            error ->
                case maps:get(<<"payload">>, Data, #{}) of
                    Payload when is_map(Payload) -> maps:get(<<"original_msg_id">>, Payload, <<>>);
                    _ -> <<>>
                end
        end,
    ToId = ec_cnv:to_integer(To),
    FromId = ec_cnv:to_integer(From),
    % ?DEBUG_LOG([From, To, ToId, CurrentUid, Data]),

    %% 【权限验证】只能撤销自己发送的消息
    case CurrentUid =:= FromId of
        true ->
            Replay = msg_c2c_ds:replay_action(
                MsgId, OriginalMsgId, CurrentUid, ToId, <<"revoke">>, <<>>
            ),
            case replay_or_target(Replay, OriginalMsgId, CurrentUid, ToId) of
                {committed, CommittedRevoke} ->
                    Reply = action_reply_envelope(
                        MsgId, From, To, <<"message_revoke_ack">>, <<"custom">>
                    ),
                    reply_committed_action(
                        duplicate, Reply, CommittedRevoke, ToId, <<"revoked_at">>
                    );
                {ok, MsgData} ->
                    %% 【新增】检查消息撤回时间限制
                    %% 用 CurrentUid（鉴权得到）而非客户端自报的 FromId 做归属比对，
                    %% 消除"影子信任"：即便未来误删了外层等值校验，这里仍然安全
                    case MsgData of
                        #{<<"from_id">> := CurrentUid, <<"to_id">> := ToId} ->
                            %% R04（IMBOY-TIMEZONE-REPAIR-V1）：撤回窗口改用可信时间
                            %% 基准——首次服务端接受时间 accepted_at（D04）vs 服务端
                            %% 当前时刻；旧行 accepted_at NULL 由 resolve_accepted_ms
                            %% 回退 server_ts/created_at（低可信）。客户端 created_at
                            %% 任意取值（设备快慢/时区/重试重发）不再影响允许时长。
                            %% 全部时间源缺失/非法时明确拒绝（fail-closed），不再
                            %% 静默放行。
                            case trusted_window_decision(MsgData, ?REVOKE_TIMEOUT_MS) of
                                {expired, NowMs} ->
                                    % 超过撤回时间限制
                                    ErrorMsg = #{
                                        <<"id">> => MsgId,
                                        <<"type">> => <<"C2C">>,
                                        <<"from">> => From,
                                        <<"to">> => To,
                                        <<"msg_type">> => <<"custom">>,
                                        <<"action">> => <<"message_revoke_error">>,
                                        <<"payload">> => #{
                                            <<"content">> => <<>>,
                                            <<"original_msg_id">> => OriginalMsgId,
                                            <<"error">> => <<"超过撤回时间限制(2分钟)"/utf8>>,
                                            <<"code">> => ?ERR_REVOKE_TIMEOUT
                                        },
                                        <<"server_ts">> => NowMs
                                    },
                                    {reply, ErrorMsg};
                                {no_time_source, NowMs} ->
                                    % R04 fail-closed：accepted_at 与低可信回退全部
                                    % 缺失/非法——明确拒绝，不静默放行
                                    ErrorMsg = #{
                                        <<"id">> => MsgId,
                                        <<"type">> => <<"C2C">>,
                                        <<"from">> => From,
                                        <<"to">> => To,
                                        <<"msg_type">> => <<"custom">>,
                                        <<"action">> => <<"message_revoke_error">>,
                                        <<"payload">> => #{
                                            <<"content">> => <<>>,
                                            <<"original_msg_id">> => OriginalMsgId,
                                            <<"error">> =>
                                                <<"消息时间信息缺失，无法校验撤回时限"/utf8>>,
                                            <<"code">> => ?ERR_MSG_TIME_SOURCE_MISSING
                                        },
                                        <<"server_ts">> => NowMs
                                    },
                                    {reply, ErrorMsg};
                                ok ->
                                    % 未超过时间限制，继续原有逻辑
                                    NowMs = elib_dt:millisecond(),

                                    % 构建撤销确认消息（v2.0 格式）
                                    %% msg_type 和 action 在顶层，不在 payload 中
                                    RevokePayload = #{
                                        <<"content">> => <<>>,
                                        <<"original_msg_id">> => OriginalMsgId,
                                        <<"revoked_at">> => NowMs
                                    },

                                    RevokeMsg = #{
                                        <<"id">> => MsgId,
                                        <<"type">> => <<"C2C">>,
                                        <<"from">> => From,
                                        <<"to">> => To,
                                        <<"msg_type">> => <<"custom">>,
                                        <<"action">> => <<"message_revoke_ack">>,
                                        <<"payload">> => RevokePayload,
                                        <<"server_ts">> => NowMs
                                    },

                                    % 判断对方是否在线
                                    case user_logic:is_online(ToId) of
                                        true ->
                                            case
                                                msg_c2c_ds:commit_action(
                                                    MsgId,
                                                    OriginalMsgId,
                                                    CurrentUid,
                                                    ToId,
                                                    <<"revoke">>,
                                                    ?REVOKE_TIMEOUT_MS,
                                                    <<>>
                                                )
                                            of
                                                {ok, Disposition, Committed} ->
                                                    case Disposition of
                                                        new ->
                                                            cancel_revoke_delivery_timers(
                                                                ToId, OriginalMsgId
                                                            );
                                                        duplicate ->
                                                            ok
                                                    end,
                                                    reply_committed_action(
                                                        Disposition,
                                                        RevokeMsg,
                                                        Committed,
                                                        ToId,
                                                        <<"revoked_at">>
                                                    );
                                                {error, Reason} ->
                                                    reply_action_commit_error(Reason, RevokeMsg)
                                            end;
                                        % 对端离线处理
                                        false ->
                                            case
                                                msg_c2c_ds:commit_offline_revoke(
                                                    MsgId,
                                                    OriginalMsgId,
                                                    CurrentUid,
                                                    ToId,
                                                    ?REVOKE_TIMEOUT_MS
                                                )
                                            of
                                                {ok, Disposition, Committed} ->
                                                    case Disposition of
                                                        new ->
                                                            cancel_revoke_delivery_timers(
                                                                ToId, OriginalMsgId
                                                            );
                                                        duplicate ->
                                                            ok
                                                    end,
                                                    {reply,
                                                        committed_reply(
                                                            RevokeMsg, Committed, <<"revoked_at">>
                                                        )};
                                                {error, Reason} ->
                                                    reply_action_commit_error(Reason, RevokeMsg)
                                            end
                                    end
                            end;
                        _ ->
                            %% 消息不属于当前用户
                            ErrorMsg = message_ds:assemble_s2c(MsgId, <<"permission_denied">>, To),
                            {reply, ErrorMsg}
                    end;
                {error, not_found} ->
                    %% 消息不存在或格式错误
                    ErrorMsg = message_ds:assemble_s2c(MsgId, <<"msg_not_found">>, To),
                    {reply, ErrorMsg};
                {error, _} ->
                    {reply, message_ds:assemble_s2c(MsgId, <<"internal_error">>, To)}
            end;
        false ->
            % 权限不足，返回错误
            ErrorMsg = message_ds:assemble_s2c(MsgId, <<"permission_denied">>, To),
            {reply, ErrorMsg}
    end.
%% 客户端撤回消息确认 for c2c
-spec c2c_revoke_ack(binary(), integer(), Data :: map()) -> ok.
c2c_revoke_ack(MsgId, CurrentUid, #{
    <<"payload">> := #{<<"original_msg_id">> := OriginalMsgId} = Payload
}) when is_binary(OriginalMsgId), OriginalMsgId =/= <<>> ->
    AckPayload = Payload#{
        <<"action">> => <<"message_revoke_ack">>,
        <<"ack_msg_id">> => MsgId,
        <<"ack_uid">> => CurrentUid,
        <<"ack_at">> => elib_dt:millisecond()
    },
    case
        msg_c2c_ds:consume_action(
            MsgId, OriginalMsgId, CurrentUid, <<"revoke">>, null, AckPayload
        )
    of
        ok ->
            ok = ?DEBUG_LOG([MsgId, CurrentUid, OriginalMsgId]),
            ok;
        {error, Reason} ->
            _ = ?WARN_LOG(
                {unaccepted_action_ack_dropped, revoke, MsgId, CurrentUid, OriginalMsgId, Reason}
            ),
            ok
    end;
c2c_revoke_ack(_MsgId, _CurrentUid, _Data) ->
    ok.

%% 客户端编辑消息 for c2c
-spec c2c_edit(binary(), integer(), Data :: map()) -> ok | {reply, Msg :: map()}.
c2c_edit(MsgId, CurrentUid, Data) ->
    To = maps:get(<<"to">>, Data),
    From = maps:get(<<"from">>, Data),
    %% E2EE 编辑的 payload 是密文，不得按 map 解析；编辑目标只从
    %% 已认证的可见 e2ee.edit_of 读取。明文协议继续从 payload 兼容读取。
    Payload = maps:get(<<"payload">>, Data, #{}),
    OriginalMsgId =
        case encrypted_edit_target(Data) of
            {ok, EncryptedOriginalMsgId} -> EncryptedOriginalMsgId;
            error when is_map(Payload) -> maps:get(<<"original_msg_id">>, Payload, <<>>);
            error -> <<>>
        end,
    FromId = ec_cnv:to_integer(From),

    % 验证权限：只能编辑自己发送的消息
    case CurrentUid =:= FromId of
        true ->
            %% 【新增】编辑时间窗校验（MIRROR c2c_revoke 的查找与时限路径）
            Recipient = ec_cnv:to_integer(To),
            case edit_replay_or_window(MsgId, OriginalMsgId, CurrentUid, Recipient, Data) of
                {committed, Committed} ->
                    Reply = action_reply_envelope(
                        MsgId, From, To, <<"message_edit_ack">>, <<"text">>
                    ),
                    reply_committed_action(duplicate, Reply, Committed, Recipient, <<"edited_at">>);
                ok ->
                    do_c2c_edit(MsgId, CurrentUid, Data);
                {expired, NowMs} ->
                    ErrorMsg = #{
                        <<"id">> => MsgId,
                        <<"type">> => <<"C2C">>,
                        <<"from">> => From,
                        <<"to">> => To,
                        <<"msg_type">> => <<"custom">>,
                        <<"action">> => <<"message_edit_error">>,
                        <<"payload">> => #{
                            <<"content">> => <<>>,
                            <<"original_msg_id">> => OriginalMsgId,
                            <<"error">> => <<"超过编辑时间限制"/utf8>>,
                            <<"code">> => ?ERR_REVOKE_TIMEOUT
                        },
                        <<"server_ts">> => NowMs
                    },
                    {reply, ErrorMsg};
                %% R04 fail-closed：accepted_at 与低可信回退全部缺失/非法——
                %% 明确拒绝，不静默放行
                {no_time_source, NowMs} ->
                    ErrorMsg = #{
                        <<"id">> => MsgId,
                        <<"type">> => <<"C2C">>,
                        <<"from">> => From,
                        <<"to">> => To,
                        <<"msg_type">> => <<"custom">>,
                        <<"action">> => <<"message_edit_error">>,
                        <<"payload">> => #{
                            <<"content">> => <<>>,
                            <<"original_msg_id">> => OriginalMsgId,
                            <<"error">> => <<"消息时间信息缺失，无法校验编辑时限"/utf8>>,
                            <<"code">> => ?ERR_MSG_TIME_SOURCE_MISSING
                        },
                        <<"server_ts">> => NowMs
                    },
                    {reply, ErrorMsg};
                permission_denied ->
                    {reply, message_ds:assemble_s2c(MsgId, <<"permission_denied">>, To)};
                not_found ->
                    {reply, message_ds:assemble_s2c(MsgId, <<"msg_not_found">>, To)};
                {error, _} ->
                    {reply, message_ds:assemble_s2c(MsgId, <<"internal_error">>, To)}
            end;
        false ->
            % 权限不足，返回错误
            ErrorMsg = message_ds:assemble_s2c(MsgId, <<"permission_denied">>, To),
            {reply, ErrorMsg}
    end.

edit_replay_or_window(MsgId, Original, Actor, Peer, Data) ->
    case encrypted_edit_target(Data) of
        {ok, _} ->
            c2c_edit_window_check(Original, Actor, Peer);
        error ->
            Content =
                case maps:get(<<"payload">>, Data, #{}) of
                    Body when is_map(Body) -> maps:get(<<"content">>, Body, undefined);
                    _ -> undefined
                end,
            case msg_c2c_ds:replay_action(MsgId, Original, Actor, Peer, <<"edit">>, Content) of
                {ok, Payload} -> {committed, Payload};
                {error, not_found} -> c2c_edit_window_check(Original, Actor, Peer);
                {error, _} = Error -> Error
            end
    end.

replay_or_target({ok, Payload}, _Original, _Actor, _Peer) ->
    {committed, Payload};
replay_or_target({error, not_found}, Original, Actor, Peer) ->
    find_action_target(Original, Actor, Peer);
replay_or_target({error, _} = Error, _Original, _Actor, _Peer) ->
    Error.

%% A pending message may precede archive materialization. Once delivered,
%% the archive remains available after the delivery row has been reclaimed.
-spec find_action_target(binary(), integer(), integer()) -> {ok, map()} | {error, term()}.
find_action_target(MsgId, ActorUid, PeerUid) ->
    case msg_c2c_ds:find_msg_by_id(MsgId) of
        {error, not_found} ->
            case msg_store_ds:find_staged(<<"c2c">>, MsgId) of
                {error, not_found} ->
                    msg_archive_ds:find_c2c_action_target(MsgId, ActorUid, PeerUid);
                StagingResult ->
                    check_action_target_expiry(StagingResult)
            end;
        DeliveryResult ->
            check_action_target_expiry(DeliveryResult)
    end.

check_action_target_expiry({ok, #{<<"expire_at">> := ExpiresAt}} = Result) when
    ExpiresAt =/= null
->
    Now = elib_dt:millisecond(),
    case elib_dt:rfc3339_to(ExpiresAt) of
        ExpiresMs when is_integer(ExpiresMs), ExpiresMs > Now -> Result;
        _ -> {error, not_found}
    end;
check_action_target_expiry(Result) ->
    Result.

%% @private c2c_edit 通过权限与时间窗校验后的原编辑逻辑
-spec do_c2c_edit(binary(), integer(), map()) -> ok | {reply, Msg :: map()}.
do_c2c_edit(MsgId, CurrentUid, Data) ->
    case encrypted_edit_target(Data) of
        {ok, OriginalMsgId} ->
            do_c2c_encrypted_edit(MsgId, CurrentUid, Data, OriginalMsgId);
        error ->
            do_c2c_edit_plain(MsgId, CurrentUid, Data)
    end.

%% @private 兼容既有明文编辑协议；E2EE 编辑走透明转发分支，服务端不解密正文。
-spec do_c2c_edit_plain(binary(), integer(), map()) -> ok | {reply, Msg :: map()}.
do_c2c_edit_plain(MsgId, CurrentUid, Data) ->
    To = maps:get(<<"to">>, Data),
    From = maps:get(<<"from">>, Data),
    Payload = maps:get(<<"payload">>, Data),
    OriginalMsgId = maps:get(<<"original_msg_id">>, Payload, <<>>),
    NewContent = maps:get(<<"content">>, Payload),
    MsgType = plaintext_edit_msg_type(Data),
    E2EE = maps:get(<<"e2ee">>, Data, null),
    ToId = ec_cnv:to_integer(To),
    %% 安全审计 P2-1：Data 含明文消息体，已注释。默认日志级别已改为 info。
    % ok = ?DEBUG_LOG([From, To, ToId, CurrentUid, Data]),
    NowMS = elib_dt:millisecond(),

    % 构建编辑确认消息（v2.0 格式）
    %% msg_type 和 action 提升到顶层
    EditPayload = #{
        <<"content">> => NewContent,
        <<"original_msg_id">> => OriginalMsgId,
        <<"edited_at">> => NowMS
    },

    EditMsg = #{
        <<"id">> => MsgId,
        <<"type">> => <<"C2C">>,
        <<"from">> => From,
        <<"to">> => To,
        <<"msg_type">> => MsgType,
        <<"action">> => <<"message_edit_ack">>,
        <<"payload">> => EditPayload,
        <<"server_ts">> => NowMS
    },

    EditPayloadJson = imboy_message_helper:encode_json(EditPayload),
    %% 透明 AI 豁免与发送链同源：对端是 agent 时放行明文编辑。
    case
        msg_c2c_logic:validate_agent_peer_c2c_write(
            ToId, MsgType, <<"message_edit">>, E2EE, EditPayloadJson
        )
    of
        ok ->
            case
                msg_c2c_ds:commit_action(
                    MsgId,
                    OriginalMsgId,
                    CurrentUid,
                    ToId,
                    <<"edit">>,
                    msg_edit_window_ms(),
                    edit_receipt_content(NewContent, MsgType)
                )
            of
                {ok, Disposition, Committed} ->
                    Reply = committed_reply(EditMsg, Committed, <<"edited_at">>),
                    case Disposition =:= new andalso user_logic:is_online(ToId) of
                        true -> imboy_message_helper:encode_and_send(ToId, MsgId, Reply, <<"c2s">>);
                        false -> ok
                    end,
                    {reply, Reply};
                {error, revoked} ->
                    {reply, revoked_edit_error_reply(MsgId, From, To, OriginalMsgId, NowMS)};
                {error, Reason} ->
                    reply_action_commit_error(Reason, EditMsg)
            end;
        {error, Reason} ->
            policy_violation_reply(MsgId, Reason)
    end.

%% v2.0 reads the top-level type first. Legacy plaintext envelopes carry it in payload.
plaintext_edit_msg_type(Data) ->
    Payload = maps:get(<<"payload">>, Data, #{}),
    maps:get(<<"msg_type">>, Data, maps:get(<<"msg_type">>, Payload, <<"text">>)).

%% The binary form is the established text edit receipt input.
edit_receipt_content(Content, <<"text">>) ->
    Content;
edit_receipt_content(Content, MsgType) ->
    {Content, MsgType}.

action_reply_envelope(Id, From, To, Action, MsgType) ->
    #{
        <<"id">> => Id,
        <<"type">> => <<"C2C">>,
        <<"from">> => From,
        <<"to">> => To,
        <<"action">> => Action,
        <<"msg_type">> => MsgType
    }.

reply_committed_action(Disposition, #{<<"id">> := Id} = Msg, Committed, ToId, TimeKey) ->
    Reply = committed_reply(Msg, Committed, TimeKey),
    case Disposition of
        new -> imboy_message_helper:encode_and_send(ToId, Id, Reply, <<"c2s">>);
        duplicate -> ok
    end,
    {reply, Reply}.

committed_reply(Msg, #{ack_msg_type := MsgType} = Committed, TimeKey) ->
    committed_reply(Msg#{<<"msg_type">> => MsgType}, maps:remove(ack_msg_type, Committed), TimeKey);
committed_reply(Msg, Committed, TimeKey) ->
    Msg#{
        <<"payload">> => maps:remove(<<"action">>, Committed),
        <<"server_ts">> => maps:get(TimeKey, Committed)
    }.

reply_action_commit_error(not_found, #{<<"id">> := Id, <<"to">> := To}) ->
    {reply, message_ds:assemble_s2c(Id, <<"msg_not_found">>, To)};
reply_action_commit_error(encrypted_target, #{<<"id">> := Id}) ->
    policy_violation_reply(Id, <<"encrypted_message_required">>);
reply_action_commit_error(Reason, #{<<"id">> := Id, <<"to">> := To} = Msg) ->
    case Reason of
        {expired, Now} ->
            {reply, commit_action_error_message(Msg, <<"超过操作时间限制"/utf8>>, Now)};
        conflict ->
            {reply, commit_action_error_message(Msg, <<"操作请求冲突"/utf8>>, elib_dt:millisecond())};
        stale ->
            {reply, commit_action_error_message(Msg, <<"已有更新的操作"/utf8>>, elib_dt:millisecond())};
        _ ->
            {reply, message_ds:assemble_s2c(Id, <<"internal_error">>, To)}
    end.

commit_action_error_message(Msg, Text, Now) ->
    Action =
        case maps:get(<<"action">>, Msg) of
            <<"message_edit_ack">> -> <<"message_edit_error">>;
            <<"message_revoke_ack">> -> <<"message_revoke_error">>
        end,
    Body = maps:get(<<"payload">>, Msg),
    Msg#{
        <<"action">> => Action,
        <<"msg_type">> => <<"custom">>,
        <<"payload">> => #{
            <<"original_msg_id">> => maps:get(<<"original_msg_id">>, Body),
            <<"content">> => <<>>,
            <<"code">> => ?ERR_REVOKE_TIMEOUT,
            <<"error">> => Text
        },
        <<"server_ts">> => Now
    }.

%% @private E2EE 编辑：服务端只验证 edit_of 的归属/时间窗并原样转发密文。
-spec do_c2c_encrypted_edit(binary(), integer(), map(), binary()) -> ok | {reply, Msg :: map()}.
do_c2c_encrypted_edit(MsgId, CurrentUid, Data, OriginalMsgId) ->
    To = maps:get(<<"to">>, Data),
    From = maps:get(<<"from">>, Data),
    MsgType = maps:get(<<"msg_type">>, Data, <<"text">>),
    E2EE = maps:get(<<"e2ee">>, Data, null),
    Payload = maps:get(<<"payload">>, Data, <<>>),
    PayloadBin = encrypted_payload_binary(Payload),
    ToId = ec_cnv:to_integer(To),
    NowTs = elib_dt:now(),
    NowMS = elib_dt:millisecond(),
    case
        imboy_policy:validate_message_write(
            <<"C2C">>, MsgType, <<"message_edit">>, E2EE, PayloadBin
        )
    of
        ok ->
            EditMsg = message_ds:with_sender_device(
                #{
                    <<"id">> => MsgId,
                    <<"type">> => <<"C2C">>,
                    <<"from">> => From,
                    <<"to">> => To,
                    <<"msg_type">> => MsgType,
                    %% 保持 message_edit，与 PFv3 protected_header.action 一致。
                    <<"action">> => <<"message_edit">>,
                    <<"e2ee">> => E2EE,
                    <<"payload">> => Payload,
                    <<"server_ts">> => NowMS
                },
                Data
            ),
            case user_logic:is_online(ToId) of
                true ->
                    case
                        persist_edit_action_accept(OriginalMsgId, MsgId, CurrentUid, ToId, Payload)
                    of
                        ok ->
                            imboy_message_helper:encode_and_send(
                                ToId, MsgId, EditMsg, <<"c2s">>
                            ),
                            {reply, EditMsg};
                        %% BE-04：撤回终态后受理被拒 = 显式冲突，非内部错误
                        {error, revoked} ->
                            {reply,
                                revoked_edit_error_reply(MsgId, From, To, OriginalMsgId, NowMS)};
                        {error, _} ->
                            {reply, message_ds:assemble_s2c(MsgId, <<"internal_error">>, To)}
                    end;
                false ->
                    case
                        msg_c2c_ds:write_msg_if_absent_with_sender(
                            NowTs,
                            MsgId,
                            PayloadBin,
                            CurrentUid,
                            ToId,
                            NowTs,
                            MsgType,
                            E2EE,
                            maps:get(<<"sender_did">>, Data, <<>>)
                        )
                    of
                        ok ->
                            case
                                persist_edit_action_accept(
                                    OriginalMsgId, MsgId, CurrentUid, ToId, Payload
                                )
                            of
                                ok ->
                                    {reply, EditMsg};
                                %% BE-04：撤回终态后受理被拒 = 显式冲突，非内部错误
                                {error, revoked} ->
                                    {reply,
                                        revoked_edit_error_reply(
                                            MsgId, From, To, OriginalMsgId, NowMS
                                        )};
                                {error, _} ->
                                    {reply,
                                        message_ds:assemble_s2c(
                                            MsgId, <<"internal_error">>, To
                                        )}
                            end;
                        {error, _} ->
                            {reply, message_ds:assemble_s2c(MsgId, <<"internal_error">>, To)}
                    end
            end;
        {error, Reason} ->
            policy_violation_reply(MsgId, Reason)
    end.

%% @private 仅从认证后的 E2EE 元数据读取编辑目标；正文永远不在服务端解析。
-spec encrypted_edit_target(map()) -> {ok, binary()} | error.
encrypted_edit_target(Data) ->
    E2EE = maps:get(<<"e2ee">>, Data, null),
    case E2EE of
        #{<<"edit_of">> := OriginalMsgId} when is_binary(OriginalMsgId), OriginalMsgId =/= <<>> ->
            {ok, OriginalMsgId};
        _ ->
            error
    end.

-spec encrypted_payload_binary(term()) -> binary().
encrypted_payload_binary(Payload) when is_binary(Payload) ->
    Payload;
encrypted_payload_binary(Payload) when is_map(Payload) ->
    jsone:encode(Payload, [native_utf8]);
encrypted_payload_binary(_) ->
    <<>>.

%% @private 编辑时间窗校验：查原消息，核对归属并检查是否超窗。
%% R04（IMBOY-TIMEZONE-REPAIR-V1）：窗口基准改为可信接受时间 accepted_at
%% （旧行 NULL 回退 server_ts/created_at 低可信）；全部时间源缺失/非法返回
%% {no_time_source, NowMs} 由调用方明确拒绝（fail-closed）。
-spec c2c_edit_window_check(binary(), integer(), integer()) ->
    ok
    | {expired, integer()}
    | {no_time_source, integer()}
    | permission_denied
    | not_found
    | {error, term()}.
c2c_edit_window_check(OriginalMsgId, CurrentUid, Recipient) ->
    case find_action_target(OriginalMsgId, CurrentUid, Recipient) of
        {ok, #{<<"from_id">> := CurrentUid, <<"to_id">> := Recipient} = MsgData} ->
            trusted_window_decision(MsgData, msg_edit_window_ms());
        {ok, _} ->
            permission_denied;
        {error, not_found} ->
            not_found;
        {error, _} = Error ->
            Error
    end.

%% @private R04（IMBOY-TIMEZONE-REPAIR-V1）：可信时间窗决策。
%% 基准 = 首次服务端接受时间（accepted_at，trusted；旧行 NULL 时
%% resolve_accepted_ms 回退 server_ts/created_at，low_trust），比较对象 =
%% 服务端当前时刻（elib_dt:millisecond()）。边界语义保持现状：差值**大于**
%% 窗口才超时（== 窗口仍在窗内）。WindowMs =< 0 表示不限时（现有语义）。
%% 全部时间源缺失/非法 → {no_time_source, NowMs}（fail-closed，调用方拒绝）。
-spec trusted_window_decision(map(), integer()) ->
    ok | {expired, integer()} | {no_time_source, integer()}.
trusted_window_decision(MsgData, WindowMs) when WindowMs > 0 ->
    trusted_window_decision(MsgData, WindowMs, elib_dt:millisecond());
trusted_window_decision(_MsgData, _WindowMs) ->
    ok.

trusted_window_decision(MsgData, WindowMs, NowMs) ->
    case msg_store_repo:resolve_accepted_ms(MsgData) of
        {ok, BaseMs, _Trust} ->
            case NowMs - BaseMs > WindowMs of
                true -> {expired, NowMs};
                false -> ok
            end;
        {error, no_time_source} ->
            {no_time_source, NowMs}
    end.

%% @private 编辑时间窗（毫秒），env msg_edit_window_seconds，默认 86400 秒；<=0 不限
-spec msg_edit_window_ms() -> integer().
msg_edit_window_ms() ->
    case application:get_env(imboy, msg_edit_window_seconds) of
        {ok, V} when is_integer(V) -> V * 1000;
        _ -> 86400 * 1000
    end.

%% 客户端编辑消息确认 for c2c
-spec c2c_edit_ack(binary(), integer(), Data :: map()) -> ok.
c2c_edit_ack(MsgId, CurrentUid, #{
    <<"payload">> := #{
        <<"original_msg_id">> := OriginalMsgId,
        <<"content">> := _NewContent,
        <<"edited_at">> := _EditedAt
    } = Payload
}) when is_binary(OriginalMsgId), OriginalMsgId =/= <<>> ->
    AckPayload = Payload#{
        <<"action">> => <<"message_edit_ack">>,
        <<"ack_msg_id">> => MsgId,
        <<"ack_uid">> => CurrentUid,
        <<"ack_at">> => elib_dt:millisecond()
    },
    case
        msg_c2c_ds:consume_action(
            MsgId,
            OriginalMsgId,
            CurrentUid,
            <<"edit">>,
            content_sha256(maps:get(<<"content">>, Payload, <<>>)),
            AckPayload
        )
    of
        ok ->
            %% 安全审计 P2-1：NewContent 含编辑后明文，已注释。
            % ok = ?DEBUG_LOG([MsgId, CurrentUid, OriginalMsgId, NewContent, EditedAt]),
            ok;
        {error, Reason} ->
            _ = ?WARN_LOG(
                {unaccepted_action_ack_dropped, edit, MsgId, CurrentUid, OriginalMsgId, Reason}
            ),
            ok
    end;
c2c_edit_ack(_MsgId, _CurrentUid, _Data) ->
    ok.

%% @doc 持久化服务端受理事实。只有成功落库后才把 action 视为已受理。
-spec persist_action_accept(binary(), binary(), integer(), integer(), binary(), binary() | null) ->
    ok | {error, term()}.
persist_action_accept(OriginalMsgId, RequestId, RequestUid, PeerUid, Action, ContentHash) ->
    msg_c2c_ds:accept_action(
        RequestId, OriginalMsgId, RequestUid, PeerUid, Action, ContentHash
    ).

%% @private Share the edit acceptance hash and receipt across online/offline delivery paths.
-spec persist_edit_action_accept(binary(), binary(), integer(), integer(), term()) ->
    ok | {error, term()}.
persist_edit_action_accept(OriginalMsgId, MsgId, CurrentUid, ToId, Payload) ->
    persist_action_accept(
        OriginalMsgId,
        MsgId,
        CurrentUid,
        ToId,
        <<"edit">>,
        content_sha256(encrypted_payload_binary(Payload))
    ).

%% BE-04：编辑撞撤回终态的显式冲突回执（受理被拒 ≠ 内部错误，两端交互一致）。
%% error_code.hrl 不在本卡写集；code 复用撤回语义族 409（?ERR_REVOKE_TIMEOUT），
%% payload.error 文本区分场景（与 ERR_MSG_TIME_SOURCE_MISSING 的先例一致）。
-spec revoked_edit_error_reply(
    binary(), binary() | integer(), binary() | integer(), binary(), integer()
) -> map().
revoked_edit_error_reply(MsgId, From, To, OriginalMsgId, NowMS) ->
    #{
        <<"id">> => MsgId,
        <<"type">> => <<"C2C">>,
        <<"from">> => From,
        <<"to">> => To,
        <<"msg_type">> => <<"custom">>,
        <<"action">> => <<"message_edit_error">>,
        <<"payload">> => #{
            <<"content">> => <<>>,
            <<"original_msg_id">> => OriginalMsgId,
            <<"error">> => <<"消息已撤回，无法编辑"/utf8>>,
            <<"code">> => ?ERR_REVOKE_TIMEOUT
        },
        <<"server_ts">> => NowMS
    }.

content_sha256(Content) when is_binary(Content) ->
    binary:encode_hex(crypto:hash(sha256, Content), lowercase);
content_sha256(Other) ->
    binary:encode_hex(crypto:hash(sha256, jsone:encode(Other)), lowercase).

%% @private 撤回提交成功后取消接收方在线设备的投递重试定时器，避免撤回后
%% 重试窗口内原文仍被再投递一次；仅在提交成功后调用（副作用后置）。
cancel_revoke_delivery_timers(ToId, OriginalMsgId) ->
    _ = [
        websocket_logic:cancel_timer(ToId, DID, OriginalMsgId)
     || DID <- user_device_logic:online_dids(ToId)
    ],
    ok.

-spec policy_violation_reply(binary(), binary()) -> {reply, map()}.
policy_violation_reply(MsgId, Reason) ->
    {reply, #{
        <<"id">> => MsgId,
        <<"type">> => <<"S2C">>,
        <<"action">> => <<"policy_violation">>,
        <<"payload">> => #{<<"reason">> => Reason},
        <<"server_ts">> => elib_dt:millisecond()
    }}.
