-module(msg_c2g_logic).
-dialyzer({nowarn_function, [handle_group_action/6]}).

%%%
%  msg_c2g 业务逻辑模块
%%%
-export([c2g/3]).
%% 群级 E2EE fail-closed 门（导出供 EUnit 直测）
-export([group_e2ee_gate/5]).
%% 群消息明文动作门（导出供 EUnit 直测）
-export([validate_plain_group_action/5]).
-export([c2g_client_ack/3]).
-export([c2g_read/3]).
-export([c2g_revoke/3]).
-export([c2g_revoke_ack/3]).
-export([c2g_edit/3]).
-export([c2g_edit_ack/3]).
-export([read_stats/2]).
-export([extract_reply_info/1]).

-include("chat.hrl").
-include("log.hrl").
-include("error_code.hrl").

% 2分钟
-define(REVOKE_TIMEOUT_MS, 120000).

%% ===================================================================
%% Internal Functions
%% ===================================================================

-spec policy_violation_reply(binary(), binary()) -> {reply, map()}.
policy_violation_reply(MsgId, Reason) ->
    {reply, #{
        <<"id">> => MsgId,
        <<"type">> => <<"S2C">>,
        <<"action">> => <<"policy_violation">>,
        <<"payload">> => #{<<"reason">> => Reason},
        <<"server_ts">> => elib_dt:millisecond()
    }}.

-spec policy_violation_reply(binary(), binary(), integer()) -> {reply, map()}.
policy_violation_reply(MsgId, Reason, Gid) ->
    {reply, Reply} = policy_violation_reply(MsgId, Reason),
    Payload = maps:get(<<"payload">>, Reply),
    {reply, Reply#{<<"payload">> => Payload#{<<"gid">> => Gid}}}.

%% @private 编辑时间窗（毫秒），env msg_edit_window_seconds，默认 86400 秒；<=0 不限
-spec msg_edit_window_ms() -> integer().
msg_edit_window_ms() ->
    case application:get_env(imboy, msg_edit_window_seconds) of
        {ok, V} when is_integer(V) -> V * 1000;
        _ -> 86400 * 1000
    end.

%% @private R04（IMBOY-TIMEZONE-REPAIR-V1）：可信时间窗决策（与 msg_c2c_logic
%% 同一范式）。基准 = 首次服务端接受时间 accepted_at（trusted；旧行 NULL 由
%% msg_store_repo:resolve_accepted_ms 回退 server_ts/created_at，low_trust），
%% 比较对象 = 服务端当前时刻。边界语义保持现状：差值**大于**窗口才超时。
%% WindowMs =< 0 表示不限时；全部时间源缺失/非法 → {no_time_source, NowMs}
%% （fail-closed，调用方明确拒绝）。
-spec trusted_window_decision(map(), integer()) ->
    ok | {expired, integer()} | {no_time_source, integer()}.
trusted_window_decision(MsgData, WindowMs) when WindowMs > 0 ->
    NowMs = elib_dt:millisecond(),
    case msg_store_repo:resolve_accepted_ms(MsgData) of
        {ok, BaseMs, _Trust} ->
            case NowMs - BaseMs > WindowMs of
                true -> {expired, NowMs};
                false -> ok
            end;
        {error, no_time_source} ->
            {no_time_source, NowMs}
    end;
trusted_window_decision(_MsgData, _WindowMs) ->
    ok.

%% ===================================================================
%% API
%% ===================================================================

%% 群聊发送消息
-spec c2g(binary(), integer(), map()) -> ok | {reply, map()}.
c2g(MsgId, CurrentUid, Data) ->
    Gid = maps:get(<<"to">>, Data),
    ToGID = ec_cnv:to_integer(Gid),

    %% 消息级限流（金钱 DoS/刷屏兜底）：超限自动禁言 → 拒发该条，不崩连接。
    %% 与群内 check_mute（管理员群禁言）正交：这是 per-user 全局发消息速率闸门。
    case msg_rate_logic:check_and_record(CurrentUid) of
        {error, muted} ->
            _ = ?WARN_LOG("用户 ~p 消息发送频率超限，拒发 C2G", [CurrentUid]),
            self() !
                {reply, #{
                    <<"id">> => MsgId,
                    <<"type">> => <<"C2G_ERROR">>,
                    <<"error">> => <<"Message rate limit exceeded"/utf8>>,
                    <<"code">> => 429
                }},
            ok;
        _ ->
            msg_journal_c2g_send:route(MsgId, CurrentUid, Gid, ToGID, Data)
    end.

%% @doc 群级 E2EE fail-closed 门（P0-B B4）
%% e2ee_mode=1 的群拒收未加密的内容消息；群配置查询失败同样拒发（fail-closed，
%% 修掉项目欠账"E2EE fail-closed 无群级标志"）。非内容动作（撤回/已读等）放行。
%% 热路径读走 group_ds:e2ee_mode 缓存，不逐条裸查 PG。
%% 全局硬闸（storage_mode=disabled）下整门放行：部署已声明不使用 E2EE，此时仍按
%% 群标志要求密文会把"关掉 E2EE 的部署"里的老群变成发不出消息的死群。
%% 硬闸判定放在最前，且不看群标志——群标志是历史存量，关档位后它不再有权威性。
-spec group_e2ee_gate(integer(), binary(), binary(), term(), binary()) ->
    ok | {error, binary()}.
group_e2ee_gate(Gid, MsgType, Action, E2EE, Payload) ->
    case imboy_policy:e2ee_disabled() orelse not imboy_policy:content_bearing_action(Action) of
        true ->
            ok;
        false ->
            case group_ds:e2ee_mode(Gid) of
                {ok, 1} ->
                    case imboy_policy:encrypted_message_body(MsgType, E2EE, Payload) of
                        true ->
                            ok;
                        false ->
                            %% C12-followup（AC-26）：rollout 期旧客户端撞墙的关键信号，
                            %% 拒收不能只有错误码没有计数（告警 ImBoyGroupE2eePlaintextRejected）
                            _ = elib_metric:increment(group_e2ee_plaintext_rejected_total),
                            {error, <<"encrypted_message_required">>}
                    end;
                {ok, _} ->
                    ok;
                {error, _Reason} ->
                    _ = ?ERROR_LOG(group_e2ee_gate_query_failed),
                    %% fail-closed 拒发同样计数：查询故障被误读为"群开着 E2EE"时靠它暴露
                    _ = elib_metric:increment(group_e2ee_check_failed_total),
                    {error, <<"group_e2ee_check_failed">>}
            end
    end.

-spec c2g_client_ack(binary(), integer(), binary()) -> ok.
c2g_client_ack(MsgId, Uid, DID) ->
    msg_ack_logic:client_ack(<<"c2g">>, MsgId, Uid, DID).

%% @doc 群消息已读上报（WS action: c2g/message_read）Q04/F05（AC07/AC08）
%%
%% 已读是 per-user per-conversation 行为，与送达 ACK（CLIENT_ACK，per-uid bool）
%% 完全分离（I1/I5）：本函数只推进已读游标 + 广播跨设备已读同步事件，
%% 不触碰 client_ack；CLIENT_ACK 也不推进已读游标。
%%
%% 帧契约（与 c2c/message_read 对称）：
%%   to = 群 gid；payload.msg_ids = 已读到的消息 id 批量（顶层 id 为回执自身），
%%   payload.read_at 可选（缺省服务器时间）。
%%
%% 处理：
%%   1. 成员校验（fail-closed，非成员回 invalid_operation）；
%%   2. group_ds:mark_read 推进 per-generation 已读游标（SQL 层 GREATEST 单调，
%%      I2：重复/逆序已读不回退）；
%%   3. S2C message_read_sync 发给本人所有设备（AC08：设备 B 最终同步至 N；
%%      离线设备按 per-device 送达语义重连后可拉回）；
%%   4. 回 message_read_ack 帧给上报设备。
-spec c2g_read(binary(), integer(), map()) -> ok | {reply, map()}.
c2g_read(MsgId, CurrentUid, Data) ->
    Gid = ec_cnv:to_integer(maps:get(<<"to">>, Data, 0)),
    Payload = maps:get(<<"payload">>, Data, #{}),
    MsgIds =
        case maps:get(<<"msg_ids">>, Payload, []) of
            [_ | _] = L ->
                [ec_cnv:to_binary(I) || I <- L];
            _ ->
                [MsgId]
        end,
    NowMs = elib_dt:millisecond(),
    ReadAt = maps:get(<<"read_at">>, Payload, NowMs),

    case Gid > 0 andalso group_ds:is_member(CurrentUid, Gid) of
        true ->
            handle_c2g_read_receipt(MsgId, CurrentUid, Gid, lists:usort(MsgIds), ReadAt, NowMs);
        false ->
            {reply, #{
                <<"id">> => MsgId,
                <<"type">> => <<"C2G">>,
                <<"action">> => <<"message_read_ack">>,
                <<"payload">> => #{<<"gid">> => Gid, <<"error">> => <<"invalid_operation">>},
                <<"server_ts">> => NowMs
            }}
    end.

%% @private 已读回执落库 + 跨设备同步 + 回执帧。
%% {ok, []}（msg_ids 均未命中本人 timeline，游标不动）不广播 sync：
%% 游标无变化，B 端无需同步；仍回 ack 帧（幂等上报不是错误）。
-spec handle_c2g_read_receipt(
    binary(), integer(), integer(), list(binary()), integer(), integer()
) ->
    ok | {reply, map()}.
handle_c2g_read_receipt(MsgId, CurrentUid, Gid, MsgIds, ReadAt, NowMs) ->
    case group_ds:mark_read(CurrentUid, Gid, MsgIds) of
        {ok, [#{<<"read_seq">> := ReadSeq} | _]} when is_integer(ReadSeq), ReadSeq > 0 ->
            %% V3-24 G-4：企业托管行已读事件（按 origin 归属解析，Human 消息
            %% 零外发；独立小事务，失败只留痕不阻断已读主链）。
            enterprise_webhook_logic:emit_read_for(MsgIds),
            ReadSyncPayload = #{
                <<"conversation_type">> => <<"c2g">>,
                <<"gid">> => Gid,
                <<"read_seq">> => ReadSeq,
                <<"msg_ids">> => MsgIds,
                <<"read_at">> => ReadAt
            },
            _ = msg_s2c_ds:send(
                0, [CurrentUid], <<"message_read_sync">>, <<>>, null, ReadSyncPayload, save
            ),
            {reply, #{
                <<"id">> => MsgId,
                <<"type">> => <<"C2G">>,
                <<"action">> => <<"message_read_ack">>,
                <<"payload">> => #{<<"gid">> => Gid, <<"read_seq">> => ReadSeq},
                <<"server_ts">> => NowMs
            }};
        {ok, []} ->
            {reply, #{
                <<"id">> => MsgId,
                <<"type">> => <<"C2G">>,
                <<"action">> => <<"message_read_ack">>,
                <<"payload">> => #{<<"gid">> => Gid},
                <<"server_ts">> => NowMs
            }};
        _Failure ->
            {reply, #{
                <<"id">> => MsgId,
                <<"type">> => <<"C2G">>,
                <<"action">> => <<"message_read_ack">>,
                <<"payload">> => #{
                    <<"gid">> => Gid,
                    <<"error">> => <<"storage_unavailable">>,
                    <<"retryable">> => true
                },
                <<"server_ts">> => NowMs
            }}
    end.

%% 客户端撤回消息 for c2g
-spec c2g_revoke(binary(), integer(), map()) -> ok | {reply, map()}.
c2g_revoke(MsgId, CurrentUid, Data) ->
    Payload = maps:get(<<"payload">>, Data),
    OriginalMsgId = maps:get(<<"original_msg_id">>, Payload),
    %% v2.0: msg_type 和 action 提升到顶层
    RevokePayload = #{
        <<"content">> => <<>>,
        <<"original_msg_id">> => OriginalMsgId
    },
    ActionMsgExtra = #{
        <<"msg_type">> => <<"custom">>,
        <<"action">> => <<"message_revoke_ack">>
    },
    handle_group_action(MsgId, CurrentUid, Data, RevokePayload, ActionMsgExtra, revoke).

%% 客户端撤回消息确认 for c2g
-spec c2g_revoke_ack(binary(), integer(), Data :: map()) -> ok.
c2g_revoke_ack(MsgId, CurrentUid, Data) ->
    SenderDid = maps:get(<<"sender_did">>, Data, <<>>),
    msg_ack_logic:client_ack(<<"c2g">>, MsgId, CurrentUid, SenderDid).

%% 客户端编辑消息 for c2g
-spec c2g_edit(binary(), integer(), map()) -> ok | {reply, map()}.
c2g_edit(MsgId, CurrentUid, Data) ->
    case encrypted_edit_target(Data) of
        {ok, OriginalMsgId} ->
            handle_encrypted_group_edit(MsgId, CurrentUid, Data, OriginalMsgId);
        error ->
            Payload = maps:get(<<"payload">>, Data),
            OriginalMsgId = maps:get(<<"original_msg_id">>, Payload),
            NewContent = maps:get(<<"content">>, Payload),
            MsgType =
                case maps:find(<<"msg_type">>, Data) of
                    {ok, Type} -> Type;
                    error -> maps:get(<<"msg_type">>, Payload)
                end,
            %% v2.0: msg_type 和 action 提升到顶层
            EditPayload = #{
                <<"content">> => NewContent,
                <<"original_msg_id">> => OriginalMsgId
            },
            ActionMsgExtra = #{
                <<"msg_type">> => MsgType,
                <<"action">> => <<"message_edit_ack">>
            },
            handle_group_action(MsgId, CurrentUid, Data, EditPayload, ActionMsgExtra, edit)
    end.

%% 客户端编辑消息确认 for c2g
-spec c2g_edit_ack(binary(), integer(), Data :: map()) -> ok.
c2g_edit_ack(MsgId, CurrentUid, Data) ->
    SenderDid = maps:get(<<"sender_did">>, Data, <<>>),
    msg_ack_logic:client_ack(<<"c2g">>, MsgId, CurrentUid, SenderDid).

%% @private E2EE 编辑：服务端只读取 edit_of 做权限/时间窗校验，正文密文原样转发。
-spec handle_encrypted_group_edit(binary(), integer(), map(), binary()) -> {reply, map()}.
handle_encrypted_group_edit(MsgId, CurrentUid, Data, OriginalMsgId) ->
    To = maps:get(<<"to">>, Data),
    From = maps:get(<<"from">>, Data),
    ToGID = ec_cnv:to_integer(To),
    FromId = ec_cnv:to_integer(From),
    MsgType = maps:get(<<"msg_type">>, Data, <<"text">>),
    E2EE = maps:get(<<"e2ee">>, Data, null),
    Payload = maps:get(<<"payload">>, Data, <<>>),
    PayloadBin = encrypted_payload_binary(Payload),
    case {CurrentUid =:= FromId, group_ds:is_member(CurrentUid, ToGID)} of
        {true, true} ->
            FindResult = find_group_action_original(OriginalMsgId),
            case FindResult of
                {ok, #{<<"from_id">> := FromId, <<"to_id">> := ToGID} = MsgData} ->
                    %% R04（IMBOY-TIMEZONE-REPAIR-V1）：编辑窗口基准改为可信接受时间
                    %% accepted_at（旧行 NULL 回退 server_ts/created_at 低可信）；
                    %% 时间源全部缺失/非法时明确拒绝（fail-closed）。
                    case trusted_window_decision(MsgData, msg_edit_window_ms()) of
                        {expired, NowMS} ->
                            {reply, #{
                                <<"id">> => MsgId,
                                <<"type">> => <<"C2G">>,
                                <<"from">> => From,
                                <<"to">> => To,
                                <<"msg_type">> => <<"custom">>,
                                <<"action">> => <<"message_edit_error">>,
                                <<"payload">> => #{
                                    <<"original_msg_id">> => OriginalMsgId,
                                    <<"error">> => <<"超过编辑时间限制"/utf8>>,
                                    <<"code">> => ?ERR_REVOKE_TIMEOUT
                                },
                                <<"server_ts">> => NowMS
                            }};
                        {no_time_source, NowMS} ->
                            {reply, #{
                                <<"id">> => MsgId,
                                <<"type">> => <<"C2G">>,
                                <<"from">> => From,
                                <<"to">> => To,
                                <<"msg_type">> => <<"custom">>,
                                <<"action">> => <<"message_edit_error">>,
                                <<"payload">> => #{
                                    <<"original_msg_id">> => OriginalMsgId,
                                    <<"error">> =>
                                        <<"消息时间信息缺失，无法校验编辑时限"/utf8>>,
                                    <<"code">> => ?ERR_MSG_TIME_SOURCE_MISSING
                                },
                                <<"server_ts">> => NowMS
                            }};
                        ok ->
                            NowMS = elib_dt:millisecond(),
                            case encrypted_edit_policy(MsgType, E2EE, PayloadBin, ToGID) of
                                ok ->
                                    ActionMsg = #{
                                        <<"id">> => MsgId,
                                        <<"type">> => <<"C2G">>,
                                        <<"from">> => From,
                                        <<"to">> => To,
                                        <<"msg_type">> => MsgType,
                                        %% 与 PFv3 protected_header.action 保持一致。
                                        <<"action">> => <<"message_edit">>,
                                        <<"e2ee">> => E2EE,
                                        <<"payload">> => Payload,
                                        <<"server_ts">> => NowMS
                                    },
                                    stage_and_deliver_group_action(
                                        MsgId,
                                        CurrentUid,
                                        Data,
                                        To,
                                        ToGID,
                                        OriginalMsgId,
                                        MsgType,
                                        <<"message_edit">>,
                                        E2EE,
                                        ActionMsg
                                    );
                                {error, Reason} ->
                                    policy_violation_reply(MsgId, Reason)
                            end
                    end;
                {ok, _} ->
                    {reply, message_ds:assemble_s2c(MsgId, <<"permission_denied">>, To)};
                {error, not_found} ->
                    {reply, message_ds:assemble_s2c(MsgId, <<"msg_not_found">>, To)};
                {error, _} ->
                    {reply, message_ds:assemble_s2c(MsgId, <<"internal_error">>, To)}
            end;
        {false, _} ->
            {reply, message_ds:assemble_s2c(MsgId, <<"permission_denied">>, To)};
        {_, false} ->
            {reply, message_ds:assemble_s2c(MsgId, <<"not_group_member">>, To)}
    end.

-spec encrypted_edit_policy(binary(), term(), binary(), integer()) -> ok | {error, binary()}.
encrypted_edit_policy(MsgType, E2EE, Payload, Gid) ->
    case
        imboy_policy:validate_message_write(
            <<"C2G">>, MsgType, <<"message_edit">>, E2EE, Payload
        )
    of
        ok -> group_e2ee_gate(Gid, MsgType, <<"message_edit">>, E2EE, Payload);
        {error, _} = Error -> Error
    end.

-spec encrypted_edit_target(map()) -> {ok, binary()} | error.
encrypted_edit_target(Data) ->
    case maps:get(<<"e2ee">>, Data, null) of
        #{<<"edit_of">> := OriginalMsgId} when is_binary(OriginalMsgId), OriginalMsgId =/= <<>> ->
            {ok, OriginalMsgId};
        _ ->
            error
    end.

find_group_action_original(MsgId) ->
    case msg_c2g_ds:find_msg_by_id(MsgId) of
        {error, not_found} -> msg_store_ds:find_staged(<<"c2g">>, MsgId);
        Result -> Result
    end.

-spec encrypted_payload_binary(term()) -> binary().
encrypted_payload_binary(Payload) when is_binary(Payload) ->
    Payload;
encrypted_payload_binary(Payload) when is_map(Payload) ->
    jsone:encode(Payload, [native_utf8]);
encrypted_payload_binary(_) ->
    <<>>.

%% ===================================================================
%% Internal Function Definitions
%% ===================================================================

%% @doc 统一的群组消息操作处理（撤回、编辑等）
%% 验证权限、构建消息、发送给群成员
%% @private
%% v2.0: 支持 ActionMsgExtra 参数（包含 msg_type/action）
-spec handle_group_action(binary(), integer(), map(), map(), map(), atom()) -> {reply, map()}.
handle_group_action(MsgId, CurrentUid, Data, ActionPayload, ActionMsgExtra, ActionType) ->
    To = maps:get(<<"to">>, Data),
    From = maps:get(<<"from">>, Data),
    ToGID = ec_cnv:to_integer(To),
    FromId = ec_cnv:to_integer(From),
    ok = ?DEBUG_LOG([From, To, ToGID, CurrentUid, Data]),

    % 验证权限：只能操作自己发送的消息，且必须是群成员
    case {CurrentUid =:= FromId, group_ds:is_member(CurrentUid, ToGID)} of
        {true, true} ->
            %% 【新增】检查消息是否存在并验证时间限制
            OriginalMsgId =
                case ActionType of
                    revoke -> maps:get(<<"original_msg_id">>, maps:get(<<"payload">>, Data));
                    edit -> maps:get(<<"original_msg_id">>, maps:get(<<"payload">>, Data))
                end,

            %% 正式表查不到时兜底查 staging（秒撤竞态：消息仍在异步管道内）
            FindResult = find_group_action_original(OriginalMsgId),
            case FindResult of
                {ok, MsgData} ->
                    %% 检查消息的发送者是否为当前用户
                    case MsgData of
                        #{<<"from_id">> := FromId, <<"to_id">> := ToGID} ->
                            % 撤回受 2 分钟时限约束；编辑受独立编辑时间窗约束（默认 24h，<=0 不限）
                            % R04（IMBOY-TIMEZONE-REPAIR-V1）：窗口基准改为可信接受时间
                            % accepted_at（D04；旧行 NULL 回退 server_ts/created_at 低可信），
                            % 比较对象 = 服务端当前时刻。客户端 created_at 任意取值
                            % （设备快慢/时区/重试）不再影响允许时长；全部时间源
                            % 缺失/非法时明确拒绝（fail-closed，原 fail-open 升级）。
                            {WindowMs, ErrAction, ErrText} =
                                case ActionType of
                                    revoke ->
                                        {?REVOKE_TIMEOUT_MS, <<"message_revoke_error">>,
                                            <<"超过撤回时间限制(2分钟)"/utf8>>};
                                    edit ->
                                        {
                                            msg_edit_window_ms(),
                                            <<"message_edit_error">>,
                                            <<"超过编辑时间限制"/utf8>>
                                        }
                                end,
                            case trusted_window_decision(MsgData, WindowMs) of
                                {expired, NowMS} ->
                                    % 超过操作时间限制
                                    ErrorMsg = #{
                                        <<"id">> => MsgId,
                                        <<"type">> => <<"C2G">>,
                                        <<"from">> => From,
                                        <<"to">> => To,
                                        <<"msg_type">> => <<"custom">>,
                                        <<"action">> => ErrAction,
                                        <<"payload">> => #{
                                            <<"content">> => <<>>,
                                            <<"original_msg_id">> => OriginalMsgId,
                                            <<"error">> => ErrText,
                                            <<"code">> => ?ERR_REVOKE_TIMEOUT
                                        },
                                        <<"server_ts">> => NowMS
                                    },
                                    {reply, ErrorMsg};
                                {no_time_source, NowMS} ->
                                    % R04 fail-closed：accepted_at 与低可信回退全部
                                    % 缺失/非法——明确拒绝，不静默放行
                                    ErrorMsg = #{
                                        <<"id">> => MsgId,
                                        <<"type">> => <<"C2G">>,
                                        <<"from">> => From,
                                        <<"to">> => To,
                                        <<"msg_type">> => <<"custom">>,
                                        <<"action">> => ErrAction,
                                        <<"payload">> => #{
                                            <<"content">> => <<>>,
                                            <<"original_msg_id">> => OriginalMsgId,
                                            <<"error">> =>
                                                <<"消息时间信息缺失，无法校验操作时限"/utf8>>,
                                            <<"code">> => ?ERR_MSG_TIME_SOURCE_MISSING
                                        },
                                        <<"server_ts">> => NowMS
                                    },
                                    {reply, ErrorMsg};
                                ok ->
                                    NowMS = elib_dt:millisecond(),
                                    MsgType = maps:get(
                                        <<"msg_type">>, ActionMsgExtra, <<"custom">>
                                    ),
                                    Action = maps:get(<<"action">>, ActionMsgExtra, <<>>),
                                    E2EE = maps:get(<<"e2ee">>, ActionMsgExtra, null),
                                    ActionPayloadJson = jsone:encode(ActionPayload, [native_utf8]),
                                    ActionMsg = maps:merge(
                                        #{
                                            <<"id">> => MsgId,
                                            <<"type">> => <<"C2G">>,
                                            <<"from">> => From,
                                            <<"to">> => To,
                                            <<"payload">> => ActionPayload#{
                                                <<"revoked_at">> => NowMS,
                                                <<"edited_at">> => NowMS
                                            },
                                            <<"server_ts">> => NowMS
                                        },
                                        ActionMsgExtra
                                    ),
                                    case
                                        validate_plain_group_action(
                                            ActionType, ToGID, MsgType, Data, ActionPayloadJson
                                        )
                                    of
                                        ok ->
                                            stage_and_deliver_group_action(
                                                MsgId,
                                                CurrentUid,
                                                Data,
                                                To,
                                                ToGID,
                                                OriginalMsgId,
                                                MsgType,
                                                Action,
                                                E2EE,
                                                ActionMsg
                                            );
                                        {error, Reason} ->
                                            policy_violation_reply(MsgId, Reason)
                                    end
                            end;
                        #{<<"from_id">> := _OtherId} ->
                            %% 消息不属于当前用户
                            ErrorMsg = message_ds:assemble_s2c(MsgId, <<"permission_denied">>, To),
                            {reply, ErrorMsg}
                    end;
                {error, not_found} ->
                    %% 消息不存在或格式错误
                    ErrorMsg = message_ds:assemble_s2c(MsgId, <<"msg_not_found">>, To),
                    {reply, ErrorMsg};
                {error, _} ->
                    ErrorMsg = message_ds:assemble_s2c(MsgId, <<"internal_error">>, To),
                    {reply, ErrorMsg}
            end;
        {false, _} ->
            ErrorMsg = message_ds:assemble_s2c(MsgId, <<"permission_denied">>, To),
            {reply, ErrorMsg};
        {_, false} ->
            ErrorMsg = message_ds:assemble_s2c(MsgId, <<"not_group_member">>, To),
            {reply, ErrorMsg}
    end.

-spec validate_plain_group_action(atom(), integer(), binary(), map(), binary()) ->
    ok | {error, binary()}.
validate_plain_group_action(revoke, _Gid, _MsgType, _Data, _Payload) ->
    ok;
validate_plain_group_action(edit, Gid, MsgType, Data, Payload) ->
    E2EE = maps:get(<<"e2ee">>, Data, null),
    case
        imboy_policy:validate_message_write(<<"C2G">>, MsgType, <<"message_edit">>, E2EE, Payload)
    of
        ok -> group_e2ee_gate(Gid, MsgType, <<"message_edit">>, E2EE, Payload);
        {error, _} = Error -> Error
    end.

-spec stage_and_deliver_group_action(
    binary(), integer(), map(), binary(), integer(), binary(), binary(), binary(), term(), map()
) -> {reply, map()}.
stage_and_deliver_group_action(
    MsgId, CurrentUid, Data, To, ToGID, OriginalMsgId, MsgType, Action, E2EE, ActionMsg
) ->
    TrustedActionMsg = message_ds:with_sender_device(ActionMsg, Data),
    ActionMsgJson = jsone:encode(TrustedActionMsg, [native_utf8]),
    ActionCreatedAt = elib_dt:now(),
    SenderDid = maps:get(<<"sender_did">>, Data, <<>>),
    case
        msg_store_ds:stage_action(
            <<"c2g">>,
            MsgId,
            MsgType,
            Action,
            E2EE,
            ActionMsgJson,
            CurrentUid,
            ToGID,
            ActionCreatedAt,
            ActionCreatedAt,
            SenderDid,
            1,
            {OriginalMsgId, delivery, {
                jsone:encode(maps:get(<<"payload">>, TrustedActionMsg), [native_utf8]),
                maps:get(<<"to">>, TrustedActionMsg)
            }}
        )
    of
        {ok, new, ConvSeq, MemberUids} ->
            RealtimeAction = TrustedActionMsg#{<<"conv_seq">> => ConvSeq},
            RealtimeActionJson = jsone:encode(RealtimeAction, [native_utf8]),
            msg_store_ds:enqueue(<<"c2g">>, MsgId, #{
                payload => RealtimeActionJson,
                from_id => CurrentUid,
                to_id => ToGID,
                to_id_list => MemberUids,
                created_at => ActionCreatedAt,
                server_ts => maps:get(<<"server_ts">>, TrustedActionMsg)
            }),
            maybe_cancel_revoke_timers(Action, OriginalMsgId, CurrentUid, MemberUids),
            MsLi = elib_retry_config:intervals(<<"c2g">>),
            [
                message_ds:send_next(Uid, MsgId, RealtimeActionJson, MsLi)
             || Uid <- MemberUids, Uid =/= CurrentUid
            ],
            send_sender_other_devices(
                CurrentUid, SenderDid, MsgId, RealtimeActionJson, MsLi
            ),
            {reply, RealtimeAction};
        {ok, duplicate} ->
            {reply, #{
                <<"id">> => MsgId,
                <<"type">> => <<"C2G_SERVER_ACK">>,
                <<"in_reply_to">> => MsgId,
                <<"server_ts">> => maps:get(<<"server_ts">>, TrustedActionMsg)
            }};
        {error, msg_id_conflict} ->
            {reply, message_ds:assemble_s2c(MsgId, <<"invalid_msgid">>, To)};
        {error, action_target_forbidden} ->
            {reply, message_ds:assemble_s2c(MsgId, <<"permission_denied">>, To)};
        {error, E2EEReason} when
            E2EEReason =:= e2ee_session_unattested;
            E2EEReason =:= e2ee_session_stale;
            E2EEReason =:= e2ee_session_conflict;
            E2EEReason =:= e2ee_session_scope_mismatch;
            E2EEReason =:= e2ee_group_session_invalid;
            E2EEReason =:= e2ee_room_key_invalid;
            E2EEReason =:= e2ee_sender_device_missing;
            E2EEReason =:= e2ee_session_generation_mismatch
        ->
            policy_violation_reply(MsgId, atom_to_binary(E2EEReason), ToGID);
        {error, _} ->
            {reply, message_ds:assemble_s2c(MsgId, <<"service_unavailable">>, To)};
        error ->
            {reply, message_ds:assemble_s2c(MsgId, <<"service_unavailable">>, To)}
    end.

-spec maybe_cancel_revoke_timers(binary(), binary(), integer(), [integer()]) -> ok.
maybe_cancel_revoke_timers(<<"message_revoke_ack">>, OriginalMsgId, CurrentUid, MemberUids) ->
    _ = [
        websocket_logic:cancel_timer(Uid, DID, OriginalMsgId)
     || Uid <- MemberUids,
        Uid =/= CurrentUid,
        DID <- user_device_logic:online_dids(Uid)
    ],
    ok;
maybe_cancel_revoke_timers(_, _, _, _) ->
    ok.

%% @doc 获取群消息已读统计
%% 检查用户是否有权限访问该群消息，并返回已读和总人数
%%
%% @param MsgId 消息ID
%% @param CurrentUid 当前用户ID
%% @return {ok, ReadCount, TotalCount} | {error, Reason}
%% @end
-spec read_stats(binary(), integer()) -> {ok, integer(), integer()} | {error, atom()}.
read_stats(MsgId, CurrentUid) ->
    % 首先从 msg_c2g_timeline 表获取群组ID
    case msg_c2g_ds:timeline_find_by_msg_id(MsgId) of
        {ok, []} ->
            % 消息不存在
            {error, not_found};
        {ok, [#{<<"to_gid">> := Gid} | _]} ->
            % 检查用户是否是群成员
            case group_ds:is_member(CurrentUid, Gid) of
                true ->
                    % 获取群消息总成员数
                    TotalCount = length(group_ds:member_uids(Gid)),

                    % 获取已读人数
                    ReadCount = msg_c2g_ds:count_read(MsgId),

                    {ok, ReadCount, TotalCount};
                false ->
                    % 不是群成员，无权限访问
                    {error, permission_denied}
            end;
        {ok, _} ->
            % timeline 行缺 to_gid 键或格式异常
            {error, not_found};
        {error, Reason} ->
            % 查询错误
            {error, Reason}
    end.

%% ===================================================================
%% Internal Function Definitions
%% ===================================================================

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
                        case msg_c2g_ds:find_msg_by_id(ReplyToMsgId) of
                            {ok, OriginalMsg} ->
                                %% RT-P2-05/RT-P3-03（2026-08-27）：E2EE 短路前置——
                                %% 引用的是加密消息时摘要一律占位，不依赖能否解码
                                %% （外壳 JSON 可解码也无明文 content）。
                                %% jsonb 经驱动可能返回文本 binary 或 map，
                                %% 故用「存在且非空」而非结构判定。
                                case maps:get(<<"e2ee">>, OriginalMsg, undefined) of
                                    Undefined when
                                        Undefined =:= undefined;
                                        Undefined =:= null;
                                        Undefined =:= <<>>
                                    ->
                                        extract_snippet_plain(OriginalMsg);
                                    _ ->
                                        <<"[encrypted]"/utf8>>
                                end;
                            _ ->
                                <<>>
                        end
                end,
            {ReplyToMsgId, ReplyToFromId, ReplySnippet};
        _ ->
            {<<>>, 0, <<>>}
    end.

%% @private 非 E2EE 原有摘要提取逻辑（decode 失败退回密文碎片截取仅适用历史行）
extract_snippet_plain(OriginalMsg) ->
    Payload = maps:get(<<"payload">>, OriginalMsg, <<>>),
    try jsone:decode(Payload) of
        PayloadMap when is_map(PayloadMap) ->
            Content = maps:get(<<"content">>, PayloadMap, <<>>),
            Snippet = binary:part(Content, {0, min(byte_size(Content), 50)}),
            case byte_size(Content) > 50 of
                true -> <<Snippet/binary, "..."/utf8>>;
                false -> Snippet
            end;
        _ ->
            <<>>
    catch
        _:_ ->
            Snippet = binary:part(Payload, {0, min(byte_size(Payload), 50)}),
            case byte_size(Payload) > 50 of
                true -> <<Snippet/binary, "..."/utf8>>;
                false -> Snippet
            end
    end.

%% SenderDid is stamped from the authenticated WebSocket state; never echo its originating device.
-spec send_sender_other_devices(integer(), term(), binary(), binary(), [non_neg_integer()]) -> ok.
send_sender_other_devices(SenderUid, SenderDid, MsgId, Bytes, Intervals) when
    is_binary(SenderDid), byte_size(SenderDid) > 0
->
    message_ds:send_next(SenderUid, MsgId, Bytes, Intervals, [SenderDid], false);
send_sender_other_devices(_SenderUid, _SenderDid, _MsgId, _Bytes, _Intervals) ->
    ok.
