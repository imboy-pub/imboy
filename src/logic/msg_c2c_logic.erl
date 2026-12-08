-module(msg_c2c_logic).
-dialyzer({nowarn_function, [c2c_revoke/3]}).
%%%
%  msg_c2c 业务逻辑模块
%%%

-export([c2c/3]).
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
%% BE-04:LOCAL:03 服务端可信时间窗规则的唯一判定点；导出供真库测试
%% 直接约束边界语义（== 窗口在窗内，> 窗口过期）与低可信回退行为。
-export([trusted_window_decision/2]).
-ifdef(TEST).
-export([trusted_window_decision/3, journal_cutover_route/2, journal_plain_text/3]).
%% PG30-ACTIONS-24H T-D：quote/burn 白名单扩展 EUnit 直测入口
-export([journal_text_context/4]).
-endif.

-include("chat.hrl").
-include("log.hrl").
-include("error_code.hrl").

% 2分钟
-define(REVOKE_TIMEOUT_MS, 120000).

%% 抑制 Dialyzer 警告 - 内部辅助函数
-dialyzer(
    {nowarn_function, [
        c2c/3, c2c/4, c2c_send/5, prepare_c2c_data/2, stage_and_send_c2c/11
    ]}
).

%% ===================================================================
%% API
%% ===================================================================

%% 单聊消息
-spec c2c(binary(), integer(), Data :: map()) -> ok | {reply, Msg :: map()}.
c2c(MsgId, CurrentUid, Data) ->
    To = maps:get(<<"to">>, Data),
    ToId = ec_cnv:to_integer(To),

    %% 消息级限流（金钱 DoS/刷屏兜底）：超限自动禁言 → 拒发该条，不崩连接。
    %% is_muted/auto-mute/管理员 unmute 语义均由 check_and_record 内聚承载。
    case msg_rate_logic:check_and_record(CurrentUid) of
        {error, muted} ->
            {reply, message_ds:assemble_s2c(MsgId, <<"rate_limited">>, To)};
        _ ->
            c2c_send(MsgId, CurrentUid, To, ToId, Data)
    end.

-spec c2c_send(binary(), integer(), binary(), integer(), map()) -> ok | {reply, map()}.
c2c_send(MsgId, CurrentUid, To, ToId, Data) ->
    case journal_cutover_route(CurrentUid, ToId) of
        legacy when is_map_key(journal_only, Data) ->
            journal_c2c_unavailable(MsgId, To);
        legacy ->
            c2c_send_legacy(MsgId, CurrentUid, To, ToId, Data);
        {journal, Mapping} ->
            journal_owned_c2c_send(MsgId, CurrentUid, To, ToId, Data, Mapping);
        unavailable ->
            {reply, message_ds:assemble_s2c(<<>>, <<"service_unavailable">>, <<>>)}
    end.

%% A failed/unknown Ra owner lookup must never fall back to PostgreSQL. Only an
%% explicit quorum result of unowned selects the legacy writer.
journal_cutover_route(CurrentUid, ToId) ->
    %% #145 使能门：Journal 关闭（默认）时 PG legacy 是唯一权威路径，不得
    %% 触碰 journal 任何入口（cluster gen_server 未启动 → noproc/不可达 →
    %% 曾把全量 c2c 发送打成 service_unavailable）。开启但集群未就绪仍
    %% fail-closed（WAL-only 无 PG 回退合同不变）。
    case msg_journal_writer:enabled() of
        false -> legacy;
        true -> journal_cutover_route_enabled(CurrentUid, ToId)
    end.

journal_cutover_route_enabled(CurrentUid, ToId) ->
    Partition = msg_journal_writer:c2c_partition_key(CurrentUid, ToId),
    case imboy_journal:partition_cutover(Partition, journal_timeout()) of
        {ok, {ok, unowned}, _Leader} ->
            legacy;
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

c2c_send_legacy(MsgId, CurrentUid, To, ToId, Data) ->
    case c2c_send_decision(ToId, CurrentUid) of
        unavailable ->
            %% Connection-local notice: Flutter preserves the pending send when the id is empty.
            {reply, message_ds:assemble_s2c(<<>>, <<"service_unavailable">>, <<>>)};
        allow ->
            {From, PayloadJson, MsgType, Action, E2EE, Timestamps} = prepare_c2c_data(
                CurrentUid, Data
            ),
            Result = stage_and_send_c2c(
                MsgId,
                To,
                ToId,
                From,
                PayloadJson,
                MsgType,
                Action,
                E2EE,
                Timestamps,
                CurrentUid,
                Data
            ),
            %% 【门后旁路】stage_and_send_c2c 返回 {reply, _} 表示该条被拒
            %% （部署级明文门 policy_violation / 引用消息不存在），此时绝不能再触发
            %% 下面两个副作用：agent 旁路会以**明文** C2C 回投用户，等于绕过刚刚生效
            %% 的明文拒收门；billing 也会给一条从未发出的消息计量。
            %% 与 C2G 侧「agent 触发只在 {ok,new} 分支内旁路」同一范式。
            case Result of
                {ok, new} ->
                    %% T1.4：若 To 是 AI agent 账号，旁路异步触发 LLM 回复（agent→human）。
                    %% fire-and-forget，不改变原 C2C 返回值/投递；E2EE 消息在内部被跳过。
                    %% ponytail: maybe_dispatch 对每条非 E2EE 文本 C2C 多做一次 ai_agent
                    %%   主键查，量级可控；真成热点再给 ai_agent_ds:is_agent 加 depcache 缓存。
                    _ = ai_agent_reply:maybe_dispatch(CurrentUid, ToId, Data),
                    %% T1.5：若 To 是 Bot（account_type=3），旁路异步推送到 Bot 的 webhook URL。
                    %% fire-and-forget，不阻塞主路径；推送失败仅记日志，不重投。
                    _ = maybe_webhook_push(CurrentUid, ToId, MsgId, Data),
                    %% billing 软计量埋点（金钱相邻）：fire-and-forget 累加 messages_sent，
                    %% 绝不阻塞主返回；无订阅/失败均 no-op（详见 billing_meter）。
                    _ = billing_meter:meter(<<"messages_sent">>, 1),
                    ok;
                {ok, duplicate} ->
                    %% duplicate 只补 SERVER_ACK；不得重复触发 agent 或 billing 副作用。
                    ok;
                _ ->
                    ok
            end,
            case Result of
                {ok, _} -> ok;
                _ -> Result
            end;
        {reject, in_denylist} ->
            Msg = message_ds:assemble_s2c(MsgId, <<"in_denylist">>, To),
            {reply, Msg};
        {reject, not_a_friend} ->
            Msg = message_ds:assemble_s2c(MsgId, <<"not_a_friend">>, To),
            % elib_log:info(Msg),
            {reply, Msg}
    end.

c2c_send_decision(ToId, CurrentUid) ->
    case friend_ds:check_relationship_result(ToId, CurrentUid) of
        unavailable ->
            unavailable;
        {IsFriend, InDenylist} ->
            elib_log:info([<<"msg_c2c">>, CurrentUid, ToId, IsFriend, InDenylist]),
            %% The agent exception only applies after authoritative denylist clearance.
            case message_policy:send_decision(IsFriend, InDenylist) of
                {reject, not_a_friend} = Rejection ->
                    case ai_agent_ds:is_agent(ToId) of
                        {true, _Agent} -> allow;
                        false -> Rejection
                    end;
                Decision ->
                    Decision
            end
    end.

%% @doc 兼容旧入口：保留 To/Payload 形态并复用当前 c2c/3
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

%% Journal-owned scope in this first cutover: ordinary plaintext text plus the
%% quote/burn metadata classes (reply_to / expire_secs). Unsupported message
%% classes still fail closed; they must not fall through to the fenced
%% PostgreSQL writer.
journal_owned_c2c_send(MsgId, CurrentUid, To, ToId, Data, Mapping) ->
    case journal_text_context(MsgId, CurrentUid, ToId, Data) of
        {ok, Context, Event} ->
            Auth = maps:get(journal_auth_context, Data, #{}),
            Timeout = journal_timeout(),
            case msg_journal_c2c_lease_cache:get(Auth, ToId, Timeout) of
                {ok, _Lease, Proof} ->
                    Epoch = maps:get(cutover_epoch, Mapping),
                    case
                        msg_journal_writer:append_context_with_lease(
                            Context, Epoch, Proof, Timeout
                        )
                    of
                        {ok, new, Partition, JournalSeq} ->
                            journal_c2c_committed(
                                new, MsgId, To, Partition, JournalSeq, Event, Mapping
                            );
                        {ok, duplicate, Partition, JournalSeq} ->
                            journal_c2c_committed(
                                duplicate, MsgId, To, Partition, JournalSeq, Event, Mapping
                            );
                        {error, outcome_unknown} ->
                            journal_c2c_unavailable(MsgId, To);
                        {error, lease_fence_mismatch} = Mismatch ->
                            %% M04-C：围栏在受理点被轮换/撤权（本进程缓存的
                            %% proof 版本已过期）。只清本地 per-peer 缓存，
                            %% 下一次发送在 PG 健康时重签新版本 proof；绝不
                            %% 回退 legacy writer（fail-closed 不变）。
                            msg_journal_c2c_lease_cache:clear(),
                            logger:warning("Journal C2C append fence mismatch: ~p", [Mismatch]),
                            journal_c2c_unavailable(MsgId, To);
                        {error, Reason} ->
                            logger:warning("Journal C2C append rejected: ~p", [Reason]),
                            journal_c2c_unavailable(MsgId, To)
                    end;
                {error, Reason} ->
                    logger:warning("Journal C2C lease unavailable: ~p", [Reason]),
                    journal_c2c_unavailable(MsgId, To)
            end;
        {error, Reason} ->
            logger:warning("Journal C2C message class rejected: ~p", [Reason]),
            journal_c2c_unavailable(MsgId, To)
    end.

%% PG30 quote/burn 白名单扩展：文本正文之外，允许两类会话富元数据进 journal
%% payload——
%%  * reply_to（引用回复，msg_type=text 带 reply_to 或 msg_type=quote）；
%%  * expire_secs（阅后即焚时长，顶层键，期限由 prepare_c2c_data 在接受事务
%%    内基于服务端 accepted_at 计算为绝对 expire_at，投影端原样落列，
%%    时点不随投影漂移）。
%% 引用同会话校验：journal 受理路径不查 PG（停库场景无 PG 可用，受理契约
%% 本就是 WAL-only），reply_to_from_id/reply_snippet 置 null 透传
%% reply_to_msg_id；引用摘要由客户端 payload 自带（quote_msg 等键），
%% 同会话完整性由 PG 读取面 visible_reply_snippet_sql 的会话配对约束兜底。
journal_text_context(MsgId, CurrentUid, ToId, Data) ->
    {From, Payload, MsgType, Action, E2EE, Timestamps} = prepare_c2c_data(CurrentUid, Data),
    PayloadJson = message_policy:encode_payload(Payload),
    SenderDid = maps:get(<<"sender_did">>, Data, <<>>),
    Reply = reply_reference(Data, MsgType, Payload),
    #{
        now_ts := ServerTs,
        created_at_rfc := CreatedAt,
        accepted_at_rfc := AcceptedAt,
        expire_at_rfc := ExpireAt
    } = Timestamps,
    ValidReply = Reply =:= none orelse is_ok_reply_reference(Reply),
    MessageClass = MsgType =:= <<"text">> orelse MsgType =:= <<"quote">>,
    case
        journal_plain_text(compat_payload_map(Payload), ToId, SenderDid) andalso
            MessageClass andalso Action =:= <<>> andalso E2EE =:= null andalso
            ValidReply andalso
            is_binary(SenderDid) andalso byte_size(SenderDid) > 0
    of
        true ->
            {ReplyToMsgId, ReplyToFromId, ReplySnippet} =
                case Reply of
                    {ok, Id} -> {Id, null, null};
                    none -> {null, null, null}
                end,
            Context = #{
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
            case msg_journal_c2c_event:encode(Context) of
                {ok, Event} -> {ok, Context, Event};
                {error, _} = Error -> Error
            end;
        false ->
            {error, unsupported_journal_c2c_message}
    end.

is_ok_reply_reference({ok, Id}) -> is_binary(Id) andalso byte_size(Id) > 0;
is_ok_reply_reference(_) -> false.

-spec journal_plain_text(map(), integer(), term()) -> boolean().
journal_plain_text(Payload, ToId, SenderDid) ->
    Text = journal_payload_text(Payload),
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
        <<"quote_text">>
    ],
    Peer = maps:get(<<"peer_id">>, Payload, integer_to_binary(ToId)),
    PeerMatches = Peer =:= ToId orelse Peer =:= integer_to_binary(ToId),
    is_binary(Text) andalso byte_size(Text) > 0 andalso
        map_size(maps:without(Allowed, Payload)) =:= 0 andalso PeerMatches andalso
        maps:get(<<"sender_did">>, Payload, SenderDid) =:= SenderDid andalso
        is_binary(maps:get(<<"sender_dtype">>, Payload, <<>>)).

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

journal_c2c_committed(Kind, MsgId, To, Partition, JournalSeq, Event, Mapping) ->
    case
        msg_journal_c2c_sequence:map(
            JournalSeq,
            maps:get(journal_start_seq, Mapping),
            maps:get(conv_start_seq, Mapping)
        )
    of
        {ok, ConvSeq} ->
            self() !
                {journal_commit_ack, (message_policy:build_server_ack(
                    MsgId, elib_dt:millisecond()
                ))#{
                    <<"conv_seq">> => ConvSeq
                }},
            case Kind of
                new ->
                    _ = billing_meter:meter(<<"messages_sent">>, 1),
                    DeliveryMapping = #{
                        <<"partition_key">> => Partition,
                        <<"cutover_epoch">> => maps:get(cutover_epoch, Mapping),
                        <<"journal_start_seq">> => maps:get(journal_start_seq, Mapping),
                        <<"conv_start_seq">> => maps:get(conv_start_seq, Mapping)
                    },
                    _ = elib_async:async(fun() ->
                        case
                            msg_journal_c2c_delivery:after_append(
                                {ok, new, Partition, JournalSeq}, Event, DeliveryMapping
                            )
                        of
                            {error, Reason} ->
                                logger:warning("Journal C2C online delivery failed: ~p", [Reason]);
                            _ ->
                                ok
                        end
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

-spec policy_violation_reply(binary(), binary()) -> {reply, map()}.
policy_violation_reply(MsgId, Reason) ->
    {reply, #{
        <<"id">> => MsgId,
        <<"type">> => <<"S2C">>,
        <<"action">> => <<"policy_violation">>,
        <<"payload">> => #{<<"reason">> => Reason},
        <<"server_ts">> => elib_dt:millisecond()
    }}.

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
-spec prepare_c2c_data(integer(), map()) -> {integer(), binary(), binary(), binary(), map(), map()}.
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
-spec stage_and_send_c2c(
    binary(),
    binary(),
    integer(),
    integer(),
    binary() | map(),
    binary(),
    binary(),
    map(),
    map(),
    integer(),
    map()
) ->
    {ok, new | duplicate} | {reply, map()}.
stage_and_send_c2c(
    MsgId, To, ToId, From, Payload, MsgType, Action, E2EE, Timestamps, CurrentUid, Data
) ->
    #{
        now_ts := NowTs,
        now_ms := NowMS,
        created_at_rfc := CreatedAtRfc,
        accepted_at_rfc := AcceptedAtRfc,
        expire_at_rfc := ExpireAtRfc
    } =
        Timestamps,

    % 【修复】将 Payload map 编码成 JSON binary
    % T1.2：构建决策退化为外壳调用 message_policy:encode_payload/1
    PayloadJson = message_policy:encode_payload(Payload),

    %% A2-a：服务端验证过的发送者设备标识（websocket_handler 已用
    %% websocket_logic:stamp_sender_device/2 盖进 Data 顶层，客户端不可伪造）。
    %% 实时投递靠下面的 with_sender_device/2 现场带上；**离线路径没有现场**，
    %% 必须在 staging 落库时存下来，否则重连拉取的 v3 消息永久判
    %% context_mismatch_sender_did 不可读。缺失时为 <<>>，落库列保持 NULL。
    SenderDid = maps:get(<<"sender_did">>, Data, <<>>),

    %% 部署级 E2EE fail-closed 门（与 msg_c2g_logic:do_send_c2g 同一入口范式）：
    %% e2ee_mode=required/compliance 或 storage_mode=*_e2ee 的部署拒收明文内容消息。
    %% 明文判定在 imboy_policy:encrypted_message_body/3——顶层 e2ee 为非空 map 且
    %% payload 非空即视为已加密（不看 msg_type），拒收时返回 S2C policy_violation。
    %% 这是最后一道兜底：客户端手动重试（MessageRetry._retryMessage）直接从本地 DB
    %% 原样重发报文、不过客户端策略门，明文重发只有服务端能拦。
    %% 非内容动作（撤回/已读/各类 ack）由 content_bearing_action/1 判 false 直接放行；
    %% 部署未要求加密时 message_encryption_required/0 为 false，整门短路，明文照常放行。
    %% 透明 AI 豁免：对端是启用中的 agent 时按产品设计放行明文（见下方
    %% validate_agent_peer_c2c_write/5）。新增任何直写 msg_store_ds:stage
    %% 的 C2C 路径必须同步补门（含 agent 豁免语义），否则又是一个绕过口。
    case validate_agent_peer_c2c_write(ToId, MsgType, Action, E2EE, PayloadJson) of
        ok ->
            StageArgs = [
                <<"c2c">>,
                MsgId,
                MsgType,
                Action,
                E2EE,
                PayloadJson,
                CurrentUid,
                ToId,
                CreatedAtRfc,
                NowTs,
                SenderDid,
                AcceptedAtRfc,
                ExpireAtRfc
            ],
            ReplyReference = reply_reference(Data, MsgType, Payload),
            StageResult =
                case ReplyReference of
                    none ->
                        apply(msg_store_ds, stage_with_sequence, StageArgs);
                    {ok, Id} ->
                        case
                            apply(
                                msg_store_ds,
                                stage_with_sequence,
                                StageArgs ++ [{Id, fun reply_snippet/1}]
                            )
                        of
                            {error, reply_source_not_found} ->
                                {reply, message_ds:assemble_s2c(MsgId, <<"msg_not_found">>, To)};
                            {error, ReplyError} ->
                                _ = ?ERROR_LOG([c2c_reply_stage_failed, MsgId, ReplyError]),
                                {error, reply_stage_failed};
                            Stage ->
                                Stage
                        end;
                    invalid ->
                        {reply, message_ds:assemble_s2c(MsgId, <<"msg_not_found">>, To)}
                end,

            elib_log:info(["stage_and_send_c2c", StageResult]),
            case StageResult of
                {reply, ErrMsg} ->
                    % 被引用消息不存在等业务错误，直接返回错误响应
                    {reply, ErrMsg};
                {ok, duplicate, ConvSeq} ->
                    % 客户端重发（未收到 SERVER_ACK）：只补发 ACK，
                    % 跳过整条投递管道，避免接收端重复推送
                    self() !
                        {reply, (message_policy:build_server_ack(MsgId, NowMS))#{
                            <<"conv_seq">> => ConvSeq
                        }},
                    {ok, duplicate};
                {ok, new, ConvSeq} ->
                    % 立即响应和投递
                    % T1.2：ACK 构建退化为外壳调用 message_policy:build_server_ack/2
                    self() !
                        {reply, (message_policy:build_server_ack(MsgId, NowMS))#{
                            <<"conv_seq">> => ConvSeq
                        }},

                    msg_store_ds:enqueue(<<"c2c">>, MsgId, #{}),

                    % 投递侧（不纳入重放边界：QoS 有自己的 ACK 重试链，
                    % 与持久化同闭包整体重放会把已成功的实时投递再推一次）
                    elib_async:async(
                        fun() ->
                            Snapshot = c2c_delivery_snapshot(
                                MsgId, CurrentUid, ToId, MsgType, ReplyReference
                            ),
                            DeliveryPayload = delivery_reply_payload(Payload, Snapshot),
                            ReplySource = msg_c2c_reply_ds:public_reply_source(MsgType, Snapshot),
                            Msg0 = message_ds:assemble_msg(
                                <<"C2C">>, From, To, DeliveryPayload, MsgId, MsgType, Action, E2EE
                            ),
                            % 带上服务端验证过的发送者设备标识（信封顶层）。
                            % 接收侧 PFv3 context binding 第 6 项拿它与受认证的
                            % protected_header.sender_did 硬比对；不带 = 每条
                            % C2C v3 消息都判 context_mismatch_sender_did。
                            Msg = (maps:merge(
                                message_ds:with_sender_device(Msg0, Data), ReplySource
                            ))#{
                                <<"conv_seq">> => ConvSeq,
                                <<"created_at">> => maps:get(<<"created_at">>, Data)
                            },
                            imboy_message_helper:encode_and_send(ToId, MsgId, Msg, <<"c2c">>),
                            msg_c2c_delivery_ds:send_other_devices(
                                CurrentUid,
                                SenderDid,
                                MsgId,
                                Msg,
                                maps:get(sender_sync_plain_eligible, Data, false)
                            ),
                            % 离线推送（异步，不阻塞消息投递）
                            push_notification_logic:maybe_push_for_c2c(
                                CurrentUid, ToId, MsgType, DeliveryPayload
                            )
                        end
                    ),
                    {ok, new};
                {error, StageError} ->
                    %% Q06（AC11 故障注入修复）：staging 同步写入失败 ⇒ durable 承诺
                    %% 未达成，必须受控拒绝——不发 SERVER_ACK、不进持久化/投递
                    %% 管道（client 走重发链路，staging 幂等保证不产生重复业务行）。
                    %% 修复前本 case 无 {error,_} 分支，stage 失败直接 case_clause
                    %% 崩掉调用进程（WS handler）；对齐 msg_c2g_logic 的
                    %% case StageResult {error,_} 分支范式。c2c_send 对 {reply,_}
                    %% 已有"门后旁路"处理（不触发 agent/billing 副作用）。
                    {reply,
                        message_ds:assemble_s2c(
                            MsgId, elib_cnv:safe_to_binary(StageError), To
                        )}
                % end case StageResult
            end;
        {error, Reason} ->
            policy_violation_reply(MsgId, Reason)
    end.

%% 客户端确认C2C投递消息
-spec c2c_client_ack(binary(), integer(), binary()) -> ok | {error, binary()}.
c2c_client_ack(MsgId, CurrentUid, DID) ->
    msg_ack_logic:client_ack(<<"c2c">>, MsgId, CurrentUid, DID).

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
    case validate_agent_peer_c2c_write(ToId, MsgType, <<"message_edit">>, E2EE, EditPayloadJson) of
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
                true ->
                    Msg = Data#{
                        <<"from">> => ec_cnv:to_binary(CurrentUid),
                        <<"server_ts">> => elib_dt:millisecond()
                    },
                    imboy_message_helper:encode_and_send(ToId, MsgId, Msg, <<"c2c">>),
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
            ]),
            typing_coalesce_window;
        Tab ->
            Tab
    end.

%% ===================================================================
%% Internal Function Definitions
%% ===================================================================

c2c_delivery_snapshot(MsgId, From, To, MsgType, ReplyReference) when
    MsgType =:= <<"quote">>; ReplyReference =/= none
->
    Snapshots = msg_c2c_reply_ds:visible_reply_snippets([MsgId]),
    maps:get({MsgId, From, To}, Snapshots, null);
c2c_delivery_snapshot(_MsgId, _From, _To, _MsgType, _ReplyReference) ->
    not_a_reply.

delivery_reply_payload(Payload, not_a_reply) ->
    Payload;
delivery_reply_payload(Payload, Snapshot) ->
    msg_c2c_reply_ds:redact_reply_payload(Payload, Snapshot).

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

%% @doc 若接收方是 Bot，异步推送消息到其 webhook URL
%% fire-and-forget，不阻塞主路径；推送失败仅记日志
-spec maybe_webhook_push(integer(), integer(), binary(), map()) -> ok.
maybe_webhook_push(FromUid, ToId, MsgId, Data) ->
    case bot_ds:is_bot(ToId) of
        true ->
            FromUser = #{<<"user_id">> => FromUid},
            %% RT-P2-05（2026-08-27）：E2EE 会话里 payload 是密文二进制而非 map，
            %% bot webhook 本不支持端到端加密消息——跳过推送，不在 badmap 上崩。
            case maps:get(<<"payload">>, Data, #{}) of
                Payload when is_map(Payload) ->
                    Text = maps:get(<<"text">>, Payload, <<>>),
                    Msg = #{
                        <<"msg_id">> => MsgId,
                        <<"msg_type">> => maps:get(<<"msg_type">>, Data, <<"text">>),
                        <<"text">> => Text,
                        <<"chat_id">> => c2c_conv_key(FromUid, ToId)
                    },
                    bot_webhook_logic:push_message(ToId, FromUser, Msg);
                _ ->
                    ok
            end;
        false ->
            ok
    end.

%% @doc 生成 C2C conv_key（与 msg_archive 一致）
-spec c2c_conv_key(integer(), integer()) -> binary().
c2c_conv_key(A, B) when A < B ->
    <<"c2c:", (integer_to_binary(A))/binary, ":", (integer_to_binary(B))/binary>>;
c2c_conv_key(A, B) ->
    <<"c2c:", (integer_to_binary(B))/binary, ":", (integer_to_binary(A))/binary>>.
