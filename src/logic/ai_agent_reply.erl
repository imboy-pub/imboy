-module(ai_agent_reply).

%%%
% Agent C2C 回复分派 / Agent C2C reply dispatch（Phase 1 T1.4）
%
% 复用 msg_c2s_logic:c2s_to_external 的「异步调 LLM → 投递响应」骨架思路，
% 但作为 msg_c2c_logic:c2c/3 的旁路：人给 agent 发私聊 → 触发 LLM → 回投 agent→human。
% 核心通道只在 allow 分支尾部 fire-and-forget 调用 maybe_dispatch/3，不改变原返回值。
%
% E2EE 红线：服务端绝不解密 ciphertext 做 AI。E2EE 消息一律跳过（不触发）。
%%%

-export([maybe_dispatch/3]).
%% 供内部 async 闭包与测试调用
-export([run_and_reply/5]).
%% PG30 审计 D1 回归需要直测投递编排的 stage 失败分支
-export([do_deliver_reply/5]).

-include("log.hrl").

%% @doc C2C 旁路：若 ToId 是启用中的 agent 且消息为非 E2EE 文本，异步触发 LLM 回复。
%% 对普通 C2C（非 agent / E2EE / 无文本）无副作用，恒返回 ok（fire-and-forget）。
-spec maybe_dispatch(integer(), integer(), map()) -> ok.
maybe_dispatch(FromUid, ToId, Data) ->
    %% 故障隔离：agent 回复旁路的任何异常绝不能拖垮正常 C2C 投递。
    try
        do_maybe_dispatch(FromUid, ToId, Data)
    catch
        Class:Reason ->
            ok = ?ERROR_LOG("[AGENT_REPLY_GUARD] to=~p ~p:~p~n", [ToId, Class, Reason]),
            ok
    end.

-spec do_maybe_dispatch(integer(), integer(), map()) -> ok.
do_maybe_dispatch(FromUid, ToId, Data) ->
    case ai_agent_prompt:is_e2ee(Data) of
        true ->
            % E2EE 红线：不解密、不做 AI
            ok;
        false ->
            case ai_agent_prompt:extract_text(Data) of
                <<>> ->
                    % 非文本（图片/文件/位置等）不触发
                    ok;
                Text ->
                    case ai_agent_ds:is_agent(ToId) of
                        {true, Agent} ->
                            dispatch(FromUid, ToId, Agent, Text);
                        false ->
                            ok
                    end
            end
    end.

%% ===================================================================
%% Internal
%% ===================================================================

-spec dispatch(integer(), integer(), map(), binary()) -> ok.
dispatch(FromUid, ToId, Agent, Text) ->
    %% 金钱 DoS 闸门：LLM 调用前限流（唯一 choke point，C2G 接线后走同一闸门）。
    %% deny 时静默丢弃——不回复、不花钱、不给攻击者信号。
    case agent_rate_limiter:allow(ToId, FromUid) of
        allow ->
            do_dispatch(FromUid, ToId, Agent, Text);
        {deny, Reason} ->
            ok = ?WARN_LOG("[AGENT_RATE_LIMITED] agent=~p from=~p reason=~p~n", [
                ToId, FromUid, Reason
            ]),
            ok
    end.

-spec do_dispatch(integer(), integer(), map(), binary()) -> ok.
do_dispatch(FromUid, ToId, Agent, Text) ->
    Provider = maps:get(<<"provider">>, Agent, <<>>),
    case imboy_llm_registry:lookup(Provider) of
        {ok, #{module := Mod, opts := Opts0}} ->
            Opts = ai_agent_prompt:merge_model(Opts0, Agent),
            Messages = ai_agent_prompt:build_messages(Agent, Text),
            % 异步：不阻塞发送者的 C2C 处理
            elib_async:async(fun() ->
                ?MODULE:run_and_reply(Mod, Opts, FromUid, ToId, Messages)
            end),
            ok;
        undefined ->
            ok = ?ERROR_LOG("[AGENT_REPLY] provider not found: ~p~n", [Provider]),
            ok
    end.

%% @doc 调 LLM 并把结果作为 C2C 从 agent 回投给 human（async 闭包体，独立导出便于测试）
%% 流式开关（llm_stream_enabled）+ provider 支持流式时走逐字流式，否则一次性回复。
-spec run_and_reply(module(), map(), integer(), integer(), [map()]) -> ok.
run_and_reply(Mod, Opts, FromUid, ToId, Messages) ->
    case llm_stream:stream_capable(Mod) of
        true ->
            run_and_reply_stream(Mod, Opts, FromUid, ToId, Messages);
        false ->
            run_and_reply_sync(Mod, Opts, FromUid, ToId, Messages)
    end.

%% 一次性回复（原路径）
-spec run_and_reply_sync(module(), map(), integer(), integer(), [map()]) -> ok.
run_and_reply_sync(Mod, Opts, FromUid, ToId, Messages) ->
    case Mod:chat(ToId, Messages, Opts) of
        {ok, RespMap} when is_map(RespMap) ->
            Result = maps:get(<<"result">>, RespMap, <<>>),
            deliver_reply(FromUid, ToId, Result);
        {error, Reason} ->
            ok = ?ERROR_LOG("[AGENT_REPLY_FAILED] to=~p reason=~p~n", [ToId, Reason]),
            ok
    end.

%% 流式回复：逐个 delta 节流后 imboy_syn:publish 直推 ephemeral stream_delta 帧
%% （不落库/不 ACK/不重试），流结束用同一 id 走 deliver_reply 定稿落库。
-spec run_and_reply_stream(module(), map(), integer(), integer(), [map()]) -> ok.
run_and_reply_stream(Mod, Opts, FromUid, ToId, Messages) ->
    StreamId = elib_uuid:gen_v7(),
    Ctx = #{
        stream_id => StreamId,
        target_uid => FromUid,
        from => ec_cnv:to_binary(ToId),
        to => ec_cnv:to_binary(FromUid),
        type => <<"C2C">>
    },
    StreamFun = fun(Delta) -> llm_stream:push(Ctx, Delta) end,
    case Mod:chat_stream(ToId, Messages, Opts, StreamFun) of
        {ok, RespMap} when is_map(RespMap) ->
            llm_stream:flush_tail(Ctx),
            Result = maps:get(<<"result">>, RespMap, <<>>),
            %% 定稿复用 StreamId：前端主键去重 → update 替换流式气泡
            deliver_reply(FromUid, ToId, StreamId, Result);
        {error, Reason} ->
            ok = ?ERROR_LOG("[AGENT_REPLY_STREAM_FAILED] to=~p reason=~p~n", [ToId, Reason]),
            %% 兜底：flush 残留 + 把已累积部分作为定稿发出（同 id），避免气泡永不定稿
            llm_stream:flush_tail(Ctx),
            deliver_reply(FromUid, ToId, StreamId, llm_stream:full_text(Ctx))
    end.

%% 构建 C2C 回复消息（agent→human）并经既有投递骨架发送（一次性路径：新生成 id）
-spec deliver_reply(integer(), integer(), binary()) -> ok.
deliver_reply(FromUid, ToId, Result) ->
    ReplyMsgId = elib_uuid:gen_v7(),
    deliver_reply(FromUid, ToId, ReplyMsgId, Result).

%% 用指定 MsgId 定稿：流式路径复用 StreamId，令 stream_delta 与定稿共享 id
-spec deliver_reply(integer(), integer(), binary(), binary()) -> ok.
deliver_reply(_FromUid, _ToId, _MsgId, <<>>) ->
    ok;
deliver_reply(FromUid, ToId, MsgId, Result) ->
    Content = elib_str:replace_single_quote(Result),
    %% text/content 双键：兼容不同渲染消费者
    PayloadMap = #{<<"text">> => Content, <<"content">> => Content},
    PayloadJson = jsone:encode(PayloadMap, [native_utf8]),
    %% 透明 AI 豁免（2026-09-09）：agent 产生的回复按产品设计为明文——AI 助手
    %% 绝不进入端到端加密会话（docs/explanation/ai-companion-flutter-ui.md
    %% 「E2EE 红线」，广场透明卡向用户明示）。agent 无设备私钥，不存在
    %% 「加密后再发」的路；原 fail-closed 门在 required/compliance 部署下
    %% 会吞掉全部回复（[AGENT_REPLY_BLOCKED]），导致 AI 广场对话静默无响应，
    %% 故 agent 来源的 C2C 写恒放行。发送链的人→agent 方向豁免收口在
    %% msg_c2c_logic:validate_agent_peer_c2c_write/5（仅对端是 agent 时放行）。
    do_deliver_reply(FromUid, ToId, MsgId, PayloadMap, PayloadJson).

%% @private 过门后的实际投递。
%%
%% B-30：此前只调 message_ds:send_next —— 那只推 imboy_syn 里的**在线**设备，
%% 不写 staging / msg_c2c / archive。用户切后台或断网时 agent 的回复**永久丢失**，
%% 且离线 pull 拉不到、历史里也没有。演示能过、生产必挂的典型。
%% 修法照 ai_agent_proactive:do_send_text/4（同一问题已在那边修好）：
%% 先 stage 写 staging 表（同步安全），再 enqueue 触发 msg_store_worker
%% claim staging → 写 msg_c2c，最后才 send_next 推在线设备。
-spec do_deliver_reply(integer(), integer(), binary(), map(), binary()) -> ok.
do_deliver_reply(FromUid, ToId, MsgId, PayloadMap, PayloadJson) ->
    %% 命名警告：本模块的 FromUid 是**收消息的人类**，ToId 是 agent。
    %% 落库的 from_id/to_id 必须按"消息方向"填，不能照抄变量名。
    NowTs = elib_dt:now(),
    %% PG30 审计 D1：staging 失败不得照常 enqueue+send_next——那会造成
    %% 「在线设备可见但历史/离线补拉无此消息」的静默丢失与误报成功
    %% （staging 无行 → 恢复后无物可补）。duplicate=此前 stage 已落（崩溃于
    %% stage 与 enqueue 之间），补投递是正确的恢复语义。
    case
        msg_store_ds:stage(
            <<"c2c">>, MsgId, <<"text">>, <<>>, null, PayloadJson, ToId, FromUid, NowTs, NowTs
        )
    of
        {ok, _NewOrDuplicate} ->
            do_deliver_reply_enqueue(FromUid, ToId, MsgId, PayloadMap, NowTs);
        StageError ->
            ok = ?ERROR_LOG(
                "[AGENT_REPLY_STAGE_FAILED] msg=~p human_to=~p agent_from=~p stage=~p~n",
                [MsgId, FromUid, ToId, StageError]
            ),
            ok
    end.

do_deliver_reply_enqueue(FromUid, ToId, MsgId, PayloadMap, NowTs) ->
    msg_store_ds:enqueue(<<"c2c">>, MsgId, #{
        payload => PayloadMap,
        from_id => ToId,
        to_id => FromUid,
        created_at => NowTs,
        server_ts => NowTs
    }),
    Msg = #{
        <<"id">> => MsgId,
        <<"type">> => <<"C2C">>,
        <<"from">> => ec_cnv:to_binary(ToId),
        <<"to">> => ec_cnv:to_binary(FromUid),
        <<"msg_type">> => <<"text">>,
        <<"payload">> => PayloadMap,
        <<"created_at">> => elib_dt:millisecond()
    },
    MsgJson = jsone:encode(Msg, [native_utf8]),
    MsLi = elib_retry_config:intervals(<<"c2c">>),
    message_ds:send_next(FromUid, MsgId, MsgJson, MsLi),
    ok.
