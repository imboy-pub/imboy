-module(messaging_logic).
-dialyzer({nowarn_function, [offline_ack/4]}).

-export([
    offline/6,
    offline/7,
    offline_s2c_section/4,
    offline_ack/4,
    read_stats/2,
    history/5,
    history/6,
    history_context/6,
    history_actions/3,
    history_backfill/6,
    message_result/4,
    reaction_add/4,
    reaction_remove/4,
    reaction_list/2,
    route_ws/5
]).

%% 供 msg_c2s_logic:handle_sync 等模块复用的工具函数
-export([encode_history_msg/2, next_seq_from_rows/2, process_message/1]).

%% E2EE per-device fan-out 信封过滤（发生率压降路径2）；纯判定函数导出供 eunit
-export([c2c_deliverable_to_device/3]).

-include("error_code.hrl").
-include("log.hrl").

%% ARCH-01：本模块此前多个函数直接签名 cowboy_req:req() 并解析
%% cowboy_req:parse_qs/elib_req:body，越界承担了 handler 职责。
%% HTTP 参数解析与响应封装已上移至 msg_handler，本模块函数一律收纯参数、
%% 返回 {ok, Payload} | {ok, Payload, Msg} | {error, Reason} | {error, Reason, Code}。

-spec offline(
    integer(), non_neg_integer(), non_neg_integer(), non_neg_integer(), non_neg_integer(), binary()
) ->
    map().
offline(CurrentUid, Limit, C2CLastMsgAtInt, C2GLastMsgAtInt, S2CLastMsgAtInt, DID) ->
    offline(CurrentUid, Limit, C2CLastMsgAtInt, C2GLastMsgAtInt, S2CLastMsgAtInt, DID, undefined).

offline(CurrentUid, Limit, C2CLastMsgAtInt, C2GLastMsgAtInt, S2CLastMsgAtInt, RequestedDid, Cursor) ->
    %% 【P0-1】可选 did：客户端携带时 C2C/S2C 按设备过滤（排除本设备已确认的消息）；
    %% 缺省保持按 uid 的旧语义（旧客户端零破坏）
    %% cowboy 把无值参数（裸 `?did`）解析成原子 true；DID 的权威形态是 binary，
    %% 非 binary 一律按「未携带」处理——否则 ds 层的 is_binary 守卫会把它静默
    %% 降级成无时间过滤的 uid 级读取（C2C R01 与 R01-S2C 的设备分支同病）。
    DID =
        case RequestedDid of
            _ when is_binary(RequestedDid) -> RequestedDid;
            _ -> <<>>
        end,
    C2CLastMsgAt = ms_to_since_ts(C2CLastMsgAtInt),
    %% R01（IMBOY-TIMEZONE-REPAIR-V1）：带 DID 的 C2C 拉取改为「按设备未 ACK
    %% 集合」语义——消除 created_at >= 客户端游标的过滤条件。服务端在客户端
    %% 保存游标之后新接受的晚到旧 created_at 消息（客户端时钟偏移/重试）不再
    %% 被漏取；ACK 收缩未确认集合保证重复拉取有界（不会无限重取）。
    %% DID 缺省的旧客户端保持时间游标语义不变（协议兼容）。
    C2cSince =
        case DID of
            <<>> -> C2CLastMsgAt;
            _ -> undefined
        end,
    C2CMsgs = read_c2c_offline_page(CurrentUid, DID, Limit, C2cSince, 3),
    %% C2C 计数放在读取+过滤之后（同 R01-S2C 先读后数）：带 DID 的过滤会把本设备
    %% 不可投递行按 (uid, did) 标记已确认，count 与 list 落在同一 pending 集上。
    CountC2CMsg = msg_c2c_ds:count_offline_pending(CurrentUid, C2cSince, DID),
    ProcessedC2CMsgs = [
        process_message(
            redact_c2c_quote(Msg, {
                maps:get(<<"reply_to_msg_id">>, Msg, null),
                maps:get(<<"reply_to_from_id">>, Msg, null),
                maps:get(<<"reply_snippet">>, Msg, null)
            })
        )
     || Msg <- C2CMsgs
    ],
    %% 空页但有 pending：has_more 守卫会把本轮「完成」静默化（旧版是响亮的
    %% no-cursor-progress 失败）——无 DID 的旧路径行永不标记、阻塞会持续，须留
    %% 观测面（带 DID 的阻塞行已被读取时标记，通常自愈，此日志同帧可对照）。
    case ProcessedC2CMsgs =:= [] andalso CountC2CMsg > 0 of
        false ->
            ok;
        true ->
            ok = ?INFO_LOG([c2c_empty_page_blocked_pending, CurrentUid, DID, CountC2CMsg])
    end,
    #{
        <<"c2c">> =>
            #{
                <<"has_more">> =>
                    has_more_after_filter(ProcessedC2CMsgs, CountC2CMsg),
                <<"next_last_msg_at">> =>
                    calculate_next_last_msg_at(ProcessedC2CMsgs, C2CLastMsgAtInt),
                %% GAP-4（M08 冻结稿 §2）：响应级 committed_seq 观测（PG msg_store
                %% 会话 max，L3 owner；行不加列——行已带 conv_seq）。
                <<"committed_seq">> => msg_c2c_read_model_ds:pg_committed_seq(CurrentUid),
                <<"total">> => CountC2CMsg,
                <<"list">> => ProcessedC2CMsgs
            },
        <<"c2g">> => offline_group_section(CurrentUid, Limit, C2GLastMsgAtInt, Cursor),
        <<"s2c">> => offline_s2c_section(CurrentUid, DID, Limit, S2CLastMsgAtInt)
    }.

-spec offline_s2c_section(pos_integer(), binary(), pos_integer(), non_neg_integer()) -> map().
offline_s2c_section(CurrentUid, DID, Limit, S2CLastMsgAtInt) ->
    %% For a bound device use its pending ACK set, independent of client clock.
    S2cSince =
        case DID of
            <<>> -> ms_to_since_ts(S2CLastMsgAtInt);
            _ -> undefined
        end,
    Read = fun() -> msg_s2c_ds:read_offline_page(CurrentUid, DID, Limit, S2cSince) end,
    S2CMsgs = pending_after_delete_acks(CurrentUid, DID, Read),
    %% S2C 计数放在读取之后：带 DID 的读取会把本设备已无权接收的行（如退群后的
    %% 群通知）按 (uid, did) 标记已确认（msg_s2c_ds:read_msg_for_device/4），先读
    %% 后数让 count 与 list 落在同一 pending 集上——否则这些行「数得到、读不出」，
    %% has_more 会被永久钉成 true（客户端按「无游标进度」失败处理）。
    CountS2CMsg = msg_s2c_ds:count_offline_pending(CurrentUid, S2cSince, DID),

    ProcessedS2CMsgs = [process_message(Msg) || Msg <- S2CMsgs],
    %% 空页但有 pending：has_more 守卫会把本轮「完成」静默化（旧版是响亮的
    %% no-cursor-progress 失败）——无 DID 的旧路径行永不标记、阻塞会持续，须留
    %% 观测面（带 DID 的阻塞行已被读取时标记，通常自愈，此日志同帧可对照）。
    case ProcessedS2CMsgs =:= [] andalso CountS2CMsg > 0 of
        false ->
            ok;
        true ->
            ok = ?INFO_LOG([s2c_empty_page_blocked_pending, CurrentUid, DID, CountS2CMsg])
    end,

    #{
        <<"has_more">> => has_more_after_filter(ProcessedS2CMsgs, CountS2CMsg),
        <<"next_last_msg_at">> => calculate_next_last_msg_at(ProcessedS2CMsgs, S2CLastMsgAtInt),
        <<"total">> => CountS2CMsg,
        <<"list">> => ProcessedS2CMsgs
    }.

%% A device can ACK the WAL event while its PG delivery marker is still
%% queued. Only re-read pages with projected deletes, after the ACK fence.
pending_after_delete_acks(Uid, Did, Read) ->
    Rows = Read(),
    case Did =/= <<>> andalso lists:any(fun msg_journal_s2c_device_ack:projected_delete/1, Rows) of
        false ->
            Rows;
        true ->
            case application:get_env(imboy, journal_lease_tenant) of
                {ok, {dedicated, Tenant}} when is_binary(Tenant), byte_size(Tenant) > 0 ->
                    Partition = imboy_journal_s2c_delete:receipt_partition(Tenant, Uid),
                    case msg_journal_projector:partition_caught_up(Partition) of
                        true -> Read();
                        false -> error({offline_read_failed, s2c_ack_projection_pending})
                    end;
                _ ->
                    error({offline_read_failed, s2c_ack_tenant_unavailable})
            end
    end.

offline_group_section(_Uid, _Limit, _LastAt, {journal, Page}) ->
    Page;
offline_group_section(CurrentUid, Limit, C2GLastMsgAtInt, Cursor) ->
    C2GLastMsgAt = ms_to_since_ts(C2GLastMsgAtInt),
    %% R01：v2 cursor 的 per-group 投递进度 marks 只解析一次（两处消费：
    %% count 与 read；绑定名字不同避免 unsafe variable）
    C2gV2 = c2g_v2_marks(Cursor),
    CountC2GMsg =
        case C2gV2 of
            {ok, MarksCount} ->
                c2g_v2_count(CurrentUid, MarksCount);
            error ->
                case Cursor of
                    undefined -> get_c2g_msg_count(CurrentUid, C2GLastMsgAt);
                    _ -> msg_c2g_ds:count_pending_after(CurrentUid, Cursor)
                end
        end,
    C2GMsgs =
        case C2gV2 of
            {ok, MarksRead} ->
                c2g_v2_read(CurrentUid, MarksRead, Limit);
            error ->
                case Cursor of
                    undefined -> msg_c2g_ds:read_msg(CurrentUid, Limit, C2GLastMsgAt);
                    _ -> msg_c2g_ds:read_msg_after(CurrentUid, Limit, Cursor)
                end
        end,
    Processed = [process_message(Msg) || Msg <- C2GMsgs],
    #{
        <<"has_more">> => length(Processed) < CountC2GMsg,
        <<"next_last_msg_at">> => calculate_next_last_msg_at(Processed, C2GLastMsgAtInt),
        <<"next_cursor">> => next_c2g_cursor(C2GMsgs, Cursor),
        <<"total">> => CountC2GMsg,
        <<"list">> => Processed
    }.

%% @private 空过滤页没有游标/ACK 进度；只有非空页才允许报告 has_more。
has_more_after_filter([_ | _] = Messages, Count) ->
    length(Messages) < Count;
has_more_after_filter([], _Count) ->
    false.

%% v2 next_cursor：每群推进到本次返回的最大 conv_seq，且不超过该群的
%% 安全推进边界 B（R02）——跨群投递进度基于服务端权威 seq，不再依赖
%% 客户端 created_at；无返回行的群保持原游标（不回退、不推断 gap）。
next_c2g_cursor(Msgs, {marks, Marks}) when is_list(Msgs) ->
    %% P2（审查发现修复轮）：需要 B 边界的群一次性批量取（单事务单 SQL），
    %% 消除逐群独立 with_tx 的串行查询放大；批量语义与逐群 safe_head 一致。
    Heads = c2g_batch_safe_heads(Marks, Msgs),
    Marks2 = [c2g_advance_mark(Mark, Msgs, Heads) || Mark <- Marks],
    msg_offline_cursor:encode({marks, Marks2});
next_c2g_cursor([], Cursor) ->
    msg_offline_cursor:encode(Cursor);
next_c2g_cursor(Msgs, _Cursor) ->
    Last = lists:last(Msgs),
    case {maps:get(<<"created_at">>, Last, undefined), maps:get(<<"msg_id">>, Last, undefined)} of
        {At, Id} when is_binary(At), is_binary(Id) -> msg_offline_cursor:encode({At, Id});
        {Ms, Id} when is_integer(Ms), is_binary(Id) ->
            msg_offline_cursor:encode({elib_dt:to_rfc3339(Ms, millisecond), Id});
        _ ->
            <<>>
    end.

%% ===================================================================
%% R01（IMBOY-TIMEZONE-REPAIR-V1）：C2G 离线同步进度脱离客户端创建时间
%% ===================================================================

%% 识别 v2 cursor（per-group 投递进度 marks）。v1 {At, Id} 与 undefined 均返回 error。
-spec c2g_v2_marks(term()) -> {ok, [{integer(), integer()}]} | error.
c2g_v2_marks({marks, Marks}) when is_list(Marks), Marks =/= [] ->
    {ok, Marks};
c2g_v2_marks(_) ->
    error.

%% v2 total：各群 seq 游标之后的待投递行数之和（群级授权谓词内）
c2g_v2_count(Uid, Marks) ->
    msg_c2g_ds:count_after_marks(Uid, Marks).

%% v2 读取：按 marks 稳定顺序逐群取 conv_seq > 游标的行，跨群顺序填满 Limit
%% （总页额有界）；单群游标推进由 next_c2g_cursor_v2 按 B 边界钳制。
c2g_v2_read(Uid, Marks, Limit) ->
    c2g_v2_read(Uid, Marks, Limit, []).

c2g_v2_read(_Uid, _Marks, Rest, Acc) when Rest =< 0 ->
    lists:reverse(Acc);
c2g_v2_read(_Uid, [], _Rest, Acc) ->
    lists:reverse(Acc);
c2g_v2_read(Uid, [{Gid, Seq} | Tail], Rest, Acc) ->
    case msg_c2g_ds:read_after_seq(Uid, Rest, {Gid, Seq}) of
        [] ->
            c2g_v2_read(Uid, Tail, Rest, Acc);
        Rows ->
            c2g_v2_read(Uid, Tail, Rest - length(Rows), lists:reverse(Rows, Acc))
    end.

%% v2 next_cursor：每群推进到本次返回的最大 conv_seq，且不超过该群的
%% 安全推进边界 B（R02）——跨群投递进度基于服务端权威 seq，不再依赖
%% 客户端 created_at；无返回行的群保持原游标（不回退、不推断 gap）。
%% P2：收集本次确有新行（conv_seq > 游标）的群，一次批量取 B；
%% 无新行群的 B 不参与查询（与原逐群路径的按需取一致）。
c2g_batch_safe_heads(Marks, Msgs) ->
    Need = [Gid || {Gid, Seq} <- Marks, c2g_mark_new_seqs(Gid, Seq, Msgs) =/= []],
    case Need of
        [] ->
            #{};
        _ ->
            Items = [{msg_archive_ds:conv_key_c2g(Gid), Gid, 0} || Gid <- Need],
            case msg_archive_ds:safe_heads(<<"c2g">>, Items) of
                {ok, Heads} -> Heads;
                {error, Reason} -> error({c2g_offline_page_failed, Reason})
            end
    end.

%% 单群本次返回行中的新 conv_seq（原 c2g_advance_mark 内联逻辑抽出）。
c2g_mark_new_seqs(Gid, Seq, Msgs) ->
    %% v2 读取的行来自 msg_c2g 正文表（to_id = 群 id）；timeline 原始行才有 to_gid
    GidOf = fun(M) ->
        maps:get(<<"to_id">>, M, maps:get(<<"to_gid">>, M, null))
    end,
    [
        S
     || M <- Msgs,
        GidOf(M) =:= Gid,
        S <- [maps:get(<<"conv_seq">>, M, null)],
        is_integer(S),
        S > Seq
    ].

c2g_advance_mark({Gid, Seq}, Msgs, Heads) ->
    case c2g_mark_new_seqs(Gid, Seq, Msgs) of
        [] ->
            {Gid, Seq};
        Seqs ->
            %% 取 B 失败时与原实现一致：{ok,_} 模式匹配暴露异常（safe_heads
            %% 的 {error,_} 在此崩溃），静默降级会破坏投递进度合同。
            SafeHead = maps:get(msg_archive_ds:conv_key_c2g(Gid), Heads),
            {Gid, erlang:min(lists:max(Seqs), SafeHead)}
    end.

-spec read_stats(integer() | binary(), integer()) ->
    {ok, map()} | {error, binary(), integer()}.
read_stats(MsgId, CurrentUid) ->
    case msg_c2g_logic:read_stats(MsgId, CurrentUid) of
        {ok, ReadCount, TotalCount} ->
            {ok, #{
                <<"read_count">> => ReadCount,
                <<"total_count">> => TotalCount
            }};
        {error, not_found} ->
            {error, <<"消息不存在"/utf8>>, ?ERR_NOT_FOUND};
        {error, permission_denied} ->
            {error, <<"无权限访问该消息"/utf8>>, ?ERR_ACCESS_DENIED};
        {error, Reason} ->
            {error, elib_cnv:safe_to_binary(Reason), ?ERR_INTERNAL_SERVER_ERROR}
    end.

%%-------------------------------------------------------------------
%% @doc  消息历史查询（基于 conv_seq 游标）
%%
%% 仅在 msg_archive_enabled=true 且已执行 00000075 DDL 时有效。
%%
%% 参数：
%%   ChatType   : "c2c" | "c2g"
%%   PeerIdEnc  : TSID 格式的对方 uid（C2C）或 group_id（C2G），编码态 binary
%%   AfterSeq   : 上次最后消息的 conv_seq（首次传 0）
%%   Limit      : 每次返回条数（调用方需先夹到 <=100）
%%
%% 返回：
%%   {ok, #{messages, next_seq, has_more, conv_key}} | {error, Reason, Code}
%% @end
%%-------------------------------------------------------------------
-spec history(integer(), binary(), binary(), non_neg_integer(), pos_integer(), binary()) ->
    {ok, map()} | {error, binary(), integer()}.
%% 兼容包装：不带 did 的旧语义（did=<<>> 时信封过滤 fail-open 原样下发）
history(CurrentUid, ChatType, PeerIdEnc, AfterSeq, Limit) ->
    history(CurrentUid, ChatType, PeerIdEnc, AfterSeq, Limit, <<>>).

history(CurrentUid, ChatType, PeerIdEnc, AfterSeq, Limit, DID) ->
    %% P1（审查发现修复轮）：scope 校验/错误映射骨架提取为 run_history_scope/4，
    %% 两路径纯重构零行为变化（错误元组形态、响应键集、钳制语义逐一保持）。
    run_history_scope(
        CurrentUid,
        ChatType,
        PeerIdEnc,
        fun(ConvKey, MinSeq, PeerA, PeerB) ->
            %% E2EE-2026-012（Task 8/LT-03）：游标钳制到授权下界——
            %% seq=0 / 负数 / 越界游标都不能读穿 join boundary。
            AfterSeq2 = erlang:max(AfterSeq, MinSeq - 1),
            %% R02/D05：行查询与 B 边界同一数据库事务（一致快照）；
            %% next_seq 不得超过仍可重试的已接受低序号（B 不越过）。
            ChatTypeBin = chat_type_bin(ChatType),
            case
                msg_archive_ds:safe_history(
                    ConvKey, AfterSeq2, Limit + 1, ChatTypeBin, PeerA, PeerB
                )
            of
                {ok, Rows0, SafeHead, TerminalGaps} ->
                    HasMore = length(Rows0) > Limit,
                    Rows = lists:sublist(Rows0, Limit),
                    %% 路径2：per_device 信封无本机 DID 的收件行不下发。
                    %% next_seq 仍按**全量行**（含被滤行）推进——滤行位于游标
                    %% 之后，后续拉取天然不会再取到；再经 B 钳制（不越过
                    %% 暂未归档的已接受低序号）且只进不退（>= AfterSeq）。
                    Messages = history_deliver_msgs(Rows, DID, CurrentUid),
                    NextSeqRaw = next_seq_from_rows(Rows, AfterSeq),
                    NextSeq =
                        erlang:min(
                            erlang:max(NextSeqRaw, AfterSeq), erlang:max(SafeHead, AfterSeq)
                        ),
                    %% blocked：正式表已有高于 B 的行（被非终态 staging 行钳住），
                    %% 客户端应等待下一轮增量，不得自行推断 gap。
                    Blocked = NextSeqRaw > SafeHead,
                    Gaps = build_history_gaps(MinSeq, AfterSeq2, TerminalGaps),
                    {ok,
                        history_payload(Messages, NextSeq, HasMore, ConvKey, #{
                            <<"safe_head">> => SafeHead,
                            <<"blocked">> => Blocked,
                            <<"gaps">> => Gaps
                        })};
                {error, Reason} ->
                    history_unavailable(Reason)
            end
        end
    ).

%%-------------------------------------------------------------------
%% @doc R02/D05：晚到补齐的有界范围补取。
%%
%% 对修复前已保存过大 next_seq（过冲）的客户端：在 (AfterSeq, SafeHead]
%% 显式重扫已归档行（晚到的低序号在其中），按 msg_id 去重由调用方负责、
%% 每次扫描跨度受 backfill_range_limit() 约束、批次 = Limit、终点 = SafeHead、
%% 恢复位置 = 返回 next_seq（has_more 时以 next_seq 续扫，直至 >= safe_head）。
%% 遵守与 history 相同的授权（群代际下界）与 DID 信封过滤。
%%-------------------------------------------------------------------
-spec history_backfill(integer(), binary(), binary(), non_neg_integer(), pos_integer(), binary()) ->
    {ok, map()} | {error, binary(), integer()}.
history_backfill(CurrentUid, ChatType, PeerIdEnc, AfterSeq, Limit, DID) ->
    run_history_scope(
        CurrentUid,
        ChatType,
        PeerIdEnc,
        fun(ConvKey, MinSeq, PeerA, PeerB) ->
            AfterSeq2 = erlang:max(AfterSeq, MinSeq - 1),
            ChatTypeBin = chat_type_bin(ChatType),
            case msg_archive_ds:backfill(ConvKey, AfterSeq2, Limit, ChatTypeBin, PeerA, PeerB) of
                {ok, Rows, NextSeq, HasMore} ->
                    Messages = history_deliver_msgs(Rows, DID, CurrentUid),
                    {ok,
                        history_payload(Messages, NextSeq, HasMore, ConvKey, #{
                            <<"range_limit">> => msg_archive_repo:backfill_range_limit()
                        })};
                {error, Reason} ->
                    history_unavailable(Reason)
            end
        end
    ).

-spec history_actions(pos_integer(), non_neg_integer(), pos_integer()) ->
    {ok, map()} | {error, binary(), integer()}.
history_actions(CurrentUid, After, Limit) ->
    case msg_c2c_ds:history_actions(CurrentUid, After, Limit) of
        {ok, Results, Next, HasMore} ->
            Rows = [Row || {_, Row} <- Results, is_map(Row)],
            %% Authoritative action rows contain plaintext or a redacted
            %% tombstone. Apply the same quote-visibility projection as history.
            Messages = history_deliver_msgs(Rows, <<>>, CurrentUid),
            ByTarget = maps:from_list([
                {{Id, From, To}, Message#{<<"conv_seq">> => integer_to_binary(Seq)}}
             || #{
                    <<"msg_id">> := Id,
                    <<"conv_seq">> := Seq,
                    <<"from">> := From,
                    <<"to">> := To
                } = Message <- Messages,
                is_integer(Seq),
                Seq > 0
            ]),
            {ok, #{
                <<"actions">> => [
                    #{
                        <<"action_seq">> => integer_to_binary(Seq),
                        <<"message">> => action_message(Row, ByTarget)
                    }
                 || {Seq, Row} <- Results
                ],
                <<"next_action_seq">> => integer_to_binary(Next),
                <<"has_more">> => HasMore
            }};
        {error, Reason} ->
            history_unavailable(Reason)
    end.

action_message(#{<<"msg_id">> := Id, <<"from_id">> := From, <<"to_id">> := To}, ByTarget) ->
    Key = {Id, message_ds:envelope_id_to_binary(From), message_ds:envelope_id_to_binary(To)},
    maps:get(Key, ByTarget, null);
action_message(null, _ByTarget) ->
    null.

-spec history_context(integer(), binary(), binary(), binary(), integer(), binary()) ->
    {ok, map()} | {error, binary(), integer()}.
history_context(Uid, ChatType, Peer, Target, Limit, DID) when
    is_integer(Uid),
    Uid > 0,
    is_binary(ChatType),
    is_binary(Peer),
    is_binary(Target),
    byte_size(Target) >= 1,
    byte_size(Target) =< 50,
    is_integer(Limit),
    is_binary(DID)
->
    case re:run(Target, <<"\\A[A-Za-z0-9_-]{1,50}\\z">>, [{capture, none}]) of
        match ->
            run_history_scope(Uid, ChatType, Peer, fun(ConvKey, MinSeq, PeerA, _PeerB) ->
                history_context_read(
                    ConvKey,
                    Target,
                    erlang:max(1, erlang:min(Limit, 100)),
                    ChatType,
                    Uid,
                    PeerA,
                    MinSeq,
                    DID
                )
            end);
        nomatch ->
            {error, <<"target_msg_id 格式无效"/utf8>>, ?ERR_BAD_REQUEST}
    end;
history_context(_Uid, _ChatType, _Peer, _Target, _Limit, _DID) ->
    {error, <<"历史上下文查询参数无效"/utf8>>, ?ERR_BAD_REQUEST}.

history_context_read(ConvKey, Target, Limit, ChatType, Uid, PeerA, MinSeq, DID) ->
    case config_ds:env(msg_archive_enabled, false) of
        true ->
            case
                msg_archive_ds:history_context(ConvKey, Target, Limit, ChatType, Uid, PeerA, MinSeq)
            of
                {ok, Rows} ->
                    Messages = history_deliver_msgs(Rows, DID, Uid),
                    HasTarget = lists:any(
                        fun(Message) -> maps:get(<<"msg_id">>, Message) =:= Target end, Messages
                    ),
                    case HasTarget of
                        true ->
                            {ok, #{
                                <<"conv_key">> => ConvKey,
                                <<"context_msg_id">> => Target,
                                <<"messages">> => Messages
                            }};
                        false ->
                            {error, <<"history_context_unavailable">>, ?ERR_MESSAGE_NOT_FOUND}
                    end;
                {error, permission_denied} ->
                    {error, <<"无权限访问该群消息历史"/utf8>>, ?ERR_ACCESS_DENIED};
                {error, Reason} ->
                    history_unavailable(Reason)
            end;
        _ ->
            history_unavailable(archive_disabled)
    end.

%% P1（审查发现修复轮）：history 与 history_backfill 共享的 scope 校验 +
%% 错误映射骨架。纯提取零行为变化：permission_denied → 403 文案、其余
%% 参数错 → 400 原文案，均与两函数原实现逐字一致。
%% P1 修复：Fun 的错误分支实际恒为三元组 {error, Binary, Code}
%% （两调用方均经 history_unavailable/字面量映射），spec 收窄对齐真实形状，
%% 防 dialyze 棘轮门新增告警。
-spec run_history_scope(
    integer(),
    binary(),
    binary(),
    fun(
        (binary(), integer(), integer(), integer() | {group_reader, pos_integer(), pos_integer()}) ->
            {ok, map()} | {error, binary(), integer()}
    )
) ->
    {ok, map()} | {error, binary(), integer()}.
run_history_scope(CurrentUid, ChatType, PeerIdEnc, Fun) ->
    case validate_history_scope(ChatType, PeerIdEnc, CurrentUid) of
        {error, permission_denied} ->
            {error, <<"无权限访问该群消息历史"/utf8>>, ?ERR_ACCESS_DENIED};
        {error, Reason} ->
            {error, Reason, ?ERR_BAD_REQUEST};
        {ok, ConvKey, MinSeq, PeerA, PeerB} ->
            Fun(ConvKey, MinSeq, PeerA, PeerB)
    end.

%% P1：两路径共同的下发行编码（路径2 DID 信封过滤 + 历史消息编码）。
history_deliver_msgs(Rows, DID, CurrentUid) ->
    RowsDeliver = filter_c2c_history_for_device(Rows, DID, CurrentUid),
    Snippets = msg_c2c_reply_ds:visible_reply_snippets([
        Id
     || #{<<"chat_type">> := <<"c2c">>, <<"msg_id">> := Id} <- RowsDeliver
    ]),
    %% F：读时为 groupSchedule 卡片补 schedule_status/end_time/schedule_updated_at
    %% （可选字段注入，fail-open，不改历史快照——见
    %% group_schedule_logic:enrich_history_messages/1）。
    group_schedule_logic:enrich_history_messages([
        encode_history_msg(CurrentUid, redact_history_quote(Row, Snippets))
     || Row <- RowsDeliver
    ]).

redact_history_quote(
    #{
        <<"chat_type">> := <<"c2c">>,
        <<"msg_id">> := Id,
        <<"from_id">> := From,
        <<"to_id">> := To,
        <<"payload">> := Payload
    } = Row,
    Snippets
) ->
    redact_c2c_quote(
        Row#{<<"payload">> := decode_history_jsonb(Payload)},
        maps:get({Id, From, To}, Snippets, null)
    );
redact_history_quote(Row, _Snippets) ->
    Row.

redact_c2c_quote(#{<<"payload">> := Payload} = Row, Snippet) ->
    PublicRow = maps:without(
        [<<"reply_to_from_id">>, <<"reply_to_msg_id">>, <<"reply_snippet">>], Row
    ),
    Source = msg_c2c_reply_ds:public_reply_source(maps:get(<<"msg_type">>, Row, <<>>), Snippet),
    maps:merge(
        PublicRow#{<<"payload">> := msg_c2c_reply_ds:redact_reply_payload(Payload, Snippet)}, Source
    );
redact_c2c_quote(Row, _Snippet) ->
    Row.

%% P1：两路径共同响应键（messages/next_seq/has_more/conv_key），差异键经 Extra 合并。
history_payload(Messages, NextSeq, HasMore, ConvKey, Extra) ->
    maps:merge(
        #{
            <<"messages">> => Messages,
            <<"next_seq">> => NextSeq,
            <<"has_more">> => HasMore,
            <<"conv_key">> => ConvKey
        },
        Extra
    ).

%% P3（审查发现修复轮）：gaps 构造自 history/6 原样抽出（纯提取零行为变化）：
%% 授权段 gap（1..MinSeq-1，仅当请求游标尚未越过该段）+ 归档终态空洞逐点列出。
build_history_gaps(MinSeq, AfterSeq2, TerminalGaps) ->
    [
        #{
            <<"from_seq">> => 1,
            <<"to_seq">> => MinSeq - 1,
            <<"reason">> => <<"authorization">>
        }
     || MinSeq > 1, AfterSeq2 < MinSeq - 1
    ] ++
        [
            #{
                <<"from_seq">> => Seq,
                <<"to_seq">> => Seq,
                <<"reason">> => Reason
            }
         || {Seq, Reason} <- TerminalGaps
        ].

%% P3-3（审查发现修复轮）：safe_history/backfill 归档查询失败原先被
%% `_Reason` 吞掉，两条路径失败不可区分且无日志。补 logger 级错误日志
%% 保留完整错误元组；对外文案与状态码不变（API 合同零变化）。
history_unavailable(permission_denied) ->
    {error, <<"无权限访问该群消息历史"/utf8>>, ?ERR_ACCESS_DENIED};
history_unavailable(Reason) ->
    ?ERROR_LOG([messaging_history_unavailable, Reason]),
    {error, <<"消息历史暂不可用，请确认服务已开启 msg_archive_enabled"/utf8>>, ?ERR_INTERNAL_SERVER_ERROR}.

chat_type_bin(<<"c2g">>) -> <<"c2g">>;
chat_type_bin(_) -> <<"c2c">>.

%% Positive archive evidence only: a missing/purged row never proves non-acceptance.
message_result(Uid, <<"c2s">>, Peer, Id) when is_binary(Peer), is_binary(Id) ->
    case
        byte_size(Peer) > 0 andalso byte_size(Peer) =< 128 andalso
            re:run(Id, <<"\\A[A-Za-z0-9_-]{1,50}\\z">>, [{capture, none}]) =:= match
    of
        false ->
            {error, <<"消息结果查询参数无效"/utf8>>, ?ERR_BAD_REQUEST};
        true ->
            Base = #{<<"message_id">> => Id, <<"chat_type">> => <<"c2s">>, <<"peer_id">> => Peer},
            case msg_c2s_ds:message_result(Uid, Peer, Id) of
                {ok, [#{<<"accepted">> := 1}]} -> {ok, Base#{<<"state">> => <<"committed">>}};
                {ok, []} -> {ok, Base#{<<"state">> => <<"unknown">>}};
                _ -> {error, <<"消息结果暂不可用"/utf8>>, ?ERR_INTERNAL_SERVER_ERROR}
            end
    end;
message_result(Uid, Type, Peer, Id) ->
    case valid_result_params(Type, Peer, Id) of
        false ->
            {error, <<"消息结果查询参数无效"/utf8>>, ?ERR_BAD_REQUEST};
        true ->
            case validate_history_params(Type, Peer, Uid) of
                {ok, ConvKey, MinSeq} ->
                    read_message_result(Uid, Type, Peer, Id, ConvKey, MinSeq);
                {error, permission_denied} ->
                    {error, <<"无权限访问该群消息"/utf8>>, ?ERR_ACCESS_DENIED};
                {error, Reason} ->
                    {error, Reason, ?ERR_BAD_REQUEST}
            end
    end.

valid_result_params(Type, Peer, Id) when is_binary(Peer), is_binary(Id) ->
    try binary_to_integer(Peer) of
        N when N > 0, N =< 9223372036854775807 ->
            integer_to_binary(N) =:= Peer andalso
                (Type =:= <<"c2c">> orelse Type =:= <<"c2g">>) andalso
                re:run(Id, <<"\\A[A-Za-z0-9_-]{1,50}\\z">>, [{capture, none}]) =:= match;
        _ ->
            false
    catch
        error:badarg -> false
    end;
valid_result_params(_, _, _) ->
    false.

read_message_result(Uid, Type, Peer, Id, ConvKey, MinSeq) ->
    Base = #{
        <<"message_id">> => Id,
        <<"chat_type">> => Type,
        <<"peer_id">> => binary_to_integer(Peer)
    },
    case
        msg_archive_ds:message_result_with_staging(
            Type, Uid, binary_to_integer(Peer), Id, ConvKey, MinSeq
        )
    of
        {ok, [#{<<"conv_seq">> := Seq}]} when is_integer(Seq), Seq > 0 ->
            {ok, Base#{<<"state">> => <<"committed">>, <<"conv_seq">> => Seq}};
        {ok, _} ->
            {ok, Base#{<<"state">> => <<"unknown">>}};
        {error, permission_denied} ->
            {error, <<"无权限访问该群消息"/utf8>>, ?ERR_ACCESS_DENIED};
        {error, _} ->
            {error, <<"消息结果暂不可用"/utf8>>, ?ERR_INTERNAL_SERVER_ERROR}
    end.

%% @private 验证参数并生成 conv_key
validate_history_params(<<"c2c">>, PeerIdEnc, CurrentUid) when PeerIdEnc =/= <<>> ->
    case parse_history_peer_id(PeerIdEnc) of
        {ok, PeerId} -> {ok, msg_archive_ds:conv_key_c2c(CurrentUid, PeerId), 0};
        {error, _} = Error -> Error
    end;
validate_history_params(<<"c2g">>, PeerIdEnc, CurrentUid) when PeerIdEnc =/= <<>> ->
    case parse_history_peer_id(PeerIdEnc) of
        {ok, Gid} ->
            %% F2/R2 共享授权谓词：仅当前 open 世代 start_seq 之后可见。
            case group_ds:authorize_group_history(CurrentUid, Gid) of
                {ok, #{start_seq := MinSeq}} ->
                    {ok, msg_archive_ds:conv_key_c2g(Gid), MinSeq};
                {error, denied} ->
                    {error, permission_denied}
            end;
        {error, _} = Error ->
            Error
    end;
validate_history_params(<<>>, _, _) ->
    {error, <<"缺少 chat_type 参数"/utf8>>};
validate_history_params(_, <<>>, _) ->
    {error, <<"缺少 peer_id 参数"/utf8>>};
validate_history_params(ChatType, _, _) ->
    {error, iolist_to_binary([<<"不支持的 chat_type: "/utf8>>, ChatType])}.

%% @private R02：带原始 peer 信息的授权校验（B 边界/补扫需要 per-conv 范围）。
%% 返回 {ok, ConvKey, MinSeq, PeerA, PeerB}：
%%   C2C → PeerA=CurrentUid, PeerB=对方 uid；C2G → PeerA=Gid, PeerB=已授权成员及世代下界。
validate_history_scope(<<"c2c">>, PeerIdEnc, CurrentUid) when PeerIdEnc =/= <<>> ->
    case parse_history_peer_id(PeerIdEnc) of
        {ok, PeerId} ->
            {ok, msg_archive_ds:conv_key_c2c(CurrentUid, PeerId), 0, CurrentUid, PeerId};
        {error, _} = Error ->
            Error
    end;
validate_history_scope(<<"c2g">>, PeerIdEnc, CurrentUid) when PeerIdEnc =/= <<>> ->
    case parse_history_peer_id(PeerIdEnc) of
        {ok, Gid} ->
            case group_ds:authorize_group_history(CurrentUid, Gid) of
                {ok, #{start_seq := MinSeq}} ->
                    {ok, msg_archive_ds:conv_key_c2g(Gid), MinSeq, Gid,
                        {group_reader, CurrentUid, MinSeq}};
                {error, denied} ->
                    {error, permission_denied}
            end;
        {error, _} = Error ->
            Error
    end;
validate_history_scope(ChatType, PeerIdEnc, CurrentUid) ->
    validate_history_params(ChatType, PeerIdEnc, CurrentUid).

%% 严格解析整数，拒绝 ec_cnv 对小数的舍入；保留 +9/0009 等十进制兼容格式。
parse_history_peer_id(Value) when is_binary(Value) ->
    try binary_to_integer(Value) of
        Id when Id > 0, Id =< 9223372036854775807 -> {ok, Id};
        _ -> {error, <<"peer_id 必须为有效的正整数"/utf8>>}
    catch
        error:badarg -> {error, <<"peer_id 必须为有效的正整数"/utf8>>}
    end;
parse_history_peer_id(_) ->
    {error, <<"peer_id 必须为有效的正整数"/utf8>>}.

%% @private 编码历史消息（from_id/to_id → TSID）
encode_history_msg(_CurrentUid, Row) ->
    FromId = maps:get(<<"from_id">>, Row, undefined),
    ToId = maps:get(<<"to_id">>, Row, undefined),
    GroupId = maps:get(<<"group_id">>, Row, undefined),
    Base = maps:without([history_action, <<"history_action">>], Row),
    Projected =
        case maps:get(history_action, Row, undefined) of
            edit -> Base#{<<"history_action">> => <<"edit">>};
            revoke -> Base#{<<"history_action">> => <<"revoke">>};
            group_edit -> Base#{<<"history_action">> => <<"group_edit">>};
            group_edit_revoked -> Base#{<<"history_action">> => <<"group_edit_revoked">>};
            group_edit_skipped -> Base#{<<"history_action">> => <<"group_edit_skipped">>};
            group_revoke_action -> Base#{<<"history_action">> => <<"group_revoke_action">>};
            group_revoke_skipped -> Base#{<<"history_action">> => <<"group_revoke_skipped">>};
            _ -> Base
        end,
    Row1 = Projected#{
        <<"e2ee">> => decode_history_jsonb(maps:get(<<"e2ee">>, Row, null)),
        <<"payload">> => decode_history_jsonb(maps:get(<<"payload">>, Row, null))
    },
    Row2 = maps:remove(<<"from_id">>, msg_journal_c2g_event:normalize_history_text(Row1)),
    Row3 = maps:remove(<<"to_id">>, Row2),
    Row4 = maps:remove(<<"group_id">>, Row3),
    Row5 =
        case FromId of
            undefined -> Row4;
            _ -> Row4#{<<"from">> => message_ds:envelope_id_to_binary(FromId)}
        end,
    Row6 =
        case ToId of
            null -> Row5;
            undefined -> Row5;
            _ -> Row5#{<<"to">> => message_ds:envelope_id_to_binary(ToId)}
        end,
    case GroupId of
        null -> Row6;
        undefined -> Row6;
        _ -> Row6#{<<"group_id">> => message_ds:envelope_id_to_binary(GroupId)}
    end.

%% epgsql returns jsonb columns as their JSON text representation. Decode them
%% before the HTTP response so history rows match live/offline message shapes.
decode_history_jsonb(Bin) when is_binary(Bin) ->
    try jsone:decode(Bin, [{object_format, map}]) of
        Value -> Value
    catch
        _:_ -> Bin
    end;
decode_history_jsonb(Value) ->
    Value.

%% @private 从返回行中提取最大 conv_seq 作为 next_seq
next_seq_from_rows([], AfterSeq) ->
    AfterSeq;
next_seq_from_rows(Rows, _AfterSeq) ->
    LastRow = lists:last(Rows),
    maps:get(<<"conv_seq">>, LastRow, 0).

-spec offline_ack(integer(), binary(), list(), binary()) ->
    {ok, map()} | {error, binary()}.
offline_ack(CurrentUid, Type, MsgIds, DID) ->
    ok =
        ?INFO_LOG(
            "Processing offline_ack for user: ~p, type: ~p, msg_count: ~p, did: ~p",
            [CurrentUid, Type, length(MsgIds), DID]
        ),

    case process_offline_ack(CurrentUid, Type, MsgIds, DID) of
        {ok, ProcessedCount} ->
            Payload =
                #{
                    <<"msg">> => <<"offline_messages_acknowledged">>,
                    <<"type">> => Type,
                    <<"processed_count">> => ProcessedCount,
                    <<"msg_ids_count">> => length(MsgIds)
                },
            ok =
                ?INFO_LOG(
                    "Offline ack processed successfully: ~p messages for user: ~p",
                    [ProcessedCount, CurrentUid]
                ),
            {ok, Payload};
        {error, Reason} ->
            ok =
                ?ERROR_LOG(
                    "Failed to process offline_ack for user: ~p, reason: ~p",
                    [CurrentUid, Reason]
                ),
            {error, Reason}
    end.

-spec route_ws(binary(), integer(), map(), binary(), binary()) -> ok | {reply, map()}.
route_ws(MsgId, CurrentUid, Data, Type, OriginalMsg) ->
    message_router_logic:route(MsgId, CurrentUid, Data, Type, OriginalMsg).

-spec reaction_add(integer(), binary() | undefined, binary(), binary() | undefined) ->
    {ok, map(), binary()} | {error, binary(), integer()}.
reaction_add(CurrentUid, MsgId, MsgType, Emoji) ->
    case {MsgId, Emoji} of
        {undefined, _} ->
            {error, <<"缺少消息ID参数"/utf8>>, ?ERR_BAD_REQUEST};
        {_, undefined} ->
            {error, <<"缺少emoji参数"/utf8>>, ?ERR_BAD_REQUEST};
        {_, <<>>} ->
            {error, <<"emoji不能为空"/utf8>>, ?ERR_BAD_REQUEST};
        _ ->
            case msg_reaction_logic:add(MsgId, MsgType, CurrentUid, Emoji) of
                {ok, Result} ->
                    Payload = #{
                        <<"msg_id">> => MsgId,
                        <<"emoji">> => Emoji,
                        <<"user_id">> => maps:get(<<"user_id">>, Result),
                        <<"created_at">> => maps:get(<<"created_at">>, Result)
                    },
                    {ok, Payload, <<"添加表情成功"/utf8>>};
                {error, {invalid_param, Msg}} ->
                    {error, Msg, ?ERR_BAD_REQUEST};
                {error, msg_not_found} ->
                    {error, <<"消息不存在"/utf8>>, ?ERR_MESSAGE_NOT_FOUND};
                {error, permission_denied} ->
                    {error, <<"无权限访问该消息"/utf8>>, ?ERR_ACCESS_DENIED};
                {error, not_group_member} ->
                    {error, <<"不是群成员"/utf8>>, ?ERR_NOT_GROUP_MEMBER};
                {error, Reason} ->
                    {error, Reason, ?ERR_INTERNAL_SERVER_ERROR}
            end
    end.

-spec reaction_remove(integer(), binary() | undefined, binary(), binary() | undefined) ->
    {ok, map(), binary()} | {error, binary(), integer()}.
reaction_remove(CurrentUid, MsgId, MsgType, Emoji) ->
    case {MsgId, Emoji} of
        {undefined, _} ->
            {error, <<"缺少消息ID参数"/utf8>>, ?ERR_BAD_REQUEST};
        {_, undefined} ->
            {error, <<"缺少emoji参数"/utf8>>, ?ERR_BAD_REQUEST};
        {_, <<>>} ->
            {error, <<"emoji不能为空"/utf8>>, ?ERR_BAD_REQUEST};
        _ ->
            case msg_reaction_logic:remove(MsgId, MsgType, CurrentUid, Emoji) of
                ok ->
                    Payload = #{
                        <<"msg_id">> => MsgId,
                        <<"emoji">> => Emoji
                    },
                    {ok, Payload, <<"移除表情成功"/utf8>>};
                {error, msg_not_found} ->
                    {error, <<"消息不存在"/utf8>>, ?ERR_MESSAGE_NOT_FOUND};
                {error, Reason} ->
                    {error, elib_cnv:safe_to_binary(Reason), ?ERR_INTERNAL_SERVER_ERROR}
            end
    end.

-spec reaction_list(binary() | undefined, binary()) ->
    {ok, map()} | {error, binary(), integer()}.
reaction_list(undefined, _MsgType) ->
    {error, <<"缺少 msg_id 参数"/utf8>>, ?ERR_BAD_REQUEST};
reaction_list(MsgId, MsgType) ->
    case msg_reaction_logic:list(MsgId, MsgType) of
        {ok, Result} ->
            {ok, Result};
        {error, Reason} ->
            {error, Reason, ?ERR_INTERNAL_SERVER_ERROR}
    end.

%% @doc 计算下一轮离线拉取游标：毫秒整数
%% D4 契约修复：客户端把返回值直接作为下次请求的 *_last_msg_at 回传，
%% 必须与请求参数同单位（毫秒整数）。历史实现直接回传行内 created_at
%% （RFC3339 字符串，timestamptz 经 epgsql_codec_rfc3339_bin 解码所得），
%% 与 rest-api-v1-catalog 声明的 (ms) 契约不符——客户端 int 解析恒失败、
%% 游标恒 0，每次都退化为全量拉取。
%% 列表为空或末行时间不可解析时回传入参游标（游标只进不退）。
-spec calculate_next_last_msg_at([map()], non_neg_integer()) -> non_neg_integer().
calculate_next_last_msg_at([], LastMsgAtInt) ->
    LastMsgAtInt;
calculate_next_last_msg_at(Msgs, LastMsgAtInt) when length(Msgs) > 0 ->
    LastMsg = lists:last(Msgs),
    case get_created_at(LastMsg) of
        Ms when is_integer(Ms), Ms > 0 ->
            Ms;
        CreatedAtBin when is_binary(CreatedAtBin) ->
            case elib_dt:rfc3339_to(CreatedAtBin, millisecond) of
                Ms when is_integer(Ms) ->
                    Ms;
                _ ->
                    LastMsgAtInt
            end;
        _ ->
            LastMsgAtInt
    end.

-spec get_created_at(map()) -> binary() | integer().
get_created_at(Msg) when is_map(Msg) ->
    maps:get(<<"created_at">>, Msg, 0).

%% @doc 将毫秒时间戳转换为 DS 层可接受的时间参数
%%  0 → undefined（DS 层不加时间过滤，返回全量）
%%  非零 → RFC3339 binary（DS 层用 created_at >= $2 过滤）
-spec ms_to_since_ts(non_neg_integer()) -> binary() | undefined.
ms_to_since_ts(0) -> undefined;
ms_to_since_ts(Ms) -> elib_dt:to_rfc3339(Ms, millisecond).

-spec get_c2g_msg_count(integer(), binary() | undefined) -> integer().
get_c2g_msg_count(Uid, LastMsgAt) ->
    msg_c2g_ds:count_unread_timeline_since(Uid, LastMsgAt).

-spec process_message(map()) -> map().
process_message(Msg) when is_map(Msg) ->
    FromId = maps:get(<<"from_id">>, Msg, undefined),
    ToId = maps:get(<<"to_id">>, Msg, undefined),

    Msg2 = maps:remove(<<"from_id">>, Msg),
    Msg3 = maps:remove(<<"to_id">>, Msg2),

    Msg4 =
        case FromId of
            undefined ->
                Msg3;
            _ ->
                Msg3#{<<"from">> => message_ds:envelope_id_to_binary(FromId)}
        end,

    case ToId of
        undefined ->
            Msg4;
        ToList when is_list(ToList) ->
            Msg4#{<<"to">> => ToList};
        _ ->
            Msg4#{<<"to">> => message_ds:envelope_id_to_binary(ToId)}
    end.

-spec process_offline_ack(integer(), binary(), list(), binary()) ->
    {ok, integer()} | {error, binary()}.
process_offline_ack(Uid, <<"c2c">>, MsgIds, DID) when is_binary(DID), DID =/= <<>> ->
    offline_ack_result(msg_operation_ds:ack_c2c_batch(MsgIds, Uid, DID), MsgIds);
process_offline_ack(Uid, <<"s2c">>, MsgIds, DID) when is_binary(DID), DID =/= <<>> ->
    offline_ack_result(msg_operation_ds:ack_s2c_batch(MsgIds, Uid, DID), MsgIds);
process_offline_ack(_Uid, <<"c2g">>, _MsgIds, _DID) ->
    {error, <<"journal_device_authority_required">>};
process_offline_ack(Uid, Type, MsgIds, _DID) ->
    case Type of
        <<"c2c">> ->
            Count = msg_c2c_ds:delete_by_msg_ids_and_to_id(MsgIds, Uid),
            {ok, Count};
        <<"s2c">> ->
            {error, <<"invalid_did">>};
        _ ->
            {error, <<"unsupported_message_type">>}
    end.

offline_ack_result({error, Reason}, _MsgIds) -> {error, Reason};
offline_ack_result(_Success, MsgIds) -> {ok, length(MsgIds)}.

%% ===================================================================
%% E2EE per-device fan-out 信封过滤（发生率压降路径2）
%% ===================================================================

%% @doc 下发前过滤：C2C per_device fan-out 信封里没有请求设备 DID 的
%% **收件**消息不下发——密文构造时就不含该设备的信封，客户端恢复密钥也
%% 永远解不开（典型：换设备后从服务端同步回来的单聊历史）。滤掉的行同时
%% 按 (uid, did) 标记已确认（msg_delivery），pending_filter 与按设备 count
%% 随即排除，不会每轮离线拉取重复取回。
%%
%% DID 缺省（旧客户端未带 did）时原样返回，行为与旧版一致（fail-open：
%% 客户端路径1会以边界文案兜底，不引导用户做无用恢复）。
%%
%% 方向语义：C2C fan-out 的 devices 只装**收件人**设备——from_id=当前用户
%% 的消息（自己发出的）信封里没有本机 DID 属预期，不得据此过滤。
%% Device markers advance the pending set without hiding a deliverable page
%% behind envelopes addressed only to the user's other devices.
read_c2c_offline_page(Uid, DID, Limit, Since, Advances) ->
    case msg_c2c_ds:read_offline_page(Uid, DID, Limit, Since) of
        [] ->
            [];
        Rows ->
            case filter_c2c_for_device(Rows, DID, Uid) of
                [] when Advances > 0 ->
                    read_c2c_offline_page(Uid, DID, Limit, Since, Advances - 1);
                [] ->
                    error({offline_read_failed, c2c_filtered_page_limit});
                Visible ->
                    Visible
            end
    end.

-spec filter_c2c_for_device([map()], binary(), integer()) -> [map()].
filter_c2c_for_device(Msgs, DID, Uid) when is_binary(DID), DID =/= <<>> ->
    {KeepRev, DropIds} =
        lists:foldl(
            fun(Msg, {K, D}) ->
                case c2c_deliverable_to_device(Msg, DID, Uid) of
                    true ->
                        {[Msg | K], D};
                    false ->
                        case delivery_msg_id(Msg) of
                            %% 无法定位 msg_id：宁多勿漏，仍下发由客户端兜底
                            undefined -> {[Msg | K], D};
                            Mid -> {K, [Mid | D]}
                        end
                end
            end,
            {[], []},
            Msgs
        ),
    case DropIds of
        [] ->
            lists:reverse(KeepRev);
        _ ->
            case msg_delivery_repo:mark_acked_batch(<<"c2c">>, DropIds, Uid, DID) of
                {ok, _} ->
                    ok = ?INFO_LOG([e2ee_envelope_filtered, Uid, DID, length(DropIds)]);
                {error, _} ->
                    error({offline_read_failed, c2c_delivery_marker})
            end,
            lists:reverse(KeepRev)
    end;
filter_c2c_for_device(Msgs, _DID, _Uid) ->
    Msgs.

%% @doc history 游标行的纯过滤（不标记 delivery：游标按全量行推进，
%% 滤行位于 next_seq 之后天然不会重取；history 走 msg_archive 只读层）
-spec filter_c2c_history_for_device([map()], binary(), integer()) -> [map()].
filter_c2c_history_for_device(Rows, DID, Uid) when is_binary(DID), DID =/= <<>> ->
    [Row || Row <- Rows, c2c_deliverable_to_device(Row, DID, Uid)];
filter_c2c_history_for_device(Rows, _DID, _Uid) ->
    Rows.

%% @doc 判定一条 C2C 消息对设备 DID 是否可交付（纯函数，供过滤与 eunit）。
%%
%% keep 条件（任一）：非加密消息；非 per_device fan-out（v1/v2 RSA、
%% Megolm 群聊等）；自己发出的（信封装的是对端设备）；per_device 且
%% devices 携带本机 DID。
%% drop 条件：per_device 且（devices 缺失 或 无本机 DID）且非本人发出。
-spec c2c_deliverable_to_device(map(), binary(), integer()) -> boolean().
c2c_deliverable_to_device(Msg, DID, Uid) when is_binary(DID), DID =/= <<>> ->
    case decode_e2ee_meta(maps:get(<<"e2ee">>, Msg, null)) of
        null ->
            true;
        E2ee when is_map(E2ee) ->
            case maps:get(<<"fan_out">>, E2ee, null) of
                <<"per_device">> ->
                    case is_sent_by_uid(Msg, Uid) of
                        true ->
                            true;
                        false ->
                            case maps:get(<<"devices">>, E2ee, null) of
                                Devices when is_map(Devices) ->
                                    maps:is_key(DID, Devices);
                                _ ->
                                    %% fan_out=per_device 却无 devices：
                                    %% 客户端同样判 unrecoverable
                                    %% （fan_out_missing_devices），不下发
                                    false
                            end
                    end;
                _ ->
                    true
            end
    end;
c2c_deliverable_to_device(_Msg, _DID, _Uid) ->
    true.

%% @private e2ee 元数据归一化：offline 行已解码为 map；msg_store.e2ee 为
%% JSON binary（history 游标行）；null/undefined 视为无元数据；坏 JSON /
%% 非对象（数组等）一律归 null（宁多勿漏 keep，客户端兜底）。
-spec decode_e2ee_meta(term()) -> map() | null.
decode_e2ee_meta(null) ->
    null;
decode_e2ee_meta(undefined) ->
    null;
decode_e2ee_meta(Meta) when is_map(Meta) ->
    Meta;
decode_e2ee_meta(Meta) when is_binary(Meta), Meta =/= <<>> ->
    try jsone:decode(Meta) of
        M when is_map(M) -> M;
        _ -> null
    catch
        _:_ -> null
    end;
decode_e2ee_meta(_) ->
    null.

%% @private from_id 与 Uid 比较：行形状在 offline（integer）与 msg_store
%% （可能 binary）间不一致，统一转整数再比。
-spec is_sent_by_uid(map(), integer()) -> boolean().
is_sent_by_uid(Msg, Uid) ->
    ec_cnv:to_integer(maps:get(<<"from_id">>, Msg, 0)) =:= Uid.

%% @private 交付标记定位 msg_id：优先 msg_id，回退 id；都没有返回
%% undefined（调用方按「宁多勿漏」仍下发）。
-spec delivery_msg_id(map()) -> binary() | undefined.
delivery_msg_id(Msg) ->
    case maps:get(<<"msg_id">>, Msg, undefined) of
        undefined -> maps:get(<<"id">>, Msg, undefined);
        Mid -> Mid
    end.
