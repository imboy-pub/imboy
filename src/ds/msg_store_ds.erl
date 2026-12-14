-module(msg_store_ds).
-dialyzer({nowarn_function, [init/1]}).
-dialyzer({nowarn_function, [staging_pending/1, pending_from_row/1]}).
%%%-------------------------------------------------------------------
%%% @doc  消息写入队列管理服务（gen_server）
%%%
%%% == 模块职责 ==
%%% 此模块是消息写入系统的"队列管理器"，负责：
%%% 1. 接收消息写入请求并备份到 staging 表（同步操作）
%%% 2. 触发 msg_store_worker 进行批量处理（异步操作）
%%% 3. 管理备份表的生命周期（标记已处理、清理过期数据）
%%%
%%% == 工作流程 ==
%%% 1. **备份阶段（同步）**：
%%%    ```erlang
%%%    msg_store_ds:stage(<<"c2c">>, MsgId, <<"text">>, <<>>, <<>>, Payload, FromId, ToId, CreatedAt, ServerTs)
%%%    → 写入 msg_store_staging 表
%%%    → 确保消息零丢失
%%%    ```
%%%
%%% 2. **入队阶段（异步）**：
%%%    ```erlang
%%%    msg_store_ds:enqueue(<<"c2c">>, MsgId, Data)
%%%    → 发送 kick 消息给 msg_store_worker
%%%    → 立即返回，不阻塞
%%%    ```
%%%
%%% 3. **处理阶段（Worker）**：
%%%    ```erlang
%%%    msg_store_worker 收到 kick
%%%    → 从 staging 表抢占 100 条未处理记录（FOR UPDATE SKIP LOCKED）
%%%    → 批量写入正式表（msg_c2c、msg_c2g 等）
%%%    → 成功后调用 msg_store_ds:unstage(Type, MsgId)
%%%    ```
%%%
%%% 4. **清理阶段（定时）**：
%%%    ```erlang
%%%    每小时执行一次 cleanup_staging
%%%    → 删除 processed_at < 1 小时的记录
%%%    → 释放磁盘空间
%%%    ```
%%%
%%% == 分布式支持 ==
%%% - 使用 PostgreSQL 的 FOR UPDATE SKIP LOCKED 实现多节点安全抢占
%%% - 每个节点独立运行 Worker，避免重复处理同一条记录
%%% - processed_at 标记确保幂等性
%%%
%%% == 调用示例 ==
%%% ```erlang
%%% % 1. 发送消息时（msg_c2c_logic）
%%% case msg_store_ds:stage(<<"c2c">>, MsgId, <<"text">>, <<>>, <<>>, PayloadJson, FromId, ToId, CreatedAt, ServerTs) of
%%%     ok ->
%%%         % 备份成功，触发异步处理
%%%         msg_store_ds:enqueue(<<"c2c">>, MsgId, Data),
%%%         % 立即响应客户端
%%%         self() ! {reply, #{<<"type">> => <<"C2C_SERVER_ACK">>}};
%%%     error ->
%%%         % 备份失败，返回错误
%%%         {reply, error_msg}
%%% end,
%%%
%%% % 2. Worker 处理完成后自动调用
%%% msg_store_ds:unstage(Type, MsgId)  % 标记备份表记录为已处理
%%% ```
%%% @end
%%%-------------------------------------------------------------------

%% ==================== API ====================

-export([start_link/0]).

%% 备份与入队
-export([
    stage/10, stage/11, stage/12, stage/13,
    stage_action/13,
    stage_with_sequence/11,
    stage_with_sequence/12,
    stage_with_sequence/13,
    stage_with_sequence/14,
    enqueue/3,
    unstage/2,
    find_staged/2
]).

%% 状态查询
-export([len/0, status/0]).

%% 清理合同测试必须在普通编译 beam 上也可调用，避免 compile -> eunit 顺序产生 undef。
-export([cleanup_expired_c2g_ledgers/0]).

%% ==================== Callbacks ====================

-export([init/1, handle_call/3, handle_cast/2, handle_info/2]).
-export([terminate/2, code_change/3]).

-include("log.hrl").

%% ==================== Macros & Records ====================

-define(SERVER, ?MODULE).
% 清理间隔：1 小时
-define(CLEANUP_INTERVAL, 3600000).
%% 停库窗 VM 重启等暂态下 staging 表校验的重探节奏（连接恢复后自动转 ready）
-define(STAGING_ENSURE_RETRY_MS, 5000).
-define(C2G_LEDGER_AGE_SECONDS, 370 * 86400).
-define(C2G_LEDGER_CLEANUP_BATCH_SIZE, 1000).
-define(C2G_LEDGER_CLEANUP_MAX_BATCHES, 10).

-record(state, {
    last_flush_time,
    %% true = staging 表存在性尚未确认（PG 暂不可达的延后探测态；
    %% readiness 以 whereis 门仍可见本进程，但 cache_sync/journal 门会如实降级）
    staging_pending = false
}).

%% ==================== API Functions ====================

%% @doc 启动队列管理服务
%% @see init/1
-spec start_link() -> {ok, pid()} | {error, any()}.
start_link() ->
    gen_server:start_link({local, ?SERVER}, ?MODULE, [], []).

%%-------------------------------------------------------------------
%% @doc  备份消息到 staging 表（同步操作）
%%
%% 此函数是消息写入流程的第一步，确保消息零丢失。
%% 直接写入数据库 staging 表，作为消息的唯一事实源（Single Source of Truth）。
%%
%% <b>参数说明：</b>
%% - Type: 消息类别（<<"c2c">>、<<"c2g">>、<<"s2c">>、<<"c2s">>）
%% - MsgId: 消息唯一ID（全局唯一，由客户端或服务端生成）
%% - MsgType: 消息子类型（<<"text">>、<<"image">>、<<"video">> 等）
%% - Action: S2C 操作类型（<<"pull_offline_msg">> 等，仅 s2c 使用）
%% - E2EE: 端到端加密元数据（JSONB binary 或 <<>>）
%% - Payload: 消息内容（JSON binary，不含 msg_type/action/e2ee）
%% - FromId: 发送者用户ID（integer）
%% - ToId: 接收者用户ID（integer，单聊场景）
%% - ToIdList: 接收者用户ID列表（[integer]，群聊场景）
%% - CreatedAt: 消息创建时间（RFC3339 binary）
%% - ServerTs: 服务器时间戳（RFC3339 binary）
%%
%% <b>返回值：</b>
%% - ok: 备份成功
%% - error: 备份失败（原因会记录错误日志）
%%
%% <b>失败处理：</b>
%% - 备份失败时，应向客户端返回错误响应
%% - 客户端需要重新发送消息
%%
%% @see enqueue/3 入队触发异步处理
%% @see unstage/2 标记消息已处理
%% @end
%%-------------------------------------------------------------------
-spec stage(
    binary(),
    binary(),
    binary(),
    binary(),
    %% null|<<>>|map|binary 均合法（msg_store_e2ee_to_jsonb/1 消费）
    map() | binary() | null,
    binary(),
    integer(),
    integer() | [integer()],
    binary(),
    binary()
) ->
    {ok, new}
    | {ok, new, [integer()]}
    | {ok, new, pos_integer(), [integer()]}
    | {ok, duplicate}
    | {error, term()}
    | error.
stage(Type, MsgId, MsgType, Action, E2EE, Payload, FromId, ToId, CreatedAt, ServerTs) ->
    %% 保持对 msg_store_repo:stage/10 的原调用形状——不要改写成
    %% stage/11 + <<>>：既有调用方的测试按 arity 挂 meck 期望，
    %% 换 arity 会让它们静默穿透到真实实现。
    handle_stage_result(
        Type,
        MsgId,
        msg_store_repo:stage(
            Type, MsgId, MsgType, Action, E2EE, Payload, FromId, ToId, CreatedAt, ServerTs
        )
    ).

%%-------------------------------------------------------------------
%% @doc  备份消息到 staging 表，并持久化发送者设备标识（A2-a）
%%
%% 相比 stage/10 多一个 SenderDid（服务端在 WebSocket 认证态里取到的
%% 发送方设备 ID，客户端不可伪造）。PFv3 接收侧 context binding 第 6 项
%% （ADR 15 §3.3）需要它；实时投递现场盖章即可，**离线路径必须落库**。
%%
%% SenderDid 为 `<<>>` 时行为与 stage/10 完全一致（列保持 NULL）。
%%
%% @see stage/10
%% @end
%%-------------------------------------------------------------------
-spec stage(
    binary(),
    binary(),
    binary(),
    binary(),
    %% null|<<>>|map|binary 均合法（msg_store_e2ee_to_jsonb/1 消费）
    map() | binary() | null,
    binary(),
    integer(),
    integer() | [integer()],
    binary(),
    binary(),
    binary()
) ->
    {ok, new}
    | {ok, new, [integer()]}
    | {ok, new, pos_integer(), [integer()]}
    | {ok, duplicate}
    | {error, term()}
    | error.
stage(Type, MsgId, MsgType, Action, E2EE, Payload, FromId, ToId, CreatedAt, ServerTs, SenderDid) ->
    handle_stage_result(
        Type,
        MsgId,
        msg_store_repo:stage(
            Type,
            MsgId,
            MsgType,
            Action,
            E2EE,
            Payload,
            FromId,
            ToId,
            CreatedAt,
            ServerTs,
            SenderDid
        )
    ).

%% @doc C2G 专用持久接受；RequiredRole=3 用于在事务快照内重验 @all 权限。
%% R05-A 兼容旧入口（/12）：无自毁期限。
-spec stage(
    binary(),
    binary(),
    binary(),
    binary(),
    %% null|<<>>|map|binary 均合法（msg_store_e2ee_to_jsonb/1 消费）
    map() | binary() | null,
    binary(),
    integer(),
    integer(),
    binary(),
    binary(),
    binary(),
    1 | 3
) ->
    {ok, new, [integer()]}
    | {ok, new, pos_integer(), [integer()]}
    | {ok, duplicate}
    | {error, term()}.
stage(
    <<"c2g">> = Type,
    MsgId,
    MsgType,
    Action,
    E2EE,
    Payload,
    FromId,
    ToId,
    CreatedAt,
    ServerTs,
    SenderDid,
    RequiredRole
) ->
    stage(
        Type,
        MsgId,
        MsgType,
        Action,
        E2EE,
        Payload,
        FromId,
        ToId,
        CreatedAt,
        ServerTs,
        SenderDid,
        RequiredRole,
        null
    ).

%% @doc R05-A（IMBOY-TIMEZONE-REPAIR-V1）：带自毁绝对期限（RFC3339 binary |
%% null）的 C2G 持久接受；期限与 accepted_at 同事务落 staging 行，
%% worker 转正搬运到 msg_c2g/msg_store。null=不自毁（旧语义）。
-spec stage(
    binary(),
    binary(),
    binary(),
    binary(),
    map() | binary() | null,
    binary(),
    integer(),
    integer(),
    binary(),
    binary(),
    binary(),
    1 | 3,
    binary()
    | null
    | {delivery, binary() | null, undefined | {binary(), integer(), binary()}}
    | {delivery, binary() | null, undefined | {binary(), integer(), binary()}, {
        binary(), binary() | integer()
    }}
) ->
    {ok, new, [integer()]}
    | {ok, new, pos_integer(), [integer()]}
    | {ok, duplicate}
    | {error, term()}.
stage(
    <<"c2g">> = Type,
    MsgId,
    MsgType,
    Action,
    E2EE,
    Payload,
    FromId,
    ToId,
    CreatedAt,
    ServerTs,
    SenderDid,
    RequiredRole,
    ExpireAt
) ->
    handle_stage_result(
        Type,
        MsgId,
        msg_store_repo:stage(
            Type,
            MsgId,
            MsgType,
            Action,
            E2EE,
            Payload,
            FromId,
            ToId,
            CreatedAt,
            ServerTs,
            SenderDid,
            RequiredRole,
            ExpireAt
        )
    ).

%% @doc C2G 编辑/撤回专用 staging；原消息授权和历史收件人快照由 repo 事务内重验。
-spec stage_action(
    binary(),
    binary(),
    binary(),
    binary(),
    %% null|<<>>|map|binary 均合法（msg_store_e2ee_to_jsonb/1 消费）
    map() | binary() | null,
    binary(),
    integer(),
    integer(),
    binary(),
    binary(),
    binary(),
    1 | 3,
    binary() | {binary(), delivery} | {binary(), delivery, {binary(), binary() | integer()}}
) ->
    {ok, new, [integer()]}
    | {ok, new, pos_integer(), [integer()]}
    | {ok, duplicate}
    | {error, term()}.
stage_action(
    <<"c2g">> = Type,
    MsgId,
    MsgType,
    Action,
    E2EE,
    Payload,
    FromId,
    ToId,
    CreatedAt,
    ServerTs,
    SenderDid,
    RequiredRole,
    OriginalMsgId
) ->
    handle_stage_result(
        Type,
        MsgId,
        msg_store_repo:stage_action(
            Type,
            MsgId,
            MsgType,
            Action,
            E2EE,
            Payload,
            FromId,
            ToId,
            CreatedAt,
            ServerTs,
            SenderDid,
            RequiredRole,
            OriginalMsgId
        )
    ).

%% @private stage/10 与 stage/11 共用的落库结果归一化
-spec handle_stage_result(binary(), binary(), term()) ->
    {ok, new}
    | {ok, new, [integer()]}
    | {ok, new, pos_integer(), [integer()]}
    | {ok, duplicate}
    | {error, term()}
    | error.
%% Server sequence is returned by the same committed acceptance transaction.
stage_with_sequence(
    <<"c2c">> = Type,
    MsgId,
    MsgType,
    Action,
    E2EE,
    Payload,
    FromId,
    ToId,
    CreatedAt,
    ServerTs,
    SenderDid
) ->
    %% R03/D04：兼容旧入口，接受时间由 repo 层取当前服务端时钟。
    stage_with_sequence(
        Type,
        MsgId,
        MsgType,
        Action,
        E2EE,
        Payload,
        FromId,
        ToId,
        CreatedAt,
        ServerTs,
        SenderDid,
        undefined
    ).

%% @doc R03/D04（IMBOY-TIMEZONE-REPAIR-V1）：C2C staging + 序列分配。
%% AcceptedAt 为首次持久接受事务内固定的服务端接受时间（RFC3339 binary），
%% 调用方（msg_c2c_logic）在同一次发送里把它同时传给 staging 与 reply 直写
%% 两路，保证双写先后顺序同结果；undefined/null 时不写该列（旧行为兼容）。
%% R05-A 兼容旧入口（/12）：无自毁期限。
-spec stage_with_sequence(
    binary(),
    binary(),
    binary(),
    binary(),
    map() | binary() | null,
    binary(),
    integer(),
    integer(),
    binary(),
    binary(),
    binary() | null,
    binary() | null | undefined
) ->
    {ok, new, pos_integer()} | {ok, duplicate, pos_integer()} | {error, term()}.
stage_with_sequence(
    <<"c2c">> = Type,
    MsgId,
    MsgType,
    Action,
    E2EE,
    Payload,
    FromId,
    ToId,
    CreatedAt,
    ServerTs,
    SenderDid,
    AcceptedAt
) ->
    stage_with_sequence(
        Type,
        MsgId,
        MsgType,
        Action,
        E2EE,
        Payload,
        FromId,
        ToId,
        CreatedAt,
        ServerTs,
        SenderDid,
        AcceptedAt,
        null
    ).

%% @doc R05-A（IMBOY-TIMEZONE-REPAIR-V1）：带自毁绝对期限的 C2C staging +
%% 序列分配。ExpireAt（RFC3339 binary | null）= accepted_at + expire_secs，
%% 接受事务内由 msg_burn_logic:calc_expire_at 基于 AcceptedAt 计算；与
%% staging 行同事务落库，worker 转正/归档搬运；null=不自毁（旧语义）。
-spec stage_with_sequence(
    binary(),
    binary(),
    binary(),
    binary(),
    map() | binary() | null,
    binary(),
    integer(),
    integer(),
    binary(),
    binary(),
    binary() | null,
    binary() | null | undefined,
    binary() | null
) ->
    {ok, new, pos_integer()} | {ok, duplicate, pos_integer()} | {error, term()}.
stage_with_sequence(
    <<"c2c">> = Type,
    MsgId,
    MsgType,
    Action,
    E2EE,
    Payload,
    FromId,
    ToId,
    CreatedAt,
    ServerTs,
    SenderDid,
    AcceptedAt,
    ExpireAt
) ->
    stage_with_sequence(
        Type,
        MsgId,
        MsgType,
        Action,
        E2EE,
        Payload,
        FromId,
        ToId,
        CreatedAt,
        ServerTs,
        SenderDid,
        AcceptedAt,
        ExpireAt,
        undefined
    ).

stage_with_sequence(
    <<"c2c">> = Type,
    MsgId,
    MsgType,
    Action,
    E2EE,
    Payload,
    FromId,
    ToId,
    CreatedAt,
    ServerTs,
    SenderDid,
    AcceptedAt,
    ExpireAt,
    Reply
) ->
    case
        msg_store_repo:stage_with_sequence(
            Type,
            MsgId,
            MsgType,
            Action,
            E2EE,
            Payload,
            FromId,
            ToId,
            CreatedAt,
            ServerTs,
            SenderDid,
            AcceptedAt,
            ExpireAt,
            Reply
        )
    of
        {ok, duplicate, Seq} -> {ok, duplicate, Seq};
        {ok, _Id, Seq} -> {ok, new, Seq};
        {error, Reason} -> {error, Reason}
    end.

handle_stage_result(Type, MsgId, Result) ->
    case Result of
        {ok, _, ConvSeq, MemberUids} when
            is_integer(ConvSeq), ConvSeq > 0, is_list(MemberUids)
        ->
            _ = ?DEBUG_LOG([msg_store_ds, stage, Type, MsgId, ok]),
            {ok, new, ConvSeq, MemberUids};
        {ok, _} ->
            _ = ?DEBUG_LOG([msg_store_ds, stage, Type, MsgId, ok]),
            {ok, new};
        {error, {unique_violation, _MsgId}} ->
            %% 消息已存在（客户端重发）。显式区分 duplicate，
            %% 调用方据此跳过投递管道，避免接收端重复推送
            _ = ?INFO_LOG([msg_store_ds, stage_duplicate, Type, MsgId]),
            {ok, duplicate};
        {error, forbidden} ->
            {error, forbidden};
        {error, action_target_forbidden} ->
            {error, action_target_forbidden};
        {error, recipient_limit_exceeded} ->
            {error, recipient_limit_exceeded};
        {error, msg_id_conflict} ->
            {error, msg_id_conflict};
        {error, c2g_group_id_required} ->
            {error, c2g_group_id_required};
        {error, e2ee_session_unattested} ->
            {error, e2ee_session_unattested};
        {error, e2ee_session_stale} ->
            {error, e2ee_session_stale};
        {error, e2ee_session_conflict} ->
            {error, e2ee_session_conflict};
        {error, e2ee_session_scope_mismatch} ->
            {error, e2ee_session_scope_mismatch};
        {error, e2ee_group_session_invalid} ->
            {error, e2ee_group_session_invalid};
        {error, e2ee_room_key_invalid} ->
            {error, e2ee_room_key_invalid};
        {error, e2ee_sender_device_missing} ->
            {error, e2ee_sender_device_missing};
        {error, e2ee_session_generation_mismatch} ->
            {error, e2ee_session_generation_mismatch};
        {error, Reason} when Type =:= <<"c2g">> ->
            _ = ?ERROR_LOG([msg_store_ds, stage_error, Type, MsgId, Reason]),
            {error, unavailable};
        {error, Reason} ->
            _ = ?ERROR_LOG([msg_store_ds, stage_error, Type, MsgId, Reason]),
            error
    end.

%%-------------------------------------------------------------------
%% @doc 按消息类型和 ID 查仍待处理的 staging 行（秒撤兜底）。
-spec find_staged(binary(), binary()) -> {ok, map()} | {error, term()}.
find_staged(Type, MsgId) ->
    msg_store_repo:find_by_msg_id(Type, MsgId).

%%-------------------------------------------------------------------
%% @doc  入队并触发 Worker 处理（异步操作）
%%
%% 此函数是消息写入流程的第二步，触发批量处理。
%% 发送 kick 消息给 msg_store_worker，立即返回，不阻塞调用者。
%%
%% - 这是异步操作，立即返回 ok
%%
%% <b>参数说明：</b>
%% - Type: 消息类型（binary，如 <<"c2c">>、<<"c2g">>、<<"s2c">>、<<"c2s">>）
%% - MsgId: 消息唯一ID
%% - Data: 消息数据（map，包含 payload、from_id、to_id 等）
%%
%% <b>返回值：</b>
%% - ok: 总是返回 ok（异步操作，不保证处理成功）
%%
%% <b>错误处理：</b>
%% - 如果 Worker 处理失败，会在 staging 表中标记 error_msg
%% - Worker 会根据 retry_count 进行指数退避重试
%% - 重试间隔：1s → 2s → 4s → 8s → 16s → 32s → 60s（最大）
%%
%% @see stage/10 备份消息到 staging 表
%% @see msg_store_worker 批量处理器
%% @end
%%-------------------------------------------------------------------
-spec enqueue(binary(), binary(), map()) -> ok.
enqueue(Type, _MsgId, _Data) ->
    %% B-26：imboy_msg_sent_total{type} 的唯一产出点。面板
    %% `sum(rate(imboy_msg_sent_total[1m])) by (type)` 引用它，而此前**没有任何代码
    %% 产出这个名字** → 消息吞吐面板永久 "No data"。
    %% 选 enqueue 而非 send_next 作为口径：这里是"消息被接受并将落库"的唯一漏斗，
    %% send_next 按在线设备重试会重复计数，口径会虚高。
    _ = elib_metric:increment(imboy_msg_sent_total, 1, #{type => Type}),
    %% kick 修复（2026-09-29）：此前 gen_server:cast(?SERVER, {enqueue, ...})
    %% 双重死链——?SERVER 在本模块指 msg_store_ds（lib 模块，非注册进程，
    %% cast 静默无操作），且 msg_store_worker 也从不匹配 {enqueue,...} 元组
    %% （只认 kick）。结果 kick 从未生效，staging 转正只能靠 worker 1s
    %% 周期 tick 兜底（发送可见性延迟恒 ~1s）。现直接向 worker 发 kick，
    %% 立即触发 drain；Data 已入 staging 库，worker 从 DB claim，无需随
    %% cast 携带（MsgId/Data 保留参数位以稳定 API 签名）。
    gen_server:cast(msg_store_worker, kick).

%%-------------------------------------------------------------------
%% @doc  标记消息已处理，删除备份表记录（异步操作）
%%
%% 此函数由 msg_store_worker 在成功写入正式表后调用。
%% 标记 staging 表中的记录为已处理，但不立即删除，保留一段时间用于故障恢复。
%%
%% <b>调用时机：</b>
%% - msg_store_worker 成功将消息写入正式表（msg_c2c、msg_c2g 等）后
%% - 通常不需要手动调用，由 Worker 自动调用
%%
%% <b>异步特性：</b>
%% - 这是异步操作，使用 elib_async:async_retry 执行
%% - 带重试机制（默认 3 次，1 秒延迟）
%% - 不阻塞 Worker 处理流程
%%
%% <b>工作原理：</b>
%% 1. 尝试标记 staging 表记录的 processed_at 字段为当前时间
%% 2. 不会立即删除记录，而是标记为"已处理"
%% 3. 定时清理任务（cleanup_staging）会在 1 小时后删除这些记录
%%
%% <b>幂等性：</b>
%%% - 可以安全地重复调用（对同一条消息）
%%% - 如果记录已标记为 processed_at，重复调用不会产生副作用
%%%
%% <b>参数说明：</b>
%% - Type: staging 消息类型（c2c/c2g/c2s/s2c）
%% - MsgId: 原始消息唯一 ID，保持客户端/历史 ID 不变
%%
%% <b>返回值：</b>
%% - ok: 立即返回（异步操作）
%%
%% <b>故障恢复：</b>
%% - 如果服务器重启，staging 表中 processed_at = NULL 的记录会被自动重新处理
%% - 已标记为 processed_at 的记录不会被重复处理
%%
%% @see stage/7 备份消息到 staging 表
%% @see msg_store_worker:process_row/1 Worker 处理流程
%% @end
%%-------------------------------------------------------------------
-spec unstage(binary(), binary()) -> ok.
unstage(Type, MsgId) ->
    gen_server:cast(?SERVER, {unstage, Type, MsgId}).

%%-------------------------------------------------------------------
%% @doc  获取待处理队列长度
%%
%% 返回 staging 表中待处理的消息数量（processed_at IS NULL）。
%%
%% <b>用途：</b>
%% - 监控队列积压情况
%% - 告警阈值：> 1000 条可能表示数据库写入慢或 Worker 处理慢
%%
%% <b>返回值：</b>
%% - 非负整数：待处理消息数量
%%
%% @see status/0 获取详细队列状态
%% @end
%%-------------------------------------------------------------------
-spec len() -> non_neg_integer().
len() ->
    StagingStats = msg_store_repo:get_staging_stats(),
    staging_pending(StagingStats).

%%-------------------------------------------------------------------
%% @doc  获取队列详细状态
%%
%% 返回 staging 表的统计信息，包括待处理、已处理、总数。
%%
%% <b>返回值：</b>
%% ```erlang
%%% #{
%%%     queue_len => 100,              % 待处理数量
%%%     staging_stats => #{
%%%         pending => 100,             % 待处理（processed_at IS NULL）
%%%         processed => 5000,          % 已处理（processed_at IS NOT NULL）
%%%         total => 5100               % 总数
%%%     }
%%% }
%%% ```
%%
%% <b>用途：</b>
%% - 监控系统健康状态
%% - 诊断性能问题
%% - 评估清理任务的执行效果
%%
%% @see len/0 获取待处理队列长度
%% @end
%%-------------------------------------------------------------------
-spec status() -> map().
status() ->
    status_from_stats(msg_store_repo:get_staging_stats()).

%% ==================== Callbacks ====================

%% @private
init([]) ->
    %% 迁移产物缺失（表不存在/权限）保持生产 fail-fast（迁移未跑透就拒绝启动）；
    %% 仅测试 VM 关闭校验（eunit mock 轨道空 schema 免迁移启动，与
    %% msg_store_worker_tick_ms 同款 test-env 让位——C10 起 ensure_table_exists
    %% 不再动态建表）。
    %% PG 连接暂态不可达（停库窗 VM 重启是其中一例）与迁移缺失不同：迁移面
    %% 未知≠迁移未跑透，按暂态延后重探（?STAGING_ENSURE_RETRY_MS），PG 恢复后
    %% 自动转 ready；否则停库窗内整个 imboy 应用随 msg_store_sup 连坐拒启，
    %% journal/WS 会话面（不依赖 PG）被一并拉倒，违背 WAL-only 目标。
    VerifyStaging = application:get_env(imboy, msg_store_staging_verify, true),
    Pending =
        case VerifyStaging of
            false ->
                false;
            true ->
                case staging_check(msg_store_repo:ensure_table_exists()) of
                    ensured ->
                        false;
                    deferred ->
                        erlang:send_after(?STAGING_ENSURE_RETRY_MS, self(), retry_ensure_table),
                        true
                end
        end,
    _ = ?INFO_LOG("msg_store_ds started successfully"),
    erlang:send_after(?CLEANUP_INTERVAL, self(), cleanup_staging),
    {ok, #state{last_flush_time = erlang:monotonic_time(millisecond), staging_pending = Pending}}.

%% @private staging 校验结果分类：ensured=就绪；deferred=连接暂态（重探）；
%% fatal=迁移产物缺失（保持拒启语义——init 内以 error() 抛出）。
staging_check(Res) ->
    case Res of
        true ->
            ensured;
        ok ->
            ensured;
        {ok, _} ->
            ensured;
        {error, no_connection} ->
            ?ERROR_LOG([msg_store_init_deferred, ensure_table_exists, no_connection]),
            deferred;
        {error, Reason} ->
            ?ERROR_LOG([msg_store_init_failed, ensure_table_exists, Reason]),
            error({msg_store_init_failed, Reason})
    end.

%% @private
handle_call(status, _From, State) ->
    {reply, status_from_stats(msg_store_repo:get_staging_stats()), State};
handle_call(_Request, _From, State) ->
    {reply, ignored, State}.

%% @private
handle_cast({enqueue, MsgType, MsgId, Data}, State) ->
    _ = Data,
    _ = gen_statem:cast(msg_store_worker, kick),
    _ = ?DEBUG_LOG([msg_store_ds, enqueue, MsgType, MsgId, ok]),
    {noreply, State};
handle_cast({unstage, Type, MsgId}, State) ->
    % 从备份表标记为已处理（异步，不阻塞，带重试）
    % 按 Type + MsgId 精确标记，不能误更新历史或异常的跨类型同值 ID。
    % Scope completion to the claimed message type and ID.
    elib_async:async_retry(fun() ->
        msg_store_repo:mark_processed(Type, MsgId)
    end),
    {noreply, State};
handle_cast(_Msg, State) ->
    {noreply, State}.

%% @private
handle_info(cleanup_staging, State) ->
    % 清理已处理的备份消息（超过 1 小时）
    case msg_store_repo:delete_processed(3600) of
        {ok, Count} when Count > 0 ->
            _ = ?INFO_LOG("msg_store_ds cleanup: deleted ~p processed staging records", [Count]);
        {ok, 0} ->
            ok;
        {error, Reason} ->
            _ = ?ERROR_LOG("msg_store_ds cleanup failed: ~p", [Reason])
    end,
    case cleanup_expired_c2g_ledgers() of
        {ok, Count2} when Count2 > 0 ->
            _ = ?INFO_LOG("msg_store_ds cleanup: deleted ~p expired C2G ledgers", [Count2]);
        {ok, 0} ->
            ok;
        {error, Reason2} ->
            _ = ?ERROR_LOG("msg_store_ds C2G ledger cleanup failed: ~p", [Reason2])
    end,
    % 重新启动定时器
    erlang:send_after(?CLEANUP_INTERVAL, self(), cleanup_staging),
    {noreply, State};
handle_info(retry_ensure_table, #state{staging_pending = true} = State) ->
    %% 重探期间进程已带在线会话：迁移产物此时才确认缺失也只记 fatal 日志并
    %% 停止重试（停留 pending、readiness 持续 degraded），不 crash 整树——
    %% crash 会把不依赖 PG 的 journal/WS 会话面一并拉倒。
    case staging_check_re(msg_store_repo:ensure_table_exists()) of
        ensured ->
            _ = ?INFO_LOG("msg_store_ds staging ensured after storage recovery"),
            {noreply, State#state{staging_pending = false}};
        deferred ->
            erlang:send_after(?STAGING_ENSURE_RETRY_MS, self(), retry_ensure_table),
            {noreply, State};
        fatal ->
            {noreply, State}
    end;
handle_info(_Info, State) ->
    {noreply, State}.

%% @private 重探路径的结果分类（与 staging_check/1 的差异：fatal 不抛）。
staging_check_re(Res) ->
    case Res of
        true ->
            ensured;
        ok ->
            ensured;
        {ok, _} ->
            ensured;
        {error, no_connection} ->
            deferred;
        {error, Reason} ->
            ?ERROR_LOG([msg_store_init_failed, ensure_table_exists, Reason]),
            fatal
    end.

-spec cleanup_expired_c2g_ledgers() -> {ok, non_neg_integer()} | {error, term()}.
cleanup_expired_c2g_ledgers() ->
    cleanup_expired_c2g_ledgers(?C2G_LEDGER_CLEANUP_MAX_BATCHES, 0).

-spec cleanup_expired_c2g_ledgers(non_neg_integer(), non_neg_integer()) ->
    {ok, non_neg_integer()} | {error, term()}.
cleanup_expired_c2g_ledgers(0, Total) ->
    {ok, Total};
cleanup_expired_c2g_ledgers(BatchesLeft, Total) ->
    case
        msg_store_repo:delete_expired_c2g_ledgers(
            ?C2G_LEDGER_AGE_SECONDS, ?C2G_LEDGER_CLEANUP_BATCH_SIZE
        )
    of
        {ok, ?C2G_LEDGER_CLEANUP_BATCH_SIZE} ->
            cleanup_expired_c2g_ledgers(
                BatchesLeft - 1, Total + ?C2G_LEDGER_CLEANUP_BATCH_SIZE
            );
        {ok, Count} when is_integer(Count), Count >= 0 ->
            {ok, Total + Count};
        {error, Reason} ->
            {error, Reason}
    end.

%% @private
terminate(_Reason, _State) ->
    _ = ?INFO_LOG("msg_store_ds terminated"),
    ok.

%% @private
code_change(_OldVsn, State, _Extra) ->
    {ok, State}.

staging_pending(Result) ->
    case Result of
        {ok, Row} when is_map(Row) ->
            pending_from_row(Row);
        {ok, [Row | _]} when is_map(Row) ->
            pending_from_row(Row);
        {ok, []} ->
            0;
        _ ->
            0
    end.

status_from_stats(StagingStats) ->
    #{
        queue_len => staging_pending(StagingStats),
        staging_stats => StagingStats
    }.

pending_from_row(Row) ->
    case maps:find(<<"pending">>, Row) of
        {ok, Pending} when is_integer(Pending) ->
            Pending;
        _ ->
            case maps:get(pending, Row, 0) of
                Pending when is_integer(Pending) -> Pending;
                _ -> 0
            end
    end.
