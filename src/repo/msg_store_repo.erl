-module(msg_store_repo).
%%%
% msg_store_repo 是消息写入队列备份表的仓库层
% 提供备份表的 CRUD 操作，保证消息零丢失
%%%

-include("log.hrl").

-define(MAX_C2G_RECIPIENTS, 5000).

%% ==================== API ====================

-export([tablename/0]).

%% 纯 wire/JSONB 规范化函数；导出用于安全合同测试，数据库写入仍仅能经 stage/12。
-export([msg_store_payload_to_jsonb/1]).
-export([msg_store_e2ee_to_jsonb/1]).
-export([group_session_operation/4]).
%% 真库回归导出（group_attachment_acl_integration_tests 直执行生产绑定路径）
-export([bind_group_attachment_anchors/6]).
-export([payload_object_keys/1]).

%% 表管理
-export([ensure_table_exists/0]).
-export([create_indexes/1]).

%% 写入操作
-export([stage/10]).
-export([stage/11, stage_with_sequence/11]).
-export([stage_schedule_remind_tx/5]).
%% W04.b（channel-group-ux v2.2 §6.4）：创建受理通知的同事务 s2c 入队入口。
-export([stage_s2c_tx/7]).
-export([stage/12]).
-export([stage_with_sequence/12]).
%% R05-A：带自毁绝对期限的 staging 入口。
-export([stage/13, stage_with_sequence/13, stage_with_sequence/14]).
-export([stage_action/13]).
%% 真库回归直接执行生产 SQL，避免 mock 只验证字符串形状。
-export([action_recipient_sql/0]).
%% R03/D04：旧记录 accepted_at NULL 的读侧兼容解析（回退 + 低可信标记）。
-export([resolve_accepted_ms/1]).

%% 删除操作
-export([unstage/2]).
-export([claim_pending/2]).
-export([mark_processed/2, mark_processed/3]).
-export([mark_failed/4]).
-export([mark_terminal/3]).
%% 租约 fencing（T06）：claim RETURNING 的 available_at::text 作为行级
%% token；续租与终态/完成/失败写回都以 token 做 CAS 条件，stale owner 的
%% 写回不得成功、更不得触发 ACK 清理。旧的非 claim 接口全部保留。
-export([renew_lease/3]).
-export([mark_processed/4]).
-export([mark_failed/5]).
-export([mark_terminal/4]).
-export([delete_processed/1]).
-export([delete_expired_c2g_ledgers/2]).
-export([truncate_processed/0]).
-export([vacuum_table/0]).

%% 查询操作
-export([get_unstaged/1]).
-export([get_staging_stats/0]).
-export([get_staging_stats/1]).
-export([find_by_msg_id/2]).
-export([authorize_group_session_history/3]).

%% ==================== API Functions ====================

%% @doc 按消息类型和 ID 查仍待处理的 staging 行（秒撤兜底）。
-spec find_by_msg_id(binary(), binary()) -> {ok, map()} | {error, not_found} | {error, term()}.
find_by_msg_id(Type, MsgId) ->
    Tb = tablename(),
    %% R04：accepted_at/server_ts 供撤回/编辑窗口的可信时间基准解析
    %% （resolve_accepted_ms/1）；created_at 保留为低可信回退。
    Sql =
        <<"SELECT msg_id, from_id, to_id, created_at, server_ts, accepted_at, expire_at FROM ",
            Tb/binary, " WHERE type = $1 AND msg_id = $2 AND processed_at IS NULL LIMIT 1">>,
    case elib_pg:query(Sql, [Type, MsgId]) of
        {ok, []} -> {error, not_found};
        {ok, [Row | _]} -> {ok, Row};
        {error, Reason} -> {error, Reason}
    end.

%% @doc c2g staging 预分配的 seq 计数器原子 upsert（E2EE-2026-012 §7.2）。
%% 与 membership 转换对同一行加锁；与 staging INSERT 同事务执行。
-spec stage_conv_seq_sql() -> binary().
stage_conv_seq_sql() ->
    <<"INSERT INTO public.msg_store_seq (conv_key, seq) VALUES ($1, 1) ",
        "ON CONFLICT (conv_key) DO UPDATE SET seq = public.msg_store_seq.seq + 1 ",
        "RETURNING seq">>.

%% @doc 获取备份表名
-spec tablename() -> binary().
tablename() ->
    elib_pg_sql:public_tablename(<<"msg_store_staging">>).

%% @doc 写入备份表（v2.0）
%% @param Type 消息类别 (c2c/c2g/s2c/c2s)
%% @param MsgId 消息唯一ID
%% @param MsgType 消息子类型 (text/image/video/etc)
%% @param Action S2C 操作类型
%% @param E2EE 端到端加密元数据 (JSONB map 或 null)
%% @param Payload 消息内容 (JSON binary)
%% @param FromId 发送者用户ID
%% @param ToId 接收者用户ID (单聊) 或 ToIdList (群聊)
%% @param CreatedAt 消息创建时间 (RFC3339 binary)
%% @param ServerTs 服务器时间戳 (RFC3339 binary)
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
    {ok, term()} | {ok, term(), term()} | {error, term()}.
stage(Type, MsgId, MsgType, Action, E2EE, Payload, FromId, ToId, CreatedAt, ServerTs) ->
    stage(Type, MsgId, MsgType, Action, E2EE, Payload, FromId, ToId, CreatedAt, ServerTs, <<>>).

%% @doc 写入备份表（A2-a：带服务端验证过的发送者设备标识）
%%
%% 相比 stage/10 多一个 SenderDid：PFv3 接收侧 context binding 第 6 项拿
%% 信封顶层的 `sender_did` 与受认证的 `protected_header.sender_did` 硬比对
%% （ADR 15 §3.3）。实时投递靠 `message_ds:with_sender_device/2` 现场盖章，
%% 离线（decrypt-on-read）路径没有「现场」——必须在 staging 落库时就存下来，
%% 否则重连拉取的 v3 消息永久判 `context_mismatch_sender_did` 不可读。
%%
%% SenderDid 为 `<<>>` 时**不写该列**（保持 NULL）：空串不是设备标识，
%% 写空串会让接收侧把「服务端没提供」误判成「设备 ID 是空串」。
%%
%% @param SenderDid 发送者设备 ID（取自 WebSocket 连接认证态，客户端不可伪造）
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
    {ok, term()} | {ok, term(), term()} | {error, term()}.
stage(
    Type, MsgId, MsgType, Action, E2EE, Payload, FromId, ToId, CreatedAt, ServerTs, SenderDid
) when
    is_integer(ToId), Type =:= <<"c2g">>
->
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
        1
    );
stage(
    Type, MsgId, MsgType, Action, E2EE, Payload, FromId, ToId, CreatedAt, ServerTs, SenderDid
) when
    is_integer(ToId)
->
    Tb = tablename(),
    Data2 = single_staging_row(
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
        %% R03/D04：未显式提供接受时间的旧入口按"首次接受=现在"取服务端时钟。
        elib_dt:to_rfc3339(elib_dt:millisecond(), millisecond, "Z"),
        %% R05-A：旧入口无自毁期限，列保持 NULL。
        null
    ),
    GenId = maps:get(id, Data2),
    case Type of
        <<"c2c">> -> personal_message_order_repo:stage_c2c(Tb, Data2);
        _ -> insert_staging_row(Tb, Data2, GenId, MsgId)
    end;
stage(
    <<"c2g">>,
    _MsgId,
    _MsgType,
    _Action,
    _E2EE,
    _Payload,
    _FromId,
    ToIdList,
    _CreatedAt,
    _ServerTs,
    _SenderDid
) when is_list(ToIdList) ->
    %% C2G 必须携带 GID，才能在同一事务内重验群/发送者并固化收件人快照。
    {error, c2g_group_id_required};
stage(
    Type, MsgId, MsgType, Action, E2EE, Payload, FromId, ToIdList, CreatedAt, ServerTs, SenderDid
) when
    is_list(ToIdList)
->
    Tb = tablename(),
    Data0 = #{
        type => Type,
        msg_id => MsgId,
        msg_type => MsgType,
        action => Action,
        e2ee => msg_store_e2ee_to_jsonb(E2EE),
        %% payload 列是 JSONB：
        %%  - 普通消息：Payload 已经是合法 JSON binary（如 {"text":"..."}）
        %%  - E2EE 消息：Payload 是裸 base64 密文 binary，必须包装为 JSON 字符串
        %%  - Map：编码为 JSON object
        payload => msg_store_payload_to_jsonb(Payload),
        from_id => FromId,
        to_id_list => ToIdList,
        created_at => CreatedAt,
        server_ts => ServerTs,
        retry_count => 0
    },
    Data = put_sender_did(Data0, SenderDid),
    %% 预生成 TSID
    GenId2 = elib_tsid:generate(msg_store),
    Data3 = Data#{id => GenId2},
    {Sql2, Params2} = elib_pg_sql:insert(Tb, Data3),
    %% 【幂等性修复】捕获唯一约束错误（Q06/AC11：真实 epgsql 形状，
    %% 详见 c2c 分支注释）
    case elib_pg:query(Sql2, Params2) of
        {ok, _} ->
            {ok, GenId2};
        {error, {error, _Severity, <<"23505">>, unique_violation, _Msg, _Extra}} ->
            %% PostgreSQL 唯一约束错误：消息已存在（幂等性）
            {error, {unique_violation, MsgId}};
        {error, Reason} ->
            {error, Reason}
    end.

%% C2C delivery uses the seq returned inside the acceptance transaction.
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
) when is_integer(ToId) ->
    %% R03/D04 兼容旧入口：未显式提供接受时间的调用者按"首次接受=现在"
    %% 取服务端时钟（elib_dt:millisecond，UTC）。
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
        elib_dt:to_rfc3339(elib_dt:millisecond(), millisecond, "Z"),
        null
    ).

%% @doc R03/D04 + R05-A 兼容旧入口（/12）：无自毁期限，列保持 NULL。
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
) when is_integer(ToId) ->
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

%% @doc R03/D04（IMBOY-TIMEZONE-REPAIR-V1）：C2C staging + 序列分配的统一入口。
%% AcceptedAt 是**首次持久接受事务内固定的服务端接受时间**（调用方在进入
%% 接受事务前取一次 elib_dt:millisecond() 并全程复用同一值），随 staging 行
%% 落库；UNIQUE(type, msg_id) 冲突（重复请求）不重新赋值。
%% R05-A：ExpireAt 是接受事务内决定的自毁绝对期限（accepted_at + expire_secs，
%% 由 msg_burn_logic:calc_expire_at 基于 AcceptedAt 计算）；随 staging 行同事务
%% 落库，worker 转正/归档搬运；重复请求不重赋（UNIQUE 冲突收敛为首行）。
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
    binary(),
    %% RFC3339 binary：首次接受时刻（服务端时钟，UTC）
    binary() | null | undefined,
    %% RFC3339 binary | null：自毁绝对期限（R05-A）；null=不自毁
    binary() | null
) ->
    {ok, term()} | {ok, term(), term()} | {error, term()}.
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
) when is_integer(ToId) ->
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
) when is_integer(ToId) ->
    Data = single_staging_row(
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
        ExpireAt
    ),
    personal_message_order_repo:stage_c2c_ordered(tablename(), Data, Reply).

-spec single_staging_row(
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
) -> map().
single_staging_row(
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
    ExpireAt
) ->
    Row0 =
        put_sender_did(
            #{
                id => elib_tsid:generate(msg_store),
                type => Type,
                msg_id => MsgId,
                msg_type => MsgType,
                action => Action,
                e2ee => msg_store_e2ee_to_jsonb(E2EE),
                payload => msg_store_payload_to_jsonb(Payload),
                from_id => FromId,
                to_id => ToId,
                created_at => CreatedAt,
                server_ts => ServerTs,
                retry_count => 0
            },
            SenderDid
        ),
    %% R03/D04：接受时间仅在首次持久接受 INSERT 时写入；null/undefined/空 串
    %% 时省略键（列保持 NULL），旧行/未迁移调用者维持兼容读语义。
    Row1 =
        case AcceptedAt of
            null -> Row0;
            undefined -> Row0;
            <<>> -> Row0;
            _ -> Row0#{accepted_at => AcceptedAt}
        end,
    %% R05-A：自毁绝对期限同样只在首次接受 INSERT 时写入（与 accepted_at
    %% 同事务）；空值省略键（列保持 NULL = 不自毁，旧语义）。
    case ExpireAt of
        null -> Row1;
        undefined -> Row1;
        <<>> -> Row1;
        _ -> Row1#{expire_at => ExpireAt}
    end.

%% @doc C2G 持久接受：在序列锁内重验 active sender、最低角色和收件人快照。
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
) -> {ok, term(), pos_integer(), [integer()]} | {error, term()}.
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
) when is_integer(ToId), (RequiredRole =:= 1 orelse RequiredRole =:= 3) ->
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

%% @doc R05-A（IMBOY-TIMEZONE-REPAIR-V1）：带自毁绝对期限的 C2G 持久接受。
%% ExpireAt（RFC3339 binary | null）与 accepted_at 同事务落 staging 行。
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
) -> {ok, term(), pos_integer(), [integer()]} | {error, term()}.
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
) when is_integer(ToId), (RequiredRole =:= 1 orelse RequiredRole =:= 3) ->
    {Expiry, Delivery} =
        case ExpireAt of
            {delivery, Deadline, ReplyMeta} ->
                {Deadline, {delivery, ReplyMeta}};
            {delivery, Deadline, ReplyMeta, DeliveryPayload} ->
                {Deadline, {delivery, ReplyMeta, DeliveryPayload}};
            Deadline ->
                {Deadline, stage_only}
        end,
    case valid_c2g_msg_id(MsgId) of
        true ->
            stage_c2g(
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
                undefined,
                Expiry,
                Delivery
            );
        false ->
            {error, invalid_msgid}
    end.

%% @doc C2G 编辑/撤回持久接受。收件人取原消息已提交快照与当前可见世代的交集，
%% 防止后加入或退出后重入的成员收到旧消息正文变更。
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
) -> {ok, term(), pos_integer(), [integer()]} | {error, term()}.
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
    Target
) when is_integer(ToId), (RequiredRole =:= 1 orelse RequiredRole =:= 3) ->
    {OriginalMsgId, Delivery} =
        case Target of
            {Id, delivery} -> {Id, {delivery, undefined}};
            {Id, delivery, DeliveryPayload} -> {Id, {delivery, undefined, DeliveryPayload}};
            Id -> {Id, stage_only}
        end,
    case valid_c2g_msg_id(MsgId) andalso is_binary(OriginalMsgId) andalso OriginalMsgId =/= <<>> of
        true ->
            stage_c2g(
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
                OriginalMsgId,
                %% R05-A：编辑/撤回 action 行不自毁。
                null,
                Delivery
            );
        false ->
            {error, invalid_msgid}
    end.

-spec valid_c2g_msg_id(term()) -> boolean().
valid_c2g_msg_id(MsgId) when is_binary(MsgId) ->
    byte_size(MsgId) >= 1 andalso byte_size(MsgId) =< 40;
valid_c2g_msg_id(_) ->
    false.

%% @doc R05-A（IMBOY-TIMEZONE-REPAIR-V1）：带自毁绝对期限的 C2G 持久接受。
%% ExpireAt 与 accepted_at 同事务落 staging 行（NULL=不自毁）；重复 msg_id
%% 整体回滚，期限不重赋。编辑/撤回 action 行（stage_action）传 null——
%% 动作消息本身不自毁。
-spec stage_c2g(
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
    undefined | binary(),
    binary() | null,
    stage_only
    | {delivery, undefined | {binary(), integer(), binary()}}
    | {delivery, undefined | {binary(), integer(), binary()}, {binary(), binary() | integer()}}
) -> {ok, term(), pos_integer(), [integer()]} | {error, term()}.
stage_c2g(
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
    OriginalMsgId,
    ExpireAt,
    Delivery
) ->
    %% Sequence、发送权限、recipient snapshot 与 staging INSERT 位于同一事务。
    %% 重复 msg_id 会整体回滚，不改变原行 conv_seq，也不制造序号 gap。
    ConvKey = msg_archive_ds:conv_key_c2g(ToId),
    Tb = tablename(),
    %% R03/D04：调用约定——C2G 路径的 ServerTs 参数即**首次持久接受事务内的
    %% 服务端接受时刻**（msg_c2g_logic 传 AcceptedAtRfc，修复历史上把客户端
    %% CreatedAt 写进 server_ts 的污染）。staging 行的 server_ts 与 accepted_at
    %% 同值落库；重复 msg_id 触发 UNIQUE(type, msg_id) 整体回滚，不重赋。
    Data0 = #{
        type => Type,
        msg_id => MsgId,
        msg_type => MsgType,
        action => Action,
        e2ee => msg_store_e2ee_to_jsonb(E2EE),
        payload => msg_store_payload_to_jsonb(Payload),
        from_id => FromId,
        to_id => ToId,
        created_at => CreatedAt,
        server_ts => ServerTs,
        accepted_at => ServerTs,
        retry_count => 0
    },
    %% R05-A：自毁绝对期限随接受事务落列；空值省略键（NULL=不自毁）。
    Data1 =
        case ExpireAt of
            null -> Data0;
            undefined -> Data0;
            <<>> -> Data0;
            _ -> Data0#{expire_at => ExpireAt}
        end,
    Data = put_sender_did(Data1, SenderDid),
    GenId = elib_tsid:generate(msg_store),
    case
        forward_attachment_repo:transaction(fun(Conn) ->
            %% 与 workspace 归档 UPDATE 锁同一行；先拿锁者决定消息是否被接受。
            ok = forward_attachment_repo:writable_group_tx(Conn, ToId),
            ok = micro_community_access_repo:lock_group_tx(Conn, ToId),
            ok = msg_journal_c2g_cutover_repo:ensure_pg_owner_tx(Conn, ToId),
            Seq = allocate_c2g_seq(Conn, ConvKey),
            MemberUids =
                case OriginalMsgId of
                    undefined ->
                        authorized_c2g_recipients(Conn, ToId, FromId, RequiredRole);
                    _ ->
                        authorized_c2g_action_recipients(
                            Conn, ToId, FromId, RequiredRole, OriginalMsgId
                        )
                end,
            ok = apply_group_session_attestation(
                Conn,
                MsgId,
                MsgType,
                Action,
                E2EE,
                Payload,
                FromId,
                ToId,
                SenderDid,
                Seq,
                MemberUids,
                RequiredRole,
                OriginalMsgId,
                CreatedAt
            ),
            ok = persist_c2g_request_identity(
                Conn,
                MsgId,
                FromId,
                ToId,
                Action,
                MsgType,
                maps:get(e2ee, Data),
                maps:get(payload, Data),
                maps:get(sender_did, Data, null),
                CreatedAt
            ),
            InsertedSnapshot = persist_c2g_recipient_snapshot(
                Conn, MsgId, FromId, ToId, Seq, MemberUids, CreatedAt, Delivery
            ),
            StagedData0 = Data#{id => GenId, conv_seq => Seq, to_id_list => MemberUids},
            StagedData =
                case Delivery of
                    stage_only -> StagedData0;
                    {delivery, _, _} -> StagedData0#{c2g_materialized => true};
                    {delivery, _} -> StagedData0#{c2g_materialized => true}
                end,
            {Sql, Params} = elib_pg_sql:insert(Tb, StagedData),
            %% 普通返回值会提交，所有失败都必须显式抛 rollback。
            case elib_pg:query(Conn, Sql, Params) of
                {ok, _} ->
                    case OriginalMsgId of
                        undefined ->
                            ok = forward_attachment_repo:accept_tx(
                                Conn, <<"c2g">>, MsgId, FromId, ToId, Seq
                            ),
                            ok = bind_group_attachment_anchors(
                                Conn, MsgId, FromId, ToId, Seq, payload_object_keys(Payload)
                            );
                        _ ->
                            ok = persist_c2g_revoke_fact(
                                Conn, Action, ToId, OriginalMsgId, MsgId, FromId, Seq
                            )
                    end,
                    case Delivery of
                        stage_only ->
                            ok;
                        {delivery, ReplyMeta} ->
                            ok = msg_c2g_repo:write_staged_msg_tx(
                                Conn, StagedData, ReplyMeta, InsertedSnapshot
                            );
                        {delivery, ReplyMeta, {PayloadJson, ToToken}} ->
                            ok = msg_c2g_repo:write_staged_msg_tx(
                                Conn, StagedData, ReplyMeta, InsertedSnapshot, PayloadJson, ToToken
                            )
                    end,
                    {ok, Seq, MemberUids};
                {error, {error, error, <<"23505">>, unique_violation, _, _}} ->
                    throw({rollback, {unique_violation, MsgId}});
                {error, Reason} ->
                    throw({rollback, Reason})
            end
        end)
    of
        {ok, Seq, MemberUids} when is_integer(Seq), Seq > 0, is_list(MemberUids) ->
            ok = forward_attachment_repo:mark_committed(<<"c2g">>, MsgId),
            {ok, GenId, Seq, MemberUids};
        {rollback, {unique_violation, MsgId}} ->
            {error, {unique_violation, MsgId}};
        {rollback, Reason} ->
            {error, Reason};
        {error, Reason} ->
            {error, Reason};
        Other ->
            Other
    end.

%% @private Room-key registration and PFv3 Megolm use share the same sequence-lock
%% transaction as membership authorization and staging persistence.
-spec apply_group_session_attestation(
    pid(),
    binary(),
    binary(),
    binary(),
    term(),
    term(),
    integer(),
    integer(),
    binary(),
    pos_integer(),
    [integer()],
    1 | 3,
    undefined | binary(),
    binary()
) -> ok.
apply_group_session_attestation(
    Conn,
    MsgId,
    MsgType,
    Action,
    E2EE,
    Payload,
    FromId,
    Gid,
    SenderDid,
    Seq,
    DeliveryUids,
    RequiredRole,
    OriginalMsgId,
    CreatedAt
) ->
    case group_session_operation(MsgType, Action, E2EE, Payload) of
        none ->
            ok;
        {error, Reason} ->
            throw({rollback, Reason});
        {register, SessionId, ClaimedGid} when ClaimedGid =:= Gid ->
            register_group_session(
                Conn,
                Gid,
                SessionId,
                MsgId,
                FromId,
                SenderDid,
                Seq,
                DeliveryUids,
                CreatedAt
            );
        {register, _SessionId, _ClaimedGid} ->
            throw({rollback, e2ee_session_scope_mismatch});
        {extend, SessionId, ClaimedGid} when ClaimedGid =:= Gid ->
            CurrentUids =
                case OriginalMsgId of
                    undefined -> DeliveryUids;
                    _ -> authorized_c2g_recipients(Conn, Gid, FromId, RequiredRole)
                end,
            extend_group_session(
                Conn, Gid, SessionId, FromId, SenderDid, Seq, CurrentUids, CreatedAt
            );
        {extend, _SessionId, _ClaimedGid} ->
            throw({rollback, e2ee_session_scope_mismatch})
    end.

%% @private Classify only the two security-relevant wire shapes. Legacy E2EE remains
%% readable/sendable during rollout but cannot receive a D3 historical-key grant.
-spec group_session_operation(binary(), binary(), term(), term()) ->
    none | {register | extend, binary(), integer()} | {error, atom()}.
group_session_operation(<<"e2ee_room_key">>, <<"e2ee_room_key">>, _E2EE, Payload) ->
    case decode_json_map(Payload) of
        #{<<"payload">> := RoomKey} when is_map(RoomKey) ->
            session_scope(RoomKey, register);
        _ ->
            {error, e2ee_room_key_invalid}
    end;
group_session_operation(_MsgType, Action, E2EE, _Payload) when
    Action =:= <<>> orelse Action =:= <<"message_edit">>
->
    case E2EE of
        #{<<"meta_version">> := 3, <<"protocol_metadata">> := Meta} when is_map(Meta) ->
            case maps:get(<<"protocol">>, Meta, undefined) of
                <<"megolm">> -> session_scope(Meta, extend);
                _ -> {error, e2ee_group_session_invalid}
            end;
        #{<<"meta_version">> := 3} ->
            {error, e2ee_group_session_invalid};
        _ ->
            none
    end;
group_session_operation(_MsgType, _Action, _E2EE, _Payload) ->
    none.

-spec decode_json_map(term()) -> map() | undefined.
decode_json_map(Map) when is_map(Map) ->
    Map;
decode_json_map(Bin) when is_binary(Bin) ->
    try jsone:decode(Bin, [{object_format, map}]) of
        Map when is_map(Map) -> Map;
        _ -> undefined
    catch
        _:_ -> undefined
    end;
decode_json_map(_) ->
    undefined.

-spec session_scope(map(), register | extend) ->
    {register | extend, binary(), integer()} | {error, atom()}.
session_scope(Map, Kind) ->
    SessionId = maps:get(<<"session_id">>, Map, <<>>),
    Gid = parse_positive_integer(maps:get(<<"gid">>, Map, undefined)),
    case
        is_binary(SessionId) andalso byte_size(SessionId) >= 1 andalso
            byte_size(SessionId) =< 256 andalso is_integer(Gid)
    of
        true -> {Kind, SessionId, Gid};
        false -> {error, e2ee_group_session_invalid}
    end.

-spec parse_positive_integer(term()) -> pos_integer() | undefined.
parse_positive_integer(Value) when is_integer(Value), Value > 0 ->
    Value;
parse_positive_integer(Value) when is_binary(Value) ->
    try binary_to_integer(Value) of
        Parsed when Parsed > 0 -> Parsed;
        _ -> undefined
    catch
        _:_ -> undefined
    end;
parse_positive_integer(_) ->
    undefined.

-spec register_group_session(
    pid(), integer(), binary(), binary(), integer(), binary(), pos_integer(), [integer()], binary()
) -> ok.
register_group_session(
    Conn, Gid, SessionId, MsgId, FromId, SenderDid, Seq, RecipientUids0, CreatedAt
) ->
    RecipientUids = lists:usort(RecipientUids0),
    require_sender_device(SenderDid),
    Generations = current_group_generations(Conn, Gid, RecipientUids),
    Sql =
        <<"INSERT INTO public.e2ee_group_session_attestation ",
            "(group_id, session_id, sender_uid, sender_did, room_key_msg_id, ",
            "recipient_uids, start_seq, end_seq, created_at, updated_at) ",
            "VALUES ($1, $2, $3, $4, $5, $6, $7, $7, $8, $8) ",
            "ON CONFLICT (group_id, session_id) DO NOTHING RETURNING session_id">>,
    Params = [Gid, SessionId, FromId, SenderDid, MsgId, RecipientUids, Seq, CreatedAt],
    case elib_pg:query(Conn, Sql, Params) of
        {ok, [_]} ->
            persist_group_session_members(Conn, Gid, SessionId, Generations);
        {ok, []} ->
            verify_existing_group_session(
                Conn, Gid, SessionId, MsgId, FromId, SenderDid, RecipientUids, Generations
            );
        {error, Reason} ->
            throw({rollback, {e2ee_session_register_failed, Reason}});
        Other ->
            throw({rollback, {unexpected_e2ee_session_register, Other}})
    end.

-spec extend_group_session(
    pid(), integer(), binary(), integer(), binary(), pos_integer(), [integer()], binary()
) -> ok.
extend_group_session(Conn, Gid, SessionId, FromId, SenderDid, Seq, RecipientUids0, CreatedAt) ->
    RecipientUids = lists:usort(RecipientUids0),
    require_sender_device(SenderDid),
    Generations = current_group_generations(Conn, Gid, RecipientUids),
    verify_existing_group_session(
        Conn, Gid, SessionId, undefined, FromId, SenderDid, RecipientUids, Generations
    ),
    Sql =
        <<"UPDATE public.e2ee_group_session_attestation ", "SET end_seq = $5, updated_at = $6 ",
            "WHERE group_id = $1 AND session_id = $2 AND sender_uid = $3 ",
            "AND sender_did = $4 AND end_seq < $5 RETURNING session_id">>,
    case elib_pg:query(Conn, Sql, [Gid, SessionId, FromId, SenderDid, Seq, CreatedAt]) of
        {ok, [_]} -> ok;
        {ok, []} -> throw({rollback, e2ee_session_stale});
        {error, Reason} -> throw({rollback, {e2ee_session_extend_failed, Reason}});
        Other -> throw({rollback, {unexpected_e2ee_session_extend, Other}})
    end.

-spec require_sender_device(term()) -> ok | no_return().
require_sender_device(SenderDid) when
    is_binary(SenderDid),
    byte_size(SenderDid) >= 1,
    byte_size(SenderDid) =< 128
->
    ok;
require_sender_device(_) ->
    throw({rollback, e2ee_sender_device_missing}).

-spec current_group_generations(pid(), integer(), [integer()]) -> [map()].
current_group_generations(Conn, Gid, RecipientUids) ->
    Sql =
        <<"SELECT gmg.user_id, gmg.generation_no, gmg.start_seq ",
            "FROM public.group_member_generation gmg ",
            "JOIN public.group_member gm ON gm.group_id = gmg.group_id ",
            "AND gm.user_id = gmg.user_id AND gm.status = 1 ",
            "WHERE gmg.group_id = $1 AND gmg.end_seq IS NULL ",
            "AND gmg.user_id = ANY($2::bigint[]) ORDER BY gmg.user_id">>,
    case elib_pg:query(Conn, Sql, [Gid, RecipientUids]) of
        {ok, Rows} when length(Rows) =:= length(RecipientUids) ->
            case [maps:get(<<"user_id">>, Row, undefined) || Row <- Rows] of
                RecipientUids -> Rows;
                _ -> throw({rollback, e2ee_session_generation_mismatch})
            end;
        {ok, _} ->
            throw({rollback, e2ee_session_generation_mismatch});
        {error, Reason} ->
            throw({rollback, {e2ee_session_generation_read_failed, Reason}})
    end.

-spec persist_group_session_members(pid(), integer(), binary(), [map()]) -> ok.
persist_group_session_members(Conn, Gid, SessionId, Generations) ->
    Uids = [maps:get(<<"user_id">>, Row) || Row <- Generations],
    GenNos = [maps:get(<<"generation_no">>, Row) || Row <- Generations],
    StartSeqs = [maps:get(<<"start_seq">>, Row) || Row <- Generations],
    Sql =
        <<"INSERT INTO public.e2ee_group_session_member ",
            "(group_id, session_id, user_id, generation_no, generation_start_seq) ",
            "SELECT $1, $2, x.user_id, x.generation_no, x.start_seq ",
            "FROM unnest($3::bigint[], $4::integer[], $5::bigint[]) ",
            "AS x(user_id, generation_no, start_seq) RETURNING user_id">>,
    case elib_pg:query(Conn, Sql, [Gid, SessionId, Uids, GenNos, StartSeqs]) of
        {ok, Rows} when length(Rows) =:= length(Uids) -> ok;
        {ok, _} -> throw({rollback, e2ee_session_member_persist_mismatch});
        {error, Reason} -> throw({rollback, {e2ee_session_member_persist_failed, Reason}})
    end.

-spec verify_existing_group_session(
    pid(), integer(), binary(), undefined | binary(), integer(), binary(), [integer()], [map()]
) -> ok.
verify_existing_group_session(
    Conn, Gid, SessionId, ExpectedMsgId, FromId, SenderDid, RecipientUids, Generations
) ->
    Sql =
        <<"SELECT sender_uid, sender_did, room_key_msg_id, recipient_uids ",
            "FROM public.e2ee_group_session_attestation ",
            "WHERE group_id = $1 AND session_id = $2">>,
    case elib_pg:query(Conn, Sql, [Gid, SessionId]) of
        {ok, [
            #{
                <<"sender_uid">> := FromId,
                <<"sender_did">> := SenderDid,
                <<"room_key_msg_id">> := RoomKeyMsgId,
                <<"recipient_uids">> := RecipientUids
            }
        ]} when ExpectedMsgId =:= undefined orelse ExpectedMsgId =:= RoomKeyMsgId ->
            verify_group_session_members(Conn, Gid, SessionId, Generations);
        {ok, [_]} ->
            throw({rollback, e2ee_session_conflict});
        {ok, []} ->
            throw({rollback, e2ee_session_unattested});
        {error, Reason} ->
            throw({rollback, {e2ee_session_read_failed, Reason}});
        Other ->
            throw({rollback, {unexpected_e2ee_session_read, Other}})
    end.

-spec verify_group_session_members(pid(), integer(), binary(), [map()]) -> ok.
verify_group_session_members(Conn, Gid, SessionId, Generations) ->
    Sql =
        <<"SELECT user_id, generation_no, generation_start_seq AS start_seq ",
            "FROM public.e2ee_group_session_member ",
            "WHERE group_id = $1 AND session_id = $2 ORDER BY user_id">>,
    case elib_pg:query(Conn, Sql, [Gid, SessionId]) of
        {ok, Generations} -> ok;
        {ok, _} -> throw({rollback, e2ee_session_generation_mismatch});
        {error, Reason} -> throw({rollback, {e2ee_session_member_read_failed, Reason}})
    end.

%% @doc D3 grant source: current active membership must match the immutable generation
%% captured when this room-key session was accepted. The returned interval is the
%% server-maintained monotonic session range, not a caller-supplied value.
-spec authorize_group_session_history(integer(), integer(), binary()) ->
    {ok, map()} | {error, denied}.
authorize_group_session_history(Uid, Gid, SessionId) ->
    Sql =
        <<"SELECT sm.generation_no, sa.start_seq, sa.end_seq ",
            "FROM public.e2ee_group_session_attestation sa ",
            "JOIN public.e2ee_group_session_member sm ",
            "ON sm.group_id = sa.group_id AND sm.session_id = sa.session_id ",
            "JOIN public.group_member gm ON gm.group_id = sm.group_id ",
            "AND gm.user_id = sm.user_id AND gm.status = 1 ",
            "JOIN public.group_member_generation gmg ON gmg.group_id = sm.group_id ",
            "AND gmg.user_id = sm.user_id AND gmg.end_seq IS NULL ",
            "AND gmg.generation_no = sm.generation_no ",
            "JOIN public.\"group\" grp ON grp.id = sm.group_id AND grp.status = 1 ",
            "WHERE sa.group_id = $1 AND sa.session_id = $2 AND sm.user_id = $3 ",
            "AND sa.start_seq >= sm.generation_start_seq ", "AND sa.end_seq >= sa.start_seq ",
            "AND NOT EXISTS(SELECT 1 FROM public.channel mc WHERE mc.discussion_group_id=grp.id)">>,
    case elib_pg:query(Sql, [Gid, SessionId, Uid]) of
        {ok, [
            #{
                <<"generation_no">> := GenNo,
                <<"start_seq">> := StartSeq,
                <<"end_seq">> := EndSeq
            }
        ]} when
            is_integer(GenNo),
            GenNo > 0,
            is_integer(StartSeq),
            StartSeq > 0,
            is_integer(EndSeq),
            EndSeq >= StartSeq
        ->
            {ok, #{generation_no => GenNo, start_seq => StartSeq, end_seq => EndSeq}};
        {ok, _} ->
            {error, denied};
        {error, _} ->
            {error, denied}
    end.

%% @private 请求账本覆盖正式消息生命周期；相同 msg_id 只有完整请求身份一致才是重试。
-spec persist_c2g_request_identity(
    pid(),
    binary(),
    integer(),
    integer(),
    binary(),
    binary(),
    binary(),
    binary(),
    null | binary(),
    binary()
) -> ok.
persist_c2g_request_identity(
    Conn, MsgId, FromId, Gid, Action, MsgType, E2EE, Payload, SenderDid, CreatedAt
) ->
    Sql =
        <<"INSERT INTO public.msg_c2g_request_ledger ",
            "(msg_id, from_id, to_gid, action, request_hash, created_at) ",
            "VALUES ($1, $2, $3, $4, ", "digest(convert_to(jsonb_build_array($5::text, $6::jsonb, ",
            "CASE WHEN jsonb_typeof($7::jsonb) = 'object' THEN ",
            "$7::jsonb - 'server_ts' - 'revoked_at' - 'edited_at' ",
            "#- '{payload,server_ts}' #- '{payload,revoked_at}' #- '{payload,edited_at}' ",
            "ELSE $7::jsonb END, ", "COALESCE($8::text, ''))::text, 'UTF8'), 'sha256'), $9) ",
            "ON CONFLICT (msg_id) DO NOTHING RETURNING msg_id">>,
    Params = [MsgId, FromId, Gid, Action, MsgType, E2EE, Payload, SenderDid, CreatedAt],
    case elib_pg:query(Conn, Sql, Params) of
        {ok, [_]} ->
            ok;
        {ok, []} ->
            verify_c2g_duplicate_identity(Conn, Params);
        {error, Reason} ->
            throw({rollback, {request_ledger_persist_failed, Reason}});
        Other ->
            throw({rollback, {unexpected_request_ledger_persist, Other}})
    end.

-spec verify_c2g_duplicate_identity(pid(), [term()]) -> no_return().
verify_c2g_duplicate_identity(
    Conn, [MsgId, FromId, Gid, Action, MsgType, E2EE, Payload, SenderDid, _CreatedAt]
) ->
    Sql =
        <<"SELECT from_id, to_gid, action IS NOT DISTINCT FROM $2::text AS same_action, ",
            "request_hash = digest(convert_to(jsonb_build_array($3::text, $4::jsonb, ",
            "CASE WHEN jsonb_typeof($5::jsonb) = 'object' THEN ",
            "$5::jsonb - 'server_ts' - 'revoked_at' - 'edited_at' ",
            "#- '{payload,server_ts}' #- '{payload,revoked_at}' #- '{payload,edited_at}' ",
            "ELSE $5::jsonb END, ",
            "COALESCE($6::text, ''))::text, 'UTF8'), 'sha256') AS same_request ",
            "FROM public.msg_c2g_request_ledger WHERE msg_id = $1">>,
    VerifyParams = [MsgId, Action, MsgType, E2EE, Payload, SenderDid],
    case elib_pg:query(Conn, Sql, VerifyParams) of
        {ok, [
            #{
                <<"from_id">> := FromId,
                <<"to_gid">> := Gid,
                <<"same_action">> := true,
                <<"same_request">> := true
            }
        ]} ->
            throw({rollback, {unique_violation, MsgId}});
        {ok, [_]} ->
            throw({rollback, msg_id_conflict});
        {ok, []} ->
            throw({rollback, {request_ledger_conflict_missing, MsgId}});
        {error, Reason} ->
            throw({rollback, {request_ledger_conflict_read_failed, Reason}});
        Other ->
            throw({rollback, {unexpected_request_ledger_conflict_read, Other}})
    end.

%% @private 不可变收件人快照不随离线 ACK、timeline retention 或 staging 清理删除。
%% Serialize revocation with consumers that verify the source message.
persist_c2g_revoke_fact(Conn, <<"message_revoke_ack">>, Gid, Original, ActionId, Uid, Seq) ->
    Lock = <<"c2g_forward_revoke:", (integer_to_binary(Gid))/binary, ":", Original/binary>>,
    case elib_pg:query(Conn, <<"SELECT pg_advisory_xact_lock(hashtextextended($1,0))">>, [Lock]) of
        {ok, _} -> ok;
        {error, Reason} -> throw({rollback, {revoke_lock_failed, Reason}})
    end,
    case
        elib_pg:execute(
            Conn,
            <<
                "INSERT INTO public.c2g_revoke_fact"
                " (group_id,original_msg_id,action_msg_id,actor_uid,accepted_seq)"
                " VALUES ($1,$2,$3,$4,$5) ON CONFLICT (group_id,original_msg_id) DO NOTHING"
            >>,
            [Gid, Original, ActionId, Uid, Seq]
        )
    of
        {ok, _} ->
            %% BE-05:LOCAL:04/05 撤回事实与正文 tombstone 同事务落地——历史重拉
            %% 只见控制事实，不重新显示被限制内容（对齐 c2c revoke_offline_atomic
            %% 语义；00000258 的编辑事实仍不重写正文，仅撤回收敛正式行）。
            %% ON CONFLICT 重放时幂等重刷同一 tombstone。
            TombPayload =
                jsone:encode(
                    #{
                        <<"action">> => <<"message_revoke_ack">>,
                        <<"original_msg_id">> => Original,
                        <<"content">> => <<>>
                    },
                    [native_utf8]
                ),
            case
                elib_pg:execute(
                    Conn,
                    <<
                        "UPDATE public.msg_store SET payload=$1::jsonb,"
                        "server_ts=clock_timestamp() "
                        "WHERE chat_type='c2g' AND msg_id=$2 AND group_id=$3"
                    >>,
                    [TombPayload, Original, Gid]
                )
            of
                {ok, _} -> ok;
                {error, Reason3} -> throw({rollback, {revoke_tombstone_failed, Reason3}})
            end;
        {error, Reason2} ->
            throw({rollback, {revoke_fact_failed, Reason2}})
    end;
persist_c2g_revoke_fact(_, _, _, _, _, _, _) ->
    ok.

-spec persist_c2g_recipient_snapshot(
    pid(), binary(), integer(), integer(), integer(), [integer()], binary(), term()
) -> undefined | map().
persist_c2g_recipient_snapshot(Conn, MsgId, FromId, Gid, Seq, RecipientUids, CreatedAt, Delivery) ->
    Insert =
        <<"INSERT INTO public.msg_c2g_recipient_snapshot ",
            "(msg_id, from_id, to_gid, conv_seq, recipient_uids, created_at) ",
            "VALUES ($1, $2, $3, $4, $5, $6) ",
            "ON CONFLICT (msg_id) DO NOTHING RETURNING msg_id">>,
    Sql =
        case Delivery of
            stage_only -> Insert;
            {delivery, _, _} -> <<Insert/binary, ", from_id, to_gid, conv_seq, recipient_uids">>;
            {delivery, _} -> <<Insert/binary, ", from_id, to_gid, conv_seq, recipient_uids">>
        end,
    case elib_pg:query(Conn, Sql, [MsgId, FromId, Gid, Seq, RecipientUids, CreatedAt]) of
        {ok, [_]} when Delivery =:= stage_only ->
            undefined;
        {ok, [
            #{
                <<"msg_id">> := MsgId,
                <<"from_id">> := FromId,
                <<"to_gid">> := Gid,
                <<"conv_seq">> := Seq,
                <<"recipient_uids">> := RecipientUids
            } = Snapshot
        ]} ->
            Snapshot;
        {ok, [_]} ->
            throw({rollback, accepted_snapshot_mismatch});
        {ok, []} ->
            throw({rollback, {recipient_snapshot_conflict, MsgId}});
        {error, Reason} ->
            throw({rollback, {recipient_snapshot_persist_failed, Reason}});
        Other ->
            throw({rollback, {unexpected_recipient_snapshot_persist, Other}})
    end.

insert_staging_row(Tb, Data2, GenId, MsgId) ->
    {Sql, Params} = elib_pg_sql:insert(Tb, Data2),
    %% 【幂等性修复】捕获唯一约束错误
    %% Q06（AC11 真库注入修复）：真实 epgsql 唯一冲突形状为
    %% {error, {error, Severity, <<"23505">>, unique_violation, Msg, Extra}}
    %% （全仓 passport_logic/bot_ds 等 15+ 处同款）；此前的三层
    %% {error, {error, {error, <<"23505">>, ...}}} 形状在真实链路中不存在，
    %% 仅被 mock 测试伪造——真实重发（staging UNIQUE(type,msg_id) 冲突）
    %% 落入兜底分支返回原始错误，C2C 重发无法幂等收敛为 duplicate。
    case elib_pg:query(Sql, Params) of
        {ok, _} ->
            {ok, GenId};
        {error, {error, _Severity, <<"23505">>, unique_violation, _Msg, _Extra}} ->
            %% PostgreSQL 唯一约束错误：消息已存在（幂等性）
            {error, {unique_violation, MsgId}};
        {error, Reason} ->
            {error, Reason}
    end.

%% The reminder terminal state and its durable S2C staging row must commit together.
stage_schedule_remind_tx(Conn, MsgId, ToId, Payload, CreatedAt) ->
    Row = single_staging_row(
        <<"s2c">>,
        MsgId,
        <<>>,
        <<"schedule_remind">>,
        null,
        jsone:encode(Payload, [native_utf8]),
        0,
        ToId,
        CreatedAt,
        CreatedAt,
        <<>>,
        elib_dt:to_rfc3339(elib_dt:millisecond(), millisecond, "Z"),
        null
    ),
    {Sql, Params} = elib_pg_sql:insert(tablename(), Row),
    Match =
        <<" ON CONFLICT (type,msg_id) DO UPDATE SET id=msg_store_staging.id ",
            "WHERE msg_store_staging.to_id=EXCLUDED.to_id AND msg_store_staging.action=EXCLUDED.action ",
            "AND msg_store_staging.payload=EXCLUDED.payload RETURNING id">>,
    case elib_pg:query(Conn, <<Sql/binary, Match/binary>>, Params) of
        {ok, [#{<<"id">> := Id}]} -> {ok, Id};
        {ok, []} -> {error, staging_identity_conflict};
        {error, _} = Error -> Error
    end.

%% W04.b（channel-group-ux v2.2 §6.4）：群/频道创建受理的持久 s2c 通知在
%% 受理事务内 staging（提交前无任何对外可见投递）；提交后的 kick/drain
%% 与在线 send_next 由调用方（msg_s2c_ds:send_tx）经 elib_pg:after_commit
%% 注册，镜像 stage_schedule_remind_tx 的链路分工。MsgId 由调用方按
%% 逻辑效果身份确定性派生——staging UNIQUE(type,msg_id) 使同效果的意外
%% 重复入队以 23505 中止而非重复投递（J23.c 固定消息身份）。
-spec stage_s2c_tx(
    pid(), binary(), binary(), binary() | map(), integer(), integer(), binary()
) ->
    {ok, integer()} | {error, term()}.
stage_s2c_tx(Conn, MsgId, Action, Payload, FromId, ToId, CreatedAt) ->
    Row = single_staging_row(
        <<"s2c">>,
        MsgId,
        <<>>,
        Action,
        null,
        jsone:encode(Payload, [native_utf8]),
        FromId,
        ToId,
        CreatedAt,
        CreatedAt,
        <<>>,
        elib_dt:to_rfc3339(elib_dt:millisecond(), millisecond, "Z"),
        null
    ),
    {Sql, Params} = elib_pg_sql:insert(tablename(), Row),
    case elib_pg:execute_count(Conn, Sql, Params) of
        {ok, 1} -> {ok, maps:get(id, Row)};
        {ok, Count} -> {error, {unexpected_staging_count, Count}};
        {error, _} = Error -> Error
    end.
allocate_c2g_seq(Conn, ConvKey) ->
    try epgsql:equery(Conn, stage_conv_seq_sql(), [ConvKey]) of
        {ok, _, _, [{Seq}]} when is_integer(Seq), Seq >= 1 ->
            Seq;
        {error, Reason} ->
            throw({rollback, {conv_seq_allocate_failed, Reason}});
        Other ->
            throw({rollback, {conv_seq_allocate_failed, {unexpected_result, Other}}})
    catch
        throw:{rollback, _} = Rollback -> throw(Rollback);
        Class:Reason -> throw({rollback, {conv_seq_allocate_failed, {Class, Reason}}})
    end.

%% @private C2G staging INSERT 成功后、事务提交前，把同一发送者预先确认的群附件
%% 绑定到权威 conv_seq。普通消息无匹配行时是合法 no-op；未绑定附件下载侧仍拒绝。
%% 旧客户端兜底（purpose="attachment" 旧合同不落 anchor_msg_id）：anchor_msg_id
%% 匹配零行且 payload 引用了 object_key 时，按 creator+scope+scope_ref+path 补绑
%% ——conv_seq 语义不变（发送时在群者可见）；否则该附件收发双方 mint 永久
%% fail-closed（attachment_repo:group_access_sql/1 要求聊天附件 anchor 非空）。
-spec bind_group_attachment_anchors(pid(), binary(), integer(), integer(), integer(), [binary()]) ->
    ok.
bind_group_attachment_anchors(Conn, MsgId, FromId, Gid, Seq, ObjectKeys) ->
    Sql =
        <<"UPDATE public.attachment SET anchor_conv_seq = $4, updated_at = now() ",
            "WHERE anchor_msg_id = $1 AND creator_user_id = $2 ",
            "AND scope = 'group' AND scope_ref = $3::text ",
            "AND group_file_id IS NULL AND anchor_conv_seq IS NULL AND status >= 0 RETURNING id">>,
    case elib_pg:query(Conn, Sql, [MsgId, FromId, Gid, Seq]) of
        {ok, []} when ObjectKeys =/= [] ->
            FallbackSql =
                <<"UPDATE public.attachment SET anchor_conv_seq = $3, updated_at = now() ",
                    "WHERE creator_user_id = $1 AND scope = 'group' ",
                    "AND scope_ref = $2::text AND path = ANY($4::text[]) ",
                    "AND group_file_id IS NULL AND anchor_conv_seq IS NULL AND status >= 0 ",
                    "RETURNING id">>,
            case elib_pg:query(Conn, FallbackSql, [FromId, Gid, Seq, ObjectKeys]) of
                {ok, FallbackRows} ->
                    audit_group_anchor_binds(Conn, MsgId, FromId, Gid, Seq, FallbackRows),
                    ok;
                {error, Reason} ->
                    throw({rollback, {attachment_anchor_bind_failed, Reason}})
            end;
        {ok, Rows} ->
            audit_group_anchor_binds(Conn, MsgId, FromId, Gid, Seq, Rows),
            ok;
        {error, Reason} ->
            throw({rollback, {attachment_anchor_bind_failed, Reason}})
    end.

%% @private 绑定成功的审计事件（file.message_bound）；审计失败整体回滚。
audit_group_anchor_binds(_Conn, _MsgId, _FromId, _Gid, _Seq, []) ->
    ok;
audit_group_anchor_binds(Conn, MsgId, FromId, Gid, Seq, [#{<<"id">> := Id} | Rest]) ->
    case
        enterprise_audit_event_repo:append_scope_file_tx(
            Conn,
            {group, Gid},
            FromId,
            #{
                resource_type => <<"attachment">>,
                resource_id => Id,
                action => <<"file.message_bound">>,
                detail => #{<<"msg_id">> => MsgId, <<"conv_seq">> => Seq}
            }
        )
    of
        ok -> audit_group_anchor_binds(Conn, MsgId, FromId, Gid, Seq, Rest);
        {error, AuditReason} -> throw({rollback, AuditReason})
    end.

%% @private 提取消息 payload 引用的附件 object_key（顶层 + 多图 images[] +
%% 缩略图 thumbs[]）。形状未知时提不出即空表=不兜底，绝不猜测。
-spec payload_object_keys(term()) -> [binary()].
payload_object_keys(Payload) when is_map(Payload) ->
    Top =
        case maps:get(<<"object_key">>, Payload, null) of
            K when is_binary(K), K =/= <<>> -> [K];
            _ -> []
        end,
    Nested = lists:append(
        [
            payload_object_keys(V)
         || Group <- [maps:get(<<"images">>, Payload, [])],
            is_list(Group),
            V <- Group,
            is_map(V)
        ] ++
            [
                payload_object_keys(V)
             || Group <- [maps:get(<<"thumbs">>, Payload, [])],
                is_list(Group),
                V <- Group,
                is_map(V)
            ]
    ),
    lists:usort(Top ++ Nested);
payload_object_keys(_) ->
    [].

%% @private sequence 行锁已由调用方持有；本查询在同一事务的新 READ COMMITTED
%% snapshot 中重新验证发送者，并固化所有下游必须复用的 active recipient 集合。
-spec authorized_c2g_recipients(pid(), integer(), integer(), 1 | 3) -> [integer()].
authorized_c2g_recipients(Conn, Gid, FromId, RequiredRole) ->
    ProbeLimit = ?MAX_C2G_RECIPIENTS + 1,
    Sql = msg_c2g_recipient_sql:recipients(),
    %% Q-03 v5 修复：命名 prepared 快路径（SQL 文本即缓存键，策略切换自新名）。
    case elib_pg:query_named(Conn, Sql, [Gid, FromId, RequiredRole, ProbeLimit]) of
        {ok, []} ->
            throw({rollback, forbidden});
        {ok, Rows} when length(Rows) > ?MAX_C2G_RECIPIENTS ->
            throw({rollback, recipient_limit_exceeded});
        {ok, Rows} ->
            case [Uid || #{<<"user_id">> := Uid} <- Rows, is_integer(Uid)] of
                Uids when length(Uids) =:= length(Rows) -> Uids;
                _ -> throw({rollback, invalid_recipient_row})
            end;
        {error, Reason} ->
            throw({rollback, {recipient_snapshot_failed, Reason}})
    end.

%% @private 原消息的不可变 recipient snapshot 与 staging 在同一事务提交；离线 ACK、
%% timeline retention 和 staging 清理都不会改变它。当前 generation 仍必须覆盖原 seq。
-spec authorized_c2g_action_recipients(pid(), integer(), integer(), 1 | 3, binary()) ->
    [integer()].
authorized_c2g_action_recipients(Conn, Gid, FromId, RequiredRole, OriginalMsgId) ->
    ProbeLimit = ?MAX_C2G_RECIPIENTS + 1,
    Sql = action_recipient_sql(),
    %% Q-03 v5 修复：与 recipients/0 同一命名 prepared 通道。
    case elib_pg:query_named(Conn, Sql, [Gid, FromId, RequiredRole, OriginalMsgId, ProbeLimit]) of
        {ok, []} ->
            throw({rollback, action_target_forbidden});
        {ok, Rows} when length(Rows) > ?MAX_C2G_RECIPIENTS ->
            throw({rollback, recipient_limit_exceeded});
        {ok, Rows} ->
            case [Uid || #{<<"user_id">> := Uid} <- Rows, is_integer(Uid)] of
                Uids when length(Uids) =:= length(Rows) -> Uids;
                _ -> throw({rollback, invalid_recipient_row})
            end;
        {error, Reason} ->
            throw({rollback, {recipient_snapshot_failed, Reason}})
    end.

-spec action_recipient_sql() -> binary().
action_recipient_sql() ->
    msg_c2g_recipient_sql:action().

%% @private
%% @doc 仅在设备标识非空时写该列；空值一律保持 NULL。
%% 与 message_ds:with_sender_device/2 的「缺字段时不补空值」同一语义。
-spec put_sender_did(map(), term()) -> map().
put_sender_did(Data, Did) when is_binary(Did), Did =/= <<>> ->
    Data#{sender_did => Did};
put_sender_did(Data, _Did) ->
    Data.

%% @doc R03/D04 读侧兼容：解析一行的"可信接受时间"（毫秒 UTC）。
%%
%% D04 冻结合同：accepted_at 是唯一高可信来源；旧行 accepted_at IS NULL 时
%% 回退现有 server_ts / created_at 现值并显式标记 low_trust（它们可能是被
%% 客户端时间污染过的历史值），**绝不**用 now() 回填。排序权威始终是
%% conv_seq，本函数的输出只用于业务窗口计算与展示。
%%
%% @param Row 含 <<"accepted_at">> / <<"server_ts">> / <<"created_at">> 键的行
%%            （timestamptz 列经 codec 解码为 RFC3339 binary）
%% @return {ok, Ms :: integer(), trusted | low_trust} | {error, no_time_source}
-spec resolve_accepted_ms(map()) -> {ok, integer(), trusted | low_trust} | {error, no_time_source}.
resolve_accepted_ms(Row) when is_map(Row) ->
    Candidates = [
        {<<"accepted_at">>, trusted},
        {<<"server_ts">>, low_trust},
        {<<"created_at">>, low_trust}
    ],
    resolve_first_time(Candidates, Row).

-spec resolve_first_time([{binary(), trusted | low_trust}], map()) ->
    {ok, integer(), trusted | low_trust} | {error, no_time_source}.
resolve_first_time([], _Row) ->
    {error, no_time_source};
resolve_first_time([{Key, Trust} | Rest], Row) ->
    case elib_dt:rfc3339_to(maps:get(Key, Row, null)) of
        Ms when is_integer(Ms) ->
            {ok, Ms, Trust};
        _ ->
            resolve_first_time(Rest, Row)
    end.

%% @doc 删除备份表记录（消息成功写入正式表后调用）
-spec unstage(binary(), binary()) -> {ok, integer()} | {error, any()}.
unstage(Type, MsgId) ->
    Tb = tablename(),
    Sql = <<"DELETE FROM ", Tb/binary, " WHERE type = $1 AND msg_id = $2">>,
    elib_pg:execute(Sql, [Type, MsgId]).

%% @doc 抢占未处理消息（FOR UPDATE SKIP LOCKED），并设置 lease（available_at）。
%%
%% T06 租约 fencing：lease UPDATE 不再忽略返回结果——带 RETURNING id,
%% available_at::text AS lease_token，核对 RETURNING 行数与 claim 行数一致后，
%% 把原始精度 token 合并进每个返回行（`lease_token` 字段）。worker 侧对该
%% token 做逐行 CAS 续租与带条件完成/失败/终态写回；stale owner 写回 0 行。
%% 消费方不识别 `lease_token` 时按普通多余字段忽略，旧行为不受影响。
-spec claim_pending(pos_integer(), pos_integer()) -> {ok, list(map())} | {error, term()}.
claim_pending(Limit, LeaseSeconds) ->
    Tb = tablename(),
    elib_pg:with_tx(fun(Conn) ->
        Sql = <<
            "SELECT id, type, msg_id, payload, from_id, to_id, to_id_list, created_at, server_ts, retry_count, "
            "msg_type, action, e2ee, sender_did, conv_seq, accepted_at, expire_at, "
            "reply_to_msg_id, reply_to_from_id, reply_snippet, c2g_materialized "
            "FROM ",
            Tb/binary,
            " WHERE processed_at IS NULL ",
            " AND available_at <= NOW() ",
            " ORDER BY created_at ASC ",
            " LIMIT $1 ",
            " FOR UPDATE SKIP LOCKED"
        >>,
        case elib_pg:query(Conn, Sql, [Limit]) of
            {ok, Rows} ->
                case Rows of
                    [] ->
                        {ok, []};
                    _ ->
                        Ids = [maps:get(<<"id">>, Row) || Row <- Rows],
                        LeaseSql =
                            <<"UPDATE ", Tb/binary,
                                " SET available_at = NOW() + INTERVAL '1 second' * $1 ",
                                " WHERE id = ANY($2) ", "RETURNING id, available_at::text">>,
                        case elib_pg:execute(Conn, LeaseSql, [LeaseSeconds, Ids]) of
                            {ok, Count, TokenTuples} when
                                is_integer(Count), is_list(TokenTuples)
                            ->
                                case Count =:= length(Rows) andalso TokenTuples =/= [] of
                                    true ->
                                        TokenMap = maps:from_list([
                                            {Id, Token}
                                         || {Id, Token} <- TokenTuples
                                        ]),
                                        case map_size(TokenMap) =:= length(Rows) of
                                            true ->
                                                {ok, [
                                                    Row#{
                                                        <<"lease_token">> =>
                                                            maps:get(
                                                                maps:get(<<"id">>, Row), TokenMap
                                                            )
                                                    }
                                                 || Row <- Rows
                                                ]};
                                            false ->
                                                {error, lease_token_mismatch}
                                        end;
                                    false ->
                                        {error, lease_returning_mismatch}
                                end;
                            {ok, _NoReturningShape} ->
                                %% 驱动/桩未携带 RETURNING 行（旧形态）：降级返回
                                %% 不带 token 的行，worker 按无 token 旧路径处理。
                                {ok, Rows};
                            {error, Reason} ->
                                {error, Reason}
                        end
                end;
            {error, Reason} ->
                {error, Reason}
        end
    end).

%% @doc 逐行 CAS 续租：仅当行仍由本 claim 持有（available_at 未变）时延长
%% lease，并 RETURNING 续租后的新 token（新 available_at 原始精度文本）——
%% 续租成功即意味着旧 token 失效，调用方必须用返回的新 token 做后续
%% 完成/失败/终态写回。返回 {ok, 0} 表示租约已过期被其他 worker 重领或
%% 行已进入终态，调用方必须跳过该行，不得继续写正式表或 ACK 清理。
-spec renew_lease(integer(), binary(), pos_integer()) ->
    {ok, binary()} | {ok, 0} | {error, term()}.
renew_lease(Id, LeaseToken, LeaseSeconds) ->
    Tb = tablename(),
    Sql = <<
        "UPDATE ",
        Tb/binary,
        " SET available_at = NOW() + INTERVAL '1 second' * $1 ",
        "WHERE id = $2 AND processed_at IS NULL AND available_at = $3::timestamptz ",
        "RETURNING available_at::text"
    >>,
    case elib_pg:execute(Sql, [LeaseSeconds, Id, LeaseToken]) of
        {ok, 1, [{NewToken}]} when is_binary(NewToken) ->
            {ok, NewToken};
        {ok, 0} ->
            {ok, 0};
        {ok, 0, []} ->
            {ok, 0};
        {ok, Unexpected} ->
            {error, {renew_unexpected_result, Unexpected}};
        {error, Reason} ->
            {error, Reason}
    end.

%% @doc 仅标记同类型、同 ID 的待处理消息，保留终态错误供审计。
%% Complete only the claimed type and ID; preserve terminal failure evidence.
%% @param Type staging 消息类型
%% @param MsgId 消息唯一ID
%% @return {ok, Count} | {error, any()}
-spec mark_processed(binary(), binary()) -> {ok, integer()} | {error, any()}.
mark_processed(Type, MsgId) ->
    elib_pg:execute(mark_processed_sql(), [Type, MsgId]).

mark_processed(Conn, Type, MsgId) ->
    elib_pg:execute(Conn, mark_processed_sql(), [Type, MsgId]).

%% @doc 带 token CAS 的完成写回：stale owner（租约被重领）更新 0 行，
%% 完成事务必须因此中止，绝不能继续触发 ACK 清理。
-spec mark_processed(pid(), binary(), binary(), binary()) ->
    {ok, non_neg_integer()} | {error, term()}.
mark_processed(Conn, Type, MsgId, LeaseToken) ->
    Tb = tablename(),
    Sql = <<
        "UPDATE ",
        Tb/binary,
        " SET processed_at = NOW(), error_msg = NULL ",
        " WHERE type = $1 AND msg_id = $2 AND processed_at IS NULL ",
        " AND available_at = $3::timestamptz"
    >>,
    elib_pg:execute_count(Conn, Sql, [Type, MsgId, LeaseToken]).

mark_processed_sql() ->
    Tb = tablename(),
    <<"UPDATE ", Tb/binary, " SET processed_at = NOW(), error_msg = NULL ",
        " WHERE type = $1 AND msg_id = $2 AND processed_at IS NULL">>.

%% @doc 标记失败并设置下次重试时间
-spec mark_failed(binary(), binary(), binary(), pos_integer()) -> {ok, integer()} | {error, any()}.
mark_failed(Type, MsgId, ErrorMsg, DelaySeconds) ->
    Tb = tablename(),
    Sql =
        <<"UPDATE ", Tb/binary, " SET retry_count = retry_count + 1, ", " error_msg = $3, ",
            " available_at = NOW() + INTERVAL '1 second' * $4 ",
            " WHERE type = $1 AND msg_id = $2 AND processed_at IS NULL">>,
    elib_pg:execute(Sql, [Type, MsgId, ErrorMsg, DelaySeconds]).

%% @doc 带 token CAS 的失败写回：stale owner 更新 0 行，不覆盖新 owner 状态。
-spec mark_failed(binary(), binary(), binary(), pos_integer(), binary()) ->
    {ok, non_neg_integer()} | {error, term()}.
mark_failed(Type, MsgId, ErrorMsg, DelaySeconds, LeaseToken) ->
    Tb = tablename(),
    Sql =
        <<"UPDATE ", Tb/binary, " SET retry_count = retry_count + 1, ", " error_msg = $3, ",
            " available_at = NOW() + INTERVAL '1 second' * $4 ",
            " WHERE type = $1 AND msg_id = $2 AND processed_at IS NULL ",
            " AND available_at = $5::timestamptz">>,
    elib_pg:execute_count(Sql, [Type, MsgId, ErrorMsg, DelaySeconds, LeaseToken]).

%% @doc 结构性不可恢复的 staging 失败进入终态，保留 error_msg 供审计。
-spec mark_terminal(binary(), binary(), binary()) -> {ok, integer()} | {error, any()}.
mark_terminal(Type, MsgId, ErrorMsg) ->
    Tb = tablename(),
    Sql =
        <<"UPDATE ", Tb/binary, " SET processed_at = NOW(), error_msg = $3 ",
            " WHERE type = $1 AND msg_id = $2 AND processed_at IS NULL">>,
    elib_pg:execute(Sql, [Type, MsgId, ErrorMsg]).

%% @doc 带 token CAS 的终态写回：stale owner 更新 0 行，不得替新 owner 终结。
-spec mark_terminal(binary(), binary(), binary(), binary()) ->
    {ok, non_neg_integer()} | {error, term()}.
mark_terminal(Type, MsgId, ErrorMsg, LeaseToken) ->
    Tb = tablename(),
    Sql =
        <<"UPDATE ", Tb/binary, " SET processed_at = NOW(), error_msg = $3 ",
            " WHERE type = $1 AND msg_id = $2 AND processed_at IS NULL ",
            " AND available_at = $4::timestamptz">>,
    elib_pg:execute_count(Sql, [Type, MsgId, ErrorMsg, LeaseToken]).

%% @doc 主消息一年 retention 完成后再清理 C2G 请求账本与收件人快照。
-spec delete_expired_c2g_ledgers(pos_integer(), pos_integer()) ->
    {ok, non_neg_integer()} | {error, term()}.
delete_expired_c2g_ledgers(AgeSeconds, Limit) ->
    case
        elib_pg:with_tx(fun(Conn) ->
            SelectSql =
                <<"SELECT ledger.msg_id FROM public.msg_c2g_request_ledger ledger ",
                    "WHERE ledger.created_at < NOW() - INTERVAL '1 second' * $1 ",
                    "AND NOT EXISTS (SELECT 1 FROM public.msg_c2g msg ",
                    "WHERE msg.msg_id = ledger.msg_id) ",
                    "AND NOT EXISTS (SELECT 1 FROM public.msg_store_staging staged ",
                    "WHERE staged.type = 'c2g' AND staged.msg_id = ledger.msg_id) ",
                    "ORDER BY ledger.created_at LIMIT $2 FOR UPDATE OF ledger SKIP LOCKED">>,
            case elib_pg:query(Conn, SelectSql, [AgeSeconds, Limit]) of
                {ok, []} ->
                    {ok, 0};
                {ok, Rows} ->
                    MsgIds = [maps:get(<<"msg_id">>, Row) || Row <- Rows],
                    delete_c2g_ledger_rows(Conn, MsgIds);
                {error, Reason} ->
                    throw({rollback, Reason})
            end
        end)
    of
        {rollback, Reason} -> {error, Reason};
        Result -> Result
    end.

-spec delete_c2g_ledger_rows(pid(), [binary()]) -> {ok, non_neg_integer()} | no_return().
delete_c2g_ledger_rows(Conn, MsgIds) ->
    case
        elib_pg:execute(
            Conn,
            <<"DELETE FROM public.msg_c2g_recipient_snapshot WHERE msg_id = ANY($1)">>,
            [MsgIds]
        )
    of
        {ok, _} -> ok;
        {error, Reason1} -> throw({rollback, {recipient_snapshot_cleanup_failed, Reason1}});
        Other1 -> throw({rollback, {unexpected_recipient_snapshot_cleanup, Other1}})
    end,
    case
        elib_pg:execute(
            Conn,
            <<"DELETE FROM public.msg_c2g_request_ledger WHERE msg_id = ANY($1)">>,
            [MsgIds]
        )
    of
        {ok, Count} -> {ok, Count};
        {error, Reason2} -> throw({rollback, {request_ledger_cleanup_failed, Reason2}});
        Other2 -> throw({rollback, {unexpected_request_ledger_cleanup, Other2}})
    end.

%% @doc 获取未处理的备份消息（用于启动时恢复）
-spec get_unstaged(integer()) -> {ok, list(map())} | {error, any()}.
get_unstaged(Limit) ->
    Tb = tablename(),
    Sql = <<
        "SELECT type, msg_type, msg_id, payload, from_id, to_id, to_id_list, created_at, "
        "server_ts, retry_count, action, e2ee, sender_did, conv_seq, c2g_materialized "
        "FROM ",
        Tb/binary,
        " WHERE processed_at IS NULL ",
        "ORDER BY created_at ASC ",
        "LIMIT $1"
    >>,
    elib_pg:query(Sql, [Limit]).

%% @doc 仅清理成功的备份消息；终态失败保留原文与错误，等待显式修复。
-spec delete_processed(integer()) -> {ok, integer()} | {error, any()}.
delete_processed(Seconds) ->
    Tb = tablename(),
    Sql =
        <<"DELETE FROM ", Tb/binary, " WHERE processed_at IS NOT NULL AND error_msg IS NULL ",
            " AND processed_at < NOW() - INTERVAL '1 second' * $1">>,
    elib_pg:execute(Sql, [Seconds]).

%% @doc 获取备份表的统计信息
-spec get_staging_stats() -> {ok, map()} | {error, any()}.
get_staging_stats() ->
    Tb = tablename(),
    Sql =
        <<"SELECT ", "COUNT(*) FILTER (WHERE processed_at IS NULL) as pending, ",
            "COUNT(*) FILTER (WHERE processed_at IS NOT NULL) as processed, ",
            "COUNT(*) FILTER (WHERE error_msg IS NOT NULL) as failed, ", "COUNT(*) as total ",
            "FROM ", Tb/binary>>,
    elib_pg:query(Sql, []).

%% @doc 连接版 staging 统计（T06 采样指标用）：在既有连接（通常是采样
%% 事务，已用 set_config 设置有界 statement_timeout）上返回 pending 数量
%% 与最老待处理年龄（秒）。空表时 oldest 为 0。返回形态与 query/3 一致：
%% {ok, [#{<<"pending">> => N, <<"oldest_pending_seconds">> => S}]}。
-spec get_staging_stats(pid()) -> {ok, [map()]} | {error, any()}.
get_staging_stats(Conn) ->
    Tb = tablename(),
    Sql = <<
        "SELECT COUNT(*) FILTER (WHERE processed_at IS NULL) AS pending, ",
        "COALESCE(EXTRACT(EPOCH FROM (NOW() - MIN(created_at) ",
        "FILTER (WHERE processed_at IS NULL))), 0)::bigint "
        "AS oldest_pending_seconds ",
        "FROM ",
        Tb/binary
    >>,
    elib_pg:query(Conn, Sql, []).

%% @doc 清空备份表（慎用！）
-spec truncate_processed() -> {ok, integer()} | {error, any()}.
truncate_processed() ->
    Tb = tablename(),
    elib_pg:query(<<"TRUNCATE TABLE ", Tb/binary>>, []).

%% @doc 清理备份表空间
-spec vacuum_table() -> {ok, term()} | {error, any()}.
vacuum_table() ->
    Tb = tablename(),
    elib_pg:query(<<"VACUUM ANALYZE ", Tb/binary>>, []).

%% @doc 校验迁移创建的暂存表和索引；应用运行账号无需 DDL 权限。
-spec ensure_table_exists() -> ok | {error, any()}.
ensure_table_exists() ->
    Sql = <<
        "SELECT to_regclass('public.msg_store_staging') IS NOT NULL AND "
        "has_table_privilege(current_user, to_regclass('public.msg_store_staging'), 'SELECT') AND "
        "has_table_privilege(current_user, to_regclass('public.msg_store_staging'), 'INSERT') AND "
        "has_table_privilege(current_user, to_regclass('public.msg_store_staging'), 'UPDATE') AND "
        "has_table_privilege(current_user, to_regclass('public.msg_store_staging'), 'DELETE') AND "
        "EXISTS (SELECT 1 FROM pg_catalog.pg_attribute "
        "WHERE attrelid=to_regclass('public.msg_store_staging') AND attname='c2g_materialized' "
        "AND atttypid='boolean'::regtype AND attnotnull AND NOT attisdropped) AND "
        "NOT EXISTS (SELECT 1 FROM unnest(ARRAY["
        "'msg_store_staging_processed_at_idx','msg_store_staging_available_at_idx',"
        "'msg_store_staging_created_at_idx']) AS expected(name) WHERE NOT EXISTS ("
        "SELECT 1 FROM pg_catalog.pg_class i JOIN pg_catalog.pg_namespace n ON n.oid=i.relnamespace "
        "JOIN pg_catalog.pg_index x ON x.indexrelid=i.oid "
        "WHERE n.nspname='public' AND i.relname=expected.name AND x.indisvalid "
        "AND x.indrelid=to_regclass('public.msg_store_staging'))) AS ready"
    >>,
    case elib_pg:query(Sql, []) of
        {ok, [#{<<"ready">> := true}]} -> ok;
        {ok, _} -> {error, staging_schema_unavailable};
        {error, Reason} -> {error, Reason}
    end.

%% @doc 创建备份表的索引
-spec create_indexes(binary()) -> ok | {error, any()}.
create_indexes(Tb) ->
    %% PG 索引名不允许 schema 前缀（索引随表 schema），表名允许；
    %% Tb 形如 <<"public.msg_store_staging">> 时索引名须剥掉前缀
    IdxTb =
        case binary:split(Tb, <<".">>) of
            [_, Table] -> Table;
            [Table] -> Table
        end,
    %% 创建 processed_at 索引（用于清理已处理记录）
    _ = elib_pg:execute(
        <<"CREATE INDEX IF NOT EXISTS ", IdxTb/binary,
            "_processed_at_idx\n"
            "            ON ", Tb/binary, " (processed_at) WHERE processed_at IS NOT NULL">>,
        []
    ),
    %% 创建 available_at 索引（用于抢占待处理记录）
    _ = elib_pg:execute(
        <<"CREATE INDEX IF NOT EXISTS ", IdxTb/binary,
            "_available_at_idx\n"
            "            ON ", Tb/binary, " (available_at) WHERE processed_at IS NULL">>,
        []
    ),
    %% 创建 created_at 索引（用于按时间排序）
    _ = elib_pg:execute(
        <<"CREATE INDEX IF NOT EXISTS ", IdxTb/binary,
            "_created_at_idx\n"
            "            ON ", Tb/binary, " (created_at)">>,
        []
    ),
    ok.

%% @private
%% @doc 把传入的 payload 规范化为合法的 JSONB binary
%% 上游可能传：map（普通消息内容）、JSON 编码后的 binary（普通消息）、
%% 或裸 base64 密文 binary（E2EE 消息）。后者直接写入 JSONB 会触发
%% "invalid input syntax for type json"，需要包装为 JSON 字符串。
-spec msg_store_payload_to_jsonb(term()) -> binary().
msg_store_payload_to_jsonb(null) ->
    jsone:encode(null);
msg_store_payload_to_jsonb(Map) when is_map(Map) ->
    jsone:encode(Map, [native_utf8]);
msg_store_payload_to_jsonb(Bin) when is_binary(Bin) ->
    %% is_likely_json_binary 只看首字符，会把 "14bVk..." 这类以数字开头的
    %% 裸 E2EE 密文误判为 JSON 数字 → PG 22P02（真机实测，e2ee 消息 staging
    %% 全崩）。与 e2ee 字段同法：try-decode 真验证，不能解码则包装 JSON string。
    try jsone:decode(Bin, [{object_format, map}]) of
        _ -> Bin
    catch
        _:_ -> jsone:encode(Bin, [native_utf8])
    end;
msg_store_payload_to_jsonb(Other) ->
    jsone:encode(Other).

%% @private
%% @doc 把传入的 E2EE 元数据规范化为合法的 JSONB binary 或 null
%% 上游可能传：map（标准 E2EE 元数据）、JSON binary、空 binary、null、
%% 或者裸字符串（如某些上游路径只取了密文片段）。裸字符串必须包装为
%% JSON 字符串，否则触发 "invalid input syntax for type json"。
%% 与 payload 相同：try-decode 真验证，行为保持一致。
-spec msg_store_e2ee_to_jsonb(term()) -> binary() | null.
msg_store_e2ee_to_jsonb(null) ->
    null;
msg_store_e2ee_to_jsonb(<<>>) ->
    null;
msg_store_e2ee_to_jsonb(Map) when is_map(Map) ->
    jsone:encode(Map, [native_utf8]);
msg_store_e2ee_to_jsonb(Bin) when is_binary(Bin) ->
    %% is_likely_json_binary 只看首字符，会把 "4QuejM" 这类裸 base62 误判为 JSON 数字，
    %% 因此 e2ee 这里改用 try-decode 真验证：能解码才原样传，否则按 JSON string 包装。
    try jsone:decode(Bin, [{object_format, map}]) of
        _ -> Bin
    catch
        _:_ -> jsone:encode(Bin, [native_utf8])
    end;
msg_store_e2ee_to_jsonb(_) ->
    null.
