-module(msg_c2c_repo).
%%%
% msg_c2c_repo 是 msg_c2c repository 缩写
% 用户到用户离线消息数据仓库层，提供C2C消息的基础数据库操作
%%%

-include("log.hrl").

-export([tablename/0]).
-export([read_msg/4, offline_columns/1]).
-export([read_latest_for_conversation/4]).
-export([find_msg_by_id/1]).
-export([write_msg/8]).
-export([write_msg/9]).
-export([write_msg_with_sender/9]).
-export([write_msg_with_sender/10]).
-export([write_msg_with_sender/11]).
-export([write_msg_if_absent/8, project_read_notice_tx/5]).
-export([revoke_offline_atomic/9]).
-export([write_msg_if_absent_with_sender/9]).
-export([write_msg_with_reply/11]).
-export([write_msg_with_reply/12]).
-export([write_msg_with_reply/13, write_msg_with_reply/14]).
-export([delete_msg/1]).
-export([delete_msg/2]).
-export([count_by_to_id/1]).
-export([delete_by_to_id/1]).
-export([delete_by_msg_id_and_to_id/2]).
-export([delete_by_msg_ids_and_to_id/2]).
-export([delete_overflow_msg/2]).
-export([update_pinned/3]).
-export([update_payload_by_msg_id/2]).
-export([find_by_reply_to_msg_id/1, visible_reply_snippet_sql/0, visible_reply_snippets/1]).
-export([count_unread_since/1, count_unread_since/2, count_unread_since/3, count_offline_pending/3]).
-export([max_committed_seq/1]).
-export([set_expire_at/2]).
-export([delete_expired/1]).

%% ===================================================================
%% API functions
%% ===================================================================

%% @doc 获取C2C消息表的表名
%% @return 返回C2C消息表的完整表名
-spec tablename() -> binary().
tablename() ->
    elib_pg_sql:public_tablename(<<"msg_c2c">>).

%% @doc 根据消息ID查找单条消息
%% @param MsgId 消息唯一ID
%% @return {ok, MsgMap} | {error, Reason}
-spec find_msg_by_id(binary()) -> {ok, map()} | {error, any()}.
find_msg_by_id(MsgId) ->
    Tb = tablename(),
    %% R04：accepted_at/server_ts 供撤回/编辑窗口的可信时间基准解析
    %% （msg_store_repo:resolve_accepted_ms/1）；created_at 保留为低可信回退。
    %% msg_type/e2ee 供转发链路复制原消息的渲染类型与加密标记：
    %% 只取 payload 的旧列集合会让转发方无从判断「这条能不能原样复刻」。
    Sql = <<
        "SELECT from_id, to_id, created_at, server_ts, accepted_at, expire_at, msg_type, payload, e2ee, "
        "conversation_kind, conversation_id "
        "FROM ",
        Tb/binary,
        " WHERE msg_id = $1 LIMIT 1"
    >>,
    case elib_pg:query(Sql, [MsgId]) of
        {ok, [Msg]} -> {ok, Msg};
        {ok, []} -> {error, not_found};
        {error, Reason} -> {error, Reason}
    end.

%% read_msg/3 已从公共 API 中移除（安全原因：原始 Where 字符串存在 SQL 注入风险）。
%% 所有调用方应使用 read_msg/4 并通过 Params 传递参数化条件。

%% @doc 读取C2C离线消息（带参数）
%% @param Where SQL WHERE子句条件
%% @param Column 要查询的列名
%% @param Limit 查询结果数量限制
%% @param Params 查询参数列表
%% @return {ok, Rows} 查询成功返回map列表 | {error, Reason} 查询失败
%% @details 使用i_ToId索引，按ID升序排序，支持参数化查询
-spec read_msg(binary(), binary(), integer(), list()) -> {ok, list(map())} | {error, any()}.
read_msg(Where, Column, Limit, Params) ->
    Tb = tablename(),
    % 计算 LIMIT 参数的编号（基于 WHERE 中的参数数量 + 1）
    LimitParamIndex = length(Params) + 1,
    LimitPlaceholder = iolist_to_binary(["$", integer_to_binary(LimitParamIndex)]),

    % 使用安全的参数化查询，避免SQL注入
    % WHERE to_id = $1 ORDER BY id ASC LIMIT $2
    Sql =
        <<"SELECT ", Column/binary, " FROM ", Tb/binary, " WHERE ", Where/binary,
            " ORDER BY id ASC LIMIT ", LimitPlaceholder/binary>>,
    % 将参数列表合并：先传递WHERE条件的参数，最后是LIMIT参数
    elib_pg:query(Sql, Params ++ [Limit]).

%% An account read is independent of this installation's delivery ACK.
offline_columns(Columns) ->
    <<
        Columns/binary,
        ", EXISTS (SELECT 1 FROM public.msg_read r WHERE r.msg_id=msg_c2c.msg_id "
        "AND r.from_uid=msg_c2c.from_id AND r.to_uid=msg_c2c.to_id "
        "AND r.read_at IS NOT NULL) AS c2c_read"
    >>.

%% @doc 读取会话列表所需的每个 C2C 对端最新消息。
%%      先按对端分组取 server_ts 最大的一条，再按最新时间排序并限制会话数；
%%      不可直接复用 read_msg/4 的 id ASC + LIMIT，否则活跃会话会被大量旧消息挤出。
-spec read_latest_for_conversation(binary(), binary(), integer(), list()) ->
    {ok, list(map())} | {error, any()}.
read_latest_for_conversation(Where, Column, Limit, Params) ->
    Tb = tablename(),
    PeerExpr = <<"CASE WHEN from_id = $1 THEN to_id ELSE from_id END">>,
    LimitParamIndex = length(Params) + 1,
    LimitPlaceholder = iolist_to_binary(["$", integer_to_binary(LimitParamIndex)]),
    Sql = <<
        "SELECT * FROM (",
        "SELECT DISTINCT ON (",
        PeerExpr/binary,
        ") ",
        Column/binary,
        " FROM ",
        Tb/binary,
        " WHERE ",
        Where/binary,
        " ORDER BY ",
        PeerExpr/binary,
        ", server_ts DESC NULLS LAST, id DESC",
        ") latest ",
        "ORDER BY server_ts DESC NULLS LAST, id DESC LIMIT ",
        LimitPlaceholder/binary
    >>,
    elib_pg:query(Sql, Params ++ [Limit]).

%% @doc 写入C2C离线消息
%% @param CreatedAt 消息创建时间（RFC3339 binary）
%% @param Id 消息唯一ID
%% @param Payload 消息载荷（JSON binary）
%% @param FromId 发送者用户ID（integer，对应 bigint 列）
%% @param ToId 接收者用户ID（integer，对应 bigint 列）
%% @param ServerTS 服务器时间戳（RFC3339 binary）
%% @param MsgType 消息类型（text, image, audio, video, file 等）
%% @param E2EE 端到端加密信息（JSON map，可选）
%% @return {ok, Result} | {error, Reason}
%% @example msg_c2c_repo:write_msg(elib_dt:now(microsecond), <<"ciik13p2888j8hhi437g">>, <<"{\"text\":\"hello\"}">>, 1,
%% 2, elib_dt:now(microsecond), <<"text">>, <<"{\"key\":\"...\"}">>).
-spec write_msg(
    binary(), binary(), binary(), integer(), integer(), binary(), binary(), map() | null
) -> ok | {error, term()}.
write_msg(CreatedAt, Id, Payload, FromId, ToId, ServerTS, MsgType, E2EE) ->
    write_msg_with_sender(CreatedAt, Id, Payload, FromId, ToId, ServerTS, MsgType, E2EE, null).

%% @doc 写入C2C离线消息（A2-a：带发送者设备标识）
%% @param SenderDid 发送者设备ID（binary）或 null；null/<<>> 时列保持 NULL
%% @see write_msg/8
-spec write_msg_with_sender(
    binary(),
    binary(),
    binary(),
    integer(),
    integer(),
    binary(),
    binary(),
    map() | null,
    binary() | null
) -> ok | {error, term()}.
write_msg_with_sender(CreatedAt, Id, Payload, FromId, ToId, ServerTS, MsgType, E2EE, SenderDid) ->
    % R03/D04：兼容旧入口，不带接受时间（accepted_at 列保持 NULL）。
    write_msg_with_sender(
        CreatedAt, Id, Payload, FromId, ToId, ServerTS, MsgType, E2EE, SenderDid, null
    ).

%% @doc R03/D04 + R05-A 兼容旧入口（/10）：无自毁期限（expire_at 列保持 NULL）。
write_msg_with_sender(
    CreatedAt, Id, Payload, FromId, ToId, ServerTS, MsgType, E2EE, SenderDid, AcceptedAt
) ->
    write_msg_with_sender(
        CreatedAt,
        Id,
        Payload,
        FromId,
        ToId,
        ServerTS,
        MsgType,
        E2EE,
        SenderDid,
        AcceptedAt,
        null
    ).

%% @doc R03/D04 + R05-A（IMBOY-TIMEZONE-REPAIR-V1）：worker 转正路径带接受时间
%% 与自毁期限写入。AcceptedAt 为首次持久接受事务内固定的服务端接受时间
%% （RFC3339 binary），ExpireAt 为接受事务内决定的自毁绝对期限（RFC3339
%% binary）；均来自 staging 行；null 时省略列（旧行兼容）。ON CONFLICT DO
%% NOTHING 不触碰 accepted_at/expire_at——重复/重放不重赋首次接受时间与期限。
-spec write_msg_with_sender(
    binary(),
    binary(),
    binary(),
    integer(),
    integer(),
    binary(),
    binary(),
    map() | null,
    binary() | null,
    binary() | null,
    binary() | null
) -> ok | {error, term()}.
write_msg_with_sender(
    CreatedAt,
    Id,
    Payload,
    FromId,
    ToId,
    ServerTS,
    MsgType,
    E2EE,
    SenderDid,
    AcceptedAt,
    ExpireAt
) ->
    %% from_id 和 to_id 是 bigint 类型，必须传入 integer
    Tb = tablename(),
    E2EEValue =
        case E2EE of
            null -> null;
            <<>> -> null;
            % map 需要 encode
            Map when is_map(Map) -> jsone:encode(Map, [native_utf8]);
            % 已经是 JSON binary（避免双重编码）
            Bin when is_binary(Bin) -> Bin;
            _ -> null
        end,
    %% 使用 ON CONFLICT DO NOTHING 避免重试时的唯一约束冲突
    %% 唯一约束: (msg_id, created_at)
    GenId = elib_tsid:generate(msg_c2c),
    {TsCol, TsPh, SeqPh} = optional_ts_sql_fragments(
        [{<<"accepted_at">>, AcceptedAt}, {<<"expire_at">>, ExpireAt}], 10
    ),
    Sql = [
        <<"INSERT INTO ">>,
        Tb,
        <<" (id, payload, from_id, to_id, created_at, server_ts, msg_id, msg_type, e2ee, sender_did",
            TsCol/binary, ", conv_seq)">>,
        <<" VALUES ($1, $2, $3, $4, $5::text::timestamptz, $6::text::timestamptz, $7, $8, $9, $10",
            TsPh/binary, ", ", SeqPh/binary, ")">>,
        <<" ON CONFLICT (msg_id, created_at) DO NOTHING">>
    ],
    %% 【BUG 修复】改用 elib_pg:execute/3 替代 elib_pg:query/3：
    %% query 对 INSERT 返回 {ok, []}（丢弃了 PG 的受影响行数 Count），
    %% ON CONFLICT DO NOTHING 冲突跳过时 Count=0 但返回值仍被映射为 ok，
    %% 导致 worker 认为"写入成功"并 unstage，实际 0 行插入——消息持久化丢失。
    %% execute 返回 {ok, Count}，Count=0 时返回 {error, conflict_no_insert}，
    %% 由上层（msg_store_worker）按幂等语义处理。
    case
        personal_message_order_repo:execute_formal(FromId, ToId, Id, Sql, [
            GenId,
            Payload,
            FromId,
            ToId,
            CreatedAt,
            ServerTS,
            Id,
            MsgType,
            E2EEValue,
            null_if_empty(SenderDid)
            | optional_ts_params([{<<"accepted_at">>, AcceptedAt}, {<<"expire_at">>, ExpireAt}])
        ])
    of
        {ok, Count} when Count > 0 -> ok;
        {ok, 0} -> {error, conflict_no_insert};
        {ok, _Count, _Returning} -> ok;
        {error, Reason} -> {error, Reason}
    end.

%% RFC3339 binaries must bind as text before PostgreSQL parses the timezone.
%% Binding them directly as timestamp invokes epgsql's tuple-only binary codec.
%% @private R05-A：可选时间戳列（accepted_at/expire_at 等）的通用 SQL 片段。
%% 依次拼接非空列（", col"），占位符随列数递增；SeqPh 恒为最后一个参数的
%% 占位符。空值省略列。
-spec optional_ts_sql_fragments(
    [{binary(), binary() | null}], pos_integer()
) ->
    {Cols :: binary(), Placeholders :: binary(), SeqPlaceholder :: binary()}.
optional_ts_sql_fragments(Cols, BaseN) ->
    {Present, N} = lists:foldl(
        fun({Col, V}, {Acc, I}) ->
            case is_binary(V) andalso V =/= <<>> of
                true ->
                    {[{Col, I + 1} | Acc], I + 1};
                false ->
                    {Acc, I}
            end
        end,
        {[], BaseN},
        Cols
    ),
    Ordered = lists:reverse(Present),
    {
        iolist_to_binary([[", ", C] || {C, _} <- Ordered]),
        iolist_to_binary([[", $", integer_to_binary(I), "::text::timestamptz"] || {_, I} <- Ordered]),
        iolist_to_binary(["$", integer_to_binary(N + 1)])
    }.

-spec optional_ts_params([{binary(), binary() | null}]) -> [term()].
optional_ts_params(Cols) ->
    [V || {_, V} <- Cols, is_binary(V), V =/= <<>>].

%% @private 空串不是设备标识，一律写 NULL（与 msg_store_repo:put_sender_did/2 同语义）
-spec null_if_empty(term()) -> binary() | null.
null_if_empty(Bin) when is_binary(Bin), Bin =/= <<>> -> Bin;
null_if_empty(_) -> null.

%% @doc 写入C2C离线消息（按 (msg_id, to_id) 判重，MSG-P2-2）
%% 撤回/已读等旁路写点绕开 staging 幂等层，重试时 created_at 不同会绕过
%% (msg_id, created_at) 唯一约束产生重复行；此函数用 WHERE NOT EXISTS
%% 按 (msg_id, to_id) 判重，保证同一消息对同一接收人只落一行。
-spec write_msg_if_absent(
    binary(), binary(), binary(), integer(), integer(), binary(), binary(), map() | null
) -> ok | {error, term()}.
write_msg_if_absent(CreatedAt, Id, Payload, FromId, ToId, ServerTS, MsgType, E2EE) ->
    {Sql, Params} = absent_message(CreatedAt, Id, Payload, FromId, ToId, ServerTS, MsgType, E2EE),
    case personal_message_order_repo:execute_formal(FromId, ToId, Id, Sql, Params) of
        {ok, Count} when Count > 0 -> ok;
        {ok, 0} -> {error, conflict_no_insert};
        {ok, _Count, _Returning} -> ok;
        {error, Reason} -> {error, Reason}
    end.

%% A duplicate or a Journal-owned conversation suppresses only this notice.
%% Undo the allocator's provisional counter and locks, keeping the cursor.
project_read_notice_tx(Conn, Id, FromId, ToId, ReadAt) ->
    Now = elib_dt:now(),
    Payload = jsone:encode(
        #{
            <<"action">> => <<"message_read">>,
            <<"read_at">> => elib_dt:rfc3339_to(ReadAt, millisecond)
        },
        [native_utf8]
    ),
    {Sql, Params} = absent_message(Now, Id, Payload, FromId, ToId, Now, <<"custom">>, null),
    notice_savepoint(Conn, <<"SAVEPOINT act_read_notice">>),
    try personal_message_order_repo:execute_formal_tx(Conn, FromId, ToId, Id, Sql, Params) of
        {ok, Count} when Count > 0 -> ok
    catch
        throw:{rollback, formal_no_insert} ->
            notice_savepoint(Conn, <<"ROLLBACK TO SAVEPOINT act_read_notice">>);
        throw:{rollback, {journal_owns_c2c_conversation, _}} ->
            notice_savepoint(Conn, <<"ROLLBACK TO SAVEPOINT act_read_notice">>)
    end,
    notice_savepoint(Conn, <<"RELEASE SAVEPOINT act_read_notice">>).

notice_savepoint(Conn, Sql) ->
    case epgsql:squery(Conn, Sql) of
        {ok, [], []} -> ok;
        _ -> elib_pg:abort({rollback, read_notice_savepoint_failed})
    end.

absent_message(CreatedAt, Id, Payload, FromId, ToId, ServerTS, MsgType, E2EE) ->
    Tb = tablename(),
    E2EEValue =
        case E2EE of
            null -> null;
            <<>> -> null;
            Map when is_map(Map) -> jsone:encode(Map, [native_utf8]);
            Bin when is_binary(Bin) -> Bin;
            _ -> null
        end,
    GenId = elib_tsid:generate(msg_c2c),
    Sql = [
        <<"INSERT INTO ">>,
        Tb,
        <<" (id, payload, from_id, to_id, created_at, server_ts, msg_id, msg_type, e2ee, conv_seq)">>,
        <<" SELECT $1, $2, $3, $4, $5::text::timestamptz, $6::text::timestamptz, $7::varchar(40), $8, $9, $10">>,
        <<" WHERE NOT EXISTS (SELECT 1 FROM ">>,
        Tb,
        <<" WHERE msg_id = $7 AND to_id = $4)">>,
        <<" ON CONFLICT (msg_id, created_at) DO NOTHING">>
    ],
    {Sql, [GenId, Payload, FromId, ToId, CreatedAt, ServerTS, Id, MsgType, E2EEValue]}.

-spec revoke_offline_atomic(
    binary(),
    binary(),
    binary(),
    {binary(), integer()},
    integer(),
    integer(),
    binary(),
    binary(),
    map() | null
) -> {ok, new | duplicate, map()} | {error, term()}.
revoke_offline_atomic(
    CreatedAt, Id, OriginalId, {Payload, WindowMs}, FromId, ToId, ServerTS, MsgType, E2EE
) ->
    Table = tablename(),
    E2EEValue =
        case E2EE of
            null -> null;
            <<>> -> null;
            Map when is_map(Map) -> jsone:encode(Map, [native_utf8]);
            Bin when is_binary(Bin) -> Bin;
            _ -> null
        end,
    Insert = [
        <<"INSERT INTO ">>,
        Table,
        <<" (id, payload, from_id, to_id, created_at, server_ts, msg_id, msg_type, e2ee, conv_seq)">>,
        <<" SELECT $1, $2, $3, $4, $5::text::timestamptz, $6::text::timestamptz, $7::varchar(40), $8, $9, $10">>,
        <<" WHERE NOT EXISTS (SELECT 1 FROM ">>,
        Table,
        <<" WHERE msg_id = $7 AND to_id = $4) ON CONFLICT (msg_id, created_at) DO NOTHING">>
    ],
    Params = [
        elib_tsid:generate(msg_c2c),
        Payload,
        FromId,
        ToId,
        CreatedAt,
        ServerTS,
        Id,
        MsgType,
        E2EEValue
    ],
    case
        elib_pg:with_tx(fun(Conn) ->
            {ok, _} = personal_message_order_repo:execute_formal_tx(
                Conn, FromId, ToId, Id, Insert, Params
            ),
            case
                c2c_action_receipt_repo:commit_action_tx(
                    Conn, Id, OriginalId, FromId, ToId, <<"revoke">>, WindowMs, <<>>
                )
            of
                {ok, new, Committed} ->
                    %% Replace the provisional notification in the same transaction.
                    %% The original's authoritative state comes from the receipt.
                    Update = <<
                        "UPDATE public.msg_c2c SET payload=$1,e2ee=NULL,"
                        "server_ts=to_timestamp($5::double precision/1000) "
                        "WHERE msg_id=$2 AND from_id=$3 AND to_id=$4"
                    >>,
                    case
                        elib_pg:execute_count(Conn, Update, [
                            jsone:encode(Committed, [native_utf8]),
                            Id,
                            FromId,
                            ToId,
                            maps:get(<<"revoked_at">>, Committed)
                        ])
                    of
                        {ok, 1} -> {ok, new, Committed};
                        {ok, _} -> throw({rollback, revoke_notification_missing});
                        {error, Reason} -> throw({rollback, Reason})
                    end;
                {ok, duplicate, Committed} ->
                    throw({rollback, {revoke_replay, Committed}});
                {error, Reason} ->
                    throw({rollback, Reason})
            end
        end)
    of
        {rollback, {revoke_replay, Committed}} ->
            {ok, duplicate, Committed};
        {rollback, formal_no_insert} ->
            case
                c2c_action_receipt_repo:replay_action(
                    Id, OriginalId, FromId, ToId, <<"revoke">>, <<>>
                )
            of
                {ok, Committed} -> {ok, duplicate, Committed};
                {error, not_found} -> {error, conflict_no_insert};
                {error, Reason} -> {error, Reason}
            end;
        {rollback, Reason} ->
            {error, Reason};
        Result ->
            Result
    end.

%% @doc 写入带发送设备标识的 C2C 离线消息，并按 (msg_id, to_id) 判重。
%% E2EE 编辑等透明转发消息必须同时保留 sender_did，否则接收侧 PFv3
%% context binding 会在离线重连时拒绝该消息。
-spec write_msg_if_absent_with_sender(
    binary(),
    binary(),
    binary(),
    integer(),
    integer(),
    binary(),
    binary(),
    map() | null,
    binary() | null
) -> ok | {error, term()}.
write_msg_if_absent_with_sender(
    CreatedAt, Id, Payload, FromId, ToId, ServerTS, MsgType, E2EE, SenderDid
) ->
    Tb = tablename(),
    E2EEValue =
        case E2EE of
            null -> null;
            <<>> -> null;
            Map when is_map(Map) -> jsone:encode(Map, [native_utf8]);
            Bin when is_binary(Bin) -> Bin;
            _ -> null
        end,
    GenId = elib_tsid:generate(msg_c2c),
    Sql = [
        <<"INSERT INTO ">>,
        Tb,
        <<" (id, payload, from_id, to_id, created_at, server_ts, msg_id, msg_type, e2ee, sender_did, conv_seq)">>,
        <<" SELECT $1, $2, $3, $4, $5::text::timestamptz, $6::text::timestamptz, $7::varchar(40), $8, $9, $10, $11">>,
        <<" WHERE NOT EXISTS (SELECT 1 FROM ">>,
        Tb,
        <<" WHERE msg_id = $7 AND to_id = $4)">>,
        <<" ON CONFLICT (msg_id, created_at) DO NOTHING">>
    ],
    case
        personal_message_order_repo:execute_formal(FromId, ToId, Id, Sql, [
            GenId,
            Payload,
            FromId,
            ToId,
            CreatedAt,
            ServerTS,
            Id,
            MsgType,
            E2EEValue,
            null_if_empty(SenderDid)
        ])
    of
        {ok, Count} when Count > 0 -> ok;
        {ok, 0} -> {error, conflict_no_insert};
        {ok, _Count, _Returning} -> ok;
        {error, Reason} -> {error, Reason}
    end.

%% @doc 写入C2C消息（支持 expire_at 自毁时间）
-spec write_msg(
    binary(),
    binary(),
    binary(),
    integer(),
    integer(),
    binary(),
    binary(),
    map() | null,
    binary() | null
) ->
    ok | {error, term()}.
write_msg(CreatedAt, Id, Payload, FromId, ToId, ServerTS, MsgType, E2EE, null) ->
    write_msg(CreatedAt, Id, Payload, FromId, ToId, ServerTS, MsgType, E2EE);
write_msg(CreatedAt, Id, Payload, FromId, ToId, ServerTS, MsgType, E2EE, ExpireAt) ->
    Tb = tablename(),
    E2EEValue =
        case E2EE of
            null -> null;
            <<>> -> null;
            Map when is_map(Map) -> jsone:encode(Map, [native_utf8]);
            Bin when is_binary(Bin) -> Bin;
            _ -> null
        end,
    GenId = elib_tsid:generate(msg_c2c),
    Sql = [
        <<"INSERT INTO ">>,
        Tb,
        <<" (id, payload, from_id, to_id, created_at, server_ts, msg_id, msg_type, e2ee, expire_at, conv_seq)">>,
        <<" VALUES ($1, $2, $3, $4, $5::text::timestamptz, $6::text::timestamptz, $7, $8, $9, $10::text::timestamptz, $11)">>,
        <<" ON CONFLICT (msg_id, created_at) DO NOTHING">>
    ],
    case
        personal_message_order_repo:execute_formal(FromId, ToId, Id, Sql, [
            GenId, Payload, FromId, ToId, CreatedAt, ServerTS, Id, MsgType, E2EEValue, ExpireAt
        ])
    of
        {ok, Count} when Count > 0 -> ok;
        {ok, 0} -> {error, conflict_no_insert};
        {ok, _Count, _Returning} -> ok;
        {error, Reason} -> {error, Reason}
    end.

%% @doc 删除C2C离线消息（根据主键ID或消息ID）
%% @param Id 消息主键ID或消息唯一ID
%% @return {ok, Count} | {error, Reason}
-spec delete_msg(integer() | binary()) -> {ok, non_neg_integer()} | {error, any()}.
delete_msg(Id) when is_integer(Id) ->
    Where = <<"WHERE id = $1">>,
    delete_msg(Where, [Id]);
delete_msg(Id) ->
    % use index uk_c2c_MsgId
    Where = <<"WHERE msg_id = $1">>,
    delete_msg(Where, [Id]).

%% @doc 根据WHERE条件删除C2C离线消息
%% @param Where SQL WHERE子句，必须是调用方硬编码的字面量（含 $1/$2 占位符），
%%        禁止拼接用户输入，实际数据一律通过 Params 传递（SQL 注入防线）
%% @param Params 参数列表
%% @return {ok, Count} | {error, Reason}
-spec delete_msg(binary(), list()) -> {ok, non_neg_integer()} | {error, any()}.
delete_msg(Where, Params) when is_list(Params) ->
    Tb = tablename(),
    Sql = <<"DELETE FROM ", Tb/binary, " ", Where/binary>>,
    % ?DEBUG_LOG(['delete_msg', Params, Sql]),
    case elib_pg:execute(Sql, Params) of
        {ok, Count} -> {ok, Count};
        {ok, Count, _} -> {ok, Count};
        {error, Reason} -> {error, Reason}
    end.

%% @doc 统计指定用户的C2C离线消息数量
%% @param ToUid 接收者用户ID
%% @return 返回消息数量，错误时返回0
%% @example msg_c2c_repo:count_by_to_id(1).
%% @details 使用i_c2c_ToId索引
-spec count_by_to_id(integer()) -> integer().
count_by_to_id(ToUid) ->
    % use index i_c2c_ToId
    % 使用安全的参数化查询，避免SQL注入
    elib_pg:pluck_value(tablename(), <<"count(*) as count">>, #{to_id => ToUid}, #{}, 0).

%% @doc 删除超出限制数量的C2C离线消息
%% @param ToUid 接收者用户ID
%% @param Limit 保留的消息数量限制
%% @return ok | {error, Reason}
%% @details 使用单条 SQL 批量删除最旧消息，避免 N+1 问题
-spec delete_overflow_msg(integer(), integer()) -> ok | {error, any()}.
delete_overflow_msg(ToUid, Limit) ->
    %% Journal-owned pending rows remain available for the existing offline pull.
    %% The overflow quota may evict older PG-owned rows only. A retired cutover
    %% still identifies messages that were durably accepted by Journal.
    Tb = tablename(),
    Sql = <<
        "DELETE FROM ",
        Tb/binary,
        " WHERE (tableoid, ctid) IN ("
        "   SELECT q.tableoid, q.ctid FROM ",
        Tb/binary,
        " AS q WHERE q.to_id = $1"
        "   AND NOT EXISTS (SELECT 1 FROM public.msg_journal_c2c_cutover AS c"
        "     WHERE c.partition_key = 'c2c:' || least(q.from_id,q.to_id)::text"
        "       || ':' || greatest(q.from_id,q.to_id)::text"
        "       AND c.activated_at IS NOT NULL AND q.conv_seq >= c.conv_start_seq)"
        "   ORDER BY q.id ASC LIMIT $2"
        " )"
    >>,
    case elib_pg:execute(Sql, [ToUid, Limit]) of
        {ok, _} -> ok;
        {error, Reason} -> {error, Reason}
    end.

%% @doc 删除用户的所有C2C离线消息
%% @param ToUid 接收者用户ID
%% @return {ok, Count} | {error, Reason}
-spec delete_by_to_id(integer()) -> {ok, non_neg_integer()} | {error, term()}.
delete_by_to_id(ToUid) ->
    Where = <<"WHERE to_id = $1">>,
    delete_msg(Where, [ToUid]).

%% @doc 根据消息ID和接收者ID删除特定消息
%% @param MsgId 消息唯一ID
%% @param ToUid 接收者用户ID
%% @return {ok, Count} | {error, Reason}
-spec delete_by_msg_id_and_to_id(binary(), integer()) -> {ok, non_neg_integer()} | {error, term()}.
delete_by_msg_id_and_to_id(MsgId, ToUid) ->
    Where = <<"WHERE msg_id = $1 AND to_id = $2">>,
    delete_msg(Where, [MsgId, ToUid]).

%% @doc 批量删除多个消息ID（使用安全的参数化查询）
%% @param MsgIds 消息ID列表
%% @param ToUid 接收者用户ID
%% @return {ok, Count} | {error, Reason}
-spec delete_by_msg_ids_and_to_id(list(binary()), integer()) -> {ok, integer()} | {error, any()}.
delete_by_msg_ids_and_to_id(MsgIds, ToUid) when is_list(MsgIds), length(MsgIds) > 0 ->
    Tb = tablename(),
    % 手动构建参数化占位符和参数
    Placeholders = iolist_to_binary(
        lists:join(
            <<",">>,
            [<<"$", (integer_to_binary(I))/binary>> || I <- lists:seq(1, length(MsgIds))]
        )
    ),
    Sql =
        <<"DELETE FROM ", Tb/binary, " WHERE msg_id IN (", Placeholders/binary, ") AND to_id = $",
            (integer_to_binary(length(MsgIds) + 1))/binary>>,
    elib_pg:execute(Sql, MsgIds ++ [ToUid]);
delete_by_msg_ids_and_to_id([], _ToUid) ->
    {ok, 0}.

%% ===================================================================
%% Internal Function Definitions
%% ===================================================================

%% @doc 更新消息置顶状态
%% @param MsgId 消息ID
%% @param ToUid 接收者用户ID
%% @param Pinned 置顶状态 (true/false)
%% @return {ok, AffectedRows} | {error, Reason}
-spec update_pinned(binary(), integer(), boolean()) -> {ok, non_neg_integer()} | {error, term()}.
update_pinned(MsgId, ToUid, Pinned) ->
    Tb = tablename(),
    Sql =
        <<"UPDATE ", Tb/binary,
            " SET pinned = $1"
            " WHERE msg_id = $2 AND to_id = $3">>,
    case elib_pg:execute(Sql, [Pinned, MsgId, ToUid]) of
        {ok, AffectedRows} ->
            {ok, AffectedRows};
        {error, Reason} ->
            {error, Reason}
    end.

%% @doc 根据消息ID更新消息 payload（用于编辑/撤回 ack 持久化）
%% BE-04：每次正文变更原子递增 action_version（服务器权威版本号，000280 基座）；
%% accepted_at 不触碰（R03-4 合同：编辑不得重置受理时间基准）。
%% @param MsgId 原消息ID
%% @param PayloadJson JSON binary payload
%% @return {ok, AffectedRows} | {error, Reason}
-spec update_payload_by_msg_id(binary(), binary()) -> {ok, non_neg_integer()} | {error, term()}.
update_payload_by_msg_id(MsgId, PayloadJson) ->
    Tb = tablename(),
    Sql =
        <<"UPDATE ", Tb/binary,
            " SET payload = $1, server_ts = CURRENT_TIMESTAMP, "
            " action_version = action_version + 1 "
            " WHERE msg_id = $2">>,
    case elib_pg:execute(Sql, [PayloadJson, MsgId]) of
        {ok, AffectedRows} ->
            {ok, AffectedRows};
        {ok, AffectedRows, _} ->
            {ok, AffectedRows};
        {error, Reason} ->
            {error, Reason}
    end.

%% @doc 写入带引用回复信息的C2C离线消息
%% 数据库已通过 00000054_msg_reply.sql 迁移添加 reply_to_msg_id(varchar(40)),
%% reply_to_from_id(bigint), reply_snippet(text) 三个字段
%% @param CreatedAt 消息创建时间（RFC3339 binary）
%% @param Id 消息唯一ID
%% @param Payload 消息载荷（JSON binary）
%% @param FromId 发送者用户ID（integer，对应 bigint 列）
%% @param ToId 接收者用户ID（integer，对应 bigint 列）
%% @param ServerTS 服务器时间戳（RFC3339 binary）
%% @param MsgType 消息类型（text, image, audio, video, file 等）
%% @param E2EE 端到端加密信息（JSON map，可选）
%% @param ReplyToMsgId 被引用回复的消息ID
%% @param ReplyToFromId 被引用消息的发送者ID
%% @param ReplySnippet 被引用消息的摘要（前50字符）
%% @return ok | {error, Reason}
-spec write_msg_with_reply(
    binary(),
    binary(),
    binary(),
    integer(),
    integer(),
    binary(),
    binary(),
    map() | null,
    binary() | null,
    integer() | null,
    binary() | null
) -> ok | {error, term()}.
write_msg_with_reply(
    CreatedAt,
    Id,
    Payload,
    FromId,
    ToId,
    ServerTS,
    MsgType,
    E2EE,
    null,
    _ReplyToFromId,
    _ReplySnippet
) ->
    %% 无引用回复信息，退化为普通写入
    write_msg(CreatedAt, Id, Payload, FromId, ToId, ServerTS, MsgType, E2EE);
write_msg_with_reply(
    CreatedAt,
    Id,
    Payload,
    FromId,
    ToId,
    ServerTS,
    MsgType,
    E2EE,
    <<>>,
    _ReplyToFromId,
    _ReplySnippet
) ->
    %% 空引用回复ID，退化为普通写入
    write_msg(CreatedAt, Id, Payload, FromId, ToId, ServerTS, MsgType, E2EE);
write_msg_with_reply(
    CreatedAt,
    Id,
    Payload,
    FromId,
    ToId,
    ServerTS,
    MsgType,
    E2EE,
    ReplyToMsgId,
    ReplyToFromId,
    ReplySnippet
) ->
    % R03/D04：兼容旧入口，不带接受时间（accepted_at 列保持 NULL）。
    write_msg_with_reply(
        CreatedAt,
        Id,
        Payload,
        FromId,
        ToId,
        ServerTS,
        MsgType,
        E2EE,
        ReplyToMsgId,
        ReplyToFromId,
        ReplySnippet,
        null
    ).

%% @doc R03/D04 + R05-A 兼容旧入口（/12）：无自毁期限。
write_msg_with_reply(
    CreatedAt,
    Id,
    Payload,
    FromId,
    ToId,
    ServerTS,
    MsgType,
    E2EE,
    ReplyToMsgId,
    ReplyToFromId,
    ReplySnippet,
    AcceptedAt
) ->
    write_msg_with_reply(
        CreatedAt,
        Id,
        Payload,
        FromId,
        ToId,
        ServerTS,
        MsgType,
        E2EE,
        ReplyToMsgId,
        ReplyToFromId,
        ReplySnippet,
        AcceptedAt,
        null
    ).

%% @doc R03/D04 + R05-A（IMBOY-TIMEZONE-REPAIR-V1）：带接受时间与自毁期限的
%% 引用回复直写。AcceptedAt/ExpireAt 与 staging 行同一值（接受事务内固定）。
%% ON CONFLICT 补洞子句只回填 reply 三列，不触碰 accepted_at/expire_at——
%% 与 worker 转正路径无论先后，最终行保持同一首次接受值与期限
%% （R03-3/R05-2 两种先后顺序同结果）。
-spec write_msg_with_reply(
    binary(),
    binary(),
    binary(),
    integer(),
    integer(),
    binary(),
    binary(),
    map() | null,
    binary() | null,
    integer() | null,
    binary() | null,
    binary() | null,
    binary() | null
) -> ok | {error, term()}.
write_msg_with_reply(
    CreatedAt,
    Id,
    Payload,
    FromId,
    ToId,
    ServerTS,
    MsgType,
    E2EE,
    ReplyToMsgId,
    ReplyToFromId,
    ReplySnippet,
    AcceptedAt,
    ExpireAt
) ->
    write_msg_with_reply(
        CreatedAt,
        Id,
        Payload,
        FromId,
        ToId,
        ServerTS,
        MsgType,
        E2EE,
        ReplyToMsgId,
        ReplyToFromId,
        ReplySnippet,
        AcceptedAt,
        ExpireAt,
        null
    ).

write_msg_with_reply(
    CreatedAt,
    Id,
    Payload,
    FromId,
    ToId,
    ServerTS,
    MsgType,
    E2EE,
    ReplyToMsgId,
    ReplyToFromId,
    ReplySnippet,
    AcceptedAt,
    ExpireAt,
    SenderDid
) ->
    Tb = tablename(),
    E2EEValue =
        case E2EE of
            null -> null;
            <<>> -> null;
            Map when is_map(Map) -> jsone:encode(Map, [native_utf8]);
            Bin when is_binary(Bin) -> Bin;
            _ -> null
        end,
    ReplyToFromIdVal =
        case ReplyToFromId of
            null -> null;
            0 -> null;
            V when is_integer(V) -> V;
            _ -> null
        end,
    ReplySnippetVal =
        case ReplySnippet of
            null -> null;
            <<>> -> null;
            S when is_binary(S) -> S;
            _ -> null
        end,
    GenId = elib_tsid:generate(msg_c2c),
    {TsCol, TsPh, SeqPh} = optional_ts_sql_fragments(
        [{<<"accepted_at">>, AcceptedAt}, {<<"expire_at">>, ExpireAt}], 13
    ),
    Sql = [
        <<"INSERT INTO ">>,
        Tb,
        <<
            " (id, payload, from_id, to_id, created_at, server_ts, msg_id, msg_type, e2ee,"
            " reply_to_msg_id, reply_to_from_id, reply_snippet, sender_did",
            TsCol/binary,
            ", conv_seq)"
        >>,
        <<" VALUES ($1, $2, $3, $4, $5::text::timestamptz, $6::text::timestamptz, $7, $8, $9, $10, $11, $12, $13",
            TsPh/binary, ", ", SeqPh/binary, ")">>,
        %% Keep the accepted snapshot; a legacy direct writer can lack the device binding.
        <<
            " ON CONFLICT (msg_id, created_at) DO UPDATE SET "
            "reply_to_msg_id = COALESCE("
        >>,
        Tb,
        <<
            ".reply_to_msg_id, EXCLUDED.reply_to_msg_id), "
            "reply_to_from_id = CASE WHEN "
        >>,
        Tb,
        <<
            ".reply_to_msg_id IS NULL "
            "THEN EXCLUDED.reply_to_from_id ELSE "
        >>,
        Tb,
        <<
            ".reply_to_from_id END, "
            "reply_snippet = CASE WHEN "
        >>,
        Tb,
        <<
            ".reply_to_msg_id IS NULL "
            "THEN EXCLUDED.reply_snippet ELSE "
        >>,
        Tb,
        <<
            ".reply_snippet END, "
            "sender_did = COALESCE("
        >>,
        Tb,
        <<
            ".sender_did, EXCLUDED.sender_did) "
            "WHERE "
        >>,
        Tb,
        <<".reply_to_msg_id IS NULL OR (">>,
        Tb,
        <<".sender_did IS NULL AND EXCLUDED.sender_did IS NOT NULL)">>
    ],
    case
        personal_message_order_repo:execute_formal(FromId, ToId, Id, Sql, [
            GenId,
            Payload,
            FromId,
            ToId,
            CreatedAt,
            ServerTS,
            Id,
            MsgType,
            E2EEValue,
            ReplyToMsgId,
            ReplyToFromIdVal,
            ReplySnippetVal,
            null_if_empty(SenderDid)
            | optional_ts_params([{<<"accepted_at">>, AcceptedAt}, {<<"expire_at">>, ExpireAt}])
        ])
    of
        {ok, Count} when Count > 0 -> ok;
        {ok, 0} -> {error, conflict_no_insert};
        {ok, _Count, _Returning} -> ok;
        {error, Reason} -> {error, Reason}
    end.

%% A snapshot survives edits, but its source must still belong to this conversation.
-spec visible_reply_snippet_sql() -> binary().
visible_reply_snippet_sql() ->
    <<
        "CASE WHEN msg_c2c.reply_to_msg_id IS NOT NULL AND EXISTS ("
        "SELECT 1 FROM ("
        "SELECT from_id, to_id, expire_at, conversation_kind FROM public.msg_c2c AS formal WHERE formal.msg_id = msg_c2c.reply_to_msg_id "
        "UNION ALL SELECT from_id, to_id, expire_at, conversation_kind FROM public.msg_store_staging "
        "WHERE type = 'c2c' AND msg_id = msg_c2c.reply_to_msg_id AND processed_at IS NULL AND conv_seq > 0 "
        "UNION ALL SELECT from_id, to_id, expire_at, conversation_kind FROM public.msg_store "
        "WHERE chat_type = 'c2c' AND msg_id = msg_c2c.reply_to_msg_id) AS source "
        "WHERE source.from_id = msg_c2c.reply_to_from_id "
        "AND source.conversation_kind IS NOT DISTINCT FROM msg_c2c.conversation_kind "
        "AND ((source.from_id = msg_c2c.from_id AND source.to_id = msg_c2c.to_id) "
        "OR (source.from_id = msg_c2c.to_id AND source.to_id = msg_c2c.from_id)) "
        "AND (source.expire_at IS NULL OR source.expire_at > statement_timestamp()) "
        "AND NOT EXISTS (SELECT 1 FROM public.c2c_action_receipt AS action "
        "WHERE action.original_msg_id = msg_c2c.reply_to_msg_id AND action.action = 'revoke')) "
        "THEN msg_c2c.reply_snippet ELSE NULL END AS reply_snippet"
    >>.

-spec visible_reply_snippets([binary()]) -> {ok, [map()]} | {error, term()}.
visible_reply_snippets(Ids) ->
    Columns =
        <<"msg_id, from_id, to_id, reply_to_msg_id, reply_to_from_id, reply_snippet, conversation_kind">>,
    elib_pg:query(
        <<
            "SELECT DISTINCT ON (msg_id, from_id, to_id) "
            "msg_id, from_id, to_id, reply_to_msg_id, reply_to_from_id, ",
            (visible_reply_snippet_sql())/binary,
            " FROM (SELECT ",
            Columns/binary,
            ", 0 AS priority FROM public.msg_store "
            "WHERE chat_type = 'c2c' AND msg_id = ANY($1::varchar[]) AND reply_to_msg_id IS NOT NULL "
            "UNION ALL SELECT ",
            Columns/binary,
            ", 1 AS priority FROM public.msg_c2c "
            "WHERE msg_id = ANY($1::varchar[]) AND reply_to_msg_id IS NOT NULL "
            "UNION ALL SELECT ",
            Columns/binary,
            ", 2 AS priority FROM public.msg_store_staging "
            "WHERE type = 'c2c' AND msg_id = ANY($1::varchar[]) AND reply_to_msg_id IS NOT NULL "
            "AND processed_at IS NULL AND conv_seq > 0) AS msg_c2c "
            "ORDER BY msg_id, from_id, to_id, priority"
        >>,
        [Ids]
    ).

%% @doc 根据被引用消息ID查找所有回复消息
%% 使用 idx_msg_c2c_reply 索引（00000054_msg_reply.sql 中创建）
%% @param ReplyToMsgId 被引用的消息ID
%% @return {ok, list(map())} | {error, Reason}
-spec find_by_reply_to_msg_id(binary()) -> {ok, list(map())} | {error, term()}.
find_by_reply_to_msg_id(ReplyToMsgId) when ReplyToMsgId =:= <<>>; ReplyToMsgId =:= null ->
    {ok, []};
find_by_reply_to_msg_id(ReplyToMsgId) ->
    Tb = tablename(),
    Sql = <<
        "SELECT msg_id, from_id, to_id, payload, created_at, reply_to_msg_id, reply_to_from_id, ",
        (visible_reply_snippet_sql())/binary,
        " FROM ",
        Tb/binary,
        " WHERE reply_to_msg_id = $1 ORDER BY id ASC"
    >>,
    elib_pg:query(Sql, [ReplyToMsgId]).

count_unread_since(ToId) ->
    count_unread_since(ToId, undefined, <<>>).

count_unread_since(ToId, Since) ->
    count_unread_since(ToId, Since, <<>>).

count_unread_since(ToId, Since, DID) ->
    case count_offline_pending(ToId, Since, DID) of
        {ok, Count} -> Count;
        {error, _} -> 0
    end.

count_offline_pending(ToId, Since, DID) ->
    Tb = tablename(),
    {Where, Args} =
        case Since of
            undefined ->
                {<<" WHERE to_id = $1 AND conversation_kind IS NULL">>, [ToId]};
            _ ->
                {<<" WHERE to_id = $1 AND created_at >= $2 AND conversation_kind IS NULL">>, [
                    ToId, Since
                ]}
        end,
    {Filter, Params} =
        case DID of
            <<>> -> {<<>>, Args};
            _ -> {msg_delivery_repo:pending_filter(<<"c2c">>, 1, length(Args) + 1), Args ++ [DID]}
        end,
    Sql = <<"SELECT count(*) as count FROM ", Tb/binary, Where/binary, Filter/binary>>,
    case elib_pg:query(Sql, Params) of
        {ok, [#{<<"count">> := Count}]} -> {ok, Count};
        _ -> {error, c2c_count}
    end.

%% @doc R05-A（IMBOY-TIMEZONE-REPAIR-V1）：设置自毁期限（收敛兜底）。
%% 语义变更：
%%   1. 仅当 expire_at 当前为 NULL 时写入（AND expire_at IS NULL）——重复请求
%%      /重试不延长期限（首次接受事务内决定的期限是权威值）；
%%   2. 0 行 UPDATE 返回 {ok, 0}（明确结果：未命中或已有期限），错误不再
%%      吞成 ok——调用方按需记录。期限的持久化主路径是 staging 行携带
%%      （接受事务内落库）→ worker 转正搬运，本函数只兜底补齐"reply 直写
%%      先落正式表但期限尚未写入"的窄窗。
-spec set_expire_at(binary(), binary()) -> {ok, non_neg_integer()} | {error, term()}.
set_expire_at(MsgId, ExpireAt) ->
    Tb = tablename(),
    Sql =
        <<"UPDATE ", Tb/binary, " SET expire_at = $1 WHERE msg_id = $2", " AND expire_at IS NULL">>,
    case elib_pg:execute(Sql, [ExpireAt, MsgId]) of
        {ok, Count} when is_integer(Count) ->
            {ok, Count};
        {error, Reason} ->
            ?ERROR_LOG([msg_c2c_set_expire_at_failed, MsgId, Reason]),
            {error, Reason}
    end.

%% ponytail: NOW() 避免 epgsql 对 RFC3339 binary 的 timestamptz 转换
%% 上限：过期判定锚定 PG 服务器时钟（与写 expire_at 的应用节点时钟可能有偏移），
%%   且无法从调用方注入时间点（测试/补偿回放只能靠改 expire_at）。
%% 升级触发：无升级路径（设计约束，非延期）——NOW() 在 PG 侧求值，天然绕开
%%   参数编码这一环；只有在需要「按指定时刻清理」时才该改传 $N::timestamptz，
%%   那是新需求而不是本简化的欠账。
-spec delete_expired(non_neg_integer()) -> non_neg_integer() | {error, term()}.
delete_expired(BatchSize) ->
    Tb = tablename(),
    Sql =
        <<"DELETE FROM ", Tb/binary,
            " WHERE id IN ("
            "  SELECT id FROM ", Tb/binary,
            "  WHERE expire_at IS NOT NULL AND expire_at <= NOW()"
            "  ORDER BY expire_at ASC LIMIT $1)">>,
    case elib_pg:execute(Sql, [BatchSize]) of
        {ok, Count} when is_integer(Count), Count >= 0 -> Count;
        {error, _} = Error -> Error;
        _ -> {error, invalid_cleanup_result}
    end.

%% GAP-4（M08 / C-04 方案A 冻结稿 §2）：offline 响应级 committed_seq 的 PG 侧
%% 观测源——msg_store 正式归档行（chat_type='c2c'）在该 uid 参与会话域内的
%% conv_seq 最大值。该路径 PG 停机时本就不可用（offline 读同依赖 PG），
%% 查询失败按 0 观测（客户端 committed 观察值只进不退，低观测值无害）。
-spec max_committed_seq(integer()) -> non_neg_integer().
max_committed_seq(Uid) when is_integer(Uid), Uid > 0 ->
    Sql =
        <<"SELECT coalesce(max(conv_seq),0) AS max_seq FROM public.msg_store ",
            "WHERE chat_type='c2c' AND (to_id=$1 OR from_id=$1)">>,
    case elib_pg:query(Sql, [Uid]) of
        {ok, [#{<<"max_seq">> := Seq}]} when is_integer(Seq), Seq >= 0 -> Seq;
        _ -> 0
    end.
