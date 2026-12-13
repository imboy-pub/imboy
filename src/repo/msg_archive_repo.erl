-module(msg_archive_repo).
%%%-------------------------------------------------------------------
%%% @doc  永久消息存储仓库层
%%%
%%% 操作 msg_store（永久存储）和 msg_store_seq（序列号计数器）两张表。
%%% 由 msg_store_worker 在消息成功写入投递表后异步调用。
%%%
%%% == 设计原则 ==
%%% - 普通消息由 Worker 归档；OA direct 必须在原受理事务同步归档
%%% - conv_seq 是 per-conversation 单调递增序列号，用于客户端增量同步
%%% - 跨时间分区查重并验证完整消息身份，保持重试幂等
%%% - 不存储投递状态，只存消息内容
%%%
%%% == conv_key 格式 ==
%%% - C2C: "c2c:{min_uid}:{max_uid}"  （两端 uid 取小大排序，保证唯一性）
%%% - C2G: "c2g:{group_id}"
%%%
%%% == 调用示例 ==
%%% ```erlang
%%% % 归档一条消息
%%% ok = msg_archive_repo:archive(Row).
%%%
%%% % 游标拉取历史
%%% {ok, Rows} = msg_archive_repo:get_history(<<"c2c:100:200">>, 0, 50).
%%% ```
%%% @end
%%%-------------------------------------------------------------------

-include("log.hrl").

-define(TABLE, <<"public.msg_store">>).
-define(SEQ_TABLE, <<"public.msg_store_seq">>).

%% ==================== API ====================

-export([conv_key/3]).
-export([next_conv_seq/1]).
-export([archive/1, archive_tx/2, repair_c2g_archive_batch/2]).
-export([get_history/3, get_history/4]).
-export([get_history_batch/2]).
-export([message_result/4]).
-export([find_c2c_action_target/3]).
-export([message_result_with_staging/6]).
-export([history_context/7]).
%% R02/D05：归档增量的安全推进边界与受控补扫
-export([safe_head/4, safe_heads/2, safe_history/6, backfill/6, backfill_range_limit/0]).

%% A delivered message remains actionable after its delivery row is reclaimed.
%% This lookup exposes only identity and the original accepted time sources.
-spec find_c2c_action_target(binary(), integer(), integer()) -> {ok, map()} | {error, term()}.
find_c2c_action_target(MsgId, ActorUid, PeerUid) ->
    ConvKey = conv_key(<<"c2c">>, ActorUid, PeerUid),
    Sql =
        <<
            "SELECT from_id,to_id,accepted_at,created_at,server_ts FROM public.msg_store "
            "WHERE chat_type='c2c' AND conv_key=$1 AND msg_id=$2 AND from_id=$3 AND to_id=$4 "
            "AND (expire_at IS NULL OR expire_at > statement_timestamp()) LIMIT 2"
        >>,
    case elib_pg:query(Sql, [ConvKey, MsgId, ActorUid, PeerUid]) of
        {ok, [Target]} -> {ok, Target};
        {ok, []} -> {error, not_found};
        {ok, _} -> {error, ambiguous_archive_target};
        {error, Reason} -> {error, Reason}
    end.

message_result(ConvKey, MsgId, Sender, MinSeq) ->
    elib_pg:query(
        <<
            "SELECT conv_seq FROM public.msg_store WHERE conv_key=$1 "
            "AND msg_id=$2 AND from_id=$3 AND conv_seq >= $4 LIMIT 1"
        >>,
        [ConvKey, MsgId, Sender, MinSeq]
    ).

message_result_with_staging(Type, Uid, Peer, MsgId, ConvKey, MinSeq) ->
    try
        elib_pg:with_tx(
            fun(Conn) ->
                case Type of
                    <<"c2g">> -> lock_result_entitlements(Conn, Peer, Uid);
                    <<"c2c">> -> ok
                end,
                AccessPeer =
                    case Type of
                        <<"c2c">> -> Uid;
                        <<"c2g">> -> Peer
                    end,
                {_, Floor} = context_access_tx(Conn, Type, Uid, AccessPeer, MinSeq),
                Sql = <<
                    "SELECT conv_seq FROM (",
                    "SELECT conv_seq FROM public.msg_store WHERE conv_key=$1 AND msg_id=$2 AND from_id=$3 ",
                    "UNION ALL SELECT conv_seq FROM public.msg_store_staging ",
                    "WHERE type=$5 AND msg_id=$2 AND from_id=$3 AND to_id=$6 ",
                    "UNION ALL SELECT conv_seq FROM public.msg_c2c ",
                    "WHERE $5='c2c' AND msg_id=$2 AND from_id=$3 AND to_id=$6 ",
                    "UNION ALL SELECT conv_seq FROM public.msg_c2g_recipient_snapshot ",
                    "WHERE $5='c2g' AND msg_id=$2 AND from_id=$3 AND to_gid=$6",
                    ") facts WHERE conv_seq >= $4 AND conv_seq > 0 LIMIT 1"
                >>,
                {ok, archive_query(Conn, Sql, [ConvKey, MsgId, Uid, Floor, Type, Peer])}
            end,
            [{reraise, false}, {begin_opts, <<"ISOLATION LEVEL REPEATABLE READ">>}]
        )
    of
        {rollback, {rollback, Reason}} -> {error, Reason};
        {rollback, Reason} -> {error, Reason};
        Result -> Result
    catch
        Class:Reason -> {error, {Class, Reason}}
    end.

lock_result_entitlements(Conn, Gid, Uid) ->
    %% The binding writer takes an exclusive table lock; the result is read-only.
    _ = archive_query(Conn, <<"LOCK TABLE public.channel IN ROW EXCLUSIVE MODE">>, []),
    _ = archive_query(
        Conn, <<"SELECT id FROM public.channel WHERE discussion_group_id=$1 FOR SHARE">>, [Gid]
    ),
    Queries = [
        <<"SELECT w.id FROM public.workspace w JOIN public.\"group\" g ON g.workspace_id=w.id WHERE g.id=$1 FOR SHARE OF w">>,
        <<"SELECT o.id FROM public.organization o JOIN public.workspace w ON w.organization_id=o.id JOIN public.\"group\" g ON g.workspace_id=w.id WHERE g.id=$1 FOR SHARE OF o">>,
        <<"SELECT om.user_id FROM public.organization_member om JOIN public.workspace w ON w.organization_id=om.organization_id JOIN public.\"group\" g ON g.workspace_id=w.id WHERE g.id=$1 AND om.user_id=$2 FOR SHARE OF om">>,
        <<"SELECT wm.user_id FROM public.workspace_member wm JOIN public.\"group\" g ON g.workspace_id=wm.workspace_id WHERE g.id=$1 AND wm.user_id=$2 FOR SHARE OF wm">>,
        <<"SELECT s.user_id FROM public.channel_subscription s JOIN public.channel c ON c.id=s.channel_id WHERE c.discussion_group_id=$1 AND s.user_id=$2 FOR SHARE OF s">>,
        <<"SELECT o.user_id FROM public.channel_order o JOIN public.channel c ON c.id=o.channel_id WHERE c.discussion_group_id=$1 AND o.user_id=$2 FOR SHARE OF o">>,
        <<"SELECT a.user_id FROM public.channel_admin a JOIN public.channel c ON c.id=a.channel_id WHERE c.discussion_group_id=$1 AND a.user_id=$2 FOR SHARE OF a">>
    ],
    lists:foreach(
        fun(Sql) ->
            Params =
                case binary:match(Sql, <<"$2">>) of
                    nomatch -> [Gid];
                    _ -> [Gid, Uid]
                end,
            _ = archive_query(Conn, Sql, Params)
        end,
        Queries
    ),
    ok.

-spec history_context(binary(), binary(), pos_integer(), binary(), integer(), integer(), integer()) ->
    {ok, [map()]} | {error, term()}.
history_context(ConvKey, Target, Limit, ChatType, Uid, PeerA, MinSeq) ->
    try
        elib_pg:with_tx(
            fun(Conn) ->
                Access = context_access_tx(Conn, ChatType, Uid, PeerA, MinSeq),
                {_Generation, Floor} = Access,
                Rows0 = context_rows_tx(
                    Conn, ConvKey, Target, erlang:max(1, erlang:min(Limit, 100)), Floor, Uid
                ),
                Rows = msg_history_projection_repo:project_history_rows(
                    Conn, Rows0, group_edit_floor(ChatType, Floor)
                ),
                case context_access_tx(Conn, ChatType, Uid, PeerA, MinSeq) of
                    Access -> {ok, Rows};
                    _ -> {error, permission_denied}
                end
            end,
            [{reraise, false}, {begin_opts, <<"ISOLATION LEVEL READ COMMITTED">>}]
        )
    of
        {rollback, {rollback, RollbackReason}} -> {error, RollbackReason};
        {rollback, RollbackReason} -> {error, RollbackReason};
        Result -> Result
    catch
        FailureClass:FailureReason -> {error, {FailureClass, FailureReason}}
    end.

context_access_tx(_Conn, <<"c2c">>, Uid, Uid, MinSeq) ->
    {c2c, MinSeq};
context_access_tx(Conn, <<"c2g">>, Uid, Gid, MinSeq) ->
    Entitlement = micro_community_access_repo:predicate_sql(<<"grp.id">>, <<"$2">>),
    {Columns, Joins, Active} = group_history_access_repo:history_window_sql(),
    Sql = <<
        "SELECT ",
        Columns/binary,
        " FROM public.group_member_generation gmg ",
        "JOIN public.group_member gm ON gm.group_id=gmg.group_id ",
        "AND gm.user_id=gmg.user_id AND gm.status=1 ",
        "JOIN public.\"group\" grp ON grp.id=gmg.group_id AND grp.status=1 ",
        Joins/binary,
        "WHERE gmg.group_id=$1 AND gmg.user_id=$2 AND gmg.end_seq IS NULL AND ",
        Entitlement/binary,
        " AND ",
        Active/binary,
        " FOR SHARE OF gmg, gm, grp"
    >>,
    case archive_query(Conn, Sql, [Gid, Uid]) of
        [
            #{
                <<"generation_no">> := Generation,
                <<"start_seq">> := StartSeq,
                <<"journal_epoch">> := Epoch,
                <<"journal_member_version">> := Version
            }
        ] ->
            case msg_journal_c2g_cutover_repo:current_member(Gid, Uid, Epoch, Version) of
                ok -> {Generation, erlang:max(MinSeq, StartSeq)};
                {error, denied} -> elib_pg:abort({rollback, permission_denied});
                {error, Reason} -> elib_pg:abort({rollback, Reason})
            end;
        _ ->
            elib_pg:abort({rollback, permission_denied})
    end.

context_rows_tx(Conn, ConvKey, Target, Limit, MinSeq, Uid) ->
    Columns = <<
        "msg_id, chat_type, conv_seq, msg_type, from_id, to_id, group_id, "
        "e2ee, sender_did, payload, created_at, server_ts, accepted_at"
    >>,
    Visible = msg_s2c_delete_repo:history_visible_sql(<<"msg_store">>, <<"$6">>),
    Scope = <<"conv_key=$1 AND conv_seq >= $3 AND ", Visible/binary, " ">>,
    Unexpired = <<"(expire_at IS NULL OR expire_at > statement_timestamp())">>,
    Sql = <<
        "WITH target AS MATERIALIZED (SELECT ",
        Columns/binary,
        ", expire_at",
        " FROM public.msg_store WHERE ",
        Scope/binary,
        "AND msg_id=$2 AND ",
        Unexpired/binary,
        " LIMIT 1), context AS (",
        "(SELECT ",
        Columns/binary,
        ", expire_at FROM public.msg_store WHERE ",
        Scope/binary,
        "AND conv_seq < (SELECT conv_seq FROM target) ORDER BY conv_seq DESC LIMIT $4) ",
        "UNION ALL SELECT * FROM target UNION ALL ",
        "(SELECT ",
        Columns/binary,
        ", expire_at FROM public.msg_store WHERE ",
        Scope/binary,
        "AND conv_seq > (SELECT conv_seq FROM target) ORDER BY conv_seq ASC LIMIT $5)) ",
        "SELECT ",
        Columns/binary,
        " FROM context WHERE ",
        Unexpired/binary,
        " ORDER BY conv_seq ASC"
    >>,
    Before = (Limit - 1) div 2,
    archive_query(Conn, Sql, [ConvKey, Target, MinSeq, Before, Limit - 1 - Before, Uid]).

%% ==================== API Functions ====================

%%-------------------------------------------------------------------
%% @doc  计算会话唯一键
%%
%% C2C: "c2c:{min_uid}:{max_uid}" — 两端 uid 排序确保同一会话唯一键一致
%% C2G: "c2g:{group_id}"
%%
%% @param ChatType <<"c2c">> | <<"c2g">>
%% @param FromId   发送者 user_id (integer)
%% @param ToIdOrGid C2C 时为接收者 user_id；C2G 时为 group_id
%% @end
%%-------------------------------------------------------------------
-spec conv_key(binary(), integer(), integer()) -> binary().
conv_key(<<"c2c">>, FromId, ToId) ->
    A = erlang:min(FromId, ToId),
    B = erlang:max(FromId, ToId),
    <<"c2c:", (integer_to_binary(A))/binary, ":", (integer_to_binary(B))/binary>>;
conv_key(<<"c2g">>, _FromId, Gid) ->
    <<"c2g:", (integer_to_binary(Gid))/binary>>.

%%-------------------------------------------------------------------
%% @doc  原子获取并递增 per-conversation 序列号
%%
%% 使用 INSERT ... ON CONFLICT DO UPDATE RETURNING seq 保证原子性。
%% 无论是否已存在记录，总是返回递增后的最新序列号。
%%
%% @param ConvKey 会话唯一键（见 conv_key/3）
%% @return {ok, SeqInteger} | {error, Reason}
%% @end
%%-------------------------------------------------------------------
%% @doc E2EE-2026-012 §7.2（Task 8/LT-03）：c2g 行在 staging 接受事务已预分配
%% conv_seq，archive 只搬运既定 seq；C2C 的旧 claimed NULL 读取迁移后权威值。
%% Preserve accepted seq; resolve a C2C worker's pre-migration claimed NULL copy.
-spec staged_or_next_seq(binary(), map()) -> {ok, integer()} | {error, term()}.
staged_or_next_seq(ConvKey, Row) ->
    case maps:get(<<"conv_seq">>, Row, undefined) of
        S when is_integer(S), S > 0 ->
            {ok, S};
        _ when map_get(<<"type">>, Row) =:= <<"c2c">> ->
            personal_message_order_repo:accepted_sequence(
                maps:get(<<"from_id">>, Row),
                maps:get(<<"to_id">>, Row),
                maps:get(<<"msg_id">>, Row)
            );
        _ ->
            next_conv_seq(ConvKey)
    end.

%%-------------------------------------------------------------------
-spec next_conv_seq(binary()) -> {ok, integer()} | {error, term()}.
next_conv_seq(ConvKey) ->
    Sql =
        <<"INSERT INTO ", ?SEQ_TABLE/binary, " (conv_key, seq) VALUES ($1, 1) ",
            "ON CONFLICT (conv_key) DO UPDATE ", "SET seq = msg_store_seq.seq + 1 ",
            "RETURNING seq">>,
    case elib_pg:query(Sql, [ConvKey]) of
        {ok, [Row | _]} ->
            {ok, maps:get(<<"seq">>, Row)};
        {ok, []} ->
            {error, no_seq_returned};
        {error, Reason} ->
            {error, Reason}
    end.

%%-------------------------------------------------------------------
%% @doc  归档一条消息到永久存储
%%
%% 接受 msg_store_staging 中的 Row（map），提取必要字段后写入 msg_store。
%% 受理序号保持不变；旧 C2G NULL 分配与归档 INSERT 同事务，重放沿用原值。
%%
%% 幂等性：msg_id + created_at 唯一约束，重复调用安全（返回 ok）。
%%
%% 注意：仅归档 c2c / c2g 类型；s2c / c2s 跳过（返回 ok）。
%%
%% @param Row staging 表中的消息 map
%% @return ok | {error, Reason}
%% @end
%%-------------------------------------------------------------------
-spec archive(map()) -> ok | {error, term()}.
archive(Row) ->
    TypeBin = maps:get(<<"type">>, Row),
    case build_archive_data(TypeBin, Row) of
        skip ->
            ok;
        {error, Reason} ->
            {error, Reason};
        {ok, ConvKey, Data} when TypeBin =:= <<"c2g">> ->
            archive_c2g(ConvKey, Row, Data);
        {ok, ConvKey, Data} ->
            case staged_or_next_seq(ConvKey, Row) of
                {ok, Seq} ->
                    GenId = elib_tsid:generate(msg_store),
                    FinalData = Data#{id => GenId, conv_seq => Seq},
                    case elib_pg:insert(?TABLE, FinalData) of
                        {ok, _} ->
                            ok;
                        %% Q06（AC11 真库注入修复）：真实 epgsql 唯一冲突形状
                        %% {error, {error, Severity, <<"23505">>, unique_violation, Msg, Extra}}
                        %% （与 msg_store_repo stage 同款修正；旧三层形状仅存在于 mock）
                        {error,
                            {error, _Severity, <<"23505">>, unique_violation, _Msg, Extra} = Reason} ->
                            archive_collision(TypeBin, FinalData, Extra, Reason);
                        {error, Reason} ->
                            {error, Reason}
                    end;
                {error, Reason} ->
                    {error, Reason}
            end
    end.

%% OA direct retention shares its caller's accepted-message transaction. The caller
%% already holds counter -> msg_c2c identity locks; never allocate another sequence.
-spec archive_tx(pid(), map()) -> ok.
archive_tx(Conn, #{<<"type">> := <<"c2c">>, <<"conv_seq">> := Seq} = Row) when
    is_integer(Seq), Seq > 0
->
    {ok, _Key, Data0} = build_archive_data(<<"c2c">>, Row),
    Data = Data0#{conv_seq => Seq, expire_at => maps:get(<<"expire_at">>, Row, null)},
    MsgId = maps:get(msg_id, Data),
    _ = archive_query(
        Conn, <<"SELECT pg_advisory_xact_lock(hashtextextended('msg_c2c:'||$1,0))">>, [MsgId]
    ),
    case archive_query(Conn, <<"SELECT id FROM public.msg_store WHERE msg_id=$1">>, [MsgId]) of
        [] -> insert_caller_archive(Conn, Data);
        [_] -> verify_caller_archive(Conn, Data);
        _ -> throw({rollback, archive_msg_id_conflict})
    end;
archive_tx(Conn, #{<<"type">> := <<"c2g">>, <<"conv_seq">> := Seq, <<"to_id">> := Gid} = Row) when
    is_integer(Seq), Seq > 0, is_integer(Gid), Gid > 0
->
    {ok, Key, Data} = build_c2g_archive_data(Gid, Row),
    archive_c2g_tx(Conn, Key, Row, Data);
archive_tx(_Conn, _Row) ->
    throw({rollback, invalid_accepted_archive}).

%% Repair only retained formal messages with their original accepted sequence.
%% A zero-row result terminates the per-group loop. Re-running is safe.
-spec repair_c2g_archive_batch(pos_integer(), 1..100) -> {ok, non_neg_integer()} | {error, term()}.
repair_c2g_archive_batch(Gid, Limit) when
    is_integer(Gid), Gid > 0, is_integer(Limit), Limit > 0, Limit =< 100
->
    Key = conv_key(<<"c2g">>, 0, Gid),
    Sql =
        <<"SELECT 'c2g' AS type, m.to_id, m.from_id, m.msg_id, s.conv_seq, ",
            "m.msg_type, m.e2ee, m.sender_did, m.payload, m.created_at, m.server_ts, ",
            "m.accepted_at, m.expire_at, m.reply_to_msg_id, m.reply_to_from_id, m.reply_snippet ",
            "FROM public.msg_c2g_recipient_snapshot s JOIN public.msg_c2g m ",
            "ON m.msg_id=s.msg_id AND m.to_id=s.to_gid AND m.from_id=s.from_id ",
            "WHERE s.to_gid=$1 AND NOT EXISTS (SELECT 1 FROM public.msg_store a ",
            "WHERE a.conv_key=$2 AND a.msg_id=s.msg_id AND a.conv_seq=s.conv_seq) ",
            "ORDER BY s.conv_seq LIMIT $3">>,
    case
        elib_pg:with_tx(fun(Conn) ->
            Rows = archive_query(Conn, Sql, [Gid, Key, Limit]),
            lists:foreach(fun(Row) -> ok = archive_tx(Conn, Row) end, Rows),
            {ok, length(Rows)}
        end)
    of
        {rollback, Reason} -> {error, Reason};
        Result -> Result
    end.

insert_caller_archive(Conn, Data) ->
    {Sql, Params} = elib_pg_sql:insert(?TABLE, Data#{id => elib_tsid:generate(msg_store)}),
    %% DO NOTHING avoids an aborted transaction for the exact time-partition key.
    %% Unrelated 23505 (including a trigger) propagates and rolls back the caller.
    _ = archive_query(
        Conn, <<Sql/binary, " ON CONFLICT(msg_id,created_at) DO NOTHING RETURNING id">>, Params
    ),
    verify_caller_archive(Conn, Data).

verify_caller_archive(Conn, Data) ->
    case same_archive(Conn, Data) of
        {ok, [_]} ->
            case
                archive_query(
                    Conn,
                    <<
                        "SELECT id FROM public.msg_store WHERE msg_id=$1 AND expire_at IS NOT DISTINCT FROM "
                        "$2::timestamptz"
                    >>,
                    [maps:get(msg_id, Data), maps:get(expire_at, Data)]
                )
            of
                [_] -> ok;
                _ -> throw({rollback, archive_msg_id_conflict})
            end;
        {ok, _} ->
            throw({rollback, archive_msg_id_conflict});
        {error, Reason} ->
            throw({rollback, Reason})
    end.

%% Counter -> msg_c2g message namespace matches the formal dedup trigger.
%% Never take group/workspace locks or write formal rows while holding these locks.
archive_c2g(Key, Row, Data) ->
    case elib_pg:with_tx(fun(Conn) -> archive_c2g_tx(Conn, Key, Row, Data) end) of
        {rollback, Reason} -> {error, Reason};
        Result -> Result
    end.

archive_c2g_tx(Conn, Key, Row, Data) ->
    archive_execute(
        Conn,
        <<"INSERT INTO public.msg_store_seq(conv_key,seq) VALUES($1,0) ON CONFLICT(conv_key) DO NOTHING">>,
        [Key]
    ),
    [#{<<"seq">> := Previous}] = archive_query(
        Conn, <<"SELECT seq FROM public.msg_store_seq WHERE conv_key=$1 FOR UPDATE">>, [Key]
    ),
    MsgId = maps:get(msg_id, Data),
    _ = archive_query(
        Conn, <<"SELECT pg_advisory_xact_lock(hashtextextended('msg_c2g:'||$1,0))">>, [MsgId]
    ),
    Existing = archive_query(Conn, <<"SELECT conv_seq FROM public.msg_store WHERE msg_id=$1">>, [
        MsgId
    ]),
    finish_c2g_archive(Conn, Key, Row, Data, Previous, Existing).

finish_c2g_archive(Conn, Key, Row, Data, Previous, Existing) ->
    case Existing of
        [] ->
            Seq = c2g_archive_sequence(Conn, Row, Data, Previous + 1),
            FinalData = Data#{id => elib_tsid:generate(msg_store), conv_seq => Seq},
            {Sql, Params} = elib_pg_sql:insert(?TABLE, FinalData),
            archive_execute(Conn, Sql, Params),
            advance_c2g_archive_counter(Conn, Key, Previous, Seq);
        [#{<<"conv_seq">> := ExistingSeq}] ->
            Seq = c2g_archive_sequence(Conn, Row, Data, ExistingSeq),
            case same_archive(Conn, Data#{conv_seq => Seq}) of
                {ok, [_]} ->
                    advance_c2g_archive_counter(Conn, Key, Previous, Seq);
                {ok, _} ->
                    throw({rollback, archive_replay_conflict});
                {error, Reason} ->
                    throw({rollback, Reason})
            end;
        _ ->
            throw({rollback, archive_replay_conflict})
    end.

advance_c2g_archive_counter(Conn, Key, Previous, Seq) when Seq > Previous ->
    archive_execute(Conn, <<"UPDATE public.msg_store_seq SET seq=$2 WHERE conv_key=$1">>, [
        Key, Seq
    ]);
advance_c2g_archive_counter(_Conn, _Key, _Previous, _Seq) ->
    ok.

c2g_archive_sequence(Conn, Row, Data, Default) ->
    Rows = archive_query(
        Conn,
        <<
            "SELECT from_id,to_id AS group_id,conv_seq FROM public.msg_store_staging WHERE type='c2g' AND msg_id=$1 "
            "UNION ALL SELECT from_id,to_gid AS group_id,"
            "conv_seq FROM public.msg_c2g_recipient_snapshot WHERE msg_id=$1"
        >>,
        [maps:get(msg_id, Data)]
    ),
    case
        lists:all(
            fun(R) ->
                maps:get(<<"from_id">>, R) =:= maps:get(from_id, Data) andalso
                    maps:get(<<"group_id">>, R) =:= maps:get(group_id, Data)
            end,
            Rows
        )
    of
        true -> ok;
        false -> throw({rollback, archive_acceptance_conflict})
    end,
    Seqs = lists:usort([
        S
     || S <- [
            maps:get(<<"conv_seq">>, Row, null) | [maps:get(<<"conv_seq">>, R, null) || R <- Rows]
        ],
        S =/= null,
        S =/= undefined
    ]),
    case Seqs of
        [] -> Default;
        [S] when is_integer(S), S > 0 -> S;
        _ -> throw({rollback, archive_acceptance_conflict})
    end.

archive_query(Conn, Sql, Params) ->
    case elib_pg:query(Conn, Sql, Params) of
        {ok, Rows} -> Rows;
        {error, Reason} -> throw({rollback, Reason})
    end.
archive_execute(Conn, Sql, Params) ->
    case elib_pg:execute(Conn, Sql, Params) of
        {ok, _} -> ok;
        {error, Reason} -> throw({rollback, Reason})
    end.

%% C2C collisions succeed only for the complete accepted message, never just a code.
archive_collision(<<"c2c">>, Data, _Extra, Reason) ->
    %% Timescale chunk constraint names differ; prove the actual row, not its name.
    same_c2c_archive(Data, Reason);
archive_collision(_Other, _Data, _Extra, Reason) ->
    {error, Reason}.

same_c2c_archive(Data, OriginalError) ->
    case same_archive(undefined, Data) of
        {ok, [_]} -> ok;
        {ok, _} -> {error, OriginalError};
        {error, Reason} -> {error, Reason}
    end.

same_archive(Conn, Data) ->
    Sql = <<
        "SELECT id FROM public.msg_store WHERE msg_id=$1 AND created_at=$2::timestamptz "
        "AND chat_type=$3 AND conv_key=$4 AND from_id=$5 "
        "AND to_id IS NOT DISTINCT FROM $6::bigint "
        "AND group_id IS NOT DISTINCT FROM $7::bigint AND conv_seq=$8 AND msg_type=$9 "
        "AND payload::jsonb IS NOT DISTINCT FROM $10::jsonb "
        "AND e2ee IS NOT DISTINCT FROM $11::jsonb "
        "AND sender_did IS NOT DISTINCT FROM $12::varchar "
        "AND server_ts IS NOT DISTINCT FROM $13::timestamptz"
    >>,
    Keys = [
        msg_id,
        created_at,
        chat_type,
        conv_key,
        from_id,
        to_id,
        group_id,
        conv_seq,
        msg_type,
        payload,
        e2ee,
        sender_did,
        server_ts
    ],
    Params = [archive_parameter(K, maps:get(K, Data)) || K <- Keys],
    {SnapshotSql, SnapshotParams} = archive_reply_match(Data),
    Query = <<Sql/binary, SnapshotSql/binary>>,
    case Conn of
        undefined -> elib_pg:query(Query, Params ++ SnapshotParams);
        _ -> elib_pg:query(Conn, Query, Params ++ SnapshotParams)
    end.

archive_reply_match(#{reply_to_msg_id := Id, reply_to_from_id := Author, reply_snippet := Snippet}) ->
    {
        <<
            " AND reply_to_msg_id IS NOT DISTINCT FROM $14::varchar "
            "AND reply_to_from_id IS NOT DISTINCT FROM $15::bigint "
            "AND reply_snippet IS NOT DISTINCT FROM $16::text"
        >>,
        [Id, Author, Snippet]
    };
archive_reply_match(_Data) ->
    {<<>>, []}.

archive_parameter(K, Value) when (K =:= payload orelse K =:= e2ee), is_map(Value) ->
    jsone:encode(Value);
archive_parameter(_K, Value) ->
    Value.

%%-------------------------------------------------------------------
%% @doc  游标查询：按 conv_seq 升序拉取历史消息
%%
%% 客户端保存 last_conv_seq，每次请求传入，服务端返回比它大的消息。
%% 首次同步传入 0 即可获取全部历史（受 Limit 限制）。
%%
%% @param ConvKey  会话键（见 conv_key/3）
%% @param AfterSeq 游标值（上次最后一条消息的 conv_seq）
%% @param Limit    最多返回条数
%% @end
%%-------------------------------------------------------------------
-spec get_history(binary(), integer(), pos_integer()) ->
    {ok, list(map())} | {error, term()}.
get_history(ConvKey, AfterSeq, Limit) ->
    get_history(ConvKey, AfterSeq, Limit, asc).

%%-------------------------------------------------------------------
%% @doc  游标查询（带排序方向）
%%
%% @param Order asc（正序，用于增量拉取）| desc（倒序，用于向上翻页）
%% @end
%%-------------------------------------------------------------------
-spec get_history(binary(), integer(), pos_integer(), asc | desc) ->
    {ok, list(map())} | {error, term()}.
get_history(ConvKey, AfterSeq, Limit, Order) ->
    {Cmp, OrderBin} =
        case Order of
            desc -> {<<" < ">>, <<"DESC">>};
            _ -> {<<" > ">>, <<"ASC">>}
        end,
    Visible = msg_s2c_delete_repo:history_visible_sql(<<"msg_store">>, <<"0">>),
    Sql =
        <<"SELECT msg_id, chat_type, conv_seq, msg_type, from_id, to_id, group_id, ",
            "e2ee, sender_did, payload, created_at, server_ts, accepted_at ", "FROM ",
            ?TABLE/binary, " WHERE conv_key = $1 AND conv_seq", Cmp/binary, "$2 ",
            "AND (expire_at IS NULL OR expire_at > NOW()) AND ", Visible/binary,
            " ORDER BY conv_seq ", OrderBin/binary, " LIMIT $3">>,
    msg_history_projection_repo:project_history_result(
        elib_pg:query(Sql, [ConvKey, AfterSeq, Limit])
    ).

%%-------------------------------------------------------------------
%% @doc  批量游标查询：一次 LATERAL 拉取多个会话的增量消息(正序)
%%
%% 替代逐会话 N 次 get_history 往返。每个会话仍按各自 (conv_key, after_seq)
%% 游标取最多 Limit 条，复用索引 i_msg_store_conv_seq。输出多含 conv_key
%% 字段供上层按会话分组；Limit 服务端夹紧后内联(1..100 整数，无注入)。
%%
%% @param Cursors 普通游标对，或附带已鉴权群读者的游标。
%% @end
%%-------------------------------------------------------------------
-spec get_history_batch(
    [{binary(), integer()} | {binary(), integer(), {group_reader, integer(), integer()}}],
    pos_integer()
) ->
    {ok, list(map())} | {error, term()}.
get_history_batch([], _Limit) ->
    {ok, []};
get_history_batch(Cursors, Limit) ->
    try elib_pg:with_tx(fun(Conn) -> history_batch_tx(Conn, Cursors, Limit) end) of
        {rollback, Reason} -> {error, Reason};
        Result -> Result
    catch
        throw:{rollback, Reason} ->
            {error, Reason};
        throw:{discard_connection, _} = DiscardErr ->
            %% 提交阶段歧义（elib_pg commit_not_confirmed 族）：round-2 前此
            %% throw 仍穿透到 WS 通用 catch-all（invalid_json，无 in_reply_to，
            %% 客户端不可关联也不可识别为可重试）——转 {error, _} 走 handle_sync
            %% 既有的扁平 retryable 错误面（游标不推进，无数据丢失）。
            ok = elib_log:internal_log(
                error, [history_batch_discard_connection, DiscardErr], ?MODULE, ?LINE
            ),
            {error, {history_batch_crash, discard_connection, DiscardErr}};
        Class:Reason:Stack when Class =:= error; Class =:= exit ->
            %% 事务体内的 error/exit 早已由 elib_pg:connection_result（PR #119）
            %% 转为 {error, {db_exception, _}} 值——本子句覆盖的是其 try 之外的
            %% 逃逸面：with_conn_bounded 的 deadline 守卫重抛、pooler return
            %% 失败、config_ds:env 等。保留完整 stack 到 ERROR 日志以便定位，
            %% 返回值走 handle_sync 既有的扁平 retryable 面。
            ok = elib_log:internal_log(
                error, {history_batch_crash, Class, Reason, Stack}, ?MODULE, ?LINE
            ),
            {error, {history_batch_crash, Class, Reason}}
    end.

history_batch_tx(Conn, Cursors, Limit) ->
    %% Lock reader memberships in a stable order across multi-group requests.
    Groups = lists:usort([{Gid, Uid} || {_, _, {group_reader, Uid, Gid}} <- Cursors]),
    Access = history_batch_access(Conn, Groups),
    Heads = history_batch_safe_heads(Conn, Cursors, Access),
    QueryCursors = lists:filtermap(
        fun(Cursor) -> batch_query_cursor(Cursor, Access, Heads) end, Cursors
    ),
    Floors = maps:from_list([
        {Gid, Floor}
     || {Gid, Uid} <- Groups, {_Generation, Floor} <- [maps:get({Gid, Uid}, Access)]
    ]),
    Rows = history_batch_rows(Conn, QueryCursors, Limit),
    Projected = msg_history_projection_repo:project_history_rows(Conn, Rows, Floors),
    Rechecked = history_batch_access(Conn, Groups),
    Changed = maps:from_keys(
        [
            Key
         || {Key, _, {group_reader, Uid, Gid}} <- Cursors,
            maps:get({Gid, Uid}, Access) =/= maps:get({Gid, Uid}, Rechecked)
        ],
        true
    ),
    {ok, [Row || #{<<"conv_key">> := Key} = Row <- Projected, not is_map_key(Key, Changed)]}.

history_batch_access(Conn, Groups) ->
    maps:from_list([{Group, current_group_access(Conn, Uid, Gid)} || {Gid, Uid} = Group <- Groups]).

history_batch_safe_heads(Conn, Cursors, Access) ->
    Items = lists:usort([
        {Key, Gid, 0}
     || {Key, _, {group_reader, Uid, Gid}} <- Cursors,
        maps:get({Gid, Uid}, Access) =/= denied
    ]),
    case Items of
        [] ->
            #{};
        _ ->
            case safe_heads_tx(Conn, Items) of
                {ok, Heads} when map_size(Heads) =:= length(Items) -> Heads;
                {ok, _} -> throw({rollback, safe_head_shape});
                {error, Reason} -> throw({rollback, Reason})
            end
    end.

batch_query_cursor({Key, AfterSeq, {group_reader, Uid, Gid}}, Access, Heads) ->
    case maps:get({Gid, Uid}, Access) of
        {_Generation, Floor} ->
            Start = erlang:max(AfterSeq, Floor - 1),
            Head = maps:get(Key, Heads),
            %% The sync reply advances to its last row. Bound the SQL page
            %% before LIMIT so that cursor cannot pass an unarchived slot.
            case Head > Start of
                true -> {true, {Key, Start, Head, Uid}};
                false -> false
            end;
        denied ->
            false
    end;
batch_query_cursor({Key, AfterSeq}, _Access, _Heads) ->
    %% An ordinary cursor has no safe-head restriction on its bigint sequence.
    {true, {Key, AfterSeq, 9223372036854775807, 0}}.

history_batch_rows(_Conn, [], _Limit) ->
    [];
history_batch_rows(Conn, Cursors, Limit) ->
    LimitInt = erlang:min(erlang:max(Limit, 1), 100),
    {ValuesSql, Params} = build_cursor_values(Cursors),
    Visible = msg_s2c_delete_repo:history_visible_sql(<<"m">>, <<"c.reader_uid">>),
    Sql = <<
        "SELECT c.conv_key AS conv_key, h.msg_id, h.chat_type, h.conv_seq, h.msg_type, ",
        "h.from_id, h.to_id, h.group_id, h.e2ee, h.sender_did, h.payload, h.created_at, h.server_ts, h.accepted_at ",
        "FROM (VALUES ",
        ValuesSql/binary,
        ") AS c(conv_key, after_seq, through_seq, reader_uid) ",
        "CROSS JOIN LATERAL ("
        "SELECT msg_id, chat_type, conv_seq, msg_type, from_id, to_id, group_id, "
        "e2ee, sender_did, payload, created_at, server_ts, accepted_at "
        "FROM ",
        ?TABLE/binary,
        " m "
        "WHERE m.conv_key = c.conv_key AND m.conv_seq > c.after_seq "
        "AND m.conv_seq <= c.through_seq "
        "AND (m.expire_at IS NULL OR m.expire_at > NOW()) AND ",
        Visible/binary,
        " "
        "ORDER BY m.conv_seq ASC LIMIT ",
        (integer_to_binary(LimitInt))/binary,
        ") h "
        "ORDER BY c.conv_key, h.conv_seq ASC"
    >>,
    archive_query(Conn, Sql, Params).

%% ==================== Internal Functions ====================

%% @private 每个 SQL 游标包含独占下界和包含式上界。
-spec build_cursor_values([{binary(), integer(), integer(), integer()}]) -> {binary(), list()}.
build_cursor_values(Cursors) ->
    Indexed = lists:zip(lists:seq(1, length(Cursors)), Cursors),
    Parts = [
        begin
            P1 = integer_to_binary(4 * I - 3),
            P2 = integer_to_binary(4 * I - 2),
            P3 = integer_to_binary(4 * I - 1),
            P4 = integer_to_binary(4 * I),
            <<"($", P1/binary, "::text,$", P2/binary, "::bigint,$", P3/binary, "::bigint,$",
                P4/binary, "::bigint)">>
        end
     || {I, _} <- Indexed
    ],
    Params = lists:append([
        [Key, AfterSeq, ThroughSeq, Uid]
     || {_, {Key, AfterSeq, ThroughSeq, Uid}} <- Indexed
    ]),
    {elib_cnv:implode(<<",">>, Parts), Params}.

%% ===================================================================
%% R02 / D05（IMBOY-TIMEZONE-REPAIR-V1）：归档增量的安全推进边界
%% ===================================================================

%% 补扫单次允许的最大序号跨度：(AfterSeq, SafeHead] 超过此值须分批。
-define(BACKFILL_RANGE_LIMIT, 1000).

-spec backfill_range_limit() -> pos_integer().
backfill_range_limit() ->
    ?BACKFILL_RANGE_LIMIT.

%%-------------------------------------------------------------------
%% @doc D05：会话安全推进边界 B(conv_key)。
%%
%% B = min( max(conv_seq) over 正式表(msg_store + msg_c2c/msg_c2g),
%%          (min(seq) over msg_store_staging 非终态行) - 1 )
%% 无非终态 staging 行时 B = 正式表 max。
%%
%% 终态失败（mark_terminal，processed_at 置位）、授权过滤、保留清理形成的
%% seq **排除在阻塞集外**（合法空洞不阻塞边界）——非终态判定即
%% processed_at IS NULL（claim 租约/mark_failed 重试均保持 NULL）。
%%
%% 单事务内计算：B 与其调用方 safe_history 的行查询共用同一连接快照序列，
%% B 只可能偏保守（read_committed 下晚到的归档使 B 变大不影响已返回值）。
%%-------------------------------------------------------------------
-spec safe_head(binary(), binary(), integer(), integer()) ->
    {ok, non_neg_integer()} | {error, term()}.
safe_head(ConvKey, ChatType, PeerA, PeerB) ->
    elib_pg:with_tx(fun(Conn) -> safe_head_tx(Conn, ConvKey, ChatType, PeerA, PeerB) end).

safe_head_tx(Conn, ConvKey, ChatType, PeerA, PeerB) ->
    {FormalSql, StagingSql, Params} = head_scope(ConvKey, ChatType, PeerA, PeerB),
    Sql =
        <<"SELECT greatest(", FormalSql/binary, ") AS formal_max, ",
            "coalesce((SELECT min(conv_seq) FROM ", StagingSql/binary, "), 0) AS staging_min">>,
    case elib_pg:query(Conn, Sql, Params) of
        {ok, [#{<<"formal_max">> := FormalMax, <<"staging_min">> := StagingMin}]} ->
            {ok, clamp_head(FormalMax, StagingMin)};
        {ok, _} ->
            {error, safe_head_shape};
        {error, Reason} ->
            {error, Reason}
    end.

%% B = min(formal_max, staging_min - 1)；staging_min=0 表示无非终态行 → B = formal_max。
clamp_head(FormalMax, StagingMin) when
    is_integer(FormalMax), FormalMax >= 0, is_integer(StagingMin), StagingMin >= 0
->
    case StagingMin of
        0 -> FormalMax;
        _ -> erlang:min(FormalMax, StagingMin - 1)
    end.

%%-------------------------------------------------------------------
%% @doc P2（审查发现修复轮）：多会话批量取 B 边界——单事务单 SQL。
%%
%% offline v2 cursor 此前对每个有新行的群各发起一次独立 with_tx 的
%% safe_head/4（50 群最坏 50 次 BEGIN/COMMIT 往返串行放大）；本函数把
%% 同一批 conv_key 的窗口判定收进一次事务一条 SQL。SQL 语义与
%% head_scope(<<"c2g">>) 的 formal_max / staging_min 子查询逐字一致，
%% 钳制复用 clamp_head/2，批量结果与逐群 safe_head/4 一一对应。
%%
%% 仅支持 c2g（offline v2 marks 均为群会话；c2c 批量键为双参数，另行演进）。
%% 同一 conv_key 重复出现时按 map 去重（同键同值，无害）。
%%
%% @param ChatType 仅 <<"c2g">>
%% @param Items    [{ConvKey :: binary(), PeerA :: integer(), PeerB :: integer()}]
%%                 与 safe_head/4 参数对齐；c2g 只消费 PeerA = gid
%% @return {ok, #{ConvKey => SafeHead}} | {error, term()}
%% @end
%%-------------------------------------------------------------------
-spec safe_heads(binary(), [{binary(), integer(), integer()}]) ->
    {ok, #{binary() => non_neg_integer()}} | {error, term()}.
safe_heads(<<"c2g">>, []) ->
    {ok, #{}};
safe_heads(<<"c2g">>, Items) when is_list(Items) ->
    elib_pg:with_tx(fun(Conn) -> safe_heads_tx(Conn, Items) end);
safe_heads(_, _) ->
    {error, badarg}.

safe_heads_tx(Conn, Items) ->
    {ValuesSql, Params} = build_head_values(Items),
    %% 与 head_scope(<<"c2g">>) 的 formal/staging 子查询语义逐字一致
    Sql =
        <<"SELECT v.conv_key AS conv_key, ",
            "coalesce((SELECT max(ms.conv_seq) FROM public.msg_store ms ",
            "WHERE ms.chat_type='c2g' AND ms.conv_key = v.conv_key), 0) AS formal_max, ",
            "coalesce((SELECT min(st.conv_seq) FROM public.msg_store_staging st ",
            "WHERE st.type='c2g' AND st.to_id = v.gid ",
            "AND st.conv_seq IS NOT NULL AND st.processed_at IS NULL), 0) AS staging_min ",
            "FROM (VALUES ", ValuesSql/binary, ") AS v(conv_key, gid)">>,
    case elib_pg:query(Conn, Sql, Params) of
        {ok, Rows} ->
            {ok,
                maps:from_list([
                    {
                        maps:get(<<"conv_key">>, R),
                        clamp_head(
                            maps:get(<<"formal_max">>, R), maps:get(<<"staging_min">>, R)
                        )
                    }
                 || R <- Rows
                ])};
        {error, Reason} ->
            {error, Reason}
    end.

%% 与 get_history_batch 的 build_cursor_values/1 同范式：
%% [{K,A,_}] → {"($1::text,$2::bigint),...", [K,A,...]}
build_head_values(Items) ->
    Indexed = lists:zip(lists:seq(1, length(Items)), Items),
    Parts = [
        begin
            P1 = integer_to_binary(2 * I - 1),
            P2 = integer_to_binary(2 * I),
            <<"($", P1/binary, "::text,$", P2/binary, "::bigint)">>
        end
     || {I, _} <- Indexed
    ],
    Params = lists:append([[K, A] || {_, {K, A, _B}} <- Indexed]),
    {elib_cnv:implode(<<",">>, Parts), Params}.

%% 正式表与 staging 的 per-chat_type 范围 SQL 片段与参数。
%% C2C 正式：msg_store(conv_key) + msg_c2c(min/max uid 对)；staging：type='c2c' 同 uid 对。
%% C2G 正式：msg_store(conv_key) + msg_c2g(to_id=gid)；staging：type='c2g' 同 gid。
head_scope(<<"c2c:", _/binary>> = ConvKey, <<"c2c">>, PeerA, PeerB) ->
    FormalSql =
        <<
            "coalesce((SELECT max(conv_seq) FROM public.msg_store WHERE chat_type='c2c' AND conv_key=$1),0), "
            "coalesce((SELECT max(conv_seq) FROM public.msg_c2c "
            "WHERE least(from_id,to_id)=$2 AND greatest(from_id,to_id)=$3),0)"
        >>,
    StagingSql =
        <<
            "public.msg_store_staging WHERE type='c2c' "
            "AND least(from_id,to_id)=$2 AND greatest(from_id,to_id)=$3 "
            "AND conv_seq IS NOT NULL AND processed_at IS NULL"
        >>,
    {FormalSql, StagingSql, [ConvKey, erlang:min(PeerA, PeerB), erlang:max(PeerA, PeerB)]};
head_scope(<<"c2g:", _/binary>> = ConvKey, <<"c2g">>, Gid, _PeerB) ->
    %% msg_c2g 正文表无 conv_seq 列（权威 seq 在接受事务分配、归档入 msg_store，
    %% timeline 行同源搬运）；C2G 正式表 max 以 msg_store 为准。
    FormalSql =
        <<"coalesce((SELECT max(conv_seq) FROM public.msg_store WHERE chat_type='c2g' AND conv_key=$1),0)">>,
    StagingSql =
        <<
            "public.msg_store_staging WHERE type='c2g' AND to_id=$2 "
            "AND conv_seq IS NOT NULL AND processed_at IS NULL"
        >>,
    {FormalSql, StagingSql, [ConvKey, Gid]};
head_scope(_ConvKey, _ChatType, _A, _B) ->
    erlang:error(badarg).

%%-------------------------------------------------------------------
%% @doc D05/R02：一致快照下的增量历史——行查询与 B 边界同一事务。
%%
%% 返回 {ok, Rows, SafeHead, TerminalGaps}：
%%   Rows         按 conv_seq 升序的正式表行（conv_seq > AfterSeq，最多 Limit）
%%   SafeHead     B 边界；调用方 next_seq 不得超过
%%   TerminalGaps [{Seq, Reason}] 终态失败 staging 行形成的合法空洞
%%                （seq ∈ (AfterSeq, B]，未出现在正式表、staging 已终态）
%% 授权过滤与保留清理空洞不在此列：前者由调用方授权下界（MinSeq）表达，
%% 后者被清理的 seq 既不在正式表也不在 staging，天然不参与 B 与行集。
%%-------------------------------------------------------------------
-spec safe_history(
    binary(),
    integer(),
    pos_integer(),
    binary(),
    integer(),
    integer() | {group_reader, pos_integer(), pos_integer()}
) ->
    {ok, list(map()), non_neg_integer(), [{integer(), binary()}]} | {error, term()}.
safe_history(ConvKey, AfterSeq, Limit, ChatType, PeerA, PeerB) ->
    with_history_projection(ChatType, PeerA, PeerB, fun(Conn, Floor) ->
        {ok, SafeHead} = safe_head_tx(Conn, ConvKey, ChatType, PeerA, PeerB),
        Rows = history_rows_tx(Conn, ConvKey, AfterSeq, Limit, Floor, reader_uid(PeerB)),
        TerminalGaps = terminal_gap_tx(Conn, ConvKey, ChatType, PeerA, PeerB, AfterSeq, SafeHead),
        {ok, Rows, SafeHead, TerminalGaps}
    end).

reader_uid({group_reader, Uid, _MinSeq}) -> Uid;
reader_uid(_) -> 0.

history_rows_tx(Conn, ConvKey, AfterSeq, Limit, Floor, Uid) ->
    Visible = msg_s2c_delete_repo:history_visible_sql(<<"msg_store">>, <<"$4">>),
    Sql =
        <<
            "SELECT msg_id, chat_type, conv_seq, msg_type, from_id, to_id, group_id, "
            "e2ee, sender_did, payload, created_at, server_ts, accepted_at "
            "FROM public.msg_store WHERE conv_key = $1 AND conv_seq > $2 "
            %% D01：history 不返回已到期自毁消息正文（expire_at 唯一服务端权威）。
            %% 归档表不做物理删除，靠读侧过滤兜底；与 msg_c2c/msg_c2g 60s 扫描
            %% 锚同一 PG NOW()。过期行不进 gaps（保留清理语义，seq 空洞合法）。
            "AND (expire_at IS NULL OR expire_at > NOW()) "
            "AND ",
            Visible/binary,
            " ORDER BY conv_seq ASC LIMIT $3"
        >>,
    project_history_query(Conn, Sql, [ConvKey, AfterSeq, Limit, Uid], Floor).

%% 终态失败空洞：staging 已终态（processed_at NOT NULL）、seq 在窗口内、
%% 且该 seq 未被正式表占用（正式表占用的不算空洞）。
terminal_gap_tx(Conn, ConvKey, ChatType, PeerA, PeerB, AfterSeq, SafeHead) ->
    {_F, _S, Params0} = head_scope(ConvKey, ChatType, PeerA, PeerB),
    {FromPh, ToPh} = gap_window_ph(ChatType),
    case
        elib_pg:query(
            Conn,
            <<
                "SELECT conv_seq FROM public.msg_store_staging s WHERE ",
                (staging_scope_sql(ChatType))/binary,
                " AND s.conv_seq > ",
                FromPh/binary,
                " AND s.conv_seq <= ",
                ToPh/binary,
                " AND s.processed_at IS NOT NULL "
                "AND NOT EXISTS (SELECT 1 FROM public.msg_store m "
                "WHERE m.conv_key = $1 AND m.conv_seq = s.conv_seq) "
                "ORDER BY s.conv_seq LIMIT 200"
            >>,
            terminal_gap_params(ChatType, Params0, AfterSeq, SafeHead)
        )
    of
        {ok, Rows} ->
            [{maps:get(<<"conv_seq">>, R), <<"terminal_failure">>} || R <- Rows];
        {error, Reason} ->
            throw({rollback, Reason})
    end.

staging_scope_sql(<<"c2c">>) ->
    <<"s.type='c2c' AND least(s.from_id,s.to_id)=$2 AND greatest(s.from_id,s.to_id)=$3">>;
staging_scope_sql(<<"c2g">>) ->
    <<"s.type='c2g' AND s.to_id=$2">>.

terminal_gap_params(<<"c2c">>, [ConvKey, A, B], AfterSeq, SafeHead) ->
    [ConvKey, A, B, AfterSeq, SafeHead];
terminal_gap_params(<<"c2g">>, [ConvKey, Gid], AfterSeq, SafeHead) ->
    [ConvKey, Gid, AfterSeq, SafeHead].

%% 空洞窗口参数号随 staging 范围占位符数量而定：c2c 范围占 $2/$3 → 窗口
%% $4/$5；c2g 范围只占 $2 → 窗口 $3/$4。R23-A2 修复（c 类真缺陷）：原实现
%% 硬编码 $4/$5，c2g 绑定只有 4 参数 → $3 声明未用、$5 越界，PG 42P18
%% indeterminate_datatype，所有 c2g history 一致快照查询必然回滚。
gap_window_ph(<<"c2c">>) -> {<<"$4">>, <<"$5">>};
gap_window_ph(<<"c2g">>) -> {<<"$3">>, <<"$4">>}.

%%-------------------------------------------------------------------
%% @doc D05/R02：晚到补齐的有界范围补扫。
%%
%% 对已过冲（next_seq 越过晚到低序号）的客户端，在 (AfterSeq, SafeHead]
%% 显式重扫已归档行，按 msg_id 去重。范围跨度受 ?BACKFILL_RANGE_LIMIT
%% 约束；每次只扫描一个窗口，next_seq 是已扫描位置，可跨保留清理空洞续跑。
%% 授权/保留/撤回约束由调用方（conv_key 授权校验 + 行为现存正式行）承担。
%%-------------------------------------------------------------------
-spec backfill(
    binary(),
    integer(),
    pos_integer(),
    binary(),
    integer(),
    integer() | {group_reader, pos_integer(), pos_integer()}
) ->
    {ok, list(map()), non_neg_integer(), boolean()} | {error, term()}.
backfill(ConvKey, AfterSeq, Limit, ChatType, PeerA, PeerB) when
    is_integer(AfterSeq), AfterSeq >= 0, is_integer(Limit), Limit >= 1
->
    with_history_projection(ChatType, PeerA, PeerB, fun(Conn, Floor) ->
        {ok, SafeHead} = safe_head_tx(Conn, ConvKey, ChatType, PeerA, PeerB),
        EndSeq = erlang:min(SafeHead, AfterSeq + ?BACKFILL_RANGE_LIMIT),
        Rows0 = backfill_rows_tx(
            Conn, ConvKey, AfterSeq, EndSeq, Limit + 1, Floor, reader_uid(PeerB)
        ),
        Rows = lists:sublist(Rows0, Limit),
        NextSeq =
            case length(Rows0) > Limit of
                true -> maps:get(<<"conv_seq">>, lists:last(Rows));
                false -> erlang:max(EndSeq, AfterSeq)
            end,
        {ok, Rows, NextSeq, NextSeq < SafeHead}
    end);
backfill(_ConvKey, _AfterSeq, _Limit, _ChatType, _A, _B) ->
    {error, badarg}.

backfill_rows_tx(Conn, ConvKey, AfterSeq, EndSeq, Limit, Floor, Uid) ->
    Visible = msg_s2c_delete_repo:history_visible_sql(<<"msg_store">>, <<"$5">>),
    Sql = <<
        "SELECT msg_id, chat_type, conv_seq, msg_type, from_id, to_id, group_id, "
        "e2ee, sender_did, payload, created_at, server_ts, accepted_at "
        "FROM public.msg_store WHERE conv_key = $1 AND conv_seq > $2 AND conv_seq <= $3 "
        %% D01：同 history_rows_tx——已到期自毁行不返回正文。NextSeq 语义不受
        %% 影响（仍由 SafeHead/EndSeq 钳制，全过滤空批时推进到 EndSeq，不空转）。
        "AND (expire_at IS NULL OR expire_at > NOW()) "
        "AND ",
        Visible/binary,
        " ORDER BY conv_seq ASC LIMIT $4"
    >>,
    project_history_query(Conn, Sql, [ConvKey, AfterSeq, EndSeq, Limit, Uid], Floor).

project_history_query(Conn, Sql, Params, Floor) ->
    case elib_pg:query(Conn, Sql, Params) of
        {ok, Rows} -> msg_history_projection_repo:project_history_rows(Conn, Rows, Floor);
        {error, Reason} -> throw({rollback, Reason})
    end.

with_history_projection(<<"c2g">>, Gid, {group_reader, Uid, MinSeq}, Read) ->
    elib_pg:with_tx(fun(Conn) ->
        case current_group_access(Conn, Uid, Gid) of
            {_Generation, MinSeq} = Access ->
                Result = Read(Conn, MinSeq),
                case current_group_access(Conn, Uid, Gid) of
                    Access -> Result;
                    _ -> {error, permission_denied}
                end;
            _ ->
                {error, permission_denied}
        end
    end);
with_history_projection(_ChatType, _PeerA, _PeerB, Read) ->
    elib_pg:with_tx(fun(Conn) -> Read(Conn, undefined) end).

current_group_access(Conn, Uid, Gid) ->
    try
        context_access_tx(Conn, <<"c2g">>, Uid, Gid, 0)
    catch
        throw:{rollback, permission_denied} -> denied
    end.

group_edit_floor(<<"c2g">>, Floor) ->
    Floor;
group_edit_floor(_ChatType, _Floor) ->
    undefined.

%% @private 构建归档数据，返回 {ok, ConvKey, DataMap} | skip | {error, Reason}
build_archive_data(<<"c2c">>, Row) ->
    FromId = maps:get(<<"from_id">>, Row),
    ToId = maps:get(<<"to_id">>, Row, null),
    MsgId = maps:get(<<"msg_id">>, Row),
    MsgType = maps:get(<<"msg_type">>, Row, <<>>),
    E2EE = maps:get(<<"e2ee">>, Row, null),
    SenderDid = maps:get(<<"sender_did">>, Row, null),
    Payload = maps:get(<<"payload">>, Row),
    CreatedAt = maps:get(<<"created_at">>, Row),
    ServerTs = maps:get(<<"server_ts">>, Row, CreatedAt),
    %% R03/D04：首次接受时间随 staging 行/正式行搬运；旧行缺失为 null（低可信）。
    AcceptedAt = maps:get(<<"accepted_at">>, Row, null),
    ConvKey = conv_key(<<"c2c">>, FromId, ToId),
    Data = #{
        chat_type => <<"c2c">>,
        conv_key => ConvKey,
        msg_id => MsgId,
        msg_type => MsgType,
        from_id => FromId,
        to_id => ToId,
        group_id => null,
        e2ee => E2EE,
        sender_did => SenderDid,
        payload => Payload,
        created_at => CreatedAt,
        server_ts => ServerTs,
        accepted_at => AcceptedAt,
        %% R05-A：自毁绝对期限随行搬运（旧行/无自毁缺失为 null，不伪造）。
        expire_at => maps:get(<<"expire_at">>, Row, null)
    },
    {ok, ConvKey, maps:merge(Data, archive_reply_fields(Row))};
build_archive_data(<<"c2g">>, Row) ->
    case safe_decode_group_id(maps:get(<<"payload">>, Row)) of
        {ok, Gid} -> build_c2g_archive_data(Gid, Row);
        {error, Reason} -> {error, {decode_group_id_failed, Reason}}
    end;
build_archive_data(_OtherType, _Row) ->
    skip.

build_c2g_archive_data(Gid, Row) ->
    FromId = maps:get(<<"from_id">>, Row),
    CreatedAt = maps:get(<<"created_at">>, Row),
    Key = conv_key(<<"c2g">>, FromId, Gid),
    Data = #{
        chat_type => <<"c2g">>,
        conv_key => Key,
        msg_id => maps:get(<<"msg_id">>, Row),
        msg_type => maps:get(<<"msg_type">>, Row, <<>>),
        from_id => FromId,
        to_id => null,
        group_id => Gid,
        e2ee => maps:get(<<"e2ee">>, Row, null),
        sender_did => maps:get(<<"sender_did">>, Row, null),
        payload => maps:get(<<"payload">>, Row),
        created_at => CreatedAt,
        server_ts => maps:get(<<"server_ts">>, Row, CreatedAt),
        accepted_at => maps:get(<<"accepted_at">>, Row, null),
        expire_at => maps:get(<<"expire_at">>, Row, null)
    },
    {ok, Key, maps:merge(Data, archive_reply_fields(Row))}.

archive_reply_fields(#{<<"reply_to_msg_id">> := Id} = Row) when is_binary(Id), Id =/= <<>> ->
    #{
        reply_to_msg_id => Id,
        reply_to_from_id => maps:get(<<"reply_to_from_id">>, Row, null),
        reply_snippet => maps:get(<<"reply_snippet">>, Row, null)
    };
archive_reply_fields(_Row) ->
    #{}.

%% @private 从 payload JSON 解析 group_id
safe_decode_group_id(Payload) ->
    try
        PayloadMap = jsone:decode(Payload, [{object_format, map}]),
        GidEnc = maps:get(<<"to">>, PayloadMap),
        Gid = ec_cnv:to_integer(GidEnc),
        {ok, Gid}
    catch
        _:Reason ->
            {error, Reason}
    end.
