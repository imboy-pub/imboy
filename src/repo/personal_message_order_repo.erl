-module(personal_message_order_repo).
-moduledoc "个人消息持久接受顺序 / durable acceptance order for personal messages".
-export([
    stage_c2c/2,
    stage_c2c_ordered/2, stage_c2c_ordered/3,
    execute_formal/5,
    execute_formal_tx/6,
    materialize_journal_staging/2,
    accepted_sequence/3
]).

%% 分配序号与 staging INSERT 同事务；回滚/重复请求不消耗序号。
%% Sequence allocation and staging INSERT share a transaction; retries consume none.
-spec stage_c2c(binary(), map()) -> {ok, integer()} | {error, term()}.
stage_c2c(Table, Data) ->
    case stage_c2c_ordered(Table, Data) of
        {ok, duplicate, _Seq} -> {error, {unique_violation, maps:get(msg_id, Data)}};
        {ok, Id, _Seq} -> {ok, Id};
        Error -> Error
    end.

%% Same transaction returns the trusted seq; delivery never rereads after ACK.
stage_c2c_ordered(Table, Data) ->
    stage_c2c_ordered(Table, Data, undefined).

stage_c2c_ordered(Table, Data, Reply) ->
    Key = msg_archive_repo:conv_key(<<"c2c">>, maps:get(from_id, Data), maps:get(to_id, Data)),
    case
        forward_attachment_repo:transaction(fun(Conn) -> stage_tx(Conn, Table, Key, Data, Reply) end)
    of
        {rollback, {accepted_duplicate, Seq}} ->
            {ok, duplicate, Seq};
        {rollback, {message_id_collision, OriginalError}} ->
            resolve_collision(Data, OriginalError);
        {rollback, Reason} ->
            {error, Reason};
        {ok, Id, Seq} = Result when is_integer(Id), is_integer(Seq) ->
            ok = forward_attachment_repo:mark_committed(<<"c2c">>, maps:get(msg_id, Data)),
            Result;
        Result ->
            Result
    end.

stage_tx(Conn, Table, Key, Data, Reply) ->
    MsgId = maps:get(msg_id, Data),
    Previous = lock_order(Conn, Key, Data),
    assert_legacy_c2c_owner(Conn, Key),
    case query(Conn, identity_sql(), [MsgId]) of
        [] ->
            Seq = Previous + 1,
            Row = stage_reply(Conn, Data#{conv_seq => Seq}, Reply),
            {Sql, Params} = elib_pg_sql:insert(Table, Row),
            insert_staging(Conn, Sql, Params),
            ok = forward_attachment_repo:accept_tx(
                Conn, <<"c2c">>, MsgId, maps:get(from_id, Data), maps:get(to_id, Data), Seq
            ),
            set_counter(Conn, Key, Seq),
            {ok, maps:get(id, Data), Seq};
        Rows ->
            Seq = existing_sequence(Data, Rows),
            elib_pg:abort({rollback, {accepted_duplicate, Seq}})
    end.

%% Journal cutover and legacy acceptance share the same conversation advisory lock.
%% Once the durable mapping is active, the old PostgreSQL writer must fail closed.
assert_legacy_c2c_owner(Conn, Key) ->
    case
        query(
            Conn,
            <<
                "SELECT cutover_epoch FROM public.msg_journal_c2c_cutover "
                "WHERE partition_key = $1 AND state = 'active' LIMIT 1 FOR SHARE"
            >>,
            [Key]
        )
    of
        [] ->
            ok;
        [#{<<"cutover_epoch">> := Epoch}] ->
            elib_pg:abort({rollback, {journal_owns_c2c_conversation, Epoch}})
    end.

stage_reply(_Conn, Data, undefined) ->
    Data;
stage_reply(Conn, #{from_id := From, to_id := To} = Data, {Id, ExtractSnippet}) ->
    _ = query(Conn, <<"SELECT pg_advisory_xact_lock(hashtextextended($1, 0))">>, [
        <<"c2c_forward_revoke:", Id/binary>>
    ]),
    Sql = <<
        "WITH formal AS MATERIALIZED ("
        "SELECT from_id, to_id, payload, e2ee, expire_at, created_at "
        "FROM public.msg_c2c WHERE msg_id = $1), "
        "pending AS MATERIALIZED ("
        "SELECT from_id, to_id, payload::text, e2ee, expire_at, created_at "
        "FROM public.msg_store_staging WHERE type = 'c2c' AND msg_id = $1 "
        "AND processed_at IS NULL AND conv_seq > 0), "
        "archived AS MATERIALIZED ("
        "SELECT from_id, to_id, payload, e2ee, expire_at, created_at "
        "FROM public.msg_store WHERE chat_type = 'c2c' AND msg_id = $1 AND conv_seq > 0) "
        "SELECT from_id, payload, e2ee FROM ("
        "SELECT formal.*, 0 AS priority FROM formal "
        "UNION ALL SELECT pending.*, 1 FROM pending "
        "UNION ALL SELECT archived.*, 2 FROM archived) AS source "
        "WHERE ((from_id = $2 AND to_id = $3) OR (from_id = $3 AND to_id = $2)) "
        "AND (expire_at IS NULL OR expire_at > clock_timestamp()) "
        "AND NOT EXISTS (SELECT 1 FROM public.c2c_action_receipt AS action "
        "WHERE action.original_msg_id = $1 AND action.action = 'revoke') "
        "ORDER BY priority, created_at DESC LIMIT 1"
    >>,
    case query(Conn, Sql, [Id, From, To]) of
        [#{<<"from_id">> := Author} = Source] ->
            Data#{
                reply_to_msg_id => Id,
                reply_to_from_id => Author,
                reply_snippet => ExtractSnippet(Source)
            };
        [] ->
            elib_pg:abort({rollback, reply_source_not_found})
    end.

%% Conversation -> counter -> msg_id matches the formal dedup trigger's existing namespace.
%% Each transaction accepts one conversation/message; no unordered batch locks.
lock_order(Conn, Key, Data) ->
    _ = query(Conn, <<"SELECT pg_advisory_xact_lock(hashtextextended('c2c_order:' || $1, 0))">>, [
        Key
    ]),
    execute(
        Conn,
        <<
            "INSERT INTO public.msg_store_seq (conv_key, seq) VALUES ($1, 0) "
            "ON CONFLICT (conv_key) DO NOTHING"
        >>,
        [Key]
    ),
    [#{<<"seq">> := Previous}] = query(
        Conn,
        <<"SELECT seq FROM public.msg_store_seq WHERE conv_key = $1 FOR UPDATE">>,
        [Key]
    ),
    _ = query(
        Conn,
        <<"SELECT pg_advisory_xact_lock(hashtextextended('msg_c2c:' || $1, 0))">>,
        [maps:get(msg_id, Data)]
    ),
    observed_head(Conn, Key, Data, Previous).

%% A restore or legacy writer may leave the counter behind accepted copies.
%% Read their maximum under the counter lock; never infer order from IDs/times.
observed_head(Conn, Key, Data, Previous) ->
    From = maps:get(from_id, Data),
    To = maps:get(to_id, Data),
    [#{<<"seq">> := Seq}] = query(
        Conn,
        <<
            "SELECT greatest($2::bigint, coalesce((SELECT max(conv_seq) FROM public.msg_store "
            "WHERE chat_type='c2c' AND conv_key=$1),0), "
            "coalesce((SELECT max(conv_seq) FROM public.msg_store_staging WHERE type='c2c' "
            "AND least(from_id,to_id)=$3 AND greatest(from_id,to_id)=$4),0), "
            "coalesce((SELECT max(conv_seq) FROM public.msg_c2c "
            "WHERE least(from_id,to_id)=$3 AND greatest(from_id,to_id)=$4),0)) AS seq"
        >>,
        [Key, Previous, min(From, To), max(From, To)]
    ),
    Seq.

set_counter(Conn, Key, Seq) ->
    execute(Conn, <<"UPDATE public.msg_store_seq SET seq = $2 WHERE conv_key = $1">>, [Key, Seq]).

%% SQL's final parameter is the server sequence, never an E2EE JSON field.
execute_formal(From, To, MsgId, Sql, Params) ->
    Data = #{from_id => From, to_id => To, msg_id => MsgId},
    Key = msg_archive_repo:conv_key(<<"c2c">>, From, To),
    case elib_pg:with_tx(fun(Conn) -> formal_tx(Conn, Key, Data, Sql, Params) end) of
        {rollback, formal_no_insert} -> {ok, 0};
        {rollback, Reason} -> {error, Reason};
        Result -> Result
    end.

%% Caller owns this transaction, including enterprise origin and audit writes.
%% Throws rollback on failure; never starts or commits a nested transaction.
execute_formal_tx(Conn, From, To, MsgId, Sql, Params) ->
    Key = msg_archive_repo:conv_key(<<"c2c">>, From, To),
    formal_tx(Conn, Key, #{from_id => From, to_id => To, msg_id => MsgId}, Sql, Params).

formal_tx(Conn, Key, Data, Sql, Params) ->
    Previous = lock_order(Conn, Key, Data),
    assert_legacy_c2c_owner(Conn, Key),
    Seq =
        case query(Conn, identity_sql(), [maps:get(msg_id, Data)]) of
            [] -> Previous + 1;
            Rows -> existing_sequence(Data, Rows)
        end,
    case elib_pg:execute(Conn, Sql, Params ++ [Seq]) of
        {ok, 0} ->
            elib_pg:abort({rollback, formal_no_insert});
        {ok, Count} ->
            set_counter(Conn, Key, max(Previous, Seq)),
            {ok, Count};
        {error, Reason} ->
            elib_pg:abort({rollback, Reason})
    end.

%% A cutover fences *new* direct PG writes. The staging worker can still copy
%% an already accepted row to the delivery table. Read every message field from
%% the locked database row; the claim supplies only identity and lease proof.
materialize_journal_staging(
    #{
        <<"type">> := <<"c2c">>,
        <<"id">> := Id,
        <<"msg_id">> := MsgId,
        <<"from_id">> := From,
        <<"to_id">> := To,
        <<"conv_seq">> := Seq,
        <<"lease_token">> := Token
    },
    Epoch
) when is_integer(Seq), Seq > 0, is_binary(Token) ->
    Key = msg_archive_repo:conv_key(<<"c2c">>, From, To),
    Identity = #{from_id => From, to_id => To, msg_id => MsgId},
    case
        elib_pg:with_tx(fun(Conn) ->
            Head = lock_order(Conn, Key, Identity),
            Owner = query(
                Conn,
                <<
                    "SELECT cutover_epoch FROM public.msg_journal_c2c_cutover "
                    "WHERE partition_key=$1 AND state='active' FOR SHARE"
                >>,
                [Key]
            ),
            case Owner of
                [#{<<"cutover_epoch">> := Epoch}] -> ok;
                _ -> elib_pg:abort({rollback, cutover_owner_changed})
            end,
            Claim = query(
                Conn,
                <<
                    "SELECT conv_seq FROM public.msg_store_staging "
                    "WHERE id=$1 AND type='c2c' AND msg_id=$2 AND from_id=$3 AND to_id=$4 "
                    "AND processed_at IS NULL AND available_at=$5::text::timestamptz "
                    "FOR UPDATE"
                >>,
                [Id, MsgId, From, To, Token]
            ),
            case Claim of
                [#{<<"conv_seq">> := Seq}] -> ok;
                _ -> elib_pg:abort({rollback, {stale_lease, <<"c2c">>, MsgId}})
            end,
            %% Check all accepted copies before writing. Never allocate a sequence here.
            Seq = existing_sequence(Identity, query(Conn, identity_sql(), [MsgId])),
            materialize_claimed_row(Conn, Id),
            set_counter(Conn, Key, max(Head, Seq)),
            ok
        end)
    of
        {rollback, Reason} -> {error, Reason};
        Result -> Result
    end;
materialize_journal_staging(#{<<"msg_id">> := MsgId}, _Epoch) ->
    {error, {stale_lease, <<"c2c">>, MsgId}}.

materialize_claimed_row(Conn, StagingId) ->
    Sql = <<
        "INSERT INTO public.msg_c2c AS m "
        "(id,from_id,to_id,msg_id,msg_type,e2ee,payload,server_ts,created_at,"
        "sender_did,accepted_at,expire_at,reply_to_msg_id,reply_to_from_id,reply_snippet,conv_seq,"
        "conversation_kind,conversation_id) "
        "SELECT CASE WHEN EXISTS (SELECT 1 FROM public.enterprise_message_origin o"
        " WHERE o.conversation_kind='direct' AND o.msg_id=s.msg_id AND o.msg_row_id=s.id)"
        " THEN s.id ELSE $1 END,from_id,to_id,msg_id,msg_type,e2ee,"
        "CASE WHEN jsonb_typeof(payload)='string' THEN payload #>> '{}' ELSE payload::text END,"
        "server_ts,created_at,nullif(sender_did,''),accepted_at,expire_at,reply_to_msg_id,"
        "reply_to_from_id,reply_snippet,conv_seq,conversation_kind,conversation_id "
        "FROM public.msg_store_staging s WHERE s.id=$2 "
        %% Preserve the existing reply writer's repair of partial legacy
        %% copies. First acceptance, ciphertext and nonempty bindings stay put.
        "ON CONFLICT (msg_id,created_at) DO UPDATE SET "
        "reply_to_msg_id=coalesce(m.reply_to_msg_id,EXCLUDED.reply_to_msg_id),"
        "reply_to_from_id=CASE WHEN m.reply_to_msg_id IS NULL "
        "THEN EXCLUDED.reply_to_from_id ELSE m.reply_to_from_id END,"
        "reply_snippet=CASE WHEN m.reply_to_msg_id IS NULL THEN EXCLUDED.reply_snippet ELSE m.reply_snippet END,"
        "sender_did=coalesce(m.sender_did,EXCLUDED.sender_did) "
        "WHERE EXCLUDED.reply_to_msg_id IS NOT NULL AND "
        "(m.reply_to_msg_id IS NULL OR (m.sender_did IS NULL AND EXCLUDED.sender_did IS NOT NULL))"
    >>,
    case elib_pg:execute(Conn, Sql, [elib_tsid:generate(msg_c2c), StagingId]) of
        {ok, 1} ->
            ok;
        {ok, 0} ->
            %% Both ON CONFLICT and the cross-timestamp trigger can skip an insert.
            %% Only report success when the accepted formal copy actually exists.
            case
                query(
                    Conn,
                    <<
                        "SELECT 1 FROM public.msg_c2c m JOIN public.msg_store_staging s "
                        "ON (m.msg_id,m.from_id,m.to_id,m.conv_seq) = "
                        "(s.msg_id,s.from_id,s.to_id,s.conv_seq) WHERE s.id=$1 "
                        "AND (m.id=s.id OR NOT EXISTS (SELECT 1 FROM public.enterprise_message_origin o "
                        "WHERE o.conversation_kind='direct' AND o.msg_id=s.msg_id AND o.msg_row_id=s.id))"
                    >>,
                    [StagingId]
                )
            of
                [_] -> ok;
                _ -> elib_pg:abort({rollback, msg_id_conflict})
            end;
        {error, Reason} ->
            elib_pg:abort({rollback, Reason})
    end.

%% Read-only compatibility for a worker's pre-migration claimed NULL copy.
accepted_sequence(From, To, MsgId) ->
    Data = #{from_id => From, to_id => To, msg_id => MsgId},
    case elib_pg:query(identity_sql(), [MsgId]) of
        {ok, Rows} ->
            try
                {ok, existing_sequence(Data, Rows)}
            catch
                throw:{rollback, Reason} -> {error, Reason}
            end;
        {error, Reason} ->
            {error, Reason}
    end.

existing_sequence(Data, Rows) ->
    case identity_result(Data, Rows) of
        {error, msg_id_conflict} -> elib_pg:abort({rollback, msg_id_conflict});
        _ -> ok
    end,
    Seqs = lists:usort([
        maps:get(<<"conv_seq">>, R, null)
     || R <- Rows,
        maps:get(<<"conv_seq">>, R, null) =/= null
    ]),
    case Seqs of
        [Seq] when is_integer(Seq), Seq > 0 -> Seq;
        [] -> elib_pg:abort({rollback, c2c_sequence_missing});
        _ -> elib_pg:abort({rollback, c2c_sequence_conflict})
    end.

%% 23505 等待获胜事务提交后才返回；先回滚，再读取其权威 from/to。
%% PG reports the unique collision after the winner commits; resolve only after rollback.
resolve_collision(Data, OriginalError) ->
    case elib_pg:query(identity_sql(), [maps:get(msg_id, Data)]) of
        {ok, []} ->
            {error, OriginalError};
        {ok, Rows} ->
            try
                {ok, duplicate, existing_sequence(Data, Rows)}
            catch
                throw:{rollback, Reason} -> {error, Reason}
            end;
        {error, Reason} ->
            {error, Reason}
    end.

identity_result(Data, Rows) ->
    From = maps:get(from_id, Data),
    To = maps:get(to_id, Data),
    case
        lists:all(
            fun(Row) ->
                maps:get(<<"from_id">>, Row) =:= From andalso maps:get(<<"to_id">>, Row) =:= To
            end,
            Rows
        )
    of
        true -> {error, {unique_violation, maps:get(msg_id, Data)}};
        false -> {error, msg_id_conflict}
    end.

identity_sql() ->
    <<
        "SELECT from_id, to_id, conv_seq FROM public.msg_store_staging WHERE type = 'c2c' AND msg_id = $1 "
        "UNION ALL SELECT from_id, to_id, conv_seq FROM public.msg_c2c WHERE msg_id = $1 "
        "UNION ALL SELECT from_id, to_id, conv_seq FROM public.msg_store WHERE chat_type = 'c2c' AND msg_id = $1"
    >>.

insert_staging(Conn, Sql, Params) ->
    case elib_pg:execute(Conn, Sql, Params) of
        {ok, _} ->
            ok;
        {error, {error, _, <<"23505">>, unique_violation, _, Extra} = Reason} ->
            case proplists:get_value(constraint_name, Extra) of
                <<"msg_store_staging_type_msg_id_key">> ->
                    elib_pg:abort({rollback, {message_id_collision, Reason}});
                _ ->
                    elib_pg:abort({rollback, Reason})
            end;
        {error, Reason} ->
            elib_pg:abort({rollback, Reason})
    end.

query(Conn, Sql, Params) ->
    case elib_pg:query(Conn, Sql, Params) of
        {ok, Rows} -> Rows;
        {error, Reason} -> elib_pg:abort({rollback, Reason})
    end.

execute(Conn, Sql, Params) ->
    case elib_pg:execute(Conn, Sql, Params) of
        {ok, _} -> ok;
        {error, Reason} -> elib_pg:abort({rollback, Reason})
    end.
