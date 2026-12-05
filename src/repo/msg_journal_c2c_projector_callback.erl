-module(msg_journal_c2c_projector_callback).
-moduledoc """
C2C Journal projection callback.

All staging writes and the PG-side contiguous checkpoint are committed in one
PostgreSQL transaction. The Journal checkpoint is advanced by msg_journal_projector
only after this callback returns ok.
""".
-export([project_batch/3]).

-spec project_batch(binary(), binary(), [map()]) -> ok | {error, term()}.
project_batch(ConsumerId, Partition, Events) when
    is_binary(ConsumerId),
    byte_size(ConsumerId) > 0,
    is_binary(Partition),
    byte_size(Partition) > 0,
    is_list(Events),
    Events =/= []
->
    Deadline = erlang:monotonic_time(millisecond) + msg_journal_projector:timeout_ms(),
    tx_result(
        elib_pg:with_tx(fun(Conn) ->
            set_batch_deadline(Conn, Deadline - erlang:monotonic_time(millisecond)),
            ensure_checkpoint(Conn, ConsumerId, Partition),
            LastCommitted = lock_checkpoint(Conn, ConsumerId, Partition),
            {LastProjected, _Mapping} = project_events(
                Conn, Partition, Events, LastCommitted, undefined
            ),
            update_checkpoint(Conn, ConsumerId, Partition, LastProjected),
            ok
        end)
    );
project_batch(_ConsumerId, _Partition, []) ->
    ok;
project_batch(_, _, _) ->
    {error, invalid_projector_batch}.

%% A lock waiter can normally roll back on the same pool member. PostgreSQL's
%% transaction timeout also bounds a whole batch of otherwise short statements.
%% Both settings are transaction-local and preserve stricter database settings.
set_batch_deadline(_Conn, Remaining) when Remaining =< 0 ->
    elib_pg:abort({rollback, projector_deadline_exceeded});
set_batch_deadline(Conn, Remaining) ->
    Timeout = min(Remaining, 2147483647),
    LockTimeout = max(1, Timeout div 2),
    Sql = <<
        "SELECT set_config(name,least(nullif(setting::integer,0),ms)::text,true) "
        "FROM pg_catalog.pg_settings JOIN (VALUES ('transaction_timeout',$1::integer),"
        "('lock_timeout',$2::integer)) AS limits(name,ms) USING (name)"
    >>,
    case query(Conn, Sql, [Timeout, LockTimeout]) of
        [_, _] -> ok;
        _ -> elib_pg:abort({rollback, projector_timeouts_unavailable})
    end.

ensure_checkpoint(Conn, Consumer, Partition) ->
    Sql =
        <<"INSERT INTO public.msg_journal_projector_checkpoint ",
            "(consumer_id,partition_key,last_partition_seq) VALUES ($1,$2,0) ",
            "ON CONFLICT (consumer_id,partition_key) DO NOTHING">>,
    execute(Conn, Sql, [Consumer, Partition]).

lock_checkpoint(Conn, Consumer, Partition) ->
    Sql =
        <<"SELECT last_partition_seq FROM public.msg_journal_projector_checkpoint ",
            "WHERE consumer_id=$1 AND partition_key=$2 FOR UPDATE">>,
    case query(Conn, Sql, [Consumer, Partition]) of
        [#{<<"last_partition_seq">> := Seq}] when is_integer(Seq), Seq >= 0 -> Seq;
        Other -> elib_pg:abort({rollback, {invalid_projector_checkpoint, Other}})
    end.

project_events(_Conn, _Partition, [], LastSeq, Mapping) ->
    {LastSeq, Mapping};
project_events(Conn, Partition, [Event | Rest], LastSeq, Mapping0) when is_map(Event) ->
    EventPartition = maps:get(partition_key, Event, undefined),
    JournalSeq = maps:get(partition_seq, Event, undefined),
    case EventPartition =:= Partition andalso is_integer(JournalSeq) andalso JournalSeq > 0 of
        false -> elib_pg:abort({rollback, invalid_journal_event_position});
        true -> ok
    end,
    case msg_journal_c2c_event:decode(maps:get(payload, Event, undefined)) of
        {ok, Payload} ->
            case
                msg_archive_repo:conv_key(
                    <<"c2c">>,
                    maps:get(<<"from_id">>, Payload),
                    maps:get(<<"to_id">>, Payload)
                )
            of
                Partition -> ok;
                _ -> elib_pg:abort({rollback, c2c_event_conversation_mismatch})
            end,
            Mapping =
                case Mapping0 of
                    undefined -> load_active_mapping(Conn, Partition);
                    Existing -> Existing
                end,
            ConvStart = maps:get(<<"conv_start_seq">>, Mapping),
            JournalStart = maps:get(<<"journal_start_seq">>, Mapping),
            {ok, ConvSeq} =
                case
                    msg_journal_c2c_sequence:map(
                        JournalSeq, JournalStart, ConvStart
                    )
                of
                    {ok, Value} -> {ok, Value};
                    {error, Reason} -> elib_pg:abort({rollback, Reason})
                end,
            case JournalSeq =< LastSeq of
                true ->
                    verify_existing_projection(Conn, Payload, ConvSeq),
                    project_events(Conn, Partition, Rest, LastSeq, Mapping);
                false when JournalSeq =:= LastSeq + 1 ->
                    project_one(Conn, Payload, ConvSeq),
                    project_events(Conn, Partition, Rest, JournalSeq, Mapping);
                false ->
                    elib_pg:abort({rollback, {pg_projector_sequence_gap, LastSeq, JournalSeq}})
            end;
        {error, Reason} ->
            elib_pg:abort({rollback, {invalid_c2c_event_payload, Reason}})
    end;
project_events(_Conn, _Partition, [_ | _], _LastSeq, _Mapping) ->
    elib_pg:abort({rollback, invalid_journal_event}).

load_active_mapping(Conn, Partition) ->
    Sql =
        <<"SELECT journal_start_seq,conv_start_seq,cutover_epoch ",
            "FROM public.msg_journal_c2c_cutover ",
            "WHERE partition_key=$1 AND state='active' FOR SHARE">>,
    case query(Conn, Sql, [Partition]) of
        [
            #{
                <<"journal_start_seq">> := JStart,
                <<"conv_start_seq">> := CStart,
                <<"cutover_epoch">> := Epoch
            }
        ] when
            is_integer(JStart),
            JStart > 0,
            is_integer(CStart),
            CStart > 0,
            is_integer(Epoch),
            Epoch > 0
        ->
            #{
                <<"journal_start_seq">> => JStart,
                <<"conv_start_seq">> => CStart,
                <<"cutover_epoch">> => Epoch
            };
        [] ->
            elib_pg:abort({rollback, no_active_cutover});
        Other ->
            elib_pg:abort({rollback, {invalid_active_cutover, Other}})
    end.

project_one(Conn, Payload, ConvSeq) ->
    MsgId = maps:get(<<"msg_id">>, Payload),
    case find_existing(Conn, MsgId) of
        [] ->
            insert_staging(Conn, Payload, ConvSeq);
        Rows ->
            %% An existing formal/archive row cannot prove the submitted action.
            %% Before this sequence has a PG checkpoint, require staging evidence.
            case lists:any(fun(Row) -> maps:get(<<"is_staging">>, Row) end, Rows) of
                true -> verify_identity_rows(Rows, Payload, ConvSeq);
                false -> elib_pg:abort({rollback, {c2c_projection_identity_unproven, MsgId}})
            end
    end.

verify_existing_projection(Conn, Payload, ConvSeq) ->
    MsgId = maps:get(<<"msg_id">>, Payload),
    case find_existing(Conn, MsgId) of
        [] -> elib_pg:abort({rollback, {pg_checkpoint_ahead_of_projection, MsgId, ConvSeq}});
        Rows -> verify_identity_rows(Rows, Payload, ConvSeq)
    end.

find_existing(Conn, MsgId) ->
    Sql =
        <<"SELECT true AS is_staging,from_id,to_id,conv_seq,msg_type,action,payload::text AS payload,",
            "e2ee::text AS e2ee,sender_did FROM public.msg_store_staging ",
            "WHERE type='c2c' AND msg_id=$1 ",
            "UNION ALL SELECT false,from_id,to_id,conv_seq,msg_type,NULL::varchar,payload::text AS payload,",
            "e2ee::text AS e2ee,sender_did FROM public.msg_c2c WHERE msg_id=$1 ",
            "UNION ALL SELECT false,from_id,to_id,conv_seq,msg_type,NULL::varchar,payload::text AS payload,",
            "e2ee::text AS e2ee,sender_did FROM public.msg_store ",
            "WHERE chat_type='c2c' AND msg_id=$1">>,
    query(Conn, Sql, [MsgId]).

verify_identity_rows(Rows, Payload, ConvSeq) ->
    %% G-3（M06-B 修复）：期望侧必须先过 jsonb_value —— 与 insert_staging 的
    %% 存储归一化同形（JSON 数字形密文如 <<"1e00">> 入库为 JSON 字符串），
    %% 再 json_term 回读比对。此前期望侧直接 json_term 二次解析，<<"1e00">>
    %% 被解析为数字 1.0，与存储的不透明字符串形态失配 → 误报
    %% c2c_projection_identity_conflict（worker_pg 套件预存失败实证）。
    ExpectedPayload = json_term(jsonb_value(maps:get(<<"payload_json">>, Payload))),
    ExpectedE2EE = json_term(jsonb_value(maps:get(<<"e2ee">>, Payload, null))),
    ExpectedFrom = maps:get(<<"from_id">>, Payload),
    ExpectedTo = maps:get(<<"to_id">>, Payload),
    ExpectedType = maps:get(<<"msg_type">>, Payload),
    ExpectedAction = maps:get(<<"action">>, Payload),
    ExpectedDid = maps:get(<<"sender_did">>, Payload, <<>>),
    Matches = lists:all(
        fun(Row) ->
            maps:get(<<"from_id">>, Row) =:= ExpectedFrom andalso
                maps:get(<<"to_id">>, Row) =:= ExpectedTo andalso
                maps:get(<<"conv_seq">>, Row) =:= ConvSeq andalso
                maps:get(<<"msg_type">>, Row) =:= ExpectedType andalso
                (not maps:get(<<"is_staging">>, Row) orelse
                    maps:get(<<"action">>, Row) =:= ExpectedAction) andalso
                json_term(maps:get(<<"payload">>, Row)) =:= ExpectedPayload andalso
                json_term(maps:get(<<"e2ee">>, Row, null)) =:= ExpectedE2EE andalso
                normalize_did(maps:get(<<"sender_did">>, Row, null)) =:= ExpectedDid
        end,
        Rows
    ),
    case Matches of
        true -> ok;
        false -> elib_pg:abort({rollback, {c2c_projection_identity_conflict, Rows}})
    end.

normalize_did(null) -> <<>>;
normalize_did(Did) -> Did.

json_term(null) ->
    null;
json_term(Value) when is_map(Value) -> Value;
json_term(Value) when is_binary(Value) ->
    try
        jsone:decode(Value, [{object_format, map}])
        %% Formal rows store opaque ciphertext as raw text.
    catch
        error:_ -> Value
    end;
json_term(Value) ->
    Value.

insert_staging(Conn, Payload, ConvSeq) ->
    From = maps:get(<<"from_id">>, Payload),
    To = maps:get(<<"to_id">>, Payload),
    MsgId = maps:get(<<"msg_id">>, Payload),
    Row0 = #{
        id => elib_tsid:generate(msg_store),
        type => <<"c2c">>,
        msg_id => MsgId,
        msg_type => maps:get(<<"msg_type">>, Payload),
        action => maps:get(<<"action">>, Payload),
        e2ee => jsonb_value(maps:get(<<"e2ee">>, Payload, null)),
        payload => jsonb_value(maps:get(<<"payload_json">>, Payload)),
        from_id => From,
        to_id => To,
        created_at => maps:get(<<"created_at">>, Payload),
        server_ts => maps:get(<<"server_ts">>, Payload),
        accepted_at => maps:get(<<"accepted_at">>, Payload),
        retry_count => 0,
        conv_seq => ConvSeq
    },
    Row1 = optional_row_field(<<"sender_did">>, sender_did, Payload, Row0),
    Row2 = optional_row_field(<<"expire_at">>, expire_at, Payload, Row1),
    Row3 = optional_row_field(<<"reply_to_msg_id">>, reply_to_msg_id, Payload, Row2),
    Row4 = optional_row_field(<<"reply_to_from_id">>, reply_to_from_id, Payload, Row3),
    Row = optional_row_field(<<"reply_snippet">>, reply_snippet, Payload, Row4),
    {Sql, Params} = elib_pg_sql:insert(<<"public.msg_store_staging">>, Row),
    case elib_pg:execute(Conn, Sql, Params) of
        {ok, _} -> ok;
        {error, Reason} -> elib_pg:abort({rollback, {c2c_staging_projection_failed, Reason}})
    end.

optional_row_field(JsonKey, RowKey, Payload, Row) ->
    case maps:get(JsonKey, Payload, null) of
        null -> Row;
        Value -> Row#{RowKey => Value}
    end.

jsonb_value(null) ->
    null;
jsonb_value(Value) when is_map(Value) -> jsone:encode(Value, [native_utf8]);
jsonb_value(Value) when is_binary(Value) ->
    try jsone:decode(Value, [{object_format, map}]) of
        Decoded when is_map(Decoded); is_list(Decoded); is_binary(Decoded) ->
            Value;
        null ->
            Value;
        true ->
            Value;
        false ->
            Value;
        _NumberOrScalar ->
            %% A ciphertext such as <<"1e00">> is valid JSON numeric syntax.
            %% Store it as a JSON string so jsonb does not normalize its bytes.
            jsone:encode(Value, [native_utf8])
    catch
        _:_ -> jsone:encode(Value, [native_utf8])
    end.

update_checkpoint(Conn, Consumer, Partition, LastSeq) ->
    Sql =
        <<"UPDATE public.msg_journal_projector_checkpoint ",
            "SET last_partition_seq=$3,updated_at=clock_timestamp() ",
            "WHERE consumer_id=$1 AND partition_key=$2 AND last_partition_seq <= $3">>,
    case elib_pg:execute(Conn, Sql, [Consumer, Partition, LastSeq]) of
        {ok, 1} -> ok;
        {ok, 0} -> elib_pg:abort({rollback, projector_checkpoint_not_advanced});
        {ok, Count} -> elib_pg:abort({rollback, {unexpected_projector_checkpoint_update, Count}});
        {error, Reason} -> elib_pg:abort({rollback, Reason})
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

tx_result(ok) -> ok;
tx_result({rollback, Reason}) -> {error, Reason};
tx_result({error, Reason}) -> {error, Reason};
tx_result(Other) -> {error, {unexpected_projector_transaction_result, Other}}.
