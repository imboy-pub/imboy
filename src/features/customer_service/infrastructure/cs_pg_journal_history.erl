-module(cs_pg_journal_history).
-moduledoc "Read an exact projected WAL interval without changing canonical history.".
-export([read/6]).

%% Scope and partition must come from an already authorized Journal command.
-spec read(
    {pos_integer(), pos_integer(), pos_integer()},
    pos_integer(),
    binary(),
    pos_integer(),
    pos_integer(),
    integer()
) -> {ok, [map()]} | {error, term()}.
read(
    {Org, Workspace, Conversation},
    Session,
    <<"fenced:", _:64/binary>> = Partition,
    First,
    Last,
    Deadline
) when
    is_integer(First),
    First > 0,
    is_integer(Last),
    Last >= First,
    Last - First < 64
->
    Consumer = application:get_env(imboy, projector_consumer_id, <<"postgres-projector-v1">>),
    Params = [Org, Workspace, Conversation, Session, Partition, First, Last, Consumer],
    case bounded_query(Params, Deadline) of
        {ok, Rows} -> validate(Rows, First, Last);
        {error, _} -> {error, cs_pg_history_unavailable}
    end;
read(_, _, _, _, _, _) ->
    {error, invalid_cs_history_range}.

bounded_query(Params, Deadline) ->
    Remaining = imboy_dependency_guard:remaining_ms(Deadline),
    case elib_pg_deadline:checkout(pgsql, min(Remaining, 500), Deadline) of
        {ok, Conn, Lease} -> query_with_lease(Conn, Lease, Params);
        {error, _} = Error -> Error
    end.

query_with_lease(Conn, Lease, Params) ->
    try elib_pg_deadline:run(Lease, fun() -> elib_pg:query(Conn, sql(), Params) end) of
        {ok, _} = Result ->
            case elib_pg_deadline:finish(Lease, reusable) of
                ok -> Result;
                _ -> {error, cs_pg_history_timeout}
            end;
        {error, _} = Error ->
            _ = elib_pg_deadline:finish(Lease, discard),
            Error
    catch
        _:_ ->
            _ = elib_pg_deadline:finish(Lease, discard),
            {error, cs_pg_history_unavailable}
    end.

sql() ->
    %% Check progress and return positions/messages within one MVCC statement.
    %% Never fetch ciphertext for a hidden or expired row.
    <<
        "WITH page AS (SELECT generate_series($6::bigint,$7::bigint) AS seq),"
        " progress AS (SELECT COALESCE((SELECT last_partition_seq"
        " FROM public.msg_journal_projector_checkpoint WHERE consumer_id=$8 AND partition_key=$5),0) AS seq),"
        " history AS (SELECT q.seq,p.message_id,p.journal_event_id,m.sender_type,m.sender_contact_id,"
        " m.sender_business_identity_id,m.actor_user_id,m.client_msg_id,m.key_version,m.aad_hash,"
        " floor(extract(epoch FROM m.created_at))::bigint AS created_at,"
        " CASE WHEN progress.seq<$7 THEN 'projection_lag'"
        " WHEN p.message_id IS NULL THEN 'mapping_missing'"
        " WHEN m.id IS NULL THEN 'message_missing'"
        " WHEN m.visibility='hidden' THEN 'hidden'"
        " WHEN m.visibility IS DISTINCT FROM 'visible' OR m.retain_until IS NULL THEN 'message_missing'"
        " WHEN m.retain_until<=statement_timestamp() THEN 'expired'"
        " WHEN EXISTS (SELECT 1 FROM public.enterprise_asset a"
        " WHERE (a.organization_id,a.workspace_id,a.message_id)=($1,$2,m.id) AND a.status='active')"
        " THEN 'unsupported_assets' ELSE 'visible' END AS status,"
        " m.body_cipher"
        " FROM page q CROSS JOIN progress"
        " LEFT JOIN public.cs_journal_message_position p"
        " ON (p.organization_id,p.workspace_id,p.conversation_id,p.session_id,p.partition_key,p.partition_seq)"
        " = ($1,$2,$3,$4,$5,q.seq)"
        " LEFT JOIN public.enterprise_message m"
        " ON (m.organization_id,m.workspace_id,m.conversation_id,m.id)=($1,$2,$3,p.message_id))"
        " SELECT seq,message_id,journal_event_id,status,sender_type,sender_contact_id,sender_business_identity_id,"
        " actor_user_id,client_msg_id,key_version,aad_hash,created_at,"
        " CASE WHEN status='visible' THEN body_cipher END AS body_cipher"
        " FROM history ORDER BY seq"
    >>.

validate([], Next, Last) when Next =:= Last + 1 -> {ok, []};
validate([#{<<"seq">> := Seq, <<"status">> := Status} = Row | Rest], Seq, Last) when Seq =< Last ->
    case Status of
        <<"projection_lag">> ->
            {error, cs_pg_history_projection_lag};
        <<"mapping_missing">> ->
            {error, {cs_pg_history_mapping_missing, Seq}};
        <<"message_missing">> ->
            {error, {cs_pg_history_message_missing, Seq}};
        <<"unsupported_assets">> ->
            {error, {cs_pg_history_unsupported_assets, Seq}};
        _ when Status =:= <<"visible">>; Status =:= <<"hidden">>; Status =:= <<"expired">> ->
            case validate(Rest, Seq + 1, Last) of
                {ok, Rows} -> {ok, [Row | Rows]};
                {error, _} = Error -> Error
            end;
        _ ->
            {error, {cs_pg_history_invalid_row, Seq}}
    end;
validate(_, Next, _) ->
    {error, {cs_pg_history_invalid_row, Next}}.
