-module(c2c_action_feed_repo).

-export([page/3]).

-spec page(pos_integer(), non_neg_integer(), pos_integer()) ->
    {ok, [{pos_integer(), map() | null}], non_neg_integer(), boolean()} | {error, term()}.
page(Account, After, Limit) ->
    case
        elib_pg:with_tx(
            fun(Conn) -> page_tx(Conn, Account, After, Limit) end,
            [{reraise, false}, {begin_opts, <<"ISOLATION LEVEL REPEATABLE READ READ ONLY">>}]
        )
    of
        {rollback, {rollback, Reason}} -> {error, Reason};
        {rollback, Reason} -> {error, Reason};
        Result -> Result
    end.

page_tx(Conn, Account, After, Limit) ->
    Rows = query(Conn, page_sql(), [Account, After, Limit + 1]),
    %% The SQL query already applies participant scope and resolves one authoritative
    %% message copy. Keep pagination projection local; do not call an absent receipt
    %% repository helper or perform a second visibility query.
    PageRows = lists:sublist(Rows, Limit),
    Actions = [{maps:get(<<"action_seq">>, Row), action_message(Row)} || Row <- PageRows],
    Next =
        case Actions of
            [] -> After;
            _ -> element(1, lists:last(Actions))
        end,
    {ok, Actions, Next, length(Rows) > Limit}.

%% History action rows keep the internal atom marker used by
%% messaging_logic:encode_history_msg/2 and the action-feed read contract.
action_message(#{<<"history_action">> := <<"edit">>, <<"conv_seq">> := Seq} = Row) when
    is_integer(Seq), Seq > 0
->
    history_action_row(Row, edit, <<"edit">>);
action_message(#{<<"history_action">> := <<"revoke">>, <<"conv_seq">> := Seq} = Row) when
    is_integer(Seq), Seq > 0
->
    history_action_row(Row, revoke, <<"revoke">>);
action_message(#{history_action := Action, <<"conv_seq">> := Seq} = Row) when
    (Action =:= edit orelse Action =:= revoke), is_integer(Seq), Seq > 0
->
    maps:remove(<<"action_seq">>, Row);
action_message(_Row) ->
    null.

history_action_row(Row, ActionAtom, _ActionBin) ->
    Base = maps:remove(<<"action_seq">>, maps:remove(<<"history_action">>, Row)),
    Base#{history_action => ActionAtom}.

page_sql() ->
    <<
        "WITH page AS MATERIALIZED ("
        "SELECT account_uid,action_seq,request_id FROM public.c2c_action_feed "
        "WHERE account_uid=$1 AND action_seq>$2 ORDER BY action_seq LIMIT $3) "
        "SELECT page.action_seq,a.action AS history_action,m.msg_id,m.chat_type,"
        "m.conv_seq,m.msg_type,m.from_id,m.to_id, "
        "NULL::bigint AS group_id,m.e2ee,m.sender_did,m.payload,m.created_at,m.server_ts,m.accepted_at "
        "FROM page JOIN public.c2c_action_receipt a ON a.request_id=page.request_id "
        "AND (a.actor_uid=page.account_uid OR a.peer_uid=page.account_uid) "
        "LEFT JOIN LATERAL (SELECT * FROM ("
        "SELECT raw.*, count(*) OVER(PARTITION BY priority) AS source_count FROM (",
        (target_sql())/binary,
        ") raw ORDER BY priority LIMIT 1) chosen "
        "WHERE source_count=1 AND (expire_at IS NULL OR expire_at > statement_timestamp())) m ON true "
        "ORDER BY page.action_seq"
    >>.

%% Before the worker archives an original, its accepted sequence and matching
%% scoped delivery/staging row are authoritative. Do not consume the action as
%% an empty event simply because the archive worker has not run yet.
target_sql() ->
    <<
        "SELECT msg_id,chat_type,conv_seq,msg_type,from_id,to_id,e2ee,sender_did,"
        "payload,created_at,server_ts,accepted_at,expire_at,0 AS priority FROM public.msg_store "
        "WHERE chat_type='c2c' AND msg_id=a.original_msg_id "
        "AND conv_key='c2c:' || least(a.actor_uid,a.peer_uid)::text || ':' || greatest(a.actor_uid,a.peer_uid)::text "
        "AND from_id=a.actor_uid AND to_id=a.peer_uid AND conv_seq>0 "
        "AND conversation_kind IS NULL "
        "UNION ALL SELECT msg_id,'c2c',conv_seq,msg_type,from_id,to_id,e2ee,sender_did,"
        "payload,created_at,server_ts,accepted_at,expire_at,1 FROM public.msg_c2c "
        "WHERE msg_id=a.original_msg_id AND from_id=a.actor_uid AND to_id=a.peer_uid AND conv_seq>0 "
        "AND conversation_kind IS NULL "
        "UNION ALL SELECT msg_id,'c2c',conv_seq,msg_type,from_id,to_id,e2ee,sender_did,"
        "payload::text,created_at,server_ts,accepted_at,expire_at,2 FROM public.msg_store_staging "
        "WHERE type='c2c' AND msg_id=a.original_msg_id AND from_id=a.actor_uid AND to_id=a.peer_uid "
        "AND conv_seq>0 AND processed_at IS NULL AND conversation_kind IS NULL"
    >>.

query(Conn, Sql, Params) ->
    case elib_pg:query(Conn, Sql, Params) of
        {ok, Rows} -> Rows;
        {error, Reason} -> elib_pg:abort({rollback, Reason})
    end.
