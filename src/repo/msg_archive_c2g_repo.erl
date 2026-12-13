-module(msg_archive_c2g_repo).
-moduledoc "C2G archive identity: accepted-row projection and per-group archive repair.".

-export([build_c2g_archive_data/2, repair_c2g_archive_batch/2]).

%% Repair only retained formal messages with their original accepted sequence.
%% A zero-row result terminates the per-group loop. Re-running is safe.
-spec repair_c2g_archive_batch(pos_integer(), 1..100) -> {ok, non_neg_integer()} | {error, term()}.
repair_c2g_archive_batch(Gid, Limit) when
    is_integer(Gid), Gid > 0, is_integer(Limit), Limit > 0, Limit =< 100
->
    Key = msg_archive_repo:conv_key(<<"c2g">>, 0, Gid),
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
            case elib_pg:query(Conn, Sql, [Gid, Key, Limit]) of
                {ok, Rows} ->
                    lists:foreach(
                        fun(Row) -> ok = msg_archive_repo:archive_tx(Conn, Row) end, Rows
                    ),
                    {ok, length(Rows)};
                {error, Reason} ->
                    throw({rollback, Reason})
            end
        end)
    of
        {rollback, Reason} -> {error, Reason};
        Result -> Result
    end.

build_c2g_archive_data(Gid, Row) ->
    FromId = maps:get(<<"from_id">>, Row),
    CreatedAt = maps:get(<<"created_at">>, Row),
    Key = msg_archive_repo:conv_key(<<"c2g">>, FromId, Gid),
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
    {ok, Key, maps:merge(Data, msg_archive_repo:archive_reply_fields(Row))}.
