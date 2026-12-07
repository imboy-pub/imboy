-module(msg_journal_c2g_projection).
-moduledoc "Materialize a committed group message with its original WAL recipient snapshot.".

-export([project/4]).

-spec project(pid(), binary(), pos_integer(), map()) -> ok.
project(Conn, Partition, Seq, #{
    event_type := <<"message.c2g.accepted">>,
    schema_version := Version,
    payload := Payload,
    accepted_at_ms := Accepted,
    recipient_uids := Recipients,
    producer_id := Producer
}) when is_integer(Accepted), Accepted > 0, is_list(Recipients) ->
    case msg_journal_c2g_event:decode(Version, Payload) of
        {ok, #{
            group_id := Group,
            from_id := Sender,
            msg_id := Id,
            created_at := Created,
            sender_did := Did,
            msg_type := Type,
            payload := Data
        }} ->
            validate_identity(Partition, Producer, Group, Sender, Recipients),
            Stage = #{
                msg_id => Id,
                from_id => Sender,
                to_id => Group,
                to_id_list => Recipients,
                created_at => elib_dt:to_rfc3339(Created, millisecond, "Z"),
                accepted_at => elib_dt:to_rfc3339(Accepted, millisecond, "Z"),
                conv_seq => conversation_seq(Conn, Group, Seq),
                msg_type => Type,
                e2ee => null,
                sender_did => Did
            },
            materialize(Conn, Stage, Data, Partition);
        _ ->
            elib_pg:abort({rollback, invalid_c2g_journal_event})
    end;
project(_, _, _, _) ->
    elib_pg:abort({rollback, invalid_c2g_journal_event}).

validate_identity(Partition, Producer, Group, Sender, Recipients) ->
    case
        Partition =:= msg_archive_repo:conv_key(<<"c2g">>, Sender, Group) andalso
            Producer =:= integer_to_binary(Sender) andalso
            length(Recipients) =< 5000 andalso lists:member(Sender, Recipients) andalso
            lists:usort(Recipients) =:= Recipients andalso
            lists:all(fun(Uid) -> is_integer(Uid) andalso Uid > 0 end, Recipients)
    of
        true -> ok;
        false -> elib_pg:abort({rollback, invalid_c2g_journal_identity})
    end.

conversation_seq(Conn, Group, Seq) ->
    Sql = <<"SELECT pg_high_water_seq FROM public.msg_journal_c2g_cutover WHERE group_id=$1">>,
    case elib_pg:query(Conn, Sql, [Group]) of
        {ok, [#{<<"pg_high_water_seq">> := Offset}]} -> Offset + Seq;
        {ok, _} -> elib_pg:abort({rollback, c2g_cutover_missing});
        {error, Reason} -> elib_pg:abort({rollback, Reason})
    end.

materialize(
    Conn,
    #{
        msg_id := Id,
        from_id := Sender,
        to_id := Gid,
        conv_seq := Seq,
        to_id_list := Recipients,
        created_at := Created
    } = Stage,
    Data,
    Partition
) ->
    Sql =
        <<"INSERT INTO public.msg_c2g_recipient_snapshot ",
            "(msg_id,from_id,to_gid,conv_seq,recipient_uids,created_at) VALUES ($1,$2,$3,$4,$5,$6) ",
            "RETURNING msg_id,from_id,to_gid,conv_seq,recipient_uids">>,
    case elib_pg:query(Conn, Sql, [Id, Sender, Gid, Seq, Recipients, Created]) of
        {ok, [Snapshot]} ->
            Payload = jsone:encode(Data),
            ok = msg_c2g_repo:write_staged_msg_tx(
                Conn, Stage, undefined, Snapshot, Payload, integer_to_binary(Gid)
            ),
            advance_sequence(Conn, Partition, Seq);
        {error, Reason} ->
            elib_pg:abort({rollback, {c2g_snapshot_projection_failed, Reason}})
    end.

advance_sequence(Conn, Partition, Seq) ->
    Sql =
        <<"INSERT INTO public.msg_store_seq (conv_key,seq) VALUES ($1,$2) ",
            "ON CONFLICT (conv_key) DO UPDATE SET seq=greatest(msg_store_seq.seq,EXCLUDED.seq)">>,
    case elib_pg:execute(Conn, Sql, [Partition, Seq]) of
        {ok, 1} -> ok;
        {error, Reason} -> elib_pg:abort({rollback, Reason})
    end.
