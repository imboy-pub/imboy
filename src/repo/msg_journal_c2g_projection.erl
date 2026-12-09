-module(msg_journal_c2g_projection).
-moduledoc "Materialize a committed group message with its original WAL recipient snapshot.".

-export([project/4]).

-spec project(pid(), binary(), pos_integer(), map()) -> ok.
project(
    Conn,
    Partition,
    Seq,
    #{
        event_type := <<"message.c2g.accepted">>,
        schema_version := Version,
        payload := Payload,
        accepted_at_ms := Accepted,
        recipient_uids := Recipients,
        producer_id := Producer
    } = Event
) when is_integer(Accepted), Accepted > 0, is_list(Recipients) ->
    case msg_journal_c2g_event:decode(Version, Payload) of
        {ok,
            #{
                group_id := Group,
                from_id := Sender,
                msg_id := Id,
                created_at := Created,
                sender_did := Did,
                msg_type := Type,
                payload := Data
            } = Body} ->
            %% PG30 quote/burn 白名单扩展（投影透传）：
            validate_identity(Partition, Producer, Group, Sender, Recipients),
            %%  * expire_at = 事件**原始接受时刻** + expire_secs（时点保真——
            %%    R05-A 基准 accepted_at，非投影执行时点；重复投影/重放结果
            %%    确定）；引用 accepted_at_ms 信封字段即原始接受时刻。
            %%  * ReplyMeta 由 body 内 reply_to 承载（journal 受理不查 PG，
            %%    snippet 置 <<>>；同会话完整性由读取面配对约束兜底）。
            AcceptedRfc = elib_dt:to_rfc3339(Accepted, millisecond, "Z"),
            Stage = #{
                msg_id => Id,
                from_id => Sender,
                to_id => Group,
                to_id_list => Recipients,
                created_at => elib_dt:to_rfc3339(Created, millisecond, "Z"),
                accepted_at => AcceptedRfc,
                conv_seq => conversation_seq(Conn, Group, Seq, Event),
                msg_type => Type,
                e2ee => null,
                sender_did => Did
            },
            Stage1 =
                case maps:get(expire_secs, Body, undefined) of
                    undefined ->
                        Stage;
                    ExpireSecs when is_integer(ExpireSecs), ExpireSecs > 0 ->
                        Stage#{
                            expire_at => msg_burn_expiry:calc_expire_at(AcceptedRfc, ExpireSecs)
                        };
                    _ ->
                        Stage
                end,
            ReplyMeta = group_reply_meta(maps:get(reply_to, Body, undefined)),
            materialize(Conn, Stage1, ReplyMeta, Data, Partition);
        _ ->
            elib_pg:abort({rollback, invalid_c2g_journal_event})
    end;
project(_, _, _, _) ->
    elib_pg:abort({rollback, invalid_c2g_journal_event}).

%% 引用三列（msg_id/from_id/snippet）；无引用 = undefined（沿用既有
%% write_staged_msg_tx 无引用路径）。snippet 置空串：journal 投影不查 PG
%% 取摘要，客户端 payload 自带引用展示所需信息。
group_reply_meta(undefined) ->
    undefined;
group_reply_meta(#{msg_id := Id, from_id := FromId}) when
    is_binary(Id), byte_size(Id) > 0, is_integer(FromId), FromId >= 0
->
    {Id, FromId, <<>>};
group_reply_meta(_) ->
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

%% Machine version 28 allocates ONE conversation sequence per group for both the
%% message lane and the action lane (`conv_seq` in the event metadata), so a
%% projected action can own a position between two messages. When the event
%% carries it, that value is authoritative — recomputing `high_water + seq` here
%% would hand the message a position the action already owns. Older events keep
%% the deterministic derivation, which is exactly what they were projected with.
conversation_seq(_Conn, _Group, _Seq, #{conv_seq := ConvSeq}) when
    is_integer(ConvSeq), ConvSeq > 0
->
    ConvSeq;
conversation_seq(Conn, Group, Seq, _Event) ->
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
    ReplyMeta,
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
                Conn, Stage, ReplyMeta, Snapshot, Payload, integer_to_binary(Gid)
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
