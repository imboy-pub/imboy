-module(msg_s2c_delete_repo).
-export([source_ready_tx/7, apply_tx/8, history_visible_sql/2, recipient_allowed/2]).
-export([repair_c2g_tombstone_batch/2]).

%% The frozen WAL audience and tenure are checked by the caller. PostgreSQL
%% still owns group dissolution and parent-resource entitlement. A failed
%% query must leave the device delivery pending.
recipient_allowed(Gid, Uid) ->
    Entitlement = micro_community_access_repo:predicate_sql(<<"g.id">>, <<"$2">>),
    Parent = organization_resource_access_repo:group_predicate_sql(<<"g.id">>, <<"$2">>),
    Active = msg_journal_c2g_cutover_repo:active_member_sql(<<"g.id">>, <<"$2">>),
    Sql =
        <<"SELECT EXISTS (SELECT 1 FROM public.\"group\" g ",
            "JOIN public.group_member gm ON gm.group_id=g.id AND gm.user_id=$2 ",
            "WHERE g.id=$1 AND g.status=1 AND gm.status=1 AND ", Entitlement/binary, " AND ",
            Parent/binary, " AND ", Active/binary, ") AS allowed">>,
    case elib_pg:query(Sql, [Gid, Uid]) of
        {ok, [#{<<"allowed">> := Allowed}]} when is_boolean(Allowed) -> {ok, Allowed};
        {ok, Other} -> {error, {unexpected_delete_recipient, Other}};
        {error, Reason} -> {error, Reason}
    end.

%% The source C2C projector commits staging first. Wait for its worker to
%% finish so a late write cannot recreate a delivery after this deletion.
%% A missing delivery row *after* these fences is valid (ACK or retention).
source_ready_tx(C, Consumer, Source, Seq, Epoch, Scope, Target) ->
    Sql =
        <<"SELECT last_partition_seq FROM public.msg_journal_projector_checkpoint ",
            "WHERE consumer_id=$1 AND partition_key=$2 AND last_partition_seq >= $3">>,
    case query(C, Sql, [Consumer, Source, Seq]) of
        [_] -> source_sequence(C, Source, Seq, Epoch, Scope, Target);
        [] -> elib_pg:abort({rollback, s2c_source_projection_pending})
    end.

source_sequence(C, <<"c2g:", _/binary>>, _Seq, Epoch, Gid, MsgId) ->
    %% A group action consumes a conversation position without consuming a
    %% source message-partition position. Use the projected original identity.
    Sql =
        <<"SELECT s.conv_seq AS seq FROM public.msg_c2g_recipient_snapshot s ",
            "JOIN public.msg_journal_c2g_cutover c ON c.group_id=s.to_gid ",
            "WHERE s.to_gid=$1 AND s.msg_id=$2 AND c.cutover_epoch=$3">>,
    mapped_seq(C, Sql, [Gid, MsgId, Epoch]);
source_sequence(C, Source, Seq, Epoch, Scope, MsgId) ->
    {MapSql, Key} = source_mapping(Source, Scope),
    ConvSeq = mapped_seq(C, MapSql, [Key, Seq, Epoch]),
    wait_source_staging(C, Source, MsgId, ConvSeq).

source_mapping(<<"c2c:", _/binary>> = Source, _Peer) ->
    Sql =
        <<"SELECT conv_start_seq+($2::bigint-journal_start_seq) AS seq ",
            "FROM public.msg_journal_c2c_cutover WHERE partition_key=$1 AND cutover_epoch=$3 ",
            "AND state IN ('active','retired') AND journal_start_seq <= $2">>,
    {Sql, Source}.

wait_source_staging(C, <<"c2c:", _/binary>>, MsgId, ConvSeq) ->
    Sql =
        <<"SELECT 1 FROM public.msg_store_staging WHERE type='c2c' AND msg_id=$1 ",
            "AND conv_seq=$2 AND processed_at IS NULL">>,
    case query(C, Sql, [MsgId, ConvSeq]) of
        [] -> ConvSeq;
        _ -> elib_pg:abort({rollback, s2c_source_staging_pending})
    end.

mapped_seq(C, Sql, Params) ->
    case query(C, Sql, Params) of
        [#{<<"seq">> := Seq}] when is_integer(Seq), Seq > 0 -> Seq;
        _ -> elib_pg:abort({rollback, s2c_source_mapping_missing})
    end.

apply_tx(C, Source, ConvSeq, Action, Target, Actor, Scope, EventId) ->
    HiddenFor = delete_formal(C, Action, Target, Actor, Scope, ConvSeq),
    %% Preserve the source/archive and sequence for audit and source replay.
    %% History reads consult this read-model tombstone before their page LIMIT.
    Sql =
        <<"INSERT INTO public.msg_s2c_delete_tombstone ",
            "(conv_key,msg_id,conv_seq,hidden_for_uid,event_id) VALUES ($1,$2,$3,$4,$5)">>,
    execute(C, Sql, [Source, Target, ConvSeq, HiddenFor, EventId]).

delete_formal(C, <<"C2C_DEL_EVERYONE">>, Target, Actor, Peer, ConvSeq) ->
    execute(
        C,
        <<"DELETE FROM public.msg_c2c WHERE msg_id=$1 AND from_id=$2 AND to_id=$3 AND conv_seq=$4">>,
        [Target, Actor, Peer, ConvSeq]
    ),
    0;
delete_formal(C, <<"C2G_DEL_EVERYONE">>, Target, Actor, Gid, ConvSeq) ->
    %% msg_c2g has no conv_seq. The immutable source WAL witness binds the
    %% request ID, author and group. Timelines carry the projected sequence.
    execute(
        C,
        <<"DELETE FROM public.msg_c2g WHERE msg_id=$1 AND from_id=$2 AND to_id=$3">>,
        [Target, Actor, Gid]
    ),
    execute(
        C,
        <<"DELETE FROM public.msg_c2g_timeline WHERE msg_id=$1 AND to_gid=$2 AND conv_seq=$3">>,
        [Target, Gid, ConvSeq]
    ),
    0;
delete_formal(C, <<"C2G_DEL_FOR_ME">>, Target, Actor, Gid, ConvSeq) ->
    execute(
        C,
        <<"DELETE FROM public.msg_c2g_timeline WHERE msg_id=$1 AND to_uid=$2 AND to_gid=$3 AND conv_seq=$4">>,
        [Target, Actor, Gid, ConvSeq]
    ),
    Actor.

%% Repair the pre-shared-sequence delete projection from the immutable
%% recipient snapshot, without widening the event's original hidden audience.
-spec repair_c2g_tombstone_batch(pos_integer(), 1..100) ->
    {ok, non_neg_integer(), non_neg_integer()} | {error, term()}.
repair_c2g_tombstone_batch(Gid, Limit) when
    is_integer(Gid), Gid > 0, is_integer(Limit), Limit > 0, Limit =< 100
->
    Source = msg_archive_repo:conv_key(<<"c2g">>, 0, Gid),
    Sql =
        <<"WITH pending AS (",
            "SELECT d.event_id,s.conv_seq FROM public.msg_s2c_delete_tombstone d ",
            "JOIN public.msg_c2g_recipient_snapshot s ON s.to_gid=$1 AND s.msg_id=d.msg_id ",
            "WHERE d.conv_key=$2 AND d.conv_seq<>s.conv_seq ORDER BY d.event_id ",
            "LIMIT $3 FOR UPDATE OF d), ",
            "fixed AS (UPDATE public.msg_s2c_delete_tombstone d SET conv_seq=p.conv_seq ",
            "FROM pending p WHERE d.event_id=p.event_id ",
            "RETURNING d.msg_id,d.conv_seq,d.hidden_for_uid), ",
            "removed AS (DELETE FROM public.msg_c2g_timeline t USING fixed f ",
            "WHERE t.to_gid=$1 AND t.msg_id=f.msg_id AND t.conv_seq=f.conv_seq ",
            "AND (f.hidden_for_uid=0 OR t.to_uid=f.hidden_for_uid) RETURNING 1) ",
            "SELECT (SELECT count(*) FROM fixed) AS fixed, ",
            "(SELECT count(*) FROM removed) AS removed">>,
    case elib_pg:query(Sql, [Gid, Source, Limit]) of
        {ok, [#{<<"fixed">> := Fixed, <<"removed">> := Removed}]} -> {ok, Fixed, Removed};
        {ok, Other} -> {error, {unexpected_tombstone_repair_result, Other}};
        {error, Reason} -> {error, Reason}
    end.

%% Arguments are server-owned SQL identifiers/placeholders, never request data.
history_visible_sql(Alias, Reader) ->
    <<"NOT EXISTS (SELECT 1 FROM public.msg_s2c_delete_tombstone del WHERE del.conv_key=",
        Alias/binary, ".conv_key AND del.msg_id=", Alias/binary, ".msg_id AND del.conv_seq=",
        Alias/binary, ".conv_seq AND del.hidden_for_uid IN (0,", Reader/binary, "))">>.

execute(C, Sql, Params) ->
    case elib_pg:execute_count(C, Sql, Params) of
        {ok, _} -> ok;
        {error, R} -> elib_pg:abort({rollback, R})
    end.

query(C, Sql, Params) ->
    case elib_pg:query(C, Sql, Params) of
        {ok, Rows} -> Rows;
        {error, R} -> elib_pg:abort({rollback, R})
    end.
