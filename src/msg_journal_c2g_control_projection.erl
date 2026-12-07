-module(msg_journal_c2g_control_projection).
-moduledoc "Project immutable C2G membership revocations from the control partition.".

-export([project/4]).

-define(MAX_BIGINT, 16#7fffffffffffffff).

-spec project(pid(), binary(), pos_integer(), map()) -> ok.
project(Conn, Partition, Seq, #{
    event_type := <<"group.member.left">>,
    schema_version := 1,
    event_id := Id,
    idempotency_key := Id,
    producer_id := Producer,
    payload := <<Group:64, Epoch:64, Actor:64, Version:64>> = Payload
}) when
    Group > 0,
    Group =< ?MAX_BIGINT,
    Epoch > 0,
    Epoch =< ?MAX_BIGINT,
    Actor > 0,
    Actor =< ?MAX_BIGINT,
    Version > 0,
    Version < ?MAX_BIGINT
->
    case
        Partition =:= <<"c2gctl:", (integer_to_binary(Group))/binary>> andalso
            Producer =:= integer_to_binary(Actor) andalso
            Id =:= <<"group-leave:", (binary:encode_hex(Payload))/binary>>
    of
        true -> insert_revocation(Conn, Group, Epoch, Actor, Version + 1, Seq);
        false -> elib_pg:abort({rollback, invalid_c2g_control_event})
    end;
project(_, _, _, _) ->
    elib_pg:abort({rollback, invalid_c2g_control_event}).

insert_revocation(Conn, Group, Epoch, Actor, NewVersion, Seq) ->
    Sql =
        <<"INSERT INTO public.msg_journal_c2g_member_revocation ",
            "(group_id,cutover_epoch,user_id,member_version,partition_seq) ",
            "SELECT group_id,cutover_epoch,$3,$4,$5 FROM public.msg_journal_c2g_cutover ",
            "WHERE group_id=$1 AND cutover_epoch=$2 ",
            "ON CONFLICT (group_id,partition_seq) DO NOTHING">>,
    Args = [Group, Epoch, Actor, NewVersion, Seq],
    case elib_pg:execute(Conn, Sql, Args) of
        {ok, 1} ->
            ok = refresh_member_count(Conn, Group),
            stage_leave_notice(Conn, Group, Epoch, Actor, NewVersion);
        {ok, 0} ->
            verify_replay(Conn, Args);
        {error, Reason} ->
            elib_pg:abort({rollback, {c2g_control_projection_failed, Reason}})
    end.

stage_leave_notice(Conn, Group, Epoch, Actor, Version) ->
    case group_event_handler:stage_journal_leave_tx(Conn, Group, Epoch, Actor, Version) of
        ok -> ok;
        {error, Reason} -> elib_pg:abort({rollback, {c2g_leave_notice_projection_failed, Reason}})
    end.

refresh_member_count(Conn, Group) ->
    Sql = <<"SELECT public.fn_msg_journal_c2g_refresh_member_count($1) AS updated">>,
    case elib_pg:query(Conn, Sql, [Group]) of
        {ok, [#{<<"updated">> := true}]} -> ok;
        Other -> elib_pg:abort({rollback, {c2g_member_count_projection_failed, Other}})
    end.

verify_replay(Conn, Args) ->
    Sql =
        <<"SELECT 1 AS exact FROM public.msg_journal_c2g_member_revocation ",
            "WHERE group_id=$1 AND cutover_epoch=$2 AND user_id=$3 ",
            "AND member_version=$4 AND partition_seq=$5">>,
    case elib_pg:query(Conn, Sql, Args) of
        {ok, [#{<<"exact">> := 1}]} -> ok;
        {ok, []} -> elib_pg:abort({rollback, c2g_control_projection_mismatch});
        {error, Reason} -> elib_pg:abort({rollback, {c2g_control_projection_failed, Reason}})
    end.
