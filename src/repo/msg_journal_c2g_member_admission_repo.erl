-module(msg_journal_c2g_member_admission_repo).
-moduledoc "PostgreSQL side of the ordinary-group member admission (F-1).".

-export([has_member_row_tx/3, capacity_tx/3, stage_tx/5, stage_face2face_tx/5, delete_tx/4]).

%% The caller holds the group lock. `current` follows the same authority the
%% member count and audience SQL use: status=1 without a covering revocation.
%% Row present + current = already a member; row present + not current =
%% a retained revocation (rejoin contract), never rewritten by join admission.
-spec has_member_row_tx(pid(), pos_integer(), pos_integer()) ->
    none | current | revoked_retained | {error, term()}.
has_member_row_tx(Conn, Gid, Uid) ->
    Sql =
        <<"SELECT (gm.status=1 AND public.fn_msg_journal_c2g_current_member(gm.group_id,gm.user_id)) ",
            "AS current_member FROM public.group_member gm ",
            "WHERE gm.group_id=$1 AND gm.user_id=$2">>,
    case elib_pg:query(Conn, Sql, [Gid, Uid]) of
        {ok, []} -> none;
        {ok, [#{<<"current_member">> := true}]} -> current;
        {ok, [#{<<"current_member">> := false}]} -> revoked_retained;
        {error, _} = Error -> Error;
        _ -> {error, group_member_row_probe_failed}
    end.

%% Capacity is enforced under the authoritative group row lock, counting the
%% projected roster (Journal-current members) plus staged intents of other
%% users, so concurrent admissions serialize instead of oversubscribing.
-spec capacity_tx(pid(), pos_integer(), pos_integer()) ->
    {ok, pos_integer()} | {error, term()}.
capacity_tx(Conn, Gid, Uid) ->
    GroupSql = <<"SELECT member_max FROM public.\"group\" WHERE id=$1 AND status=1 FOR UPDATE">>,
    case elib_pg:query(Conn, GroupSql, [Gid]) of
        {ok, [#{<<"member_max">> := Max}]} when is_integer(Max), Max > 0 ->
            CountSql =
                <<"SELECT ", "(SELECT count(gm.group_id) FROM public.group_member gm ",
                    "WHERE gm.group_id=$1 AND gm.status=1 ",
                    "AND public.fn_msg_journal_c2g_current_member(gm.group_id,gm.user_id)) ",
                    "AS active_count,",
                    "(SELECT count(i.group_id) FROM public.msg_journal_c2g_member_admission_intent i ",
                    "WHERE i.group_id=$1 AND i.user_id<>$2) AS staged_count">>,
            case elib_pg:query(Conn, CountSql, [Gid, Uid]) of
                {ok, [#{<<"active_count">> := Active, <<"staged_count">> := Staged}]} when
                    is_integer(Active), is_integer(Staged)
                ->
                    case Active + Staged < Max of
                        true -> {ok, Max};
                        false -> {error, group_capacity_reached}
                    end;
                {error, _} = Error ->
                    Error;
                _ ->
                    {error, group_capacity_check_failed}
            end;
        {ok, []} ->
            {error, group_not_found};
        {error, Reason} ->
            {error, {group_capacity_lock_failed, Reason}};
        _ ->
            {error, group_capacity_lock_failed}
    end.

%% Stages the admission intent. The FK to msg_journal_c2g_cutover pins the
%% group to the committed fence; the NOT EXISTS guard refuses any retained
%% member row. An existing intent (crashed earlier attempt) is reused as is.
-spec stage_tx(pid(), pos_integer(), pos_integer(), pos_integer(), pos_integer()) ->
    {ok, binary()} | {error, term()}.
stage_tx(Conn, Gid, Epoch, Uid, Capacity) ->
    Token = <<"member-admit:", (binary:encode_hex(crypto:strong_rand_bytes(16)))/binary>>,
    Sql =
        <<"INSERT INTO public.msg_journal_c2g_member_admission_intent AS i ",
            "(group_id,cutover_epoch,user_id,token,max_members) ",
            "SELECT $1,$2,$3,$4,$5 WHERE NOT EXISTS ",
            "(SELECT 1 FROM public.group_member WHERE group_id=$1 AND user_id=$3) ",
            "ON CONFLICT (group_id,cutover_epoch,user_id) DO NOTHING">>,
    case elib_pg:execute(Conn, Sql, [Gid, Epoch, Uid, Token, Capacity]) of
        {ok, _} -> read_staged_tx(Conn, Gid, Epoch, Uid);
        {error, _} = Error -> Error
    end.

%% Only the server-resolved face-to-face route uses this separate entrypoint.
%% Do not permit a client-supplied join mode to reach the projection function.
-spec stage_face2face_tx(pid(), pos_integer(), pos_integer(), pos_integer(), pos_integer()) ->
    {ok, binary()} | {error, term()}.
stage_face2face_tx(Conn, Gid, Epoch, Uid, Capacity) ->
    Token = <<"member-admit:", (binary:encode_hex(crypto:strong_rand_bytes(16)))/binary>>,
    Sql =
        <<"INSERT INTO public.msg_journal_c2g_member_admission_intent ",
            "(group_id,cutover_epoch,user_id,token,max_members,join_mode) ",
            "SELECT $1,$2,$3,$4,$5,'face2face_join' WHERE NOT EXISTS ",
            "(SELECT 1 FROM public.group_member WHERE group_id=$1 AND user_id=$3) ",
            "ON CONFLICT (group_id,cutover_epoch,user_id) DO NOTHING">>,
    case elib_pg:execute(Conn, Sql, [Gid, Epoch, Uid, Token, Capacity]) of
        {ok, _} -> read_staged_tx(Conn, Gid, Epoch, Uid);
        {error, _} = Error -> Error
    end.

read_staged_tx(Conn, Gid, Epoch, Uid) ->
    Sql =
        <<"SELECT token FROM public.msg_journal_c2g_member_admission_intent ",
            "WHERE group_id=$1 AND cutover_epoch=$2 AND user_id=$3">>,
    case elib_pg:query(Conn, Sql, [Gid, Epoch, Uid]) of
        {ok, [#{<<"token">> := Token}]} when is_binary(Token), byte_size(Token) > 0 ->
            {ok, Token};
        {ok, []} ->
            {error, group_member_history_conflict};
        {error, _} = Error ->
            Error;
        _ ->
            {error, group_member_admission_intent_unreadable}
    end.

%% Settled (projected) intents are removed so a leftover row always means
%% "the WAL/projected outcome is still open" for the recovery sweep.
-spec delete_tx(pid(), pos_integer(), pos_integer(), pos_integer()) -> ok | {error, term()}.
delete_tx(Conn, Gid, Epoch, Uid) ->
    Sql =
        <<"DELETE FROM public.msg_journal_c2g_member_admission_intent ",
            "WHERE group_id=$1 AND cutover_epoch=$2 AND user_id=$3">>,
    case elib_pg:execute(Conn, Sql, [Gid, Epoch, Uid]) of
        {ok, _} -> ok;
        {error, _} = Error -> Error
    end.
