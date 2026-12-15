-module(workspace_journal_departure_repo).
-moduledoc "Persist the exact cutover and member generations for a workspace departure.".

-export([reserve_tx/4, lock_current_tx/4, bind_operation_tx/2, complete_tx/4]).
-export([targets_tx/3]).
-export([pending_tx/3]).

%% Serialize requests on the membership row. A retry reads the original
%% targets even when some revocations have already projected.
reserve_tx(Conn, Workspace, Uid, Token) ->
    case membership(Conn, Workspace, Uid) of
        {ok, Joined, Status} ->
            case lock_tx(Conn, Workspace, Uid, Joined) of
                {ok, _} = Existing ->
                    Existing;
                {error, workspace_journal_departure_missing} when Status =:= <<"active">> ->
                    reserve_new_tx(Conn, Workspace, Uid, Joined, Token);
                {error, workspace_journal_departure_missing} ->
                    {error, member_not_active};
                {error, _} = Error ->
                    Error
            end;
        {error, _} = Error ->
            Error
    end.

membership(Conn, Workspace, Uid) ->
    Sql =
        <<"SELECT COALESCE(joined_at,created_at)::text AS joined_at,status FROM public.workspace_member ",
            "WHERE workspace_id=$1 AND user_id=$2 FOR UPDATE">>,
    case elib_pg:query(Conn, Sql, [Workspace, Uid]) of
        {ok, [#{<<"joined_at">> := Joined, <<"status">> := Status}]} when is_binary(Joined) ->
            {ok, Joined, Status};
        {ok, _} ->
            {error, member_not_active};
        {error, _} = Error ->
            Error
    end.

%% @doc 只读查询：该成员是否存在未完成的离场预约（completed=false，无锁）。
%% 对账/审计入口：remove_member/3 返回 {error, {workspace_departure_authorization_denied, _}}
%% 或其它失败后，调用方用它判定是否已留存 pending 预约。
%% 返回 {pending, Targets} | none | {error, Reason}。
-spec pending_tx(any(), pos_integer(), pos_integer()) ->
    {pending, list()} | none | {error, term()}.
pending_tx(Conn, Workspace, Uid) ->
    Sql =
        <<"SELECT targets::text AS targets FROM public.workspace_journal_departure ",
            "WHERE workspace_id=$1 AND user_id=$2 AND completed=false ",
            "ORDER BY joined_at DESC LIMIT 1">>,
    case elib_pg:query(Conn, Sql, [Workspace, Uid]) of
        {ok, []} ->
            none;
        {ok, [#{<<"targets">> := Json} | _]} ->
            {pending, jsone:decode(Json)};
        {error, _} = Error ->
            Error
    end.

lock_current_tx(Conn, Workspace, Uid, Joined) ->
    case membership(Conn, Workspace, Uid) of
        {ok, Joined, <<"active">>} -> lock_tx(Conn, Workspace, Uid, Joined);
        {ok, _, _} -> {error, workspace_membership_changed};
        {error, _} = Error -> Error
    end.

lock_tx(Conn, Workspace, Uid, Joined) ->
    Sql =
        <<"SELECT operation_token,targets::text AS targets,completed ",
            "FROM public.workspace_journal_departure WHERE workspace_id=$1 AND user_id=$2 ",
            "AND joined_at=$3::text::timestamptz FOR UPDATE">>,
    case elib_pg:query(Conn, Sql, [Workspace, Uid, Joined]) of
        {ok, [#{<<"operation_token">> := Token, <<"targets">> := Json, <<"completed">> := Done}]} ->
            {ok, #{
                joined_at => Joined,
                token => Token,
                targets => jsone:decode(Json),
                completed => Done
            }};
        {ok, []} ->
            {error, workspace_journal_departure_missing};
        {error, _} = Error ->
            Error
    end.

reserve_new_tx(Conn, Workspace, Uid, Joined, Token) ->
    case targets_tx(Conn, {workspace, Workspace}, Uid) of
        {ok, []} -> {ok, no_journal_groups};
        {ok, Targets} -> insert_tx(Conn, Workspace, Uid, Joined, Token, Targets);
        {error, _} = Error -> Error
    end.

targets_tx(Conn, {workspace, Workspace}, Uid) ->
    targets_query(Conn, <<"g.workspace_id=$1 AND g.scope='workspace'">>, Workspace, Uid);
targets_tx(Conn, {organization, Org}, Uid) ->
    targets_query(
        Conn,
        <<"g.scope='workspace' AND EXISTS (SELECT 1 FROM public.workspace w ",
            "WHERE w.id=g.workspace_id AND w.organization_id=$1)">>,
        Org,
        Uid
    );
targets_tx(Conn, {channel, Channel}, Uid) ->
    targets_query(
        Conn,
        <<"g.scope='personal' AND EXISTS (SELECT 1 FROM public.channel ch ",
            "WHERE ch.discussion_group_id=g.id AND ch.id=$1)">>,
        Channel,
        Uid
    ).

targets_query(Conn, Scope, Id, Uid) ->
    Sql =
        <<"SELECT gm.group_id,c.cutover_epoch,COALESCE((SELECT max(r.member_version) ",
            "FROM public.msg_journal_c2g_member_rejoin r WHERE r.group_id=gm.group_id ",
            "AND r.cutover_epoch=c.cutover_epoch AND r.user_id=gm.user_id),1) AS member_version, ",
            "rev.member_version AS revoked_version,rev.partition_seq AS revoked_seq ",
            "FROM public.group_member gm JOIN public.\"group\" g ON g.id=gm.group_id ",
            "JOIN public.msg_journal_c2g_cutover c ON c.group_id=gm.group_id ",
            "LEFT JOIN LATERAL (SELECT member_version,partition_seq FROM public.msg_journal_c2g_member_revocation ",
            "WHERE group_id=gm.group_id AND cutover_epoch=c.cutover_epoch AND user_id=gm.user_id ",
            "ORDER BY member_version DESC LIMIT 1) rev ",
            "ON NOT public.fn_msg_journal_c2g_current_member(gm.group_id,gm.user_id) ", "WHERE ",
            Scope/binary, " AND gm.user_id=$2 AND gm.status=1 ", "ORDER BY gm.group_id">>,
    case elib_pg:query(Conn, Sql, [Id, Uid]) of
        {ok, Rows} -> {ok, [departure_target(Row) || Row <- Rows]};
        {error, _} = Error -> Error
    end.

departure_target(#{
    <<"group_id">> := Group,
    <<"cutover_epoch">> := Epoch,
    <<"revoked_version">> := Version,
    <<"revoked_seq">> := Seq
}) when is_integer(Version), is_integer(Seq) ->
    [Group, Epoch, Version, Seq];
departure_target(#{
    <<"group_id">> := Group, <<"cutover_epoch">> := Epoch, <<"member_version">> := Version
}) ->
    [Group, Epoch, Version].

insert_tx(Conn, Workspace, Uid, Joined, Token, Targets) ->
    Sql =
        <<"INSERT INTO public.workspace_journal_departure ",
            "(workspace_id,user_id,joined_at,operation_token,targets) VALUES ($1,$2,$3::text::timestamptz,$4,$5::jsonb)">>,
    case elib_pg:execute(Conn, Sql, [Workspace, Uid, Joined, Token, jsone:encode(Targets)]) of
        {ok, 1} ->
            {ok, #{joined_at => Joined, token => Token, targets => Targets, completed => false}};
        {error, _} = Error ->
            Error
    end.

bind_operation_tx(Conn, Token) ->
    Sql = <<"SELECT set_config('imboy.workspace_parent_operation',$1,true) AS token">>,
    case elib_pg:query(Conn, Sql, [Token]) of
        {ok, [#{<<"token">> := Token}]} -> ok;
        {error, _} = Error -> Error
    end.

complete_tx(Conn, Workspace, Uid, Joined) ->
    Sql =
        <<"UPDATE public.workspace_journal_departure SET completed=true ",
            "WHERE workspace_id=$1 AND user_id=$2 AND joined_at=$3::text::timestamptz">>,
    case elib_pg:execute(Conn, Sql, [Workspace, Uid, Joined]) of
        {ok, 1} -> ok;
        {ok, 0} -> {error, workspace_journal_departure_missing};
        {error, _} = Error -> Error
    end.
