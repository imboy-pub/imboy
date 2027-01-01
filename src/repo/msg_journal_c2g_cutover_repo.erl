-module(msg_journal_c2g_cutover_repo).
-moduledoc "PostgreSQL side of the Journal group cutover.".
-include("group_role.hrl").

-export([
    prepare/1,
    prepare_tx/3,
    ensure_pg_owner_tx/2,
    dissolution_epoch_tx/2,
    group_epoch_tx/2,
    await_revocations/4,
    await_rejoin/4,
    encryption_target_tx/3,
    project_encryption_tx/3,
    committed_fence/1,
    decode_baseline/1,
    ensure_parent_moderation_roles/5,
    ensure_parent_moderation_roles/6,
    bind_moderation_roles/5,
    bind_moderation_roles/6,
    active_member_sql/2,
    current_member_sql/2,
    epoch_sql/1,
    current_member/3,
    current_member/4,
    leave_notice_key/4,
    leave_notice_versions/2
]).

%% Explicit operator command uses the same control account as migrations.
-spec prepare(pos_integer()) -> {ok, map()} | {error, term()}.
prepare(Gid) when is_integer(Gid), Gid > 0 ->
    case epgsql:connect(config_ds:env(super_account)) of
        {ok, Conn} ->
            try
                epgsql:with_transaction(
                    Conn,
                    fun(Tx) -> prepare_tx(Tx, Gid, 1) end,
                    #{reraise => false, ensure_committed => true}
                )
            of
                {ok, _} = Prepared -> Prepared;
                {rollback, {rollback, Reason}} -> {error, Reason};
                {rollback, _} -> {error, group_cutover_prepare_failed}
            after
                epgsql:close(Conn)
            end;
        {error, _} ->
            {error, group_cutover_control_connection_unavailable}
    end;
prepare(_) ->
    {error, invalid_group_cutover}.

%% Use a privileged control connection in a transaction. The application role
%% can read fences but cannot create or remove them. Commit before contacting Ra.
-spec prepare_tx(pid(), pos_integer(), pos_integer()) -> {ok, map()}.
prepare_tx(Conn, Gid, Epoch) when
    is_integer(Gid), Gid > 0, is_integer(Epoch), Epoch > 0
->
    ok = micro_community_access_repo:lock_group_tx(Conn, Gid),
    Key = msg_archive_repo:conv_key(<<"c2g">>, 0, Gid),
    Sql = <<
        "WITH members AS (SELECT user_id, mute_until FROM public.group_member ",
        "WHERE group_id=$1 AND status=1 AND role>=1 LIMIT 5001), ",
        "baseline AS (SELECT jsonb_object_agg(user_id::text, jsonb_build_object(",
        "'muted_until_ms', greatest(0,coalesce(floor(extract(epoch FROM mute_until)*1000),0))::bigint",
        ")) AS snapshot FROM members HAVING count(*) BETWEEN 1 AND 5000 ",
        "AND count(DISTINCT user_id)=count(*)) ",
        "INSERT INTO public.msg_journal_c2g_cutover ",
        "(group_id,cutover_epoch,pg_high_water_seq,member_baseline) ",
        "SELECT g.id,$2,coalesce(s.seq,0),b.snapshot FROM public.\"group\" g ",
        "LEFT JOIN public.msg_store_seq s ON s.conv_key=$3 CROSS JOIN baseline b ",
        "WHERE g.id=$1 AND g.status=1 AND g.e2ee_mode=0 ",
        "AND (NOT EXISTS (SELECT 1 FROM public.channel WHERE discussion_group_id=g.id) ",
        "OR (g.scope='personal' AND EXISTS (SELECT 1 FROM public.channel c ",
        "WHERE c.discussion_group_id=g.id AND c.scope='personal' AND c.status=1 AND c.creator_uid=g.owner_uid))) ",
        "ON CONFLICT (group_id) DO NOTHING"
    >>,
    case elib_pg:execute(Conn, Sql, [Gid, Epoch, Key]) of
        {ok, _} -> prepared(Conn, Gid, Epoch);
        {error, Reason} -> elib_pg:abort({rollback, Reason})
    end.

%% The independent read intentionally cannot see an uncommitted preparation.
%% Classifying the fence and activating the Journal baseline is orchestration and
%% lives in msg_journal_c2g_cutover_logic:activate/3; this layer only reads.
-spec committed_fence(pos_integer()) -> {ok, map()} | {error, term()}.
committed_fence(Gid) ->
    elib_pg:one(baseline_sql(), [Gid]).

-spec ensure_parent_moderation_roles(
    binary(), pos_integer(), pos_integer(), pos_integer(), workspace | channel | personal
) -> ok | {error, term()}.
ensure_parent_moderation_roles(Tenant, Group, Epoch, Timeout, Scope) ->
    ensure_parent_moderation_roles(Tenant, Group, Epoch, Timeout, Scope, compatible).

-spec ensure_parent_moderation_roles(
    binary(), pos_integer(), pos_integer(), pos_integer(), workspace | channel | personal,
    compatible | strict
) -> ok | {error, term()}.
ensure_parent_moderation_roles(Tenant, Group, Epoch, Timeout, Scope, Mode) ->
    case
        msg_journal_route_group_read:parent_group_moderation_roles_ready(
            Tenant, Group, Epoch, Scope, Timeout
        )
    of
        {ok, {ok, true}, _} -> ok;
        {ok, {ok, false}, _} ->
            bind_moderation_roles(Tenant, Group, Epoch, Timeout, Scope, Mode);
        {ok, {error, unsupported_command}, _} when Mode =:= compatible -> ok;
        {ok, {error, Reason}, _} -> {error, Reason};
        {error, _} = Error -> Error;
        _ -> {error, group_moderation_authority_unavailable}
    end.

-spec bind_moderation_roles(
    binary(), pos_integer(), pos_integer(), pos_integer(), workspace | channel | personal
) -> ok | {error, term()}.
bind_moderation_roles(Tenant, Group, Epoch, Timeout, Scope) ->
    bind_moderation_roles(Tenant, Group, Epoch, Timeout, Scope, compatible).

-spec bind_moderation_roles(
    binary(),
    pos_integer(),
    pos_integer(),
    pos_integer(),
    workspace | channel | personal,
    compatible | strict
) -> ok | {error, term()}.
bind_moderation_roles(Tenant, Group, Epoch, Timeout, Scope, Mode) ->
    Bind =
        case Scope of
            workspace when Mode =:= strict ->
                fun msg_journal_route_group_write:bind_parent_group_moderation_roles/5;
            workspace ->
                fun imboy_journal:bind_parent_group_moderation_roles/5;
            channel ->
                fun imboy_journal:bind_channel_group_moderation_roles/5;
            personal when Mode =:= strict ->
                fun msg_journal_route_group_write:bind_group_moderation_roles/5;
            personal ->
                fun imboy_journal:bind_group_moderation_roles/5
        end,
    Sql =
        <<"SELECT gm.user_id,gm.role,coalesce((SELECT max(rj.member_version) ",
            "FROM public.msg_journal_c2g_member_rejoin rj WHERE rj.group_id=$1 AND rj.cutover_epoch=$2 ",
            "AND rj.user_id=gm.user_id),1) AS version FROM public.group_member gm ",
            "WHERE gm.group_id=$1 AND gm.status=1 ",
            "AND ($3::text='personal' OR EXISTS (SELECT 1 FROM public.\"group\" g ",
            "WHERE g.id=gm.group_id AND g.status=1 AND (($3='workspace' AND g.scope='workspace') ",
            "OR ($3='channel' AND g.scope='personal' AND EXISTS (SELECT 1 FROM public.channel c ",
            "WHERE c.discussion_group_id=g.id AND c.scope='personal' AND c.status=1 AND c.creator_uid=g.owner_uid))))) ",
            "AND public.fn_msg_journal_c2g_current_member(gm.group_id,gm.user_id) LIMIT 5001">>,
    case elib_pg:query(Sql, [Group, Epoch, atom_to_binary(Scope)]) of
        {ok, Rows} when length(Rows) > 0, length(Rows) =< 5000 ->
            Roles = maps:from_list([
                {Uid, {Version, ?GROUP_ROLE_RANK(Role)}}
             || #{<<"user_id">> := Uid, <<"role">> := Role, <<"version">> := Version} <- Rows
            ]),
            case Bind(Tenant, Group, Epoch, Roles, Timeout) of
                {ok, ok, _} -> ok;
                {ok, {error, unsupported_command}, _} when Mode =:= compatible -> ok;
                {ok, {error, Reason}, _} -> {error, Reason};
                {timeout, _} -> {error, outcome_unknown};
                {error, _} = Error -> Error
            end;
        _ ->
            {error, group_moderation_authority_unavailable}
    end.

prepared(Conn, Gid, Epoch) ->
    case lookup(Conn, Gid) of
        [#{<<"cutover_epoch">> := Epoch} = Mapping] -> {ok, Mapping};
        [_] -> elib_pg:abort({rollback, cutover_epoch_conflict});
        [] -> elib_pg:abort({rollback, group_unavailable})
    end.

%% The caller holds the same group write lock as prepare_tx/3.
-spec ensure_pg_owner_tx(pid(), pos_integer()) -> ok.
ensure_pg_owner_tx(Conn, Gid) ->
    case lookup(Conn, Gid) of
        [] -> ok;
        [_] -> elib_pg:abort({rollback, unavailable})
    end.

-spec encryption_target_tx(pid(), pos_integer(), pos_integer()) ->
    denied | unowned | {ok, pos_integer()}.
encryption_target_tx(Conn, Gid, Uid) ->
    Sql =
        <<"SELECT g.owner_uid FROM public.\"group\" g WHERE g.id=$1 AND g.status=1 ",
            "AND NOT EXISTS (SELECT 1 FROM public.channel c WHERE c.discussion_group_id=g.id) ",
            "FOR UPDATE OF g">>,
    case elib_pg:query(Conn, Sql, [Gid]) of
        {ok, [#{<<"owner_uid">> := Uid}]} -> dissolution_epoch_tx(Conn, Gid);
        {ok, _} -> denied;
        _ -> elib_pg:abort({rollback, unavailable})
    end.

-spec project_encryption_tx(pid(), pos_integer(), pos_integer()) -> ok.
project_encryption_tx(Conn, Group, Epoch) ->
    Sql = <<"SELECT public.fn_msg_journal_c2g_project_encryption($1,$2) AS applied">>,
    case elib_pg:query(Conn, Sql, [Group, Epoch]) of
        {ok, [#{<<"applied">> := true}]} ->
            elib_pg:after_commit(Conn, {group_encryption, Group}, fun() ->
                group_ds:flush_e2ee_mode(Group)
            end);
        _ ->
            elib_pg:abort({rollback, group_encryption_projection_failed})
    end.

%% Caller holds the group write lock, including when no fence exists.
-spec dissolution_epoch_tx(pid(), pos_integer()) -> unowned | {ok, pos_integer()}.
dissolution_epoch_tx(Conn, Gid) ->
    group_epoch_tx(Conn, Gid).

%% Caller holds the normal group lock. Never interpret a database error as
%% an unowned group or fall back to a PG membership write after the fence.
-spec group_epoch_tx(pid(), pos_integer()) -> unowned | {ok, pos_integer()}.
group_epoch_tx(Conn, Gid) ->
    case lookup(Conn, Gid) of
        [] -> unowned;
        [#{<<"cutover_epoch">> := Epoch}] when is_integer(Epoch), Epoch > 0 -> {ok, Epoch};
        _ -> elib_pg:abort({rollback, unavailable})
    end.

%% Expressions are fixed SQL fragments supplied by callers, never user values.
%% Revocations apply only to the currently fenced cutover epoch.
-spec active_member_sql(binary(), binary()) -> binary().
active_member_sql(Group, User) ->
    <<"NOT EXISTS (SELECT 1 FROM public.msg_journal_c2g_member_revocation rv ",
        "JOIN public.msg_journal_c2g_cutover gc ON gc.group_id=rv.group_id ",
        "AND gc.cutover_epoch=rv.cutover_epoch ", "WHERE rv.group_id=", Group/binary,
        " AND rv.user_id=", User/binary, ")">>.

%% Current roster only. Historical readers must retain their generation fence.
-spec current_member_sql(binary(), binary()) -> binary().
current_member_sql(Group, User) ->
    <<"public.fn_msg_journal_c2g_current_member(", Group/binary, ",", User/binary, ")">>.

%% The epoch is fetched with the PG authorization result so an unavailable
%% Journal cannot be mistaken for an unfenced PostgreSQL-owned group.
-spec epoch_sql(binary()) -> binary().
epoch_sql(Group) ->
    <<"coalesce((SELECT gc.cutover_epoch FROM public.msg_journal_c2g_cutover gc ",
        "WHERE gc.group_id=", Group/binary, "),0)">>.

-spec current_member(integer(), integer(), non_neg_integer()) ->
    ok | {error, denied | {storage_unavailable, term()}}.
current_member(Group, Actor, Epoch) ->
    current_member(Group, Actor, Epoch, 1).

-spec current_member(integer(), integer(), non_neg_integer(), pos_integer()) ->
    ok | {error, denied | {storage_unavailable, term()}}.
current_member(_Group, _Actor, 0, 1) ->
    ok;
current_member(Group, Actor, Epoch, Version) when
    is_integer(Epoch), Epoch > 0, is_integer(Version), Version > 0
->
    case application:get_env(imboy, journal_lease_tenant) of
        {ok, {dedicated, Tenant}} when is_binary(Tenant), byte_size(Tenant) > 0 ->
            Timeout = application:get_env(imboy_journal, default_timeout, 5000),
            try
                msg_journal_route_group_read:group_member_status(
                    Group, Tenant, Epoch, Actor, Timeout
                )
            of
                {ok, {ok, active, Version}, _} -> ok;
                %% A newer Ra member may not yet have a projected history floor.
                {ok, {ok, active, _}, _} -> {error, denied};
                {ok, {ok, revoked, _}, _} -> {error, denied};
                {ok, {ok, absent}, _} -> {error, denied};
                _ -> {error, {storage_unavailable, journal_member_check_unavailable}}
            catch
                _:_ -> {error, {storage_unavailable, journal_member_check_unavailable}}
            end;
        _ ->
            {error, {storage_unavailable, journal_member_check_unavailable}}
    end;
current_member(_, _, _, _) ->
    {error, {storage_unavailable, invalid_group_cutover_epoch}}.

-spec leave_notice_key(pos_integer(), pos_integer(), pos_integer(), pos_integer()) -> binary().
leave_notice_key(Gid, Epoch, Uid, Version) ->
    <<"journal-group-member-leave|", (integer_to_binary(Gid))/binary, $|,
        (integer_to_binary(Epoch))/binary, $|, (integer_to_binary(Uid))/binary, $|,
        (integer_to_binary(Version))/binary>>.

-spec leave_notice_versions(pos_integer(), pos_integer()) -> {ok, [map()]} | {error, term()}.
leave_notice_versions(Gid, Uid) ->
    Sql =
        <<"SELECT rv.cutover_epoch,rv.member_version ",
            "FROM public.msg_journal_c2g_member_revocation rv ",
            "JOIN public.msg_journal_c2g_cutover gc ON gc.group_id=rv.group_id ",
            "AND gc.cutover_epoch=rv.cutover_epoch WHERE rv.group_id=$1 AND rv.user_id=$2">>,
    elib_pg:query(Sql, [Gid, Uid]).

lookup(Conn, Gid) ->
    case elib_pg:query(Conn, fence_sql(), [Gid]) of
        {ok, Rows} -> Rows;
        {error, Reason} -> elib_pg:abort({rollback, {c2g_cutover_check_failed, Reason}})
    end.

fence_sql() ->
    <<"SELECT cutover_epoch,pg_high_water_seq FROM public.msg_journal_c2g_cutover WHERE group_id=$1">>.

baseline_sql() ->
    <<"SELECT gc.cutover_epoch,gc.pg_high_water_seq,gc.member_baseline::text AS member_baseline, ",
        "COALESCE(g.scope='personal' AND g.workspace_id IS NULL AND g.status=1,false) AS personal_scope, ",
        "COALESCE(g.scope='workspace' AND g.workspace_id IS NOT NULL,false) AS workspace_scope, ",
        "EXISTS(SELECT 1 FROM public.channel WHERE discussion_group_id=g.id) AS discussion_group ",
        "FROM public.msg_journal_c2g_cutover gc JOIN public.\"group\" g ON g.id=gc.group_id ",
        "WHERE gc.group_id=$1">>.

%% Inverse of the member_baseline jsonb written by prepare_tx/3.
-spec decode_baseline(binary()) -> map().
decode_baseline(Encoded) ->
    case jsone:decode(Encoded) of
        Map when is_map(Map) ->
            maps:fold(fun(Uid, #{<<"muted_until_ms">> := Mute}, Acc) ->
                Acc#{binary_to_integer(Uid) => #{version => 1, status => active, muted_until_ms => Mute}}
            end, #{}, Map);
        Invalid ->
            erlang:error({badmap, Invalid})
    end.

%% A durable Journal command is not rolled back by a slow PG projector.
%% During healthy operation give the projection a bounded opportunity to
%% become visible; a dependency failure or deadline is explicit pending.
-spec await_revocations(pos_integer(), pos_integer(), [pos_integer()], pos_integer()) -> boolean().
await_revocations(Group, Epoch, Targets, Version) ->
    Sql =
        <<"SELECT count(DISTINCT rv.user_id)::int AS observed ",
            "FROM public.msg_journal_c2g_member_revocation rv ",
            "WHERE rv.group_id=$1 AND rv.cutover_epoch=$2 AND rv.user_id=ANY($3::bigint[]) ",
            "AND rv.member_version=$4 AND NOT public.fn_msg_journal_c2g_current_member(rv.group_id,rv.user_id)">>,
    await_projection(
        Sql,
        [Group, Epoch, Targets, Version],
        length(Targets),
        erlang:monotonic_time(millisecond) + 2000
    ).

-spec await_rejoin(pos_integer(), pos_integer(), pos_integer(), pos_integer()) -> boolean().
await_rejoin(Group, Epoch, User, Version) ->
    Sql =
        <<"SELECT count(*)::int AS observed ", "FROM public.msg_journal_c2g_member_rejoin rj ",
            "WHERE rj.group_id=$1 AND rj.cutover_epoch=$2 AND rj.user_id=$3 ",
            "AND rj.member_version=$4 AND public.fn_msg_journal_c2g_current_member(rj.group_id,rj.user_id)">>,
    await_projection(
        Sql,
        [Group, Epoch, User, Version],
        1,
        erlang:monotonic_time(millisecond) + 2000
    ).

await_projection(Sql, Args, Expected, Deadline) ->
    case elib_pg:query_ro(Sql, Args) of
        {ok, [#{<<"observed">> := Expected}]} ->
            true;
        {ok, _} ->
            case erlang:monotonic_time(millisecond) < Deadline of
                true ->
                    timer:sleep(50),
                    await_projection(Sql, Args, Expected, Deadline);
                false ->
                    false
            end;
        {error, _} ->
            false
    end.
