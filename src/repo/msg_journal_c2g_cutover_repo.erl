-module(msg_journal_c2g_cutover_repo).
-moduledoc "PostgreSQL side of the Journal group cutover.".

-export([
    prepare_tx/3,
    ensure_pg_owner_tx/2,
    activate/3,
    active_member_sql/2,
    epoch_sql/1,
    current_member/3,
    leave_notice_key/4,
    leave_notice_versions/2
]).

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
        "AND NOT EXISTS (SELECT 1 FROM public.channel WHERE discussion_group_id=g.id) ",
        "ON CONFLICT (group_id) DO NOTHING"
    >>,
    case elib_pg:execute(Conn, Sql, [Gid, Epoch, Key]) of
        {ok, _} -> prepared(Conn, Gid, Epoch);
        {error, Reason} -> elib_pg:abort({rollback, Reason})
    end.

%% The independent read intentionally cannot see an uncommitted preparation.
%% This is a control-plane operation; there is no public HTTP activation route.
-spec activate(pos_integer(), pos_integer(), pos_integer()) -> {ok, map()} | {error, term()}.
activate(Gid, Epoch, Timeout) when
    is_integer(Gid),
    Gid > 0,
    is_integer(Epoch),
    Epoch > 0,
    is_integer(Timeout),
    Timeout > 0
->
    case {imboy_app:journal_enabled(), application:get_env(imboy, journal_lease_tenant)} of
        {true, {ok, {dedicated, Tenant}}} when is_binary(Tenant), byte_size(Tenant) > 0 ->
            activate_committed_fence(Gid, Epoch, Tenant, Timeout);
        _ ->
            {error, journal_group_cutover_unavailable}
    end;
activate(_, _, _) ->
    {error, invalid_group_cutover}.

activate_committed_fence(Gid, Epoch, Tenant, Timeout) ->
    case elib_pg:one(baseline_sql(), [Gid]) of
        {ok, #{
            <<"cutover_epoch">> := Epoch,
            <<"pg_high_water_seq">> := HighWater,
            <<"member_baseline">> := Encoded
        }} ->
            Members = decode_baseline(Encoded),
            case
                imboy_journal:activate_group_baseline(
                    Gid, Tenant, Epoch, HighWater, Members, Timeout
                )
            of
                {ok, {ok, Mapping}, _} -> {ok, Mapping};
                {ok, {error, Reason}, _} -> {error, Reason};
                {timeout, _} -> {error, outcome_unknown};
                {error, _} = Error -> Error
            end;
        {ok, Empty} when map_size(Empty) =:= 0 ->
            {error, group_cutover_not_prepared};
        {ok, _} ->
            {error, cutover_epoch_conflict};
        {error, _} = Error ->
            Error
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

%% Expressions are fixed SQL fragments supplied by callers, never user values.
%% Revocations apply only to the currently fenced cutover epoch.
-spec active_member_sql(binary(), binary()) -> binary().
active_member_sql(Group, User) ->
    <<"NOT EXISTS (SELECT 1 FROM public.msg_journal_c2g_member_revocation rv ",
        "JOIN public.msg_journal_c2g_cutover gc ON gc.group_id=rv.group_id ",
        "AND gc.cutover_epoch=rv.cutover_epoch ", "WHERE rv.group_id=", Group/binary,
        " AND rv.user_id=", User/binary, ")">>.

%% The epoch is fetched with the PG authorization result so an unavailable
%% Journal cannot be mistaken for an unfenced PostgreSQL-owned group.
-spec epoch_sql(binary()) -> binary().
epoch_sql(Group) ->
    <<"coalesce((SELECT gc.cutover_epoch FROM public.msg_journal_c2g_cutover gc ",
        "WHERE gc.group_id=", Group/binary, "),0)">>.

-spec current_member(integer(), integer(), non_neg_integer()) ->
    ok | {error, denied | {storage_unavailable, term()}}.
current_member(_Group, _Actor, 0) ->
    ok;
current_member(Group, Actor, Epoch) when is_integer(Epoch), Epoch > 0 ->
    case application:get_env(imboy, journal_lease_tenant) of
        {ok, {dedicated, Tenant}} when is_binary(Tenant), byte_size(Tenant) > 0 ->
            Timeout = application:get_env(imboy_journal, default_timeout, 5000),
            try imboy_journal:group_member_status(Group, Tenant, Epoch, Actor, Timeout) of
                {ok, {ok, active, 1}, _} -> ok;
                %% PG only contains the initial membership generation until
                %% rejoin projection is implemented. Never reuse that floor.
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
current_member(_, _, _) ->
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
    <<"SELECT cutover_epoch,pg_high_water_seq,member_baseline::text AS member_baseline ",
        "FROM public.msg_journal_c2g_cutover WHERE group_id=$1">>.

decode_baseline(Encoded) ->
    maps:fold(
        fun(Uid, #{<<"muted_until_ms">> := Mute}, Acc) ->
            Acc#{
                binary_to_integer(Uid) => #{version => 1, status => active, muted_until_ms => Mute}
            }
        end,
        #{},
        jsone:decode(Encoded)
    ).
