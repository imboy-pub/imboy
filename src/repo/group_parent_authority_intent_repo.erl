-module(group_parent_authority_intent_repo).
-moduledoc "Durable reservation and exact replay of a C2G parent authority change.".

-export([
    reserve_tx/5,
    mark_held/4,
    lock_reservation_tx/5,
    verify_departure_projection_tx/6,
    workspace_grants_tx/4,
    stage_tx/6,
    ready/2,
    mark_published/4
]).
-export([
    pending_snapshot/4,
    workspace_refresh_due/2,
    parent_role_backfill_page/1,
    stage_parent_refresh_tx/7,
    channel_grants_tx/4
]).

%% Caller commits the reservation before holding authority in Ra. A different
%% token may advance the revision only after the preceding publication finished.
reserve_tx(Conn, Tenant, Group, Epoch, Token) ->
    %% Separate lock statement before pending lookup sees a fresh READ
    %% COMMITTED snapshot after any contested lock. Exact typed token alone
    %% may advance while the system member receipt is not settled.
    case elib_pg:query(Conn, <<"SELECT id FROM public.\"group\" WHERE id=$1 FOR UPDATE">>, [Group]) of
        {ok, [_]} -> reserve_locked_tx(Conn,Tenant,Group,Epoch,Token);
        _ -> {error,group_parent_intent_conflict}
    end.

reserve_locked_tx(Conn,Tenant,Group,Epoch,Token) ->
    case elib_pg:query(Conn, <<"SELECT 1 FROM public.enterprise_group_system_mutation_intent ",
        "WHERE group_id=$1 AND cutover_epoch=$2 AND settled_at IS NULL AND parent_token<>$3">>,
        [Group,Epoch,Token]) of
        {ok,[]} -> reserve_unblocked_tx(Conn,Tenant,Group,Epoch,Token);
        _ -> {error,group_parent_intent_conflict}
    end.
reserve_unblocked_tx(Conn,Tenant,Group,Epoch,Token) ->
    Sql =
        <<"WITH known AS (SELECT revision,state FROM public.msg_journal_c2g_parent_authority_intent ",
            "WHERE group_id=$1 AND cutover_epoch=$2 AND tenant=$3 AND token=$4), ",
            "created AS (INSERT INTO public.msg_journal_c2g_parent_authority_intent ",
            "(group_id,cutover_epoch,tenant,revision,token,state) ",
            "SELECT cutover.group_id,cutover.cutover_epoch,$3,COALESCE((SELECT max(revision) ",
            "FROM public.msg_journal_c2g_parent_authority_intent WHERE group_id=$1),0)+1,$4,'reserved' ",
            "FROM public.msg_journal_c2g_cutover cutover WHERE group_id=$1 AND cutover_epoch=$2 ",
            "AND NOT EXISTS (SELECT 1 FROM known) ",
            "ON CONFLICT DO NOTHING RETURNING revision,state) ",
            "SELECT revision,state FROM known UNION ALL SELECT revision,state FROM created">>,
    case elib_pg:query(Conn, Sql, [Group, Epoch, Tenant, Token]) of
        {ok, [#{<<"revision">> := Revision, <<"state">> := Status}]} -> {ok, Revision, Status};
        {ok, []} -> {error, group_parent_intent_conflict};
        {error, _} = Error -> Error
    end.

%% Persist the Ra hold only after the ordered command has been acknowledged.
mark_held(Group, Epoch, Revision, Token) ->
    Sql =
        <<"UPDATE public.msg_journal_c2g_parent_authority_intent SET state='held' ",
            "WHERE group_id=$1 AND cutover_epoch=$2 AND revision=$3 AND token=$4 ",
            "AND state IN ('reserved','held')">>,
    update(elib_pg:execute(Sql, [Group, Epoch, Revision, Token])).

%% Serialize duplicate operations before they change authoritative PG data.
lock_reservation_tx(Conn, Group, Epoch, Revision, Token) ->
    Sql =
        <<"SELECT state FROM public.msg_journal_c2g_parent_authority_intent ",
            "WHERE group_id=$1 AND cutover_epoch=$2 AND revision=$3 AND token=$4 FOR UPDATE">>,
    case elib_pg:query(Conn, Sql, [Group, Epoch, Revision, Token]) of
        {ok, [#{<<"state">> := <<"held">>}]} -> ok;
        {ok, [#{<<"state">> := _}]} -> {error, group_parent_intent_already_staged};
        {ok, []} -> {error, group_parent_intent_conflict};
        {error, _} = Error -> Error
    end.

%% Require the exact control sequence and current revoked generation. An
%% earlier projected revoke cannot stand in for the current WAL operation.
verify_departure_projection_tx(Conn, Group, Epoch, Uid, Version, Seq) ->
    Sql =
        <<"SELECT 1 AS exact FROM public.msg_journal_c2g_member_revocation ",
            "WHERE group_id=$1 AND cutover_epoch=$2 AND user_id=$3 AND member_version=$4 ",
            "AND partition_seq=$5 AND NOT public.fn_msg_journal_c2g_current_member(group_id,user_id)">>,
    case elib_pg:query(Conn, Sql, [Group, Epoch, Uid, Version, Seq]) of
        {ok, [#{<<"exact">> := 1}]} -> ok;
        {ok, []} -> {error, group_parent_revocation_not_projected};
        {error, _} = Error -> Error
    end.

%% Use the same live organization/workspace eligibility as the ordinary
%% resource read path. Both the epoch and the member version come from the
%% current projection, and one PG transaction timestamp gives one deadline.
workspace_grants_tx(Conn, Group, Epoch, TtlMs) when is_integer(TtlMs), TtlMs > 0 ->
    Entitlement = organization_resource_access_repo:workspace_predicate_sql(
        <<"scope.workspace_id">>, <<"gm.user_id">>
    ),
    Sql =
        <<"WITH scope AS (SELECT g.id,g.workspace_id,w.status FROM public.\"group\" g ",
            "JOIN public.msg_journal_c2g_cutover cutover ON cutover.group_id=g.id ",
            "JOIN public.workspace w ON w.id=g.workspace_id AND w.status IN ('active','archived') ",
            "WHERE g.id=$1 AND cutover.cutover_epoch=$2 AND g.scope='workspace' AND g.status=1 ",
            "AND NOT EXISTS (SELECT 1 FROM public.channel WHERE discussion_group_id=g.id)), ",
            "eligible AS (SELECT gm.user_id,COALESCE((SELECT max(r.member_version) ",
            "FROM public.msg_journal_c2g_member_rejoin r WHERE r.group_id=gm.group_id ",
            "AND r.cutover_epoch=$2 AND r.user_id=gm.user_id),1) AS version ",
            "FROM scope JOIN public.group_member gm ON gm.group_id=scope.id ",
            "WHERE gm.status=1 AND public.fn_msg_journal_c2g_current_member(gm.group_id,gm.user_id) ",
            "AND ", Entitlement/binary, " LIMIT 5001) ",
            "SELECT scope.status,(extract(epoch FROM transaction_timestamp())*1000)::bigint+$3 AS deadline, ",
            "COALESCE((SELECT jsonb_agg(jsonb_build_array(user_id,version)) FROM eligible),'[]'::jsonb)::text AS members ",
            "FROM scope">>,
    case elib_pg:query(Conn, Sql, [Group, Epoch, TtlMs]) of
        {ok, [#{<<"deadline">> := Deadline, <<"members">> := Json, <<"status">> := Status}]} ->
            case jsone:decode(Json) of
                Entries when is_list(Entries), length(Entries) =< 5000 ->
                    {ok,
                        maps:from_list([
                            {Uid, workspace_grant(Status, Version, Deadline)}
                         || [Uid, Version] <- Entries
                        ])};
                _ ->
                    {error, group_parent_grant_capacity_exceeded}
            end;
        {ok, []} ->
            {error, group_workspace_scope_unavailable};
        {error, _} = Error ->
            Error
    end;
workspace_grants_tx(_, _, _, _) ->
    {error, invalid_group_parent_grants}.

workspace_grant(<<"active">>, Version, Deadline) -> {Version, Deadline};
workspace_grant(<<"archived">>, Version, Deadline) -> {Version, Deadline, read_only}.

channel_grants_tx(Conn, Group, Epoch, TtlMs) when is_integer(TtlMs), TtlMs > 0 ->
    Deadline = micro_community_access_repo:discussion_deadline_sql(
        <<"scope.id">>, <<"gm.user_id">>, <<"scope.deadline">>
    ),
    Sql =
        <<"WITH scope AS (SELECT g.id,(extract(epoch FROM transaction_timestamp())*1000)::bigint+$3 AS deadline ",
            "FROM public.\"group\" g JOIN public.msg_journal_c2g_cutover cutover ON cutover.group_id=g.id ",
            "WHERE g.id=$1 AND cutover.cutover_epoch=$2 AND g.scope='personal' ",
            "AND EXISTS (SELECT 1 FROM public.channel WHERE discussion_group_id=g.id)), ",
            "candidates AS (SELECT gm.user_id,CASE WHEN coalesce(rv.version,0)>coalesce(rj.version,0) ",
            "THEN rv.version-1 ELSE coalesce(rj.version,1) END AS version, ", Deadline/binary,
            " AS until_ms FROM scope JOIN public.group_member gm ON gm.group_id=scope.id ",
            "LEFT JOIN LATERAL (SELECT max(r.member_version) AS version FROM public.msg_journal_c2g_member_rejoin r ",
            "WHERE r.group_id=gm.group_id AND r.cutover_epoch=$2 AND r.user_id=gm.user_id) rj ON true ",
            "LEFT JOIN LATERAL (SELECT max(r.member_version) AS version FROM public.msg_journal_c2g_member_revocation r ",
            "WHERE r.group_id=gm.group_id AND r.cutover_epoch=$2 AND r.user_id=gm.user_id) rv ON true ",
            "WHERE gm.status=1 AND (coalesce(rv.version,0)<=coalesce(rj.version,0) OR gm.role=1)), ",
            "eligible AS (SELECT user_id,version,until_ms FROM candidates WHERE until_ms IS NOT NULL LIMIT 5001) ",
            "SELECT COALESCE((SELECT jsonb_agg(jsonb_build_array(user_id,version,until_ms)) ",
            "FROM eligible),'[]'::jsonb)::text AS members FROM scope">>,
    case elib_pg:query(Conn, Sql, [Group, Epoch, TtlMs]) of
        {ok, [#{<<"members">> := Json}]} ->
            case jsone:decode(Json) of
                Entries when is_list(Entries), length(Entries) =< 5000 ->
                    {ok,
                        maps:from_list([{Uid, {Version, Until}} || [Uid, Version, Until] <- Entries])};
                _ ->
                    {error, group_parent_grant_capacity_exceeded}
            end;
        {ok, []} ->
            {error, group_channel_scope_unavailable};
        {error, _} = Error ->
            Error
    end;
channel_grants_tx(_, _, _, _) ->
    {error, invalid_group_parent_grants}.

%% Write the snapshot in the same transaction as the parent policy mutation.
%% A later retry must recover the recorded body, never rebuild it.
stage_tx(Conn, Group, Epoch, Revision, Token, Grants) when
    is_map(Grants), map_size(Grants) =< 5000
->
    Entries = maps:to_list(Grants),
    case lists:all(fun valid_grant/1, Entries) of
        true -> stage_snapshot(Conn, Group, Epoch, Revision, Token, lists:sort(Entries));
        false -> {error, invalid_group_parent_grants}
    end;
stage_tx(_, _, _, _, _, _) ->
    {error, invalid_group_parent_grants}.

stage_snapshot(Conn, Group, Epoch, Revision, Token, Entries) ->
    Encoded = jsone:encode(lists:map(fun encode_grant/1, Entries)),
    Sql =
        <<"UPDATE public.msg_journal_c2g_parent_authority_intent ",
            "SET state='ready',grants=$5::jsonb WHERE group_id=$1 AND cutover_epoch=$2 ",
            "AND revision=$3 AND token=$4 AND (state='held' OR (state='ready' AND grants=$5::jsonb) ",
            "OR (state='reserved' AND token LIKE 'workspace-refresh:%'))">>,
    update(elib_pg:execute(Conn, Sql, [Group, Epoch, Revision, Token, Encoded])).

stage_parent_refresh_tx(
    Conn, Tenant, Group, Epoch, <<"workspace-refresh:", _/binary>> = Token, TtlMs, ReadGrants
) ->
    case reserve_tx(Conn, Tenant, Group, Epoch, Token) of
        {ok, Revision, <<"reserved">>} ->
            case ReadGrants(Conn, Group, Epoch, TtlMs) of
                {ok, Grants} -> stage_tx(Conn, Group, Epoch, Revision, Token, Grants);
                {error, _} = Error -> Error
            end;
        {ok, _, _} ->
            {error, group_parent_intent_conflict};
        {error, _} = Error ->
            Error
    end.

workspace_refresh_due(AfterGroup, AgeSeconds) ->
    Sql =
        <<"SELECT c.group_id,c.cutover_epoch,i.tenant,g.scope FROM public.msg_journal_c2g_cutover c ",
            "JOIN public.\"group\" g ON g.id=c.group_id ",
            "JOIN LATERAL (SELECT state,tenant,reserved_at FROM public.msg_journal_c2g_parent_authority_intent ",
            "WHERE group_id=c.group_id AND cutover_epoch=c.cutover_epoch ORDER BY revision DESC LIMIT 1) i ON true ",
            "WHERE c.group_id>$1 AND g.status=1 AND i.state='published' AND (g.scope='workspace' OR (g.scope='personal' AND EXISTS (SELECT 1 FROM public.channel ch WHERE ch.discussion_group_id=g.id))) ",
            "AND i.reserved_at<=statement_timestamp()-($2::integer*interval '1 second') ",
            "ORDER BY c.group_id LIMIT 16">>,
    elib_pg:query(Sql, [AfterGroup, AgeSeconds]).

parent_role_backfill_page(AfterGroup) ->
    Sql =
        <<"SELECT c.group_id,c.cutover_epoch,i.tenant, CASE g.scope WHEN 'workspace' THEN 'workspace' ELSE 'channel' END AS role_scope FROM public.msg_journal_c2g_cutover c ",
            "JOIN public.\"group\" g ON g.id=c.group_id ",
            "JOIN LATERAL (SELECT state,tenant FROM public.msg_journal_c2g_parent_authority_intent ",
            "WHERE group_id=c.group_id AND cutover_epoch=c.cutover_epoch ORDER BY revision DESC LIMIT 1) i ON true ",
            "WHERE c.group_id>$1 AND g.status=1 AND i.state='published' AND (g.scope='workspace' ",
            "OR (g.scope='personal' AND EXISTS (SELECT 1 FROM public.channel ch WHERE ch.discussion_group_id=g.id ",
            "AND ch.scope='personal' AND ch.status=1 AND ch.creator_uid=g.owner_uid))) ",
            "ORDER BY c.group_id LIMIT 16">>,
    elib_pg:query(Sql, [AfterGroup]).

valid_grant({Uid, {Version, Until, read_only}}) ->
    valid_grant({Uid, {Version, Until}});
valid_grant({Uid, {Version, Until}}) ->
    lists:all(
        fun(N) -> is_integer(N) andalso N > 0 andalso N =< 16#7fffffffffffffff end,
        [Uid, Version, Until]
    );
valid_grant(_) ->
    false.

encode_grant({Uid, {Version, Until}}) -> [Uid, Version, Until];
encode_grant({Uid, {Version, Until, read_only}}) -> [Uid, Version, Until, <<"read_only">>].

decode_grant([Uid, Version, Until]) -> {Uid, {Version, Until}};
decode_grant([Uid, Version, Until, <<"read_only">>]) -> {Uid, {Version, Until, read_only}}.

ready(AfterGroup, Limit) when
    is_integer(AfterGroup),
    AfterGroup >= 0,
    is_integer(Limit),
    Limit > 0,
    Limit =< 500
->
    Sql =
        <<"SELECT group_id,cutover_epoch,tenant,revision,token,grants::text AS grants ",
            "FROM public.msg_journal_c2g_parent_authority_intent WHERE state='ready' AND group_id>$1 ORDER BY group_id LIMIT $2">>,
    case elib_pg:query(Sql, [AfterGroup, Limit]) of
        {ok, Rows} -> {ok, [decode(Row) || Row <- Rows]};
        {error, _} = Error -> Error
    end.

pending_snapshot(Group, Epoch, Revision, Token) ->
    Sql =
        <<"SELECT group_id,cutover_epoch,tenant,revision,token,state,grants::text AS grants ",
            "FROM public.msg_journal_c2g_parent_authority_intent ",
            "WHERE group_id=$1 AND cutover_epoch=$2 AND revision=$3 AND token=$4">>,
    case elib_pg:query(Sql, [Group, Epoch, Revision, Token]) of
        {ok, [#{<<"state">> := <<"ready">>} = Row]} -> {ok, decode(Row)};
        {ok, [#{<<"state">> := <<"published">>}]} -> {ok, published};
        {ok, _} -> {error, group_parent_intent_conflict};
        {error, _} = Error -> Error
    end.

mark_published(Group, Epoch, Revision, Token) ->
    Sql =
        <<"UPDATE public.msg_journal_c2g_parent_authority_intent SET state='published',grants=NULL ",
            "WHERE group_id=$1 AND cutover_epoch=$2 AND revision=$3 AND token=$4 ",
            "AND state IN ('ready','published')">>,
    update(elib_pg:execute(Sql, [Group, Epoch, Revision, Token])).

decode(#{
    <<"group_id">> := Group,
    <<"cutover_epoch">> := Epoch,
    <<"tenant">> := Tenant,
    <<"revision">> := Revision,
    <<"token">> := Token,
    <<"grants">> := Json
}) ->
    Grants = maps:from_list(lists:map(fun decode_grant/1, jsone:decode(Json))),
    {Tenant, Group, Epoch, Revision, Token, Grants}.

update({ok, 1}) -> ok;
update({ok, 0}) -> {error, group_parent_intent_conflict};
update({error, _} = Error) -> Error.
