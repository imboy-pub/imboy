-module(organization_direct_conversation_repo).
-moduledoc "PostgreSQL persistence for organization-scoped direct conversations.".

-export([active_humans_tx/4, find_or_insert_tx/4, actor_eligible/2, list_for/4]).
-export([pair_organization/3, shared_active_organization/2]).

-spec active_humans_tx(pid(), pos_integer(), pos_integer(), pos_integer()) ->
    {ok, boolean()} | {error, term()}.
active_humans_tx(Conn, Org, First, Second) ->
    case
        elib_pg:query(
            Conn,
            <<"SELECT id FROM public.organization WHERE id=$1 AND status='active' FOR SHARE">>,
            [Org]
        )
    of
        {ok, [_]} ->
            Sql = eligible_sql(<<"IN ($2,$3)">>, <<" FOR SHARE OF m,u">>),
            case elib_pg:query(Conn, Sql, [Org, First, Second]) of
                {ok, Rows} -> {ok, length(Rows) =:= 2};
                {error, _} = Error -> Error
            end;
        {ok, []} ->
            {ok, false};
        {error, _} = Error ->
            Error
    end.

%% @doc Both users are active eligible Human members of one active organization.
%% Used to authorize Olm key claims for organization direct conversations; no
%% friendship is required.
-spec shared_active_organization(integer(), integer()) -> boolean().
shared_active_organization(Uid1, Uid2) when
    is_integer(Uid1), Uid1 > 0, is_integer(Uid2), Uid2 > 0, Uid1 =/= Uid2
->
    Sql = <<
        "SELECT 1 FROM public.organization o",
        " JOIN public.organization_member m1 ON m1.organization_id=o.id",
        "  AND m1.user_id=$1 AND m1.status='active'",
        " JOIN public.organization_member m2 ON m2.organization_id=o.id",
        "  AND m2.user_id=$2 AND m2.status='active'",
        " WHERE o.status='active'",
        " AND EXISTS (SELECT 1 FROM public.\"user\" u1 WHERE u1.id=$1",
        "  AND u1.status=1 AND u1.account_type=0)",
        " AND EXISTS (SELECT 1 FROM public.\"user\" u2 WHERE u2.id=$2",
        "  AND u2.status=1 AND u2.account_type=0)",
        " AND NOT EXISTS (SELECT 1 FROM public.workspace_member wm",
        "  JOIN public.workspace w ON w.id=wm.workspace_id",
        "  WHERE w.organization_id=o.id AND wm.user_id=$1 AND wm.status='active'",
        "  HAVING bool_and(wm.role='guest'))",
        " AND NOT EXISTS (SELECT 1 FROM public.workspace_member wm",
        "  JOIN public.workspace w ON w.id=wm.workspace_id",
        "  WHERE w.organization_id=o.id AND wm.user_id=$2 AND wm.status='active'",
        "  HAVING bool_and(wm.role='guest'))",
        " LIMIT 1"
    >>,
    try elib_pg:query(Sql, [Uid1, Uid2]) of
        {ok, [_ | _]} -> true;
        _ -> false
    catch
        _:_ -> false
    end;
shared_active_organization(_, _) ->
    false.

%% @doc Read-path twin of active_humans_tx/4 for one user, without row locks.
-spec actor_eligible(pos_integer(), pos_integer()) -> {ok, boolean()} | {error, term()}.
actor_eligible(Org, User) ->
    case
        elib_pg:query(<<"SELECT id FROM public.organization WHERE id=$1 AND status='active'">>, [
            Org
        ])
    of
        {ok, [_]} ->
            case elib_pg:query(eligible_sql(<<"= $2">>, <<>>), [Org, User]) of
                {ok, Rows} -> {ok, length(Rows) =:= 1};
                {error, _} = Error -> Error
            end;
        {ok, []} ->
            {ok, false};
        {error, _} = Error ->
            Error
    end.

%% Workspace membership is not required. A member whose every active
%% workspace membership in this organization is the guest role is an
%% external visitor and takes no part in a direct conversation.
eligible_sql(Users, Lock) ->
    <<
        "SELECT m.user_id FROM public.organization_member m",
        " JOIN public.\"user\" u ON u.id=m.user_id",
        " WHERE m.organization_id=$1 AND m.user_id ",
        Users/binary,
        " AND m.status='active' AND u.status=1 AND u.account_type=0",
        " AND NOT EXISTS (",
        "SELECT 1 FROM public.workspace_member wm",
        " JOIN public.workspace w ON w.id=wm.workspace_id",
        " WHERE w.organization_id=m.organization_id AND wm.user_id=m.user_id",
        " AND wm.status='active' HAVING bool_and(wm.role='guest'))",
        " ORDER BY m.user_id",
        Lock/binary
    >>.

-spec find_or_insert_tx(pid(), pos_integer(), pos_integer(), pos_integer()) ->
    {ok, pos_integer()} | {error, term()}.
find_or_insert_tx(Conn, Org, First, Second) ->
    case fetch_id(Conn, Org, First, Second) of
        {ok, undefined} -> insert(Conn, Org, First, Second);
        Existing -> Existing
    end.

insert(Conn, Org, First, Second) ->
    Id = elib_tsid:generate(organization_direct_conversation),
    Sql =
        <<
            "INSERT INTO public.organization_direct_conversation(organization_id,user_id_low,user_id_high,id)"
            " VALUES ($1,$2,$3,$4) ON CONFLICT (organization_id,user_id_low,user_id_high)"
            " DO NOTHING RETURNING id"
        >>,
    case elib_pg:query(Conn, Sql, [Org, First, Second, Id]) of
        {ok, [#{<<"id">> := Id}]} ->
            {ok, Id};
        {ok, []} ->
            %% A competing committed insert is visible to the next statement.
            case fetch_id(Conn, Org, First, Second) of
                {ok, undefined} -> {error, missing_conflicting_conversation};
                Found -> Found
            end;
        {error, _} = Error ->
            Error
    end.

fetch_id(Conn, Org, First, Second) ->
    Sql =
        <<
            "SELECT id FROM public.organization_direct_conversation"
            " WHERE organization_id=$1 AND user_id_low=$2 AND user_id_high=$3"
        >>,
    case elib_pg:query(Conn, Sql, [Org, First, Second]) of
        {ok, [#{<<"id">> := Id}]} -> {ok, Id};
        {ok, []} -> {ok, undefined};
        {error, _} = Error -> Error
    end.

%% @doc Organization that owns conversation `Conv` when `Low`/`High` are exactly
%% its two participants; `not_found` otherwise (including a mismatched pair).
-spec pair_organization(pos_integer(), pos_integer(), pos_integer()) ->
    {ok, pos_integer()} | not_found | {error, term()}.
pair_organization(Conv, Low, High) when
    is_integer(Conv), Conv > 0, is_integer(Low), Low > 0, is_integer(High), High > Low
->
    Sql =
        <<
            "SELECT organization_id FROM public.organization_direct_conversation",
            " WHERE id=$1 AND user_id_low=$2 AND user_id_high=$3"
        >>,
    case elib_pg:query(Sql, [Conv, Low, High]) of
        {ok, [#{<<"organization_id">> := Org}]} when is_integer(Org), Org > 0 -> {ok, Org};
        {ok, []} -> not_found;
        {error, _} = Error -> Error
    end;
pair_organization(_, _, _) ->
    not_found.

%% @doc Newest first, keyset paged by conversation id. `Before` 0 starts the list.
-spec list_for(pos_integer(), pos_integer(), non_neg_integer(), pos_integer()) ->
    {ok, [map()]} | {error, term()}.
list_for(Org, User, Before, Limit) ->
    Sql =
        <<
            "SELECT c.id, c.organization_id, p.id AS peer_user_id,",
            " p.nickname AS peer_nickname, p.avatar AS peer_avatar",
            " FROM public.organization_direct_conversation c",
            " JOIN public.\"user\" p ON p.id=CASE WHEN c.user_id_low=$2",
            " THEN c.user_id_high ELSE c.user_id_low END",
            " WHERE c.organization_id=$1 AND $2 IN (c.user_id_low,c.user_id_high)",
            " AND ($3::bigint=0 OR c.id<$3::bigint) ORDER BY c.id DESC LIMIT $4::int"
        >>,
    elib_pg:query(Sql, [Org, User, Before, Limit]).
