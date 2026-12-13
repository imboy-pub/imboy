-module(organization_journal_departure_repo).
-moduledoc "Persist the exact groups and member tenure for an organization departure.".

-export([reserve_tx/4, lock_current_tx/4, complete_tx/4]).

reserve_tx(Conn, Org, Uid, Token) ->
    case lock_membership(Conn, Org, Uid) of
        {ok, Joined, Status} ->
            case load(Conn, Org, Uid, Joined) of
                {ok, _} = Existing ->
                    Existing;
                {error, departure_missing} when
                    Status =:= <<"active">>; Status =:= <<"suspended">>
                ->
                    reserve_targets(Conn, Org, Uid, Joined, Token);
                {error, departure_missing} ->
                    {error, member_not_active};
                {error, _} = Error ->
                    Error
            end;
        {error, _} = Error ->
            Error
    end.

lock_current_tx(Conn, Org, Uid, Joined) ->
    case lock_membership(Conn, Org, Uid) of
        {ok, Joined, Status} when Status =:= <<"active">>; Status =:= <<"suspended">> ->
            load(Conn, Org, Uid, Joined);
        {ok, _, _} ->
            {error, organization_membership_changed};
        {error, _} = Error ->
            Error
    end.

lock_membership(Conn, Org, Uid) ->
    Sql =
        <<"SELECT COALESCE(joined_at,created_at)::text AS joined_at,status FROM public.organization_member ",
            "WHERE organization_id=$1 AND user_id=$2 FOR UPDATE">>,
    case elib_pg:query(Conn, Sql, [Org, Uid]) of
        {ok, [#{<<"joined_at">> := Joined, <<"status">> := Status}]} -> {ok, Joined, Status};
        {ok, []} -> {error, member_not_active};
        {error, _} = Error -> Error
    end.

load(Conn, Org, Uid, Joined) ->
    Sql =
        <<"SELECT operation_token,targets::text AS targets,completed ",
            "FROM public.organization_journal_departure WHERE organization_id=$1 AND user_id=$2 ",
            "AND joined_at=$3::text::timestamptz FOR UPDATE">>,
    case elib_pg:query(Conn, Sql, [Org, Uid, Joined]) of
        {ok, [#{<<"operation_token">> := Token, <<"targets">> := Json, <<"completed">> := Done}]} ->
            {ok, #{
                joined_at => Joined,
                token => Token,
                targets => jsone:decode(Json),
                completed => Done
            }};
        {ok, []} ->
            {error, departure_missing};
        {error, _} = Error ->
            Error
    end.

reserve_targets(Conn, Org, Uid, Joined, Token) ->
    case workspace_journal_departure_repo:targets_tx(Conn, {organization, Org}, Uid) of
        {ok, []} ->
            {ok, no_journal_groups};
        {ok, Targets} ->
            Sql =
                <<"INSERT INTO public.organization_journal_departure ",
                    "(organization_id,user_id,joined_at,operation_token,targets) ",
                    "VALUES ($1,$2,$3::text::timestamptz,$4,$5::jsonb)">>,
            case elib_pg:execute(Conn, Sql, [Org, Uid, Joined, Token, jsone:encode(Targets)]) of
                {ok, 1} ->
                    {ok, #{
                        joined_at => Joined, token => Token, targets => Targets, completed => false
                    }};
                {error, _} = Error ->
                    Error
            end;
        {error, _} = Error ->
            Error
    end.

complete_tx(Conn, Org, Uid, Joined) ->
    Sql =
        <<"UPDATE public.organization_journal_departure SET completed=true ",
            "WHERE organization_id=$1 AND user_id=$2 AND joined_at=$3::text::timestamptz">>,
    case elib_pg:execute(Conn, Sql, [Org, Uid, Joined]) of
        {ok, 1} -> ok;
        {ok, 0} -> {error, departure_missing};
        {error, _} = Error -> Error
    end.
