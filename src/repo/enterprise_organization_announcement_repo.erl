-module(enterprise_organization_announcement_repo).

-moduledoc "组织全员公告原文与独立的组织读取投影。".

-export([insert_tx/6, find_tx/4, page_tx/5]).

-define(PROJECTION,
    "SELECT d.announcement_id,d.message_id,a.payload,a.important,"
    " EXISTS (SELECT 1 FROM public.enterprise_organization_announcement_read r"
    " WHERE r.message_id=a.id AND r.user_id=$2) AS read,"
    " to_char(d.finished_at AT TIME ZONE 'UTC', 'YYYY-MM-DD\"T\"HH24:MI:SS.USZ') AS delivered_at"
    " FROM public.enterprise_announcement_delivery d"
    " JOIN public.enterprise_organization_announcement a"
    " ON (a.id,a.organization_id,a.system_id,a.announcement_id)"
    " = (d.message_id,d.organization_id,d.system_id,d.announcement_id)"
    " WHERE d.organization_id=$1 AND d.target_type='organization' AND d.state='succeeded'"
).

-spec insert_tx(any(), pos_integer(), pos_integer(), binary(), map(), boolean()) ->
    {ok, pos_integer()} | {error, term()}.
insert_tx(Conn, Org, System, Announcement, Payload, Important) ->
    Id = elib_tsid:generate(enterprise_organization_announcement),
    Sql = <<
        "INSERT INTO public.enterprise_organization_announcement"
        " (id,organization_id,system_id,announcement_id,payload,important)"
        " VALUES ($1,$2,$3,$4,$5::jsonb,$6) RETURNING id"
    >>,
    case
        elib_pg:query(Conn, Sql, [Id, Org, System, Announcement, jsone:encode(Payload), Important])
    of
        {ok, [#{<<"id">> := Id}]} -> {ok, Id};
        {error, _} = Error -> Error
    end.

-spec find_tx(any(), pos_integer(), pos_integer(), pos_integer()) ->
    {ok, map()} | {error, term()}.
find_tx(Conn, Org, User, Id) ->
    case elib_pg:query(Conn, <<?PROJECTION, " AND d.message_id=$3">>, [Org, User, Id]) of
        {ok, [Row]} -> {ok, Row};
        {ok, []} -> {error, not_found};
        {error, _} = Error -> Error
    end.

-spec page_tx(
    any(), pos_integer(), pos_integer(), pos_integer(), first | {binary(), pos_integer()}
) -> {ok, [map()]} | {error, term()}.
page_tx(Conn, Org, User, Limit, first) ->
    Sql = <<?PROJECTION, " ORDER BY d.finished_at DESC,d.message_id DESC LIMIT $3">>,
    elib_pg:query(Conn, Sql, [Org, User, Limit]);
page_tx(Conn, Org, User, Limit, {FinishedAt, Id}) ->
    Sql = <<
        ?PROJECTION,
        " AND (d.finished_at,d.message_id) < ($4::text::timestamptz,$5)"
        " ORDER BY d.finished_at DESC,d.message_id DESC LIMIT $3"
    >>,
    elib_pg:query(Conn, Sql, [Org, User, Limit, FinishedAt, Id]).
