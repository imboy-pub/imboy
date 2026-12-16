-module(enterprise_announcement_delivery_state_repo).

-moduledoc "组织公告的已读状态和持久化离线触达队列。".

-export([mark_read_tx/3, enqueue_tx/3, claim_next_tx/1, still_unread_tx/3, finish_tx/4, expire_tx/1]).

-spec mark_read_tx(any(), pos_integer(), pos_integer()) -> ok | {error, term()}.
mark_read_tx(Conn, Id, User) ->
    Sql = <<
        "INSERT INTO public.enterprise_organization_announcement_read (message_id,user_id)"
        " VALUES ($1,$2) ON CONFLICT DO NOTHING"
    >>,
    update(Conn, Sql, [Id, User]).

-spec enqueue_tx(any(), pos_integer(), pos_integer()) -> ok | {error, term()}.
enqueue_tx(Conn, Org, Id) ->
    Sql = <<
        "INSERT INTO public.enterprise_organization_announcement_push (message_id,user_id)"
        " SELECT $2,om.user_id FROM public.organization_member om"
        " JOIN public.\"user\" u ON u.id=om.user_id"
        " WHERE om.organization_id=$1 AND om.status='active' AND u.account_type=0 AND u.status=1"
        " ON CONFLICT DO NOTHING"
    >>,
    update(Conn, Sql, [Org, Id]).

-spec claim_next_tx(any()) -> {ok, none | map()} | {error, term()}.
claim_next_tx(Conn) ->
    Sql = <<
        "WITH candidate AS ("
        " SELECT p.message_id,p.user_id FROM public.enterprise_organization_announcement_push p"
        " WHERE p.state='pending' AND p.created_at >= now() - interval '24 hours'"
        " ORDER BY p.created_at,p.message_id,p.user_id LIMIT 1 FOR UPDATE SKIP LOCKED)"
        " UPDATE public.enterprise_organization_announcement_push p"
        " SET state='dispatching',attempted_at=clock_timestamp()"
        " FROM candidate c,public.enterprise_organization_announcement a"
        " WHERE p.message_id=c.message_id AND p.user_id=c.user_id AND a.id=c.message_id"
        " RETURNING p.message_id,p.user_id,a.organization_id"
    >>,
    case elib_pg:query(Conn, Sql, []) of
        {ok, [Row]} -> {ok, Row};
        {ok, []} -> {ok, none};
        {error, _} = Error -> Error
    end.

-spec still_unread_tx(any(), pos_integer(), pos_integer()) -> boolean() | {error, term()}.
still_unread_tx(Conn, Id, User) ->
    Sql = <<
        "SELECT 1 FROM public.enterprise_organization_announcement_push p"
        " WHERE p.message_id=$1 AND p.user_id=$2 AND p.state='dispatching'"
        " AND p.created_at >= now() - interval '24 hours'"
        " AND NOT EXISTS (SELECT 1 FROM public.enterprise_organization_announcement_read r"
        " WHERE r.message_id=p.message_id AND r.user_id=p.user_id)"
    >>,
    case elib_pg:query(Conn, Sql, [Id, User]) of
        {ok, [_]} -> true;
        {ok, []} -> false;
        {error, _} = Error -> Error
    end.

-spec finish_tx(any(), pos_integer(), pos_integer(), skipped | provider_accepted | unknown) ->
    ok | {error, term()}.
finish_tx(Conn, Id, User, Result) ->
    Sql = <<
        "UPDATE public.enterprise_organization_announcement_push SET state=$3"
        " WHERE message_id=$1 AND user_id=$2 AND state='dispatching'"
    >>,
    update(Conn, Sql, [Id, User, atom_to_binary(Result)]).

-spec expire_tx(any()) -> ok | {error, term()}.
expire_tx(Conn) ->
    Sql = <<
        "WITH obsolete AS (SELECT message_id,user_id FROM public.enterprise_organization_announcement_push"
        " WHERE (state='pending' AND created_at < now() - interval '24 hours')"
        " OR (state='dispatching' AND attempted_at < now() - interval '10 minutes')"
        " LIMIT 128 FOR UPDATE SKIP LOCKED)"
        " UPDATE public.enterprise_organization_announcement_push p"
        " SET state=CASE p.state WHEN 'pending' THEN 'skipped' ELSE 'unknown' END FROM obsolete o"
        " WHERE p.message_id=o.message_id AND p.user_id=o.user_id"
    >>,
    update(Conn, Sql, []).

update(Conn, Sql, Args) ->
    case elib_pg:query(Conn, Sql, Args) of
        {ok, _} -> ok;
        {error, _} = Error -> Error
    end.
