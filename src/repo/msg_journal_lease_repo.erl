-module(msg_journal_lease_repo).
-moduledoc "Read the native session and ordinary-pair facts from one authoritative PostgreSQL snapshot.".
-export([read/5]).

%% Read directly from the writable Backend pool. Never sign from cache or a replica.
%% A monitored, read-only query uses the caller's remaining checkout/query budget.
-spec read(pos_integer(), binary(), pos_integer(), non_neg_integer(), integer()) ->
    {ok, map()} | {error, unavailable | denied}.
read(Uid, Did, Ep, Peer, Deadline) ->
    case pooler:take_member(pgsql, max(0, Deadline - erlang:monotonic_time(millisecond))) of
        Conn when is_pid(Conn) -> read_connection(Conn, [Uid, Did, Ep, Peer], Deadline);
        _ -> {error, unavailable}
    end.

read_connection(Conn, Args, Deadline) ->
    %% Pool ownership stays with this caller so an unfinished query can be discarded.
    {Pid, Ref} = spawn_monitor(fun() -> exit({lease_read, query(Conn, Args)}) end),
    receive
        {'DOWN', Ref, process, Pid, {lease_read, {ok, _} = Result}} ->
            pooler:return_member(pgsql, Conn, ok),
            Result;
        {'DOWN', Ref, process, Pid, {lease_read, {error, denied} = Result}} ->
            pooler:return_member(pgsql, Conn, ok),
            Result;
        {'DOWN', Ref, process, Pid, _} ->
            pooler:return_member(pgsql, Conn, fail),
            {error, unavailable}
    after max(0, Deadline - erlang:monotonic_time(millisecond)) ->
        exit(Pid, kill),
        erlang:demonitor(Ref, [flush]),
        pooler:return_member(pgsql, Conn, fail),
        {error, unavailable}
    end.

query(Conn, [Uid, Did, Ep, Peer]) ->
    %% The policy subquery uses the same pgcrypto envelope as config_ds, with
    %% its key passed as a bound parameter. A missing setting uses the trusted
    %% instance preset; a failed read/decrypt is never interpreted as missing.
    Sql = <<
        "WITH policy AS (SELECT key, decode(encode(decrypt(decode(replace(value,"
        "'aes_cbc_',''),'base64'),$5::bytea,'aes-cbc/pad:pkcs'),'escape'),'base64') val"
        " FROM public.config WHERE $4::bigint<>0 AND key IN ('product_profile','capabilities'))"
        " SELECT floor(extract(epoch FROM clock_timestamp())*1000)::bigint AS now_ms,"
        " ARRAY(SELECT val FROM policy WHERE key='product_profile') AS profile,"
        " ARRAY(SELECT val FROM policy WHERE key='capabilities') AS capabilities"
        " WHERE NOT pg_is_in_recovery()"
        " AND EXISTS(SELECT 1 FROM public.\"user\" WHERE id=$1 AND status=1 AND account_type=0)"
        " AND NOT EXISTS(SELECT 1 FROM public.ai_agent WHERE user_id=$1 AND status=1)"
        " AND EXISTS(SELECT 1 FROM public.user_device WHERE user_id=$1 AND device_id=$2"
        " AND status=1 AND device_type IS DISTINCT FROM 'web')"
        " AND COALESCE((SELECT epoch FROM public.user_auth_epoch WHERE user_id=$1),1)=$3::bigint"
        " AND ($4::bigint=0 OR ($4<>$1"
        " AND EXISTS(SELECT 1 FROM public.\"user\" WHERE id=$4 AND status=1 AND account_type=0)"
        " AND NOT EXISTS(SELECT 1 FROM public.ai_agent WHERE user_id=$4 AND status=1)"
        " AND EXISTS(SELECT 1 FROM public.user_friend WHERE from_user_id=$1 AND to_user_id=$4 AND status=1)"
        " AND EXISTS(SELECT 1 FROM public.user_friend WHERE from_user_id=$4 AND to_user_id=$1 AND status=1)"
        " AND NOT EXISTS(SELECT 1 FROM public.user_denylist WHERE (user_id=$1 AND denied_user_id=$4)"
        " OR (user_id=$4 AND denied_user_id=$1))))"
    >>,
    %% epgsql's direct call avoids application trace hooks logging key material.
    case epgsql:equery(Conn, Sql, [Uid, Did, Ep, Peer, config_ds:env(postgre_aes_key, null)]) of
        {ok, _, [{Now, Profile, Capabilities}]} when is_integer(Now), Now > 0 ->
            {ok, #{now_ms => Now, profile => Profile, capabilities => Capabilities}};
        {ok, _, []} ->
            {error, denied};
        _ ->
            {error, unavailable}
    end.
