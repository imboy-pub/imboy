-module(msg_journal_lease_repo).
-moduledoc "Read session and ordinary-pair facts from one authoritative PostgreSQL snapshot.".
-export([native_handshake_status/4]).
-export([read/5, read_rtc/5, read_web_session/5]).

%% Read directly from the writable Backend pool. Never sign from cache or a replica.
%% A monitored, read-only query uses the caller's remaining checkout/query budget.
-spec read(pos_integer(), binary(), pos_integer(), non_neg_integer(), integer()) ->
    {ok, map()} | {error, unavailable | denied}.
read(Uid, Did, Ep, Peer, Deadline) ->
    read(Uid, Did, Ep, Peer, Deadline, false).

-spec read_rtc(pos_integer(), binary(), pos_integer(), pos_integer(), integer()) ->
    {ok, map()} | {error, unavailable | denied}.
read_rtc(Uid, Did, Ep, Peer, Deadline) ->
    read(Uid, Did, Ep, Peer, Deadline, true).

-spec read_web_session(pos_integer(), binary(), pos_integer(), pos_integer(), integer()) ->
    {ok, map()} | {error, unavailable | denied}.
read_web_session(Uid, Did, Ep, DeviceRowId, Deadline) when
    is_integer(Uid),
    Uid > 0,
    is_binary(Did),
    Did =/= <<>>,
    is_integer(Ep),
    Ep > 0,
    is_integer(DeviceRowId),
    DeviceRowId > 0,
    is_integer(Deadline)
->
    read_pool({web_session, Uid, Did, Ep, DeviceRowId}, Deadline);
read_web_session(_, _, _, _, _) ->
    {error, denied}.

read(Uid, Did, Ep, Peer, Deadline, IncludeRtc) ->
    read_pool([Uid, Did, Ep, Peer, IncludeRtc], Deadline).

-spec native_handshake_status(pos_integer(), binary(), pos_integer(), integer()) ->
    active | {revoked, binary()} | unavailable.
native_handshake_status(Uid, Did, Epoch, Deadline) ->
    case read_pool({native_handshake, Uid, Did, Epoch}, Deadline) of
        {ok, #{status := Status}} -> Status;
        _ -> unavailable
    end.

read_pool(Args, Deadline) ->
    try pooler:take_member(pgsql, max(0, Deadline - erlang:monotonic_time(millisecond))) of
        Conn when is_pid(Conn) -> read_connection(Conn, Args, Deadline);
        _ -> {error, unavailable}
    catch
        exit:_ -> {error, unavailable}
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

%% Check the Web device row that the token actually names. A replacement
%% row with the same DID must not authorize the retired session.
query(Conn, {native_handshake, Uid, Did, Epoch}) ->
    Sql =
        <<"SELECT EXISTS (SELECT 1 FROM public.user_device WHERE user_id=$1 ",
            "AND device_id=$2 AND status=1 AND device_type IS DISTINCT FROM 'web'), ",
            "coalesce((SELECT epoch FROM public.user_auth_epoch WHERE user_id=$1),1) > $3::bigint">>,
    case epgsql:equery(Conn, Sql, [Uid, Did, Epoch]) of
        {ok, _, [{false, _}]} -> {ok, #{status => {revoked, <<"device_revoked">>}}};
        {ok, _, [{true, true}]} -> {ok, #{status => {revoked, <<"session_revoked">>}}};
        {ok, _, [{true, false}]} -> {ok, #{status => active}};
        _ -> {error, unavailable}
    end;
query(Conn, {web_session, Uid, Did, Ep, DeviceRowId}) ->
    Sql = <<
        "SELECT NOT pg_is_in_recovery() AS writable,"
        " floor(extract(epoch FROM clock_timestamp())*1000)::bigint AS now_ms,"
        " EXISTS (SELECT 1 FROM public.\"user\""
        " WHERE id=$1 AND status IN (1,2) AND account_type=0)"
        " AND EXISTS (SELECT 1 FROM public.user_device WHERE user_id=$1"
        " AND device_id=$2 AND id=$4 AND status=1 AND device_type='web')"
        " AND COALESCE((SELECT epoch FROM public.user_auth_epoch WHERE user_id=$1),1)=$3::bigint"
    >>,
    case epgsql:equery(Conn, Sql, [Uid, Did, Ep, DeviceRowId]) of
        {ok, _, [{true, Now, true}]} when is_integer(Now), Now > 0 ->
            {ok, #{now_ms => Now}};
        {ok, _, [{true, _, false}]} ->
            {error, denied};
        _ ->
            {error, unavailable}
    end;
query(Conn, [Uid, Did, Ep, Peer, IncludeRtc]) ->
    %% The policy subquery uses the same pgcrypto envelope as config_ds, with
    %% its key passed as a bound parameter. A missing setting uses the trusted
    %% instance preset; a failed read/decrypt is never interpreted as missing.
    PolicyReady =
        <<"coalesce((SELECT frozen FROM public.msg_journal_c2g_policy_fence WHERE singleton),false)">>,
    Sql = <<
        "WITH policy AS (SELECT key, decode(encode(decrypt(decode(replace(value,"
        "'aes_cbc_',''),'base64'),$5::bytea,'aes-cbc/pad:pkcs'),'escape'),'base64') val"
        " FROM public.config WHERE ($4::bigint<>0 OR ",
        PolicyReady/binary,
        ") AND (key IN ('product_profile','capabilities') OR ($6::boolean AND key='features')))"
        " SELECT floor(extract(epoch FROM clock_timestamp())*1000)::bigint AS now_ms,"
        " ARRAY(SELECT val FROM policy WHERE key='product_profile') AS profile,"
        " ARRAY(SELECT val FROM policy WHERE key='capabilities') AS capabilities, ",
        " ARRAY(SELECT val FROM policy WHERE key='features') AS features, ",
        PolicyReady/binary,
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
    case
        epgsql:equery(Conn, Sql, [
            Uid, Did, Ep, Peer, config_ds:env(postgre_aes_key, null), IncludeRtc
        ])
    of
        {ok, _, [{Now, Profile, Capabilities, Features, PolicyFrozen}]} when
            is_integer(Now), Now > 0
        ->
            {ok, #{
                now_ms => Now,
                profile => Profile,
                capabilities => Capabilities,
                features => Features,
                group_policy_frozen => PolicyFrozen
            }};
        {ok, _, []} ->
            {error, denied};
        _ ->
            {error, unavailable}
    end.
