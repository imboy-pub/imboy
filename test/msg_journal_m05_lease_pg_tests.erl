-module(msg_journal_m05_lease_pg_tests).
-include_lib("eunit/include/eunit.hrl").

%% M05: the PG facts gate behind lease issuance (msg_journal_lease_repo)
%% against the real closeout database — friend relation, denylist, account
%% status/type, device status, session epoch, and the AI-agent exclusions.
%% Fixtures use the 90xxxxxxxxxxxxxxx id band and are removed on cleanup.
lease_pg_facts_gate_test_() ->
    {timeout, 900, fun() ->
        State = inttest_marker_db:provision(
            #{
                env_prefix => <<"IMBOY_INTTEST">>,
                connect_extra => #{codecs => [{epgsql_codec_rfc3339_bin, []}]},
                candidate_template => true
            }
        ),
        %% msg_journal_lease_repo reads through the pooler "pgsql" pool:
        %% build the pool against the one-off marker database the same way
        %% eunit_runner:ensure_default_pool builds it for the shared DB.
        %% `server' points at the maintenance database; retarget every
        %% connect at the freshly provisioned marker database.
        Server = (maps:get(server, State))#{database => maps:get(db, State)},
        _ = application:ensure_all_started(pooler),
        try
            pooler:rm_pool(pgsql)
        catch
            _:_ -> ok
        end,
        PoolConf = Server#{
            name => pgsql,
            max_count => 5,
            init_count => 1,
            start_mfa => {epgsql, connect, [Server]}
        },
        {ok, _} = pooler:new_pool(PoolConf),
        %% Warm one member up front so a misconfigured pool fails here with a
        %% clear crash instead of inside the first repo read.
        Member0 = pooler:take_member(pgsql, 10000),
        true = is_pid(Member0),
        pooler:return_member(pgsql, Member0, ok),
        try
            facts_gate(maps:get(conn, State))
        after
            try
                pooler:rm_pool(pgsql)
            catch
                _:_ -> ok
            end,
            inttest_marker_db:release(State)
        end
    end}.

-define(BAND, 900000000000000000).

facts_gate(Conn) ->
    UidA = ?BAND + 1,
    UidB = ?BAND + 2,
    UidBot = ?BAND + 3,
    UidOff = ?BAND + 4,
    Did = <<"m05-pg-device">>,
    ok = seed_user(Conn, UidA, 1, 0),
    ok = seed_user(Conn, UidB, 1, 0),
    ok = seed_user(Conn, UidBot, 1, 0),
    ok = seed_user(Conn, UidOff, 0, 0),
    try
        ok = seed_device(Conn, UidA, Did),
        ok = seed_epoch(Conn, UidA, 2),
        ok = seed_friend(Conn, UidA, UidB),
        ok = seed_friend(Conn, UidB, UidA),

        %% happy path: human pair, active device/epoch, no denylist
        {ok, #{now_ms := _}} = msg_journal_lease_repo:read(UidA, Did, 2, UidB, deadline()),

        %% session scope: Peer = 0 must also pass (no relation checks)
        {ok, #{now_ms := _}} = msg_journal_lease_repo:read(UidA, Did, 2, 0, deadline()),

        %% session epoch mismatch → denied
        {error, denied} = msg_journal_lease_repo:read(UidA, Did, 3, UidB, deadline()),

        %% unfriended peer → denied
        {error, denied} = msg_journal_lease_repo:read(UidA, Did, 2, UidOff, deadline()),

        %% AI-agent peer → denied
        ok = seed_agent(Conn, UidBot),
        {error, denied} = msg_journal_lease_repo:read(UidA, Did, 2, UidBot, deadline()),

        %% denylist in either direction → denied
        ok = seed_deny(Conn, UidA, UidB),
        {error, denied} = msg_journal_lease_repo:read(UidA, Did, 2, UidB, deadline()),
        ok = unseed_deny(Conn, UidA, UidB),
        ok = seed_deny(Conn, UidB, UidA),
        {error, denied} = msg_journal_lease_repo:read(UidA, Did, 2, UidB, deadline()),
        ok = unseed_deny(Conn, UidB, UidA),
        {ok, #{now_ms := _}} = msg_journal_lease_repo:read(UidA, Did, 2, UidB, deadline()),

        %% disabled device → denied
        disable_device(Conn, UidA, Did),
        {error, denied} = msg_journal_lease_repo:read(UidA, Did, 2, UidB, deadline())
    after
        cleanup(Conn, [UidA, UidB, UidBot, UidOff])
    end.

deadline() ->
    erlang:monotonic_time(millisecond) + 5000.

seed_user(Conn, Uid, Status, AccountType) ->
    {ok, _} = elib_pg:execute(
        Conn,
        <<
            "INSERT INTO public.\"user\" (id, account, password, nickname, reg_ip, reg_cosv,"
            " status, account_type, created_at) VALUES"
            " ($1,$2,'x','m05-pg-fixture','127.0.0.1','local',$3,$4,now())"
            " ON CONFLICT (id) DO UPDATE SET status=$3, account_type=$4"
        >>,
        [Uid, <<"m05-pg-", (integer_to_binary(Uid))/binary>>, Status, AccountType]
    ),
    ok.

seed_device(Conn, Uid, Did) ->
    {ok, _} = elib_pg:execute(
        Conn,
        <<
            "INSERT INTO public.user_device (id, user_id, device_id, device_type, status, created_at)"
            " VALUES ($1,$2,$3,'ios',1,now())"
            " ON CONFLICT (id) DO UPDATE SET status=1"
        >>,
        [?BAND + 11, Uid, Did]
    ),
    ok.

disable_device(Conn, Uid, Did) ->
    {ok, _} = elib_pg:execute(
        Conn,
        <<"UPDATE public.user_device SET status=0 WHERE user_id=$1 AND device_id=$2">>,
        [Uid, Did]
    ),
    ok.

seed_epoch(Conn, Uid, Epoch) ->
    {ok, _} = elib_pg:execute(
        Conn,
        <<
            "INSERT INTO public.user_auth_epoch (user_id, epoch, updated_at) VALUES ($1,$2,now())"
            " ON CONFLICT (user_id) DO UPDATE SET epoch=$2, updated_at=now()"
        >>,
        [Uid, Epoch]
    ),
    ok.

seed_friend(Conn, From, To) ->
    {ok, _} = elib_pg:execute(
        Conn,
        <<
            "INSERT INTO public.user_friend (id, from_user_id, to_user_id, status, created_at)"
            " VALUES ($1,$2,$3,1,now()) ON CONFLICT (id) DO UPDATE SET status=1"
        >>,
        [?BAND + 21 + (From rem 10) * 100 + To rem 100, From, To]
    ),
    ok.

seed_deny(Conn, Uid, Denied) ->
    {ok, _} = elib_pg:execute(
        Conn,
        <<
            "INSERT INTO public.user_denylist (id, user_id, denied_user_id, created_at)"
            " VALUES ($1,$2,$3,now())"
        >>,
        [?BAND + 31 + (Uid rem 10) * 100 + Denied rem 100, Uid, Denied]
    ),
    ok.

unseed_deny(Conn, Uid, Denied) ->
    {ok, _} = elib_pg:execute(
        Conn,
        <<"DELETE FROM public.user_denylist WHERE user_id=$1 AND denied_user_id=$2">>,
        [Uid, Denied]
    ),
    ok.

seed_agent(Conn, Uid) ->
    {ok, _} = elib_pg:execute(
        Conn,
        <<
            "INSERT INTO public.ai_agent (user_id, provider, status, created_at)"
            " VALUES ($1,'m05-local',1,now())"
            " ON CONFLICT (user_id) DO UPDATE SET status=1"
        >>,
        [Uid]
    ),
    ok.

cleanup(Conn, Uids) ->
    lists:foreach(
        fun(Uid) ->
            _ = elib_pg:execute(
                Conn,
                <<"DELETE FROM public.user_device WHERE user_id=$1">>,
                [Uid]
            ),
            _ = elib_pg:execute(
                Conn,
                <<"DELETE FROM public.user_auth_epoch WHERE user_id=$1">>,
                [Uid]
            ),
            _ = elib_pg:execute(
                Conn,
                <<"DELETE FROM public.user_friend WHERE from_user_id=$1 OR to_user_id=$1">>,
                [Uid]
            ),
            _ = elib_pg:execute(
                Conn,
                <<"DELETE FROM public.user_denylist WHERE user_id=$1 OR denied_user_id=$1">>,
                [Uid]
            ),
            _ = elib_pg:execute(
                Conn,
                <<"DELETE FROM public.ai_agent WHERE user_id=$1">>,
                [Uid]
            ),
            _ = elib_pg:execute(
                Conn,
                <<"DELETE FROM public.\"user\" WHERE id=$1">>,
                [Uid]
            )
        end,
        Uids
    ),
    ok.
