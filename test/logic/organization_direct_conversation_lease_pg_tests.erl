-module(organization_direct_conversation_lease_pg_tests).
-moduledoc """
Organization direct conversation lease facts gate against a disposable
PostgreSQL database: an active conversation pair in an active organization
qualifies, while suspended, removed, non-member, mismatched-pair and retired
device/session facts are denied.
""".

-include_lib("eunit/include/eunit.hrl").

-define(BAND, 900000000000000000).

lease_pg_facts_gate_test_() ->
    {timeout, 900, fun() ->
        State = inttest_marker_db:provision(#{
            env_prefix => <<"INTBE04_INTTEST">>,
            candidate_template => true,
            connect_extra => #{codecs => [{epgsql_codec_rfc3339_bin, []}]}
        }),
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

facts_gate(Conn) ->
    Owner = ?BAND + 1,
    Peer = ?BAND + 2,
    Suspended = ?BAND + 3,
    Removed = ?BAND + 4,
    Outsider = ?BAND + 5,
    Org = ?BAND + 100,
    ConvAP = ?BAND + 201,
    ConvAS = ?BAND + 202,
    ConvAR = ?BAND + 203,
    ConvAO = ?BAND + 204,
    DidOwner = <<"orgdm-lease-owner">>,
    DidPeer = <<"orgdm-lease-peer">>,
    DidSuspended = <<"orgdm-lease-suspended">>,
    ok = seed_users(Conn, [Owner, Peer, Suspended, Removed, Outsider]),
    ok = seed_org(Conn, Org, Owner),
    ok = seed_member(Conn, Org, Peer, <<"member">>, <<"active">>),
    ok = seed_member(Conn, Org, Suspended, <<"member">>, <<"suspended">>),
    ok = seed_member(Conn, Org, Removed, <<"member">>, <<"removed">>),
    ok = seed_device(Conn, Owner, DidOwner),
    ok = seed_device(Conn, Peer, DidPeer),
    ok = seed_device(Conn, Suspended, DidSuspended),
    ok = seed_conversation(Conn, ConvAP, Org, Owner, Peer),
    ok = seed_conversation(Conn, ConvAS, Org, Owner, Suspended),
    ok = seed_conversation(Conn, ConvAR, Org, Owner, Removed),
    ok = seed_conversation(Conn, ConvAO, Org, Owner, Outsider),

    %% pair lookup
    ?assertEqual(
        {ok, Org},
        organization_direct_conversation_repo:pair_organization(
            ConvAP, min(Owner, Peer), max(Owner, Peer)
        )
    ),
    ?assertEqual(
        not_found,
        organization_direct_conversation_repo:pair_organization(
            ConvAP, min(Owner, Suspended), max(Owner, Suspended)
        )
    ),
    ?assertEqual(
        not_found,
        organization_direct_conversation_repo:pair_organization(
            ConvAP, max(Owner, Peer), min(Owner, Peer)
        )
    ),

    %% Olm claim predicate: any two active eligible members of one active org.
    ?assertEqual(
        true,
        organization_direct_conversation_repo:shared_active_organization(Owner, Peer)
    ),
    ?assertEqual(
        false,
        organization_direct_conversation_repo:shared_active_organization(Owner, Suspended)
    ),
    ?assertEqual(
        false,
        organization_direct_conversation_repo:shared_active_organization(Owner, Removed)
    ),
    ?assertEqual(
        false,
        organization_direct_conversation_repo:shared_active_organization(Owner, Outsider)
    ),

    %% active pair, both directions
    ?assertMatch(
        {ok, #{now_ms := Now, profile := _, capabilities := _, features := _}} when
            is_integer(Now) andalso Now > 0,
        msg_journal_lease_repo:read_organization_direct(
            Owner, DidOwner, 1, Peer, ConvAP, deadline()
        )
    ),
    ?assertMatch(
        {ok, #{now_ms := _}},
        msg_journal_lease_repo:read_organization_direct(
            Peer, DidPeer, 1, Owner, ConvAP, deadline()
        )
    ),

    %% session epoch and device must match
    ?assertEqual(
        {error, denied},
        msg_journal_lease_repo:read_organization_direct(
            Owner, DidOwner, 2, Peer, ConvAP, deadline()
        )
    ),
    ?assertEqual(
        {error, denied},
        msg_journal_lease_repo:read_organization_direct(
            Owner, <<"other-device">>, 1, Peer, ConvAP, deadline()
        )
    ),

    %% suspended / removed / outsider peers and pair mismatch
    ?assertEqual(
        {error, denied},
        msg_journal_lease_repo:read_organization_direct(
            Owner, DidOwner, 1, Suspended, ConvAS, deadline()
        )
    ),
    ?assertEqual(
        {error, denied},
        msg_journal_lease_repo:read_organization_direct(
            Owner, DidOwner, 1, Removed, ConvAR, deadline()
        )
    ),
    ?assertEqual(
        {error, denied},
        msg_journal_lease_repo:read_organization_direct(
            Owner, DidOwner, 1, Outsider, ConvAO, deadline()
        )
    ),
    ?assertEqual(
        {error, denied},
        msg_journal_lease_repo:read_organization_direct(
            Owner, DidOwner, 1, Peer, ConvAS, deadline()
        )
    ),

    %% retired device is denied
    ok = exec(
        Conn,
        <<"UPDATE public.user_device SET status=0 WHERE user_id=$1 AND device_id=$2">>,
        [Owner, DidOwner]
    ),
    ?assertEqual(
        {error, denied},
        msg_journal_lease_repo:read_organization_direct(
            Owner, DidOwner, 1, Peer, ConvAP, deadline()
        )
    ),
    ok.

seed_users(Conn, Users) ->
    lists:foreach(
        fun(Uid) ->
            ok = exec(
                Conn,
                <<
                    "INSERT INTO public.\"user\"(id,password,account,nickname,avatar,email,mobile,reg_ip,reg_cosv)",
                    " VALUES ($1,'x',$2,$3,'',NULL,NULL,'127.0.0.1','x')"
                >>,
                [Uid, <<"orgdm-lease-", (integer_to_binary(Uid))/binary>>, <<"lease">>]
            )
        end,
        Users
    ),
    ok.

seed_org(Conn, Org, Owner) ->
    exec(
        Conn,
        <<"INSERT INTO public.organization(id,name,owner_id,status) VALUES ($1,'orgdm-lease',$2,'active')">>,
        [Org, Owner]
    ).

seed_member(Conn, Org, User, Role, Status) ->
    exec(
        Conn,
        <<"INSERT INTO public.organization_member(organization_id,user_id,role,status) VALUES ($1,$2,$3,$4)">>,
        [Org, User, Role, Status]
    ).

seed_device(Conn, User, Did) ->
    Id = User + 500000,
    exec(
        Conn,
        <<
            "INSERT INTO public.user_device(id,user_id,device_id,device_type,status)",
            " VALUES ($1,$2,$3,'android',1)"
        >>,
        [Id, User, Did]
    ).

seed_conversation(Conn, Conv, Org, A, B) ->
    exec(
        Conn,
        <<
            "INSERT INTO public.organization_direct_conversation(id,organization_id,user_id_low,user_id_high)",
            " VALUES ($1,$2,$3,$4)"
        >>,
        [Conv, Org, min(A, B), max(A, B)]
    ).

exec(Conn, Sql, Params) ->
    {ok, _} = epgsql:equery(Conn, Sql, Params),
    ok.

deadline() ->
    erlang:monotonic_time(millisecond) + 10000.
