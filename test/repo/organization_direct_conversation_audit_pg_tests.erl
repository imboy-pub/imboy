-module(organization_direct_conversation_audit_pg_tests).
-moduledoc """
Disposable PostgreSQL checks for T27 metadata-only audit write and replay.
""".

-include_lib("eunit/include/eunit.hrl").

-define(BAND, 910000000000000000).
-define(AUDIT, organization_direct_conversation_audit).

audit_pg_test_() ->
    {timeout, 900, fun() ->
        State = inttest_marker_db:provision(#{
            env_prefix => <<"INTBE04_INTTEST">>,
            candidate_template => true,
            connect_extra => #{codecs => [{epgsql_codec_rfc3339_bin, []}]}
        }),
        #{host := Host, port := Port, username := User, password := Pass} =
            maps:get(server, State),
        ConnOpts = #{
            host => Host,
            port => Port,
            username => User,
            password => Pass,
            database => maps:get(db, State),
            ssl => false,
            timeout => 10000,
            codecs => [{epgsql_codec_rfc3339_bin, []}]
        },
        _ = application:ensure_all_started(pooler),
        try
            pooler:rm_pool(pgsql)
        catch
            _:_ -> ok
        end,
        {ok, _} = pooler:new_pool(#{
            name => pgsql,
            max_count => 5,
            init_count => 1,
            start_mfa => {epgsql, connect, [ConnOpts]}
        }),
        Member0 = pooler:take_member(pgsql, 10000),
        true = is_pid(Member0),
        pooler:return_member(pgsql, Member0, ok),
        try
            elib_tsid:init(#{dc_id => 1, node_id => 1, dc_bits => 3}),
            Conn = maps:get(conn, State),
            run(Conn)
        after
            try
                pooler:rm_pool(pgsql)
            catch
                _:_ -> ok
            end,
            inttest_marker_db:release(State)
        end
    end}.

run(Conn) ->
    Org = ?BAND + 1,
    Actor = ?BAND + 11,
    Peer = ?BAND + 12,
    Conv = ?BAND + 21,
    ok = exec(
        Conn,
        <<"INSERT INTO public.\"user\" (id,password,account,reg_ip,reg_cosv) VALUES ($1,'x',$2,'127.0.0.1','x'),($3,'x',$4,'127.0.0.1','x')">>,
        [Actor, <<"orgdm-audit-actor">>, Peer, <<"orgdm-audit-peer">>]
    ),
    ok = exec(
        Conn,
        <<"INSERT INTO public.organization (id,name,owner_id,status) VALUES ($1,'orgdm-audit',$2,'active')">>,
        [Org, Actor]
    ),

    {ok, _Id1} = ?AUDIT:record(
        Org,
        Conv,
        <<"conversation.create">>,
        Actor,
        Peer,
        ok,
        null,
        #{<<"text">> => <<"SECRET BODY">>, <<"payload">> => #{<<"text">> => <<"SECRET">>}}
    ),
    {ok, _Id2} = ?AUDIT:record(
        Org,
        null,
        <<"conversation.create">>,
        Peer,
        Actor,
        denied,
        <<"organization_boundary_violation">>,
        #{}
    ),
    {ok, _Id3} = ?AUDIT:record(
        Org,
        Conv,
        <<"message.send">>,
        Actor,
        Peer,
        accepted,
        null,
        #{<<"msg_id">> => <<"audit-msg-1">>, <<"msg_count">> => 1, <<"payload">> => <<"SECRET">>}
    ),

    {ok, Events} = ?AUDIT:replay(Org, Conv, #{<<"size">> => 50}),
    ?assert(length(Events) >= 2),
    Send = [E || E <- Events, maps:get(<<"action">>, E) =:= <<"message.send">>],
    [SendRow | _] = Send,
    SendDetail = maps:get(<<"detail">>, SendRow),
    ?assertEqual(Actor, maps:get(<<"actor_user_id">>, SendDetail)),
    ?assertEqual(Peer, maps:get(<<"peer_user_id">>, SendDetail)),
    ?assertEqual(<<"accepted">>, maps:get(<<"result">>, SendDetail)),
    ?assertEqual(<<"audit-msg-1">>, maps:get(<<"msg_id">>, SendDetail)),
    ?assert(is_integer(maps:get(<<"occurred_at_ms">>, SendDetail))),
    ?assertNotEqual(null, maps:get(<<"created_at">>, SendRow)),
    ?assertNotEqual(nomatch, binary:match(inspect_event(SendRow), <<"message.send">>)),

    %% Neither body nor payload can enter audit detail even if supplied by caller.
    AllText = iolist_to_binary([inspect_event(E) || E <- Events]),
    ?assertEqual(nomatch, binary:match(AllText, <<"SECRET">>)),
    [CreateRow | _] = [E || E <- Events, maps:get(<<"action">>, E) =:= <<"conversation.create">>],
    CreateDetail = maps:get(<<"detail">>, CreateRow),
    ?assertEqual(false, maps:is_key(<<"text">>, CreateDetail)),
    ?assertEqual(false, maps:is_key(<<"payload">>, CreateDetail)),
    ?assertEqual(Actor, maps:get(<<"actor_user_id">>, CreateDetail)),
    ?assertEqual(Peer, maps:get(<<"peer_user_id">>, CreateDetail)),

    {ok, OrgEvents} = ?AUDIT:replay_org(Org, #{<<"size">> => 100}),
    Denied = [
        E
     || E <- OrgEvents,
        maps:get(<<"action">>, E) =:= <<"conversation.create">>,
        maps:get(<<"result">>, maps:get(<<"detail">>, E)) =:= <<"denied">>
    ],
    ?assertMatch([_ | _], Denied),
    ?assertEqual(null, maps:get(<<"resource_id">>, hd(Denied))),

    %% Permission-change metadata (direct member management + directory path).
    {ok, _PermId} = ?AUDIT:record_member_change(
        Org,
        <<"permission.member_suspend">>,
        Actor,
        Peer,
        <<"active">>,
        <<"suspended">>,
        ok,
        null
    ),
    {ok, _DirId} = enterprise_audit_event_repo:append_tx(Conn, Org, #{
        resource_type => <<"organization_member">>,
        resource_id => Peer,
        action => <<"directory.member_status_changed">>,
        actor_user_id => Actor,
        actor_role => <<"human">>,
        detail => #{
            <<"from_status">> => <<"active">>,
            <<"to_status">> => <<"suspended">>,
            <<"text">> => <<"SECRET">>
        }
    }),
    {ok, PermEvents} = ?AUDIT:replay_org(Org, #{<<"size">> => 100}),
    [PermRow | _] = [
        E
     || E <- PermEvents, maps:get(<<"action">>, E) =:= <<"permission.member_suspend">>
    ],
    PermDetail = maps:get(<<"detail">>, PermRow),
    ?assertEqual(Actor, maps:get(<<"actor_user_id">>, PermDetail)),
    ?assertEqual(Peer, maps:get(<<"target_user_id">>, PermDetail)),
    ?assertEqual(<<"active">>, maps:get(<<"from_status">>, PermDetail)),
    ?assertEqual(<<"suspended">>, maps:get(<<"to_status">>, PermDetail)),
    ?assertEqual(<<"ok">>, maps:get(<<"result">>, PermDetail)),
    [DirRow | _] =
        DirRows = [
            E
         || E <- PermEvents,
            maps:get(<<"resource_type">>, E) =:= <<"organization_member">>,
            maps:get(<<"action">>, E) =:= <<"directory.member_status_changed">>
        ],
    ?assertMatch([_ | _], DirRows),
    DirDetail = maps:get(<<"detail">>, DirRow),
    ?assertEqual(false, maps:is_key(<<"text">>, DirDetail)),
    ?assertEqual(false, maps:is_key(<<"payload">>, DirDetail)),
    ?assertEqual(<<"suspended">>, maps:get(<<"to_status">>, DirDetail)),

    %% An audit failure inside a caller transaction never aborts that
    %% transaction (member suspend/remove must not depend on the audit table).
    ok = exec(Conn, <<"BEGIN">>, []),
    {error, _} =
        ?AUDIT:record_tx(
            Conn,
            ?BAND + 777,
            null,
            <<"permission.member_suspend">>,
            Actor,
            Peer,
            ok,
            null,
            #{<<"target_user_id">> => Peer}
        ),
    {ok, _} = elib_pg:query(Conn, <<"SELECT 1 AS alive">>, []),
    {ok, _RestoredId} =
        ?AUDIT:record_tx(
            Conn,
            Org,
            null,
            <<"permission.member_restore">>,
            Actor,
            Peer,
            ok,
            null,
            #{
                <<"target_user_id">> => Peer,
                <<"from_status">> => <<"suspended">>,
                <<"to_status">> => <<"active">>
            }
        ),
    {ok, _} = elib_pg:query(Conn, <<"SELECT 1 AS alive">>, []),
    ok = exec(Conn, <<"ROLLBACK">>, []),
    {ok, EventsAfter} = ?AUDIT:replay_org(Org, #{<<"size">> => 100}),
    ?assertEqual(
        [],
        [
            E
         || E <- EventsAfter,
            maps:get(<<"action">>, E) =:= <<"permission.member_restore">>
        ]
    ),
    ok.

inspect_event(Row) ->
    iolist_to_binary(io_lib:format("~p", [Row])).

exec(Conn, Sql, Params) ->
    {ok, _} = elib_pg:execute(Conn, Sql, Params),
    ok.
