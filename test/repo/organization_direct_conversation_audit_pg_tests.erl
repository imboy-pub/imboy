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
    ok.

inspect_event(Row) ->
    iolist_to_binary(io_lib:format("~p", [Row])).

exec(Conn, Sql, Params) ->
    {ok, _} = elib_pg:execute(Conn, Sql, Params),
    ok.
