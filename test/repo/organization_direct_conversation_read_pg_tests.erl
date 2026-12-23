-module(organization_direct_conversation_read_pg_tests).
-moduledoc """
Organization direct conversation unread and read-state checks against a
disposable PostgreSQL database.
""".

-include_lib("eunit/include/eunit.hrl").

-define(BAND, 900000000000000000).

read_pg_test_() ->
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
        PoolConf = #{
            name => pgsql,
            max_count => 5,
            init_count => 1,
            start_mfa => {epgsql, connect, [ConnOpts]}
        },
        {ok, _} = pooler:new_pool(PoolConf),
        Member0 = pooler:take_member(pgsql, 10000),
        true = is_pid(Member0),
        pooler:return_member(pgsql, Member0, ok),
        try
            elib_tsid:init(#{dc_id => 1, node_id => 1, dc_bits => 3}),
            Conn = maps:get(conn, State),
            unread_and_mark_read(Conn)
        after
            try
                pooler:rm_pool(pgsql)
            catch
                _:_ -> ok
            end,
            inttest_marker_db:release(State)
        end
    end}.

unread_and_mark_read(Conn) ->
    Org = ?BAND + 1,
    Actor = ?BAND + 11,
    Peer = ?BAND + 12,
    Conv = ?BAND + 21,
    ConvKey = msg_archive_repo:conv_key(<<"c2c">>, Actor, Peer),
    ok = exec(
        Conn,
        <<"INSERT INTO public.\"user\" (id,password,account,reg_ip,reg_cosv) VALUES ($1,'x',$2,'127.0.0.1','x'),($3,'x',$4,'127.0.0.1','x')">>,
        [Actor, <<"orgdm-actor">>, Peer, <<"orgdm-peer">>]
    ),
    ok = exec(
        Conn,
        <<"INSERT INTO public.organization (id,name,owner_id,status) VALUES ($1,'orgdm-read',$2,'active')">>,
        [Org, Actor]
    ),
    ok = exec(
        Conn,
        <<"INSERT INTO public.organization_member (organization_id,user_id,status) VALUES ($1,$2,'active'),($1,$3,'active') ON CONFLICT (organization_id,user_id) DO NOTHING">>,
        [Org, Actor, Peer]
    ),
    ok = exec(
        Conn,
        <<"INSERT INTO public.organization_direct_conversation (id,organization_id,user_id_low,user_id_high) VALUES ($1,$2,$3,$4)">>,
        [Conv, Org, min(Actor, Peer), max(Actor, Peer)]
    ),
    ok = exec(
        Conn,
        <<"INSERT INTO public.organization_direct_conversation_visibility (organization_id,user_id,visible_since) VALUES ($1,$2,'2026-01-01T00:00:00Z'),($1,$3,'2026-01-01T00:00:00Z') ON CONFLICT (organization_id,user_id) DO UPDATE SET visible_since=EXCLUDED.visible_since">>,
        [Org, Actor, Peer]
    ),
    Past = <<"2026-12-15T06:00:00.000Z">>,
    ok = seed_msg_store(
        Conn, ?BAND + 101, Conv, ConvKey, Peer, Actor, <<"read-m1">>, 1, Past
    ),
    ok = seed_msg_store(
        Conn, ?BAND + 102, Conv, ConvKey, Peer, Actor, <<"read-m2">>, 2, Past
    ),
    ok = seed_msg_store(
        Conn, ?BAND + 103, Conv, ConvKey, Actor, Peer, <<"read-m3">>, 3, Past
    ),
    %% A personal row for the same pair must never count toward org unread.
    ok = seed_msg_store(
        Conn, ?BAND + 104, null, ConvKey, Peer, Actor, <<"read-personal">>, 4, Past
    ),

    {ok, [Row0]} = organization_direct_conversation_repo:list_for(Org, Actor, 0, 10),
    ?assertEqual(2, maps:get(<<"unread_count">>, Row0)),
    {ok, [PeerRow0]} = organization_direct_conversation_repo:list_for(Org, Peer, 0, 10),
    ?assertEqual(1, maps:get(<<"unread_count">>, PeerRow0)),

    {ok, [<<"read-m1">>]} = organization_direct_conversation_repo:mark_read(
        Conv, ConvKey, Actor, Peer, <<"did-actor">>, [<<"read-m1">>], unbounded, Past
    ),
    {ok, [Row1]} = organization_direct_conversation_repo:list_for(Org, Actor, 0, 10),
    ?assertEqual(1, maps:get(<<"unread_count">>, Row1)),

    %% Duplicate read is idempotent and never double counts.
    {ok, [<<"read-m1">>]} = organization_direct_conversation_repo:mark_read(
        Conv, ConvKey, Actor, Peer, <<"did-actor">>, [<<"read-m1">>], unbounded, Past
    ),
    {ok, [Row2]} = organization_direct_conversation_repo:list_for(Org, Actor, 0, 10),
    ?assertEqual(1, maps:get(<<"unread_count">>, Row2)),

    %% Marking a message addressed to someone else or another conversation fails.
    ?assertEqual(
        {error, invalid_read_target},
        organization_direct_conversation_repo:mark_read(
            Conv, ConvKey, Actor, Peer, <<"did-actor">>, [<<"read-m3">>], unbounded, Past
        )
    ),
    ?assertEqual(
        {error, invalid_read_target},
        organization_direct_conversation_repo:mark_read(
            Conv, ConvKey, Actor, Peer, <<"did-actor">>, [<<"read-absent">>], unbounded, Past
        )
    ),

    %% Marking the remaining visible incoming message clears unread for Actor.
    {ok, [<<"read-m2">>]} = organization_direct_conversation_repo:mark_read(
        Conv, ConvKey, Actor, Peer, <<"did-actor">>, [<<"read-m2">>], unbounded, Past
    ),
    {ok, [Row3]} = organization_direct_conversation_repo:list_for(Org, Actor, 0, 10),
    ?assertEqual(0, maps:get(<<"unread_count">>, Row3)),
    %% Peer's own unread is untouched by Actor's reads.
    {ok, [PeerRow1]} = organization_direct_conversation_repo:list_for(Org, Peer, 0, 10),
    ?assertEqual(1, maps:get(<<"unread_count">>, PeerRow1)),
    ok.

seed_msg_store(Conn, Id, Conv, ConvKey, From, To, MsgId, Seq, Ts) ->
    Kind =
        case Conv of
            null -> null;
            _ -> <<"organization_direct">>
        end,
    ok = exec(
        Conn,
        <<
            "INSERT INTO public.msg_store",
            "(id,chat_type,conv_key,conv_seq,msg_id,msg_type,from_id,to_id,group_id,",
            "e2ee,payload,created_at,server_ts,accepted_at,sender_did,",
            "conversation_kind,conversation_id)",
            " VALUES ($1,'c2c',$2,$3,$4,'text',$5,$6,NULL,NULL,$7,",
            "$8::text::timestamptz,$8::text::timestamptz,$8::text::timestamptz,'did-x',$9,$10)"
        >>,
        [
            Id,
            ConvKey,
            Seq,
            MsgId,
            From,
            To,
            <<"{\"text\":\"read\",\"peer_id\":", (integer_to_binary(To))/binary, "}">>,
            Ts,
            Kind,
            Conv
        ]
    ).

exec(Conn, Sql, Params) ->
    case elib_pg:execute(Conn, Sql, Params) of
        {ok, _} -> ok;
        {error, Reason} -> error({read_pg_exec_failed, Reason})
    end.
