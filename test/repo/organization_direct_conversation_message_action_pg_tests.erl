-module(organization_direct_conversation_message_action_pg_tests).
-moduledoc """
Disposable PostgreSQL checks for T27 organization direct revoke/delete.
""".

-include_lib("eunit/include/eunit.hrl").

-define(BAND, 930000000000000000).
-define(REPO, organization_direct_conversation_repo).

message_action_pg_test_() ->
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
    ConvKey = conv_key(Actor, Peer),
    ok = exec(
        Conn,
        <<"INSERT INTO public.\"user\" (id,password,account,reg_ip,reg_cosv) VALUES ($1,'x',$2,'127.0.0.1','x'),($3,'x',$4,'127.0.0.1','x')">>,
        [Actor, <<"orgdm-act-actor">>, Peer, <<"orgdm-act-peer">>]
    ),
    ok = exec(
        Conn,
        <<"INSERT INTO public.organization (id,name,owner_id,status) VALUES ($1,'orgdm-act',$2,'active')">>,
        [Org, Actor]
    ),
    ok = exec(
        Conn,
        <<"INSERT INTO public.organization_member (organization_id,user_id,role,status) VALUES ($1,$2,'owner','active'),($1,$3,'member','active') ON CONFLICT (organization_id,user_id) DO NOTHING">>,
        [Org, Actor, Peer]
    ),
    ok = exec(
        Conn,
        <<"INSERT INTO public.organization_direct_conversation (id,organization_id,user_id_low,user_id_high) VALUES ($1,$2,$3,$4)">>,
        [Conv, Org, min(Actor, Peer), max(Actor, Peer)]
    ),
    %% The member trigger stamps visible_since=now(); these members joined long ago.
    ok = exec(
        Conn,
        <<"UPDATE public.organization_direct_conversation_visibility SET visible_since='2026-01-01T00:00:00Z' WHERE organization_id=$1">>,
        [Org]
    ),
    Past = <<"2026-12-15T06:00:00.000Z">>,
    Msg1 = <<"act-msg-1">>,
    Msg2 = <<"act-msg-2">>,
    Msg3 = <<"act-msg-3">>,
    %% msg1/msg2: Actor -> Peer (Peer unread). msg3 is outgoing for Peer.
    ok = seed_store(Conn, ?BAND + 101, Conv, ConvKey, 1, Msg1, Actor, Peer, Past),
    ok = seed_c2c(Conn, ?BAND + 102, Conv, ConvKey, 1, Msg1, Actor, Peer, Past),
    ok = seed_store(Conn, ?BAND + 103, Conv, ConvKey, 2, Msg2, Actor, Peer, Past),
    ok = seed_c2c(Conn, ?BAND + 104, Conv, ConvKey, 2, Msg2, Actor, Peer, Past),
    ok = seed_store(Conn, ?BAND + 105, Conv, ConvKey, 3, Msg3, Peer, Actor, Past),

    %% Peer unread starts at 2 (msg1 + msg2), msg3 is outgoing for Peer.
    #{<<"unread_count">> := 2} = peer_unread(Org, Peer),

    %% Sender revokes msg1: tombstone + domain msg_c2c delete; duplicate idempotent.
    {ok, #{duplicate := false, conv_seq := 1}} =
        ?REPO:message_action(Conv, ConvKey, Actor, Peer, Msg1, revoke, unbounded),
    {ok, #{duplicate := true, conv_seq := 1}} =
        ?REPO:message_action(Conv, ConvKey, Actor, Peer, Msg1, revoke, unbounded),
    ?assertEqual(1, tombstone_count(Conn, ConvKey, Msg1)),
    ?assertEqual(0, c2c_count(Conn, Msg1)),
    {ok, HistoryRows} = ?REPO:history_page(Conv, ConvKey, 0, 20, unbounded),
    ?assertEqual([Msg2, Msg3], [maps:get(<<"msg_id">>, R) || R <- HistoryRows]),
    ?assertEqual(1, peer_unread_new(Org, Peer)),
    %% Marking a revoked message read is rejected.
    ?assertEqual(
        {error, invalid_read_target},
        ?REPO:mark_read(
            Conv, ConvKey, Peer, Actor, <<"did-peer">>, [Msg1], unbounded, Past
        )
    ),

    %% Delete msg2: tombstone + delete; history hides it.
    {ok, #{duplicate := false, conv_seq := 2}} =
        ?REPO:message_action(Conv, ConvKey, Actor, Peer, Msg2, delete, unbounded),
    ?assertEqual(1, tombstone_count(Conn, ConvKey, Msg2)),
    ?assertEqual(0, c2c_count(Conn, Msg2)),
    {ok, HistoryRows2} = ?REPO:history_page(Conv, ConvKey, 0, 20, unbounded),
    ?assertEqual([Msg3], [maps:get(<<"msg_id">>, R) || R <- HistoryRows2]),

    %% Peer cannot revoke/delete Actor's message (owner check first).
    Msg4 = <<"act-msg-4">>,
    ok = seed_store(Conn, ?BAND + 106, Conv, ConvKey, 4, Msg4, Actor, Peer, Past),
    ok = seed_c2c(Conn, ?BAND + 107, Conv, ConvKey, 4, Msg4, Actor, Peer, Past),
    ?assertEqual(
        {error, forbidden},
        ?REPO:message_action(Conv, ConvKey, Peer, Actor, Msg4, revoke, unbounded)
    ),
    ?assertEqual(0, tombstone_count(Conn, ConvKey, Msg4)),
    ?assertEqual(1, c2c_count(Conn, Msg4)),
    ?assertEqual(
        {error, not_found},
        ?REPO:message_action(Conv, ConvKey, Actor, Peer, <<"missing">>, delete, unbounded)
    ),

    %% The personal C2C_DEL_EVERYONE path cannot remove an organization direct
    %% row: the message stays visible and no unaudited tombstone appears.
    ok = msg_operation_ds:delete_c2c_msg(Msg4, Actor),
    ?assertEqual(1, c2c_count(Conn, Msg4)),
    ?assertEqual(0, tombstone_count(Conn, ConvKey, Msg4)),
    {ok, HistoryRows3} = ?REPO:history_page(Conv, ConvKey, 0, 20, unbounded),
    ?assertEqual([Msg3, Msg4], [maps:get(<<"msg_id">>, R) || R <- HistoryRows3]),
    ?assertEqual(1, peer_unread_new(Org, Peer)),
    ok.

peer_unread(Org, Peer) ->
    {ok, Rows} = ?REPO:list_for(Org, Peer, 0, 10),
    [Row] = [R || R <- Rows, maps:get(<<"organization_id">>, R) =:= Org],
    Row.

peer_unread_new(Org, Peer) ->
    #{<<"unread_count">> := N} = peer_unread(Org, Peer),
    N.

tombstone_count(Conn, ConvKey, MsgId) ->
    Tb = msg_s2c_delete_tombstone_tablename(),
    Sql = iolist_to_binary([
        "SELECT count(*) AS count FROM ",
        Tb,
        " WHERE conv_key=$1 AND msg_id=$2 AND hidden_for_uid=0"
    ]),
    {ok, [#{<<"count">> := N}]} = elib_pg:query(Conn, Sql, [ConvKey, MsgId]),
    N.

msg_s2c_delete_tombstone_tablename() ->
    <<"public.msg_s2c_delete_tombstone">>.

c2c_count(Conn, MsgId) ->
    {ok, [#{<<"count">> := N}]} = elib_pg:query(
        Conn,
        <<"SELECT count(*) AS count FROM public.msg_c2c WHERE msg_id=$1">>,
        [MsgId]
    ),
    N.

seed_store(Conn, Id, Conv, ConvKey, Seq, MsgId, From, To, Ts) ->
    Sql = <<
        "INSERT INTO public.msg_store",
        " (id,chat_type,conv_key,conv_seq,msg_id,msg_type,from_id,to_id,group_id,",
        " e2ee,payload,created_at,server_ts,accepted_at,sender_did,",
        " conversation_kind,conversation_id)",
        " VALUES ($1,'c2c',$2,$3,$4,'text',$5,$6,NULL,NULL,$7,",
        " $8::text::timestamptz,$8::text::timestamptz,$8::text::timestamptz,'did-x',",
        "'organization_direct',$9)"
    >>,
    exec(
        Conn,
        Sql,
        [Id, ConvKey, Seq, MsgId, From, To, <<"{\"text\":\"x\"}">>, Ts, Conv]
    ).

seed_c2c(Conn, Id, Conv, _ConvKey, Seq, MsgId, From, To, Ts) ->
    %% msg_c2c mirrors the active formal row and has no conv_key column.
    Sql = <<
        "INSERT INTO public.msg_c2c",
        " (id,conv_seq,msg_id,msg_type,from_id,to_id,e2ee,payload,",
        " created_at,server_ts,accepted_at,sender_did,conversation_kind,conversation_id)",
        " VALUES ($1,$2,$3,'text',$4,$5,NULL,$6,",
        " $7::text::timestamptz,$7::text::timestamptz,$7::text::timestamptz,'did-x',",
        "'organization_direct',$8)"
    >>,
    exec(
        Conn,
        Sql,
        [Id, Seq, MsgId, From, To, <<"{\"text\":\"x\"}">>, Ts, Conv]
    ).

conv_key(A, B) ->
    iolist_to_binary([
        <<"c2c:">>, integer_to_binary(min(A, B)), <<":">>, integer_to_binary(max(A, B))
    ]).

exec(Conn, Sql, Params) ->
    case elib_pg:execute(Conn, Sql, Params) of
        {ok, _} -> ok;
        {error, Reason} -> error({sql_failed, Reason})
    end.
