-module(organization_direct_conversation_isolation_pg_tests).
-moduledoc """
Organization direct conversation domain isolation against a disposable
PostgreSQL database.

One pair has both a personal and an organization direct conversation. The
projector writes the conversation keys to staging, the materializer carries
them to msg_c2c, the archive carries them to msg_store, and every personal
read path (inbox, offline, conversation list, history, sync, context,
backfill, reply snippet) excludes the organization row.
""".

-include_lib("eunit/include/eunit.hrl").

-define(KIND, <<"organization_direct">>).
-define(BAND, 900000000000000000).

isolation_pg_test_() ->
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
            projection_and_archive(Conn),
            personal_reads_exclude_organization_rows(Conn),
            scoped_consumers_exclude_organization_rows(Conn)
        after
            try
                pooler:rm_pool(pgsql)
            catch
                _:_ -> ok
            end,
            inttest_marker_db:release(State)
        end
    end}.

projection_and_archive(Conn) ->
    From = ?BAND + 101,
    To = ?BAND + 201,
    Partition = iolist_to_binary([
        <<"c2c:">>, integer_to_binary(From), <<":">>, integer_to_binary(To)
    ]),
    ok = exec(
        Conn,
        <<
            "INSERT INTO public.msg_journal_c2c_cutover",
            "(partition_key,cutover_epoch,journal_start_seq,conv_start_seq,",
            "legacy_high_water_seq,state,activated_at)",
            " VALUES ($1,1,1,1,0,'active',clock_timestamp())"
        >>,
        [Partition]
    ),
    Context = #{
        msg_id => <<"org-p1">>,
        from_id => From,
        to_id => To,
        msg_type => <<"text">>,
        action => <<>>,
        e2ee => null,
        payload_json => <<"{\"text\":\"org secret\"}">>,
        sender_did => <<"did-p1">>,
        created_at => <<"2026-12-15T06:00:00.000Z">>,
        server_ts => <<"2026-12-15T06:00:00.000Z">>,
        accepted_at => <<"2026-12-15T06:00:00.000Z">>,
        expire_at => null,
        reply_to_msg_id => null,
        reply_to_from_id => null,
        reply_snippet => null,
        conversation_kind => ?KIND,
        conversation_id => 777
    },
    {ok, Encoded} = msg_journal_c2c_event:encode(Context),
    Event = Encoded#{
        event_type => <<"message.c2c.accepted">>,
        partition_seq => 1
    },
    ok = msg_journal_c2c_projector_callback:project_batch(
        <<"iso-consumer">>, Partition, [Event]
    ),
    [
        #{
            <<"conversation_kind">> := Kind,
            <<"conversation_id">> := ConvId,
            <<"conv_seq">> := Seq
        }
    ] = query(
        Conn,
        <<"SELECT conversation_kind, conversation_id, conv_seq FROM public.msg_store_staging WHERE msg_id=$1">>,
        [<<"org-p1">>]
    ),
    ?assertEqual(?KIND, Kind),
    ?assertEqual(777, ConvId),
    ?assertEqual(1, Seq),

    %% A replay with a different conversation id is rejected by verify_identity_rows.
    {ok, Changed} = msg_journal_c2c_event:encode(Context#{conversation_id => 888}),
    BadEvent = Changed#{event_type => <<"message.c2c.accepted">>, partition_seq => 1},
    ?assertMatch(
        {error, _},
        msg_journal_c2c_projector_callback:project_batch(
            <<"iso-consumer">>, Partition, [BadEvent]
        )
    ),
    [
        #{
            <<"conversation_kind">> := Kind2,
            <<"conversation_id">> := ConvId2
        }
    ] = query(
        Conn,
        <<"SELECT conversation_kind, conversation_id FROM public.msg_store_staging WHERE msg_id=$1">>,
        [<<"org-p1">>]
    ),
    ?assertEqual(?KIND, Kind2),
    ?assertEqual(777, ConvId2),

    %% materialize staging -> msg_c2c
    [#{<<"id">> := StagingId, <<"available_at">> := Token}] = query(
        Conn,
        <<"SELECT id, available_at::text AS available_at FROM public.msg_store_staging WHERE msg_id=$1">>,
        [<<"org-p1">>]
    ),
    Row = #{
        <<"type">> => <<"c2c">>,
        <<"id">> => StagingId,
        <<"msg_id">> => <<"org-p1">>,
        <<"from_id">> => From,
        <<"to_id">> => To,
        <<"conv_seq">> => 1,
        <<"lease_token">> => Token
    },
    ok = personal_message_order_repo:materialize_journal_staging(Row, 1),
    [
        #{
            <<"conversation_kind">> := MKind,
            <<"conversation_id">> := MConv,
            <<"payload">> := MPayload
        }
    ] = query(
        Conn,
        <<"SELECT conversation_kind, conversation_id, payload FROM public.msg_c2c WHERE msg_id=$1">>,
        [<<"org-p1">>]
    ),
    ?assertEqual(?KIND, MKind),
    ?assertEqual(777, MConv),
    ?assertEqual(
        #{<<"text">> => <<"org secret">>},
        jsone:decode(MPayload, [{object_format, map}])
    ),

    %% archive staging -> msg_store with conversation keys
    ArchiveRow = archive_row(Conn, StagingId),
    ok = msg_archive_repo:archive(ArchiveRow),
    [
        #{
            <<"conversation_kind">> := SKind,
            <<"conversation_id">> := SConv
        }
    ] = query(
        Conn,
        <<"SELECT conversation_kind, conversation_id FROM public.msg_store WHERE msg_id=$1 AND chat_type='c2c'">>,
        [<<"org-p1">>]
    ),
    ?assertEqual(?KIND, SKind),
    ?assertEqual(777, SConv),
    ok.

personal_reads_exclude_organization_rows(Conn) ->
    From = ?BAND + 100,
    To = ?BAND + 200,
    Now = <<"2026-12-15T06:10:00.000Z">>,
    ok = seed_msg_c2c(
        Conn,
        ?BAND + 301,
        From,
        To,
        <<"p-msg">>,
        <<"{\"text\":\"personal\"}">>,
        1,
        Now,
        null,
        null,
        null,
        null
    ),
    ok = seed_msg_c2c(
        Conn,
        ?BAND + 303,
        From,
        To,
        <<"p-reply">>,
        <<"{\"text\":\"reply-cross\"}">>,
        2,
        Now,
        null,
        null,
        <<"e-msg">>,
        <<"leak-cross">>
    ),
    ok = seed_msg_c2c(
        Conn,
        ?BAND + 304,
        From,
        To,
        <<"p-reply-ok">>,
        <<"{\"text\":\"reply-ok\"}">>,
        3,
        Now,
        null,
        null,
        <<"p-msg">>,
        <<"ok-snippet">>
    ),
    ok = seed_msg_c2c(
        Conn,
        ?BAND + 305,
        From,
        To,
        <<"e-msg">>,
        <<"{\"text\":\"org-body\"}">>,
        4,
        Now,
        ?KIND,
        555,
        null,
        null
    ),
    ok = seed_msg_store(
        Conn, ?BAND + 401, From, To, <<"p-store">>, 5, Now, null, null
    ),
    ok = seed_msg_store(
        Conn, ?BAND + 402, From, To, <<"e-store">>, 6, Now, ?KIND, 555
    ),

    %% inbox / offline / conversation list
    PersonalInbox = msg_c2c_ds:read_msg(To, 50, undefined),
    ?assertEqual([<<"p-msg">>, <<"p-reply">>, <<"p-reply-ok">>], msg_ids(PersonalInbox)),
    DeviceInbox = msg_c2c_ds:read_msg_for_device(To, <<>>, 50, undefined),
    ?assertEqual([<<"p-msg">>, <<"p-reply">>, <<"p-reply-ok">>], msg_ids(DeviceInbox)),
    ConversationRows = msg_c2c_ds:read_msg_for_conversation(From, 50, undefined),
    ?assertEqual([<<"p-reply-ok">>], msg_ids(ConversationRows)),
    ?assertEqual({ok, 3}, msg_c2c_repo:count_offline_pending(To, undefined, <<>>)),

    %% reply snippets never resolve across domains
    ReplyCross = find_row(PersonalInbox, <<"p-reply">>),
    ReplyOk = find_row(PersonalInbox, <<"p-reply-ok">>),
    ?assertEqual(null, maps:get(<<"reply_snippet">>, ReplyCross, null)),
    ?assertEqual(<<"ok-snippet">>, maps:get(<<"reply_snippet">>, ReplyOk, null)),

    %% archive reads: history / context / backfill / batch
    {ok, History} = msg_archive_repo:get_history(
        <<"c2c:900000000000000100:900000000000000200">>, 0, 50
    ),
    ?assertEqual([<<"p-store">>], msg_ids(History)),
    {ok, SafeRows, _Head, _Gaps} = msg_archive_repo:safe_history(
        <<"c2c:900000000000000100:900000000000000200">>, 0, 50, <<"c2c">>, From, To
    ),
    ?assertEqual([<<"p-store">>], msg_ids(SafeRows)),
    {ok, BackfillRows, _Next, _More} = msg_archive_repo:backfill(
        <<"c2c:900000000000000100:900000000000000200">>, 0, 50, <<"c2c">>, From, To
    ),
    ?assertEqual([<<"p-store">>], msg_ids(BackfillRows)),
    {ok, Batch} = msg_archive_repo:get_history_batch(
        [{<<"c2c:900000000000000100:900000000000000200">>, 0}], 50
    ),
    ?assertEqual([<<"p-store">>], msg_ids(Batch)),
    {ok, ContextRows} = msg_archive_repo:history_context(
        <<"c2c:900000000000000100:900000000000000200">>,
        <<"p-store">>,
        50,
        <<"c2c">>,
        From,
        From,
        0
    ),
    ?assertEqual([<<"p-store">>], msg_ids(ContextRows)),
    ok.

scoped_consumers_exclude_organization_rows(Conn) ->
    From = ?BAND + 100,
    To = ?BAND + 200,
    Conv = iolist_to_binary([
        <<"c2c:">>, integer_to_binary(From), <<":">>, integer_to_binary(To)
    ]),

    %% find_msg_by_id returns conversation keys without changing other fields.
    {ok, Personal} = msg_c2c_ds:find_msg_by_id(<<"p-msg">>),
    ?assertEqual(null, maps:get(<<"conversation_kind">>, Personal, null)),
    {ok, Enterprise} = msg_c2c_ds:find_msg_by_id(<<"e-msg">>),
    ?assertEqual(?KIND, maps:get(<<"conversation_kind">>, Enterprise)),
    ?assertEqual(555, maps:get(<<"conversation_id">>, Enterprise)),

    %% Personal history accepted-message resolution excludes organization rows.
    Domain = personal_history_ds:domain(),
    {ok, _} = personal_history_repo:insert_authorization_tx(
        Conn, From, Domain, 1, <<"iso-pg">>
    ),
    ok = exec(
        Conn,
        <<
            "UPDATE public.personal_history_authorization SET enabled_at = "
            "'2026-12-15T00:00:00Z'::timestamptz WHERE account_id=$1 AND domain=$2"
        >>,
        [From, Domain]
    ),
    ?assertMatch(
        {ok, #{<<"conv_seq">> := 1}},
        personal_history_repo:find_accepted_message_tx(
            Conn, From, Domain, Conv, <<"p-msg">>
        )
    ),
    ?assertEqual(
        {ok, undefined},
        personal_history_repo:find_accepted_message_tx(
            Conn, From, Domain, Conv, <<"e-msg">>
        )
    ),

    %% Personal action feed resolves personal targets only.
    TsNow = elib_dt:now(),
    ok = seed_msg_c2c(
        Conn,
        ?BAND + 306,
        From,
        To,
        <<"iso-feed-p">>,
        <<"{\"text\":\"personal feed\"}">>,
        7,
        TsNow,
        null,
        null,
        null,
        null
    ),
    ok = seed_msg_c2c(
        Conn,
        ?BAND + 307,
        From,
        To,
        <<"iso-feed-e">>,
        <<"{\"text\":\"org feed\"}">>,
        8,
        TsNow,
        ?KIND,
        556,
        null,
        null
    ),
    {ok, new, _} = c2c_action_receipt_repo:commit_action(
        <<"iso-feed-personal">>, <<"iso-feed-p">>, From, To, <<"revoke">>, 120000, <<>>
    ),
    {ok, new, _} = c2c_action_receipt_repo:commit_action(
        <<"iso-feed-org">>, <<"iso-feed-e">>, From, To, <<"revoke">>, 120000, <<>>
    ),
    {ok, Actions, _, _} = c2c_action_feed_repo:page(From, 0, 10),
    ?assertEqual(2, length(Actions)),
    Targets = [M || {_, M} <- Actions, M =/= null],
    ?assertEqual(
        [<<"iso-feed-p">>],
        [maps:get(<<"msg_id">>, M) || M <- Targets]
    ),

    %% claim_pending carries conversation keys to the archive worker.
    ok = exec(
        Conn,
        <<
            "INSERT INTO public.msg_store_staging",
            "(id,type,msg_id,msg_type,action,e2ee,payload,from_id,to_id,",
            "created_at,server_ts,sender_did,conv_seq,accepted_at,available_at,",
            "conversation_kind,conversation_id)",
            " VALUES ($1,'c2c','org-claim-1','text','',NULL,'{\"text\":\"claim\"}'::jsonb,",
            "$2,$3,NOW(),NOW(),'did-claim',9,NOW(),NOW(),$4,$5)"
        >>,
        [?BAND + 9001, From, To, ?KIND, 556]
    ),
    {ok, Claimed} = msg_store_repo:claim_pending(100, 30),
    [ClaimRow] = [R || R <- Claimed, maps:get(<<"msg_id">>, R, null) =:= <<"org-claim-1">>],
    ?assertEqual(?KIND, maps:get(<<"conversation_kind">>, ClaimRow)),
    ?assertEqual(556, maps:get(<<"conversation_id">>, ClaimRow)),
    ok.

seed_msg_c2c(Conn, Id, From, To, MsgId, Payload, Seq, Ts, Kind, ConvId, ReplyId, Snippet) ->
    exec(
        Conn,
        <<
            "INSERT INTO public.msg_c2c",
            "(id,from_id,to_id,msg_id,msg_type,e2ee,payload,server_ts,created_at,",
            "accepted_at,sender_did,conv_seq,conversation_kind,conversation_id,",
            "reply_to_msg_id,reply_to_from_id,reply_snippet)",
            " VALUES ($1,$2,$3,$4,'text',NULL,$5,$6::text::timestamptz,$6::text::timestamptz,",
            "$6::text::timestamptz,'did-x',$7,$8,$9,$10,$11,$12)"
        >>,
        [
            Id,
            From,
            To,
            MsgId,
            Payload,
            Ts,
            Seq,
            Kind,
            ConvId,
            ReplyId,
            case ReplyId of
                null -> null;
                _ -> From
            end,
            Snippet
        ]
    ).

seed_msg_store(Conn, Id, From, To, MsgId, Seq, Ts, Kind, ConvId) ->
    exec(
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
            iolist_to_binary([
                <<"c2c:">>,
                integer_to_binary(min(From, To)),
                <<":">>,
                integer_to_binary(max(From, To))
            ]),
            Seq,
            MsgId,
            From,
            To,
            <<"{\"text\":\"store-", MsgId/binary, "\"}">>,
            Ts,
            Kind,
            ConvId
        ]
    ).

archive_row(Conn, StagingId) ->
    Sql = <<
        "SELECT type, id, msg_id, msg_type, action, e2ee, payload::text AS payload,",
        " from_id, to_id, created_at, server_ts, accepted_at, sender_did,",
        " expire_at, conv_seq, conversation_kind, conversation_id",
        " FROM public.msg_store_staging WHERE id=$1"
    >>,
    [Row] = query(Conn, Sql, [StagingId]),
    Row.

msg_ids(Rows) ->
    [maps:get(<<"msg_id">>, Row) || Row <- Rows].

find_row(Rows, MsgId) ->
    [Row] = [R || R <- Rows, maps:get(<<"msg_id">>, R, null) =:= MsgId],
    Row.

exec(Conn, Sql, Params) ->
    {ok, _} = elib_pg:execute(Conn, Sql, Params),
    ok.

query(Conn, Sql, Params) ->
    case elib_pg:query(Conn, Sql, Params) of
        {ok, Rows} -> Rows;
        {error, Reason} -> error({isolation_query_failed, Reason})
    end.
