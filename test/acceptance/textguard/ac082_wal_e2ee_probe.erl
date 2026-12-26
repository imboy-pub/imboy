%% Acceptance-only driver. Run inside an independently owned local release.
-module(ac082_wal_e2ee_probe).
-export([run/3, check_text/2, get_info/2]).

-define(REQS, ac082_detector_requests).
-define(CONTROL, <<"ac082 ordinary profile sign">>).

run(Transport, CipherFile, Mid) when Transport =:= http; Transport =:= grpc ->
    ensure_owned(),
    {ok, Bytes} = file:read_file(CipherFile),
    [Session, Cipher] = binary:split(binary:part(Bytes, 0, byte_size(Bytes) - 1), <<"\t">>),
    true = byte_size(Cipher) >= 64,
    true = byte_size(Cipher) =< 65536,
    true = re:run(Mid, <<"^[0-9a-f-]{36}$">>, [{capture, none}]) =:= match,
    Timeout = 5000,
    Owner = new_account(),
    Peer = new_account(),
    %% Reuse the real account / group cutover pattern in msg_delivery_SUITE.
    {ok, Gid} = group_logic:add(0, Owner, 1, [integer_to_binary(Peer)]),
    {ok, #{<<"cutover_epoch">> := Epoch}} = msg_journal_c2g_cutover_repo:prepare(Gid),
    {ok, _} = msg_journal_c2g_cutover_logic:activate(Gid, Epoch, 15000),
    ok = group_logic:set_e2ee_mode(Owner, Gid, 1),
    {ok, 1} = group_ds:e2ee_mode(Gid),
    Port = ranch:get_port(imboy_listener),
    true = Port =:= application:get_env(imboy, http_port, undefined),
    with_detector(Transport, fun(Count) ->
        Outcome = user_logic:update(Owner, <<"sign">>, ?CONTROL),
        true = element(1, Outcome) =:= ok,
        [{request, 1}, {<<"sign">>, BodyDigest}] = Count(),
        BodyDigest = digest(?CONTROL),
        Before = moderation_shadow:status(),
        0 = maps:get(queued, Before),
        0 = maps:get(running, Before),
        Reviews = review_count(),
        S = open_socket(Port, Owner),
        try
            R = open_socket(Port, Peer),
            try
                check_delivery(
                    S, R, Mid, Gid, Epoch, Session, Cipher, Timeout, Count, Before, Reviews
                )
            after
                close(R)
            end
        after
            close(S)
        end
    end).

ensure_owned() ->
    {ok, {dedicated, <<"ac082", _/binary>>}} = application:get_env(imboy, journal_lease_tenant),
    <<"ac082", _/binary>> = atom_to_binary(node(), utf8),
    <<"local">> = imboy_env:current(),
    {127, 0, 0, 1} = application:get_env(imboy, listen_ip, undefined),
    {ok, [#{<<"db">> := <<"ac082_owned", _/binary>>, <<"sid">> := Sid}]} =
        elib_pg:query(
            <<
                "SELECT current_database() AS db, system_identifier::text AS sid "
                "FROM pg_control_system()"
            >>,
            []
        ),
    Sid = list_to_binary(os:getenv("AC082_PG_SYSTEM_ID")),
    {ok, [#{<<"m">> := 397}]} = elib_pg:query(
        <<
            "SELECT max(version) AS m "
            "FROM schema_migrations_history"
        >>,
        []
    ),
    case os:getenv("IMBOY_E2EE_MODE") of
        "required" ->
            true = imboy_policy:message_encryption_required();
        "optional" ->
            true = imboy_policy:e2ee_enabled(),
            false = imboy_policy:message_encryption_required()
    end,
    ok.

new_account() ->
    Suffix = binary:decode_unsigned(crypto:strong_rand_bytes(4)) rem 100000000,
    Mobile = iolist_to_binary(io_lib:format("138~8..0B", [Suffix])),
    Password = <<(binary:encode_hex(crypto:strong_rand_bytes(12)))/binary, "!a1">>,
    {ok, _} = passport_logic:signup(Mobile, Password, <<".@example.com">>, #{}),
    #{<<"id">> := Uid} = user_repo:find_by_mobile(Mobile, <<"id">>),
    Uid.

with_detector(Transport, Fun) ->
    Previous = application:get_env(imboy, moderation_detector),
    #{mode := PreviousMode} = moderation_shadow:status(),
    ?REQS = ets:new(?REQS, [named_table, public, ordered_set]),
    {Options, Cleanup} = detector(Transport),
    try
        ok = application:set_env(
            imboy,
            moderation_detector,
            [
                {mode, rust},
                {transport, Transport},
                {failure_policy, strict_fail_closed},
                {timeout_ms, 1000},
                {token, binary:encode_hex(crypto:strong_rand_bytes(16))}
                | Options
            ]
        ),
        ok = moderation_shadow:set_mode(rust),
        Fun(fun() -> [O || {_, O} <- ets:tab2list(?REQS)] end)
    after
        Cleanup(),
        ets:delete(?REQS),
        ok = moderation_shadow:set_mode(PreviousMode),
        case Previous of
            {ok, Value} -> application:set_env(imboy, moderation_detector, Value);
            undefined -> application:unset_env(imboy, moderation_detector)
        end
    end.

detector(http) ->
    F = ewh_http_fixture:start(fun(#{path := <<"/v1/check">>, body := Body}) ->
        #{<<"request_id">> := Id, <<"fields">> := Fields} = jsone:decode(Body),
        record([
            #{field_id => Field, text => Text}
         || #{<<"field_id">> := Field, <<"text">> := Text} <- Fields
        ]),
        R = response(Id, length(Fields)),
        {reply, 200, [], jsone:encode(R#{decision => <<"allow">>})}
    end),
    Port = integer_to_binary(ewh_http_fixture:port(F)),
    {[{http_base_url, <<"http://127.0.0.1:", Port/binary>>}], fun() -> ewh_http_fixture:stop(F) end};
detector(grpc) ->
    {ok, L} = gen_tcp:listen(0, [{ip, {127, 0, 0, 1}}]),
    {ok, Port} = inet:port(L),
    ok = gen_tcp:close(L),
    {ok, _} = application:ensure_all_started(grpcbox),
    {ok, Server} = grpcbox:start_server(#{
        grpc_opts => #{
            service_protos => [textguard_pb],
            services => #{'imboy.textguard.v1.TextGuard' => ?MODULE}
        },
        listen_opts => #{ip => {127, 0, 0, 1}, port => Port},
        pool_opts => #{size => 2}
    }),
    {ok, _} = textguard_grpcbox_transport:start(ac082_detector, <<"127.0.0.1">>, Port),
    Conf = [{grpc_channel, ac082_detector}, {grpc_host, <<"127.0.0.1">>}, {grpc_port, Port}],
    {Conf, fun() ->
        textguard_grpcbox_transport:stop(ac082_detector),
        supervisor:terminate_child(grpcbox_services_simple_sup, Server)
    end}.

check_text(Ctx, #{request_id := Id, fields := Fields}) ->
    record(Fields),
    {ok, response(Id, length(Fields)), Ctx}.
get_info(_Ctx, _Req) ->
    error(unexpected_info_probe).

record(Fields) ->
    ets:insert(?REQS, {erlang:unique_integer([monotonic, positive]), {request, length(Fields)}}),
    lists:foreach(
        fun(#{field_id := Field, text := Text}) ->
            ets:insert(?REQS, {erlang:unique_integer([monotonic, positive]), {Field, digest(Text)}})
        end,
        Fields
    ).

response(Id, Count) ->
    #{
        request_id => Id,
        ruleset_revision => binary:copy(<<"a">>, 64),
        generation => <<"1">>,
        normalization_id => <<"imboy-base-v1">>,
        t2s_table_id => <<"test-t2s-v1">>,
        semantics_id => <<"compat-v1">>,
        base_rules_digest => binary:copy(<<"b">>, 64),
        decision => 'ALLOW',
        scan_complete => true,
        hits_truncated => false,
        hits => [],
        fields_checked => Count,
        hit_semantics => <<"literal-all-regex-first-v1">>,
        build_id => <<"ac082-observer">>
    }.

open_socket(Port, Uid) ->
    Did = elib_id:gen("ac082"),
    {ok, _} = user_device_ds:save(elib_dt:now(), Uid, Did, #{
        <<"cos">> => <<"android">>, <<"dvsn">> => <<"ac082">>, <<"dname">> => <<"ac082">>
    }),
    {ok, Epoch} = auth_session_ds:current_epoch(Uid),
    #{<<"token">> := Token} = token_ds:issue_device_session(Uid, Did, Epoch),
    {ok, Pid} = gun:open("127.0.0.1", Port, #{protocols => [http], retry => 0}),
    try
        {ok, http} = gun:await_up(Pid, 5000),
        Ref = gun:ws_upgrade(
            Pid,
            "/api/v1/ws",
            [
                {<<"authorization">>, <<"Bearer ", Token/binary>>}, {<<"did">>, Did}
            ],
            #{protocols => [{<<"imboy-json">>, gun_ws_h}]}
        ),
        case gun:await(Pid, Ref, 5000) of
            {upgrade, [<<"websocket">>], _} -> {Pid, Ref, Did, Uid};
            {response, _, Status, _} -> error({ws_upgrade_rejected, Status});
            _ -> error(ws_upgrade_failed)
        end
    catch
        Class:Reason:Stack ->
            gun:close(Pid),
            erlang:raise(Class, Reason, Stack)
    end.

close({Pid, _, _, _}) -> gun:close(Pid).
send({Pid, Ref, _, _}, Body) -> gun:ws_send(Pid, Ref, {text, Body}).

read_frame({Pid, Ref, _, _}, Match, Deadline) ->
    receive
        {gun_ws, Pid, Ref, {text, <<"pong">>}} ->
            read_frame({Pid, Ref, unused, unused}, Match, Deadline);
        {gun_ws, Pid, Ref, {text, Body}} ->
            Frame = jsone:decode(Body),
            case Match(Frame) of
                true -> Frame;
                false -> read_frame({Pid, Ref, unused, unused}, Match, Deadline)
            end;
        {gun_down, Pid, _, _, _} ->
            error(ws_closed)
    after max(0, Deadline - erlang:monotonic_time(millisecond)) -> error(ws_timeout)
    end.

frame(Socket, Mid, Timeout) ->
    read_frame(
        Socket,
        fun(F) ->
            maps:get(<<"id">>, F, undefined) =:= Mid orelse
                maps:get(<<"in_reply_to">>, F, undefined) =:= Mid
        end,
        erlang:monotonic_time(millisecond) + Timeout
    ).

check_delivery(
    S = {_, _, _, Owner},
    R = {_, _, Did, Peer},
    Mid,
    Gid,
    Epoch,
    Session,
    Cipher,
    T,
    Count,
    Before,
    Reviews
) ->
    Meta = #{
        <<"gid">> => integer_to_binary(Gid),
        <<"e2ee_suite">> => <<"MEGOLM.V1">>,
        <<"protocol">> => <<"megolm">>,
        <<"version">> => 1,
        <<"session_id">> => Session
    },
    Fallback = [
        {msg_store_ds, F, A}
     || {F, A} <- msg_store_ds:module_info(exports),
        F =:= stage orelse F =:= stage_with_sequence
    ],
    true = Fallback =/= [],
    [code:ensure_loaded(M) || M <- [moderation_detector_http, moderation_detector_grpc]],
    Detector = [{M, check, 2} || M <- [moderation_detector_http, moderation_detector_grpc]],
    Trace = Detector ++ Fallback,
    lists:foreach(fun(Mfa) -> 1 = erlang:trace_pattern(Mfa, true, [call_count]) end, Trace),
    try
        check_stage_free(
            Trace,
            S,
            R,
            Mid,
            Gid,
            Epoch,
            Session,
            Cipher,
            T,
            Count,
            Before,
            Reviews,
            Owner,
            Peer,
            Did,
            Meta
        )
    after
        lists:foreach(fun(Mfa) -> erlang:trace_pattern(Mfa, false, [call_count]) end, Trace)
    end.

check_stage_free(
    Trace, S, R, Mid, Gid, Epoch, Session, Cipher, T, Count, Before, Reviews, Owner, Peer, Did, Meta
) ->
    true = is_binary(Session),
    ok = send(
        S,
        jsone:encode(#{
            <<"id">> => Mid,
            <<"type">> => <<"C2G">>,
            <<"from">> => integer_to_binary(Owner),
            <<"to">> => integer_to_binary(Gid),
            <<"msg_type">> => <<"text">>,
            <<"created_at">> => erlang:system_time(millisecond),
            <<"payload">> => Cipher,
            <<"e2ee">> => Meta
        })
    ),
    Sender = frame(S, Mid, T),
    SeqAccept =
        case Sender of
            #{
                <<"type">> := <<"C2G_SERVER_ACK">>,
                <<"in_reply_to">> := Mid,
                <<"conv_seq">> := Seq0
            } when is_integer(Seq0), Seq0 > 0 ->
                Seq0;
            _ ->
                Info = maps:with([<<"type">>, <<"action">>, <<"code">>], Sender),
                Detail =
                    case maps:get(<<"payload">>, Sender, #{}) of
                        #{<<"reason">> := <<"encrypted_message_required">>} ->
                            encrypted_message_required;
                        _ ->
                            unspecified
                    end,
                error({missing_server_ack, Info#{reason => Detail}})
        end,
    #{
        <<"type">> := <<"C2G">>,
        <<"payload">> := Cipher,
        <<"e2ee">> := Meta,
        <<"conv_seq">> := SeqAccept
    } = frame(R, Mid, T),
    EventId = msg_journal_c2g_device_ack:message_event_id(Mid),
    {ok, {ok, Event}, _} = imboy_journal:get_event(EventId, T),
    {ok, #{msg_id := Mid, payload := Cipher, e2ee := Meta}} = msg_journal_c2g_event:decode_event(
        Event
    ),
    ok = send(R, <<"CLIENT_ACK,C2G,", Mid/binary, ",", Did/binary>>),
    #{
        <<"type">> := <<"CLIENT_ACK_CONFIRM">>,
        <<"action">> := <<"CLIENT_ACK_CONFIRM">>,
        <<"id">> := Mid,
        <<"in_reply_to">> := Mid
    } = frame(R, Mid, T),
    Partition = <<"c2gack:", (integer_to_binary(Gid))/binary>>,
    {ok, {ok, Receipts}, _} = imboy_journal:read_partition_page(Partition, 1, 20, T),
    #{partition_seq := Seq} = Event,
    [{ReceiptId, ReceiptSeq}] = [
        {Id, AckSeq}
     || #{
            event_type := <<"sync.c2g_device_ack.v1">>,
            event_id := Id,
            partition_seq := AckSeq,
            payload := Payload
        } <- Receipts,
        binary_to_term(Payload, [safe]) =:= {Gid, Epoch, Peer, Did, EventId, Seq}
    ],
    #{partition_key := MessagePartition} = Event,
    observed = await_checkpoint(MessagePartition, Seq, 50),
    observed = await_checkpoint(Partition, ReceiptSeq, 50),
    SHA = digest(Cipher),
    {ok, [#{<<"content_digest">> := SHA, <<"archive_digest">> := SHA}]} =
        elib_pg:query(
            <<
                "SELECT encode(digest(m.payload#>>'{}','sha256'),'hex') AS content_digest, "
                "encode(digest(s.payload::jsonb#>>'{}','sha256'),'hex') AS archive_digest "
                "FROM msg_c2g m JOIN msg_store s USING(msg_id) "
                "WHERE m.msg_id=$1 AND m.to_id=$2 AND s.group_id=m.to_id"
            >>,
            [Mid, Gid]
        ),
    %% Wait through the existing shadow coordinator's bounded work window; then
    %% compare both queue status and terminal counters, not just an early count.
    timer:sleep(1100),
    Before = moderation_shadow:status(),
    0 = stage_count(Mid),
    lists:foreach(fun(Mfa) -> {call_count, 0} = erlang:trace_info(Mfa, call_count) end, Trace),
    Reviews = review_count(),
    [{request, 1}, {<<"sign">>, Expected}] = Count(),
    Expected = digest(?CONTROL),
    #{
        status => pass,
        msg_id => Mid,
        gid => Gid,
        epoch => Epoch,
        recv_uid => Peer,
        recv_did_sha => digest(Did),
        ciphertext_sha => SHA,
        pg_projected_sha => SHA,
        pg_archive_sha => SHA,
        journal_event_id => EventId,
        journal_partition_seq => Seq,
        journal_ack_seq => ReceiptSeq,
        server_ack => #{in_reply_to => Mid, conv_seq => SeqAccept},
        device_ack => ReceiptId,
        detector_samples => 0,
        detector_check_calls => 0,
        post_shadow_queue => 0,
        review_delta => 0,
        staging_rows => 0
    }.

await_checkpoint(_, _, 0) ->
    error(journal_projection_barrier_timeout);
await_checkpoint(Partition, Seq, Tries) ->
    Query = <<
        "SELECT last_partition_seq AS seq FROM msg_journal_projector_checkpoint "
        "WHERE consumer_id='postgres-projector-v1' AND partition_key=$1"
    >>,
    case elib_pg:query(Query, [Partition]) of
        {ok, [#{<<"seq">> := Observed}]} when Observed >= Seq -> observed;
        {ok, _} ->
            timer:sleep(100),
            await_checkpoint(Partition, Seq, Tries - 1);
        _ ->
            error(journal_projection_checkpoint_query_failed)
    end.

review_count() -> count(<<"SELECT count(*) AS n FROM review_queue">>, []).
stage_count(Mid) ->
    count(<<"SELECT count(*) AS n FROM msg_store_staging WHERE msg_id = $1">>, [Mid]).
count(Query, Args) ->
    {ok, [#{<<"n">> := N}]} = elib_pg:query(Query, Args),
    N.

digest(X) -> binary:encode_hex(crypto:hash(sha256, X), lowercase).
