-module(s2c_backend_ra_checks).
-include_lib("eunit/include/eunit.hrl").
-export([run/1]).

%% Runs in a fresh VM with a private on-disk single-member Ra cluster.
%% Only configuration and the warm-up PG authorization-facts read are replaced.
run(Dir) ->
    {ok, _} = imboy_journal_single_recovery_tests:open_store(Dir, [
        {required_consumers, [<<"fixture-pg">>]}
    ]),
    Tenant = <<"test-223">>,
    Epoch = 9,
    Actor = 70,
    Peer = 71,
    G = 60,
    application:set_env(imboy, journal_lease_tenant, {dedicated, Tenant}),
    ok = meck:new(config_ds, [non_strict, no_link]),
    Key = crypto:strong_rand_bytes(32),
    meck:expect(config_ds, env, fun(jwt_key, _) -> Key end),
    ok = meck:new(msg_journal_lease_repo, [non_strict, no_link]),
    meck:expect(msg_journal_lease_repo, read, fun(_, _, _, _, _) ->
        {ok, #{
            now_ms => erlang:system_time(millisecond),
            profile => [],
            capabilities => [],
            group_policy_frozen => true
        }}
    end),
    Source = <<"c2c:70:71">>,
    Group = <<"c2g:60">>,
    {ok, {ok, _}, _} = imboy_journal:activate_partition_cutover(
        Source, Tenant, Epoch, 1, 1, 0, 5000
    ),
    M = #{version => 1, status => active, muted_until_ms => 0},
    {ok, {ok, Mapping}, _} = imboy_journal:activate_group_baseline(
        G, Tenant, Epoch, 0, #{Actor => M, Peer => M, 72 => M}, 5000
    ),
    State = #{
        current_uid => Actor,
        auth_did => <<"phone">>,
        token_type => <<"tk">>,
        session_epoch => 1,
        journal_session_id => binary:copy(<<"a">>, 64),
        token_expire_at => erlang:system_time(second) + 3600
    },
    {ok, _, CProof} = msg_journal_c2c_lease_cache:prepare(State, Peer, 5000),
    {ok, Auth} = msg_journal_ws_session:attach(State),
    {ok, GProof} = msg_journal_ws_session:group_text_proof(Auth),
    {ok, Absent} = msg_journal_ws_session:attach(
        State#{current_uid => 73, journal_session_id => binary:copy(<<"b">>, 64)}
    ),
    Stamp = <<"2026-12-09T00:00:00.000Z">>,
    C = #{
        msg_id => <<"orig-c">>,
        from_id => Actor,
        to_id => Peer,
        msg_type => <<"text">>,
        action => <<>>,
        payload_json => <<"{\"content\":\"test\"}">>,
        sender_did => <<"phone">>,
        created_at => Stamp,
        server_ts => Stamp,
        accepted_at => Stamp
    },
    {ok, new, Source, 1} = msg_journal_writer:append_context_with_lease(C, Epoch, CProof, 5000),
    GB = #{
        group_id => G,
        from_id => Actor,
        sender_did => <<"phone">>,
        msg_id => <<"orig-g">>,
        text => <<"test">>,
        created_at => erlang:system_time(millisecond)
    },
    {ok, new, 1, _} = msg_journal_writer:append_group_text(GB, Mapping, GProof, 5000),
    NegativeTarget = <<"orig-guarded">>,
    {ok, new, 2, _} = msg_journal_writer:append_group_text(
        GB#{msg_id => NegativeTarget}, Mapping, GProof, 5000
    ),
    [
        {ok, _, _} = imboy_journal:checkpoint(<<"fixture-pg">>, P, N, 5000)
     || {P, N} <- [{Source, 1}, {Group, 2}]
    ],
    %% After warm-up any attempt to obtain new PG facts must make the test fail.
    meck:expect(msg_journal_lease_repo, read, fun(_, _, _, _, _) -> error(unexpected_pg_read) end),
    ok = meck:new(elib_pg, [non_strict, no_link]),
    [
        exercise(Auth, A, S, T, Expected)
     || {A, S, T, Expected} <- [
            {<<"C2C_DEL_EVERYONE">>, Peer, <<"orig-c">>, [Actor, Peer]},
            {<<"C2G_DEL_EVERYONE">>, G, <<"orig-g">>, [Actor, Peer, 72]},
            {<<"C2G_DEL_FOR_ME">>, G, <<"orig-g">>, [Actor]}
        ]
    ],
    {reply, #{<<"action">> := <<"permission_denied">>}} =
        request(Auth, <<"C2C_DEL_EVERYONE">>, Peer, <<"no-source">>, <<"missing">>),
    %% Both identities have valid signed sessions. The revoked actor still
    %% owns a witnessed original, so membership is its failing authority.
    reject_group_actions(Absent, absent, G, Epoch, NegativeTarget),
    {ok, ok, _} = imboy_journal:set_group_member(
        G, Tenant, Epoch, Actor, M#{version => 2, status => revoked}, 5000
    ),
    reject_group_actions(Auth, revoked, G, Epoch, NegativeTarget),
    ?assert(meck:validate(msg_journal_lease_repo)),
    ?assertEqual([], meck:history(elib_pg)),
    io:format(
        "REAL_BACKEND_RA all three operators accepted and reconciled to stored group/peer/private recipients; no PG reads/writes during delete; legacy unproven target explicitly refused~n"
    ),
    case os:getenv("S223_PG_PORT") of
        false -> ok;
        Port -> project_real_pages(list_to_integer(Port))
    end,
    application:stop(imboy_journal).

reject_group_actions(Auth, Status, Group, Epoch, Target) ->
    {ok, Proof = #{tenant := Tenant, actor := Actor}} = msg_journal_ws_session:group_text_proof(
        Auth
    ),
    Before = admission_state(),
    lists:foreach(
        fun(Action) ->
            ?assertMatch(
                {ok, {error, group_delivery_denied}, _},
                imboy_journal:append_s2c_delete(Action, Group, Target, Epoch, Proof, 5000)
            ),
            ?assertMatch(
                {reply, #{<<"id">> := <<"denied">>, <<"action">> := <<"permission_denied">>}},
                request(Auth, Action, Group, Target, <<"denied">>)
            ),
            Id = imboy_journal_s2c_delete:event_id(Tenant, Epoch, Action, Actor, Group, Target),
            ?assertMatch({ok, {error, not_found}, _}, imboy_journal:get_event(Id, 5000)),
            ?assertEqual(Before, admission_state()),
            io:format(
                "REAL_BACKEND_RA_DENIED status=~p action=~s accepted_events_unchanged=true~n",
                [Status, Action]
            )
        end,
        [<<"C2G_DEL_EVERYONE">>, <<"C2G_DEL_FOR_ME">>]
    ).

admission_state() ->
    {ok, Server} = imboy_journal:server_id(),
    Keys = [
        events, idempotency, partition_seq, partition_index, pending_count, pending_payload_bytes
    ],
    {ok, State, _} = ra:consistent_query(Server, {maps, with, [Keys]}, 5000),
    State.

project_real_pages(Port) ->
    ok = meck:unload(elib_pg),
    meck:expect(config_ds, env, fun(sql_driver) -> pgsql end),
    {ok, C} = epgsql:connect(#{
        host => "127.0.0.1",
        port => Port,
        username => "test",
        database => "postgres",
        codecs => [{epgsql_codec_rfc3339_bin, []}]
    }),
    lists:foreach(
        fun(Env) ->
            {ok, SQL} = file:read_file(os:getenv(Env)),
            Results = epgsql:squery(C, SQL),
            ?assertEqual([], [E || E <- Results, element(1, E) =/= ok])
        end,
        ["S223_SCHEMA", "S223_MIGRATION"]
    ),
    [
        meck:new(M, [non_strict, no_link])
     || M <- [pooler, imboy_dependency_guard, elib_log, msg_store_ds]
    ],
    meck:new(message_ds, [passthrough, no_link]),
    meck:expect(imboy_dependency_guard, run, fun(pgsql, F, _) -> F(infinity) end),
    meck:expect(pooler, take_member, fun(_) -> C end),
    meck:expect(pooler, return_member, fun(_, _) -> ok end),
    meck:expect(pooler, return_member, fun(_, _, _) -> ok end),
    meck:expect(elib_log, internal_log, fun(_, _, _, _) -> ok end),
    meck:expect(elib_log, internal_log, fun(_, _, _, _, _) -> ok end),
    meck:expect(msg_store_ds, enqueue, fun(_, _, _) -> ok end),
    meck:expect(message_ds, send_next, fun(_, _, _, _) -> ok end),
    ok = elib_tsid:init(#{dc_id => 0, node_id => 1}),
    CP = <<"s2cdel:c2c:70:71">>,
    GP = <<"s2cdel:c2g:60">>,
    Consumer = <<"fixture-pg">>,
    {ok, {ok, GroupPage}, _} = imboy_journal:read_partition_page(GP, 1, 10, 5000),
    ?assertMatch(
        {error, {delete_notice_stage, _}},
        msg_journal_c2c_projector_callback:project_batch(Consumer, GP, GroupPage)
    ),
    {ok, _, [{<<"2">>, <<"0">>}]} = epgsql:squery(
        C,
        "SELECT (SELECT count(*) FROM msg_c2g),(SELECT count(*) FROM msg_store_staging)"
    ),
    {ok, _, []} = epgsql:squery(C, "ALTER TABLE msg_store_staging DROP CONSTRAINT withhold"),
    lists:foreach(
        fun(P) ->
            {ok, {ok, Page}, _} = imboy_journal:read_partition_page(P, 1, 10, 5000),
            ok = msg_journal_c2c_projector_callback:project_batch(Consumer, P, Page),
            %% Redelivery after PG commit, before downstream checkpoint.
            ok = msg_journal_c2c_projector_callback:project_batch(Consumer, P, Page),
            #{partition_seq := Seq} = lists:last(Page),
            {ok, _, _} = imboy_journal:checkpoint(Consumer, P, Seq, 5000),
            {ok, _, [{Seq}]} = epgsql:equery(
                C,
                "SELECT last_partition_seq FROM msg_journal_projector_checkpoint "
                "WHERE consumer_id=$1 AND partition_key=$2",
                [Consumer, P]
            )
        end,
        [CP, GP]
    ),
    {ok, _, [{<<"0">>, <<"1">>, <<"1">>, <<"6">>, <<"3">>}]} = epgsql:squery(
        C,
        "SELECT (SELECT count(*) FROM msg_c2c),(SELECT count(*) FROM msg_c2g),"
        "(SELECT count(*) FROM msg_c2g_timeline),(SELECT count(*) FROM msg_store_staging),"
        "(SELECT count(*) FROM msg_s2c_delete_tombstone)"
    ),
    {ok, _, [{<<"70">>, <<"60">>, <<"2">>}]} = epgsql:squery(
        C,
        "SELECT m.from_id,m.to_id,t.conv_seq FROM msg_c2g m "
        "JOIN msg_c2g_timeline t ON t.msg_id=m.msg_id WHERE m.msg_id='orig-guarded'"
    ),
    {ok, _, [{70, 70, <<"71">>}, {70, 71, <<"71">>}]} = epgsql:equery(
        C,
        "SELECT from_id,to_id,payload->>'peer_id' FROM msg_store_staging "
        "WHERE action='C2C_DEL_EVERYONE' ORDER BY to_id"
    ),
    ?assertEqual(6, meck:num_calls(message_ds, send_next, 4)),
    epgsql:close(C),
    io:format(
        "REAL_BACKEND_RA_PG group mid-stage failure preserved source and zero notices; reread real WAL; "
        "3 projected tombstones / 6 recipient rows / 6 post-commit sends; actor included and C2C peer scope verified; "
        "denied original and timeline retained; PG + Ra checkpoints aligned~n"
    ).

exercise(Auth, A, S, T, Expected) ->
    {reply, #{<<"action">> := A, <<"id">> := <<"try-1">>, <<"payload">> := #{<<"wal">> := W}}} =
        request(Auth, A, S, T, <<"try-1">>),
    {reply, #{<<"action">> := A, <<"id">> := <<"try-2">>, <<"payload">> := #{<<"wal">> := W}}} =
        request(Auth, A, S, T, <<"try-2">>),
    #{<<"event_id">> := Id, <<"partition">> := P, <<"seq">> := Seq} = W,
    {ok, {ok, Event = #{partition_seq := Seq, partition_key := P, payload := Bin}}, _} =
        imboy_journal:get_event(Id, 5000),
    {ok, ok, _} = imboy_journal:verify_s2c_delete(Event, 5000),
    #{action := A, scope := S, target := T, recipients := Expected} = binary_to_term(Bin, [safe]),
    io:format("~s partition=~s seq=~b recipients=~w duplicate_same_receipt=true~n", [
        A, P, Seq, Expected
    ]).

request(Auth, A, S, T, Id) ->
    msg_s2c_logic:s2c(
        A,
        Id,
        maps:get(current_uid, Auth),
        #{
            journal_auth_context => Auth,
            journal_only => true,
            <<"to">> => integer_to_binary(S),
            <<"payload">> => #{<<"old_msg_id">> => T}
        }
    ).
