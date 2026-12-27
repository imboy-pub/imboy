%% Run only through owner_remote.sh in its disposable database and working directory.
-module(receipt_quorum).
-export([run/0]).
-define(K, {<<"postgres-projector-v1">>, <<"c2c:1:2">>}).
-define(R, msg_journal_decision_relay).

run() ->
    ok = application:set_env(imboy_journal, projection_deadline, true),
    Root = filename:absname("."),
    Peers = [start_peer(N) || N <- ["a", "b"]],
    try
        Nodes = [node() | [Node || {ok, _, Node} <- Peers]],
        Members = [{receipt_test, N} || N <- Nodes],
        [
            begin
                {ok, _} = rpc:call(N, application, ensure_all_started, [ra]),
                Dir = filename:join(Root, atom_to_list(N)),
                ok = filelib:ensure_dir(filename:join(Dir, ".keep")),
                {ok, _} = rpc:call(N, ra_system, start, [
                    #{
                        name => receipt_test,
                        names => ra_system:derive_names(receipt_test),
                        data_dir => Dir,
                        wal_data_dir => filename:join(Dir, "wal"),
                        wal_sync_method => datasync
                    }
                ])
            end
         || N <- Nodes
        ],
        exercise(Members)
    after
        [peer:stop(Peer) || {ok, Peer, _} <- Peers]
    end.

start_peer(Suffix) ->
    Paths = lists:append([["-pa", filename:absname(P)] || P <- code:get_path()]),
    peer:start_link(#{
        name => peer:random_name("receipt" ++ Suffix),
        host => "127.0.0.1",
        longnames => true,
        connection => standard_io,
        env => [{"POSTGRES_PASSWORD", false}],
        args => [
            "+S",
            "2:2",
            "-kernel",
            "inet_dist_use_interface",
            "{127,0,0,1}",
            "-setcookie",
            atom_to_list(erlang:get_cookie())
        ] ++ Paths
    }).

connect(Role) ->
    {ok, C} = epgsql:connect(
        "127.0.0.1",
        "pg30_bootstrap",
        os:getenv("POSTGRES_PASSWORD"),
        #{database => "imboy_pg30_isolated", port => list_to_integer(os:getenv("FIXTURE_PORT"))}
    ),
    {ok, [], []} = epgsql:squery(C, "SET ROLE " ++ Role),
    C.

exercise([S | _] = Members) ->
    {Pub, Priv} = crypto:generate_key(eddsa, ed25519),
    Authority = {{<<"lab">>, <<"t">>, <<"line1">>}, Pub},
    Config = #{
        name => receipt_test,
        required_consumers => [element(1, ?K)],
        projection_authority => Authority,
        projection_deadline => true
    },
    {ok, Started, []} = ra:start_cluster(
        receipt_test,
        receipt_test,
        {module, imboy_journal_decision_machine, Config},
        Members
    ),
    3 = length(Started),
    Event = #{
        event_id => <<"evt">>,
        idempotency_key => <<"key">>,
        partition_key => element(2, ?K),
        schema_version => 1,
        event_type => <<"message.created">>,
        payload => <<"data">>
    },
    {ok, {ok, committed, _, _, 1}, L} = ra:process_command(S, {append, Event}, 15000),
    Reader = connect("imboy_journal_decision_reader"),
    {ok, [], []} = epgsql:squery(Reader, "SET default_transaction_read_only=on"),
    Sign = fun(B) -> crypto:sign(eddsa, none, B, [Priv, ed25519]) end,
    Ctx = #{
        server => L,
        reader => Reader,
        writer => connect("imboy_journal_decision_coordinator"),
        authority => Authority,
        sign => Sign
    },
    Auth = #{
        authority => Authority,
        instance => <<"blue">>,
        epoch => 1,
        handoff => <<"first">>,
        capability => binary:encode_hex(crypto:strong_rand_bytes(32))
    },
    ok = ?R:transition(Ctx, ?K, reserve, Auth, 0),
    ok = ?R:transition(Ctx, ?K, activate, Auth, 3500),
    check_receipt(Ctx, Auth, Members),
    recover(L, Members),
    io:format("RECEIPT_QUORUM_OK~n").

check_receipt(#{server := L, reader := Reader} = Ctx, Auth, Members) ->
    App = connect("v5_app_runtime"),
    {ok, {_, _, 0, 0, 1} = Before, L} = ?R:progress(L, ?K),
    pending(App, Auth),
    {ok, caught_up} = ?R:step(Ctx, ?K),
    ok = retained(L, Before),
    {ok, [], []} = epgsql:squery(App, "ROLLBACK"),
    {ok, caught_up} = ?R:step(Ctx, ?K),
    ok = retained(L, Before),
    pending(App, Auth),
    {ok, [], []} = epgsql:squery(App, "COMMIT"),
    mismatch(Ctx, Before),
    cross(Ctx, Auth, Members),
    {error, decision_fence} = ?R:step_owned(Ctx, ?K, Auth),
    {error, Err} = epgsql:equery(
        App,
        "SELECT public.fn_msg_journal_owner_admit($1,$2,'blue',1,'first',1,2,$3,'next','lab','t','line1')",
        tuple_to_list(?K) ++ [maps:get(capability, Auth)]
    ),
    <<"55000">> = element(3, Err),
    {ok, _, [{1}]} = epgsql:equery(
        Reader,
        "SELECT count(*) FROM public.msg_journal_projector_decision WHERE consumer_id=$1 AND partition_key=$2",
        tuple_to_list(?K)
    ).

retained(L, Before) ->
    {ok, Before, L} = ?R:progress(L, ?K),
    {ok, {ok, _}, L} = ra:consistent_query(
        L, {imboy_journal_wal_machine, query_event_metadata, [<<"evt">>]}, 5000
    ),
    ok.

%% The real signed receipt must still work after rejection of a mismatched event.
mismatch(#{server := L, sign := Sign, reader := Reader, authority := {Domain, _}}, Before) ->
    {ok, _, [{Id, Until}]} = epgsql:equery(
        Reader,
        "SELECT decision_id::text, public.fn_msg_journal_reader_deadline($1,$2) "
        "FROM public.msg_journal_projector_decision WHERE consumer_id=$1 AND partition_key=$2",
        tuple_to_list(?K)
    ),
    A = {<<"blue">>, 1, <<"first">>},
    Payload = {imboy_projection_v2, Domain, ?K, A, {commit, A, Id, 0, 1, <<"wrong">>, 1}, Until},
    Cmd = {projection_decision, Payload, Sign(term_to_binary(Payload, [deterministic]))},
    {ok, {error, projection_event_mismatch}, L} = ra:process_command(L, Cmd, 5000),
    retained(L, Before).

pending(App, #{capability := Cap}) ->
    {ok, [], []} = epgsql:squery(App, "BEGIN"),
    {ok, _, [{0}]} = epgsql:equery(
        App,
        "SELECT public.fn_msg_journal_owner_admit($1,$2,'blue',1,'first',0,1,$3,'evt','lab','t','line1')",
        tuple_to_list(?K) ++ [Cap]
    ),
    {ok, 1} = epgsql:equery(
        App,
        "UPDATE public.msg_journal_projector_checkpoint SET last_partition_seq=1 "
        "WHERE consumer_id=$1 AND partition_key=$2",
        tuple_to_list(?K)
    ).

cross(#{server := L, reader := Reader} = Ctx, Auth, Members) ->
    #{wal := W} = ra_system:derive_names(receipt_test),
    Ws = [{W, N} || {_, N} <- Members -- [L]],
    #{last_written_index := Base, commit_index := Base, last_applied := Base} = ra:key_metrics(L),
    Parent = self(),
    try
        [ok = sys:suspend(X, 3000) || X <- Ws],
        Sign = maps:get(sign, Ctx),
        Capture = fun(Bytes) ->
            Sig = Sign(Bytes),
            Parent ! {signed, {projection_decision, binary_to_term(Bytes, [safe]), Sig}},
            Sig
        end,
        spawn(fun() -> Parent ! {confirmed, ?R:step_owned(Ctx#{sign => Capture}, ?K, Auth)} end),
        wait_written(L, Base, 150),
        true = live(Reader),
        timer:sleep(3550),
        false = live(Reader),
        wait_written(L, Base, 1),
        io:format("receipt_stage=uncommitted_at_expiry~n")
    after
        [ok = sys:resume(X, 3000) || X <- Ws]
    end,
    receive
        {confirmed, {ok, checkpointed, 1}} -> ok;
        {confirmed, {error, Reason}} -> error(Reason)
    after 5500 -> error(no_reply)
    end,
    receive
        {signed, Cmd} ->
            {ok, {error, invalid_projection_authority}, L} = ra:process_command(L, Cmd, 5000)
    after 0 -> error(no_receipt)
    end.

live(R) ->
    {ok, _, [{V}]} = epgsql:equery(
        R, "SELECT public.fn_msg_journal_reader_live($1,$2)", tuple_to_list(?K)
    ),
    V.

wait_written(_, _, 0) ->
    error(no_write);
wait_written(L, B, N) ->
    case ra:key_metrics(L) of
        #{last_written_index := I, commit_index := B, last_applied := B} when I =:= B + 1 -> ok;
        _ ->
            timer:sleep(10),
            wait_written(L, B, N - 1)
    end.

recover(L, Members) ->
    {ok, {_, _, 1, 1, 1} = State, L} = ?R:progress(L, ?K),
    [S | _] = Members -- [L],
    ok = rpc:call(element(2, L), ra, stop_server, [receipt_test, L]),
    {ok, State, New} = ra:consistent_query(
        S, {imboy_journal_decision_machine, progress, [?K]}, 10000
    ),
    true = New =/= L,
    {ok, error, New} = ra:consistent_query(
        New, {imboy_journal_wal_machine, query_event_metadata, [<<"evt">>]}, 5000
    ),
    ok = rpc:call(element(2, L), ra, restart_server, [receipt_test, L]),
    local_state(L, State, 100).

local_state(_, _, 0) ->
    error(restart_timeout);
local_state(L, State, N) ->
    case ra:local_query(L, {imboy_journal_decision_machine, progress, [?K]}, 2000) of
        {ok, {_, State}, _} ->
            ok;
        _ ->
            timer:sleep(30),
            local_state(L, State, N - 1)
    end.
