-module(msg_journal_projector_recovery_pg_tests).
-include_lib("eunit/include/eunit.hrl").
-export([start_backend/3, project_batch/3]).

-define(CONSUMER, <<"postgres-projector-v1">>).

crash_after_pg_commit_test_() ->
    {setup, fun eunit_runner:eunit_setup_with_db/0,
        fun({ok, Conn}) -> eunit_runner:eunit_cleanup_db(Conn) end, fun({ok, Conn}) ->
            {timeout, 90, fun() -> exercise_restart(Conn) end}
        end}.

exercise_restart(Conn) ->
    From = elib_tsid:generate(user),
    To = elib_tsid:generate(user),
    Epoch = erlang:unique_integer([positive]),
    Partition = msg_archive_repo:conv_key(<<"c2c">>, From, To),
    MsgId = <<"jr-crash-", (integer_to_binary(From))/binary>>,
    Dir = filename:join(imboy_eunit_tmp:root(), binary_to_list(MsgId) ++ "-" ++ os:getpid()),
    Ts = elib_dt:now(),
    Context = #{
        from_id => From,
        to_id => To,
        msg_id => MsgId,
        sender_did => <<"recovery-test">>,
        msg_type => <<"text">>,
        action => <<"message">>,
        payload_json => <<"{\"n\":1}">>,
        created_at => Ts,
        server_ts => Ts,
        accepted_at => Ts
    },
    {ok, Pool} = application:get_env(imboy, pg_conf),
    {ok, _} = msg_journal_c2c_cutover_repo:prepare(From, To, Epoch, 1),
    ok = msg_journal_c2c_cutover_repo:activate(From, To, Epoch),
    try
        ok = file:make_dir(Dir),
        with_peer(fun(Peer) ->
            ok = peer:call(Peer, ?MODULE, start_backend, [Dir, Pool, ?MODULE], 20000),
            {ok, new, Partition, 1} = peer:call(Peer, msg_journal_writer, append_context, [Context]),
            wait_until(fun() ->
                peer:call(Peer, application, get_env, [imboy, test_pg_commit_observed]) =:=
                    {ok, true}
            end),
            assert_pg_copy(Conn, Partition, MsgId),
            {ok, {_, 0}, _} = peer:call(Peer, imboy_journal, checkpoint_position, [
                ?CONSUMER, Partition
            ]),
            %% Terminate the entire BEAM while the callback is paused after COMMIT.
            ok = peer:cast(Peer, erlang, halt, [77]),
            wait_until(fun() ->
                case peer:get_state(Peer) of
                    {down, _} -> true;
                    _ -> false
                end
            end)
        end),
        with_peer(fun(Peer) ->
            ok = peer:call(
                Peer, ?MODULE, start_backend, [Dir, Pool, msg_journal_c2c_projector_callback], 20000
            ),
            wait_until(fun() ->
                case peer:call(Peer, imboy_journal, checkpoint_position, [?CONSUMER, Partition]) of
                    {ok, {_, 1}, _} -> true;
                    _ -> false
                end
            end),
            assert_pg_copy(Conn, Partition, MsgId)
        end)
    after
        _ = file:del_dir_r(Dir),
        {ok, _} = elib_pg:execute(
            Conn,
            <<
                "UPDATE public.msg_journal_c2c_cutover SET state='retired' "
                "WHERE partition_key=$1 AND cutover_epoch=$2 AND state='active'"
            >>,
            [Partition, Epoch]
        ),
        lists:foreach(
            fun(Table) ->
                {ok, _} = elib_pg:execute(
                    Conn, <<"DELETE FROM public.", Table/binary, " WHERE msg_id=$1">>, [MsgId]
                )
            end,
            [<<"msg_store_staging">>, <<"msg_c2c">>, <<"msg_store">>]
        ),
        {ok, _} = elib_pg:execute(Conn, <<"DELETE FROM public.msg_store_seq WHERE conv_key=$1">>, [
            Partition
        ]),
        {ok, _} = elib_pg:execute(
            Conn,
            <<
                "DELETE FROM public.msg_journal_projector_checkpoint "
                "WHERE partition_key=$1 AND consumer_id=$2"
            >>,
            [Partition, ?CONSUMER]
        )
    end.

assert_pg_copy(Conn, Partition, MsgId) ->
    ?assertMatch(
        {ok, [#{<<"last_partition_seq">> := 1, <<"conv_seq">> := 1, <<"body">> := <<"1">>}]},
        elib_pg:query(
            Conn,
            <<
                "SELECT p.last_partition_seq,s.conv_seq,s.payload->>'n' AS body "
                "FROM public.msg_journal_projector_checkpoint p, public.msg_store_staging s "
                "WHERE p.partition_key=$1 AND p.consumer_id=$2 AND s.type='c2c' AND s.msg_id=$3"
            >>,
            [Partition, ?CONSUMER, MsgId]
        )
    ).

with_peer(Test) ->
    Paths = [filename:absname(P) || P <- code:get_path(), filelib:is_dir(P)],
    {ok, Peer, _} = peer:start(#{
        connection => standard_io,
        peer_down => continue,
        args => ["+S", "2", "-pa" | lists:reverse(Paths)]
    }),
    try
        Test(Peer)
    after
        peer:stop(Peer)
    end.

wait_until(Check) ->
    wait_until(Check, erlang:monotonic_time(millisecond) + 15000).

wait_until(Check, Deadline) ->
    case Check() of
        true ->
            ok;
        false ->
            ?assert(erlang:monotonic_time(millisecond) < Deadline),
            timer:sleep(50),
            wait_until(Check, Deadline)
    end.

start_backend(Dir, Pool, Callback) ->
    ok = file:set_cwd(Dir),
    {ok, _} = application:ensure_all_started(pooler),
    ok = application:set_env(imboy, sql_driver, pgsql),
    {ok, _} = pooler:new_pool(Pool#{init_count => 1, max_count => 2}),
    ok = elib_tsid:init(#{dc_id => 0, node_id => 1}),
    ok = application:load(imboy_journal),
    ok = application:set_env(imboy_journal, data_dir, filename:join(Dir, "journal")),
    ok = application:set_env(imboy_journal, required_consumers, [?CONSUMER]),
    {ok, _} = application:ensure_all_started(imboy_journal),
    ok = application:set_env(imboy, projector_callback, Callback),
    ok = application:set_env(imboy, projector_poll_interval_ms, 100),
    {ok, Projector} = msg_journal_projector:start_link(),
    unlink(Projector),
    ok.

project_batch(Consumer, Partition, Events) ->
    ok = msg_journal_c2c_projector_callback:project_batch(Consumer, Partition, Events),
    ok = application:set_env(imboy, test_pg_commit_observed, true),
    receive
    after 30000 -> error(test_crash_not_injected)
    end.
