-module(group_vote_concurrency_pg_tests).
-include_lib("eunit/include/eunit.hrl").
-export([check/3]).

%% Real PostgreSQL row locks, close CAS and vote-record mutations. The default
%% entry provisions a fully migrated disposable marker database and never skips.
%% check/3 runs the same ten interleavings on three connections to an explicitly
%% prepared inttest_ database. Only connection routing and a barrier after real
%% SQL are intercepted; the vote guard, transactions and mutations remain real.
-define(OWNER, 99014001).
-define(VOTER, 99014002).
-define(GROUP, 99014010).
-define(VOTE_PK, 99014011).
-define(RECORD, 99014021).
-define(VOTE, <<"vote-concurrency-guard">>).
-define(CONNECTION, {?MODULE, connection}).
-define(BARRIER, {?MODULE, barrier}).

group_vote_concurrency_test_() ->
    %% Keep pool checkout hooks and SQL driver state out of the running application.
    isolated_pg_fixture:test(fun vote_fixture/0).

vote_fixture() ->
    {timeout, 900,
        {setup, fun setup/0, fun cleanup/1, fun(S) ->
            {timeout, 60, ?_test(check(maps:get(conn, S), maps:get(a, S), maps:get(b, S)))}
        end}}.

setup() ->
    S = inttest_marker_db:provision(#{
        env_prefix => <<"GROUP_VOTE_INTTEST">>,
        connect_extra => #{codecs => [{epgsql_codec_rfc3339_bin, []}]},
        candidate_template => true
    }),
    Server = maps:get(server, S),
    Opts = maps:merge(
        (maps:with([host, port, username, password], Server))#{database => maps:get(db, S)},
        maps:get(connect_extra, Server, #{})
    ),
    try
        {ok, A} = inttest_marker_db:safe_connect(Opts),
        try
            {ok, B} = inttest_marker_db:safe_connect(Opts),
            S#{a => A, b => B}
        catch
            ClassB:ReasonB:StackB ->
                epgsql:close(A),
                erlang:raise(ClassB, ReasonB, StackB)
        end
    catch
        Class:Reason:Stack ->
            inttest_marker_db:release(S),
            erlang:raise(Class, Reason, Stack)
    end.

cleanup(S) ->
    epgsql:close(maps:get(a, S)),
    epgsql:close(maps:get(b, S)),
    inttest_marker_db:release(S).

check(Observer, A, B) ->
    ?assertEqual(3, length(lists:usort([Observer, A, B]))),
    [#{<<"db">> := <<"inttest_", _/binary>> = Db}] =
        rows(Observer, <<"SELECT current_database() AS db">>, []),
    [Db] = lists:usort([
        maps:get(<<"db">>, hd(rows(C, <<"SELECT current_database() AS db">>, [])))
     || C <- [A, B]
    ]),
    case elib_tsid:readiness() of
        not_initialized -> elib_tsid:init(#{dc_id => 1, node_id => 1, dc_bits => 3});
        ready -> ok
    end,
    Saved = [{Key, application:get_env(imboy, Key)} || Key <- [sql_driver, dependency_guards]],
    application:set_env(imboy, sql_driver, pgsql),
    application:set_env(imboy, dependency_guards, false),
    try
        seed(Observer),
        try
            [rows(C, <<"SET statement_timeout='10s'">>, []) || C <- [A, B]],
            install_hooks(),
            [
                race(Observer, A, B, Mode, Action)
             || Action <- [cast, update, cancel], Mode <- [close_first, write_first, expiry_wait]
            ],
            race(Observer, A, B, double_close, cast),
            ok
        after
            unload_hooks(),
            [(catch elib_pg:query(C, <<"ROLLBACK">>, [])) || C <- [A, B]],
            [rows(C, <<"RESET statement_timeout">>, []) || C <- [A, B]],
            cleanup_rows(Observer)
        end
    after
        [restore_env(Key, Value) || {Key, Value} <- Saved]
    end.

restore_env(Key, {ok, Value}) -> application:set_env(imboy, Key, Value);
restore_env(Key, undefined) -> application:unset_env(imboy, Key).

install_hooks() ->
    meck:new(pooler, [passthrough, no_link]),
    meck:expect(pooler, take_member, fun(Driver) ->
        case get(?CONNECTION) of
            undefined -> meck:passthrough([Driver]);
            C -> C
        end
    end),
    meck:expect(pooler, return_member, fun(Driver, C) ->
        case get(?CONNECTION) of
            C -> ok;
            _ -> meck:passthrough([Driver, C])
        end
    end),
    meck:expect(pooler, return_member, fun(Driver, C, Status) ->
        case get(?CONNECTION) of
            C -> ok;
            _ -> meck:passthrough([Driver, C, Status])
        end
    end),
    meck:new(group_vote_repo, [passthrough, no_link]),
    meck:expect(group_vote_repo, update_vote_status_tx, fun(C, Vote, Status) ->
        pause_after_write(meck:passthrough([C, Vote, Status]))
    end),
    meck:expect(group_vote_repo, insert_record_tx, fun(C, Data) ->
        pause_after_write(meck:passthrough([C, Data]))
    end),
    meck:expect(group_vote_repo, update_record_tx, fun(C, Id, Data) ->
        pause_after_write(meck:passthrough([C, Id, Data]))
    end),
    meck:expect(group_vote_repo, delete_record_tx, fun(C, Id) ->
        pause_after_write(meck:passthrough([C, Id]))
    end).

unload_hooks() ->
    [meck:unload(M) || M <- [group_vote_repo, pooler], lists:member(M, meck:mocked())],
    ok.

pause_after_write(Result) ->
    case get(?BARRIER) of
        {Parent, Ref} ->
            Parent ! {Ref, holding, Result},
            receive
                {Ref, release} -> ok
            after 10000 -> error(barrier_timeout)
            end;
        undefined ->
            ok
    end,
    Result.

race(Observer, A, B, Mode, Action) ->
    reset_vote(Observer, Action),
    case Mode of
        expiry_wait ->
            rows(
                Observer,
                <<"UPDATE public.group_vote SET end_at=clock_timestamp()+interval '2 seconds' WHERE vote_id=$1">>,
                [?VOTE]
            );
        _ ->
            ok
    end,
    {FirstAction, SecondAction} =
        case Mode of
            close_first -> {close, Action};
            write_first -> {Action, close};
            expiry_wait -> {hold, Action};
            double_close -> {close, close}
        end,
    Parent = self(),
    Ref = make_ref(),
    [#{<<"pid">> := APid}] = rows(A, <<"SELECT pg_backend_pid() AS pid">>, []),
    [#{<<"pid">> := BPid}] = rows(B, <<"SELECT pg_backend_pid() AS pid">>, []),
    First = worker(A, Parent, Ref, FirstAction, true),
    try
        receive
            {Ref, holding, Held} -> assert_success(FirstAction, Held)
        after 10000 -> error(first_writer_barrier_missing)
        end,
        Second = worker(B, Parent, Ref, SecondAction, false),
        try
            wait_vote_lock(Observer, APid, BPid, 250),
            case Mode of
                expiry_wait ->
                    ?assertEqual(
                        [#{<<"before_deadline">> => true}],
                        rows(
                            Observer,
                            <<
                                "SELECT a.xact_start < v.end_at AS before_deadline FROM pg_stat_activity a "
                                "CROSS JOIN public.group_vote v WHERE a.pid=$1 AND v.vote_id=$2"
                            >>,
                            [BPid, ?VOTE]
                        )
                    ),
                    wait_expired(Observer, 250);
                _ ->
                    ok
            end,
            element(1, First) ! {Ref, release},
            FirstResult = result(First, Ref),
            SecondResult = result(Second, Ref),
            assert_results(Observer, Mode, Action, FirstResult, SecondResult)
        after
            element(1, First) ! {Ref, release},
            stop_worker(Second)
        end
    after
        element(1, First) ! {Ref, release},
        stop_worker(First)
    end.

worker(C, Parent, Ref, Action, Pause) ->
    spawn_monitor(fun() ->
        put(?CONNECTION, C),
        case Pause of
            true -> put(?BARRIER, {Parent, Ref});
            false -> ok
        end,
        Result =
            try
                run_action(Action)
            catch
                Class:Reason:Stack ->
                    {worker_exception, Class, Reason, Stack}
            end,
        Parent ! {Ref, self(), Result}
    end).

run_action(close) ->
    group_vote_ds:update_vote_status(?VOTE, 2);
run_action(cast) ->
    group_vote_ds:insert_record(#{
        vote_id => ?VOTE, user_id => ?VOTER, option_ids => <<"[\"opt2\"]">>
    });
run_action(update) ->
    group_vote_ds:update_record(?RECORD, #{option_ids => <<"[\"opt2\"]">>});
run_action(cancel) ->
    group_vote_ds:delete_record(?RECORD);
run_action(hold) ->
    elib_pg:with_tx(fun(C) ->
        ok = group_vote_repo:lock_open_vote_tx(C, ?VOTE),
        pause_after_write(ok)
    end).

result({Pid, _}, Ref) ->
    receive
        {Ref, Pid, Value} -> Value
    after 12000 -> error(worker_result_timeout)
    end.

stop_worker({Pid, Monitor}) ->
    receive
        {'DOWN', Monitor, process, Pid, normal} -> ok;
        {'DOWN', Monitor, process, Pid, Reason} -> error({worker_failed, Reason})
    after 12000 ->
        exit(Pid, kill),
        erlang:demonitor(Monitor, [flush]),
        error(worker_exit_timeout)
    end.

wait_vote_lock(_, _, _, 0) ->
    error(vote_lock_wait_not_observed);
wait_vote_lock(C, APid, BPid, Attempts) ->
    case
        rows(
            C,
            %% Activity may still describe the previous statement when the
            %% lock manager first reports the blocker. Require both in one poll.
            <<
                "SELECT 1 AS waiting FROM pg_stat_activity "
                "WHERE pid=$1 AND state='active' AND wait_event_type='Lock' "
                "AND query ~ 'public[.]group_vote[[:space:]]' "
                "AND $2=ANY(pg_blocking_pids(pid))"
            >>,
            [BPid, APid]
        )
    of
        [#{<<"waiting">> := 1}] ->
            ok;
        [] ->
            timer:sleep(20),
            wait_vote_lock(C, APid, BPid, Attempts - 1)
    end.

wait_expired(_, 0) ->
    error(deadline_not_reached);
wait_expired(C, Attempts) ->
    case
        rows(
            C,
            <<"SELECT end_at <= clock_timestamp() AS expired FROM public.group_vote WHERE vote_id=$1">>,
            [?VOTE]
        )
    of
        [#{<<"expired">> := true}] ->
            ok;
        [#{<<"expired">> := false}] ->
            timer:sleep(20),
            wait_expired(C, Attempts - 1)
    end.

assert_results(C, Mode, Action, First, Second) ->
    case Mode of
        close_first ->
            ?assertEqual({ok, 1}, First),
            ?assertEqual({error, vote_is_closed_or_expired}, Second);
        write_first ->
            assert_success(Action, First),
            ?assertEqual({ok, 1}, Second);
        expiry_wait ->
            ?assertEqual(ok, First),
            ?assertEqual({error, vote_is_closed_or_expired}, Second);
        double_close ->
            ?assertEqual({ok, 1}, First),
            ?assertEqual({ok, 0}, Second)
    end,
    Status =
        case Mode of
            expiry_wait -> 1;
            _ -> 2
        end,
    ?assertEqual(
        [#{<<"status">> => Status}],
        rows(C, <<"SELECT status FROM public.group_vote WHERE vote_id=$1">>, [?VOTE])
    ),
    Expected =
        case {Mode, Action} of
            {write_first, cancel} -> [];
            {write_first, _} -> [#{<<"selected">> => <<"opt2">>}];
            {_, cast} -> [];
            _ -> [#{<<"selected">> => <<"opt1">>}]
        end,
    ?assertEqual(
        Expected,
        rows(
            C,
            <<"SELECT option_ids->>0 AS selected FROM public.group_vote_record WHERE vote_id=$1">>,
            [?VOTE]
        )
    ).

assert_success(hold, Result) -> ?assertEqual(ok, Result);
assert_success(cast, Result) -> ?assertMatch({ok, _, _}, Result);
assert_success(_, Result) -> ?assertEqual({ok, 1}, Result).

seed(C) ->
    rows(
        C,
        <<
            "INSERT INTO public.\"user\"(id,account,password,reg_ip,reg_cosv) VALUES "
            "($1,'vote-lock-owner','synthetic','127.0.0.1','synthetic'),"
            "($2,'vote-lock-voter','synthetic','127.0.0.1','synthetic')"
        >>,
        [?OWNER, ?VOTER]
    ),
    rows(
        C,
        <<
            "INSERT INTO public.\"group\"(id,owner_uid,creator_uid,title) "
            "VALUES($1,$2,$2,'synthetic vote lock regression')"
        >>,
        [?GROUP, ?OWNER]
    ),
    rows(
        C,
        <<
            "INSERT INTO public.group_vote(id,group_id,vote_id,title,creator_id) "
            "VALUES($1,$2,$3,'synthetic vote lock regression',$4)"
        >>,
        [?VOTE_PK, ?GROUP, ?VOTE, ?OWNER]
    ),
    ok.

reset_vote(C, Action) ->
    rows(C, <<"DELETE FROM public.group_vote_record WHERE vote_id=$1">>, [?VOTE]),
    rows(C, <<"UPDATE public.group_vote SET status=1,end_at=NULL WHERE vote_id=$1">>, [?VOTE]),
    case Action of
        cast ->
            ok;
        _ ->
            rows(
                C,
                <<
                    "INSERT INTO public.group_vote_record(id,vote_id,user_id,option_ids) "
                    "VALUES($1,$2,$3,'[\"opt1\"]'::jsonb)"
                >>,
                [?RECORD, ?VOTE, ?VOTER]
            )
    end.

cleanup_rows(C) ->
    rows(C, <<"DELETE FROM public.group_vote_record WHERE vote_id=$1">>, [?VOTE]),
    rows(C, <<"DELETE FROM public.group_vote WHERE vote_id=$1">>, [?VOTE]),
    rows(C, <<"DELETE FROM public.\"group\" WHERE id=$1">>, [?GROUP]),
    rows(C, <<"DELETE FROM public.\"user\" WHERE id=ANY($1::bigint[])">>, [[?OWNER, ?VOTER]]),
    ok.

rows(C, Sql, Params) ->
    {ok, Rows} = elib_pg:query(C, Sql, Params),
    Rows.
