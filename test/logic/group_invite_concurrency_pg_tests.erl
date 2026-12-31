-module(group_invite_concurrency_pg_tests).
-include_lib("eunit/include/eunit.hrl").
-export([check/3]).

%% Default entry uses the fully migrated disposable marker database, without
%% skip semantics. check/3 also runs the identical assertions against three
%% connections to an explicitly prepared inttest_ database (target-SQL evidence).
%% SQL, transaction boundaries, membership writes and generation rows are real.
%% Only connection routing, the post-commit cache invalidation and barriers
%% after real membership changes are intercepted.
-define(OWNER, 99013001).
-define(INVITER, 99013002).
-define(JOINER, 99013003).
-define(SECOND_JOINER, 99013004).
-define(GROUPS, [99013011, 99013012, 99013013, 99013014, 99013015, 99013016, 99013018]).
-define(CONNECTION, {?MODULE, connection}).
-define(BARRIER, {?MODULE, barrier}).

group_invite_concurrency_test_() ->
    {timeout, 900, {setup, fun setup/0, fun cleanup/1, fun(S) ->
        {timeout, 60, ?_test(check_wrapped(maps:get(conn, S), maps:get(a, S), maps:get(b, S)))}
    end}}.

%% full199 夹具隔离：并发窗口内暂停常驻后台子系统（机制见
%% eunit_runner:quiesce_background/0）——满载 VM 的后台轮询/重试会扰动
%% wait_group_lock 的拿锁观察窗口。
check_wrapped(Observer, A, B) ->
    Stopped = eunit_runner:quiesce_background(),
    try
        check(Observer, A, B)
    after
        eunit_runner:restore_background(Stopped)
    end.

setup() ->
    S = inttest_marker_db:provision(#{
        env_prefix => <<"GROUP_INVITE_INTTEST">>,
        connect_extra => #{codecs => [{epgsql_codec_rfc3339_bin, []}]}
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
        catch ClassB:ReasonB:StackB ->
            epgsql:close(A),
            erlang:raise(ClassB, ReasonB, StackB)
        end
    catch Class:Reason:Stack ->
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
    SqlDriver = application:get_env(imboy, sql_driver),
    application:set_env(imboy, sql_driver, pgsql),
    try
        seed(Observer),
        try
            install_hooks(),
            race(Observer, A, B, 99013011, invite),
            race(Observer, A, B, 99013012, public),
            race(Observer, A, B, 99013013, enterprise_remove),
            capacity_race(Observer, A, B, 99013014, member_ds),
            capacity_api_batch(Observer, A, 99013015),
            capacity_race(Observer, A, B, 99013016, enterprise_repo),
            capacity_race(Observer, A, B, 99013018),
            ok
        after
            unload_hooks(),
            %% A killed caller does not own the epgsql connection process.
            %% Release any leftover transaction before observer-side cleanup.
            [(catch elib_pg:query(C, <<"ROLLBACK">>, [])) || C <- [A, B]],
            cleanup_rows(Observer)
        end
    after
        case SqlDriver of
            {ok, Value} -> application:set_env(imboy, sql_driver, Value);
            undefined -> application:unset_env(imboy, sql_driver)
        end
    end.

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
    meck:new(group_ds, [passthrough, no_link]),
    meck:expect(group_ds, join, fun(_, _) -> ok end),
    meck:new(elib_pg, [passthrough, no_link]),
    meck:expect(elib_pg, execute, fun(C, Sql, Params) ->
        Result = meck:passthrough([C, Sql, Params]),
        case {get(?BARRIER), binary:match(iolist_to_binary(Sql),
            <<"UPDATE public.group_member_generation g ">>)} of
            {{Parent, Ref}, {_, _}} ->
                ?assertMatch({ok, _}, Result),
                Parent ! {Ref, generation_closed},
                receive {Ref, release} -> ok after 10000 -> error(barrier_timeout) end;
            _ -> ok
        end,
        Result
    end),
    install_request_hooks().

install_request_hooks() ->
    meck:new(elib_param, [passthrough, no_link]),
    meck:expect(elib_param, post, fun(#{test_values := Values}) -> Values end),
    meck:new(imboy_rate_limit, [passthrough, no_link]),
    meck:expect(imboy_rate_limit, check, fun(three_second_once, {group_member, ?OWNER}) ->
        {ok, 99, 1000}
    end),
    meck:new(elib_response, [passthrough, no_link]),
    meck:expect(elib_response, success, fun(Req, Payload, _) -> Req#{code => 0, payload => Payload} end),
    meck:expect(elib_response, error, fun(Req, Msg) -> Req#{code => 1, error => Msg} end),
    meck:expect(elib_response, error, fun(Req, Msg, Code) -> Req#{code => Code, error => Msg} end).

unload_hooks() ->
    [meck:unload(M) || M <- [elib_response, imboy_rate_limit, elib_param, elib_pg, group_ds, pooler],
        lists:member(M, meck:mocked())],
    ok.

race(Observer, A, B, Gid, Mode) ->
    Parent = self(),
    Ref = make_ref(),
    [#{<<"pid">> := APid}] = rows(A, <<"SELECT pg_backend_pid() AS pid">>, []),
    [#{<<"pid">> := BPid}] = rows(B, <<"SELECT pg_backend_pid() AS pid">>, []),
    Leaving = worker(A, Parent, Ref, fun(C) ->
        put(?BARRIER, {Parent, Ref}),
        case Mode of
            enterprise_remove ->
                enterprise_group_repo:deactivate_member_tx(C, Gid, ?INVITER, <<"enterprise_remove">>);
            _ -> group_member_ds:leave(C, ?INVITER, Gid, ?INVITER)
        end
    end),
    try
        receive {Ref, generation_closed} -> ok after 10000 -> error(leave_barrier_missing) end,
        Joining = worker(B, Parent, Ref, fun(C) ->
            Options = case Mode of
                public -> #{public_self_join => true};
                _ -> #{invite_issuer => ?INVITER}
            end,
            group_member_ds:join_group(C, <<"qrcode">>, ?JOINER, Gid, Options)
        end),
        try
            %% Assert the wait location, not merely a scheduling delay. The old
            %% order waits on gm/seq instead; releasing A then forms a deadlock.
            wait_group_lock(Observer, APid, BPid, 250),
            element(1, Leaving) ! {Ref, release},
            LeaveResult = result(Leaving, Ref),
            JoinResult = result(Joining, Ref),
            assert_results(Observer, Gid, Mode, LeaveResult, JoinResult)
        after
            element(1, Leaving) ! {Ref, release},
            stop_worker(Joining)
        end
    after
        element(1, Leaving) ! {Ref, release},
        stop_worker(Leaving)
    end.

%% Two different users contend for the final slot. The second must actually
%% wait for the first transaction's group lock, then count its committed row.
capacity_race(Observer, A, B, Gid, FirstPath) ->
    rows(Observer, <<"UPDATE public.\"group\" SET member_max=3 WHERE id=$1">>, [Gid]),
    Parent = self(),
    Ref = make_ref(),
    [#{<<"pid">> := APid}] = rows(A, <<"SELECT pg_backend_pid() AS pid">>, []),
    [#{<<"pid">> := BPid}] = rows(B, <<"SELECT pg_backend_pid() AS pid">>, []),
    Options = #{invite_issuer => ?OWNER},
    First = worker(A, Parent, Ref, fun(C) ->
        Joined = case FirstPath of
            member_ds -> group_member_ds:join_group(C, <<"invite">>, ?JOINER, Gid, Options);
            enterprise_repo ->
                enterprise_group_repo:activate_member_tx(C, Gid, ?JOINER, 1, <<"enterprise_oa">>)
        end,
        ?assertEqual(first_capacity_result(FirstPath), Joined),
        Parent ! {Ref, joined_before_commit},
        receive {Ref, release} -> ok after 10000 -> error(capacity_barrier_timeout) end,
        Joined
    end),
    try
        receive {Ref, joined_before_commit} -> ok after 10000 -> error(capacity_barrier_missing) end,
        Second = worker(B, Parent, Ref, fun(C) ->
            group_member_ds:join_group(C, <<"invite">>, ?SECOND_JOINER, Gid, Options)
        end),
        try
            wait_group_lock(Observer, APid, BPid, 250),
            element(1, First) ! {Ref, release},
            ?assertEqual(first_capacity_result(FirstPath), result(First, Ref)),
            ?assertEqual({error, group_capacity_reached}, result(Second, Ref))
        after
            element(1, First) ! {Ref, release},
            stop_worker(Second)
        end
    after
        element(1, First) ! {Ref, release},
        stop_worker(First)
    end,
    ?assertEqual([#{<<"member_count">> => 3}],
        rows(Observer, <<"SELECT member_count FROM public.\"group\" WHERE id=$1">>, [Gid])),
    ?assertEqual([#{<<"count">> => 3}], rows(Observer,
        <<"SELECT count(*) FROM public.group_member WHERE group_id=$1 AND status=1">>, [Gid])),
    ?assertEqual([], rows(Observer,
        <<"SELECT id FROM public.group_member WHERE group_id=$1 AND user_id=$2">>,
        [Gid, ?SECOND_JOINER])),
    ?assertEqual([], rows(Observer,
        <<"SELECT id FROM public.group_member_generation WHERE group_id=$1 AND user_id=$2">>,
        [Gid, ?SECOND_JOINER])),

    %% A stale cached counter cannot open a slot in a full group.
    rows(Observer, <<"UPDATE public.\"group\" SET member_count=0 WHERE id=$1">>, [Gid]),
    ?assertEqual({error, group_capacity_reached},
        join_result(A, Gid, ?SECOND_JOINER, Options)),
    ?assertEqual({error, group_capacity_reached},
        activation_result(A, Gid, ?SECOND_JOINER, 1)),
    rows(Observer, <<"UPDATE public.\"group\" SET member_count=3 WHERE id=$1">>, [Gid]),

    %% An already-active member remains idempotent at capacity: no new row,
    %% role change, generation, or duplicate after-commit cache invalidation.
    MemberSql = <<"SELECT id,role,join_mode,status,created_at,updated_at FROM public.group_member "
        "WHERE group_id=$1 AND user_id=$2">>,
    Before = rows(Observer, MemberSql, [Gid, ?JOINER]),
    CacheInvalidations = meck:num_calls(group_ds, join, [?JOINER, Gid]),
    ?assertEqual({ok, 0}, join_result(A, Gid, ?JOINER, Options#{role => 3})),
    ?assertEqual({ok, false}, activation_result(A, Gid, ?JOINER, 3)),
    ?assertEqual(Before, rows(Observer, MemberSql, [Gid, ?JOINER])),
    ?assertEqual(CacheInvalidations, meck:num_calls(group_ds, join, [?JOINER, Gid])),
    ?assertEqual([#{<<"generation_no">> => 1, <<"start_seq">> => 11, <<"end_seq">> => null}],
        rows(Observer, <<"SELECT generation_no,start_seq,end_seq FROM public.group_member_generation "
            "WHERE group_id=$1 AND user_id=$2">>, [Gid, ?JOINER])).

first_capacity_result(member_ds) -> {ok, 3};
first_capacity_result(enterprise_repo) -> {ok, true}.

join_result(C, Gid, Uid, Options) ->
    Ref = make_ref(),
    Worker = worker(C, self(), Ref, fun(Conn) ->
        group_member_ds:join_group(Conn, <<"invite">>, Uid, Gid, Options)
    end),
    try result(Worker, Ref) after stop_worker(Worker) end.

activation_result(C, Gid, Uid, Role) ->
    Ref = make_ref(),
    Worker = worker(C, self(), Ref, fun(Conn) ->
        enterprise_group_repo:activate_member_tx(Conn, Gid, Uid, Role, <<"enterprise_oa">>)
    end),
    try result(Worker, Ref) after stop_worker(Worker) end.

%% Exercise the actual HTTP handler orchestration with real SQL/transactions.
%% A mixed batch exceeding capacity must roll back the earlier successful insert.
capacity_api_batch(Observer, Conn, Gid) ->
    rows(Observer, <<"UPDATE public.\"group\" SET member_max=3 WHERE id=$1">>, [Gid]),
    CacheInvalidations = meck:num_calls(group_ds, join, 2),
    Failed = request_join(Conn, Gid, [?INVITER, ?JOINER, ?SECOND_JOINER]),
    ?assertEqual(409, maps:get(code, Failed)),
    ?assertEqual([#{<<"member_count">> => 2}],
        rows(Observer, <<"SELECT member_count FROM public.\"group\" WHERE id=$1">>, [Gid])),
    ?assertEqual([], rows(Observer,
        <<"SELECT id FROM public.group_member WHERE group_id=$1 AND user_id=ANY($2::bigint[])">>,
        [Gid, [?JOINER, ?SECOND_JOINER]])),
    ?assertEqual([], rows(Observer,
        <<"SELECT id FROM public.group_member_generation WHERE group_id=$1 AND user_id=ANY($2::bigint[])">>,
        [Gid, [?JOINER, ?SECOND_JOINER]])),
    ?assertEqual(CacheInvalidations, meck:num_calls(group_ds, join, 2)),
    Joined = request_join(Conn, Gid, [?INVITER, ?JOINER, ?JOINER]),
    ?assertEqual(0, maps:get(code, Joined)),
    Cards = maps:get(<<"member_list">>, maps:get(payload, Joined)),
    ?assertEqual([?INVITER, ?JOINER], lists:sort([maps:get(<<"user_id">>, M) || M <- Cards])),
    ?assertEqual([#{<<"member_count">> => 3}],
        rows(Observer, <<"SELECT member_count FROM public.\"group\" WHERE id=$1">>, [Gid])),
    ?assertEqual(CacheInvalidations + 1, meck:num_calls(group_ds, join, 2)),
    ?assertEqual(0, maps:get(code, request_join(Conn, Gid, [?JOINER]))),
    ?assertEqual(CacheInvalidations + 1, meck:num_calls(group_ds, join, 2)),
    ?assertEqual(409, maps:get(code, request_join(Conn, Gid, [?SECOND_JOINER]))).

request_join(Conn, Gid, Uids) ->
    Previous = put(?CONNECTION, Conn),
    try
        Req = #{test_values => #{<<"gid">> => Gid, <<"member_uids">> => Uids,
            <<"join_mode">> => <<"invite">>}},
        {ok, Result, _} = group_member_handler:init(Req, #{action => join, current_uid => ?OWNER}),
        Result
    after
        case Previous of
            undefined -> erase(?CONNECTION);
            _ -> put(?CONNECTION, Previous)
        end
    end.

worker(C, Parent, Ref, Work) ->
    spawn_monitor(fun() ->
        put(?CONNECTION, C),
        Result = try elib_pg:with_tx(fun(Conn) ->
            rows(Conn, <<"SET LOCAL statement_timeout='10s'">>, []),
            Work(Conn)
        end) catch Class:Reason:Stack -> {worker_exception, Class, Reason, Stack} end,
        Parent ! {Ref, self(), Result}
    end).

result({Pid, _}, Ref) ->
    receive {Ref, Pid, Value} -> Value after 12000 -> error(worker_result_timeout) end.

stop_worker({Pid, Monitor}) ->
    receive
        {'DOWN', Monitor, process, Pid, normal} -> ok;
        {'DOWN', Monitor, process, Pid, Reason} -> error({worker_failed, Reason})
    after 12000 ->
        exit(Pid, kill),
        erlang:demonitor(Monitor, [flush]),
        error(worker_exit_timeout)
    end.

wait_group_lock(_, _, _, 0) -> error(group_lock_wait_not_observed);
wait_group_lock(C, APid, BPid, Attempts) ->
    case rows(C,
        <<"SELECT query FROM pg_stat_activity WHERE pid=$1 AND $2=ANY(pg_blocking_pids(pid))">>,
        [BPid, APid]) of
        [#{<<"query">> := Query}] ->
            case binary:match(Query, <<"SELECT id FROM public.\"group\"">>) of
                nomatch ->
                    %% full199 观察确定性：B 在到达设计串行化点（群行
                    %% SELECT ... FOR UPDATE）前，可能先在 A 持有的其他行锁上
                    %% 短暂等待——pg_stat_activity 捕捉到的是「当前被阻塞
                    %% 语句」，首拍未必是串行化点。此处继续等真正的群行锁点；
                    %% 断言子句语义不变（下方命中后仍完整断言前缀+FOR UPDATE），
                    %% 轮询节奏（20ms）与尝试次数上限均不放宽——B 若始终未在
                    %% 群行锁上被 A 阻塞，仍以 group_lock_wait_not_observed
                    %% 原样失败。
                    timer:sleep(20),
                    wait_group_lock(C, APid, BPid, Attempts - 1);
                _ ->
                    ?assertNotEqual(
                        nomatch, binary:match(Query, <<"SELECT id FROM public.\"group\"">>)
                    ),
                    ?assertNotEqual(nomatch, binary:match(Query, <<"FOR UPDATE">>))
            end;
        [] ->
            timer:sleep(20),
            wait_group_lock(C, APid, BPid, Attempts - 1)
    end.

%% Two independent transactions race for the final group slot. The group-row
%% lock serializes them; the second transaction must see the first commit's
%% authoritative membership count and fail closed.
capacity_race(Observer, A, B, Gid) ->
    rows(Observer, <<"UPDATE public.\"group\" SET member_max=3 WHERE id=$1">>, [Gid]),
    Parent = self(),
    Ref = make_ref(),
    JoinA = worker(A, Parent, Ref, fun(C) ->
        Parent ! {Ref, ready, self()},
        receive {Ref, go} -> ok after 10000 -> error(capacity_start_timeout) end,
        group_member_ds:join_group(C, <<"qrcode">>, ?JOINER, Gid, #{invite_issuer => ?INVITER})
    end),
    JoinB = worker(B, Parent, Ref, fun(C) ->
        Parent ! {Ref, ready, self()},
        receive {Ref, go} -> ok after 10000 -> error(capacity_start_timeout) end,
        group_member_ds:join_group(C, <<"qrcode">>, ?SECOND_JOINER, Gid, #{invite_issuer => ?INVITER})
    end),
    receive {Ref, ready, _} -> ok after 10000 -> error(capacity_worker_a_not_ready) end,
    receive {Ref, ready, _} -> ok after 10000 -> error(capacity_worker_b_not_ready) end,
    element(1, JoinA) ! {Ref, go},
    element(1, JoinB) ! {Ref, go},
    Results = [result(JoinA, Ref), result(JoinB, Ref)],
    [stop_worker(JoinA), stop_worker(JoinB)],
    ?assertEqual(1, length([ok || {ok, _} <- Results])),
    ?assertEqual(1, length([full || {error, group_capacity_reached} <- Results])),
    ?assertEqual([#{<<"member_count">> => 3}],
        rows(Observer, <<"SELECT member_count FROM public.\"group\" WHERE id=$1">>, [Gid])),
    ?assertEqual(3, length(rows(Observer,
        <<"SELECT user_id FROM public.group_member WHERE group_id=$1 AND status=1">>, [Gid]))).

assert_results(C, Gid, Mode, LeaveResult, JoinResult) ->
    case Mode of
        enterprise_remove -> ?assertEqual({ok, true}, LeaveResult);
        _ -> ?assertMatch({ok, 1, _}, LeaveResult)
    end,
    Count = case Mode of
        public -> ?assertEqual({ok, 2}, JoinResult), 2;
        _ -> ?assertEqual({error, invalid_group_invitation}, JoinResult), 1
    end,
    ?assertEqual([#{<<"member_count">> => Count}],
        rows(C, <<"SELECT member_count FROM public.\"group\" WHERE id=$1">>, [Gid])),
    ?assertEqual([#{<<"end_seq">> => 10}], rows(C,
        <<"SELECT end_seq FROM public.group_member_generation WHERE group_id=$1 AND user_id=$2">>,
        [Gid, ?INVITER])),
    Expected = case Mode of public -> [#{<<"start_seq">> => 11, <<"end_seq">> => null}]; _ -> [] end,
    ?assertEqual(Expected, rows(C,
        <<"SELECT start_seq,end_seq FROM public.group_member_generation WHERE group_id=$1 AND user_id=$2">>,
        [Gid, ?JOINER])),
    ?assertEqual(Count, length(rows(C,
        <<"SELECT user_id FROM public.group_member WHERE group_id=$1 AND status=1">>, [Gid]))).

seed(C) ->
    rows(C, <<"BEGIN">>, []),
    try
        rows(C, <<"INSERT INTO public.\"user\"(id,account,password,reg_ip,reg_cosv) VALUES "
            "($1,'invite-lock-owner','synthetic','127.0.0.1','synthetic'),"
            "($2,'invite-lock-inviter','synthetic','127.0.0.1','synthetic'),"
            "($3,'invite-lock-joiner','synthetic','127.0.0.1','synthetic'),"
            "($4,'invite-lock-second-joiner','synthetic','127.0.0.1','synthetic')">>,
            [?OWNER, ?INVITER, ?JOINER, ?SECOND_JOINER]),
        lists:foreach(fun(Gid) ->
            {Type, Limit} = case Gid of 99013012 -> {1, 1}; _ -> {2, 3} end,
            rows(C, <<"INSERT INTO public.\"group\"(id,owner_uid,creator_uid,title,type,join_limit,member_count) "
                "VALUES($1,$2,$2,'synthetic invitation lock regression',$3,$4,2)">>,
                [Gid, ?OWNER, Type, Limit]),
            rows(C, <<"INSERT INTO public.group_member(id,group_id,user_id,role,status) "
                "VALUES($1,$2,$3,4,1),($4,$2,$5,1,1)">>,
                [Gid * 10, Gid, ?OWNER, Gid * 10 + 1, ?INVITER]),
            rows(C, <<"INSERT INTO public.group_member_generation(group_id,user_id,start_seq) "
                "VALUES($1,$2,1),($1,$3,1)">>, [Gid, ?OWNER, ?INVITER]),
            rows(C, <<"INSERT INTO public.msg_store_seq(conv_key,seq) VALUES('c2g:'||$1::bigint::text,10)">>, [Gid])
        end, ?GROUPS),
        rows(C, <<"UPDATE public.\"group\" SET member_max=3 WHERE id=$1">>, [99013014]),
        rows(C, <<"COMMIT">>, []),
        ok
    catch Class:Reason:Stack ->
        rows(C, <<"ROLLBACK">>, []),
        erlang:raise(Class, Reason, Stack)
    end.

cleanup_rows(C) ->
    [rows(C, <<"DELETE FROM public.", Table/binary, " WHERE group_id=ANY($1::bigint[])">>, [?GROUPS])
     || Table <- [<<"group_log">>, <<"group_member_generation">>, <<"group_member">>]],
    rows(C, <<"DELETE FROM public.msg_store_seq WHERE conv_key=ANY($1::varchar[])">>,
        [[<<"c2g:", (integer_to_binary(Gid))/binary>> || Gid <- ?GROUPS]]),
    rows(C, <<"DELETE FROM public.\"group\" WHERE id=ANY($1::bigint[])">>, [?GROUPS]),
    rows(C, <<"DELETE FROM public.\"user\" WHERE id=ANY($1::bigint[])">>,
        [[?OWNER, ?INVITER, ?JOINER, ?SECOND_JOINER]]),
    ok.

rows(C, Sql, Params) ->
    {ok, Rows} = elib_pg:query(C, Sql, Params),
    Rows.
