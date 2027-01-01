-module(msg_journal_c2g_schema_gate_bootstrap_tests).
-include_lib("eunit/include/eunit.hrl").
-define(M, msg_journal_c2g_schema_gate).

delayed_activation_consistent_floor_test() ->
    scenario([{1,{error,member_not_ready}}, {1,{error,no_leader}},
        {1,{timeout,leader}}, {1,{error,{journal_unavailable,noproc}}},
        {1,{error,timeout}}, {1,{ok,legacy,leader}}], 700, 200,
        fun(F) -> ?assertEqual({ok,legacy,leader}, F()) end,
        [200,200,200,200,200,195], [100,100,100,100,100]).

bounded_timeout_clips_query_test() ->
    scenario([{5,{error,member_not_ready}}, {10,{timeout,leader}}],
        115, 50, fun(F) -> ?assertError(embedded_reader_floor_unknown,F()) end,
        [50,10], [100]).

deadline_does_not_accept_late_floor_test() ->
    scenario([{10,{ok,legacy,leader}}], 10, 100,
        fun(F) -> ?assertError(embedded_reader_floor_unknown,F()) end, [10], []).

unexpected_reply_is_not_retried_test() ->
    Bad = {ok,#{schema=>6},leader},
    scenario([{0,Bad}], 1000, 200, fun(F) -> ?assertEqual(Bad,F()) end, [200], []),
    Fatal = {error,member_identity_mismatch},
    scenario([{0,Fatal}], 1000, 200, fun(F) -> ?assertEqual(Fatal,F()) end, [200], []).

%% Fake monotonic clock/query/sleep test the real production loop, not a second
%% policy. Query costs are measured; each test checks exact remaining timeout.
scenario(Replies, Deadline, Timeout, Assert, Queries, Sleeps) ->
    put(clock, 0), put(responses, Replies), put(queries, []), put(sleeps, []),
    try
        Clock = fun() -> get(clock) end,
        Query = fun(Limit) ->
            put(queries, [Limit|get(queries)]),
            [{Cost,R}|Rest] = get(responses),
            put(responses, Rest), put(clock, get(clock)+Cost), R
        end,
        Sleep = fun(Ms) ->
            put(sleeps,[Ms|get(sleeps)]), put(clock,get(clock)+Ms), ok
        end,
        Assert(fun() -> ?M:await_embedded_reader_floor(Deadline, Timeout, Query, Clock, Sleep) end),
        ?assertEqual([],get(responses)),
        ?assertEqual(Queries,lists:reverse(get(queries))),
        ?assertEqual(Sleeps,lists:reverse(get(sleeps)))
    after
        lists:foreach(fun erase/1,[clock,responses,queries,sleeps])
    end.

cluster_delayed_activation_and_single_unchanged_test_() ->
    {timeout, 30, fun() -> pure_mock_fixture:run(fun actual_startup_modes/0) end}.

actual_startup_modes() ->
    meck:new(imboy_journal,[non_strict,no_link]),
    meck:new(msg_journal_route_dispatch,[non_strict,no_link]),
    try
        meck:expect(msg_journal_route_dispatch,mode,fun()->local end),
        application:set_env(imboy_journal,default_timeout,100),
        application:set_env(imboy_journal,cluster_bootstrap_timeout,500),
        application:set_env(imboy_journal,mode,cluster),
        meck:expect(imboy_journal,c2g_reader_floor_status,1,
            meck:seq([{error,member_not_ready},{ok,legacy,leader}])),
        ?assertEqual(ok,?M:bootstrap_embedded_reader()),
        ?assertEqual(2,meck:num_calls(imboy_journal,c2g_reader_floor_status,'_')),
        meck:reset(imboy_journal),
        application:set_env(imboy_journal,mode,single),
        meck:expect(imboy_journal,c2g_reader_floor_status,1,{error,member_not_ready}),
        ?assertError(embedded_reader_floor_unknown,?M:bootstrap_embedded_reader()),
        ?assertEqual(1,meck:num_calls(imboy_journal,c2g_reader_floor_status,'_')),
        meck:expect(imboy_journal,c2g_reader_floor_status,1,{ok,#{schema=>4},leader}),
        ?assertEqual(ok,?M:bootstrap_embedded_reader()),
        application:set_env(imboy_journal,mode,cluster),
        meck:expect(imboy_journal,c2g_reader_floor_status,1,{ok,#{schema=>5},leader}),
        meck:expect(imboy_journal,register_embedded_system_reader,2,{error,unsupported_topology}),
        ?assertError({embedded_reader_admission_failed,unsupported_topology},?M:bootstrap_embedded_reader()),
        ?assertEqual(1,meck:num_calls(imboy_journal,register_embedded_system_reader,'_')),
        meck:reset(imboy_journal),
        application:set_env(imboy_journal,mode,disabled),
        ?assertEqual(ok,?M:bootstrap_embedded_reader()),
        meck:expect(msg_journal_route_dispatch,mode,fun()->remote end),
        application:set_env(imboy_journal,mode,cluster),
        ?assertEqual(ok,?M:bootstrap_embedded_reader()),
        ?assertEqual(0,meck:num_calls(imboy_journal,c2g_reader_floor_status,'_')),
        ?assertEqual(0,meck:num_calls(imboy_journal,register_embedded_system_reader,'_'))
    after
        meck:unload([imboy_journal,msg_journal_route_dispatch])
    end.

%% Actual loaded BEAM identity, not a mocked digest. Neither prior schema-5
%% roster can stand in for the complete workspace removal/rejoin contract;
%% schema-4 startup is covered separately above. Registration is peer-local.
workspace_removal_rejoin_reader_inventory_test_() ->
    pure_mock_fixture:isolated(fun() ->
        OldModules = [
            msg_journal_c2g_event, msg_journal_c2g_projection,
            msg_journal_c2g_delivery, msg_journal_c2g_offline,
            imboy_journal_enterprise_group_member_event,
            enterprise_group_system_mutation_projector,
            msg_journal_c2g_control_projection,
            msg_journal_c2c_projector_callback
        ],
        RemovalModules = OldModules ++ [
            imboy_journal_group_removal, imboy_journal_member_receipt,
            imboy_journal
        ],
        Modules = ?M:system_reader_modules(),
        ?assertEqual(RemovalModules ++ [
            imboy_journal_group_auth, workspace_qr_rejoin_authority,
            group_journal_rejoin_logic
        ], Modules),
        {ok, OldFp, OldDigest} = imboy_journal_embedded_reader:identity(OldModules),
        {ok, RemovalFp, RemovalDigest} = imboy_journal_embedded_reader:identity(RemovalModules),
        {ok, NewFp, NewDigest} = imboy_journal_embedded_reader:identity(Modules),
        ?assertNotEqual(OldFp, NewFp),
        ?assertNotEqual(OldDigest, NewDigest),
        ?assertNotEqual(RemovalFp, NewFp),
        ?assertNotEqual(RemovalDigest, NewDigest),
        try
            ?assertEqual({error, reader_bundle_unverified},
                imboy_journal_embedded_reader:register(Modules, OldFp, 1)),
            ?assertEqual({error, reader_bundle_unverified},
                imboy_journal_embedded_reader:register(Modules, RemovalFp, 1)),
            ?assertEqual({error, reader_admission_required},
                imboy_journal_embedded_reader:registered()),
            ?assertEqual(ok, imboy_journal_embedded_reader:register(Modules, NewFp, 1)),
            ?assertEqual({ok, NewFp, 1}, imboy_journal_embedded_reader:registered())
        after
            imboy_journal_embedded_reader:clear()
        end
    end).
