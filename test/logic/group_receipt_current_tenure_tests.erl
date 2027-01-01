-module(group_receipt_current_tenure_tests).
-include_lib("eunit/include/eunit.hrl").

current_receipt_authority_test_() ->
    {timeout,35,fun() -> pure_mock_fixture:run(fun current_receipt_authority/0) end}.

current_receipt_authority() ->
    ok = application:set_env(imboy,journal_lease_tenant,{dedicated,<<"T">>}),
    pure_mock_fixture:with_mocks([
        {elib_pg,[{query,2,fun(Sql,[19,22]) ->
            verify_query(Sql),
            {ok,[row(1,3,true)]}
        end}]},
        {msg_journal_route_group_read,[
            {group_member_status,5,fun(19,<<"T">>,1,22,_) -> {ok,{ok,active,3},leader} end},
            {check_group_parent_authority,5,
                fun(<<"T">>,19,1,22,_) -> {ok,{ok,7,3},leader} end}
        ]}
    ],fun() ->
        %% Current exact projected rejoin + live member and parent read.
        ?assert(group_member_repo:receipt_member_current(19,22)),
        lists:foreach(fun(ParentReply) ->
            meck:expect(msg_journal_route_group_read,check_group_parent_authority,
                fun(<<"T">>,19,1,22,_) -> ParentReply end),
            ?assertNot(group_member_repo:receipt_member_current(19,22))
        end,[{ok,{ok,7,2},leader},
            {ok,{error,group_parent_denied},leader},
            {ok,{error,group_parent_authority_unavailable},leader},
            {error,dependency_unavailable},{timeout,leader}]),
        lists:foreach(fun(Class) ->
            meck:expect(msg_journal_route_group_read,check_group_parent_authority,
                fun(<<"T">>,19,1,22,_) -> meck:exception(Class,parent_call_failed) end),
            ?assertNot(group_member_repo:receipt_member_current(19,22))
        end,[throw,exit,error]),
        meck:expect(msg_journal_route_group_read,check_group_parent_authority,
            fun(<<"T">>,19,1,22,_) -> error(should_not_check_parent) end),
        ParentCalls=meck:num_calls(msg_journal_route_group_read,check_group_parent_authority,5),
        lists:foreach(fun(MemberReply) ->
            meck:expect(msg_journal_route_group_read,group_member_status,
                fun(19,<<"T">>,1,22,_) -> MemberReply end),
            ?assertNot(group_member_repo:receipt_member_current(19,22))
        end,[{ok,{ok,revoked,4},leader},{ok,{ok,active,5},leader},
            {ok,{ok,absent},leader},{timeout,leader}]),
        ?assertEqual(ParentCalls,meck:num_calls(msg_journal_route_group_read,check_group_parent_authority,5)),
        %% Personal owned group: exact current member, no parent dependency.
        meck:expect(elib_pg,query,fun(Sql,[19,22]) ->
            verify_query(Sql),{ok,[row(1,3,false)]} end),
        meck:expect(msg_journal_route_group_read,group_member_status,
            fun(19,<<"T">>,1,22,_) -> {ok,{ok,active,3},leader} end),
        ?assert(group_member_repo:receipt_member_current(19,22)),
        ?assertEqual(ParentCalls,meck:num_calls(msg_journal_route_group_read,check_group_parent_authority,5)),
        %% Unowned group: retain PG-only access, including legacy workspace.
        MemberCalls=meck:num_calls(msg_journal_route_group_read,group_member_status,5),
        meck:expect(elib_pg,query,fun(Sql,[19,22]) ->
            verify_query(Sql),{ok,[row(0,1,true)]} end),
        ?assert(group_member_repo:receipt_member_current(19,22)),
        ?assertEqual(MemberCalls,meck:num_calls(msg_journal_route_group_read,group_member_status,5)),
        ?assertEqual(ParentCalls,meck:num_calls(msg_journal_route_group_read,check_group_parent_authority,5)),
        lists:foreach(fun(Reply) ->
            meck:expect(elib_pg,query,fun(Sql,[19,22]) -> verify_query(Sql),Reply end),
            ?assertNot(group_member_repo:receipt_member_current(19,22))
        end,[{ok,[]},{error,unavailable},{ok,[row(0,3,true)]}]),
        %% Legacy original-tenure predicate untouched, not global permission.
        Old=msg_journal_c2g_cutover_repo:active_member_sql(<<"g">>,<<"u">>),
        ?assertNotEqual(nomatch,binary:match(Old,<<"NOT EXISTS">>)),
        ?assertEqual(nomatch,binary:match(Old,<<"fn_msg_journal_c2g_current_member">>))
    end).

row(Epoch,Version,Parent) ->
    #{<<"epoch">>=>Epoch,<<"member_version">>=>Version,<<"parent_required">>=>Parent}.

verify_query(Sql) ->
    lists:foreach(fun(Fragment) -> ?assertNotEqual(nomatch,binary:match(Sql,Fragment)) end,
        [<<"g.status=1">>,<<"gm.status=1">>,
         <<"fn_msg_journal_c2g_current_member(gm.group_id,gm.user_id)">>,
         <<"max(r.member_version)">>,<<"r.cutover_epoch=gc.cutover_epoch">>,
         <<"ra_group.scope">>,<<"ra_om.status='active'">>,<<"c.discussion_group_id=g.id">>]).
