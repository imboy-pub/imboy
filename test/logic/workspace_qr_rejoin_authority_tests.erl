-module(workspace_qr_rejoin_authority_tests).
-include_lib("eunit/include/eunit.hrl").

-define(T, <<"t">>).
-define(KEY, {19,1,22,2}).
-define(H, <<7:256>>).
-define(AUTH, {11,1,?H}).
-define(D, 1893456000000).

workspace_qr_targeted_snapshot_test_() ->
    {timeout,35,fun() -> pure_mock_fixture:run(fun targeted_snapshot/0) end}.

targeted_snapshot() ->
    {ok, Token} = imboy_journal_group_auth:workspace_rejoin_token(
        ?T,19,1,22,2,11,1,?H,7),
    Grants = #{11 => {1,?D}, 33 => {4,?D}},
    Expected = Grants#{22 => {1,?D}},
    pure_mock_fixture:with_mocks([
        {elib_pg,[{query,3,fun(_,Sql,Params) ->
            query(Sql,Params,7,<<"unrelated-published-token">>,<<"published">>,true)
        end}]},
        {group_parent_authority_intent_repo,[
            {reserve_tx,5,fun(_,T,19,1,K) when T=:=?T,K=:=Token ->
                {ok,8,<<"reserved">>}
            end},
            {workspace_grants_tx,4,fun(_,19,1,Ttl) when Ttl>0 -> {ok,Grants} end},
            {stage_tx,6,fun(_,19,1,8,K,G) when K=:=Token,G=:=Expected -> ok end}
        ]}
    ],fun() ->
        ?assertEqual({ok,{workspace_qr,?KEY,
            {workspace_inviter,11,1,?H,8,Token},{?T,19,1,8,Token}}},
            workspace_qr_rejoin_authority:stage_tx(self(),?T,?KEY,?AUTH,revoked)),
        ?assertEqual(1,meck:num_calls(group_parent_authority_intent_repo,reserve_tx,5)),
        ?assertEqual(1,meck:num_calls(group_parent_authority_intent_repo,stage_tx,6))
    end).

workspace_qr_ready_replay_and_invalid_test_() ->
    {timeout,35,fun() -> pure_mock_fixture:run(fun ready_replay_and_invalid/0) end}.

ready_replay_and_invalid() ->
    {ok, Token} = imboy_journal_group_auth:workspace_rejoin_token(
        ?T,19,1,22,2,11,1,?H,7),
    pure_mock_fixture:with_mocks([
        {elib_pg,[{query,3,fun(_,Sql,Params) ->
            query(Sql,Params,8,Token,<<"ready">>,true)
        end}]},
        {group_parent_authority_intent_repo,[
            {reserve_tx,5,fun(_,_,_,_,_) -> error(unexpected_reservation) end},
            {stage_tx,6,fun(_,_,_,_,_,_) -> error(unexpected_stage) end}
        ]}
    ],fun() ->
        ?assertEqual({ok,{workspace_qr,?KEY,
            {workspace_inviter,11,1,?H,8,Token},{?T,19,1,8,Token}}},
            workspace_qr_rejoin_authority:stage_tx(self(),?T,?KEY,?AUTH,revoked)),
        ?assertEqual({ok,{workspace_qr,?KEY,{workspace_inviter_replay,11,1,?H},none}},
            workspace_qr_rejoin_authority:stage_tx(self(),?T,?KEY,?AUTH,active)),
        meck:expect(elib_pg,query,fun(_,Sql,Params) ->
            query(Sql,Params,8,Token,<<"ready">>,false)
        end),
        ?assertEqual({error,invalid_group_invitation},
            workspace_qr_rejoin_authority:stage_tx(self(),?T,?KEY,?AUTH,revoked)),
        meck:expect(elib_pg,query,fun(_,Sql,Params) ->
            query(Sql,Params,8,<<"other-pending-parent-token">>,<<"held">>,true)
        end),
        ?assertEqual({error,group_parent_intent_conflict},
            workspace_qr_rejoin_authority:stage_tx(self(),?T,?KEY,?AUTH,revoked)),
        ?assertEqual(0,meck:num_calls(group_parent_authority_intent_repo,reserve_tx,5)),
        ?assertEqual(0,meck:num_calls(group_parent_authority_intent_repo,stage_tx,6))
    end).

query(<<"SELECT scope FROM ",_/binary>>,[19],_,_,_,_) ->
    {ok,[#{<<"scope">>=><<"workspace">>}]};
query(<<"SELECT 1 AS eligible FROM ",_/binary>>=Sql,[19,1,22,2,11],_,_,_,Eligible) ->
    ?assertNotEqual(nomatch,binary:match(Sql,<<"gm.role=1">>)),
    ?assertNotEqual(nomatch,binary:match(Sql,<<"w.status='active'">>)),
    ?assertNotEqual(nomatch,binary:match(Sql,<<"issuer.status=1">>)),
    ?assertNotEqual(nomatch,binary:match(Sql,<<"ra_om.status='active'">>)),
    case Eligible of
        true -> {ok,[#{<<"eligible">>=>1}]};
        false -> {ok,[]}
    end;
query(<<"SELECT revision,token,state FROM ",_/binary>>,[19,1,?T],Revision,Token,State,_) ->
    {ok,[#{<<"revision">>=>Revision,<<"token">>=>Token,<<"state">>=>State}]}.

workspace_qr_publication_unknown_test_() ->
    {timeout,35,fun() -> pure_mock_fixture:run(fun publication_unknown/0) end}.

publication_unknown() ->
    {ok, Token} = imboy_journal_group_auth:workspace_rejoin_token(
        ?T,19,1,22,2,11,1,?H,7),
    Grants = #{11=>{1,?D},22=>{1,?D}},
    Row = {?T,19,1,8,Token,Grants},
    pure_mock_fixture:with_mocks([
        {group_parent_authority_intent_repo,[
            {pending_snapshot,4,fun(19,1,8,K) when K=:=Token -> {ok,Row} end},
            {mark_published,4,fun(19,1,8,K) when K=:=Token -> ok end}
        ]},
        {msg_journal_route_group_write,[
            {publish_group_parent_authority,7,
                fun(T,19,1,8,K,G,_) when T=:=?T,K=:=Token,G=:=Grants -> {timeout,leader} end}
        ]}
    ],fun() ->
        ?assertEqual({error,{group_parent_publish_unconfirmed,{timeout,leader}}},
            workspace_qr_rejoin_authority:publish({?T,19,1,8,Token})),
        ?assertEqual(0,meck:num_calls(group_parent_authority_intent_repo,mark_published,4)),
        meck:expect(msg_journal_route_group_write,publish_group_parent_authority,
            fun(T,19,1,8,K,G,_) when T=:=?T,K=:=Token,G=:=Grants -> {ok,ok,leader} end),
        ?assertEqual(ok,workspace_qr_rejoin_authority:publish({?T,19,1,8,Token})),
        ?assertEqual(1,meck:num_calls(group_parent_authority_intent_repo,mark_published,4)),
        ?assertEqual(ok,workspace_qr_rejoin_authority:publish(none))
    end).
