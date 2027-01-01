-module(msg_journal_enterprise_revoked_status_tests).
-include_lib("eunit/include/eunit.hrl").

%% Real paired decoder + actual Journal ownership/status read + actual JSON
%% representation, not a generic atom conversion or an invented absent value.
owned_member_status_wire_test() ->
    Tenant = <<"owned-member-status">>, Group = 19, Epoch = 7, Actor = 101,
    Partition = <<"c2g:19">>, Server = {imboy_journal, 'member-status@127.0.0.1'},
    State = #{partition_owners => #{Partition => {Tenant, {active, Epoch}}},
        partition_cutovers => #{Partition => #{tenant => Tenant, cutover_epoch => Epoch}},
        group_members => #{{Group, Epoch} => #{Actor => #{status => revoked, version => 2},
            102 => #{status => active, version => 3}}}},
    Op = group_member_status,
    Line = msg_journal_transport_codec:request(<<"status">>, Op, [Group, Tenant, Epoch, Actor, 200]),
    #{<<"op">> := OpBin, <<"args">> := Args} = json:decode(Line),
    ?assertEqual({ok, {Op, Group, Tenant, Epoch, Actor, 200}},
        imboy_journal_transport:decode_op(OpBin, Args, 5000)),
    Inputs = [{Group,Tenant,Epoch,Actor,{ok,revoked,2}},
        {Group,Tenant,Epoch,102,{ok,active,3}},
        {Group,Tenant,Epoch,103,{ok,absent}},
        {Group,<<"foreign">>,Epoch,103,{error,group_owner_mismatch}},
        {Group,Tenant,8,103,{error,group_owner_mismatch}},
        {20,Tenant,Epoch,103,{error,group_owner_mismatch}}],
    lists:foreach(fun({G,T,E,A,Expected}) ->
        Actual = imboy_journal_group_auth:member_status(G,T,E,A,State),
        ?assertEqual(Expected, Actual),
        JsonResult = imboy_journal_transport:jsonable({ok,Actual,Server}),
        Result = #{<<"v">> => 1, <<"req">> => <<"status">>, <<"ok">> => true,
            <<"result">> => JsonResult},
        ?assertEqual({ok,Expected,Server}, msg_journal_transport_codec:reply(Op,
            iolist_to_binary(json:encode(Result))))
    end, Inputs),
    ?assertEqual(403, enterprise_internal_error:http_status(<<"organization_boundary_violation">>)),
    ?assertEqual(503, enterprise_internal_error:http_status(<<"security_gate_closed">>)).

known_human_denial_both_routes_test_() ->
    pure_mock_fixture:isolated(fun known_human_denial_both_routes/0).

known_human_denial_both_routes() ->
    Tenant = <<"known-human-denial">>, Group = 19, Epoch = 7, Actor = 101,
    Now = erlang:system_time(millisecond),
    Expiry = Now + 60000,
    Lease = #{tenant => Tenant, actor => Actor, expires_at_ms => Expiry},
    Resource = #{sender_kind => <<"human">>, sender_uid => Actor, group_id => Group,
        msg_type => <<"text">>, payload => #{<<"content">> => <<"fixture">>},
        expires_at_ms => Expiry, route => {Epoch, Lease}, source_kind => integration_system,
        source_id => 8, organization_id => 9, receipt => #{key => <<"receipt">>},
        credential_binding => #{credential_domain => integration_system, credential_id => 8,
            organization_id => 9},
        resource_revisions => [{<<"fixture">>,1,<<1>>}], message_fingerprint => <<1:256>>},
    Witness = #{organization_id => 9},
    PreviousTenant = application:get_env(imboy, journal_lease_tenant),
    PreviousTtl = application:get_env(imboy, journal_lease_ttl_seconds),
    ok = application:set_env(imboy, journal_lease_tenant, {dedicated, Tenant}),
    ok = application:set_env(imboy, journal_lease_ttl_seconds, 60),
    Denied = {error,{<<"organization_boundary_violation">>,sender_not_group_member}},
    Original = {error,group_parent_denied},
    ContextDenied = {ok,Original,fixture},
    try
        pure_mock_fixture:with_mocks([{imboy_journal, [
            {partition_cutover, 2, {ok,{ok,#{tenant => Tenant,cutover_epoch => Epoch}},fixture}},
            {ensure_enterprise_lease_versions_at, 3,
                {ok,{ok,#{actor => 1,device => 1,session => 1},Now},fixture}},
            {enterprise_receipt_cutover, 3, {ok,{ready,8,0,<<>>},fixture}},
            {enterprise_group_send_context,4,ContextDenied},
            {enterprise_system_group_send_context,7,ContextDenied},
            {group_member_status,5,fun(G,T,E,A,Timeout) when
                G =:= Group,T =:= Tenant,E =:= Epoch,A =:= Actor,
                is_integer(Timeout), Timeout > 0, Timeout =< 1000 ->
                    {ok,{ok,revoked,2},fixture}
                end}
        ]}], fun() ->
            Both = fun(Expected) ->
                ?assertEqual(Expected,msg_journal_enterprise_direct_resource:provision_group_route(Resource,1000)),
                ?assertEqual(Expected,msg_journal_enterprise_direct_send:submit_group(Resource,Witness,1000))
            end,
            Both(Denied),
            ?assertEqual(2,meck:num_calls(imboy_journal,group_member_status,5)),
            StatusCases = [
                {{ok,{ok,absent},fixture},Denied},
                {{ok,{ok,active,3},fixture},Original},
                {{ok,{ok,revoked,0},fixture},Original},
                {{ok,{ok,revoked,16#8000000000000000},fixture},Original},
                {{ok,{ok,revoked,<<"2">>},fixture},Original},
                {{ok,{error,group_owner_mismatch},fixture},Original},
                {{ok,{error,group_member_version_mismatch},fixture},Original},
                {{error,unavailable},Original},
                {{timeout,fixture},Original},
                {malformed,Original}
            ],
            lists:foreach(fun({Reply,Expected}) ->
                ok = meck:expect(imboy_journal,group_member_status,5,
                    fun(G,T,E,A,Timeout) when G =:= Group,T =:= Tenant,E =:= Epoch,A =:= Actor,
                        is_integer(Timeout),Timeout > 0,Timeout =< 1000 -> Reply end),
                Both(Expected)
            end,StatusCases),
            Calls = meck:num_calls(imboy_journal,group_member_status,5),
            %% System, other errors, mismatched actor/group or expired deadline
            %% do not initiate the additional membership read.
            Sys = Resource#{sender_kind := <<"system">>,
                origin_extra => #{integration_system_id => 8,display_name => <<"system">>}},
            ?assertEqual(Original,msg_journal_enterprise_direct_send:submit_group(Sys,Witness,1000)),
            lists:foreach(fun(Reason) ->
                ok = meck:expect(imboy_journal,enterprise_group_send_context,4,{ok,{error,Reason},fixture}),
                Both({error,Reason})
            end,[group_member_version_mismatch,lease_not_yet_valid,group_owner_mismatch,security_gate_closed]),
            Future = erlang:monotonic_time(millisecond)+1000,
            Class = fun(R,G,E,L,D) ->
                msg_journal_enterprise_direct_resource:classify_group_context_error(
                    group_parent_denied,R,G,E,L,D)
            end,
            ?assertEqual(Original,Class(Resource,Group,Epoch,Lease#{actor := 102},Future)),
            ?assertEqual(Original,Class(Resource,20,Epoch,Lease,Future)),
            ?assertEqual(Original,Class(Resource,Group,Epoch,Lease,erlang:monotonic_time(millisecond)-1)),
            ?assertEqual(Calls,meck:num_calls(imboy_journal,group_member_status,5)),
            %% Even authoritative revocation delivered after the caller's
            %% deadline remains original retryable denial.
            ok = meck:expect(imboy_journal,group_member_status,5,fun(_,_,_,_,Timeout) ->
                ?assert(Timeout > 0 andalso Timeout =< 100),
                timer:sleep(Timeout+5),{ok,{ok,revoked,2},fixture}
            end),
            ?assertEqual(Original,Class(Resource,Group,Epoch,Lease,
                erlang:monotonic_time(millisecond)+100)),
            ?assertEqual(Calls+1,meck:num_calls(imboy_journal,group_member_status,5)),
            ?assertEqual(0,meck:num_calls(imboy_journal,append_enterprise_group,7)),
            ?assertEqual(0,meck:num_calls(imboy_journal,append_enterprise_system_group,5)),
            ?assertEqual(0,meck:num_calls(imboy_journal,expiring_grant,3))
        end)
    after
        restore(journal_lease_tenant,PreviousTenant),
        restore(journal_lease_ttl_seconds,PreviousTtl)
    end.

restore(Key,{ok,Value}) -> application:set_env(imboy,Key,Value);
restore(Key,undefined) -> application:unset_env(imboy,Key).
