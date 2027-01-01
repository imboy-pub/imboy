-module(msg_journal_enterprise_authority_clock_tests).
-include_lib("eunit/include/eunit.hrl").

authority_time_wire_test() ->
    Identity = #{tenant => <<"clock-fixture">>, actor => 101,
        device => <<"enterprise-http:v1">>, session => <<159,0:248>>},
    Line = msg_journal_transport_codec:request(<<"clock">>,
        ensure_enterprise_lease_versions_at, [session, Identity, 200]),
    #{<<"op">> := Op, <<"args">> := Args} = json:decode(Line),
    ?assertEqual(<<"ensure_enterprise_lease_versions_at">>, Op),
    ?assertEqual({ok, {ensure_enterprise_lease_versions_at, session, Identity, 200}},
        imboy_journal_transport:decode_op(Op, Args, 5000)),
    V = #{actor => 1, device => 2, session => 3},
    Result = #{<<"v">> => 1, <<"req">> => <<"clock">>, <<"ok">> => true,
        <<"result">> => [<<"ok">>, [<<"ok">>, V, 123456],
            [<<"imboy_journal">>, <<"clock-fixture@127.0.0.1">>]]},
    ?assertEqual({ok, {ok, V, 123456}, {imboy_journal, 'clock-fixture@127.0.0.1'}},
        msg_journal_transport_codec:reply(ensure_enterprise_lease_versions_at,
            iolist_to_binary(json:encode(Result)))).

authoritative_lease_bounds_test_() ->
    pure_mock_fixture:isolated(fun authoritative_lease_bounds/0).

authoritative_lease_bounds() ->
    Tenant = <<"clock-fixture">>, Versions = #{actor => 1, device => 2, session => 3},
    PreviousTenant = application:get_env(imboy, journal_lease_tenant),
    PreviousTTL = application:get_env(imboy, journal_lease_ttl_seconds),
    ok = application:set_env(imboy, journal_lease_tenant, {dedicated, Tenant}),
    ok = application:set_env(imboy, journal_lease_ttl_seconds, 10),
    Now = erlang:system_time(millisecond),
    Issued = Now - 100,
    Resource = #{sender_kind => <<"human">>, sender_uid => 101, group_id => 19,
        expires_at_ms => Now + 60000, credential_binding =>
            #{credential_domain => integration_system, credential_id => 8, organization_id => 9}},
    try
        pure_mock_fixture:with_mocks([{imboy_journal, [
            {partition_cutover, 2, {ok, {ok, #{tenant => Tenant, cutover_epoch => 7}}, fixture}},
            {ensure_enterprise_lease_versions_at, 3, {ok, {ok, Versions, Issued}, fixture}},
            {enterprise_group_send_context, 4, fun(19, 7, Lease, _) ->
                ?assertEqual(Issued, maps:get(issued_at_ms, Lease)),
                ?assertEqual(Issued + 10000, maps:get(expires_at_ms, Lease)),
                {ok, {ok, #{member_version => 1, recipient_uids => [101]}}, fixture}
            end}
        ]}], fun() ->
            {ok, #{route := {7, Lease}}} = msg_journal_enterprise_direct_resource:provision_group_route(Resource, 500),
            ?assertEqual(Issued, maps:get(issued_at_ms, Lease)),
            ?assertEqual(Issued + 10000, maps:get(expires_at_ms, Lease)),
            ?assertEqual(0, meck:num_calls(imboy_journal, ensure_lease_versions, 3)),
            %% A Ra clock ahead cannot increase the caller's original expiry.
            Near = erlang:system_time(millisecond) + 1000,
            ok = meck:expect(imboy_journal, ensure_enterprise_lease_versions_at, 3,
                {ok, {ok, Versions, Near}, fixture}),
            ok = meck:expect(imboy_journal, enterprise_group_send_context, 4,
                fun(19, 7, P, _) ->
                    ?assertEqual(Near, maps:get(issued_at_ms, P)),
                    ?assertEqual(Near + 500, maps:get(expires_at_ms, P)),
                    {ok, {ok, #{member_version => 1, recipient_uids => [101]}}, fixture}
                end),
            {ok, _} = msg_journal_enterprise_direct_resource:provision_group_route(
                Resource#{expires_at_ms := Near + 500}, 500),
            %% No timestamp or zero/overflow/after absolute upper bound, or
            %% invalid versions: fail closed before context and never append.
            Calls = meck:num_calls(imboy_journal, enterprise_group_send_context, 4),
            Bad = [{ok, {ok, Versions}, fixture}, {ok, {ok, Versions, 0}, fixture},
                {ok, {ok, Versions, 16#8000000000000000}, fixture},
                {ok, {ok, Versions, maps:get(expires_at_ms, Resource)}, fixture},
                {ok, {ok, #{actor => 1}, Issued}, fixture}],
            lists:foreach(fun(Reply) ->
                ok = meck:expect(imboy_journal, ensure_enterprise_lease_versions_at, 3, Reply),
                ?assertEqual({error, security_gate_closed},
                    msg_journal_enterprise_direct_resource:provision_group_route(Resource, 500))
            end, Bad),
            ?assertEqual(Calls, meck:num_calls(imboy_journal, enterprise_group_send_context, 4)),
            %% Known authority clock regression remains denied, no tolerance.
            ok = meck:expect(imboy_journal, ensure_enterprise_lease_versions_at, 3,
                {ok, {ok, Versions, Issued}, fixture}),
            ok = meck:expect(imboy_journal, enterprise_group_send_context, 4,
                {ok, {error, lease_not_yet_valid}, fixture}),
            ?assertEqual({error, lease_not_yet_valid},
                msg_journal_enterprise_direct_resource:provision_group_route(Resource, 500)),
            ?assertEqual(0, meck:num_calls(imboy_journal, append_enterprise_group, 7))
        end)
    after
        restore(journal_lease_tenant, PreviousTenant),
        restore(journal_lease_ttl_seconds, PreviousTTL)
    end.

restore(Key, {ok, Value}) -> application:set_env(imboy, Key, Value);
restore(Key, undefined) -> application:unset_env(imboy, Key).
