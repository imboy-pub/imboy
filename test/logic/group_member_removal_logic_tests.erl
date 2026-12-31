-module(group_member_removal_logic_tests).
-include_lib("eunit/include/eunit.hrl").

owned_test_() ->
    pure_mock_fixture:isolated(fun owned/0).

owned() ->
    Identity = #{current_uid => 71, auth_did => <<"did">>},
    Proof = #{actor => 71, tenant => <<"fixture">>, device => <<"did">>},
    Mocks = [
        {group_member_logic, [
            {journal_group_epoch, 1, fun
                (42) -> {ok, 3};
                (43) -> unowned
            end}
        ]},
        {auth_ds, [{native_journal_identity, 1, fun(<<"fixture">>) -> {ok, Identity} end}]},
        {msg_journal_ws_session, [
            {authorize_http, 1, fun(I) when I =:= Identity -> {ok, I} end},
            {proof, 1, fun(I) when I =:= Identity -> {ok, Proof} end}
        ]},
        {msg_journal_projector, [{timeout_ms, 0, fun() -> 5000 end}]},
        {msg_journal_c2g_cutover_repo, [{await_revocations, 4, fun(42, 3, [72], 6) -> true end}]},
        {msg_journal_route_group_write, [
            {remove_group_member, 5, fun(
                42, 3, #{target := 72, actor_version := 3, target_version := 5}, P, 5000
            ) when
                P =:= Proof
            ->
                {ok, {ok, revoked, 6}, leader}
            end}
        ]}
    ],
    pure_mock_fixture:with_mocks(Mocks, fun() ->
        application:set_env(imboy, journal_lease_tenant, {dedicated, <<"fixture">>}),
        S = #{current_uid => 71, current_did => <<"did">>},
        B = #{<<"journal_actor_version">> => 3, <<"journal_member_version">> => <<"5">>},
        C = #{authorization => <<"fixture">>, did => <<"did">>, body => B},
        ?assertEqual(
            {error, <<"membership_changed">>}, group_member_removal_logic:remove([72], 43, 71, C, S)
        ),
        Remove = fun(Uids, Req, State) ->
            group_member_removal_logic:remove(Uids, 42, 71, Req, State)
        end,
        ?assertMatch({error, _}, Remove([72, 73], C, S)),
        ?assertMatch({error, _}, Remove([72], C, maps:remove(current_did, S))),
        ?assertMatch({error, _}, Remove([72], C#{did := <<"other">>}, S)),
        ?assertMatch({error, _}, Remove([72], C, S#{jwt_purpose => web_human})),
        ?assertMatch({error, _}, Remove([72], C, S)),
        ?assertMatch({error, _}, Remove([72], C#{body := B#{<<"journal_member_epoch">> => 2}}, S)),
        ?assertEqual(0, meck:num_calls(msg_journal_ws_session, authorize_http, 1)),
        ?assertMatch(
            {ok, #{<<"projection_pending">> := false, <<"journal_member_version">> := 6}},
            Remove([72], C#{body := B#{<<"journal_member_epoch">> => 3}}, S)
        ),
        ?assertEqual(1, meck:num_calls(msg_journal_route_group_write, remove_group_member, 5))
    end).

invalid_projection_test() ->
    {ok, #{partition_key := Partition} = Event} = imboy_journal_group_removal:event(
        19, 1, #{target => 104, target_version => 1, actor_version => 1}, #{actor => 102}
    ),
    lists:foreach(
        fun(Bad) ->
            ?assertThrow(
                {rollback, invalid_c2g_control_event},
                msg_journal_c2g_control_projection:project(self(), Partition, 1, Bad)
            )
        end,
        [
            Event#{producer_id := <<"104">>},
            Event#{partition_seq => 2},
            Event#{event_id := <<"wrong">>},
            Event#{schema_version := 2}
        ]
    ).
