-module(msg_journal_c2g_routing_tests).
-include_lib("eunit/include/eunit.hrl").

send_rejects_unowned_or_unavailable_group_test_() ->
    [
        {Name, fun() -> assert_send_rejected(OwnerReply) end}
     || {Name, OwnerReply} <- [
            {"unowned", {ok, {ok, unowned}, leader}},
            {"no quorum", {error, unavailable}}
        ]
    ].

assert_send_rejected(OwnerReply) ->
    pure_mock_fixture:run(fun() ->
        pure_mock_fixture:with_mocks(
            [
                {msg_rate_logic, [{check_and_record, 1, ok}]},
                {imboy_journal, [{partition_cutover, 2, OwnerReply}]},
                {group_member_logic, [{send_precheck, 2, member}]}
            ],
            fun() ->
                {reply, Reply} = msg_c2g_logic:c2g(<<"c2g-test-id">>, 11, #{<<"to">> => <<"22">>}),
                ?assertEqual(<<"service_unavailable">>, maps:get(<<"action">>, Reply)),
                ?assertEqual(0, meck:num_calls(group_member_logic, send_precheck, '_'))
            end
        )
    end).

self_leave_rejects_unowned_or_non_native_scope_test() ->
    pure_mock_fixture:run(fun() ->
        pure_mock_fixture:with_mocks(
            [
                {elib_pg, [{one, 2, {ok, #{}}}]},
                {imboy_journal, [{leave_group, 5, {ok, {ok, revoked, 2}, leader}}]}
            ],
            fun() ->
                Native = #{current_did => <<"native-did">>},
                Denied = {error, <<"service_unavailable">>},
                ?assertEqual(Denied, msg_journal_c2g_leave:route(22, 11, undefined, Native)),
                ?assertEqual(
                    Denied,
                    msg_journal_c2g_leave:route(22, 11, undefined, Native#{jwt_purpose => web_human})
                ),
                ?assertEqual(0, meck:num_calls(imboy_journal, leave_group, '_'))
            end
        )
    end).

c2g_ack_zero_update_requires_persisted_receipt_test_() ->
    [
        fun() ->
            pure_mock_fixture:run(fun() ->
                pure_mock_fixture:with_mocks(
                    [{elib_pg, [{execute, 2, {ok, 0}}, {one, 2, {ok, Found}}]}],
                    fun() ->
                        ?assertEqual(
                            Expected, msg_c2g_timeline_repo:client_ack(11, <<"c2g-test-id">>)
                        )
                    end
                )
            end)
        end
     || {Found, Expected} <- [
            {#{<<"client_ack">> => true}, {ok, 0}},
            {#{<<"client_ack">> => false}, {error, <<"ack_persistence_failed">>}},
            {#{}, {error, <<"ack_persistence_failed">>}}
        ]
    ].

self_leave_fenced_group_test_() ->
    [
        pure_mock_fixture:isolated(fun() -> check_leave(Scope, Result, Expected) end)
     || {Scope, Result, Expected} <- [
            {true, {ok, revoked, 2}, ok},
            {true, {ok, already_revoked, 2}, ok},
            {true, {error, owner_must_transfer_or_disband},
                {error, <<"owner_must_transfer_or_disband">>}},
            {true, {error, group_member_version_mismatch}, {error, <<"service_unavailable">>}},
            {false, {ok, revoked, 2}, {error, <<"service_unavailable">>}}
        ]
    ].

check_leave(Scope, Result, Expected) ->
    Auth = #{current_uid => 11, auth_did => <<"device">>},
    Proof = #{actor => 11, device => <<"device">>, tenant => <<"tenant">>},
    State = #{current_did => <<"device">>, journal_http_auth => Auth},
    Fence = #{tenant => <<"tenant">>, cutover_epoch => 7},
    pure_mock_fixture:with_mocks(
        [
            {msg_journal_ws_session, [{proof, 1, {ok, Proof}}]},
            {imboy_journal, [
                {partition_cutover, 2, {ok, {ok, Fence}, leader}},
                {personal_group_scope_ready, 4, {ok, {ok, Scope}, leader}},
                {leave_group, 5, fun(22, 7, 1, P, _) when P =:= Proof -> {ok, Result, leader} end}
            ]}
        ],
        fun() ->
            ?assertEqual(Expected, msg_journal_c2g_leave:route(22, 11, undefined, State)),
            ?assertEqual(Scope, meck:called(imboy_journal, leave_group, '_'))
        end
    ).
