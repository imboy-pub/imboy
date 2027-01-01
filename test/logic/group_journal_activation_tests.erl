-module(group_journal_activation_tests).
-include_lib("eunit/include/eunit.hrl").

%% The callback is exercised synchronously inside an isolated peer.  The
%% production worker merely serializes calls and schedules these same steps.
activation_retries_committed_epoch_and_requires_strict_roles_test_() ->
    {timeout, 35, fun() -> pure_mock_fixture:run(fun retry_committed_epoch/0) end}.

retry_committed_epoch() ->
    with_tenant(fun() ->
        pure_mock_fixture:with_mocks(
            [
                {msg_journal_route_group_write, [
                    {supports_personal_group_activation, 1, fun(_) -> {ok, ok, leader} end}
                ]},
                {msg_journal_c2g_activation_repo, [
                    {scope, 2, fun(17, <<"owned">>) -> {ok, personal} end},
                    {prepare, 2, fun(17, <<"owned">>) -> {ok, 1} end},
                    {complete, 2, fun(17, <<"owned">>) -> ok end}
                ]},
                {msg_journal_c2g_cutover_logic, [
                    {activate_new_personal, 3, fun(17, 1, _) ->
                        case get(fail_activation) of
                            true -> {error, outcome_unknown};
                            _ -> {ok, #{cutover_epoch => 1}}
                        end
                    end}
                ]}
            ],
            fun() ->
                put(fail_activation, true),
                ?assertEqual(
                    {reply, {error, outcome_unknown}, 0},
                    group_journal_activation:handle_call({ensure, 17}, self(), 0)
                ),
                ?assertEqual(0, meck:num_calls(msg_journal_c2g_activation_repo, complete, 2)),
                erase(fail_activation),
                ?assertEqual(
                    {reply, ok, 0},
                    group_journal_activation:handle_call({ensure, 17}, self(), 0)
                ),
                ?assertEqual(2, meck:num_calls(msg_journal_c2g_activation_repo, prepare, 2)),
                ?assertEqual(1, meck:num_calls(msg_journal_c2g_activation_repo, complete, 2))
            end
        )
    end).

remote_transport_cannot_leave_an_unfinishable_fence_test_() ->
    {timeout, 35, fun() ->
        pure_mock_fixture:run(fun() ->
            with_tenant(fun() ->
                pure_mock_fixture:with_mocks(
                    [
                        {msg_journal_route_group_write, [
                            {supports_personal_group_activation, 1, fun(_) ->
                                {error, unknown_operation}
                            end}
                        ]},
                        {msg_journal_c2g_activation_repo, [
                            {scope, 2, fun(17, <<"owned">>) -> {ok, personal} end},
                            {prepare, 2, fun(_, _) -> error(unexpected_prepare) end}
                        ]}
                    ],
                    fun() ->
                        ?assertEqual(
                            {reply, {error, group_activation_control_unsupported}, 0},
                            group_journal_activation:handle_call({ensure, 17}, self(), 0)
                        ),
                        ?assertEqual(0, meck:num_calls(msg_journal_c2g_activation_repo, prepare, 2))
                    end
                )
            end)
        end)
    end}.

no_intent_never_implies_readiness_test_() ->
    {timeout, 35, fun() ->
        pure_mock_fixture:run(fun() ->
            with_tenant(fun() ->
                pure_mock_fixture:with_mocks(
                    [
                        {msg_journal_route_group_write, [
                            {supports_personal_group_activation, 1, fun(_) -> {ok, ok, leader} end}
                        ]},
                        {msg_journal_c2g_activation_repo, [
                            {scope, 2, fun(17, <<"owned">>) -> {ok, personal} end},
                            {prepare, 2, fun(17, <<"owned">>) ->
                                {error, group_activation_not_pending}
                            end}
                        ]},
                        {msg_journal_route_lease, [
                            {partition_cutover, 2, fun(<<"c2g:17">>, _) ->
                                case get(mapping) of
                                    true -> {ok, {ok, #{tenant => <<"owned">>, cutover_epoch => 1}}, leader};
                                    _ -> {ok, {ok, unowned}, leader}
                                end
                            end}
                        ]}
                    ],
                    fun() ->
                        ?assertEqual(
                            {reply, {error, group_activation_not_pending}, 0},
                            group_journal_activation:handle_call({ensure, 17}, self(), 0)
                        ),
                        put(mapping, true),
                        ?assertEqual(
                            {reply, ok, 0},
                            group_journal_activation:handle_call({ensure, 17}, self(), 0)
                        ),
                        erase(mapping)
                    end
                )
            end)
        end)
    end}.

enqueue_registers_after_commit_without_preparing_in_http_test_() ->
    {timeout, 35, fun() ->
        pure_mock_fixture:run(fun() ->
            with_tenant(fun() ->
                pure_mock_fixture:with_mocks(
                    [
                        {msg_journal_c2g_activation_repo, [
                            {enqueue_tx, 3, fun(conn, 17, <<"owned">>) -> ok end},
                            {prepare, 2, fun(_, _) -> error(unexpected_prepare) end}
                        ]},
                        {elib_pg, [
                            {after_commit, 3, fun(conn, {group_activation, 17}, Action) ->
                                ?assert(is_function(Action, 0)),
                                ok
                            end}
                        ]}
                    ],
                    fun() ->
                        ?assertEqual(ok, group_journal_activation:enqueue_tx(conn, 17)),
                        ?assertEqual(1, meck:num_calls(elib_pg, after_commit, 3)),
                        ?assertEqual(0, meck:num_calls(msg_journal_c2g_activation_repo, prepare, 2))
                    end
                )
            end)
        end)
    end}.

with_tenant(Fun) ->
    Prior = application:get_env(imboy, journal_lease_tenant),
    try
        ok = application:set_env(imboy, journal_lease_tenant, {dedicated, <<"owned">>}),
        Fun()
    after
        case Prior of
            {ok, Value} -> application:set_env(imboy, journal_lease_tenant, Value);
            undefined -> application:unset_env(imboy, journal_lease_tenant)
        end
    end.

role_retries_only_definitive_missing_scope_with_same_request_test_() ->
    {timeout, 35, fun() ->
        pure_mock_fixture:run(fun() ->
            Auth = #{current_uid => 11, auth_did => <<"device">>},
            Proof = #{actor => 11, device => <<"device">>},
            Request = <<"df09-role-fixed-idempotence">>,
            Input = #{target => 12, kind => set_role, rank => 3, request_id => Request},
            pure_mock_fixture:with_mocks(
                [
                    {imboy_pg_connection, [{role_projector_ready, 0, fun() -> true end}]},
                    {msg_journal_ws_session, [
                        {proof, 1, fun(A) when A =:= Auth -> {ok, Proof} end}
                    ]},
                    {msg_journal_route_group_write, [
                        {append_group_role_change, 4, fun(17, I, P, _) when
                            I =:= Input, P =:= Proof
                        ->
                            case get(reply_mode) of
                                missing ->
                                    put(reply_mode, committed),
                                    {ok, {error, group_role_scope_unavailable}, leader};
                                committed ->
                                    {ok, {ok, committed, <<"event">>, <<"ctl">>, 1}, leader};
                                timeout ->
                                    {timeout, leader};
                                denied ->
                                    {ok, {error, group_role_change_denied}, leader}
                            end
                        end}
                    ]},
                    {group_journal_activation, [{ensure_ready, 1, fun(17) -> ok end}]},
                    {msg_journal_projector, [{timeout_ms, 0, 1000}]}
                ],
                fun() ->
                    State = #{journal_http_auth => Auth},
                    put(reply_mode, missing),
                    ?assertMatch(
                        {ok, #{<<"journal_event_id">> := <<"event">>}},
                        group_member_logic:role_change_http(17, 12, set_role, 3, Request, State)
                    ),
                    ?assertEqual(
                        2,
                        meck:num_calls(msg_journal_route_group_write, append_group_role_change, 4)
                    ),
                    ?assertEqual(1, meck:num_calls(group_journal_activation, ensure_ready, 1)),
                    put(reply_mode, timeout),
                    ?assertEqual(
                        {error, unavailable},
                        group_member_logic:role_change_http(17, 12, set_role, 3, Request, State)
                    ),
                    put(reply_mode, denied),
                    ?assertEqual(
                        {error, forbidden},
                        group_member_logic:role_change_http(17, 12, set_role, 3, Request, State)
                    ),
                    ?assertEqual(
                        4,
                        meck:num_calls(msg_journal_route_group_write, append_group_role_change, 4)
                    ),
                    ?assertEqual(1, meck:num_calls(group_journal_activation, ensure_ready, 1)),
                    erase(reply_mode)
                end
            )
        end)
    end}.
