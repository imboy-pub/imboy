-module(group_workspace_activation_tests).
-include_lib("eunit/include/eunit.hrl").

workspace_activation_retries_and_completes_only_after_roles_test_() ->
    {timeout, 35, fun() -> pure_mock_fixture:run(fun retry_workspace/0) end}.

retry_workspace() ->
    with_tenant(fun() ->
        pure_mock_fixture:with_mocks(
            [
                {msg_journal_c2g_activation_repo, [
                    {scope, 2, fun(17, <<"owned">>) -> {ok, workspace} end},
                    {prepare, 2, fun(17, <<"owned">>) -> {ok, 1} end},
                    {complete, 2, fun(17, <<"owned">>) -> ok end}
                ]},
                {msg_journal_route_group_write, [
                    {supports_workspace_group_activation, 1, fun(_) -> {ok, ok, leader} end}
                ]},
                {msg_journal_c2g_cutover_logic, [
                    {activate_new_workspace, 3, fun(17, 1, _) ->
                        case get(defer_roles) of
                            true -> {error, group_moderation_authority_unavailable};
                            _ -> {ok, #{cutover_epoch => 1}}
                        end
                    end}
                ]}
            ],
            fun() ->
                put(defer_roles, true),
                ?assertEqual(
                    {reply, {error, group_moderation_authority_unavailable}, 0},
                    group_journal_activation:handle_call({ensure, 17}, self(), 0)
                ),
                ?assertEqual(0, meck:num_calls(msg_journal_c2g_activation_repo, complete, 2)),
                erase(defer_roles),
                ?assertEqual(ok, element(2,
                    group_journal_activation:handle_call({ensure, 17}, self(), 0))),
                ?assertEqual(2, meck:num_calls(msg_journal_c2g_activation_repo, prepare, 2)),
                ?assertEqual(1, meck:num_calls(msg_journal_c2g_activation_repo, complete, 2))
            end
        )
    end).

workspace_unsupported_peer_never_prepares_fence_test_() ->
    {timeout, 35, fun() -> pure_mock_fixture:run(fun() ->
        with_tenant(fun() ->
            pure_mock_fixture:with_mocks(
                [
                    {msg_journal_c2g_activation_repo, [
                        {scope, 2, fun(17, <<"owned">>) -> {ok, workspace} end},
                        {prepare, 2, fun(_, _) -> error(unexpected_prepare) end}
                    ]},
                    {msg_journal_route_group_write, [
                        {supports_workspace_group_activation, 1, fun(_) ->
                            {error, unsupported_command}
                        end}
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
    end) end}.

workspace_mapping_without_parent_or_roles_is_not_ready_test_() ->
    {timeout, 35, fun() -> pure_mock_fixture:run(fun() ->
        with_tenant(fun() ->
            pure_mock_fixture:with_mocks(
                [
                    {msg_journal_c2g_activation_repo, [
                        {scope, 2, fun(17, <<"owned">>) -> {ok, workspace} end},
                        {prepare, 2, fun(17, <<"owned">>) ->
                            {error, group_activation_not_pending}
                        end}
                    ]},
                    {msg_journal_route_group_write, [
                        {supports_workspace_group_activation, 1, fun(_) -> {ok, ok, leader} end}
                    ]},
                    {msg_journal_route_lease, [
                        {partition_cutover, 2, fun(<<"c2g:17">>, _) ->
                            T = case get(wrong_tenant) of true -> <<"foreign">>; _ -> <<"owned">> end,
                            {ok, {ok, #{tenant => T, cutover_epoch => 1}}, leader}
                        end}
                    ]},
                    {msg_journal_route_group_read, [
                        {group_parent_departure_ready, 5, fun(<<"owned">>, 17, 1,
                            <<"workspace-initial:17:1">>, _) ->
                            {ok, {ok, get(parent_ready) =:= true}, leader}
                        end},
                        {parent_group_moderation_roles_ready, 5, fun(<<"owned">>, 17, 1,
                            workspace, _) ->
                            {ok, {ok, get(roles_ready) =:= true}, leader}
                        end}
                    ]}
                ],
                fun() ->
                    NotReady = {reply, {error, group_activation_not_pending}, 0},
                    ?assertEqual(NotReady, group_journal_activation:handle_call({ensure, 17}, self(), 0)),
                    put(parent_ready, true),
                    ?assertEqual(NotReady, group_journal_activation:handle_call({ensure, 17}, self(), 0)),
                    put(roles_ready, true),
                    ?assertEqual({reply, ok, 0},
                        group_journal_activation:handle_call({ensure, 17}, self(), 0)),
                    put(wrong_tenant, true),
                    ?assertEqual(NotReady, group_journal_activation:handle_call({ensure, 17}, self(), 0))
                end
            )
        end)
    end) end}.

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
