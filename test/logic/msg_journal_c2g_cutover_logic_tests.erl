-module(msg_journal_c2g_cutover_logic_tests).
-include_lib("eunit/include/eunit.hrl").

activate_reads_committed_fence_test_() ->
    {timeout, 35, fun() -> pure_mock_fixture:run(fun activate_reads_committed_fence/0) end}.

activate_reads_committed_fence() ->
    Mapping = #{partition_key => <<"c2g:19">>, conv_start_seq => 43},
    TestPid = self(),
    with_activation(
        {ok, #{
            <<"personal_scope">> => true,
            <<"discussion_group">> => false,
            <<"cutover_epoch">> => 2,
            <<"pg_high_water_seq">> => 42,
            <<"member_baseline">> => <<"{\"101\":{\"muted_until_ms\":17}}">>
        }},
        fun(
            19,
            <<"tenant">>,
            2,
            42,
            #{101 := #{version := 1, status := active, muted_until_ms := 17}},
            5000
        ) ->
            TestPid ! activated,
            {ok, {ok, Mapping}, leader}
        end,
        fun() ->
            ?assertEqual({ok, Mapping}, msg_journal_c2g_cutover_logic:activate(19, 2, 5000)),
            ?assertEqual(1, meck:num_calls(imboy_journal, record_personal_group_scope, 4)),
            ?assertEqual(1, meck:num_calls(imboy_journal, bind_group_moderation_roles, 5)),
            receive
                activated -> ok
            after 1000 -> ?assert(false)
            end
        end
    ).

activate_does_not_register_workspace_scope_test_() ->
    {timeout, 35, fun() ->
        pure_mock_fixture:run(fun activate_does_not_register_workspace_scope/0)
    end}.

activate_does_not_register_workspace_scope() ->
    Mapping = #{partition_key => <<"c2g:19">>},
    with_activation(
        {ok, #{
            <<"personal_scope">> => false,
            <<"discussion_group">> => false,
            <<"cutover_epoch">> => 2,
            <<"pg_high_water_seq">> => 42,
            <<"member_baseline">> => <<"{\"101\":{\"muted_until_ms\":17}}">>
        }},
        fun(19, <<"tenant">>, 2, 42, _, 5000) -> {ok, {ok, Mapping}, leader} end,
        fun() ->
            ?assertEqual({ok, Mapping}, msg_journal_c2g_cutover_logic:activate(19, 2, 5000)),
            ?assertEqual(0, meck:num_calls(imboy_journal, record_personal_group_scope, 4)),
            ?assertEqual(0, meck:num_calls(imboy_journal, bind_group_moderation_roles, 5))
        end
    ).

activate_rejects_missing_or_mismatched_fence_test_() ->
    {timeout, 35, fun() ->
        pure_mock_fixture:run(fun activate_rejects_missing_or_mismatched_fence/0)
    end}.

activate_rejects_missing_or_mismatched_fence() ->
    lists:foreach(
        fun({Row, Expected}) ->
            with_activation(
                {ok, Row},
                fun(_, _, _, _, _, _) -> error(unexpected_activation) end,
                fun() ->
                    ?assertEqual(
                        {error, Expected}, msg_journal_c2g_cutover_logic:activate(19, 2, 5000)
                    )
                end
            )
        end,
        %% A discussion group that is not a personal discussion group has no
        %% parent authority to activate through.
        [
            {#{}, group_cutover_not_prepared},
            {#{<<"cutover_epoch">> => 1}, cutover_epoch_conflict},
            {
                #{<<"cutover_epoch">> => 2, <<"discussion_group">> => true},
                group_channel_parent_authority_unavailable
            }
        ]
    ).

%% A workspace group is owned by its parent authority: the committed fence is
%% handed to the workspace initializer with the frozen members, and the parent
%% moderation roles are bound before activation reports success.
activate_binds_workspace_parent_authority_test_() ->
    {timeout, 35, fun() ->
        pure_mock_fixture:run(fun activate_binds_workspace_parent_authority/0)
    end}.

activate_binds_workspace_parent_authority() ->
    Mapping = #{partition_key => <<"c2g:19">>, conv_start_seq => 43},
    TestPid = self(),
    pure_mock_fixture:with_mocks(
        [
            {elib_pg, [
                {one, 2, fun(_Sql, [19]) ->
                    {ok, #{
                        <<"workspace_scope">> => true,
                        <<"discussion_group">> => false,
                        <<"cutover_epoch">> => 2,
                        <<"pg_high_water_seq">> => 42,
                        <<"member_baseline">> => <<"{\"101\":{\"muted_until_ms\":17}}">>
                    }}
                end}
            ]},
            {group_parent_authority_logic, [
                {initialize_workspace, 6, fun(19, 2, <<"tenant">>, 42, Members, 5000) ->
                    TestPid ! {workspace_initialized, Members},
                    {ok, Mapping}
                end}
            ]},
            {imboy_journal, [
                %% The parent already knows the moderation roles: nothing to bind.
                {parent_group_moderation_roles_ready, 5, fun(<<"tenant">>, 19, 2, workspace, 5000) ->
                    {ok, {ok, true}, leader}
                end}
            ]}
        ],
        fun() ->
            with_tenant(fun() ->
                ?assertEqual({ok, Mapping}, msg_journal_c2g_cutover_logic:activate(19, 2, 5000)),
                receive
                    {workspace_initialized, Members} ->
                        ?assertMatch(
                            #{101 := #{version := 1, status := active, muted_until_ms := 17}},
                            Members
                        )
                after 1000 -> ?assert(false)
                end
            end)
        end
    ).

%% Activation needs the dedicated lease tenant and a well-formed fence reference.
activate_requires_dedicated_tenant_and_valid_reference_test() ->
    with_tenant(undefined, fun() ->
        ?assertEqual(
            {error, journal_group_cutover_unavailable},
            msg_journal_c2g_cutover_logic:activate(19, 2, 5000)
        )
    end),
    with_tenant(fun() ->
        ?assertEqual(
            {error, invalid_group_cutover}, msg_journal_c2g_cutover_logic:activate(19, 0, 5000)
        ),
        ?assertEqual(
            {error, invalid_group_cutover}, msg_journal_c2g_cutover_logic:activate(19, 2, 0)
        )
    end).

with_activation(ReadResult, Activate, Test) ->
    pure_mock_fixture:with_mocks(
        [
            {imboy_app, [{journal_enabled, 0, fun() -> true end}]},
            {elib_pg, [
                {one, 2, fun(_Sql, [19]) -> ReadResult end},
                %% bind_moderation_roles/5 reads the roster scoped by the parent kind.
                {query, 2, fun(_Sql, [19, 2, <<"personal">>]) ->
                    {ok, [#{<<"user_id">> => 101, <<"role">> => 4, <<"version">> => 1}]}
                end}
            ]},
            {imboy_journal, [
                {activate_group_baseline, 6, Activate},
                {record_personal_group_scope, 4, fun(<<"tenant">>, 19, 2, 5000) ->
                    {ok, ok, leader}
                end},
                {bind_group_moderation_roles, 5, fun(<<"tenant">>, 19, 2, #{101 := {1, 5}}, 5000) ->
                    {ok, ok, leader}
                end}
            ]}
        ],
        fun() -> with_tenant(Test) end
    ).

%% The tenant is a process-wide setting; restore it so later modules in a
%% shared VM still start from the configuration they were given.
with_tenant(Fun) ->
    with_tenant({dedicated, <<"tenant">>}, Fun).

with_tenant(Value, Fun) ->
    Prior =
        case application:get_env(imboy, journal_lease_tenant) of
            {ok, Current} -> Current;
            undefined -> undefined
        end,
    set_tenant(Value),
    try
        Fun()
    after
        set_tenant(Prior)
    end.

set_tenant(undefined) ->
    application:unset_env(imboy, journal_lease_tenant);
set_tenant(Value) ->
    application:set_env(imboy, journal_lease_tenant, Value).
