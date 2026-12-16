-module(group_parent_authority_logic_tests).
-include_lib("eunit/include/eunit.hrl").

publish_timeout_keeps_exact_snapshot_available_test_() ->
    {timeout, 35, fun() ->
        pure_mock_fixture:run(fun publish_timeout_keeps_exact_snapshot_available/0)
    end}.

publish_timeout_keeps_exact_snapshot_available() ->
    Tenant = <<"tenant">>,
    Token = <<"authorization-revision-001">>,
    Grants = #{18 => {3, 1893456000000}},
    Row = {Tenant, 27, 1, 2, Token, Grants},
    pure_mock_fixture:with_mocks(
        [
            {group_parent_authority_intent_repo, [
                {ready, 2, fun
                    (0, 16) -> {ok, [Row]};
                    (27, 16) -> {ok, []}
                end},
                {mark_published, 4, fun(27, 1, 2, Value) when Value =:= Token -> ok end}
            ]},
            {imboy_journal, [
                {publish_group_parent_authority, 7, fun(T, 27, 1, 2, K, G, Timeout) when
                    T =:= Tenant, K =:= Token, G =:= Grants
                ->
                    case Timeout of
                        10 -> {timeout, leader};
                        20 -> {ok, ok, leader}
                    end
                end}
            ]}
        ],
        fun() ->
            ?assertEqual(
                {ok, 27, [{27, {group_parent_publish_unconfirmed, {timeout, leader}}}]},
                group_parent_authority_logic:recover_page(0, 10)
            ),
            ?assertEqual(0, meck:num_calls(group_parent_authority_intent_repo, mark_published, 4)),
            ?assertEqual({ok, 0, []}, group_parent_authority_logic:recover_page(27, 20)),
            ?assertEqual({ok, 27, []}, group_parent_authority_logic:recover_page(0, 20)),
            ?assertEqual(1, meck:num_calls(group_parent_authority_intent_repo, mark_published, 4))
        end
    ).

hold_only_allows_mutation_for_unstaged_reservation_test_() ->
    {timeout, 35, fun() ->
        pure_mock_fixture:run(fun hold_only_allows_mutation_for_unstaged_reservation/0)
    end}.

hold_only_allows_mutation_for_unstaged_reservation() ->
    Tenant = <<"tenant">>,
    Token = <<"authorization-revision-001">>,
    pure_mock_fixture:with_mocks(
        [
            {elib_pg, [{with_tx, 1, fun(Fun) -> Fun(self()) end}]},
            {group_parent_authority_intent_repo, [
                {reserve_tx, 5, fun(_, T, Group, 1, K) when T =:= Tenant, K =:= Token ->
                    case Group of
                        27 -> {ok, 1, <<"reserved">>};
                        28 -> {ok, 1, <<"ready">>};
                        29 -> {ok, 1, <<"published">>}
                    end
                end},
                {mark_held, 4, fun(27, 1, 1, K) when K =:= Token -> ok end}
            ]},
            {imboy_journal, [
                {hold_group_parent_authority, 6, fun(T, 27, 1, 1, K, 20) when
                    T =:= Tenant, K =:= Token
                ->
                    {ok, ok, leader}
                end}
            ]}
        ],
        fun() ->
            ?assertEqual(
                {ok, held, 1}, group_parent_authority_logic:hold(Tenant, 27, 1, Token, 20)
            ),
            ?assertEqual(
                {ok, ready, 1}, group_parent_authority_logic:hold(Tenant, 28, 1, Token, 20)
            ),
            ?assertEqual(
                {ok, published, 1}, group_parent_authority_logic:hold(Tenant, 29, 1, Token, 20)
            ),
            ?assertEqual(1, meck:num_calls(imboy_journal, hold_group_parent_authority, 6))
        end
    ).

recovery_worker_continues_past_failed_parent_test_() ->
    {timeout, 35, fun() ->
        pure_mock_fixture:run(fun recovery_worker_continues_past_failed_parent/0)
    end}.

recovery_worker_continues_past_failed_parent() ->
    Test = self(),
    Previous = application:get_env(imboy, journal_lease_tenant),
    application:set_env(imboy, journal_lease_tenant, {dedicated, <<"test">>}),
    try
        pure_mock_fixture:with_mocks(
            [
                {group_parent_authority_logic, [
                    {recover_page, 2, fun
                        (0, 1000) ->
                            Test ! {page, 0},
                            {ok, 27, [{27, timeout}]};
                        (27, 1000) ->
                            Test ! {page, 27},
                            {ok, 0, []}
                    end},
                    {refresh_workspace_page, 1, fun(0) -> {ok, 0, []} end}
                ]},
                {group_journal_rejoin_logic, [
                    {recover_channel_admissions, 1, fun(<<"test">>) -> ok end},
                    %% F-1：恢复扫描合同扩展为两次扫描（channel + member admission）。
                    {recover_member_admissions, 1, fun(<<"test">>) -> ok end}
                ]},
                {workspace_journal_lifecycle, [
                    {recover_abandoned_page, 2, fun(0, 1000) -> {ok, 0} end}
                ]}
            ],
            fun() ->
                {ok, Worker} = group_parent_authority_recovery:start_link(),
                try
                    Worker ! recover,
                    receive
                        {page, 0} -> ok
                    after 1000 -> error(first_page_missing)
                    end,
                    receive
                        {page, 27} -> ok
                    after 1000 -> error(next_page_missing)
                    end,
                    ?assertEqual({0, 0, 0}, sys:get_state(Worker))
                after
                    gen_server:stop(Worker)
                end
            end
        )
    after
        case Previous of
            undefined -> application:unset_env(imboy, journal_lease_tenant);
            {ok, Value} -> application:set_env(imboy, journal_lease_tenant, Value)
        end
    end.

departure_carries_exact_wal_sequence_into_pg_transaction_test_() ->
    {timeout, 35, fun() ->
        pure_mock_fixture:run(fun departure_carries_exact_wal_sequence_into_pg_transaction/0)
    end}.

departure_carries_exact_wal_sequence_into_pg_transaction() ->
    Tenant = <<"tenant">>,
    Token = <<"authorization-revision-027">>,
    Result = {27, 1, 8, 4, 19, 2, Token, #{9 => {1, 1893456000000}}},
    pure_mock_fixture:with_mocks(
        [
            {elib_pg, [{with_tx, 1, fun(Fun) -> Fun(test_conn) end}]},
            {imboy_journal, [
                {group_parent_departure_ready, 5, fun(T, _, 1, K, 20) when
                    T =:= Tenant, K =:= Token
                ->
                    {ok, {ok, true}, leader}
                end},
                {hold_group_parent_authority, 6, fun(T, 27, 1, 2, K, 20) when
                    T =:= Tenant, K =:= Token
                ->
                    {ok, ok, leader}
                end},
                {revoke_group_parent_member, 8, fun(T, 27, 1, 8, 3, 2, K, 20) when
                    T =:= Tenant, K =:= Token
                ->
                    {ok, {ok, duplicate, <<"event">>, <<"c2gctl:27">>, 19}, leader}
                end},
                {group_parent_departure_snapshot, 7, fun(T, 27, 1, 2, K, 8, 20) when
                    T =:= Tenant, K =:= Token
                ->
                    {ok, {ok, element(8, Result)}, leader}
                end}
            ]},
            {group_parent_authority_intent_repo, [
                {reserve_tx, 5, fun(test_conn, T, 27, 1, K) when T =:= Tenant, K =:= Token ->
                    {ok, 2, <<"held">>}
                end},
                {mark_held, 4, fun(27, 1, 2, K) when K =:= Token -> ok end},
                {lock_reservation_tx, 5, fun(test_conn, 27, 1, 2, K) when K =:= Token -> ok end},
                {verify_departure_projection_tx, 6, fun(test_conn, 27, 1, 8, 4, Seq) ->
                    case Seq of
                        19 -> ok;
                        _ -> {error, group_parent_revocation_not_projected}
                    end
                end},
                {stage_tx, 6, fun(test_conn, 27, 1, 2, K, Grants) when K =:= Token ->
                    ?assertEqual(element(8, Result), Grants),
                    ok
                end}
            ]}
        ],
        fun() ->
            ?assertEqual(
                {ok, Result},
                group_parent_authority_logic:prepare_departure(Tenant, 27, 1, 8, 3, Token, 20)
            ),
            ?assertEqual(
                {error, group_parent_revocation_not_projected},
                group_parent_authority_logic:lock_departure_tx(test_conn, setelement(5, Result, 18))
            ),
            ?assertEqual(ok, group_parent_authority_logic:lock_departure_tx(test_conn, Result)),
            ?assertEqual(ok, group_parent_authority_logic:stage_departure_tx(test_conn, Result))
        end
    ).

workspace_role_backfill_reuses_ready_raft_ranks_and_binds_missing_only_test_() ->
    {timeout, 35, fun() ->
        pure_mock_fixture:run(
            fun workspace_role_backfill_reuses_ready_raft_ranks_and_binds_missing_only/0
        )
    end}.

workspace_role_backfill_reuses_ready_raft_ranks_and_binds_missing_only() ->
    Tenant = <<"tenant">>,
    pure_mock_fixture:with_mocks(
        [
            {imboy_journal, [
                {parent_group_moderation_roles_ready, 5, fun
                    (T, 21, 1, workspace, 1000) when T =:= Tenant -> {ok, {ok, true}, peer};
                    (T, 22, 1, workspace, 1000) when T =:= Tenant -> {ok, {ok, false}, peer}
                end},
                {bind_parent_group_moderation_roles, 5, fun(
                    T, 22, 1, #{101 := {1, 5}, 102 := {1, 1}}, 1000
                ) when T =:= Tenant ->
                    {ok, ok, peer}
                end}
            ]},
            {elib_pg, [
                {query, 2, fun(_, [22, 1, <<"workspace">>]) ->
                    {ok, [
                        #{<<"user_id">> => 101, <<"role">> => 4, <<"version">> => 1},
                        #{<<"user_id">> => 102, <<"role">> => 1, <<"version">> => 1}
                    ]}
                end}
            ]}
        ],
        fun() ->
            ?assertEqual(
                ok,
                msg_journal_c2g_cutover_repo:ensure_parent_moderation_roles(
                    Tenant, 21, 1, 1000, workspace
                )
            ),
            ?assertEqual(0, meck:num_calls(elib_pg, query, 2)),
            ?assertEqual(
                ok,
                msg_journal_c2g_cutover_repo:ensure_parent_moderation_roles(
                    Tenant, 22, 1, 1000, workspace
                )
            ),
            ?assertEqual(1, meck:num_calls(imboy_journal, bind_parent_group_moderation_roles, 5))
        end
    ).

workspace_role_backfill_page_advances_past_transient_failure_test_() ->
    {timeout, 35, fun() ->
        pure_mock_fixture:run(fun workspace_role_backfill_page_advances_past_transient_failure/0)
    end}.

workspace_role_backfill_page_advances_past_transient_failure() ->
    Tenant = <<"tenant">>,
    Rows = [
        #{
            <<"group_id">> => Group,
            <<"cutover_epoch">> => 1,
            <<"tenant">> => Tenant,
            <<"role_scope">> => Scope
        }
     || {Group, Scope} <- [{21, <<"workspace">>}, {22, <<"channel">>}]
    ],
    pure_mock_fixture:with_mocks(
        [
            {group_parent_authority_intent_repo, [
                {parent_role_backfill_page, 1, fun
                    (0) -> {ok, Rows};
                    (22) -> {ok, []}
                end}
            ]},
            {msg_journal_c2g_cutover_repo, [
                {ensure_parent_moderation_roles, 5, fun
                    (T, 21, 1, 1000, workspace) when T =:= Tenant -> {error, timeout};
                    (T, 22, 1, 1000, channel) when T =:= Tenant -> ok
                end}
            ]}
        ],
        fun() ->
            ?assertEqual(
                {ok, 22, [{21, timeout}]},
                group_parent_authority_logic:backfill_parent_roles_page(0)
            ),
            ?assertEqual({ok, 0, []}, group_parent_authority_logic:backfill_parent_roles_page(22))
        end
    ).
