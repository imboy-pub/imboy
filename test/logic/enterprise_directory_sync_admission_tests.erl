-module(enterprise_directory_sync_admission_tests).
-include_lib("eunit/include/eunit.hrl").

-define(SRC, {<<"integration_system">>, 1}).

transaction_wrapper_rolls_back_on_audit_failure_test() ->
    enterprise_directory_sync_logic_tests:with_sync_mocks(fun() ->
        meck:new(elib_pg, [non_strict, no_link]),
        try
            meck:expect(elib_pg, with_tx, fun(Callback) ->
                put(directory_test_writes, []),
                try
                    Callback(conn)
                catch
                    throw:{abort_tx, Reason} ->
                        erase(directory_test_writes),
                        {error, Reason}
                end
            end),
            meck:expect(enterprise_internal_idempotency, begin_tx, fun(conn, _, _, _, _) ->
                {ok, inserted}
            end),
            meck:expect(organization_repo, update_tx, fun(conn, 10, _, null, null) ->
                put(directory_test_writes, [organization]),
                {ok, #{}}
            end),
            meck:expect(enterprise_directory_source_repo, save_organization_tx, fun(
                conn, ?SRC, _, 10, _
            ) ->
                put(directory_test_writes, [source | get(directory_test_writes)]),
                ok
            end),
            meck:expect(enterprise_audit_event_repo, append_tx, fun(conn, 10, _) ->
                {error, audit_failed}
            end),
            ?assertEqual(
                {error, audit_failed},
                enterprise_directory_sync_logic:sync(
                    enterprise_directory_sync_logic_tests:ctx(),
                    <<"key">>,
                    enterprise_directory_sync_logic_tests:body()
                )
            ),
            ?assertEqual(undefined, get(directory_test_writes))
        after
            meck:unload(elib_pg)
        end
    end).

human_governance_is_separate_test() ->
    enterprise_directory_sync_logic_tests:with_mocks(
        [
            elib_pg,
            organization_member_repo,
            workspace_ds,
            elib_log,
            enterprise_directory_source_repo,
            %% A human removal now reserves the Journal departure first and
            %% fences the member revision; both have their own suites.
            workspace_journal_departure_repo,
            msg_journal_organization_member_revision,
            %% The post-removal direct-conversation audit runs on its own
            %% SAVEPOINT; the stubbed connection has no clause for it and the
            %% audit is not what this case asserts (F-B-02).
            organization_direct_conversation_audit
        ],
        fun() ->
            meck:expect(organization_direct_conversation_audit, record_tx, fun(
                _, _, _, _, _, _, _, _, _
            ) ->
                {ok, 1}
            end),
            meck:expect(elib_pg, with_tx, fun(Callback) ->
                try
                    Callback(conn)
                catch
                    throw:{abort_tx, Reason} -> {error, Reason}
                end
            end),
            meck:expect(workspace_journal_departure_repo, targets_tx, fun(conn, _, 42) ->
                {ok, []}
            end),
            meck:expect(msg_journal_organization_member_revision, prepare_change_tx, fun(
                conn, _, _
            ) ->
                ok
            end),
            meck:expect(
                organization_member_repo,
                find_organization_for_no_key_update_tx,
                fun(conn, 10, _) ->
                    {ok, #{<<"id">> => 10, <<"owner_id">> => 99, <<"status">> => <<"active">>}}
                end
            ),
            meck:expect(
                organization_member_repo,
                find_active_for_share_tx,
                fun
                    (conn, 10, 99, _) -> {ok, #{<<"role">> => <<"owner">>}};
                    (conn, 10, 98, _) -> {ok, #{<<"role">> => <<"admin">>}}
                end
            ),
            meck:expect(
                organization_member_repo,
                find_for_update_tx,
                fun(conn, 10, 42, _) ->
                    {ok, #{<<"role">> => <<"admin">>, <<"status">> => <<"active">>}}
                end
            ),
            meck:expect(workspace_ds, remove_organization_memberships_tx, fun(conn, 10, 42) ->
                []
            end),
            meck:expect(organization_member_repo, remove_tx, fun(conn, 10, 42) -> ok end),
            meck:expect(elib_pg, query, departure_queries({ok, []})),
            meck:expect(elib_log, internal_log, fun(_, _, _, _) -> ok end),
            ?assertMatch({ok, _}, organization_member_logic:remove(99, 10, 42)),
            ?assertEqual(1, meck:num_calls(elib_pg, query, [conn, '_', [42, 10]])),
            ?assertMatch({error, {403, _}}, organization_member_logic:remove(98, 10, 42)),
            ?assertEqual(1, meck:num_calls(elib_pg, query, [conn, '_', [42, 10]])),
            meck:expect(elib_pg, query, departure_queries({error, custody_projection_failed})),
            ?assertMatch({error, {500, _}}, organization_member_logic:remove(99, 10, 42)),
            ?assertEqual(2, meck:num_calls(elib_pg, query, [conn, '_', [42, 10]])),
            ?assertEqual(0, meck:num_calls(enterprise_directory_source_repo, authorize_tx, '_'))
        end
    ).

initial_owner_cannot_come_from_body_test() ->
    enterprise_directory_sync_logic_tests:with_sync_mocks(fun() ->
        enterprise_directory_sync_logic_tests:prepare_person(),
        %% ibs_ 域：binding 已解析的 org 与 directory source 行不一致（未绑定 org）
        %% → fail-closed organization_boundary_violation，绝不自建组织。
        meck:expect(enterprise_directory_source_repo, organization_tx, fun(conn, ?SRC, _) ->
            {ok, #{
                <<"organization_id">> => null,
                <<"confirmed_owner_user_id">> => 99,
                <<"source_version">> => 0
            }}
        end),
        meck:expect(organization_repo, create_tx, fun(conn, 99, <<"Org">>, <<"active">>) ->
            {ok, #{<<"id">> => 10, <<"status">> => <<"active">>}}
        end),
        ?assertThrow(
            {abort_tx, organization_boundary_violation},
            enterprise_directory_sync_logic:sync_tx(
                conn,
                enterprise_directory_sync_logic_tests:ctx(),
                <<"key">>,
                enterprise_directory_sync_logic_tests:body()
            )
        ),
        ?assertEqual(0, meck:num_calls(organization_repo, create_tx, '_')),
        Org = maps:get(<<"organization">>, enterprise_directory_sync_logic_tests:body()),
        ?assertEqual(
            {error, invalid_request},
            enterprise_directory_sync_logic:validate(
                (enterprise_directory_sync_logic_tests:body())#{
                    <<"organization">> => Org#{<<"owner_id">> => 42}
                }
            )
        )
    end).

bootstrap_continues_sync_and_audits_same_transaction_test() ->
    enterprise_directory_sync_logic_tests:with_sync_mocks(fun() ->
        enterprise_directory_sync_logic_tests:prepare_person(),
        %% ibs_ 域 bootstrap：Ctx.org-less（external_organization_id 与 body 同值）
        %% → admit 走 integration_bootstrap_tx（同事务）→ 继续普通同步 + 审计。
        Ctx = (enterprise_directory_sync_logic_tests:ctx())#{
            organization_id => null,
            external_organization_id => <<"org">>
        },
        meck:expect(
            enterprise_integration_org_binding_repo,
            lock_live_credential_tx,
            fun(conn, _, _) -> {ok, #{}} end
        ),
        meck:expect(enterprise_directory_source_repo, organization_tx, fun(conn, ?SRC, _) ->
            case get(dir_org_once) of
                undefined ->
                    put(dir_org_once, true),
                    {error, directory_source_not_configured};
                _ ->
                    {ok, #{
                        <<"id">> => 10,
                        <<"organization_id">> => 10,
                        <<"source_version">> => 0
                    }}
            end
        end),
        meck:expect(
            enterprise_directory_source_repo,
            integration_bootstrap_tx,
            fun(conn, _, #{<<"name">> := <<"Org">>}, _) ->
                {ok, #{<<"id">> => 10, <<"owner_id">> => 99, <<"status">> => <<"active">>}}
            end
        ),
        try
            ?assertMatch(
                {ok, applied, _},
                enterprise_directory_sync_logic:sync_tx(
                    conn,
                    Ctx,
                    <<"key">>,
                    enterprise_directory_sync_logic_tests:body()
                )
            ),
            ?assertEqual(2, meck:num_calls(enterprise_audit_event_repo, append_tx, '_')),
            ?assertEqual(1, meck:num_calls(enterprise_internal_idempotency, complete_tx, '_'))
        after
            erase(dir_org_once)
        end
    end).

child_before_parent_input_is_ordered_test() ->
    enterprise_directory_sync_logic_tests:with_sync_mocks(fun() ->
        enterprise_directory_sync_logic_tests:prepare_person(),
        meck:new(organization_department_pg, [non_strict, no_link]),
        try
            meck:expect(
                enterprise_directory_source_repo,
                department_tx,
                fun
                    (conn, ?SRC, 10, <<"dept">>) ->
                        case get(directory_parent_created) of
                            true -> {ok, #{<<"department_id">> => 20}};
                            _ -> {error, not_found}
                        end;
                    (conn, ?SRC, 10, <<"child">>) ->
                        {error, not_found}
                end
            ),
            meck:expect(
                organization_department_pg,
                insert_department_tx,
                fun
                    (conn, 10, null, <<"Dept">>, null, _) -> {ok, #{id => 20}};
                    (conn, 10, 20, <<"Child">>, null, _) -> {ok, #{id => 21}}
                end
            ),
            meck:expect(
                organization_department_pg,
                fetch_department_tx,
                fun(conn, 10, 20) -> {ok, #{id => 20, status => active}} end
            ),
            meck:expect(
                enterprise_directory_source_repo,
                save_department_tx,
                fun
                    (conn, ?SRC, 10, <<"dept">>, 20, _) ->
                        put(directory_parent_created, true),
                        ok;
                    (conn, ?SRC, 10, <<"child">>, 21, _) ->
                        ok
                end
            ),
            Child = (enterprise_directory_sync_logic_tests:department())#{
                <<"external_id">> => <<"child">>,
                <<"name">> => <<"Child">>,
                <<"parent_external_id">> => <<"dept">>
            },
            ?assertMatch(
                {ok, applied, _},
                enterprise_directory_sync_logic:sync_tx(
                    conn,
                    enterprise_directory_sync_logic_tests:ctx(),
                    <<"key">>,
                    (enterprise_directory_sync_logic_tests:body())#{
                        <<"departments">> => [
                            Child, enterprise_directory_sync_logic_tests:department()
                        ]
                    }
                )
            )
        after
            erase(directory_parent_created),
            meck:unload(organization_department_pg)
        end
    end).

%% The custody projection keeps its own parameters ([Uid, Org]); the Journal
%% departure reservation reads the locked membership ([Org, Uid]) and any
%% existing departure row ([Org, Uid, JoinedAt]) before the removal runs.
departure_queries(Custody) ->
    fun
        (conn, _Sql, [42, 10]) ->
            Custody;
        (conn, _Sql, [10, 42]) ->
            {ok, [#{<<"joined_at">> => <<"2026-01-01T00:00:00Z">>, <<"status">> => <<"active">>}]};
        (conn, _Sql, [10, 42, _]) ->
            {ok, []}
    end.
