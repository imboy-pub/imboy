-module(group_member_admission_tests).
-moduledoc "F-1 join admission: DS staging, Logic WAL/projection orchestration, recovery.".

-include_lib("eunit/include/eunit.hrl").
-include_lib("epgsql/include/epgsql.hrl").

-define(GID, 5002).
-define(EPOCH, 3).
-define(INVITER, 1001).
-define(UID, 5003).
-define(TOKEN, <<"member-admit:AB">>).
-define(MAX, 200).

%% ===================================================================
%% A. DS: journal_group_epoch fence probe
%% ===================================================================

epoch_from_committed_fence_test() ->
    pure_mock_fixture:run(fun epoch_from_committed_fence_case/0).

epoch_from_committed_fence_case() ->
    pure_mock_fixture:with_mocks(
        [
            {msg_journal_c2g_cutover_repo, [
                {committed_fence, 1, fun(?GID) ->
                    {ok, #{<<"cutover_epoch">> => ?EPOCH, <<"member_baseline">> => <<"{}">>}}
                end}
            ]}
        ],
        fun() ->
            ?assertEqual({ok, ?EPOCH}, group_member_ds:journal_group_epoch(?GID))
        end
    ).

epoch_unowned_without_fence_test() ->
    pure_mock_fixture:run(fun epoch_unowned_without_fence_case/0).

epoch_unowned_without_fence_case() ->
    pure_mock_fixture:with_mocks(
        [
            {msg_journal_c2g_cutover_repo, [{committed_fence, 1, fun(?GID) -> {ok, #{}} end}]}
        ],
        fun() ->
            ?assertEqual(unowned, group_member_ds:journal_group_epoch(?GID))
        end
    ).

epoch_probe_failure_is_not_unowned_test() ->
    pure_mock_fixture:run(fun epoch_probe_failure_is_not_unowned_case/0).

epoch_probe_failure_is_not_unowned_case() ->
    %% 停库期 fence 读失败：显式 error（调用方 503），绝不当作未 cutover 直写。
    pure_mock_fixture:with_mocks(
        [
            {msg_journal_c2g_cutover_repo, [
                {committed_fence, 1, fun(?GID) -> {error, {db_down, probe}} end}
            ]}
        ],
        fun() ->
            ?assertEqual(
                {error, {db_down, probe}}, group_member_ds:journal_group_epoch(?GID)
            )
        end
    ).

%% ===================================================================
%% B. DS: stage_member_admission_tx
%% ===================================================================

stage_absent_member_reserves_capacity_and_intent_test() ->
    pure_mock_fixture:run(fun stage_absent_member_reserves_capacity_and_intent_case/0).

stage_absent_member_reserves_capacity_and_intent_case() ->
    with_stage_mocks(
        #{
            member_row => none,
            journal_status => {ok, {ok, absent}, meta()}
        },
        fun() ->
            ?assertEqual(
                {ok, {?UID, ?MAX, ?TOKEN, true}},
                group_member_ds:stage_member_admission_tx(
                    conn(), ?GID, ?EPOCH, ?UID, #{invite_issuer => ?INVITER}
                )
            ),
            ?assertEqual(1, meck:num_calls(imboy_journal, group_member_status, 5))
        end
    ).

stage_active_without_projection_row_converges_test() ->
    pure_mock_fixture:run(fun stage_active_without_projection_row_converges_case/0).

stage_active_without_projection_row_converges_case() ->
    %% WAL 已落地而投影行缺失（崩溃窗口）：暂存 intent 但跳过 WAL（NeedsWal=false）。
    with_stage_mocks(
        #{
            member_row => none,
            journal_status => {ok, {ok, active, 1}, meta()}
        },
        fun() ->
            ?assertEqual(
                {ok, {?UID, ?MAX, ?TOKEN, false}},
                group_member_ds:stage_member_admission_tx(
                    conn(), ?GID, ?EPOCH, ?UID, #{invite_issuer => ?INVITER}
                )
            )
        end
    ).

stage_current_member_is_idempotent_test() ->
    pure_mock_fixture:run(fun stage_current_member_is_idempotent_case/0).

stage_current_member_is_idempotent_case() ->
    with_stage_mocks(
        #{member_row => current},
        fun() ->
            ?assertEqual(
                {ok, already_member},
                group_member_ds:stage_member_admission_tx(
                    conn(), ?GID, ?EPOCH, ?UID, #{invite_issuer => ?INVITER}
                )
            ),
            %% 已在群成员不走 Journal 权威读（合同：幂等成功）。
            ?assertEqual(0, meck:num_calls(imboy_journal, group_member_status, 5))
        end
    ).

stage_revoked_retained_row_requires_rejoin_test() ->
    pure_mock_fixture:run(fun stage_revoked_retained_row_requires_rejoin_case/0).

stage_revoked_retained_row_requires_rejoin_case() ->
    with_stage_mocks(
        #{member_row => revoked_retained},
        fun() ->
            ?assertEqual(
                {error, group_member_requires_rejoin},
                group_member_ds:stage_member_admission_tx(
                    conn(), ?GID, ?EPOCH, ?UID, #{invite_issuer => ?INVITER}
                )
            )
        end
    ).

stage_capacity_reached_rejects_before_intent_test() ->
    pure_mock_fixture:run(fun stage_capacity_reached_rejects_before_intent_case/0).

stage_capacity_reached_rejects_before_intent_case() ->
    with_stage_mocks(
        #{
            member_row => none,
            journal_status => {ok, {ok, absent}, meta()},
            active_count => ?MAX
        },
        fun() ->
            ?assertEqual(
                {error, group_capacity_reached},
                group_member_ds:stage_member_admission_tx(
                    conn(), ?GID, ?EPOCH, ?UID, #{invite_issuer => ?INVITER}
                )
            ),
            ?assertEqual(0, meck:num_calls(imboy_journal, set_group_member, 6))
        end
    ).

stage_journal_unavailable_fails_closed_test() ->
    pure_mock_fixture:run(fun stage_journal_unavailable_fails_closed_case/0).

stage_journal_unavailable_fails_closed_case() ->
    with_stage_mocks(
        #{
            member_row => none,
            journal_status => {error, timeout}
        },
        fun() ->
            ?assertEqual(
                {error, group_member_admission_unavailable},
                group_member_ds:stage_member_admission_tx(
                    conn(), ?GID, ?EPOCH, ?UID, #{invite_issuer => ?INVITER}
                )
            )
        end
    ).

stage_tenant_missing_fails_closed_test() ->
    pure_mock_fixture:run(fun stage_tenant_missing_fails_closed_case/0).

stage_tenant_missing_fails_closed_case() ->
    pure_mock_fixture:with_mocks(
        [
            {group_member_repo, [
                {lock_inviter_tx, 3, fun(_Conn, _Gid, _Issuer) -> {ok, [#{<<"id">> => 9}]} end}
            ]},
            {micro_community_access_ds, [
                {eligible_tx, 3, fun(_Conn, _Gid, _Uid) -> true end}
            ]},
            {elib_pg, [
                {query, 3, fun(_Conn, Sql, _Args) ->
                    %% 工作区资格 SQL 全部按 personal 群（无 workspace_id）让位。
                    case binary:match(Sql, <<"scope = 'workspace'">>) =/= nomatch of
                        true -> {ok, []};
                        false -> {ok, []}
                    end
                end}
            ]}
        ],
        fun() ->
            Prior = application:get_env(imboy, journal_lease_tenant),
            application:unset_env(imboy, journal_lease_tenant),
            try
                ?assertEqual(
                    {error, group_member_admission_unavailable},
                    group_member_ds:stage_member_admission_tx(
                        conn(), ?GID, ?EPOCH, ?UID, #{invite_issuer => ?INVITER}
                    )
                )
            after
                restore_env(journal_lease_tenant, Prior)
            end
        end
    ).

stage_invalid_invitation_aborts_test() ->
    pure_mock_fixture:run(fun stage_invalid_invitation_aborts_case/0).

stage_invalid_invitation_aborts_case() ->
    with_stage_mocks(
        #{member_row => none, inviter_authorized => false},
        fun() ->
            ?assertThrow(
                {abort_tx, invalid_group_invitation},
                group_member_ds:stage_member_admission_tx(
                    conn(), ?GID, ?EPOCH, ?UID, #{invite_issuer => ?INVITER}
                )
            )
        end
    ).

stage_workspace_membership_required_aborts_test() ->
    pure_mock_fixture:run(fun stage_workspace_membership_required_aborts_case/0).

stage_workspace_membership_required_aborts_case() ->
    with_stage_mocks(
        #{member_row => none, workspace_member_missing => true},
        fun() ->
            ?assertThrow(
                {abort_tx, workspace_membership_required},
                group_member_ds:stage_member_admission_tx(
                    conn(), ?GID, ?EPOCH, ?UID, #{invite_issuer => ?INVITER}
                )
            )
        end
    ).

%% ===================================================================
%% C. Logic: join_admission orchestration
%% ===================================================================

join_admission_happy_path_wal_then_projection_test() ->
    pure_mock_fixture:run(fun join_admission_happy_path_wal_then_projection_case/0).

join_admission_happy_path_wal_then_projection_case() ->
    TestPid = self(),
    with_join_mocks(
        #{
            staged => [{?UID, ?MAX, ?TOKEN, true}],
            journal_status => {ok, {ok, absent}, meta()},
            wal_notify => TestPid,
            projected => 1
        },
        fun() ->
            ?assertEqual(
                {ok, [?UID]},
                group_journal_rejoin_logic:join_admission(
                    ?GID, [?UID], <<"invite">>, #{invite_issuer => ?INVITER}, ?EPOCH
                )
            ),
            receive
                {wal_member, Member} ->
                    ?assertMatch(
                        #{version := 1, status := active, muted_until_ms := 0}, Member
                    )
            after 1000 ->
                ?assert(false)
            end,
            ?assertEqual(1, meck:num_calls(msg_journal_c2g_member_admission_repo, delete_tx, 4))
        end
    ).

join_admission_already_projected_is_idempotent_test() ->
    pure_mock_fixture:run(fun join_admission_already_projected_is_idempotent_case/0).

join_admission_already_projected_is_idempotent_case() ->
    with_join_mocks(
        #{
            staged => [{?UID, ?MAX, ?TOKEN, true}],
            journal_status => {ok, {ok, absent}, meta()},
            wal => {ok, ok, leader},
            projected => 0
        },
        fun() ->
            ?assertEqual(
                {ok, [?UID]},
                group_journal_rejoin_logic:join_admission(
                    ?GID, [?UID], <<"invite">>, #{invite_issuer => ?INVITER}, ?EPOCH
                )
            )
        end
    ).

join_admission_wal_ambiguous_lands_projection_only_test() ->
    pure_mock_fixture:run(fun join_admission_wal_ambiguous_lands_projection_only_case/0).

join_admission_wal_ambiguous_lands_projection_only_case() ->
    %% WAL 结果歧义（status=active）：不再重复 WAL，直接收敛投影。
    with_join_mocks(
        #{
            staged => [{?UID, ?MAX, ?TOKEN, true}],
            journal_status => {ok, {ok, active, 1}, meta()},
            projected => 1
        },
        fun() ->
            ?assertEqual(
                {ok, [?UID]},
                group_journal_rejoin_logic:join_admission(
                    ?GID, [?UID], <<"invite">>, #{invite_issuer => ?INVITER}, ?EPOCH
                )
            ),
            ?assertEqual(0, meck:num_calls(imboy_journal, set_group_member, 6))
        end
    ).

join_admission_wal_error_is_explicit_test() ->
    pure_mock_fixture:run(fun join_admission_wal_error_is_explicit_case/0).

join_admission_wal_error_is_explicit_case() ->
    with_join_mocks(
        #{
            staged => [{?UID, ?MAX, ?TOKEN, true}],
            journal_status => {ok, {ok, absent}, meta()},
            wal => {ok, {error, group_member_capacity_exceeded}, leader}
        },
        fun() ->
            ?assertEqual(
                {error, group_member_capacity_exceeded},
                group_journal_rejoin_logic:join_admission(
                    ?GID, [?UID], <<"invite">>, #{invite_issuer => ?INVITER}, ?EPOCH
                )
            )
        end
    ).

join_admission_projection_mismatch_is_explicit_test() ->
    pure_mock_fixture:run(fun join_admission_projection_mismatch_is_explicit_case/0).

join_admission_projection_mismatch_is_explicit_case() ->
    with_join_mocks(
        #{
            staged => [{?UID, ?MAX, ?TOKEN, true}],
            journal_status => {ok, {ok, absent}, meta()},
            wal => {ok, ok, leader},
            projected => null
        },
        fun() ->
            ?assertEqual(
                {error, group_member_admission_intent_changed},
                group_journal_rejoin_logic:join_admission(
                    ?GID, [?UID], <<"invite">>, #{invite_issuer => ?INVITER}, ?EPOCH
                )
            )
        end
    ).

join_admission_projection_capacity_maps_to_contract_code_test() ->
    pure_mock_fixture:run(fun join_admission_projection_capacity_maps_to_contract_code_case/0).

join_admission_projection_capacity_maps_to_contract_code_case() ->
    with_join_mocks(
        #{
            staged => [{?UID, ?MAX, ?TOKEN, true}],
            journal_status => {ok, {ok, absent}, meta()},
            wal => {ok, ok, leader},
            projected => capacity_error
        },
        fun() ->
            ?assertEqual(
                {error, group_capacity_reached},
                group_journal_rejoin_logic:join_admission(
                    ?GID, [?UID], <<"invite">>, #{invite_issuer => ?INVITER}, ?EPOCH
                )
            )
        end
    ).

join_admission_journal_down_mid_flow_fails_closed_test() ->
    pure_mock_fixture:run(fun join_admission_journal_down_mid_flow_fails_closed_case/0).

join_admission_journal_down_mid_flow_fails_closed_case() ->
    with_join_mocks(
        #{
            staged => [{?UID, ?MAX, ?TOKEN, true}],
            journal_status => {error, unavailable}
        },
        fun() ->
            ?assertEqual(
                {error, group_member_admission_unavailable},
                group_journal_rejoin_logic:join_admission(
                    ?GID, [?UID], <<"invite">>, #{invite_issuer => ?INVITER}, ?EPOCH
                )
            )
        end
    ).

workspace_batch_refusal_precedes_journal_staging_test() ->
    pure_mock_fixture:run(fun() -> workspace_batch_refusal_precedes_journal_staging() end).

workspace_batch_refusal_precedes_journal_staging() ->
    Rejection = {batch_member_rejected, [{?UID, not_eligible}]},
    with_join_mocks(#{}, fun() ->
        Auth = #{invite_issuer => ?INVITER, admission_scope => {workspace_invite, 71, ?INVITER}},
        ?assertEqual(
            {error, Rejection},
            group_journal_rejoin_logic:join_admission(?GID, [?UID], <<"invite">>, Auth, ?EPOCH)
        ),
        ?assertEqual(0, meck:num_calls(group_member_ds, stage_member_admission_tx, 5)),
        ?assertEqual(0, meck:num_calls(imboy_journal, set_group_member, 6))
    end).

join_admission_revoked_wal_race_requires_rejoin_test() ->
    pure_mock_fixture:run(fun join_admission_revoked_wal_race_requires_rejoin_case/0).

join_admission_revoked_wal_race_requires_rejoin_case() ->
    with_join_mocks(
        #{
            staged => [{?UID, ?MAX, ?TOKEN, true}],
            journal_status => {ok, {ok, revoked, 2}, meta()}
        },
        fun() ->
            ?assertEqual(
                {error, group_member_requires_rejoin},
                group_journal_rejoin_logic:join_admission(
                    ?GID, [?UID], <<"invite">>, #{invite_issuer => ?INVITER}, ?EPOCH
                )
            )
        end
    ).

join_admission_batch_mixes_already_member_and_admission_test() ->
    pure_mock_fixture:run(fun join_admission_batch_mixes_already_member_and_admission_case/0).

join_admission_batch_mixes_already_member_and_admission_case() ->
    Other = 5004,
    with_join_mocks(
        #{
            staged => [{Other, ?MAX, ?TOKEN, true}],
            already => [?UID],
            journal_status => {ok, {ok, absent}, meta()},
            wal => {ok, ok, leader},
            projected => 1
        },
        fun() ->
            ?assertEqual(
                {ok, [Other]},
                group_journal_rejoin_logic:join_admission(
                    ?GID, [?UID, Other], <<"invite">>, #{invite_issuer => ?INVITER}, ?EPOCH
                )
            )
        end
    ).

join_admission_staging_abort_keeps_batch_atomic_test() ->
    pure_mock_fixture:run(fun join_admission_staging_abort_keeps_batch_atomic_case/0).

join_admission_staging_abort_keeps_batch_atomic_case() ->
    with_join_mocks(
        #{
            staged => abort_invalid_invitation
        },
        fun() ->
            ?assertEqual(
                {error, invalid_group_invitation},
                group_journal_rejoin_logic:join_admission(
                    ?GID, [?UID], <<"invite">>, #{invite_issuer => ?INVITER}, ?EPOCH
                )
            ),
            %% 暂存事务整体回滚：无任何 WAL 提交。
            ?assertEqual(0, meck:num_calls(imboy_journal, set_group_member, 6))
        end
    ).

%% ===================================================================
%% D. Logic: recover_member_admissions sweep
%% ===================================================================

recovery_projects_wal_landed_intent_test() ->
    pure_mock_fixture:run(fun recovery_projects_wal_landed_intent_case/0).

recovery_projects_wal_landed_intent_case() ->
    with_recovery_mocks(
        #{
            intents => [intent_row()],
            journal_status => {ok, {ok, active, 1}, meta()},
            projected => 1
        },
        fun() ->
            ok = group_journal_rejoin_logic:recover_member_admissions(<<"T">>),
            ?assertEqual(0, meck:num_calls(imboy_journal, set_group_member, 6)),
            ?assertEqual(1, meck:num_calls(msg_journal_c2g_member_admission_repo, delete_tx, 4))
        end
    ).

recovery_submits_missing_wal_test() ->
    pure_mock_fixture:run(fun recovery_submits_missing_wal_case/0).

recovery_submits_missing_wal_case() ->
    with_recovery_mocks(
        #{
            intents => [intent_row()],
            journal_status => {ok, {ok, absent}, meta()},
            wal => {ok, ok, leader},
            projected => 1
        },
        fun() ->
            ok = group_journal_rejoin_logic:recover_member_admissions(<<"T">>),
            ?assertEqual(1, meck:num_calls(imboy_journal, set_group_member, 6))
        end
    ).

recovery_releases_dead_revoked_intent_test() ->
    pure_mock_fixture:run(fun recovery_releases_dead_revoked_intent_case/0).

recovery_releases_dead_revoked_intent_case() ->
    with_recovery_mocks(
        #{
            intents => [intent_row()],
            journal_status => {ok, {ok, revoked, 2}, meta()}
        },
        fun() ->
            ok = group_journal_rejoin_logic:recover_member_admissions(<<"T">>),
            ?assertEqual(0, meck:num_calls(imboy_journal, set_group_member, 6)),
            ?assertEqual(1, meck:num_calls(msg_journal_c2g_member_admission_repo, delete_tx, 4))
        end
    ).

recovery_tolerates_empty_stage_test() ->
    pure_mock_fixture:run(fun recovery_tolerates_empty_stage_case/0).

recovery_tolerates_empty_stage_case() ->
    with_recovery_mocks(#{intents => []}, fun() ->
        ok = group_journal_rejoin_logic:recover_member_admissions(<<"T">>)
    end).

%% ===================================================================
%% fixtures
%% ===================================================================

intent_row() ->
    #{
        <<"group_id">> => ?GID,
        <<"cutover_epoch">> => ?EPOCH,
        <<"user_id">> => ?UID,
        <<"token">> => ?TOKEN
    }.

meta() -> #{partition_key => <<"c2gctl:5002">>}.

conn() -> self().

with_stage_mocks(Scenario, Test) ->
    pure_mock_fixture:with_mocks(
        [
            {group_member_repo, [
                {lock_inviter_tx, 3, fun(_Conn, _Gid, _Issuer) ->
                    case maps:get(inviter_authorized, Scenario, true) of
                        true -> {ok, [#{<<"id">> => 9}]};
                        false -> {ok, []}
                    end
                end}
            ]},
            {micro_community_access_ds, [
                {eligible_tx, 3, fun(_Conn, _Gid, _Uid) -> true end}
            ]},
            {imboy_journal, [
                {group_member_status, 5, fun(_Gid, _Tenant, _Epoch, _Uid, _Timeout) ->
                    maps:get(journal_status, Scenario, {ok, {ok, absent}, meta()})
                end},
                {set_group_member, 6, fun(_G, _T, _E, _Uid, _Member, _Timeout) ->
                    {ok, ok, leader}
                end}
            ]},
            {elib_pg, stage_pg_expectations(Scenario)}
        ],
        fun() -> with_tenant(<<"T">>, Test) end
    ).

stage_pg_expectations(Scenario) ->
    MemberRow =
        case maps:get(member_row, Scenario, none) of
            none -> {ok, []};
            current -> {ok, [#{<<"current_member">> => true}]};
            revoked_retained -> {ok, [#{<<"current_member">> => false}]}
        end,
    WorkspaceMemberMissing = maps:get(workspace_member_missing, Scenario, false),
    [
        {query, 3, fun(_Conn, Sql, Args) ->
            stage_pg_query(Sql, Args, MemberRow, WorkspaceMemberMissing, Scenario)
        end},
        {execute, 3, fun(_Conn, Sql, _Args) ->
            case
                binary:match(Sql, <<"msg_journal_c2g_member_admission_intent AS i">>) =/= nomatch
            of
                true -> {ok, 1};
                false -> {ok, 0}
            end
        end}
    ].

stage_pg_query(Sql, _Args, MemberRow, WorkspaceMemberMissing, Scenario) when is_binary(Sql) ->
    HasSub = fun(Sub) -> binary:match(Sql, Sub) =/= nomatch end,
    cond_do(
        HasSub(<<"AS current_member">>),
        MemberRow,
        cond_do(
            HasSub(<<"member_max FROM public.">>),
            {ok, [#{<<"member_max">> => ?MAX}]},
            cond_do(
                HasSub(<<"staged_count">>),
                {ok, [
                    #{
                        <<"active_count">> => maps:get(active_count, Scenario, 2),
                        <<"staged_count">> => maps:get(staged_count, Scenario, 0)
                    }
                ]},
                cond_do(
                    HasSub(<<"SELECT token FROM public.msg_journal_c2g_member_admission_intent">>),
                    {ok, [#{<<"token">> => ?TOKEN}]},
                    cond_do(
                        HasSub(<<"scope = 'workspace'">>),
                        case WorkspaceMemberMissing of
                            true -> {ok, [#{<<"workspace_id">> => 77}]};
                            false -> {ok, []}
                        end,
                        cond_do(
                            HasSub(<<"FROM workspace_member">>),
                            case WorkspaceMemberMissing of
                                true -> {ok, []};
                                false -> {ok, [#{<<"role">> => <<"member">>}]}
                            end,
                            {ok, []}
                        )
                    )
                )
            )
        )
    ).

cond_do(true, Result, _Next) -> Result;
cond_do(false, _Result, Next) -> Next.

with_join_mocks(Scenario, Test) ->
    pure_mock_fixture:with_mocks(
        [
            {group_member_logic, [
                {admit_workspace_invite_batch_tx, 5, fun(tx_conn, 71, ?GID, [?UID], ?INVITER) ->
                    elib_pg:abort({abort_tx, {batch_member_rejected, [{?UID, not_eligible}]}})
                end}
            ]},
            {group_member_ds, [
                {stage_member_admission_tx, 5, fun(_Conn, _Gid, _Epoch, Uid, _Opt) ->
                    stage_ds_mock(Uid, Scenario)
                end}
            ]},
            {imboy_journal, [
                {group_member_status, 5, fun(_G, _T, _E, _Uid, _Timeout) ->
                    maps:get(journal_status, Scenario, {ok, {ok, absent}, meta()})
                end},
                {set_group_member, 6, fun(_G, _T, _E, _Uid, Member, _Timeout) ->
                    case maps:get(wal_notify, Scenario, undefined) of
                        TestPid when is_pid(TestPid) -> TestPid ! {wal_member, Member};
                        _ -> ok
                    end,
                    maps:get(wal, Scenario, {ok, ok, leader})
                end}
            ]},
            {msg_journal_c2g_member_admission_repo, [
                {delete_tx, 4, fun(_Conn, _Gid, _Epoch, _Uid) -> ok end}
            ]},
            {group_ds, [{join, 2, fun(_Uid, _Gid) -> ok end}]},
            {elib_tsid, [{generate, 1, fun(_Kind) -> 990001 end}]},
            {elib_pg, join_pg_expectations(Scenario)}
        ],
        fun() -> with_tenant(<<"T">>, Test) end
    ).

stage_ds_mock(Uid, Scenario) ->
    Staged = maps:get(staged, Scenario),
    Already = maps:get(already, Scenario, []),
    case Staged =:= abort_invalid_invitation of
        true ->
            throw({abort_tx, invalid_group_invitation});
        false ->
            case lists:member(Uid, Already) of
                true ->
                    {ok, already_member};
                false ->
                    case [E || E = {U, _, _, _} <- Staged, U =:= Uid] of
                        [Entry] -> {ok, Entry};
                        [] -> {ok, already_member}
                    end
            end
    end.

join_pg_expectations(Scenario) ->
    [
        {with_tx, 2, fun(F, _Opts) ->
            try F(tx_conn) of
                R -> R
            catch
                throw:{abort_tx, Reason} -> {rollback, {abort_tx, Reason}};
                throw:{rollback, Reason} -> {rollback, {rollback, Reason}}
            end
        end},
        %% 复刻真实 abort/1：throw 由 with_tx mock 捕获归一为 {rollback, _}。
        {abort, 1, fun(Failure) -> erlang:throw(Failure) end},
        {query, 3, fun(_Conn, Sql, _Args) ->
            cond_projection(Sql, Scenario)
        end},
        {execute, 3, fun(_Conn, _Sql, _Args) -> {ok, 1} end},
        {after_commit, 3, fun(_Conn, _Id, Action) ->
            Action(),
            ok
        end}
    ].

cond_projection(Sql, Scenario) when is_binary(Sql) ->
    HasSub = fun(Sub) -> binary:match(Sql, Sub) =/= nomatch end,
    case HasSub(<<"fn_msg_journal_c2g_project_member_admission">>) of
        true ->
            case maps:get(projected, Scenario, 1) of
                capacity_error ->
                    {error, #error{
                        code = <<"55000">>,
                        message = <<"member admission capacity exceeded">>,
                        severity = error
                    }};
                Projected ->
                    {ok, [#{<<"projected">> => Projected}]}
            end;
        false ->
            case HasSub(<<"fn_msg_journal_c2g_refresh_member_count">>) of
                true -> {ok, [#{<<"updated">> => true}]};
                false -> {ok, []}
            end
    end.

with_recovery_mocks(Scenario, Test) ->
    pure_mock_fixture:with_mocks(
        [
            {imboy_journal, [
                {group_member_status, 5, fun(_G, _T, _E, _Uid, _Timeout) ->
                    maps:get(journal_status, Scenario, {ok, {ok, absent}, meta()})
                end},
                {set_group_member, 6, fun(_G, _T, _E, _Uid, _Member, _Timeout) ->
                    maps:get(wal, Scenario, {ok, ok, leader})
                end}
            ]},
            {msg_journal_c2g_member_admission_repo, [
                {delete_tx, 4, fun(_Conn, _Gid, _Epoch, _Uid) -> ok end}
            ]},
            {group_ds, [{join, 2, fun(_Uid, _Gid) -> ok end}]},
            {elib_tsid, [{generate, 1, fun(_Kind) -> 990002 end}]},
            {elib_pg, [
                {query, 2, fun(Sql, _Args) ->
                    case
                        binary:match(Sql, <<"msg_journal_c2g_member_admission_intent a">>) =/=
                            nomatch
                    of
                        true -> {ok, maps:get(intents, Scenario, [])};
                        false -> cond_projection(Sql, Scenario)
                    end
                end},
                {query, 3, fun(_Conn, Sql, _Args) ->
                    cond_projection(Sql, Scenario)
                end},
                {with_tx, 1, fun(F) ->
                    try F(tx_conn) of
                        R -> R
                    catch
                        throw:{abort_tx, Reason} -> {rollback, {abort_tx, Reason}};
                        throw:{rollback, Reason} -> {rollback, {rollback, Reason}}
                    end
                end},
                {with_tx, 2, fun(F, _Opts) ->
                    try F(tx_conn) of
                        R -> R
                    catch
                        throw:{abort_tx, Reason} -> {rollback, {abort_tx, Reason}};
                        throw:{rollback, Reason} -> {rollback, {rollback, Reason}}
                    end
                end},
                {after_commit, 3, fun(_Conn, _Id, Action) ->
                    Action(),
                    ok
                end}
            ]}
        ],
        fun() -> with_tenant(<<"T">>, Test) end
    ).

%% ===================================================================
%% env helpers（同 msg_journal_c2g_cutover_logic_tests 约定）
%% ===================================================================

with_tenant(Value, Fun) ->
    Prior =
        case application:get_env(imboy, journal_lease_tenant) of
            {ok, Current} -> Current;
            undefined -> undefined
        end,
    application:set_env(imboy, journal_lease_tenant, {dedicated, Value}),
    try
        Fun()
    after
        restore_env(journal_lease_tenant, Prior)
    end.

restore_env(_Key, undefined) -> application:unset_env(imboy, _Key);
restore_env(Key, {ok, Value}) -> application:set_env(imboy, Key, Value).
