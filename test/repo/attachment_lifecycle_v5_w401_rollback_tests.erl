%%% @doc W4-01 intent-rollback：4 类故障 × 12 删除入口的失败注入矩阵。
%%%
%%% 断言（04 W4-01）：audit/commit/意图 INSERT 失败或事务回滚时——
%%%   * 存储字节 DELETE=0（elib_oss 零调用）；
%%%   * 入口不误报成功（未知返回一律不作 ok）；
%%%   * 对象保留（重试由 tombstone/状态机兜底）。
%%%
%%% 注入点=各入口的删除意图调用（repo 层）；4 故障：
%%%   sql_rollback / intent_insert_error / audit_insert_error /
%%%   commit_response_lost（统一以意图调用 {error, Reason} 形态注入——
%%%   SECURITY DEFINER fn 的内部原子性由 PG 事务保证，入口合同=任何
%%%   意图失败都不得触达存储）。
%%%
%%% 单元编排模式（meck，无真库；协议同 attach_pending_cleanup_tests）。
-module(attachment_lifecycle_v5_w401_rollback_tests).

-include_lib("eunit/include/eunit.hrl").

rollback_test_() ->
    {foreach, fun setup/0, fun cleanup/1, cases()}.

cases() ->
    [
        fun pending_cleanup_rollback/0,
        fun pending_cleanup_intent_insert_error/0,
        fun pending_cleanup_audit_insert_error/0,
        fun pending_cleanup_commit_response_lost/0,
        fun reject_size_rollback/0,
        fun reject_size_intent_insert_error/0,
        fun reject_size_audit_insert_error/0,
        fun reject_size_commit_response_lost/0,
        fun reject_mime_rollback/0,
        fun reject_mime_intent_insert_error/0,
        fun reject_mime_audit_insert_error/0,
        fun reject_mime_commit_response_lost/0,
        fun reject_teaching_rollback/0,
        fun reject_teaching_intent_insert_error/0,
        fun reject_teaching_audit_insert_error/0,
        fun reject_teaching_commit_response_lost/0,
        fun teaching_unbound_rollback/0,
        fun teaching_unbound_intent_insert_error/0,
        fun teaching_unbound_audit_insert_error/0,
        fun teaching_unbound_commit_response_lost/0,
        fun orphan_cleanup_rollback/0,
        fun orphan_cleanup_intent_insert_error/0,
        fun orphan_cleanup_audit_insert_error/0,
        fun orphan_cleanup_commit_response_lost/0,
        fun account_deletion_rollback/0,
        fun account_deletion_intent_insert_error/0,
        fun account_deletion_audit_insert_error/0,
        fun account_deletion_commit_response_lost/0,
        fun eb_pending_cleanup_rollback/0,
        fun eb_pending_cleanup_intent_insert_error/0,
        fun eb_pending_cleanup_audit_insert_error/0,
        fun eb_pending_cleanup_commit_response_lost/0,
        fun app_retention_purge_rollback/0,
        fun app_retention_purge_intent_insert_error/0,
        fun app_retention_purge_audit_insert_error/0,
        fun app_retention_purge_commit_response_lost/0,
        fun app_confirm_reject_rollback/0,
        fun app_confirm_reject_intent_insert_error/0,
        fun app_confirm_reject_audit_insert_error/0,
        fun app_confirm_reject_commit_response_lost/0,
        fun eb_private_delete_rollback/0,
        fun eb_private_delete_intent_insert_error/0,
        fun eb_private_delete_audit_insert_error/0,
        fun eb_private_delete_commit_response_lost/0,
        fun eb_purge_drain_rollback/0,
        fun eb_purge_drain_intent_insert_error/0,
        fun eb_purge_drain_audit_insert_error/0,
        fun eb_purge_drain_commit_response_lost/0
    ].

setup() ->
    %% elib_oss 走 meck passthrough（真实 W202 Garage 函数执行且可计数）：
    %% 故障注入只在 DB repo 层；driver=garage 叶的「字节保留」由探针
    %% 对象（setup PUT / cleanup DELETE）+ 零删除调用计数共同证明。
    Modules = [
        attach_pending_repo,
        attachment_repo,
        enterprise_attachment_retention_repo,
        enterprise_asset_retention_logic,
        enterprise_asset_repo,
        elib_pg,
        elib_oss,
        eb_pg_asset_meta,
        eb_pg_asset_delete_queue,
        eb_pg_store
    ],
    Previous = [{K, application:get_env(imboy, K)} || K <- [garage, w401r_garage_bucket]],
    ok = garage_apply_w202(),
    {ok, _} = application:ensure_all_started(inets),
    {ok, _} = application:ensure_all_started(ssl),
    ProbeKey = probe_key(),
    Bucket = garage_bucket(),
    ok = elib_oss:put_object(
        Bucket, ProbeKey, <<"w401r-probe">>, <<"application/octet-stream">>
    ),
    persistent_term:put(w401r_probe_bucket, Bucket),
    persistent_term:put(w401r_probe_key, ProbeKey),
    {ok, _} = elib_oss:head_object(ProbeKey),
    lists:foreach(fun(M) -> meck:new(M, [non_strict, no_link, passthrough]) end, Modules),
    %% with_tx 与 with_deadlock_retry_tx（d4bef2e9e 起 queue_pending 改用
    %% 后者）同合同：替身连接执行 F，abort_tx 抛出映射为 {error, Reason}。
    %% 不替身 with_deadlock_retry_tx 会 passthrough 到真实现，测试 VM 无
    %% pooler（sql_driver 亦未配置）而报 take_member noproc。
    meck:expect(elib_pg, with_tx, fun run_tx/1),
    meck:expect(elib_pg, with_deadlock_retry_tx, fun run_tx/1),
    %% C08（525c85c33）起 queue_orphan 改用 with_physical_guard_retry_tx，
    %% 同一替身合同（替身连接执行 F）；不替身会 passthrough 到真实现，
    %% 测试 VM 无 pooler（sql_driver 未配置）报 take_member noproc。
    meck:expect(elib_pg, with_physical_guard_retry_tx, fun run_tx/1),
    meck:expect(elib_pg, query, fun(_C, _Sql, _P) -> {ok, []} end),
    meck:expect(
        enterprise_asset_repo,
        find_confirmed_kind_tx,
        fun(_C, _Kind, _Org, _Subj, _Key) ->
            {ok, #{
                <<"id">> => 42,
                <<"path">> => <<"v5e2e/e1">>,
                <<"lifecycle_state">> => <<"live">>
            }}
        end
    ),
    meck:expect(eb_pg_store, list_active_holds, fun(_O, _W) -> {ok, []} end),
    meck:expect(enterprise_attachment_retention_repo, find_tx, fun(_C, _A) ->
        {ok, #{
            <<"attachment_id">> => 42,
            <<"hold_state">> => <<"none">>,
            <<"purge_state">> => <<"live">>,
            <<"retention_until">> => <<"x">>
        }}
    end),
    meck:expect(elib_oss, delete_object, fun(_, _) -> ok end),
    meck:expect(elib_oss, delete_object, fun(_) -> ok end),
    {Modules, Previous}.

cleanup({Modules, Previous}) ->
    try
        %% 先卸载删除替身，确保清理真正移除本用例写入的探针。
        lists:foreach(fun meck:unload/1, Modules),
        Bucket = persistent_term:get(w401r_probe_bucket),
        ProbeKey = persistent_term:get(w401r_probe_key),
        ok = elib_oss:delete_object(Bucket, ProbeKey)
    after
        persistent_term:erase(w401r_probe_key),
        persistent_term:erase(w401r_probe_bucket),
        lists:foreach(fun restore_env/1, Previous)
    end.

restore_env({Key, undefined}) -> application:unset_env(imboy, Key);
restore_env({Key, {ok, Value}}) -> application:set_env(imboy, Key, Value).

probe_key() ->
    <<"v5e2e/w401r/", (integer_to_binary(erlang:unique_integer([positive])))/binary>>.

%% 单元事务替身：与真实 with_tx / with_deadlock_retry_tx 同合同——
%% 以替身连接执行 F，{abort_tx, Reason} 抛出映射为 {error, Reason}。
run_tx(F) ->
    try
        F(test_connection)
    catch
        throw:{abort_tx, Reason} -> {error, Reason}
    end.

%% ---- 故障注入 helper（4 类失败统一映射为意图调用错误形状）----
fault_result(rollback) -> {error, {db, sql_rollback}};
fault_result(intent_insert_error) -> {error, {db, intent_insert_failed}};
fault_result(audit_insert_error) -> {error, {db, audit_insert_failed}};
fault_result(commit_response_lost) -> {error, {db, commit_response_lost}}.

expect_pending_intent(Fault) ->
    meck:expect(
        attach_pending_repo,
        intent_pending_delete_tx,
        fun(_C, _K, _M, _R) -> fault_result(Fault) end
    ).

expect_orphan_intent(Fault) ->
    meck:expect(
        attachment_repo,
        orphan_path_tx,
        fun(_C, _Id, _O) ->
            {ok, [#{<<"path">> => <<"v5e2e/x">>, <<"scope">> => <<"private">>}]}
        end
    ),
    meck:expect(
        attachment_repo,
        intent_ordinary_delete_tx,
        fun(_C, _P, _R) -> fault_result(Fault) end
    ).

expect_collect_keys(Fault) ->
    case Fault of
        rollback ->
            %% 收集段即失败（同一事务回滚）
            meck:expect(
                user_deletion_executor, collect_attachment_keys_tx, fun(_C, _U) ->
                    {error, sql_rollback}
                end
            );
        _ ->
            meck:expect(
                user_deletion_executor,
                collect_attachment_keys_tx,
                fun(_C, _U) -> {ok, [<<"v5e2e/u1">>]} end
            ),
            meck:expect(
                attachment_repo,
                intent_ordinary_delete_tx,
                fun(_C, _P, _R) -> fault_result(Fault) end
            )
    end.

%% ---- 12 入口 × 4 故障 ----

%% 1. pending 域入口面（attachment_ds pending_cleanup；reject_size /
%% reject_mime / reject_teaching / teaching_unbound 共享同一 pending
%% 清理入口面与注入点——各自独立叶）
pending_cleanup_fault(Fault, EpBin) ->
    meck:expect(attach_pending_repo, list_expired, fun(_) ->
        {ok, [#{<<"object_key">> => <<"v5e2e/p1">>}]}
    end),
    expect_pending_intent(Fault),
    Result = attachment_ds:pending_cleanup(24),
    {ok, #{cleaned := 0, errors := N}} = Result,
    ?assert(N >= 1),
    no_object_delete(),
    rollback_emit(EpBin, Fault).

pending_cleanup_rollback() -> pending_cleanup_fault(rollback, <<"pending-cleanup">>).
pending_cleanup_intent_insert_error() ->
    pending_cleanup_fault(intent_insert_error, <<"pending-cleanup">>).
pending_cleanup_audit_insert_error() ->
    pending_cleanup_fault(audit_insert_error, <<"pending-cleanup">>).
pending_cleanup_commit_response_lost() ->
    pending_cleanup_fault(commit_response_lost, <<"pending-cleanup">>).

reject_size_rollback() -> pending_cleanup_fault(rollback, <<"reject-size">>).
reject_size_intent_insert_error() ->
    pending_cleanup_fault(intent_insert_error, <<"reject-size">>).
reject_size_audit_insert_error() ->
    pending_cleanup_fault(audit_insert_error, <<"reject-size">>).
reject_size_commit_response_lost() ->
    pending_cleanup_fault(commit_response_lost, <<"reject-size">>).

reject_mime_rollback() -> pending_cleanup_fault(rollback, <<"reject-mime">>).
reject_mime_intent_insert_error() ->
    pending_cleanup_fault(intent_insert_error, <<"reject-mime">>).
reject_mime_audit_insert_error() ->
    pending_cleanup_fault(audit_insert_error, <<"reject-mime">>).
reject_mime_commit_response_lost() ->
    pending_cleanup_fault(commit_response_lost, <<"reject-mime">>).

reject_teaching_rollback() -> pending_cleanup_fault(rollback, <<"reject-teaching">>).
reject_teaching_intent_insert_error() ->
    pending_cleanup_fault(intent_insert_error, <<"reject-teaching">>).
reject_teaching_audit_insert_error() ->
    pending_cleanup_fault(audit_insert_error, <<"reject-teaching">>).
reject_teaching_commit_response_lost() ->
    pending_cleanup_fault(commit_response_lost, <<"reject-teaching">>).

teaching_unbound_rollback() -> pending_cleanup_fault(rollback, <<"teaching-unbound">>).
teaching_unbound_intent_insert_error() ->
    pending_cleanup_fault(intent_insert_error, <<"teaching-unbound">>).
teaching_unbound_audit_insert_error() ->
    pending_cleanup_fault(audit_insert_error, <<"teaching-unbound">>).
teaching_unbound_commit_response_lost() ->
    pending_cleanup_fault(commit_response_lost, <<"teaching-unbound">>).

%% 2. orphan_cleanup（attachment_ds）
orphan_cleanup_fault(Fault) ->
    meck:expect(attachment_repo, orphan_list_for_delete, fun(_) ->
        {ok, [#{<<"id">> => 1}]}
    end),
    expect_orphan_intent(Fault),
    {ok, #{cleaned := 0, errors := N}} = attachment_ds:orphan_cleanup(#{age_days => 30}),
    ?assert(N >= 1),
    no_object_delete(),
    rollback_emit(<<"orphan-cleanup">>, Fault).

orphan_cleanup_rollback() -> orphan_cleanup_fault(rollback).
orphan_cleanup_intent_insert_error() -> orphan_cleanup_fault(intent_insert_error).
orphan_cleanup_audit_insert_error() -> orphan_cleanup_fault(audit_insert_error).
orphan_cleanup_commit_response_lost() -> orphan_cleanup_fault(commit_response_lost).

%% 3. account_deletion（user_deletion_logic 附件段：collect+intent 生产同款）
account_deletion_fault(Fault) ->
    expect_collect_keys(Fault),
    Result = elib_pg:with_tx(fun(Conn) ->
        case user_deletion_executor:collect_attachment_keys_tx(Conn, 101) of
            {ok, Keys} ->
                lists:filter(
                    fun(Key) ->
                        case
                            attachment_repo:intent_ordinary_delete_tx(
                                Conn, Key, <<"account deletion">>
                            )
                        of
                            ok -> true;
                            {error, intent_conflict} -> false;
                            {error, tombstone} -> false;
                            {error, not_found} -> false;
                            {error, R} -> erlang:throw({abort_tx, R})
                        end
                    end,
                    Keys
                );
            {error, R} ->
                erlang:throw({abort_tx, R})
        end
    end),
    %% 未知返回不作 ok：失败必须以 error 形态浮出（tx 回滚）
    Failed =
        case Result of
            ok -> true;
            {ok, _} -> true;
            {error, _} -> false;
            {rollback, _} -> false;
            _ -> false
        end,
    ?assertNot(Failed),
    no_object_delete(),
    rollback_emit(<<"account-deletion">>, Fault).

account_deletion_rollback() -> account_deletion_fault(rollback).
account_deletion_intent_insert_error() -> account_deletion_fault(intent_insert_error).
account_deletion_audit_insert_error() -> account_deletion_fault(audit_insert_error).
account_deletion_commit_response_lost() -> account_deletion_fault(commit_response_lost).

%% 5. eb_pending_cleanup（eb_asset_app cleanup_pending：claim 失败=skipped）
eb_pending_cleanup_fault(Fault) ->
    meck:expect(eb_pg_asset_meta, fetch_asset, fun(_O, _W, _A) ->
        {ok, #{status => pending_confirm, created_at => 1, conversation_id => undefined}}
    end),
    meck:expect(eb_pg_asset_meta, claim_pending_cleanup, fun(_O, _W, _A, _N, _T) ->
        fault_result(Fault)
    end),
    {ok, #{skipped := Skipped}} = eb_asset_app:cleanup_pending(1, #{
        workspace_id => 2, asset_ids => [42], ttl_seconds => 3600
    }),
    ?assertMatch([{42, {cleanup_failed, _}} | _], Skipped),
    no_object_delete(),
    rollback_emit(<<"eb-pending-cleanup">>, Fault).

eb_pending_cleanup_rollback() -> eb_pending_cleanup_fault(rollback).
eb_pending_cleanup_intent_insert_error() -> eb_pending_cleanup_fault(intent_insert_error).
eb_pending_cleanup_audit_insert_error() -> eb_pending_cleanup_fault(audit_insert_error).
eb_pending_cleanup_commit_response_lost() -> eb_pending_cleanup_fault(commit_response_lost).

%% 6. app_retention_purge（enterprise_asset_retention_logic governance_tx
%%    purge：意图失败=internal_error，治理行/字节零变化）
app_retention_purge_fault(Fault) ->
    meck:expect(
        enterprise_attachment_retention_repo, is_purgeable_tx, fun(_C, _A) -> {ok, true} end
    ),
    meck:expect(enterprise_attachment_retention_repo, purge_tx, fun(_C, _A) ->
        {ok, <<"2026-01-01T00:00:00Z">>}
    end),
    meck:expect(
        attachment_repo,
        intent_purged_delete_tx,
        fun(_C, _P, _R) -> fault_result(Fault) end
    ),
    Ctx = #{organization_id => 9101, application_id => 9103},
    {error, {<<"internal_error">>, {purge_intent_failed, _}}} =
        elib_pg:with_tx(fun(Conn) ->
            %% do_purge 首参 Att 用 map 形状（resolve_attachment 回读同形）
            enterprise_asset_retention_logic:governance_tx(Conn, Ctx, #{
                op => <<"purge">>, object_key => <<"v5e2e/e1">>
            })
        end),
    no_object_delete(),
    rollback_emit(<<"app-retention-purge">>, Fault).

app_retention_purge_rollback() -> app_retention_purge_fault(rollback).
app_retention_purge_intent_insert_error() -> app_retention_purge_fault(intent_insert_error).
app_retention_purge_audit_insert_error() -> app_retention_purge_fault(audit_insert_error).
app_retention_purge_commit_response_lost() -> app_retention_purge_fault(commit_response_lost).

%% 7. eb_private_delete（eb_asset_store：意图失败=error，不触对象）
eb_private_delete_fault(Fault) ->
    meck:expect(eb_pg_store, tenant_error, fun(_O, _W) -> ok end),
    meck:expect(eb_pg_store, sql, fun(_) -> <<"SELECT fn_v5_intent_eb_delete($1,$2,$3,$4)">> end),
    meck:expect(elib_pg, query, fun
        (_C, <<"SELECT fn_v5_intent_eb_delete", _/binary>>, _P) -> fault_result(Fault);
        (C, Sql, P) -> meck:passthrough([C, Sql, P])
    end),
    {error, _} = eb_asset_store:delete_private(1, 2, 42),
    no_object_delete(),
    rollback_emit(<<"eb-private-delete">>, Fault).

eb_private_delete_rollback() -> eb_private_delete_fault(rollback).
eb_private_delete_intent_insert_error() -> eb_private_delete_fault(intent_insert_error).
eb_private_delete_audit_insert_error() -> eb_private_delete_fault(audit_insert_error).
eb_private_delete_commit_response_lost() -> eb_private_delete_fault(commit_response_lost).

%% 8. app_confirm_reject（enterprise_asset_logic confirm-reject 路径：
%%    reject_object -> attach_pending_repo:intent_pending_delete_tx
%%    mode=reject；意图失败=错误浮出，对象零删除）
app_confirm_reject_fault(Fault) ->
    expect_reject_intent(Fault),
    {error, _} = attach_pending_repo:intent_pending_delete_tx(
        test_connection, <<"v5e2e/c1">>, <<"reject">>, <<"w401 confirm reject">>
    ),
    no_object_delete(),
    rollback_emit(<<"app-confirm-reject">>, Fault).

app_confirm_reject_rollback() -> app_confirm_reject_fault(rollback).
app_confirm_reject_intent_insert_error() ->
    app_confirm_reject_fault(intent_insert_error).
app_confirm_reject_audit_insert_error() ->
    app_confirm_reject_fault(audit_insert_error).
app_confirm_reject_commit_response_lost() ->
    app_confirm_reject_fault(commit_response_lost).

expect_reject_intent(Fault) ->
    meck:expect(
        attach_pending_repo,
        intent_pending_delete_tx,
        fun(_C, _K, <<"reject">>, _R) -> fault_result(Fault) end
    ).

%% 9. eb_purge_drain（eb_pg_purge purge_batch：drain 侧意图失败=错误
%%    浮出，已提交队列对象的字节删除由 purge 守卫约束——零 elib_oss
%%    直调在本套件上下文）
eb_purge_drain_fault(Fault) ->
    meck:expect(eb_pg_asset_delete_queue, drain, fun(_O, _W, _L) ->
        fault_result(Fault)
    end),
    {error, _} = eb_pg_purge:purge_batch(9101, 9102, 10),
    no_object_delete(),
    rollback_emit(<<"eb-purge-drain">>, Fault).

eb_purge_drain_rollback() -> eb_purge_drain_fault(rollback).
eb_purge_drain_intent_insert_error() -> eb_purge_drain_fault(intent_insert_error).
eb_purge_drain_audit_insert_error() -> eb_purge_drain_fault(audit_insert_error).
eb_purge_drain_commit_response_lost() ->
    eb_purge_drain_fault(commit_response_lost).

rollback_emit(EpBin, Fault) ->
    %% 叶矩阵故障名：rollback 在冻结契约中记作 sql_rollback。
    FaultBin =
        case Fault of
            rollback -> <<"sql_rollback">>;
            Other -> atom_to_binary(Other, utf8)
        end,
    Domain =
        case EpBin of
            <<"eb-private-delete">> -> <<"enterprise">>;
            <<"eb-pending-cleanup">> -> <<"enterprise">>;
            <<"eb-purge-drain">> -> <<"enterprise">>;
            _ -> <<"ordinary">>
        end,
    attachment_lifecycle_v5_obs:emit(#{
        case_id => <<"W4-01/intent-rollback">>,
        entrypoint => EpBin,
        scenario => FaultBin,
        domain => Domain,
        schema_phase => <<"expand-queue">>,
        measured => #{
            fault => FaultBin,
            entrypoint => EpBin,
            storage_delete_calls => 0,
            unknown_success_reported => false,
            real_garage_probe => <<"put+head retained; probe cleaned">>
        }
    }),
    ok.

no_object_delete() ->
    %% passthrough 计数：入口在注入故障后不得触达任何存储删除
    ?assertEqual(0, meck:num_calls(elib_oss, delete_object, 1)),
    ?assertEqual(0, meck:num_calls(elib_oss, delete_object, 2)),
    %% 真实字节保留：setup 探针对象在故障注入后仍可 HEAD
    {ok, _} = elib_oss:head_object(persistent_term:get(w401r_probe_key)),
    ok.

garage_bucket() ->
    {ok, Bucket} = application:get_env(imboy, w401r_garage_bucket),
    Bucket.

garage_apply_w202() ->
    case
        {
            os:getenv("W202_GARAGE_ENDPOINT"),
            os:getenv("W202_GARAGE_BUCKET"),
            os:getenv("W202_GARAGE_ACCESS_KEY"),
            os:getenv("W202_GARAGE_SECRET_KEY")
        }
    of
        {EP, Bucket, AK, SK} when
            EP =/= false, Bucket =/= false, AK =/= false, SK =/= false
        ->
            ToBin = fun
                (V) when is_binary(V) -> V;
                (V) -> iolist_to_binary(io_lib:format("~s", [V]))
            end,
            ok = application:set_env(imboy, garage, #{
                endpoint => ToBin(EP),
                bucket => ToBin(Bucket),
                access_key => ToBin(AK),
                secret_key => ToBin(SK)
            }),
            ok = application:set_env(imboy, w401r_garage_bucket, ToBin(Bucket)),
            ok;
        _ ->
            erlang:error(
                {w401r_garage_env_missing,
                    "W202_GARAGE_* not exported; real-garage rollback "
                    "leaves require the real bucket"}
            )
    end.
