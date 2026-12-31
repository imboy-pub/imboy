%%% @doc BE17 (RUN IMBOY_APP_DECOUPLING_20261203_RUN01) 真库套件：
%%% 迁移 00000306 up/down 幂等与 fail-closed 守卫、Owner 不变式按
%%% owner_claim_status 分域（ADR-000-14 F-1）、策略 A 首同步单事务引导
%%% （F-3）、认领/变更/转移与证据 fail-closed（F-4）、防抢占负例（F-5）。
%%%
%%% 隔离：inttest_marker_db 一次性 marker 库（env 前缀 BE17_INTTEST，
%%% <PREFIX>_PG_* 变量指向 run01-sandbox-pg18@127.0.0.1:15432；禁触 dev
%%% 4323/5182）。环境半配置 ⇒ 本套件生成器返回空清单（仓库先例：
%%% cs_seat_console_pg_tests 的受控让位）；合法配置缺失由 provision 的
%%% fail-closed 契约显式拒绝。数据用例一律 BEGIN/ROLLBACK 自清理；
%%% 迁移用例 down/up 往返后恢复 schema 原状。elib_tsid:init/1 直接初始化
%%% （无 app boot；cs_tsid 先例：未就绪不静默兜底）。
-module(enterprise_owner_claim_pg_tests).

-include_lib("eunit/include/eunit.hrl").

-define(PREFIX, <<"BE17_INTTEST">>).
-define(SYNC_LOGIC, enterprise_directory_sync_logic).

owner_claim_pg_test_() ->
    case env_ready() of
        true -> {setup, fun setup/0, fun cleanup/1, fun cases/1};
        false -> []
    end.

env_ready() ->
    ready(os:getenv("BE17_INTTEST_PG_USER")) andalso ready(os:getenv("BE17_INTTEST_PG_PASSWORD")).

ready(V) when is_list(V) -> V =/= "";
ready(_) -> false.

setup() ->
    ok = elib_tsid:init(#{dc_id => 1, node_id => 17}),
    State = inttest_marker_db:provision(#{
        env_prefix => ?PREFIX,
        connect_extra => #{codecs => [{epgsql_codec_rfc3339_bin, []}]},
        candidate_template => true
    }),
    try
        ok = start_claim_pool(State),
        persistent_term:put({?MODULE, marker_state}, State),
        State
    catch
        Class:Reason:Stacktrace ->
            inttest_marker_db:release(State),
            erlang:raise(Class, Reason, Stacktrace)
    end.

cleanup(State) ->
    persistent_term:erase({?MODULE, marker_state}),
    try
        ok = pooler:rm_pool(?MODULE)
    after
        inttest_marker_db:release(State)
    end.

start_claim_pool(#{server := Server, db := Db}) ->
    #{host := Host, port := Port, username := Username, password := Password} = Server,
    Connect = #{
        host => Host,
        port => Port,
        username => Username,
        password => Password,
        database => Db,
        codecs => [{epgsql_codec_rfc3339_bin, []}]
    },
    {ok, _} = application:ensure_all_started(pooler),
    {ok, _} = pooler:new_pool(#{
        name => ?MODULE,
        init_count => 2,
        max_count => 2,
        start_mfa => {epgsql, connect, [Connect]}
    }),
    ok.

with_claim_tx(Fun) ->
    elib_pg:with_tx_on_pool(?MODULE, Fun, [{reraise, true}], 0, 0).

cases(_State) ->
    %% Conn 自 setup 的 marker 状态取用；每例独立 BEGIN/ROLLBACK（迁移例除外）。
    [
        {timeout, 900, fun() -> with_conn(fun a01_migration_roundtrip/1) end},
        {timeout, 900, fun() -> with_conn(fun a02_down_guard_pending_claim/1) end},
        {timeout, 120, fun() -> with_conn(fun f1_pending_allows_zero_owner/1) end},
        {timeout, 120, fun() -> with_conn(fun f1_claim_owner_pair_check/1) end},
        {timeout, 120, fun() -> with_conn(fun f1_claimed_domain_verbatim/1) end},
        {timeout, 120, fun() -> with_conn(fun f3_bootstrap_single_tx/1) end},
        {timeout, 120, fun() -> with_conn(fun f3_bootstrap_read_without_owner_confirmation/1) end},
        {timeout, 120, fun() -> with_conn(fun f3b_binding_fields_do_not_gate_root_read/1) end},
        {timeout, 120, fun() -> with_conn(fun f5_conflicts_fail_explicit/1) end},
        {timeout, 120, fun() -> with_conn(fun f5_same_name_new_org/1) end},
        {timeout, 120, fun() -> with_conn(fun gi27_claim_list/1) end},
        {timeout, 120, fun() -> with_conn(fun f4_claim_evidence_fail_closed/1) end},
        {timeout, 120, fun() -> with_conn(fun f4_claim_success_and_audit/1) end},
        {timeout, 120, fun() -> with_conn(fun f4_claim_template_rollback/1) end},
        {timeout, 120, fun() -> with_conn(fun f4_claim_concurrent/1) end},
        {timeout, 120, fun() -> with_conn(fun f4_resync_keeps_single_template/1) end},
        {timeout, 120, fun() -> with_conn(fun f4_change_and_transfer/1) end},
        {timeout, 120, fun() -> with_conn(fun t03_claim_template_then_member_first_entry/1) end},
        {timeout, 60, fun validate_owner_marker_shape/0}
    ].

with_conn(Fun) ->
    State = persistent_term:get({?MODULE, marker_state}),
    Fun(maps:get(conn, State)).

%%%===================================================================
%%% 迁移 00000306（F-1）
%%%===================================================================

mig_config(Conn) ->
    #{conn => Conn, dir => imboy_migrate:get_scripts_path(), strict => true}.

column_present(Conn, Table, Column) ->
    {ok, _, Rows} =
        epgsql:equery(
            Conn,
            "SELECT 1 FROM information_schema.columns"
            " WHERE table_schema='public' AND table_name=$1 AND column_name=$2",
            [Table, atom_to_binary(Column, utf8)]
        ),
    Rows =/= [].

owner_nullable(Conn) ->
    {ok, _, [{Nullable}]} =
        epgsql:equery(
            Conn,
            "SELECT is_nullable FROM information_schema.columns"
            " WHERE table_schema='public' AND table_name='organization'"
            " AND column_name='owner_id'",
            []
        ),
    Nullable =:= <<"YES">>.

%% up 幂等由全链 provision 证明（306=head）；本例现查实名（SHADOW-01 纪律）
%% 并验证 down/up 往返无残留。
a01_migration_roundtrip(Conn) ->
    Config = mig_config(Conn),
    ?assert(column_present(Conn, <<"organization">>, owner_claim_status)),
    ?assert(owner_nullable(Conn)),
    ?assert(constraint_present(Conn, <<"ck_organization_owner_claim_status">>)),
    ?assert(constraint_present(Conn, <<"ck_organization_claim_owner_pair">>)),
    ?assert(function_present(Conn, <<"fn_organization_owner_invariant">>)),
    ?assert(function_present(Conn, <<"fn_organization_member_owner_invariant">>)),
    ?assert(trigger_present(Conn, <<"trg_organization_owner_invariant">>)),
    ?assert(trigger_present(Conn, <<"trg_organization_member_owner_invariant">>)),
    ?assert(
        column_present(
            Conn, <<"enterprise_directory_organization_source">>, owner_external_user_id
        )
    ),
    %% 00000306 的 down/up 往返：head 已远高于 306，必须先把 307..head 回滚
    %% 到 306（goto 按实际迁移文件顺序计算），才能演练 306 自身的 down 守卫；try/after
    %% 保证任何断言失败都把共享 marker 库恢复到 head（禁止把半回滚 schema
    %% 泄漏给后续用例——P06/00000320 曾因本例提前中断导致 f4 见不到新列）。
    try
        ok = erlang_migrate:goto(Config, 306),
        ?assert(column_present(Conn, <<"organization">>, owner_claim_status)),
        ok = erlang_migrate:down(Config, 1),
        ?assertNot(column_present(Conn, <<"organization">>, owner_claim_status)),
        ?assertNot(owner_nullable(Conn))
    after
        ok = ensure_migration_head(Config)
    end,
    ?assert(column_present(Conn, <<"organization">>, owner_claim_status)),
    ?assert(owner_nullable(Conn)),
    ok.

%% down 守卫：存在 pending_claim 行 → fail-closed；清理后可回滚并前滚。
a02_down_guard_pending_claim(Conn) ->
    Config = mig_config(Conn),
    try
        %% 到 306 后插入 pending 行，down(1) 必须被守卫拒绝
        ok = erlang_migrate:goto(Config, 306),
        ok = sql(
            Conn,
            <<
                "INSERT INTO \"user\"(id,password,account,reg_ip,reg_cosv)"
                " VALUES(901001,'synthetic','be17-down-guard','127.0.0.1','synthetic')"
            >>
        ),
        ok = sql(
            Conn,
            <<
                "INSERT INTO organization(id,name,owner_id,owner_claim_status,status)"
                " VALUES(901002,'be17-pending',NULL,'pending_claim','active')"
            >>
        ),
        {error, _} = erlang_migrate:down(Config, 1),
        ?assert(column_present(Conn, <<"organization">>, owner_claim_status)),
        %% down 守卫拒绝会把迁移表标 dirty（原例同样处理）：显式 force 回 306。
        ok = erlang_migrate:force(Config, 306),
        ok = sql(Conn, <<"DELETE FROM organization WHERE id=901002">>),
        ok = erlang_migrate:down(Config, 1),
        ?assertNot(column_present(Conn, <<"organization">>, owner_claim_status))
    after
        ok = ensure_migration_head(Config)
    end,
    ?assert(column_present(Conn, <<"organization">>, owner_claim_status)),
    ok.

%% 恢复到当前迁移版本。goto 按实际版本扫描，兼容不同工作树的编号空档。
ensure_migration_head(Config) ->
    erlang_migrate:goto(Config, inttest_marker_db:migration_head()).

%%%===================================================================
%%% F-1 不变式分域
%%%===================================================================

%% pending_claim + owner_id NULL + 零 owner 成员行 → 提交放行。
f1_pending_allows_zero_owner(Conn) ->
    in_tx(Conn, fun(C) ->
        ok = sql(
            C,
            <<
                "INSERT INTO organization(id,name,owner_id,owner_claim_status,status)"
                " VALUES(901101,'be17-zero-owner',NULL,'pending_claim','active')"
            >>
        )
    end),
    ok.

%% ck_organization_claim_owner_pair：pending 必须无 owner（插 owner 即拒）。
f1_claim_owner_pair_check(Conn) ->
    ok = sql(Conn, <<"BEGIN">>),
    ok = seed_user(Conn, 901201, <<"be17-pair">>),
    Insert = epgsql:equery(
        Conn,
        "INSERT INTO organization(id,name,owner_id,owner_claim_status,status)"
        " VALUES(901202,'be17-pair',$1,'pending_claim','active')",
        [901201]
    ),
    ok = sql(Conn, <<"ROLLBACK">>),
    ?assertMatch({error, _}, Insert),
    ok.

%% claimed 域：非 Human owner（account_type<>0）在 COMMIT 被 deferred
%% invariant 拒——113 同步触发器照常建成员行，active HUMAN owner 数为 0，
%% 语义与历史逐字一致（拒绝形态 = COMMIT 报错）。
f1_claimed_domain_verbatim(Conn) ->
    ok = sql(Conn, <<"BEGIN">>),
    ok = seed_non_human_user(Conn, 901301, <<"be17-claimed">>),
    ok = sql(
        Conn,
        <<
            "INSERT INTO organization(id,name,owner_id,owner_claim_status,status)"
            " VALUES(901302,'be17-claimed',901301,'claimed','active')"
        >>
    ),
    Commit = epgsql:equery(Conn, "COMMIT", []),
    case Commit of
        {error, _} ->
            %% commit 被拒（deferred 触发器）= 不变式在册生效；失败 COMMIT
            %% 自带回滚，连接已回到 idle。
            ok;
        {ok, _} ->
            erlang:error({expected_trigger_rejection, claimed_org_without_owner_member});
        {ok, _, _} ->
            erlang:error({expected_trigger_rejection, claimed_org_without_owner_member})
    end.

%%%===================================================================
%%% F-3 单事务引导 + F-5 防抢占
%%%===================================================================

sys_ctx(SysId) ->
    #{source_kind => integration_system, source_id => SysId, credential_id => 1}.

f3_bootstrap_single_tx(Conn) ->
    in_tx(Conn, fun(C) ->
        ok = seed_system(C, 902001, <<"be17-bootstrap-sys">>),
        Ctx = sys_ctx(902001),
        Spec = spec(<<"ext-org-1">>, <<"Be17 Bootstrapped">>, null),
        {ok, Org} =
            enterprise_directory_source_repo:integration_bootstrap_tx(
                C, Ctx, Spec, <<"ext-org-1">>
            ),
        OrgId = maps:get(<<"id">>, Org),
        ?assertEqual(<<"pending_claim">>, maps:get(<<"owner_claim_status">>, Org)),
        ?assertEqual(null, maps:get(<<"owner_id">>, Org)),
        %% 三产物：org pending_claim / binding enabled+org 已钉 / 目录源行
        {ok, _, [{true, OrgId}]} =
            epgsql:equery(
                C,
                "SELECT enabled,organization_id FROM enterprise_integration_org_binding"
                " WHERE system_id=$1 AND external_organization_id='ext-org-1'",
                [902001]
            ),
        {ok, _, [{OrgId, null}]} =
            epgsql:equery(
                C,
                "SELECT organization_id,owner_external_user_id"
                " FROM enterprise_directory_organization_source"
                " WHERE source_kind='integration_system' AND source_id=$1"
                " AND external_organization_id='ext-org-1'",
                [902001]
            ),
        %% 防抢占：绑定已在册（任何状态）再次引导 → 显式失败不复活
        ?assertThrow(
            {abort_tx, organization_boundary_violation},
            enterprise_directory_source_repo:integration_bootstrap_tx(
                C, Ctx, Spec, <<"ext-org-1">>
            )
        )
    end),
    ok.

%% 禁用/撤销绑定在册 → 引导显式失败（fail-closed，绝不复活）。
f5_conflicts_fail_explicit(Conn) ->
    in_tx(Conn, fun(C) ->
        ok = seed_system(C, 902101, <<"be17-conflict-sys">>),
        ok = sql(
            C,
            <<
                "INSERT INTO enterprise_integration_org_binding"
                " (system_id,external_organization_id,organization_id,enabled,revoked_at)"
                " VALUES (902101,'ext-conflict',NULL,false,clock_timestamp())"
            >>
        ),
        Spec = spec(<<"ext-conflict">>, <<"X">>, null),
        ?assertThrow(
            {abort_tx, organization_boundary_violation},
            enterprise_directory_source_repo:integration_bootstrap_tx(
                C, sys_ctx(902101), Spec, <<"ext-conflict">>
            )
        )
    end),
    ok.

%% 同名企业请求 → 新独立组织，不改写/合并任何既有企业（D-5）。
f5_same_name_new_org(Conn) ->
    in_tx(Conn, fun(C) ->
        ok = seed_system(C, 902201, <<"be17-samename-sys">>),
        Ctx = sys_ctx(902201),
        {ok, OrgA} =
            enterprise_directory_source_repo:integration_bootstrap_tx(
                C, Ctx, spec(<<"ext-a">>, <<"Same Name Co">>, null), <<"ext-a">>
            ),
        {ok, OrgB} =
            enterprise_directory_source_repo:integration_bootstrap_tx(
                C, Ctx, spec(<<"ext-b">>, <<"Same Name Co">>, null), <<"ext-b">>
            ),
        ?assertNotEqual(maps:get(<<"id">>, OrgA), maps:get(<<"id">>, OrgB)),
        {ok, _, [{2}]} =
            epgsql:equery(
                C, "SELECT count(*)::int FROM organization WHERE name='Same Name Co'", []
            )
    end),
    ok.

%% Directory reconciliation must work immediately after Strategy-A bootstrap.
%% Owner confirmation is a separate governance path, not a prerequisite for
%% a live integration binding to read its own directory source.
f3_bootstrap_read_without_owner_confirmation(Conn) ->
    PreviousAesKey = application:get_env(imboy, postgre_aes_key),
    PreviousCursorKey = application:get_env(imboy, enterprise_internal_cursor_signing_key),
    try
        in_tx(Conn, fun(C) ->
            ok = seed_system(C, 902051, <<"be17-read-without-owner">>),
            application:set_env(imboy, postgre_aes_key, crypto:strong_rand_bytes(32)),
            application:set_env(
                imboy,
                enterprise_internal_cursor_signing_key,
                <<"be17-directory-read-signing-key-0123456789">>
            ),
            {ok, Credential} = enterprise_integration_access_key_repo:create_tx(
                C,
                902051,
                <<"ibs_902051">>,
                <<"synthetic-integration-signing-secret">>,
                undefined,
                null
            ),
            {ok, Org} = bootstrap(C, 902051, <<"ext-read-org">>, <<"Read Without Owner">>, null),
            OrgId = maps:get(<<"id">>, Org),
            ?assertEqual(<<"pending_claim">>, maps:get(<<"owner_claim_status">>, Org)),
            ?assertEqual(null, maps:get(<<"owner_id">>, Org)),
            Ctx = #{
                source_kind => integration_system,
                source_id => 902051,
                credential_id => maps:get(<<"id">>, Credential),
                organization_id => OrgId
            },
            {ok, Page} = enterprise_directory_source_read_logic:page_tx(
                C, Ctx, organizations, #{}
            ),
            ?assertMatch(
                [#{<<"external_organization_id">> := <<"ext-read-org">>}],
                maps:get(<<"items">>, Page)
            ),
            {ok, _, [{null}]} = epgsql:equery(
                C,
                "SELECT confirmed_owner_user_id FROM enterprise_integration_org_binding"
                " WHERE system_id=902051 AND external_organization_id='ext-read-org'",
                []
            )
        end)
    after
        restore_application_env(postgre_aes_key, PreviousAesKey),
        restore_application_env(enterprise_internal_cursor_signing_key, PreviousCursorKey)
    end,
    ok.

restore_application_env(Key, {ok, Value}) ->
    application:set_env(imboy, Key, Value);
restore_application_env(Key, undefined) ->
    application:unset_env(imboy, Key).

%%%===================================================================
%%% 绑定生命周期 × 目录读（G1 配对面：可读已由 f3 钉死；本例钉"绑定
%%% 不可用即不可读"——第二轮契约改为：绑定字段是标识映射元数据，
%%% enabled/revoked/authorization_expires_at 均不再作为实例级 Root 的访问门）
%%%===================================================================

f3b_binding_fields_do_not_gate_root_read(Conn) ->
    PreviousAesKey = application:get_env(imboy, postgre_aes_key),
    PreviousCursorKey = application:get_env(imboy, enterprise_internal_cursor_signing_key),
    try
        in_tx(Conn, fun(C) ->
            ok = seed_system(C, 902061, <<"be17-read-binding-lifecycle">>),
            application:set_env(imboy, postgre_aes_key, crypto:strong_rand_bytes(32)),
            application:set_env(
                imboy,
                enterprise_internal_cursor_signing_key,
                <<"be17-binding-lifecycle-signing-key-0123456">>
            ),
            {ok, Credential} = enterprise_integration_access_key_repo:create_tx(
                C,
                902061,
                <<"ibs_902061">>,
                <<"synthetic-integration-signing-secret">>,
                undefined,
                null
            ),
            {ok, Org} = bootstrap(C, 902061, <<"ext-read-org-2">>, <<"Binding Lifecycle">>, null),
            OrgId = maps:get(<<"id">>, Org),
            Ctx = #{
                source_kind => integration_system,
                source_id => 902061,
                credential_id => maps:get(<<"id">>, Credential),
                organization_id => OrgId
            },
            DepartmentsQuery = #{<<"external_organization_id">> => <<"ext-read-org-2">>},
            ExpectOrgs =
                fun() ->
                    ?assertMatch(
                        {ok, #{<<"items">> := [_ | _]}},
                        enterprise_directory_source_read_logic:page_tx(C, Ctx, organizations, #{})
                    )
                end,
            ExpectDepartments =
                fun() ->
                    ?assertMatch(
                        {ok, _},
                        enterprise_directory_source_read_logic:page_tx(
                            C, Ctx, departments, DepartmentsQuery
                        )
                    )
                end,
            %% disabled：enabled=false 不再阻断 Root 读（映射仍存在）
            {ok, _} =
                epgsql:equery(
                    C,
                    "UPDATE enterprise_integration_org_binding SET enabled=false"
                    " WHERE system_id=902061 AND external_organization_id='ext-read-org-2'",
                    []
                ),
            ExpectOrgs(),
            ExpectDepartments(),
            %% revoked：撤销绑定字段同样不是 Root 访问门
            {ok, _} =
                epgsql:equery(
                    C,
                    "UPDATE enterprise_integration_org_binding"
                    " SET enabled=false, revoked_at=clock_timestamp()"
                    " WHERE system_id=902061 AND external_organization_id='ext-read-org-2'",
                    []
                ),
            ExpectOrgs(),
            ExpectDepartments(),
            %% expired：清撤销但授权窗过期（enabled 恢复）→ 实例级 Root 仍可读
            {ok, _} =
                epgsql:equery(
                    C,
                    "UPDATE enterprise_integration_org_binding"
                    " SET enabled=true, revoked_at=NULL,"
                    " authorization_expires_at=clock_timestamp()-interval '1 minute'"
                    " WHERE system_id=902061 AND external_organization_id='ext-read-org-2'",
                    []
                ),
            ?assertMatch(
                [#{<<"external_organization_id">> := <<"ext-read-org-2">>}],
                maps:get(
                    <<"items">>,
                    element(
                        2,
                        enterprise_directory_source_read_logic:page_tx(C, Ctx, organizations, #{})
                    )
                )
            ),
            %% 对照：清除授权窗后仍可读（映射与系统/key 生命周期不变）
            {ok, _} =
                epgsql:equery(
                    C,
                    "UPDATE enterprise_integration_org_binding"
                    " SET authorization_expires_at=NULL"
                    " WHERE system_id=902061 AND external_organization_id='ext-read-org-2'",
                    []
                ),
            ?assertMatch(
                [#{<<"external_organization_id">> := <<"ext-read-org-2">>}],
                maps:get(
                    <<"items">>,
                    element(
                        2,
                        enterprise_directory_source_read_logic:page_tx(C, Ctx, organizations, #{})
                    )
                )
            )
        end)
    after
        restore_application_env(postgre_aes_key, PreviousAesKey),
        restore_application_env(enterprise_internal_cursor_signing_key, PreviousCursorKey)
    end,
    ok.

%%%===================================================================
%%% F-4 认领 / 变更 / 转移
%%%===================================================================

f4_claim_evidence_fail_closed(Conn) ->
    in_tx(Conn, fun(C) ->
        ok = seed_system(C, 903001, <<"be17-claim-sys">>),
        {ok, Org} = bootstrap(C, 903001, <<"ext-claim">>, <<"Claim Me">>, null),
        OrgId = maps:get(<<"id">>, Org),
        ok = seed_user(C, 903101, <<"be17-claimant">>),
        %% 无 owner 标记 → fail-closed（ADR-000-14 F-4；tx 体以 abort_tx 抛出，
        %% HTTP 路径由 elib_pg:with_tx 归一为 {error, claim_evidence_required}）
        ?assertThrow(
            {abort_tx, claim_evidence_required},
            enterprise_owner_claim_logic:claim_tx(C, OrgId, 903101, #{adm_user_id => 1})
        )
    end),
    ok.

f4_claim_success_and_audit(_Conn) ->
    with_claim_tx(fun(C) ->
        ok = seed_system(C, 903201, <<"be17-claim2-sys">>),
        {ok, Org} = bootstrap(C, 903201, <<"ext-claim2">>, <<"Claim Two">>, <<"ext-owner-2">>),
        OrgId = maps:get(<<"id">>, Org),
        ok = seed_user(C, 903301, <<"be17-claimant2">>),
        ok = seed_person(C, 903201, <<"ext-owner-2">>, 903301),
        ?assertEqual({0, 0, 0, 0, 0}, template_counts(C, OrgId, 903301)),
        {ok, Claimed} =
            enterprise_owner_claim_logic:claim_tx(C, OrgId, 903301, #{adm_user_id => 42}),
        ?assertEqual({1, 1, 1, 1, 1}, template_counts(C, OrgId, 903301)),
        ?assertThrow(
            {abort_tx, already_claimed},
            enterprise_owner_claim_logic:claim_tx(C, OrgId, 903301, #{adm_user_id => 42})
        ),
        ?assertEqual({1, 1, 1, 1, 1}, template_counts(C, OrgId, 903301)),
        ?assertEqual(<<"claimed">>, maps:get(<<"owner_claim_status">>, Claimed)),
        ?assertEqual(903301, maps:get(<<"owner_id">>, Claimed)),
        {ok, _, [{1}]} =
            epgsql:equery(
                C,
                "SELECT count(*)::int FROM organization_member"
                " WHERE organization_id=$1 AND user_id=903301"
                " AND role='owner' AND status='active'",
                [OrgId]
            ),
        {ok, _, [{1}]} =
            epgsql:equery(
                C,
                "SELECT count(*)::int FROM enterprise_audit_event"
                " WHERE resource_id=$1 AND action='organization_owner_claimed'"
                " AND detail->>'adm_user_id'='42'"
                " AND detail->>'previous_owner_user_id' IS NULL"
                " AND detail->>'new_owner_user_id'='903301'"
                " AND detail->>'evidence_type'='directory_owner_marker'",
                [OrgId]
            )
    end),
    ok.

f4_claim_template_rollback(Conn) ->
    {OrgId, UserId} = seed_claim_pair(Conn, 903601, 903701, <<"template-failure">>),
    ok = sql(Conn, <<
        "ALTER TABLE channel ADD CONSTRAINT synthetic_reject_announcements"
        " CHECK (name <> 'Announcements') NOT VALID"
    >>),
    try
        ?assertMatch({error, {channel_create_failed, _}}, claim_on_pool(OrgId, UserId)),
        {ok, _, [{<<"pending_claim">>, null}]} = epgsql:equery(
            Conn, "SELECT owner_claim_status,owner_id FROM organization WHERE id=$1", [OrgId]
        ),
        ?assertEqual({0, 0, 0, 0, 0}, template_counts(Conn, OrgId, UserId))
    after
        ok = sql(Conn, <<"ALTER TABLE channel DROP CONSTRAINT synthetic_reject_announcements">>)
    end,
    {ok, _} = claim_on_pool(OrgId, UserId),
    ?assertEqual({1, 1, 1, 1, 1}, template_counts(Conn, OrgId, UserId)).

%% 两请求并发认领（AC-E1-2 并发面）：两个 worker 在 pooler 池的**不同连接**上
%% 同时跑 claim_tx（with_claim_tx → with_tx_on_pool(?MODULE)，池 init_count=2）。
%% 种子经 marker 连接 autocommit 已提交，对池连接可见——并发结果不依赖任何
%% 外层未提交事务。机理：claim_tx 先 `SELECT ... FOR UPDATE` 锁 organization 行
%% （C04 锁序：组织行先），赢者同事务完成认领+模板并提交；输者在锁上阻塞，
%% READ COMMITTED 下锁释放后**重读**到已提交的 claimed 状态 → 状态复查命中
%% already_claimed，模板零写入。结果恰为 1 个 {ok, _} + 1 个 {error,
%% already_claimed}，模板各恰一份。
f4_claim_concurrent(Conn) ->
    {OrgId, UserId} = seed_claim_pair(Conn, 903801, 903901, <<"concurrent-template">>),
    Parent = self(),
    Workers = [
        spawn_monitor(fun() ->
            receive
                claim ->
                    Parent ! {self(), claim_on_pool(OrgId, UserId)}
            end
        end)
     || _ <- [1, 2]
    ],
    [Pid ! claim || {Pid, _} <- Workers],
    Results = [claim_worker_result(Pid, Ref) || {Pid, Ref} <- Workers],
    ?assertEqual(1, length([ok || {ok, _} <- Results])),
    ?assertEqual(1, length([ok || {error, already_claimed} <- Results])),
    ?assertEqual({1, 1, 1, 1, 1}, template_counts(Conn, OrgId, UserId)).

claim_on_pool(OrgId, UserId) ->
    with_claim_tx(fun(C) ->
        enterprise_owner_claim_logic:claim_tx(C, OrgId, UserId, #{adm_user_id => 42})
    end).

claim_worker_result(Pid, Ref) ->
    receive
        {Pid, Result} ->
            erlang:demonitor(Ref, [flush]),
            Result;
        {'DOWN', Ref, process, Pid, Reason} ->
            error({claim_worker_failed, Reason})
    after 30000 ->
        error(claim_worker_timeout)
    end.

%% AC-E1-2 重同步幂等（INT-43）：认领成功后**再次执行真实目录同步逻辑**
%% （enterprise_directory_sync_logic:sync_tx，只调用不改动）——默认关系、
%% Owner 成员、General、Announcements 仍各一份，不产生第二个默认工作区。
%% 另钉 INT-43 前半：首次同步（Strategy-A bootstrap）只落 pending_claim 组织，
%% 不建任何工作区资源（读路径懒创建已被 C05 禁止）。
f4_resync_keeps_single_template(Conn) ->
    PreviousAesKey = application:get_env(imboy, postgre_aes_key),
    try
        %% access key 私密列需 master key 加密（与 f3 只读用例同一夹具纪律）
        application:set_env(imboy, postgre_aes_key, crypto:strong_rand_bytes(32)),
        {OrgId, UserId} = seed_claim_pair(Conn, 904001, 904101, <<"resync-template">>),
        %% 首次同步后：pending_claim + 模板零行（INT-43 同步瞬间不建）
        ?assertEqual({0, 0, 0, 0, 0}, template_counts(Conn, OrgId, UserId)),
        {ok, _, [{<<"pending_claim">>, null}]} = epgsql:equery(
            Conn, "SELECT owner_claim_status,owner_id FROM organization WHERE id=$1", [OrgId]
        ),
        {ok, _} = claim_on_pool(OrgId, UserId),
        ?assertEqual({1, 1, 1, 1, 1}, template_counts(Conn, OrgId, UserId)),
        %% 重同步：同一 source 版本推进（1 → 2），integration_system ctx。
        {ok, Cred} = one_access_key(Conn, 904001),
        SyncCtx = #{
            source_kind => integration_system,
            source_id => 904001,
            credential_id => maps:get(<<"id">>, Cred),
            authentication => hmac,
            external_organization_id => <<"resync-template">>,
            organization_id => OrgId
        },
        SyncBody = #{
            <<"organization">> => #{
                <<"external_id">> => <<"resync-template">>,
                <<"name">> => <<"resync-template">>,
                <<"version">> => 2
            },
            <<"departments">> => [],
            <<"persons">> => []
        },
        ?assertMatch(
            {ok, applied, _},
            with_claim_tx(fun(C) ->
                enterprise_directory_sync_logic:sync_tx(C, SyncCtx, <<"resync-2">>, SyncBody)
            end)
        ),
        {ok, _, [{2}]} = epgsql:equery(
            Conn,
            "SELECT source_version::int FROM enterprise_directory_organization_source"
            " WHERE source_kind='integration_system' AND source_id=904001"
            " AND external_organization_id='resync-template'",
            []
        ),
        ?assertEqual({1, 1, 1, 1, 1}, template_counts(Conn, OrgId, UserId))
    after
        restore_application_env(postgre_aes_key, PreviousAesKey)
    end,
    ok.

%% 重同步 admit 要求 credential 活体（lock_live_credential_tx FOR SHARE）。
one_access_key(Conn, SystemId) ->
    enterprise_integration_access_key_repo:create_tx(
        Conn,
        SystemId,
        <<"ibs_", (integer_to_binary(SystemId))/binary>>,
        <<"synthetic-resync-signing-secret">>,
        undefined,
        null
    ).

seed_claim_pair(Conn, SystemId, UserId, Key) ->
    ok = seed_system(Conn, SystemId, Key),
    {ok, Org} = bootstrap(Conn, SystemId, Key, Key, <<"claimant">>),
    ok = seed_user(Conn, UserId, Key),
    ok = seed_person(Conn, SystemId, <<"claimant">>, UserId),
    {maps:get(<<"id">>, Org), UserId}.

template_counts(Conn, OrgId, UserId) ->
    {ok, _, [Counts]} = epgsql:equery(
        Conn,
        ~s"""
        WITH ws AS (SELECT id FROM workspace WHERE organization_id=$1)
        SELECT (SELECT COUNT(*) FROM ws),
               (SELECT COUNT(*) FROM organization_default_workspace d JOIN ws ON ws.id=d.workspace_id
                WHERE d.organization_id=$1),
               (SELECT COUNT(*) FROM workspace_member m JOIN ws ON ws.id=m.workspace_id
                WHERE m.user_id=$2 AND m.role='owner' AND m.status='active'),
               (SELECT COUNT(*) FROM "group" g JOIN ws ON ws.id=g.workspace_id
                WHERE g.scope='workspace' AND g.title='General' AND g.owner_uid=$2),
               (SELECT COUNT(*) FROM channel c JOIN ws ON ws.id=c.workspace_id
                WHERE c.scope='workspace' AND c.name='Announcements' AND c.creator_uid=$2)
        """,
        [OrgId, UserId]
    ),
    Counts.

f4_change_and_transfer(_Conn) ->
    with_claim_tx(fun(C) ->
        ok = seed_system(C, 903401, <<"be17-change-sys">>),
        {ok, Org} = bootstrap(C, 903401, <<"ext-change">>, <<"Change Co">>, null),
        OrgId = maps:get(<<"id">>, Org),
        ok = seed_user(C, 903501, <<"be17-owner-a">>),
        ok = seed_user(C, 903502, <<"be17-owner-b">>),
        ok = seed_user(C, 903503, <<"be17-owner-c">>),
        %% 先补证据（标记+person 映射）再 claim
        ok = sql(
            C,
            <<
                "UPDATE enterprise_directory_organization_source"
                " SET owner_external_user_id='ext-owner-a'"
                " WHERE source_kind='integration_system' AND source_id=903401"
                " AND external_organization_id='ext-change'"
            >>
        ),
        ok = seed_person(C, 903401, <<"ext-owner-a">>, 903501),
        {ok, _} = enterprise_owner_claim_logic:claim_tx(C, OrgId, 903501, #{adm_user_id => 1}),
        %% change：admin 显式改派（evidence_type=admin_assignment）
        {ok, Changed} =
            enterprise_owner_claim_logic:change_tx(C, OrgId, 903502, #{
                adm_user_id => 7, reason => <<"change test">>
            }),
        ?assertEqual(903502, maps:get(<<"owner_id">>, Changed)),
        {ok, _, [{<<"admin">>}]} =
            epgsql:equery(
                C,
                "SELECT role FROM organization_member"
                " WHERE organization_id=$1 AND user_id=903501 AND status='active'",
                [OrgId]
            ),
        {ok, _, [{1}]} =
            epgsql:equery(
                C,
                "SELECT count(*)::int FROM enterprise_audit_event"
                " WHERE resource_id=$1 AND action='organization_owner_changed'"
                " AND detail->>'previous_owner_user_id'='903501'"
                " AND detail->>'new_owner_user_id'='903502'"
                " AND detail->>'evidence_type'='admin_assignment'"
                " AND detail->>'reason'='change test'",
                [OrgId]
            ),
        %% transfer：目标必须是 active member，否则拒绝（tx 体以 abort_tx 抛出）
        ?assertThrow(
            {abort_tx, not_found},
            enterprise_owner_claim_logic:transfer_tx(C, OrgId, 903503, #{adm_user_id => 7})
        ),
        write_ok(
            epgsql:equery(
                C,
                "INSERT INTO organization_member(organization_id,user_id,role,status)"
                " VALUES ($1,903503,'member','active')",
                [OrgId]
            )
        ),
        {ok, Transferred} =
            enterprise_owner_claim_logic:transfer_tx(C, OrgId, 903503, #{
                adm_user_id => 7, reason => <<"transfer test">>
            }),
        ?assertEqual(903503, maps:get(<<"owner_id">>, Transferred)),
        {ok, _, [{1}]} =
            epgsql:equery(
                C,
                "SELECT count(*)::int FROM enterprise_audit_event"
                " WHERE resource_id=$1 AND action='organization_owner_transferred'"
                " AND detail->>'evidence_type'='member_transfer'"
                " AND detail->>'reason'='transfer test'",
                [OrgId]
            )
    end),
    ok.

%%%===================================================================
%%% ENT48H-RUN1 T03 组合面：认领建模板（T01）+ 普通成员首次进入
%%%（organization_first_entry_app:ensure_default_member_tx）
%%%===================================================================

%% 认领同事务建默认工作区模板后，普通成员（上游已投影为 organization_member
%% active）首次进入恰补一行 workspace_member{role=member,status=active}；
%% 模板五产物（ws/默认关系/owner 成员/General/Announcements）前后不增不减。
t03_claim_template_then_member_first_entry(Conn) ->
    {OrgId, OwnerUid} = seed_claim_pair(Conn, 905001, 905101, <<"t03-combo">>),
    {ok, _} = claim_on_pool(OrgId, OwnerUid),
    ?assertEqual({1, 1, 1, 1, 1}, template_counts(Conn, OrgId, OwnerUid)),
    {ok, _, [{WsId}]} =
        epgsql:equery(
            Conn,
            "SELECT workspace_id FROM organization_default_workspace WHERE organization_id=$1",
            [OrgId]
        ),
    MemberUid = 905201,
    ok = seed_user(Conn, MemberUid, <<"t03-combo-member">>),
    %% 进入前：该成员在模板工作区零成员行
    ?assertEqual(0, t03_ws_member_count(Conn, OrgId, MemberUid)),
    in_tx(Conn, fun(C) ->
        %% 上游语义模拟：同步/邀请链已把该成员写成 organization_member active
        write_ok(
            epgsql:equery(
                C,
                "INSERT INTO organization_member(organization_id,user_id,role,status)"
                " VALUES ($1,$2,'member','active')",
                [OrgId, MemberUid]
            )
        ),
        ok = organization_first_entry_app:ensure_default_member_tx(C, OrgId, MemberUid),
        %% 模板五产物不增不减；新成员恰一行 member/active
        ?assertEqual({1, 1, 1, 1, 1}, template_counts(C, OrgId, OwnerUid)),
        ?assertEqual(1, t03_ws_member_count(C, OrgId, MemberUid)),
        {ok, _, [{1}]} =
            epgsql:equery(
                C,
                "SELECT count(*)::int FROM workspace_member"
                " WHERE workspace_id=$1 AND user_id=$2 AND role='member' AND status='active'",
                [WsId, MemberUid]
            )
    end),
    ok.

t03_ws_member_count(Conn, OrgId, Uid) ->
    {ok, _, [{Count}]} =
        epgsql:equery(
            Conn,
            "SELECT count(*)::int FROM workspace_member m"
            " JOIN workspace w ON w.id=m.workspace_id"
            " WHERE w.organization_id=$1 AND m.user_id=$2",
            [OrgId, Uid]
        ),
    Count.

%%%===================================================================
%%% F-4 纯验证（无 PG）：owner 标记可选键与引用校验
%%%===================================================================

validate_owner_marker_shape() ->
    Body = fun(OrgKeys) ->
        #{
            <<"organization">> => maps:from_list(OrgKeys),
            <<"departments">> => [],
            <<"persons">> => [
                #{
                    <<"external_user_id">> => <<"p-1">>,
                    <<"display_name">> => <<"P">>,
                    <<"source_status">> => <<"active">>,
                    <<"source_version">> => 1,
                    <<"membership">> => #{
                        <<"version">> => 1,
                        <<"status">> => <<"active">>,
                        <<"department_external_ids">> => []
                    }
                }
            ]
        }
    end,
    Ok = Body([
        {<<"external_id">>, <<"e1">>},
        {<<"name">>, <<"N">>},
        {<<"version">>, 1},
        {<<"owner_external_user_id">>, <<"p-1">>}
    ]),
    ?assertEqual(ok, ?SYNC_LOGIC:validate(Ok)),
    %% 标记引用不在 payload persons 中 → invalid_request（fail-closed）
    BadRef = Body([
        {<<"external_id">>, <<"e1">>},
        {<<"name">>, <<"N">>},
        {<<"version">>, 1},
        {<<"owner_external_user_id">>, <<"nobody">>}
    ]),
    ?assertEqual({error, invalid_request}, ?SYNC_LOGIC:validate(BadRef)),
    %% 请求体携带未知 owner 类字段 → 键集封闭 invalid_request（F-5）
    Unknown = Body([
        {<<"external_id">>, <<"e1">>},
        {<<"name">>, <<"N">>},
        {<<"version">>, 1},
        {<<"owner_user_id">>, 123}
    ]),
    ?assertEqual({error, invalid_request}, ?SYNC_LOGIC:validate(Unknown)),
    ok.

%%%===================================================================
%%% Helpers
%%%===================================================================

in_tx(Conn, Fun) ->
    ok = sql(Conn, <<"BEGIN">>),
    try Fun(Conn) of
        Result ->
            ok = sql(Conn, <<"ROLLBACK">>),
            Result
    catch
        Class:Reason:Stack ->
            ok = sql(Conn, <<"ROLLBACK">>),
            erlang:raise(Class, Reason, Stack)
    end.

sql(Conn, Sql) ->
    write_ok(epgsql:equery(Conn, Sql, [])).

write_ok({ok, _}) -> ok;
write_ok({ok, _, _}) -> ok;
write_ok({error, _} = Err) -> erlang:throw({abort_tx, Err}).

constraint_present(Conn, Name) ->
    {ok, _, Rows} =
        epgsql:equery(
            Conn,
            "SELECT 1 FROM pg_constraint WHERE conname=$1"
            " AND conrelid='organization'::regclass",
            [Name]
        ),
    Rows =/= [].

function_present(Conn, Name) ->
    {ok, _, Rows} =
        epgsql:equery(
            Conn,
            "SELECT 1 FROM pg_proc p JOIN pg_namespace n ON n.oid=p.pronamespace"
            " WHERE p.proname=$1 AND n.nspname='public'",
            [Name]
        ),
    Rows =/= [].

trigger_present(Conn, Name) ->
    {ok, _, Rows} =
        epgsql:equery(
            Conn,
            "SELECT 1 FROM pg_trigger WHERE tgname=$1 AND NOT tgisinternal"
            " AND (tgrelid='organization'::regclass"
            " OR tgrelid='organization_member'::regclass)",
            [Name]
        ),
    Rows =/= [].

seed_system(Conn, Id, Name) ->
    write_ok(
        epgsql:equery(
            Conn,
            "INSERT INTO enterprise_integration_system (id,name,display_name,status)"
            " VALUES ($1,$2,$3,'active') ON CONFLICT (name) DO NOTHING",
            [Id, Name, Name]
        )
    ),
    ok.

seed_user(Conn, Id, Account) ->
    write_ok(
        epgsql:equery(
            Conn,
            "INSERT INTO \"user\"(id,password,account,reg_ip,reg_cosv)"
            " VALUES ($1,'synthetic',$2,'127.0.0.1','synthetic')"
            " ON CONFLICT DO NOTHING",
            [Id, Account]
        )
    ),
    ok.

seed_non_human_user(Conn, Id, Account) ->
    write_ok(
        epgsql:equery(
            Conn,
            "INSERT INTO \"user\"(id,password,account,reg_ip,reg_cosv,account_type)"
            " VALUES ($1,'synthetic',$2,'127.0.0.1','synthetic',1)"
            " ON CONFLICT DO NOTHING",
            [Id, Account]
        )
    ),
    ok.

seed_person(Conn, SysId, ExternalId, UserId) ->
    write_ok(
        epgsql:equery(
            Conn,
            "INSERT INTO enterprise_source_person"
            " (integration_system_id,external_user_id,user_id,status)"
            " VALUES ($1,$2,$3,'active') ON CONFLICT DO NOTHING",
            [SysId, ExternalId, UserId]
        )
    ),
    ok.

bootstrap(Conn, SysId, ExternalId, Name, Marker) ->
    enterprise_directory_source_repo:integration_bootstrap_tx(
        Conn, sys_ctx(SysId), spec(ExternalId, Name, Marker), ExternalId
    ).

spec(ExternalId, Name, null) ->
    #{<<"external_id">> => ExternalId, <<"name">> => Name, <<"version">> => 1};
spec(ExternalId, Name, Marker) ->
    (spec(ExternalId, Name, null))#{<<"owner_external_user_id">> => Marker}.

gi27_invalid_filters_test() ->
    ?assertEqual(
        {error, invalid_filter},
        enterprise_owner_claim_logic:list_organizations(1, 10, <<"archived">>, <<>>)
    ),
    ?assertEqual(
        {error, invalid_filter},
        enterprise_owner_claim_logic:list_organizations(99999999999999999999, 10, <<>>, <<>>)
    ).

gi27_claim_list(Conn) ->
    in_tx(Conn, fun(C) ->
        ok = seed_system(C, 903901, <<"gi27-source">>),
        ok = seed_system(C, 903902, <<"gi27-other">>),
        {ok, #{<<"id">> := Id}} = bootstrap(C, 903901, <<"gi27">>, <<"GI27 Unique">>, <<"ext-27">>),
        ok = seed_user(C, 903903, <<"gi27-owner">>),
        ok = seed_person(C, 903902, <<"ext-27">>, 903903),
        List = fun(Page, Status, Q) ->
            {ok, Result} = enterprise_owner_claim_repo:list_page_tx(C, Page, 1, Status, Q),
            Result
        end,
        %% 同 external_user_id 属于不同来源时不能串用。
        ?assertMatch(
            #{
                <<"items">> := [
                    #{
                        <<"id">> := Id,
                        <<"owner_id">> := null,
                        <<"directory_owner_marker">> := null
                    }
                ],
                <<"total">> := 1
            },
            List(1, <<"pending_claim">>, <<"gi27 unique">>)
        ),
        ?assertMatch(
            #{<<"items">> := [], <<"total">> := 1, <<"page">> := 2, <<"size">> := 1},
            List(2, <<>>, integer_to_binary(Id))
        ),
        ?assertMatch(
            #{<<"items">> := [], <<"total">> := 0},
            List(1, <<"claimed">>, integer_to_binary(Id))
        ),
        ok = seed_user(C, 903904, <<"gi27-valid">>),
        ok = seed_person(C, 903901, <<"ext-27">>, 903904),
        ?assertMatch(
            #{
                <<"items">> := [
                    #{
                        <<"directory_owner_marker">> :=
                            #{
                                <<"source_system_id">> := <<"903901">>,
                                <<"claimant_user_id">> := 903904,
                                <<"external_user_id">> := <<"ext-27">>
                            }
                    }
                ]
            },
            List(1, <<>>, integer_to_binary(Id))
        )
    end),
    ok.

admin_reason_required_test() ->
    Input = #{claimant_user_id => 903502, operator => #{adm_user_id => 7}},
    [
        ?assertEqual(
            {error, invalid_reason},
            enterprise_owner_claim_logic:admin_action(Action, 1, Input, Value)
        )
     || Action <- [change, transfer],
        Value <- [undefined, null, 1, <<>>, <<"  ">>, binary:copy(<<"字"/utf8>>, 513)]
    ].
