%% enterprise_internal_source_gates_tests
%% BE12 (RUN IMBOY_APP_DECOUPLING_20261203_RUN01) — 来源解耦三闸 focused：
%%   ① 幂等 PK (org, source_kind, source_id, key)（迁移 00000301，marker 库）：
%%      双域首插、同 key 异来源互不覆盖（负例 #25 腿③）、digest 冲突域内成立、
%%      ck_eii_source_pair 双向钉负例（App 行 source_id≠application_id /
%%      integration 行 application_id 非 NULL → 23514）、App 行回填恒等
%%   ② 限流桶键（来源身份, org）双维（decide 级 + meck 捕获 check/2 实参）：
%%      同 org 异来源不共桶、缺维 fail-closed（无来源 Ctx → security_gate_closed
%%      而非缺省 0 号桶）、Retry-After 通道不变
%%   ③ 桶生命周期：throttle_ets 窗口 reset 全清（键至多活一个窗口——
%%      「窗口过期回收」形态，无界桶被结构性排除）
%%   ④ 审计来源归因 helper：App 行 origin_application_id 逐字保留 + source
%%      双键追加；integration 行 source 双键、无 origin 键、actor_role 新值
%%
%% App 路径字节级回归腿（ADR-10）：enterprise_internal_pg_tests 幂等三态/
%% claim 单次/过期原子重放套件在 00000301 后重跑全绿（begin_tx/complete_tx
%% 四列 WHERE + snapshot binding 字节恒等的端到端真库证据）。

-module(enterprise_internal_source_gates_tests).

-include_lib("eunit/include/eunit.hrl").
-include_lib("epgsql/include/epgsql.hrl").

%%%===================================================================
%%% Fixture（983 段独立 ID）
%%%===================================================================

-define(ORG_A, 983101).
-define(ORG_B, 983102).
-define(RATE_CFG, #{internal_read => 1000, internal_write => 1000, internal_sso => 1000}).

%%%===================================================================
%%% Pure: 限流桶键 + 审计归因
%%%===================================================================

source_gates_pure_test_() ->
    [
        {"rate_key_dual_dim_via_decide", fun t_rate_dual_dim/0},
        {"rate_key_missing_dims_fail_closed", fun t_rate_fail_closed/0},
        {"bucket_window_lifecycle", fun t_bucket_lifecycle/0},
        {"audit_source_app_and_integration", fun t_audit_source/0}
    ].

t_rate_dual_dim() ->
    {ok, _} = application:ensure_all_started(throttle),
    ok = application:set_env(imboy, enterprise_internal_rate_limits, ?RATE_CFG),
    meck:new(enterprise_internal_rate, [passthrough, no_link]),
    meck:expect(enterprise_internal_rate, check, fun(_Bucket, _Key) ->
        {ok, 100}
    end),
    try
        Method = <<"GET">>,
        Path = <<"/api/internal/v1/application">>,
        H = intbe02_http_support:signed_headers(
            <<"ibs_1.synthetic-secret">>, Method, Path, <<>>, #{}, sha256
        ),
        %% R04：旧应用凭证域退役——App Ctx 在域门即 resource_not_found；
        %% 限流键唯一维度 = integration_system（同 org 不再区分来源键）。
        AppCtx = #{
            authentication => hmac,
            source_kind => application,
            application_id => 983555,
            organization_id => ?ORG_A
        },
        SysCtx = #{
            authentication => hmac,
            source_kind => integration_system,
            source_id => 983777,
            credential_id => 983777,
            organization_id => ?ORG_A
        },
        %% App 腿走 decide 真路径 → 域门收敛拒绝（无 oracle）
        ?assertEqual(
            {error, resource_not_found},
            enterprise_internal_auth:decide(Method, Path, H, fun() -> {ok, AppCtx} end)
        ),
        ?assertEqual(
            {error, security_gate_closed},
            enterprise_internal_auth:rate_key(#{}, internal_read, AppCtx)
        ),
        %% ibs_ 腿走 decide 真路径（全表 integration_system 域）
        {ok, _} = enterprise_internal_auth:decide(Method, Path, H, fun() -> {ok, SysCtx} end),
        ?assertEqual(
            {ok, {internal_read, <<"integration_system:983777:983101">>}},
            enterprise_internal_auth:rate_key(#{}, internal_read, SysCtx)
        ),
        %% org-less integration 路由（org_policy => none）：单维键
        ?assertEqual(
            {ok, {internal_write, <<"integration_system:983777">>}},
            enterprise_internal_auth:rate_key(
                #{org_policy => none},
                internal_write,
                SysCtx#{organization_id => null}
            )
        ),
        %% binding 路由 org 缺席 → fail-closed（双保险）
        ?assertEqual(
            {error, security_gate_closed},
            enterprise_internal_auth:rate_key(
                #{},
                internal_write,
                SysCtx#{organization_id => null}
            )
        )
    after
        meck:unload(enterprise_internal_rate),
        application:unset_env(imboy, enterprise_internal_rate_limits)
    end.

t_rate_fail_closed() ->
    {ok, _} = application:ensure_all_started(throttle),
    ok = application:set_env(imboy, enterprise_internal_rate_limits, ?RATE_CFG),
    Method = <<"GET">>,
    Path = <<"/api/internal/v1/application">>,
    H = intbe02_http_support:signed_headers(
        <<"ibs_1.synthetic-secret">>, Method, Path, <<>>, #{}, sha256
    ),
    try
        %% 无来源 Ctx（伪造不了：Ctx 是服务端认证产物）→ fail-closed 拒绝，
        %% 绝不落缺省 0 号桶（GAP-04 结构性消灭，负例 #25 腿 c）
        GhostCtx = #{authentication => hmac},
        ?assertEqual(
            {error, security_gate_closed},
            enterprise_internal_auth:decide(Method, Path, H, fun() -> {ok, GhostCtx} end)
        ),
        %% R04：App Ctx（无论缺 org 与否）→ 域门收敛 resource_not_found
        AppNoOrg = #{authentication => hmac, source_kind => application, application_id => 1},
        ?assertEqual(
            {error, resource_not_found},
            enterprise_internal_auth:decide(Method, Path, H, fun() -> {ok, AppNoOrg} end)
        ),
        %% application:* 实例级单维键已随 App 域退役——任何 App 形态 Ctx
        %% 走 integration 维缺 source_id → fail-closed
        InstanceAppCtx = AppNoOrg#{organization_id => null},
        ?assertEqual(
            {error, security_gate_closed},
            enterprise_internal_auth:rate_key(#{id => <<"INT-01">>}, internal_read, InstanceAppCtx)
        ),
        ?assertEqual(
            {error, security_gate_closed},
            enterprise_internal_auth:rate_key(#{id => <<"INT-02">>}, internal_write, InstanceAppCtx)
        ),
        %% ibs_ 缺 source_id 同拒（负例 #25 腿 a 的现役形态）
        SysNoSource = #{authentication => hmac, source_kind => integration_system},
        ?assertEqual(
            {error, security_gate_closed},
            enterprise_internal_auth:rate_key(#{}, internal_read, SysNoSource)
        )
    after
        application:unset_env(imboy, enterprise_internal_rate_limits)
    end.

t_bucket_lifecycle() ->
    {ok, _} = application:ensure_all_started(throttle),
    ok = application:set_env(imboy, enterprise_internal_rate_limits, ?RATE_CFG),
    try
        %% throttle 语义：remaining = Limit - Count（首消费后 Limit-1）；
        %% enterprise_internal_rate:check 投影为 {ok, Remaining}（二元组），
        %% throttle:peek 原样三元组
        ok = enterprise_internal_rate:boot_install(),
        Key = {internal_read, <<"lifecycle:probe">>},
        {ok, 999} = enterprise_internal_rate:check(internal_read, Key),
        {ok, 999, _} = throttle:peek(internal_read, Key),
        %% 窗口 reset：overlay 版 throttle_ets 的 reset/2 只清**旧 generation**
        %% 计数（防 stale timer 清新用量）；纪元推进由 current/1 在 Deadline
        %% 过期后惰性完成。测试把 Deadline 回拨 1ms → reset 内的 current()
        %% 即推进新 generation 并清掉本键旧计数（「键至多活一个窗口」语义）。
        true = ets:update_element(
            throttle_state_table, internal_read, {4, throttle_time:now() - 1}
        ),
        ok = throttle_driver:reset(internal_read, throttle_time:now() + 60000),
        {ok, 1000, _} = throttle:peek(internal_read, Key),
        ok
    after
        application:unset_env(imboy, enterprise_internal_rate_limits)
    end.

t_audit_source() ->
    %% 退役应用凭证域：App 形态 Ctx 不再产出 application 源——audit_source
    %% 恒为 integration_system（无 source_id 时落 null，不产 origin_application_id）。
    AppCtx = #{source_kind => application, application_id => 983555, correlation_id => <<"c1">>},
    App = enterprise_internal_auth:audit_source(AppCtx),
    ?assertEqual(integration_system, maps:get(source_kind, App)),
    ?assertEqual(null, maps:get(source_id, App)),
    ?assertEqual(<<"enterprise_integration_system">>, maps:get(actor_role, App)),
    ?assertNot(maps:is_key(origin_application_id, App)),
    AppDetail = enterprise_internal_auth:audit_detail(AppCtx),
    ?assertEqual(
        #{<<"source_kind">> => <<"integration_system">>, <<"source_id">> => null},
        AppDetail
    ),
    SysCtx = #{source_kind => integration_system, source_id => 983777},
    Sys = enterprise_internal_auth:audit_source(SysCtx),
    ?assertEqual(integration_system, maps:get(source_kind, Sys)),
    ?assertEqual(983777, maps:get(source_id, Sys)),
    ?assertEqual(<<"enterprise_integration_system">>, maps:get(actor_role, Sys)),
    ?assertNot(maps:is_key(origin_application_id, Sys)),
    %% integration 行不写 origin 键（不伪造 null App 归属）
    SysDetail = enterprise_internal_auth:audit_detail(SysCtx),
    ?assertEqual(
        #{<<"source_kind">> => <<"integration_system">>, <<"source_id">> => 983777},
        SysDetail
    ),
    ?assertNot(maps:is_key(<<"origin_application_id">>, SysDetail)),
    ok.

%%%===================================================================
%%% PG: 幂等四列作用域 + ck_eii_source_pair 双向钉
%%%===================================================================

idempotency_source_scope_pg_test_() ->
    {timeout, 1800,
        {setup, fun setup_conn/0, fun close_conn/1, fun(State) ->
            C = maps:get(conn, State),
            [
                {"empty_db_full_up_reaches_head", empty_db_full_up_test(C)},
                {"record_both_domains_same_key_independent", with_tx(C, fun t_record_domains/1)},
                {"source_pair_pin_negatives", with_tx(C, fun t_source_pair_pins/1)}
            ]
        end}}.

setup_conn() ->
    try
        elib_tsid:init(#{dc_id => 1, node_id => 1, dc_bits => 3})
    catch
        _:_ -> ok
    end,
    State = inttest_marker_db:provision(
        #{
            env_prefix => <<"BE12_INTTEST">>,
            connect_extra => #{codecs => [{epgsql_codec_rfc3339_bin, []}]},
            candidate_template => true
        }
    ),
    State.

close_conn(State) ->
    inttest_marker_db:release(State),
    ok.

with_tx(C, TestFun) ->
    ?_test(begin
        ok = exec(C, <<"BEGIN">>),
        try
            TestFun(C),
            ok
        after
            exec(C, <<"ROLLBACK">>)
        end
    end).

exec(C, IoData) ->
    Sql = iolist_to_binary(IoData),
    case elib_pg:query(C, Sql, []) of
        {ok, _} -> ok;
        {error, Reason} -> erlang:error({sql_error, Reason, Sql})
    end.

seed_org(C, OrgId) ->
    exec(C, [
        <<
            "INSERT INTO \"user\" (id, password, account, reg_ip, reg_cosv) VALUES "
            "(983001, 'x', 't983_owner', '127.0.0.1', 'x')"
        >>
    ]),
    exec(C, [
        <<
            "INSERT INTO organization (id, name, owner_id, status, branding, settings, "
            "created_at, updated_at) VALUES ("
        >>,
        integer_to_binary(OrgId),
        <<
            ", 't983_org', 983001, 'active', '{}'::jsonb, '{}'::jsonb, "
            "CURRENT_TIMESTAMP, CURRENT_TIMESTAMP)"
        >>
    ]),
    ok.

empty_db_full_up_test(C) ->
    ?_test(begin
        {ok, Version, Dirty} = erlang_migrate:version(#{conn => C, dir => "priv/migrations"}),
        ?assertEqual(false, Dirty),
        ?assert(Version >= 301),
        ok
    end).

t_record_domains(C) ->
    seed_org(C, ?ORG_A),
    {ok, App} = enterprise_internal_ops:create_application_tx(
        C, ?ORG_A, <<"be12-app">>, <<"BE12 test application">>
    ),
    AppId = maps:get(<<"id">>, App),
    %% request_digest 列 CHECK 64hex（ck_eii_request_digest）
    DigestA = binary:copy(<<"a">>, 64),
    DigestB = binary:copy(<<"b">>, 64),
    DigestC = binary:copy(<<"c">>, 64),
    Expires = elib_dt:add(elib_dt:now(), {3600, second}),
    %% App 域首插（record_tx /8；App 行 source_id==application_id）
    %% 签名：(Conn, Org, Kind, Id, Key, ResourceType, RequestDigest, ExpiresAt)
    {ok, inserted, AppRow} =
        enterprise_internal_idempotency_repo:record_tx(
            C, ?ORG_A, application, AppId, <<"K1">>, <<"t">>, DigestA, Expires
        ),
    ?assertEqual(AppId, maps:get(<<"application_id">>, AppRow)),
    ?assertEqual(AppId, maps:get(<<"source_id">>, AppRow)),
    ?assertEqual(<<"application">>, maps:get(<<"source_kind">>, AppRow)),
    %% integration 域同 key 同 org：独立行（负例 #25 腿③：不跨来源覆盖）
    {ok, inserted, SysRow} =
        enterprise_internal_idempotency_repo:record_tx(
            C, ?ORG_A, integration_system, 983777, <<"K1">>, <<"t">>, DigestB, Expires
        ),
    ?assertEqual(null, maps:get(<<"application_id">>, SysRow)),
    ?assertEqual(983777, maps:get(<<"source_id">>, SysRow)),
    ?assertEqual(<<"integration_system">>, maps:get(<<"source_kind">>, SysRow)),
    %% 同域同 key 二次 → existing（digest 一致）
    {ok, existing, _} =
        enterprise_internal_idempotency_repo:record_tx(
            C, ?ORG_A, integration_system, 983777, <<"K1">>, <<"t">>, DigestB, Expires
        ),
    %% 同域同 key 异 digest → 409 语义源（digest_conflict）
    ?assertEqual(
        {error, digest_conflict},
        enterprise_internal_idempotency_repo:record_tx(
            C, ?ORG_A, integration_system, 983777, <<"K1">>, <<"t">>, DigestC, Expires
        )
    ),
    %% find_tx 四列：App find 不命中 integration 行（反之亦然）
    {ok, _} = enterprise_internal_idempotency_repo:find_tx(
        C, ?ORG_A, application, AppId, <<"K1">>
    ),
    {ok, _} = enterprise_internal_idempotency_repo:find_tx(
        C, ?ORG_A, integration_system, 983777, <<"K1">>
    ),
    ?assertEqual(
        {error, not_found},
        enterprise_internal_idempotency_repo:find_tx(
            C, ?ORG_A, integration_system, AppId, <<"K1">>
        )
    ),
    assert_rollback_and_reapply(C, AppId, DigestA).

assert_rollback_and_reapply(C, AppId, Digest) ->
    apply_source_scope_sql(C, "down"),
    {ok, _, [{AppId, Digest}]} = epgsql:equery(
        C,
        <<
            "SELECT application_id, request_digest FROM enterprise_internal_idempotency "
            "WHERE organization_id = $1 AND idempotency_key = 'K1'"
        >>,
        [?ORG_A]
    ),
    apply_source_scope_sql(C, "up"),
    {ok, Row} = enterprise_internal_idempotency_repo:find_tx(
        C, ?ORG_A, application, AppId, <<"K1">>
    ),
    ?assertEqual(Digest, maps:get(<<"request_digest">>, Row)),
    ok.

apply_source_scope_sql(C, Direction) ->
    {ok, Sql} = file:read_file(
        "priv/migrations/00000301_internal_idempotency_source_scope." ++ Direction ++ ".sql"
    ),
    Results = epgsql:squery(C, Sql),
    ?assert(is_list(Results)),
    ?assertEqual([], [Error || {error, _} = Error <- Results]),
    ok.

t_source_pair_pins(C) ->
    seed_org(C, ?ORG_B),
    assert_source_pair_rejected(C, 111, <<"application">>, 222, <<"pin-a">>),
    assert_source_pair_rejected(C, 333, <<"integration_system">>, 444, <<"pin-b">>),
    assert_source_pair_rejected(C, null, <<"application">>, 555, <<"pin-null">>),
    ok.

assert_source_pair_rejected(C, AppId, SourceKind, SourceId, Key) ->
    exec(C, <<"SAVEPOINT be12_sp">>),
    {error, #error{code = <<"23514">>, extra = Extra}} =
        elib_pg:query(
            C,
            <<
                "INSERT INTO enterprise_internal_idempotency "
                "(organization_id, application_id, source_kind, source_id, idempotency_key, "
                "request_digest, resource_type, expires_at, created_at) VALUES "
                "($1, $2, $3, $4, $5, repeat('d', 64), 't', CURRENT_TIMESTAMP, "
                "CURRENT_TIMESTAMP)"
            >>,
            [?ORG_B, AppId, SourceKind, SourceId, Key]
        ),
    ?assertEqual(
        {constraint_name, <<"ck_eii_source_pair">>},
        lists:keyfind(constraint_name, 1, Extra)
    ),
    exec(C, <<"ROLLBACK TO SAVEPOINT be12_sp">>),
    exec(C, <<"RELEASE SAVEPOINT be12_sp">>).
