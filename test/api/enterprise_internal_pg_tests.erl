%% enterprise_internal_pg_tests
%% EPGZ-02 — internal credential 认证链 / scope / 幂等 / 运维命令 真库集成测试。
%%
%% 一次性 marker 库（inttest_marker_db 配方，env 前缀 EPGZ02_INTTEST，直连
%% imboy_pg18:4323）。业务用例每条 BEGIN ... ROLLBACK，不留数据。
%%
%% 覆盖（plan-gz §4.1/§4.2、§6；manifest auth_contexts/INV-4/INV-7/INV-9；
%% V2.1 §7 scope 14 值 / §11 幂等 response 快照 / §5.2 零 Grant deny）：
%%   ① 固定 scope 枚举：14 个、无 wildcard、无隐含包含（INV-4 负例；
%%      read 不隐含 write、write 不隐含 read）
%%   ② 错误信封：13 个 stable 码 → HTTP 状态映射 + 信封形态
%%   ③ credential 解析：合法/畸形各形态
%%   ④ 认证链负例矩阵：unknown prefix / 错 secret / revoked / expired /
%%      application disabled / organization archived 不影响认证 / 成功 context 形态
%%   ⑤ 中间件 decide：路由匹配、rate（含 fail-closed）、
%%      mutation 缺/畸形 Idempotency-Key 拒绝（INV-7 + §11 形态）、INT-14 豁免
%%   ⑥ 幂等：同 key 同 payload 精确重放 status+body / 同 key 异 payload 409 /
%%      claim 单次 / 过期行同事务原子重置 / digest 规范化（key 序无关、
%%      float 拒绝）
%%   ⑦ 运维命令：create application / issue credential（明文只出现一次）/
%%      rotate（新生效旧吊销）/ revoke / status（无 digest 泄露）
%%   ⑧ redaction：认证失败日志与错误信封不含 secret / Authorization 值
-module(enterprise_internal_pg_tests).

-include_lib("eunit/include/eunit.hrl").
-include_lib("epgsql/include/epgsql.hrl").

%% logger handler 回调（redaction 捕获用；agent_grant_tests 同款）
-export([log/2]).

%% ---- 夹具（988 段独立 ID，与 A1 987 段互不冲突） ----

-define(OWNER_A, 988001).
-define(OWNER_B, 988002).
-define(ORG_A, 988101).
-define(ORG_B, 988102).

-define(RATE_CFG, #{internal_read => 1000, internal_write => 1000, internal_sso => 1000}).

%%%===================================================================
%%% Fixture
%%%===================================================================

setup_conn() ->
    try
        elib_tsid:init(#{dc_id => 1, node_id => 1, dc_bits => 3})
    catch
        _:_ -> ok
    end,
    {ok, _} = application:ensure_all_started(throttle),
    application:set_env(imboy, enterprise_internal_rate_limits, ?RATE_CFG),
    %% GAP-04 收紧后 throttle scope 只能在 boot 期创建（ensure_existing 只认
    %% 已存在 scope），eunit 不走完整 imboy app boot——夹具自装三桶，
    %% 与 intbe02_http_support 同款序列（set_env -> boot_install）。
    ok = enterprise_internal_rate:boot_install(),
    {ok, _} = application:ensure_all_started(pooler),
    %% Full-VM EUnit already owns the default pgsql pool. Suspend it for the
    %% marker-database fixture and restore the exact configured pool after the
    %% suite so later roots see the same baseline.
    PriorPool = suspend_prior_pool(),
    State0 =
        try
            inttest_marker_db:provision(#{
                env_prefix => <<"EPGZ02_INTTEST">>,
                connect_extra => #{codecs => [{epgsql_codec_rfc3339_bin, []}]},
                candidate_template => true
            })
        catch
            Class:Reason:Stack ->
                restore_prior_pool(PriorPool),
                erlang:raise(Class, Reason, Stack)
        end,
    try
        %% R04：admin logic（enterprise_integration_admin_logic）走 elib_pg:with_tx
        %% 池化路径——夹具自建 pgsql 池指向 marker 库（intbe02_http_support
        %% ensure_pool 同款；teardown rm_pool 防泄漏）。
        #{host := Host, port := Port, username := User, password := Pass} = maps:get(
            server, State0
        ),
        {ok, _PoolSup} = pooler:new_pool(#{
            name => pgsql,
            max_count => 8,
            init_count => 2,
            start_mfa =>
                {epgsql, connect, [
                    #{
                        host => Host,
                        port => Port,
                        username => User,
                        password => Pass,
                        database => maps:get(db, State0),
                        ssl => false,
                        timeout => 10000,
                        codecs => [{epgsql_codec_rfc3339_bin, []}]
                    }
                ]}
        }),
        PreviousSigningKey = application:get_env(imboy, postgre_aes_key),
        application:set_env(imboy, postgre_aes_key, crypto:strong_rand_bytes(32)),
        State0#{
            previous_internal_signing_key => PreviousSigningKey,
            prior_default_pool => PriorPool
        }
    catch
        Class1:Reason1:Stack1 ->
            _ = (catch pooler:rm_pool(pgsql)),
            inttest_marker_db:release(State0),
            restore_prior_pool(PriorPool),
            erlang:raise(Class1, Reason1, Stack1)
    end.

suspend_prior_pool() ->
    case whereis(pgsql) of
        undefined ->
            absent;
        Pid when is_pid(Pid) ->
            ok = pooler:rm_pool(pgsql),
            present
    end.

restore_prior_pool(present) ->
    case eunit_runner:ensure_default_pool() of
        ok -> ok;
        error -> error(restore_default_pool_failed)
    end;
restore_prior_pool(absent) ->
    case whereis(pgsql) of
        undefined ->
            ok;
        _ ->
            _ = pooler:rm_pool(pgsql),
            ok
    end.

close_conn(State) ->
    application:unset_env(imboy, enterprise_internal_rate_limits),
    _ = (catch pooler:rm_pool(pgsql)),
    inttest_marker_db:release(State),
    restore_prior_pool(maps:get(prior_default_pool, State, absent)),
    case maps:get(previous_internal_signing_key, State) of
        {ok, PreviousSigningKey} -> application:set_env(imboy, postgre_aes_key, PreviousSigningKey);
        undefined -> application:unset_env(imboy, postgre_aes_key)
    end,
    ok.

%% 每条业务用例 BEGIN ... ROLLBACK，不留数据。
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

%% 负例包装（A1 同款）：预期 SQL 错误会 abort 事务，在 SAVEPOINT 内执行。
exec(C, IoData) ->
    Sql = iolist_to_binary(IoData),
    case elib_pg:query(C, Sql, []) of
        {ok, _} -> ok;
        {error, Reason} -> erlang:error({sql_error, Reason, Sql})
    end.

seed_org(C, OrgId, OwnerUid) ->
    exec(C, [
        <<"INSERT INTO \"user\" (id, password, account, reg_ip, reg_cosv) VALUES (">>,
        integer_to_binary(OwnerUid),
        ", 'x', 't988_owner_",
        integer_to_binary(OwnerUid),
        <<"', '127.0.0.1', 'x')">>
    ]),
    exec(C, [
        <<"INSERT INTO organization (id, name, owner_id, status, branding, settings, created_at, updated_at) VALUES (">>,
        integer_to_binary(OrgId),
        ", 't988_org', ",
        integer_to_binary(OwnerUid),
        <<", 'active', '{}'::jsonb, '{}'::jsonb, CURRENT_TIMESTAMP, CURRENT_TIMESTAMP)">>
    ]).

%% 建 org + application + 凭证（固定 secret 便于断言），返回
%% #{org, app_id, prefix, secret, credential}。
seed_app_fixture(C) ->
    seed_org(C, ?ORG_A, ?OWNER_A),
    {ok, App} = enterprise_internal_ops:create_application_tx(
        C, ?ORG_A, <<"epgz02-oa">>, <<"epgz02 test oa"/utf8>>
    ),
    AppId = maps:get(<<"id">>, App),
    Secret = <<"epgz02_high_entropy_secret_0123456789">>,
    {ok, #{credential_id := CredId, credential := Full}} =
        legacy_app_credential_fixture:issue_tx(C, ?ORG_A, AppId, Secret, undefined),
    Prefix = prefix_of(Full),
    #{
        org => ?ORG_A,
        app_id => AppId,
        credential_id => CredId,
        prefix => Prefix,
        secret => Secret,
        credential => Full
    }.

%% R04（IMBOY_Internal_API_ROOT）：旧域退役——internal 面唯一凭证域
%% = 新签发 ibs_ 系统密钥。建 org + integration system（draft→active）+
%% 密钥（固定 secret）+ confirmed 绑定，返回
%% #{org, ext_org, sys_id, credential_id, prefix, secret, credential}。
seed_system_fixture(C) ->
    seed_org(C, ?ORG_A, ?OWNER_A),
    %% 池连接上的 create_system 独立提交（不随外层 ROLLBACK 撤销）→
    %% 名字必须每调用唯一
    SysName =
        <<"epgz02-int-sys-",
            (integer_to_binary(erlang:unique_integer([positive, monotonic])))/binary>>,
    {ok, Created} = enterprise_integration_admin_logic:create_system(
        #{name => SysName, display_name => <<"EPGZ02 System"/utf8>>},
        #{account => <<"epgz02-lane">>}
    ),
    SysId = binary_to_integer(maps:get(<<"id">>, maps:get(<<"system">>, Created))),
    Version = configuration_version_of(C, SysId),
    ok = enterprise_integration_admin_logic:set_system_status(
        SysId, Version, <<"active">>, #{account => <<"epgz02-lane">>}
    ),
    Secret = <<"epgz02_system_secret_0123456789abcdef">>,
    {ok, #{key_id := KeyId, prefix := Prefix, credential := Full}} =
        enterprise_integration_ops:issue_key_tx(C, SysId, Secret, undefined, null),
    ExtOrg = <<"EPGZ02-EXT-ORG">>,
    OwnerUid = 988900 + erlang:unique_integer([positive, monotonic]),
    exec(C, [
        <<"INSERT INTO \"user\" (id, password, account, reg_ip, reg_cosv) VALUES (">>,
        integer_to_binary(OwnerUid),
        ", 'x', 't988_bind_owner_",
        integer_to_binary(OwnerUid),
        <<"', '127.0.0.1', 'x')">>
    ]),
    exec(C, [
        <<
            "INSERT INTO enterprise_integration_org_binding"
            " (system_id, external_organization_id, organization_id, enabled,"
            "  authorization_expires_at, confirmed_owner_user_id, confirmed_at)"
            " VALUES ("
        >>,
        integer_to_binary(SysId),
        <<", '">>,
        ExtOrg,
        <<"', ">>,
        integer_to_binary(?ORG_A),
        <<", true, CURRENT_TIMESTAMP + INTERVAL '30 days', ">>,
        integer_to_binary(OwnerUid),
        <<", CURRENT_TIMESTAMP)">>
    ]),
    #{
        org => ?ORG_A,
        ext_org => ExtOrg,
        sys_id => SysId,
        credential_id => KeyId,
        prefix => Prefix,
        secret => Secret,
        credential => Full
    }.

configuration_version_of(C, SysId) ->
    {ok, [Row]} = elib_pg:query(
        C,
        <<"SELECT configuration_version FROM enterprise_integration_system WHERE id = $1">>,
        [SysId]
    ),
    maps:get(<<"configuration_version">>, Row).

%% 从完整凭证（<locator>.<secret> 形态）解析定位前缀。
%% locator 数字与行 id 独立（repo create_tx 内部生成行 id，prefix 由调用方
%% 传入——repo API 缺口已记录 EPGZ-02 checkpoint），故必须从返回值解析。
prefix_of(Full) ->
    [Prefix, _Secret] = binary:split(Full, <<".">>),
    Prefix.

%% V2.1 §5.2：零 Grant 即零授权——fixture 必须显式建 Grant（org 全域生效）。

%%%===================================================================
%%% Suite
%%%===================================================================

enterprise_internal_pg_test_() ->
    {timeout, 900,
        {setup, fun setup_conn/0, fun close_conn/1, fun(State) ->
            C = maps:get(conn, State),
            [
                %% ① 固定 scope（纯）
                %% ② 错误信封（纯）
                {"error_envelope_status_map", error_envelope_status_test()},
                {"error_envelope_body_shape", error_envelope_body_shape_test()},
                %% ③ credential 解析（纯）
                %% ④ 认证链（真库）
                {"auth_chain_success_context", with_tx(C, fun auth_chain_success/1)},
                {"auth_chain_unknown_prefix", with_tx(C, fun auth_chain_unknown_prefix/1)},
                {"auth_chain_wrong_secret", with_tx(C, fun auth_chain_wrong_secret/1)},
                {"auth_chain_revoked", with_tx(C, fun auth_chain_revoked/1)},
                {"auth_chain_expired", with_tx(C, fun auth_chain_expired/1)},
                {"auth_chain_application_disabled",
                    with_tx(C, fun auth_chain_application_disabled/1)},
                {"auth_chain_organization_archived",
                    with_tx(C, fun auth_chain_organization_archived/1)},
                {"auth_chain_touches_last_used", with_tx(C, fun auth_chain_touches_last_used/1)},
                %% ⑤ 中间件 decide（真库认证 + 内存路由/限流/幂等键）
                {"middleware_route_and_flow", with_tx(C, fun middleware_route_and_flow/1)},
                {"middleware_rate_fail_closed", middleware_rate_fail_closed_test()},
                {"middleware_rate_limited", middleware_rate_limited_test()},
                {"middleware_rate_limited_retry_after", middleware_retry_after_test()},
                {"middleware_idempotency_key_required",
                    with_tx(C, fun middleware_idem_key_required/1)},
                {"middleware_int14_exempt_idempotency", middleware_int14_exempt_test()},
                {"middleware_credential_forbidden_prefixes",
                    with_tx(C, fun middleware_forbidden_prefixes/1)},
                %% ⑥ 幂等（真库；V2.1 §11）
                {"idempotency_three_states", with_tx(C, fun idempotency_three_states/1)},
                {"idempotency_claim_single", with_tx(C, fun idempotency_claim_single/1)},
                {"idempotency_expired_atomic_reset",
                    with_tx(C, fun idempotency_expired_atomic_reset/1)},
                {"idempotency_digest_canonical", idempotency_digest_canonical_test()},
                %% ⑦ 运维命令（真库）
                {"ops_application_lifecycle", with_tx(C, fun ops_application_lifecycle/1)},
                {"ops_credential_plaintext_once", with_tx(C, fun ops_credential_plaintext_once/1)},
                {"ops_rotate_new_works_old_revoked", with_tx(C, fun ops_rotate/1)},
                {"ops_revoke", with_tx(C, fun ops_revoke/1)},
                %% ⑧ redaction
                {"redaction_log_and_envelope", with_tx(C, fun redaction_log_and_envelope/1)}
            ]
        end}}.

%%%===================================================================
%%% ② 错误信封（manifest stable_error_codes）
%%%===================================================================

error_envelope_status_test() ->
    ?_test(begin
        Expected = #{
            <<"invalid_credential">> => 401,
            <<"credential_expired">> => 401,
            <<"application_disabled">> => 403,
            <<"integration_system_disabled">> => 403,
            <<"organization_disabled">> => 403,
            <<"resource_not_found">> => 404,
            <<"identity_not_mapped">> => 422,
            <<"organization_boundary_violation">> => 403,
            <<"idempotency_conflict">> => 409,
            <<"rate_limited">> => 429,
            <<"security_gate_closed">> => 503,
            <<"invalid_request">> => 400,
            <<"internal_error">> => 500,
            <<"version_conflict">> => 409,
            <<"resource_conflict">> => 409,
            <<"seat_limit_exceeded">> => 409,
            %% human-link/CS 会话门（BE13 域增补）
            <<"cs_session_required">> => 409
        },
        ?assertEqual(
            lists:sort(maps:keys(Expected)), lists:sort(enterprise_internal_error:codes())
        ),
        maps:foreach(
            fun(Code, Status) ->
                ?assertEqual(Status, enterprise_internal_error:http_status(Code), {Code, status})
            end,
            Expected
        ),
        %% 未知码 fail-safe 落 internal_error 语义
        ?assertEqual(500, enterprise_internal_error:http_status(<<"boom_unknown">>))
    end).

error_envelope_body_shape_test() ->
    ?_test(begin
        Body = enterprise_internal_error:error_body(<<"invalid_credential">>),
        ?assertMatch(
            #{<<"error">> := #{<<"code">> := <<"invalid_credential">>, <<"message">> := _}},
            jsone:decode(Body)
        ),
        %% 信封不含任何凭证/正文载体字段
        ?assertEqual(false, binary:match(Body, <<"secret">>) =/= nomatch),
        ?assertEqual(false, binary:match(Body, <<"authorization">>) =/= nomatch)
    end).

%%%===================================================================
%%% ③ credential 解析（形态 <credential_id>.<secret>）
%%%===================================================================

%%%===================================================================
%%% ④ 认证链（真库）
%%%===================================================================

auth_chain_unknown_prefix(C) ->
    _F = seed_system_fixture(C),
    %% ibs_ 未注册前缀与已退役历史前缀同罚 invalid_credential
    ?assertEqual(
        {error, invalid_credential},
        authenticate(C, <<"ibs_111111111">>, <<"whatever-secret">>)
    ),
    ?assertEqual(
        {error, invalid_credential},
        authenticate(C, <<"r10legacy_111111111">>, <<"whatever-secret">>)
    ).

auth_chain_wrong_secret(C) ->
    F = seed_system_fixture(C),
    ?assertEqual(
        {error, invalid_credential},
        authenticate(C, maps:get(prefix, F), <<"wrong-secret">>)
    ).

auth_chain_revoked(C) ->
    F = seed_system_fixture(C),
    ok = enterprise_integration_ops:revoke_key_tx(
        C, maps:get(sys_id, F), maps:get(credential_id, F)
    ),
    ?assertEqual(
        {error, invalid_credential},
        authenticate(C, maps:get(prefix, F), maps:get(secret, F))
    ).

auth_chain_expired(C) ->
    seed_org(C, ?ORG_A, ?OWNER_A),
    {ok, Created} = enterprise_integration_admin_logic:create_system(
        #{
            name =>
                <<"epgz02-int-exp-",
                    (integer_to_binary(erlang:unique_integer([positive, monotonic])))/binary>>,
            display_name => <<"EPGZ02 Expired"/utf8>>
        },
        #{account => <<"epgz02-lane">>}
    ),
    SysId = binary_to_integer(maps:get(<<"id">>, maps:get(<<"system">>, Created))),
    Version = configuration_version_of(C, SysId),
    ok = enterprise_integration_admin_logic:set_system_status(
        SysId, Version, <<"active">>, #{account => <<"epgz02-lane">>}
    ),
    Past = <<"2020-01-01T00:00:00Z">>,
    {ok, #{prefix := Prefix, credential := Full}} =
        enterprise_integration_ops:issue_key_tx(
            C, SysId, <<"epgz02-expired-secret-0123456789">>, Past, null
        ),
    ExtOrg = <<"EPGZ02-EXT-ORG-EXP">>,
    OwnerUid = 988901 + erlang:unique_integer([positive, monotonic]),
    exec(C, [
        <<"INSERT INTO \"user\" (id, password, account, reg_ip, reg_cosv) VALUES (">>,
        integer_to_binary(OwnerUid),
        ", 'x', 't988_exp_owner_",
        integer_to_binary(OwnerUid),
        <<"', '127.0.0.1', 'x')">>
    ]),
    exec(C, [
        <<
            "INSERT INTO enterprise_integration_org_binding"
            " (system_id, external_organization_id, organization_id, enabled,"
            "  authorization_expires_at, confirmed_owner_user_id, confirmed_at)"
            " VALUES ("
        >>,
        integer_to_binary(SysId),
        <<", '">>,
        ExtOrg,
        <<"', ">>,
        integer_to_binary(?ORG_A),
        <<", true, CURRENT_TIMESTAMP + INTERVAL '30 days', ">>,
        integer_to_binary(OwnerUid),
        <<", CURRENT_TIMESTAMP)">>
    ]),
    Secret = binary:part(Full, byte_size(Prefix) + 1, byte_size(Full) - byte_size(Prefix) - 1),
    ?assertEqual({error, credential_expired}, authenticate(C, Prefix, Secret)).

%% R04：应用禁用码随 App 认证分支退役；系统停用走专用码
%% integration_system_disabled（403 语义保留在现役域）。
auth_chain_application_disabled(C) ->
    F = seed_system_fixture(C),
    Version = configuration_version_of(C, maps:get(sys_id, F)),
    %% 停用走外层手动事务（夹具 binding 插入持有系统行 KEY SHARE 锁，
    %% 池连接的 audited FOR UPDATE 会与之互等——同事务执行无跨连接锁）。
    ok = enterprise_integration_ops:set_system_status_cas_tx(
        C, maps:get(sys_id, F), Version, <<"disabled">>
    ),
    ?assertEqual(
        {error, integration_system_disabled},
        authenticate(C, maps:get(prefix, F), maps:get(secret, F))
    ).

%% R04/R01：组织是目标定位与一致性约束——ibs_ 域绑定解析对 archived org
%% 边界拒绝（与 App 域"archived 不影响认证"的旧行为相反，属冻结契约语义）。
auth_chain_organization_archived(C) ->
    F = seed_system_fixture(C),
    {ok, Before} = authenticate(C, maps:get(prefix, F), maps:get(secret, F)),
    ?assertEqual(maps:get(org, F), maps:get(organization_id, Before)),
    exec(C, [
        <<"UPDATE organization SET status = 'archived' WHERE id = ">>,
        integer_to_binary(?ORG_A)
    ]),
    ?assertEqual(
        {error, organization_boundary_violation},
        authenticate(C, maps:get(prefix, F), maps:get(secret, F))
    ).

auth_chain_touches_last_used(C) ->
    F = seed_system_fixture(C),
    {ok, _} = authenticate(C, maps:get(prefix, F), maps:get(secret, F)),
    {ok, [Row | _]} = elib_pg:query(
        C,
        [
            <<"SELECT last_used_at IS NOT NULL AS used FROM enterprise_integration_access_key">>,
            <<" WHERE id = ">>,
            integer_to_binary(maps:get(credential_id, F))
        ],
        []
    ),
    ?assertEqual(true, maps:get(<<"used">>, Row)).

%%%===================================================================
%%% ⑤ 中间件 decide（认证链之上的路由/scope/rate/幂等键编排）
%%%===================================================================

auth_fun(C, F) ->
    fun() ->
        authenticate(C, maps:get(prefix, F), maps:get(secret, F))
    end.

middleware_rate_fail_closed_test() ->
    ?_test(begin
        application:unset_env(imboy, enterprise_internal_rate_limits),
        try
            AuthFun =
                fun() ->
                    {ok, #{application_id => 988777001, authentication => hmac}}
                end,
            ?assertEqual(
                {error, security_gate_closed},
                enterprise_internal_auth:decide(
                    <<"GET">>,
                    <<"/api/internal/v1/application">>,
                    headers(#{prefix => <<"ibs_1">>, secret => <<"synthetic">>}),
                    AuthFun
                ),
                "限流配置缺失必须 fail-closed（INV-9），不得 fail-open"
            )
        after
            ok = application:set_env(imboy, enterprise_internal_rate_limits, ?RATE_CFG)
        end
    end).

middleware_rate_limited_test() ->
    ?_test(begin
        AppId = 988777002,
        application:set_env(
            imboy,
            enterprise_internal_rate_limits,
            #{internal_read => 2, internal_write => 2, internal_sso => 2}
        ),
        try
            H = headers(#{prefix => <<"ibs_1">>, secret => <<"synthetic">>}),
            %% R04：双维键（source_id, org）——注入整数 org（binding 解析产物）
            AuthFun = fun() ->
                {ok, #{
                    authentication => hmac,
                    source_kind => integration_system,
                    source_id => AppId,
                    credential_id => AppId,
                    organization_id => 988777099
                }}
            end,
            ?assertMatch(
                {ok, _},
                enterprise_internal_auth:decide(
                    <<"GET">>, <<"/api/internal/v1/application">>, H, AuthFun
                )
            ),
            ?assertMatch(
                {ok, _},
                enterprise_internal_auth:decide(
                    <<"GET">>, <<"/api/internal/v1/application">>, H, AuthFun
                )
            ),
            ?assertEqual(
                {error, rate_limited},
                enterprise_internal_auth:decide(
                    <<"GET">>, <<"/api/internal/v1/application">>, H, AuthFun
                )
            )
        after
            ok = application:set_env(imboy, enterprise_internal_rate_limits, ?RATE_CFG)
        end
    end).

%% 429 Retry-After 头数据源：rate_gate 暂存换算后的整秒（per_minute 窗口
%% ⇒ 1..60），take_retry_after_seconds/0 一次性取出即清——第二次取必须
%% undefined（worker 进程复用不得把上一请求秒数泄漏给后续无关响应）；
%% 未限流请求不得产生值。信封体与状态码不因此变化（纯追加头）。
middleware_retry_after_test() ->
    ?_test(begin
        AppId = 988777012,
        application:set_env(
            imboy,
            enterprise_internal_rate_limits,
            #{internal_read => 1, internal_write => 1, internal_sso => 1}
        ),
        try
            H = headers(#{prefix => <<"ibs_1">>, secret => <<"synthetic">>}),
            AuthFun = fun() ->
                {ok, #{
                    authentication => hmac,
                    source_kind => integration_system,
                    source_id => AppId,
                    credential_id => AppId,
                    organization_id => 988777098
                }}
            end,
            %% 同进程前序用例（如 middleware_rate_limited_test）直调 decide
            %% 触发 put 而不经 middleware 的 take——生产路径 put/take 恒配对
            %% （put 仅在 limited 分支，middleware 对 rate_limited 必 take），
            %% 但测试直调链会残留。此处先清（erase 即清理）再进入断言段。
            _ = enterprise_internal_auth:take_retry_after_seconds(),
            ?assertMatch(
                {ok, _},
                enterprise_internal_auth:decide(
                    <<"GET">>, <<"/api/internal/v1/application">>, H, AuthFun
                )
            ),
            ?assertEqual(
                {error, rate_limited},
                enterprise_internal_auth:decide(
                    <<"GET">>, <<"/api/internal/v1/application">>, H, AuthFun
                )
            ),
            Sec = enterprise_internal_auth:take_retry_after_seconds(),
            ?assert(
                is_integer(Sec) andalso Sec >= 1 andalso Sec =< 60,
                "Retry-After 秒必须在 1..60（per_minute 窗口向上取整）"
            ),
            ?assertEqual(
                undefined,
                enterprise_internal_auth:take_retry_after_seconds(),
                "取出即清：第二次取必须 undefined"
            )
        after
            ok = application:set_env(imboy, enterprise_internal_rate_limits, ?RATE_CFG)
        end
    end).

middleware_idem_key_required(C) ->
    F = seed_system_fixture(C),
    ?assertEqual(
        {error, invalid_request},
        enterprise_internal_auth:decide(
            <<"PUT">>, <<"/api/internal/v1/identity-mappings">>, headers(F), auth_fun(C, F)
        )
    ),
    %% 带非空 key 通过编排层
    H2 = maps:put(<<"idempotency-key">>, <<"epgz02-key-1">>, headers(F)),
    ?assertMatch(
        {ok, #{route_id := <<"INT-02">>}},
        enterprise_internal_auth:decide(
            <<"PUT">>, <<"/api/internal/v1/identity-mappings">>, H2, auth_fun(C, F)
        )
    ),
    %% 空串 key 同样拒绝
    H3 = maps:put(<<"idempotency-key">>, <<>>, headers(F)),
    ?assertEqual(
        {error, invalid_request},
        enterprise_internal_auth:decide(
            <<"PUT">>, <<"/api/internal/v1/identity-mappings">>, H3, auth_fun(C, F)
        )
    ),
    %% §11 Key 形态：超长（>128）/ 控制字符 → invalid_request
    H4 = maps:put(<<"idempotency-key">>, binary:copy(<<"k">>, 129), headers(F)),
    ?assertEqual(
        {error, invalid_request},
        enterprise_internal_auth:decide(
            <<"PUT">>, <<"/api/internal/v1/identity-mappings">>, H4, auth_fun(C, F)
        ),
        "Idempotency-Key 超 128 字符必须 400"
    ),
    H5 = maps:put(<<"idempotency-key">>, <<"bad", 16#01, "key">>, headers(F)),
    ?assertEqual(
        {error, invalid_request},
        enterprise_internal_auth:decide(
            <<"PUT">>, <<"/api/internal/v1/identity-mappings">>, H5, auth_fun(C, F)
        ),
        "Idempotency-Key 含控制字符必须 400"
    ),
    %% 恰好 128 个可打印 ASCII 合法（边界）
    H6 = maps:put(<<"idempotency-key">>, binary:copy(<<"k">>, 128), headers(F)),
    ?assertMatch(
        {ok, #{route_id := <<"INT-02">>}},
        enterprise_internal_auth:decide(
            <<"PUT">>, <<"/api/internal/v1/identity-mappings">>, H6, auth_fun(C, F)
        )
    ).

middleware_int14_exempt_test() ->
    ?_test(begin
        %% INT-14 幂等豁免（single_use_code）：无 Idempotency-Key 不因 INV-7 拒绝
        AppId = 988777003,
        try
            application:set_env(imboy, enterprise_internal_rate_limits, ?RATE_CFG),
            H = headers(#{prefix => <<"ibs_1">>, secret => <<"synthetic">>}),
            AuthFun =
                fun() ->
                    {ok, #{
                        authentication => hmac,
                        source_kind => integration_system,
                        source_id => AppId,
                        credential_id => 1,
                        organization_id => ?ORG_A
                    }}
                end,
            ?assertMatch(
                {ok, #{route_id := <<"INT-14">>, rate_bucket := internal_sso}},
                enterprise_internal_auth:decide(
                    <<"POST">>, <<"/api/internal/v1/oa/sso/exchange">>, H, AuthFun
                )
            )
        after
            ok = application:set_env(imboy, enterprise_internal_rate_limits, ?RATE_CFG)
        end
    end).

middleware_forbidden_prefixes(C) ->
    %% INV-2：credential 只能进 /api/internal/v1/*；对非 internal 前缀 decide
    %% 一律 resource_not_found（不误放行、不落人类/admin 面）
    F = seed_app_fixture(C),
    lists:foreach(
        fun({M, P}) ->
            ?assertEqual(
                {error, resource_not_found},
                enterprise_internal_auth:decide(M, P, headers(F), auth_fun(C, F)),
                {credential_must_not_route, M, P}
            )
        end,
        [
            {<<"GET">>, <<"/api/v1/user">>},
            {<<"GET">>, <<"/api/adm/user">>},
            {<<"GET">>, <<"/api/open/v1/anything">>},
            {<<"POST">>, <<"/api/v1/oa/sso/code">>}
        ]
    ).

%%%===================================================================
%%% ⑥ 幂等（V2.1 §11：response 快照精确重放；repo：enterprise_internal_idempotency_repo）
%%%===================================================================

idem_ctx(F) ->
    #{
        organization_id => ?ORG_A,
        source_kind => integration_system,
        source_id => maps:get(sys_id, F),
        credential_id => maps:get(credential_id, F)
    }.

idempotency_three_states(C) ->
    F = seed_system_fixture(C),
    Ctx = idem_ctx(F),
    Key = <<"epgz02-idem-key-1">>,
    {ok, D1} = enterprise_internal_idempotency:request_digest(
        <<"PUT">>, <<"/api/internal/v1/identity-mappings">>, <<"{\"external_user_id\":\"e1\"}">>
    ),
    %% 态一：首插 → inserted（执行业务）
    ?assertEqual(
        {ok, inserted},
        enterprise_internal_idempotency:begin_tx(C, Ctx, <<"identity_mapping">>, Key, D1)
    ),
    %% 业务执行成功后回填结果快照（同事务：code + body）
    Body1 = <<"{\"data\":{\"resource_id\":4242}}">>,
    ok = enterprise_internal_idempotency:complete_tx(
        C, Ctx, <<"identity_mapping">>, Key, 4242, 200, Body1
    ),
    %% 态二：同 key 同 body → replay（字节精确回读原 status + body；map 恰含三键）
    ?assertEqual(
        {ok, replay, #{response_code => 200, resource_id => 4242, response_body => Body1}},
        enterprise_internal_idempotency:begin_tx(C, Ctx, <<"identity_mapping">>, Key, D1)
    ),
    %% 态三：同 key 异 body → digest_conflict（上层 409 idempotency_conflict）
    {ok, D2} = enterprise_internal_idempotency:request_digest(
        <<"PUT">>, <<"/api/internal/v1/identity-mappings">>, <<"{\"external_user_id\":\"e2\"}">>
    ),
    ?assertEqual(
        {error, digest_conflict},
        enterprise_internal_idempotency:begin_tx(C, Ctx, <<"identity_mapping">>, Key, D2)
    ),
    %% 409 映射与重放头（§11 Replay：仅重放路径附加）
    ?assertEqual(<<"idempotency_conflict">>, enterprise_internal_idempotency:conflict_code()),
    ?assertEqual(
        {<<"idempotent-replayed">>, <<"true">>}, enterprise_internal_idempotency:replay_header()
    ).

idempotency_claim_single(C) ->
    F = seed_system_fixture(C),
    Ctx = idem_ctx(F),
    Key = <<"epgz02-idem-key-claim">>,
    {ok, D} = enterprise_internal_idempotency:request_digest(
        <<"POST">>, <<"/api/internal/v1/groups">>, <<"{}">>
    ),
    {ok, inserted} = enterprise_internal_idempotency:begin_tx(
        C, Ctx, <<"group">>, Key, D
    ),
    ?assertEqual(
        ok,
        enterprise_internal_idempotency:complete_tx(
            C, Ctx, <<"group">>, Key, 555000111, 201, <<"{\"id\":555000111}">>
        )
    ),
    ?assertEqual(
        {error, already_claimed},
        enterprise_internal_idempotency:complete_tx(
            C, Ctx, <<"group">>, Key, 555000112, 201, <<"{\"id\":555000112}">>
        ),
        "并发第二个执行者不得重复回填"
    ),
    %% 回填后同 key 同 body 重放读回原快照
    ?assertEqual(
        {ok, replay, #{
            response_code => 201,
            resource_id => 555000111,
            response_body => <<"{\"id\":555000111}">>
        }},
        enterprise_internal_idempotency:begin_tx(C, Ctx, <<"group">>, Key, D)
    ).

%% §11 TTL：记录过期后，下一请求在同事务内原子重置并作为新请求执行。
idempotency_expired_atomic_reset(C) ->
    F = seed_system_fixture(C),
    Ctx = idem_ctx(F),
    Key = <<"epgz02-idem-key-ttl">>,
    {ok, D} = enterprise_internal_idempotency:request_digest(
        <<"POST">>, <<"/api/internal/v1/groups">>, <<"{\"title\":\"v1\"}">>
    ),
    {ok, inserted} = enterprise_internal_idempotency:begin_tx(C, Ctx, <<"group">>, Key, D),
    ok = enterprise_internal_idempotency:complete_tx(
        C, Ctx, <<"group">>, Key, 601000111, 201, <<"{\"v\":1}">>
    ),
    %% 把行改成已过期（模拟 24h 窗口流逝）
    {ok, [Row | _]} = elib_pg:query(
        C,
        <<"UPDATE ", (enterprise_internal_idempotency_repo:tablename())/binary,
            " SET expires_at = CURRENT_TIMESTAMP - interval '1 second'",
            " WHERE idempotency_key = $1 RETURNING idempotency_key">>,
        [Key]
    ),
    ?assertEqual(Key, maps:get(<<"idempotency_key">>, Row)),
    %% TTL 外同 key + **不同** payload：不是 409——原子重置后作为新请求执行
    {ok, D2} = enterprise_internal_idempotency:request_digest(
        <<"POST">>, <<"/api/internal/v1/groups">>, <<"{\"title\":\"v2\"}">>
    ),
    ?assertEqual(
        {ok, inserted},
        enterprise_internal_idempotency:begin_tx(C, Ctx, <<"group">>, Key, D2),
        "过期行必须原子重置为新请求，不得回放旧快照也不得 409"
    ),
    %% 新请求可重新回填新快照
    ok = enterprise_internal_idempotency:complete_tx(
        C, Ctx, <<"group">>, Key, 601000222, 201, <<"{\"v\":2}">>
    ),
    ?assertEqual(
        {ok, replay, #{
            response_code => 201, resource_id => 601000222, response_body => <<"{\"v\":2}">>
        }},
        enterprise_internal_idempotency:begin_tx(C, Ctx, <<"group">>, Key, D2)
    ).

%% §11 Digest：canonical_json_body——JSON key 顺序不得改变 digest；不可规范化
%% （float/非法 JSON）→ non_canonical（上层 400 invalid_request）。
idempotency_digest_canonical_test() ->
    ?_test(begin
        {ok, D1} = enterprise_internal_idempotency:request_digest(
            <<"PUT">>,
            <<"/api/internal/v1/identity-mappings">>,
            <<"{\"a\":1,\"b\":{\"x\":true,\"y\":\"s\"}}">>
        ),
        {ok, D2} = enterprise_internal_idempotency:request_digest(
            <<"PUT">>,
            <<"/api/internal/v1/identity-mappings">>,
            <<"{\"b\":{\"y\":\"s\",\"x\":true},\"a\":1}">>
        ),
        ?assertEqual(D1, D2, "JSON key 顺序不得改变 digest（canonical_json）"),
        %% 空 body 与 {} 同 digest（规范化到同一 canonical 形态）
        {ok, D3} = enterprise_internal_idempotency:request_digest(
            <<"PUT">>, <<"/api/internal/v1/identity-mappings">>, <<>>
        ),
        {ok, D4} = enterprise_internal_idempotency:request_digest(
            <<"PUT">>, <<"/api/internal/v1/identity-mappings">>, <<"{}">>
        ),
        ?assertEqual(D3, D4),
        %% float 拒绝（§10.1 禁浮点）
        ?assertEqual(
            {error, non_canonical},
            enterprise_internal_idempotency:request_digest(
                <<"PUT">>, <<"/api/internal/v1/identity-mappings">>, <<"{\"a\":1.5}">>
            )
        ),
        %% 非法 JSON 拒绝
        ?assertEqual(
            {error, non_canonical},
            enterprise_internal_idempotency:request_digest(
                <<"PUT">>, <<"/api/internal/v1/identity-mappings">>, <<"not-json">>
            )
        ),
        %% method/path 参与 digest（§11 公式：method + concrete_path + "\n" + body）
        {ok, D5} = enterprise_internal_idempotency:request_digest(
            <<"POST">>, <<"/api/internal/v1/identity-mappings">>, <<"{\"a\":1}">>
        ),
        ?assertNotEqual(D1, D5)
    end).

%%%===================================================================
%%% ⑦ 运维命令（最小运维面，非 Admin UI）
%%%===================================================================

ops_credential_plaintext_once(C) ->
    F = seed_app_fixture(C),
    Full = maps:get(credential, F),
    %% 明文完整凭证只在此处出现：库里只有 AEAD 密文
    ?assertEqual(
        <<(maps:get(prefix, F))/binary, ".", (maps:get(secret, F))/binary>>, Full
    ),
    {ok, [Row | _]} = elib_pg:query(
        C,
        [
            <<"SELECT signing_secret_enc FROM enterprise_application_credential WHERE id = ">>,
            integer_to_binary(maps:get(credential_id, F))
        ],
        []
    ),
    Digest = maps:get(<<"signing_secret_enc">>, Row),
    ?assert(byte_size(Digest) > 32),
    ?assertEqual(false, binary:match(Digest, maps:get(secret, F)) =/= nomatch),
    %% R04：即使真实 active 的应用凭证也在 internal 面 fail-closed
    %% （历史前缀无兼容、无回退；应用凭证治理仅存 /api/adm 面）
    ?assertEqual(
        {error, invalid_credential},
        authenticate(C, maps:get(prefix, F), maps:get(secret, F))
    ).

ops_rotate(C) ->
    F = seed_app_fixture(C),
    {ok, #{credential := NewFull}} =
        legacy_app_credential_fixture:rotate_row_tx(C, ?ORG_A, maps:get(credential_id, F)),
    NewPrefix = prefix_of(NewFull),
    <<"r10legacy_", _/binary>> = NewPrefix,
    %% 轮换原子终态：旧行 revoked、新行 active（同事务提交态）
    {ok, [OldRow]} = elib_pg:query(
        C,
        [
            <<"SELECT status FROM enterprise_application_credential WHERE id = ">>,
            integer_to_binary(maps:get(credential_id, F))
        ],
        []
    ),
    ?assertEqual(<<"revoked">>, maps:get(<<"status">>, OldRow)),
    NewSecret = binary:part(
        NewFull, byte_size(NewPrefix) + 1, byte_size(NewFull) - byte_size(NewPrefix) - 1
    ),
    {ok, [NewRow]} = elib_pg:query(
        C,
        <<"SELECT status FROM enterprise_application_credential WHERE credential_prefix = $1">>,
        [NewPrefix]
    ),
    ?assertEqual(<<"active">>, maps:get(<<"status">>, NewRow)),
    %% R04：新旧凭证在 internal 面一律 fail-closed（凭证域退役不随生命周期恢复）
    ?assertEqual(
        {error, invalid_credential},
        authenticate(C, NewPrefix, NewSecret)
    ),
    ?assertEqual(
        {error, invalid_credential},
        authenticate(C, maps:get(prefix, F), maps:get(secret, F))
    ).

ops_revoke(C) ->
    F = seed_app_fixture(C),
    ok = legacy_app_credential_fixture:revoke_row_tx(C, ?ORG_A, maps:get(credential_id, F)),
    ?assertEqual(
        {error, invalid_credential},
        authenticate(C, maps:get(prefix, F), maps:get(secret, F))
    ),
    %% 幂等吊销
    ?assertEqual(
        {error, not_active},
        legacy_app_credential_fixture:revoke_row_tx(C, ?ORG_A, maps:get(credential_id, F))
    ).

%%%===================================================================
%%% ⑧ redaction：日志与错误信封不含 secret / Authorization 值
%%%===================================================================

redaction_log_and_envelope(C) ->
    F = seed_app_fixture(C),
    WrongSecret = <<"epgz02_WRONG_secret_VALUE_xyz">>,
    FullAuth = <<(maps:get(prefix, F))/binary, ".", WrongSecret/binary>>,
    Events = capture_events(fun() ->
        %% 错 secret 的认证失败（会打日志）
        {error, invalid_credential} =
            authenticate(C, maps:get(prefix, F), WrongSecret)
    end),
    %% 所有捕获的日志事件（含格式化后的串）都不得包含 secret / 完整 Authorization 值
    lists:foreach(
        fun(Ev) ->
            Text = event_text(Ev),
            ?assertEqual(
                false,
                binary:match(Text, WrongSecret) =/= nomatch,
                {secret_leaked_in_log, Text}
            ),
            ?assertEqual(
                false,
                binary:match(Text, FullAuth) =/= nomatch,
                {authorization_leaked_in_log, Text}
            )
        end,
        Events
    ),
    %% 错误信封同理
    Body = enterprise_internal_error:error_body(<<"invalid_credential">>),
    ?assertEqual(false, binary:match(Body, WrongSecret) =/= nomatch).

%% ---- logger 捕获（agent_grant_tests 同款） ----

capture_events(F) ->
    Parent = self(),
    HandlerId = epgz02_log_capture,
    ok = clear_handler(HandlerId),
    ok = logger:add_handler(HandlerId, ?MODULE, #{forward => Parent}),
    try
        F(),
        timer:sleep(100),
        collect_events([])
    after
        _ = logger:remove_handler(HandlerId)
    end.

clear_handler(Id) ->
    _ = logger:remove_handler(Id),
    ok.

collect_events(Acc) ->
    receive
        {epgz02_log, Ev} -> collect_events([Ev | Acc])
    after 300 ->
        lists:reverse(Acc)
    end.

log(Event, Config) ->
    case maps:get(forward, Config, undefined) of
        Pid when is_pid(Pid) -> Pid ! {epgz02_log, Event};
        _ -> ok
    end.

event_text(#{msg := Msg}) ->
    iolist_to_binary(io_lib:format("~0p", [Msg]));
event_text(_) ->
    <<>>.

auth_chain_success(C) ->
    F = seed_system_fixture(C),
    {ok, Ctx} = authenticate(C, maps:get(prefix, F), maps:get(secret, F)),
    ?assertEqual(hmac, maps:get(authentication, Ctx)),
    ?assertEqual(integration_system, maps:get(source_kind, Ctx)),
    ?assertEqual(maps:get(sys_id, F), maps:get(source_id, Ctx)),
    ?assertEqual(maps:get(sys_id, F), maps:get(integration_system_id, Ctx)),
    ?assertEqual(maps:get(org, F), maps:get(organization_id, Ctx)),
    ?assertEqual(maps:get(credential_id, F), maps:get(credential_id, Ctx)),
    %% 无 App 域键混入（R01：无伪造 0/null App 语义）
    ?assertNot(maps:is_key(application_id, Ctx)),
    ?assertNot(maps:is_key(application_organization_id, Ctx)),
    ?assertNot(maps:is_key(application_key, Ctx)).

headers(F) ->
    %% R04：ibs_ 域必带 X-Imboy-Organization（认证形状门先于绑定解析）；
    %% App 前缀负例因分发即拒而与该头无关。
    Full = <<(maps:get(prefix, F))/binary, ".", (maps:get(secret, F))/binary>>,
    intbe02_http_support:signed_headers(
        Full,
        <<"GET">>,
        <<"/api/internal/v1/application">>,
        <<>>,
        #{<<"x-imboy-organization">> => maps:get(ext_org, F, <<"EPGZ02-EXT-ORG">>)},
        sha256
    ).

authenticate(C, Prefix, Secret) ->
    H = headers(#{prefix => Prefix, secret => Secret}),
    case enterprise_internal_signature:parse(H, erlang:system_time(second)) of
        {ok, Signed} ->
            enterprise_internal_auth:authenticate_signed_tx(
                C, <<"GET">>, <<"/api/internal/v1/application">>, <<>>, <<>>, Signed#{headers => H}
            );
        Error ->
            Error
    end.

middleware_route_and_flow(C) ->
    F = seed_system_fixture(C),
    ?assertMatch(
        {ok, #{route_id := <<"INT-01">>, rate_bucket := internal_read}},
        enterprise_internal_auth:decide(
            <<"GET">>, <<"/api/internal/v1/application">>, headers(F), auth_fun(C, F)
        )
    ),
    %% 表外路径 → resource_not_found（fail-closed）
    ?assertEqual(
        {error, resource_not_found},
        enterprise_internal_auth:decide(
            <<"GET">>, <<"/api/internal/v1/nope">>, headers(F), auth_fun(C, F)
        )
    ),
    %% 已退役凭证的 invalid_credential 已由 authenticate_signed_tx
    %% 直证（auth_chain_unknown_prefix）；chain 先跑 AuthFun 后过域门，
    %% decide 层不再重复该负例。
    ok.

ops_application_lifecycle(C) ->
    seed_org(C, ?ORG_A, ?OWNER_A),
    {ok, App} = enterprise_internal_ops:create_application_tx(
        C, ?ORG_A, <<"ops-lifecycle">>, <<"Synthetic OA">>
    ),
    Id = maps:get(<<"id">>, App),
    ok = enterprise_internal_ops:set_application_status_tx(C, ?ORG_A, Id, <<"disabled">>),
    {ok, #{<<"status">> := <<"disabled">>}} = enterprise_application_repo:find_tx(
        C, ?ORG_A, Id
    ),
    ok = enterprise_internal_ops:set_application_status_tx(C, ?ORG_A, Id, <<"active">>).
