%% enterprise_integration_key_lifecycle_pg_tests
%% R03（IMBOY_Internal_API_ROOT）— 系统密钥生命周期 ops/admin-logic 层
%% 真库集成测试（复用 intbe02 http 夹具：真实 PG + 连接池 + Journal 配方）。
%%
%% 覆盖（TASKS.json R03 验收：新签、轮换、停用、过期和吊销可验证）：
%%   ① GI-02 create_system：首密钥 secret_once 六字段合同（BE01 §0.1），
%%      credential 形如 ibs_<id>.<secret>；明文不落库（signing_secret AEAD）。
%%   ② GI-05 list_keys：只回元数据，任何行值不含明文 secret。
%%   ③ GI-07 rotate：旧 key 原子 revoked + 新 key active（同事务提交态），
%%      rotated_from_prefix 正确；认证探针旧 secret 必拒、新 secret 必过。
%%   ④ GI-08 revoke：ok；二次 revoke → not_active（幂等语义）；吊销后
%%      enterprise_credential_revision 快照 <<0>>（fence/缓存失效源）。
%%   ⑤ 过期：issue 带 past expires_at → 认证探针 credential_expired。
%%   ⑥ GI-04 系统停用：错误 expected_version → version_conflict；停用后
%%      认证探针 integration_system_disabled。
%%   ⑦ 旧密钥不升权：enterprise_integration_access_key 无权限/根列——
%%      权限只由生命周期状态 + 路由 domain 门决定（R01 冻结契约 §3.2）。
%%
%% 认证探针走 authenticate_signed_tx（认证层，below 路由域门），ibs_ 域
%% 必带 X-Imboy-Organization + confirmed 绑定（SQL 直插模拟已确认态，
%% 沿 enterprise_internal_auth_domain_dispatch_tests 配方）。

-module(enterprise_integration_key_lifecycle_pg_tests).

-include_lib("eunit/include/eunit.hrl").

%%%===================================================================
%%% Suite
%%%===================================================================

key_lifecycle_test_() ->
    isolated_pg_fixture:test_with_journal(fun fixture/0).

fixture() ->
    {timeout, 900, {setup, fun setup/0, fun teardown/1, fun build_cases/1}}.

setup() ->
    State0 = intbe02_sso_support:setup_all(),
    try
        {ok, Created} = enterprise_integration_admin_logic:create_system(
            #{
                name => <<"intapi03-lifecycle-sys">>,
                display_name => <<"INTAPI03 Lifecycle System">>
            },
            #{account => <<"intapi03-lane">>}
        ),
        SysId = binary_to_integer(
            maps:get(<<"id">>, maps:get(<<"system">>, Created))
        ),
        %% GI-02 创建默认 draft（migration 298 DEFAULT 'draft'）；密钥认证
        %% 要求系统 active——setup 先走 GI-04 CAS 激活（draft→active）。
        Version = configuration_version(maps:get(conn, State0), SysId),
        ok = enterprise_integration_admin_logic:set_system_status(
            SysId, Version, <<"active">>, #{account => <<"intapi03-lane">>}
        ),
        State0#{lc_sys => SysId, lc_created => Created}
    catch
        Class:Reason:Stack ->
            intbe02_http_support:teardown_all(State0),
            inttest_marker_db:release(State0),
            erlang:raise(Class, Reason, Stack)
    end.

teardown(State) ->
    try
        intbe02_http_support:teardown_all(State)
    after
        inttest_marker_db:release(State)
    end.

build_cases(State) ->
    C = maps:get(conn, State),
    SysId = maps:get(lc_sys, State),
    [
        {"create_system_secret_once_contract", t_secret_once_contract(State)},
        {"list_keys_metadata_no_secret", t_list_no_secret(State)},
        {"rotate_atomic_and_auth_swap", t_rotate(State)},
        {"revoke_idempotent_fence_stale", t_revoke(State)},
        {"expired_key_rejected", t_expired(State)},
        {"system_status_cas_disable_blocks", t_disable(State)},
        {"schema_no_privilege_column", t_no_privilege_column(C)},
        {"final_state_consistent", final_state_consistent(C, SysId)}
    ].

%%%===================================================================
%%% ① GI-02 secret_once 合同
%%%===================================================================

t_secret_once_contract(State) ->
    ?_test(begin
        Created = maps:get(lc_created, State),
        #{<<"system">> := Sys, <<"secret_once">> := Once} = Created,
        %% GI-02 合同：创建即 draft（激活走 GI-04 CAS，setup 已激活本系统）
        ?assertEqual(<<"draft">>, maps:get(<<"status">>, Sys)),
        SixKeys = lists:sort(maps:keys(Once)),
        ?assertEqual(
            lists:sort([
                <<"key_id">>,
                <<"credential_prefix">>,
                <<"credential">>,
                <<"expires_at">>,
                <<"mode">>,
                <<"rotated_from_prefix">>
            ]),
            SixKeys
        ),
        Credential = maps:get(<<"credential">>, Once),
        %% ibs_<id>.<secret> 形态：前缀段即 credential_prefix
        ?assertMatch(<<"ibs_", _/binary>>, Credential),
        PrefixPart = hd(binary:split(Credential, <<".">>)),
        ?assertEqual(maps:get(<<"credential_prefix">>, Once), PrefixPart),
        ?assertEqual(<<"issue">>, maps:get(<<"mode">>, Once)),
        ?assertEqual(null, maps:get(<<"rotated_from_prefix">>, Once)),
        ?assertEqual(null, maps:get(<<"expires_at">>, Once)),
        %% 明文不落库：find_by_id_tx 投影无 signing_secret（AEAD 列不出仓），
        %% 且行内任何值 ≠ 明文 secret；认证探针成功 = AEAD 存储可解密验签
        KeyId = binary_to_integer(maps:get(<<"key_id">>, Once)),
        Secret = secret_of(Credential),
        C = maps:get(conn, State),
        {ok, _, Row} = find_key(C, KeyId),
        ?assertNot(is_map_key(<<"signing_secret">>, Row)),
        lists:foreach(
            fun({_K, V}) -> ?assertNotEqual(Secret, V) end,
            maps:to_list(Row)
        ),
        %% 该 credential 当前可通过认证（fresh secret 生效）
        ?assertMatch({ok, _}, probe(State, PrefixPart, Secret)),
        ok
    end).

%%%===================================================================
%%% ② GI-05 元数据无明文
%%%===================================================================

t_list_no_secret(State) ->
    ?_test(begin
        SysId = maps:get(lc_sys, State),
        {ok, Rows} = enterprise_integration_ops:list_keys(SysId),
        ?assert(length(Rows) >= 1),
        Created = maps:get(lc_created, State),
        Secret = secret_of(
            maps:get(
                <<"credential">>,
                maps:get(<<"secret_once">>, Created)
            )
        ),
        lists:foreach(
            fun(Row) ->
                ?assert(is_binary(maps:get(<<"credential_prefix">>, Row))),
                ?assertNot(is_map_key(<<"signing_secret">>, Row)),
                lists:foreach(
                    fun({_K, V}) -> ?assertNotEqual(Secret, V) end,
                    maps:to_list(Row)
                )
            end,
            Rows
        ),
        ok
    end).

%%%===================================================================
%%% ③ GI-07 轮换原子性 + 认证换血
%%%===================================================================

t_rotate(State) ->
    ?_test(begin
        SysId = maps:get(lc_sys, State),
        {ok, Issued} = enterprise_integration_admin_logic:issue_key(
            SysId, undefined, #{account => <<"intapi03-lane">>}
        ),
        Old = maps:get(<<"secret_once">>, Issued),
        OldKey = binary_to_integer(maps:get(<<"key_id">>, Old)),
        OldPrefix = maps:get(<<"credential_prefix">>, Old),
        OldSecret = secret_of(maps:get(<<"credential">>, Old)),
        {ok, Rotated} = enterprise_integration_admin_logic:rotate_key(
            SysId, OldKey, undefined, #{account => <<"intapi03-lane">>}
        ),
        New = maps:get(<<"secret_once">>, Rotated),
        NewKey = binary_to_integer(maps:get(<<"key_id">>, New)),
        NewPrefix = maps:get(<<"credential_prefix">>, New),
        ?assertNotEqual(OldKey, NewKey),
        ?assertNotEqual(OldPrefix, NewPrefix),
        ?assertEqual(OldPrefix, maps:get(<<"rotated_from_prefix">>, New)),
        ?assertEqual(<<"rotate">>, maps:get(<<"mode">>, New)),
        %% 提交态：旧 revoked + 新 active（同事务两行终态）
        C = maps:get(conn, State),
        {ok, _, OldRow} = find_key(C, OldKey),
        {ok, _, NewRow} = find_key(C, NewKey),
        ?assertEqual(<<"revoked">>, maps:get(<<"status">>, OldRow)),
        ?assertEqual(<<"active">>, maps:get(<<"status">>, NewRow)),
        %% 认证换血：旧 secret 必拒、新 secret 必过
        ?assertEqual(
            {error, invalid_credential},
            probe(State, OldPrefix, OldSecret)
        ),
        ?assertMatch(
            {ok, _},
            probe(State, NewPrefix, secret_of(maps:get(<<"credential">>, New)))
        ),
        ok
    end).

%%%===================================================================
%%% ④ GI-08 吊销幂等 + fence 失效
%%%===================================================================

t_revoke(State) ->
    ?_test(begin
        SysId = maps:get(lc_sys, State),
        {ok, Issued} = enterprise_integration_admin_logic:issue_key(
            SysId, undefined, #{account => <<"intapi03-lane">>}
        ),
        Once = maps:get(<<"secret_once">>, Issued),
        KeyId = binary_to_integer(maps:get(<<"key_id">>, Once)),
        Prefix = maps:get(<<"credential_prefix">>, Once),
        Secret = secret_of(maps:get(<<"credential">>, Once)),
        ?assertMatch({ok, _}, probe(State, Prefix, Secret)),
        C = maps:get(conn, State),
        ?assertEqual({ok, <<1>>}, revoke_fence_snapshot(C, KeyId)),
        ok = enterprise_integration_admin_logic:revoke_key(
            SysId, KeyId, #{account => <<"intapi03-lane">>}
        ),
        ?assertEqual(
            {error, not_active},
            enterprise_integration_admin_logic:revoke_key(
                SysId, KeyId, #{account => <<"intapi03-lane">>}
            )
        ),
        %% 吊销后：认证必拒 + fence 快照 <<0>>（授权/缓存失效源）
        ?assertEqual({error, invalid_credential}, probe(State, Prefix, Secret)),
        ?assertEqual({ok, <<0>>}, revoke_fence_snapshot(C, KeyId)),
        ok
    end).

%%%===================================================================
%%% ⑤ 过期
%%%===================================================================

t_expired(State) ->
    ?_test(begin
        SysId = maps:get(lc_sys, State),
        {ok, Issued} = enterprise_integration_admin_logic:issue_key(
            SysId, <<"2020-01-01T00:00:00Z">>, #{account => <<"intapi03-lane">>}
        ),
        Once = maps:get(<<"secret_once">>, Issued),
        ?assertEqual(<<"2020-01-01T00:00:00Z">>, maps:get(<<"expires_at">>, Once)),
        ?assertEqual(
            {error, credential_expired},
            probe(
                State,
                maps:get(<<"credential_prefix">>, Once),
                secret_of(maps:get(<<"credential">>, Once))
            )
        ),
        ok
    end).

%%%===================================================================
%%% ⑥ GI-04 系统停用 CAS
%%%===================================================================

t_disable(State) ->
    ?_test(begin
        SysId = maps:get(lc_sys, State),
        C = maps:get(conn, State),
        Version = configuration_version(C, SysId),
        %% 错误 expected_version → version_conflict（不动状态）
        ?assertEqual(
            {error, version_conflict},
            enterprise_integration_admin_logic:set_system_status(
                SysId, Version + 100, <<"disabled">>, #{account => <<"intapi03-lane">>}
            )
        ),
        ?assertEqual(<<"active">>, system_status(C, SysId)),
        %% 正确 CAS 停用 → 认证探针 integration_system_disabled
        ok = enterprise_integration_admin_logic:set_system_status(
            SysId, Version, <<"disabled">>, #{account => <<"intapi03-lane">>}
        ),
        {ok, Issued} = enterprise_integration_admin_logic:issue_key(
            SysId, undefined, #{account => <<"intapi03-lane">>}
        ),
        Once = maps:get(<<"secret_once">>, Issued),
        ?assertEqual(
            {error, integration_system_disabled},
            probe(
                State,
                maps:get(<<"credential_prefix">>, Once),
                secret_of(maps:get(<<"credential">>, Once))
            )
        ),
        %% 恢复 active（后续用例共享该系统）
        Version2 = configuration_version(C, SysId),
        ok = enterprise_integration_admin_logic:set_system_status(
            SysId, Version2, <<"active">>, #{account => <<"intapi03-lane">>}
        ),
        ok
    end).

%%%===================================================================
%%% ⑦ 无权限列（旧密钥不升权的 schema 前提）
%%%===================================================================

t_no_privilege_column(C) ->
    ?_test(begin
        {ok, Cols} = elib_pg:query(
            C,
            <<
                "SELECT column_name FROM information_schema.columns"
                " WHERE table_name = 'enterprise_integration_access_key'"
            >>,
            []
        ),
        Names = [maps:get(<<"column_name">>, R) || R <- Cols],
        ?assertEqual(
            [],
            [
                N
             || N <- Names,
                has_substr(N, <<"priv">>) orelse
                    has_substr(N, <<"root">>) orelse
                    has_substr(N, <<"scope">>)
            ]
        ),
        %% 生命周期状态列在（权限只由它决定）
        ?assert(lists:member(<<"status">>, Names)),
        ok
    end).

%%%===================================================================
%%% 终态一致性（轮换/吊销/停用全部落库后审计与行数核对）
%%%===================================================================

final_state_consistent(C, SysId) ->
    ?_test(begin
        {ok, AuditRows} = elib_pg:query(
            C,
            <<
                "SELECT action, count(*)::int AS n FROM enterprise_audit_event"
                " WHERE resource_type = 'enterprise_integration_system'"
                "   AND resource_id = $1 GROUP BY action"
            >>,
            [SysId]
        ),
        ByAction = #{maps:get(<<"action">>, R) => maps:get(<<"n">>, R) || R <- AuditRows},
        ?assert(maps:get(<<"integration_system_created">>, ByAction, 0) >= 1),
        ?assert(maps:get(<<"integration_key_issued">>, ByAction, 0) >= 3),
        ?assert(maps:get(<<"integration_key_rotated">>, ByAction, 0) >= 1),
        ?assert(maps:get(<<"integration_key_revoked">>, ByAction, 0) >= 1),
        {ok, KeyRows} = elib_pg:query(
            C,
            <<
                "SELECT status, count(*)::int AS n FROM enterprise_integration_access_key"
                " WHERE integration_system_id = $1 GROUP BY status"
            >>,
            [SysId]
        ),
        ByStatus = #{maps:get(<<"status">>, R) => maps:get(<<"n">>, R) || R <- KeyRows},
        %% 恢复 active 后仍有 active key（disable 用例签发的 key）
        ?assert(maps:get(<<"active">>, ByStatus, 0) >= 1),
        %% revoked 至少 2（轮换旧 key + 显式吊销 key）
        ?assert(maps:get(<<"revoked">>, ByStatus, 0) >= 2),
        ok
    end).

%%%===================================================================
%%% Helpers
%%%===================================================================

secret_of(Credential) ->
    [_, Secret] = binary:split(Credential, <<".">>),
    Secret.

has_substr(Name, Sub) ->
    binary:match(Name, Sub) =/= nomatch.

find_key(C, KeyId) ->
    %% 统一 3 元组包装（repo 原生 {ok, Row}；not_found 归一 {ok, not_found, []}）
    case enterprise_integration_access_key_repo:find_by_id_tx(C, KeyId) of
        {ok, Row} -> {ok, found, Row};
        {error, not_found} -> {ok, not_found, []}
    end.

revoke_fence_snapshot(C, KeyId) ->
    enterprise_credential_revision:snapshot_tx(C, integration_system, KeyId).

configuration_version(C, SysId) ->
    {ok, [Row]} = elib_pg:query(
        C,
        <<"SELECT configuration_version FROM enterprise_integration_system WHERE id = $1">>,
        [SysId]
    ),
    maps:get(<<"configuration_version">>, Row).

system_status(C, SysId) ->
    {ok, [Row]} = elib_pg:query(
        C,
        <<"SELECT status FROM enterprise_integration_system WHERE id = $1">>,
        [SysId]
    ),
    maps:get(<<"status">>, Row).

%% ibs_ 认证探针：直连 authenticate_signed_tx（认证层；路由域门在 decide 之上）。
%% 必带 X-Imboy-Organization + confirmed 绑定（seed_binding 直插）。
probe(State, Prefix, Secret) ->
    %% run_auth 同构：占位头 → 签名 → **最终头二次 parse**（verify/6 比对的
    %% signature 字段取自 parse 时提取的头，不重 parse 则仍是占位符 64 零）。
    C = maps:get(conn, State),
    Org = ensure_binding(State),
    Nonce = binary:encode_hex(crypto:strong_rand_bytes(16), lowercase),
    Headers0 = #{
        <<"x-imboy-credential">> => Prefix,
        <<"x-imboy-timestamp">> => integer_to_binary(erlang:system_time(second)),
        <<"x-imboy-nonce">> => Nonce,
        <<"x-imboy-signature">> => <<"sha256=", (binary:copy(<<"0">>, 64))/binary>>,
        <<"x-imboy-organization">> => Org
    },
    {ok, Signed0} = enterprise_internal_signature:parse(Headers0, erlang:system_time(second)),
    Hex = enterprise_internal_signature:sign(
        Secret,
        <<"GET">>,
        <<"/api/internal/v1/application">>,
        <<>>,
        <<>>,
        Signed0#{headers => Headers0}
    ),
    FinalHeaders = Headers0#{<<"x-imboy-signature">> => <<"sha256=", Hex/binary>>},
    {ok, Signed} = enterprise_internal_signature:parse(FinalHeaders, erlang:system_time(second)),
    enterprise_internal_auth:authenticate_signed_tx(
        C,
        <<"GET">>,
        <<"/api/internal/v1/application">>,
        <<>>,
        <<>>,
        Signed#{headers => FinalHeaders}
    ).

%% 每测试进程一次：种自有 org + confirmed 绑定（沿 dispatch 套件 seed_org/
%% seed_binding 配方；不依赖其他夹具残留的组织行）。
ensure_binding(State) ->
    case erlang:get(lc_ext_org) of
        undefined ->
            C = maps:get(conn, State),
            SysId = maps:get(lc_sys, State),
            ExtOrg = <<"INTAPI03-EXT-ORG">>,
            OwnerUid = 975900 + erlang:unique_integer([positive, monotonic]),
            OrgId = 975800 + erlang:unique_integer([positive, monotonic]),
            {ok, _} = elib_pg:query(
                C,
                <<
                    "INSERT INTO \"user\" (id, password, account, reg_ip, reg_cosv)"
                    " VALUES ($1, 'x', $2, '127.0.0.1', 'x')"
                >>,
                [OwnerUid, <<"intapi03_bind_owner_", (integer_to_binary(OwnerUid))/binary>>]
            ),
            {ok, _} = elib_pg:query(
                C,
                <<
                    "INSERT INTO organization"
                    " (id, name, owner_id, status, branding, settings, created_at, updated_at)"
                    " VALUES ($1, 'intapi03_org', $2, 'active', '{}'::jsonb, '{}'::jsonb,"
                    "  CURRENT_TIMESTAMP, CURRENT_TIMESTAMP)"
                >>,
                [OrgId, OwnerUid]
            ),
            {ok, _} = elib_pg:query(
                C,
                <<
                    "INSERT INTO enterprise_integration_org_binding"
                    " (system_id, external_organization_id, organization_id, enabled,"
                    "  authorization_expires_at, confirmed_owner_user_id, confirmed_at)"
                    " VALUES ($1, $2, $3, true,"
                    "  CURRENT_TIMESTAMP + INTERVAL '30 days', $4, CURRENT_TIMESTAMP)"
                >>,
                [SysId, ExtOrg, OrgId, OwnerUid]
            ),
            erlang:put(lc_ext_org, ExtOrg),
            ExtOrg;
        Org ->
            Org
    end.
