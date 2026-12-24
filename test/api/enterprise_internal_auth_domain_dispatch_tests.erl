%% enterprise_internal_auth_domain_dispatch_tests
%% BE03 (RUN IMBOY_APP_DECOUPLING_20261203_RUN01) — 双凭证域认证分派
%% （ADR-01 前缀确定性路由 + SD-01/REV-SD01 org 解析）真库集成测试
%% （一次性 marker 库配方，env 前缀 BE03_INTTEST）。
%%
%% oracle 覆盖（手术图 §A + PLAN §10 负例 #1-#6 + PREP-09 fixture）：
%%   ⓪ 空库全量 up 到 >= 00000299 且 dirty=false（绑定表随链落地）
%%   ① parse 前缀分派（纯）：仅 ibs_→integration_system（其余前缀拒绝）/
%%      未知前缀与非法字符集 → invalid_credential；两域 canonical 隔离
%%      （同 secret 同请求，不同前缀签名必然不同——prefix 是 canonical 第 3 行）
%%   ② App 域回归钉（ADR-10）：App credential 认证 Ctx = 七历史键逐字不动
%%      + 追加 source_kind=application / source_id=application_id；nonce 恰 1 行；
%%      last_used 触碰
%%   ③ ibs_ 全链 happy path：Ctx 平行键集（无 application_id /
%%      application_organization_id / application_key），organization_id 经绑定
%%      解析为内部 org；nonce 恰 1 行；key last_used 触碰
%%   ④ 未知 key id 双域各拒（负例 #1；0NONCE）
%%   ⑤ 跨域 secret 隔离（负例 #2）：App secret 签 ibs_ 前缀（及反向）必拒
%%   ⑥ timestamp 过窗双域同罚（负例 #3，纯 parse 层）
%%   ⑦ nonce 重放拒绝 + 跨 key 同 nonce 不误伤（负例 #4；00000300 三元组
%%      (credential_domain, credential_id, nonce) 作用域——PREP-03 §A.7 零
%%      schema 备选被 nonce 表 App-FK 事实否定，已在 auth 侧记录选型修正）
%%   ⑧ revoked → invalid_credential；过期 → credential_expired（负例 #5）
%%   ⑨ system disabled → integration_system_disabled（专用码，403）
%%   ⑩ ibs_ X-Imboy-Organization 必填 + 形态（缺/空/>255B/控制字符 →
%%      invalid_request；判定先于绑定解析与 nonce 预留 → 0NONCE）
%%   ⑪ 绑定负例合流（负例 #7/#8/#10 + anti-oracle）：未绑定 / 待确认 /
%%      disabled / 过期 / 他系统绑定 → 一律 organization_boundary_violation
%%      （不可区分，不给 oracle）；org archived → 边界拒
%%   ⑫ 路由域门（decide 级注入）：integration Ctx 打 App 路由 →
%%      resource_not_found；App Ctx 打 App 路由 → 照常放行（回归钉）
%%   ⑬ 幂等 advisory 锁键 source 作用域：双域 serialize_tx 均 ok
%%
%% marker 库供给失败（环境/配置/迁移任一不可用）显式 FAIL，无静默 skip。

-module(enterprise_internal_auth_domain_dispatch_tests).

-include_lib("eunit/include/eunit.hrl").
-include_lib("epgsql/include/epgsql.hrl").

%%%===================================================================
%%% Fixture（984 段独立 ID，与 987/988/989/991/992/993/995 段互不冲突）
%%%===================================================================

-define(OWNER_A, 984001).
-define(ORG_A, 984101).
-define(ORG_B, 984102).
-define(ORG_C, 984103).
-define(ORG_D, 984104).
-define(RATE_CFG, #{internal_read => 1000, internal_write => 1000, internal_sso => 1000}).

-define(APP_SECRET, <<"be03_app_high_entropy_secret_0123456789">>).
-define(SYS_A_KEY_SECRET, <<"be03_sysA_key_secret_0123456789abcdef">>).
-define(SYS_A_KEY2_SECRET, <<"be03_sysA_key2_secret_fedcba9876543210">>).
-define(SYS_B_KEY_SECRET, <<"be03_sysB_key_secret_9876543210abcdef">>).

%%%===================================================================
%%% Suite
%%%===================================================================

auth_domain_dispatch_test_() ->
    {timeout, 1800,
        {setup, fun setup_conn/0, fun close_conn/1, fun(State) ->
            C = maps:get(conn, State),
            [
                {"empty_db_full_up_reaches_head", empty_db_full_up_test(C)},
                {"parse_dual_prefix_dispatch", parse_dispatch_test()},
                {"app_ctx_regression_pin", with_tx(C, fun t_app_ctx_regression/1)},
                {"integration_happy_path", with_tx(C, fun t_integration_happy_path/1)},
                {"unknown_key_id_per_domain", with_tx(C, fun t_unknown_prefix/1)},
                {"cross_domain_secret_isolation", with_tx(C, fun t_cross_domain_isolation/1)},
                {"timestamp_window_both_domains", timestamp_window_test()},
                {"nonce_replay_and_cross_key", with_tx(C, fun t_nonce_replay/1)},
                {"revoked_and_expired_keys", with_tx(C, fun t_revoked_expired/1)},
                {"system_disabled_rejected", with_tx(C, fun t_system_disabled/1)},
                {"organization_required_and_shape", with_tx(C, fun t_org_required/1)},
                {"binding_negatives_no_oracle", with_tx(C, fun t_binding_negatives/1)},
                {"route_domain_gate", route_domain_gate_test()},
                {"route_domain_flip_be15c1_ibs_legs", with_tx(C, fun t_route_domain_flip_be15c1/1)},
                {"serialize_lock_source_scope", with_tx(C, fun t_serialize_lock/1)}
            ]
        end}}.

setup_conn() ->
    try
        elib_tsid:init(#{dc_id => 1, node_id => 1, dc_bits => 3})
    catch
        _:_ -> ok
    end,
    {ok, _} = application:ensure_all_started(throttle),
    application:set_env(imboy, enterprise_internal_rate_limits, ?RATE_CFG),
    State = inttest_marker_db:provision(
        #{
            env_prefix => <<"BE03_INTTEST">>,
            connect_extra => #{codecs => [{epgsql_codec_rfc3339_bin, []}]},
            candidate_template => true
        }
    ),
    PreviousSigningKey = application:get_env(imboy, postgre_aes_key),
    application:set_env(imboy, postgre_aes_key, crypto:strong_rand_bytes(32)),
    State#{previous_internal_signing_key => PreviousSigningKey}.

close_conn(State) ->
    application:unset_env(imboy, enterprise_internal_rate_limits),
    inttest_marker_db:release(State),
    case maps:get(previous_internal_signing_key, State) of
        {ok, PreviousSigningKey} -> application:set_env(imboy, postgre_aes_key, PreviousSigningKey);
        undefined -> application:unset_env(imboy, postgre_aes_key)
    end,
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

one(C, Sql, Params) ->
    case elib_pg:query(C, Sql, Params) of
        {ok, [Row]} -> Row;
        {ok, Rows} -> erlang:error({unexpected_rows, length(Rows), Sql});
        {error, Reason} -> erlang:error({sql_error, Reason, Sql})
    end.

%%%===================================================================
%%% 种子（每用例独立建，BEGIN...ROLLBACK 不留数据）
%%%===================================================================

seed_org(C, OrgId, OwnerUid) ->
    exec(C, [
        <<"INSERT INTO \"user\" (id, password, account, reg_ip, reg_cosv) VALUES (">>,
        integer_to_binary(OwnerUid),
        ", 'x', 't984_owner_",
        integer_to_binary(OwnerUid),
        <<"', '127.0.0.1', 'x')">>
    ]),
    exec(C, [
        <<"INSERT INTO organization (id, name, owner_id, status, branding, settings, created_at, updated_at) VALUES (">>,
        integer_to_binary(OrgId),
        ", 't984_org', ",
        integer_to_binary(OwnerUid),
        <<", 'active', '{}'::jsonb, '{}'::jsonb, CURRENT_TIMESTAMP, CURRENT_TIMESTAMP)">>
    ]).

seed_app_fixture(C) ->
    seed_org(C, ?ORG_A, ?OWNER_A),
    {ok, App} = enterprise_internal_ops:create_application_tx(
        C, ?ORG_A, <<"be03-oa">>, <<"BE03 synthetic OA"/utf8>>
    ),
    AppId = maps:get(<<"id">>, App),
    {ok, #{credential_id := CredId, credential := Full}} =
        legacy_app_credential_fixture:issue_tx(C, ?ORG_A, AppId, ?APP_SECRET, undefined),
    [Prefix, Secret] = binary:split(Full, <<".">>),
    #{org => ?ORG_A, app_id => AppId, credential_id => CredId, prefix => Prefix, secret => Secret}.

seed_system(C, Name) ->
    {ok, Sys} = enterprise_integration_ops:create_system_tx(C, Name, <<"BE03 系统"/utf8>>, null),
    SysId = maps:get(<<"id">>, Sys),
    1 = maps:get(<<"configuration_version">>, Sys),
    ok = enterprise_integration_ops:set_system_status_cas_tx(C, SysId, 1, <<"active">>),
    SysId.

seed_key(C, SysId, Secret) ->
    {ok, Issued} = enterprise_integration_ops:issue_key_tx(C, SysId, Secret, undefined, null),
    Issued.

%% 确认态绑定（confirmed_owner_user_id 仅 /api/adm 语义；测试直插模拟已确认态）。
seed_binding(C, SysId, ExternalOrgId, OrgId, Enabled, ExpiresAt) ->
    %% node 内单调唯一，套件内绝不撞（套件各自随机 marker 库，无跨套件冲突面）
    OwnerUid = 984900 + erlang:unique_integer([positive, monotonic]),
    exec(C, [
        <<"INSERT INTO \"user\" (id, password, account, reg_ip, reg_cosv) VALUES (">>,
        integer_to_binary(OwnerUid),
        ", 'x', 't984_bind_owner_",
        integer_to_binary(OwnerUid),
        <<"', '127.0.0.1', 'x')">>
    ]),
    OrgCol =
        case OrgId of
            undefined -> <<"NULL">>;
            _ -> integer_to_binary(OrgId)
        end,
    ConfirmedCol =
        case OrgId of
            undefined -> <<"NULL, NULL">>;
            _ -> [integer_to_binary(OwnerUid), <<", CURRENT_TIMESTAMP">>]
        end,
    EnabledCol =
        case Enabled of
            true -> <<"true">>;
            false -> <<"false">>
        end,
    ExpCol =
        case ExpiresAt of
            undefined -> <<"NULL">>;
            past -> <<"CURRENT_TIMESTAMP - INTERVAL '1 hour'">>;
            future -> <<"CURRENT_TIMESTAMP + INTERVAL '30 days'">>
        end,
    exec(C, [
        <<
            "INSERT INTO enterprise_integration_org_binding "
            "(system_id, external_organization_id, organization_id, enabled, "
            "authorization_expires_at, confirmed_owner_user_id, confirmed_at) VALUES ("
        >>,
        integer_to_binary(SysId),
        <<", '">>,
        ExternalOrgId,
        <<"', ">>,
        OrgCol,
        <<", ">>,
        EnabledCol,
        <<", ">>,
        ExpCol,
        <<", ">>,
        ConfirmedCol,
        <<")">>
    ]).

%%%===================================================================
%%% 认证调用（直连事务闭包——沿 pg_tests 配方，不经连接池）
%%%===================================================================

%% 构造已签名的头组（本地 helper，可注入 timestamp 以测时间窗）。
signed_headers(CredentialPrefix, Secret, Method, Path, Query, Body, Extra, Timestamp) ->
    Nonce = binary:encode_hex(crypto:strong_rand_bytes(24), lowercase),
    Headers0 = maps:merge(
        #{
            <<"x-imboy-credential">> => CredentialPrefix,
            <<"x-imboy-timestamp">> => Timestamp,
            <<"x-imboy-nonce">> => Nonce,
            <<"x-imboy-signature">> =>
                <<"sha256=", (binary:copy(<<"0">>, 64))/binary>>
        },
        Extra
    ),
    case enterprise_internal_signature:parse(Headers0, erlang:system_time(second)) of
        {ok, Signed0} ->
            Hex = enterprise_internal_signature:sign(
                Secret, Method, Path, Query, Body, Signed0#{headers => Headers0}
            ),
            Headers0#{<<"x-imboy-signature">> => <<"sha256=", Hex/binary>>};
        {error, _} ->
            %% 已退役前缀不再进入签名解析；保留原头用于
            %% “拒绝且零副作用”断言。
            Headers0
    end.

auth_ibs(C, SysId0, ExternalOrg, Key) ->
    auth_ibs(C, SysId0, ExternalOrg, Key, <<"GET">>, <<"/api/internal/v1/application">>, #{}).

auth_ibs(C, _SysId0, ExternalOrg, Key, Method, Path, Extra) ->
    Prefix = maps:get(prefix, Key),
    Secret = maps:get(secret_once, Key),
    Headers =
        case ExternalOrg of
            undefined ->
                signed_headers(Prefix, Secret, Method, Path, <<>>, <<>>, Extra, now_ts());
            Org when is_binary(Org) ->
                signed_headers(
                    Prefix,
                    Secret,
                    Method,
                    Path,
                    <<>>,
                    <<>>,
                    Extra#{<<"x-imboy-organization">> => Org},
                    now_ts()
                )
        end,
    run_auth(C, Method, Path, Headers).

auth_app(C, F) ->
    Headers = signed_headers(
        maps:get(prefix, F),
        maps:get(secret, F),
        <<"GET">>,
        <<"/api/internal/v1/application">>,
        <<>>,
        <<>>,
        #{},
        now_ts()
    ),
    run_auth(C, <<"GET">>, <<"/api/internal/v1/application">>, Headers).

run_auth(C, Method, Path, Headers) ->
    case enterprise_internal_signature:parse(Headers, erlang:system_time(second)) of
        {ok, Signed} ->
            enterprise_internal_auth:authenticate_signed_tx(
                C, Method, Path, <<>>, <<>>, Signed#{headers => Headers}
            );
        Error ->
            Error
    end.

now_ts() ->
    integer_to_binary(erlang:system_time(second)).

%% 跨全表按 nonce 计数（未知前缀/绑定解析前拒绝路径的 0NONCE 断言——
%% credential 行不存在或未到 nonce 预留，任何域都不应有行）。
nonce_count_any(C, Nonce) ->
    {ok, Rows} = elib_pg:query(
        C,
        <<"SELECT count(*)::int AS n FROM enterprise_internal_request_nonce WHERE nonce = $1">>,
        [Nonce]
    ),
    maps:get(<<"n">>, hd(Rows)).

%% Nonce 行数按 (credential_id, nonce) 三元组作用域计数（00000300 后跨域
%% 同 nonce 各占各槽——断言「同 key 不重复插入」必须钉在 credential 维）。
nonce_count(C, CredId, Nonce) ->
    {ok, Rows} = elib_pg:query(
        C,
        <<
            "SELECT count(*)::int AS n FROM enterprise_internal_request_nonce "
            "WHERE credential_id = $1 AND nonce = $2"
        >>,
        [CredId, Nonce]
    ),
    maps:get(<<"n">>, hd(Rows)).

%%%===================================================================
%%% ⓪ 空库全量迁移
%%%===================================================================

empty_db_full_up_test(C) ->
    ?_test(begin
        {ok, Version, Dirty} = erlang_migrate:version(#{conn => C, dir => "priv/migrations"}),
        ?assertEqual(false, Dirty),
        ?assert(Version >= 300),
        ok
    end).

%%%===================================================================
%%% ① parse 双前缀分派（纯）
%%%===================================================================

parse_dispatch_test() ->
    ?_test(begin
        Now = erlang:system_time(second),
        H = fun(Prefix) ->
            #{
                <<"x-imboy-credential">> => Prefix,
                <<"x-imboy-timestamp">> => integer_to_binary(Now),
                <<"x-imboy-nonce">> => <<"dispatch_nonce_0123456789">>,
                <<"x-imboy-signature">> =>
                    <<"sha256=", (binary:copy(<<"0">>, 64))/binary>>
            }
        end,
        %% 旧前缀已彻底退役：不再进入 parse（无兼容解析入口）。
        ?assertEqual(
            {error, invalid_credential},
            enterprise_internal_signature:parse(H(<<"r10legacy_1001">>), Now)
        ),
        {ok, SysSigned} = enterprise_internal_signature:parse(H(<<"ibs_1001">>), Now),
        ?assertEqual(integration_system, maps:get(credential_domain, SysSigned)),
        %% 未知/异形前缀与非法字符集 → invalid_credential（禁 fallthrough）
        [
            ?assertEqual(
                {error, invalid_credential},
                enterprise_internal_signature:parse(H(Bad), Now)
            )
         || Bad <-
                [<<"ix_int_1001">>, <<"IX_INT_1001">>, <<"ibs_abc">>, <<"r10legacy_">>, <<"ibs_">>]
        ],
        %% canonical 绑定 prefix（第 3 行）：同 secret 下不同 prefix 签名必不同
        Sig1 = enterprise_internal_signature:sign(
            <<"k">>,
            <<"GET">>,
            <<"/p">>,
            <<>>,
            <<>>,
            SysSigned#{prefix => <<"r10legacy_1001">>, headers => H(<<"r10legacy_1001">>)}
        ),
        Sig2 = enterprise_internal_signature:sign(
            <<"k">>, <<"GET">>, <<"/p">>, <<>>, <<>>, SysSigned#{headers => H(<<"ibs_1001">>)}
        ),
        ?assertNotEqual(Sig1, Sig2),
        ok
    end).

%%%===================================================================
%%% ② App 域回归钉（ADR-10：七历史键逐字 + 追加双键）
%%%===================================================================

%% R04（IMBOY_Internal_API_ROOT）：旧前缀无兼容、无回退——即使是
%% 真实存在且 active 的应用凭证行也在认证分发处 fail-closed（invalid_credential
%% + 0NONCE + 不触 last_used）。取代原 App 域 Ctx 回归钉（其键集已不存在）。
t_app_ctx_regression(C) ->
    F = seed_app_fixture(C),
    Headers = signed_headers(
        maps:get(prefix, F),
        maps:get(secret, F),
        <<"GET">>,
        <<"/api/internal/v1/application">>,
        <<>>,
        <<>>,
        #{},
        now_ts()
    ),
    ?assertEqual(
        {error, invalid_credential},
        run_auth(C, <<"GET">>, <<"/api/internal/v1/application">>, Headers)
    ),
    Nonce = maps:get(<<"x-imboy-nonce">>, Headers),
    ?assertEqual(0, nonce_count(C, maps:get(credential_id, F), Nonce)),
    LastUsed = one(
        C,
        <<"SELECT last_used_at FROM enterprise_application_credential WHERE id = $1">>,
        [maps:get(credential_id, F)]
    ),
    ?assertEqual(null, maps:get(<<"last_used_at">>, LastUsed)),
    ok.

%%%===================================================================
%%% ③ ibs_ 全链 happy path（SD-01 解析 + Ctx 平行键集）
%%%===================================================================

t_integration_happy_path(C) ->
    seed_org(C, ?ORG_A, ?OWNER_A),
    SysId = seed_system(C, <<"be03-sys-a">>),
    Key = seed_key(C, SysId, ?SYS_A_KEY_SECRET),
    seed_binding(C, SysId, <<"EXT-OK">>, ?ORG_A, true, future),
    {ok, Ctx} = auth_ibs(C, SysId, <<"EXT-OK">>, Key),
    ?assertEqual(hmac, maps:get(authentication, Ctx)),
    ?assertEqual(integration_system, maps:get(source_kind, Ctx)),
    ?assertEqual(SysId, maps:get(source_id, Ctx)),
    ?assertEqual(?ORG_A, maps:get(organization_id, Ctx)),
    ?assertEqual(maps:get(key_id, Key), maps:get(credential_id, Ctx)),
    ?assertEqual(null, maps:get(principal_user_id, Ctx)),
    %% 不产 App 语义键（PRD §7.4 精神：不伪造 0/null 值）
    ?assertNot(maps:is_key(application_id, Ctx)),
    ?assertNot(maps:is_key(application_organization_id, Ctx)),
    ?assertNot(maps:is_key(application_key, Ctx)),
    ?assertEqual(
        [
            authentication,
            credential_id,
            integration_system_id,
            organization_id,
            principal_user_id,
            source_id,
            source_kind
        ],
        lists:sort(maps:keys(Ctx))
    ),
    %% BE13 域增补：system 腿 ctx 携带 integration_system_id（真源=ibs 行 id）
    ?assertEqual(SysId, maps:get(integration_system_id, Ctx)),
    %% nonce 恰 1 行 + key last_used 触碰（复用本头组跑一次成功认证）
    Headers = signed_headers(
        maps:get(prefix, Key),
        ?SYS_A_KEY_SECRET,
        <<"GET">>,
        <<"/api/internal/v1/application">>,
        <<>>,
        <<>>,
        #{<<"x-imboy-organization">> => <<"EXT-OK">>},
        now_ts()
    ),
    Nonce = maps:get(<<"x-imboy-nonce">>, Headers),
    {ok, Ctx2} = run_auth(C, <<"GET">>, <<"/api/internal/v1/application">>, Headers),
    ?assertEqual(?ORG_A, maps:get(organization_id, Ctx2)),
    ?assertEqual(1, nonce_count(C, maps:get(key_id, Key), Nonce)),
    LastUsed = one(
        C,
        <<"SELECT last_used_at FROM enterprise_integration_access_key WHERE id = $1">>,
        [maps:get(key_id, Key)]
    ),
    ?assertNotEqual(null, maps:get(<<"last_used_at">>, LastUsed)),
    ok.

%%%===================================================================
%%% ④ 未知 key id 双域各拒（负例 #1）
%%%===================================================================

t_unknown_prefix(C) ->
    seed_org(C, ?ORG_A, ?OWNER_A),
    SysId = seed_system(C, <<"be03-sys-u">>),
    Key = seed_key(C, SysId, ?SYS_A_KEY_SECRET),
    %% ibs_ 未知前缀（字符集合规但不存在）
    Headers = signed_headers(
        <<"ibs_999999999">>,
        ?SYS_A_KEY_SECRET,
        <<"GET">>,
        <<"/api/internal/v1/application">>,
        <<>>,
        <<>>,
        #{<<"x-imboy-organization">> => <<"EXT-OK">>},
        now_ts()
    ),
    ?assertEqual(
        {error, invalid_credential},
        run_auth(C, <<"GET">>, <<"/api/internal/v1/application">>, Headers)
    ),
    Nonce = maps:get(<<"x-imboy-nonce">>, Headers),
    ?assertEqual(0, nonce_count_any(C, Nonce)),
    %% App 域回归：旧前缀未知 id 同拒
    Headers2 = signed_headers(
        <<"r10legacy_999999999">>,
        ?APP_SECRET,
        <<"GET">>,
        <<"/api/internal/v1/application">>,
        <<>>,
        <<>>,
        #{},
        now_ts()
    ),
    ?assertEqual(
        {error, invalid_credential},
        run_auth(C, <<"GET">>, <<"/api/internal/v1/application">>, Headers2)
    ),
    ?assertEqual(0, nonce_count_any(C, maps:get(<<"x-imboy-nonce">>, Headers2))),
    %% 错域前缀（App id 伪装 ibs_）→ 系统域表查不到 → 同形拒绝
    Headers3 = signed_headers(
        <<"ibs_", (integer_to_binary(maps:get(key_id, Key)))/binary>>,
        ?APP_SECRET,
        <<"GET">>,
        <<"/api/internal/v1/application">>,
        <<>>,
        <<>>,
        #{<<"x-imboy-organization">> => <<"EXT-OK">>},
        now_ts()
    ),
    ?assertEqual(
        {error, invalid_credential},
        run_auth(C, <<"GET">>, <<"/api/internal/v1/application">>, Headers3)
    ),
    ok.

%%%===================================================================
%%% ⑤ 跨域 secret 隔离（负例 #2）
%%%===================================================================

t_cross_domain_isolation(C) ->
    F = seed_app_fixture(C),
    SysId = seed_system(C, <<"be03-sys-x">>),
    Key = seed_key(C, SysId, ?SYS_A_KEY_SECRET),
    seed_binding(C, SysId, <<"EXT-OK">>, ?ORG_A, true, future),
    Path = <<"/api/internal/v1/application">>,
    %% App secret 签 ibs_ 前缀（真实存在的 key 行）→ verify 必败
    H1 = signed_headers(
        maps:get(prefix, Key),
        ?APP_SECRET,
        <<"GET">>,
        Path,
        <<>>,
        <<>>,
        #{<<"x-imboy-organization">> => <<"EXT-OK">>},
        now_ts()
    ),
    ?assertEqual({error, invalid_credential}, run_auth(C, <<"GET">>, Path, H1)),
    %% ibs_ secret 签 App 前缀（真实存在）→ verify 必败
    H2 = signed_headers(
        maps:get(prefix, F), ?SYS_A_KEY_SECRET, <<"GET">>, Path, <<>>, <<>>, #{}, now_ts()
    ),
    ?assertEqual({error, invalid_credential}, run_auth(C, <<"GET">>, Path, H2)),
    ok.

%%%===================================================================
%%% ⑥ timestamp 过窗双域同罚（负例 #3，纯 parse 层）
%%%===================================================================

timestamp_window_test() ->
    ?_test(begin
        Now = erlang:system_time(second),
        H = fun(Prefix, Ts) ->
            #{
                <<"x-imboy-credential">> => Prefix,
                <<"x-imboy-timestamp">> => Ts,
                <<"x-imboy-nonce">> => <<"window_nonce_0123456789">>,
                <<"x-imboy-signature">> =>
                    <<"sha256=", (binary:copy(<<"0">>, 64))/binary>>
            }
        end,
        [
            ?assertEqual(
                {error, invalid_credential},
                enterprise_internal_signature:parse(H(P, Ts), Now)
            )
         || {P, Ts} <- [
                {<<"r10legacy_1001">>, integer_to_binary(Now - 400)},
                {<<"r10legacy_1001">>, integer_to_binary(Now + 400)},
                {<<"ibs_1001">>, integer_to_binary(Now - 400)},
                {<<"ibs_1001">>, integer_to_binary(Now + 400)}
            ]
        ],
        ok
    end).

%%%===================================================================
%%% ⑦ nonce 重放拒绝 + 跨 key 同 nonce 不误伤（负例 #4）
%%%===================================================================

t_nonce_replay(C) ->
    seed_org(C, ?ORG_A, ?OWNER_A),
    SysId = seed_system(C, <<"be03-sys-n">>),
    Key1 = seed_key(C, SysId, ?SYS_A_KEY_SECRET),
    Key2 = seed_key(C, SysId, ?SYS_A_KEY2_SECRET),
    seed_binding(C, SysId, <<"EXT-OK">>, ?ORG_A, true, future),
    Path = <<"/api/internal/v1/application">>,
    %% 同 (key, nonce, timestamp) 原样重放：首次 ok、二次 invalid_credential
    FixedNonce = binary:encode_hex(crypto:strong_rand_bytes(16), lowercase),
    Headers = #{
        <<"x-imboy-credential">> => maps:get(prefix, Key1),
        <<"x-imboy-timestamp">> => now_ts(),
        <<"x-imboy-nonce">> => FixedNonce,
        <<"x-imboy-signature">> => <<"sha256=", (binary:copy(<<"0">>, 64))/binary>>,
        <<"x-imboy-organization">> => <<"EXT-OK">>
    },
    {ok, Signed0} = enterprise_internal_signature:parse(Headers, erlang:system_time(second)),
    Hex = enterprise_internal_signature:sign(
        ?SYS_A_KEY_SECRET, <<"GET">>, Path, <<>>, <<>>, Signed0#{headers => Headers}
    ),
    SignedHeaders = Headers#{<<"x-imboy-signature">> => <<"sha256=", Hex/binary>>},
    {ok, _} = run_auth(C, <<"GET">>, Path, SignedHeaders),
    ?assertEqual({error, invalid_credential}, run_auth(C, <<"GET">>, Path, SignedHeaders)),
    ?assertEqual(1, nonce_count(C, maps:get(key_id, Key1), FixedNonce)),
    %% 跨 key 同 nonce 不误伤（三元组作用域：各 key 各占各槽）
    Headers2 = SignedHeaders#{<<"x-imboy-credential">> => maps:get(prefix, Key2)},
    {ok, Signed2_0} = enterprise_internal_signature:parse(Headers2, erlang:system_time(second)),
    Hex2 = enterprise_internal_signature:sign(
        ?SYS_A_KEY2_SECRET, <<"GET">>, Path, <<>>, <<>>, Signed2_0#{headers => Headers2}
    ),
    SignedHeaders2 = Headers2#{<<"x-imboy-signature">> => <<"sha256=", Hex2/binary>>},
    {ok, _} = run_auth(C, <<"GET">>, Path, SignedHeaders2),
    ?assertEqual(1, nonce_count(C, maps:get(key_id, Key2), FixedNonce)),
    ok.

%%%===================================================================
%%% ⑧ revoked / expired（负例 #5）
%%%===================================================================

t_revoked_expired(C) ->
    seed_org(C, ?ORG_A, ?OWNER_A),
    SysId = seed_system(C, <<"be03-sys-r">>),
    Key = seed_key(C, SysId, ?SYS_A_KEY_SECRET),
    seed_binding(C, SysId, <<"EXT-OK">>, ?ORG_A, true, future),
    Revoked = seed_key(C, SysId, <<"be03_revoked_key_secret_0123456789">>),
    ok = enterprise_integration_ops:revoke_key_tx(C, SysId, maps:get(key_id, Revoked)),
    Expired = seed_key(
        C,
        SysId,
        <<"be03_expired_key_secret_0123456789">>
    ),
    exec(C, [
        <<
            "UPDATE enterprise_integration_access_key SET expires_at = "
            "CURRENT_TIMESTAMP - INTERVAL '1 hour' WHERE id = "
        >>,
        integer_to_binary(maps:get(key_id, Expired))
    ]),
    Path = <<"/api/internal/v1/application">>,
    ?assertEqual(
        {error, invalid_credential},
        auth_ibs(C, SysId, <<"EXT-OK">>, Revoked, <<"GET">>, Path, #{})
    ),
    ?assertEqual(
        {error, credential_expired},
        auth_ibs(C, SysId, <<"EXT-OK">>, Expired, <<"GET">>, Path, #{})
    ),
    %% 对照腿：active key 照常通过
    ?assertMatch({ok, _}, auth_ibs(C, SysId, <<"EXT-OK">>, Key, <<"GET">>, Path, #{})),
    ok.

%%%===================================================================
%%% ⑨ system disabled → integration_system_disabled
%%%===================================================================

t_system_disabled(C) ->
    seed_org(C, ?ORG_A, ?OWNER_A),
    SysId = seed_system(C, <<"be03-sys-d">>),
    Key = seed_key(C, SysId, ?SYS_A_KEY_SECRET),
    seed_binding(C, SysId, <<"EXT-OK">>, ?ORG_A, true, future),
    ok = enterprise_integration_ops:set_system_status_cas_tx(C, SysId, 2, <<"disabled">>),
    ?assertEqual(
        {error, integration_system_disabled},
        auth_ibs(C, SysId, <<"EXT-OK">>, Key)
    ),
    ok.

%%%===================================================================
%%% ⑩ ibs_ X-Imboy-Organization 必填 + 形态（SD-01/REV-SD01）
%%%===================================================================

t_org_required(C) ->
    seed_org(C, ?ORG_A, ?OWNER_A),
    SysId = seed_system(C, <<"be03-sys-o">>),
    Key = seed_key(C, SysId, ?SYS_A_KEY_SECRET),
    seed_binding(C, SysId, <<"EXT-OK">>, ?ORG_A, true, future),
    Path = <<"/api/internal/v1/application">>,
    %% 缺头 → invalid_request（禁 App 式缺头回退选绑定）
    ?assertEqual({error, invalid_request}, auth_ibs(C, SysId, undefined, Key)),
    %% auth_ibs undefined 已构造缺头组——上面应拒；显式断言：
    H0 = signed_headers(
        maps:get(prefix, Key), ?SYS_A_KEY_SECRET, <<"GET">>, Path, <<>>, <<>>, #{}, now_ts()
    ),
    ?assertEqual({error, invalid_request}, run_auth(C, <<"GET">>, Path, H0)),
    ?assertEqual(0, nonce_count_any(C, maps:get(<<"x-imboy-nonce">>, H0))),
    %% 空值
    H1 = signed_headers(
        maps:get(prefix, Key),
        ?SYS_A_KEY_SECRET,
        <<"GET">>,
        Path,
        <<>>,
        <<>>,
        #{<<"x-imboy-organization">> => <<>>},
        now_ts()
    ),
    ?assertEqual({error, invalid_request}, run_auth(C, <<"GET">>, Path, H1)),
    ?assertEqual(0, nonce_count_any(C, maps:get(<<"x-imboy-nonce">>, H1))),
    %% 超 255 字节
    Long = binary:copy(<<"x">>, 256),
    H2 = signed_headers(
        maps:get(prefix, Key),
        ?SYS_A_KEY_SECRET,
        <<"GET">>,
        Path,
        <<>>,
        <<>>,
        #{<<"x-imboy-organization">> => Long},
        now_ts()
    ),
    ?assertEqual({error, invalid_request}, run_auth(C, <<"GET">>, Path, H2)),
    %% 控制字符
    H3 = signed_headers(
        maps:get(prefix, Key),
        ?SYS_A_KEY_SECRET,
        <<"GET">>,
        Path,
        <<>>,
        <<>>,
        #{<<"x-imboy-organization">> => <<"EXT\nOK">>},
        now_ts()
    ),
    ?assertEqual({error, invalid_request}, run_auth(C, <<"GET">>, Path, H3)),
    %% 对照腿：合法值放行
    ?assertMatch({ok, _}, auth_ibs(C, SysId, <<"EXT-OK">>, Key)),
    ok.

%%%===================================================================
%%% ⑪ 绑定负例合流（未绑定/待确认/禁用/过期/他系统；anti-oracle）
%%%===================================================================

t_binding_negatives(C) ->
    seed_org(C, ?ORG_A, ?OWNER_A),
    seed_org(C, ?ORG_B, ?OWNER_A + 1),
    seed_org(C, ?ORG_C, ?OWNER_A + 2),
    seed_org(C, ?ORG_D, ?OWNER_A + 3),
    SysA = seed_system(C, <<"be03-sys-na">>),
    SysB = seed_system(C, <<"be03-sys-nb">>),
    KeyA = seed_key(C, SysA, ?SYS_A_KEY_SECRET),
    KeyB = seed_key(C, SysB, ?SYS_B_KEY_SECRET),
    %% SYS-A：EXT-OK 正常 / EXT-PENDING 待确认 / EXT-DIS 禁用 / EXT-EXP 过期
    seed_binding(C, SysA, <<"EXT-OK">>, ?ORG_A, true, future),
    seed_binding(C, SysA, <<"EXT-PENDING">>, undefined, false, undefined),
    seed_binding(C, SysA, <<"EXT-DIS">>, ?ORG_B, false, future),
    seed_binding(C, SysA, <<"EXT-EXP">>, ?ORG_C, true, past),
    %% SYS-B：EXT-OTHER（他系统命名空间，SYS-A 未绑）
    seed_binding(C, SysB, <<"EXT-OTHER">>, ?ORG_D, true, future),
    Path = <<"/api/internal/v1/application">>,
    %% 无映射/pending(org 未钉)/他来源 → 同一 organization_boundary_violation。
    %% 第二轮契约：绑定字段（enabled/revoked/authorization_expires_at）不再
    %% 作为 Root 访问门；只有标识映射本身（system, external org -> org）参与。
    [
        ?assertEqual(
            {error, organization_boundary_violation},
            auth_ibs(C, SysA, Ext, KeyA, <<"GET">>, Path, #{})
        )
     || Ext <- [<<"EXT-RANDOM">>, <<"EXT-PENDING">>, <<"EXT-OTHER">>]
    ],
    ?assertMatch(
        {ok, #{organization_id := ?ORG_B}},
        auth_ibs(C, SysA, <<"EXT-DIS">>, KeyA, <<"GET">>, Path, #{})
    ),
    ?assertMatch(
        {ok, #{organization_id := ?ORG_C}},
        auth_ibs(C, SysA, <<"EXT-EXP">>, KeyA, <<"GET">>, Path, #{})
    ),
    %% 对照腿：SYS-B 打自己的 EXT-OTHER 通过（证明 EXT-OTHER 本身有效，
    %% SYS-A 的拒因严格限本来源作用域——负例 #9 隔离语义）
    ?assertMatch(
        {ok, #{organization_id := ?ORG_D}},
        auth_ibs(C, SysB, <<"EXT-OTHER">>, KeyB)
    ),
    %% org archived → 边界拒（organization status 门）
    exec(C, [
        <<"UPDATE organization SET status = 'archived' WHERE id = ">>,
        integer_to_binary(?ORG_A)
    ]),
    ?assertEqual(
        {error, organization_boundary_violation},
        auth_ibs(C, SysA, <<"EXT-OK">>, KeyA)
    ),
    ok.

%%%===================================================================
%%% ⑫ 路由域门（decide 级注入）
%%%===================================================================

route_domain_gate_test() ->
    ?_test(begin
        {ok, _} = application:ensure_all_started(throttle),
        ok = application:set_env(imboy, enterprise_internal_rate_limits, ?RATE_CFG),
        %% 隔离单套件 VM 不经过 imboy boot：三桶 scope 须本用例自装
        %% （boot_install 幂等：already_started/configuration_mismatch 均收敛）。
        %% 缺自装时 decide→rate_gate 走 INV-9 fail-closed（security_gate_closed）。
        ok = enterprise_internal_rate:boot_install(),
        Method = <<"GET">>,
        Path = <<"/api/internal/v1/application">>,
        H = intbe02_http_support:signed_headers(
            <<"ibs_1.synthetic-secret">>, Method, Path, <<>>, #{}, sha256
        ),
        %% 路由域门仍在：服务端认证产物 Ctx.source_kind=application 打任何已注册
        %% 路由 → resource_not_found（fail-closed 无 oracle）。真实历史前缀请求
        %% 已在 parse 阶段 invalid_credential，不能到达该门。
        AppCtx = #{
            authentication => hmac,
            source_kind => application,
            application_id => 1,
            organization_id => null
        },
        ?assertEqual(
            {error, resource_not_found},
            enterprise_internal_auth:decide(Method, Path, H, fun() -> {ok, AppCtx} end)
        ),
        %% ibs_ Ctx 打缺省域路由（现全表 integration_system）→ 照常放行
        SysCtx = #{
            authentication => hmac,
            source_kind => integration_system,
            source_id => 7,
            credential_id => 7,
            organization_id => 91
        },
        ?assertMatch(
            {ok, #{route_id := <<"INT-01">>}},
            enterprise_internal_auth:decide(Method, Path, H, fun() -> {ok, SysCtx} end)
        ),
        application:unset_env(imboy, enterprise_internal_rate_limits),
        ok
    end).

%%%===================================================================
%%% ⑬ BE15-c1：INT-04/05/06/20 路由域四面翻转 ibs_ 回归腿
%%%（INT01-FROZEN ④ b6；每端点 1 正=ibs_ 全链可达+SD-01 org 解析，
%%%  1 负=无组织头按 SD01 码表 invalid_request（log organization_required）
%%%  且零 nonce 消耗——翻转面不旁路 ibs_ 组织头门）
%%%===================================================================

%% 翻转四面（注册表真源机械钉：domain 键值 + method/path 逐字）
be15c1_flipped_routes() ->
    [
        {<<"INT-04">>, <<"POST">>, <<"/api/internal/v1/groups">>},
        {<<"INT-05">>, <<"PUT">>, <<"/api/internal/v1/groups/984801/members">>},
        {<<"INT-06">>, <<"DELETE">>, <<"/api/internal/v1/groups/984801/members">>},
        {<<"INT-20">>, <<"PUT">>, <<"/api/internal/v1/groups/984801/members/roles">>}
    ].

t_route_domain_flip_be15c1(C) ->
    seed_org(C, ?ORG_A, ?OWNER_A),
    SysId = seed_system(C, <<"be15c1-sys">>),
    Key = seed_key(C, SysId, ?SYS_A_KEY_SECRET),
    seed_binding(C, SysId, <<"EXT-B15C1">>, ?ORG_A, true, future),
    %% 注册表级：R04 后全表唯一凭证域——四条 route domain 键=integration_system
    lists:foreach(
        fun({Id, Method, Path}) ->
            {ok, Route} = enterprise_internal_routes:match(Method, Path),
            ?assertEqual(Id, maps:get(id, Route)),
            ?assertEqual(integration_system, maps:get(domain, Route))
        end,
        be15c1_flipped_routes()
    ),
    %% 每端点正例：ibs_ 凭据全链可达（域门过 + SD-01 绑定解析出内部 org；
    %% 四端点 idempotency=required，携带形态合法 Idempotency-Key 过幂等门）
    lists:foreach(
        fun({_Id, Method, Path}) ->
            IKey = <<"be15c1-ikey-", Method/binary, "-", Path/binary>>,
            {ok, Ctx} = auth_ibs(
                C,
                SysId,
                <<"EXT-B15C1">>,
                Key,
                Method,
                Path,
                #{<<"idempotency-key">> => IKey}
            ),
            ?assertEqual(integration_system, maps:get(source_kind, Ctx)),
            ?assertEqual(?ORG_A, maps:get(organization_id, Ctx)),
            ?assertEqual(SysId, maps:get(source_id, Ctx))
        end,
        be15c1_flipped_routes()
    ),
    %% 每端点负例：无组织头 → invalid_request（SD01 码表；log organization_required）
    %% 且 nonce 零消耗（组织头门在 nonce 预留之前，翻转未旁路）
    lists:foreach(
        fun({_Id, Method, Path}) ->
            Headers = signed_headers(
                maps:get(prefix, Key),
                ?SYS_A_KEY_SECRET,
                Method,
                Path,
                <<>>,
                <<>>,
                #{},
                now_ts()
            ),
            ?assertEqual(
                {error, invalid_request}, run_auth(C, Method, Path, Headers)
            ),
            ?assertEqual(0, nonce_count_any(C, maps:get(<<"x-imboy-nonce">>, Headers)))
        end,
        be15c1_flipped_routes()
    ),
    ok.

%%%===================================================================
%%% ⑭ 幂等 advisory 锁键 source 作用域
%%%===================================================================

t_serialize_lock(C) ->
    SysCtx = #{organization_id => ?ORG_A, source_kind => integration_system, source_id => 984556},
    ?assertEqual(ok, enterprise_internal_idempotency:serialize_tx(C, SysCtx, <<"be03-key">>)),
    %% 退役 application 域 Ctx 不再被接受（source_dims 仅 integration_system）。
    AppCtx = #{
        organization_id => ?ORG_A,
        application_id => 984555,
        source_kind => application,
        source_id => 984555
    },
    ?assertError(
        function_clause, enterprise_internal_idempotency:serialize_tx(C, AppCtx, <<"be03-key">>)
    ),
    ok.
