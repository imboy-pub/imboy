%% enterprise_integration_access_key_repo_pg_tests
%% BE01 (RUN IMBOY_APP_DECOUPLING_20261203_RUN01) — 第三方系统接入密钥域
%% （迁移 00000297/00000298）真库集成测试（一次性 marker 库配方）。
%%
%% 一次性 marker 库（inttest_marker_db 配方，env 前缀 BE01_INTTEST）：
%%   空库全量迁移 up（erlang_migrate strict，含 00000297/00000298——
%%   本测试同时充当新迁移的语法/约束真库门）→ 业务 oracle。
%% 业务用例每条 BEGIN ... ROLLBACK，不留数据。
%%
%% oracle 覆盖（BE01 验收焦点：凭证签发 / 验签 / AEAD 取回 / 一次性合同 /
%% 状态机）：
%%   ⓪ 空库全量 up 到当前 head 且 dirty=false（新迁移随链落地）
%%   ① system：创建（draft 默认态）、name 全局唯一冲突（23505 → name_conflict）
%%   ② system 状态机（CAS）：draft→active→disabled→archived 推进 + 版本自增；
%%      stale version → version_conflict；非法值 → invalid_status；未知 id → not_found
%%   ③ 密钥签发：prefix 形态 ibs_<id>（^ibs_[0-9]+$）、credential 串
%%      ibs_<id>.<secret>、secret_once 与 credential 的 secret 部分一致、
%%      secret_sha256 = secret 的 SHA-256 hex、库内无明文
%%      （signing_secret_enc 为 AEAD 密文 ≠ 明文）
%%   ④ AEAD 取回 + 验签：signing_secret/1 还原明文 == 签发 secret；
%%      enterprise_internal_signature:sign/verify 与取回密文往返通过；
%%      异 secret 验签拒绝（HMAC 对称验证须服务端持有明文——REVISED ADR-01）
%%   ⑤ 一次性合同（redaction 红线）：list_by_system_tx 投影绝无
%%      signing_secret_enc / secret_sha256 / secret_once 键；
%%      prefix_conflict（23505 → prefix_conflict）显式 secret 撞全局唯一；
%%      空 secret 前置拒绝（零 DB 写入）
%%   ⑥ 轮换：旧 key 原子 revoked + 新 key active、rotated_from_prefix 正确；
%%      对已撤销 key 轮换 → not_active（绑定零触碰由表结构保证：
%%      绑定表 FK 挂 integration_system_id，本域轮换只动 access_key 行）
%%   ⑦ 撤销状态机：active → ok；重复撤销 → not_active；未知 id → not_found；
%%      跨 system 撤销 → not_found（归属门，不泄露他域行存在性）
%%   ⑧ 过期 fail-closed：past expires_at → find_active_by_prefix_tx expired=true、
%%      expired_tx=true；NULL expires_at → false
%% marker 库供给失败（环境/配置/迁移任一不可用）显式 FAIL，无静默 skip。

-module(enterprise_integration_access_key_repo_pg_tests).

-include_lib("eunit/include/eunit.hrl").
-include_lib("epgsql/include/epgsql.hrl").

%%%===================================================================
%%% Fixture
%%%===================================================================

setup_conn() ->
    %% 直连模式未起 imboy 应用：本测试仅需 default TSID 生成器
    try
        elib_tsid:init(#{dc_id => 1, node_id => 1, dc_bits => 3})
    catch
        _:_ -> ok
    end,
    %% 一次性 marker 库：env 覆盖（<= imboy.pg_conf 回退）→ 建库 → 扩展 →
    %% erlang_migrate:up 全链（含 00000297/00000298）；任一失败显式 error。
    State = inttest_marker_db:provision(
        #{
            env_prefix => <<"BE01_INTTEST">>,
            connect_extra => #{codecs => [{epgsql_codec_rfc3339_bin, []}]},
            candidate_template => true
        }
    ),
    %% AEAD master key：镜像 foundation 套件惯例（随机 key 只活本套件生命周期）
    PreviousSigningKey = application:get_env(imboy, postgre_aes_key),
    application:set_env(imboy, postgre_aes_key, crypto:strong_rand_bytes(32)),
    State#{previous_internal_signing_key => PreviousSigningKey}.

close_conn(State) ->
    inttest_marker_db:release(State),
    case maps:get(previous_internal_signing_key, State) of
        {ok, PreviousSigningKey} -> application:set_env(imboy, postgre_aes_key, PreviousSigningKey);
        undefined -> application:unset_env(imboy, postgre_aes_key)
    end,
    ok.

%% 每条业务 oracle 用例 BEGIN ... ROLLBACK，不留数据。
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

%% 负例包装：预期 SQL 错误（23505/23514 等）会 abort 事务，后续语句将
%% 25P02；在 SAVEPOINT 内执行并回退到保存点，使同一事务内可连续多个负例。
in_savepoint(C, Fun) ->
    ok = exec(C, <<"SAVEPOINT be01_sp">>),
    try
        Fun()
    after
        exec(C, <<"ROLLBACK TO SAVEPOINT be01_sp">>),
        exec(C, <<"RELEASE SAVEPOINT be01_sp">>)
    end.

exec(C, Sql) ->
    case elib_pg:query(C, Sql, []) of
        {ok, _} -> ok;
        {error, Reason} -> erlang:error({sql_failed, Sql, Reason})
    end.

%%%===================================================================
%%% Tests
%%%===================================================================

integration_access_key_domain_test_() ->
    {timeout, 1800,
        {setup, fun setup_conn/0, fun close_conn/1, fun(State) ->
            C = maps:get(conn, State),
            [
                {"empty_db_full_up_reaches_head", empty_db_full_up_test(C)},
                {"system_create_and_name_unique", with_tx(C, fun t_system_create/1)},
                {"system_status_cas_state_machine", with_tx(C, fun t_system_status_cas/1)},
                {"key_issue_prefix_and_secret_once", with_tx(C, fun t_key_issue_and_aead/1)},
                {"aead_recovery_and_hmac_verify", with_tx(C, fun t_signature_verify/1)},
                {"redaction_and_prefix_conflict",
                    with_tx(C, fun t_redaction_and_prefix_conflict/1)},
                {"rotate_atomic_revokes_old", with_tx(C, fun t_rotate/1)},
                {"revoke_state_machine", with_tx(C, fun t_revoke/1)},
                {"expiry_fail_closed", with_tx(C, fun t_expiry/1)}
            ]
        end}}.

%%%===================================================================
%%% ⓪ 空库全量迁移 up
%%%===================================================================

empty_db_full_up_test(C) ->
    ?_test(begin
        {ok, Version, Dirty} = erlang_migrate:version(#{conn => C, dir => "priv/migrations"}),
        ?assertEqual(false, Dirty),
        %% head 按 priv/migrations 实际在册版本推导（不写死：后续新增 migration
        %% 不打红本断言——foundation 套件同款教训）；只要 >= 本卡两张表即可。
        ?assert(Version >= 298),
        ok
    end).

%%%===================================================================
%%% ① system 创建
%%%===================================================================

t_system_create(C) ->
    %% 非 ASCII 字面量必须 /utf8：裸字符串段按 latin-1 逐字节截断（产→0xa7），
    %% PG 22021 教训；/utf8 形态同时覆盖 display_name 的多字节 CHECK 口径。
    Sys = must(
        enterprise_integration_ops:create_system_tx(C, <<"oa-prod">>, <<"生产 OA"/utf8>>, null)
    ),
    <<"draft">> = maps:get(<<"status">>, Sys, undefined),
    <<"oa-prod">> = maps:get(<<"name">>, Sys),
    1 = maps:get(<<"configuration_version">>, Sys),
    %% name 全局唯一 → 23505 → name_conflict
    {error, name_conflict} =
        in_savepoint(C, fun() ->
            enterprise_integration_ops:create_system_tx(C, <<"oa-prod">>, <<"重名"/utf8>>, null)
        end),
    ok.

%%%===================================================================
%%% ② system 状态机（CAS）
%%%===================================================================

t_system_status_cas(C) ->
    Sys = create_system(C, <<"sso-gateway">>),
    Id = maps:get(<<"id">>, Sys),
    %% draft → active（版本 1 → 2）
    ok = enterprise_integration_ops:set_system_status_cas_tx(C, Id, 1, <<"active">>),
    {ok, S1} = enterprise_integration_system_repo:find_tx(C, Id),
    <<"active">> = maps:get(<<"status">>, S1),
    2 = maps:get(<<"configuration_version">>, S1),
    %% active → disabled → archived
    ok = enterprise_integration_ops:set_system_status_cas_tx(C, Id, 2, <<"disabled">>),
    ok = enterprise_integration_ops:set_system_status_cas_tx(C, Id, 3, <<"archived">>),
    {ok, S2} = enterprise_integration_system_repo:find_tx(C, Id),
    <<"archived">> = maps:get(<<"status">>, S2),
    4 = maps:get(<<"configuration_version">>, S2),
    %% stale version → version_conflict
    {error, version_conflict} =
        in_savepoint(C, fun() ->
            enterprise_integration_ops:set_system_status_cas_tx(C, Id, 1, <<"active">>)
        end),
    %% 非法状态值 → invalid_status（DB CHECK 23514 归一）
    {error, invalid_status} =
        in_savepoint(C, fun() ->
            enterprise_integration_ops:set_system_status_cas_tx(C, Id, 4, <<"flying">>)
        end),
    %% 未知 id → not_found
    {error, not_found} =
        in_savepoint(C, fun() ->
            enterprise_integration_ops:set_system_status_cas_tx(C, 1, 1, <<"active">>)
        end),
    ok.

%%%===================================================================
%%% ③ 密钥签发（prefix / credential 串 / secret_once / digest / 库内无明文）
%%%===================================================================

t_key_issue_and_aead(C) ->
    SystemId = system_id(C, <<"mall-prod">>),
    {ok, Issued} = enterprise_integration_ops:issue_key_tx(C, SystemId, undefined, null),
    KeyId = maps:get(key_id, Issued),
    Prefix = maps:get(prefix, Issued),
    Credential = maps:get(credential, Issued),
    SecretOnce = maps:get(secret_once, Issued),
    %% prefix 形态：ibs_<id>（DB CHECK 同形）
    {match, _} = re:run(Prefix, <<"^ibs_[0-9]+$">>),
    %% credential = prefix.secret；secret_once 与 credential 的 secret 部分一致
    PLen = byte_size(Prefix),
    <<Prefix:PLen/binary, ".", SecretOfCredential/binary>> = Credential,
    SecretOnce = SecretOfCredential,
    %% secret 强度：43 字符 base64url（32B CSPRNG 剥全 padding）
    ?assertEqual(43, byte_size(SecretOnce)),
    {ok, Row} = enterprise_integration_access_key_repo:find_by_id_tx(C, KeyId),
    <<"active">> = maps:get(<<"status">>, Row),
    ?assertEqual(SystemId, maps:get(<<"integration_system_id">>, Row)),
    ?assertEqual(Prefix, maps:get(<<"credential_prefix">>, Row)),
    %% 审计摘要 = secret 的 SHA-256 小写 hex
    Digest = binary:encode_hex(crypto:hash(sha256, SecretOnce), lowercase),
    ?assertEqual(Digest, maps:get(<<"secret_sha256">>, Row)),
    %% 库内无明文：AEAD 密文列存在且 ≠ 明文
    Enc = maps:get(<<"signing_secret_enc">>, Row),
    ?assert(is_binary(Enc)),
    ?assertNotEqual(SecretOnce, Enc),
    ok.

%%%===================================================================
%%% ④ AEAD 取回 + HMAC 验签
%%%===================================================================

t_signature_verify(C) ->
    SystemId = system_id(C, <<"crm-sync">>),
    {ok, Issued} = enterprise_integration_ops:issue_key_tx(C, SystemId, undefined, null),
    Prefix = maps:get(prefix, Issued),
    Secret = maps:get(secret_once, Issued),
    {ok, Row} = enterprise_integration_access_key_repo:find_by_prefix_tx(C, Prefix),
    %% AEAD 取回：还原明文 == 签发 secret
    {ok, Secret} = enterprise_integration_access_key_repo:signing_secret(Row),
    %% HMAC 验签往返（服务端重算签名必须持有明文——digest-only 不可行的实证）
    Signed = signed_ctx(Prefix),
    Sig = enterprise_internal_signature:sign(
        Secret, <<"POST">>, <<"/api/internal/v1/x">>, <<>>, <<"{\"a\":1}">>, Signed
    ),
    Verify = Signed#{signature => Sig},
    ?assert(
        enterprise_internal_signature:verify(
            Secret, <<"POST">>, <<"/api/internal/v1/x">>, <<>>, <<"{\"a\":1}">>, Verify
        )
    ),
    %% 异 secret 验签拒绝
    Wrong = Signed#{
        signature => enterprise_internal_signature:sign(
            <<"wrong-secret-wrong-secret-wrong-secre">>,
            <<"POST">>,
            <<"/api/internal/v1/x">>,
            <<>>,
            <<"{\"a\":1}">>,
            Signed
        )
    },
    ?assertNot(
        enterprise_internal_signature:verify(
            Secret, <<"POST">>, <<"/api/internal/v1/x">>, <<>>, <<"{\"a\":1}">>, Wrong
        )
    ),
    ok.

%%%===================================================================
%%% ⑤ 一次性合同（redaction）+ prefix 冲突
%%%===================================================================

t_redaction_and_prefix_conflict(C) ->
    SystemId = system_id(C, <<"hrm-feed">>),
    {ok, Issued1} = enterprise_integration_ops:issue_key_tx(C, SystemId, undefined, null),
    %% 列表投影 redaction：无 AEAD 列 / digest / 一次性键
    {ok, Keys} = enterprise_integration_ops:list_keys_tx(C, SystemId),
    [Meta] = Keys,
    Forbidden = [
        <<"signing_secret_enc">>,
        <<"secret_sha256">>,
        signing_secret_enc,
        secret_sha256,
        secret_once,
        credential
    ],
    ?assert(lists:all(fun(K) -> not maps:is_key(K, Meta) end, Forbidden)),
    %% 显式 secret 撞全局唯一 prefix → prefix_conflict（23505 归一）
    {error, prefix_conflict} =
        in_savepoint(C, fun() ->
            enterprise_integration_access_key_repo:create_tx(
                C,
                SystemId,
                maps:get(prefix, Issued1),
                <<"explicit-secret-xxxxxxxxxxxxxxxxxxxxxxxxxx">>,
                undefined,
                null
            )
        end),
    %% 凭证串派生纯函数：ibs_<id>.<secret>
    ?assertEqual(
        <<"ibs_9.a1b2">>,
        enterprise_integration_ops:credential_string(<<"ibs_9">>, <<"a1b2">>)
    ),
    %% 空 secret 拒绝（无 DB 写入）
    DupPrefix = enterprise_integration_ops:credential_prefix(
        enterprise_integration_access_key_repo:next_id()
    ),
    {error, invalid_secret} =
        in_savepoint(C, fun() ->
            enterprise_integration_access_key_repo:create_tx(
                C, SystemId, DupPrefix, <<>>, undefined, null
            )
        end),
    ok.

%%%===================================================================
%%% ⑥ 轮换（旧原子 revoked + 新 active；绑定零触碰——域内无绑定写入点）
%%%===================================================================

t_rotate(C) ->
    SystemId = system_id(C, <<"oa-stage">>),
    {ok, First} = enterprise_integration_ops:issue_key_tx(C, SystemId, undefined, null),
    OldKeyId = maps:get(key_id, First),
    OldPrefix = maps:get(prefix, First),
    {ok, Rotated} = enterprise_integration_ops:rotate_key_tx(
        C, SystemId, OldKeyId, undefined, null
    ),
    NewKeyId = maps:get(key_id, Rotated),
    NewPrefix = maps:get(prefix, Rotated),
    ?assertEqual(OldPrefix, maps:get(rotated_from_prefix, Rotated)),
    ?assert(NewKeyId =/= OldKeyId),
    ?assert(NewPrefix =/= OldPrefix),
    %% 旧 key 立即失效（revoked，revoked_at 落值）
    {ok, OldRow} = enterprise_integration_access_key_repo:find_by_id_tx(C, OldKeyId),
    <<"revoked">> = maps:get(<<"status">>, OldRow),
    false = maps:get(<<"revoked_at">>, OldRow) =:= null,
    %% 新 key active
    {ok, NewRow} = enterprise_integration_access_key_repo:find_by_id_tx(C, NewKeyId),
    <<"active">> = maps:get(<<"status">>, NewRow),
    %% 对已撤销 key 轮换 → not_active（状态机负例）
    {error, not_active} =
        in_savepoint(C, fun() ->
            enterprise_integration_ops:rotate_key_tx(C, SystemId, OldKeyId, undefined, null)
        end),
    ok.

%%%===================================================================
%%% ⑦ 撤销状态机
%%%===================================================================

t_revoke(C) ->
    SystemIdA = system_id(C, <<"erp-invoice">>),
    SystemIdB = system_id(C, <<"erp-tax">>),
    {ok, Issued} = enterprise_integration_ops:issue_key_tx(C, SystemIdA, undefined, null),
    KeyId = maps:get(key_id, Issued),
    ok = enterprise_integration_ops:revoke_key_tx(C, SystemIdA, KeyId),
    %% 重复撤销 → not_active
    {error, not_active} =
        in_savepoint(C, fun() ->
            enterprise_integration_ops:revoke_key_tx(C, SystemIdA, KeyId)
        end),
    %% 未知 id → not_found
    {error, not_found} =
        in_savepoint(C, fun() ->
            enterprise_integration_ops:revoke_key_tx(C, SystemIdA, 1)
        end),
    %% 跨 system 撤销（归属门，不泄露他域行存在性）→ not_found
    {ok, IssuedB} = enterprise_integration_ops:issue_key_tx(C, SystemIdB, undefined, null),
    KeyIdB = maps:get(key_id, IssuedB),
    {error, not_found} =
        in_savepoint(C, fun() ->
            enterprise_integration_ops:revoke_key_tx(C, SystemIdA, KeyIdB)
        end),
    ok.

%%%===================================================================
%%% ⑧ 过期 fail-closed
%%%===================================================================

t_expiry(C) ->
    SystemId = system_id(C, <<"flow-exp">>),
    Past = <<"2020-01-01T00:00:00Z">>,
    {ok, ExpiredKey} = enterprise_integration_ops:issue_key_tx(C, SystemId, Past, null),
    ExpPrefix = maps:get(prefix, ExpiredKey),
    {ok, Row} = enterprise_integration_access_key_repo:find_active_by_prefix_tx(C, ExpPrefix),
    true = maps:get(<<"expired">>, Row),
    KeyId = maps:get(key_id, ExpiredKey),
    {ok, true} = enterprise_integration_access_key_repo:expired_tx(C, KeyId),
    %% NULL expires_at → 未过期
    {ok, LiveKey} = enterprise_integration_ops:issue_key_tx(C, SystemId, undefined, null),
    LivePrefix = maps:get(prefix, LiveKey),
    {ok, LiveRow} = enterprise_integration_access_key_repo:find_active_by_prefix_tx(C, LivePrefix),
    false = maps:get(<<"expired">>, LiveRow),
    {ok, false} = enterprise_integration_access_key_repo:expired_tx(C, maps:get(key_id, LiveKey)),
    ok.

%%%===================================================================
%%% Helpers
%%%===================================================================

create_system(C, Name) ->
    %% display_name 用 ASCII：Erlang 二进制字面量字符串段按 latin-1 逐字节取值，
    %% 非 ASCII 字符必须显式 /utf8 才是合法 UTF-8——PG 端 22021 教训（本文件
    %% 其余中文字符只在注释中，从不进 SQL 参数）。
    DisplayName = unicode:characters_to_binary([<<"display ">>, Name]),
    must(enterprise_integration_ops:create_system_tx(C, Name, DisplayName, null)).

system_id(C, Name) ->
    maps:get(<<"id">>, create_system(C, Name)).

must({ok, V}) -> V;
must({error, Reason}) -> erlang:error({unexpected_error, Reason}).

%% HMAC 验签上下文（canonical 需要的最小键集）
signed_ctx(Prefix) ->
    #{
        algorithm => sha256,
        headers => #{<<"content-type">> => <<"application/json">>},
        prefix => Prefix,
        timestamp => <<"1764748800">>,
        nonce => <<"be01nonce000000001">>
    }.
