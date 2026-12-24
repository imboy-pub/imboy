%%% @doc BE10 真库 focused 套件：可信身份断言交换（NEG-13 四子例+分键对照腿
%%% +PKCE RFC7636 向量钉死+G-6 唯一映射 fail-closed+验证序全序）。
%%% 隔离：inttest_marker_db（env 前缀 BE10SBX）。
-module(enterprise_sso_exchange_pg_tests).

-include_lib("eunit/include/eunit.hrl").

-define(PREFIX, <<"BE10SBX">>).
-define(ORG_A, 987101).
-define(OWNER_A, 987001).
-define(H_A1, 987011).
-define(H_A2, 987012).
-define(H_A3, 987013).
-define(WS_A1, 987201).
-define(SYS_A, 987301).
-define(KEY_A, 987401).
-define(KEY_PREFIX, <<"ibs_987401">>).
-define(SECRET, <<"be10-assertion-hmac-secret-0123456789">>).
-define(EXT_ORG, <<"be07-ext-org-987301">>).
-define(EXT_S1, <<"be10-sender-1">>).
-define(EXT_R1, <<"be10-rcpt-1">>).
-define(EXT_G6, <<"be10-ext-g6">>).
-define(AUD, <<"imboy">>).
-define(VERIFIER, <<"dBjftJeZ4CVP-mB92K27uhbUJU1p1r_wW1gFWFOEjXk">>).
-define(CHALLENGE_RFC7636, <<"E9Melhoa2OwvFrEMTJguCHaoeK1t8URWbuGJSstw-cM">>).

%%%===================================================================
%%% Fixture
%%%===================================================================

sso_exchange_pg_test_() ->
    case env_ready() of
        true -> {timeout, 900, {setup, fun setup/0, fun cleanup/1, fun cases/1}};
        false -> []
    end.

env_ready() ->
    ready(os:getenv("BE10SBX_PG_USER")) andalso ready(os:getenv("BE10SBX_PG_PASSWORD")).

ready(V) when is_list(V) -> V =/= "";
ready(_) -> false.

setup() ->
    ok = elib_tsid:init(#{dc_id => 1, node_id => 10}),
    %% AEAD 主键钉死（secret 加解密自洽——encrypt/decrypt 同 key 派生）
    ok = application:set_env(imboy, postgre_aes_key, <<"be10-aes-master-key-0123456789abcdef">>),
    io:format(
        user,
        "~nBE10DBG setup env_readback=~p config_ds=~p~n",
        [application:get_env(imboy, postgre_aes_key), config_ds:env(postgre_aes_key, missing)]
    ),
    State =
        inttest_marker_db:provision(#{
            env_prefix => ?PREFIX,
            connect_extra => #{codecs => [{epgsql_codec_rfc3339_bin, []}]},
            candidate_template => true
        }),
    C = maps:get(conn, State),
    ok = exec(C, <<"BEGIN">>),
    try
        seed_matrix(C),
        ok = exec(C, <<"COMMIT">>),
        State
    catch
        Class:Reason:Stack ->
            _ = exec_quiet(C, <<"ROLLBACK">>),
            inttest_marker_db:release(State),
            erlang:raise(Class, {fixture_seed_failed, Reason}, Stack)
    end.

cleanup(State) ->
    inttest_marker_db:release(State),
    ok.

cases(State) ->
    [
        {"pkce_rfc7636_vector_pinned", plain(State, fun t00_pkce_vector/1)},
        {"issue_positive_and_exchange_positive", with_tx(State, fun t01_positive/1)},
        {"neg13_1_forged_signature", with_tx(State, fun t02_neg13_forged/1)},
        {"neg13_2_expired", with_tx(State, fun t03_neg13_expired/1)},
        {"neg13_3_replay_and_split_key", with_tx(State, fun t04_neg13_replay/1)},
        {"neg13_4_audience_deny", with_tx(State, fun t05_neg13_aud/1)},
        {"g6_mapping_conflict_fail_closed", with_tx(State, fun t06_g6_conflict/1)},
        {"nonce_split_key_comparison", with_tx(State, fun t07_split_key/1)}
    ].

with_tx(State, Fun) ->
    ?_test(begin
        %% 每腿重钉 AEAD 主键（同 VM 内其他套件曾以 <<>> 覆写——防御性重设）
        ok = application:set_env(
            imboy, postgre_aes_key, <<"be10-aes-master-key-0123456789abcdef">>
        ),
        C = conn(State),
        ok = exec(C, <<"BEGIN">>),
        try
            Fun(State),
            ok
        after
            exec_quiet(C, <<"ROLLBACK">>)
        end
    end).

plain(State, Fun) ->
    ?_test(begin
        Fun(State),
        ok
    end).

conn(State) -> maps:get(conn, State).

%%%===================================================================
%%% PKCE RFC 7636 附录 B 向量钉死
%%%===================================================================

t00_pkce_vector(_State) ->
    ?assertEqual(
        ?CHALLENGE_RFC7636,
        enterprise_sso_logic:pkce_s256(?VERIFIER)
    ),
    ok.

%%%===================================================================
%%% 正例：签发 200 + 交换 200 会话
%%%===================================================================

t01_positive(State) ->
    C = conn(State),
    Now = erlang:system_time(second),
    Jti = <<"be10-jti-positive-0123456789">>,
    Canonical = canonical(?KEY_PREFIX, ?EXT_ORG, ?EXT_S1, Now - 5, Now + 55, Jti, ?AUD),
    Sig = enterprise_sso_logic:sign_assertion(Canonical, ?SECRET),
    Assertion = Canonical,
    Sig,
    Verifier = ?VERIFIER,
    {ok, Ticket, 60} =
        enterprise_sso_logic:issue_ticket_tx(
            C, sys_ctx(), Assertion, Sig, enterprise_sso_logic:pkce_s256(Verifier), <<"S256">>
        ),
    ?assertEqual(47, byte_size(Ticket)),
    ?assertMatch(<<"sso_", _/binary>>, Ticket),
    %% BE10-B 交换：会话直接签发给设备（token 零中转）
    {ok, Session} =
        enterprise_sso_logic:exchange_tx(C, Ticket, Verifier, <<"be07-did-1">>),
    ?assertEqual(?H_A1, maps:get(<<"uid">>, Session)),
    ?assert(is_binary(maps:get(<<"token">>, Session))),
    ?assert(is_binary(maps:get(<<"refreshtoken">>, Session))),
    %% ticket 单次：二次交换 invalid_ticket
    {error, {<<"invalid_ticket">>, <<"401">>}} =
        enterprise_sso_logic:exchange_tx(C, Ticket, Verifier, <<"be07-did-1">>),
    %% 断言 nonce 表恰 1 行
    {ok, _, [{1}]} =
        epgsql:equery(
            C,
            "SELECT count(*)::int FROM enterprise_internal_assertion_nonce"
            " WHERE key_locator=$1",
            [?KEY_PREFIX]
        ),
    ok.

%%%===================================================================
%%% NEG-13①：伪造（篡改 ext_sub 一个字节，签名不变）
%%%===================================================================

t02_neg13_forged(State) ->
    C = conn(State),
    Now = erlang:system_time(second),
    Jti = <<"be10-jti-forged-0123456789">>,
    %% 正确签名于 EXT_S1；断言原文换 EXT_R1（伪装他人身份）
    Canonical = canonical(?KEY_PREFIX, ?EXT_ORG, ?EXT_S1, Now - 5, Now + 55, Jti, ?AUD),
    Sig = enterprise_sso_logic:sign_assertion(Canonical, ?SECRET),
    Forged = swap_ext_sub(Canonical, ?EXT_R1),
    {error, {<<"assertion_signature_invalid">>, <<"401">>}} =
        enterprise_sso_logic:issue_ticket_tx(
            C,
            sys_ctx(),
            Forged,
            Sig,
            enterprise_sso_logic:pkce_s256(?VERIFIER),
            <<"S256">>
        ),
    %% 零副作用：ticket 零行 / 断言 nonce 零行（③先于⑥）
    {ok, _, [{0}]} =
        epgsql:equery(C, "SELECT count(*)::int FROM enterprise_sso_login_ticket", []),
    {ok, _, [{0}]} =
        epgsql:equery(C, "SELECT count(*)::int FROM enterprise_internal_assertion_nonce", []),
    ok.

%%%===================================================================
%%% NEG-13②：过期（exp 过去 / iat future-dated）——独立于重放
%%%===================================================================

t03_neg13_expired(State) ->
    C = conn(State),
    Now = erlang:system_time(second),
    Jti = <<"be10-jti-expired-0123456">>,
    Can1 = canonical(?KEY_PREFIX, ?EXT_ORG, ?EXT_S1, Now - 400, Now - 340, Jti, ?AUD),
    Sig1 = enterprise_sso_logic:sign_assertion(Can1, ?SECRET),
    {error, {<<"assertion_expired">>, <<"401">>}} =
        enterprise_sso_logic:issue_ticket_tx(
            C,
            sys_ctx(),
            Can1,
            Sig1,
            enterprise_sso_logic:pkce_s256(?VERIFIER),
            <<"S256">>
        ),
    %% R1-b-D ④′：future-dated iat 封堵（独立失败形态，同 expired 码，
    %% 不与 replay 混）
    Can2 = canonical(?KEY_PREFIX, ?EXT_ORG, ?EXT_S1, Now + 400, Now + 460, Jti, ?AUD),
    Sig2 = enterprise_sso_logic:sign_assertion(Can2, ?SECRET),
    {error, {<<"assertion_expired">>, <<"401">>}} =
        enterprise_sso_logic:issue_ticket_tx(
            C,
            sys_ctx(),
            Can2,
            Sig2,
            enterprise_sso_logic:pkce_s256(?VERIFIER),
            <<"S256">>
        ),
    %% 零副作用
    {ok, _, [{0}]} =
        epgsql:equery(C, "SELECT count(*)::int FROM enterprise_internal_assertion_nonce", []),
    ok.

%%%===================================================================
%%% NEG-13③：重放 + 分键对照腿
%%%===================================================================

t04_neg13_replay(State) ->
    C = conn(State),
    Now = erlang:system_time(second),
    Jti = <<"be10-jti-replay-0123456">>,
    Canonical = canonical(?KEY_PREFIX, ?EXT_ORG, ?EXT_S1, Now - 5, Now + 55, Jti, ?AUD),
    Sig = enterprise_sso_logic:sign_assertion(Canonical, ?SECRET),
    Assertion = Canonical,
    Sig,
    {ok, _, _} =
        enterprise_sso_logic:issue_ticket_tx(
            C,
            sys_ctx(),
            Assertion,
            Sig,
            enterprise_sso_logic:pkce_s256(?VERIFIER),
            <<"S256">>
        ),
    %% 原样重发 → assertion_replay
    {error, {<<"assertion_replay">>, <<"401">>}} =
        enterprise_sso_logic:issue_ticket_tx(
            C,
            sys_ctx(),
            Assertion,
            Sig,
            enterprise_sso_logic:pkce_s256(?VERIFIER),
            <<"S256">>
        ),
    ok.

%%%===================================================================
%%% NEG-13④：aud 错误（未注册/通配试探）
%%%===================================================================

t05_neg13_aud(State) ->
    C = conn(State),
    Now = erlang:system_time(second),
    lists:foreach(
        fun(BadAud) ->
            Jti = <<"be10-jti-aud-", (integer_to_binary(erlang:phash2(BadAud)))/binary>>,
            Canonical = canonical(?KEY_PREFIX, ?EXT_ORG, ?EXT_S1, Now - 5, Now + 55, Jti, BadAud),
            Sig = enterprise_sso_logic:sign_assertion(Canonical, ?SECRET),
            {error, {<<"audience_mismatch">>, <<"401">>}} =
                enterprise_sso_logic:issue_ticket_tx(
                    C,
                    sys_ctx(),
                    Canonical,
                    Sig,
                    enterprise_sso_logic:pkce_s256(?VERIFIER),
                    <<"S256">>
                )
        end,
        [<<"other-app">>, <<"*">>]
    ),
    ok.

%%%===================================================================
%%% G-6：非唯一 active 映射 fail-closed
%%%===================================================================

t06_g6_conflict(State) ->
    C = conn(State),
    Now = erlang:system_time(second),
    Jti = <<"be10-jti-g6-0123456789">>,
    %% G-6 结构承载：同 (org, system, ext) 第二条 active 映射被
    %% uq_eei_source_org_ext 结构阻断（23505）——非唯一=结构不可能，
    %% fail-closed 在 schema 层成立；logic mapping_conflict 分支为纵深防御
    %% H_A2 无既有 SYS_A 映射（H_A1 的 EXT_S1 已占用 person 源+user 槽）
    seed_sys_mapping(C, ?ORG_A, ?SYS_A, ?EXT_G6, ?H_A3),
    %% 23505 会 abort 外层 tx——SAVEPOINT 隔离后 ROLLBACK TO 再做断言
    ok = exec(C, <<"SAVEPOINT g6_probe">>),
    FlatDup = io_lib:format("~p", [catch seed_sys_mapping(C, ?ORG_A, ?SYS_A, ?EXT_G6, ?H_A2)]),
    ?assert(string:find(lists:flatten(FlatDup), "uq_eei_source_org_ext") =/= nomatch),
    exec_quiet(C, <<"ROLLBACK TO SAVEPOINT g6_probe">>),
    %% 三重结构断言：eei 源唯一 / esp 人唯一(源+user) / esp PK(源+ext)
    lists:foreach(
        fun(ConName) ->
            Q = iolist_to_binary(
                [
                    <<"SELECT count(*)::int FROM pg_constraint WHERE conname='">>,
                    ConName,
                    <<"'">>
                ]
            ),
            {ok, _, [{1}]} = epgsql:equery(C, Q, [])
        end,
        [<<"uq_eei_source_org_ext">>, <<"uq_eesp_source_user">>, <<"pk_eesp_source">>]
    ),
    %% 未映射 ext → identity_not_mapped（PREP-12 §A.4-⑧；G-4 范围=仅 login）
    CanonicalNone = canonical(
        ?KEY_PREFIX, ?EXT_ORG, <<"be10-ext-none">>, Now - 5, Now + 55, Jti, ?AUD
    ),
    SigNone = enterprise_sso_logic:sign_assertion(CanonicalNone, ?SECRET),
    {error, {<<"identity_not_mapped">>, <<"422">>}} =
        enterprise_sso_logic:issue_ticket_tx(
            C,
            sys_ctx(),
            CanonicalNone,
            SigNone,
            enterprise_sso_logic:pkce_s256(?VERIFIER),
            <<"S256">>
        ),
    ok.

%%%===================================================================
%%% 分键对照腿：断言 nonce ≠ 请求 nonce 互不消费
%%%===================================================================

t07_split_key(State) ->
    C = conn(State),
    Now = erlang:system_time(second),
    Jti = <<"be10-jti-split-0123456">>,
    Canonical = canonical(?KEY_PREFIX, ?EXT_ORG, ?EXT_S1, Now - 5, Now + 55, Jti, ?AUD),
    Sig = enterprise_sso_logic:sign_assertion(Canonical, ?SECRET),
    Assertion = Canonical,
    Sig,
    %% 断言 nonce 先预留
    {ok, _, _} =
        enterprise_sso_logic:issue_ticket_tx(
            C,
            sys_ctx(),
            Assertion,
            Sig,
            enterprise_sso_logic:pkce_s256(?VERIFIER),
            <<"S256">>
        ),
    %% 对照①：同 (locator, nonce) 值在【请求 nonce 表】零行——两表互不可见
    {ok, _, [{0}]} =
        epgsql:equery(
            C,
            "SELECT count(*)::int FROM enterprise_internal_request_nonce"
            " WHERE nonce=$1",
            [Jti]
        ),
    %% 对照②：同 nonce 值可在请求 nonce 表独立预留成功（integration_system
    %% 域 key_id=SYS_A）——证两键域互不消费（BE03 signature_repo 通道）
    ok =
        enterprise_internal_signature_repo:reserve_tx(
            C, integration_system, ?KEY_A, Jti, erlang:system_time(second)
        ),
    %% 对照③：请求 nonce 预留后，断言 nonce 重放判定不受影响（仍 replay）
    {error, {<<"assertion_replay">>, <<"401">>}} =
        enterprise_sso_logic:issue_ticket_tx(
            C,
            sys_ctx(),
            Assertion,
            Sig,
            enterprise_sso_logic:pkce_s256(?VERIFIER),
            <<"S256">>
        ),
    ok.

%%%===================================================================
%%% Ctx / Seed / Helpers
%%%===================================================================

sys_ctx() ->
    #{
        authentication => hmac,
        source_kind => integration_system,
        source_id => ?SYS_A,
        credential_id => ?KEY_A,
        principal_user_id => null,
        organization_id => ?ORG_A,
        correlation_id => <<"be10-corr">>
    }.

canonical(Iss, ExtOrg, ExtSub, Iat, Exp, Jti, Aud) ->
    {ok, C} =
        enterprise_sso_logic:build_canonical(Iss, ExtOrg, ExtSub, Iat, Exp, Jti, Aud),
    C.

%% 正确铸造时断言原文=canonical 本身（签名域覆盖其全部字节）。
swap_sig(Canonical, _Sig) ->
    Canonical.

%% 伪造腿：仅替换 ext_sub 字段值，签名不变（签名域覆盖被破坏）。
swap_ext_sub(Canonical, NewSub) ->
    binary:replace(Canonical, ?EXT_S1, NewSub).

seed_matrix(C) ->
    lists:foreach(fun(U) -> seed_user(C, U) end, [?OWNER_A, ?H_A1, ?H_A2, ?H_A3]),
    seed_org(C, ?ORG_A, ?OWNER_A),
    lists:foreach(fun(U) -> seed_org_member(C, ?ORG_A, U) end, [?H_A1, ?H_A2, ?H_A3]),
    seed_workspace(C, ?WS_A1, ?ORG_A, ?OWNER_A),
    lists:foreach(
        fun(U) -> seed_ws_member(C, ?WS_A1, U) end, [?H_A1, ?H_A2, ?H_A3]
    ),
    seed_system(C, ?SYS_A),
    seed_binding(C, ?SYS_A, ?ORG_A),
    seed_aud(C, ?SYS_A, ?AUD),
    seed_key(C, ?KEY_A, ?SYS_A, ?KEY_PREFIX),
    seed_sys_mapping(C, ?ORG_A, ?SYS_A, ?EXT_S1, ?H_A1),
    seed_sys_mapping(C, ?ORG_A, ?SYS_A, ?EXT_R1, ?H_A2),
    ok.

seed_user(C, Uid) ->
    exec_params(
        C,
        <<
            "INSERT INTO \"user\"(id,password,account,reg_ip,reg_cosv)"
            " VALUES ($1,'synthetic',$2,'127.0.0.1','synthetic') ON CONFLICT DO NOTHING"
        >>,
        [Uid, <<"t987_u", (integer_to_binary(Uid))/binary>>]
    ).

seed_org(C, OrgId, OwnerUid) ->
    exec_params(
        C,
        <<
            "INSERT INTO organization (id, name, owner_id, status, branding, settings,"
            " created_at, updated_at) VALUES ($1,'be10-org',$2,'active','{}'::jsonb,"
            " '{}'::jsonb, CURRENT_TIMESTAMP, CURRENT_TIMESTAMP)"
        >>,
        [OrgId, OwnerUid]
    ).

seed_org_member(C, OrgId, Uid) ->
    exec_params(
        C,
        <<
            "INSERT INTO organization_member (organization_id, user_id, role, status,"
            " joined_at, created_at, updated_at) VALUES ($1,$2,'member','active',"
            " CURRENT_TIMESTAMP, CURRENT_TIMESTAMP, CURRENT_TIMESTAMP)"
        >>,
        [OrgId, Uid]
    ).

seed_workspace(C, WsId, OrgId, OwnerUid) ->
    exec_params(
        C,
        <<
            "INSERT INTO workspace (id, name, owner_id, status, organization_id,"
            " created_at, updated_at) VALUES ($1,'be10-ws',$2,'active',$3,"
            " CURRENT_TIMESTAMP, CURRENT_TIMESTAMP)"
        >>,
        [WsId, OwnerUid, OrgId]
    ).

seed_ws_member(C, WsId, Uid) ->
    exec_params(
        C,
        <<
            "INSERT INTO workspace_member (workspace_id, user_id, role, status,"
            " joined_at, created_at, updated_at) VALUES ($1, $2, 'member', 'active',"
            " CURRENT_TIMESTAMP, CURRENT_TIMESTAMP, CURRENT_TIMESTAMP)"
        >>,
        [WsId, Uid]
    ).

seed_system(C, SysId) ->
    exec_params(
        C,
        <<
            "INSERT INTO enterprise_integration_system (id,name,display_name,status)"
            " VALUES ($1,$2,$2,'active') ON CONFLICT (name) DO NOTHING"
        >>,
        [SysId, <<"be10-sys-", (integer_to_binary(SysId))/binary>>]
    ).

seed_binding(C, SysId, OrgId) ->
    exec_params(
        C,
        <<
            "INSERT INTO enterprise_integration_org_binding (system_id,"
            " external_organization_id, organization_id, enabled)"
            " VALUES ($1,$2,$3,true)"
        >>,
        [SysId, ?EXT_ORG, OrgId]
    ).

seed_aud(C, SysId, Aud) ->
    exec_params(
        C,
        <<
            "INSERT INTO enterprise_integration_sso_audience"
            " (integration_system_id, aud) VALUES ($1,$2)"
        >>,
        [SysId, Aud]
    ).

seed_key(C, KeyId, SysId, Prefix) ->
    Enc =
        case aes_key() of
            {ok, Key} ->
                case elib_cipher:aes_gcm_encrypt(?SECRET, Key) of
                    {ok, Enc0} -> Enc0;
                    _ -> erlang:error(aes_encrypt_failed)
                end;
            _ ->
                erlang:error(aes_key_missing)
        end,
    exec_params(
        C,
        <<
            "INSERT INTO enterprise_integration_access_key"
            " (id, integration_system_id, credential_prefix, status, signing_secret_enc)"
            " VALUES ($1,$2,$3,'active',$4)"
        >>,
        [KeyId, SysId, Prefix, Enc]
    ).

aes_key() ->
    {ok, crypto:hash(sha256, <<"be10-aes-master-key-0123456789abcdef">>)}.

seed_sys_mapping(C, OrgId, SystemId, Ext, Uid) ->
    exec_params(
        C,
        <<
            "INSERT INTO enterprise_external_identity"
            " (id, organization_id, integration_system_id, external_user_id, user_id, status)"
            " VALUES ($1,$2,$3,$4,$5,'active')"
        >>,
        [elib_tsid:generate(enterprise_external_identity), OrgId, SystemId, Ext, Uid]
    ).

seed_sys_mapping_twice(C, OrgId, SystemId, Ext, Uid1, Uid2) ->
    seed_sys_mapping(C, OrgId, SystemId, Ext, Uid1),
    exec_params(
        C,
        <<
            "INSERT INTO enterprise_external_identity"
            " (id, organization_id, integration_system_id, external_user_id, user_id, status)"
            " VALUES ($1,$2,$3,$4,$5,'active')"
        >>,
        [elib_tsid:generate(enterprise_external_identity), OrgId, SystemId, Ext, Uid2]
    ).

exec(C, IoData) ->
    Sql = iolist_to_binary(IoData),
    case epgsql:equery(C, Sql, []) of
        {ok, _, _} -> ok;
        {ok, _} -> ok;
        {error, Reason} -> erlang:error({sql_error, Reason, Sql})
    end.

exec_params(C, Sql, Params) ->
    case epgsql:equery(C, Sql, Params) of
        {ok, _, _} -> ok;
        {ok, _} -> ok;
        {error, Reason} -> erlang:error({sql_error, Reason, Sql})
    end.

exec_quiet(C, Sql) ->
    try
        exec(C, Sql)
    catch
        _:_ -> ok
    end.
