%%% @doc GI-31 / INT-52..56 system 腿参数矩阵测试的 test-only harness。
%%%
%%% 复用 intbe02_http_support 全链（disposable marker PG INTBE02_INTTEST、
%%% 真 cowboy listener、真 HMAC 客户端、S3/DNS 替身、covered-ops ETS），
%%% 只补 system 域种子（9959 段，与 intbe02 夹具 9950..9956 段不冲突）：
%%%   - enterprise_integration_system        995901（active）
%%%   - (system, org) 绑定 → intbe02 ORG_A，ext_org = ?SSO_EXT_ORG
%%%   - enterprise_integration_sso_audience  ?SSO_AUD
%%%   - enterprise_integration_access_key    995902（prefix=ibs_995902）
%%%   - enterprise_external_identity         ext_sub ↔ intbe02 H_A1
%%%
%%% 断言铸造使用 enterprise_sso_logic:build_canonical + sign_assertion
%%% （与服务器验证同源 canonical 实现；PREP-12：服务端只逐字节验签原文，
%%% mint 侧不重建比较）。signing_secret_enc 以当前 imboy.postgre_aes_key
%%% 派生 AES-GCM 加密入库（与 enterprise_sso_repo:signing_secret 对称）。
%%% 加密 blob 与 TSID 一律走参数化查询（禁止字符串内插）。
%%%
%%% 环境硬要求：`IMBOYENV=test`（intbe02_http_support:snapshot_default_pool/1
%%% 断言）+ `INTBE02_INTTEST_PG_USER/_PG_PASSWORD`。聚焦跑法：
%%% `IMBOYENV=test INTBE02_INTTEST_PG_USER=.. INTBE02_INTTEST_PG_PASSWORD=..
%%% make eunit t=enterprise_sso_issue_param_http_tests`。
-module(intbe02_sso_support).

-export([
    setup_all/0,
    ensure_seeded/1,
    teardown_all/1,
    sso_post/3,
    sso_post/4,
    sys_http/5,
    sys_headers/1,
    full_credential/1,
    mint_valid/1,
    mint_valid/2,
    sql_one/2,
    sql_one/3,
    sql_exec/2,
    sql_q/3,
    cover_op/2
]).

%% ---- system 域夹具（9959 段） ----

-define(SSO_SYSTEM_ID, 995901).
-define(SSO_KEY_ID, 995902).
-define(SSO_KEY_PREFIX, <<"ibs_995902">>).
-define(SSO_SECRET, <<"intapi_sso_secret_0123456789abcdefghij">>).
-define(SSO_EXT_ORG, <<"intapi-sso-ext-org">>).
-define(SSO_EXT_SUB, <<"intapi-sso-ext-sub">>).
-define(SSO_AUD, <<"intapi-sso-aud">>).

%% 43 字节 PKCE S256 challenge（base64url 无 padding 的 sha256 摘要长度）。
%% 程序化构造——手敲字面量曾差 1 字节（42）导致全链 400（T-12a 实证教训：
%% 涉及精确长度的常量一律 binary:copy 生成，禁止手敲）。
-define(SSO_CHALLENGE, binary:copy(<<"a">>, 43)).

%%%===================================================================
%%% Setup / Teardown
%%%===================================================================

-spec setup_all() -> map().
setup_all() ->
    State0 = intbe02_http_support:setup_all(),
    try
        sso_seed(State0),
        State0#{
            sso => #{
                system_id => ?SSO_SYSTEM_ID,
                key_id => ?SSO_KEY_ID,
                key_prefix => ?SSO_KEY_PREFIX,
                secret => ?SSO_SECRET,
                ext_org => ?SSO_EXT_ORG,
                ext_sub => ?SSO_EXT_SUB,
                aud => ?SSO_AUD,
                challenge => ?SSO_CHALLENGE
            }
        }
    catch
        Class:Reason:Stack ->
            intbe02_http_support:teardown_all(State0),
            erlang:raise(Class, Reason, Stack)
    end.

teardown_all(State) ->
    intbe02_http_support:teardown_all(State).

%% 为第三方 setup（如 three_gap 夹具）补种 ibs_ 系统栈并挂 sso map——
%% 幂等由 sso_seed 的 ON CONFLICT（system）/新库单次调用保证。
ensure_seeded(State) ->
    case maps:is_key(sso, State) of
        true ->
            State;
        false ->
            sso_seed(State),
            State#{
                sso => #{
                    system_id => ?SSO_SYSTEM_ID,
                    key_id => ?SSO_KEY_ID,
                    key_prefix => ?SSO_KEY_PREFIX,
                    secret => ?SSO_SECRET,
                    ext_org => ?SSO_EXT_ORG,
                    ext_sub => ?SSO_EXT_SUB,
                    aud => ?SSO_AUD,
                    challenge => ?SSO_CHALLENGE
                }
            }
    end.

%% 顺序依赖：system → binding → aud → key（signing_secret_enc 用当前
%% postgre_aes_key 派生密钥，intbe02 setup_storage 已设随机值）→ 映射。
sso_seed(State) ->
    OrgA = intbe02_http_support:fixture(org_a, State),
    HumanA1 = intbe02_http_support:fixture(h_a1, State),
    SysId = ?SSO_SYSTEM_ID,
    sql_q(
        State,
        <<
            "INSERT INTO enterprise_integration_system (id,name,display_name,status)"
            " VALUES ($1,'intapi-sso-sys','intapi-sso-sys','active')"
            " ON CONFLICT (name) DO NOTHING"
        >>,
        [SysId]
    ),
    sql_q(
        State,
        <<
            "INSERT INTO enterprise_integration_org_binding (system_id,"
            " external_organization_id, organization_id, enabled)"
            " VALUES ($1,$2,$3,true)"
        >>,
        [SysId, ?SSO_EXT_ORG, OrgA]
    ),
    sql_q(
        State,
        <<
            "INSERT INTO enterprise_integration_sso_audience"
            " (integration_system_id, aud) VALUES ($1,$2)"
        >>,
        [SysId, ?SSO_AUD]
    ),
    SecretEnc = sso_key_secret(),
    sql_q(
        State,
        <<
            "INSERT INTO enterprise_integration_access_key"
            " (id, integration_system_id, credential_prefix, status, signing_secret_enc)"
            " VALUES ($1,$2,$3,'active',$4)"
        >>,
        [?SSO_KEY_ID, SysId, ?SSO_KEY_PREFIX, SecretEnc]
    ),
    sql_q(
        State,
        <<
            "INSERT INTO enterprise_external_identity"
            " (id, organization_id, integration_system_id, external_user_id, user_id, status)"
            " VALUES ($1,$2,$3,$4,$5,'active')"
        >>,
        [elib_tsid:generate(enterprise_external_identity), OrgA, SysId, ?SSO_EXT_SUB, HumanA1]
    ),
    %% R05 家族迁移（IMBOY_Internal_API_ROOT）：wiring/audit 等业务链依赖
    %% ext_h1/h2/h3 身份映射可见性。应用域凭证删除后，intbe02_http_support
    %% 按 application 源播种的映射对 ibs_ 腿不可见（R02 起目录页/resolve 按
    %% 调用凭证源 scope）——这里按同一 integration_system 源补种同体映射。
    lists:foreach(
        fun({Ext, Uid}) ->
            sql_q(
                State,
                <<
                    "INSERT INTO enterprise_external_identity"
                    " (id, organization_id, integration_system_id, external_user_id,"
                    " user_id, status) VALUES ($1,$2,$3,$4,$5,'active')"
                >>,
                [
                    elib_tsid:generate(enterprise_external_identity),
                    intbe02_http_support:fixture(org_a, x),
                    SysId,
                    Ext,
                    Uid
                ]
            )
        end,
        [
            %% ext_h1 的旧映射用户 h_a1 已被 sso-sub 行占用
            %% （uq_eesp_source_user：同一 integration 源内 user 唯一）——
            %% 改绑 PRIN_A（同为 ws_a1 成员，满足链路成员资格语义）。
            {intbe02_http_support:fixture(ext_h1, x), intbe02_http_support:fixture(prin_a, x)},
            {intbe02_http_support:fixture(ext_h2, x), intbe02_http_support:fixture(h_a2, x)},
            {intbe02_http_support:fixture(ext_h3, x), intbe02_http_support:fixture(h_a3, x)}
        ]
    ),
    ok.

%% 与 enterprise_sso_repo:signing_secret/1 解密对称：AES key =
%% sha256(postgre_aes_key)。
sso_key_secret() ->
    {ok, PageKey} = application:get_env(imboy, postgre_aes_key),
    AesKey = crypto:hash(sha256, PageKey),
    case elib_cipher:aes_gcm_encrypt(?SSO_SECRET, AesKey) of
        {ok, Enc} -> Enc;
        _ -> erlang:error(sso_key_encrypt_failed)
    end.

%%%===================================================================
%%% HTTP / SQL / mint helpers（全部委托 intbe02_http_support）
%%%===================================================================

%% GI-31 专用请求：ibs_ 全凭证签名 + X-Imboy-Organization（外部 org id）。
%% Extra 为额外/覆盖 header（小写键）。签名层扰动负例（错签/过期时间戳/
%% nonce 重放）归认证矩阵套件（enterprise_internal_signature_http_tests），
%% 本 helper 只服务合法签名链。
sso_post(State, Body, Extra) ->
    sso_post(State, <<"/api/internal/v1/sso/login/tickets">>, Body, Extra).

sso_post(State, Path, Body, Extra) ->
    Port = maps:get(port, State),
    Sso = maps:get(sso, State),
    Full = full_credential(Sso),
    Headers = Extra#{<<"x-imboy-organization">> => maps:get(ext_org, Sso)},
    intbe02_http_support:http(Port, <<"POST">>, Path, Body, Headers#{signed_credential => Full}).

full_credential(Sso) ->
    Prefix = maps:get(key_prefix, Sso),
    Secret = maps:get(secret, Sso),
    <<Prefix/binary, ".", Secret/binary>>.

%% INT-52..56 system 腿通用请求：ibs_ 全凭证签名 + X-Imboy-Organization
%% （外部 org id；INT-51 org_policy=none 时语义为形状校验，同样带上）。
%% Idempotency-Key 由调用方经 Extra 带入（idem/1 委托）。
sys_http(State, Method, Path, Body, Extra) ->
    Port = maps:get(port, State),
    Sso = maps:get(sso, State),
    Full = full_credential(Sso),
    %% merge 语义：调用方可经 Extra 覆盖组织头（INT-51 字节相等负例需
    %% body==header 成对换目标）
    Headers = maps:merge(#{<<"x-imboy-organization">> => maps:get(ext_org, Sso)}, Extra),
    intbe02_http_support:http(Port, Method, Path, Body, Headers#{signed_credential => Full}).

%% R05 家族迁移（IMBOY_Internal_API_ROOT）：应用域凭证腿被 R04 删除后的
%% 单点替代——返回与 intbe02_http_support:auth/1 同形的头 map，供
%% wiring/audit 等直接拼头调用点原地换腿。要求 State 携带 sso
%% （intbe02_sso_support:setup_all/0）。
sys_headers(State) ->
    Sso = maps:get(sso, State),
    #{
        <<"x-imboy-organization">> => maps:get(ext_org, Sso),
        signed_credential => full_credential(Sso)
    }.

%% 铸造一份合法断言 + 请求 body。Opts（二进制键）覆盖：
%%   <<"iss">> / <<"ext_org">> / <<"ext_sub">> / <<"aud">> /
%%   iat_offset / exp_offset（秒偏移） / <<"jti">> / <<"code_challenge">> /
%%   <<"code_challenge_method">> / tamper_assertion（签名后篡改正文）
%% 返回 {Jti, BodyMap}。默认全部合法（200 路径）。
mint_valid(State) ->
    mint_valid(State, #{}).

mint_valid(State, Opts) ->
    Sso = maps:get(sso, State),
    Now = erlang:system_time(second),
    Iss = maps:get(<<"iss">>, Opts, maps:get(key_prefix, Sso)),
    ExtOrg = maps:get(<<"ext_org">>, Opts, maps:get(ext_org, Sso)),
    ExtSub = maps:get(<<"ext_sub">>, Opts, maps:get(ext_sub, Sso)),
    Iat = maps:get(iat_abs, Opts, Now - 1 + maps:get(iat_offset, Opts, 0)),
    Exp = maps:get(exp_abs, Opts, Now + 60 + maps:get(exp_offset, Opts, 0)),
    Jti = maps:get(<<"jti">>, Opts, default_jti()),
    Aud = maps:get(<<"aud">>, Opts, maps:get(aud, Sso)),
    Canonical =
        case enterprise_sso_logic:build_canonical(Iss, ExtOrg, ExtSub, Iat, Exp, Jti, Aud) of
            {ok, C} ->
                C;
            {error, Rj} ->
                erlang:error({mint_rejected, Rj, Iss, ExtOrg, ExtSub, Iat, Exp, Jti, Aud})
        end,
    Canonical2 =
        case maps:get(tamper_assertion, Opts, false) of
            true -> <<Canonical/binary, "x">>;
            false -> Canonical
        end,
    Sig = enterprise_sso_logic:sign_assertion(Canonical, maps:get(secret, Sso)),
    Challenge = maps:get(<<"code_challenge">>, Opts, maps:get(challenge, Sso)),
    CCM = maps:get(<<"code_challenge_method">>, Opts, <<"S256">>),
    Body = #{
        <<"assertion">> => Canonical2,
        <<"assertion_signature">> => Sig,
        <<"code_challenge">> => Challenge,
        <<"code_challenge_method">> => CCM
    },
    {Jti, Body}.

default_jti() ->
    %% 24 hex 字符恒 >= JTI 最小 16 字节（勿用 unique_integer——数值短时
    %% 拼接结果可能跌破 16 字节下限，本轮 T-12a 首跑已实证）。
    binary:encode_hex(crypto:strong_rand_bytes(12), lowercase).

sql_one(State, Sql) ->
    sql_one(State, Sql, []).

sql_one(State, Sql, Params) ->
    intbe02_http_support:one(maps:get(conn, State), Sql, Params).

sql_exec(State, IoData) when is_list(IoData); is_binary(IoData) ->
    intbe02_http_support:sql_exec(maps:get(conn, State), IoData).

%% 参数化写（blob/TSID/字符串值必须走这里，禁止内插）。
sql_q(State, Sql, Params) ->
    C = maps:get(conn, State),
    case elib_pg:query(C, Sql, Params) of
        {ok, _} -> ok;
        {error, Reason} -> erlang:error({intapi_sso_sql_error, Reason, Sql})
    end.

cover_op(State, OpId) when is_binary(OpId) ->
    intbe02_http_support:cover(OpId, State).
