%% e2e10_leg — E2E10 通用 SSO 客户端链后端腿（RUN01；锚点审计 §2 E2E10 修正锚）。
%%
%% 链路（栈 VM 同路径，A 轨 HTTP 真签）：
%%   GI-31 POST /api/internal/v1/sso/login/tickets（ibs_ HMAC + org 头；
%%     断言=leg 内自签 canonical（enterprise_sso_logic:build_canonical/7 +
%%     sign_assertion/2，iss=凭证前缀、签名密钥=secret 段））→ 200 ticket。
%%   GI-32 POST /sso/login/exchange（根命名空间匿名；E10-1 新锚）→
%%     200 会话（uid/token/refreshtoken）。
%%   负例族（E10-3/E10-5）：replay / 签名篡改 / expired / future-dated /
%%     audience_mismatch / organization_mismatch / invalid_ticket。
%%   DB oracle（E10-4）：enterprise_internal_assertion_nonce 行存在。
-module(e2e10_leg).

-export([run_stack/0]).

-include_lib("deps/epgsql/include/epgsql.hrl").

-define(ORG, 998201).
-define(HUMAN, 998211).
-define(SYS, 998202).
-define(SECRET, <<"e2e10_sys_key_secret_0123456789abcdef">>).
-define(EXT_ORG, <<"EXT-99820201">>).
-define(EXT_SUB, <<"EXT-99820211">>).
-define(AUD, <<"imboy">>).
-define(ISSUE_PATH, <<"/api/internal/v1/sso/login/tickets">>).
-define(EXCH_PATH, <<"/sso/login/exchange">>).
-define(VERIFIER,
    %% RFC 7636 附录 B
    <<"dBjftJeZ4CVP-mB92K27uhbUJU1p1r_wW1gFWFOEjXk">>
).

%% 栈基址：E2E_BASE 环境变量可覆盖（RUN01 W2 第二 VM 独立端口形态——
%% 不触碰 A0 常驻栈@9800；缺省仍是 9800 与既有腿一致）。
base() ->
    case os:getenv("E2E_BASE") of
        false -> <<"http://127.0.0.1:9800">>;
        B -> list_to_binary(B)
    end.

run_stack() ->
    Q = fun(Sql, Params) ->
        case elib_pg:query(Sql, Params) of
            {ok, Rows} -> {ok, Rows};
            {error, #error{code = <<"23505">>}} -> {ok, duplicate_skipped};
            {error, Reason} -> erlang:error({seed_failed, Reason, Sql})
        end
    end,
    seed(Q),
    {ok, Key} =
        elib_pg:with_tx(fun(Conn) ->
            enterprise_integration_ops:issue_key_tx(Conn, ?SYS, ?SECRET, undefined, null)
        end),
    Credential = maps:get(credential, Key),
    [Prefix, SecretPart] = binary:split(Credential, <<".">>),
    OrgHdr = #{<<"x-imboy-organization">> => ?EXT_ORG},
    Now = erlang:system_time(second),
    Verifier = ?VERIFIER,
    %% 正例：签发 200 ticket
    PosJti = <<"e2e10-jti-positive-000001">>,
    PosAssertion = assertion(
        Prefix,
        ?EXT_ORG,
        ?EXT_SUB,
        Now - 5,
        Now + 55,
        PosJti,
        ?AUD,
        SecretPart
    ),
    {SIssue, _HI, BIssue} =
        post(Credential, ?ISSUE_PATH, PosAssertion, OrgHdr),
    IssueEnv = jsone:decode(BIssue),
    Ticket = maps:get(<<"ticket">>, IssueEnv, null),
    io:format(
        "issue_status=~p ticket_len=~p~n",
        [
            SIssue,
            case Ticket of
                null -> null;
                _ -> byte_size(Ticket)
            end
        ]
    ),
    %% 正例：交换 200 会话（GI-32 根命名空间匿名）
    ExBody = jsone:encode(#{
        <<"ticket">> => Ticket,
        <<"code_verifier">> => Verifier,
        <<"did">> => <<"e2e10-did-0001">>
    }),
    {SEx, _HE, BEx} = post(Credential, ?EXCH_PATH, ExBody, #{}),
    ExEnv = jsone:decode(BEx),
    io:format(
        "exchange_status=~p uid=~p raw=~s~n",
        [
            SEx,
            maps:get(<<"uid">>, ExEnv, null),
            binary:part(BEx, 0, min(200, byte_size(BEx)))
        ]
    ),
    %% 负例 1：同 jti 重放（⑥ nonce ON CONFLICT）→ assertion_replay 401
    {SReplay, _, BReplay} = post(Credential, ?ISSUE_PATH, PosAssertion, OrgHdr),
    %% 负例 2：签名篡改（③）→ assertion_signature_invalid 401
    BadJti = <<"e2e10-jti-badsig-00000001">>,
    BadSigAssertion = flip_sig(
        assertion(
            Prefix, ?EXT_ORG, ?EXT_SUB, Now - 5, Now + 55, BadJti, ?AUD, SecretPart
        )
    ),
    {SBadSig, _, BBadSig} = post(Credential, ?ISSUE_PATH, BadSigAssertion, OrgHdr),
    %% 负例 3：exp 过期（④）→ assertion_expired 401
    ExpAssertion = assertion(
        Prefix,
        ?EXT_ORG,
        ?EXT_SUB,
        Now - 400,
        Now - 10,
        <<"e2e10-jti-expired-0000001">>,
        ?AUD,
        SecretPart
    ),
    {SExp, _, BExp} = post(Credential, ?ISSUE_PATH, ExpAssertion, OrgHdr),
    %% 负例 4：future-dated（④′：iat>now+300 独立失败码不混 replay）→ assertion_expired
    FutAssertion = assertion(
        Prefix,
        ?EXT_ORG,
        ?EXT_SUB,
        Now + 400,
        Now + 500,
        <<"e2e10-jti-future-00000001">>,
        ?AUD,
        SecretPart
    ),
    {SFut, _, BFut} = post(Credential, ?ISSUE_PATH, FutAssertion, OrgHdr),
    %% 负例 5：aud 未注册（⑤ 缺省拒绝）→ audience_mismatch 401
    AudAssertion = assertion(
        Prefix,
        ?EXT_ORG,
        ?EXT_SUB,
        Now - 5,
        Now + 55,
        <<"e2e10-jti-badaud-0000001">>,
        <<"other-app">>,
        SecretPart
    ),
    {SAud, _, BAud} = post(Credential, ?ISSUE_PATH, AudAssertion, OrgHdr),
    %% 负例 6：ext_org ≠ 绑定登记（⑦ 逐字节）→ organization_mismatch 400
    OrgAssertion = assertion(
        Prefix,
        <<"EXT-OTHER-998299">>,
        ?EXT_SUB,
        Now - 5,
        Now + 55,
        <<"e2e10-jti-badorg-0000001">>,
        ?AUD,
        SecretPart
    ),
    {SOrg, _, BOrg} = post(Credential, ?ISSUE_PATH, OrgAssertion, OrgHdr),
    %% 负例 7：未知 ticket 交换 → invalid_ticket 401
    FakeTicket = <<"sso_", (binary:copy(<<"a">>, 43))/binary>>,
    FakeBody = jsone:encode(#{
        <<"ticket">> => FakeTicket,
        <<"code_verifier">> => Verifier,
        <<"did">> => <<"e2e10-did-0002">>
    }),
    {SFake, _, BFake} = post(Credential, ?EXCH_PATH, FakeBody, #{}),
    io:format("fake_ticket_status=~p raw=~s~n", [SFake, BFake]),
    %% DB oracle（E10-4）：断言 nonce 行（key_locator=前缀, nonce=jti）
    {ok, NonceRows} = Q(
        <<
            "SELECT count(*)::int AS n FROM enterprise_internal_assertion_nonce "
            "WHERE key_locator=$1 AND nonce=$2"
        >>,
        [Prefix, PosJti]
    ),
    NonceN = maps:get(<<"n">>, hd(NonceRows)),
    Code = fun(B) ->
        maps:get(<<"code">>, maps:get(<<"error">>, jsone:decode(B), #{}), undefined)
    end,
    Assertions = [
        {issue_200, SIssue =:= 200},
        {ticket_47_prefix,
            is_binary(Ticket) andalso byte_size(Ticket) =:= 47 andalso
                binary:part(Ticket, 0, 4) =:= <<"sso_">>},
        {exchange_200, SEx =:= 200},
        {exchange_uid_mapped, maps:get(<<"uid">>, ExEnv, 0) =:= ?HUMAN},
        {exchange_token_binary, is_binary(maps:get(<<"token">>, ExEnv, null))},
        {replay_401_code, SReplay =:= 401 andalso Code(BReplay) =:= <<"assertion_replay">>},
        {badsig_401_code,
            SBadSig =:= 401 andalso Code(BBadSig) =:= <<"assertion_signature_invalid">>},
        {expired_401_code, SExp =:= 401 andalso Code(BExp) =:= <<"assertion_expired">>},
        {future_dated_expired_code, SFut =:= 401 andalso Code(BFut) =:= <<"assertion_expired">>},
        {aud_mismatch_401_code, SAud =:= 401 andalso Code(BAud) =:= <<"audience_mismatch">>},
        {org_mismatch_400_code, SOrg =:= 400 andalso Code(BOrg) =:= <<"organization_mismatch">>},
        {invalid_ticket_401_code, SFake =:= 401 andalso Code(BFake) =:= <<"invalid_ticket">>},
        {nonce_oracle_row, NonceN >= 1}
    ],
    Failed = [Id || {Id, false} <- Assertions],
    lists:foreach(
        fun({Id, Ok}) ->
            io:format("~s [~p]~n", [
                case Ok of
                    true -> "PASS";
                    false -> "FAIL"
                end,
                Id
            ])
        end,
        Assertions
    ),
    case Failed of
        [] ->
            io:format("E2E10_LEG_OK nonce_rows=~p~n", [NonceN]),
            {ok, #{nonce_rows => NonceN}};
        _ ->
            io:format("E2E10_LEG_FAIL ~p~n", [Failed]),
            {error, Failed}
    end.

assertion(Iss, ExtOrg, ExtSub, Iat, Exp, Jti, Aud, SecretPart) ->
    {ok, C} = enterprise_sso_logic:build_canonical(Iss, ExtOrg, ExtSub, Iat, Exp, Jti, Aud),
    %% 请求体字段=assertion 原文+签名+PKCE 挑战（GI-31 合同恰三工件）
    jsone:encode(#{
        <<"assertion">> => C,
        <<"assertion_signature">> => enterprise_sso_logic:sign_assertion(C, SecretPart),
        <<"code_challenge">> => enterprise_sso_logic:pkce_s256(?VERIFIER),
        <<"code_challenge_method">> => <<"S256">>
    }).

flip_sig(BodyJson) ->
    Env = jsone:decode(BodyJson),
    <<"sha256=", Sig/binary>> = maps:get(<<"assertion_signature">>, Env),
    Last = byte_size(Sig) - 1,
    <<Head:Last/binary, C/binary>> = Sig,
    Flip =
        case C of
            <<"0">> -> <<"1">>;
            _ -> <<"0">>
        end,
    jsone:encode(
        Env#{<<"assertion_signature">> => <<"sha256=", Head/binary, Flip/binary>>}
    ).

post(Credential, Path, BodyJson, Extra) ->
    e2e_http_driver:request(
        base(),
        <<"POST">>,
        Path,
        e2e_http_driver:ibs_headers(Credential, <<"POST">>, Path, BodyJson, Extra),
        BodyJson
    ).

seed(Q) ->
    Exists = fun(Tb, Id) ->
        case Q(<<"SELECT 1 AS one FROM ", Tb/binary, " WHERE id=$1">>, [Id]) of
            {ok, [_ | _]} -> true;
            _ -> false
        end
    end,
    case Exists(<<"\"user\"">>, ?HUMAN) of
        true ->
            ok;
        false ->
            Q(
                <<
                    "INSERT INTO \"user\" (id, password, account, reg_ip, reg_cosv,"
                    " account_type, status) VALUES ($1,'x','t998_e2e10_h1','127.0.0.1','x',0,1)"
                >>,
                [?HUMAN]
            ),
            ok
    end,
    case Exists(<<"organization">>, ?ORG) of
        true ->
            ok;
        false ->
            Q(
                <<
                    "INSERT INTO organization (id, name, owner_id, status, branding, settings,"
                    " created_at, updated_at) VALUES ($1,'t998_e2e10_org',$2,'active',"
                    "'{}'::jsonb,'{}'::jsonb, CURRENT_TIMESTAMP, CURRENT_TIMESTAMP)"
                >>,
                [?ORG, ?HUMAN]
            ),
            ok
    end,
    case Exists(<<"enterprise_integration_system">>, ?SYS) of
        true ->
            ok;
        false ->
            Q(
                <<
                    "INSERT INTO enterprise_integration_system "
                    "(id, name, display_name, status, configuration_version, created_at,"
                    " updated_at) VALUES ($1,'e2e10-sys','e2e10-sys-display','active',1,"
                    "CURRENT_TIMESTAMP,CURRENT_TIMESTAMP)"
                >>,
                [?SYS]
            ),
            ok
    end,
    Q(
        <<
            "INSERT INTO enterprise_integration_org_binding "
            "(system_id, external_organization_id, organization_id, enabled,"
            " authorization_expires_at, confirmed_owner_user_id, confirmed_at)"
            " VALUES ($1,$2,$3,true,CURRENT_TIMESTAMP + INTERVAL '30 days',$4,"
            " CURRENT_TIMESTAMP)"
        >>,
        [?SYS, ?EXT_ORG, ?ORG, ?HUMAN]
    ),
    case
        Q(
            <<
                "SELECT 1 AS one FROM enterprise_external_identity "
                "WHERE organization_id=$1 AND integration_system_id=$2 AND external_user_id=$3"
            >>,
            [?ORG, ?SYS, ?EXT_SUB]
        )
    of
        {ok, [_ | _]} ->
            ok;
        _ ->
            %% 00000303 后 source_kind/source_id=GENERATED ALWAYS（由
            %% application_id/integration_system_id 派生）——种 FK 输入即可
            Q(
                <<
                    "INSERT INTO enterprise_external_identity "
                    "(id, organization_id, application_id, external_user_id, user_id, status,"
                    " created_at, updated_at, integration_system_id)"
                    " VALUES ($1,$2,NULL,$3,$4,'active',CURRENT_TIMESTAMP,CURRENT_TIMESTAMP,$5)"
                >>,
                [998221, ?ORG, ?EXT_SUB, ?HUMAN, ?SYS]
            ),
            ok
    end,
    Q(
        <<
            "INSERT INTO enterprise_integration_sso_audience (integration_system_id, aud)"
            " VALUES ($1,$2)"
        >>,
        [?SYS, ?AUD]
    ),
    ok.
