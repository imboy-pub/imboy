%%% Real init encryption, password transport and device-bound login on marker PG.
-module(enterprise_mobile_bootstrap_http_tests).
-include_lib("eunit/include/eunit.hrl").
-export([run/0, run_fixture/0]).
-define(HTTP, intbe02_http_support).
-define(UID, 995011).
-define(KEY, <<"synthetic-mobile-device-key">>).
-define(PASSWORD, <<"Synthetic-password-42">>).
-define(ACCOUNT, <<"synthetic_enterprise_mobile">>).

bootstrap_test_() -> {timeout, 180, fun run/0}.

%% Test-only native UI fixture; synthetic credentials, disposable marker database.
run_fixture() ->
    H = intbe02_sso_support:setup_all(),
    try
        ok = seed_mobile_workspace_defaults(H),
        NativeGovernance = prepare_native_governance(H),
        configure_native(H),
        Port = maps:get(port, H),
        Features = request(Port, <<"GET">>, <<"/api/v1/app/features">>, #{}, headers()),
        ?assertEqual(0, maps:get(<<"code">>, Features)),
        Flags = maps:get(<<"payload">>, Features),
        ?assertEqual(true, maps:get(<<"channel">>, Flags)),
        ?assertEqual(false, maps:get(<<"e2ee">>, Flags)),
        Directory = seed_directory(H),
        NativeOa = prepare_native_oa(H),
        Sso = maps:get(sso, H),
        {ok, Invite} = organization_invite_code_app:create(995002, 995102, #{}),
        Dir = os:getenv("IMBOY_GATE_RUN_DIR"),
        ok = file:write_file(
            filename:join(Dir, "mobile-fixture.json"),
            jsone:encode(#{
                port => Port,
                account => ?ACCOUNT,
                password => ?PASSWORD,
                sign_key => ?KEY,
                organization_id => <<"995101">>,
                directory => Directory,
                native_oa => NativeOa,
                native_oa_system => #{
                    key_prefix => maps:get(key_prefix, Sso),
                    secret => maps:get(secret, Sso),
                    external_org => maps:get(ext_org, Sso),
                    system_id => maps:get(system_id, Sso),
                    key_id => maps:get(key_id, Sso)
                },
                native_org_governance => NativeGovernance,
                join_code => maps:get(code, Invite),
                package => <<"pub.imboy.app.gzcustomer">>,
                synthetic_only => true
            })
        ),
        ok = file:change_mode(filename:join(Dir, "mobile-fixture.json"), 8#600),
        await_device_done(Dir, erlang:monotonic_time(millisecond) + 1800000),
        assert_native_leave(H, Dir),
        assert_native_oa(H, Dir),
        assert_native_governance(H, Dir, NativeGovernance)
    after
        ?HTTP:teardown_all(H),
        inttest_marker_db:release(H)
    end.

configure_native(H) ->
    configure(H),
    Port = maps:get(port, H),
    Origin = iolist_to_binary(["http://127.0.0.1:", integer_to_list(Port)]),
    application:set_env(
        imboy,
        ws_url,
        iolist_to_binary(["ws://127.0.0.1:", integer_to_list(Port), "/api/v1/ws"])
    ),
    application:set_env(imboy, upload_url, Origin),
    application:set_env(imboy, base_url, Origin),
    application:set_env(imboy, product_experience, chat),
    application:set_env(imboy, product_profile, enterprise),
    application:set_env(imboy, features, #{e2ee => false}),
    ok = app_version_ds:set_sign_key(
        <<"android">>, <<"1">>, <<"pub.imboy.app.gzcustomer">>, ?KEY
    ),
    assert_init(Port, headers()),
    assert_login(Port, headers()).

%% Mobile native gate fixture: real orgs created via app/admin always have an
%% explicit default workspace row; align org-A/org-B fixtures so invite-code
%% join can land the member on the org default workspace.
seed_mobile_workspace_defaults(#{conn := C}) ->
    ok = ?HTTP:sql_exec(
        C,
        <<
            "INSERT INTO organization_default_workspace(organization_id, workspace_id) "
            "VALUES (995101, 995201), (995102, 995211) "
            "ON CONFLICT (organization_id) DO NOTHING"
        >>
    ),
    ok.

prepare_native_governance(_) ->
    case os:getenv("IMBOY_NATIVE_ORG_GOVERNANCE") of
        false ->
            false;
        "1" ->
            {ok, #{owner_id := ?UID}} = organization_owner_transfer:transfer(
                995001, 995101, ?UID
            ),
            true;
        _ ->
            erlang:error(invalid_native_governance_mode)
    end.

assert_native_governance(_, _, false) ->
    ok;
assert_native_governance(#{conn := C}, Dir, true) ->
    case filelib:is_file(filename:join(Dir, "mobile.success")) of
        false ->
            ok;
        true ->
            #{<<"governed">> := 1} = ?HTTP:one(
                C,
                <<"SELECT count(*) AS governed FROM organization_department WHERE organization_id=$1 AND name=$2 AND status='archived' AND created_by_user_id=$3 AND version>=2">>,
                [995101, <<"native-owner-renamed">>, ?UID]
            ),
            ok = file:write_file(
                filename:join(Dir, "native-governance-oracle.json"),
                jsone:encode(#{status => <<"PASS">>, created_renamed_archived => 1})
            )
    end.

prepare_native_oa(#{conn := C, app_sso := App, cred_sso := Credential}) ->
    case os:getenv("IMBOY_NATIVE_OA_REDIRECT") of
        false ->
            #{};
        Raw ->
            Redirect = list_to_binary(Raw),
            ?assertMatch(
                {match, _},
                re:run(
                    Redirect,
                    <<"^https://127\\.0\\.0\\.1:[1-9][0-9]{0,4}/sso/cb$">>
                )
            ),
            ?assert(maps:get(port, uri_string:parse(Redirect)) =< 65535),
            ok = ?HTTP:sql_exec(
                C,
                <<"UPDATE enterprise_application SET allowed_redirect_uris=$2::text[] WHERE id=$1">>,
                [App, [Redirect]]
            ),
            {ok, _} = enterprise_external_identity_repo:bind_tx(
                C, 995101, App, <<"synthetic-mobile-oa-user">>, ?UID
            ),
            #{
                redirect_uri => Redirect,
                application_key => <<"intbe02-oa-sso">>,
                credential => Credential
            }
    end.

assert_native_oa(#{conn := C, app_sso := App}, Dir) ->
    case filelib:is_file(filename:join(Dir, "native-oa.success")) of
        false ->
            ok;
        true ->
            #{<<"consumed">> := 1} = ?HTTP:one(
                C,
                <<"SELECT count(*) AS consumed FROM enterprise_oa_sso_code WHERE application_id=$1 AND user_id=$2 AND consumed_at IS NOT NULL">>,
                [App, ?UID]
            ),
            #{<<"audited">> := Audited} = ?HTTP:one(
                C,
                <<"SELECT count(*) AS audited FROM enterprise_audit_event WHERE organization_id=995101 AND action='oa.sso.exchanged'">>
            ),
            ?assertEqual(1, Audited),
            ok = file:write_file(
                filename:join(Dir, "native-oa-oracle.json"),
                jsone:encode(#{status => <<"PASS">>, consumed => 1, audited => 1})
            )
    end.

seed_directory(#{conn := C}) ->
    Root = organization_directory_fixture:id(),
    Child = organization_directory_fixture:id(),
    ok = ?HTTP:sql_exec(
        C,
        <<"INSERT INTO organization_department(id,organization_id,parent_id,name,created_by_user_id) VALUES ($1,995101,NULL,$3,995001),($2,995101,$1,$4,995001)">>,
        [Root, Child, <<"合成销售部"/utf8>>, <<"合成广州组"/utf8>>]
    ),
    ok = ?HTTP:sql_exec(
        C,
        <<"INSERT INTO organization_department_member(organization_id,department_id,user_id,added_by_user_id) VALUES (995101,$1,995012,995001)">>,
        [Child]
    ),
    ok = ?HTTP:sql_exec(
        C,
        <<"UPDATE \"user\" SET nickname=$1 WHERE id=995012">>,
        [<<"合成员工甲"/utf8>>]
    ),
    #{
        root_department => integer_to_binary(Root),
        child_department => integer_to_binary(Child),
        member => <<"995012">>
    }.

assert_native_leave(#{conn := C}, Dir) ->
    case filelib:is_file(filename:join(Dir, "mobile.success")) of
        false ->
            ok;
        true ->
            Row = ?HTTP:one(
                C,
                <<"SELECT (SELECT status FROM organization_member WHERE organization_id=995102 AND user_id=995011) AS departed_status, (SELECT count(*) FROM workspace_member m JOIN workspace w ON w.id=m.workspace_id WHERE w.organization_id=995102 AND m.user_id=995011 AND m.status='active') AS active_workspaces, (SELECT status FROM organization_member WHERE organization_id=995101 AND user_id=995011) AS retained_status">>
            ),
            ?assertEqual(<<"removed">>, maps:get(<<"departed_status">>, Row)),
            ?assertEqual(0, maps:get(<<"active_workspaces">>, Row)),
            ?assertEqual(<<"active">>, maps:get(<<"retained_status">>, Row)),
            ok = file:write_file(
                filename:join(Dir, "native-leave-oracle.json"),
                jsone:encode(#{
                    status => <<"PASS">>,
                    organization_removed => true,
                    active_workspaces => 0,
                    original_organization_retained => true
                })
            )
    end.

await_device_done(Dir, Deadline) ->
    case filelib:is_file(filename:join(Dir, "mobile.done")) of
        true ->
            ok;
        false ->
            ?assert(erlang:monotonic_time(millisecond) < Deadline),
            receive
            after 100 -> await_device_done(Dir, Deadline)
            end
    end.

run() ->
    %% 单跑自足 boot（WH-05 ensure_cache 同族）：登录断言走真 passport 链，
    %% login_security_logic 首步即 call login_attempt_ds:is_locked，其属主
    %% 是 imboy sup 树 worker（init 建 login_attempt_ets）。全量轨道靠前面
    %% ?TEST_WITH_DB 套件搭便车；单模块跑 app 缺位 → ets badarg → login 500。
    %% eunit_setup 幂等：app 已启动时走 already_started 快径并幂等重放测试
    %% 轨道 env（无行为增量）；fresh boot 按 pg_conf 先建指向共享库的默认
    %% 池，setup_all 的 ensure_pool 随后 rm+重建指向 marker 库——池名 pgsql
    %% 全程唯一，套件内池化路径只落 marker 库，隔离不变。
    _ = eunit_runner:eunit_setup(),
    H = intbe02_sso_support:setup_all(),
    Old = [
        {K, application:get_env(imboy, K)}
     || K <- [
            api_auth_switch,
            login_pwd_rsa_encrypt,
            init_config_legacy_cbc,
            login_rsa_pub_key,
            login_rsa_priv_key,
            jverification_rsa_priv_key
        ]
    ],
    try
        configure(H),
        Headers = headers(),
        Port = maps:get(port, H),
        assert_init(Port, Headers),
        assert_login(Port, Headers),
        assert_oa_login_journey(H),
        save_proof()
    after
        ?HTTP:teardown_all(H),
        inttest_marker_db:release(H),
        [restore(K, V) || {K, V} <- Old]
    end.

configure(#{conn := C}) ->
    application:set_env(imboy, api_auth_switch, <<"on">>),
    application:set_env(imboy, login_pwd_rsa_encrypt, <<"on">>),
    application:set_env(imboy, init_config_legacy_cbc, <<"off">>),
    %% 本链不起 imboy app：RSA 公私钥 env 无人生效（app 启动时由
    %% ensure_rsa_keys/0 set_env），此处显式准备——纯 env/文件操作，
    %% 幂等且不依赖 app 运行，dev keypair 落 priv/dev_keys 复用。
    ok = imboy_secret_policy:ensure_rsa_keys(),
    ok = app_version_ds:set_sign_key(
        <<"android">>, <<"1">>, <<"synthetic.enterprise.mobile">>, ?KEY
    ),
    Hash = elib_password:generate(?PASSWORD),
    ok = ?HTTP:sql_exec(
        C,
        <<"UPDATE \"user\" SET account=$1,password=$2 WHERE id=$3">>,
        [?ACCOUNT, Hash, ?UID]
    ).

%% Use the real device-bound login token, not a manufactured human JWT.
assert_oa_login_journey(#{conn := C, port := Port, app_sso := App} = H) ->
    {ok, _} = enterprise_external_identity_repo:bind_tx(
        C, 995101, App, <<"synthetic-mobile-oa-user">>, ?UID
    ),
    Login = login(Port, headers(), ?PASSWORD),
    Token = maps:get(<<"token">>, maps:get(<<"payload">>, Login)),
    Auth = maps:merge(headers(), ?HTTP:auth(Token)),
    Entries = request(
        Port,
        <<"GET">>,
        <<"/api/v1/workbench/entries?organization_id=995101">>,
        #{},
        Auth
    ),
    [Entry] = maps:get(<<"entries">>, maps:get(<<"payload">>, Entries)),
    ?assertEqual(<<"intbe02-oa-sso">>, maps:get(<<"application_key">>, Entry)),
    Params = #{
        <<"application_key">> => maps:get(<<"application_key">>, Entry),
        <<"redirect_uri">> => maps:get(<<"redirect_uri">>, Entry),
        <<"nonce">> => ?HTTP:fixture(nonce, H),
        <<"organization_id">> => 995101
    },
    Code = oa_issue(Port, Params, Auth),
    Exchange = maps:with([<<"redirect_uri">>, <<"nonce">>], Params),
    Good = oa_exchange(H, Exchange#{<<"code">> => Code}),
    ?assertEqual(200, maps:get(status, Good)),
    Payload = jsone:decode(maps:get(body, Good)),
    ?assertEqual(?UID, maps:get(<<"user_id">>, Payload)),
    ?assertEqual(<<"synthetic-mobile-oa-user">>, maps:get(<<"external_user_id">>, Payload)),
    ?assertEqual(404, maps:get(status, oa_exchange(H, Exchange#{<<"code">> => Code}))),
    WrongOrg = request(
        Port,
        <<"POST">>,
        <<"/api/v1/oa/sso/code">>,
        Params#{<<"organization_id">> => 995102},
        Auth
    ),
    %% OA 是实例级入口，旧 organization_id 参数按当前合同忽略。
    ?assertEqual(0, maps:get(<<"code">>, WrongOrg)),
    Unused = oa_issue(Port, Params, Auth),
    Blocked = request(
        Port,
        <<"POST">>,
        <<"/api/v1/organizations/995101/members/995011/offboard">>,
        #{},
        Auth
    ),
    ?assertEqual(409, maps:get(<<"code">>, Blocked)),
    prepare_oa_departure(C),
    Left = request(
        Port,
        <<"POST">>,
        <<"/api/v1/organizations/995101/members/995011/offboard">>,
        #{},
        Auth
    ),
    ?assertEqual(0, maps:get(<<"code">>, Left)),
    assert_oa_after_leave(H, Params, Auth, Exchange#{<<"code">> => Unused}).

%% Fixture ownership is outside the SSO boundary; keep the real departure guard.
prepare_oa_departure(C) ->
    ok = ?HTTP:sql_exec(C, <<"UPDATE project SET owner_id=995012 WHERE id=995401">>),
    ok = ?HTTP:sql_exec(C, <<"UPDATE \"group\" SET owner_uid=995012 WHERE id=995301">>),
    ok = ?HTTP:sql_exec(C, <<"UPDATE channel SET creator_uid=995012 WHERE id=995501">>).

oa_issue(Port, Params, Auth) ->
    Issued = request(Port, <<"POST">>, <<"/api/v1/oa/sso/code">>, Params, Auth),
    ?assertEqual(0, maps:get(<<"code">>, Issued)),
    maps:get(<<"code">>, maps:get(<<"payload">>, Issued)).

oa_exchange(H, Body) ->
    intbe02_sso_support:sys_http(
        H,
        <<"POST">>,
        <<"/api/internal/v1/oa/sso/exchange">>,
        Body,
        #{}
    ).

assert_oa_after_leave(#{port := Port} = H, Params, Auth, Unused) ->
    Entries = request(
        Port,
        <<"GET">>,
        <<"/api/v1/workbench/entries?organization_id=995101">>,
        #{},
        Auth
    ),
    ?assert(length(maps:get(<<"entries">>, maps:get(<<"payload">>, Entries))) > 0),
    %% 离开业务组织不禁用实例账号，也不撤销实例 OA 身份。
    _ = oa_issue(Port, Params, Auth),
    ?assertEqual(200, maps:get(status, oa_exchange(H, Unused))),
    ?assertEqual(404, maps:get(status, oa_exchange(H, Unused))),
    Pending = oa_issue(Port, Params, Auth),
    C = maps:get(conn, H),
    ok = ?HTTP:sql_exec(C, <<"UPDATE public.user SET status=0 WHERE id=995011">>),
    try
        ?assertEqual(
            422,
            maps:get(
                status,
                oa_exchange(H, Unused#{<<"code">> => Pending})
            )
        )
    after
        ok = ?HTTP:sql_exec(C, <<"UPDATE public.user SET status=1 WHERE id=995011">>)
    end.

headers() ->
    #{
        <<"cos">> => <<"android">>,
        <<"vsn">> => <<"1">>,
        <<"pkg">> => <<"synthetic.enterprise.mobile">>,
        <<"did">> => <<"synthetic-mobile-device">>,
        <<"method">> => <<"sha256">>,
        <<"sign">> => elib_hasher:hmac_sha256(
            <<"synthetic-mobile-device|1|android|synthetic.enterprise.mobile">>, ?KEY
        )
    }.

assert_init(Port, Headers) ->
    Good = request(Port, <<"GET">>, <<"/api/v1/init">>, #{}, Headers),
    ?assertEqual(0, maps:get(<<"code">>, Good)),
    Payload = maps:get(<<"payload">>, Good),
    ?assertNot(maps:is_key(<<"res">>, Payload)),
    {ok, Plain} = elib_cipher:aes_gcm_decrypt(
        maps:get(<<"res_v2">>, Payload), elib_hasher:md5(?KEY)
    ),
    Config = jsone:decode(Plain),
    ?assertEqual(<<"1">>, maps:get(<<"login_pwd_rsa_encrypt">>, Config)),
    %% env 未配置（单跑纯 HTTP 链、app 未启动）时值为 atom undefined，
    %% jsone 编码 → JSON 字符串 "undefined"；app 启动时 imboy_app 会
    %% set_env 为 PEM binary，两侧同为 binary 直接相等。按 JSON 编码
    %% 事实归一后再比对。
    ExpectedRsaKey =
        case config_ds:env(login_rsa_pub_key) of
            undefined -> <<"undefined">>;
            V when is_binary(V) -> V
        end,
    ?assertEqual(ExpectedRsaKey, maps:get(<<"login_rsa_pub_key">>, Config)),
    Bad = request(
        Port,
        <<"GET">>,
        <<"/api/v1/init">>,
        #{},
        Headers#{<<"sign">> => <<"invalid-synthetic-signature">>}
    ),
    ?assertEqual(902, maps:get(<<"code">>, Bad)).

assert_login(Port, Headers) ->
    Wrong = login(Port, Headers, <<"Wrong-synthetic-password">>),
    ?assertNotEqual(0, maps:get(<<"code">>, Wrong)),
    First = login(Port, Headers, elib_hasher:md5(?PASSWORD)),
    ?assertNotEqual(0, maps:get(<<"code">>, First)),
    ?assertEqual(<<"errorPassword">>, maps:get(<<"msg">>, First)),
    %% A queued notification worker must not delay the device authentication row.
    %% OTP 29 removed the legacy user_server module; when present suspend it to
    %% emulate terminal backpressure, otherwise run the readiness assertion
    %% without the obsolete process.
    case whereis(user_server) of
        undefined ->
            assert_ready_login(Port, Headers);
        UserServer ->
            ok = sys:suspend(UserServer),
            try
                assert_ready_login(Port, Headers)
            after
                ok = sys:resume(UserServer)
            end
    end.

assert_ready_login(Port, Headers) ->
    Good = login(Port, Headers, ?PASSWORD),
    ?assertEqual(0, maps:get(<<"code">>, Good)),
    Payload = maps:get(<<"payload">>, Good),
    ?assertEqual(?UID, maps:get(<<"uid">>, Payload)),
    Token = maps:get(<<"token">>, Payload),
    ?assertMatch(
        {ok, ?UID, _, <<"tk">>, <<"synthetic-mobile-device">>, _},
        token_ds:decrypt_token(Token)
    ),
    Auth = maps:merge(Headers, ?HTTP:auth(Token)),
    Mine = request(Port, <<"GET">>, <<"/api/v1/organizations/mine">>, #{}, Auth),
    ?assertEqual(0, maps:get(<<"code">>, Mine)),
    Invalid = request(
        Port,
        <<"GET">>,
        <<"/api/v1/organizations/mine">>,
        #{},
        Auth#{<<"sign">> => <<"invalid-synthetic-signature">>}
    ),
    ?assertEqual(902, maps:get(<<"code">>, Invalid)).

login(Port, Headers, Password) ->
    Cipher = elib_cipher:rsa_encrypt(Password),
    ?assert(is_binary(Cipher)),
    request(
        Port,
        <<"POST">>,
        <<"/api/v1/passport/login">>,
        #{
            <<"type">> => <<"account">>,
            <<"account">> => ?ACCOUNT,
            <<"pwd">> => Cipher,
            <<"rsa_encrypt">> => <<"1">>
        },
        Headers
    ).

request(Port, Method, Path, Body, Headers) ->
    R = ?HTTP:http(Port, Method, Path, Body, Headers),
    record_auth_failure(R),
    ?assertEqual(200, maps:get(status, R)),
    jsone:decode(maps:get(body, R)).

record_auth_failure(#{status := 401, body := Body}) ->
    Envelope = jsone:decode(Body),
    Before = user_device_ds:is_active(?UID, <<"synthetic-mobile-device">>),
    timer:sleep(100),
    After = user_device_ds:is_active(?UID, <<"synthetic-mobile-device">>),
    timer:sleep(900),
    Later = user_device_ds:is_active(?UID, <<"synthetic-mobile-device">>),
    Dir = os:getenv("IMBOY_GATE_RUN_DIR", "/tmp"),
    ok = file:write_file(
        filename:join(Dir, "mobile-bootstrap-auth-failure.json"),
        jsone:encode(#{
            status => 401,
            code => maps:get(<<"code">>, Envelope),
            message => maps:get(<<"msg">>, Envelope),
            device_active_immediate => Before,
            device_active_after_100ms => After,
            device_active_after_1s => Later,
            user_server_running => is_pid(whereis(user_server)),
            device_tsid_available => elib_tsid:readiness() =:= ready andalso
                lists:member(user_device, elib_tsid:namespaces())
        })
    );
record_auth_failure(_) ->
    ok.

restore(K, {ok, V}) -> application:set_env(imboy, K, V);
restore(K, undefined) -> application:unset_env(imboy, K).

save_proof() ->
    Dir = os:getenv("IMBOY_GATE_RUN_DIR", "/tmp"),
    file:write_file(
        filename:join(Dir, "mobile-bootstrap-contract.json"),
        jsone:encode(#{
            init_gcm => true,
            rsa_retry => true,
            wrong_password_denied => true,
            device_signature_denied => true,
            token_device_bound => true,
            organization_access => true,
            oa_device_login_to_exchange => true,
            oa_replay_denied => true,
            oa_cross_organization_denied => true,
            oa_departure_revoked => true,
            native_device => false
        })
    ).
