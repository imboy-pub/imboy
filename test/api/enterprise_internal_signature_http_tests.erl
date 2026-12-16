-module(enterprise_internal_signature_http_tests).
-include_lib("eunit/include/eunit.hrl").

signature_http_test_() ->
    {timeout, 900, fun() -> isolated_pg_fixture:run_with_journal(fun run/0) end}.

run() ->
    %% R05 家族迁移（IMBOY_Internal_API_ROOT）：App 凭证腿随 R04 退役，
    %% 本套件全部签名/锁序/边界 drill 换 ibs_ 系统腿等价形。
    S = intbe02_sso_support:setup_all(),
    try
        C = maps:get(conn, S),
        enterprise_internal_audit_http_checks:reset(),
        transport(S),
        credential_lock_order(S),
        _ = enterprise_internal_wiring_http_tests:signature_positive_chain(S),
        webhook_application_boundary(S),
        ok = enterprise_internal_audit_http_checks:directory_sync(S),
        enterprise_directory_member_http_checks:run(S),
        directory_reads(S),
        bootstrap(S),
        ticket(S),
        credential_lifecycle(S),
        ?assertMatch(
            {ok, [#{<<"n">> := 0}]},
            elib_pg:query(
                C,
                <<"SELECT count(*) AS n FROM information_schema.columns WHERE table_name='enterprise_application' AND column_name='allowed_scopes'">>,
                []
            )
        ),
        ?assertMatch(
            {ok, [#{<<"n">> := 0}]},
            elib_pg:query(
                C,
                <<"SELECT count(*) AS n FROM enterprise_application_grant WHERE status='active'">>,
                []
            )
        )
    after
        intbe02_sso_support:teardown_all(S),
        inttest_marker_db:release(S)
    end.

credential_lock_order(#{conn := C, port := Port} = S) ->
    %% R05 家族迁移：锁序 drill 换 ibs_ 等价形——持 system 行 FOR UPDATE
    %% 时，认证链的 boundary SQL（FOR SHARE OF o,s,c,b）必须等待；等待
    %% 期间管理员更新 key 行不产生 Credential→System 死锁。
    Path = <<"/api/internal/v1/application">>,
    Headers = signed(
        sys_cred(S),
        <<"GET">>,
        Path,
        <<>>,
        org_hdr(S),
        sha256
    ),
    SysId = maps:get(system_id, maps:get(sso, S)),
    KeyId = maps:get(key_id, maps:get(sso, S)),
    exec(C, <<"BEGIN">>, []),
    try
        {ok, [_]} = elib_pg:query(
            C,
            <<"SELECT id FROM enterprise_integration_system WHERE id=$1 FOR UPDATE">>,
            [SysId]
        ),
        Parent = self(),
        Ref = make_ref(),
        spawn(fun() ->
            Parent ! {Ref, intbe02_http_support:http(Port, <<"GET">>, Path, <<>>, Headers)}
        end),
        await_application_lock(C, erlang:monotonic_time(millisecond) + 10000),
        exec(C, <<"SET LOCAL lock_timeout='2s'">>, []),
        exec(
            C,
            <<"UPDATE enterprise_integration_access_key SET status=status WHERE id=$1">>,
            [KeyId]
        ),
        exec(C, <<"COMMIT">>, []),
        receive
            {Ref, Reply} -> ?assertEqual(200, maps:get(status, Reply))
        after 20000 -> error(credential_lock_order_timeout)
        end
    after
        exec(C, <<"ROLLBACK">>, [])
    end.

await_application_lock(C, Deadline) ->
    {ok, _} = elib_pg:query(C, <<"SELECT pg_stat_clear_snapshot()">>, []),
    {ok, [#{<<"waiting">> := Waiting}]} = elib_pg:query(
        C,
        <<"SELECT EXISTS(SELECT 1 FROM pg_stat_activity WHERE datname=current_database() AND pid<>pg_backend_pid() AND wait_event_type='Lock' AND query LIKE '%FOR SHARE OF o,s,c,b%') AS waiting">>,
        []
    ),
    case Waiting of
        true ->
            ok;
        false ->
            case erlang:monotonic_time(millisecond) < Deadline of
                true ->
                    timer:sleep(20),
                    await_application_lock(C, Deadline);
                false ->
                    error(authentication_did_not_wait_for_system)
            end
    end.

webhook_application_boundary(#{conn := C} = S) ->
    %% R05 家族迁移：源隔离 drill 换系统形——外来 system（995903）归属的
    %% 投递行对本系统凭证不可见（replay 404 fail-closed）。
    ForeignSys = 995903,
    exec(
        C,
        <<
            "INSERT INTO enterprise_integration_system (id,name,display_name,status)"
            " VALUES ($1,'intapi-signature-foreign','intapi-signature-foreign','active')"
            " ON CONFLICT (name) DO NOTHING"
        >>,
        [ForeignSys]
    ),
    SysBin = integer_to_binary(ForeignSys),
    ok = intbe02_http_support:sql_exec(C, [
        <<"INSERT INTO bot_delivery (delivery_id, bot_id, event_type, payload,">>,
        <<" correlation_id, idempotency_key, webhook_url, webhook_host, pinned_ip,">>,
        <<" status, ewh_owner_organization_id, ewh_owner_integration_system_id,">>,
        <<" created_at, updated_at) VALUES ('intbe02-dlv-foreign', 'esys:">>,
        SysBin,
        <<"',">>,
        <<" 'file.confirmed', '{}', 'intbe02-corr-foreign', 'intbe02-dlv-idem-foreign',">>,
        <<" 'https://oa.customer.example.com/foreign/hook',">>,
        <<" 'oa.customer.example.com', '93.184.216.34', 'pending', 995101, ">>,
        SysBin,
        <<", NOW() - INTERVAL '2 days', NOW() - INTERVAL '2 days')">>
    ]),
    exec(
        C,
        <<"UPDATE bot_delivery SET status='success' WHERE delivery_id='intbe02-dlv-foreign'">>,
        []
    ),
    Reply = post(
        S,
        <<"/api/internal/v1/webhook/deliveries/intbe02-dlv-foreign/replay">>,
        #{},
        <<"signed-foreign-system-replay">>
    ),
    ?assertEqual(404, maps:get(status, Reply)).

transport(#{port := Port} = S) ->
    Path = <<"/api/internal/v1/application">>,
    Credential = sys_cred(S),
    H = signed(Credential, <<"GET">>, Path, <<>>, org_hdr(S), sha256),
    [_, Secret] = binary:split(Credential, <<".">>),
    {ok, Parsed} = enterprise_internal_signature:parse(H, erlang:system_time(second)),
    Canonical = enterprise_internal_signature:canonical(<<"GET">>, Path, <<>>, <<>>, Parsed#{
        headers => H
    }),
    UnsupportedCanonical = binary:replace(Canonical, <<"\nsha256\n">>, <<"\nsha512\n">>),
    UnsupportedHex = binary:encode_hex(
        crypto:mac(hmac, sha512, Secret, UnsupportedCanonical), lowercase
    ),
    Unsupported = H#{<<"x-imboy-signature">> => <<"sha512=", UnsupportedHex/binary>>},
    err(
        intbe02_http_support:http(Port, <<"GET">>, Path, <<>>, Unsupported),
        <<"invalid_credential">>
    ),
    Missing = intbe02_http_support:http(Port, <<"GET">>, Path, <<>>, #{}),
    err(Missing, <<"invalid_credential">>),
    Bearer = #{<<"authorization">> => <<"Bearer ", Credential/binary>>},
    err(intbe02_http_support:http(Port, <<"GET">>, Path, <<>>, Bearer), <<"invalid_credential">>),
    err(
        intbe02_http_support:http(Port, <<"GET">>, Path, <<>>, maps:merge(H, Bearer)),
        <<"invalid_credential">>
    ),
    First = intbe02_http_support:http(Port, <<"GET">>, Path, <<>>, H),
    ?assertEqual(200, maps:get(status, First)),
    Payload = jsone:decode(maps:get(body, First)),
    ?assertEqual(<<"hmac">>, maps:get(<<"authentication">>, Payload)),
    ?assertNot(maps:is_key(<<"granted_scopes">>, Payload)),
    err(intbe02_http_support:http(Port, <<"GET">>, Path, <<>>, H), <<"invalid_credential">>),
    H2 = signed(Credential, <<"GET">>, Path, <<>>, org_hdr(S), sha256),
    err(
        intbe02_http_support:http(Port, <<"GET">>, <<Path/binary, "?altered=1">>, <<>>, H2),
        <<"invalid_credential">>
    ),
    BadOrg = signed(
        Credential,
        <<"GET">>,
        Path,
        <<>>,
        #{<<"x-imboy-organization">> => <<"intapi-sso-foreign-org">>},
        sha256
    ),
    err(
        intbe02_http_support:http(Port, <<"GET">>, Path, <<>>, BadOrg),
        <<"organization_boundary_violation">>
    ),
    Concurrent = signed(Credential, <<"GET">>, Path, <<>>, org_hdr(S), sha256),
    concurrent(Port, Path, Concurrent),
    mutate_body(S),
    lifecycle(S).

concurrent(Port, Path, Headers) ->
    Parent = self(),
    Tag = make_ref(),
    Pids = [
        spawn(fun() ->
            receive
                go ->
                    R = intbe02_http_support:http(Port, <<"GET">>, Path, <<>>, Headers),
                    Parent ! {Tag, self(), maps:get(status, R)}
            end
        end)
     || _ <- lists:seq(1, 8)
    ],
    [P ! go || P <- Pids],
    Statuses = [
        receive
            {Tag, P, Code} -> Code
        after 20000 -> error(nonce_timeout)
        end
     || P <- Pids
    ],
    ?assertEqual([200 | lists:duplicate(7, 401)], lists:sort(Statuses)).

mutate_body(#{port := Port} = S) ->
    Path = <<"/api/internal/v1/directory/sync">>,
    H = signed(
        sys_cred(S),
        <<"POST">>,
        Path,
        <<"{}">>,
        #{<<"idempotency-key">> => <<"tampered-body">>},
        sha256
    ),
    err(
        intbe02_http_support:http(Port, <<"POST">>, Path, <<"{\"changed\":true}">>, H),
        <<"invalid_credential">>
    ).

lifecycle(#{conn := C, port := Port} = S) ->
    %% R05 家族迁移：停用事实换系统腿（403 integration_system_disabled）。
    Path = <<"/api/internal/v1/application">>,
    SysId = maps:get(system_id, maps:get(sso, S)),
    exec(C, <<"UPDATE enterprise_integration_system SET status='disabled' WHERE id=$1">>, [SysId]),
    H = signed(sys_cred(S), <<"GET">>, Path, <<>>, #{}, sha256),
    err(
        intbe02_http_support:http(Port, <<"GET">>, Path, <<>>, H),
        <<"integration_system_disabled">>
    ),
    exec(C, <<"UPDATE enterprise_integration_system SET status='active' WHERE id=$1">>, [SysId]).

directory_reads(#{port := Port} = S) ->
    %% R05 家族迁移：读路径换 ibs_ 系统腿（binding 外部 org id 与源行一致）。
    Auth = intbe02_sso_support:sys_headers(S),
    [
        ok_json(
            intbe02_http_support:http(Port, <<"GET">>, Path, <<>>, Auth)
        )
     || Path <- [
            <<"/api/internal/v1/directory/organizations">>,
            <<"/api/internal/v1/directory/departments?external_organization_id=intapi-sso-ext-org">>,
            <<"/api/internal/v1/directory/persons?external_organization_id=intapi-sso-ext-org">>
        ]
    ].

bootstrap(#{conn := C, port := Port} = S) ->
    %% R05 家族迁移：INT-43 bootstrap 首同步换系统形——未绑定的
    %% (system, ext_org) 由 bootstrap 准入单事务建 org+binding+source
    %% （BE17 Strategy-A）；App 连接/工作区段随 App 腿退役（工作区
    %% 覆盖在 wiring workspace_write）。
    Init = #{
        <<"organization">> => #{
            <<"external_id">> => <<"signed-initial-org">>,
            <<"name">> => <<"Synthetic signed organization">>,
            <<"version">> => 1
        },
        <<"departments">> => [],
        <<"persons">> => []
    },
    %% BE17 F-3/SD-01：未绑定 (system, ext_org) 的 bootstrap 首同步要求
    %% 头 ext org 与 body external_id 字节相等——本请求覆盖 org 头。
    BootstrapHeaders = maps:merge(
        intbe02_sso_support:sys_headers(S),
        #{
            <<"x-imboy-organization">> => <<"signed-initial-org">>,
            <<"idempotency-key">> => <<"signed-initial">>
        }
    ),
    Reply = intbe02_http_support:http(
        Port, <<"POST">>, <<"/api/internal/v1/directory/sync">>, Init, BootstrapHeaders
    ),
    #{<<"organization_id">> := Org} = ok_json(Reply),
    ?assert(is_integer(Org)),
    %% 重放同幂等键 → 字节同响应体（重放响应带 Idempotent-Replayed 头）。
    ReplayReply = intbe02_http_support:http(
        Port, <<"POST">>, <<"/api/internal/v1/directory/sync">>, Init, BootstrapHeaders
    ),
    ?assertEqual(maps:get(body, Reply), maps:get(body, ReplayReply)),
    ?assertEqual(
        <<"true">>,
        intbe02_http_support:json_header_val(ReplayReply, <<"idempotent-replayed">>)
    ),
    {ok, [#{<<"organization_id">> := Org}]} =
        elib_pg:query(
            C,
            <<
                "SELECT organization_id FROM enterprise_directory_organization_source"
                " WHERE source_kind='integration_system' AND source_id=$1"
                " AND external_organization_id='signed-initial-org'"
            >>,
            [maps:get(system_id, maps:get(sso, S))]
        ),
    ?assertMatch(
        {ok, [#{<<"n">> := 0}]},
        elib_pg:query(
            C,
            <<"SELECT count(*) AS n FROM enterprise_application_grant WHERE status='active'">>,
            []
        )
    ).

ticket(S) ->
    %% R05 家族迁移：INT-44 签发换 ibs_ 系统腿；系统源票据不带
    %% application_key（exchange 重校默认 undefined）。
    Verifier = <<"dBjftJeZ4CVP-mB92K27uhbUJU1p1r_wW1gFWFOEjXk">>,
    Result = post(
        S,
        <<"/api/internal/v1/oa/login/tickets">>,
        #{
            <<"external_user_id">> => <<"signed-pending-person">>,
            <<"intent">> => <<"login">>,
            <<"code_challenge_method">> => <<"S256">>,
            <<"code_challenge">> => enterprise_oa_login_logic:pkce(Verifier)
        },
        undefined
    ),
    #{<<"code">> := 0, <<"payload">> := #{<<"ticket">> := Ticket}} = ok_json(Result),
    ?assertMatch(
        {ok, #{<<"requires_account_choice">> := true}},
        enterprise_oa_login_logic:exchange(#{
            <<"ticket">> => Ticket,
            <<"code_verifier">> => Verifier,
            <<"did">> => <<"signed-synthetic-device">>
        })
    ).

post(S, Path, Body, Key) ->
    %% R05 家族迁移：App 凭证头换 ibs_ 系统腿（sys_headers 单点）。
    H = intbe02_sso_support:sys_headers(S),
    Headers =
        case Key of
            undefined -> H;
            _ -> H#{<<"idempotency-key">> => Key}
        end,
    intbe02_http_support:http(maps:get(port, S), <<"POST">>, Path, Body, Headers).

%% ibs_ 全凭证串（签名原语 drill 用；sys_headers 的凭据来源同此）。
sys_cred(S) -> intbe02_sso_support:full_credential(maps:get(sso, S)).

%% 系统腿强制 org 头（缺省=invalid_request）——签名 drill 统一带绑定
%% 外部 org id。
org_hdr(S) -> #{<<"x-imboy-organization">> => maps:get(ext_org, maps:get(sso, S))}.
signed(Credential, M, P, B, H, A) ->
    intbe02_http_support:signed_headers(
        Credential,
        M,
        P,
        B,
        H#{<<"content-type">> => <<"application/json">>},
        A
    ).
ok_json(Reply) ->
    ?assertEqual(200, maps:get(status, Reply), Reply),
    jsone:decode(maps:get(body, Reply)).
err(Reply, Code) ->
    ?assertEqual(enterprise_internal_error:http_status(Code), maps:get(status, Reply)),
    ?assertMatch(#{<<"error">> := #{<<"code">> := Code}}, jsone:decode(maps:get(body, Reply))).
exec(C, Sql, Params) -> intbe02_http_support:sql_exec(C, Sql, Params).

multi_source(C, Port, App, Credential, Org) ->
    exec(
        C,
        <<"INSERT INTO enterprise_directory_organization_source(application_id,external_organization_id,organization_id,enabled,authorization_expires_at) VALUES($1,'signed-second-org',995102,true,'2099-01-01')">>,
        [App]
    ),
    Path = <<"/api/internal/v1/workspaces">>,
    err(
        intbe02_http_support:http(
            Port, <<"GET">>, Path, <<>>, intbe02_http_support:auth(Credential)
        ),
        <<"organization_boundary_violation">>
    ),
    H = signed(
        Credential,
        <<"GET">>,
        Path,
        <<>>,
        #{<<"x-imboy-organization">> => integer_to_binary(Org)},
        sha256
    ),
    #{<<"items">> := Items} = ok_json(intbe02_http_support:http(Port, <<"GET">>, Path, <<>>, H)),
    ?assertEqual(1, length(Items)),
    Other = signed(
        Credential,
        <<"GET">>,
        Path,
        <<>>,
        #{<<"x-imboy-organization">> => <<"995101">>},
        sha256
    ),
    err(
        intbe02_http_support:http(Port, <<"GET">>, Path, <<>>, Other),
        <<"organization_boundary_violation">>
    ),
    Tampered = H#{<<"x-imboy-organization">> => <<"995102">>},
    err(intbe02_http_support:http(Port, <<"GET">>, Path, <<>>, Tampered), <<"invalid_credential">>).

credential_lifecycle(#{conn := C, port := Port} = S) ->
    %% R05 家族迁移：凭证轮换/吊销 drill 换 ibs_ key 生命周期
    %% （enterprise_integration_ops 签发/轮换/吊销）。
    SysId = maps:get(system_id, maps:get(sso, S)),
    Path = <<"/api/internal/v1/application">>,
    {ok, #{key_id := OldId, credential := Old}} = elib_pg:with_tx(fun(Conn) ->
        enterprise_integration_ops:issue_key_tx(Conn, SysId, undefined, null)
    end),
    {ok, #{key_id := NewId, credential := New}} = elib_pg:with_tx(fun(Conn) ->
        enterprise_integration_ops:rotate_key_tx(Conn, SysId, OldId, undefined, null)
    end),
    err(
        intbe02_http_support:http(
            Port,
            <<"GET">>,
            Path,
            <<>>,
            signed(Old, <<"GET">>, Path, <<>>, org_hdr(S), sha256)
        ),
        <<"invalid_credential">>
    ),
    _ = ok_json(
        intbe02_http_support:http(
            Port,
            <<"GET">>,
            Path,
            <<>>,
            signed(New, <<"GET">>, Path, <<>>, org_hdr(S), sha256)
        )
    ),
    ok = elib_pg:with_tx(fun(Conn) ->
        enterprise_integration_ops:revoke_key_tx(Conn, SysId, NewId)
    end),
    err(
        intbe02_http_support:http(
            Port,
            <<"GET">>,
            Path,
            <<>>,
            signed(New, <<"GET">>, Path, <<>>, org_hdr(S), sha256)
        ),
        <<"invalid_credential">>
    ),
    ?assertMatch(
        {ok, [#{<<"n">> := 0}]},
        elib_pg:query(
            C,
            <<"SELECT count(*) AS n FROM enterprise_internal_request_nonce WHERE credential_id=$1">>,
            [OldId]
        )
    ).
