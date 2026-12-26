%%% F01（IMBOY_Internal_API_ROOT final）：真实 PG18 + 真实 Ra/Journal 存量升级演练。
%%% 使用一次性 marker 库从 393 升级到迁移头 395；真实 imboy_journal(Ra) 保存旧 v7 grant，
%%% 旧 ibs_ 凭据退役、旧缓存不复活、新凭据签发与真实 Journal v8 预热、重启后行为一致。
-module(enterprise_internal_journal_upgrade_pg_tests).

-include_lib("eunit/include/eunit.hrl").

-define(SYS, 397001).
-define(ORG, 397800).
-define(OWNER, 397900).
-define(EXT_ORG, <<"FINAL-UPGRADE-EXT">>).
-define(TENANT, <<"final-upgrade-tenant">>).
-define(ENV_PREFIX, <<"FINAL_UPGRADE_JOURNAL">>).
-define(AUDIT_ID, 397950).

upgrade_journal_cache_with_real_ra_test_() ->
    {timeout, 900,
        ?_test(begin
            ok = isolated_pg_fixture:run_with_journal(fun run_scenario/0),
            ok
        end)}.

run_scenario() ->
    try
        elib_tsid:init(#{dc_id => 1, node_id => 1, dc_bits => 3})
    catch
        _:_ -> ok
    end,
    application:set_env(imboy, postgre_aes_key, crypto:strong_rand_bytes(32)),
    application:set_env(imboy, journal_lease_tenant, {dedicated, ?TENANT}),
    State = inttest_marker_db:provision(#{
        env_prefix => ?ENV_PREFIX,
        migration_target => 393,
        connect_extra => #{codecs => [{epgsql_codec_rfc3339_bin, []}]}
    }),
    Conn = maps:get(conn, State),
    Config = #{conn => Conn, dir => imboy_migrate:get_scripts_path(), strict => true},
    try
        ?assertEqual({ok, 393, false}, erlang_migrate:version(Config)),
        seed_history(Conn),
        {ok, OldKey} = enterprise_integration_ops:issue_key_tx(Conn, ?SYS, undefined, null),
        OldPrefix = maps:get(prefix, OldKey),
        OldSecret = maps:get(secret_once, OldKey),
        {OldRequest, OldSigned} = signed_request(
            OldPrefix,
            OldSecret,
            <<"POST">>,
            <<"/api/internal/v1/messages/direct">>,
            <<>>,
            <<"{}">>,
            ?EXT_ORG
        ),
        ?assertMatch({ok, _}, authenticate(Conn, OldRequest, OldSigned)),
        {ok, OldWireKey} = msg_journal_enterprise_credential:wire_key(OldSigned),
        GrantExpires = erlang:system_time(millisecond) + 60000,
        ok = put_grant(?TENANT, OldWireKey, GrantExpires, <<7, 0>>),
        ?assertEqual(
            {error, credential_grant_stale},
            msg_journal_enterprise_credential_reader:read_verified(OldRequest, 5000)
        ),
        assert_grant(?TENANT, OldWireKey, GrantExpires, <<7, 0>>),
        %% 升级：第一次正向；随后再 up 一次，验证迁移幂等且不误伤升级后新密钥。
        ok = erlang_migrate:up(Config, 1),
        ?assertEqual({ok, 394, false}, erlang_migrate:version(Config)),
        ?assertEqual({error, invalid_credential}, authenticate(Conn, OldRequest, OldSigned)),
        {ok, NewKey} = enterprise_integration_ops:issue_key_tx(Conn, ?SYS, undefined, null),
        NewPrefix = maps:get(prefix, NewKey),
        NewSecret = maps:get(secret_once, NewKey),
        NewKeyId = maps:get(key_id, NewKey),
        %% 动态核实链头（PLAN §3.4）：从 395 起一步升到当前 head，末步再 up 一次
        %% 验证 head 处 no-op 幂等、不误伤升级后新密钥。
        Head = inttest_marker_db:migration_head(),
        ok = erlang_migrate:up(Config, Head - 394),
        ?assertEqual({ok, Head, false}, erlang_migrate:version(Config)),
        ok = erlang_migrate:up(Config, 1),
        ?assertEqual({ok, Head, false}, erlang_migrate:version(Config)),
        ?assertEqual({error, invalid_credential}, authenticate(Conn, OldRequest, OldSigned)),
        ?assertEqual(<<"active">>, key_status(Conn, NewKeyId)),
        assert_grant(?TENANT, OldWireKey, GrantExpires, <<7, 0>>),
        %% 生产 cutover 形态：PG nonce authority 切到 Ra 并把存量 nonce 导入真实 Journal。
        %% 这是真实 Journal-first 预热链的前置，不使用 mock。
        ok = start_pool(State),
        ok = enable_ra_authority(Conn),
        {ok, {ra, EpochProbe}} = enterprise_internal_signature_repo:authority_tx(Conn),
        ?assertEqual(ok, msg_journal_enterprise_nonce:check_ready_epoch(EpochProbe, 5000)),
        %% 新凭据真实预热：Journal-first -> PG 复核 -> v8 grant 持久化到真实 Ra。
        {NewRequest, NewSigned} = signed_request(
            NewPrefix,
            NewSecret,
            <<"POST">>,
            <<"/api/internal/v1/messages/direct">>,
            <<>>,
            <<"{}">>,
            ?EXT_ORG
        ),
        ?assertMatch(
            {ok, _},
            msg_journal_enterprise_credential_warm:read_admitted(NewRequest, 5000)
        ),
        {ok, NewWireKey} = msg_journal_enterprise_credential:wire_key(NewSigned),
        {ok, {grant, _, NewValue}, _} = imboy_journal:expiring_grant(
            ?TENANT, {read, NewWireKey}, 5000
        ),
        ?assertEqual(8, binary:first(NewValue)),
        %% 旧 v7 缓存不能复活已撤销凭据。
        ?assertEqual(
            {error, invalid_credential},
            msg_journal_enterprise_credential_warm:read_admitted(OldRequest, 5000)
        ),
        assert_grant(?TENANT, OldWireKey, GrantExpires, <<7, 0>>),
        ?assertEqual(
            {error, credential_grant_stale},
            msg_journal_enterprise_credential_reader:read_verified(OldRequest, 5000)
        ),
        %% 历史业务/审计行完整保留。
        ?assertEqual(1, scalar(Conn, <<"SELECT count(*) FROM organization WHERE id = 397800">>)),
        ?assertEqual(
            1,
            scalar(
                Conn,
                <<"SELECT count(*) FROM enterprise_integration_org_binding WHERE system_id = 397001">>
            )
        ),
        AuditRow = one(
            Conn,
            <<"SELECT action, resource_type, detail FROM enterprise_audit_event WHERE id = 397950">>,
            []
        ),
        ?assertEqual(<<"final_upgrade.legacy_audit">>, maps:get(<<"action">>, AuditRow)),
        %% 真实 Journal/Ra 重启后行为一致：旧凭据仍拒绝，新凭据仍可读。
        ok = restart_journal(),
        {ok, {ra, RestartEpoch}} = enterprise_internal_signature_repo:authority_tx(Conn),
        ok = wait_epoch_ready(RestartEpoch, 50),
        ?assertEqual({error, invalid_credential}, authenticate(Conn, OldRequest, OldSigned)),
        ?assertEqual(
            {error, credential_grant_stale},
            msg_journal_enterprise_credential_reader:read_verified(OldRequest, 5000)
        ),
        {RestartRequest, RestartSigned} = signed_request(
            NewPrefix,
            NewSecret,
            <<"POST">>,
            <<"/api/internal/v1/messages/direct">>,
            <<>>,
            <<"{}">>,
            ?EXT_ORG
        ),
        ?assertMatch({ok, _}, authenticate(Conn, RestartRequest, RestartSigned)),
        ?assertMatch(
            {ok, _},
            msg_journal_enterprise_credential_warm:read_admitted(RestartRequest, 5000)
        ),
        %% 生命周期收口（真实 Journal 环境下的新凭据 revocation）。
        ok = enterprise_integration_ops:revoke_key(?SYS, NewKeyId),
        {RevokedRequest, RevokedSigned} = signed_request(
            NewPrefix,
            NewSecret,
            <<"POST">>,
            <<"/api/internal/v1/messages/direct">>,
            <<>>,
            <<"{}">>,
            ?EXT_ORG
        ),
        ?assertEqual(
            {error, invalid_credential}, authenticate(Conn, RevokedRequest, RevokedSigned)
        ),
        ok
    after
        try
            pooler:rm_pool(pgsql)
        catch
            _:_ -> ok
        end,
        inttest_marker_db:release(State)
    end.

%%%===================================================================
%%% 种子与断言
%%%===================================================================

seed_history(Conn) ->
    ok = sql(
        Conn,
        <<"INSERT INTO enterprise_integration_system(id,name,display_name,status) VALUES(397001,'final_upgrade_system','FINAL upgrade system','active')">>
    ),
    ok = sql(
        Conn,
        <<"INSERT INTO \"user\" (id,password,account,reg_ip,reg_cosv) VALUES(397900,'x','final_upgrade_owner','127.0.0.1','x')">>
    ),
    ok = sql(
        Conn,
        <<"INSERT INTO organization (id,name,owner_id,status,branding,settings,created_at,updated_at) VALUES(397800,'final_upgrade_org',397900,'active','{}'::jsonb,'{}'::jsonb,CURRENT_TIMESTAMP,CURRENT_TIMESTAMP)">>
    ),
    ok = sql(
        Conn,
        <<"INSERT INTO enterprise_integration_org_binding (system_id,external_organization_id,organization_id,enabled,authorization_expires_at,confirmed_owner_user_id,confirmed_at) VALUES(397001,'FINAL-UPGRADE-EXT',397800,true,CURRENT_TIMESTAMP + INTERVAL '30 days',397900,CURRENT_TIMESTAMP)">>
    ),
    ok = sql(
        Conn,
        <<"INSERT INTO enterprise_audit_event(id,organization_id,resource_type,resource_id,action,actor_role,detail) VALUES(397950,397800,'enterprise_integration_system',397001,'final_upgrade.legacy_audit','platform_admin','{\"legacy\":true}'::jsonb)">>
    ),
    ok.

key_status(Conn, KeyId) ->
    one(
        Conn,
        <<"SELECT status FROM enterprise_integration_access_key WHERE id=",
            (integer_to_binary(KeyId))/binary>>,
        [],
        <<"status">>
    ).

assert_grant(Tenant, Key, Expires, Value) ->
    {ok, {grant, Expires, Value}, _} = imboy_journal:expiring_grant(Tenant, {read, Key}, 5000),
    ok.

put_grant(Tenant, Key, Expires, Value) ->
    {ok, ok, _} = imboy_journal:expiring_grant(
        Tenant, {put, Key, missing, Expires, Value}, 5000
    ),
    ok.

enable_ra_authority(Conn) ->
    {ok, _} = epgsql:with_transaction(Conn, fun(C) ->
        enterprise_internal_signature_repo:fence_pg_tx(C)
    end),
    ok = msg_journal_enterprise_nonce:resume_from_frozen_pg(Conn, 5000),
    ok.

start_pool(State) ->
    Server = maps:get(server, State),
    Db = maps:get(db, State),
    #{host := Host, port := Port, username := User, password := Pass} = Server,
    ConnOpts = #{
        host => Host,
        port => Port,
        username => User,
        password => Pass,
        database => Db,
        ssl => false,
        timeout => 10000,
        codecs => [{epgsql_codec_rfc3339_bin, []}]
    },
    {ok, _} = application:ensure_all_started(pooler),
    undefined = whereis(pgsql),
    {ok, _Sup} = pooler:new_pool(#{
        name => pgsql,
        max_count => 8,
        init_count => 2,
        start_mfa => {epgsql, connect, [ConnOpts]}
    }),
    ok.

restart_journal() ->
    ok = application:stop(imboy_journal),
    {ok, _} = application:ensure_all_started(imboy_journal),
    wait_journal(50).

wait_journal(0) ->
    error(journal_restart_timeout);
wait_journal(N) ->
    Probe =
        try
            imboy_journal:expiring_grant(?TENANT, {read, <<"restart-probe">>}, 500)
        catch
            _:_ -> error
        end,
    case Probe of
        {ok, missing, _} ->
            ok;
        {ok, _, _} ->
            ok;
        _ ->
            timer:sleep(100),
            wait_journal(N - 1)
    end.

wait_epoch_ready(Epoch, 0) ->
    {error, {nonce_epoch_not_ready, Epoch}};
wait_epoch_ready(Epoch, N) ->
    case msg_journal_enterprise_nonce:check_ready_epoch(Epoch, 500) of
        ok ->
            ok;
        _ ->
            timer:sleep(100),
            wait_epoch_ready(Epoch, N - 1)
    end.

%%%===================================================================
%%% 签名、认证与 SQL helpers
%%%===================================================================

authenticate(Conn, Request, Signed) ->
    #{
        method := Method, path := Path, query := Query, body := Body, headers := Headers
    } = Request,
    enterprise_internal_auth:authenticate_signed_tx(
        Conn, Method, Path, Query, Body, Signed#{headers => Headers}
    ).

signed_request(Prefix, Secret, Method, Path, Query, Body, Org) ->
    Now = erlang:system_time(second),
    Nonce = binary:encode_hex(crypto:strong_rand_bytes(16), lowercase),
    Headers0 = #{
        <<"x-imboy-credential">> => Prefix,
        <<"x-imboy-timestamp">> => integer_to_binary(Now),
        <<"x-imboy-nonce">> => Nonce,
        <<"x-imboy-signature">> => <<"sha256=", (binary:copy(<<"0">>, 64))/binary>>,
        <<"x-imboy-organization">> => Org
    },
    {ok, Signed0} = enterprise_internal_signature:parse(Headers0, Now),
    Hex = enterprise_internal_signature:sign(
        Secret, Method, Path, Query, Body, Signed0#{headers => Headers0}
    ),
    Headers = Headers0#{<<"x-imboy-signature">> => <<"sha256=", Hex/binary>>},
    {ok, Parsed} = enterprise_internal_signature:parse(Headers, Now),
    Signed = Parsed#{headers => Headers},
    {
        #{
            method => Method, path => Path, query => Query, body => Body, headers => Headers
        },
        Signed
    }.

sql(Conn, Sql) ->
    {ok, _} = elib_pg:query(Conn, Sql, []),
    ok.

scalar(Conn, Sql) ->
    one(Conn, Sql, [], <<"count">>).

one(Conn, Sql, Params) ->
    one(Conn, Sql, Params, undefined).

one(Conn, Sql, Params, Default) ->
    {ok, [Row]} = elib_pg:query(Conn, Sql, Params),
    case Default of
        undefined -> Row;
        Field -> maps:get(Field, Row, Default)
    end.
