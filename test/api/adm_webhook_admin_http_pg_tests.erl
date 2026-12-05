-module(adm_webhook_admin_http_pg_tests).
-export([exercise/1]).
-include_lib("eunit/include/eunit.hrl").

%% BE11-c1（RUN IMBOY_APP_DECOUPLING_20261203_RUN01）：GI-17/GI-18
%% adm webhook 配置创建（BE11 GI-17）+ 签名密钥轮换（GI-19 口径同族）全链
%% HTTP 测试腿（handler→logic→repo 真链路，imbe02 http 支撑架 + adm 会话
%% cookie）。BE11 落地时 logic 侧 admin_create_webhook_tx/4 +
%% admin_rotate_webhook_tx/2 漏导出（运行时 undef）；本套件钉住两动作
%% 可达性与正/负合同：
%%   GI-17 正：POST systems/:id/webhooks → code=0 + secret_once(mode=issue)
%%   GI-17 负：无 adm 会话 cookie → 非 0（权限门）
%%   GI-17 负：events 空集 → 非 0（invalid_webhook_config 形状门）
%%   GI-18 正：POST .../webhooks/:id/rotate → code=0 + secret_once(mode=rotate)
%%             且 secret 与 issue 期不同（原子失效旧密钥 E-2）
%%   GI-18 负：rotate 不存在 webhook id → 非 0（resource_not_found）
%% 沙箱：INTBE02_INTTEST marker 库 @ run01-sandbox-pg18:15432（宿主
%% 4323/5182/dev 严禁触碰；EUNIT_RELAY_TARGET 须显式指向 15432）。

webhook_admin_http_test_() ->
    {setup, fun intbe02_http_support:setup_all/0, fun teardown/1, fun(State) ->
        [{timeout, 600, fun() -> exercise(State) end}]
    end}.

teardown(State) ->
    try
        intbe02_http_support:teardown_all(State)
    after
        inttest_marker_db:release(State)
    end.

exercise(State) ->
    Conn = maps:get(conn, State),
    Admin = admin_headers(Conn),
    {SysId, OrgId} = seed_system_binding(Conn),
    CreatePath = create_path(SysId),
    %% GI-17 负（权限门，Q1 O-2 钉码名）：无 adm 会话 cookie →
    %% adm_auth_middleware 401 envelope：code=706（"Need to log in again"）
    Denied = request(State, CreatePath, valid_body(OrgId), #{}),
    ?assertEqual(706, maps:get(<<"code">>, Denied, -1)),
    %% GI-17 负（参数门，Q1 O-2 钉码名）：events 空集 → 400 + invalid_request
    %% （logic invalid_webhook_config → handler webhook_reply_error invalid_request）
    BadEvents = request(State, CreatePath, valid_body(OrgId, #{<<"events">> => []}), Admin),
    ?assertEqual(400, maps:get(<<"code">>, BadEvents, -1)),
    ?assertEqual(<<"invalid_request">>, maps:get(<<"msg">>, BadEvents, undefined)),
    %% GI-17 正：创建 + secret_once(mode=issue)
    Created = payload(request(State, CreatePath, valid_body(OrgId), Admin)),
    Webhook = maps:get(<<"webhook">>, Created),
    IssueOnce = maps:get(<<"secret_once">>, Created),
    ?assertEqual(<<"issue">>, maps:get(<<"mode">>, IssueOnce)),
    ?assert(is_binary(maps:get(<<"secret">>, IssueOnce))),
    WebhookId = maps:get(<<"id">>, Webhook),
    %% GI-18 正：轮换 + secret_once(mode=rotate)，secret 与 issue 期不同
    Rotated = payload(request(State, rotate_path(SysId, WebhookId), #{}, Admin)),
    RotateOnce = maps:get(<<"secret_once">>, Rotated),
    ?assertEqual(<<"rotate">>, maps:get(<<"mode">>, RotateOnce)),
    ?assertNotEqual(
        maps:get(<<"secret">>, IssueOnce), maps:get(<<"secret">>, RotateOnce)
    ),
    %% GI-18 负（Q1 O-2 钉码名）：不存在的 webhook id → 404 + resource_not_found
    Missing = request(State, rotate_path(SysId, 999984801), #{}, Admin),
    ?assertEqual(404, maps:get(<<"code">>, Missing, -1)),
    ?assertEqual(<<"resource_not_found">>, maps:get(<<"msg">>, Missing, undefined)),
    ok.

%%%===================================================================
%%% 夹具
%%%===================================================================

admin_headers(Conn) ->
    AdminId = 976812,
    ok = intbe02_http_support:sql_exec(
        Conn,
        <<
            "INSERT INTO adm_user(id,account,password,nickname,role_id)"
            " VALUES($1,'webhook-http-admin','synthetic-password','webhook',ARRAY[1]::bigint[])"
        >>,
        [AdminId]
    ),
    {ok, Signature} = adm_session_ds:issue(integer_to_binary(AdminId)),
    #{
        <<"cookie">> =>
            <<"adm_user_id=", (integer_to_binary(AdminId))/binary, "; adm_user_sig=",
                Signature/binary>>
    }.

%% 活跃接入系统 + (system, org) confirmed+enabled+未过期绑定 + org 行。
seed_system_binding(Conn) ->
    {ok, Sys} = enterprise_integration_ops:create_system_tx(
        Conn, <<"be11c1-webhook-sys">>, <<"BE11-c1 webhook 系统"/utf8>>, null
    ),
    SysId = maps:get(<<"id">>, Sys),
    %% /4：Conn + SystemId + ExpectedVersion（create 后 configuration_version=1）
    %% + Status——RESIDUAL-P1 修：原 /3 调用为夹具元数 bug（BE11-c1 receipt §4a）。
    ok = enterprise_integration_ops:set_system_status_cas_tx(Conn, SysId, 1, <<"active">>),
    {OrgId, OwnerUid} = seed_org(Conn),
    ok = intbe02_http_support:sql_exec(
        Conn,
        <<
            "INSERT INTO enterprise_integration_org_binding "
            "(system_id, external_organization_id, organization_id, enabled, "
            "authorization_expires_at, confirmed_owner_user_id, confirmed_at) "
            "VALUES ($1,'be11c1-ext-org',$2,true,"
            "CURRENT_TIMESTAMP + INTERVAL '30 days',$3,CURRENT_TIMESTAMP)"
        >>,
        [SysId, OrgId, OwnerUid]
    ),
    {SysId, OrgId}.

seed_org(Conn) ->
    OrgId = 996101,
    OwnerUid = 996001,
    ok = intbe02_http_support:sql_exec(
        Conn,
        <<
            "INSERT INTO \"user\" (id, password, account, reg_ip, reg_cosv)"
            " VALUES ($1,'x','t996_owner','127.0.0.1','x')"
        >>,
        [OwnerUid]
    ),
    ok = intbe02_http_support:sql_exec(
        Conn,
        <<
            "INSERT INTO organization (id, name, owner_id, status, branding, settings,"
            " created_at, updated_at) VALUES ($1,'t996_org',$2,'active','{}'::jsonb,"
            "'{}'::jsonb, CURRENT_TIMESTAMP, CURRENT_TIMESTAMP)"
        >>,
        [OrgId, OwnerUid]
    ),
    {OrgId, OwnerUid}.

%%%===================================================================
%%% 请求与断言助手（沿 directory_admin http 套件配方）
%%%===================================================================

request(State, Path, Body, Headers) ->
    Raw = jsone:encode(Body),
    Response = intbe02_http_support:http(maps:get(port, State), <<"POST">>, Path, Raw, Headers),
    jsone:decode(maps:get(body, Response)).

payload(#{<<"code">> := 0, <<"payload">> := Value}) -> Value;
%% RESIDUAL-P1：非 0 信封直接崩出全量 body（断言可诊断，不静默吞）
payload(Bad) -> erlang:error({webhook_unexpected_envelope, Bad}).

create_path(SysId) ->
    iolist_to_binary(
        io_lib:format("/api/adm/enterprise/integration/systems/~b/webhooks", [SysId])
    ).

rotate_path(SysId, WebhookId) ->
    iolist_to_binary(
        io_lib:format(
            "/api/adm/enterprise/integration/systems/~b/webhooks/~b/rotate",
            [SysId, WebhookId]
        )
    ).

valid_body(OrgId) ->
    valid_body(OrgId, #{}).

valid_body(OrgId, Over) ->
    %% loopback URL：本机 DNS 为 fake-IP（198.18/15 benchmark 段被 SSRF 守卫
    %% ban），公网 host 在此环境恒 forbidden_host；eunit VM IMBOYENV=local
    %% 放行 loopback（bot_webhook_guard loopback_allowed），27390 对齐 E2E
    %% loopback receiver（任务②）。
    Base = #{
        <<"organization_id">> => OrgId,
        <<"url">> => <<"http://127.0.0.1:27390/webhook">>,
        <<"events">> => [<<"file.confirmed">>]
    },
    maps:merge(Base, Over).
