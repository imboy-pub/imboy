%%% @doc OA 免人工接入端到端真实 HTTP+PG 验收（RUN IMBOY-OA-ZERO-TOUCH-V2 / P05）。
%%%
%%% 全链：fresh ibs_ 系统（无 binding/无 source）→ INT-43 首同步自举
%%% （pending_claim 组织）→ INT-45/47 立即读回（G1/PR#230 锚）→ INT-57
%%% 批量开通（建号+claim+投影）→ Owner 边界（owner 恒 pending_claim，
%%% confirmed_owner 恒 NULL）→ **真实短信验证码登录闭环**（HTTP getcode→
%%% 库取码→HTTP login→同 user_id；sms 外发通道在 send_code 内 try/catch
%%% 容错不阻塞落库，不 Mock 查找/认证核心）。
%%%
%%% 执行：`IMBOYENV=test INTBE02_INTTEST_PG_HOST=127.0.0.1
%%% INTBE02_INTTEST_PG_PORT=15432 INTBE02_INTTEST_PG_USER=…
%%% INTBE02_INTTEST_PG_PASSWORD=… make eunit t=enterprise_oa_zero_touch_e2e_http_tests`。
-module(enterprise_oa_zero_touch_e2e_http_tests).

-include_lib("eunit/include/eunit.hrl").

-define(SYS_ID, 995911).
-define(KEY_PREFIX, <<"ibs_995912">>).
-define(KEY_SECRET, <<"e2e-zero-touch-signing-secret-0123456789">>).
-define(EXT_ORG, <<"e2e-org-1">>).
-define(SYNC_PATH, <<"/api/internal/v1/directory/sync">>).
-define(PROV_PATH, <<"/api/internal/v1/directory/persons/provision">>).
-define(ADMIN_EXT, <<"e2e-admin">>).
-define(ADMIN_MOB, <<"13811111111">>).
-define(USER_EXT, <<"e2e-user-1">>).
-define(USER_MOB, <<"13822222222">>).
-define(USER_CANON, <<"+86", ?USER_MOB/binary>>).

%%%===================================================================
%%% Suite
%%%===================================================================

oa_zero_touch_e2e_test_() ->
    {timeout, 900, {setup, fun setup/0, fun teardown/1, fun build_cases/1}}.

setup() ->
    State0 = intbe02_sso_support:setup_all(),
    %% 真实 getcode 链的防轰炸守卫（imboy_rate_limit:check(per_minute_once, …)）。
    %% throttle 作用域由 -config 的 throttle.rates 在 app boot 装配（1/分钟）；
    %% 本套件每个手机号只发一次码且键私有，保持节点原速率即可。作用域若
    %% 不存在（裸夹具场景）则按高配额补建——绝不降级成 meck。
    case throttle:setup(per_minute_once, 100000, per_minute) of
        ok -> ok;
        {error, {configuration_mismatch, per_minute_once}} -> ok;
        {error, Other} -> erlang:error({per_minute_once_setup_failed, Other})
    end,
    Conn = maps:get(conn, State0),
    %% fresh ibs_ 系统：无 binding、无 directory source（零触起点）
    {ok, _} =
        elib_pg:query(
            Conn,
            <<
                "INSERT INTO enterprise_integration_system"
                " (id, name, display_name, status)"
                " VALUES ($1, 'e2e-zero-sys', 'E2E Zero Touch', 'active')"
                " ON CONFLICT (id) DO NOTHING"
            >>,
            [?SYS_ID]
        ),
    {ok, Credential} =
        enterprise_integration_access_key_repo:create_tx(
            Conn, ?SYS_ID, ?KEY_PREFIX, ?KEY_SECRET, undefined, null
        ),
    State0#{e2e_cred_id => maps:get(<<"id">>, Credential)}.

teardown(State) ->
    intbe02_http_support:teardown_all(State).

build_cases(State) ->
    ok = intbe02_http_support:cover(<<"INT-43">>, State),
    ok = intbe02_http_support:cover(<<"INT-45">>, State),
    ok = intbe02_http_support:cover(<<"INT-47">>, State),
    ok = intbe02_http_support:cover(<<"INT-57">>, State),
    [
        {<<"E2E-01 bootstrap: first sync creates pending_claim org">>, fun() ->
            t_bootstrap(State)
        end},
        {<<"E2E-02 INT-45 organizations readable without owner confirmation">>, fun() ->
            t_read_orgs(State)
        end},
        {<<"E2E-03 INT-47 persons readable">>, fun() -> t_read_persons(State) end},
        {<<"E2E-04 INT-57 provision admin+user -> linked created + projected">>, fun() ->
            t_provision(State)
        end},
        {<<"E2E-05 owner boundary: owner_id null + confirmed_owner null">>, fun() ->
            t_owner_boundary(State)
        end},
        {<<"E2E-06 real SMS login closure: getcode->login -> same user_id">>, fun() ->
            t_login_closure(State)
        end}
    ].

%%%===================================================================
%%% Cases
%%%===================================================================

t_bootstrap(State) ->
    Body =
        #{
            <<"organization">> =>
                #{
                    <<"external_id">> => ?EXT_ORG,
                    <<"name">> => <<"E2E Zero Touch Co">>,
                    <<"version">> => 1,
                    <<"owner_external_user_id">> => ?ADMIN_EXT
                },
            <<"departments">> => [],
            <<"persons">> =>
                [
                    #{
                        <<"external_user_id">> => ?ADMIN_EXT,
                        <<"display_name">> => <<"E2E Admin">>,
                        <<"source_status">> => <<"active">>,
                        <<"source_version">> => 1,
                        <<"membership">> =>
                            #{
                                <<"version">> => 1,
                                <<"status">> => <<"active">>,
                                <<"department_external_ids">> => []
                            }
                    },
                    #{
                        <<"external_user_id">> => ?USER_EXT,
                        <<"display_name">> => <<"E2E User One">>,
                        <<"source_status">> => <<"active">>,
                        <<"source_version">> => 1,
                        <<"membership">> =>
                            #{
                                <<"version">> => 1,
                                <<"status">> => <<"active">>,
                                <<"department_external_ids">> => []
                            }
                    }
                ]
        },
    R = sys_post(State, ?SYNC_PATH, Body, <<"e2e-sync-1">>),
    ?assertEqual(200, maps:get(status, R), {r, R}),
    Json = json(R),
    ?assertEqual(true, maps:get(<<"synced">>, Json)),
    OrgId = maps:get(<<"organization_id">>, Json),
    ?assert(is_integer(OrgId)),
    Conn = conn(State),
    %% 00000306 的域拆分不变量：(status, owner_claim_status) 两列独立——
    %% 组织状态仍是 active（可被业务读取），Owner 认领态才是 pending_claim
    %% 且 owner_id 恒 NULL（ck_organization_owner_claim_status 同源约束）。
    {ok, [Org]} =
        elib_pg:query(
            Conn,
            <<"SELECT status, owner_claim_status, owner_id FROM organization WHERE id=$1">>,
            [OrgId]
        ),
    ?assertEqual(<<"active">>, maps:get(<<"status">>, Org), {org, Org}),
    ?assertEqual(<<"pending_claim">>, maps:get(<<"owner_claim_status">>, Org), {org, Org}),
    ?assertEqual(null, maps:get(<<"owner_id">>, Org), {org, Org}),
    ok.

t_read_orgs(State) ->
    R = sys_get(State, <<"/api/internal/v1/directory/organizations">>),
    ?assertEqual(200, maps:get(status, R), {r, R}),
    Items = maps:get(<<"items">>, json(R)),
    ?assert(
        lists:any(
            fun(#{<<"external_organization_id">> := Ext}) -> Ext =:= ?EXT_ORG end,
            Items
        ),
        {items, Items}
    ),
    ok.

t_read_persons(State) ->
    R =
        sys_get(
            State,
            <<"/api/internal/v1/directory/persons?external_organization_id=", ?EXT_ORG/binary>>
        ),
    ?assertEqual(200, maps:get(status, R), {r, R}),
    Items = maps:get(<<"items">>, json(R)),
    ?assertEqual(2, length(Items), {items, Items}),
    ok.

t_provision(State) ->
    Body =
        #{
            <<"persons">> => [
                #{<<"external_user_id">> => ?ADMIN_EXT, <<"mobile">> => ?ADMIN_MOB},
                #{<<"external_user_id">> => ?USER_EXT, <<"mobile">> => ?USER_MOB}
            ]
        },
    R = sys_post(State, ?PROV_PATH, Body, <<"e2e-prov-1">>),
    ?assertEqual(200, maps:get(status, R), {r, R}),
    Json = json(R),
    ?assertEqual(2, maps:get(<<"linked">>, Json), {json, Json}),
    Items = maps:get(<<"items">>, Json),
    lists:foreach(
        fun(Item) ->
            ?assertEqual(<<"linked">>, maps:get(<<"status">>, Item), {item, Item}),
            ?assertEqual(<<"created">>, maps:get(<<"outcome">>, Item))
        end,
        Items
    ),
    OrgId = org_id(State),
    UidU = user_id_of(?USER_EXT, Items),
    Conn = conn(State),
    {ok, [MemU]} =
        elib_pg:query(
            Conn,
            <<
                "SELECT status FROM organization_member"
                " WHERE organization_id=$1 AND user_id=$2"
            >>,
            [OrgId, UidU]
        ),
    ?assertEqual(<<"active">>, maps:get(<<"status">>, MemU)),
    ok.

t_owner_boundary(State) ->
    Conn = conn(State),
    {ok, [Binding]} =
        elib_pg:query(
            Conn,
            <<
                "SELECT confirmed_owner_user_id FROM enterprise_integration_org_binding"
                " WHERE system_id=$1 AND external_organization_id=$2"
            >>,
            [?SYS_ID, ?EXT_ORG]
        ),
    ?assertEqual(null, maps:get(<<"confirmed_owner_user_id">>, Binding)),
    {ok, [Org]} =
        elib_pg:query(
            Conn,
            <<
                "SELECT o.status, o.owner_claim_status, o.owner_id FROM organization o,"
                " enterprise_integration_org_binding b"
                " WHERE b.system_id=$1 AND b.organization_id=o.id"
            >>,
            [?SYS_ID]
        ),
    ?assertEqual(<<"active">>, maps:get(<<"status">>, Org), {org, Org}),
    ?assertEqual(<<"pending_claim">>, maps:get(<<"owner_claim_status">>, Org), {org, Org}),
    ?assertEqual(null, maps:get(<<"owner_id">>, Org), {org, Org}),
    ok.

t_login_closure(State) ->
    Conn = conn(State),
    {ok, [Person]} =
        elib_pg:query(
            Conn,
            <<
                "SELECT user_id FROM enterprise_source_person"
                " WHERE source_kind='integration_system' AND source_id=$1"
                " AND external_user_id=$2"
            >>,
            [?SYS_ID, ?USER_EXT]
        ),
    ExpectedUid = maps:get(<<"user_id">>, Person),
    ?assert(is_integer(ExpectedUid)),
    Account = ?USER_CANON,
    %% ① HTTP 发码（真实 passport 链；sms 外发失败仅告警不阻塞落库）。
    %% 提交格式对齐 Flutter 真值：passport_notifier.doSendCode 对手机号恒发
    %% type='sms'（'mobile' 只是 login 的 type），错用 mobile 会落
    %% send_code/2 的"类型不支持"分支——HTTP 仍 200（errcode≠0）但不落码。
    GetCodeR =
        intbe02_http_support:http(
            maps:get(port, State),
            <<"POST">>,
            <<"/api/v1/passport/getcode">>,
            #{<<"account">> => Account, <<"type">> => <<"sms">>, <<"scene">> => <<"login">>},
            #{}
        ),
    ?assertEqual(200, maps:get(status, GetCodeR), {getcode, GetCodeR}),
    ?assertEqual(0, maps:get(<<"code">>, json(GetCodeR)), {getcode, GetCodeR}),
    %% ② 库取码（真实 verification_code 行；key=提交串逐字节）
    {ok, [CodeRow]} =
        elib_pg:query(
            Conn,
            <<
                "SELECT code FROM verification_code WHERE id=$1"
                " ORDER BY created_at DESC LIMIT 1"
            >>,
            [Account]
        ),
    Code = maps:get(<<"code">>, CodeRow),
    ?assert(is_binary(Code), {code, CodeRow}),
    %% ③ HTTP 短信验证码登录（真实 do_login_by_code/find_user_by_type）
    LoginR =
        intbe02_http_support:http(
            maps:get(port, State),
            <<"POST">>,
            <<"/api/v1/passport/login">>,
            #{<<"type">> => <<"mobile">>, <<"account">> => Account, <<"code">> => Code},
            #{}
        ),
    ?assertEqual(200, maps:get(status, LoginR), {login, LoginR}),
    LoginJson = json(LoginR),
    ?assertEqual(0, maps:get(<<"code">>, LoginJson), {login_json, LoginJson}),
    %% 登录成功 payload 的账号标识键是 uid/user_id（login_resp_with_tokens），
    %% 不是 id。
    LoginPayload = maps:get(<<"payload">>, LoginJson),
    ?assertEqual(
        ExpectedUid, maps:get(<<"user_id">>, LoginPayload), {login_payload, LoginPayload}
    ),
    ok.

%%%===================================================================
%%% Helpers
%%%===================================================================

sys_post(State, Path, Body, Key) ->
    Extra = maps:merge(
        intbe02_http_support:idem(Key),
        #{<<"x-imboy-organization">> => ?EXT_ORG}
    ),
    intbe02_http_support:http(
        maps:get(port, State),
        <<"POST">>,
        Path,
        Body,
        maps:merge(Extra, #{signed_credential => full_credential()})
    ).

sys_get(State, Path) ->
    intbe02_http_support:http(
        maps:get(port, State),
        <<"GET">>,
        Path,
        <<>>,
        maps:merge(
            #{<<"x-imboy-organization">> => ?EXT_ORG},
            #{signed_credential => full_credential()}
        )
    ).

full_credential() ->
    <<?KEY_PREFIX/binary, ".", ?KEY_SECRET/binary>>.

org_id(State) ->
    {ok, [Row]} =
        elib_pg:query(
            conn(State),
            <<
                "SELECT organization_id FROM enterprise_integration_org_binding"
                " WHERE system_id=$1 AND external_organization_id=$2"
            >>,
            [?SYS_ID, ?EXT_ORG]
        ),
    maps:get(<<"organization_id">>, Row).

user_id_of(Ext, Items) ->
    {Ext, Item} = lists:keyfind(Ext, 1, [{maps:get(<<"external_user_id">>, I), I} || I <- Items]),
    maps:get(<<"user_id">>, Item).

json(R) ->
    jsone:decode(maps:get(body, R)).

conn(State) ->
    maps:get(conn, State).
