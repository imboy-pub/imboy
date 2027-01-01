-module(enterprise_internal_wiring_http_tests).
-export([signature_positive_chain/1]).

%%%
% EPGZ-08 W4 —— 企业 internal 面**路由接线**黑盒测试（真 cowboy listener +
% 真中间件链，不 mock 认证结论）。
%
% 覆盖（plan §6 白名单 / §10 门禁 / A0 control/internal-api-manifest.yaml；
% 当前全集 INT-01..50）：
%   ① 冻结路由表 50 条，对应 35 个 cowboy path（同 path 多方法）；
%      INT-24..31 的 handler 由 A2 实现后经 A0 接线，此处对这 8 条断言注册
%      形态（method/path/scope/idempotency=none/rate_bucket）与 match/2 可达；
%      已接线 handler 模块可加载（无 undef 悬挂）；
%   ② **零 /api/open/v1 生产面**：路由表内 0 条 + 真实请求 404；
%   ③ internal 前缀**不在 open()/option()**（匿名不可达）；
%   ④ 未认证请求落 enterprise_internal_middleware 认证链 → 401 invalid_credential
%      信封（**不是** verify_sign 的 902，证明前缀分支顺序正确）；
%   ⑤ 表外 method+path fail-closed → 404 resource_not_found；
%   ⑥ 路径绑定（:group_id / :delivery_id）经中间件收敛为整数进入 handler_opts。
%
% 静态路由及未认证 transport 用例不起 imboy app、不连 PG；下方 conformance
% 使用真节点、独占 scratch PG 和真实 HTTP 验证业务行为。
%%%

-include_lib("eunit/include/eunit.hrl").

-define(LISTENER, enterprise_internal_wiring_http_test_listener).

%% 与 imboy_app.erl 的同序中间件链（auth_middleware 必须在 cowboy_router 之后）
-define(MIDDLEWARES, [
    cowboy_router,
    cors_middleware,
    security_headers_middleware,
    auth_middleware,
    feature_gate_middleware,
    throttle_middleware,
    cowboy_handler
]).

%%%===================================================================
%%% 路由表静态面（不启 listener）
%%%===================================================================

route_table_test_() ->
    {timeout, 30, fun route_table/0}.

route_table() ->
    [{_Host, Routes}] = imboy_router:get_routes(),
    Paths = [P || {P, _H, _O} <- Routes],

    %% ①② 冻结表逐条登记 + 零 open 面
    %% BE21（OA 免人工接入）INT-57 入表：GI-31 + INT-01..57 共 58 条，
    %% 唯一 path 42→43（directory/persons/provision）。注册形态另由
    %% manifest_v21_entries 断言。
    Manifest = enterprise_internal_routes:routes(),
    ?assertEqual(62, length(Manifest)),
    %% 多方法共享 cowboy path，58 条 operation 对应 43 条唯一 path。
    Wired = Manifest,
    ?assertEqual(62, length(Wired)),
    %% 冻结表用 {name} 占位符语法，cowboy 路由用 :name —— 归一后逐条比对。
    WiredPaths = lists:usort([
        cowboy_path(binary_to_list(maps:get(path, R)))
     || R <- Wired
    ]),
    ?assertEqual(46, length(WiredPaths)),
    lists:foreach(
        fun(P) ->
            ?assert(lists:member(P, Paths))
        end,
        WiredPaths
    ),
    ?assertEqual(46, length([P || P <- Paths, lists:prefix("/api/internal/v1/", P)])),

    %% ③ internal 前缀不在匿名白名单；零 open 面
    Open = imboy_router:open(),
    Option = imboy_router:option(),
    ?assertEqual(0, length([P || P <- Open, lists:prefix("/api/internal/v1/", binary_to_list(P))])),
    ?assertEqual(
        0, length([P || P <- Option, lists:prefix("/api/internal/v1/", binary_to_list(P))])
    ),
    ?assertEqual(0, length([P || P <- Paths, lists:prefix("/api/open/v1/", P)])),

    %% 人工签发端点必须在人类 JWT 面（/api/v1/oa/sso/code），且不在 open()
    ?assert(lists:member("/api/v1/oa/sso/code", Paths)),
    ?assertNot(lists:member(<<"/api/v1/oa/sso/code">>, Open)),

    %% 每个 internal 路由的 handler 必须可加载（防 undef 悬挂）
    lists:foreach(
        fun({_P, Handler, _O}) -> ?assertNotEqual(false, code:ensure_loaded(Handler)) end,
        [R || R = {P, _H, _O} <- Routes, lists:prefix("/api/internal/v1/", P)]
    ).

%% V2.1 §6.1/§6.2 冻结的 INT-24..31 注册形态 + INT-18 scope 修正
%% （CON-01 的 A1 侧前置断言：44 unique method+path、scope 全在 19 值枚举、
%%  新增 8 条全为 GET + idempotency=none + internal_read）。
manifest_v21_entries_test_() ->
    {timeout, 15, fun manifest_v21_entries/0}.

manifest_v21_entries() ->
    Manifest = enterprise_internal_routes:routes(),
    ?assertEqual(62, length(Manifest)),
    Ids = lists:sort([maps:get(id, R) || R <- Manifest]),
    %% BE10 GI-31（SSO 登录票）+ INT-51..56（BE11 webhook system 腿族）
    %% + BE21 INT-57（OA 免人工接入）合入后：manifest = GI-31 + INT-01..57
    %% 共 58 条。
    ?assertEqual(
        [<<"GI-31">>] ++
            [iolist_to_binary(io_lib:format("INT-~2..0B", [N])) || N <- lists:seq(1, 57)] ++
            [<<"INT-64">>, <<"INT-65">>, <<"INT-66">>, <<"INT-67">>],
        Ids
    ),
    lists:foreach(
        fun(R) ->
            ?assertNot(maps:is_key(scope, R)),
            ?assertMatch(
                {ok, R}, enterprise_internal_routes:match(maps:get(method, R), maps:get(path, R))
            ),
            ?assert(
                lists:member(maps:get(rate_bucket, R), [internal_read, internal_write, internal_sso])
            ),
            ?assert(
                lists:member(maps:get(idempotency, R), [required, not_required, single_use_code])
            ),
            ?assertMatch({ok, _}, enterprise_internal_boundary:spec(maps:get(id, R)))
        end,
        Manifest
    ).

http_wiring_test_() ->
    {timeout, 60, fun http_wiring/0}.

http_wiring() ->
    {ok, _} = application:ensure_all_started(cowboy),
    {ok, _} = application:ensure_all_started(ranch),
    Dispatch = cowboy_router:compile(imboy_router:get_routes()),
    {ok, _Pid} = cowboy:start_clear(
        ?LISTENER,
        [{ip, {127, 0, 0, 1}}, {port, 0}],
        #{env => #{dispatch => Dispatch}, middlewares => ?MIDDLEWARES}
    ),
    try
        Port = ranch:get_port(?LISTENER),
        assert_unauthenticated_chain(Port),
        assert_fail_closed(Port)
    after
        ok = cowboy:stop_listener(?LISTENER)
    end.

%% ④ 未认证：必须落 enterprise_internal_middleware 的 credential 链，
%% 回 invalid_credential 信封 + 401；**不得**是 902（签名门）也不是 200。
assert_unauthenticated_chain(Port) ->
    NoAuth = request(Port, <<"GET">>, <<"/api/internal/v1/application">>, []),
    ?assertNotMatch(<<"HTTP/1.1 902", _/binary>>, NoAuth),
    assert_error_envelope(NoAuth, <<"invalid_credential">>),

    %% 形态畸形（非 ibs_ 前缀 / 无 .secret / 空 secret）→ 同一 stable 码。
    %% 这些都在 parse_bearer 阶段拒绝，**不触碰 PG 池**，故可在无 app 的 eunit
    %% VM 内断言。形状合法但 locator 不存在的凭证必须过 DB，归 EPGZ-09 真节点
    %% E2E（本套件刻意不起 pool，不得用 mock 伪造该分支）。
    lists:foreach(
        fun(Bad) ->
            Resp = request(
                Port,
                <<"GET">>,
                <<"/api/internal/v1/application">>,
                [{<<"authorization">>, <<"Bearer ", Bad/binary>>}]
            ),
            assert_error_envelope(Resp, <<"invalid_credential">>)
        end,
        [
            <<"nope">>,
            <<"r10legacy_abc">>,
            <<"r10legacy_abc.">>,
            <<"r10legacy_.x">>,
            <<"r10legacy_1.">>
        ]
    ),
    %% 裸 Authorization（无 Bearer 前缀）同样在解析阶段拒绝
    Bare = request(
        Port,
        <<"GET">>,
        <<"/api/internal/v1/application">>,
        [{<<"authorization">>, <<"r10legacy_1.deadbeef">>}]
    ),
    assert_error_envelope(Bare, <<"invalid_credential">>).

%% ⑤⑥ 表外组合 fail-closed + 零 open 面真实请求 404
assert_fail_closed(Port) ->
    %% 表外 path：cowboy_router 不命中即停，回**裸 404**（空体，无任何 oracle），
    %% 认证中间件不会被调用。这是期望行为：表外路径既不落人类 API，也不泄露
    %% 内部面的存在性/形状。
    NotFound = request(Port, <<"GET">>, <<"/api/internal/v1/definitely-not-a-route">>, []),
    ?assertMatch(<<"HTTP/1.1 404", _/binary>>, NotFound),
    ?assertEqual(nomatch, binary:match(NotFound, <<"\"code\"">>)),

    %% 表内 path + 表外 method：路由命中（path 匹配）→ 认证中间件运行 →
    %% 冻结表按 method+path 判定 → 同一 stable 码 + A2 信封。
    %% 这条同时是 normalize_code/1 的回归钉子：decide 返回 atom
    %% resource_not_found，不归一就会变成 500 + internal_error（W4 实测红）。
    WrongMethod = request(Port, <<"PUT">>, <<"/api/internal/v1/application">>, []),
    assert_error_envelope(WrongMethod, <<"resource_not_found">>),

    %% 人类面路径不得被 internal 面触达（INV-2）。路径穿越经 cowboy 归一后
    %% 既不落 internal 处理链也不返回 200。
    HumanPath = request(Port, <<"GET">>, <<"/api/internal/v1/../../../api/v1/user/show">>, []),
    ?assertNotMatch(<<"HTTP/1.1 200", _/binary>>, HumanPath),
    ?assertNotMatch(<<"HTTP/1.1 902", _/binary>>, HumanPath),

    %% ② 零 open 面：/api/open/v1/* 无路由（cowboy_router 直接 404）
    OpenResp = request(Port, <<"GET">>, <<"/api/open/v1/anything">>, []),
    ?assertMatch(<<"HTTP/1.1 404", _/binary>>, OpenResp).

%% 冻结表 ↔ 边界规格表双向一致（FULL-02 引入；任一侧漏登记 = 边界失效）
boundary_parity_test_() ->
    {timeout, 15, fun boundary_parity/0}.

boundary_parity() ->
    TableIds = lists:sort([maps:get(id, R) || R <- enterprise_internal_routes:routes()]),
    BoundaryIds = lists:sort(enterprise_internal_boundary:ids()),
    ?assertEqual(TableIds, BoundaryIds),
    %% 每条路由都必须有边界规格（spec 缺失 → error，不可静默放行）
    lists:foreach(
        fun(Id) ->
            ?assertMatch(
                {ok, #{kind := _}},
                enterprise_internal_boundary:spec(Id)
            )
        end,
        TableIds
    ).

%% cowboy dispatch 可编译 = path 无重复（cowboy 禁止同 path 重复登记；
%% INT-02/15、INT-05/06、INT-18/19/21 都是同 path 多方法，必须在 handler 内分派）
dispatch_compiles_test_() ->
    {timeout, 30, fun dispatch_compiles/0}.

dispatch_compiles() ->
    [{_Host, Routes}] = imboy_router:get_routes(),
    Paths = [P || {P, _H, _O} <- Routes],
    Dups = Paths -- lists:usort(Paths),
    ?assertEqual([], Dups),
    ?assertNotEqual([], cowboy_router:compile(imboy_router:get_routes())).

%%%===================================================================
%%% 码归一（内部 atom → manifest 二进制）
%%%===================================================================

normalize_code_test_() ->
    {timeout, 15, fun normalize_code/0}.

%% enterprise_internal_auth 内部按 atom 返回错误码，信封只认 manifest 二进制码；
%% normalize_code/1 是两者之间**唯一**的归一。这条测试同时钉住三件事：
%%   ① 17 个 stable 码全覆盖且一一对应；
%%   ② 归一结果幂等（binary 入参原样返回）；
%%   ③ 归一后的码在信封里认得（http_status 不落 500 兜底）。
normalize_code() ->
    Pairs = [
        {invalid_credential, <<"invalid_credential">>},
        {credential_expired, <<"credential_expired">>},
        {application_disabled, <<"application_disabled">>},
        %% BE03 增补 1 码（ibs_ 域 system status 门；manifest 三件套由 BE15
        %% 重生成收口，contract-delta 候选已备案）：
        {integration_system_disabled, <<"integration_system_disabled">>},
        {organization_disabled, <<"organization_disabled">>},
        {resource_not_found, <<"resource_not_found">>},
        {identity_not_mapped, <<"identity_not_mapped">>},
        {organization_boundary_violation, <<"organization_boundary_violation">>},
        {idempotency_conflict, <<"idempotency_conflict">>},
        {rate_limited, <<"rate_limited">>},
        {security_gate_closed, <<"security_gate_closed">>},
        {invalid_request, <<"invalid_request">>},
        {internal_error, <<"internal_error">>},
        {version_conflict, <<"version_conflict">>},
        {resource_conflict, <<"resource_conflict">>},
        {seat_limit_exceeded, <<"seat_limit_exceeded">>},
        %% human-link/CS 会话门（BE13 域增补；信封状态 409）
        {cs_session_required, <<"cs_session_required">>}
    ],
    ?assertEqual(
        lists:sort(enterprise_internal_error:codes()),
        lists:sort([Bin || {_Atom, Bin} <- Pairs])
    ),
    lists:foreach(
        fun({Atom, Bin}) ->
            ?assertEqual(Bin, enterprise_internal_middleware:normalize_code(Atom)),
            ?assertEqual(Bin, enterprise_internal_middleware:normalize_code(Bin)),
            %% 归一后的码必须是信封认得的码：信封体里回的就是它本身（未落
            %% "未知码 → fail-safe 成 internal_error" 兜底）。
            ?assertNotEqual(
                nomatch,
                binary:match(
                    enterprise_internal_error:error_body(
                        enterprise_internal_middleware:normalize_code(Atom)
                    ),
                    Bin
                )
            )
        end,
        Pairs
    ).

%%%===================================================================
%%% 断言助手
%%%===================================================================

%%%===================================================================
%%% INT-BE-02 —— 50-operation 真实 HTTP conformance
%%%（disposable PG + 真 Cowboy + synthetic Application credential/Grant；
%%%  harness 细节见 test/api/intbe02_http_support.erl 模块头）
%%%
%%% INT-API-02A 验收口径：
%%%   ① covered_operation_ids 精确等于冻结表 50 个 runtime operation ID
%%%      （本节末 assert_coverage 用 ETS 登记集合 ↔ routes()/0 全量比对）；
%%%   ② 每个 method+path 至少一个预期成功或业务可达响应（本节正例链全部
%%%      走 200/业务语义；禁止裸 404 计入覆盖）；
%%%   ③ mutation（idempotency=required 的 16 条）逐一验证 Idempotency-Key
%%%      重放（同 key 同 body → 同 status + 逐字节同 body；同 key 异 body →
%%%      409）；INT-14 为合同声明的 single_use_code 豁免项，改为验证 code
%%%      一次性（重放已消费 code → 404 resource_not_found）；
%%%   ④ negative 三件套：无 credential=401（50 条逐一）、缺 scope=403
%%%      （RO 应用全 mutation 面 + 零 Grant 应用）、跨 Org / 未覆盖
%%%      Workspace 同体拒绝（404 同体 / 403 organization_boundary_violation）；
%%%   ⑤ envelope 对齐：错误响应状态码与信封 code 按
%%%      enterprise_internal_error 冻结映射（复用本文件既有
%%%      assert_error_envelope/2）；schema 对齐：成功响应按 openapi
%%%      必填键做封闭投影抽查。
%%% ===================================================================

conformance_test_() ->
    {timeout, 900,
        {setup, fun intbe02_sso_support:setup_all/0, fun teardown_marker/1, fun(
            S
        ) ->
            {timeout, 900, fun() -> run_conformance(S) end}
        end}}.

run_conformance(S) ->
    %% full199 夹具隔离：同 enterprise_internal_audit_policy_pg_tests:run_audit/1，
    %% 套件窗口内暂停常驻后台子系统，收尾复活（共享 helper 注释详证）。
    Stopped = enterprise_internal_audit_http_checks:quiesce_background(),
    try
        run_conformance_body(S)
    after
        enterprise_internal_audit_http_checks:restore_background(Stopped)
    end.

run_conformance_body(S) ->
    #{conn := C} = S,
    enterprise_internal_audit_http_checks:reset(),
    seed_delivery_row(C, S),
    workspace_channel_limit_http_checks:run(S),
    G = positive_chain(S),
    enterprise_oa_expiry_http_checks:run(S),
    idempotency_matrix(S, G),
    negative_matrix(S),
    enterprise_internal_authorization_http_checks:run(S),
    seat_concurrent_update(S),
    seat_negative_matrix(S),
    enterprise_identity_contract_http_checks:run(S),
    enterprise_channel_write_http_checks:run(S),
    enterprise_workspace_write_http_checks:run(S),
    enterprise_directory_admin_http_pg_tests:exercise(S),
    ok = enterprise_internal_audit_http_checks:directory_sync(S),
    enterprise_directory_member_http_checks:run(S),
    enterprise_directory_source_read_http_checks:run(S),
    ok = enterprise_internal_audit_http_checks:oa_login(S),
    %% BE11 INT-51（integration binding）转 required_audit 后必须演练，
    %% 否则本链的 assert_complete 恒缺 INT-51（audit 套件有腿、本链漏）。
    ok = enterprise_internal_audit_http_checks:binding(S),
    %% BE21 INT-57（OA 免人工接入）转 required_audit 后必须同时演练：审计
    %% 拒绝→整批回滚、放行→恰 1 行审计、replay 零写（缺腿则 assert_complete
    %% 恒缺 INT-57）。
    ok = enterprise_internal_audit_http_checks:directory_provision(S),
    ok = enterprise_integration_binding_http_pg_tests:department_admin_wiring(S),
    cover(<<"INT-64">>),
    ok = enterprise_integration_binding_http_pg_tests:workspace_membership_wiring(S),
    cover(<<"INT-65">>),
    ok = enterprise_announcement_delivery_http_pg_tests:coverage(S),
    #{status := 200} = enterprise_internal_audit_http_checks:announcement_delivery(S),
    cover(<<"INT-66">>),
    cover(<<"INT-67">>),
    %% 三条无凭据探针（GI-31 + INT-53 + INT-56）：覆盖
    %% 登记走真实 HTTP 腿（无凭据 → 401 invalid_credential，证明
    %% dispatch+中间件链贯通、非裸 404）；INT-52/54/55 已由上面正例链
    %% 带审计演练补齐真实凭据腿，此处不重复 cover。
    Port1 = maps:get(port, S),
    lists:foreach(
        fun({M, P}) ->
            R = intbe02_http_support:http(Port1, M, P, <<>>, #{}),
            assert_err(R, <<"invalid_credential">>),
            {ok, #{id := Id}} = enterprise_internal_routes:match(M, P),
            cover(Id)
        end,
        [
            {<<"POST">>, <<"/api/internal/v1/sso/login/tickets">>},
            {<<"GET">>, <<"/api/internal/v1/integration/webhook/deliveries">>},
            {<<"POST">>, <<"/api/internal/v1/conversations/1/notifications">>}
        ]
    ),
    enterprise_internal_audit_http_checks:assert_complete(),
    assert_coverage(),
    ok.

%% INT-13 正例需要一条本系统归属、终态（success）的 bot_delivery 行
%% （R05b：R04 删 App 腿后 replay_owner_ok 的 ibs_ 分支要求双证 =
%% ewh_owner_integration_system_id + bot_id 'esys:<sysid>'；live config 行由
%% 正例链 INT-12 configure 先建）。
%% 企业行生而 pending 是 DB 守卫强制，故沿用「插 pending → 迁 success」两步。
%% webhook host 必须是 with_public_dns 替身认领的 oa.customer.example.com
%% （replay_finalize 会重新 validate_and_pin 当前端点）。
seed_delivery_row(C, S) ->
    SysBin = integer_to_binary(maps:get(system_id, maps:get(sso, S))),
    lists:foreach(
        fun({Id, Corr, Idem}) ->
            ok = intbe02_http_support:sql_exec(C, [
                <<"INSERT INTO bot_delivery (delivery_id, bot_id, event_type, payload,">>,
                <<" correlation_id, idempotency_key, webhook_url, webhook_host, pinned_ip,">>,
                <<" status, ewh_owner_organization_id, ewh_owner_integration_system_id,">>,
                <<" created_at, updated_at) VALUES ('">>,
                Id,
                <<"', 'esys:">>,
                SysBin,
                <<"',">>,
                <<" 'file.confirmed', '{}', '">>,
                Corr,
                <<"', '">>,
                Idem,
                <<"',">>,
                <<" 'https://oa.customer.example.com/intbe02/hook',">>,
                <<" 'oa.customer.example.com', '93.184.216.34', 'pending', 995101, ">>,
                SysBin,
                <<", NOW() - INTERVAL '2 days', NOW() - INTERVAL '2 days')">>
            ])
        end,
        [
            {<<"intbe02-dlv-0001">>, <<"intbe02-corr-0001">>, <<"intbe02-dlv-idem-0001">>},
            {<<"intbe02-dlv-0002">>, <<"intbe02-corr-0002">>, <<"intbe02-dlv-idem-0002">>}
        ]
    ),
    ok = intbe02_http_support:sql_exec(
        C,
        <<
            "UPDATE bot_delivery SET status = 'success'"
            " WHERE delivery_id IN ('intbe02-dlv-0001','intbe02-dlv-0002')"
        >>
    ),
    ok.

%% ------------------------------------------------------------------
%% ① 正例链（依赖顺序；扩展端点由 run_conformance 中的专属检查覆盖）
%% ------------------------------------------------------------------

positive_chain(S) ->
    Port = maps:get(port, S),
    C = maps:get(conn, S),
    A = intbe02_sso_support:sys_headers(S),
    SSO = intbe02_sso_support:sys_headers(S),
    H1 = intbe02_http_support:fixture(ext_h1, x),
    H2 = intbe02_http_support:fixture(ext_h2, x),
    H3 = intbe02_http_support:fixture(ext_h3, x),
    WsA1 = intbe02_http_support:fixture(ws_a1, x),
    WsA2 = intbe02_http_support:fixture(ws_a2, x),
    PrjA1 = intbe02_http_support:fixture(prj_a1, x),
    ChnA1 = intbe02_http_support:fixture(chn_a1, x),
    GrpHuman = intbe02_http_support:fixture(grp_human, x),
    Redirect = intbe02_http_support:fixture(redirect, x),
    Nonce = intbe02_http_support:fixture(nonce, x),

    %% ---- INT-01 GET /application（成功；RO 凭证的同端点 200 见 negative_matrix
    %%      的最小 scope 正例，不重复登记覆盖）----
    R01 = enterprise_internal_audit_http_checks:http(
        C, Port, <<"GET">>, <<"/api/internal/v1/application">>, <<>>, A
    ),
    assert_ok_json(R01),
    cover(<<"INT-01">>),

    %% ---- INT-02 PUT identity-mappings（bind ALICE，重放规格入列）----
    Body02 = #{<<"external_user_id">> => <<"intbe02-ext-h4">>, <<"user_id">> => 995017},
    R02 =
        enterprise_internal_audit_http_checks:http(
            C,
            Port,
            <<"PUT">>,
            <<"/api/internal/v1/identity-mappings">>,
            Body02,
            maps:merge(A, intbe02_http_support:idem(<<"intbe02-idem-02">>))
        ),
    assert_ok_json(R02),
    cover(<<"INT-02">>),

    %% ---- INT-03 POST resolve：present-only 语义（未知 ext 不出现=跨 Org 不可见）----
    R03 =
        enterprise_internal_audit_http_checks:http(
            C,
            Port,
            <<"POST">>,
            <<"/api/internal/v1/identity-mappings/resolve">>,
            #{<<"external_user_ids">> => [H1, <<"intbe02-ext-b1-unknown">>]},
            A
        ),
    #{<<"mappings">> := Maps03} = assert_ok_json(R03),
    ?assertEqual([H1], [maps:get(<<"external_user_id">>, M) || M <- Maps03]),
    cover(<<"INT-03">>),

    %% ---- INT-04 POST /groups（成员=已映射且为 WS 成员的 H1/H2）----
    Body04 = #{
        <<"workspace_id">> => WsA1,
        <<"title">> => <<"intbe02 conformance group"/utf8>>,
        <<"members">> => [H1, H2]
    },
    R04 =
        enterprise_internal_audit_http_checks:http(
            C,
            Port,
            <<"POST">>,
            <<"/api/internal/v1/groups">>,
            Body04,
            maps:merge(A, intbe02_http_support:idem(<<"intbe02-idem-04">>))
        ),
    #{<<"group_id">> := Gid} = assert_ok_json(R04),
    ?assert(is_integer(Gid)),
    cover(<<"INT-04">>),
    GrpPath = iolist_to_binary(["/api/internal/v1/groups/", integer_to_binary(Gid)]),
    GrpMembersPath = iolist_to_binary([GrpPath, "/members"]),

    %% ---- INT-05 PUT members（补 H3 入群）----
    Body05 = #{<<"external_user_ids">> => [H3]},
    R05 =
        enterprise_internal_audit_http_checks:http(
            C,
            Port,
            <<"PUT">>,
            GrpMembersPath,
            Body05,
            maps:merge(A, intbe02_http_support:idem(<<"intbe02-idem-05">>))
        ),
    assert_ok_json(R05),
    cover(<<"INT-05">>),

    %% ---- INT-20 PUT members/roles（H3 → 嘉宾 role=2；4=群主不对 OA 开放）----
    Body20 = #{<<"roles">> => [#{<<"external_user_id">> => H3, <<"role">> => 2}]},
    R20 =
        enterprise_internal_audit_http_checks:http(
            C,
            Port,
            <<"PUT">>,
            <<GrpMembersPath/binary, "/roles">>,
            Body20,
            maps:merge(A, intbe02_http_support:idem(<<"intbe02-idem-20">>))
        ),
    assert_ok_json(R20),
    cover(<<"INT-20">>),

    %% ---- INT-18 GET 群详情 ----
    R18 = enterprise_internal_audit_http_checks:http(C, Port, <<"GET">>, GrpPath, <<>>, A),
    #{<<"members">> := _} = assert_ok_json(R18),
    cover(<<"INT-18">>),

    %% ---- INT-19 PATCH 群（改名）----
    Body19 = #{<<"title">> => <<"intbe02 renamed group"/utf8>>},
    R19 =
        enterprise_internal_audit_http_checks:http(
            C,
            Port,
            <<"PATCH">>,
            GrpPath,
            Body19,
            maps:merge(A, intbe02_http_support:idem(<<"intbe02-idem-19">>))
        ),
    assert_ok_json(R19),
    cover(<<"INT-19">>),

    %% ---- INT-27 GET members（active 成员列表非空）----
    R27 = enterprise_internal_audit_http_checks:http(C, Port, <<"GET">>, GrpMembersPath, <<>>, A),
    #{<<"items">> := Items27} = assert_page(R27),
    ?assertNotEqual([], Items27),
    lists:foreach(
        fun(M) -> ?assert(maps:is_key(<<"user_id">>, M)) end, Items27
    ),
    cover(<<"INT-27">>),

    %% ---- INT-06 DELETE members（移除 H3）----
    Body06 = #{<<"external_user_ids">> => [H3]},
    R06 =
        enterprise_internal_audit_http_checks:http(
            C,
            Port,
            <<"DELETE">>,
            GrpMembersPath,
            Body06,
            maps:merge(A, intbe02_http_support:idem(<<"intbe02-idem-06">>))
        ),
    assert_ok_json(R06),
    cover(<<"INT-06">>),

    %% ---- INT-07 POST files/presign ----
    Body07 = #{<<"file_name">> => <<"intbe02-report.txt">>, <<"mime_type">> => <<"text/plain">>},
    R07 =
        enterprise_internal_audit_http_checks:http(
            C,
            Port,
            <<"POST">>,
            <<"/api/internal/v1/files/presign">>,
            Body07,
            maps:merge(A, intbe02_http_support:idem(<<"intbe02-idem-07">>))
        ),
    #{<<"object_key">> := ObjectKey} = Registration = assert_ok_json(R07),
    ?assert(is_binary(ObjectKey), ObjectKey),
    %% R05b：系统腿 object key 走 eis/<org>/<sys>/ 槽位（应用 eoa/ 槽位保留
    %% 给 OA/App 既有行）。
    ?assertNotEqual(nomatch, binary:match(ObjectKey, <<"eis/">>)),
    cover(<<"INT-07">>),
    %% V5 caches stable registration only; capability signing is post-COMMIT.
    %% Exercise this equivalence while the session is still registered.
    RegistrationIdentity = presign_session_identity(C, ObjectKey),
    R07Replay = intbe02_http_support:http(
        Port,
        <<"POST">>,
        <<"/api/internal/v1/files/presign">>,
        Body07,
        maps:merge(A, intbe02_http_support:idem(<<"intbe02-idem-07">>))
    ),
    assert_registered_presign_replay(C, R07, R07Replay),
    ?assertEqual(RegistrationIdentity, presign_session_identity(C, ObjectKey)),

    %% ---- INT-08 POST files/confirm（真实上传；server 真值覆盖自报值）----
    Bytes = binary:copy(<<"x">>, 1024),
    ok = intbe02_http_support:upload_file(Port, Registration, Bytes),
    Body08 = #{<<"object_key">> => ObjectKey, <<"file_hash256">> => hash256(<<"x">>)},
    R08 =
        enterprise_internal_audit_http_checks:http(
            C,
            Port,
            <<"POST">>,
            <<"/api/internal/v1/files/confirm">>,
            Body08,
            maps:merge(A, intbe02_http_support:idem(<<"intbe02-idem-08">>))
        ),
    #{<<"file_id">> := _, <<"size">> := 1024, <<"mime_type">> := <<"text/plain">>} =
        assert_ok_json(R08),
    Confirmed = intbe02_http_support:one(
        C,
        <<"SELECT file_hash256 FROM attachment WHERE path=$1">>,
        [ObjectKey]
    ),
    ?assertEqual(hash256(Bytes), maps:get(<<"file_hash256">>, Confirmed)),
    cover(<<"INT-08">>),

    %% ---- INT-22 POST files/governance（延长留存至上限=合法延长）----
    Body22 = #{
        <<"op">> => <<"set_retention">>,
        <<"object_key">> => ObjectKey,
        <<"retention_days">> => 3650
    },
    R22 =
        enterprise_internal_audit_http_checks:http(
            C,
            Port,
            <<"POST">>,
            <<"/api/internal/v1/files/governance">>,
            Body22,
            maps:merge(A, intbe02_http_support:idem(<<"intbe02-idem-22">>))
        ),
    assert_ok_json(R22),
    cover(<<"INT-22">>),

    %% ---- INT-09 POST messages/direct（human 代发；DNS 替身避免事件入箱
    %%      时的真实解析延迟——webhook 入箱失败不阻断业务事务）----
    Body09 = #{
        <<"sender_mode">> => <<"human">>,
        <<"sender_user_id">> => H1,
        <<"recipient_user_id">> => H2,
        <<"msg_type">> => <<"text">>,
        <<"content">> => <<"intbe02 direct hello"/utf8>>
    },
    R09 = with_dns(fun() ->
        enterprise_internal_audit_http_checks:http(
            C,
            Port,
            <<"POST">>,
            <<"/api/internal/v1/messages/direct">>,
            Body09,
            maps:merge(A, intbe02_http_support:idem(<<"intbe02-idem-09">>))
        )
    end),
    #{<<"msg_id">> := _} = assert_ok_json(R09),
    cover(<<"INT-09">>),

    %% ---- INT-10 POST /groups/{gid}/messages（sender 必须是群成员）----
    Body10 = #{
        <<"sender_mode">> => <<"human">>,
        <<"sender_user_id">> => H1,
        <<"msg_type">> => <<"text">>,
        <<"content">> => <<"intbe02 group hello"/utf8>>
    },
    R10 = with_dns(fun() ->
        enterprise_internal_audit_http_checks:http(
            C,
            Port,
            <<"POST">>,
            <<GrpPath/binary, "/messages">>,
            Body10,
            maps:merge(A, intbe02_http_support:idem(<<"intbe02-idem-10">>))
        )
    end),
    #{<<"msg_id">> := _} = assert_ok_json(R10),
    cover(<<"INT-10">>),

    %% ---- INT-50 POST /channels/{cid}/messages（企业频道代发，W4/V3-23：
    %%      R05b 后 ibs_ 腿原生 sender_mode=system（application 模式需 App
    %%      principal，系统域 fail-closed 400）——先播种频道 target grant
    %%      （system 发送边界 = announcement send scope + grant）----
    {ok, _} = elib_pg:query(
        C,
        <<
            "INSERT INTO enterprise_announcement_target_grant"
            " (system_id, organization_id, target_type, target_id)"
            " VALUES ($1, $2, 'channel', $3) ON CONFLICT DO NOTHING"
        >>,
        [
            maps:get(system_id, maps:get(sso, S)),
            intbe02_http_support:fixture(org_a, x),
            ChnA1
        ]
    ),
    Body50 = #{
        <<"sender_mode">> => <<"system">>,
        <<"msg_type">> => <<"text">>,
        <<"content">> => <<"intbe02 channel hello"/utf8>>
    },
    R50 = with_dns(fun() ->
        enterprise_internal_audit_http_checks:http(
            C,
            Port,
            <<"POST">>,
            <<"/api/internal/v1/channels/", (integer_to_binary(ChnA1))/binary, "/messages">>,
            Body50,
            maps:merge(A, intbe02_http_support:idem(<<"intbe02-idem-50">>))
        )
    end),
    #{<<"msg_id">> := _} = assert_ok_json(R50),
    cover(<<"INT-50">>),

    %% ---- INT-11 POST friend-requests（H2 → H1 pending）----
    Body11 = #{<<"sender_user_id">> => H2, <<"target_user_id">> => H1},
    R11 =
        enterprise_internal_audit_http_checks:http(
            C,
            Port,
            <<"POST">>,
            <<"/api/internal/v1/friend-requests">>,
            Body11,
            maps:merge(A, intbe02_http_support:idem(<<"intbe02-idem-11">>))
        ),
    #{<<"request_status">> := <<"pending">>} = assert_ok_json(R11),
    cover(<<"INT-11">>),

    %% ---- INT-12 PUT webhook（SSRF 守卫走 DNS 替身；事件⊂白名单）----
    Body12 = #{
        <<"url">> => <<"https://oa.customer.example.com/intbe02/hook">>,
        <<"events">> => [<<"message.enterprise.accepted">>, <<"file.confirmed">>]
    },
    R12 = with_dns(fun() ->
        enterprise_internal_audit_http_checks:http(
            C,
            Port,
            <<"PUT">>,
            <<"/api/internal/v1/webhook">>,
            Body12,
            maps:merge(A, intbe02_http_support:idem(<<"intbe02-idem-12">>))
        )
    end),
    #{<<"url">> := _, <<"events">> := _} = assert_ok_json(R12),
    cover(<<"INT-12">>),

    %% ---- INT-23 GET webhook/deliveries（principal 面；有/无行均 200 页形态）----
    R23 = enterprise_internal_audit_http_checks:http(
        C,
        Port,
        <<"GET">>,
        <<"/api/internal/v1/webhook/deliveries">>,
        <<>>,
        A
    ),
    assert_ok_json(R23),
    cover(<<"INT-23">>),

    %% ---- INT-13 POST deliveries/{id}/replay（终态行 → 新投递行）----
    R13 = with_dns(fun() ->
        enterprise_internal_audit_http_checks:http(
            C,
            Port,
            <<"POST">>,
            <<"/api/internal/v1/webhook/deliveries/intbe02-dlv-0001/replay">>,
            #{},
            maps:merge(A, intbe02_http_support:idem(<<"intbe02-idem-13">>))
        )
    end),
    #{<<"replayed">> := true} = assert_ok_json(R13),
    cover(<<"INT-13">>),

    %% ---- INT-32 POST webhook/test-delivery（端点已配置 → ping 入箱）----
    R32 = with_dns(fun() ->
        enterprise_internal_audit_http_checks:http(
            C,
            Port,
            <<"POST">>,
            <<"/api/internal/v1/webhook/test-delivery">>,
            #{},
            maps:merge(A, intbe02_http_support:idem(<<"intbe02-idem-32">>))
        )
    end),
    #{
        <<"enqueued">> := true,
        <<"event_type">> := <<"webhook.ping">>,
        <<"delivery_id">> := _
    } = assert_ok_json(R32),
    cover(<<"INT-32">>),

    %% ---- INT-52/54/55（R09：升格 required_audit 后的审计演练腿——与
    %%      INT-12/13/32 同 action；两路径族共用同一 system 实现）----
    R52 = with_dns(fun() ->
        enterprise_internal_audit_http_checks:http(
            C,
            Port,
            <<"PUT">>,
            <<"/api/internal/v1/integration/webhook">>,
            Body12,
            maps:merge(A, intbe02_http_support:idem(<<"intbe02-idem-52">>))
        )
    end),
    #{<<"url">> := _, <<"events">> := _} = assert_ok_json(R52),
    cover(<<"INT-52">>),

    R54 = with_dns(fun() ->
        enterprise_internal_audit_http_checks:http(
            C,
            Port,
            <<"POST">>,
            <<"/api/internal/v1/integration/webhook/deliveries/intbe02-dlv-0002/replay">>,
            #{},
            maps:merge(A, intbe02_http_support:idem(<<"intbe02-idem-54">>))
        )
    end),
    #{<<"replayed">> := true} = assert_ok_json(R54),
    cover(<<"INT-54">>),

    R55 = with_dns(fun() ->
        enterprise_internal_audit_http_checks:http(
            C,
            Port,
            <<"POST">>,
            <<"/api/internal/v1/integration/webhook/test-delivery">>,
            #{},
            maps:merge(A, intbe02_http_support:idem(<<"intbe02-idem-55">>))
        )
    end),
    #{
        <<"enqueued">> := true,
        <<"event_type">> := <<"webhook.ping">>,
        <<"delivery_id">> := _
    } = assert_ok_json(R55),
    cover(<<"INT-55">>),

    %% ---- INT-14 POST oa/sso/exchange（真签发真消费；code 一次性）----
    {ok, #{<<"code">> := SsoCode}} =
        enterprise_oa_sso_logic:issue_code_tx(C, 995017, #{
            <<"application_key">> => <<"intbe02-oa-sso">>,
            <<"redirect_uri">> => Redirect,
            <<"nonce">> => Nonce
        }),
    Body14 = #{<<"code">> => SsoCode, <<"redirect_uri">> => Redirect, <<"nonce">> => Nonce},
    R14 =
        enterprise_internal_audit_http_checks:http(
            C,
            Port,
            <<"POST">>,
            <<"/api/internal/v1/oa/sso/exchange">>,
            Body14,
            SSO
        ),
    #{<<"user_id">> := 995017, <<"external_user_id">> := _} = assert_ok_json(R14),
    cover(<<"INT-14">>),
    %% code 单次消费（合同豁免 Idempotency-Key，一次性由 CAS 保证）：重放同
    %% code → 统一不透明 404（不给存在性/生命周期 oracle）
    R14b =
        enterprise_internal_audit_http_checks:http(
            C,
            Port,
            <<"POST">>,
            <<"/api/internal/v1/oa/sso/exchange">>,
            Body14,
            SSO
        ),
    assert_err(R14b, <<"resource_not_found">>),

    %% ---- INT-15 DELETE identity-mappings（撤销 INT-02 绑定）----
    Body15 = #{<<"external_user_id">> => <<"intbe02-ext-h4">>},
    R15 =
        enterprise_internal_audit_http_checks:http(
            C,
            Port,
            <<"DELETE">>,
            <<"/api/internal/v1/identity-mappings">>,
            Body15,
            maps:merge(A, intbe02_http_support:idem(<<"intbe02-idem-15">>))
        ),
    assert_ok_json(R15),
    cover(<<"INT-15">>),

    %% ---- INT-16 POST identity-mappings/directory（分页页形态）----
    R16 =
        enterprise_internal_audit_http_checks:http(
            C,
            Port,
            <<"POST">>,
            <<"/api/internal/v1/identity-mappings/directory">>,
            #{<<"page_size">> => 10},
            A
        ),
    #{<<"items">> := Items16} = assert_page(R16),
    %% R05b：sso_support 在同一 ibs_ 源（995901）播种 ext_sub↔h_a1——本源
    %% scope 目录列表如实含该行（R02 契约：按调用凭证源 scope，不混来源）。
    SsoExtSub = maps:get(ext_sub, maps:get(sso, S)),
    ?assertEqual(
        lists:sort([H1, H2, H3, SsoExtSub]),
        lists:sort([maps:get(<<"external_user_id">>, M) || M <- Items16])
    ),
    cover(<<"INT-16">>),

    %% ---- INT-17 POST directory/users（workspace 过滤 + 最小字段）----
    R17 =
        enterprise_internal_audit_http_checks:http(
            C,
            Port,
            <<"POST">>,
            <<"/api/internal/v1/directory/users">>,
            #{<<"workspace_id">> => WsA1},
            A
        ),
    #{<<"items">> := Items17} = assert_page(R17),
    ?assertNotEqual([], Items17),
    cover(<<"INT-17">>),

    %% ---- INT-24 GET /workspaces（org 全域 Grant → 两个 active WS 全见）----
    R24 = enterprise_internal_audit_http_checks:http(
        C, Port, <<"GET">>, <<"/api/internal/v1/workspaces">>, <<>>, A
    ),
    #{<<"items">> := Items24} = assert_page(R24),
    WsIds24 = [maps:get(<<"workspace_id">>, M) || M <- Items24],
    ?assert(lists:member(WsA1, WsIds24)),
    ?assert(lists:member(WsA2, WsIds24)),
    cover(<<"INT-24">>),

    %% ---- INT-25 GET /workspaces/{id} 详情 ----
    WsPath = <<"/api/internal/v1/workspaces/", (integer_to_binary(WsA1))/binary>>,
    R25 = enterprise_internal_audit_http_checks:http(C, Port, <<"GET">>, WsPath, <<>>, A),
    #{<<"workspace_id">> := WsA1} = assert_ok_json(R25),
    cover(<<"INT-25">>),

    %% ---- INT-26 GET /groups（R06：org 域行集——绑定 org 全量 active
    %% workspace-scope 群，企业群与人类群均可见；与 INT-28 projects 同判）----
    R26 = enterprise_internal_audit_http_checks:http(
        C, Port, <<"GET">>, <<"/api/internal/v1/groups">>, <<>>, A
    ),
    #{<<"items">> := Items26} = assert_page(R26),
    Gids26 = [maps:get(<<"group_id">>, M) || M <- Items26],
    ?assert(lists:member(Gid, Gids26)),
    ?assert(lists:member(GrpHuman, Gids26)),
    cover(<<"INT-26">>),

    %% ---- INT-28 GET /projects?workspace_id（W 必填过滤）----
    R28 =
        enterprise_internal_audit_http_checks:http(
            C,
            Port,
            <<"GET">>,
            <<"/api/internal/v1/projects?workspace_id=", (integer_to_binary(WsA1))/binary>>,
            <<>>,
            A
        ),
    #{<<"items">> := Items28} = assert_page(R28),
    ?assert(lists:member(PrjA1, [maps:get(<<"project_id">>, M) || M <- Items28])),
    cover(<<"INT-28">>),

    %% ---- INT-29 GET /projects/{id} 详情 ----
    PrjPath = <<"/api/internal/v1/projects/", (integer_to_binary(PrjA1))/binary>>,
    R29 = enterprise_internal_audit_http_checks:http(C, Port, <<"GET">>, PrjPath, <<>>, A),
    #{<<"project_id">> := PrjA1} = assert_ok_json(R29),
    cover(<<"INT-29">>),

    %% ---- INT-30 GET /channels?workspace_id（scope=workspace AND status=1）----
    R30 =
        enterprise_internal_audit_http_checks:http(
            C,
            Port,
            <<"GET">>,
            <<"/api/internal/v1/channels?workspace_id=", (integer_to_binary(WsA1))/binary>>,
            <<>>,
            A
        ),
    #{<<"items">> := Items30} = assert_page(R30),
    ?assertEqual([ChnA1], [maps:get(<<"channel_id">>, M) || M <- Items30]),
    cover(<<"INT-30">>),

    %% ---- INT-31 GET /channels/{id} 详情 ----
    ChnPath = <<"/api/internal/v1/channels/", (integer_to_binary(ChnA1))/binary>>,
    R31 = enterprise_internal_audit_http_checks:http(C, Port, <<"GET">>, ChnPath, <<>>, A),
    #{<<"channel_id">> := ChnA1} = assert_ok_json(R31),
    cover(<<"INT-31">>),

    %% Seat configuration is org-owned, with workspace selected for auditing only.
    SeatPath = <<"/api/internal/v1/customer-service/seats/995701">>,
    Body35 = #{<<"workspace_id">> => WsA1, <<"business_identity_id">> => 995701},
    R35 = enterprise_internal_audit_http_checks:http(
        C,
        Port,
        <<"POST">>,
        <<"/api/internal/v1/customer-service/seats">>,
        Body35,
        maps:merge(A, intbe02_http_support:idem(<<"intbe02-idem-35">>))
    ),
    #{<<"business_identity_id">> := 995701, <<"version">> := SeatVersion} = assert_ok_json(R35),
    cover(<<"INT-35">>),
    R33 = enterprise_internal_audit_http_checks:http(
        C,
        Port,
        <<"GET">>,
        <<"/api/internal/v1/customer-service/seats">>,
        <<>>,
        A
    ),
    #{<<"items">> := SeatItems} = assert_page(R33),
    ?assert(
        lists:any(fun(Row) -> maps:get(<<"business_identity_id">>, Row) =:= 995701 end, SeatItems)
    ),
    cover(<<"INT-33">>),
    R34 = enterprise_internal_audit_http_checks:http(C, Port, <<"GET">>, SeatPath, <<>>, A),
    #{<<"business_identity_id">> := 995701} = assert_ok_json(R34),
    cover(<<"INT-34">>),
    Body36 = #{
        <<"workspace_id">> => WsA1,
        <<"expected_version">> => SeatVersion,
        <<"enabled">> => false
    },
    R36 = enterprise_internal_audit_http_checks:http(
        C,
        Port,
        <<"PATCH">>,
        SeatPath,
        Body36,
        maps:merge(A, intbe02_http_support:idem(<<"intbe02-idem-36">>))
    ),
    #{<<"enabled">> := false, <<"version">> := NextSeatVersion} = assert_ok_json(R36),
    ?assertEqual(SeatVersion + 1, NextSeatVersion),
    cover(<<"INT-36">>),

    %% Member route authorization is checked before replay. Exercise exact
    %% historical bodies while the same group is still active. H3 has already
    %% been removed; replay of add/roles must not reintroduce membership.
    MemberReplaySpecs = [
        {<<"INT-05">>, <<"PUT">>, GrpMembersPath, Body05, <<"intbe02-idem-05">>, R05},
        {<<"INT-20">>, <<"PUT">>, <<GrpMembersPath/binary, "/roles">>, Body20, <<"intbe02-idem-20">>, R20},
        {<<"INT-06">>, <<"DELETE">>, GrpMembersPath, Body06, <<"intbe02-idem-06">>, R06}
    ],
    ActiveMemberSnapshot = group_member_replay_snapshot(C, Gid),
    ?assertMatch({1, _}, ActiveMemberSnapshot),
    lists:foreach(fun({_Id, Method, Path, Body, Key, First}) ->
        Replay = intbe02_http_support:http(
            Port, Method, Path, Body, maps:merge(A, intbe02_http_support:idem(Key))
        ),
        ?assertEqual(200, maps:get(status, Replay), {active_member_replay_status, Key}),
        ?assertEqual(maps:get(body, First), maps:get(body, Replay), {active_member_replay_body, Key}),
        ?assertEqual(<<"true">>, intbe02_http_support:json_header_val(Replay, <<"idempotent-replayed">>)),
        ?assertEqual(ActiveMemberSnapshot, group_member_replay_snapshot(C, Gid))
    end, MemberReplaySpecs),

    %% ---- INT-21 DELETE /groups/{id}（归档终态，最后执行）----
    R21 =
        enterprise_internal_audit_http_checks:http(
            C,
            Port,
            <<"DELETE">>,
            GrpPath,
            #{},
            maps:merge(A, intbe02_http_support:idem(<<"intbe02-idem-21">>))
        ),
    assert_ok_json(R21),
    cover(<<"INT-21">>),

    %% 重放规格表（幂等矩阵数据源）：{Id, Method, Path, BodyBin, Key, FirstBody}
    [
        {<<"INT-02">>, <<"PUT">>, <<"/api/internal/v1/identity-mappings">>, Body02,
            <<"intbe02-idem-02">>, R02},
        {<<"INT-04">>, <<"POST">>, <<"/api/internal/v1/groups">>, Body04, <<"intbe02-idem-04">>,
            R04},
        {<<"INT-05">>, <<"PUT">>, GrpMembersPath, Body05, <<"intbe02-idem-05">>, R05},
        {<<"INT-20">>, <<"PUT">>, <<GrpMembersPath/binary, "/roles">>, Body20,
            <<"intbe02-idem-20">>, R20},
        {<<"INT-19">>, <<"PATCH">>, GrpPath, Body19, <<"intbe02-idem-19">>, R19},
        {<<"INT-06">>, <<"DELETE">>, GrpMembersPath, Body06, <<"intbe02-idem-06">>, R06},
        {<<"INT-07">>, <<"POST">>, <<"/api/internal/v1/files/presign">>, Body07,
            <<"intbe02-idem-07">>, R07#{test_storage_identity => RegistrationIdentity}},
        {<<"INT-08">>, <<"POST">>, <<"/api/internal/v1/files/confirm">>, Body08,
            <<"intbe02-idem-08">>, R08},
        {<<"INT-22">>, <<"POST">>, <<"/api/internal/v1/files/governance">>, Body22,
            <<"intbe02-idem-22">>, R22},
        {<<"INT-09">>, <<"POST">>, <<"/api/internal/v1/messages/direct">>, Body09,
            <<"intbe02-idem-09">>, R09},
        {<<"INT-10">>, <<"POST">>, <<GrpPath/binary, "/messages">>, Body10, <<"intbe02-idem-10">>,
            R10},
        {<<"INT-11">>, <<"POST">>, <<"/api/internal/v1/friend-requests">>, Body11,
            <<"intbe02-idem-11">>, R11},
        {<<"INT-12">>, <<"PUT">>, <<"/api/internal/v1/webhook">>, Body12, <<"intbe02-idem-12">>,
            R12},
        {<<"INT-13">>, <<"POST">>,
            <<"/api/internal/v1/webhook/deliveries/intbe02-dlv-0001/replay">>, #{},
            <<"intbe02-idem-13">>, R13},
        {<<"INT-15">>, <<"DELETE">>, <<"/api/internal/v1/identity-mappings">>, Body15,
            <<"intbe02-idem-15">>, R15},
        {<<"INT-21">>, <<"DELETE">>, GrpPath, #{}, <<"intbe02-idem-21">>, R21},
        {<<"INT-32">>, <<"POST">>, <<"/api/internal/v1/webhook/test-delivery">>, #{},
            <<"intbe02-idem-32">>, R32},
        {<<"INT-35">>, <<"POST">>, <<"/api/internal/v1/customer-service/seats">>, Body35,
            <<"intbe02-idem-35">>, R35},
        {<<"INT-36">>, <<"PATCH">>, SeatPath, Body36, <<"intbe02-idem-36">>, R36}
    ].

%% Only the registered presign response has regenerated capability material.
%% Compare every stable response field, and every verified claim except iat.
assert_registered_presign_replay(C, First, Replay) ->
    A = assert_ok_json(First),
    B = assert_ok_json(Replay),
    ?assertEqual(<<"registered">>, maps:get(<<"session_state">>, B)),
    ?assertEqual(
        maps:without([<<"put_url">>, <<"upload">>], A),
        maps:without([<<"put_url">>, <<"upload">>], B)
    ),
    lists:foreach(
        fun({Response, View}) ->
            ?assertEqual(
                <<"no-store">>, intbe02_http_support:json_header_val(Response, <<"cache-control">>)
            ),
            %% V3-14 S3-only：无受控网关正文路径、无 JWT upload 能力
            ?assertNot(maps:is_key(<<"gateway">>, View)),
            ?assertNot(maps:is_key(<<"upload_capability">>, View)),
            #{<<"transport">> := <<"s3_put">>, <<"method">> := <<"PUT">>} =
                Upload = maps:get(<<"upload">>, View),
            Url = maps:get(<<"url">>, Upload),
            ?assertEqual(Url, maps:get(<<"put_url">>, View)),
            ?assertNotEqual(
                nomatch,
                binary:match(Url, <<"http://intbe02-s3.invalid/intbe02-synthetic/">>)
            ),
            ?assertNotEqual(nomatch, binary:match(Url, <<"X-Amz-Signature">>)),
            #{<<"Content-Type">> := _Mime} = maps:get(<<"required_headers">>, Upload)
        end,
        [{First, A}, {Replay, B}]
    ),
    ?assertEqual(
        <<"true">>, intbe02_http_support:json_header_val(Replay, <<"idempotent-replayed">>)
    ),
    assert_presign_window(C, A),
    ok.

%% A delayed replay must use current terminal state, never cached registered
%% state. This regression intentionally fails the current stale-capability path.
assert_confirmed_presign_replay(C, First, Replay, ConfirmedId) ->
    A = jsone:decode(maps:get(body, First)),
    B = assert_ok_json(Replay),
    ?assertEqual(<<"confirmed">>, maps:get(<<"session_state">>, B)),
    ?assertEqual(ConfirmedId, maps:get(<<"file_id">>, B)),
    ?assertEqual(maps:get(<<"object_key">>, A), maps:get(<<"object_key">>, B)),
    ?assertEqual(maps:get(<<"client_upload_id">>, A), maps:get(<<"client_upload_id">>, B)),
    ?assertEqual(false, maps:get(<<"can_resume">>, B)),
    ?assertEqual(<<"none">>, maps:get(<<"retry_action">>, B)),
    ?assertEqual(<<"live">>, maps:get(<<"lifecycle_state">>, B)),
    ?assertNot(maps:is_key(<<"put_url">>, B)),
    ?assertNot(maps:is_key(<<"upload_capability">>, B)),
    ?assertEqual(<<"no-store">>, intbe02_http_support:json_header_val(Replay, <<"cache-control">>)),
    Row = intbe02_http_support:one(
        C,
        <<"SELECT confirmed_attachment_id FROM attach_pending WHERE object_key=$1">>,
        [maps:get(<<"object_key">>, A)]
    ),
    ?assertEqual(ConfirmedId, maps:get(<<"confirmed_attachment_id">>, Row)),
    assert_presign_window(C, A),
    Key = maps:get(<<"object_key">>, A),
    ?assertEqual(maps:get(test_storage_identity, First), presign_session_identity(C, Key)),
    %% V3-14 S3-only：正文在 S3 替身存储（OA 后端直传落点），BEAM 无副本
    {_, Bytes} = intbe02_http_support:s3_stub_object(Key),
    ?assertEqual(binary:copy(<<"x">>, 1024), Bytes),
    Metadata = intbe02_http_support:one(
        C,
        <<"SELECT file_hash256, lifecycle_state FROM attachment WHERE id=$1">>,
        [ConfirmedId]
    ),
    ?assertEqual(hash256(Bytes), maps:get(<<"file_hash256">>, Metadata)),
    ?assertEqual(maps:get(<<"lifecycle_state">>, Metadata), maps:get(<<"lifecycle_state">>, B)).

presign_session_identity(C, Key) ->
    intbe02_http_support:one(
        C,
        <<
            "SELECT object_key,client_upload_id,storage_driver,storage_namespace,storage_container,"
            " storage_locator_sha256,upload_registration FROM attach_pending WHERE object_key=$1"
        >>,
        [Key]
    ).

assert_presign_window(C, Registration) ->
    Row = intbe02_http_support:one(
        C,
        <<
            "SELECT extract(epoch from upload_expires_at)::bigint AS expires_at,"
            " extract(epoch from session_deadline)::bigint AS deadline"
            " FROM attach_pending WHERE object_key=$1"
        >>,
        [maps:get(<<"object_key">>, Registration)]
    ),
    ?assertEqual(maps:get(<<"expires_at">>, Registration), maps:get(<<"expires_at">>, Row)),
    ?assertEqual(maps:get(<<"session_deadline">>, Registration), maps:get(<<"deadline">>, Row)).

seat_concurrent_update(S) ->
    Port = maps:get(port, S),
    A = intbe02_sso_support:sys_headers(S),
    Path = <<"/api/internal/v1/customer-service/seats/995701">>,
    Parent = self(),
    Workers = [
        spawn(fun() ->
            receive
                go ->
                    Response = intbe02_http_support:http(
                        Port,
                        <<"PATCH">>,
                        Path,
                        #{
                            <<"workspace_id">> => 995201,
                            <<"expected_version">> => 2,
                            <<"max_concurrent">> => N
                        },
                        maps:merge(
                            A,
                            intbe02_http_support:idem(
                                <<"seat-concurrent-", (integer_to_binary(N))/binary>>
                            )
                        )
                    ),
                    Parent ! {self(), Response}
            end
        end)
     || N <- [2, 3]
    ],
    [Pid ! go || Pid <- Workers],
    Responses = [
        receive
            {Pid, R} -> R
        after 10000 -> error(seat_concurrency_timeout)
        end
     || Pid <- Workers
    ],
    ?assertEqual([200, 409], lists:sort([maps:get(status, R) || R <- Responses])),
    [assert_err(R, <<"version_conflict">>) || R <- Responses, maps:get(status, R) =:= 409],
    #{<<"version">> := 3} = assert_ok_json(
        intbe02_http_support:http(Port, <<"GET">>, Path, <<>>, A)
    ),
    seat_audit_rollback(S, A, Path).

seat_audit_rollback(S, A, Path) ->
    C = maps:get(conn, S),
    Port = maps:get(port, S),
    ok = intbe02_http_support:sql_exec(
        C,
        <<"ALTER TABLE customer_service_event ADD CONSTRAINT synthetic_seat_audit_failure CHECK (false) NOT VALID">>
    ),
    try
        R = intbe02_http_support:http(
            Port,
            <<"PATCH">>,
            Path,
            #{<<"workspace_id">> => 995201, <<"expected_version">> => 3, <<"max_concurrent">> => 5},
            maps:merge(A, intbe02_http_support:idem(<<"seat-audit-rollback">>))
        ),
        assert_err(R, <<"internal_error">>),
        #{<<"version">> := 3} = assert_ok_json(
            intbe02_http_support:http(Port, <<"GET">>, Path, <<>>, A)
        ),
        #{<<"n">> := 0} = intbe02_http_support:one(
            C,
            <<"SELECT count(*) AS n FROM enterprise_internal_idempotency WHERE idempotency_key='seat-audit-rollback'">>
        )
    after
        ok = intbe02_http_support:sql_exec(
            C, <<"ALTER TABLE customer_service_event DROP CONSTRAINT synthetic_seat_audit_failure">>
        )
    end.

seat_negative_matrix(S) ->
    Port = maps:get(port, S),
    C = maps:get(conn, S),
    A = intbe02_sso_support:sys_headers(S),
    Seats = <<"/api/internal/v1/customer-service/seats">>,
    Detail = <<Seats/binary, "/995701">>,
    assert_err(
        intbe02_http_support:http(Port, <<"GET">>, <<Seats/binary, "/995702">>, <<>>, A),
        <<"resource_not_found">>
    ),
    Ws = intbe02_http_support:fixture(ws_a1, x),
    Request = fun(Method, Path, Body, Key) ->
        intbe02_http_support:http(
            Port,
            Method,
            Path,
            Body,
            maps:merge(A, intbe02_http_support:idem(Key))
        )
    end,
    assert_err(
        Request(
            <<"PATCH">>,
            Detail,
            #{<<"workspace_id">> => Ws, <<"expected_version">> => 1, <<"enabled">> => true},
            <<"seat-stale-version">>
        ),
        <<"version_conflict">>
    ),
    assert_err(
        Request(
            <<"POST">>,
            Seats,
            #{<<"workspace_id">> => Ws, <<"business_identity_id">> => 995701},
            <<"seat-duplicate">>
        ),
        <<"resource_conflict">>
    ),
    assert_err(
        Request(
            <<"POST">>,
            Seats,
            #{<<"workspace_id">> => Ws, <<"business_identity_id">> => 995702},
            <<"seat-foreign">>
        ),
        <<"resource_not_found">>
    ),
    %% R05b：App 状态事实随 R04 腿退役——ibs_ 腿授权事实=系统停用
    %% （auth 中间件 system disabled 先拒 403 integration_system_disabled，
    %% 实证同 enterprise_internal_authorization_http_checks）。
    SysId = maps:get(system_id, maps:get(sso, S)),
    ok = intbe02_http_support:sql_exec(
        C, <<"UPDATE enterprise_integration_system SET status='disabled' WHERE id=$1">>, [SysId]
    ),
    try
        assert_err(
            Request(
                <<"PATCH">>,
                Detail,
                #{<<"workspace_id">> => Ws, <<"expected_version">> => 1, <<"enabled">> => false},
                <<"intbe02-idem-36">>
            ),
            <<"integration_system_disabled">>
        )
    after
        ok = intbe02_http_support:sql_exec(
            C, <<"UPDATE enterprise_integration_system SET status='active' WHERE id=$1">>, [SysId]
        )
    end.

idempotency_matrix(S, Specs) ->
    Port = maps:get(port, S),
    A = intbe02_sso_support:sys_headers(S),
    [{<<"INT-08">>, _, _, _, _, Confirmed}] = [D || D <- Specs, element(1, D) =:= <<"INT-08">>],
    ConfirmedId = maps:get(<<"file_id">>, jsone:decode(maps:get(body, Confirmed))),
    C = maps:get(conn, S),
    Group = binary_to_integer(grp_id_from(Specs)),
    ArchivedMemberSnapshot = group_member_replay_snapshot(C, Group),
    ?assertMatch({0, _}, ArchivedMemberSnapshot),
    lists:foreach(
        fun({Id, Method, Path, Body, Key, First}) ->
            %% Other routes retain byte-identical cached responses. V5 presign
            %% re-reads current state; confirmed recovery cannot mint another PUT.
            %% 其他接口逐字节重放；V5 presign 回读真实终态，确认后不再签发。
            Replay =
                intbe02_http_support:http(
                    Port,
                    Method,
                    Path,
                    Body,
                    maps:merge(A, intbe02_http_support:idem(Key))
                ),
            case lists:member(Id, [<<"INT-05">>, <<"INT-06">>, <<"INT-20">>]) of
                true ->
                    %% Already archived by positive_chain. The active-resource
                    %% replay was proved before archive; the exact used key may
                    %% not disclose archived resource state or mutate it.
                    ?assertEqual(404, maps:get(status, Replay), {archived_member_replay_status, Key}),
                    assert_err(Replay, <<"resource_not_found">>),
                    ?assertNotEqual(<<"true">>,
                        intbe02_http_support:json_header_val(Replay, <<"idempotent-replayed">>)),
                    ?assertEqual(ArchivedMemberSnapshot, group_member_replay_snapshot(C, Group));
                false ->
                    ?assertEqual(200, maps:get(status, Replay), {replay_status, Key}),
                    case Id of
                        <<"INT-07">> ->
                            assert_confirmed_presign_replay(C, First, Replay, ConfirmedId);
                        _ ->
                            ?assertEqual(maps:get(body, First), maps:get(body, Replay), {replay_body, Key})
                    end,
                    ?assertEqual(
                        <<"true">>, intbe02_http_support:json_header_val(Replay, <<"idempotent-replayed">>)
                    )
            end
        end,
        Specs
    ),
    %% Newly added mutations: digest conflict and absent/malformed key for each route.
    lists:foreach(
        fun({Id, Method, Path, Body, Key, _First}) ->
            case lists:member(Id, [<<"INT-35">>, <<"INT-36">>]) of
                false ->
                    ok;
                true ->
                    Different = Body#{<<"enabled">> => true, <<"max_concurrent">> => 7},
                    assert_err(
                        intbe02_http_support:http(
                            Port,
                            Method,
                            Path,
                            Different,
                            maps:merge(A, intbe02_http_support:idem(Key))
                        ),
                        <<"idempotency_conflict">>
                    ),
                    assert_err(
                        intbe02_http_support:http(Port, Method, Path, Body, A),
                        <<"invalid_request">>
                    ),
                    assert_err(
                        intbe02_http_support:http(
                            Port,
                            Method,
                            Path,
                            Body,
                            maps:merge(A, intbe02_http_support:idem(binary:copy(<<"k">>, 129)))
                        ),
                        <<"invalid_request">>
                    )
            end
        end,
        Specs
    ),
    %% 同 key 异 payload → 409 idempotency_conflict（digest 冲突）
    Conflict =
        intbe02_http_support:http(
            Port,
            <<"PATCH">>,
            <<"/api/internal/v1/groups/", (grp_id_from(Specs))/binary>>,
            #{<<"title">> => <<"intbe02 conflict probe"/utf8>>},
            maps:merge(A, intbe02_http_support:idem(<<"intbe02-idem-19">>))
        ),
    assert_err(Conflict, <<"idempotency_conflict">>),
    %% mutation 缺 Idempotency-Key → 400 invalid_request（INV-7）
    NoKey =
        intbe02_http_support:http(
            Port,
            <<"PUT">>,
            <<"/api/internal/v1/identity-mappings">>,
            #{<<"external_user_id">> => <<"intbe02-ext-nk">>, <<"user_id">> => 995017},
            A
        ),
    assert_err(NoKey, <<"invalid_request">>),
    %% 畸形 key（>128 可打印 ASCII）→ 同一 stable 码
    LongKey = binary:copy(<<"k">>, 129),
    BadKey =
        intbe02_http_support:http(
            Port,
            <<"PUT">>,
            <<"/api/internal/v1/identity-mappings">>,
            #{<<"external_user_id">> => <<"intbe02-ext-bk">>, <<"user_id">> => 995017},
            maps:merge(A, intbe02_http_support:idem(LongKey))
        ),
    assert_err(BadKey, <<"invalid_request">>).

%% Read-only snapshot: prove no replay side effects, including status/role.
group_member_replay_snapshot(C, Group) ->
    {ok, [#{<<"status">> := Status}]} = elib_pg:query(C,
        <<"SELECT status FROM \"group\" WHERE id=$1">>, [Group]),
    {ok, Rows} = elib_pg:query(C,
        <<"SELECT id,user_id,status,role FROM group_member WHERE group_id=$1 ORDER BY id">>,
        [Group]),
    {Status, Rows}.

grp_id_from(Specs) ->
    %% 从 INT-04 的正例响应回收 group_id（幂等矩阵的路径复用）
    {_, _, _, #{<<"workspace_id">> := _}, _, First} =
        lists:keyfind(<<"INT-04">>, 1, Specs),
    #{<<"group_id">> := Gid} = assert_ok_json(First),
    integer_to_binary(Gid).

%% ------------------------------------------------------------------
%% ③ negative 三件套
%% ------------------------------------------------------------------

negative_matrix(S) ->
    Port = maps:get(port, S),
    A = intbe02_sso_support:sys_headers(S),
    WsB = intbe02_http_support:fixture(ws_b1, S),
    R = intbe02_http_support:http(
        Port,
        <<"GET">>,
        <<"/api/internal/v1/workspaces/", (integer_to_binary(WsB))/binary>>,
        <<>>,
        A
    ),
    assert_err(R, <<"resource_not_found">>).

assert_coverage() ->
    Expected =
        lists:sort([maps:get(id, R) || R <- enterprise_internal_routes:routes()]),
    Actual = intbe02_http_support:covered_ids(),
    ?assertEqual(62, length(Expected)),
    ?assertEqual(Expected, Actual, {coverage_gap, Expected -- Actual, Actual -- Expected}),
    write_coverage(Actual).

write_coverage(Actual) ->
    case os:getenv("IMBOY_GATE_RUN_DIR") of
        false ->
            ok;
        Dir ->
            Rows = [
                #{
                    id => maps:get(id, R),
                    method => maps:get(method, R),
                    path => maps:get(path, R),
                    behavior_assertions_passed => true
                }
             || R <- enterprise_internal_routes:routes(), lists:member(maps:get(id, R), Actual)
            ],
            ok = file:write_file(
                filename:join(Dir, "internal-operation-coverage.json"),
                jsone:encode(#{
                    covered_operation_ids => Actual,
                    operations => Rows,
                    external_limits => [
                        <<"object HEAD stub for INT-08">>,
                        <<"public DNS fixture; no real outbound webhook delivery">>
                    ]
                })
            )
    end.

%%%===================================================================
%%% conformance 内部助手
%%%===================================================================

cover(Id) -> ok = intbe02_http_support:cover(Id, ok).

with_dns(Fun) -> intbe02_http_support:with_public_dns(Fun).

%% 错误信封（support:http 的 map 响应形态）：HTTP 状态与信封 code 均按 A2
%% 冻结映射（enterprise_internal_error）；与上方老 wiring 段的
%% assert_error_envelope/2（raw binary 形态）语义一致、载体不同。
assert_err(Resp, Code) ->
    ?assert(is_binary(Code)),
    ?assertEqual(
        enterprise_internal_error:http_status(Code),
        maps:get(status, Resp),
        {status_mismatch, Code, maps:get(status, Resp), maps:get(body, Resp)}
    ),
    Body = maps:get(body, Resp),
    assert_error_json(Body, Code).

%% The previous substring oracle accepted a wrong code if the message matched.
error_envelope_requires_exact_code_test() ->
    Forged = jsone:encode(#{
        <<"error">> => #{
            <<"code">> => <<"invalid_request">>, <<"message">> => <<"invalid_credential">>
        }
    }),
    ?assertException(
        error,
        {assertEqual, _},
        assert_error_json(Forged, <<"invalid_credential">>)
    ).

integration_readme_auth_contract_test() ->
    {ok, Readme} = file:read_file("api/internal/v1/README.md"),
    [
        ?assertNotEqual(nomatch, binary:match(Readme, Token))
     || Token <- [
            <<"HMAC-SHA256">>,
            <<"X-Imboy-Credential">>,
            <<"X-Imboy-Timestamp">>,
            <<"X-Imboy-Nonce">>,
            <<"X-Imboy-Signature">>
        ]
    ],
    ?assertEqual(nomatch, binary:match(Readme, <<"HMAC-SHA512">>)),
    ?assertEqual(nomatch, binary:match(Readme, <<"## 4. 授权（Scope"/utf8>>)).

assert_error_json(Body, Code) ->
    #{<<"error">> := Error} = Json = jsone:decode(Body),
    ?assertEqual([<<"error">>], maps:keys(Json)),
    ?assertEqual([<<"code">>, <<"message">>], lists:sort(maps:keys(Error))),
    ?assertEqual(Code, maps:get(<<"code">>, Error)),
    Message = maps:get(<<"message">>, Error),
    ?assert(is_binary(Message) andalso byte_size(Message) > 0),
    ?assertEqual(nomatch, binary:match(Body, <<"deadbeef">>)).

%% 200 + JSON object（schema 对齐的最低门：能解码且为 map）
assert_ok_json(Resp) ->
    ?assertEqual(200, maps:get(status, Resp), maps:get(body, Resp)),
    case jsone:decode(maps:get(body, Resp)) of
        M when is_map(M) -> M;
        Other -> error({not_json_object, Other, maps:get(body, Resp)})
    end.

%% 列表页封闭信封：两个分页族并存——
%%   * 只读资源页（INT-24/26/28/30，read_page 族）：required
%%     [items, limit, has_more, next_cursor]；
%%   * 目录页（INT-16/17，directory 族）：required
%%     [items, page_size, has_more, next_cursor]。
%% 公共键 items/has_more/next_cursor 在此统一断言，页大小键按族二选一。
assert_page(Resp) ->
    Page = assert_ok_json(Resp),
    lists:foreach(fun(K) -> ?assert(maps:is_key(K, Page), {page_key_missing, K}) end, [
        <<"items">>, <<"has_more">>, <<"next_cursor">>
    ]),
    ?assert(
        maps:is_key(<<"limit">>, Page) orelse maps:is_key(<<"page_size">>, Page),
        {page_key_missing, limit_or_page_size}
    ),
    Page.

%% 冻结表 {name} 段 → 具体整数（negative 401 循环用；绑定在认证链前收敛）
hash256(S) ->
    %% SHA-256 hex（64 字符小写）——valid_hash/1 接受形态
    Bin = crypto:hash(sha256, S),
    <<<<(hex_digit(H)), (hex_digit(L))>> || <<H:4, L:4>> <= Bin>>.

hex_digit(N) when N < 10 -> $0 + N;
hex_digit(N) -> $a + N - 10.

%% 冻结表 {name} 段 → cowboy :name 段（只做这一处语法归一）
cowboy_path(Path) ->
    re:replace(Path, "\\{([a-z_]+)\\}", ":\\1", [global, {return, list}]).

%% 错误信封：HTTP 状态与信封 code 均按 A2 冻结映射（enterprise_internal_error）。
assert_error_envelope(Response, Code) ->
    ?assert(is_binary(Code)),
    {Status, Body} = split_response(Response),
    ?assertEqual(enterprise_internal_error:http_status(Code), Status),
    assert_error_json(Body, Code).

split_response(Response) ->
    [Head, Body] = binary:split(Response, <<"\r\n\r\n">>),
    [StatusLine | _] = binary:split(Head, <<"\r\n">>),
    [_, StatusBin | _] = binary:split(StatusLine, <<" ">>, [global]),
    {binary_to_integer(StatusBin), Body}.

request(Port, Method, Path, Headers) ->
    {ok, Socket} = gen_tcp:connect({127, 0, 0, 1}, Port, [binary, {active, false}], 5000),
    HdrLines = [
        [K, <<": ">>, V, <<"\r\n">>]
     || {K, V} <- Headers
    ],
    ok = gen_tcp:send(Socket, [
        Method,
        <<" ">>,
        Path,
        <<" HTTP/1.1\r\nHost: ">>,
        request_host(),
        <<"\r\nConnection: close\r\n">>,
        HdrLines,
        <<"\r\n">>
    ]),
    receive_all(Socket, []).

%% Use the same host as the router so requests reach the authentication chain.
request_host() ->
    case config_ds:env(host, '_') of
        '_' -> <<"localhost">>;
        Host when is_binary(Host) -> Host;
        Host when is_list(Host) -> list_to_binary(Host)
    end.

receive_all(Socket, Acc) ->
    case gen_tcp:recv(Socket, 0, 5000) of
        {ok, Data} ->
            receive_all(Socket, [Data | Acc]);
        {error, closed} ->
            iolist_to_binary(lists:reverse(Acc));
        {error, timeout} ->
            %% 服务端未按 Connection: close 关连接（如请求进程崩溃）时返回已收
            %% 字节，让断言给出真实差异而不是伪装成 recv 层失败。
            iolist_to_binary(lists:reverse(Acc));
        {error, Reason} ->
            error({recv_failed, Reason, iolist_to_binary(lists:reverse(Acc))})
    end.

%% This fixture owns its disposable marker; release it even if HTTP cleanup fails.
teardown_marker(State) ->
    try
        intbe02_http_support:teardown_all(State)
    after
        inttest_marker_db:release(State)
    end.

%% Reuse the existing real business journey with a signing HTTP client and no
%% active Grants. Negative legacy permission cases stay in their original suite.
signature_positive_chain(#{conn := C} = S) ->
    seed_delivery_row(C, S),
    positive_chain(S).
