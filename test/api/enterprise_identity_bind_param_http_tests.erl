%%% @doc P04e：INT-01 GET /application 自读 + INT-02 PUT /identity-mappings
%%% 绑定 参数级真实 HTTP 集成测试（A1-d 缺口两 op 参数矩阵 0）。
%%%
%%% 断言基准 = handler/logic 实际行为：
%%%  * INT-01（读，幂等 not_required）：200 顶层 7 字段
%%%    （organization_id/application_id/credential_id/application_key/
%%%    application/authentication/credentials）与本 app 匹配；POST 同路径
%%%    → 405 裸文本（非 JSON error 信封）；
%%%  * INT-02（写，幂等 required）：合法绑定 → 200 {external_user_id,
%%%    user_id, status} + enterprise_external_identity 行（org/app/ext
%%%    唯一定位 user_id）；external 缺/空/257B、user_id 缺/非整数/float
%%%    → 400 invalid_request；user 非 Org 成员 → 403
%%%    organization_boundary_violation；成员但非 active Human
%%%    （account_type=3 影子）→ 422 identity_not_mapped；同 external
%%%    换绑他 user → 409 resource_conflict；user 已绑其他 external →
%%%    400 invalid_request；缺幂等键 400/重放存证/异 body 409。
%%%
%%% 载体：intbe02_sso_support（R07 腿迁移：sso 系统腿 + H_A1/H_A2 成员种子；account_type
%%% 翻转镜像 enterprise_message_authorization_http_checks 先例，用后恢复）。
%%% 执行：`IMBOYENV=test INTBE02_INTTEST_PG_USER=.. INTBE02_INTTEST_PG_PASSWORD=..
%%% make eunit t=enterprise_identity_bind_param_http_tests`。
-module(enterprise_identity_bind_param_http_tests).

-include_lib("eunit/include/eunit.hrl").

-define(PATH_APP, <<"/api/internal/v1/application">>).
-define(PATH_BIND, <<"/api/internal/v1/identity-mappings">>).
%% harness seed：App A principal（org 成员、未映射；intbe02_http_support 无 fixture 键）
-define(PRIN_A_UID, 995014).

%%%===================================================================
%%% Suite
%%%===================================================================

identity_bind_param_matrix_test_() ->
    {timeout, 900, {setup, fun setup/0, fun teardown/1, fun build_cases/1}}.

setup() ->
    %% R07 腿迁移（IMBOY_Internal_API_ROOT）：App 凭证腿已删 → sso 系统腿
    intbe02_sso_support:setup_all().

teardown(State) ->
    intbe02_http_support:teardown_all(State).

build_cases(State) ->
    ok = intbe02_http_support:cover(<<"INT-01">>, State),
    ok = intbe02_http_support:cover(<<"INT-02">>, State),
    [
        %% ---- INT-01 自读（GET，幂等 not_required；R04 重锚调用系统自检）----
        {<<"INT-01-PARAM-001 GET self -> 200 five fields + system identity match">>, fun() ->
            t01_valid(State)
        end},
        {<<"INT-01-PARAM-002 GET without Idempotency-Key -> 200 (not_required)">>, fun() ->
            t01_no_idem_ok(State)
        end},
        {<<"INT-01-PARAM-003 POST to application path -> 404 resource_not_found (middleware no-oracle)">>,
            fun() ->
                t01_post_method(State)
            end},

        %% ---- INT-02 绑定 ----
        {<<"INT-02-PARAM-001 valid bind -> 200 + enterprise_external_identity row">>, fun() ->
            t02_valid(State)
        end},
        {<<"INT-02-PARAM-002 missing external_user_id -> 400 invalid_request">>, fun() ->
            t02_missing_ext(State)
        end},
        {<<"INT-02-PARAM-003 missing user_id -> 400 invalid_request">>, fun() ->
            t02_missing_uid(State)
        end},
        {<<"INT-02-PARAM-004 external_user_id empty -> 400 invalid_request">>, fun() ->
            t02_ext_empty(State)
        end},
        {<<"INT-02-PARAM-005 external_user_id 257B (ABOVE_MAX) -> 400">>, fun() ->
            t02_ext_too_long(State)
        end},
        {<<"INT-02-PARAM-006 user_id non-integer (string) -> 400 invalid_request">>, fun() ->
            t02_uid_string(State)
        end},
        {<<"INT-02-PARAM-007 user_id float -> 400 invalid_request (non-canonical JSON)">>, fun() ->
            t02_uid_float(State)
        end},
        {<<"INT-02-PARAM-008 user_id non-member -> 403 organization_boundary_violation">>, fun() ->
            t02_uid_not_member(State)
        end},
        {<<"INT-02-PARAM-009 member shadow account (account_type=3) -> 422 identity_not_mapped">>,
            fun() -> t02_uid_shadow(State) end},
        {<<"INT-02-PARAM-010 rebind same external to other user -> 409 resource_conflict">>,
            fun() ->
                t02_rebind_conflict(State)
            end},
        {<<"INT-02-PARAM-011 user already bound to other external -> 400 invalid_request">>,
            fun() ->
                t02_user_already_mapped(State)
            end},
        {<<"INT-02-PARAM-012 missing Idempotency-Key (required) -> 400 invalid_request">>, fun() ->
            t02_no_idem(State)
        end},
        {<<"INT-02-IDEM-001 same key same body replay -> stored response, row stable">>, fun() ->
            t02_idem_replay(State)
        end},
        {<<"INT-02-IDEM-002 same key different body -> 409 idempotency_conflict">>, fun() ->
            t02_idem_conflict(State)
        end}
    ].

%%%===================================================================
%%% INT-01
%%%===================================================================

t01_valid(State) ->
    R = get(State, ?PATH_APP),
    ?assertEqual(200, maps:get(status, R), {case_id, <<"INT-01-PARAM-001">>, r, R}),
    Json = json(R),
    %% R04 重锚载荷五键（密钥元数据不出自检面，GI-05 归 /api/adm）
    lists:foreach(
        fun(Key) ->
            ?assert(maps:is_key(Key, Json), {missing_field, Key})
        end,
        [
            <<"integration_system_id">>,
            <<"organization_id">>,
            <<"credential_id">>,
            <<"authentication">>,
            <<"integration_system">>
        ]
    ),
    ?assertEqual(
        intbe02_http_support:fixture(org_a, State),
        maps:get(<<"organization_id">>, Json)
    ),
    ?assertEqual(
        maps:get(system_id, maps:get(sso, State)), maps:get(<<"integration_system_id">>, Json)
    ),
    ?assertEqual(<<"hmac">>, maps:get(<<"authentication">>, Json)),
    ok.

t01_no_idem_ok(State) ->
    %% INT-01 idempotency=not_required：无幂等键头也应 200
    Headers = intbe02_sso_support:sys_headers(State),
    R = intbe02_http_support:http(
        maps:get(port, State), <<"GET">>, ?PATH_APP, <<>>, Headers
    ),
    ?assertEqual(200, maps:get(status, R), {case_id, <<"INT-01-PARAM-002">>, r, R}),
    ok.

t01_post_method(State) ->
    %% 真值：中间件先于 handler 用冻结表 match（method+path 全等）——
    %% POST /application 无表行 → 404 resource_not_found（no-oracle 策略）；
    %% handler :53-54 的 405 分支在本链路不可达（死代码留档 CONTRACT_DRIFT 候选）
    R = post(State, ?PATH_APP, #{}, <<"intapi-t01-k1">>),
    ?assertEqual(404, maps:get(status, R), {case_id, <<"INT-01-PARAM-003">>, r, R}),
    ?assertEqual(<<"resource_not_found">>, error_code(R)),
    ok.

%%%===================================================================
%%% INT-02
%%%===================================================================

t02_valid(State) ->
    %% 绑定锚=ALICE（org 成员且未被 seed_mapping 的 EXT_H1..3 占用——
    %% H_A1..3 已被基架映射占用，绑它们必撞 user_already_mapped 400）
    Ext = <<"intapi-t02-ext-valid">>,
    Uid = intbe02_http_support:fixture(alice, State),
    R = post(State, ?PATH_BIND, bind_body(Ext, Uid), <<"intapi-t02-k1">>),
    ?assertEqual(200, maps:get(status, R), {case_id, <<"INT-02-PARAM-001">>, r, R}),
    Json = json(R),
    ?assertEqual(Ext, maps:get(<<"external_user_id">>, Json)),
    ?assertEqual(Uid, maps:get(<<"user_id">>, Json)),
    ?assert(maps:is_key(<<"status">>, Json), {status_field_missing, Json}),
    %% DB：org/app/ext 唯一定位该绑定行
    {ok, [Row]} =
        elib_pg:query(
            maps:get(conn, State),
            <<
                "SELECT user_id FROM enterprise_external_identity"
                " WHERE organization_id = $1 AND integration_system_id = $2"
                "   AND external_user_id = $3"
            >>,
            [
                intbe02_http_support:fixture(org_a, State),
                maps:get(system_id, maps:get(sso, State)),
                Ext
            ]
        ),
    ?assertEqual(Uid, maps:get(<<"user_id">>, Row)),
    ok.

t02_missing_ext(State) ->
    Uid = intbe02_http_support:fixture(h_a2, State),
    Body = #{<<"user_id">> => Uid},
    R = post(State, ?PATH_BIND, Body, <<"intapi-t02-k2">>),
    ?assertEqual(400, maps:get(status, R), {case_id, <<"INT-02-PARAM-002">>, r, R}),
    ?assertEqual(<<"invalid_request">>, error_code(R)),
    ok.

t02_missing_uid(State) ->
    Body = #{<<"external_user_id">> => <<"intapi-t02-ext-m3">>},
    R = post(State, ?PATH_BIND, Body, <<"intapi-t02-k3">>),
    ?assertEqual(400, maps:get(status, R), {case_id, <<"INT-02-PARAM-003">>, r, R}),
    ?assertEqual(<<"invalid_request">>, error_code(R)),
    ok.

t02_ext_empty(State) ->
    Uid = intbe02_http_support:fixture(h_a2, State),
    Body = bind_body(<<>>, Uid),
    R = post(State, ?PATH_BIND, Body, <<"intapi-t02-k4">>),
    ?assertEqual(400, maps:get(status, R), {case_id, <<"INT-02-PARAM-004">>, r, R}),
    ?assertEqual(<<"invalid_request">>, error_code(R)),
    ok.

t02_ext_too_long(State) ->
    Uid = intbe02_http_support:fixture(h_a2, State),
    Body = bind_body(binary:copy(<<"e">>, 257), Uid),
    R = post(State, ?PATH_BIND, Body, <<"intapi-t02-k5">>),
    ?assertEqual(400, maps:get(status, R), {case_id, <<"INT-02-PARAM-005">>, r, R}),
    ?assertEqual(<<"invalid_request">>, error_code(R)),
    ok.

t02_uid_string(State) ->
    Body = #{<<"external_user_id">> => <<"intapi-t02-ext-m6">>, <<"user_id">> => <<"995011">>},
    R = post(State, ?PATH_BIND, Body, <<"intapi-t02-k6">>),
    ?assertEqual(400, maps:get(status, R), {case_id, <<"INT-02-PARAM-006">>, r, R}),
    ?assertEqual(<<"invalid_request">>, error_code(R)),
    ok.

t02_uid_float(State) ->
    %% handler :56-58：body 含 float/不可规范化 JSON → invalid_request
    Body = #{<<"external_user_id">> => <<"intapi-t02-ext-m7">>, <<"user_id">> => 1.5},
    R = post(State, ?PATH_BIND, Body, <<"intapi-t02-k7">>),
    ?assertEqual(400, maps:get(status, R), {case_id, <<"INT-02-PARAM-007">>, r, R}),
    ?assertEqual(<<"invalid_request">>, error_code(R)),
    ok.

t02_uid_not_member(State) ->
    Body = #{<<"external_user_id">> => <<"intapi-t02-ext-m8">>, <<"user_id">> => 995099},
    R = post(State, ?PATH_BIND, Body, <<"intapi-t02-k8">>),
    ?assertEqual(403, maps:get(status, R), {case_id, <<"INT-02-PARAM-008">>, r, R}),
    ?assertEqual(<<"organization_boundary_violation">>, error_code(R)),
    ok.

t02_uid_shadow(State) ->
    %% H_A3 翻成 account_type=3（影子服务号，active_human_fact 排除）→ 422
    %% （classify_target 先于唯一性检查——H_A3 虽已被 EXT_H3 占用仍走 422）
    C = maps:get(conn, State),
    Uid = intbe02_http_support:fixture(h_a3, State),
    {ok, [Before]} =
        elib_pg:query(C, <<"SELECT account_type FROM \"user\" WHERE id = $1">>, [Uid]),
    AT = maps:get(<<"account_type">>, Before),
    {ok, _} =
        elib_pg:query(
            C, <<"UPDATE \"user\" SET account_type = 3 WHERE id = $1">>, [Uid]
        ),
    try
        Body = #{<<"external_user_id">> => <<"intapi-t02-ext-m9">>, <<"user_id">> => Uid},
        R = post(State, ?PATH_BIND, Body, <<"intapi-t02-k9">>),
        ?assertEqual(422, maps:get(status, R), {case_id, <<"INT-02-PARAM-009">>, r, R}),
        ?assertEqual(<<"identity_not_mapped">>, error_code(R))
    after
        {ok, _} =
            elib_pg:query(
                C, <<"UPDATE \"user\" SET account_type = $1 WHERE id = $2">>, [AT, Uid]
            )
    end,
    ok.

t02_rebind_conflict(State) ->
    %% 同 external 换绑他 user → 409 resource_conflict（PARAM-001 已绑 ALICE；
    %% 目标=PRIN_A（未映射 org 成员，避免撞 user_already_mapped 400）
    Uid2 = ?PRIN_A_UID,
    Body = bind_body(<<"intapi-t02-ext-valid">>, Uid2),
    R = post(State, ?PATH_BIND, Body, <<"intapi-t02-k10">>),
    ?assertEqual(409, maps:get(status, R), {case_id, <<"INT-02-PARAM-010">>, r, R}),
    ?assertEqual(<<"resource_conflict">>, error_code(R)),
    ok.

t02_user_already_mapped(State) ->
    %% ALICE 已被 PARAM-001 绑到 ext-valid；换新 ext 再绑 ALICE → 400
    Uid1 = intbe02_http_support:fixture(alice, State),
    Body = bind_body(<<"intapi-t02-ext-other">>, Uid1),
    R = post(State, ?PATH_BIND, Body, <<"intapi-t02-k11">>),
    ?assertEqual(400, maps:get(status, R), {case_id, <<"INT-02-PARAM-011">>, r, R}),
    ?assertEqual(<<"invalid_request">>, error_code(R)),
    ok.

t02_no_idem(State) ->
    Uid2 = intbe02_http_support:fixture(h_a2, State),
    Headers = intbe02_sso_support:sys_headers(State),
    R = intbe02_http_support:http(
        maps:get(port, State),
        <<"PUT">>,
        ?PATH_BIND,
        bind_body(<<"intapi-t02-ext-noidem">>, Uid2),
        Headers
    ),
    ?assertEqual(400, maps:get(status, R), {case_id, <<"INT-02-PARAM-012">>, r, R}),
    ?assertEqual(<<"invalid_request">>, error_code(R)),
    ok.

t02_idem_replay(State) ->
    %% 重放 PARAM-001 的 key+字节同 body（存证原样回放；绑定行仍恰一）
    Ext = <<"intapi-t02-ext-valid">>,
    Uid = intbe02_http_support:fixture(alice, State),
    R1 = post(State, ?PATH_BIND, bind_body(Ext, Uid), <<"intapi-t02-k1">>),
    ?assertEqual(200, maps:get(status, R1), {first_call, R1}),
    Body1 = maps:get(body, R1),
    R2 = post(State, ?PATH_BIND, bind_body(Ext, Uid), <<"intapi-t02-k1">>),
    ?assertEqual(200, maps:get(status, R2), {replay_status, R2}),
    ?assertEqual(Body1, maps:get(body, R2), {replay_body_differs, R1, R2}),
    {ok, Rows} =
        elib_pg:query(
            maps:get(conn, State),
            <<
                "SELECT id FROM enterprise_external_identity"
                " WHERE organization_id = $1 AND integration_system_id = $2"
                "   AND external_user_id = $3"
            >>,
            [
                intbe02_http_support:fixture(org_a, State),
                maps:get(system_id, maps:get(sso, State)),
                Ext
            ]
        ),
    ?assertEqual(1, length(Rows), {replay_should_not_insert, Rows}),
    ok.

t02_idem_conflict(State) ->
    Uid = intbe02_http_support:fixture(alice, State),
    R = post(
        State,
        ?PATH_BIND,
        bind_body(<<"intapi-t02-ext-conflict">>, Uid),
        <<"intapi-t02-k1">>
    ),
    ?assertEqual(409, maps:get(status, R), {case_id, <<"INT-02-IDEM-002">>, r, R}),
    ?assertEqual(<<"idempotency_conflict">>, error_code(R)),
    ok.

%%%===================================================================
%%% Helpers
%%%===================================================================

bind_body(Ext, Uid) ->
    #{
        <<"external_user_id">> => Ext,
        <<"user_id">> => Uid
    }.

get(State, Path) ->
    Headers = maps:merge(
        intbe02_sso_support:sys_headers(State),
        intbe02_http_support:idem(<<"intapi-t01-read">>)
    ),
    intbe02_http_support:http(maps:get(port, State), <<"GET">>, Path, <<>>, Headers).

post(State, Path, Body, IdemKey) ->
    Headers = maps:merge(
        intbe02_sso_support:sys_headers(State),
        intbe02_http_support:idem(IdemKey)
    ),
    intbe02_http_support:http(maps:get(port, State), method_for(Path), Path, Body, Headers).

%% INT-02 冻结表 method=PUT；INT-01 用 POST 探 405。路径即方法语义锚。
method_for(?PATH_BIND) -> <<"PUT">>;
method_for(_) -> <<"POST">>.

error_code(R) ->
    Error = maps:get(<<"error">>, jsone:decode(maps:get(body, R))),
    maps:get(<<"code">>, Error).

json(R) ->
    jsone:decode(maps:get(body, R)).
