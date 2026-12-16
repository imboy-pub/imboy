%%% @doc P04i：INT-14 POST /oa/sso/exchange 参数级真实 HTTP 集成测试
%%% （T-07 收尾卡；single_use_code 特殊幂等语义；A1-d 缺口本 op 参数矩阵 0）。
%%%
%%% 断言基准 = handler/logic 实际行为（enterprise_oa_sso_exchange_handler
%%% + enterprise_oa_sso_logic）：
%%%  * 语法三键：code（oa_sso_ 前缀 8..128 [A-Za-z0-9_-]）/redirect_uri
%%%    （https:// >8 ≤2048 禁 #）/nonce（16..128）非法 → 400 invalid_request；
%%%  * Idempotency-Key **不要求**（single_use 豁免 Idempotency-Key gate）——
%%%    全套件无幂等键头即为该语义的持续实证；
%%%  * binding 四元组（expired/consumed/application_id/redirect_uri/nonce
%%%    digest）任一失败 + 未知 code → 404 resource_not_found（NEG-01
%%%    不透明拒绝）；
%%%  * 正例 E2E：seed 合法行（issue_tx 直种，未来过期）→ 200 **裸 JSON
%%%    五字段**（organization_id/application_id/user_id/external_user_id/
%%%    consumed_at——成功无信封形态差异）+ consumed_at 落库 + 审计
%%%    oa.sso.exchanged 同事务；
%%%  * 重放已消费 code → 404（NEG-03：拒绝而非回放响应）且**零新审计行**。
%%%
%%% 夹具：H_A1↔EXT_H1 已映射（resolve_identity 需）；code 行经导出的
%%% enterprise_oa_sso_code_repo:issue_tx/8 直种（digest=sha256 hex 小写，
%%% ExpiresAt=elib_dt 二进制 RFC3339）。
%%% 执行：`IMBOYENV=test INTBE02_INTTEST_PG_USER=.. INTBE02_INTTEST_PG_PASSWORD=..
%%% make eunit t=enterprise_oa_sso_exchange_param_http_tests`。
-module(enterprise_oa_sso_exchange_param_http_tests).

-include_lib("eunit/include/eunit.hrl").

-define(PATH, <<"/api/internal/v1/oa/sso/exchange">>).
-define(REDIRECT, <<"https://oa.customer.example.com/cb">>).
-define(NONCE, <<"intapinonce0000000000000001">>).

%%%===================================================================
%%% Suite
%%%===================================================================

oa_sso_exchange_param_matrix_test_() ->
    {timeout, 900, {setup, fun setup/0, fun teardown/1, fun build_cases/1}}.

setup() ->
    %% R07 腿迁移（IMBOY_Internal_API_ROOT）：App 凭证腿已删 → sso 系统腿
    %%（R05 家族语义：ibs_ exchange 不按调用方 App 过滤，票据行 application
    %% 即权威——code 种子保持 App 归属，响应 application_id 断言不变）
    intbe02_sso_support:setup_all().

teardown(State) ->
    intbe02_http_support:teardown_all(State).

build_cases(State) ->
    ok = intbe02_http_support:cover(<<"INT-14">>, State),
    [
        %% ---- 正例 + single_use 语义 ----
        {<<"INT-14-PARAM-001 E2E seeded code -> 200 bare payload + consumed + audit">>, fun() ->
            t14_valid(State)
        end},
        {<<"INT-14-IDEM-001 replay consumed code -> 404 (NEG-03, no replay response)">>, fun() ->
            t14_replay(State)
        end},

        %% ---- 语法三键 ----
        {<<"INT-14-PARAM-002 missing code -> 400 invalid_request">>, fun() ->
            t14_missing(State, <<"code">>)
        end},
        {<<"INT-14-PARAM-003 missing redirect_uri -> 400 invalid_request">>, fun() ->
            t14_missing(State, <<"redirect_uri">>)
        end},
        {<<"INT-14-PARAM-004 missing nonce -> 400 invalid_request">>, fun() ->
            t14_missing(State, <<"nonce">>)
        end},
        {<<"INT-14-PARAM-005 code bad prefix -> 400 invalid_request">>, fun() ->
            t14_bad_prefix(State)
        end},
        {<<"INT-14-PARAM-006 code 7B (BELOW_MIN 8) -> 400 invalid_request">>, fun() ->
            t14_short_code(State)
        end},
        {<<"INT-14-PARAM-007 redirect http:// -> 400 invalid_request">>, fun() ->
            t14_http_redirect(State)
        end},
        {<<"INT-14-PARAM-008 redirect with fragment -> 400 invalid_request">>, fun() ->
            t14_fragment_redirect(State)
        end},
        {<<"INT-14-PARAM-009 nonce 15B (BELOW_MIN 16) -> 400 invalid_request">>, fun() ->
            t14_short_nonce(State)
        end},

        %% ---- binding / 状态门（no-oracle 404）----
        {<<"INT-14-PARAM-010 unknown code (valid format) -> 404 resource_not_found">>, fun() ->
            t14_unknown(State)
        end},
        {<<"INT-14-PARAM-011 redirect binding mismatch -> 404 resource_not_found">>, fun() ->
            t14_redirect_mismatch(State)
        end},
        {<<"INT-14-PARAM-012 expired code -> 404 resource_not_found">>, fun() ->
            t14_expired(State)
        end}
    ].

%%%===================================================================
%%% Cases
%%%===================================================================

t14_valid(State) ->
    Code = seed_code(State, normal),
    R = exchange(State, body(Code, ?REDIRECT, ?NONCE)),
    Status = maps:get(status, R),
    case Status of
        200 ->
            ok;
        Other ->
            io:format(user, "~nT14DBG valid status=~p body=~p~n", [
                Other, maps:get(body, R)
            ])
    end,
    ?assertEqual(200, Status, {case_id, <<"INT-14-PARAM-001">>, r, R}),
    Json = json(R),
    %% 成功=裸五字段 payload（无 error 信封）
    ?assertEqual(false, maps:is_key(<<"error">>, Json), {envelope_on_success, Json}),
    lists:foreach(
        fun(Key) ->
            ?assert(maps:is_key(Key, Json), {payload_field_missing, Key, Json})
        end,
        [
            <<"organization_id">>,
            <<"application_id">>,
            <<"user_id">>,
            <<"external_user_id">>,
            <<"consumed_at">>
        ]
    ),
    ?assertEqual(
        intbe02_http_support:fixture(org_a, State),
        maps:get(<<"organization_id">>, Json)
    ),
    ?assertEqual(maps:get(app_a, State), maps:get(<<"application_id">>, Json)),
    ?assertEqual(intbe02_http_support:fixture(h_a1, State), maps:get(<<"user_id">>, Json)),
    %% DB：consumed_at 落库 + 审计同事务
    CodeDigest = enterprise_oa_sso_code_repo:digest_hex(Code),
    {ok, [Row]} =
        elib_pg:query(
            maps:get(conn, State),
            <<"SELECT consumed_at FROM enterprise_oa_sso_code WHERE code_digest = $1">>,
            [CodeDigest]
        ),
    ?assertEqual(false, maps:get(<<"consumed_at">>, Row) =:= null, {not_consumed, Row}),
    {ok, [_]} =
        elib_pg:query(
            maps:get(conn, State),
            <<"SELECT id FROM enterprise_audit_event WHERE action = 'oa.sso.exchanged'">>,
            []
        ),
    ok.

t14_replay(State) ->
    %% 重放已消费 code（本例自种自消费）→ 404（拒绝而非回放）+ 零新审计
    Code = seed_code(State, normal),
    R1 = exchange(State, body(Code, ?REDIRECT, ?NONCE)),
    ?assertEqual(200, maps:get(status, R1), {first_call, R1}),
    {ok, AuditBefore} =
        elib_pg:query(
            maps:get(conn, State),
            <<"SELECT id FROM enterprise_audit_event WHERE action = 'oa.sso.exchanged'">>,
            []
        ),
    R2 = exchange(State, body(Code, ?REDIRECT, ?NONCE)),
    ?assertEqual(404, maps:get(status, R2), {case_id, <<"INT-14-IDEM-001">>, r, R2}),
    ?assertEqual(<<"resource_not_found">>, error_code(R2)),
    {ok, AuditAfter} =
        elib_pg:query(
            maps:get(conn, State),
            <<"SELECT id FROM enterprise_audit_event WHERE action = 'oa.sso.exchanged'">>,
            []
        ),
    ?assertEqual(length(AuditBefore), length(AuditAfter), {replay_added_audit, AuditAfter}),
    ok.

t14_missing(State, Key) ->
    Body = maps:remove(Key, body(<<"oa_sso_intapi_missing">>, ?REDIRECT, ?NONCE)),
    R = exchange(State, Body),
    ?assertEqual(400, maps:get(status, R), {case_id, <<"INT-14-PARAM-002">>, key, Key, r, R}),
    ?assertEqual(<<"invalid_request">>, error_code(R)),
    ok.

t14_bad_prefix(State) ->
    R = exchange(State, body(<<"xxx_intapi_badprefix">>, ?REDIRECT, ?NONCE)),
    ?assertEqual(400, maps:get(status, R), {case_id, <<"INT-14-PARAM-005">>, r, R}),
    ?assertEqual(<<"invalid_request">>, error_code(R)),
    ok.

t14_short_code(State) ->
    R = exchange(State, body(<<"oa_sso">>, ?REDIRECT, ?NONCE)),
    ?assertEqual(400, maps:get(status, R), {case_id, <<"INT-14-PARAM-006">>, r, R}),
    ?assertEqual(<<"invalid_request">>, error_code(R)),
    ok.

t14_http_redirect(State) ->
    R = exchange(
        State,
        body(<<"oa_sso_intapi_httpred">>, <<"http://oa.customer.example.com/cb">>, ?NONCE)
    ),
    ?assertEqual(400, maps:get(status, R), {case_id, <<"INT-14-PARAM-007">>, r, R}),
    ?assertEqual(<<"invalid_request">>, error_code(R)),
    ok.

t14_fragment_redirect(State) ->
    R = exchange(
        State,
        body(
            <<"oa_sso_intapi_fragred">>,
            <<"https://oa.customer.example.com/cb#frag">>,
            ?NONCE
        )
    ),
    ?assertEqual(400, maps:get(status, R), {case_id, <<"INT-14-PARAM-008">>, r, R}),
    ?assertEqual(<<"invalid_request">>, error_code(R)),
    ok.

t14_short_nonce(State) ->
    R = exchange(State, body(<<"oa_sso_intapi_shortnc">>, ?REDIRECT, <<"shortnonce">>)),
    ?assertEqual(400, maps:get(status, R), {case_id, <<"INT-14-PARAM-009">>, r, R}),
    ?assertEqual(<<"invalid_request">>, error_code(R)),
    ok.

t14_unknown(State) ->
    R = exchange(State, body(<<"oa_sso_intapi_unknown">>, ?REDIRECT, ?NONCE)),
    ?assertEqual(404, maps:get(status, R), {case_id, <<"INT-14-PARAM-010">>, r, R}),
    ?assertEqual(<<"resource_not_found">>, error_code(R)),
    ok.

t14_redirect_mismatch(State) ->
    %% seeded 行绑定 ?REDIRECT；换 redirect → 四元组失败 → 404（不泄露）
    Code = seed_code(State, normal),
    R = exchange(State, body(Code, <<"https://oa.customer.example.com/other">>, ?NONCE)),
    ?assertEqual(404, maps:get(status, R), {case_id, <<"INT-14-PARAM-011">>, r, R}),
    ?assertEqual(<<"resource_not_found">>, error_code(R)),
    ok.

t14_expired(State) ->
    Code = seed_code(State, expired),
    R = exchange(State, body(Code, ?REDIRECT, ?NONCE)),
    ?assertEqual(404, maps:get(status, R), {case_id, <<"INT-14-PARAM-012">>, r, R}),
    ?assertEqual(<<"resource_not_found">>, error_code(R)),
    ok.

%%%===================================================================
%%% Helpers
%%%===================================================================

body(Code, Redirect, Nonce) ->
    #{
        <<"code">> => Code,
        <<"redirect_uri">> => Redirect,
        <<"nonce">> => Nonce
    }.

exchange(State, Body) ->
    Headers = intbe02_sso_support:sys_headers(State),
    intbe02_http_support:http(maps:get(port, State), <<"POST">>, ?PATH, Body, Headers).

%% 种子 code 行：Mode=normal（未来过期）/expired（已过期）。明文 code 返回。
%% 直种走导出的 issue_tx/8（ExpiresAt=elib_dt 二进制；digest=sha256 小写 hex）。
seed_code(State, Mode) ->
    Code = <<"oa_sso_intapi_", (integer_to_binary(erlang:unique_integer([positive])))/binary>>,
    OrgA = intbe02_http_support:fixture(org_a, State),
    AppA = maps:get(app_a, State),
    Uid = intbe02_http_support:fixture(h_a1, State),
    ExpiresAt =
        case Mode of
            normal -> elib_dt:add(elib_dt:now(), {3600, second});
            expired -> elib_dt:add(elib_dt:now(), {-3600, second})
        end,
    {ok, _} =
        enterprise_oa_sso_code_repo:issue_tx(
            maps:get(conn, State),
            OrgA,
            AppA,
            Uid,
            enterprise_oa_sso_code_repo:digest_hex(Code),
            ?REDIRECT,
            enterprise_oa_sso_code_repo:digest_hex(?NONCE),
            ExpiresAt
        ),
    Code.

error_code(R) ->
    Error = maps:get(<<"error">>, jsone:decode(maps:get(body, R))),
    maps:get(<<"code">>, Error).

json(R) ->
    jsone:decode(maps:get(body, R)).
