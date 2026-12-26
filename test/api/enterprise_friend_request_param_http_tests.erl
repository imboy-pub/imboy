%%% @doc INT-11 POST /api/internal/v1/friend-requests 参数级真实 HTTP 集成测试
%%% （P04b：App 域参数负例第二卡；A1-d 缺口 INT-11 参数/幂等 0）。
%%%
%%% 断言基准 = handler/logic 实际行为（enterprise_friend_request_handler
%%% + enterprise_friend_request_logic + _repo）：
%%%  * 三键白名单（sender_user_id/target_user_id/greeting），未知键静默丢弃；
%%%  * 校验序 sender→target→self→greeting，全部 → 400 invalid_request；
%%%  * 未映射精确指侧（sender_not_mapped/target_not_mapped）但 stable 码同一
%%%    identity_not_mapped（422，GI-31-PARAM-020 同款真值）；
%%%  * 门序 blocked > friends > already_requested → 400 invalid_request；
%%%  * 成功=200 pending 骨架 + user_friend(status=0) 行 + 审计
%%%    friend_request.created（resource_id=null，detail 带 ext 对）同事务；
%%%  * 幂等 required：缺键 400（INT-54-PARAM-003 同款）；同 key 异 body
%%%    409 idempotency_conflict；同 key 同 body 重放=存证响应原样回放
%%%    （handler replay_json_body）且不再新增 user_friend 行。
%%%
%%% R08（IMBOY_Internal_API_ROOT）：R04 应用凭证域退役后全链走 ibs_ 系统腿
%%% ——setup 换 intbe02_sso_support:setup_all/0（系统 995901 绑定 org_a），
%%% 请求头换 sys_headers/1；源内映射 ext_h1→PRIN_A(995014)、ext_h2→H_A2、
%%% ext_h3→H_A3。
%%% 载体：intbe02_sso_support + marker PG。执行：`IMBOYENV=test
%%% EUNIT_CONFIG=config/sys.intapi-test.config
%%% make eunit t=enterprise_friend_request_param_http_tests`。
-module(enterprise_friend_request_param_http_tests).

-include_lib("eunit/include/eunit.hrl").

-define(PATH, <<"/api/internal/v1/friend-requests">>).

%%%===================================================================
%%% Suite
%%%===================================================================

friend_request_param_matrix_test_() ->
    {timeout, 900, {setup, fun setup/0, fun teardown/1, fun build_cases/1}}.

setup() ->
    intbe02_sso_support:setup_all().

teardown(State) ->
    intbe02_sso_support:teardown_all(State).

build_cases(State) ->
    ok = intbe02_http_support:cover(<<"INT-11">>, State),
    [
        %% ---- 正例 + 副作用（方向 ext_h1 -> ext_h2，本套件独占）----
        {<<"INT-11-PARAM-001 valid request -> 200 pending + user_friend row + audit">>, fun() ->
            t_valid(State)
        end},

        %% ---- MISSING / NULL / WRONG_TYPE（校验序 sender→target→self→greeting）----
        {<<"INT-11-PARAM-002 missing sender_user_id -> 400 invalid_request">>, fun() ->
            t_missing(State, <<"sender_user_id">>)
        end},
        {<<"INT-11-PARAM-003 missing target_user_id -> 400 invalid_request">>, fun() ->
            t_missing(State, <<"target_user_id">>)
        end},
        {<<"INT-11-PARAM-004 null sender_user_id -> 400 invalid_request">>, fun() ->
            t_null(State, <<"sender_user_id">>)
        end},
        {<<"INT-11-PARAM-005 sender == target (self_request) -> 400 invalid_request">>, fun() ->
            t_self_request(State)
        end},

        %% ---- 边界：greeting ≤500B、external id ≤256B ----
        {<<"INT-11-PARAM-006 greeting 501B (ABOVE_MAX) -> 400 invalid_request">>, fun() ->
            t_greeting_too_long(State)
        end},
        {<<"INT-11-PARAM-007 greeting non-binary (int) -> 400 invalid_request">>, fun() ->
            t_greeting_wrong_type(State)
        end},
        {<<"INT-11-PARAM-008 sender 257B (ABOVE_MAX) -> 400 invalid_request">>, fun() ->
            t_sender_too_long(State)
        end},

        %% ---- 未映射（stable 码同一 identity_not_mapped，422）----
        {<<"INT-11-PARAM-009 sender unmapped -> 422 identity_not_mapped">>, fun() ->
            t_sender_unmapped(State)
        end},
        {<<"INT-11-PARAM-010 target unmapped -> 422 identity_not_mapped">>, fun() ->
            t_target_unmapped(State)
        end},

        %% ---- 门序（already_requested）----
        {<<"INT-11-PARAM-011 repeat same direction (already_requested) -> 400, no new row">>,
            fun() -> t_already_requested(State) end},

        %% ---- 白名单 ----
        {<<"INT-11-PARAM-012 unknown field ignored -> 200 pending">>, fun() ->
            t_unknown_field(State)
        end},

        %% ---- 幂等头 ----
        {<<"INT-11-PARAM-013 missing Idempotency-Key (required) -> 400 invalid_request">>, fun() ->
            t_no_idem(State)
        end},
        {<<"INT-11-IDEM-001 same key same body replay -> stored response, no second row">>, fun() ->
                t_idem_replay(State)
            end},
        {<<"INT-11-IDEM-002 same key different body -> 409 idempotency_conflict">>, fun() ->
            t_idem_conflict(State)
        end}
    ].

%%%===================================================================
%%% Cases
%%%===================================================================

t_valid(State) ->
    Sender = intbe02_http_support:fixture(ext_h1, State),
    Target = intbe02_http_support:fixture(ext_h2, State),
    R = post(State, valid_body(Sender, Target), <<"intapi-t11-k1">>),
    ?assertEqual(200, maps:get(status, R), {case_id, <<"INT-11-PARAM-001">>, r, R}),
    Json = json(R),
    ?assertEqual(<<"pending">>, maps:get(<<"request_status">>, Json)),
    ?assertEqual(Sender, maps:get(<<"sender_user_id">>, Json)),
    ?assertEqual(Target, maps:get(<<"target_user_id">>, Json)),
    %% DB：pending 行恰一（status=0，方向 from=PRIN_A(ext_h1 本源映射) -> to=H_A2）
    FromUid = intbe02_http_support:fixture(prin_a, State),
    ToUid = intbe02_http_support:fixture(h_a2, State),
    {ok, Rows} =
        elib_pg:query(
            maps:get(conn, State),
            <<
                "SELECT id FROM user_friend"
                " WHERE from_user_id = $1 AND to_user_id = $2 AND status = 0"
            >>,
            [FromUid, ToUid]
        ),
    ?assertEqual(1, length(Rows), {pending_rows, Rows}),
    %% DB：审计行（REQUIRED_AUDIT 同事务；resource_id=null，detail 带 ext 对）
    {ok, [AuditRow]} =
        elib_pg:query(
            maps:get(conn, State),
            <<
                "SELECT resource_type, resource_id, actor_role FROM enterprise_audit_event"
                " WHERE action = 'friend_request.created'"
                "   AND detail->>'sender_user_id' = $1"
                "   AND detail->>'target_user_id' = $2"
            >>,
            [Sender, Target]
        ),
    ?assertEqual(<<"friend_request">>, maps:get(<<"resource_type">>, AuditRow)),
    ?assertEqual(null, maps:get(<<"resource_id">>, AuditRow)),
    %% R08：审计来源 = 集成系统（真实主体），非应用
    ?assertEqual(
        <<"enterprise_integration_system">>, maps:get(<<"actor_role">>, AuditRow)
    ),
    ok.

t_missing(State, Key) ->
    Sender = intbe02_http_support:fixture(ext_h1, State),
    Target = intbe02_http_support:fixture(ext_h2, State),
    R = post(State, maps:remove(Key, valid_body(Sender, Target)), <<"intapi-t11-k2">>),
    ?assertEqual(400, maps:get(status, R), {case_id, <<"INT-11-PARAM-002">>, key, Key, r, R}),
    ?assertEqual(<<"invalid_request">>, error_code(R)),
    ok.

t_null(State, Key) ->
    Sender = intbe02_http_support:fixture(ext_h1, State),
    Target = intbe02_http_support:fixture(ext_h2, State),
    R = post(
        State,
        (valid_body(Sender, Target))#{Key => null},
        <<"intapi-t11-k3">>
    ),
    ?assertEqual(400, maps:get(status, R), {case_id, <<"INT-11-PARAM-004">>, r, R}),
    ?assertEqual(<<"invalid_request">>, error_code(R)),
    ok.

t_self_request(State) ->
    Sender = intbe02_http_support:fixture(ext_h1, State),
    R = post(
        State,
        #{
            <<"sender_user_id">> => Sender,
            <<"target_user_id">> => Sender
        },
        <<"intapi-t11-k4">>
    ),
    ?assertEqual(400, maps:get(status, R), {case_id, <<"INT-11-PARAM-005">>, r, R}),
    ?assertEqual(<<"invalid_request">>, error_code(R)),
    ok.

t_greeting_too_long(State) ->
    Sender = intbe02_http_support:fixture(ext_h3, State),
    Target = intbe02_http_support:fixture(ext_h2, State),
    R = post(
        State,
        (valid_body(Sender, Target))#{<<"greeting">> => binary:copy(<<"g">>, 501)},
        <<"intapi-t11-k5">>
    ),
    ?assertEqual(400, maps:get(status, R), {case_id, <<"INT-11-PARAM-006">>, r, R}),
    ?assertEqual(<<"invalid_request">>, error_code(R)),
    ok.

t_greeting_wrong_type(State) ->
    Sender = intbe02_http_support:fixture(ext_h3, State),
    Target = intbe02_http_support:fixture(ext_h2, State),
    R = post(
        State,
        (valid_body(Sender, Target))#{<<"greeting">> => 123},
        <<"intapi-t11-k6">>
    ),
    ?assertEqual(400, maps:get(status, R), {case_id, <<"INT-11-PARAM-007">>, r, R}),
    ?assertEqual(<<"invalid_request">>, error_code(R)),
    ok.

t_sender_too_long(State) ->
    R = post(
        State,
        #{
            <<"sender_user_id">> => binary:copy(<<"s">>, 257),
            <<"target_user_id">> => intbe02_http_support:fixture(ext_h2, State)
        },
        <<"intapi-t11-k7">>
    ),
    ?assertEqual(400, maps:get(status, R), {case_id, <<"INT-11-PARAM-008">>, r, R}),
    ?assertEqual(<<"invalid_request">>, error_code(R)),
    ok.

t_sender_unmapped(State) ->
    R = post(
        State,
        #{
            <<"sender_user_id">> => <<"nobody-mapped-sender">>,
            <<"target_user_id">> => intbe02_http_support:fixture(ext_h2, State)
        },
        <<"intapi-t11-k8">>
    ),
    ?assertEqual(422, maps:get(status, R), {case_id, <<"INT-11-PARAM-009">>, r, R}),
    ?assertEqual(<<"identity_not_mapped">>, error_code(R)),
    ok.

t_target_unmapped(State) ->
    R = post(
        State,
        #{
            <<"sender_user_id">> => intbe02_http_support:fixture(ext_h1, State),
            <<"target_user_id">> => <<"nobody-mapped-target">>
        },
        <<"intapi-t11-k9">>
    ),
    ?assertEqual(422, maps:get(status, R), {case_id, <<"INT-11-PARAM-010">>, r, R}),
    ?assertEqual(<<"identity_not_mapped">>, error_code(R)),
    ok.

t_already_requested(State) ->
    %% PARAM-001 已建 ext_h1 -> ext_h2 pending；同方向重复申请（新幂等键）
    %% 门序 already_requested → 400，且不新增行。
    Sender = intbe02_http_support:fixture(ext_h1, State),
    Target = intbe02_http_support:fixture(ext_h2, State),
    R = post(State, valid_body(Sender, Target), <<"intapi-t11-k10">>),
    ?assertEqual(400, maps:get(status, R), {case_id, <<"INT-11-PARAM-011">>, r, R}),
    ?assertEqual(<<"invalid_request">>, error_code(R)),
    FromUid = intbe02_http_support:fixture(prin_a, State),
    ToUid = intbe02_http_support:fixture(h_a2, State),
    {ok, Rows} =
        elib_pg:query(
            maps:get(conn, State),
            <<
                "SELECT id FROM user_friend"
                " WHERE from_user_id = $1 AND to_user_id = $2 AND status = 0"
            >>,
            [FromUid, ToUid]
        ),
    ?assertEqual(1, length(Rows), {repeat_should_not_insert, Rows}),
    ok.

t_unknown_field(State) ->
    %% handler :195-210 三键白名单，未知键静默丢弃（不构成拒绝）
    Sender = intbe02_http_support:fixture(ext_h3, State),
    Target = intbe02_http_support:fixture(ext_h2, State),
    Body = (valid_body(Sender, Target))#{<<"priority">> => <<"urgent">>},
    R = post(State, Body, <<"intapi-t11-k11">>),
    ?assertEqual(200, maps:get(status, R), {case_id, <<"INT-11-PARAM-012">>, r, R}),
    ?assertEqual(<<"pending">>, maps:get(<<"request_status">>, json(R))),
    ok.

t_no_idem(State) ->
    Port = maps:get(port, State),
    R = intbe02_http_support:http(
        Port,
        <<"POST">>,
        ?PATH,
        valid_body(
            intbe02_http_support:fixture(ext_h1, State),
            intbe02_http_support:fixture(ext_h2, State)
        ),
        intbe02_sso_support:sys_headers(State)
    ),
    ?assertEqual(400, maps:get(status, R), {case_id, <<"INT-11-PARAM-013">>, r, R}),
    ?assertEqual(<<"invalid_request">>, error_code(R)),
    ok.

t_idem_replay(State) ->
    %% 重放 PARAM-012 的 k11（同 key 且字节同 body，含被白名单丢弃的
    %% priority 字段——幂等 digest 按原始 body 计）。断言存证响应原样回放
    %% 且 user_friend 不新增行。
    Sender = intbe02_http_support:fixture(ext_h3, State),
    Target = intbe02_http_support:fixture(ext_h2, State),
    Key = <<"intapi-t11-k11">>,
    R1 = post(State, replay_body(Sender, Target), Key),
    ?assertEqual(200, maps:get(status, R1), {first_call, R1}),
    Body1 = maps:get(body, R1),
    R2 = post(State, replay_body(Sender, Target), Key),
    ?assertEqual(200, maps:get(status, R2), {replay_status, R2}),
    ?assertEqual(Body1, maps:get(body, R2), {replay_body_differs, R1, R2}),
    FromUid = intbe02_http_support:fixture(h_a3, State),
    ToUid = intbe02_http_support:fixture(h_a2, State),
    {ok, Rows} =
        elib_pg:query(
            maps:get(conn, State),
            <<
                "SELECT id FROM user_friend"
                " WHERE from_user_id = $1 AND to_user_id = $2 AND status = 0"
            >>,
            [FromUid, ToUid]
        ),
    ?assertEqual(1, length(Rows), {replay_should_not_insert, Rows}),
    ok.

t_idem_conflict(State) ->
    %% 同 key 异 body → 409 idempotency_conflict（INT-51-IDEM-002 同款真值）
    Sender = intbe02_http_support:fixture(ext_h1, State),
    Target = intbe02_http_support:fixture(ext_h2, State),
    R = post(
        State,
        (valid_body(Sender, Target))#{<<"greeting">> => <<"different">>},
        <<"intapi-t11-k1">>
    ),
    ?assertEqual(409, maps:get(status, R), {case_id, <<"INT-11-IDEM-002">>, r, R}),
    ?assertEqual(<<"idempotency_conflict">>, error_code(R)),
    ok.

%%%===================================================================
%%% Helpers
%%%===================================================================

valid_body(Sender, Target) ->
    #{
        <<"sender_user_id">> => Sender,
        <<"target_user_id">> => Target,
        <<"greeting">> => <<"hello from intapi suite">>
    }.

replay_body(Sender, Target) ->
    %% 与 t_unknown_field 的请求字节一致（含白名单外键）
    (valid_body(Sender, Target))#{<<"priority">> => <<"urgent">>}.

post(State, Body, IdemKey) ->
    intbe02_sso_support:sys_http(
        State, <<"POST">>, ?PATH, Body, intbe02_http_support:idem(IdemKey)
    ).

error_code(R) ->
    Error = maps:get(<<"error">>, jsone:decode(maps:get(body, R))),
    maps:get(<<"code">>, Error).

json(R) ->
    jsone:decode(maps:get(body, R)).
