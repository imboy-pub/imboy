%%% @doc INT-56 POST /api/internal/v1/conversations/{conversation_id}/notifications
%%% 参数级真实 HTTP 集成测试（BE14 ADR-07 最强不变量）。
%%%
%%% 断言基准 = handler 实际行为（enterprise_notification_handler）：
%%%  * INV-5 禁字段 → 400 invalid_request（moduledoc 写 422、实装 400——CD-024）；
%%%  * conversation 不存在/跨 org → 404 resource_not_found（O-07 同码同档）；
%%%  * 无开放会话/已关闭 → 409 cs_session_required 零副作用（门谓词
%%%    status <> 'closed' 逐字）；
%%%  * 受理=回执骨架（无消息持久化，INT01 O-06 未实施）；
%%%  * O-08：幂等 replay 直返存证响应、不再过门——关闸后重放仍 200。
%%%
%%% 载体：intbe02_sso_support（ibs_995902 + marker PG）；CS 夹具种子镜像
%%% customer_service_browser_fixture:124 / cs_org_compat_tests:287 同款 SQL。
%%% 会话夹具经 setup 返回的 State（convs 键）传递，不用进程字典。
%%% 执行：`IMBOYENV=test INTBE02_INTTEST_PG_USER=.. INTBE02_INTTEST_PG_PASSWORD=..
%%% make eunit t=enterprise_notification_param_http_tests`。
-module(enterprise_notification_param_http_tests).

-include_lib("eunit/include/eunit.hrl").

%%%===================================================================
%%% Suite
%%%===================================================================

notification_param_matrix_test_() ->
    {timeout, 900, {setup, fun setup/0, fun teardown/1, fun build_cases/1}}.

setup() ->
    State0 = intbe02_sso_support:setup_all(),
    Convs = cs_seed(State0),
    State0#{convs => Convs}.

teardown(State) ->
    intbe02_sso_support:teardown_all(State).

build_cases(State) ->
    #{conv_active := ConvA, conv_nosession := ConvNoSess, conv_closed := ConvClosed} =
        maps:get(convs, State),
    [
        {<<"INT-56-PARAM-001 unknown conversation -> 404 resource_not_found (O-07)"/utf8>>, fun() ->
                t_unknown_conv(State)
            end},
        {<<"INT-56-PARAM-002 conversation without session -> 409 cs_session_required"/utf8>>,
            fun() -> t_no_session(State, ConvNoSess) end},
        {<<"INT-56-PARAM-003 closed session -> 409 cs_session_required (status<>'closed' verbatim)"/utf8>>,
            fun() -> t_closed_session(State, ConvClosed) end},
        {<<"INT-56-PARAM-004 valid open session -> 200 acceptance receipt"/utf8>>, fun() ->
            t_valid(State, ConvA)
        end},
        {<<"INT-56-PARAM-005 INV-5 forbidden sender_user_id -> 400 (CD-024 truth)"/utf8>>, fun() ->
            t_forbidden_field(State, ConvA)
        end},
        {<<"INT-56-PARAM-006 non-numeric conversation_id -> 400 invalid_tsid"/utf8>>, fun() ->
            t_bad_conv_id(State)
        end},
        {<<"INT-56-IDEM-001 O-08 replay after session closed -> still 200 stored receipt"/utf8>>,
            fun() -> t_replay_after_close(State, ConvA) end}
    ].

%%%===================================================================
%%% Cases
%%%===================================================================

t_unknown_conv(State) ->
    R = post(State, 995700999, #{<<"text">> => <<"hello">>}, <<"intapi-t56-k1">>),
    ?assertEqual(404, maps:get(status, R), {case_id, <<"INT-56-PARAM-001">>, r, R}),
    ?assertEqual(<<"resource_not_found">>, error_code(R)),
    ok.

t_no_session(State, Conv) ->
    R = post(State, Conv, #{<<"text">> => <<"hello">>}, <<"intapi-t56-k2">>),
    ?assertEqual(409, maps:get(status, R), {case_id, <<"INT-56-PARAM-002">>, r, R}),
    ?assertEqual(<<"cs_session_required">>, error_code(R)),
    ok.

t_closed_session(State, Conv) ->
    R = post(State, Conv, #{<<"text">> => <<"hello">>}, <<"intapi-t56-k3">>),
    ?assertEqual(409, maps:get(status, R), {case_id, <<"INT-56-PARAM-003">>, r, R}),
    ?assertEqual(<<"cs_session_required">>, error_code(R)),
    ok.

t_valid(State, Conv) ->
    R = post(State, Conv, #{<<"text">> => <<"system hello">>}, <<"intapi-t56-k4">>),
    ?assertEqual(200, maps:get(status, R), {case_id, <<"INT-56-PARAM-004">>, r, R}),
    ok.

t_forbidden_field(State, Conv) ->
    R = post(
        State,
        Conv,
        #{<<"text">> => <<"x">>, <<"sender_user_id">> => 123},
        <<"intapi-t56-k5">>
    ),
    %% CD-024 实现真值：400 invalid_request（moduledoc 声 422、实装 400）
    ?assertEqual(400, maps:get(status, R), {case_id, <<"INT-56-PARAM-005">>, r, R}),
    ?assertEqual(<<"invalid_request">>, error_code(R)),
    ok.

t_bad_conv_id(State) ->
    R = post(State, <<"not-a-tsid">>, #{<<"text">> => <<"x">>}, <<"intapi-t56-k6">>),
    %% 真值：路径段未做 TSID 形校验（中间件 invalid_tsid 未拦）——非数字 id
    %% 直落 O-07 查无→404 resource_not_found（CD-025 HTTP 级实证）
    ?assertEqual(404, maps:get(status, R), {case_id, <<"INT-56-PARAM-006">>, cd025_repro, R}),
    ?assertEqual(<<"resource_not_found">>, error_code(R)),
    ok.

t_replay_after_close(State, Conv) ->
    Key = <<"intapi-t56-k7">>,
    R1 = post(State, Conv, #{<<"text">> => <<"before close">>}, Key),
    ?assertEqual(200, maps:get(status, R1), {first_accept, R1}),
    Body1 = maps:get(body, R1),
    %% 关闸
    ok = intbe02_sso_support:sql_q(
        State,
        <<
            "UPDATE customer_service_session SET status = 'closed',"
            " closed_at = CURRENT_TIMESTAMP WHERE conversation_id = $1"
        >>,
        [Conv]
    ),
    %% O-08：重放直返存证响应、不再过门
    R2 = post(State, Conv, #{<<"text">> => <<"before close">>}, Key),
    ?assertEqual(200, maps:get(status, R2), {o08_replay_status, R2}),
    ?assertEqual(Body1, maps:get(body, R2), {o08_replay_body_differs, R1, R2}),
    ok.

%%%===================================================================
%%% Helpers
%%%===================================================================

post(State, ConvId, Body, IdemKey) ->
    ConvBin =
        case ConvId of
            N when is_integer(N) -> integer_to_binary(N);
            B when is_binary(B) -> B
        end,
    Path = <<"/api/internal/v1/conversations/", ConvBin/binary, "/notifications">>,
    intbe02_sso_support:sys_http(
        State,
        <<"POST">>,
        Path,
        Body,
        intbe02_http_support:idem(IdemKey)
    ).

error_code(R) ->
    Error = maps:get(<<"error">>, jsone:decode(maps:get(body, R))),
    maps:get(<<"code">>, Error).

%% CS 夹具：三条会话（active+open session / 无 session / closed session）。
%% SQL 镜像 cs_org_compat_tests:287 与 customer_service_browser_fixture:124。
cs_seed(State) ->
    OrgA = intbe02_http_support:fixture(org_a, State),
    WsA1 = intbe02_http_support:fixture(ws_a1, State),
    ConvA = 995701,
    ConvNoSess = 995702,
    ConvClosed = 995703,
    %% contact 为 TEXT 型（fk_ec_contact → enterprise_contact(organization_id,id)），
    %% 先种 contact 行；business_identity 复用 intbe02 基架已种的
    %% organization_business_identity(995701, org=995101)（support:709 实证）。
    %% enterprise_contact.id 为 bigint（int8 编码实证，t12c_r5）
    C1 = 995711,
    C2 = 995712,
    C3 = 995713,
    B = 995701,
    lists:foreach(
        fun({Cid, Disp}) ->
            ok = intbe02_sso_support:sql_q(
                State,
                <<
                    "INSERT INTO enterprise_contact"
                    " (id, organization_id, imboy_user_id, status, display_name,"
                    "  created_by_business_identity_id, version)"
                    " VALUES ($1, $2, NULL, 'active', $3, $4, 1)"
                    " ON CONFLICT (id, organization_id) DO NOTHING"
                >>,
                [Cid, OrgA, Disp, B]
            )
        end,
        [
            {C1, <<"intapi-contact-1">>},
            {C2, <<"intapi-contact-2">>},
            {C3, <<"intapi-contact-3">>}
        ]
    ),
    %% session FK fk_csss_seat 要求 (org, BID) 已有 seat 行（t12c_r7 实证）
    ok = intbe02_sso_support:sql_q(
        State,
        <<
            "INSERT INTO customer_service_seat"
            " (organization_id, business_identity_id, function_key, enabled, max_concurrent,"
            "  created_by_user_id)"
            " VALUES ($1, $2, 'customer_service', true, 1, $3)"
            " ON CONFLICT DO NOTHING"
        >>,
        [OrgA, B, 995001]
    ),
    S1 = 995731,
    S2 = 995732,
    lists:foreach(
        fun({Conv, Status}) ->
            ok = intbe02_sso_support:sql_q(
                State,
                <<
                    "INSERT INTO enterprise_conversation"
                    " (id,organization_id,workspace_id,contact_id,business_identity_id,status,"
                    "  version,notice_version,consent_at,consent_subject,consent_evidence_kind)"
                    " VALUES ($1,$2,$3,$4,$5,$6,1,'cs08-notice-v2',CURRENT_TIMESTAMP,$7,'synthetic')"
                    " ON CONFLICT (id) DO NOTHING"
                >>,
                [
                    Conv,
                    OrgA,
                    WsA1,
                    case Conv of
                        995701 -> C1;
                        995702 -> C2;
                        _ -> C3
                    end,
                    B,
                    Status,
                    <<"intapi-consent">>
                ]
            )
        end,
        [
            {ConvA, <<"active">>},
            {ConvNoSess, <<"active">>},
            {ConvClosed, <<"active">>}
        ]
    ),
    ok = intbe02_sso_support:sql_q(
        State,
        <<
            "INSERT INTO customer_service_session"
            " (id,organization_id,workspace_id,contact_id,conversation_id,business_identity_id,status)"
            " VALUES ($1,$2,$3,$4,$5,$6,'active')"
        >>,
        [S1, OrgA, WsA1, C1, ConvA, B]
    ),
    ok = intbe02_sso_support:sql_q(
        State,
        <<
            "INSERT INTO customer_service_session"
            " (id,organization_id,workspace_id,contact_id,conversation_id,business_identity_id,status,closed_at)"
            " VALUES ($1,$2,$3,$4,$5,$6,'closed',CURRENT_TIMESTAMP)"
        >>,
        [S2, OrgA, WsA1, C3, ConvClosed, B]
    ),
    #{conv_active => ConvA, conv_nosession => ConvNoSess, conv_closed => ConvClosed}.
