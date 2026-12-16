%%% @doc INT-66/67 公告逐目标受理与结果查询 参数级真实 HTTP 集成测试
%%% （R08 补齐：INT-66 POST /api/internal/v1/announcements/{announcement_id}
%%% + INT-67 GET 同路径）。
%%%
%%% 断言基准 = enterprise_announcement_delivery（ibs_ 系统腿）：
%%%  * INT-66（幂等 required）：合法组织目标 → 200 targets[0] state=succeeded
%%%    + message_id + DB delivery 行 + 组织公告业务行 + 审计
%%%    announcement.delivery.decided；缺 title/body/url/targets、空 targets、
%%%    >50 targets、重复 target、未知 type、target 多余键、target id 非正、
%%%    顶层多余键（application_id）、非法 announcement_id、title>200/
%%%    body>2000/url>2048、畸形 JSON、缺 Idempotency-Key → 400
%%%    invalid_request；无目标 grant → HTTP 200 但 targets[0] failed
%%%    organization_boundary_violation 且零业务落库；跨组织 organization
%%%    目标 → failed boundary 零落库；同 announcement+target 同内容重放 →
%%%    同 message_id 零新行；同 announcement+target 异内容 → state=conflict
%%%    failure_code=idempotency_conflict；同内容异 announcement → 新 message_id；
%%%  * INT-67（幂等 not_required）：投递后 GET → 200 targets 含 state/
%%%    message_id；未知 announcement → 404；非法 announcement_id → 400；
%%%    他系统不可见本源结果 → 404；pending-only 结果不可见 → 404；
%%%    未绑定组织头 → 403 organization_boundary_violation。
%%%
%%% 载体：intbe02_http_support 全链 + enterprise_announcement_group_http_pg_tests
%%% source/3 构造两个本源系统（当前/对照）；目标 grant 经
%%% enterprise_announcement_target_grant_repo:replace_tx 按例种/撤。
%%% 执行：`IMBOYENV=test EUNIT_CONFIG=config/sys.intapi-test.config
%%% make eunit t=enterprise_announcement_delivery_param_http_tests`。
-module(enterprise_announcement_delivery_param_http_tests).

-include_lib("eunit/include/eunit.hrl").

-define(H, intbe02_http_support).
-define(G, enterprise_announcement_group_http_pg_tests).

%%%===================================================================
%%% Suite
%%%===================================================================

announcement_delivery_param_matrix_test_() ->
    {timeout, 900, {setup, fun setup/0, fun teardown/1, fun build_cases/1}}.

setup() ->
    State0 = ?H:setup_all(),
    #{conn := C} = State0,
    Org = ?H:fixture(org_a, State0),
    {System, Source} = ?G:source(C, Org, <<"r08-announcement-param">>),
    {OtherSystem, OtherSource} = ?G:source(C, Org, <<"r08-announcement-param-other">>),
    State0#{
        org => Org,
        org_b => ?H:fixture(org_b, State0),
        system => System,
        source => Source,
        other_system => OtherSystem,
        other_source => OtherSource
    }.

teardown(State) ->
    ?H:teardown_all(State).

build_cases(State) ->
    [
        %% ---- INT-66 ----
        {<<"INT-66-PARAM-001 valid organization target -> 200 succeeded + DB + audit">>, fun() ->
            t66_valid(State)
        end},
        {<<"INT-66-PARAM-002 missing Idempotency-Key -> 400 invalid_request">>, fun() ->
            t66_no_idem(State)
        end},
        {<<"INT-66-PARAM-003 missing title -> 400 invalid_request">>, fun() ->
            t66_missing(State, <<"title">>)
        end},
        {<<"INT-66-PARAM-004 missing body -> 400 invalid_request">>, fun() ->
            t66_missing(State, <<"body">>)
        end},
        {<<"INT-66-PARAM-005 missing url -> 400 invalid_request">>, fun() ->
            t66_missing(State, <<"url">>)
        end},
        {<<"INT-66-PARAM-006 missing targets -> 400 invalid_request">>, fun() ->
            t66_missing(State, <<"targets">>)
        end},
        {<<"INT-66-PARAM-007 empty targets -> 400 invalid_request">>, fun() ->
            t66_empty_targets(State)
        end},
        {<<"INT-66-PARAM-008 51 targets (ABOVE_MAX 50) -> 400 invalid_request">>, fun() ->
            t66_too_many_targets(State)
        end},
        {<<"INT-66-PARAM-009 duplicate targets -> 400 invalid_request">>, fun() ->
            t66_duplicate_targets(State)
        end},
        {<<"INT-66-PARAM-010 target unknown type -> 400 invalid_request">>, fun() ->
            t66_target_bad_type(State)
        end},
        {<<"INT-66-PARAM-011 target extra key -> 400 invalid_request">>, fun() ->
            t66_target_extra_key(State)
        end},
        {<<"INT-66-PARAM-012 target id non-positive -> 400 invalid_request">>, fun() ->
            t66_target_bad_id(State)
        end},
        {<<"INT-66-PARAM-013 extra top-level application_id key -> 400 invalid_request">>, fun() ->
            t66_extra_key(State)
        end},
        {<<"INT-66-PARAM-014 invalid announcement_id -> 400 invalid_request">>, fun() ->
            t66_bad_announcement_id(State)
        end},
        {<<"INT-66-PARAM-015 title 201B -> 400 invalid_request">>, fun() ->
            t66_title_too_long(State)
        end},
        {<<"INT-66-PARAM-016 body 2001B -> 400 invalid_request">>, fun() ->
            t66_body_too_long(State)
        end},
        {<<"INT-66-PARAM-017 url 2049B -> 400 invalid_request">>, fun() ->
            t66_url_too_long(State)
        end},
        {<<"INT-66-PARAM-018 malformed JSON body -> 400 invalid_request">>, fun() ->
            t66_malformed_json(State)
        end},
        {<<"INT-66-PARAM-019 target without grant -> failed boundary, zero persisted">>, fun() ->
            t66_no_grant(State)
        end},
        {<<"INT-66-PARAM-020 foreign organization target -> failed boundary, zero persisted">>,
            fun() -> t66_foreign_org_target(State) end},
        {<<"INT-66-PARAM-021 same target same content replay -> same message_id, no new row">>,
            fun() -> t66_replay(State) end},
        {<<"INT-66-PARAM-022 same target different content -> conflict idempotency_conflict">>,
            fun() -> t66_content_conflict(State) end},
        {<<"INT-66-PARAM-023 same content different announcement -> new message row">>, fun() ->
            t66_new_announcement(State)
        end},

        %% ---- INT-67 ----
        {<<"INT-67-PARAM-001 status after delivery -> 200 targets with state/message_id">>, fun() ->
                t67_status(State)
            end},
        {<<"INT-67-PARAM-002 unknown announcement -> 404 resource_not_found">>, fun() ->
            t67_unknown(State)
        end},
        {<<"INT-67-PARAM-003 invalid announcement_id -> 400 invalid_request">>, fun() ->
            t67_bad_id(State)
        end},
        {<<"INT-67-PARAM-004 other system cannot read results -> 404 resource_not_found">>, fun() ->
                t67_other_system(State)
            end},
        {<<"INT-67-PARAM-005 pending-only results not visible -> 404 resource_not_found">>, fun() ->
                t67_pending_only(State)
            end},
        {<<"INT-67-PARAM-006 unbound organization header -> 403 organization_boundary_violation">>,
            fun() -> t67_unbound_org(State) end}
    ].

%%%===================================================================
%%% INT-66
%%%===================================================================

t66_valid(State) ->
    C = maps:get(conn, State),
    Org = maps:get(org, State),
    System = maps:get(system, State),
    ok = grant(State, [{organization, Org}]),
    Id = <<"r08-66-p01">>,
    R = send(State, Id, base(State), <<"r08-66-p01-k1">>),
    ?assertEqual(200, maps:get(status, R), {case_id, <<"INT-66-PARAM-001">>, r, R}),
    Json = json(R),
    ?assertEqual(Id, maps:get(<<"announcement_id">>, Json)),
    [Target] = maps:get(<<"targets">>, Json),
    ?assertEqual(<<"organization">>, maps:get(<<"target_type">>, Target)),
    ?assertEqual(Org, maps:get(<<"target_id">>, Target)),
    ?assertEqual(<<"succeeded">>, maps:get(<<"state">>, Target)),
    ?assert(is_integer(maps:get(<<"message_id">>, Target))),
    ?assertEqual(null, maps:get(<<"failure_code">>, Target)),
    %% DB：delivery 行 + 组织公告业务行 + 审计行
    {ok, [Dlv]} =
        elib_pg:query(
            C,
            <<
                "SELECT state, message_id FROM enterprise_announcement_delivery"
                " WHERE system_id = $1 AND organization_id = $2 AND announcement_id = $3"
                "   AND target_type = 'organization' AND target_id = $2"
            >>,
            [System, Org, Id]
        ),
    ?assertEqual(<<"succeeded">>, maps:get(<<"state">>, Dlv)),
    ?assertEqual(maps:get(<<"message_id">>, Target), maps:get(<<"message_id">>, Dlv)),
    ?assertEqual(1, count_org_announcements(C, System, Id)),
    {ok, [_]} =
        elib_pg:query(
            C,
            <<
                "SELECT id FROM enterprise_audit_event"
                " WHERE action = 'announcement.delivery.decided'"
                "   AND detail->>'announcement_id' = $1"
                "   AND actor_role = 'enterprise_integration_system'"
            >>,
            [Id]
        ),
    ok.

t66_no_idem(State) ->
    Id = <<"r08-66-p02">>,
    Path = path(Id),
    Body = jsone:encode(base(State)),
    {ExternalOrg, Credential} = maps:get(source, State),
    Headers = #{
        <<"content-type">> => <<"application/json">>,
        <<"x-imboy-organization">> => ExternalOrg
    },
    Wire = ?H:signed_headers(Credential, <<"POST">>, Path, Body, Headers, sha256),
    R = ?H:http(maps:get(port, State), <<"POST">>, Path, Body, Wire),
    ?assertEqual(400, maps:get(status, R), {case_id, <<"INT-66-PARAM-002">>, r, R}),
    ?assertEqual(<<"invalid_request">>, error_code(R)),
    ok.

t66_missing(State, Key) ->
    Id = <<"r08-66-p03">>,
    R = send(State, Id, maps:remove(Key, base(State)), <<"r08-66-missing-k1">>),
    ?assertEqual(400, maps:get(status, R), {case_id, <<"INT-66-PARAM-003">>, key, Key, r, R}),
    ?assertEqual(<<"invalid_request">>, error_code(R)),
    ok.

t66_empty_targets(State) ->
    R = send(State, <<"r08-66-p07">>, (base(State))#{<<"targets">> => []}, <<"r08-66-p07-k1">>),
    ?assertEqual(400, maps:get(status, R), {case_id, <<"INT-66-PARAM-007">>, r, R}),
    ?assertEqual(<<"invalid_request">>, error_code(R)),
    ok.

t66_too_many_targets(State) ->
    Org = maps:get(org, State),
    Targets = lists:duplicate(51, target(<<"organization">>, Org)),
    R = send(
        State, <<"r08-66-p08">>, (base(State))#{<<"targets">> => Targets}, <<"r08-66-p08-k1">>
    ),
    ?assertEqual(400, maps:get(status, R), {case_id, <<"INT-66-PARAM-008">>, r, R}),
    ?assertEqual(<<"invalid_request">>, error_code(R)),
    ok.

t66_duplicate_targets(State) ->
    Org = maps:get(org, State),
    T = target(<<"organization">>, Org),
    R = send(
        State, <<"r08-66-p09">>, (base(State))#{<<"targets">> => [T, T]}, <<"r08-66-p09-k1">>
    ),
    ?assertEqual(400, maps:get(status, R), {case_id, <<"INT-66-PARAM-009">>, r, R}),
    ?assertEqual(<<"invalid_request">>, error_code(R)),
    ok.

t66_target_bad_type(State) ->
    R = send(
        State,
        <<"r08-66-p10">>,
        (base(State))#{<<"targets">> => [target(<<"user">>, 995101)]},
        <<"r08-66-p10-k1">>
    ),
    ?assertEqual(400, maps:get(status, R), {case_id, <<"INT-66-PARAM-010">>, r, R}),
    ?assertEqual(<<"invalid_request">>, error_code(R)),
    ok.

t66_target_extra_key(State) ->
    Org = maps:get(org, State),
    Target = (target(<<"organization">>, Org))#{<<"extra">> => 1},
    R = send(
        State, <<"r08-66-p11">>, (base(State))#{<<"targets">> => [Target]}, <<"r08-66-p11-k1">>
    ),
    ?assertEqual(400, maps:get(status, R), {case_id, <<"INT-66-PARAM-011">>, r, R}),
    ?assertEqual(<<"invalid_request">>, error_code(R)),
    ok.

t66_target_bad_id(State) ->
    R = send(
        State,
        <<"r08-66-p12">>,
        (base(State))#{<<"targets">> => [target(<<"organization">>, 0)]},
        <<"r08-66-p12-k1">>
    ),
    ?assertEqual(400, maps:get(status, R), {case_id, <<"INT-66-PARAM-012">>, r, R}),
    ?assertEqual(<<"invalid_request">>, error_code(R)),
    ok.

t66_extra_key(State) ->
    Params = (base(State))#{<<"application_id">> => 995101},
    R = send(State, <<"r08-66-p13">>, Params, <<"r08-66-p13-k1">>),
    ?assertEqual(400, maps:get(status, R), {case_id, <<"INT-66-PARAM-013">>, r, R}),
    ?assertEqual(<<"invalid_request">>, error_code(R)),
    ok.

t66_bad_announcement_id(State) ->
    R = send(State, <<"-bad">>, base(State), <<"r08-66-p14-k1">>),
    ?assertEqual(400, maps:get(status, R), {case_id, <<"INT-66-PARAM-014">>, r, R}),
    ?assertEqual(<<"invalid_request">>, error_code(R)),
    ok.

t66_title_too_long(State) ->
    Params = (base(State))#{<<"title">> => binary:copy(<<"t">>, 201)},
    R = send(State, <<"r08-66-p15">>, Params, <<"r08-66-p15-k1">>),
    ?assertEqual(400, maps:get(status, R), {case_id, <<"INT-66-PARAM-015">>, r, R}),
    ?assertEqual(<<"invalid_request">>, error_code(R)),
    ok.

t66_body_too_long(State) ->
    Params = (base(State))#{<<"body">> => binary:copy(<<"b">>, 2001)},
    R = send(State, <<"r08-66-p16">>, Params, <<"r08-66-p16-k1">>),
    ?assertEqual(400, maps:get(status, R), {case_id, <<"INT-66-PARAM-016">>, r, R}),
    ?assertEqual(<<"invalid_request">>, error_code(R)),
    ok.

t66_url_too_long(State) ->
    Params = (base(State))#{<<"url">> => binary:copy(<<"u">>, 2049)},
    R = send(State, <<"r08-66-p17">>, Params, <<"r08-66-p17-k1">>),
    ?assertEqual(400, maps:get(status, R), {case_id, <<"INT-66-PARAM-017">>, r, R}),
    ?assertEqual(<<"invalid_request">>, error_code(R)),
    ok.

t66_malformed_json(State) ->
    Id = <<"r08-66-p18">>,
    Path = path(Id),
    Body = <<"not-json">>,
    {ExternalOrg, Credential} = maps:get(source, State),
    Headers = #{
        <<"content-type">> => <<"application/json">>,
        <<"x-imboy-organization">> => ExternalOrg,
        <<"idempotency-key">> => <<"r08-66-p18-k1">>
    },
    Wire = ?H:signed_headers(Credential, <<"POST">>, Path, Body, Headers, sha256),
    R = ?H:http(maps:get(port, State), <<"POST">>, Path, Body, Wire),
    ?assertEqual(400, maps:get(status, R), {case_id, <<"INT-66-PARAM-018">>, r, R}),
    ?assertEqual(<<"invalid_request">>, error_code(R)),
    ok.

t66_no_grant(State) ->
    ok = grant(State, []),
    Id = <<"r08-66-p19">>,
    C = maps:get(conn, State),
    System = maps:get(system, State),
    R = send(State, Id, base(State), <<"r08-66-p19-k1">>),
    ?assertEqual(200, maps:get(status, R), {case_id, <<"INT-66-PARAM-019">>, r, R}),
    [Target] = targets(R),
    ?assertEqual(<<"failed">>, maps:get(<<"state">>, Target)),
    ?assertEqual(<<"organization_boundary_violation">>, maps:get(<<"failure_code">>, Target)),
    %% 错误目标不落库：业务公告行零新增
    ?assertEqual(0, count_org_announcements(C, System, Id)),
    ok.

t66_foreign_org_target(State) ->
    ok = grant(State, []),
    Id = <<"r08-66-p20">>,
    C = maps:get(conn, State),
    System = maps:get(system, State),
    OrgB = maps:get(org_b, State),
    Params = (base(State))#{<<"targets">> => [target(<<"organization">>, OrgB)]},
    R = send(State, Id, Params, <<"r08-66-p20-k1">>),
    ?assertEqual(200, maps:get(status, R), {case_id, <<"INT-66-PARAM-020">>, r, R}),
    [Target] = targets(R),
    ?assertEqual(OrgB, maps:get(<<"target_id">>, Target)),
    ?assertEqual(<<"failed">>, maps:get(<<"state">>, Target)),
    ?assertEqual(<<"organization_boundary_violation">>, maps:get(<<"failure_code">>, Target)),
    ?assertEqual(0, count_org_announcements(C, System, Id)),
    ok.

t66_replay(State) ->
    ok = grant(State, [{organization, maps:get(org, State)}]),
    Id = <<"r08-66-p21">>,
    C = maps:get(conn, State),
    System = maps:get(system, State),
    Params = base(State),
    R1 = send(State, Id, Params, <<"r08-66-p21-k1">>),
    ?assertEqual(200, maps:get(status, R1), {first_call, R1}),
    [T1] = targets(R1),
    ?assertEqual(<<"succeeded">>, maps:get(<<"state">>, T1)),
    MsgId = maps:get(<<"message_id">>, T1),
    Count1 = count_org_announcements(C, System, Id),
    ?assertEqual(1, Count1),
    R2 = send(State, Id, Params, <<"r08-66-p21-k2">>),
    ?assertEqual(200, maps:get(status, R2), {replay_status, R2}),
    [T2] = targets(R2),
    ?assertEqual(<<"succeeded">>, maps:get(<<"state">>, T2)),
    ?assertEqual(MsgId, maps:get(<<"message_id">>, T2)),
    ?assertEqual(Count1, count_org_announcements(C, System, Id)),
    ok.

t66_content_conflict(State) ->
    ok = grant(State, [{organization, maps:get(org, State)}]),
    Id = <<"r08-66-p22">>,
    R1 = send(State, Id, base(State), <<"r08-66-p22-k1">>),
    [T1] = targets(R1),
    ?assertEqual(<<"succeeded">>, maps:get(<<"state">>, T1)),
    R2 = send(
        State,
        Id,
        (base(State))#{<<"title">> => <<"Different release title">>},
        <<"r08-66-p22-k2">>
    ),
    ?assertEqual(200, maps:get(status, R2), {case_id, <<"INT-66-PARAM-022">>, r, R2}),
    [T2] = targets(R2),
    ?assertEqual(<<"conflict">>, maps:get(<<"state">>, T2)),
    ?assertEqual(<<"idempotency_conflict">>, maps:get(<<"failure_code">>, T2)),
    ok.

t66_new_announcement(State) ->
    ok = grant(State, [{organization, maps:get(org, State)}]),
    Params = base(State),
    R1 = send(State, <<"r08-66-p23a">>, Params, <<"r08-66-p23-k1">>),
    [T1] = targets(R1),
    ?assertEqual(<<"succeeded">>, maps:get(<<"state">>, T1)),
    R2 = send(State, <<"r08-66-p23b">>, Params, <<"r08-66-p23-k2">>),
    [T2] = targets(R2),
    ?assertEqual(<<"succeeded">>, maps:get(<<"state">>, T2)),
    ?assertNotEqual(maps:get(<<"message_id">>, T1), maps:get(<<"message_id">>, T2)),
    ok.

%%%===================================================================
%%% INT-67
%%%===================================================================

t67_status(State) ->
    ok = grant(State, [{organization, maps:get(org, State)}]),
    Id = <<"r08-67-p01">>,
    _ = send(State, Id, base(State), <<"r08-67-p01-k1">>),
    R = get_status(State, maps:get(source, State), Id),
    ?assertEqual(200, maps:get(status, R), {case_id, <<"INT-67-PARAM-001">>, r, R}),
    Json = json(R),
    ?assertEqual(Id, maps:get(<<"announcement_id">>, Json)),
    [Target] = maps:get(<<"targets">>, Json),
    ?assertEqual(<<"organization">>, maps:get(<<"target_type">>, Target)),
    ?assertEqual(<<"succeeded">>, maps:get(<<"state">>, Target)),
    ?assert(is_integer(maps:get(<<"message_id">>, Target))),
    ok.

t67_unknown(State) ->
    R = get_status(State, maps:get(source, State), <<"r08-67-nope">>),
    ?assertEqual(404, maps:get(status, R), {case_id, <<"INT-67-PARAM-002">>, r, R}),
    ?assertEqual(<<"resource_not_found">>, error_code(R)),
    ok.

t67_bad_id(State) ->
    R = get_status(State, maps:get(source, State), <<"-bad">>),
    ?assertEqual(400, maps:get(status, R), {case_id, <<"INT-67-PARAM-003">>, r, R}),
    ?assertEqual(<<"invalid_request">>, error_code(R)),
    ok.

t67_other_system(State) ->
    ok = grant(State, [{organization, maps:get(org, State)}]),
    Id = <<"r08-67-p04">>,
    _ = send(State, Id, base(State), <<"r08-67-p04-k1">>),
    R = get_status(State, maps:get(other_source, State), Id),
    ?assertEqual(404, maps:get(status, R), {case_id, <<"INT-67-PARAM-004">>, r, R}),
    ?assertEqual(<<"resource_not_found">>, error_code(R)),
    ok.

t67_pending_only(State) ->
    C = maps:get(conn, State),
    System = maps:get(system, State),
    Org = maps:get(org, State),
    Id = <<"r08-67-p05">>,
    {ok, _} =
        elib_pg:query(
            C,
            <<
                "INSERT INTO enterprise_announcement_delivery"
                " (system_id, organization_id, announcement_id, target_type, target_id,"
                "  payload_digest, state)"
                " VALUES ($1, $2, $3, 'organization', $2, decode(repeat('ab', 32), 'hex'),"
                "  'pending')"
            >>,
            [System, Org, Id]
        ),
    R = get_status(State, maps:get(source, State), Id),
    ?assertEqual(404, maps:get(status, R), {case_id, <<"INT-67-PARAM-005">>, r, R}),
    ?assertEqual(<<"resource_not_found">>, error_code(R)),
    ok.

t67_unbound_org(State) ->
    Id = <<"r08-67-p06">>,
    R = get_status(
        State,
        maps:get(source, State),
        path(Id),
        #{<<"x-imboy-organization">> => <<"r08-unbound-org">>}
    ),
    ?assertEqual(403, maps:get(status, R), {case_id, <<"INT-67-PARAM-006">>, r, R}),
    ?assertEqual(<<"organization_boundary_violation">>, error_code(R)),
    ok.

%%%===================================================================
%%% Helpers
%%%===================================================================

base(State) ->
    #{
        <<"title">> => <<"Release notice">>,
        <<"body">> => <<"Review the announcement in OA">>,
        <<"url">> => <<"https://oa.example.test/release">>,
        <<"targets">> => [target(<<"organization">>, maps:get(org, State))]
    }.

target(Type, Id) ->
    #{<<"type">> => Type, <<"id">> => Id}.

path(AnnouncementId) ->
    <<"/api/internal/v1/announcements/", AnnouncementId/binary>>.

grant(State, Targets) ->
    C = maps:get(conn, State),
    ok = enterprise_announcement_target_grant_repo:replace_tx(
        C, maps:get(system, State), maps:get(org, State), Targets
    ).

send(State, AnnouncementId, Params, Key) ->
    ?G:signed(State, maps:get(source, State), path(AnnouncementId), Params, Key).

get_status(State, Source, AnnouncementId) ->
    get_status(State, Source, path(AnnouncementId), #{}).

get_status(State, Source, Path, Override) ->
    {ExternalOrg, Credential} = Source,
    Headers = maps:merge(
        #{
            <<"content-type">> => <<"application/json">>,
            <<"x-imboy-organization">> => ExternalOrg
        },
        Override
    ),
    Wire = ?H:signed_headers(Credential, <<"GET">>, Path, <<>>, Headers, sha256),
    ?H:http(maps:get(port, State), <<"GET">>, Path, <<>>, Wire).

targets(R) ->
    #{<<"targets">> := Targets} = json(R),
    Targets.

count_org_announcements(C, System, AnnouncementId) ->
    #{<<"n">> := Count} = ?H:one(
        C,
        <<
            "SELECT count(*) AS n FROM enterprise_organization_announcement"
            " WHERE system_id = $1 AND announcement_id = $2"
        >>,
        [System, AnnouncementId]
    ),
    Count.

error_code(R) ->
    Error = maps:get(<<"error">>, jsone:decode(maps:get(body, R))),
    maps:get(<<"code">>, Error).

json(R) ->
    jsone:decode(maps:get(body, R)).
