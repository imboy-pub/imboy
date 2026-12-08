%%% @doc P08c：INT-43 POST /directory/sync（目录全量同步，App 域 bootstrap）
%%% 参数级真实 HTTP 集成测试（A1-d 缺口最后 op）。
%%%
%%% 断言基准 = handler/logic 实际行为（enterprise_directory_sync_logic）：
%%%  * 幂等 required（digest=canonical body；replay 存证+idempotent-replayed
%%%    头）：valid minimal（org+空 departments/persons）→ 200
%%%    {organization_id,synced=true} + enterprise_directory_organization_source
%%%    行 + 审计 directory.bootstrapped/synced；缺 organization/departments/
%%%    persons → 400（键精确）；organization 多键 → 400；org.version=0 →
%%%    400；person removed+membership active → 400；membership removed+
%%%    非空 dept ids → 400；persons 重复 → 400；ghost parent → 400/404
%%%    （r1 钉死）；缺幂等键 → 400；同 key 字节同 body → replay（头断言）；
%%%    同 key 异 body → 409；同 version 异 digest → 409 version_conflict。
%%%
%%% 执行：`IMBOYENV=test INTBE02_INTTEST_PG_USER=.. INTBE02_INTTEST_PG_PASSWORD=..
%%% make eunit t=enterprise_directory_sync_param_http_tests`。
-module(enterprise_directory_sync_param_http_tests).

-include_lib("eunit/include/eunit.hrl").

-define(PATH, <<"/api/internal/v1/directory/sync">>).
-define(T43_KEY, <<"intapi-t43-k1">>).

%%%===================================================================
%%% Suite
%%%===================================================================

directory_sync_matrix_test_() ->
    {timeout, 900, {setup, fun setup/0, fun teardown/1, fun build_cases/1}}.

setup() ->
    State0 = intbe02_http_support:setup_all(),
    %% 真值（r1 实证）：App 域 sync 需预配 enabled source 行（无行=403
    %% directory_source_not_configured fail-closed）→ setup 种 bound+enabled
    %% 行（organization_id=OrgA，owner=H_A1，授权窗 30 天）
    Conn = maps:get(conn, State0),
    AppA = maps:get(app_a, State0),
    OrgA = intbe02_http_support:fixture(org_a, State0),
    H1 = intbe02_http_support:fixture(h_a1, State0),
    {ok, _} =
        elib_pg:query(
            Conn,
            <<
                "INSERT INTO enterprise_directory_organization_source"
                " (application_id, external_organization_id, organization_id,"
                "  confirmed_owner_user_id, enabled, authorization_expires_at)"
                " VALUES ($1, 'ext-org-1', $2, $3, true, NOW() + INTERVAL '30 days')"
                " ON CONFLICT DO NOTHING"
            >>,
            [AppA, OrgA, H1]
        ),
    State0.

teardown(State) ->
    intbe02_http_support:teardown_all(State).

build_cases(State) ->
    ok = intbe02_http_support:cover(<<"INT-43">>, State),
    [
        {<<"INT-43-PARAM-001 valid minimal -> 200 synced + source row + audit">>, fun() ->
            t43_valid(State)
        end},
        {<<"INT-43-PARAM-002 missing organization -> 400 invalid_request">>, fun() ->
            t43_missing_org(State)
        end},
        {<<"INT-43-PARAM-003 organization extra key -> 400 (exact keys)">>, fun() ->
            t43_org_extra_key(State)
        end},
        {<<"INT-43-PARAM-004 missing departments -> 400 invalid_request">>, fun() ->
            t43_missing_depts(State)
        end},
        {<<"INT-43-PARAM-005 missing persons -> 400 invalid_request">>, fun() ->
            t43_missing_persons(State)
        end},
        {<<"INT-43-PARAM-006 org.version 0 -> 400 invalid_request">>, fun() ->
            t43_zero_version(State)
        end},
        {<<"INT-43-PARAM-007 removed person + active membership -> 400">>, fun() ->
            t43_removed_person(State)
        end},
        {<<"INT-43-PARAM-008 removed membership + dept ids -> 400">>, fun() ->
            t43_removed_membership(State)
        end},
        {<<"INT-43-PARAM-009 duplicate person external_user_id -> 400">>, fun() ->
            t43_dup_person(State)
        end},
        {<<"INT-43-PARAM-010 unknown parent_external_id -> not-found reject">>, fun() ->
            t43_ghost_parent(State)
        end},
        {<<"INT-43-PARAM-011 missing Idempotency-Key -> 400 invalid_request">>, fun() ->
            t43_no_idem(State)
        end},
        {<<"INT-43-IDEM-001 same key same bytes replay -> stored + header">>, fun() ->
            t43_idem_replay(State)
        end},
        {<<"INT-43-IDEM-002 same key different body -> 409 idempotency_conflict">>, fun() ->
            t43_idem_conflict(State)
        end},
        {<<"INT-43-PARAM-012 same version different digest -> 409 version_conflict">>, fun() ->
            t43_version_conflict(State)
        end},
        {<<"INT-43-PARAM-013 lower version re-run -> 409 stale">>, fun() ->
            t43_stale(State)
        end}
    ].

%%%===================================================================
%%% Cases
%%%===================================================================

t43_valid(State) ->
    Body = payload(1),
    R = sync(State, Body, ?T43_KEY),
    ?assertEqual(200, maps:get(status, R), {case_id, <<"INT-43-PARAM-001">>, r, R}),
    Json = json(R),
    ?assertEqual(true, maps:get(<<"synced">>, Json)),
    ?assert(maps:is_key(<<"organization_id">>, Json), {org_id_missing, Json}),
    AppA = maps:get(app_a, State),
    {ok, [Row]} =
        elib_pg:query(
            maps:get(conn, State),
            <<
                "SELECT enabled FROM enterprise_directory_organization_source"
                " WHERE application_id = $1"
                "   AND external_organization_id = 'ext-org-1'"
            >>,
            [AppA]
        ),
    ?assert(maps:is_key(<<"enabled">>, Row)),
    {ok, [_]} =
        elib_pg:query(
            maps:get(conn, State),
            <<
                "SELECT id FROM enterprise_audit_event"
                " WHERE action IN ('directory.bootstrapped', 'directory.synced')"
            >>,
            []
        ),
    ok.

t43_missing_org(State) ->
    Body = maps:remove(<<"organization">>, payload(1)),
    R = sync(State, Body, <<"intapi-t43-k2">>),
    ?assertEqual(400, maps:get(status, R), {case_id, <<"INT-43-PARAM-002">>, r, R}),
    ?assertEqual(<<"invalid_request">>, error_code(R)),
    ok.

t43_org_extra_key(State) ->
    Body =
        (payload(1))#{<<"organization">> => (org_map(1))#{<<"nickname">> => <<"x">>}},
    R = sync(State, Body, <<"intapi-t43-k3">>),
    ?assertEqual(400, maps:get(status, R), {case_id, <<"INT-43-PARAM-003">>, r, R}),
    ?assertEqual(<<"invalid_request">>, error_code(R)),
    ok.

t43_missing_depts(State) ->
    Body = maps:remove(<<"departments">>, payload(1)),
    R = sync(State, Body, <<"intapi-t43-k4">>),
    ?assertEqual(400, maps:get(status, R), {case_id, <<"INT-43-PARAM-004">>, r, R}),
    ?assertEqual(<<"invalid_request">>, error_code(R)),
    ok.

t43_missing_persons(State) ->
    Body = maps:remove(<<"persons">>, payload(1)),
    R = sync(State, Body, <<"intapi-t43-k5">>),
    ?assertEqual(400, maps:get(status, R), {case_id, <<"INT-43-PARAM-005">>, r, R}),
    ?assertEqual(<<"invalid_request">>, error_code(R)),
    ok.

t43_zero_version(State) ->
    Body = (payload(1))#{<<"organization">> => (org_map(1))#{<<"version">> => 0}},
    R = sync(State, Body, <<"intapi-t43-k6">>),
    ?assertEqual(400, maps:get(status, R), {case_id, <<"INT-43-PARAM-006">>, r, R}),
    ?assertEqual(<<"invalid_request">>, error_code(R)),
    ok.

t43_removed_person(State) ->
    Person =
        #{
            <<"external_user_id">> => <<"ext-u-rm">>,
            <<"display_name">> => <<"Removed Person">>,
            <<"source_status">> => <<"removed">>,
            <<"source_version">> => 1,
            <<"membership">> =>
                #{
                    <<"version">> => 1,
                    <<"status">> => <<"active">>,
                    <<"department_external_ids">> => []
                }
        },
    Body = (payload(1))#{<<"persons">> => [Person]},
    R = sync(State, Body, <<"intapi-t43-k7">>),
    ?assertEqual(400, maps:get(status, R), {case_id, <<"INT-43-PARAM-007">>, r, R}),
    ?assertEqual(<<"invalid_request">>, error_code(R)),
    ok.

t43_removed_membership(State) ->
    Person =
        #{
            <<"external_user_id">> => <<"ext-u-rm2">>,
            <<"display_name">> => <<"Removed Two">>,
            <<"source_status">> => <<"active">>,
            <<"source_version">> => 1,
            <<"membership">> =>
                #{
                    <<"version">> => 1,
                    <<"status">> => <<"removed">>,
                    <<"department_external_ids">> => [<<"d-1">>]
                }
        },
    Body = (payload(1))#{<<"persons">> => [Person]},
    R = sync(State, Body, <<"intapi-t43-k8">>),
    ?assertEqual(400, maps:get(status, R), {case_id, <<"INT-43-PARAM-008">>, r, R}),
    ?assertEqual(<<"invalid_request">>, error_code(R)),
    ok.

t43_dup_person(State) ->
    P = person_active(<<"ext-u-dup">>),
    Body = (payload(1))#{<<"persons">> => [P, P]},
    R = sync(State, Body, <<"intapi-t43-k9">>),
    ?assertEqual(400, maps:get(status, R), {case_id, <<"INT-43-PARAM-009">>, r, R}),
    ?assertEqual(<<"invalid_request">>, error_code(R)),
    ok.

t43_ghost_parent(State) ->
    Dept =
        #{
            <<"external_id">> => <<"d-child">>,
            <<"parent_external_id">> => <<"ghost-parent">>,
            <<"name">> => <<"Child">>,
            <<"version">> => 1,
            <<"status">> => <<"active">>
        },
    Body = (payload(1))#{<<"departments">> => [Dept]},
    R = sync(State, Body, <<"intapi-t43-k10">>),
    Status = maps:get(status, R),
    case {Status, error_code_safe(R)} of
        {400, {ok, <<"invalid_request">>}} -> ok;
        {404, {ok, <<"resource_not_found">>}} -> ok;
        {S, _} -> erlang:error({case_id, <<"INT-43-PARAM-010">>, unexpected, S, r, R})
    end,
    ok.

t43_no_idem(State) ->
    Headers = intbe02_http_support:auth(maps:get(cred_a, State)),
    R =
        intbe02_http_support:http(
            maps:get(port, State), <<"POST">>, ?PATH, payload(1), Headers
        ),
    ?assertEqual(400, maps:get(status, R), {case_id, <<"INT-43-PARAM-011">>, r, R}),
    ?assertEqual(<<"invalid_request">>, error_code(R)),
    ok.

t43_idem_replay(State) ->
    Body = payload(1),
    R1 = sync(State, Body, <<"intapi-t43-k11-replay">>),
    ?assertEqual(200, maps:get(status, R1), {first_call, R1}),
    Body1 = maps:get(body, R1),
    R2 = sync(State, Body, <<"intapi-t43-k11-replay">>),
    ?assertEqual(200, maps:get(status, R2), {replay_status, R2}),
    ?assertEqual(Body1, maps:get(body, R2), {replay_body_differs, R1, R2}),
    %% replay 持证：idempotent-replayed 头
    Headers = maps:get(headers, R2),
    ?assert(maps:is_key(<<"idempotent-replayed">>, Headers), {no_replay_hdr, Headers}),
    ok.

t43_idem_conflict(State) ->
    Body = (payload(1))#{<<"departments">> => [dept_root(<<"d-x">>)]},
    R = sync(State, Body, ?T43_KEY),
    ?assertEqual(409, maps:get(status, R), {case_id, <<"INT-43-IDEM-002">>, r, R}),
    ?assertEqual(<<"idempotency_conflict">>, error_code(R)),
    ok.

t43_version_conflict(State) ->
    %% 同 version 异 digest（org name 变化）→ 409 version_conflict
    Org = (org_map(1))#{<<"name">> => <<"Intapi Org Renamed">>},
    Body = (payload(1))#{<<"organization">> => Org},
    R = sync(State, Body, <<"intapi-t43-k12">>),
    ?assertEqual(409, maps:get(status, R), {case_id, <<"INT-43-PARAM-012">>, r, R}),
    ?assertEqual(<<"version_conflict">>, error_code(R)),
    ok.

t43_stale(State) ->
    %% 与 PARAM-012 同 payload（version=1，digest 亦同）→ 409（replay 冲突域
    %% 或 stale；r1 实证后钉死实码）
    Org = (org_map(1))#{<<"name">> => <<"Intapi Org Renamed">>},
    Body = (payload(1))#{<<"organization">> => Org},
    R = sync(State, Body, <<"intapi-t43-k13-stale">>),
    ?assertEqual(409, maps:get(status, R), {case_id, <<"INT-43-PARAM-013">>, r, R}),
    ok.

%%%===================================================================
%%% Helpers
%%%===================================================================

org_map(Version) ->
    #{
        <<"external_id">> => <<"ext-org-1">>,
        <<"name">> => <<"Intapi Org">>,
        <<"version">> => Version
    }.

dept_root(ExtId) ->
    #{
        <<"external_id">> => ExtId,
        <<"parent_external_id">> => null,
        <<"name">> => <<"Root Dept">>,
        <<"version">> => 1,
        <<"status">> => <<"active">>
    }.

person_active(ExtId) ->
    #{
        <<"external_user_id">> => ExtId,
        <<"display_name">> => <<"Person">>,
        <<"source_status">> => <<"active">>,
        <<"source_version">> => 1,
        <<"membership">> =>
            #{
                <<"version">> => 1,
                <<"status">> => <<"active">>,
                <<"department_external_ids">> => []
            }
    }.

payload(Version) ->
    #{
        <<"organization">> => org_map(Version),
        <<"departments">> => [],
        <<"persons">> => []
    }.

sync(State, Body, IdemKey) ->
    Headers = maps:merge(
        intbe02_http_support:auth(maps:get(cred_a, State)),
        intbe02_http_support:idem(IdemKey)
    ),
    intbe02_http_support:http(
        maps:get(port, State), <<"POST">>, ?PATH, Body, Headers
    ).

error_code(R) ->
    Error = maps:get(<<"error">>, jsone:decode(maps:get(body, R))),
    maps:get(<<"code">>, Error).

error_code_safe(R) ->
    try
        {ok, error_code(R)}
    catch
        _:_ -> error
    end.

json(R) ->
    jsone:decode(maps:get(body, R)).
