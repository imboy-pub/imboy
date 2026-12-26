%% INT-64 参数级真实 HTTP 矩阵（GET /api/internal/v1/directory/department-admins）。
%%
%% R05c（IMBOY_Internal_API_ROOT）：部门管理员读族的参数语义——合法分页、
%% 缺参/未知键/坏 view/超长 id 400、未映射部门 404、跨系统游标 400（游标
%% 绑定 organization+source+filter）、未绑定组织头 403、audit 视图、以及
%% 无应用参数语义（application_id 作为未知键拒绝）。
%%
%% 载体：intbe02_sso_support 种子系统（sso-ext-org→org_a）经真实 INT-43
%% sync 种 shared-dept + 双管理员（ext_h2→H_A2、ext_h3→H_A3）；
%% 跨系统游标例自建第二系统（每例唯一命名，池连接写独立提交）。
%% 执行：`IMBOYENV=test EUNIT_CONFIG=config/sys.intapi-test.config
%% gmake eunit t=enterprise_department_admin_param_http_tests`。
-module(enterprise_department_admin_param_http_tests).

-include_lib("eunit/include/eunit.hrl").

-define(PATH, <<"/api/internal/v1/directory/department-admins">>).
-define(DEPT, <<"shared-dept">>).

%%%===================================================================
%%% Suite
%%%===================================================================

department_admin_matrix_test_() ->
    {timeout, 900, {setup, fun setup/0, fun teardown/1, fun build_cases/1}}.

setup() ->
    State0 = intbe02_sso_support:setup_all(),
    ok = intbe02_http_support:cover(<<"INT-64">>, State0),
    %% 已绑定 ibs_ 源的 sync 不走 bootstrap（仅 org-less Ctx 开放）——预种
    %% 目录组织源行（org pin；uq_edos_source_org 本源首行）
    #{conn := C} = State0,
    ok = intbe02_http_support:sql_exec(
        C,
        <<
            "INSERT INTO enterprise_directory_organization_source"
            " (external_organization_id,organization_id,enabled,integration_system_id)"
            " VALUES($1,$2,true,$3)"
        >>,
        [
            sso_ext_org(State0),
            intbe02_http_support:fixture(org_a, State0),
            sso_system_id(State0)
        ]
    ),
    #{status := 200} = seed_admin_department(State0),
    State0.

teardown(State) ->
    intbe02_http_support:teardown_all(State).

build_cases(State) ->
    [
        {<<"INT-64-PARAM-001 valid admins page -> 200 both admins + source projection">>, fun() ->
            t64_valid_page(State)
        end},
        {<<"INT-64-PARAM-002 missing external_department_id -> 400 invalid_request">>, fun() ->
            t64_missing_dept(State)
        end},
        {<<"INT-64-PARAM-003 application_id query key -> 400 invalid_request">>, fun() ->
            t64_application_key(State)
        end},
        {<<"INT-64-PARAM-004 invalid view -> 400 invalid_request">>, fun() ->
            t64_bad_view(State)
        end},
        {<<"INT-64-PARAM-005 unmapped department -> 404 resource_not_found">>, fun() ->
            t64_unmapped_dept(State)
        end},
        {<<"INT-64-PARAM-006 page_size=1 walk -> cursor then last page has_more=false">>, fun() ->
            t64_page_walk(State)
        end},
        {<<"INT-64-PARAM-007 cross-system cursor -> 400 invalid_request">>, fun() ->
            t64_cross_system_cursor(State)
        end},
        {<<"INT-64-PARAM-008 unbound org header -> 403 organization_boundary_violation">>, fun() ->
            t64_unbound_org(State)
        end},
        {<<"INT-64-PARAM-009 view=audit walk -> grant trail then exhausted">>, fun() ->
            t64_audit_view(State)
        end},
        {<<"INT-64-PARAM-010 over-long external_department_id -> 400 invalid_request">>, fun() ->
            t64_long_dept(State)
        end}
    ].

%%%===================================================================
%%% Cases
%%%===================================================================

t64_valid_page(State) ->
    R = get(State, <<?PATH/binary, "?external_department_id=", ?DEPT/binary>>),
    ?assertEqual(200, maps:get(status, R), {case_id, <<"INT-64-PARAM-001">>, r, R}),
    Json = json(R),
    H2 = intbe02_http_support:fixture(h_a2, State),
    H3 = intbe02_http_support:fixture(h_a3, State),
    #{<<"items">> := Items, <<"has_more">> := false} = Json,
    ?assertEqual(
        lists:sort([H2, H3]),
        lists:sort([maps:get(<<"user_id">>, Row) || Row <- Items])
    ),
    lists:foreach(
        fun(Row) ->
            ?assertEqual(<<"integration_system">>, maps:get(<<"source">>, Row)),
            ?assert(maps:is_key(<<"system_id">>, Row))
        end,
        Items
    ),
    ok.

t64_missing_dept(State) ->
    R = get(State, ?PATH),
    ?assertEqual(400, maps:get(status, R), {case_id, <<"INT-64-PARAM-002">>, r, R}),
    ?assertEqual(<<"invalid_request">>, error_code(R)),
    ok.

t64_application_key(State) ->
    %% 无应用参数语义：application_id 不是本路由参数（未知键一律拒绝）
    R = get(State, <<?PATH/binary, "?external_department_id=", ?DEPT/binary, "&application_id=1">>),
    ?assertEqual(400, maps:get(status, R), {case_id, <<"INT-64-PARAM-003">>, r, R}),
    ?assertEqual(<<"invalid_request">>, error_code(R)),
    ok.

t64_bad_view(State) ->
    R = get(State, <<?PATH/binary, "?external_department_id=", ?DEPT/binary, "&view=everyone">>),
    ?assertEqual(400, maps:get(status, R), {case_id, <<"INT-64-PARAM-004">>, r, R}),
    ?assertEqual(<<"invalid_request">>, error_code(R)),
    ok.

t64_unmapped_dept(State) ->
    R = get(State, <<?PATH/binary, "?external_department_id=ghost-dept">>),
    ?assertEqual(404, maps:get(status, R), {case_id, <<"INT-64-PARAM-005">>, r, R}),
    ?assertEqual(<<"resource_not_found">>, error_code(R)),
    ok.

t64_page_walk(State) ->
    First = get(State, <<?PATH/binary, "?external_department_id=", ?DEPT/binary, "&page_size=1">>),
    ?assertEqual(200, maps:get(status, First)),
    #{<<"items">> := [Only], <<"has_more">> := true, <<"next_cursor">> := Cursor} =
        json(First),
    ?assert(is_binary(Cursor) andalso byte_size(Cursor) > 0),
    Second =
        get(State, <<
            ?PATH/binary,
            "?external_department_id=",
            ?DEPT/binary,
            "&page_size=1&cursor=",
            Cursor/binary
        >>),
    ?assertEqual(200, maps:get(status, Second), {second_page, Second}),
    #{
        <<"items">> := [Last],
        <<"has_more">> := false,
        <<"next_cursor">> := null
    } =
        json(Second),
    H2 = intbe02_http_support:fixture(h_a2, State),
    H3 = intbe02_http_support:fixture(h_a3, State),
    ?assertEqual(
        lists:sort([H2, H3]),
        lists:sort([maps:get(<<"user_id">>, Only), maps:get(<<"user_id">>, Last)])
    ),
    ok.

t64_cross_system_cursor(State) ->
    %% 游标绑定 (organization, source_id, filter)：系统 A 签发游标在系统 B
    %% 的同外部部门请求上必须 400（family/来源校验 fail-closed）。
    {Cred2, ExtOrg2} = seed_second_system(State),
    First = get(State, <<?PATH/binary, "?external_department_id=", ?DEPT/binary, "&page_size=1">>),
    #{<<"next_cursor">> := Cursor} = json(First),
    Path2 =
        <<?PATH/binary, "?external_department_id=", ?DEPT/binary, "&page_size=1&cursor=",
            Cursor/binary>>,
    R = cred_get(State, Cred2, ExtOrg2, Path2),
    ?assertEqual(400, maps:get(status, R), {case_id, <<"INT-64-PARAM-007">>, r, R}),
    ?assertEqual(<<"invalid_request">>, error_code(R)),
    ok.

t64_unbound_org(State) ->
    %% 组织头指向未绑定本系统的外部 org id → 边界拒绝
    Cred = sso_credential(State),
    Path = <<?PATH/binary, "?external_department_id=", ?DEPT/binary>>,
    R = cred_get(State, Cred, <<"dept-param-ghost-org">>, Path),
    ?assertEqual(403, maps:get(status, R), {case_id, <<"INT-64-PARAM-008">>, r, R}),
    ?assertEqual(<<"organization_boundary_violation">>, error_code(R)),
    ok.

t64_audit_view(State) ->
    Audit = <<?PATH/binary, "?external_department_id=", ?DEPT/binary, "&view=audit&page_size=1">>,
    First = get(State, Audit),
    ?assertEqual(200, maps:get(status, First), {audit_first, First}),
    #{<<"items">> := [Row1], <<"has_more">> := true, <<"next_cursor">> := Cursor} = json(First),
    ?assert(maps:is_key(<<"user_id">>, Row1)),
    ?assert(maps:is_key(<<"is_admin">>, Row1)),
    Second = get(State, <<Audit/binary, "&cursor=", Cursor/binary>>),
    ?assertEqual(200, maps:get(status, Second), {audit_second, Second}),
    #{<<"items">> := [Row2], <<"has_more">> := false, <<"next_cursor">> := null} = json(Second),
    H2 = intbe02_http_support:fixture(h_a2, State),
    H3 = intbe02_http_support:fixture(h_a3, State),
    ?assertEqual(
        lists:sort([H2, H3]),
        lists:sort([maps:get(<<"user_id">>, Row1), maps:get(<<"user_id">>, Row2)])
    ),
    ok.

t64_long_dept(State) ->
    Long = binary:copy(<<"d">>, 257),
    R = get(State, <<?PATH/binary, "?external_department_id=", Long/binary>>),
    ?assertEqual(400, maps:get(status, R), {case_id, <<"INT-64-PARAM-010">>, r, R}),
    ?assertEqual(<<"invalid_request">>, error_code(R)),
    ok.

%%%===================================================================
%%% Seed（真实 INT-43 sync 链）
%%%===================================================================

seed_admin_department(State) ->
    H2 = intbe02_http_support:fixture(ext_h2, x),
    H3 = intbe02_http_support:fixture(ext_h3, x),
    Body =
        (sync_body(sso_ext_org(State), <<"Dept param department">>, [
            person(<<"intapi-dept-param-admin-2">>, H2),
            person(<<"intapi-dept-param-admin-3">>, H3)
        ]))#{
            <<"department_admin_changes">> => [admin_change(H2), admin_change(H3)]
        },
    intbe02_sso_support:sys_http(
        State,
        <<"POST">>,
        <<"/api/internal/v1/directory/sync">>,
        Body,
        intbe02_http_support:idem(<<"dept-param-sync-1">>)
    ).

seed_second_system(#{conn := C} = State) ->
    SysName = <<"dept-param-sys-b">>,
    Secret = binary:encode_hex(crypto:strong_rand_bytes(32), lowercase),
    {ok, #{<<"id">> := Sys2}} =
        enterprise_integration_ops:create_system_tx(C, SysName, SysName, null),
    ok = enterprise_integration_ops:set_system_status_cas_tx(C, Sys2, 1, <<"active">>),
    {ok, #{credential := Cred2}} =
        enterprise_integration_ops:issue_key_tx(C, Sys2, Secret, undefined, null),
    ExtOrg2 = <<"dept-param-org-b">>,
    OrgA = intbe02_http_support:fixture(org_a, State),
    ok = intbe02_http_support:sql_exec(
        C,
        <<
            "INSERT INTO enterprise_integration_org_binding"
            " (system_id,external_organization_id,organization_id,enabled)"
            " VALUES($1,$2,$3,true)"
        >>,
        [Sys2, ExtOrg2, OrgA]
    ),
    ok = intbe02_http_support:sql_exec(
        C,
        <<
            "INSERT INTO enterprise_external_identity"
            " (id,organization_id,integration_system_id,external_user_id,user_id,status)"
            " VALUES($1,$2,$3,$4,$5,'active')"
        >>,
        [
            elib_tsid:generate(enterprise_external_identity),
            OrgA,
            Sys2,
            intbe02_http_support:fixture(ext_h3, x),
            intbe02_http_support:fixture(h_a3, State)
        ]
    ),
    %% 同主源：已绑定 ibs_ 源的 sync 需预种目录组织源行
    ok = intbe02_http_support:sql_exec(
        C,
        <<
            "INSERT INTO enterprise_directory_organization_source"
            " (external_organization_id,organization_id,enabled,integration_system_id)"
            " VALUES($1,$2,true,$3)"
        >>,
        [ExtOrg2, OrgA, Sys2]
    ),
    Body = sync_body(ExtOrg2, <<"Dept param department B">>, [
        person(<<"intapi-dept-param-person-b">>, intbe02_http_support:fixture(ext_h3, x))
    ]),
    R = cred_post(
        State, Cred2, ExtOrg2, <<"/api/internal/v1/directory/sync">>, Body, <<"dept-param-sync-b">>
    ),
    ?assertEqual(200, maps:get(status, R), {second_system_sync, R}),
    {Cred2, ExtOrg2}.

sync_body(ExtOrg, DeptName, Persons) ->
    #{
        <<"organization">> => #{
            <<"external_id">> => ExtOrg,
            <<"name">> => <<"Source label">>,
            <<"version">> => 1
        },
        <<"departments">> => [
            #{
                <<"external_id">> => ?DEPT,
                <<"parent_external_id">> => null,
                <<"name">> => DeptName,
                <<"status">> => <<"active">>,
                <<"version">> => 1
            }
        ],
        <<"persons">> => Persons
    }.

person(Name, ExtId) ->
    #{
        <<"external_user_id">> => ExtId,
        <<"display_name">> => Name,
        <<"source_status">> => <<"active">>,
        <<"source_version">> => 1,
        <<"membership">> => #{
            <<"version">> => 1,
            <<"status">> => <<"active">>,
            <<"department_external_ids">> => [?DEPT]
        }
    }.

admin_change(ExtId) ->
    #{
        <<"department_external_id">> => ?DEPT,
        <<"external_user_id">> => ExtId,
        <<"is_admin">> => true
    }.

%%%===================================================================
%%% Helpers
%%%===================================================================

sso_credential(State) ->
    Sso = maps:get(sso, State),
    <<(maps:get(key_prefix, Sso))/binary, ".", (maps:get(secret, Sso))/binary>>.

sso_system_id(State) ->
    maps:get(system_id, maps:get(sso, State)).

sso_ext_org(State) ->
    maps:get(ext_org, maps:get(sso, State)).

get(State, Path) ->
    intbe02_sso_support:sys_http(State, <<"GET">>, Path, <<>>, #{}).

cred_get(State, Credential, ExtOrg, Path) ->
    cred_http(State, Credential, ExtOrg, <<"GET">>, Path, <<>>, undefined).

cred_post(State, Credential, ExtOrg, Path, Body, Key) ->
    cred_http(State, Credential, ExtOrg, <<"POST">>, Path, Body, Key).

cred_http(#{port := Port}, Credential, ExtOrg, Method, Path, Body0, Key) ->
    Body = encode_body(Body0),
    H = #{<<"content-type">> => <<"application/json">>, <<"x-imboy-organization">> => ExtOrg},
    Headers =
        case Key of
            undefined -> H;
            _ -> H#{<<"idempotency-key">> => Key}
        end,
    Wire = intbe02_http_support:signed_headers(Credential, Method, Path, Body, Headers, sha256),
    intbe02_http_support:http(Port, Method, Path, Body, Wire).

encode_body(Body) when is_map(Body) ->
    iolist_to_binary(jsone:encode(Body));
encode_body(Body) ->
    Body.

error_code(R) ->
    Error = maps:get(<<"error">>, jsone:decode(maps:get(body, R))),
    maps:get(<<"code">>, Error).

json(R) ->
    jsone:decode(maps:get(body, R)).
