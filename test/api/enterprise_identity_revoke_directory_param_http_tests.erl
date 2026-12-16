%%% @doc P05a：INT-15 DELETE /identity-mappings（撤销）+ INT-16 POST
%%% /identity-mappings/directory（分页）参数级真实 HTTP 集成测试。
%%%
%%% INT-15：valid 撤销（先 bind 临时 ext↔ALICE 再撤）→ 200 {external_user_id,
%%% status=removed, revoked=true} + DB 行 status='removed' 软删 + 审计
%%% identity.mapping.revoked；缺/257B → 400 invalid_request；未知 ext → 404
%%% resource_not_found（不区分不存在/已撤销）；幂等三态（缺键 400/同 key 字节
%%% 同 body 重放存证/异 body 409 conflict）。
%%%
%%% INT-16：valid 分页 → 200 {items,page_size,has_more,next_cursor}；page_size
%%% 0/101/非整数 → 400；workspace_id 非正整数 → 400；垃圾 cursor → 400
%%% （CURSOR-V2 校验不回显原因）；valid workspace_id → 200 页形（ws_filter
%%% 绑定）。IDEFC-001/002（ibs_ 域 500+workspace 过滤失效）属 ibs_ 凭证面——
%%% 另立 ibs_ 卡复现（P10 安全专项）。
%%%
%%% 执行：`IMBOYENV=test INTBE02_INTTEST_PG_USER=.. INTBE02_INTTEST_PG_PASSWORD=..
%%% make eunit t=enterprise_identity_revoke_directory_param_http_tests`。
-module(enterprise_identity_revoke_directory_param_http_tests).

-include_lib("eunit/include/eunit.hrl").

-define(PATH_BIND, <<"/api/internal/v1/identity-mappings">>).
-define(PATH_DIRECTORY, <<"/api/internal/v1/identity-mappings/directory">>).

%%%===================================================================
%%% Suite
%%%===================================================================

identity_revoke_directory_matrix_test_() ->
    {timeout, 900, {setup, fun setup/0, fun teardown/1, fun build_cases/1}}.

setup() ->
    %% R07 腿迁移（IMBOY_Internal_API_ROOT）：App 凭证腿已删 → sso 系统腿
    intbe02_sso_support:setup_all().

teardown(State) ->
    intbe02_http_support:teardown_all(State).

build_cases(State) ->
    ok = intbe02_http_support:cover(<<"INT-15">>, State),
    ok = intbe02_http_support:cover(<<"INT-16">>, State),
    [
        %% ---- INT-15 撤销 ----
        {<<"INT-15-PARAM-001 bind-then-revoke -> 200 removed + soft-deleted row + audit">>, fun() ->
                t15_valid(State)
            end},
        {<<"INT-15-PARAM-002 missing external_user_id -> 400 invalid_request">>, fun() ->
            t15_missing(State)
        end},
        {<<"INT-15-PARAM-003 external_user_id non-binary (int) -> 400">>, fun() ->
            t15_non_binary(State)
        end},
        {<<"INT-15-PARAM-004 external_user_id 257B -> 400 invalid_request">>, fun() ->
            t15_too_long(State)
        end},
        {<<"INT-15-PARAM-005 unknown ext -> 404 resource_not_found">>, fun() ->
            t15_unknown(State)
        end},
        {<<"INT-15-PARAM-006 missing Idempotency-Key -> 400 invalid_request">>, fun() ->
            t15_no_idem(State)
        end},
        {<<"INT-15-IDEM-001 same key same body replay -> stored, revoked stays true">>, fun() ->
            t15_idem_replay(State)
        end},
        {<<"INT-15-IDEM-002 same key different body -> 409 idempotency_conflict">>, fun() ->
            t15_idem_conflict(State)
        end},

        %% ---- INT-16 directory 分页 ----
        {<<"INT-16-PARAM-001 valid page (defaults) -> 200 items+page_size+cursor shape">>, fun() ->
            t16_valid(State)
        end},
        {<<"INT-16-PARAM-002 page_size 0 -> 400 invalid_request">>, fun() ->
            t16_ps_zero(State)
        end},
        {<<"INT-16-PARAM-003 page_size 101 -> 400 invalid_request">>, fun() ->
            t16_ps_over(State)
        end},
        {<<"INT-16-PARAM-004 page_size non-integer -> 400 invalid_request">>, fun() ->
            t16_ps_string(State)
        end},
        {<<"INT-16-PARAM-005 workspace_id negative -> 400 invalid_request">>, fun() ->
            t16_ws_negative(State)
        end},
        {<<"INT-16-PARAM-006 garbage cursor -> 400 invalid_request">>, fun() ->
            t16_bad_cursor(State)
        end},
        {<<"INT-16-PARAM-007 valid workspace_id filter -> 200 page shape">>, fun() ->
            t16_ws_filter(State)
        end}
    ].

%%%===================================================================
%%% INT-15
%%%===================================================================

t15_valid(State) ->
    %% 先直插临时 ext↔ALICE 映射（ibs_ 源；INT-02 同语义），再 HTTP 撤销
    Ext = <<"intapi-t15-revoke-me">>,
    ok = intbe02_http_support:sql_exec(
        maps:get(conn, State),
        <<
            "INSERT INTO enterprise_external_identity"
            " (id,organization_id,integration_system_id,external_user_id,user_id,status)"
            " VALUES($1,$2,$3,$4,$5,'active')"
        >>,
        [
            elib_tsid:generate(enterprise_external_identity),
            intbe02_http_support:fixture(org_a, State),
            maps:get(system_id, maps:get(sso, State)),
            Ext,
            intbe02_http_support:fixture(alice, State)
        ]
    ),
    R = del(State, #{<<"external_user_id">> => Ext}, <<"intapi-t15-k1">>),
    ?assertEqual(200, maps:get(status, R), {case_id, <<"INT-15-PARAM-001">>, r, R}),
    Json = json(R),
    ?assertEqual(Ext, maps:get(<<"external_user_id">>, Json)),
    ?assertEqual(<<"removed">>, maps:get(<<"status">>, Json)),
    ?assertEqual(true, maps:get(<<"revoked">>, Json)),
    %% DB：软删行保留（status=removed）+ 审计 REQUIRED_AUDIT
    {ok, [Row]} =
        elib_pg:query(
            maps:get(conn, State),
            <<
                "SELECT status FROM enterprise_external_identity"
                " WHERE organization_id = $1 AND integration_system_id = $2"
                "   AND external_user_id = $3"
            >>,
            [
                intbe02_http_support:fixture(org_a, State),
                maps:get(system_id, maps:get(sso, State)),
                Ext
            ]
        ),
    ?assertEqual(<<"removed">>, maps:get(<<"status">>, Row)),
    {ok, [_]} =
        elib_pg:query(
            maps:get(conn, State),
            <<"SELECT id FROM enterprise_audit_event WHERE action = 'identity.mapping.revoked'">>,
            []
        ),
    ok.

t15_missing(State) ->
    R = del(State, #{}, <<"intapi-t15-k2">>),
    ?assertEqual(400, maps:get(status, R), {case_id, <<"INT-15-PARAM-002">>, r, R}),
    ?assertEqual(<<"invalid_request">>, error_code(R)),
    ok.

t15_non_binary(State) ->
    %% to_bin/1 把整数折叠为 undefined → invalid_request
    R = del(State, #{<<"external_user_id">> => 123}, <<"intapi-t15-k3">>),
    ?assertEqual(400, maps:get(status, R), {case_id, <<"INT-15-PARAM-003">>, r, R}),
    ?assertEqual(<<"invalid_request">>, error_code(R)),
    ok.

t15_too_long(State) ->
    R = del(State, #{<<"external_user_id">> => binary:copy(<<"e">>, 257)}, <<"intapi-t15-k4">>),
    ?assertEqual(400, maps:get(status, R), {case_id, <<"INT-15-PARAM-004">>, r, R}),
    ?assertEqual(<<"invalid_request">>, error_code(R)),
    ok.

t15_unknown(State) ->
    R = del(State, #{<<"external_user_id">> => <<"nobody-mapped-x">>}, <<"intapi-t15-k5">>),
    ?assertEqual(404, maps:get(status, R), {case_id, <<"INT-15-PARAM-005">>, r, R}),
    ?assertEqual(<<"resource_not_found">>, error_code(R)),
    ok.

t15_no_idem(State) ->
    Headers = intbe02_sso_support:sys_headers(State),
    R = intbe02_http_support:http(
        maps:get(port, State),
        <<"DELETE">>,
        ?PATH_BIND,
        #{<<"external_user_id">> => <<"intapi-t15-noidem">>},
        Headers
    ),
    ?assertEqual(400, maps:get(status, R), {case_id, <<"INT-15-PARAM-006">>, r, R}),
    ?assertEqual(<<"invalid_request">>, error_code(R)),
    ok.

t15_idem_replay(State) ->
    %% 重放 PARAM-001 的 key+字节同 body → 存证原样回放
    Ext = <<"intapi-t15-revoke-me">>,
    R1 = del(State, #{<<"external_user_id">> => Ext}, <<"intapi-t15-k1">>),
    ?assertEqual(200, maps:get(status, R1), {first_call, R1}),
    Body1 = maps:get(body, R1),
    R2 = del(State, #{<<"external_user_id">> => Ext}, <<"intapi-t15-k1">>),
    ?assertEqual(200, maps:get(status, R2), {replay_status, R2}),
    ?assertEqual(Body1, maps:get(body, R2), {replay_body_differs, R1, R2}),
    ok.

t15_idem_conflict(State) ->
    %% 同 key 异 body → 409 conflict（digest 冲突）
    R = del(State, #{<<"external_user_id">> => <<"intapi-t15-other">>}, <<"intapi-t15-k1">>),
    ?assertEqual(409, maps:get(status, R), {case_id, <<"INT-15-IDEM-002">>, r, R}),
    ?assertEqual(<<"idempotency_conflict">>, error_code(R)),
    ok.

%%%===================================================================
%%% INT-16
%%%===================================================================

t16_valid(State) ->
    R = post_dir(State, #{}, <<"intapi-t16-k1">>),
    ?assertEqual(200, maps:get(status, R), {case_id, <<"INT-16-PARAM-001">>, r, R}),
    Json = json(R),
    lists:foreach(
        fun(Key) -> ?assert(maps:is_key(Key, Json), {field_missing, Key}) end,
        [<<"items">>, <<"page_size">>, <<"has_more">>, <<"next_cursor">>]
    ),
    ?assertEqual(50, maps:get(<<"page_size">>, Json)),
    ?assert(is_map(Json)),
    ok.

t16_ps_zero(State) ->
    R = post_dir(State, #{<<"page_size">> => 0}, <<"intapi-t16-k2">>),
    ?assertEqual(400, maps:get(status, R), {case_id, <<"INT-16-PARAM-002">>, r, R}),
    ?assertEqual(<<"invalid_request">>, error_code(R)),
    ok.

t16_ps_over(State) ->
    R = post_dir(State, #{<<"page_size">> => 101}, <<"intapi-t16-k3">>),
    ?assertEqual(400, maps:get(status, R), {case_id, <<"INT-16-PARAM-003">>, r, R}),
    ?assertEqual(<<"invalid_request">>, error_code(R)),
    ok.

t16_ps_string(State) ->
    R = post_dir(State, #{<<"page_size">> => <<"50">>}, <<"intapi-t16-k4">>),
    ?assertEqual(400, maps:get(status, R), {case_id, <<"INT-16-PARAM-004">>, r, R}),
    ?assertEqual(<<"invalid_request">>, error_code(R)),
    ok.

t16_ws_negative(State) ->
    R = post_dir(State, #{<<"workspace_id">> => -1}, <<"intapi-t16-k5">>),
    ?assertEqual(400, maps:get(status, R), {case_id, <<"INT-16-PARAM-005">>, r, R}),
    ?assertEqual(<<"invalid_request">>, error_code(R)),
    ok.

t16_bad_cursor(State) ->
    R = post_dir(State, #{<<"cursor">> => <<"garbage-cursor-v2-not-signed">>}, <<"intapi-t16-k6">>),
    ?assertEqual(400, maps:get(status, R), {case_id, <<"INT-16-PARAM-006">>, r, R}),
    ?assertEqual(<<"invalid_request">>, error_code(R)),
    ok.

t16_ws_filter(State) ->
    Ws = intbe02_http_support:fixture(ws_a1, State),
    R = post_dir(State, #{<<"workspace_id">> => Ws}, <<"intapi-t16-k7">>),
    ?assertEqual(200, maps:get(status, R), {case_id, <<"INT-16-PARAM-007">>, r, R}),
    Json = json(R),
    lists:foreach(
        fun(Key) -> ?assert(maps:is_key(Key, Json), {field_missing, Key}) end,
        [<<"items">>, <<"has_more">>, <<"next_cursor">>]
    ),
    ok.

%%%===================================================================
%%% Helpers
%%%===================================================================

del(State, Body, IdemKey) ->
    send(State, <<"DELETE">>, ?PATH_BIND, Body, IdemKey).

post_dir(State, Body, IdemKey) ->
    send(State, <<"POST">>, ?PATH_DIRECTORY, Body, IdemKey).

send(State, Method, Path, Body, IdemKey) ->
    Headers = maps:merge(
        intbe02_sso_support:sys_headers(State),
        intbe02_http_support:idem(IdemKey)
    ),
    intbe02_http_support:http(maps:get(port, State), Method, Path, Body, Headers).

error_code(R) ->
    Error = maps:get(<<"error">>, jsone:decode(maps:get(body, R))),
    maps:get(<<"code">>, Error).

json(R) ->
    jsone:decode(maps:get(body, R)).
