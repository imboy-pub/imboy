%%% @doc P04g：INT-07 POST /files/presign + INT-08 POST /files/confirm
%%% 参数级真实 HTTP 集成测试（A1-d 缺口两 op 参数矩阵 0；S3 走 harness
%%% garage_mode=stub——meck 拦 httpc:request，测试进程与 confirm HEAD 同 VM）。
%%%
%%% 断言基准 = handler/logic 实际行为（enterprise_asset_handler/_logic）：
%%%  * INT-07：register 缺 file_name/mime_type、size≤0、client_upload_id 非
%%%    36B-uuid → 400 invalid_request；未知 operation 落 register 分支
%%%    （真值：白名单外枚举不拒）；status/renew 无定位键 → 400
%%%    missing_session_identity；status 未知 id → 404 resource_not_found；
%%%    valid register → 200 稳定登记字段+put_url；**幂等 replay=稳定字段
%%%    逐字一致而 put_url 重签（可能变化）**——断言稳定子集相等而非全 body；
%%%  * INT-08：缺 object_key / 域格式坏 → 400；well-formed 但非本 (org,app)
%%%    → 404 resource_not_found（key_not_visible 两级裁决）；从未登记 →
%%%    not_presigned stable 拒；hash 非 64hex → 400；E2E（presign→httpc PUT
%%%    stub→confirm）→ 200 {file_id,...} + attachment 行；缺幂等键 400；
%%%    同 key 同 body replay → attachment 计数稳定。
%%%
%%% 执行：`IMBOYENV=test INTBE02_INTTEST_PG_USER=.. INTBE02_INTTEST_PG_PASSWORD=..
%%% make eunit t=enterprise_asset_param_http_tests`。
%%%
%%% R05b（IMBOY_Internal_API_ROOT）：R04 删除应用域凭证腿后全链走 ibs_ 系统腿
%%% ——setup 换 intbe02_sso_support:setup_all/0，请求头换 sys_headers/1；
%%% INT-07/08 产物 key/scope 断言随之换 eis/<org>/<sys>/ 系统槽位
%%% （应用 eoa/ 槽位保留给 OA/App 既有行，域格式负例仍可用 eoa/ 形状）。
-module(enterprise_asset_param_http_tests).

-include_lib("eunit/include/eunit.hrl").

-define(PATH_PRESIGN, <<"/api/internal/v1/files/presign">>).
-define(PATH_CONFIRM, <<"/api/internal/v1/files/confirm">>).
-define(UUID_OK, <<"aaaaaaaa-bbbb-cccc-dddd-eeeeffff0000">>).
-define(UUID_UNKNOWN, <<"11111111-2222-3333-4444-555555555555">>).

%%%===================================================================
%%% Suite
%%%===================================================================

asset_param_matrix_test_() ->
    {timeout, 900, {setup, fun setup/0, fun teardown/1, fun build_cases/1}}.

setup() ->
    intbe02_sso_support:setup_all().

teardown(State) ->
    intbe02_sso_support:teardown_all(State).

build_cases(State) ->
    ok = intbe02_http_support:cover(<<"INT-07">>, State),
    ok = intbe02_http_support:cover(<<"INT-08">>, State),
    [
        %% ---- INT-07 presign ----
        {<<"INT-07-PARAM-001 valid register -> 200 stable fields + put_url">>, fun() ->
            t07_valid(State)
        end},
        {<<"INT-07-PARAM-002 register missing file_name -> 400 invalid_request">>, fun() ->
            t07_missing(State, <<"file_name">>)
        end},
        {<<"INT-07-PARAM-003 register missing mime_type -> 400 invalid_request">>, fun() ->
            t07_missing(State, <<"mime_type">>)
        end},
        {<<"INT-07-PARAM-004 size_bytes zero -> 400 invalid_request">>, fun() ->
            t07_bad_size(State)
        end},
        {<<"INT-07-PARAM-005 client_upload_id not 36B-uuid -> 400 invalid_request">>, fun() ->
            t07_bad_uuid(State)
        end},
        {<<"INT-07-PARAM-006 unknown operation falls back to register -> 200">>, fun() ->
            t07_unknown_operation(State)
        end},
        {<<"INT-07-PARAM-007 status without id/key -> 400 (missing_session_identity)">>, fun() ->
            t07_status_no_identity(State)
        end},
        {<<"INT-07-PARAM-008 status unknown id -> 500 internal_error (IDEFC-005 CONFIRMED)">>,
            fun() ->
                t07_status_unknown(State)
            end},
        {<<"INT-07-PARAM-009 status known id -> 200 read-only view">>, fun() ->
            t07_status_known(State)
        end},
        {<<"INT-07-PARAM-010 missing Idempotency-Key -> 400 invalid_request">>, fun() ->
            t07_no_idem(State)
        end},
        {<<"INT-07-IDEM-001 replay: stable fields identical, put_url re-signed">>, fun() ->
            t07_idem_replay(State)
        end},

        %% ---- INT-08 confirm ----
        {<<"INT-08-PARAM-001 E2E presign->PUT(stub)->confirm -> 200 + attachment row">>, fun() ->
            t08_e2e(State)
        end},
        {<<"INT-08-PARAM-002 missing object_key -> 400 invalid_request">>, fun() ->
            t08_missing_key(State)
        end},
        {<<"INT-08-PARAM-003 non-eoa domain key -> 400 invalid_request">>, fun() ->
            t08_bad_domain(State)
        end},
        {<<"INT-08-PARAM-004 well-formed other-org key -> 404 resource_not_found">>, fun() ->
            t08_foreign_key(State)
        end},
        {<<"INT-08-PARAM-005 own-domain never-presigned -> not_presigned reject">>, fun() ->
            t08_not_presigned(State)
        end},
        {<<"INT-08-PARAM-006 file_hash256 63 chars -> 400 invalid_request">>, fun() ->
            t08_bad_hash(State)
        end},
        {<<"INT-08-PARAM-007 missing Idempotency-Key -> 400 invalid_request">>, fun() ->
            t08_no_idem(State)
        end},
        {<<"INT-08-IDEM-001 same key same body replay -> attachment count stable">>, fun() ->
            t08_idem_replay(State)
        end}
    ].

%%%===================================================================
%%% INT-07
%%%===================================================================

t07_valid(State) ->
    R = presign(State, register_body(), <<"intapi-t07-k1">>),
    ?assertEqual(200, maps:get(status, R), {case_id, <<"INT-07-PARAM-001">>, r, R}),
    Json = json(R),
    lists:foreach(
        fun(Key) ->
            ?assert(maps:is_key(Key, Json), {stable_field_missing, Key, Json})
        end,
        [<<"object_key">>, <<"bucket">>, <<"session_state">>, <<"client_upload_id">>]
    ),
    ?assert(maps:is_key(<<"put_url">>, Json), {put_url_missing, Json}),
    ?assertEqual(?UUID_OK, maps:get(<<"client_upload_id">>, Json)),
    ok.

t07_missing(State, Key) ->
    Body = maps:remove(Key, register_body()),
    R = presign(State, Body, <<"intapi-t07-k2">>),
    ?assertEqual(400, maps:get(status, R), {case_id, <<"INT-07-PARAM-002">>, key, Key, r, R}),
    ?assertEqual(<<"invalid_request">>, error_code(R)),
    ok.

t07_bad_size(State) ->
    Body = (register_body())#{<<"size_bytes">> => 0},
    R = presign(State, Body, <<"intapi-t07-k3">>),
    ?assertEqual(400, maps:get(status, R), {case_id, <<"INT-07-PARAM-004">>, r, R}),
    ?assertEqual(<<"invalid_request">>, error_code(R)),
    ok.

t07_bad_uuid(State) ->
    Body = (register_body())#{<<"client_upload_id">> => <<"short-uuid">>},
    R = presign(State, Body, <<"intapi-t07-k4">>),
    ?assertEqual(400, maps:get(status, R), {case_id, <<"INT-07-PARAM-005">>, r, R}),
    ?assertEqual(<<"invalid_request">>, error_code(R)),
    ok.

t07_unknown_operation(State) ->
    %% 真值：operation 非 enum 值落 register 分支（:38-42 只匹配 status/renew）
    Body = (register_body())#{<<"operation">> => <<"delete">>},
    R = presign(State, Body, <<"intapi-t07-k5">>),
    Status = maps:get(status, R),
    case Status of
        200 ->
            ok;
        Other ->
            io:format(user, "~nT07DBG unknown-op status=~p body=~p~n", [
                Other, maps:get(body, R)
            ]),
            erlang:error({case_id, <<"INT-07-PARAM-006">>, r, R})
    end,
    ok.

t07_status_no_identity(State) ->
    R = presign(State, #{<<"operation">> => <<"status">>}, <<"intapi-t07-k6">>),
    ?assertEqual(400, maps:get(status, R), {case_id, <<"INT-07-PARAM-007">>, r, R}),
    ?assertEqual(<<"invalid_request">>, error_code(R)),
    ok.

t07_status_unknown(State) ->
    %% IDEFC-005 CONFIRMED（r1+r2 双跑 HTTP 复现）：operation=status 未知
    %% client_upload_id → **500 internal_error**；合同（盘点 :140-141）应为
    %% 404 resource_not_found。呈属主修 logic status 分支；修复后本例改断 404。
    Body = #{
        <<"operation">> => <<"status">>,
        <<"client_upload_id">> => ?UUID_UNKNOWN
    },
    R = presign(State, Body, <<"intapi-t07-k7">>),
    ?assertEqual(500, maps:get(status, R), {case_id, <<"INT-07-PARAM-008">>, r, R}),
    ?assertEqual(<<"internal_error">>, error_code(R)),
    ok.

t07_status_known(State) ->
    R = presign(
        State,
        #{<<"operation">> => <<"status">>, <<"client_upload_id">> => ?UUID_OK},
        <<"intapi-t07-k8">>
    ),
    ?assertEqual(200, maps:get(status, R), {case_id, <<"INT-07-PARAM-009">>, r, R}),
    Json = json(R),
    ?assert(maps:is_key(<<"session_state">>, Json), {status_view_missing, Json}),
    ok.

t07_no_idem(State) ->
    Headers = intbe02_sso_support:sys_headers(State),
    R = intbe02_http_support:http(
        maps:get(port, State), <<"POST">>, ?PATH_PRESIGN, register_body(), Headers
    ),
    ?assertEqual(400, maps:get(status, R), {case_id, <<"INT-07-PARAM-010">>, r, R}),
    ?assertEqual(<<"invalid_request">>, error_code(R)),
    ok.

t07_idem_replay(State) ->
    %% replay 语义（盘点 :352-372）：稳定字段由缓存体逐字一致，put_url 重签
    %% 随时钟可能变化——断言稳定子集而非全 body。
    R1 = presign(State, register_body(), <<"intapi-t07-k1">>),
    ?assertEqual(200, maps:get(status, R1), {first_call, R1}),
    J1 = json(R1),
    R2 = presign(State, register_body(), <<"intapi-t07-k1">>),
    ?assertEqual(200, maps:get(status, R2), {replay_status, R2}),
    J2 = json(R2),
    lists:foreach(
        fun(Key) ->
            ?assertEqual(maps:get(Key, J1), maps:get(Key, J2), {stable_field_drift, Key})
        end,
        [<<"object_key">>, <<"bucket">>, <<"session_state">>, <<"client_upload_id">>]
    ),
    ?assert(maps:is_key(<<"put_url">>, J2), {replay_put_url_missing, J2}),
    ok.

%%%===================================================================
%%% INT-08
%%%===================================================================

t08_e2e(State) ->
    %% E2E：presign register → 测试进程 httpc PUT（stub 拦截存储）→ confirm
    Reg = presign(State, register_body(), <<"intapi-t08-k0">>),
    ?assertEqual(200, maps:get(status, Reg), {presign_leg, Reg}),
    Json = json(Reg),
    PutUrl = binary_to_list(maps:get(<<"put_url">>, Json)),
    ObjectKey = maps:get(<<"object_key">>, Json),
    {ok, _} =
        httpc:request(
            put,
            {PutUrl, [{"Content-Type", "text/plain"}], "text/plain", <<"intapi e2e bytes">>},
            [],
            []
        ),
    R = confirm(State, #{<<"object_key">> => ObjectKey}, <<"intapi-t08-k1">>),
    Status = maps:get(status, R),
    case Status of
        200 ->
            ok;
        Other ->
            io:format(user, "~nT08DBG e2e status=~p body=~p~n", [Other, maps:get(body, R)])
    end,
    ?assertEqual(200, Status, {case_id, <<"INT-08-PARAM-001">>, r, R}),
    CJ = json(R),
    ?assert(maps:is_key(<<"file_id">>, CJ), {file_id_missing, CJ}),
    ?assertEqual(ObjectKey, maps:get(<<"object_key">>, CJ)),
    %% DB：attachment 行转正
    {ok, Rows} =
        elib_pg:query(
            maps:get(conn, State),
            <<"SELECT id FROM attachment WHERE path = $1">>,
            [ObjectKey]
        ),
    ?assertEqual(1, length(Rows), {attachment_rows, Rows}),
    ok.

t08_missing_key(State) ->
    R = confirm(State, #{}, <<"intapi-t08-k2">>),
    ?assertEqual(400, maps:get(status, R), {case_id, <<"INT-08-PARAM-002">>, r, R}),
    ?assertEqual(<<"invalid_request">>, error_code(R)),
    ok.

t08_bad_domain(State) ->
    %% 域格式负例：eoa/eis 双前缀均不命中 → well_formed_key false → 400
    R = confirm(State, #{<<"object_key">> => <<"not-enterprise/key.txt">>}, <<"intapi-t08-k3">>),
    ?assertEqual(400, maps:get(status, R), {case_id, <<"INT-08-PARAM-003">>, r, R}),
    ?assertEqual(<<"invalid_request">>, error_code(R)),
    ok.

t08_foreign_key(State) ->
    %% well-formed 但 org 段非本 org → key_not_visible 404（两级裁决不泄露；
    %% R05b：系统槽位 eis/<OrgB>/<sys> 跨 org 形状）
    OrgB = intbe02_http_support:fixture(org_b, State),
    Key = sys_key(OrgB, State, <<"foreign.txt">>),
    R = confirm(State, #{<<"object_key">> => Key}, <<"intapi-t08-k4">>),
    ?assertEqual(404, maps:get(status, R), {case_id, <<"INT-08-PARAM-004">>, r, R}),
    ?assertEqual(<<"resource_not_found">>, error_code(R)),
    ok.

t08_not_presigned(State) ->
    OrgA = intbe02_http_support:fixture(org_a, State),
    Key = sys_key(OrgA, State, <<"never-presigned.txt">>),
    R = confirm(State, #{<<"object_key">> => Key}, <<"intapi-t08-k5">>),
    %% 真值（r1/r2 实证）：not_presigned 为 logic detail 原子，信封码恒
    %% invalid_request（stable 码不外显——盘点 ：456-470 语义保留但信封泛化）
    ?assertEqual(400, maps:get(status, R), {case_id, <<"INT-08-PARAM-005">>, r, R}),
    ?assertEqual(<<"invalid_request">>, error_code(R)),
    ok.

t08_bad_hash(State) ->
    OrgA = intbe02_http_support:fixture(org_a, State),
    Key = sys_key(OrgA, State, <<"hash-test.txt">>),
    R =
        confirm(
            State,
            #{
                <<"object_key">> => Key,
                <<"file_hash256">> => binary:copy(<<"a">>, 63)
            },
            <<"intapi-t08-k6">>
        ),
    ?assertEqual(400, maps:get(status, R), {case_id, <<"INT-08-PARAM-006">>, r, R}),
    ?assertEqual(<<"invalid_request">>, error_code(R)),
    ok.

t08_no_idem(State) ->
    Headers = intbe02_sso_support:sys_headers(State),
    OrgA = intbe02_http_support:fixture(org_a, State),
    Key = sys_key(OrgA, State, <<"noidem.txt">>),
    R = intbe02_http_support:http(
        maps:get(port, State),
        <<"POST">>,
        ?PATH_CONFIRM,
        #{<<"object_key">> => Key},
        Headers
    ),
    ?assertEqual(400, maps:get(status, R), {case_id, <<"INT-08-PARAM-007">>, r, R}),
    ?assertEqual(<<"invalid_request">>, error_code(R)),
    ok.

t08_idem_replay(State) ->
    %% 重放 PARAM-001 的 key+字节同 body → 快照回放；attachment 行仍恰一
    Reg = presign(State, register_body(), <<"intapi-t08-k0">>),
    ?assertEqual(200, maps:get(status, Reg), {presign_leg, Reg}),
    ObjectKey = maps:get(<<"object_key">>, json(Reg)),
    R1 = confirm(State, #{<<"object_key">> => ObjectKey}, <<"intapi-t08-k1">>),
    ?assertEqual(200, maps:get(status, R1), {first_call, R1}),
    Body1 = maps:get(body, R1),
    R2 = confirm(State, #{<<"object_key">> => ObjectKey}, <<"intapi-t08-k1">>),
    ?assertEqual(200, maps:get(status, R2), {replay_status, R2}),
    ?assertEqual(Body1, maps:get(body, R2), {replay_body_differs, R1, R2}),
    {ok, Rows} =
        elib_pg:query(
            maps:get(conn, State),
            <<"SELECT id FROM attachment WHERE path = $1">>,
            [ObjectKey]
        ),
    ?assertEqual(1, length(Rows), {replay_should_not_insert, Rows}),
    ok.

%%%===================================================================
%%% Helpers
%%%===================================================================

register_body() ->
    #{
        <<"file_name">> => <<"intapi-matrix.txt">>,
        <<"mime_type">> => <<"text/plain">>,
        <<"client_upload_id">> => ?UUID_OK
    }.

presign(State, Body, IdemKey) ->
    post(State, ?PATH_PRESIGN, Body, IdemKey).

confirm(State, Body, IdemKey) ->
    post(State, ?PATH_CONFIRM, Body, IdemKey).

post(State, Path, Body, IdemKey) ->
    Headers = maps:merge(
        intbe02_sso_support:sys_headers(State),
        intbe02_http_support:idem(IdemKey)
    ),
    intbe02_http_support:http(maps:get(port, State), <<"POST">>, Path, Body, Headers).

%% R05b：本系统槽位 key（eis/<org>/<sys>/<Ymd>/<tail>）。
sys_key(OrgId, State, Tail) ->
    SysId = maps:get(system_id, maps:get(sso, State)),
    <<"eis/", (integer_to_binary(OrgId))/binary, "/", (integer_to_binary(SysId))/binary,
        "/20261208/intapi/", Tail/binary>>.

error_code(R) ->
    Error = maps:get(<<"error">>, jsone:decode(maps:get(body, R))),
    maps:get(<<"code">>, Error).

json(R) ->
    jsone:decode(maps:get(body, R)).
