%%% @doc P05b：INT-22 POST /files/governance（附件治理四 op）+ INT-23 GET
%%% /webhook/deliveries（投递查询）参数级真实 HTTP 集成测试（A1-d 缺口）。
%%%
%%% 断言基准 = handler/logic 实际行为（enterprise_asset_handler +
%%% enterprise_asset_retention_logic / enterprise_webhook_handler/_logic）：
%%%  * INT-22（幂等 required）：四 op 正例各挂独立 confirmed 文件——
%%%    set_retention → 200 retention_days 回显+retention_until 键+治理行
%%%    purge_state=live+审计 file.governance.op(detail.op)；hold → held=true
%%%    +DB hold_state='held'+hold_reason；release_hold → DB hold_state='none'；
%%%    purge → purged=true+purged_at 非空+DB purge_state='purged'；
%%%    语法面：缺 op/未知 op/缺 object_key/retention_days 0/3651/hold 缺
%%%    reason/reason 201B → 400 invalid_request；未知 object_key → 404
%%%    resource_not_found（file_not_confirmed no-oracle）；已 purged 再
%%%    purge → 400（终态）；缺幂等键 → 400；重放存证/异 body → 409；
%%%  * INT-23（幂等 not_required，R09 统一 system 腿语义）：valid 默认 → 200
%%%    items+page_size=20+has_more+next_cursor（无 summary，同 INT-53）；
%%%    page_size 0/51/非整数/垃圾 cursor → 400 invalid_request；**page/size
%%%    任一出现 → 400 cursor_required_v1（versioned 迁移码）**；status=dead →
%%%    200 过滤形；status=未知值 → 400 invalid_request（R09 严格枚举，CD-036 收口）。
%%%
%%% 载体：intbe02_sso_support setup（ibs_ 系统凭据 + binding→ORG_A）；
%%% setup 经 INT-52 自服务配置种 enterprise_webhook_config 行（INT-23
%%% delivery_ctx_tx 前提）；garage_mode=stub（meck 拦 httpc:request），每正例经
%%% presign→httpc PUT→confirm 造独立 confirmed 文件（client_upload_id 程序化
%%% 唯一 UUID 形）。
%%% 执行：`IMBOYENV=test EUNIT_CONFIG=config/sys.intapi-test.config
%%% make eunit t=enterprise_governance_deliveries_param_http_tests`。
-module(enterprise_governance_deliveries_param_http_tests).

-include_lib("eunit/include/eunit.hrl").

-define(PATH_GOVERNANCE, <<"/api/internal/v1/files/governance">>).
-define(PATH_DELIVERIES, <<"/api/internal/v1/webhook/deliveries">>).
%% INT-22 set_retention 幂等键（IDEM 两例复用）
-define(T22_KEY, <<"intapi-t22-k1">>).

%%%===================================================================
%%% Suite
%%%===================================================================

governance_deliveries_matrix_test_() ->
    {timeout, 900, {setup, fun setup/0, fun teardown/1, fun build_cases/1}}.

setup() ->
    %% R09：INT-22/23 套件统一迁移 system 腿（intbe02_sso_support setup）。
    State0 = intbe02_sso_support:setup_all(),
    ok = seed_webhook_config(State0),
    %% IDEM 三例共用同一 confirmed 文件（digest 按 body；同 key 异 body 才 409）
    GovFile = confirmed_file(State0),
    State0#{
        gov_object_key => maps:get(object_key, GovFile),
        gov_file_id => maps:get(file_id, GovFile)
    }.

teardown(State) ->
    intbe02_sso_support:teardown_all(State).

%% R09：system 腿 INT-23 投递列表要求 (org, system) 活配置存在（delivery_ctx_tx
%% 无配置 → 404，no-oracle）；种子一份配置（订阅本套件不会触发的
%% user.mapping.changed，避免 confirmed_file 产生额外投递噪声）。
seed_webhook_config(State) ->
    R = intbe02_http_support:with_public_dns(fun() ->
        intbe02_sso_support:sys_http(
            State,
            <<"PUT">>,
            <<"/api/internal/v1/integration/webhook">>,
            #{
                <<"url">> => <<"https://oa.customer.example.com/governance-bootstrap">>,
                <<"events">> => [<<"user.mapping.changed">>]
            },
            intbe02_http_support:idem(<<"gov-webhook-bootstrap">>)
        )
    end),
    ?assertEqual(200, maps:get(status, R), {seed_webhook_config, R}),
    ok.

build_cases(State) ->
    ok = intbe02_http_support:cover(<<"INT-22">>, State),
    ok = intbe02_http_support:cover(<<"INT-23">>, State),
    [
        %% ---- INT-22 治理四 op ----
        {<<"INT-22-PARAM-001 set_retention valid (extend 400d) -> 200 + row + audit">>, fun() ->
            t22_set_retention(State)
        end},
        {<<"INT-22-PARAM-002 hold valid -> 200 held + DB hold_state=held">>, fun() ->
            t22_hold(State)
        end},
        {<<"INT-22-PARAM-003 release_hold valid -> DB hold_state=none">>, fun() ->
            t22_release(State)
        end},
        {<<"INT-22-PARAM-004 purge valid (DB-seeded expired) -> 200 + DB terminal">>, fun() ->
            t22_purge(State)
        end},
        {<<"INT-22-PARAM-005 missing op -> 400 invalid_request">>, fun() ->
            t22_missing_op(State)
        end},
        {<<"INT-22-PARAM-006 unknown op -> 400 invalid_request">>, fun() ->
            t22_unknown_op(State)
        end},
        {<<"INT-22-PARAM-007 missing object_key -> 400 invalid_request">>, fun() ->
            t22_missing_key(State)
        end},
        {<<"INT-22-PARAM-008 retention_days 0 -> 400 invalid_request">>, fun() ->
            t22_retention_zero(State)
        end},
        {<<"INT-22-PARAM-009 retention_days 3651 (ABOVE_MAX) -> 400">>, fun() ->
            t22_retention_over(State)
        end},
        {<<"INT-22-PARAM-010 hold missing reason -> 400 invalid_request">>, fun() ->
            t22_hold_no_reason(State)
        end},
        {<<"INT-22-PARAM-011 hold reason 201B (ABOVE_MAX) -> 400">>, fun() ->
            t22_hold_long_reason(State)
        end},
        {<<"INT-22-PARAM-012 unknown object_key -> 404 resource_not_found">>, fun() ->
            t22_unknown_key(State)
        end},
        {<<"INT-22-PARAM-013 re-purge purged file -> 400 (terminal)">>, fun() ->
            t22_repurge(State)
        end},
        {<<"INT-22-PARAM-014 missing Idempotency-Key -> 400 invalid_request">>, fun() ->
            t22_no_idem(State)
        end},
        {<<"INT-22-PARAM-015 set_retention shrink (30d < default 365d) -> 400">>, fun() ->
            t22_shrink(State)
        end},
        {<<"INT-22-IDEM-001 same key same bytes replay -> stored response">>, fun() ->
            t22_idem_replay(State)
        end},
        {<<"INT-22-IDEM-002 same key different body -> 409 idempotency_conflict">>, fun() ->
            t22_idem_conflict(State)
        end},

        %% ---- INT-23 投递查询 ----
        {<<"INT-23-PARAM-001 valid defaults -> 200 page_size=20 + summary">>, fun() ->
            t23_valid(State)
        end},
        {<<"INT-23-PARAM-002 page_size 0 -> 400 invalid_request">>, fun() ->
            t23_ps_zero(State)
        end},
        {<<"INT-23-PARAM-003 page_size 51 (ABOVE_MAX 50) -> 400 invalid_request">>, fun() ->
            t23_ps_over(State)
        end},
        {<<"INT-23-PARAM-004 page_size non-integer -> 400 invalid_request">>, fun() ->
            t23_ps_string(State)
        end},
        {<<"INT-23-PARAM-005 page=1 (legacy) -> 400 cursor_required_v1">>, fun() ->
            t23_legacy_page(State)
        end},
        {<<"INT-23-PARAM-006 size=10 (legacy) -> 400 cursor_required_v1">>, fun() ->
            t23_legacy_size(State)
        end},
        {<<"INT-23-PARAM-007 garbage cursor -> 400 invalid_request">>, fun() ->
            t23_bad_cursor(State)
        end},
        {<<"INT-23-PARAM-008 status=dead -> 200 filter shape">>, fun() ->
            t23_status_dead(State)
        end},
        {<<"INT-23-PARAM-009 status unknown value -> 400 invalid_request (R09 strict)">>, fun() ->
            t23_status_unknown(State)
        end}
    ].

%%%===================================================================
%%% INT-22 治理
%%%===================================================================

t22_set_retention(State) ->
    %% 真值（r1 实证）：治理行 upsert 默认留存 365 天——set_retention 只可
    %% **延长**；valid 正例用 400d（>365）；缩短语义由 PARAM-015 单独钉
    ObjectKey = maps:get(gov_object_key, State),
    FileId = maps:get(gov_file_id, State),
    R =
        gov(
            State,
            #{
                <<"op">> => <<"set_retention">>,
                <<"object_key">> => ObjectKey,
                <<"retention_days">> => 400
            },
            ?T22_KEY
        ),
    ?assertEqual(200, maps:get(status, R), {case_id, <<"INT-22-PARAM-001">>, r, R}),
    Json = json(R),
    ?assertEqual(FileId, maps:get(<<"file_id">>, Json)),
    ?assertEqual(ObjectKey, maps:get(<<"object_key">>, Json)),
    ?assertEqual(400, maps:get(<<"retention_days">>, Json), {retention_echo, Json}),
    ?assertEqual(false, maps:get(<<"purged">>, Json)),
    ?assert(maps:is_key(<<"retention_until">>, Json)),
    %% DB：治理行 + 审计 file.governance.op(detail.op=set_retention)
    {ok, [Row]} =
        elib_pg:query(
            maps:get(conn, State),
            <<
                "SELECT purge_state, hold_state FROM enterprise_attachment_retention"
                " WHERE attachment_id = $1"
            >>,
            [FileId]
        ),
    ?assertEqual(<<"live">>, maps:get(<<"purge_state">>, Row)),
    ?assertEqual(<<"none">>, maps:get(<<"hold_state">>, Row)),
    {ok, [_]} =
        elib_pg:query(
            maps:get(conn, State),
            <<
                "SELECT id FROM enterprise_audit_event"
                " WHERE action = 'file.governance.op'"
                "   AND detail->>'op' = 'set_retention' AND resource_id = $1"
            >>,
            [FileId]
        ),
    ok.

t22_hold(State) ->
    #{object_key := ObjectKey, file_id := FileId} = confirmed_file(State),
    R =
        gov(
            State,
            #{
                <<"op">> => <<"hold">>,
                <<"object_key">> => ObjectKey,
                <<"reason">> => <<"intapi legal hold">>
            },
            <<"intapi-t22-k2">>
        ),
    ?assertEqual(200, maps:get(status, R), {case_id, <<"INT-22-PARAM-002">>, r, R}),
    Json = json(R),
    ?assertEqual(true, maps:get(<<"held">>, Json), {held_shape, Json}),
    {ok, [Row]} =
        elib_pg:query(
            maps:get(conn, State),
            <<
                "SELECT hold_state, hold_reason FROM enterprise_attachment_retention"
                " WHERE attachment_id = $1"
            >>,
            [FileId]
        ),
    ?assertEqual(<<"held">>, maps:get(<<"hold_state">>, Row)),
    ?assertEqual(<<"intapi legal hold">>, maps:get(<<"hold_reason">>, Row)),
    ok.

t22_release(State) ->
    #{object_key := ObjectKey, file_id := FileId} = confirmed_file(State),
    ok = hold_file(State, ObjectKey),
    R =
        gov(
            State,
            #{<<"op">> => <<"release_hold">>, <<"object_key">> => ObjectKey},
            <<"intapi-t22-k3">>
        ),
    ?assertEqual(200, maps:get(status, R), {case_id, <<"INT-22-PARAM-003">>, r, R}),
    {ok, [Row]} =
        elib_pg:query(
            maps:get(conn, State),
            <<
                "SELECT hold_state FROM enterprise_attachment_retention"
                " WHERE attachment_id = $1"
            >>,
            [FileId]
        ),
    ?assertEqual(<<"none">>, maps:get(<<"hold_state">>, Row)),
    ok.

t22_purge(State) ->
    %% 真值（r1 实证）：purge 前置=hold none **且 retention 到期**（fresh 文件
    %% 默认 365d 不可 purge）→ DB 种过期后 purge（同 INT-14 issue_tx 种子法）
    #{object_key := ObjectKey, file_id := FileId} = confirmed_file(State),
    ok = expire_retention(State, FileId),
    R =
        gov(
            State,
            #{<<"op">> => <<"purge">>, <<"object_key">> => ObjectKey},
            <<"intapi-t22-k4">>
        ),
    ?assertEqual(200, maps:get(status, R), {case_id, <<"INT-22-PARAM-004">>, r, R}),
    Json = json(R),
    ?assertEqual(true, maps:get(<<"purged">>, Json)),
    ?assert(maps:get(<<"purged_at">>, Json) =/= null, {purged_at_missing, Json}),
    {ok, [Row]} =
        elib_pg:query(
            maps:get(conn, State),
            <<
                "SELECT purge_state FROM enterprise_attachment_retention"
                " WHERE attachment_id = $1"
            >>,
            [FileId]
        ),
    ?assertEqual(<<"purged">>, maps:get(<<"purge_state">>, Row)),
    ok.

t22_missing_op(State) ->
    #{object_key := ObjectKey} = confirmed_file(State),
    R = gov(State, #{<<"object_key">> => ObjectKey}, <<"intapi-t22-k5">>),
    ?assertEqual(400, maps:get(status, R), {case_id, <<"INT-22-PARAM-005">>, r, R}),
    ?assertEqual(<<"invalid_request">>, error_code(R)),
    ok.

t22_unknown_op(State) ->
    #{object_key := ObjectKey} = confirmed_file(State),
    R =
        gov(
            State,
            #{<<"op">> => <<"explode">>, <<"object_key">> => ObjectKey},
            <<"intapi-t22-k6">>
        ),
    ?assertEqual(400, maps:get(status, R), {case_id, <<"INT-22-PARAM-006">>, r, R}),
    ?assertEqual(<<"invalid_request">>, error_code(R)),
    ok.

t22_missing_key(State) ->
    R =
        gov(
            State,
            #{<<"op">> => <<"set_retention">>, <<"retention_days">> => 30},
            <<"intapi-t22-k7">>
        ),
    ?assertEqual(400, maps:get(status, R), {case_id, <<"INT-22-PARAM-007">>, r, R}),
    ?assertEqual(<<"invalid_request">>, error_code(R)),
    ok.

t22_retention_zero(State) ->
    #{object_key := ObjectKey} = confirmed_file(State),
    R =
        gov(
            State,
            #{
                <<"op">> => <<"set_retention">>,
                <<"object_key">> => ObjectKey,
                <<"retention_days">> => 0
            },
            <<"intapi-t22-k8">>
        ),
    ?assertEqual(400, maps:get(status, R), {case_id, <<"INT-22-PARAM-008">>, r, R}),
    ?assertEqual(<<"invalid_request">>, error_code(R)),
    ok.

t22_retention_over(State) ->
    #{object_key := ObjectKey} = confirmed_file(State),
    R =
        gov(
            State,
            #{
                <<"op">> => <<"set_retention">>,
                <<"object_key">> => ObjectKey,
                <<"retention_days">> => 3651
            },
            <<"intapi-t22-k9">>
        ),
    ?assertEqual(400, maps:get(status, R), {case_id, <<"INT-22-PARAM-009">>, r, R}),
    ?assertEqual(<<"invalid_request">>, error_code(R)),
    ok.

t22_hold_no_reason(State) ->
    #{object_key := ObjectKey} = confirmed_file(State),
    R =
        gov(
            State,
            #{<<"op">> => <<"hold">>, <<"object_key">> => ObjectKey},
            <<"intapi-t22-k10">>
        ),
    ?assertEqual(400, maps:get(status, R), {case_id, <<"INT-22-PARAM-010">>, r, R}),
    ?assertEqual(<<"invalid_request">>, error_code(R)),
    ok.

t22_hold_long_reason(State) ->
    #{object_key := ObjectKey} = confirmed_file(State),
    R =
        gov(
            State,
            #{
                <<"op">> => <<"hold">>,
                <<"object_key">> => ObjectKey,
                <<"reason">> => binary:copy(<<"r">>, 201)
            },
            <<"intapi-t22-k11">>
        ),
    ?assertEqual(400, maps:get(status, R), {case_id, <<"INT-22-PARAM-011">>, r, R}),
    ?assertEqual(<<"invalid_request">>, error_code(R)),
    ok.

t22_unknown_key(State) ->
    %% 未 confirm 的 object_key → no-oracle 404（不泄露存在性）
    R =
        gov(
            State,
            #{
                <<"op">> => <<"set_retention">>,
                <<"object_key">> => <<"eoa/never-confirmed.txt">>,
                <<"retention_days">> => 30
            },
            <<"intapi-t22-k12">>
        ),
    ?assertEqual(404, maps:get(status, R), {case_id, <<"INT-22-PARAM-012">>, r, R}),
    ?assertEqual(<<"resource_not_found">>, error_code(R)),
    ok.

t22_repurge(State) ->
    #{object_key := ObjectKey, file_id := FileId} = confirmed_file(State),
    ok = expire_retention(State, FileId),
    R1 =
        gov(
            State,
            #{<<"op">> => <<"purge">>, <<"object_key">> => ObjectKey},
            <<"intapi-t22-k13a">>
        ),
    ?assertEqual(200, maps:get(status, R1), {first_purge, R1}),
    R2 =
        gov(
            State,
            #{<<"op">> => <<"purge">>, <<"object_key">> => ObjectKey},
            <<"intapi-t22-k13b">>
        ),
    ?assertEqual(400, maps:get(status, R2), {case_id, <<"INT-22-PARAM-013">>, r, R2}),
    ?assertEqual(<<"invalid_request">>, error_code(R2)),
    ok.

t22_no_idem(State) ->
    #{object_key := ObjectKey} = confirmed_file(State),
    Headers = intbe02_sso_support:sys_headers(State),
    R =
        intbe02_http_support:http(
            maps:get(port, State),
            <<"POST">>,
            ?PATH_GOVERNANCE,
            #{
                <<"op">> => <<"set_retention">>,
                <<"object_key">> => ObjectKey,
                <<"retention_days">> => 30
            },
            Headers
        ),
    ?assertEqual(400, maps:get(status, R), {case_id, <<"INT-22-PARAM-014">>, r, R}),
    ?assertEqual(<<"invalid_request">>, error_code(R)),
    ok.

t22_idem_replay(State) ->
    %% 重放 PARAM-001 的 key+字节同 body（同 gov 文件）→ 存证原样回放
    ObjectKey = maps:get(gov_object_key, State),
    FileId = maps:get(gov_file_id, State),
    Body =
        #{
            <<"op">> => <<"set_retention">>,
            <<"object_key">> => ObjectKey,
            <<"retention_days">> => 400
        },
    R1 = gov(State, Body, ?T22_KEY),
    ?assertEqual(200, maps:get(status, R1), {first_call, R1}),
    Body1 = maps:get(body, R1),
    R2 = gov(State, Body, ?T22_KEY),
    ?assertEqual(200, maps:get(status, R2), {replay_status, R2}),
    ?assertEqual(Body1, maps:get(body, R2), {replay_body_differs, R1, R2}),
    ok.

t22_idem_conflict(State) ->
    %% 同 key（PARAM-001 已存证）异 body（400d→500d）→ digest 冲突 409
    ObjectKey = maps:get(gov_object_key, State),
    R =
        gov(
            State,
            #{
                <<"op">> => <<"set_retention">>,
                <<"object_key">> => ObjectKey,
                <<"retention_days">> => 500
            },
            ?T22_KEY
        ),
    ?assertEqual(409, maps:get(status, R), {case_id, <<"INT-22-IDEM-002">>, r, R}),
    ?assertEqual(<<"idempotency_conflict">>, error_code(R)),
    ok.

t22_shrink(State) ->
    %% 真值（r1 实证）：治理行 upsert 默认留存 365 天，set_retention 30d
    %% 属缩短 → extend_tx retention_shrink_rejected → 400 invalid_request
    %% （extend-only 语义钉死）
    #{object_key := ObjectKey} = confirmed_file(State),
    R =
        gov(
            State,
            #{
                <<"op">> => <<"set_retention">>,
                <<"object_key">> => ObjectKey,
                <<"retention_days">> => 30
            },
            <<"intapi-t22-k15">>
        ),
    ?assertEqual(400, maps:get(status, R), {case_id, <<"INT-22-PARAM-015">>, r, R}),
    ?assertEqual(<<"invalid_request">>, error_code(R)),
    ok.

%%%===================================================================
%%% INT-23 投递查询
%%%===================================================================

t23_valid(State) ->
    R = get_qs(State, <<"">>),
    ?assertEqual(200, maps:get(status, R), {case_id, <<"INT-23-PARAM-001">>, r, R}),
    Json = json(R),
    lists:foreach(
        fun(Key) -> ?assert(maps:is_key(Key, Json), {field_missing, Key}) end,
        [<<"items">>, <<"page_size">>, <<"has_more">>, <<"next_cursor">>]
    ),
    ?assertEqual(20, maps:get(<<"page_size">>, Json)),
    %% R09 统一 system 语义：信封键集封闭（无 summary——见 system 族契约）。
    ?assertNot(maps:is_key(<<"summary">>, Json)),
    ok.

t23_ps_zero(State) ->
    R = get_qs(State, <<"?page_size=0">>),
    ?assertEqual(400, maps:get(status, R), {case_id, <<"INT-23-PARAM-002">>, r, R}),
    ?assertEqual(<<"invalid_request">>, error_code(R)),
    ok.

t23_ps_over(State) ->
    R = get_qs(State, <<"?page_size=51">>),
    ?assertEqual(400, maps:get(status, R), {case_id, <<"INT-23-PARAM-003">>, r, R}),
    ?assertEqual(<<"invalid_request">>, error_code(R)),
    ok.

t23_ps_string(State) ->
    R = get_qs(State, <<"?page_size=abc">>),
    ?assertEqual(400, maps:get(status, R), {case_id, <<"INT-23-PARAM-004">>, r, R}),
    ?assertEqual(<<"invalid_request">>, error_code(R)),
    ok.

t23_legacy_page(State) ->
    %% legacy offset 参数禁用（versioned 迁移码，双侧守门）
    R = get_qs(State, <<"?page=1">>),
    ?assertEqual(400, maps:get(status, R), {case_id, <<"INT-23-PARAM-005">>, r, R}),
    ?assertEqual(<<"cursor_required_v1">>, error_code(R)),
    ok.

t23_legacy_size(State) ->
    R = get_qs(State, <<"?size=10">>),
    ?assertEqual(400, maps:get(status, R), {case_id, <<"INT-23-PARAM-006">>, r, R}),
    ?assertEqual(<<"cursor_required_v1">>, error_code(R)),
    ok.

t23_bad_cursor(State) ->
    R = get_qs(State, <<"?cursor=garbage-not-signed">>),
    ?assertEqual(400, maps:get(status, R), {case_id, <<"INT-23-PARAM-007">>, r, R}),
    ?assertEqual(<<"invalid_request">>, error_code(R)),
    ok.

t23_status_dead(State) ->
    R = get_qs(State, <<"?status=dead">>),
    ?assertEqual(200, maps:get(status, R), {case_id, <<"INT-23-PARAM-008">>, r, R}),
    Json = json(R),
    lists:foreach(
        fun(Key) -> ?assert(maps:is_key(Key, Json), {field_missing, Key}) end,
        [<<"items">>, <<"page_size">>, <<"has_more">>, <<"next_cursor">>]
    ),
    ok.

t23_status_unknown(State) ->
    %% R09 接口语义清理：status 过滤严格枚举（与 OpenAPI enum 对齐）——
    %% 未知值 400 invalid_request（不再静默折 undefined 不过滤，CD-036 收口）。
    R = get_qs(State, <<"?status=definitely-not-a-status">>),
    ?assertEqual(400, maps:get(status, R), {case_id, <<"INT-23-PARAM-009">>, r, R}),
    ?assertEqual(<<"invalid_request">>, error_code(R)),
    ok.

%%%===================================================================
%%% Helpers
%%%===================================================================

%% 程序化唯一 UUID 形 client_upload_id（8-4-4-4-12 hex；B 过长取尾 N 位）
uuid() ->
    B = integer_to_binary(erlang:unique_integer([positive]), 16),
    Head = pad_left(B, 8),
    Tail = pad_left(B, 12),
    <<Head/binary, "-bbbb-cccc-dddd-", Tail/binary>>.

pad_left(Bin, N) ->
    L = byte_size(Bin),
    case L >= N of
        true -> binary:part(Bin, L - N, N);
        false -> <<(binary:copy(<<"0">>, N - L))/binary, Bin/binary>>
    end.

%% presign → httpc PUT（stub 拦截存储）→ confirm → #{object_key, file_id}
confirmed_file(State) ->
    Uuid = uuid(),
    Reg =
        post(
            State,
            <<"/api/internal/v1/files/presign">>,
            #{
                <<"file_name">> => <<"intapi-gov.txt">>,
                <<"mime_type">> => <<"text/plain">>,
                <<"client_upload_id">> => Uuid
            },
            <<"intapi-gov-reg-", Uuid/binary>>
        ),
    ?assertEqual(200, maps:get(status, Reg), {presign_leg, Reg}),
    Json = json(Reg),
    PutUrl = binary_to_list(maps:get(<<"put_url">>, Json)),
    ObjectKey = maps:get(<<"object_key">>, Json),
    {ok, _} =
        httpc:request(
            put,
            {PutUrl, [{"Content-Type", "text/plain"}], "text/plain", <<"gov bytes">>},
            [],
            []
        ),
    CR =
        post(
            State,
            <<"/api/internal/v1/files/confirm">>,
            #{<<"object_key">> => ObjectKey},
            <<"intapi-gov-cfm-", Uuid/binary>>
        ),
    ?assertEqual(200, maps:get(status, CR), {confirm_leg, CR}),
    CJ = json(CR),
    #{object_key => ObjectKey, file_id => maps:get(<<"file_id">>, CJ)}.

%% DB 种过期（purge 前置=retention 到期；HTTP 无自然到期路径）。真值（r2/r3
%% 实证）：migration 00000140 触发器 trg_efapi_attachment_retention_guard 同时
%% 拦 UPDATE 缩短与 DELETE（均 23514）→ 本助手以 DISABLE TRIGGER 包裹 UPDATE
%% 种过期、随后 ENABLE 恢复（disposable 库属主即本测试 PG 用户；恢复即还原
%% 触发器状态，不留现场）
expire_retention(State, FileId) ->
    Conn = maps:get(conn, State),
    {ok, _} =
        elib_pg:query(
            Conn,
            <<
                "ALTER TABLE enterprise_attachment_retention"
                " DISABLE TRIGGER trg_efapi_attachment_retention_guard"
            >>,
            []
        ),
    try
        {ok, _} =
            elib_pg:query(
                Conn,
                <<
                    "UPDATE enterprise_attachment_retention"
                    " SET retention_until = NOW() - INTERVAL '1 hour', updated_at = NOW()"
                    " WHERE attachment_id = $1"
                >>,
                [FileId]
            )
    after
        {ok, _} =
            elib_pg:query(
                Conn,
                <<
                    "ALTER TABLE enterprise_attachment_retention"
                    " ENABLE TRIGGER trg_efapi_attachment_retention_guard"
                >>,
                []
            )
    end,
    ok.

hold_file(State, ObjectKey) ->
    R =
        gov(
            State,
            #{
                <<"op">> => <<"hold">>,
                <<"object_key">> => ObjectKey,
                <<"reason">> => <<"temp hold">>
            },
            <<"intapi-gov-hold-", ObjectKey/binary>>
        ),
    ?assertEqual(200, maps:get(status, R), {hold_leg, R}),
    ok.

gov(State, Body, IdemKey) ->
    post(State, ?PATH_GOVERNANCE, Body, IdemKey).

get_qs(State, Qs) ->
    Headers = intbe02_sso_support:sys_headers(State),
    intbe02_http_support:http(
        maps:get(port, State), <<"GET">>, <<?PATH_DELIVERIES/binary, Qs/binary>>, #{}, Headers
    ).

post(State, Path, Body, IdemKey) ->
    Headers = maps:merge(
        intbe02_sso_support:sys_headers(State),
        intbe02_http_support:idem(IdemKey)
    ),
    intbe02_http_support:http(maps:get(port, State), <<"POST">>, Path, Body, Headers).

error_code(R) ->
    Error = maps:get(<<"error">>, jsone:decode(maps:get(body, R))),
    maps:get(<<"code">>, Error).

json(R) ->
    jsone:decode(maps:get(body, R)).
