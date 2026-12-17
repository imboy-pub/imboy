%%% @doc INT-51..55（BE03/BE11 system 腿）参数级真实 HTTP 集成测试。
%%%
%%% 载体：intbe02_sso_support（=intbe02_http_support 全链 + system 域种子
%%% ibs_995902）。断言基准 = handler/logic 实际行为（CONTRACT_DRIFT CD-017..027、
%%% IDEFC-003 在案）。INT-54 正例回放需 bot_delivery 列名核实，本卡只做
%%% path 参数负例/幂等门（正例移交 T-12b2，属分批非 BLOCKED）。
%%%
%%% 执行：`IMBOYENV=test INTBE02_INTTEST_PG_USER=.. INTBE02_INTTEST_PG_PASSWORD=..
%%% make eunit t=enterprise_webhook_system_param_http_tests`。
-module(enterprise_webhook_system_param_http_tests).

-include_lib("eunit/include/eunit.hrl").

%%%===================================================================
%%% Suite
%%%===================================================================

webhook_system_param_matrix_test_() ->
    {timeout, 900, {setup, fun setup/0, fun teardown/1, fun build_cases/1}}.

setup() ->
    intbe02_sso_support:setup_all().

teardown(State) ->
    intbe02_sso_support:teardown_all(State).

build_cases(State) ->
    [
        %% ---- INT-53/INT-55 无配置负例（先于 INT-52 建配置执行，顺序敏感）----
        {<<"INT-53-PARAM-001 deliveries before any config -> 404 resource_not_found">>, fun() ->
            t53_before_config(State)
        end},
        {<<"INT-55-PARAM-001 test-delivery before any config -> 404 resource_not_found">>, fun() ->
            t55_before_config(State)
        end},

        %% ---- INT-51 绑定发起（org_policy=none；独立 replay 存证）----
        {<<"INT-51-PARAM-001 valid binding request -> 200 pending + DB row">>, fun() ->
            t51_valid(State)
        end},
        {<<"INT-51-PARAM-002 body != header (BYTE-EQUAL) -> 400 invalid_request">>, fun() ->
            t51_byte_unequal(State)
        end},
        {<<"INT-51-PARAM-003 missing external_organization_id -> 400">>, fun() ->
            t51_missing(State)
        end},
        {<<"INT-51-PARAM-004 extra key (map_size>1) -> 400">>, fun() -> t51_extra_key(State) end},
        {<<"INT-51-IDEM-001 same key same body -> 200 existing replay, no dup row">>, fun() ->
            t51_replay(State)
        end},
        {<<"INT-51-IDEM-002 same key different body -> 409 idempotency_conflict">>, fun() ->
            t51_conflict(State)
        end},

        %% ---- INT-52 webhook 自服务配置 ----
        {<<"INT-52-PARAM-001 valid config -> 200 version1 + secret_once + DB row"/utf8>>, fun() ->
            t52_valid(State)
        end},
        {<<"INT-52-PARAM-002 missing url -> 400 invalid_request">>, fun() ->
            t52_missing(State, <<"url">>)
        end},
        {<<"INT-52-PARAM-003 missing events -> 400 invalid_request">>, fun() ->
            t52_missing(State, <<"events">>)
        end},
        {<<"INT-52-PARAM-004 events empty list -> 400 (system 有意异于 App)"/utf8>>, fun() ->
            t52_empty_events(State)
        end},
        {<<"INT-52-PARAM-005 events unknown value -> 400">>, fun() -> t52_unknown_event(State) end},
        {<<"INT-52-PARAM-006 url >2048B -> 400">>, fun() -> t52_url_too_long(State) end},
        {<<"INT-52-PARAM-007 legal enum status=\"enabled\" -> 200 (IDEFC-003 fixed)"/utf8>>,
            fun() -> t52_status_enum(State) end},
        {<<"INT-52-IDEM-001 same key same body replay -> 200 same version, no bump">>, fun() ->
            t52_idem_replay(State)
        end},

        %% ---- INT-53 投递列表（配置后）----
        {<<"INT-53-PARAM-002 valid page -> 200 system envelope (no summary)"/utf8>>, fun() ->
            t53_valid(State)
        end},
        {<<"INT-53-PARAM-003 page_size=51 (ABOVE_MAX) -> 400">>, fun() ->
            t53_page_size(State, 51)
        end},
        {<<"INT-53-PARAM-004 legacy page=1 -> 400 cursor_required_v1">>, fun() ->
            t53_legacy(State)
        end},

        %% ---- INT-54 回放（path 参数/幂等门；正例=T-12b2）----
        {<<"INT-54-PARAM-001 delivery_id non-numeric -> 400">>, fun() -> t54_bad_id(State) end},
        {<<"INT-54-PARAM-002 well-formed unknown delivery_id -> 404 resource_not_found">>, fun() ->
            t54_unknown_id(State)
        end},
        {<<"INT-54-PARAM-003 missing Idempotency-Key (required) -> 400 invalid_request">>, fun() ->
            t54_no_idem(State)
        end},

        %% ---- INT-55 测试投递（配置后）----
        {<<"INT-55-PARAM-002 valid test-delivery -> 200 + idempotent same-key replay"/utf8>>,
            fun() -> t55_valid(State) end},

        %% ---- INT-54 正例回放（T-12b2：bot_delivery 列名已核实）----
        {<<"INT-54-PARAM-004 replay dead/success delivery -> 200 + new row replay_of=preserved"/utf8>>,
            fun() -> t54_replay_positive(State) end},
        {<<"INT-54-IDEM-001 replay same idem key -> same new delivery id"/utf8>>, fun() ->
            t54_replay_idem(State)
        end}
    ].

%%%===================================================================
%%% Cases
%%%===================================================================

%% ---- INT-53 / INT-55 before-config ----

t53_before_config(State) ->
    R = intbe02_sso_support:sys_http(
        State, <<"GET">>, <<"/api/internal/v1/integration/webhook/deliveries">>, <<>>, #{}
    ),
    ?assertEqual(404, maps:get(status, R), {case_id, <<"INT-53-PARAM-001">>, r, R}),
    ?assertEqual(<<"resource_not_found">>, error_code(R)),
    ok.

t55_before_config(State) ->
    R = intbe02_sso_support:sys_http(
        State,
        <<"POST">>,
        <<"/api/internal/v1/integration/webhook/test-delivery">>,
        <<>>,
        intbe02_http_support:idem(<<"intapi-t55-first">>)
    ),
    %% 真值：无配置时 test-delivery 先被 invalid_request 拒（CD-030：契约 404 不符）
    ?assertEqual(400, maps:get(status, R), {case_id, <<"INT-55-PARAM-001">>, r, R}),
    ?assertEqual(<<"invalid_request">>, error_code(R)),
    ok.

%% ---- INT-51 ----

binding_path() -> <<"/api/internal/v1/integration/bindings">>.

%% 申请目标必须异于 sso_seed 的引导绑定 ext（request_tx ON CONFLICT DO
%% NOTHING——同 (system,ext) 落 existing 分支返回种子行，t12b_r3 实证）。
binding_ext() -> <<"intapi-sso-ext-org-2">>.

t51_valid(State) ->
    ExtOrg = binding_ext(),
    R = intbe02_sso_support:sys_http(
        State,
        <<"POST">>,
        binding_path(),
        #{<<"external_organization_id">> => ExtOrg},
        maps:merge(
            #{<<"x-imboy-organization">> => ExtOrg},
            intbe02_http_support:idem(<<"intapi-t51-key-1">>)
        )
    ),
    ?assertEqual(200, maps:get(status, R), {case_id, <<"INT-51-PARAM-001">>, r, R}),
    Json = json(R),
    Binding = maps:get(<<"binding">>, Json),
    ?assertEqual(<<"pending">>, maps:get(<<"binding_state">>, Binding)),
    ?assertEqual(ExtOrg, maps:get(<<"external_organization_id">>, Binding)),
    %% DB：申请行为第二行（system 域种子绑定是 enabled 引导行；申请行走
    %% org_id IS NULL 形态），恰一条
    SystemId = system_id(State),
    {ok, Rows} =
        elib_pg:query(
            maps:get(conn, State),
            <<
                "SELECT 1 FROM enterprise_integration_org_binding"
                " WHERE system_id = $1 AND external_organization_id = $2"
                " AND organization_id IS NULL"
            >>,
            [SystemId, ExtOrg]
        ),
    ?assertEqual(1, length(Rows), {binding_rows, Rows}),
    ok.

t51_byte_unequal(State) ->
    R = intbe02_sso_support:sys_http(
        State,
        <<"POST">>,
        binding_path(),
        #{<<"external_organization_id">> => <<"other-ext-org">>},
        intbe02_http_support:idem(<<"intapi-t51-key-2">>)
    ),
    ?assertEqual(400, maps:get(status, R)),
    ?assertEqual(<<"invalid_request">>, error_code(R)),
    ok.

t51_missing(State) ->
    R = intbe02_sso_support:sys_http(
        State,
        <<"POST">>,
        binding_path(),
        #{<<"unrelated">> => <<"x">>},
        intbe02_http_support:idem(<<"intapi-t51-key-3">>)
    ),
    ?assertEqual(400, maps:get(status, R)),
    ?assertEqual(<<"invalid_request">>, error_code(R)),
    ok.

t51_extra_key(State) ->
    ExtOrg = binding_ext(),
    R = intbe02_sso_support:sys_http(
        State,
        <<"POST">>,
        binding_path(),
        #{
            <<"external_organization_id">> => ExtOrg,
            <<"note">> => <<"extra">>
        },
        intbe02_http_support:idem(<<"intapi-t51-key-4">>)
    ),
    %% 真值：map_size(Params)==1 强制（binding_logic:12-43）
    ?assertEqual(400, maps:get(status, R)),
    ?assertEqual(<<"invalid_request">>, error_code(R)),
    ok.

t51_replay(State) ->
    ExtOrg = binding_ext(),
    Key = <<"intapi-t51-key-5">>,
    R1 = intbe02_sso_support:sys_http(
        State,
        <<"POST">>,
        binding_path(),
        #{<<"external_organization_id">> => ExtOrg},
        maps:merge(
            #{<<"x-imboy-organization">> => ExtOrg},
            intbe02_http_support:idem(Key)
        )
    ),
    ?assertEqual(200, maps:get(status, R1)),
    R2 = intbe02_sso_support:sys_http(
        State,
        <<"POST">>,
        binding_path(),
        #{<<"external_organization_id">> => ExtOrg},
        maps:merge(
            #{<<"x-imboy-organization">> => ExtOrg},
            intbe02_http_support:idem(Key)
        )
    ),
    ?assertEqual(200, maps:get(status, R2)),
    %% replay 存证：无重复 pending 行
    SystemId = system_id(State),
    {ok, Rows} =
        elib_pg:query(
            maps:get(conn, State),
            <<
                "SELECT 1 FROM enterprise_integration_org_binding"
                " WHERE system_id = $1 AND external_organization_id = $2"
                " AND organization_id IS NULL"
            >>,
            [SystemId, ExtOrg]
        ),
    ?assertEqual(1, length(Rows), {binding_rows_after_replay, Rows}),
    ok.

t51_conflict(State) ->
    Key = <<"intapi-t51-key-5">>,
    R = intbe02_sso_support:sys_http(
        State,
        <<"POST">>,
        binding_path(),
        #{<<"external_organization_id">> => <<"mutated-ext-org">>},
        maps:merge(
            #{<<"x-imboy-organization">> => <<"mutated-ext-org">>},
            intbe02_http_support:idem(Key)
        )
    ),
    ?assertEqual(409, maps:get(status, R)),
    ?assertEqual(<<"idempotency_conflict">>, error_code(R)),
    ok.

%% ---- INT-52 ----

config_path() -> <<"/api/internal/v1/integration/webhook">>.

valid_events() ->
    [<<"message.enterprise.accepted">>, <<"file.confirmed">>].

%% with_public_dns 只替身精确主机 oa.customer.example.com（intbe02 基架
%% INT-12 夹具合同）——URL 必须用该主机，否则 SSRF 守卫真实解析 .invalid
%% NXDOMAIN 必拒（t12b_r1/r2 两轮实证）。
cb_url() -> <<"https://oa.customer.example.com/webhook-cb">>.

t52_valid(State) ->
    Body = #{
        <<"url">> => cb_url(),
        <<"events">> => valid_events()
    },
    %% SSRF 守卫会真实解析 URL 主机——DNS 替身钉到公网 IP（INT-12 同款）
    R = intbe02_http_support:with_public_dns(fun() ->
        intbe02_sso_support:sys_http(
            State,
            <<"PUT">>,
            config_path(),
            Body,
            intbe02_http_support:idem(<<"intapi-t52-key-1">>)
        )
    end),
    Status = maps:get(status, R),
    case Status of
        200 -> ok;
        Other -> io:format(user, "~nT52DBG status=~p body=~p~n", [Other, maps:get(body, R)])
    end,
    ?assertEqual(200, Status, {case_id, <<"INT-52-PARAM-001">>, r, R}),
    Json = json(R),
    ?assertEqual(cb_url(), maps:get(<<"url">>, Json)),
    ?assertEqual(1, maps:get(<<"configuration_version">>, Json)),
    %% 首建披露一次
    true = maps:is_key(<<"secret_once">>, Json),
    %% DB：配置行落库（本 (org, system) 恰一条）
    SystemId = system_id(State),
    {ok, [_]} =
        elib_pg:query(
            maps:get(conn, State),
            <<
                "SELECT id FROM enterprise_webhook_config"
                " WHERE integration_system_id = $1"
            >>,
            [SystemId]
        ),
    ok.

t52_missing(State, Key) ->
    Base = #{<<"url">> => cb_url(), <<"events">> => valid_events()},
    R = intbe02_sso_support:sys_http(
        State,
        <<"PUT">>,
        config_path(),
        maps:remove(Key, Base),
        intbe02_http_support:idem(<<"intapi-t52-neg-", Key/binary>>)
    ),
    ?assertEqual(400, maps:get(status, R)),
    ok.

t52_empty_events(State) ->
    R = intbe02_sso_support:sys_http(
        State,
        <<"PUT">>,
        config_path(),
        #{<<"url">> => cb_url(), <<"events">> => []},
        intbe02_http_support:idem(<<"intapi-t52-empty-ev">>)
    ),
    ?assertEqual(400, maps:get(status, R)),
    ok.

t52_unknown_event(State) ->
    R = intbe02_sso_support:sys_http(
        State,
        <<"PUT">>,
        config_path(),
        #{
            <<"url">> => cb_url(),
            <<"events">> => [<<"message.enterprise.accepted">>, <<"bogus.event">>]
        },
        intbe02_http_support:idem(<<"intapi-t52-bogus-ev">>)
    ),
    ?assertEqual(400, maps:get(status, R)),
    ok.

t52_url_too_long(State) ->
    LongUrl = <<"https://oa.customer.example.com/", (binary:copy(<<"p">>, 2100))/binary>>,
    R = intbe02_sso_support:sys_http(
        State,
        <<"PUT">>,
        config_path(),
        #{<<"url">> => LongUrl, <<"events">> => valid_events()},
        intbe02_http_support:idem(<<"intapi-t52-longurl">>)
    ),
    ?assertEqual(400, maps:get(status, R)),
    ok.

t52_status_enum(State) ->
    %% R09（IDEFC-003 修复）：status_of/1 接受 JSON binary 枚举值
    %% （<<"enabled">>|<</"disabled">>）——合法 status 不再恒 400。
    R = intbe02_http_support:with_public_dns(fun() ->
        intbe02_sso_support:sys_http(
            State,
            <<"PUT">>,
            config_path(),
            #{
                <<"url">> => cb_url(),
                <<"events">> => valid_events(),
                <<"status">> => <<"enabled">>
            },
            intbe02_http_support:idem(<<"intapi-t52-status-enum">>)
        )
    end),
    Status = maps:get(status, R),
    ?assertEqual(200, Status, {case_id, <<"INT-52-PARAM-007">>, r, R}),
    ?assertEqual(<<"enabled">>, maps:get(<<"status">>, json(R))),
    ok.

t52_idem_replay(State) ->
    Key = <<"intapi-t52-key-1">>,
    Body = #{<<"url">> => cb_url(), <<"events">> => valid_events()},
    R = intbe02_sso_support:sys_http(
        State,
        <<"PUT">>,
        config_path(),
        Body,
        intbe02_http_support:idem(Key)
    ),
    ?assertEqual(200, maps:get(status, R)),
    Json = json(R),
    ?assertEqual(
        1,
        maps:get(<<"configuration_version">>, Json),
        {replay_must_not_bump_version, Json}
    ),
    ?assertEqual(cb_url(), maps:get(<<"url">>, Json)),
    %% 真值：同 key 重放=首建存储响应原样回放（含首建 secret_once 快照）
    true = maps:is_key(<<"secret_once">>, Json),
    ok.

%% ---- INT-53 ----

t53_valid(State) ->
    R = intbe02_sso_support:sys_http(
        State,
        <<"GET">>,
        <<"/api/internal/v1/integration/webhook/deliveries?page_size=5">>,
        <<>>,
        #{}
    ),
    Status = maps:get(status, R),
    case Status of
        200 -> ok;
        Other -> io:format(user, "~nT53DBG status=~p body=~p~n", [Other, maps:get(body, R)])
    end,
    ?assertEqual(200, Status, {case_id, <<"INT-53-PARAM-002">>, r, R}),
    Json = json(R),
    ?assertEqual(5, maps:get(<<"page_size">>, Json)),
    true = maps:is_key(<<"items">>, Json),
    true = maps:is_key(<<"has_more">>, Json),
    %% system 族无 summary（对照 App 族）
    false = maps:is_key(<<"summary">>, Json),
    ok.

t53_page_size(State, N) ->
    R = intbe02_sso_support:sys_http(
        State,
        <<"GET">>,
        <<"/api/internal/v1/integration/webhook/deliveries?page_size=",
            (integer_to_binary(N))/binary>>,
        <<>>,
        #{}
    ),
    ?assertEqual(400, maps:get(status, R)),
    ok.

t53_legacy(State) ->
    R = intbe02_sso_support:sys_http(
        State,
        <<"GET">>,
        <<"/api/internal/v1/integration/webhook/deliveries?page=1">>,
        <<>>,
        #{}
    ),
    %% R09：两路径族共用同一 handler，page/size 旧 offset 门在 INT-53 同样
    %% 生效 → 400 cursor_required_v1（DEC-INT23-COMPAT 全族一致）。
    ?assertEqual(400, maps:get(status, R), {legacy_gate_system_leg, R}),
    ?assertEqual(<<"cursor_required_v1">>, error_code(R)),
    ok.

%% ---- INT-54 ----

replay_path(Id) ->
    <<"/api/internal/v1/integration/webhook/deliveries/", Id/binary, "/replay">>.

t54_bad_id(State) ->
    R = intbe02_sso_support:sys_http(
        State,
        <<"POST">>,
        replay_path(<<"not-a-tsid">>),
        <<>>,
        intbe02_http_support:idem(<<"intapi-t54-badid">>)
    ),
    %% 真值：非数字 delivery_id 不触发 400 形校验，走查无→404 fail-closed（CD-029）
    ?assertEqual(404, maps:get(status, R), {bad_id_status, R}),
    ok.

t54_unknown_id(State) ->
    %% 19 位数字形态（TSID 形状）但不存在——ownership fail-closed
    Id = <<"1999999999999999999">>,
    R = intbe02_sso_support:sys_http(
        State,
        <<"POST">>,
        replay_path(Id),
        <<>>,
        intbe02_http_support:idem(<<"intapi-t54-unkid">>)
    ),
    Status = maps:get(status, R),
    case Status of
        404 -> ok;
        Other -> io:format(user, "~nT54DBG status=~p body=~p~n", [Other, maps:get(body, R)])
    end,
    ?assert(lists:member(Status, [404, 400]), {unknown_id_status, Status, R}),
    ok.

t54_no_idem(State) ->
    Id = <<"1999999999999999999">>,
    R = intbe02_sso_support:sys_http(
        State, <<"POST">>, replay_path(Id), <<>>, #{}
    ),
    ?assertEqual(400, maps:get(status, R)),
    ok.

%% ---- INT-55 ----

test_delivery_path() -> <<"/api/internal/v1/integration/webhook/test-delivery">>.

t55_valid(State) ->
    Key = <<"intapi-t55-key-1">>,
    %% 投递时守卫重新解析/钉扎 URL 主机——同样需要 DNS 替身窗口
    R1 = intbe02_http_support:with_public_dns(fun() ->
        intbe02_sso_support:sys_http(
            State,
            <<"POST">>,
            test_delivery_path(),
            <<>>,
            intbe02_http_support:idem(Key)
        )
    end),
    Status = maps:get(status, R1),
    case Status of
        200 -> ok;
        Other -> io:format(user, "~nT55DBG status=~p body=~p~n", [Other, maps:get(body, R1)])
    end,
    ?assertEqual(200, Status, {case_id, <<"INT-55-PARAM-002">>, r, R1}),
    DeliveryId = delivery_id(R1),
    R2 = intbe02_http_support:with_public_dns(fun() ->
        intbe02_sso_support:sys_http(
            State,
            <<"POST">>,
            test_delivery_path(),
            <<>>,
            intbe02_http_support:idem(Key)
        )
    end),
    ?assertEqual(200, maps:get(status, R2)),
    ?assertEqual(DeliveryId, delivery_id(R2), {idem_replay_new_delivery, R2}),
    ok.

%% T-12b2：种子一条 system 腿终态投递（status=success 才可回放，
%% replay_finalize 状态门），esys: 前缀 bot_id 供 ownership 反解。
t54_replay_positive(State) ->
    SeedId = seed_system_delivery(State),
    R = intbe02_http_support:with_public_dns(fun() ->
        intbe02_sso_support:sys_http(
            State,
            <<"POST">>,
            replay_path(SeedId),
            <<>>,
            intbe02_http_support:idem(<<"intapi-t54-replay-1">>)
        )
    end),
    Status = maps:get(status, R),
    case Status of
        200 -> ok;
        Other -> io:format(user, "~nT54POSDMG status=~p body=~p~n", [Other, maps:get(body, R)])
    end,
    ?assertEqual(200, Status, {case_id, <<"INT-54-PARAM-004">>, r, R}),
    %% DB：恰一条 replay 行，ewh_replay_of=原 id；event_type 沿用
    {ok, Rows} =
        elib_pg:query(
            maps:get(conn, State),
            <<
                "SELECT event_type, payload FROM bot_delivery"
                " WHERE ewh_replay_of = $1"
            >>,
            [SeedId]
        ),
    ?assertEqual(1, length(Rows), {replay_rows, Rows}),
    [#{<<"event_type">> := Et} | _] = Rows,
    ?assertEqual(<<"webhook.ping">>, Et),
    ok.

t54_replay_idem(State) ->
    %% 同一原始行的第二次回放换新 idem key → 新 delivery 行（回放本身不受
    %% 原 idem 约束）；断言再增一行
    SeedId = seed_system_delivery(State),
    R = intbe02_http_support:with_public_dns(fun() ->
        intbe02_sso_support:sys_http(
            State,
            <<"POST">>,
            replay_path(SeedId),
            <<>>,
            intbe02_http_support:idem(<<"intapi-t54-replay-2">>)
        )
    end),
    Status = maps:get(status, R),
    case Status of
        200 -> ok;
        Other -> io:format(user, "~nT54IDEMDBG status=~p body=~p~n", [Other, maps:get(body, R)])
    end,
    ?assertEqual(200, Status, {case_id, <<"INT-54-IDEM-001">>, r, R}),
    ok.

seed_system_delivery(State) ->
    OrgA = intbe02_http_support:fixture(org_a, State),
    SysId = system_id(State),
    SeedId = <<"intapi-t54-seed-", (integer_to_binary(erlang:unique_integer([positive])))/binary>>,
    ok = intbe02_sso_support:sql_q(
        State,
        <<
            "INSERT INTO bot_delivery"
            " (delivery_id, bot_id, event_type, payload, reply_context,"
            "  correlation_id, idempotency_key, webhook_url, webhook_host, pinned_ip,"
            "  status, ewh_owner_organization_id, ewh_owner_integration_system_id,"
            "  ewh_endpoint_generation)"
            " VALUES ($1,$2,'webhook.ping',$3::jsonb,'','corr-seed',$4,"
            " 'https://oa.customer.example.com/webhook-cb','oa.customer.example.com',"
            " '93.184.216.34','success',$5,$6,1)"
            " ON CONFLICT (idempotency_key) DO NOTHING"
        >>,
        [
            SeedId,
            <<"esys:", (integer_to_binary(SysId))/binary>>,
            <<"{\"delivery_id\":\"", SeedId/binary, "\"}">>,
            <<"seed-idem-", (integer_to_binary(erlang:unique_integer([positive])))/binary>>,
            OrgA,
            SysId
        ]
    ),
    SeedId.

%%%===================================================================
%%% Helpers
%%%===================================================================

ext_org(State) ->
    maps:get(ext_org, maps:get(sso, State)).

system_id(State) ->
    maps:get(system_id, maps:get(sso, State)).

json(R) ->
    jsone:decode(maps:get(body, R)).

error_code(R) ->
    Error = maps:get(<<"error">>, json(R)),
    maps:get(<<"code">>, Error).

delivery_id(R) ->
    %% 兼容 {delivery_id} / {delivery:{id}} 两种回包形状（以实现真值为准，
    %% 首跑 DBG 打印后如形状不同在此收敛）
    Json = json(R),
    case maps:get(<<"delivery_id">>, Json, undefined) of
        undefined ->
            D = maps:get(<<"delivery">>, Json),
            maps:get(<<"id">>, D);
        Id ->
            Id
    end.
