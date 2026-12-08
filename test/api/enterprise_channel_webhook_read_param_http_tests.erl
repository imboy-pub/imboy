%%% @doc P06d：INT-30 GET /channels（频道列表）+ INT-31 GET /channels/{id}
%%% （频道详情）+ INT-32 POST /webhook/test-delivery（测试投递）参数级真实
%%% HTTP 集成测试（A1-d 缺口三 op 参数矩阵 0）。
%%%
%%% 断言基准 = handler/logic 实际行为（enterprise_channel_handler/_logic +
%%% enterprise_webhook_handler + enterprise_webhook_logic:emit_ping_tx）：
%%%  * INT-30（幂等 not_required）：query workspace_id 必填（缺/非整数 →
%%%    400）；valid ws_a1 → 200 envelope limit=50+item 六键+行集含 chn_a1；
%%%    foreign ws_b1 → 边界拒（同 INT-28 链：W 取自 query，stable 码 r1 钉
%%%    死）；page_size 0/101/与 limit 同传/垃圾 cursor → 400；
%%%  * INT-31（幂等 not_required）：chn_a1/chn_a2 详情 → 200 七键（含
%%%    description）；未知 → 404（locate join workspace active+scope=
%%%    'workspace'+status=1 deny-precedence）；非数字段 → 400；
%%%  * INT-32（幂等 required，**digest 恒 #{}：body 恒不影响幂等**）：
%%%    未配置 → 400 invalid_request endpoint_not_configured（App 分支
%%%    principal=PRIN_A>0 过后 current_url 空）；经 PUT /webhook 配置
%%%    （with_public_dns 健康窗；SSRF 负例留 P10 不入本套件）→ valid ping
%%%    → 200 四键 {delivery_id,event_type=webhook.ping,enqueued=true,
%%%    endpoint_generation} + DB bot_delivery(event_type=webhook.ping) +
%%%    审计 webhook.test_delivered；同 key 字节同 body 重放存证；**同 key
%%%    异 body → 存证回放原样（digest 恒 {} 的 body-ignored 语义实证，
%%%    与 INT-21 族形成对照）**；缺幂等键 → 400。
%%%
%%% 载体：基架 chn_a1(ws_a1)/chn_a2(ws_a2) 现成；AppA principal=PRIN_A。
%%% 执行：`IMBOYENV=test INTBE02_INTTEST_PG_USER=.. INTBE02_INTTEST_PG_PASSWORD=..
%%% make eunit t=enterprise_channel_webhook_read_param_http_tests`。
-module(enterprise_channel_webhook_read_param_http_tests).

-include_lib("eunit/include/eunit.hrl").

-define(PATH_CHANNELS, <<"/api/internal/v1/channels">>).
-define(PATH_PING, <<"/api/internal/v1/webhook/test-delivery">>).
-define(PATH_CONFIGURE, <<"/api/internal/v1/webhook">>).
-define(CB_URL, <<"https://oa.customer.example.com/webhook-cb">>).
-define(EVENT_OK, [<<"message.enterprise.accepted">>]).

%%%===================================================================
%%% Suite
%%%===================================================================

channel_webhook_matrix_test_() ->
    {timeout, 900, {setup, fun setup/0, fun teardown/1, fun build_cases/1}}.

setup() ->
    intbe02_http_support:setup_all().

teardown(State) ->
    intbe02_http_support:teardown_all(State).

build_cases(State) ->
    ok = intbe02_http_support:cover(<<"INT-30">>, State),
    ok = intbe02_http_support:cover(<<"INT-31">>, State),
    ok = intbe02_http_support:cover(<<"INT-32">>, State),
    [
        %% ---- INT-30 频道列表 ----
        {<<"INT-30-PARAM-001 valid ws_a1 -> 200 limit=50 + items incl chn_a1">>, fun() ->
            t30_valid(State)
        end},
        {<<"INT-30-PARAM-002 missing workspace_id -> 400 invalid_request">>, fun() ->
            t30_missing_ws(State)
        end},
        {<<"INT-30-PARAM-003 workspace_id non-integer -> 400 invalid_request">>, fun() ->
            t30_bad_ws(State)
        end},
        {<<"INT-30-PARAM-004 foreign workspace -> boundary reject">>, fun() ->
            t30_foreign_ws(State)
        end},
        {<<"INT-30-PARAM-005 page_size 0 -> 400 invalid_request">>, fun() ->
            t30_ps_zero(State)
        end},
        {<<"INT-30-PARAM-006 page_size 101 -> 400 invalid_request">>, fun() ->
            t30_ps_over(State)
        end},
        {<<"INT-30-PARAM-007 page_size + limit together -> 400">>, fun() ->
            t30_alias_combo(State)
        end},
        {<<"INT-30-PARAM-008 garbage cursor -> 400 invalid_request">>, fun() ->
            t30_bad_cursor(State)
        end},

        %% ---- INT-31 频道详情 ----
        {<<"INT-31-PARAM-001 chn_a1 detail -> 200 seven-key view">>, fun() ->
            t31_detail(State, chn_a1)
        end},
        {<<"INT-31-PARAM-002 chn_a2 detail -> 200 seven-key view">>, fun() ->
            t31_detail(State, chn_a2)
        end},
        {<<"INT-31-PARAM-003 unknown channel -> 404 resource_not_found">>, fun() ->
            t31_unknown(State)
        end},
        {<<"INT-31-PARAM-004 non-numeric channel_id -> 400 invalid_request">>, fun() ->
            t31_non_numeric(State)
        end},

        %% ---- INT-32 测试投递 ----
        {<<"INT-32-PARAM-001 unconfigured endpoint -> 400 endpoint_not_configured">>, fun() ->
            t32_unconfigured(State)
        end},
        {<<"INT-32-PARAM-002 configure endpoint -> 200 enabled (fixture leg)">>, fun() ->
            t32_configure(State)
        end},
        {<<"INT-32-PARAM-003 valid ping -> 200 enqueued + bot_delivery + audit">>, fun() ->
            t32_valid(State)
        end},
        {<<"INT-32-PARAM-004 missing Idempotency-Key -> 400 invalid_request">>, fun() ->
            t32_no_idem(State)
        end},
        {<<"INT-32-IDEM-001 same key same bytes replay -> stored response">>, fun() ->
            t32_idem_replay(State)
        end},
        {<<"INT-32-IDEM-002 same key different body -> stored replay (digest={})">>, fun() ->
            t32_body_ignored(State)
        end}
    ].

%%%===================================================================
%%% INT-30
%%%===================================================================

t30_valid(State) ->
    WsBin = integer_to_binary(intbe02_http_support:fixture(ws_a1, State)),
    R = get_qs(State, <<"?workspace_id=", WsBin/binary>>),
    ?assertEqual(200, maps:get(status, R), {case_id, <<"INT-30-PARAM-001">>, r, R}),
    Json = json(R),
    lists:foreach(
        fun(Key) -> ?assert(maps:is_key(Key, Json), {field_missing, Key}) end,
        [<<"items">>, <<"limit">>, <<"has_more">>, <<"next_cursor">>]
    ),
    ?assertEqual(50, maps:get(<<"limit">>, Json)),
    lists:foreach(
        fun(Item) ->
            lists:foreach(
                fun(Key) -> ?assert(maps:is_key(Key, Item), {item_field_missing, Key}) end,
                [
                    <<"channel_id">>,
                    <<"workspace_id">>,
                    <<"name">>,
                    <<"version">>,
                    <<"subscriber_count">>,
                    <<"created_at">>
                ]
            )
        end,
        maps:get(<<"items">>, Json)
    ),
    Chn = intbe02_http_support:fixture(chn_a1, State),
    true =
        lists:any(
            fun(Item) -> maps:get(<<"channel_id">>, Item) =:= Chn end,
            maps:get(<<"items">>, Json)
        ),
    ok.

t30_missing_ws(State) ->
    R = get_qs(State, <<"">>),
    ?assertEqual(400, maps:get(status, R), {case_id, <<"INT-30-PARAM-002">>, r, R}),
    ?assertEqual(<<"invalid_request">>, error_code(R)),
    ok.

t30_bad_ws(State) ->
    R = get_qs(State, <<"?workspace_id=abc">>),
    ?assertEqual(400, maps:get(status, R), {case_id, <<"INT-30-PARAM-003">>, r, R}),
    ?assertEqual(<<"invalid_request">>, error_code(R)),
    ok.

t30_foreign_ws(State) ->
    %% 真值（r1/r2 实证+代码链钉死，与 INT-28 同链）：kind=workspace W 取自
    %% query → workspace_tx 跨 org → organization_boundary_violation → 403
    WsB = intbe02_http_support:fixture(ws_b1, State),
    WsBin = integer_to_binary(WsB),
    R = get_qs(State, <<"?workspace_id=", WsBin/binary>>),
    ?assertEqual(403, maps:get(status, R), {case_id, <<"INT-30-PARAM-004">>, r, R}),
    ?assertEqual(<<"organization_boundary_violation">>, error_code(R)),
    ok.

t30_ps_zero(State) ->
    WsBin = integer_to_binary(intbe02_http_support:fixture(ws_a1, State)),
    R = get_qs(State, <<"?workspace_id=", WsBin/binary, "&page_size=0">>),
    ?assertEqual(400, maps:get(status, R), {case_id, <<"INT-30-PARAM-005">>, r, R}),
    ?assertEqual(<<"invalid_request">>, error_code(R)),
    ok.

t30_ps_over(State) ->
    WsBin = integer_to_binary(intbe02_http_support:fixture(ws_a1, State)),
    R = get_qs(State, <<"?workspace_id=", WsBin/binary, "&page_size=101">>),
    ?assertEqual(400, maps:get(status, R), {case_id, <<"INT-30-PARAM-006">>, r, R}),
    ?assertEqual(<<"invalid_request">>, error_code(R)),
    ok.

t30_alias_combo(State) ->
    WsBin = integer_to_binary(intbe02_http_support:fixture(ws_a1, State)),
    R = get_qs(State, <<"?workspace_id=", WsBin/binary, "&page_size=10&limit=20">>),
    ?assertEqual(400, maps:get(status, R), {case_id, <<"INT-30-PARAM-007">>, r, R}),
    ?assertEqual(<<"invalid_request">>, error_code(R)),
    ok.

t30_bad_cursor(State) ->
    WsBin = integer_to_binary(intbe02_http_support:fixture(ws_a1, State)),
    R =
        get_qs(
            State,
            <<"?workspace_id=", WsBin/binary, "&cursor=garbage-cursor-not-signed">>
        ),
    ?assertEqual(400, maps:get(status, R), {case_id, <<"INT-30-PARAM-008">>, r, R}),
    ?assertEqual(<<"invalid_request">>, error_code(R)),
    ok.

%%%===================================================================
%%% INT-31
%%%===================================================================

t31_detail(State, ChnKey) ->
    Chn = intbe02_http_support:fixture(ChnKey, State),
    R = get_detail(State, Chn),
    ?assertEqual(
        200,
        maps:get(status, R),
        {case_id, <<"INT-31-PARAM-001">>, chn, ChnKey, r, R}
    ),
    Json = json(R),
    lists:foreach(
        fun(Key) -> ?assert(maps:is_key(Key, Json), {field_missing, Key}) end,
        [
            <<"channel_id">>,
            <<"workspace_id">>,
            <<"name">>,
            <<"version">>,
            <<"subscriber_count">>,
            <<"created_at">>,
            <<"description">>
        ]
    ),
    ?assertEqual(Chn, maps:get(<<"channel_id">>, Json)),
    ok.

t31_unknown(State) ->
    R = get_detail(State, 995300999),
    ?assertEqual(404, maps:get(status, R), {case_id, <<"INT-31-PARAM-003">>, r, R}),
    ?assertEqual(<<"resource_not_found">>, error_code(R)),
    ok.

t31_non_numeric(State) ->
    Headers = intbe02_http_support:auth(maps:get(cred_a, State)),
    R =
        intbe02_http_support:http(
            maps:get(port, State),
            <<"GET">>,
            <<?PATH_CHANNELS/binary, "/abc">>,
            #{},
            Headers
        ),
    ?assertEqual(400, maps:get(status, R), {case_id, <<"INT-31-PARAM-004">>, r, R}),
    ?assertEqual(<<"invalid_request">>, error_code(R)),
    ok.

%%%===================================================================
%%% INT-32
%%%===================================================================

t32_unconfigured(State) ->
    %% App 分支：principal=PRIN_A>0 过 → current_url 空 → 400
    %% endpoint_not_configured（套件首例=配置前执行）
    R = ping(State, #{}, <<"intapi-t32-k1">>),
    ?assertEqual(400, maps:get(status, R), {case_id, <<"INT-32-PARAM-001">>, r, R}),
    ?assertEqual(<<"invalid_request">>, error_code(R)),
    ok.

t32_configure(State) ->
    %% 夹具腿：经真实 PUT /webhook 配置（with_public_dns 健康窗；SSRF 负例
    %% 留 P10 ibs_ 卡不入本套件防 DNS 窗污染——IDEFC-006 教训）
    Body = #{<<"url">> => ?CB_URL, <<"events">> => ?EVENT_OK},
    R =
        intbe02_http_support:with_public_dns(fun() ->
            send(State, <<"PUT">>, ?PATH_CONFIGURE, Body, <<"intapi-t32-cfg">>)
        end),
    ?assertEqual(200, maps:get(status, R), {case_id, <<"INT-32-PARAM-002">>, r, R}),
    Json = json(R),
    ?assertEqual(<<"enabled">>, maps:get(<<"status">>, Json)),
    ok.

t32_valid(State) ->
    R = ping(State, #{}, <<"intapi-t32-k2">>),
    ?assertEqual(200, maps:get(status, R), {case_id, <<"INT-32-PARAM-003">>, r, R}),
    Json = json(R),
    lists:foreach(
        fun(Key) -> ?assert(maps:is_key(Key, Json), {field_missing, Key}) end,
        [<<"delivery_id">>, <<"event_type">>, <<"enqueued">>, <<"endpoint_generation">>]
    ),
    ?assertEqual(<<"webhook.ping">>, maps:get(<<"event_type">>, Json)),
    ?assertEqual(true, maps:get(<<"enqueued">>, Json)),
    DeliveryId = maps:get(<<"delivery_id">>, Json),
    {ok, [_]} =
        elib_pg:query(
            maps:get(conn, State),
            <<
                "SELECT delivery_id FROM bot_delivery"
                " WHERE delivery_id = $1 AND event_type = 'webhook.ping'"
            >>,
            [DeliveryId]
        ),
    {ok, [_]} =
        elib_pg:query(
            maps:get(conn, State),
            <<
                "SELECT id FROM enterprise_audit_event"
                " WHERE action = 'webhook.test_delivered'"
            >>,
            []
        ),
    ok.

t32_no_idem(State) ->
    Headers = intbe02_http_support:auth(maps:get(cred_a, State)),
    R =
        intbe02_http_support:http(
            maps:get(port, State), <<"POST">>, ?PATH_PING, #{}, Headers
        ),
    ?assertEqual(400, maps:get(status, R), {case_id, <<"INT-32-PARAM-004">>, r, R}),
    ?assertEqual(<<"invalid_request">>, error_code(R)),
    ok.

t32_idem_replay(State) ->
    %% 重放 PARAM-003 的 key+字节同 body → 存证原样回放
    R1 = ping(State, #{}, <<"intapi-t32-k2">>),
    ?assertEqual(200, maps:get(status, R1), {first_call, R1}),
    Body1 = maps:get(body, R1),
    R2 = ping(State, #{}, <<"intapi-t32-k2">>),
    ?assertEqual(200, maps:get(status, R2), {replay_status, R2}),
    ?assertEqual(Body1, maps:get(body, R2), {replay_body_differs, R1, R2}),
    ok.

t32_body_ignored(State) ->
    %% 真值（params-b :199-203 冻结）：digest 恒 #{}——同 key 异 body →
    %% 存证回放原样（body-ignored 语义，与 INT-21 族 digest 含 body 对照）
    R1 = ping(State, #{}, <<"intapi-t32-k3">>),
    ?assertEqual(200, maps:get(status, R1), {first_call, R1}),
    Body1 = maps:get(body, R1),
    R2 = ping(State, #{<<"noise">> => true}, <<"intapi-t32-k3">>),
    ?assertEqual(200, maps:get(status, R2), {replay_status, R2}),
    ?assertEqual(Body1, maps:get(body, R2), {body_should_be_ignored, R1, R2}),
    ok.

%%%===================================================================
%%% Helpers
%%%===================================================================

get_qs(State, Qs) ->
    Headers = intbe02_http_support:auth(maps:get(cred_a, State)),
    intbe02_http_support:http(
        maps:get(port, State), <<"GET">>, <<?PATH_CHANNELS/binary, Qs/binary>>, #{}, Headers
    ).

get_detail(State, ChnId) ->
    Headers = intbe02_http_support:auth(maps:get(cred_a, State)),
    ChnBin = integer_to_binary(ChnId),
    intbe02_http_support:http(
        maps:get(port, State),
        <<"GET">>,
        <<?PATH_CHANNELS/binary, "/", ChnBin/binary>>,
        #{},
        Headers
    ).

%% ping 走 SSRF guard：host 须 DNS 可解析——必须包 with_public_dns 健康窗
%% （r1 实证：窗外 ping → guard 拒 400；SSRF 负例留 P10 不入本套件）
ping(State, Body, IdemKey) ->
    intbe02_http_support:with_public_dns(fun() ->
        send(State, <<"POST">>, ?PATH_PING, Body, IdemKey)
    end).

send(State, Method, Path, Body, IdemKey) ->
    Headers = maps:merge(
        intbe02_http_support:auth(maps:get(cred_a, State)),
        intbe02_http_support:idem(IdemKey)
    ),
    intbe02_http_support:http(maps:get(port, State), Method, Path, Body, Headers).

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
