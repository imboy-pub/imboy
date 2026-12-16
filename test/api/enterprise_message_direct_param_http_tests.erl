%%% @doc INT-09 POST /api/internal/v1/messages/direct 参数级真实 HTTP 集成测试
%%% （P04c：A1-a 点名最大写口，18 场景面；A1-d 缺口 INT-09 HTTP 参数负例 0）。
%%%
%%% 断言基准 = handler/logic 实际行为（enterprise_message_logic）：
%%%  * sender_mode 三态（R08 ibs_ 腿）：system（影子账号 from_id + system
%%%    origin）/ human（须 sender_user_id，本来源映射的 active Human）/
%%%    application（应用凭证域退役后无 App principal → 400 invalid_request）；
%%%    display 五别名+as_user_id/actor_user_id 出现即拒（BE08/INV-5）；
%%%  * msg_type 五枚举 text/file/image/link_card/business_action_card，
%%%    各自条件必填（DRIFT-09a：OpenAPI 仅 text/file——按实现真值断言）；
%%%  * content 1..4000；可选键（description/thumb/width/height/action_params）
%%%    形状非法**静默不带**（宽收）→ 200 且 payload 无该键；
%%%  * 未映射/停用 → 422 identity_not_mapped；
%%%  * 成功=200 骨架 + msg_c2c(from_id=影子服务账号或映射 Human uid) +
%%%    enterprise_message_origin(origin_kind=integration_system/sender_kind/
%%%    integration_system_id/application_id=null) 同事务；
%%%  * 幂等 required：缺键 400/同 key 异 body 409/同 key 同 body 重放存证
%%%    原样且零新行。
%%%
%%% R08（IMBOY_Internal_API_ROOT）：R04 应用凭证域退役后全链走 ibs_ 系统腿
%%% ——setup 换 intbe02_sso_support:setup_all/0（系统 995901 绑定 org_a），
%%% 请求头换 sys_headers/1；映射 ext_h1→PRIN_A(995014)、ext_h2→H_A2(995012)；
%%% confirmed 附件夹具落系统槽位 eis/<org>/<sys>/。
%%% 执行：`IMBOYENV=test EUNIT_CONFIG=config/sys.intapi-test.config
%%% make eunit t=enterprise_message_direct_param_http_tests`。
-module(enterprise_message_direct_param_http_tests).

-include_lib("eunit/include/eunit.hrl").

-define(PATH, <<"/api/internal/v1/messages/direct">>).

%%%===================================================================
%%% Suite
%%%===================================================================

message_direct_param_matrix_test_() ->
    {timeout, 900, {setup, fun setup/0, fun teardown/1, fun build_cases/1}}.

setup() ->
    State0 = intbe02_sso_support:setup_all(),
    OwnKey = confirmed_attachment(State0),
    State0#{own_object_key => OwnKey}.

teardown(State) ->
    intbe02_sso_support:teardown_all(State).

build_cases(State) ->
    ok = intbe02_http_support:cover(<<"INT-09">>, State),
    [
        %% ---- 正例 + 副作用 ----
        {<<"INT-09-PARAM-001 system text -> 200 + msg_c2c(from=shadow account) + integration origin">>,
            fun() -> t_valid_system(State) end},
        {<<"INT-09-PARAM-002 human text -> 200 + msg_c2c(from=mapped human) + integration origin">>,
            fun() -> t_valid_human(State) end},

        %% ---- sender_mode ----
        {<<"INT-09-PARAM-003 missing sender_mode -> 400 invalid_request">>, fun() ->
            t_missing_sender_mode(State)
        end},
        {<<"INT-09-PARAM-004 sender_mode unknown enum (robot) -> 400 invalid_request">>, fun() ->
            t_unknown_sender_mode(State)
        end},
        {<<"INT-09-PARAM-005 sender_mode application on ibs_ -> 400 invalid_request (app principal retired)">>,
            fun() -> t_application_mode_retired(State) end},

        %% ---- recipient ----
        {<<"INT-09-PARAM-006 missing recipient_user_id -> 400 invalid_request">>, fun() ->
            t_missing_recipient(State)
        end},
        {<<"INT-09-PARAM-007 recipient unmapped -> 422 identity_not_mapped">>, fun() ->
            t_recipient_unmapped(State)
        end},

        %% ---- msg_type / content ----
        {<<"INT-09-PARAM-008 missing msg_type -> 400 invalid_request">>, fun() ->
            t_missing_msg_type(State)
        end},
        {<<"INT-09-PARAM-009 msg_type unknown enum (video) -> 400 invalid_request (DRIFT-09a truth)">>,
            fun() -> t_unknown_msg_type(State) end},
        {<<"INT-09-PARAM-010 text without content -> 400 invalid_request">>, fun() ->
            t_text_no_content(State)
        end},
        {<<"INT-09-PARAM-011 content empty string -> 400 invalid_request">>, fun() ->
            t_content_empty(State)
        end},
        {<<"INT-09-PARAM-012 content 4001B (ABOVE_MAX) -> 400 invalid_request">>, fun() ->
            t_content_too_long(State)
        end},

        %% ---- INV-5 / BE08 禁字段族 ----
        {<<"INT-09-PARAM-013 human mode missing sender_user_id -> 400">>, fun() ->
            t_human_no_sender(State)
        end},
        {<<"INT-09-PARAM-014 application mode with sender_user_id -> 400 (INV-5)">>, fun() ->
            t_application_with_sender(State)
        end},
        {<<"INT-09-PARAM-015 forbidden display alias sender_display_name -> 400 (BE08)">>, fun() ->
            t_forbidden_display_alias(State)
        end},
        {<<"INT-09-PARAM-016 forbidden as_user_id -> 400 (INV-5)">>, fun() ->
            t_forbidden_as_user(State)
        end},

        %% ---- 条件必填 / 可选键宽收 ----
        {<<"INT-09-PARAM-017 image without object_key -> 400 (object_key_required)">>, fun() ->
            t_image_no_object_key(State)
        end},
        {<<"INT-09-PARAM-018 link_card without url -> 400 invalid_request">>, fun() ->
            t_link_card_no_url(State)
        end},
        {<<"INT-09-PARAM-019 link_card url bad scheme (ftp://) -> 400 invalid_request">>, fun() ->
            t_link_card_bad_scheme(State)
        end},
        {<<"INT-09-PARAM-020 business_action_card action_params non-map -> 400">>, fun() ->
            t_action_params_wrong_type(State)
        end},
        {<<"INT-09-PARAM-021 image width negative -> 200, silently dropped from payload">>, fun() ->
                t_width_silent_drop(State)
            end},
        {<<"INT-09-PARAM-022 description 2001B -> 200, silently dropped from payload">>, fun() ->
            t_description_silent_drop(State)
        end},

        %% ---- 幂等 ----
        {<<"INT-09-PARAM-023 missing Idempotency-Key (required) -> 400 invalid_request">>, fun() ->
            t_no_idem(State)
        end},
        {<<"INT-09-PARAM-024 text context action_params non-map -> 200 ignored (only card branch validates)">>,
            fun() -> t_action_params_ignored_outside_card(State) end},
        {<<"INT-09-IDEM-001 same key same body replay -> stored response, no second msg row">>,
            fun() -> t_idem_replay(State) end},
        {<<"INT-09-IDEM-002 same key different body -> 409 idempotency_conflict">>, fun() ->
            t_idem_conflict(State)
        end}
    ].

%%%===================================================================
%%% Cases
%%%===================================================================

t_valid_system(State) ->
    Body = maps:remove(<<"sender_user_id">>, base_body(State)),
    R = post(State, Body#{<<"sender_mode">> => <<"system">>}, <<"intapi-t09-k1">>),
    ?assertEqual(200, maps:get(status, R), {case_id, <<"INT-09-PARAM-001">>, r, R}),
    Json = json(R),
    MsgId = maps:get(<<"msg_id">>, Json),
    SysId = sso_system_id(State),
    ?assertEqual(<<"system">>, maps:get(<<"sender_kind">>, Json)),
    ?assertEqual(SysId, maps:get(<<"integration_system_id">>, Json)),
    ?assertEqual(<<"integration_system">>, maps:get(<<"origin_kind">>, Json)),
    ?assertEqual(null, maps:get(<<"origin_application_id">>, Json)),
    %% DB：msg_c2c 行 from_id = 系统影子服务账号（esys_<sysid>）
    {ok, [Row]} =
        elib_pg:query(
            maps:get(conn, State),
            <<"SELECT from_id, to_id FROM msg_c2c WHERE msg_id = $1">>,
            [MsgId]
        ),
    {ok, [Shadow]} =
        elib_pg:query(
            maps:get(conn, State),
            <<"SELECT id FROM \"user\" WHERE account = $1">>,
            [<<"esys_", (integer_to_binary(SysId))/binary>>]
        ),
    ?assertEqual(maps:get(<<"id">>, Shadow), maps:get(<<"from_id">>, Row)),
    ?assertEqual(intbe02_http_support:fixture(h_a2, State), maps:get(<<"to_id">>, Row)),
    %% DB：origin 账本（origin_kind=integration_system + sender_kind=system）
    {ok, [Origin]} =
        elib_pg:query(
            maps:get(conn, State),
            <<
                "SELECT origin_kind, sender_kind, sender_user_id, application_id,"
                " integration_system_id, non_e2ee"
                " FROM enterprise_message_origin WHERE msg_id = $1"
            >>,
            [MsgId]
        ),
    ?assertEqual(<<"integration_system">>, maps:get(<<"origin_kind">>, Origin)),
    ?assertEqual(<<"system">>, maps:get(<<"sender_kind">>, Origin)),
    ?assertEqual(null, maps:get(<<"sender_user_id">>, Origin)),
    ?assertEqual(null, maps:get(<<"application_id">>, Origin)),
    ?assertEqual(SysId, maps:get(<<"integration_system_id">>, Origin)),
    ?assertEqual(true, maps:get(<<"non_e2ee">>, Origin)),
    ok.

t_valid_human(State) ->
    R = post(State, base_body(State), <<"intapi-t09-k2">>),
    ?assertEqual(200, maps:get(status, R), {case_id, <<"INT-09-PARAM-002">>, r, R}),
    Json = json(R),
    MsgId = maps:get(<<"msg_id">>, Json),
    ?assertEqual(<<"human">>, maps:get(<<"sender_kind">>, Json)),
    SysId = sso_system_id(State),
    FromUid = intbe02_http_support:fixture(prin_a, State),
    ?assertEqual(FromUid, maps:get(<<"sender_user_id">>, Json)),
    ?assertEqual(<<"integration_system">>, maps:get(<<"origin_kind">>, Json)),
    ?assertEqual(SysId, maps:get(<<"integration_system_id">>, Json)),
    ?assertEqual(null, maps:get(<<"origin_application_id">>, Json)),
    {ok, [Row]} =
        elib_pg:query(
            maps:get(conn, State),
            <<"SELECT from_id FROM msg_c2c WHERE msg_id = $1">>,
            [MsgId]
        ),
    ?assertEqual(FromUid, maps:get(<<"from_id">>, Row)),
    {ok, [Origin]} =
        elib_pg:query(
            maps:get(conn, State),
            <<
                "SELECT sender_kind, sender_user_id, application_id, integration_system_id"
                " FROM enterprise_message_origin WHERE msg_id = $1"
            >>,
            [MsgId]
        ),
    ?assertEqual(<<"human">>, maps:get(<<"sender_kind">>, Origin)),
    ?assertEqual(FromUid, maps:get(<<"sender_user_id">>, Origin)),
    ?assertEqual(null, maps:get(<<"application_id">>, Origin)),
    ?assertEqual(SysId, maps:get(<<"integration_system_id">>, Origin)),
    ok.

t_missing_sender_mode(State) ->
    R = post(State, maps:remove(<<"sender_mode">>, base_body(State)), <<"intapi-t09-k3">>),
    ?assertEqual(400, maps:get(status, R), {case_id, <<"INT-09-PARAM-003">>, r, R}),
    ?assertEqual(<<"invalid_request">>, error_code(R)),
    ok.

t_unknown_sender_mode(State) ->
    R = post(
        State,
        (base_body(State))#{<<"sender_mode">> => <<"robot">>},
        <<"intapi-t09-k4">>
    ),
    ?assertEqual(400, maps:get(status, R), {case_id, <<"INT-09-PARAM-004">>, r, R}),
    ?assertEqual(<<"invalid_request">>, error_code(R)),
    ok.

t_application_mode_retired(State) ->
    %% R08（IMBOY_Internal_API_ROOT）：应用凭证域退役后 ibs_ 源无 App
    %% principal——sender_mode=application 在 internal 面 fail-closed
    %% （真实主体必须是 Human 代发或系统自身，application_id 不充当默认身份）。
    Body = maps:remove(<<"sender_user_id">>, base_body(State)),
    R = post(State, Body#{<<"sender_mode">> => <<"application">>}, <<"intapi-t09-k5">>),
    ?assertEqual(400, maps:get(status, R), {case_id, <<"INT-09-PARAM-005">>, r, R}),
    ?assertEqual(<<"invalid_request">>, error_code(R)),
    ok.

t_missing_recipient(State) ->
    R = post(
        State,
        maps:remove(<<"recipient_user_id">>, base_body(State)),
        <<"intapi-t09-k6">>
    ),
    ?assertEqual(400, maps:get(status, R), {case_id, <<"INT-09-PARAM-006">>, r, R}),
    ?assertEqual(<<"invalid_request">>, error_code(R)),
    ok.

t_recipient_unmapped(State) ->
    Body = (base_body(State))#{<<"recipient_user_id">> => <<"nobody-mapped-recipient">>},
    R = post(State, Body, <<"intapi-t09-k7">>),
    ?assertEqual(422, maps:get(status, R), {case_id, <<"INT-09-PARAM-007">>, r, R}),
    ?assertEqual(<<"identity_not_mapped">>, error_code(R)),
    ok.

t_missing_msg_type(State) ->
    R = post(State, maps:remove(<<"msg_type">>, base_body(State)), <<"intapi-t09-k8">>),
    ?assertEqual(400, maps:get(status, R), {case_id, <<"INT-09-PARAM-008">>, r, R}),
    ?assertEqual(<<"invalid_request">>, error_code(R)),
    ok.

t_unknown_msg_type(State) ->
    %% DRIFT-09a 实现真值：build_payload 白名单五枚举，video 不在其中
    R = post(State, (base_body(State))#{<<"msg_type">> => <<"video">>}, <<"intapi-t09-k9">>),
    ?assertEqual(400, maps:get(status, R), {case_id, <<"INT-09-PARAM-009">>, r, R}),
    ?assertEqual(<<"invalid_request">>, error_code(R)),
    ok.

t_text_no_content(State) ->
    R = post(State, maps:remove(<<"content">>, base_body(State)), <<"intapi-t09-k10">>),
    ?assertEqual(400, maps:get(status, R), {case_id, <<"INT-09-PARAM-010">>, r, R}),
    ?assertEqual(<<"invalid_request">>, error_code(R)),
    ok.

t_content_empty(State) ->
    R = post(State, (base_body(State))#{<<"content">> => <<>>}, <<"intapi-t09-k11">>),
    ?assertEqual(400, maps:get(status, R), {case_id, <<"INT-09-PARAM-011">>, r, R}),
    ?assertEqual(<<"invalid_request">>, error_code(R)),
    ok.

t_content_too_long(State) ->
    R = post(
        State,
        (base_body(State))#{<<"content">> => binary:copy(<<"c">>, 4001)},
        <<"intapi-t09-k12">>
    ),
    ?assertEqual(400, maps:get(status, R), {case_id, <<"INT-09-PARAM-012">>, r, R}),
    ?assertEqual(<<"invalid_request">>, error_code(R)),
    ok.

t_human_no_sender(State) ->
    Body = maps:remove(<<"sender_user_id">>, base_body(State)),
    R = post(State, Body#{<<"sender_mode">> => <<"human">>}, <<"intapi-t09-k13">>),
    ?assertEqual(400, maps:get(status, R), {case_id, <<"INT-09-PARAM-013">>, r, R}),
    ?assertEqual(<<"invalid_request">>, error_code(R)),
    ok.

t_application_with_sender(State) ->
    %% INV-5：application 态出现 sender_user_id 即拒
    Body = (base_body(State))#{<<"sender_mode">> => <<"application">>},
    R = post(State, Body, <<"intapi-t09-k14">>),
    ?assertEqual(400, maps:get(status, R), {case_id, <<"INT-09-PARAM-014">>, r, R}),
    ?assertEqual(<<"invalid_request">>, error_code(R)),
    ok.

t_forbidden_display_alias(State) ->
    %% BE08 五别名之一出现即拒
    Body = (base_body(State))#{<<"sender_display_name">> => <<"Fake Bot">>},
    R = post(State, Body, <<"intapi-t09-k15">>),
    ?assertEqual(400, maps:get(status, R), {case_id, <<"INT-09-PARAM-015">>, r, R}),
    ?assertEqual(<<"invalid_request">>, error_code(R)),
    ok.

t_forbidden_as_user(State) ->
    Body = (base_body(State))#{<<"as_user_id">> => 995011},
    R = post(State, Body, <<"intapi-t09-k16">>),
    ?assertEqual(400, maps:get(status, R), {case_id, <<"INT-09-PARAM-016">>, r, R}),
    ?assertEqual(<<"invalid_request">>, error_code(R)),
    ok.

t_image_no_object_key(State) ->
    Body = (base_body(State))#{<<"msg_type">> => <<"image">>},
    R = post(State, Body, <<"intapi-t09-k17">>),
    ?assertEqual(400, maps:get(status, R), {case_id, <<"INT-09-PARAM-017">>, r, R}),
    ?assertEqual(<<"invalid_request">>, error_code(R)),
    ok.

t_link_card_no_url(State) ->
    Body = (base_body(State))#{<<"msg_type">> => <<"link_card">>, <<"title">> => <<"t">>},
    R = post(State, Body, <<"intapi-t09-k18">>),
    ?assertEqual(400, maps:get(status, R), {case_id, <<"INT-09-PARAM-018">>, r, R}),
    ?assertEqual(<<"invalid_request">>, error_code(R)),
    ok.

t_link_card_bad_scheme(State) ->
    Body = (base_body(State))#{
        <<"msg_type">> => <<"link_card">>,
        <<"title">> => <<"t">>,
        <<"url">> => <<"ftp://example.invalid/file">>
    },
    R = post(State, Body, <<"intapi-t09-k19">>),
    ?assertEqual(400, maps:get(status, R), {case_id, <<"INT-09-PARAM-019">>, r, R}),
    ?assertEqual(<<"invalid_request">>, error_code(R)),
    ok.

t_action_params_wrong_type(State) ->
    %% 真值：action_params 仅 business_action_card 分支校验（logic
    %% action_params/1 非 map → invalid_action_params）——card 语境必拒
    Body = (base_body(State))#{
        <<"msg_type">> => <<"business_action_card">>,
        <<"title">> => <<"approval">>,
        <<"action_type">> => <<"open_url">>,
        <<"action_params">> => <<"not-a-map">>
    },
    R = post(State, Body, <<"intapi-t09-k20">>),
    ?assertEqual(400, maps:get(status, R), {case_id, <<"INT-09-PARAM-020">>, r, R}),
    ?assertEqual(<<"invalid_request">>, error_code(R)),
    ok.

t_action_params_ignored_outside_card(State) ->
    %% text 分支不读 action_params → 静默忽略 200（可选键宽收同族真值）
    Body = (base_body(State))#{<<"action_params">> => <<"not-a-map">>},
    R = post(State, Body, <<"intapi-t09-k23">>),
    ?assertEqual(
        200,
        maps:get(status, R),
        {case_id, <<"INT-09-PARAM-024">>, r, R}
    ),
    ok.

t_width_silent_drop(State) ->
    %% 可选键宽收：width 非正整数静默不带 → 200 且 payload 无 width
    Body = (base_body(State))#{
        <<"msg_type">> => <<"image">>,
        <<"object_key">> => maps:get(own_object_key, State),
        <<"width">> => -5,
        <<"height">> => 100
    },
    R = post(State, Body, <<"intapi-t09-k21">>),
    Status = maps:get(status, R),
    case Status of
        200 -> ok;
        Other -> io:format(user, "~nT09DBG width status=~p body=~p~n", [Other, maps:get(body, R)])
    end,
    ?assertEqual(200, Status, {case_id, <<"INT-09-PARAM-021">>, r, R}),
    MsgId = maps:get(<<"msg_id">>, json(R)),
    {ok, [Row]} =
        elib_pg:query(
            maps:get(conn, State),
            <<"SELECT payload::text AS payload FROM msg_c2c WHERE msg_id = $1">>,
            [MsgId]
        ),
    Payload = jsone:decode(maps:get(<<"payload">>, Row)),
    ?assertEqual(false, maps:is_key(<<"width">>, Payload), {width_leaked, Payload}),
    ok.

t_description_silent_drop(State) ->
    Body = (base_body(State))#{
        <<"description">> => binary:copy(<<"d">>, 2001)
    },
    R = post(State, Body, <<"intapi-t09-k22">>),
    Status = maps:get(status, R),
    case Status of
        200 -> ok;
        Other -> io:format(user, "~nT09DBG desc status=~p body=~p~n", [Other, maps:get(body, R)])
    end,
    ?assertEqual(200, Status, {case_id, <<"INT-09-PARAM-022">>, r, R}),
    MsgId = maps:get(<<"msg_id">>, json(R)),
    {ok, [Row]} =
        elib_pg:query(
            maps:get(conn, State),
            <<"SELECT payload::text AS payload FROM msg_c2c WHERE msg_id = $1">>,
            [MsgId]
        ),
    Payload = jsone:decode(maps:get(<<"payload">>, Row)),
    ?assertEqual(false, maps:is_key(<<"description">>, Payload), {desc_leaked, Payload}),
    ok.

t_no_idem(State) ->
    Headers = intbe02_sso_support:sys_headers(State),
    R = intbe02_http_support:http(
        maps:get(port, State), <<"POST">>, ?PATH, base_body(State), Headers
    ),
    ?assertEqual(400, maps:get(status, R), {case_id, <<"INT-09-PARAM-023">>, r, R}),
    ?assertEqual(<<"invalid_request">>, error_code(R)),
    ok.

t_idem_replay(State) ->
    %% 重放 PARAM-002 的 key+字节同 body（存证响应原样回放，零新行）
    Key = <<"intapi-t09-k2">>,
    R1 = post(State, base_body(State), Key),
    ?assertEqual(200, maps:get(status, R1), {first_call, R1}),
    Body1 = maps:get(body, R1),
    R2 = post(State, base_body(State), Key),
    ?assertEqual(200, maps:get(status, R2), {replay_status, R2}),
    ?assertEqual(Body1, maps:get(body, R2), {replay_body_differs, R1, R2}),
    MsgId = maps:get(<<"msg_id">>, json(R1)),
    {ok, Rows} =
        elib_pg:query(
            maps:get(conn, State),
            <<"SELECT msg_id FROM msg_c2c WHERE msg_id = $1">>,
            [MsgId]
        ),
    ?assertEqual(1, length(Rows), {replay_should_not_insert, Rows}),
    ok.

t_idem_conflict(State) ->
    R = post(
        State,
        (base_body(State))#{<<"content">> => <<"different body">>},
        <<"intapi-t09-k2">>
    ),
    ?assertEqual(409, maps:get(status, R), {case_id, <<"INT-09-IDEM-002">>, r, R}),
    ?assertEqual(<<"idempotency_conflict">>, error_code(R)),
    ok.

%%%===================================================================
%%% Helpers
%%%===================================================================

%% human 态最小合法 body（ibs_ 源：EXT_H1→PRIN_A(995014)，EXT_H2→H_A2(995012)）
base_body(State) ->
    #{
        <<"sender_mode">> => <<"human">>,
        <<"sender_user_id">> => intbe02_http_support:fixture(ext_h1, State),
        <<"recipient_user_id">> => intbe02_http_support:fixture(ext_h2, State),
        <<"msg_type">> => <<"text">>,
        <<"content">> => <<"intapi direct message matrix">>
    }.

post(State, Body, IdemKey) ->
    intbe02_sso_support:sys_http(
        State, <<"POST">>, ?PATH, Body, intbe02_http_support:idem(IdemKey)
    ).

sso_system_id(State) ->
    maps:get(system_id, maps:get(sso, State)).

error_code(R) ->
    Error = maps:get(<<"error">>, jsone:decode(maps:get(body, R))),
    maps:get(<<"code">>, Error).

json(R) ->
    jsone:decode(maps:get(body, R)).

%% confirmed 附件夹具（R08：ibs_ 系统槽位 eis/<org>/<sys>/ + 系统 scope_ref）
confirmed_attachment(State) ->
    C = maps:get(conn, State),
    Org = intbe02_http_support:fixture(org_a, State),
    SysId = sso_system_id(State),
    Ref = enterprise_asset_repo:scope_ref(integration_system, Org, SysId),
    Key =
        <<"eis/", (integer_to_binary(Org))/binary, "/", (integer_to_binary(SysId))/binary,
            "/20261208/intapi-matrix/fixture.txt">>,
    {ok, _, _} = enterprise_asset_repo:confirm_save_tx(C, Key, <<"text/plain">>, 3, #{
        scope_ref => Ref, <<"origin_integration_system_id">> => SysId
    }),
    {ok, _} = enterprise_asset_repo:find_confirmed_system_tx(C, Org, SysId, Key),
    Key.
