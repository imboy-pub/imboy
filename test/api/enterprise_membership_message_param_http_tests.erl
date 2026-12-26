%%% @doc P08b：INT-49 PATCH /directory/memberships（成员状态 CAS）+ INT-50
%%% POST /channels/{channel_id}/messages（频道消息）参数级真实 HTTP 集成
%%% 测试（A1-d 缺口两 op 矩阵 0）。
%%%
%%% 断言基准 = handler/logic 实际行为（enterprise_directory_member_logic +
%%% enterprise_channel_message_logic + enterprise_message_logic）：
%%%  * INT-49（幂等 required）：四键必填（缺一 → 400）；status 枚举
%%%    active/suspended（bogus → 400）；未知目标 → 404 resource_not_found；
%%%    **managed 六重谓词正例留 P08c sync 卡**（无 source 种子时全 404）；
%%%  * INT-50（幂等 required；digest=路径+canonical body）：system 态
%%%    valid text → 200 {msg_id,sender_kind,...} + DB msg_channel 行 +
%%%    enterprise_message_origin 账本 + 审计 message.enterprise.accepted；
%%%    application 态带 sender_user_id → 400；黑名单字段
%%%    sender_display_name → 400 forbidden_field；缺 msg_type/bogus msg_type
%%%    → 400；text 缺 content → 400；content 4001B → 400；未知频道 → 404
%%%    no-oracle；human 态未映射 ext → 422 identity_not_mapped；human 态已
%%%    映射非订阅者 → 403；缺幂等键 → 400；重放存证/异 body → 409。
%%%
%%% R08（IMBOY_Internal_API_ROOT）：R04 应用凭证域退役后全链走 ibs_ 系统腿
%%% ——setup 换 intbe02_sso_support:setup_all/0，请求头换 sys_http/sys_headers；
%%% setup 为 sso 系统种 chn_a1 的频道目标 grant（system 发送边界）。
%%% 载体：chn_a1（harness，status=1）；human 正例（订阅者链）随 sync 卡。
%%% 执行：`IMBOYENV=test EUNIT_CONFIG=config/sys.intapi-test.config
%%% make eunit t=enterprise_membership_message_param_http_tests`。
-module(enterprise_membership_message_param_http_tests).

-include_lib("eunit/include/eunit.hrl").

-define(P_MEMBERS, <<"/api/internal/v1/directory/memberships">>).
-define(T50_KEY, <<"intapi-t50-k1">>).

%%%===================================================================
%%% Suite
%%%===================================================================

membership_message_matrix_test_() ->
    {timeout, 900, {setup, fun setup/0, fun teardown/1, fun build_cases/1}}.

setup() ->
    State0 = intbe02_sso_support:setup_all(),
    #{conn := C} = State0,
    SysId = maps:get(system_id, maps:get(sso, State0)),
    OrgA = intbe02_http_support:fixture(org_a, State0),
    Chn = intbe02_http_support:fixture(chn_a1, State0),
    ok = enterprise_announcement_target_grant_repo:replace_tx(
        C, SysId, OrgA, [{channel, Chn}]
    ),
    State0.

teardown(State) ->
    intbe02_sso_support:teardown_all(State).

build_cases(State) ->
    ok = intbe02_http_support:cover(<<"INT-49">>, State),
    ok = intbe02_http_support:cover(<<"INT-50">>, State),
    Chn = chn_a1_id(State),
    [
        %% ---- INT-49 memberships PATCH ----
        {<<"INT-49-PARAM-001 missing external_organization_id -> 400">>, fun() ->
            t49_missing(State, <<"external_organization_id">>)
        end},
        {<<"INT-49-PARAM-002 missing external_user_id -> 400">>, fun() ->
            t49_missing(State, <<"external_user_id">>)
        end},
        {<<"INT-49-PARAM-003 missing status -> 400">>, fun() ->
            t49_missing(State, <<"status">>)
        end},
        {<<"INT-49-PARAM-004 missing expected_member_version -> 400">>, fun() ->
            t49_missing(State, <<"expected_member_version">>)
        end},
        {<<"INT-49-PARAM-005 status bogus -> 400 invalid_request">>, fun() ->
            t49_bad_status(State)
        end},
        {<<"INT-49-PARAM-006 unknown target -> 404 resource_not_found">>, fun() ->
            t49_unknown(State)
        end},

        %% ---- INT-50 频道消息 ----
        {<<"INT-50-PARAM-001 system text -> 200 + msg_channel + origin + audit">>, fun() ->
            t50_valid(State, Chn)
        end},
        {<<"INT-50-PARAM-002 application with sender_user_id -> 400">>, fun() ->
            t50_app_with_sender(State, Chn)
        end},
        {<<"INT-50-PARAM-003 blacklisted sender_display_name -> 400">>, fun() ->
            t50_blacklist(State, Chn)
        end},
        {<<"INT-50-PARAM-004 missing msg_type -> 400">>, fun() ->
            t50_missing_type(State, Chn)
        end},
        {<<"INT-50-PARAM-005 bogus msg_type -> 400">>, fun() ->
            t50_bad_type(State, Chn)
        end},
        {<<"INT-50-PARAM-006 text without content -> 400">>, fun() ->
            t50_no_content(State, Chn)
        end},
        {<<"INT-50-PARAM-007 content 4001B -> 400">>, fun() ->
            t50_long_content(State, Chn)
        end},
        {<<"INT-50-PARAM-008 unknown channel -> 404 no-oracle">>, fun() ->
            t50_unknown_chn(State)
        end},
        {<<"INT-50-PARAM-009 human unmapped ext -> 422 identity_not_mapped">>, fun() ->
            t50_human_unmapped(State, Chn)
        end},
        {<<"INT-50-PARAM-010 human mapped non-subscriber -> 403">>, fun() ->
            t50_human_non_subscriber(State, Chn)
        end},
        {<<"INT-50-PARAM-011 missing Idempotency-Key -> 400">>, fun() ->
            t50_no_idem(State, Chn)
        end},
        {<<"INT-50-IDEM-001 same key same bytes replay -> stored response">>, fun() ->
            t50_idem_replay(State, Chn)
        end},
        {<<"INT-50-IDEM-002 same key different body -> 409">>, fun() ->
            t50_idem_conflict(State, Chn)
        end}
    ].

%%%===================================================================
%%% INT-49
%%%===================================================================

t49_missing(State, Key) ->
    Body = maps:remove(
        Key,
        #{
            <<"external_organization_id">> => <<"ext-org-1">>,
            <<"external_user_id">> => <<"ext-u-1">>,
            <<"status">> => <<"suspended">>,
            <<"expected_member_version">> => 1
        }
    ),
    R = patch(State, Body, <<"intapi-t49-k1-", Key/binary>>),
    ?assertEqual(
        400,
        maps:get(status, R),
        {case_id, <<"INT-49-PARAM-001">>, key, Key, r, R}
    ),
    ?assertEqual(<<"invalid_request">>, error_code(R)),
    ok.

t49_bad_status(State) ->
    Body =
        #{
            <<"external_organization_id">> => <<"ext-org-1">>,
            <<"external_user_id">> => <<"ext-u-1">>,
            <<"status">> => <<"bogus">>,
            <<"expected_member_version">> => 1
        },
    R = patch(State, Body, <<"intapi-t49-k2">>),
    ?assertEqual(400, maps:get(status, R), {case_id, <<"INT-49-PARAM-005">>, r, R}),
    ?assertEqual(<<"invalid_request">>, error_code(R)),
    ok.

t49_unknown(State) ->
    Body =
        #{
            <<"external_organization_id">> => <<"ext-org-1">>,
            <<"external_user_id">> => <<"nobody-x">>,
            <<"status">> => <<"suspended">>,
            <<"expected_member_version">> => 1
        },
    R = patch(State, Body, <<"intapi-t49-k3">>),
    ?assertEqual(404, maps:get(status, R), {case_id, <<"INT-49-PARAM-006">>, r, R}),
    ?assertEqual(<<"resource_not_found">>, error_code(R)),
    ok.

%%%===================================================================
%%% INT-50
%%%===================================================================

t50_valid(State, Chn) ->
    Body =
        #{
            <<"sender_mode">> => <<"system">>,
            <<"msg_type">> => <<"text">>,
            <<"content">> => <<"intapi-p08b hello">>
        },
    R = send_msg(State, Chn, Body, ?T50_KEY),
    ?assertEqual(200, maps:get(status, R), {case_id, <<"INT-50-PARAM-001">>, r, R}),
    Json = json(R),
    lists:foreach(
        fun(Key) -> ?assert(maps:is_key(Key, Json), {field_missing, Key}) end,
        [
            <<"msg_id">>,
            <<"sender_kind">>,
            <<"sender_user_id">>,
            <<"origin_kind">>,
            <<"origin_application_id">>,
            <<"accepted_at">>
        ]
    ),
    SysId = maps:get(system_id, maps:get(sso, State)),
    ?assertEqual(<<"system">>, maps:get(<<"sender_kind">>, Json)),
    ?assertEqual(SysId, maps:get(<<"integration_system_id">>, Json)),
    ?assertEqual(<<"integration_system">>, maps:get(<<"origin_kind">>, Json)),
    ?assertEqual(null, maps:get(<<"origin_application_id">>, Json)),
    MsgId = maps:get(<<"msg_id">>, Json),
    {ok, [_]} =
        elib_pg:query(
            maps:get(conn, State),
            <<"SELECT msg_id FROM enterprise_channel_message WHERE msg_id = $1">>,
            [MsgId]
        ),
    {ok, [Origin]} =
        elib_pg:query(
            maps:get(conn, State),
            <<
                "SELECT sender_kind, application_id, integration_system_id"
                " FROM enterprise_message_origin WHERE msg_id = $1"
                "   AND conversation_kind = 'channel'"
            >>,
            [MsgId]
        ),
    ?assertEqual(<<"system">>, maps:get(<<"sender_kind">>, Origin)),
    ?assertEqual(null, maps:get(<<"application_id">>, Origin)),
    ?assertEqual(SysId, maps:get(<<"integration_system_id">>, Origin)),
    {ok, [_]} =
        elib_pg:query(
            maps:get(conn, State),
            <<
                "SELECT id FROM enterprise_audit_event"
                " WHERE action = 'message.enterprise.accepted'"
            >>,
            []
        ),
    ok.

t50_app_with_sender(State, Chn) ->
    Body =
        #{
            <<"sender_mode">> => <<"application">>,
            <<"sender_user_id">> => <<"ext-h1">>,
            <<"msg_type">> => <<"text">>,
            <<"content">> => <<"x">>
        },
    R = send_msg(State, Chn, Body, <<"intapi-t50-k2">>),
    ?assertEqual(400, maps:get(status, R), {case_id, <<"INT-50-PARAM-002">>, r, R}),
    ?assertEqual(<<"invalid_request">>, error_code(R)),
    ok.

t50_blacklist(State, Chn) ->
    Body =
        #{
            <<"sender_mode">> => <<"system">>,
            <<"msg_type">> => <<"text">>,
            <<"content">> => <<"x">>,
            <<"sender_display_name">> => <<"fake">>
        },
    R = send_msg(State, Chn, Body, <<"intapi-t50-k3">>),
    ?assertEqual(400, maps:get(status, R), {case_id, <<"INT-50-PARAM-003">>, r, R}),
    ?assertEqual(<<"invalid_request">>, error_code(R)),
    ok.

t50_missing_type(State, Chn) ->
    Body = #{<<"sender_mode">> => <<"system">>, <<"content">> => <<"x">>},
    R = send_msg(State, Chn, Body, <<"intapi-t50-k4">>),
    ?assertEqual(400, maps:get(status, R), {case_id, <<"INT-50-PARAM-004">>, r, R}),
    ?assertEqual(<<"invalid_request">>, error_code(R)),
    ok.

t50_bad_type(State, Chn) ->
    Body =
        #{
            <<"sender_mode">> => <<"system">>,
            <<"msg_type">> => <<"bogus">>,
            <<"content">> => <<"x">>
        },
    R = send_msg(State, Chn, Body, <<"intapi-t50-k5">>),
    ?assertEqual(400, maps:get(status, R), {case_id, <<"INT-50-PARAM-005">>, r, R}),
    ?assertEqual(<<"invalid_request">>, error_code(R)),
    ok.

t50_no_content(State, Chn) ->
    Body = #{<<"sender_mode">> => <<"system">>, <<"msg_type">> => <<"text">>},
    R = send_msg(State, Chn, Body, <<"intapi-t50-k6">>),
    ?assertEqual(400, maps:get(status, R), {case_id, <<"INT-50-PARAM-006">>, r, R}),
    ?assertEqual(<<"invalid_request">>, error_code(R)),
    ok.

t50_long_content(State, Chn) ->
    Body =
        #{
            <<"sender_mode">> => <<"system">>,
            <<"msg_type">> => <<"text">>,
            <<"content">> => binary:copy(<<"c">>, 4001)
        },
    R = send_msg(State, Chn, Body, <<"intapi-t50-k7">>),
    ?assertEqual(400, maps:get(status, R), {case_id, <<"INT-50-PARAM-007">>, r, R}),
    ?assertEqual(<<"invalid_request">>, error_code(R)),
    ok.

t50_unknown_chn(State) ->
    Body =
        #{
            <<"sender_mode">> => <<"system">>,
            <<"msg_type">> => <<"text">>,
            <<"content">> => <<"x">>
        },
    R = send_msg(State, 995300999, Body, <<"intapi-t50-k8">>),
    ?assertEqual(404, maps:get(status, R), {case_id, <<"INT-50-PARAM-008">>, r, R}),
    ?assertEqual(<<"resource_not_found">>, error_code(R)),
    ok.

t50_human_unmapped(State, Chn) ->
    Body =
        #{
            <<"sender_mode">> => <<"human">>,
            <<"sender_user_id">> => <<"nobody-mapped-x">>,
            <<"msg_type">> => <<"text">>,
            <<"content">> => <<"x">>
        },
    R = send_msg(State, Chn, Body, <<"intapi-t50-k9">>),
    ?assertEqual(422, maps:get(status, R), {case_id, <<"INT-50-PARAM-009">>, r, R}),
    ?assertEqual(<<"identity_not_mapped">>, error_code(R)),
    ok.

t50_human_non_subscriber(State, Chn) ->
    %% EXT_H1 已映射但（无订阅种子）非 chn_a1 订阅者 → 403
    Body =
        #{
            <<"sender_mode">> => <<"human">>,
            %% ?EXT_H1 实值
            <<"sender_user_id">> => <<"intbe02-ext-h1">>,
            <<"msg_type">> => <<"text">>,
            <<"content">> => <<"x">>
        },
    R = send_msg(State, Chn, Body, <<"intapi-t50-k10">>),
    ?assertEqual(403, maps:get(status, R), {case_id, <<"INT-50-PARAM-010">>, r, R}),
    ok.

t50_no_idem(State, Chn) ->
    Headers = intbe02_sso_support:sys_headers(State),
    Body =
        #{
            <<"sender_mode">> => <<"system">>,
            <<"msg_type">> => <<"text">>,
            <<"content">> => <<"x">>
        },
    R =
        intbe02_http_support:http(
            maps:get(port, State), <<"POST">>, msg_path(Chn), Body, Headers
        ),
    ?assertEqual(400, maps:get(status, R), {case_id, <<"INT-50-PARAM-011">>, r, R}),
    ?assertEqual(<<"invalid_request">>, error_code(R)),
    ok.

t50_idem_replay(State, Chn) ->
    Body =
        #{
            <<"sender_mode">> => <<"system">>,
            <<"msg_type">> => <<"text">>,
            <<"content">> => <<"replay-me">>
        },
    R1 = send_msg(State, Chn, Body, <<"intapi-t50-k11-replay">>),
    ?assertEqual(200, maps:get(status, R1), {first_call, R1}),
    Body1 = maps:get(body, R1),
    R2 = send_msg(State, Chn, Body, <<"intapi-t50-k11-replay">>),
    ?assertEqual(200, maps:get(status, R2), {replay_status, R2}),
    ?assertEqual(Body1, maps:get(body, R2), {replay_body_differs, R1, R2}),
    ok.

t50_idem_conflict(State, Chn) ->
    Body =
        #{
            <<"sender_mode">> => <<"system">>,
            <<"msg_type">> => <<"text">>,
            <<"content">> => <<"different">>
        },
    R = send_msg(State, Chn, Body, ?T50_KEY),
    ?assertEqual(409, maps:get(status, R), {case_id, <<"INT-50-IDEM-002">>, r, R}),
    ?assertEqual(<<"idempotency_conflict">>, error_code(R)),
    ok.

%%%===================================================================
%%% Helpers
%%%===================================================================

chn_a1_id(State) ->
    intbe02_http_support:fixture(chn_a1, State).

msg_path(ChnId) ->
    ChnBin = integer_to_binary(ChnId),
    <<"/api/internal/v1/channels/", ChnBin/binary, "/messages">>.

send_msg(State, ChnId, Body, IdemKey) ->
    intbe02_sso_support:sys_http(
        State, <<"POST">>, msg_path(ChnId), Body, intbe02_http_support:idem(IdemKey)
    ).

patch(State, Body, IdemKey) ->
    intbe02_sso_support:sys_http(
        State, <<"PATCH">>, ?P_MEMBERS, Body, intbe02_http_support:idem(IdemKey)
    ).

error_code(R) ->
    Error = maps:get(<<"error">>, jsone:decode(maps:get(body, R))),
    maps:get(<<"code">>, Error).

json(R) ->
    jsone:decode(maps:get(body, R)).
