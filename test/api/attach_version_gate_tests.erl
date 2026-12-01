-module(attach_version_gate_tests).
-moduledoc "U-BE-04/U-BE-05：新上传会话硬版本门（V5 PUT presign register 与\n"
"direct-v1 register 共用 min_vsn 真源；status/renew 不设门保证已有会话排空）。\n"
"负向：低于生效最低版本 → 426/5071 upgrade 信封，无 put_url、无登记、无对象写；\n"
"判定链异常 → fail-closed 503。正向：达到最低版本放行；未配置版本记录放行\n"
"（文档化 rollout 缺省）。".

-include_lib("eunit/include/eunit.hrl").

-define(MIN_VSN, <<"9.9.9">>).
-define(VERSION_ROW, #{
    <<"type">> => <<"android">>,
    <<"vsn">> => <<"10.0.0">>,
    <<"min_supported_vsn">> => ?MIN_VSN,
    <<"force_update">> => false,
    <<"grayscale_percent">> => 100,
    <<"upgrade_type">> => <<"recommend">>
}).

%% ===================================================================
%% app_version_logic:min_vsn_gate —— 判定真源（与 e2ee_gate 同源）
%% ===================================================================

min_vsn_gate_judgment_test_() ->
    [
        {"below effective min -> block with MinVsn", fun below_min_blocks/0},
        {"equal to effective min -> allow", fun equal_min_allows/0},
        {"missing vsn header counts as 0.0.0 -> block when gate configured",
            fun missing_vsn_blocks/0},
        {"no version record for platform -> allow (rollout default)", fun no_record_allows/0},
        {"effective min 0.0.0 -> allow", fun zero_min_allows/0},
        {"e2ee_gate delegates to same truth source", fun e2ee_gate_delegates/0}
    ].

mock_gate_env() ->
    Modules = [app_version_ds, app_version_policy_ds],
    meck:new(Modules, [passthrough, no_link]),
    Modules.

mock_version_row(Row) ->
    meck:expect(app_version_ds, find, fun(_Cos, _Region) -> Row end),
    meck:expect(app_version_policy_ds, find_by_type, fun(_Cos) ->
        #{<<"min_vsn">> => <<"0.0.0">>}
    end).

below_min_blocks() ->
    Modules = mock_gate_env(),
    try
        mock_version_row(?VERSION_ROW),
        ?assertEqual({block, ?MIN_VSN}, app_version_logic:min_vsn_gate(<<"1.0.0">>, <<"android">>)),
        lists:foreach(fun(M) -> ?assert(meck:validate(M)) end, Modules)
    after
        meck:unload()
    end.

equal_min_allows() ->
    Modules = mock_gate_env(),
    try
        mock_version_row(?VERSION_ROW),
        ?assertEqual(allow, app_version_logic:min_vsn_gate(?MIN_VSN, <<"android">>)),
        lists:foreach(fun(M) -> ?assert(meck:validate(M)) end, Modules)
    after
        meck:unload()
    end.

missing_vsn_blocks() ->
    Modules = mock_gate_env(),
    try
        mock_version_row(?VERSION_ROW),
        ?assertEqual({block, ?MIN_VSN}, app_version_logic:min_vsn_gate(undefined, <<"android">>)),
        lists:foreach(fun(M) -> ?assert(meck:validate(M)) end, Modules)
    after
        meck:unload()
    end.

no_record_allows() ->
    Modules = mock_gate_env(),
    try
        mock_version_row(#{}),
        ?assertEqual(allow, app_version_logic:min_vsn_gate(<<"0.0.1">>, <<"android">>)),
        lists:foreach(fun(M) -> ?assert(meck:validate(M)) end, Modules)
    after
        meck:unload()
    end.

zero_min_allows() ->
    Modules = mock_gate_env(),
    try
        mock_version_row(#{<<"vsn">> => <<"10.0.0">>, <<"min_supported_vsn">> => <<"0.0.0">>}),
        ?assertEqual(allow, app_version_logic:min_vsn_gate(<<"0.0.1">>, <<"android">>)),
        lists:foreach(fun(M) -> ?assert(meck:validate(M)) end, Modules)
    after
        meck:unload()
    end.

e2ee_gate_delegates() ->
    Modules = mock_gate_env(),
    try
        mock_version_row(?VERSION_ROW),
        ?assertEqual(
            app_version_logic:min_vsn_gate(<<"1.0.0">>, <<"android">>),
            app_version_logic:e2ee_gate(<<"1.0.0">>, <<"android">>)
        ),
        ?assertEqual({block, ?MIN_VSN}, app_version_logic:e2ee_gate(<<"1.0.0">>, <<"android">>)),
        ?assertEqual(allow, app_version_logic:e2ee_gate(<<"1.0.0">>, <<>>)),
        lists:foreach(fun(M) -> ?assert(meck:validate(M)) end, Modules)
    after
        meck:unload()
    end.

%% ===================================================================
%% V5 PUT presign register 门
%% ===================================================================

v5_gate_test_() ->
    [
        {"below-min presign register -> 426 upgrade envelope, no presign call",
            fun v5_register_blocked/0},
        {"gate judge error -> fail-closed 503, no presign call", fun v5_judge_error_fail_closed/0},
        {"below-min but operation=status stays open (drain preserved)", fun v5_status_not_gated/0},
        {"below-min but operation=renew stays open (drain preserved)", fun v5_renew_not_gated/0}
    ].

%% 构造带 vsn/cos 头的 cowboy_req mock 环境；返回 {Modules, CaptureFun}
mock_req_env() ->
    Modules = [cowboy_req, auth_ds],
    meck:new(Modules, [passthrough, no_link]),
    meck:expect(cowboy_req, method, fun(_) -> <<"GET">> end),
    meck:expect(cowboy_req, header, fun
        (<<"vsn">>, _, _) -> <<"1.0.0">>;
        (<<"cos">>, _, _) -> <<"android">>;
        (_, _, Default) -> Default
    end),
    meck:expect(cowboy_req, parse_qs, fun(_) -> [] end),
    meck:expect(cowboy_req, set_resp_header, fun(_K, _V, R) -> R end),
    meck:expect(cowboy_req, reply, fun(HttpStatus, Headers, Body, R) ->
        R#{test_status => HttpStatus, test_headers => Headers, test_body => Body}
    end),
    meck:expect(auth_ds, current_uid, fun(_) -> 7 end),
    {Modules, fun(Req) ->
        {ok, Result, #{}} = attach_handler:init(Req, #{action => presign}),
        Result
    end}.

capture(Result) ->
    {
        maps:get(test_status, Result),
        jsone:decode(maps:get(test_body, Result))
    }.

v5_register_blocked() ->
    Modules0 = [app_version_ds, app_version_policy_ds, attach_logic],
    {ReqModules, Run} = mock_req_env(),
    Modules = ReqModules ++ Modules0,
    meck:new(Modules0, [passthrough, no_link]),
    try
        mock_version_row(?VERSION_ROW),
        %% 登记与签发必须完全不可达：任何调用立即失败
        meck:expect(attach_logic, presign, fun(_U, _F, _M, _S, _R, _C) ->
            erlang:error(presign_must_not_be_reached)
        end),
        Req = #{},
        Result = Run(Req),
        ?assertEqual(426, maps:get(test_status, Result)),
        Envelope = jsone:decode(maps:get(test_body, Result)),
        ?assertEqual(5071, maps:get(<<"code">>, Envelope)),
        ?assertEqual(<<"app_version_too_low">>, maps:get(<<"msg">>, Envelope)),
        Meta = maps:get(<<"payload">>, Envelope),
        ?assertEqual(<<"upgrade_client">>, maps:get(<<"retry_action">>, Meta)),
        ?assertEqual(?MIN_VSN, maps:get(<<"min_vsn">>, Meta)),
        %% 响应体内绝不出现 put_url / 签名 URL / 凭据（U-BE-05）
        ?assertNot(maps:is_key(<<"put_url">>, Envelope)),
        BodyBin = maps:get(test_body, Result),
        ?assertEqual(nomatch, binary:match(BodyBin, [<<"put_url">>, <<"X-Amz">>, <<"Signature">>])),
        ?assert(meck:validate(attach_logic)),
        ?assertEqual(0, meck:num_calls(attach_logic, presign, 6)),
        lists:foreach(fun(M) -> ?assert(meck:validate(M)) end, Modules)
    after
        meck:unload()
    end.

v5_judge_error_fail_closed() ->
    Modules0 = [app_version_ds, attach_logic],
    {ReqModules, Run} = mock_req_env(),
    Modules = ReqModules ++ Modules0,
    meck:new(Modules0, [passthrough, no_link]),
    try
        %% 判定链异常（DB 返回脏数据/不可用）→ fail-closed：503，无 URL。
        %% 用「返回非 map 脏值」触发判定链崩溃（maps:size badarg），
        %% 不在 mock 内部 erlang:error（异常在 mock 里会污染 meck:validate）。
        meck:expect(app_version_ds, find, fun(_Cos, _Region) ->
            garbage_not_a_map
        end),
        meck:expect(attach_logic, presign, fun(_U, _F, _M, _S, _R, _C) ->
            erlang:error(presign_must_not_be_reached)
        end),
        Result = Run(#{}),
        {Status, Envelope} = capture(Result),
        ?assertEqual(200, Status),
        ?assertEqual(503, maps:get(<<"code">>, Envelope)),
        ?assertNot(maps:is_key(<<"put_url">>, Envelope)),
        ?assertEqual(0, meck:num_calls(attach_logic, presign, 6)),
        lists:foreach(fun(M) -> ?assert(meck:validate(M)) end, Modules)
    after
        meck:unload()
    end.

v5_status_not_gated() ->
    Modules0 = [app_version_ds, app_version_policy_ds, attachment_ds, attach_logic],
    {ReqModules, Run} = mock_req_env(),
    Modules = ReqModules ++ Modules0,
    meck:new(Modules0, [passthrough, no_link]),
    try
        mock_version_row(?VERSION_ROW),
        meck:expect(cowboy_req, parse_qs, fun(_) ->
            [{<<"operation">>, <<"status">>}, {<<"client_upload_id">>, <<"c0ffee">>}]
        end),
        Row = #{
            <<"creator_user_id">> => 7,
            <<"client_upload_id">> => <<"c0ffee">>,
            <<"object_key">> => <<"u7/file/2026/k">>,
            <<"session_state">> => <<"registered">>,
            <<"session_deadline">> => <<"2030-01-01T00:00:00Z">>,
            <<"upload_expires_at">> => <<"2029-01-01T00:00:00Z">>,
            <<"storage_driver">> => <<"s3">>,
            <<"storage_namespace">> => <<"ns">>,
            <<"storage_container">> => <<"bucket">>,
            <<"storage_locator_sha256">> => <<"ab">>
        },
        meck:expect(attachment_ds, status_lookup, fun(_IdOrKey) -> {ok, Row} end),
        meck:expect(attach_logic, reauthorize_upload_session, fun(_Uid, _Row) -> ok end),
        Result = Run(#{}),
        {Status, Envelope} = capture(Result),
        ?assertEqual(200, Status),
        ?assertEqual(0, maps:get(<<"code">>, Envelope)),
        Data = maps:get(<<"payload">>, Envelope),
        ?assertEqual(<<"registered">>, maps:get(<<"session_state">>, Data)),
        ?assertEqual(true, maps:get(<<"can_resume">>, Data)),
        ?assertEqual(1, meck:num_calls(attachment_ds, status_lookup, 1)),
        lists:foreach(fun(M) -> ?assert(meck:validate(M)) end, Modules)
    after
        meck:unload()
    end.

v5_renew_not_gated() ->
    Modules0 = [
        app_version_ds, app_version_policy_ds, attachment_ds, attach_logic, attachment_storage
    ],
    {ReqModules, Run} = mock_req_env(),
    Modules = ReqModules ++ Modules0,
    meck:new(Modules0, [passthrough, no_link]),
    try
        mock_version_row(?VERSION_ROW),
        meck:expect(cowboy_req, parse_qs, fun(_) ->
            [{<<"operation">>, <<"renew">>}, {<<"client_upload_id">>, <<"c0ffee">>}]
        end),
        Row = #{
            <<"creator_user_id">> => 7,
            <<"client_upload_id">> => <<"c0ffee">>,
            <<"object_key">> => <<"u7/file/2026/k">>,
            <<"bucket">> => <<"bucket">>,
            <<"scope">> => <<"private">>,
            <<"session_state">> => <<"registered">>,
            <<"session_deadline">> => <<"2030-01-01T00:00:00Z">>,
            <<"upload_registration">> => #{
                <<"declaration">> => #{<<"mime">> => <<"image/jpeg">>}
            }
        },
        meck:expect(attachment_ds, status_lookup, fun(_IdOrKey) -> {ok, Row} end),
        meck:expect(attach_logic, reauthorize_upload_session, fun(_Uid, _Row) -> ok end),
        meck:expect(attachment_storage, session_location, fun(_Key) -> {ok, #{<<"ok">> => true}} end),
        meck:expect(attachment_ds, renew_capability, fun(_Key, _Uid, _Exp) ->
            {ok, #{committed_expires_at => erlang:system_time(second) + 600}}
        end),
        meck:expect(attachment_storage, presign_put_snapshot, fun(_Snap, _Mime, _Ttl) ->
            {ok, <<"https://s3.example.test/put?REDACTED">>}
        end),
        Result = Run(#{}),
        {Status, Envelope} = capture(Result),
        ?assertEqual(200, Status),
        ?assertEqual(0, maps:get(<<"code">>, Envelope)),
        Data = maps:get(<<"payload">>, Envelope),
        ?assertEqual(<<"resume_same_key">>, maps:get(<<"retry_action">>, Data)),
        ?assert(maps:is_key(<<"put_url">>, Data)),
        ?assertEqual(1, meck:num_calls(attachment_storage, presign_put_snapshot, 3)),
        lists:foreach(fun(M) -> ?assert(meck:validate(M)) end, Modules)
    after
        meck:unload()
    end.

%% ===================================================================
%% direct-v1 register 门
%% ===================================================================

dv1_gate_test_() ->
    [
        {"below-min dv1 register -> 5071 envelope, register logic not called",
            fun dv1_register_blocked/0},
        {"current-version dv1 register passes gate", fun dv1_register_allowed/0}
    ].

mock_dv1_env() ->
    Modules = [cowboy_req, auth_ds],
    meck:new(Modules, [passthrough, no_link]),
    meck:expect(cowboy_req, method, fun(_) -> <<"POST">> end),
    meck:expect(cowboy_req, header, fun
        (<<"vsn">>, _, _) -> <<"1.0.0">>;
        (<<"cos">>, _, _) -> <<"android">>;
        (_, _, Default) -> Default
    end),
    meck:expect(cowboy_req, read_body, fun(_R) ->
        erlang:error(body_must_not_be_read_before_gate)
    end),
    meck:expect(cowboy_req, reply, fun(HttpStatus, Headers, Body, R) ->
        R#{test_status => HttpStatus, test_headers => Headers, test_body => Body}
    end),
    meck:expect(auth_ds, current_uid, fun(_) -> 7 end),
    {Modules, fun() ->
        Req0 = #{bindings => #{action => <<"register">>}},
        {ok, Result, #{}} = attach_direct_handler:init(Req0, #{}),
        Result
    end}.

dv1_register_blocked() ->
    Modules0 = [app_version_ds, app_version_policy_ds, attach_direct_logic],
    {ReqModules, Run} = mock_dv1_env(),
    Modules = ReqModules ++ Modules0,
    meck:new(Modules0, [passthrough, no_link]),
    try
        mock_version_row(?VERSION_ROW),
        meck:expect(attach_direct_logic, register, fun(_U, _S, _SR, _C, _F, _CT) ->
            erlang:error(register_must_not_be_reached)
        end),
        Result = Run(),
        ?assertEqual(200, maps:get(test_status, Result)),
        Envelope = jsone:decode(maps:get(test_body, Result)),
        ?assertEqual(5071, maps:get(<<"code">>, Envelope)),
        %% DV1 reply_err/5 走 elib_response:error/4：retry_action/min_vsn
        %% 为信封顶层 options 键（与其他 DV1 错误信封同形，协议 §2）
        ?assertEqual(<<"upgrade_client">>, maps:get(<<"retry_action">>, Envelope)),
        ?assertEqual(?MIN_VSN, maps:get(<<"min_vsn">>, Envelope)),
        %% 信封不含任何会话能力
        ?assertNot(maps:is_key(<<"put_url">>, Envelope)),
        ?assertNot(maps:is_key(<<"grant_url">>, Envelope)),
        BodyBin = maps:get(test_body, Result),
        ?assertEqual(
            nomatch, binary:match(BodyBin, [<<"X-Amz">>, <<"Signature">>, <<"put_url">>])
        ),
        ?assertEqual(0, meck:num_calls(attach_direct_logic, register, 6)),
        lists:foreach(fun(M) -> ?assert(meck:validate(M)) end, Modules)
    after
        meck:unload()
    end.

dv1_register_allowed() ->
    Modules0 = [app_version_ds, app_version_policy_ds, attach_direct_logic],
    {ReqModules, Run} = mock_dv1_env(),
    Modules = ReqModules ++ Modules0,
    meck:new(Modules0, [passthrough, no_link]),
    try
        mock_version_row(?VERSION_ROW),
        %% 达到最低版本的客户端通过门（正文读取与 register 逻辑照常可达）
        meck:expect(cowboy_req, header, fun
            (<<"vsn">>, _, _) -> ?MIN_VSN;
            (<<"cos">>, _, _) -> <<"android">>;
            (_, _, Default) -> Default
        end),
        meck:expect(cowboy_req, read_body, fun(_R) ->
            {ok, <<"{\"filename\":\"x.jpg\"}">>, <<>>}
        end),
        meck:expect(attach_direct_logic, register, fun(_U, _S, _SR, _C, _F, _CT) ->
            {error, legacy_session_conflict}
        end),
        Result = Run(),
        Envelope = jsone:decode(maps:get(test_body, Result)),
        ?assertEqual(409, maps:get(<<"code">>, Envelope)),
        ?assertEqual(1, meck:num_calls(attach_direct_logic, register, 6)),
        lists:foreach(fun(M) -> ?assert(meck:validate(M)) end, Modules)
    after
        meck:unload()
    end.
