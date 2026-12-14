-module(be06_authorization_negative_matrix_tests).

%%%===================================================================
%%% @doc BE-06（PRD.md:332）authorization fail-closed 表驱动负例矩阵。
%%%
%%% 数据表 matrix()/1 的每一行 = {入口, 令牌/身份状态, 预期拒绝语义}；
%%% coverage_guard_test_ 断言每个入口的状态集合齐全——缺行直接红。
%%% 每行断言两侧：(a) 请求被拒（真实拒绝语义/既有错误码）；
%%% (b) 无副作用（DS/Repo 写函数 meck 后 num_calls == 0）。
%%%
%%% 入口与被测层（诚实边界）：
%%%   - http：auth_middleware_api_v1:execute/2（真实中间件整链）→
%%%     auth_ds:condition/5 → do_authorization/3 → verify_token/1 全真实，
%%%     仅设备签名门（HMAC verify_sign）以 passthrough meck 打桩为通过
%%%     ——签名门需设备密钥材料，且已有 auth_middleware_tests/902 覆盖；
%%%     token 状态经 token_ds/user_device_ds/auth_session_ds 边界注入。
%%%   - ws_handshake：websocket_ds:auth/4（真实握手鉴权链）。
%%%   - ws_journal_action：msg_journal_c2g_action（read/revoke WAL action，
%%%     注册于 imboy_ws_action_registry）——session gate + 租约证明 +
%%%     Journal 权威裁决。
%%%   - ws_c2g_logic：msg_c2g_logic:c2g_read/c2g_revoke（成员/所有权门）。
%%%   - http_e2ee_membership：e2ee_logic 群密钥/历史授权（成员即租户边界）。
%%%
%%% 错误码全部引用 include/error_code.hrl 既有定义（705 过期可刷新、
%%% 706 无效/畸形、901 rtk 不允许、401 缺失/吊销、503 权威不可用）。
%%% 无 PG：全部边界 meck（qr_login_pg_failure_tests 同款 [no_link] 惯例），
%%% 拒绝路径零 DB 触达。默认 deny 由"所有行 {stop}/{reply, 拒绝帧} 且
%%% 零写副作用"共同钉住。
%%% @end
%%%===================================================================

-include_lib("eunit/include/eunit.hrl").
-include("error_code.hrl").

-define(UID, 2001).
-define(DID, <<"did-be06">>).
-define(GID, 3001).
-define(OTHER_UID, 3002).
-define(PATH, <<"/api/v1/group/edit">>).
-define(EPOCH, 3).

%% ===================================================================
%% 数据表：每行 = {Id, 入口, 状态, 预期}
%% ===================================================================

matrix() ->
    [
        %% ---- HTTP /api/v1 敏感写路由（group edit）的 JWT 门 ----
        {http_missing_identity, http, missing_token, #{code => ?ERR_TOKEN_MISSING}},
        {http_expired, http, expired, #{code => 705, http => 401}},
        {http_malformed, http, malformed, #{code => 706, http => 401}},
        {http_refresh_token_not_allowed, http, wrong_purpose, #{code => 901}},
        {http_device_revoked, http, device_revoked, #{code => ?ERR_TOKEN_INVALID, http => 401}},
        {http_session_revoked, http, session_revoked, #{code => ?ERR_TOKEN_INVALID, http => 401}},
        {http_authority_backend_down, http, authority_down, #{
            code => ?ERR_SERVICE_UNAVAILABLE, http => 503
        }},
        %% ---- WebSocket 握手（websocket_ds:auth/4）----
        {ws_missing_identity, ws_handshake, missing_token, #{http => 412}},
        {ws_expired, ws_handshake, expired, #{
            http => 401, token_error => <<"expired">>, ws_state => 705
        }},
        {ws_malformed, ws_handshake, malformed, #{
            http => 401, token_error => <<"invalid">>, ws_state => 706
        }},
        {ws_refresh_token_not_allowed, ws_handshake, wrong_purpose, #{
            http => 401, token_error => <<"refresh_not_allowed">>, ws_state => 901
        }},
        {ws_device_revoked, ws_handshake, device_revoked, #{
            http => 401, token_error => <<"device_revoked">>, ws_state => 401
        }},
        {ws_session_revoked, ws_handshake, session_revoked, #{
            http => 401, token_error => <<"session_revoked">>, ws_state => 401
        }},
        {ws_authority_backend_down, ws_handshake, authority_down, #{http => 503, ws_state => 503}},
        %% ---- WS journal action（c2g read/revoke 的 WAL 受理入口）----
        {wsact_missing_auth_context, ws_journal_action, missing_auth_context, #{
            reason => <<"missing_auth_context">>
        }},
        {wsact_auth_context_mismatch, ws_journal_action, auth_context_mismatch, #{
            reason => <<"auth_context_mismatch">>
        }},
        {wsact_actor_mismatch, ws_journal_action, actor_mismatch, #{reason => <<"actor_mismatch">>}},
        {wsact_member_revoked, ws_journal_action, member_revoked, #{reason => <<"actor_denied">>}},
        {wsact_member_version_mismatch, ws_journal_action, member_version_mismatch, #{
            reason => <<"member_generation_mismatch">>
        }},
        {wsact_journal_backend_down, ws_journal_action, journal_backend_down, #{
            reason => <<"group_unavailable">>
        }},
        %% ---- WS c2g 业务 action（成员/所有权门，群发/已读/撤回）----
        {wsc2g_non_member_read, ws_c2g_logic, non_member_read, #{error => <<"invalid_operation">>}},
        {wsc2g_non_member_revoke, ws_c2g_logic, non_member_revoke, #{
            s2c_action => <<"not_group_member">>
        }},
        {wsc2g_ownership_mismatch_revoke, ws_c2g_logic, ownership_mismatch_revoke, #{
            s2c_action => <<"permission_denied">>
        }},
        %% ---- HTTP 敏感 e2ee 入口的成员（租户）不匹配 ----
        {e2ee_non_member_group_keys, http_e2ee_membership, non_member_group_keys, #{
            code => 403, msg => <<"forbidden">>
        }},
        {e2ee_denied_history_grant, http_e2ee_membership, denied_history_grant, #{
            code => 403, msg => <<"forbidden">>
        }}
    ].

%% 每个入口必须覆盖的状态集合；矩阵缺行即失败（可发现的缺口）。
expected_states_per_entry() ->
    #{
        http =>
            [
                missing_token,
                expired,
                malformed,
                wrong_purpose,
                device_revoked,
                session_revoked,
                authority_down
            ],
        ws_handshake =>
            [
                missing_token,
                expired,
                malformed,
                wrong_purpose,
                device_revoked,
                session_revoked,
                authority_down
            ],
        ws_journal_action =>
            [
                missing_auth_context,
                auth_context_mismatch,
                actor_mismatch,
                member_revoked,
                member_version_mismatch,
                journal_backend_down
            ],
        ws_c2g_logic => [non_member_read, non_member_revoke, ownership_mismatch_revoke],
        http_e2ee_membership => [non_member_group_keys, denied_history_grant]
    }.

%% ===================================================================
%% EUnit 入口
%% ===================================================================

negative_matrix_test_() ->
    [row_case(Row) || Row <- matrix()].

row_case({Id, Entry, State, Expect}) ->
    {atom_to_list(Id), {timeout, 15, fun() -> run_row(Entry, State, Expect) end}}.

%% 缺行守卫：比对矩阵实际状态集合与声明集合（双向：多行/缺行都红）。
coverage_guard_test_() ->
    ?_test(begin
        Actual = lists:sort([{E, S} || {_Id, E, S, _X} <- matrix()]),
        Declared =
            lists:sort([
                {E, S}
             || {E, States} <- maps:to_list(expected_states_per_entry()),
                S <- States
            ]),
        ?assertEqual(Declared, Actual),
        ?assert(length(matrix()) >= 20)
    end).

%% ===================================================================
%% 行执行器
%% ===================================================================

run_row(http, State, Expect) ->
    run_http_row(State, Expect);
run_row(ws_handshake, State, Expect) ->
    run_ws_handshake_row(State, Expect);
run_row(ws_journal_action, State, Expect) ->
    run_ws_action_row(State, Expect);
run_row(ws_c2g_logic, State, Expect) ->
    run_ws_c2g_row(State, Expect);
run_row(http_e2ee_membership, State, Expect) ->
    run_e2ee_row(State, Expect).

%% ---- HTTP：auth_middleware_api_v1 整链（签名门桩为通过）----

run_http_row(State, Expect) ->
    Mocks = [
        cowboy_req,
        imboy_router,
        config_ds,
        auth_ds,
        token_ds,
        user_device_ds,
        auth_session_ds,
        elib_response,
        msg_s2c_ds
    ],
    lists:foreach(fun(M) -> meck:new(M, [no_link, passthrough]) end, Mocks),
    try
        expect_http_boundary(State),
        Res = auth_middleware_api_v1:execute(http_req(State), #{}),
        assert_http_deny(State, Res, Expect),
        assert_no_write_side_effect()
    after
        lists:foreach(fun(M) -> meck:unload(M) end, lists:reverse(Mocks))
    end.

http_req(State) ->
    #{
        method => <<"POST">>,
        path => ?PATH,
        be06_auth =>
            case State of
                missing_token -> undefined;
                _ -> <<"Bearer be06-token">>
            end
    }.

expect_http_boundary(State) ->
    meck:expect(cowboy_req, method, fun(_Req) -> <<"POST">> end),
    meck:expect(cowboy_req, path, fun(_Req) -> ?PATH end),
    meck:expect(cowboy_req, header, fun(<<"authorization">>, Req) ->
        maps:get(be06_auth, Req)
    end),
    meck:expect(cowboy_req, header, fun(K, Req, Default) -> maps:get(K, Req, Default) end),
    meck:expect(imboy_router, open, fun() -> [] end),
    meck:expect(imboy_router, option, fun() -> [] end),
    meck:expect(config_ds, env, fun(api_auth_switch, Default) -> Default end),
    %% 设备签名门（HMAC 需设备密钥材料）桩为"合法客户端签名通过"；
    %% 其余 auth_ds（condition/do_authorization/verify_token/…）全部真实。
    meck:expect(auth_ds, verify_sign, fun(Req, Env) -> {ok, Req, Env} end),
    meck:expect(elib_response, error_with_status, fun(Req, HttpStatus, Msg, Code) ->
        Req#{be06_http => HttpStatus, be06_code => Code, be06_msg => Msg}
    end),
    meck:expect(elib_response, error, fun(Req, Msg, Code) ->
        Req#{be06_http => 200, be06_code => Code, be06_msg => Msg}
    end),
    expect_token_state(State),
    ok.

%% 令牌状态 → token_ds / 设备与会话权威的注入值（真实错误码形态）。
expect_token_state(missing_token) ->
    meck:expect(token_ds, decrypt_token, fun(_T) -> error(unexpected_token_parse) end);
expect_token_state(expired) ->
    meck:expect(token_ds, decrypt_token, fun(_T) ->
        {error, 705, "Please refresh token", #{err => expired}}
    end);
expect_token_state(malformed) ->
    meck:expect(token_ds, decrypt_token, fun(_T) ->
        {error, 706, "Invalid token", #{err => bad_signature}}
    end);
expect_token_state(wrong_purpose) ->
    meck:expect(token_ds, decrypt_token, fun(_T) ->
        {ok, ?UID, 4102444800, <<"rtk">>, ?DID, ?EPOCH}
    end);
expect_token_state(device_revoked) ->
    meck:expect(token_ds, decrypt_token, fun(_T) ->
        {ok, ?UID, 4102444800, <<"tk">>, ?DID, ?EPOCH}
    end),
    meck:expect(user_device_ds, native_status, fun(?UID, ?DID) -> revoked end);
expect_token_state(session_revoked) ->
    meck:expect(token_ds, decrypt_token, fun(_T) ->
        {ok, ?UID, 4102444800, <<"tk">>, ?DID, ?EPOCH}
    end),
    meck:expect(user_device_ds, native_status, fun(?UID, ?DID) -> active end),
    meck:expect(auth_session_ds, epoch_status, fun(?UID, ?EPOCH) -> revoked end);
expect_token_state(authority_down) ->
    meck:expect(token_ds, decrypt_token, fun(_T) ->
        {ok, ?UID, 4102444800, <<"tk">>, ?DID, ?EPOCH}
    end),
    meck:expect(user_device_ds, native_status, fun(?UID, ?DID) -> unavailable end).

assert_http_deny(State, {stop, Req}, Expect) ->
    Code = maps:get(be06_code, Req),
    Http = maps:get(be06_http, Req, undefined),
    [
        ?assert(maps:is_key(be06_code, Req), {no_error_envelope, State}),
        case maps:find(code, Expect) of
            {ok, ExpectedCode} -> ?assertEqual(ExpectedCode, Code);
            error -> ok
        end,
        case maps:find(http, Expect) of
            {ok, ExpectedHttp} -> ?assertEqual(ExpectedHttp, Http);
            error -> ok
        end,
        %% 缺身份行：连 token 解析都不得发生（identity truly absent）
        case State of
            missing_token ->
                ?assertEqual(0, meck:num_calls(token_ds, decrypt_token, 1));
            _ ->
                ok
        end,
        %% 被拒请求不得通过（fail-closed 的默认 deny 面）
        ?assertNot(maps:is_key(current_uid, maps:get(handler_opts, Req, #{})))
    ];
assert_http_deny(State, Other, _Expect) ->
    error({be06_http_row_not_denied, State, Other}).

assert_no_write_side_effect() ->
    [
        ?assertEqual(0, meck:num_calls(user_device_ds, save, 4)),
        ?assertEqual(0, meck:num_calls(user_device_ds, update_public_key, 5)),
        ?assertEqual(0, meck:num_calls(user_device_ds, bump_identity_version, 2)),
        ?assertEqual(0, meck:num_calls(msg_s2c_ds, send, 7))
    ].

%% ---- WS 握手：websocket_ds:auth/4 ----

run_ws_handshake_row(State, Expect) ->
    Mocks = [
        cowboy_req,
        token_ds,
        user_device_ds,
        auth_session_ds,
        msg_journal_ws_session,
        msg_s2c_ds
    ],
    lists:foreach(fun(M) -> meck:new(M, [no_link, passthrough]) end, Mocks),
    try
        expect_ws_boundary(State),
        Token =
            case State of
                missing_token -> undefined;
                _ -> <<"ws-be06-token">>
            end,
        {ok, Req, ResultState} = websocket_ds:auth(Token, #{}, #{}, #{}),
        assert_ws_deny(State, Req, ResultState, Expect),
        assert_no_write_side_effect()
    after
        lists:foreach(fun(M) -> meck:unload(M) end, lists:reverse(Mocks))
    end.

expect_ws_boundary(State) ->
    meck:expect(cowboy_req, reply, fun(Status, Req) ->
        Req#{be06_http => Status, be06_headers => #{}}
    end),
    meck:expect(cowboy_req, reply, fun(Status, Headers, Body, Req) ->
        Req#{be06_http => Status, be06_headers => Headers, be06_body => Body}
    end),
    expect_token_state(State),
    %% 租约权威不可用（device handshake fallback 链）
    meck:expect(msg_journal_ws_session, reconnect, fun(_Bound) -> {error, unavailable} end),
    ok.

assert_ws_deny(State, Req, ResultState, Expect) ->
    Http = maps:get(be06_http, Req, undefined),
    [
        ?assert(is_map(Req) andalso maps:is_key(be06_http, Req), {no_ws_reply, State}),
        case maps:find(http, Expect) of
            {ok, ExpectedHttp} -> ?assertEqual(ExpectedHttp, Http);
            error -> ok
        end,
        case maps:find(token_error, Expect) of
            {ok, XToken} ->
                Headers = maps:get(be06_headers, Req, #{}),
                ?assertEqual(XToken, maps:get(<<"x-token-error">>, Headers, undefined));
            error ->
                ok
        end,
        case maps:find(ws_state, Expect) of
            {ok, StateError} -> ?assertEqual(StateError, maps:get(error, ResultState));
            error -> ok
        end,
        %% 未认证身份不得进入连接态（current_uid 只在 auth_after 成功路径注入）
        ?assertNot(maps:is_key(current_uid, ResultState))
    ].

%% ---- WS journal action：msg_journal_c2g_action（WAL 受理）----

run_ws_action_row(State, Expect) ->
    Mocks = [imboy_journal, msg_journal_ws_session, msg_s2c_ds],
    %% imboy_journal 与 test/msg_journal_c2g_action_tests.erl 同款 non_strict：
    %% 对 append_group_action/5 等的打桩不依赖本地 dep 构建是否追平
    %% include/deps.mk 的 pin（pinned 的 imboy_journal 已导出这些函数）。
    %% 受理判定逻辑（msg_journal_c2g_action）照常以 Journal 为注入权威运行。
    lists:foreach(
        fun(M) ->
            case M of
                imboy_journal -> meck:new(M, [no_link, passthrough, non_strict]);
                _ -> meck:new(M, [no_link, passthrough])
            end
        end,
        Mocks
    ),
    try
        expect_ws_action_boundary(State),
        Res = dispatch_ws_action(State),
        assert_ws_action_deny(State, Res, Expect),
        assert_ws_action_no_commit(State)
    after
        lists:foreach(fun(M) -> meck:unload(M) end, lists:reverse(Mocks))
    end.

dispatch_ws_action(member_revoked) ->
    msg_journal_c2g_action:read_action(<<"be06-msg">>, ?UID, action_data(?UID));
dispatch_ws_action(member_version_mismatch) ->
    msg_journal_c2g_action:read_action(<<"be06-msg">>, ?UID, action_data(?UID));
%% 连接路由身份为 ?UID，信封内 stamp 的 current_uid 是别人 → 主体不匹配
dispatch_ws_action(auth_context_mismatch) ->
    msg_journal_c2g_action:revoke_action(<<"be06-msg">>, ?UID, action_data(?OTHER_UID));
%% 缺章：Data 不带 journal_auth_context（atom key）→ fail-closed
dispatch_ws_action(missing_auth_context) ->
    msg_journal_c2g_action:revoke_action(<<"be06-msg">>, ?UID, action_data(undefined));
dispatch_ws_action(_) ->
    msg_journal_c2g_action:revoke_action(<<"be06-msg">>, ?UID, action_data(?UID)).

%% Data 的 journal_auth_context（atom key，与 websocket_handler 的服务端
%% 盖章同形）是连接鉴权后由服务端注入的章（不可由客户端 JSON 伪造）；
%% StampUid = undefined 模拟缺章。
action_data(StampUid) ->
    Base = #{
        <<"type">> => <<"C2G">>,
        <<"to">> => integer_to_binary(?GID),
        <<"action">> => <<"journal_message_revoke">>,
        <<"payload">> => #{<<"original_msg_id">> => <<"orig-be06">>}
    },
    case StampUid of
        undefined ->
            Base;
        _ ->
            Base#{journal_auth_context => #{current_uid => StampUid, auth_did => ?DID}}
    end.

expect_ws_action_boundary(State) ->
    meck:expect(msg_journal_ws_session, group_text_proof, fun(_Auth) ->
        case State of
            actor_mismatch -> {ok, #{actor => ?OTHER_UID, tenant => <<"t1">>, device => ?DID}};
            _ -> {ok, #{actor => ?UID, tenant => <<"t1">>, device => ?DID}}
        end
    end),
    %% Journal 权威默认全部拒绝触达（漏期望即显式崩，防静默放行）
    meck:expect(imboy_journal, partition_cutover, fun(_P, _T) -> {error, partition_down} end),
    meck:expect(imboy_journal, group_member_status, fun(_G, _T, _E, _A, _T2) ->
        error(unexpected_group_member_status)
    end),
    meck:expect(imboy_journal, append_group_action, fun(_G, _E, _R, _P, _T) ->
        error(unexpected_append)
    end),
    meck:expect(imboy_journal, get_event, fun(_EventId, _T) -> error(unexpected_get_event) end),
    case State of
        member_revoked ->
            meck:expect(imboy_journal, partition_cutover, fun(_P, _T) ->
                {ok, {ok, #{cutover_epoch => 1}}, leader}
            end),
            meck:expect(imboy_journal, group_member_status, fun(_G, _T, _E, _A, _T2) ->
                {ok, {ok, revoked, 7}, leader}
            end);
        member_version_mismatch ->
            meck:expect(imboy_journal, partition_cutover, fun(_P, _T) ->
                {ok, {ok, #{cutover_epoch => 1}}, leader}
            end),
            meck:expect(imboy_journal, group_member_status, fun(_G, _T, _E, _A, _T2) ->
                {ok, {ok, active, 7}, leader}
            end),
            meck:expect(imboy_journal, append_group_action, fun(_G, _E, _R, _P, _T) ->
                {ok, {error, group_member_version_mismatch}, leader}
            end);
        actor_mismatch ->
            meck:expect(imboy_journal, partition_cutover, fun(_P, _T) ->
                {ok, {ok, #{cutover_epoch => 1}}, leader}
            end);
        _ ->
            ok
    end,
    ok.

assert_ws_action_deny(_State, {reply, Frame}, Expect) ->
    ExpectedReason = maps:get(reason, Expect),
    [
        ?assertEqual(<<"rejected">>, maps:get(<<"status">>, Frame, undefined)),
        ?assertEqual(ExpectedReason, maps:get(<<"reason">>, Frame, undefined)),
        ?assert(is_boolean(maps:get(<<"retryable">>, Frame, false)))
    ];
assert_ws_action_deny(State, Other, _Expect) ->
    error({be06_ws_action_row_not_denied, State, Other}).

assert_ws_action_no_commit(State) ->
    PreCommitDenied = lists:member(State, [
        missing_auth_context, auth_context_mismatch, journal_backend_down
    ]),
    [
        %% 权威拒绝/会话门拒绝：WAL 追加从未触达
        case PreCommitDenied of
            true -> ?assertEqual(0, meck:num_calls(imboy_journal, append_group_action, 5));
            false -> ok
        end,
        %% 受理拒绝即无投递 fanout
        ?assertEqual(0, meck:num_calls(imboy_journal, get_event, 2)),
        ?assertEqual(0, meck:num_calls(msg_s2c_ds, send, 7))
    ].

%% ---- WS c2g 业务 action：msg_c2g_logic 成员/所有权门 ----

run_ws_c2g_row(State, Expect) ->
    Mocks = [group_ds, msg_c2g_ds, msg_store_ds, msg_store_repo, msg_s2c_ds],
    lists:foreach(fun(M) -> meck:new(M, [no_link, passthrough]) end, Mocks),
    try
        expect_c2g_boundary(State),
        Res = dispatch_c2g(State),
        assert_c2g_deny(Res, Expect),
        assert_c2g_no_write()
    after
        lists:foreach(fun(M) -> meck:unload(M) end, lists:reverse(Mocks))
    end.

dispatch_c2g(non_member_read) ->
    msg_c2g_logic:c2g_read(<<"be06-r">>, ?UID, #{<<"to">> => integer_to_binary(?GID)});
dispatch_c2g(non_member_revoke) ->
    msg_c2g_logic:c2g_revoke(<<"be06-rv">>, ?UID, revoke_data(?UID));
dispatch_c2g(ownership_mismatch_revoke) ->
    msg_c2g_logic:c2g_revoke(<<"be06-rv">>, ?UID, revoke_data(?OTHER_UID)).

revoke_data(ClaimedFromUid) ->
    #{
        <<"type">> => <<"C2G">>,
        <<"to">> => integer_to_binary(?GID),
        <<"from">> => integer_to_binary(ClaimedFromUid),
        <<"payload">> => #{<<"original_msg_id">> => <<"orig-be06">>}
    }.

expect_c2g_boundary(State) ->
    IsMember =
        case State of
            ownership_mismatch_revoke -> true;
            _ -> false
        end,
    meck:expect(group_ds, is_member, fun(_Uid, _Gid) -> IsMember end),
    ok.

assert_c2g_deny({reply, Frame}, Expect) ->
    case {maps:get(error, Expect, undefined), maps:get(s2c_action, Expect, undefined)} of
        {undefined, S2cAction} when S2cAction =/= undefined ->
            ?assertEqual(S2cAction, maps:get(<<"action">>, Frame, undefined));
        {Err, _} when Err =/= undefined ->
            Payload = maps:get(<<"payload">>, Frame, #{}),
            ?assertEqual(Err, maps:get(<<"error">>, Payload, undefined))
    end;
assert_c2g_deny(Other, _Expect) ->
    error({be06_c2g_row_not_denied, Other}).

assert_c2g_no_write() ->
    [
        ?assertEqual(0, meck:num_calls(group_ds, mark_read, 3)),
        ?assertEqual(0, meck:num_calls(msg_c2g_ds, find_msg_by_id, 1)),
        ?assertEqual(0, meck:num_calls(msg_c2g_ds, write_msg, 6)),
        ?assertEqual(0, meck:num_calls(msg_store_ds, find_staged, 2)),
        ?assertEqual(0, meck:num_calls(msg_s2c_ds, send, 7))
    ].

%% ---- HTTP 敏感 e2ee 入口：成员（租户）不匹配 ----

run_e2ee_row(State, Expect) ->
    Mocks = [group_ds, user_device_ds, msg_s2c_ds],
    lists:foreach(fun(M) -> meck:new(M, [no_link, passthrough]) end, Mocks),
    try
        meck:expect(group_ds, member_public_keys_authoritative, fun(_G, _Uid, _Limit) ->
            {error, forbidden}
        end),
        meck:expect(group_ds, authorize_group_history, fun(_Uid, _G, _Session) ->
            {error, denied}
        end),
        Res =
            case State of
                non_member_group_keys ->
                    e2ee_logic:group_member_keys(?UID, ?GID);
                denied_history_grant ->
                    e2ee_logic:group_history_grant(?UID, ?GID, <<"be06-session">>)
            end,
        [
            ?assertEqual(
                {error, maps:get(msg, Expect), maps:get(code, Expect)}, Res
            ),
            %% 非成员：不向其吐任何密钥/游标 payload，无通知副作用
            ?assertEqual(0, meck:num_calls(user_device_ds, list_public_keys, 1)),
            ?assertEqual(0, meck:num_calls(msg_s2c_ds, send, 7))
        ]
    after
        lists:foreach(fun(M) -> meck:unload(M) end, lists:reverse(Mocks))
    end.
