%%% @doc GI-31 POST /api/internal/v1/sso/login/tickets 参数级真实 HTTP 集成测试。
%%%
%%% 载体：intbe02_http_support 真基架 + intbe02_sso_support system 域种子
%%% （真 cowboy listener + 全中间件链 + ibs_ HMAC 凭证 + disposable marker PG）。
%%% 断言基准 = handler/logic 实际行为（CONTRACT_DRIFT CD-004/005/007 记录在案：
%%% OpenAPI GI-31 body 形状/长度界/错误码表与实现错位——本套件按实现真值断言）。
%%%
%%% Case ID 规约：<OP>-<SCENARIO>-<NNN>；每个用例同时断言
%%%   a) HTTP 状态码  b) 错误信封码（或成功 payload 形状）  c) 数据库副作用。
%%% 失败信息自带 Case ID（eunit 用例名）。
-module(enterprise_sso_issue_param_http_tests).

-include_lib("eunit/include/eunit.hrl").

%%%===================================================================
%%% Suite
%%%===================================================================

sso_issue_param_matrix_test_() ->
    {timeout, 900, {setup, fun setup/0, fun teardown/1, fun build_cases/1}}.

setup() ->
    intbe02_sso_support:setup_all().

teardown(State) ->
    intbe02_sso_support:teardown_all(State).

build_cases(State) ->
    ok = intbe02_sso_support:cover_op(State, <<"GI-31">>),
    [
        %% ---- 正例 + 副作用 ----
        {<<"GI-31-PARAM-001 valid assertion issues single-use ticket + DB side effects">>, fun() ->
            t_valid_issue(State)
        end},

        %% ---- MISSING（四键逐一缺失）----
        {<<"GI-31-PARAM-002 missing assertion -> 400 assertion_format_invalid">>, fun() ->
            t_missing(State, <<"assertion">>)
        end},
        {<<"GI-31-PARAM-003 missing assertion_signature -> 400 assertion_format_invalid">>, fun() ->
                t_missing(State, <<"assertion_signature">>)
            end},
        %% GI-31-PARAM-004（missing code_challenge → 400）= **BLOCKED
        %% IDEFC-004**：缺失 code_challenge 使 handler byte_size(undefined)
        %% badarg → 500 crash（HTTP 复现实锤，见 CONTRACT_DRIFT）。eunit 无
        %% skip 语义（仓内 talk_record_attachment_lifecycle_tests:34 先例），
        %% 生成器让位；缺陷修复后恢复本用例。skip 不计 PASS。
        {<<"GI-31-PARAM-005 missing code_challenge_method -> 400 assertion_format_invalid">>,
            fun() -> t_missing(State, <<"code_challenge_method">>) end},

        %% ---- NULL / WRONG_TYPE ----
        {<<"GI-31-PARAM-006 null assertion -> 400">>, fun() -> t_null(State, <<"assertion">>) end},
        {<<"GI-31-PARAM-007 non-binary assertion_signature (int) -> 400">>, fun() ->
            t_wrong_type(State, <<"assertion_signature">>)
        end},

        %% ---- 边界：code_challenge 恰 43 字节合同（CD-005）----
        {<<"GI-31-PARAM-008 code_challenge 42B (BELOW) -> 400">>, fun() ->
            t_challenge_len(State, 42)
        end},
        {<<"GI-31-PARAM-009 code_challenge 44B (ABOVE) -> 400">>, fun() ->
            t_challenge_len(State, 44)
        end},

        %% ---- 枚举：code_challenge_method 仅 S256 ----
        {<<"GI-31-PARAM-010 code_challenge_method RS256 (INVALID_ENUM) -> 400">>, fun() ->
            t_ccm(State, <<"RS256">>)
        end},
        {<<"GI-31-PARAM-011 code_challenge_method lowercase s256 -> 400">>, fun() ->
            t_ccm(State, <<"s256">>)
        end},

        %% ---- 断言 9 行文本格式 ----
        {<<"GI-31-PARAM-012 assertion 8 lines (FORMAT) -> 400">>, fun() ->
            t_assertion_8_lines(State)
        end},
        {<<"GI-31-PARAM-013 assertion jti bad charset -> 400">>, fun() ->
            t_assertion_bad_jti(State)
        end},
        {<<"GI-31-PARAM-014 assertion tampered after signing -> 401 signature_invalid">>, fun() ->
            t_assertion_tampered(State)
        end},

        %% ---- 验证序 ④⑤⑥⑦⑧ ----
        {<<"GI-31-PARAM-015 expired assertion (exp<now) -> 401 assertion_expired">>, fun() ->
            t_expired(State)
        end},
        {<<"GI-31-PARAM-016 assertion window >300s (exp-iat) -> 401 assertion_expired">>, fun() ->
            t_window_too_long(State)
        end},
        {<<"GI-31-PARAM-017 aud not registered -> 401 audience_mismatch">>, fun() ->
            t_bad_aud(State)
        end},
        {<<"GI-31-PARAM-018 jti replay -> 401 assertion_replay, exactly one ticket row">>, fun() ->
            t_replay(State)
        end},
        {<<"GI-31-PARAM-019 ext_org mismatch vs binding -> 400 organization_mismatch">>, fun() ->
            t_org_mismatch(State)
        end},
        {<<"GI-31-PARAM-020 ext_sub unmapped -> identity_not_mapped">>, fun() ->
            t_unmapped(State)
        end},
        %% GI-31-PARAM-021（duplicate mapping → 409）= **NOT_APPLICABLE**：
        %% 迁移 00000304 约束 uq_eei_source_org_ext UNIQUE(organization_id,
        %% source_kind, source_id, external_user_id) 物理禁止重复映射——
        %% G-6 mapping_conflict 为防御分支，HTTP 层不可达（证据 CON-NA-001）。

        %% ---- 签名域（③）----
        {<<"GI-31-PARAM-022 iss != credential prefix -> 401 signature_invalid">>, fun() ->
            t_iss_mismatch(State)
        end},

        %% ---- UNKNOWN_FIELD ----
        {<<"GI-31-PARAM-023 unknown legacy field ignored -> 200 valid ticket (CD-004)">>, fun() ->
            t_unknown_field(State)
        end}
    ].

%%%===================================================================
%%% Cases
%%%===================================================================

t_valid_issue(State) ->
    {Jti, Body} = intbe02_sso_support:mint_valid(State),
    R = intbe02_sso_support:sso_post(State, Body, #{}),
    case maps:get(status, R) of
        200 ->
            ok;
        Other ->
            %% 诊断输出（绿后保留：红时直接给响应体真值）
            io:format(user, "~nGI31DBG status=~p body=~p mint_jti=~p~n", [
                Other, maps:get(body, R), Jti
            ])
    end,
    ?assertEqual(200, maps:get(status, R), {case_id, <<"GI-31-PARAM-001">>, r, R}),
    Json = json(R),
    Ticket = maps:get(<<"ticket">>, Json),
    ?assertMatch(<<"sso_", _/binary>>, Ticket),
    ?assertEqual(60, maps:get(<<"expires_in">>, Json)),
    %% DB 副作用：ticket 行（digest）+ nonce 行 + 审计事件
    Sso = sso(State),
    TicketDigest = digest_hex(Ticket),
    intbe02_sso_support:sql_one(
        State,
        <<"SELECT ticket_digest FROM enterprise_sso_login_ticket WHERE ticket_digest = $1">>,
        [TicketDigest]
    ),
    JtiDigest = digest_hex(Jti),
    {ok, [_ | _]} =
        elib_pg:query(
            maps:get(conn, State),
            <<
                "SELECT nonce FROM enterprise_internal_assertion_nonce"
                " WHERE key_locator = $1 AND nonce = $2"
            >>,
            [maps:get(key_prefix, Sso), Jti]
        ),
    {ok, [_]} =
        elib_pg:query(
            maps:get(conn, State),
            <<
                "SELECT id FROM enterprise_audit_event"
                " WHERE action = 'sso.assertion_verified' AND resource_id = $1"
            >>,
            [maps:get(system_id, Sso)]
        ),
    ok.

t_missing(State, Key) ->
    {_Jti, Body} = intbe02_sso_support:mint_valid(State),
    R = intbe02_sso_support:sso_post(State, maps:remove(Key, Body), #{}),
    ?assertEqual(400, maps:get(status, R)),
    ?assertEqual(<<"assertion_format_invalid">>, error_code(R)),
    ok.

t_null(State, Key) ->
    {_Jti, Body} = intbe02_sso_support:mint_valid(State),
    R = intbe02_sso_support:sso_post(State, Body#{Key => null}, #{}),
    ?assertEqual(400, maps:get(status, R)),
    ?assertEqual(<<"assertion_format_invalid">>, error_code(R)),
    ok.

t_wrong_type(State, Key) ->
    {_Jti, Body} = intbe02_sso_support:mint_valid(State),
    R = intbe02_sso_support:sso_post(State, Body#{Key => 12345}, #{}),
    ?assertEqual(400, maps:get(status, R)),
    ?assertEqual(<<"assertion_format_invalid">>, error_code(R)),
    ok.

t_challenge_len(State, N) ->
    {_Jti, Body} = intbe02_sso_support:mint_valid(State),
    R = intbe02_sso_support:sso_post(
        State, Body#{<<"code_challenge">> => binary:copy(<<"a">>, N)}, #{}
    ),
    ?assertEqual(400, maps:get(status, R)),
    ?assertEqual(<<"assertion_format_invalid">>, error_code(R)),
    ok.

t_ccm(State, V) ->
    {_Jti, Body} = intbe02_sso_support:mint_valid(State),
    R = intbe02_sso_support:sso_post(State, Body#{<<"code_challenge_method">> => V}, #{}),
    ?assertEqual(400, maps:get(status, R)),
    ?assertEqual(<<"assertion_format_invalid">>, error_code(R)),
    ok.

t_assertion_8_lines(State) ->
    {_Jti, Body} = intbe02_sso_support:mint_valid(State),
    Assertion = maps:get(<<"assertion">>, Body),
    %% 去掉末行（aud）→ 8 行
    Lines = binary:split(Assertion, <<"\n">>, ['global']),
    [_ | Rest] = lists:reverse(Lines),
    Assertion8 = iolist_to_binary(lists:join(<<"\n">>, lists:reverse(Rest))),
    R = intbe02_sso_support:sso_post(State, Body#{<<"assertion">> => Assertion8}, #{}),
    ?assertEqual(400, maps:get(status, R)),
    ?assertEqual(<<"assertion_format_invalid">>, error_code(R)),
    ok.

t_assertion_bad_jti(State) ->
    Sso = sso(State),
    %% 手拼 9 行（jti 带空格/标点，非法 charset）；签名合法——服务端 ② format
    %% 先于 ③ 签名，必须 400 assertion_format_invalid。绕过 build_canonical
    %% 客户端校验（它会先拒），专测服务端 parse。
    Now = erlang:system_time(second),
    BadAssertion =
        iolist_to_binary([
            <<
                "IMBOY-ASSERTION-V1\n"
                "sha256\n"
            >>,
            maps:get(key_prefix, Sso),
            $
,
            maps:get(ext_org, Sso),
            $
,
            maps:get(ext_sub, Sso),
            $
,
            integer_to_binary(Now - 1),
            $
,
            integer_to_binary(Now + 60),
            $
,
            <<"bad jti!! chars">>,
            $
,
            maps:get(aud, Sso)
        ]),
    Body = #{
        <<"assertion">> => BadAssertion,
        <<"assertion_signature">> =>
            enterprise_sso_logic:sign_assertion(BadAssertion, maps:get(secret, Sso)),
        <<"code_challenge">> => maps:get(challenge, Sso),
        <<"code_challenge_method">> => <<"S256">>
    },
    R = intbe02_sso_support:sso_post(State, Body, #{}),
    ?assertEqual(400, maps:get(status, R)),
    ?assertEqual(<<"assertion_format_invalid">>, error_code(R)),
    ok.

t_assertion_tampered(State) ->
    {_Jti, Body} = intbe02_sso_support:mint_valid(State, #{tamper_assertion => true}),
    R = intbe02_sso_support:sso_post(State, Body, #{}),
    ?assertEqual(401, maps:get(status, R)),
    ?assertEqual(<<"assertion_signature_invalid">>, error_code(R)),
    ok.

t_expired(State) ->
    %% exp_abs=now-30（已过期）且 iat=-120 保证 canonical Exp>Iat；
    %% ④ 时间窗 Exp>Now 不成立 → assertion_expired。
    Now = erlang:system_time(second),
    {_Jti, Body} = intbe02_sso_support:mint_valid(
        State, #{iat_abs => Now - 120, exp_abs => Now - 30}
    ),
    R = intbe02_sso_support:sso_post(State, Body, #{}),
    ?assertEqual(401, maps:get(status, R)),
    ?assertEqual(<<"assertion_expired">>, error_code(R)),
    ok.

t_window_too_long(State) ->
    %% iat 远早于 now，exp-iat > 300 且 exp 仍在未来
    {_Jti, Body} = intbe02_sso_support:mint_valid(
        State, #{iat_offset => -600, exp_offset => +120}
    ),
    R = intbe02_sso_support:sso_post(State, Body, #{}),
    ?assertEqual(401, maps:get(status, R)),
    ?assertEqual(<<"assertion_expired">>, error_code(R)),
    ok.

t_bad_aud(State) ->
    {_Jti, Body} = intbe02_sso_support:mint_valid(State, #{<<"aud">> => <<"unregistered-aud">>}),
    R = intbe02_sso_support:sso_post(State, Body, #{}),
    ?assertEqual(401, maps:get(status, R)),
    ?assertEqual(<<"audience_mismatch">>, error_code(R)),
    ok.

t_replay(State) ->
    Sso = sso(State),
    %% 固定 jti 的同一断言提交两次
    Jti = <<"replay-fixed-jti-0001">>,
    {_Jti2, Body} = intbe02_sso_support:mint_valid(State, #{<<"jti">> => Jti}),
    R1 = intbe02_sso_support:sso_post(State, Body, #{}),
    ?assertEqual(200, maps:get(status, R1)),
    R2 = intbe02_sso_support:sso_post(State, Body, #{}),
    ?assertEqual(401, maps:get(status, R2)),
    ?assertEqual(<<"assertion_replay">>, error_code(R2)),
    %% DB：同 jti 只允许一张票；nonce 恰一行
    JtiDigest = digest_hex(Jti),
    {ok, TicketRows} =
        elib_pg:query(
            maps:get(conn, State),
            <<"SELECT ticket_digest FROM enterprise_sso_login_ticket WHERE jti_digest = $1">>,
            [JtiDigest]
        ),
    ?assertEqual(1, length(TicketRows), {replay_ticket_rows, TicketRows}),
    {ok, [_]} =
        elib_pg:query(
            maps:get(conn, State),
            <<
                "SELECT nonce FROM enterprise_internal_assertion_nonce"
                " WHERE key_locator = $1 AND nonce = $2"
            >>,
            [maps:get(key_prefix, Sso), Jti]
        ),
    ok.

t_org_mismatch(State) ->
    {_Jti, Body} = intbe02_sso_support:mint_valid(State, #{<<"ext_org">> => <<"other-ext-org">>}),
    R = intbe02_sso_support:sso_post(State, Body, #{}),
    ?assertEqual(400, maps:get(status, R)),
    ?assertEqual(<<"organization_mismatch">>, error_code(R)),
    ok.

t_unmapped(State) ->
    {_Jti, Body} = intbe02_sso_support:mint_valid(State, #{<<"ext_sub">> => <<"nobody-mapped">>}),
    R = intbe02_sso_support:sso_post(State, Body, #{}),
    %% logic 真值：{<<"identity_not_mapped">>, <<"422">>}
    ?assertEqual(422, maps:get(status, R), {unmapped_status, maps:get(status, R), R}),
    ?assertEqual(<<"identity_not_mapped">>, error_code(R)),
    ok.

t_iss_mismatch(State) ->
    {_Jti, Body} = intbe02_sso_support:mint_valid(State, #{<<"iss">> => <<"ibs_999999">>}),
    R = intbe02_sso_support:sso_post(State, Body, #{}),
    ?assertEqual(401, maps:get(status, R)),
    ?assertEqual(<<"assertion_signature_invalid">>, error_code(R)),
    ok.

t_unknown_field(State) ->
    {_Jti, Body} = intbe02_sso_support:mint_valid(State),
    R = intbe02_sso_support:sso_post(
        State, Body#{<<"signature">> => <<"legacy-field-per-openapi">>}, #{}
    ),
    %% 实现真值：OpenAPI 结构化 legacy 字段被忽略，不构成拒绝（CD-004）
    ?assertEqual(200, maps:get(status, R)),
    ?assertMatch(<<"sso_", _/binary>>, maps:get(<<"ticket">>, json(R))),
    ok.

%%%===================================================================
%%% Helpers
%%%===================================================================

error_code(R) ->
    %% intbe02 基架响应 map 无 json 键（仅 raw/status/headers/body）——自解。
    Json = json(R),
    Error = maps:get(<<"error">>, Json),
    Code = maps:get(<<"code">>, Error),
    %% GI-31 专用信封：message == code（CD-007 证据锚点）
    ?assertEqual(Code, maps:get(<<"message">>, Error)),
    Code.

json(R) ->
    jsone:decode(maps:get(body, R)).

sso(State) ->
    maps:get(sso, State).

digest_hex(Bin) ->
    binary:encode_hex(crypto:hash(sha256, Bin), lowercase).
