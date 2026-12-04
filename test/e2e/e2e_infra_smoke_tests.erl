%% e2e_infra_smoke_tests — E2E 基建三件最小 smoke（RUN01 E2EINFRA）。
%%
%% 工具可用性即证（不依赖外部起栈）：
%%   ① driver：ibs_ HMAC 真签头组 → enterprise_internal_signature:parse 校验
%%      往返成立（canonical 形状可用性）+ 断言辅助钉点形态
%%   ② loopback receiver@27390：httpd 起 → driver request 真发 → 信封记录；
%%      fail_n 注入 → 500 场景；reset 回 ok
%%   ③ 静态轨 anchor_scan.sh：suite 内 shell 调用断言 RC=0（轨自洽）
-module(e2e_infra_smoke_tests).

-include_lib("eunit/include/eunit.hrl").

-define(SECRET, <<"e2e_smoke_secret_0123456789abcdef">>).
%% dispatch 测试同款合成凭证格式（prefix.secret）；key_locator 仅形状用途
-define(CRED, <<"ib_int_996901.synthetic-secret">>).
-define(PATH, <<"/api/internal/v1/application">>).

e2e_infra_smoke_test_() ->
    {setup, fun setup/0, fun cleanup/1, fun() ->
        [
            {timeout, 60, fun driver_signature_roundtrip/0},
            {timeout, 60, fun loopback_receiver_ok_and_record/0},
            {timeout, 60, fun loopback_receiver_fail_n_scenario/0},
            {timeout, 120, fun static_scan_track/0}
        ]
    end}.

setup() ->
    try
        elib_tsid:init(#{dc_id => 1, node_id => 1})
    catch
        _:_ -> ok
    end,
    ok.

cleanup(_State) ->
    try
        e2e_loopback_receiver:stop()
    catch
        _:_ -> ok
    end,
    ok.

%%%===================================================================
%%% ① driver
%%%===================================================================

driver_signature_roundtrip() ->
    Method = <<"GET">>,
    Headers = e2e_http_driver:ibs_headers(?CRED, Method, ?PATH, <<>>),
    ?assert(maps:is_key(<<"x-imboy-credential">>, Headers)),
    ?assert(maps:is_key(<<"x-imboy-signature">>, Headers)),
    ?assert(maps:is_key(<<"x-imboy-nonce">>, Headers)),
    %% 真签往返：parse 校验通过（canonical 形状与 C 轨配方同源）
    {ok, Signed} = enterprise_internal_signature:parse(
        Headers, erlang:system_time(second)
    ),
    ?assert(is_map(Signed)),
    %% 断言辅助钉点形态（code/msg 键位）
    Env = #{<<"code">> => 400, <<"msg">> => <<"invalid_request">>},
    ok = e2e_http_driver:assert_envelope(Env, {400, <<"invalid_request">>}),
    ok = e2e_http_driver:assert_envelope(Env, 400),
    ?assertEqual(400, e2e_http_driver:envelope_code(Env)),
    ?assertEqual(<<"invalid_request">>, e2e_http_driver:envelope_msg(Env)),
    ok.

%%%===================================================================
%%% ② loopback receiver@27390
%%%===================================================================

loopback_receiver_ok_and_record() ->
    {ok, #{port := Port}} = e2e_loopback_receiver:start(),
    ?assertEqual(27390, Port),
    Base = <<"http://127.0.0.1:27390">>,
    {200, _H, Body} =
        e2e_http_driver:request(Base, <<"POST">>, <<"/webhook">>, #{}, <<"{\"e\":1}">>),
    ?assertEqual(1, e2e_loopback_receiver:delivery_count()),
    [D1] = e2e_loopback_receiver:deliveries(),
    ?assertEqual(<<"POST">>, maps:get(method, D1)),
    ?assertEqual(<<"/webhook">>, maps:get(path, D1)),
    ?assertEqual(0, maps:get(seq, D1)),
    ?assertMatch(#{<<"ok">> := true}, jsone:decode(Body)),
    ok.

loopback_receiver_fail_n_scenario() ->
    _ = e2e_loopback_receiver:reset(),
    e2e_loopback_receiver:inject({fail_n, 1}),
    Base = <<"http://127.0.0.1:27390">>,
    {500, _H1, _B1} =
        e2e_http_driver:request(Base, <<"POST">>, <<"/webhook">>, #{}, <<>>),
    {200, _H2, _B2} =
        e2e_http_driver:request(Base, <<"POST">>, <<"/webhook">>, #{}, <<>>),
    ?assertEqual(2, e2e_loopback_receiver:delivery_count()),
    e2e_loopback_receiver:stop(),
    ok.

%%%===================================================================
%%% ③ 静态轨
%%%===================================================================

static_scan_track() ->
    Out = os:cmd("bash test/e2e/anchor_scan.sh 2>&1"),
    ?assertEqual(nomatch, string:find(Out, "FAIL [")),
    case string:find(Out, "anchor_scan: PASS=") of
        nomatch -> erlang:error({anchor_scan_no_summary, Out});
        _ -> ok
    end,
    ?assert(string:find(Out, "FAIL=0") =/= nomatch),
    ok.
