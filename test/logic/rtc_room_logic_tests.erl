-module(rtc_room_logic_tests).

%%%
% rtc_room_logic 单元测试
% Unit tests for rtc_room_logic (LiveKit token issuing)
%%%

-include_lib("eunit/include/eunit.hrl").

-define(TEST_SECRET, <<"testsecret_at_least_32_chars_long_x">>).

setup() ->
    PreviousLivekit = application:get_env(imboy, livekit),
    livekit_env_set(),
    meck:new(imboy_feature, [passthrough]),
    rtc_features(true, true),
    meck:new(group_member_ds, [passthrough]),
    meck:new(friend_ds, [passthrough]),
    meck:new(user_ds),
    meck:expect(user_ds, find_by_id, fun(_Uid, _Col) -> #{<<"nickname">> => <<"测试用户"/utf8>>} end),
    PreviousLivekit.

rtc_features(Rtc, RtcGroup) ->
    meck:expect(imboy_feature, enabled, fun
        (rtc) -> Rtc;
        (rtc_group) -> RtcGroup
    end).

livekit_env_set() ->
    application:set_env(imboy, livekit, #{
        ws_url => <<"wss://test.example.com/livekit">>,
        api_key => <<"testkey">>,
        api_secret => ?TEST_SECRET
    }).

cleanup(PreviousLivekit) ->
    meck:unload(imboy_feature),
    meck:unload(group_member_ds),
    meck:unload(friend_ds),
    meck:unload(user_ds),
    case PreviousLivekit of
        {ok, Config} -> application:set_env(imboy, livekit, Config);
        undefined -> application:unset_env(imboy, livekit)
    end,
    ok.

rtc_room_logic_test_() ->
    {setup, fun setup/0, fun cleanup/1, [
        fun test_group_member_ok/0,
        fun test_group_non_member_rejected/0,
        fun test_group_feature_disabled_before_membership/0,
        fun test_group_parent_disabled_before_membership/0,
        fun test_c2c_friend_ok/0,
        fun test_c2c_stranger_rejected/0,
        fun test_c2c_policy_failure/0,
        fun test_c2c_room_name_symmetric/0,
        fun test_unknown_kind_rejected/0,
        fun test_token_claims/0,
        fun test_device_identity_varies_by_did/0,
        fun test_missing_livekit_config_controlled_error/0,
        fun test_partial_livekit_config_controlled_error/0
    ]}.

test_group_member_ok() ->
    meck:expect(group_member_ds, is_member, fun(100, 1) -> true end),
    {ok, Grant} = rtc_room_logic:join(1, <<"did1">>, <<"group">>, 100),
    ?assertEqual(<<"rtc_group_100">>, maps:get(<<"room_name">>, Grant)),
    ?assertEqual(<<"wss://test.example.com/livekit">>, maps:get(<<"ws_url">>, Grant)),
    ?assert(is_binary(maps:get(<<"token">>, Grant))).

test_group_non_member_rejected() ->
    meck:expect(group_member_ds, is_member, fun(100, 2) -> false end),
    ?assertMatch({error, _}, rtc_room_logic:join(2, <<"did1">>, <<"group">>, 100)).

test_c2c_friend_ok() ->
    meck:expect(friend_ds, check_rtc_pair, fun(_, _) -> allowed end),
    rtc_features(true, false),
    try
        {ok, Grant} = rtc_room_logic:join(1, <<"did1">>, <<"c2c">>, 2),
        ?assertEqual(<<"rtc_c2c_1_2">>, maps:get(<<"room_name">>, Grant))
    after
        rtc_features(true, true)
    end.

test_group_feature_disabled_before_membership() ->
    assert_group_disabled_before_membership(true, false).

test_group_parent_disabled_before_membership() ->
    assert_group_disabled_before_membership(false, true).

assert_group_disabled_before_membership(Rtc, RtcGroup) ->
    rtc_features(Rtc, RtcGroup),
    meck:reset(group_member_ds),
    meck:expect(group_member_ds, is_member, fun(_, _) ->
        erlang:error(unexpected_membership_lookup)
    end),
    try
        ?assertEqual(
            {error, feature_disabled},
            rtc_room_logic:join(1, <<"did1">>, <<"group">>, 100)
        ),
        ?assertNot(meck:called(group_member_ds, is_member, ['_', '_']))
    after
        rtc_features(true, true)
    end.

test_c2c_stranger_rejected() ->
    meck:expect(friend_ds, check_rtc_pair, fun(1, 999) -> denied end),
    ?assertMatch({error, _}, rtc_room_logic:join(1, <<"did1">>, <<"c2c">>, 999)).

test_c2c_policy_failure() ->
    meck:expect(friend_ds, check_rtc_pair, fun(1, 2) -> unavailable end),
    ?assertEqual({error, service_unavailable}, rtc_room_logic:join(1, <<"did1">>, <<"c2c">>, 2)),
    meck:expect(friend_ds, check_rtc_pair, fun(1, 2) -> denied end),
    ?assertMatch(
        {error, Msg} when is_binary(Msg), rtc_room_logic:join(1, <<"did1">>, <<"c2c">>, 2)
    ).

test_c2c_room_name_symmetric() ->
    %% 两端各自发起，必须落到同一个房间
    ?assertEqual(
        rtc_room_logic:room_name(<<"c2c">>, {7, 3}),
        rtc_room_logic:room_name(<<"c2c">>, {3, 7})
    ).

test_unknown_kind_rejected() ->
    ?assertMatch({error, _}, rtc_room_logic:join(1, <<"did1">>, <<"channel">>, 1)).

test_token_claims() ->
    meck:expect(group_member_ds, is_member, fun(200, 5) -> true end),
    {ok, Grant} = rtc_room_logic:join(5, <<"devA">>, <<"group">>, 200),
    Token = maps:get(<<"token">>, Grant),
    %% imboy_jwt（纯 jose）往返：验签并断言 LiveKit 必需 claims
    {ok, Claims} = imboy_jwt:verify(Token, ?TEST_SECRET),
    ?assertEqual(<<"testkey">>, maps:get(<<"iss">>, Claims)),
    ?assertEqual(<<"5_devA">>, maps:get(<<"sub">>, Claims)),
    %% name claim：参与者展示名（客户端 Participant.name 直接取此值）
    ?assertEqual(<<"测试用户"/utf8>>, maps:get(<<"name">>, Claims)),
    Video = maps:get(<<"video">>, Claims),
    ?assertEqual(<<"rtc_group_200">>, maps:get(<<"room">>, Video)),
    ?assertEqual(true, maps:get(<<"roomJoin">>, Video)),
    ?assertEqual(true, maps:get(<<"canPublish">>, Video)),
    ?assertEqual(true, maps:get(<<"canSubscribe">>, Video)),
    ?assertEqual(true, maps:get(<<"canPublishData">>, Video)),
    Now = erlang:system_time(second),
    Exp = maps:get(<<"exp">>, Claims),
    ?assert(Exp > Now),
    ?assert(Exp =< Now + 601),
    %% nbf 回拨 10s 容忍时钟偏差
    Nbf = maps:get(<<"nbf">>, Claims),
    ?assert(Nbf =< Now),
    ?assert(Nbf > Now - 60).

%% device identity：同 uid 不同设备必须得到不同 sub，
%% 否则 LiveKit 同 identity 二次入场会互踢前设备
test_device_identity_varies_by_did() ->
    meck:expect(group_member_ds, is_member, fun(300, 8) -> true end),
    {ok, G1} = rtc_room_logic:join(8, <<"devA">>, <<"group">>, 300),
    {ok, G2} = rtc_room_logic:join(8, <<"devB">>, <<"group">>, 300),
    {ok, C1} = imboy_jwt:verify(maps:get(<<"token">>, G1), ?TEST_SECRET),
    {ok, C2} = imboy_jwt:verify(maps:get(<<"token">>, G2), ?TEST_SECRET),
    ?assertEqual(<<"8_devA">>, maps:get(<<"sub">>, C1)),
    ?assertEqual(<<"8_devB">>, maps:get(<<"sub">>, C2)).

%% 缺失整个 livekit 配置：必须返回受控业务错误（handler 层转 4xx），
%% 不得因 badmatch 崩成 500
test_missing_livekit_config_controlled_error() ->
    meck:expect(group_member_ds, is_member, fun(400, 9) -> true end),
    application:unset_env(imboy, livekit),
    try
        ?assertEqual(
            {error, <<"livekit_not_configured">>},
            rtc_room_logic:join(9, <<"did1">>, <<"group">>, 400)
        )
    after
        livekit_env_set()
    end.

%% 配置不完整（缺 api_secret）：同样受控错误，不崩
test_partial_livekit_config_controlled_error() ->
    meck:expect(friend_ds, check_rtc_pair, fun(_, _) -> allowed end),
    application:set_env(imboy, livekit, #{
        ws_url => <<"wss://test.example.com/livekit">>, api_key => <<"testkey">>
    }),
    try
        ?assertEqual(
            {error, <<"livekit_not_configured">>},
            rtc_room_logic:join(10, <<"did1">>, <<"c2c">>, 11)
        )
    after
        livekit_env_set()
    end.
