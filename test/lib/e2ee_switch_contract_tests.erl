-module(e2ee_switch_contract_tests).
%% E2EE 全局开关契约（RC v2.2 DF683）。
%%
%% 「关」= E2EE 不可用：未编译进构建 / profile 交付锁 / 存储硬闸 / 档位关闭 /
%% 特性开关关。任一来由下，各条派生路径给出同一个状态：
%%   * 能力位：e2ee_mode = disabled，存储档不落在 secure_e2ee / compliance_e2ee
%%     （硬闸档 disabled 原样保留）；
%%   * 判定：e2ee_enabled/0 恒假，message_encryption_required/0 恒假，
%%     validate_message_write/5 不以 encrypted_message_required 拒收明文；
%%   * 入口：不能再开启群级 E2EE；
%%   * 客户端视图拿到的能力位与服务端判定同源；租约签发不因残留的 required
%%     拒发明文；
%%   * IMBOY_E2EE_MODE（application env capabilities）与库内残留的 required
%%     都不能把加密要求抬回来。
%%
%% 关而不降级：关掉的只是 E2EE 体系本身，已经开启群级 E2EE 的群维持原判——
%% 群级加密门照旧拒收明文，密钥分发帧照常中转。唯一例外是存储硬闸
%% （storage_mode = disabled，部署声明明文交付）：它让已加密的群回到明文。
%% 归零只动 e2ee_mode 与两个 E2EE 存储档，不会把别的档变成 disabled。
%%
%% 反过来，E2EE 可用的部署里「开」的行为不变：required 仍拒明文。
%%
%% 本测试构建的编译特性集是 phase1_delivery（未编译 e2ee），所以：
%%   * 「未编译」场景不需要任何桩，就是真实的构建事实；
%%   * 「E2EE 已交付的部署」只能在 imboy_feature:compiled/1 边界上模拟
%%     （meck_helper:e2ee_compiled_mock/0）。

-include_lib("eunit/include/eunit.hrl").
-include("eunit_setup.hrl").

-define(PLAINTEXT, #{<<"content">> => <<"hello">>}).
-define(REQUIRED_ERROR, {error, <<"encrypted_message_required">>}).
-define(GROUP_SWITCH_CLOSED, {error, <<"当前部署已关闭端到端加密，无法开启群加密"/utf8>>}).
-define(HARD_GATE, #{storage_mode => disabled, e2ee_mode => required}).

%% ===================================================================
%% 桩
%% ===================================================================

default_config_get(_Key, Default) ->
    Default.

%% 部署配置桩：只桩 config_ds 配置边界，imboy_policy 判定链全程真实。
%% Features = undefined 表示没有保存过特性开关。
config_meck(Profile, Capabilities, Features) ->
    {config_ds, [
        {'get', 2, fun default_config_get/2},
        {'env', 2, fun
            (product_profile, _) -> Profile;
            (capabilities, #{}) -> Capabilities;
            (features, undefined) -> Features;
            (_Key, Default) -> Default
        end}
    ]}.

config_meck(Profile, Capabilities) ->
    config_meck(Profile, Capabilities, undefined).

%% 租约面的策略快照桩（与 Owned Journal ingress 同源，不触发库读）。
snapshot_meck(Snapshot) ->
    {config_ds, [
        {'get', 2, fun default_config_get/2},
        {'cached_policy_values', 0, fun() -> Snapshot end},
        {'env', 2, fun
            (product_profile, standard) -> community;
            (capabilities, #{}) -> #{};
            (_Key, Default) -> Default
        end}
    ]}.

%% 已开启群级 E2EE 的群（42）：群标志为 1，拒收计数不落到真实指标。
flagged_group_mecks() ->
    [
        {group_ds, [{'e2ee_mode', 1, fun(42) -> {ok, 1} end}]},
        {elib_metric, [{'increment', 1, fun(_) -> ok end}]}
    ].

%% ===================================================================
%% 工具
%% ===================================================================

without_capability_env(Fun) ->
    with_capability_env(undefined, Fun).

%% 模拟 imboy_env:override_e2ee_mode/0 的落点，并在结束后复原 application env。
with_capability_env(Override, Fun) ->
    Saved = application:get_env(imboy, capabilities),
    ok =
        case Override of
            undefined -> application:unset_env(imboy, capabilities);
            _ -> application:set_env(imboy, capabilities, Override)
        end,
    try
        Fun()
    after
        case Saved of
            {ok, Value} -> application:set_env(imboy, capabilities, Value);
            undefined -> application:unset_env(imboy, capabilities)
        end
    end.

label(Saved) ->
    lists:flatten(io_lib:format("~tp", [Saved])).

plain_text_writes_allowed() ->
    lists:foreach(
        fun(Type) ->
            ?assertEqual(
                ok, imboy_policy:validate_message_write(Type, <<"text">>, <<>>, null, ?PLAINTEXT)
            )
        end,
        [<<"C2C">>, <<"C2G">>]
    ).

lease_modes(Profile, Saved) ->
    imboy_policy:lease_encryption_modes(Profile, Saved).

%% 「关」的能力位与判定：服务端判定、写准入、客户端视图三处同源。
assert_caps_and_verdict_off() ->
    Effective = imboy_policy:effective_capabilities(),
    ?assertEqual(disabled, maps:get(e2ee_mode, Effective)),
    ?assertNot(lists:member(maps:get(storage_mode, Effective), [secure_e2ee, compliance_e2ee])),
    ?assertEqual(false, imboy_policy:message_encryption_required()),
    ?assertEqual(false, imboy_policy:e2ee_enabled()),
    plain_text_writes_allowed(),
    #{<<"capabilities">> := View} = imboy_policy:effective_view(),
    ?assertEqual(<<"disabled">>, maps:get(<<"e2ee_mode">>, View)),
    ?assertNot(
        lists:member(maps:get(<<"storage_mode">>, View), [<<"secure_e2ee">>, <<"compliance_e2ee">>])
    ).

%% 「关」的租约面：构建期位门（未编译 / 交付锁）同样归零租约宣告的档位，
%% 租约不拒发明文。
assert_lease_off(Profile, Saved) ->
    Modes = lease_modes(Profile, Saved),
    ?assertEqual(disabled, maps:get(e2ee_mode, Modes)),
    ?assertNot(lists:member(maps:get(storage_mode, Modes), [secure_e2ee, compliance_e2ee])),
    ?assertEqual(true, imboy_policy:lease_allows_plaintext(Modes)).

assert_switch_off(Profile, Saved) ->
    assert_caps_and_verdict_off(),
    assert_lease_off(Profile, Saved).

%% 不能再开启群级 E2EE，且拒绝发生在任何群数据访问之前。
assert_group_switch_closed() ->
    ?assertEqual(?GROUP_SWITCH_CLOSED, group_logic:set_e2ee_mode(1001, 42, 1)),
    ?assertEqual(0, meck:num_calls(group_ds, e2ee_mode, 1)).

%% 关而不降级：已加密的群照旧拒收明文，密钥分发帧照常中转。
assert_flagged_group_still_encrypted() ->
    ?assertEqual(
        ?REQUIRED_ERROR,
        msg_c2g_logic:group_e2ee_gate(42, <<"text">>, <<>>, null, <<"{\"plain\":1}">>)
    ),
    ?assertEqual(
        ?REQUIRED_ERROR,
        msg_c2g_logic:group_e2ee_gate(42, <<"text">>, <<"message_edit">>, null, <<"{\"plain\":1}">>)
    ),
    assert_room_key_relay_registered().

assert_room_key_relay_registered() ->
    ?assertEqual(
        {ok, {msg_c2g_logic, c2g}},
        imboy_ws_action_registry:builtin_lookup(<<"c2g">>, <<"e2ee_room_key">>)
    ),
    ?assertEqual(
        {ok, {msg_c2c_logic, c2c}},
        imboy_ws_action_registry:builtin_lookup(<<"c2c">>, <<"e2ee_room_key">>)
    ).

%% ===================================================================
%% 关：未编译进构建（RC v2.2 的真实情形，不加任何编译桩）
%% ===================================================================

build_without_e2ee_is_off_for_every_saved_tier_test_() ->
    [
        {
            label(Saved),
            ?WITH_MECKS([config_meck(community, Saved)], fun() ->
                without_capability_env(fun() -> assert_switch_off(community, Saved) end)
            end)
        }
     || Saved <- [
            #{},
            #{e2ee_mode => optional},
            #{e2ee_mode => required},
            #{e2ee_mode => compliance},
            #{storage_mode => secure_e2ee},
            #{storage_mode => compliance_e2ee},
            #{storage_mode => secure_e2ee, e2ee_mode => required},
            ?HARD_GATE
        ]
    ].

build_without_e2ee_closes_group_switch_without_downgrade_test_() ->
    ?WITH_MECKS(
        [
            config_meck(community, #{storage_mode => secure_e2ee, e2ee_mode => required})
            | flagged_group_mecks()
        ],
        fun() ->
            without_capability_env(fun() ->
                ?assertEqual(false, maps:get(e2ee, imboy_policy:effective_features())),
                assert_group_switch_closed(),
                assert_flagged_group_still_encrypted()
            end)
        end
    ).

%% ===================================================================
%% 关：其它来由（e2ee 已编译）——与「未编译」是同一个状态
%% ===================================================================

%% 构建期位门覆盖的两个来由：profile 交付锁、档位关闭。
%% 名称 / profile / 库内档位。
static_gate_off_states() ->
    [
        {"profile 交付锁", phase1_delivery, #{storage_mode => secure_e2ee, e2ee_mode => required}},
        {"档位关闭", community, #{e2ee_mode => disabled}}
    ].

static_gate_off_states_match_the_uncompiled_build_test_() ->
    [
        {Name,
            ?WITH_MECKS(
                [
                    meck_helper:e2ee_compiled_mock(),
                    config_meck(Profile, Saved, undefined)
                    | flagged_group_mecks()
                ],
                fun() ->
                    without_capability_env(fun() ->
                        ?assertEqual(false, imboy_policy:e2ee_enabled()),
                        assert_switch_off(Profile, Saved),
                        assert_group_switch_closed(),
                        assert_flagged_group_still_encrypted()
                    end)
                end
            )}
     || {Name, Profile, Saved} <- static_gate_off_states()
    ].

%% 特性开关关：密钥端点与加密要求一并关闭，库内残留的 required 不再生效。
%% 租约面的明文判定见 lease_path_follows_switch_test_。
feature_switch_off_closes_key_endpoints_test_() ->
    ?WITH_MECKS(
        [
            meck_helper:e2ee_compiled_mock(),
            config_meck(community, #{e2ee_mode => required}, #{<<"e2ee">> => false})
            | flagged_group_mecks()
        ],
        fun() ->
            without_capability_env(fun() ->
                ?assertEqual(false, maps:get(e2ee, imboy_policy:effective_features())),
                assert_caps_and_verdict_off(),
                assert_group_switch_closed(),
                assert_flagged_group_still_encrypted()
            end)
        end
    ).

%% ===================================================================
%% 关：存储硬闸——唯一让已加密的群回到明文的档位
%% ===================================================================

hard_gate_returns_flagged_group_to_plaintext_test_() ->
    [
        {Name,
            ?WITH_MECKS(
                [config_meck(community, ?HARD_GATE) | Extra ++ flagged_group_mecks()],
                fun() ->
                    without_capability_env(fun() ->
                        ?assertEqual(false, maps:get(e2ee, imboy_policy:effective_features())),
                        assert_caps_and_verdict_off(),
                        ?assertEqual(
                            true,
                            imboy_policy:lease_allows_plaintext(lease_modes(community, ?HARD_GATE))
                        ),
                        assert_group_switch_closed(),
                        ?assertEqual(
                            ok,
                            msg_c2g_logic:group_e2ee_gate(
                                42, <<"text">>, <<>>, null, <<"{\"plain\":1}">>
                            )
                        ),
                        assert_room_key_relay_registered()
                    end)
                end
            )}
     || {Name, Extra} <- [
            {"未编译进构建", []},
            {"e2ee 已编译", [meck_helper:e2ee_compiled_mock()]}
        ]
    ].

%% ===================================================================
%% 关：环境覆写与残留的 required 不得把加密要求抬回来
%% ===================================================================

env_override_cannot_resurrect_requirement_test_() ->
    ?WITH_MECKS(
        [config_meck(community, #{})],
        fun() ->
            %% imboy_env:override_e2ee_mode/0 在 IMBOY_E2EE_MODE=required 时的落点
            with_capability_env(#{e2ee_mode => required}, fun() ->
                assert_caps_and_verdict_off()
            end)
        end
    ).

lease_path_follows_switch_test_() ->
    %% 租约面的策略快照里 capabilities 仍带 required（特性开关关的部署里
    %% 构建期位门不归零），此处直接以带 required 的基础档位隔离验证
    %% lease_allows_plaintext/1 自己的判定。
    Stale = #{storage_mode => archived, e2ee_mode => required},
    [
        {"未编译：残留或环境抬回的 required 不得让租约拒发明文",
            ?WITH_MECKS([snapshot_meck({ok, #{}})], fun() ->
                ?assertEqual(true, imboy_policy:lease_allows_plaintext(Stale)),
                with_capability_env(#{e2ee_mode => required}, fun() ->
                    ?assertEqual(true, imboy_policy:lease_allows_plaintext(Stale))
                end)
            end)},
        {"特性开关关：快照里的特性位为假，租约不拒发明文",
            ?WITH_MECKS(
                [
                    meck_helper:e2ee_compiled_mock(),
                    snapshot_meck({ok, #{<<"features">> => #{<<"e2ee">> => false}}})
                ],
                fun() ->
                    without_capability_env(fun() ->
                        ?assertEqual(true, imboy_policy:lease_allows_plaintext(Stale))
                    end)
                end
            )},
        {"策略快照不可用时保持原判定（不因读不到快照而放宽）",
            ?WITH_MECKS([snapshot_meck({error, policy_snapshot_unavailable})], fun() ->
                without_capability_env(fun() ->
                    ?assertEqual(false, imboy_policy:lease_allows_plaintext(Stale))
                end)
            end)},
        {"已有 required 租约不因旧快照的 disabled 档位而放宽",
            ?WITH_MECKS(
                [
                    meck_helper:e2ee_compiled_mock(),
                    snapshot_meck({ok, #{<<"capabilities">> => #{<<"e2ee_mode">> => <<"disabled">>}}})
                ],
                fun() ->
                    without_capability_env(fun() ->
                        ?assertNot(imboy_policy:lease_allows_plaintext(Stale))
                    end)
                end
            )},
        {"E2EE 可用：required 照旧拒发明文",
            ?WITH_MECKS([meck_helper:e2ee_compiled_mock(), snapshot_meck({ok, #{}})], fun() ->
                without_capability_env(fun() ->
                    ?assertEqual(false, imboy_policy:lease_allows_plaintext(Stale))
                end)
            end)}
    ].

%% ===================================================================
%% 开：E2EE 可用的部署行为不变
%% ===================================================================

switch_on_keeps_required_enforcement_when_e2ee_available_test_() ->
    Saved = #{e2ee_mode => required},
    ?WITH_MECKS(
        [meck_helper:e2ee_compiled_mock(), config_meck(community, Saved)],
        fun() ->
            without_capability_env(fun() ->
                ?assertEqual(true, maps:get(e2ee, imboy_policy:effective_features())),
                ?assertEqual(required, maps:get(e2ee_mode, imboy_policy:effective_capabilities())),
                ?assertEqual(true, imboy_policy:message_encryption_required()),
                ?assertEqual(true, imboy_policy:e2ee_enabled()),
                ?assertEqual(
                    ?REQUIRED_ERROR,
                    imboy_policy:validate_message_write(
                        <<"C2C">>, <<"text">>, <<>>, null, ?PLAINTEXT
                    )
                ),
                ?assertEqual(
                    ?REQUIRED_ERROR,
                    imboy_policy:validate_message_write(
                        <<"C2G">>, <<"text">>, <<>>, null, ?PLAINTEXT
                    )
                ),
                #{<<"capabilities">> := View} = imboy_policy:effective_view(),
                ?assertEqual(<<"required">>, maps:get(<<"e2ee_mode">>, View)),
                ?assertEqual(required, maps:get(e2ee_mode, lease_modes(community, Saved)))
            end)
        end
    ).

switch_on_keeps_group_switch_and_gate_test_() ->
    ?WITH_MECKS(
        [
            meck_helper:e2ee_compiled_mock(),
            config_meck(community, #{e2ee_mode => optional}),
            %% 非群主：开启请求会停在权限判定，不落库
            {group_member_ds, [
                {'find_by_gid_and_uid', 3, fun(42, 1001, <<"role">>) -> #{<<"role">> => 0} end}
            ]}
            | flagged_group_mecks()
        ],
        fun() ->
            without_capability_env(fun() ->
                ?assertEqual(true, imboy_policy:e2ee_enabled()),
                ?assertEqual(false, imboy_policy:message_encryption_required()),
                %% 部署位门放行：请求进入权限判定（读了成员角色）
                ?assertNotEqual(?GROUP_SWITCH_CLOSED, group_logic:set_e2ee_mode(1001, 42, 1)),
                ?assertEqual(1, meck:num_calls(group_member_ds, find_by_gid_and_uid, 3)),
                assert_flagged_group_still_encrypted()
            end)
        end
    ).
