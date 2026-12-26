-module(imboy_policy_tests).

-include_lib("eunit/include/eunit.hrl").
-include("eunit_setup.hrl").

default_config_get(_Key, Default) ->
    Default.

profile_storage_remains_rollback_compatible_test() ->
    Key = <<"product_profile">>,
    lists:foreach(
        fun({Preset, Stored}) ->
            #{Key := Normalized} = imboy_policy_persistence:normalize_config_sections(#{
                profile => Preset
            }),
            ?assertEqual(atom_to_binary(Preset), Normalized),
            ?assertEqual(Stored, imboy_policy_persistence:merge_persisted_section(Key, Normalized)),
            ?assertEqual({ok, Preset}, imboy_policy_normalize:normalize_profile_input(Stored))
        end,
        [{standard, <<"community">>}, {audited, <<"enterprise">>}]
    ),
    ?assertEqual(error, imboy_policy_normalize:normalize_profile_input([<<"standard">>])).

plaintext_text_size_in_policy_test_() ->
    {setup, fun setup_text_policy_mock/0, fun(_) -> meck:unload(config_ds) end, fun(_) ->
        [
            {"plaintext boundary through C2C and C2G policy", fun plaintext_wire_boundaries/0},
            {"encrypted content keeps its existing envelope policy", fun opaque_text_envelope/0},
            {"visible plaintext cannot use a forged e2ee claim to bypass its limit",
                fun visible_e2ee_text_limit/0},
            {"malformed visible text is refused at the shared policy boundary",
                fun malformed_policy_text/0},
            {"text limit cannot be bypassed by required-mode AI exemption",
                fun required_text_limit/0},
            {"actual C2C AI exemption cannot release an oversized edit",
                fun agent_edit_text_limit/0},
            {"actual C2G edit rejects oversized content before group lookup",
                fun group_edit_text_limit/0}
        ]
    end}.

setup_text_policy_mock() ->
    meck:new(config_ds, [non_strict]),
    meck:expect(config_ds, get, fun default_config_get/2),
    meck:expect(config_ds, env, fun(_, Default) -> Default end).

plaintext_wire_boundaries() ->
    lists:foreach(
        fun(Type) ->
            lists:foreach(
                fun({Size, Expected}) ->
                    Text = binary:copy(<<"a">>, Size),
                    Payload = #{<<"text">> => Text},
                    Wire =
                        case Type of
                            <<"C2C">> ->
                                jsone:encode(Payload);
                            <<"C2G">> ->
                                jsone:encode(#{
                                    <<"type">> => <<"C2G">>,
                                    <<"msg_type">> => <<"text">>,
                                    <<"payload">> => Payload
                                })
                        end,
                    ?assertEqual(
                        Expected,
                        imboy_policy:validate_message_write(Type, <<"text">>, <<>>, null, Wire)
                    )
                end,
                [{65535, ok}, {65536, ok}, {65537, {error, <<"message_text_too_large">>}}]
            )
        end,
        [<<"C2C">>, <<"C2G">>]
    ).

opaque_text_envelope() ->
    Large = binary:copy(<<"a">>, 65537),
    ?assertEqual(
        ok,
        imboy_policy:validate_message_write(
            <<"C2C">>, <<"text">>, <<>>, #{<<"alg">> => <<"opaque">>}, Large
        )
    ),
    ?assertEqual(
        ok,
        imboy_policy:validate_message_write(
            <<"C2G">>,
            <<"text">>,
            <<>>,
            #{<<"alg">> => <<"opaque">>},
            jsone:encode(#{<<"type">> => <<"C2G">>, <<"payload">> => Large})
        )
    ),
    ?assertEqual(
        ok,
        imboy_policy:validate_message_write(
            <<"C2C">>, <<"text">>, <<>>, #{<<"devices">> => #{<<"d1">> => #{}}}, <<>>
        )
    ),
    ?assertEqual(
        {error, <<"message_text_too_large">>},
        imboy_policy:validate_message_write(<<"C2C">>, <<"text">>, <<>>, #{}, Large)
    ).

visible_e2ee_text_limit() ->
    E2EE = #{<<"alg">> => <<"opaque-claim">>},
    lists:foreach(
        fun({Type, Action, Payload}) ->
            ?assertEqual(
                {error, <<"message_text_too_large">>},
                imboy_policy:validate_message_write(Type, <<"text">>, Action, E2EE, Payload)
            )
        end,
        [
            {<<"C2C">>, <<>>, jsone:encode(#{<<"text">> => binary:copy(<<"a">>, 65537)})},
            {<<"C2G">>, <<>>,
                jsone:encode(#{<<"payload">> => #{<<"text">> => binary:copy(<<"a">>, 65537)}})},
            {<<"C2C">>, <<"message_edit">>,
                jsone:encode(#{<<"content">> => binary:copy(<<"a">>, 65537)})}
        ]
    ).

malformed_policy_text() ->
    lists:foreach(
        fun(E2EE) ->
            ?assertEqual(
                {error, <<"invalid_message_format">>},
                imboy_policy:validate_message_write(
                    <<"C2C">>,
                    <<"text">>,
                    <<>>,
                    E2EE,
                    jsone:encode(#{<<"text">> => 7})
                )
            ),
            ?assertEqual(
                {error, <<"invalid_message_format">>},
                imboy_policy:validate_message_write(
                    <<"C2G">>,
                    <<"text">>,
                    <<>>,
                    E2EE,
                    jsone:encode(#{<<"payload">> => #{<<"content">> => null}})
                )
            )
        end,
        [null, #{<<"alg">> => <<"opaque-claim">>}]
    ).

require_text_encryption() ->
    meck:expect(config_ds, env, fun
        (capabilities, _) -> #{storage_mode => secure_e2ee};
        (_, Default) -> Default
    end).

required_text_limit() ->
    require_text_encryption(),
    Small = jsone:encode(#{<<"text">> => <<"small">>}),
    Large = jsone:encode(#{<<"text">> => binary:copy(<<"a">>, 65537)}),
    ?assertEqual(
        {error, <<"encrypted_message_required">>},
        imboy_policy:validate_message_write(<<"C2C">>, <<"text">>, <<>>, null, Small)
    ),
    ?assertEqual(
        {error, <<"message_text_too_large">>},
        imboy_policy:validate_message_write(<<"C2C">>, <<"text">>, <<>>, null, Large)
    ).

agent_edit_text_limit() ->
    require_text_encryption(),
    meck:new(ai_agent_ds, [non_strict]),
    meck:expect(ai_agent_ds, is_agent, fun(_) -> {true, #{}} end),
    try
        Small = jsone:encode(#{<<"content">> => <<"small">>}),
        Large = jsone:encode(#{<<"content">> => binary:copy(<<"a">>, 65537)}),
        ?assertEqual(
            ok,
            msg_c2c_logic:validate_agent_peer_c2c_write(
                123, <<"text">>, <<"message_edit">>, null, Small
            )
        ),
        meck:reset(ai_agent_ds),
        ?assertEqual(
            {error, <<"message_text_too_large">>},
            msg_c2c_logic:validate_agent_peer_c2c_write(
                123, <<"text">>, <<"message_edit">>, null, Large
            )
        ),
        ?assertEqual(0, meck:num_calls(ai_agent_ds, is_agent, '_'))
    after
        meck:unload(ai_agent_ds)
    end.

group_edit_text_limit() ->
    require_text_encryption(),
    Payload = jsone:encode(#{<<"content">> => binary:copy(<<"a">>, 65537)}),
    ?assertEqual(
        {error, <<"message_text_too_large">>},
        msg_c2g_logic:validate_plain_group_action(edit, 123, <<"text">>, #{}, Payload)
    ).

plugin_manifest_fixture(FeatureKeys) ->
    #{
        kind => plugin,
        feature_keys => FeatureKeys,
        requires_capabilities => [],
        depends_on_plugins => [],
        app_entries => [],
        admin_entries => [],
        api_handlers => []
    }.

plugin_registry_lookup(Registry, Name) ->
    maps:get(Name, Registry, #{}).

plugin_registry_dependency_fixture() ->
    #{
        channel => plugin_manifest_fixture([channel]),
        moment => (plugin_manifest_fixture([moment]))#{
            depends_on_plugins => [channel]
        }
    }.

plugin_registry_capability_fixture() ->
    #{
        channel => (plugin_manifest_fixture([
            channel,
            channel_discover,
            channel_invitation,
            channel_order
        ]))#{
            requires_capabilities => #{message_search => true}
        }
    }.

current_profile_defaults_to_standard_when_missing_test_() ->
    ?WITH_MECKS(
        [
            {config_ds, [
                {'get', 2, fun default_config_get/2},
                {'env', 2, fun(product_profile, standard) -> community end}
            ]}
        ],
        fun() ->
            ?assertEqual(standard, imboy_policy:current_profile())
        end
    ).

current_profile_reads_explicit_enterprise_test_() ->
    ?WITH_MECKS(
        [
            {config_ds, [
                {'get', 2, fun default_config_get/2},
                {'env', 2, fun(product_profile, standard) -> enterprise end}
            ]}
        ],
        fun() ->
            ?assertEqual(audited, imboy_policy:current_profile())
        end
    ).

current_profile_prefers_runtime_config_over_sys_config_test_() ->
    ?WITH_MECKS(
        [
            {config_ds, [
                {'get', 2, fun(<<"product_profile">>, _Default) -> <<"enterprise">> end},
                {'env', 2, fun(product_profile, standard) -> community end}
            ]}
        ],
        fun() ->
            ?assertEqual(audited, imboy_policy:current_profile())
        end
    ).

effective_capabilities_merge_profile_defaults_and_overrides_test_() ->
    ?WITH_MECKS(
        [
            {config_ds, [
                {'get', 2, fun default_config_get/2},
                {'env', 2, fun
                    (product_profile, standard) ->
                        enterprise;
                    (capabilities, #{}) ->
                        #{
                            message_export => false,
                            retention_policy => #{
                                mode => rolling_days,
                                days => 90
                            }
                        }
                end}
            ]}
        ],
        fun() ->
            Capabilities = imboy_policy:effective_capabilities(),

            ?assertEqual(archived, maps:get(storage_mode, Capabilities)),
            ?assertEqual(true, maps:get(message_search, Capabilities)),
            ?assertEqual(false, maps:get(message_export, Capabilities)),
            ?assertEqual(
                #{mode => rolling_days, days => 90},
                maps:get(retention_policy, Capabilities)
            )
        end
    ).

effective_features_use_profile_defaults_when_features_block_missing_test_() ->
    ?WITH_MECKS(
        [
            %% 配置策略用例固定全功能编译条件；裁剪边界由 imboy_feature_tests 验证。
            {imboy_feature, [{'compiled', 1, fun(_) -> true end}]},
            {config_ds, [
                {'get', 2, fun default_config_get/2},
                {'env', 2, fun
                    (product_profile, standard) -> community;
                    (capabilities, #{}) -> #{};
                    (features, undefined) -> undefined
                end}
            ]}
        ],
        fun() ->
            Features = imboy_policy:effective_features(),

            ?assertEqual(true, maps:get(core, Features)),
            ?assertEqual(true, maps:get(moment, Features)),
            ?assertEqual(true, maps:get(channel, Features)),
            ?assertEqual(true, maps:get(channel_discover, Features))
        end
    ).

effective_features_explicit_overrides_beat_profile_defaults_test_() ->
    ?WITH_MECKS(
        [
            {config_ds, [
                {'get', 2, fun default_config_get/2},
                {'env', 2, fun
                    (product_profile, standard) ->
                        enterprise;
                    (capabilities, #{}) ->
                        #{};
                    (features, undefined) ->
                        #{
                            channel => #{enabled => false},
                            moment => #{enabled => true}
                        }
                end}
            ]}
        ],
        fun() ->
            Features = imboy_policy:effective_features(),

            ?assertEqual(false, maps:get(channel, Features)),
            ?assertEqual(false, maps:get(channel_invitation, Features)),
            ?assertEqual(true, maps:get(moment, Features))
        end
    ).

%% F-7：未保存过产品策略的部署（config 表三行全缺）上，租约策略门走的就是这里——
%% features 为空列表时 msg_journal_auth_lease 用缺省配置调用本函数。RTC 默认开启必须
%% 与策略层对外呈现的缺省一致，否则全新部署的通话会被 service_unavailable 拒掉。
lease_rtc_enabled_defaults_to_true_without_saved_policy_test_() ->
    ?WITH_MECKS(
        [{imboy_feature, [{'compiled', 1, fun(_) -> true end}]}],
        fun() ->
            ?assertEqual(true, imboy_policy:lease_rtc_enabled(undefined, undefined, undefined)),
            ?assertEqual(true, imboy_policy:lease_rtc_enabled(standard, #{}, #{}))
        end
    ).

effective_policy_returns_profile_capabilities_features_and_plugins_test_() ->
    ?WITH_MECKS(
        [
            %% 配置策略用例固定全功能编译条件；裁剪边界由 imboy_feature_tests 验证。
            {imboy_feature, [{'compiled', 1, fun(_) -> true end}]},
            {config_ds, [
                {'get', 2, fun default_config_get/2},
                {'env', 2, fun
                    (product_profile, standard) ->
                        enterprise;
                    (capabilities, #{}) ->
                        #{audit_mode => full};
                    (features, undefined) ->
                        #{
                            moment => #{enabled => false}
                        }
                end}
            ]}
        ],
        fun() ->
            Policy = imboy_policy:effective(),
            Plugins = maps:get(plugins, Policy),

            ?assertEqual(audited, maps:get(profile, Policy)),
            ?assertMatch(#{audit_mode := full}, maps:get(capabilities, Policy)),
            ?assertMatch(#{channel := true}, maps:get(features, Policy)),
            ?assertMatch(#{channel_invitation := true}, maps:get(features, Policy)),
            ?assertEqual(true, maps:get(enabled, maps:get(channel, Plugins))),
            ?assertEqual(false, maps:get(enabled, maps:get(moment, Plugins)))
        end
    ).

secure_e2ee_forces_search_export_off_and_downgrades_audit_test_() ->
    ?WITH_MECKS(
        [
            {config_ds, [
                {'get', 2, fun default_config_get/2},
                {'env', 2, fun
                    (product_profile, standard) ->
                        enterprise;
                    (capabilities, #{}) ->
                        #{
                            storage_mode => secure_e2ee,
                            message_search => true,
                            message_export => true,
                            audit_mode => full
                        }
                end}
            ]}
        ],
        fun() ->
            Capabilities = imboy_policy:effective_capabilities(),

            ?assertEqual(secure_e2ee, maps:get(storage_mode, Capabilities)),
            ?assertEqual(false, maps:get(message_search, Capabilities)),
            ?assertEqual(false, maps:get(message_export, Capabilities)),
            ?assertEqual(metadata, maps:get(audit_mode, Capabilities)),
            ?assertEqual(false, imboy_policy:message_search_enabled()),
            ?assertEqual(false, imboy_policy:message_export_enabled()),
            ?assertEqual(metadata, imboy_policy:message_audit_mode()),
            ?assertEqual(true, imboy_policy:message_audit_enabled()),
            ?assertEqual(false, imboy_policy:message_body_visible())
        end
    ).

required_e2ee_disables_body_visibility_test_() ->
    ?WITH_MECKS(
        [
            {config_ds, [
                {'get', 2, fun default_config_get/2},
                {'env', 2, fun
                    (product_profile, standard) ->
                        community;
                    (capabilities, #{}) ->
                        #{
                            e2ee_mode => required,
                            message_search => true,
                            audit_mode => full
                        }
                end}
            ]}
        ],
        fun() ->
            Capabilities = imboy_policy:effective_capabilities(),

            ?assertEqual(required, maps:get(e2ee_mode, Capabilities)),
            ?assertEqual(false, maps:get(message_search, Capabilities)),
            ?assertEqual(metadata, maps:get(audit_mode, Capabilities)),
            ?assertEqual(false, imboy_policy:message_search_enabled()),
            ?assertEqual(false, imboy_policy:message_body_visible())
        end
    ).

e2ee_enabled_returns_true_when_optional_test_() ->
    ?WITH_MECKS(
        [
            {config_ds, [
                {'get', 2, fun default_config_get/2},
                {'env', 2, fun
                    (product_profile, standard) -> community;
                    (capabilities, #{}) -> #{e2ee_mode => optional}
                end}
            ]}
        ],
        fun() ->
            ?assertEqual(true, imboy_policy:e2ee_enabled())
        end
    ).

e2ee_enabled_returns_true_when_required_test_() ->
    ?WITH_MECKS(
        [
            {config_ds, [
                {'get', 2, fun default_config_get/2},
                {'env', 2, fun
                    (product_profile, standard) -> community;
                    (capabilities, #{}) -> #{e2ee_mode => required}
                end}
            ]}
        ],
        fun() ->
            ?assertEqual(true, imboy_policy:e2ee_enabled())
        end
    ).

%% 回归：required 模式下，加密与否以顶层 e2ee 字段为准，不依赖 msg_type。
%% 客户端 v2.0（chat_network_service.dart:360）保留原始 msg_type=text/image，
%% 靠非空 e2ee map 标识加密；旧逻辑卡 msg_type=<<"e2ee">> 会把这类消息误拒。
required_accepts_encrypted_body_by_e2ee_field_test_() ->
    ?WITH_MECKS(
        [
            {config_ds, [
                {'get', 2, fun default_config_get/2},
                {'env', 2, fun
                    (product_profile, standard) -> community;
                    (capabilities, #{}) -> #{e2ee_mode => required}
                end}
            ]}
        ],
        fun() ->
            E2EE = #{<<"keys">> => [#{<<"did">> => <<"d1">>}]},
            Ct = <<"bm9uY2U.Y3Q">>,
            %% 原始 msg_type=text/image + 非空 e2ee map → 视为已加密，通过
            ?assertEqual(
                ok,
                imboy_policy:validate_message_write(<<"C2C">>, <<"text">>, <<>>, E2EE, Ct)
            ),
            ?assertEqual(
                ok,
                imboy_policy:validate_message_write(<<"C2G">>, <<"image">>, <<>>, E2EE, Ct)
            ),
            %% 兼容旧 msg_type=e2ee
            ?assertEqual(
                ok,
                imboy_policy:validate_message_write(<<"C2C">>, <<"e2ee">>, <<>>, E2EE, Ct)
            ),
            %% 明文（e2ee=null）在 required 下仍被拒
            ?assertEqual(
                {error, <<"encrypted_message_required">>},
                imboy_policy:validate_message_write(<<"C2C">>, <<"text">>, <<>>, null, Ct)
            ),
            %% 空 e2ee map 视为明文 → 拒
            ?assertEqual(
                {error, <<"encrypted_message_required">>},
                imboy_policy:validate_message_write(<<"C2C">>, <<"text">>, <<>>, #{}, Ct)
            )
        end
    ).

e2ee_enabled_returns_false_when_disabled_test_() ->
    ?WITH_MECKS(
        [
            {config_ds, [
                {'get', 2, fun default_config_get/2},
                {'env', 2, fun
                    (product_profile, standard) -> community;
                    (capabilities, #{}) -> #{e2ee_mode => disabled}
                end}
            ]}
        ],
        fun() ->
            ?assertEqual(false, imboy_policy:e2ee_enabled())
        end
    ).

%% 回归（生产实测 2026-08-14）：storage_mode=compliance_e2ee + e2ee_mode=disabled
%% 时 message_encryption_required()=true 要求加密，但 e2ee_enabled()=false 又
%% 5190 拒绝 report_device_key/user_keys，客户端 no_recipient_keys 死锁。
%% e2ee_enabled 必须与 message_encryption_required 的判定源对齐。
e2ee_enabled_when_storage_mode_requires_encryption_test_() ->
    ?WITH_MECKS(
        [
            {config_ds, [
                {'get', 2, fun default_config_get/2},
                {'env', 2, fun
                    (product_profile, standard) ->
                        community;
                    (capabilities, #{}) ->
                        #{
                            e2ee_mode => disabled,
                            storage_mode => compliance_e2ee
                        }
                end}
            ]}
        ],
        fun() ->
            ?assertEqual(true, imboy_policy:message_encryption_required()),
            ?assertEqual(true, imboy_policy:e2ee_enabled())
        end
    ).

e2ee_enabled_defaults_to_profile_capability_when_missing_test_() ->
    ?WITH_MECKS(
        [
            {config_ds, [
                {'get', 2, fun default_config_get/2},
                {'env', 2, fun
                    (product_profile, standard) -> community;
                    (capabilities, #{}) -> #{}
                end}
            ]}
        ],
        fun() ->
            ?assertEqual(true, imboy_policy:e2ee_enabled())
        end
    ).

effective_view_returns_json_friendly_policy_payload_test_() ->
    ?WITH_MECKS(
        [
            {config_ds, [
                {'get', 2, fun default_config_get/2},
                {'env', 2, fun
                    (product_profile, standard) ->
                        enterprise;
                    (capabilities, #{}) ->
                        #{
                            storage_mode => archived,
                            e2ee_mode => disabled,
                            message_search => true,
                            message_export => true,
                            audit_mode => full,
                            retention_policy => #{
                                mode => rolling_days,
                                days => 365
                            }
                        };
                    (features, undefined) ->
                        #{
                            channel => #{enabled => true},
                            channel_invitation => #{enabled => true},
                            moment => #{enabled => false}
                        }
                end}
            ]}
        ],
        fun() ->
            PolicyView = imboy_policy:effective_view(),
            Capabilities = maps:get(<<"capabilities">>, PolicyView),
            Features = maps:get(<<"features">>, PolicyView),
            Plugins = maps:get(<<"plugins">>, PolicyView),
            ChannelPlugin = maps:get(<<"channel">>, Plugins),

            ?assertEqual(<<"audited">>, maps:get(<<"profile">>, PolicyView)),
            ?assertEqual(<<"archived">>, maps:get(<<"storage_mode">>, Capabilities)),
            ?assertEqual(<<"full">>, maps:get(<<"audit_mode">>, Capabilities)),
            ?assertEqual(365, maps:get(<<"days">>, maps:get(<<"retention_policy">>, Capabilities))),
            ?assertEqual(true, maps:get(<<"channel">>, Features)),
            ?assertEqual(false, maps:get(<<"moment">>, Features)),
            ?assertEqual(<<"plugin">>, maps:get(<<"kind">>, ChannelPlugin)),
            ?assertEqual(true, maps:get(<<"enabled">>, ChannelPlugin)),
            ?assertEqual(
                [
                    <<"channel">>,
                    <<"channel_discover">>,
                    <<"channel_invitation">>,
                    <<"channel_order">>
                ],
                maps:get(<<"feature_keys">>, ChannelPlugin)
            ),
            ?assertEqual(
                [<<"channel_tab">>, <<"channel_discover_page">>],
                maps:get(<<"app_entries">>, ChannelPlugin)
            ),
            ?assertEqual(false, maps:is_key(<<"api_feature_rules">>, ChannelPlugin)),
            ?assertEqual(false, maps:is_key(<<"admin_feature_rules">>, ChannelPlugin)),
            ?assertEqual(false, maps:is_key(<<"api_target_feature_rules">>, ChannelPlugin)),
            ?assertEqual(false, maps:is_key(<<"admin_target_feature_rules">>, ChannelPlugin))
        end
    ).

admin_config_view_returns_meta_saved_effective_and_adjustments_sections_test_() ->
    ?WITH_MECKS(
        [
            {config_ds, [
                {'get', 2, fun
                    (<<"product_profile">>, _Default) ->
                        <<"enterprise">>;
                    (<<"capabilities">>, _Default) ->
                        #{
                            <<"storage_mode">> => <<"secure_e2ee">>,
                            <<"message_search">> => true,
                            <<"message_export">> => true,
                            <<"audit_mode">> => <<"full">>
                        };
                    (<<"features">>, _Default) ->
                        #{
                            <<"channel">> => #{<<"enabled">> => false},
                            <<"channel_order">> => #{<<"enabled">> => true}
                        };
                    (_Key, Default) ->
                        Default
                end},
                {'env', 2, fun
                    (product_profile, standard) -> community;
                    (capabilities, #{}) -> #{};
                    (features, undefined) -> undefined
                end}
            ]}
        ],
        fun() ->
            View = imboy_policy:admin_config_view(),
            ?assert(maps:is_key(<<"meta">>, View)),
            ?assert(maps:is_key(<<"saved">>, View)),
            ?assert(maps:is_key(<<"effective">>, View)),
            ?assert(maps:is_key(<<"adjustments">>, View)),
            ?assert(maps:is_key(<<"origins">>, View)),
            ?assertEqual(
                [<<"standard">>, <<"audited">>, <<"overseas_baseline">>, <<"phase1_delivery">>],
                maps:get(<<"supported">>, maps:get(<<"profiles">>, maps:get(<<"meta">>, View)))
            ),
            ?assertEqual(
                <<"secure_e2ee">>,
                maps:get(
                    <<"storage_mode">>, maps:get(<<"capabilities">>, maps:get(<<"saved">>, View))
                )
            ),
            ?assertEqual(
                <<"audited">>,
                maps:get(<<"profile">>, maps:get(<<"effective">>, View))
            ),
            ?assertEqual(
                #{
                    <<"message_search">> => #{
                        <<"saved">> => true,
                        <<"effective">> => false,
                        <<"reason">> => <<"constraint">>,
                        <<"caused_by">> => #{<<"storage_mode">> => <<"secure_e2ee">>}
                    },
                    <<"message_export">> => #{
                        <<"saved">> => true,
                        <<"effective">> => false,
                        <<"reason">> => <<"constraint">>,
                        <<"caused_by">> => #{<<"storage_mode">> => <<"secure_e2ee">>}
                    },
                    <<"audit_mode">> => #{
                        <<"saved">> => <<"full">>,
                        <<"effective">> => <<"metadata">>,
                        <<"reason">> => <<"constraint">>,
                        <<"caused_by">> => #{<<"storage_mode">> => <<"secure_e2ee">>}
                    }
                },
                maps:get(<<"capabilities">>, maps:get(<<"adjustments">>, View))
            ),
            ?assertEqual(
                #{
                    <<"channel_order">> => #{
                        <<"saved">> => true,
                        <<"effective">> => false,
                        <<"reason">> => <<"dependency">>,
                        <<"depends_on">> => [<<"channel">>]
                    }
                },
                maps:get(<<"features">>, maps:get(<<"adjustments">>, View))
            ),
            ?assertEqual(
                <<"override">>,
                maps:get(<<"profile">>, maps:get(<<"origins">>, View))
            ),
            ?assertEqual(
                #{
                    <<"storage_mode">> => <<"override">>,
                    <<"e2ee_mode">> => <<"default">>,
                    <<"message_search">> => <<"override">>,
                    <<"message_export">> => <<"override">>,
                    <<"audit_mode">> => <<"override">>,
                    <<"retention_policy">> => <<"default">>
                },
                maps:get(<<"capabilities">>, maps:get(<<"origins">>, View))
            ),
            ?assertEqual(
                <<"feature_override">>,
                maps:get(<<"channel">>, maps:get(<<"features">>, maps:get(<<"origins">>, View)))
            ),
            ?assertEqual(
                <<"feature_override">>,
                maps:get(
                    <<"channel_order">>, maps:get(<<"features">>, maps:get(<<"origins">>, View))
                )
            ),
            ?assertEqual(
                <<"feature_overrides">>,
                maps:get(<<"channel">>, maps:get(<<"plugins">>, maps:get(<<"origins">>, View)))
            )
        end
    ).

meta_view_returns_profiles_defaults_and_edit_options_test_() ->
    ?TEST_SIMPLE(fun() ->
        Meta = imboy_policy:meta_view(),
        Profiles = maps:get(<<"profiles">>, Meta),
        ProfileDefaults = maps:get(<<"defaults">>, Profiles),
        CommunityDefaults = maps:get(<<"standard">>, ProfileDefaults),
        EnterpriseDefaults = maps:get(<<"audited">>, ProfileDefaults),
        Capabilities = maps:get(<<"capabilities">>, Meta),
        Features = maps:get(<<"features">>, Meta),
        Origins = maps:get(<<"origins">>, Meta),
        OriginSections = maps:get(<<"sections">>, Origins),
        CapabilityConstraints = maps:get(<<"constraints">>, Capabilities),
        FeatureDependencies = maps:get(<<"dependencies">>, Features),
        FeatureCatalog = maps:get(<<"catalog">>, Features),
        Plugins = maps:get(<<"plugins">>, Meta),
        ChannelPlugin = maps:get(<<"channel">>, Plugins),
        EditorOrder = maps:get(<<"editor_order">>, Meta),
        WriteContract = maps:get(<<"write_contract">>, Meta),
        RequestShape = maps:get(<<"request_shape">>, WriteContract),

        ?assertEqual(
            [<<"standard">>, <<"audited">>, <<"overseas_baseline">>, <<"phase1_delivery">>],
            maps:get(<<"supported">>, Profiles)
        ),
        ?assertEqual(<<"canonical_saved_snapshot">>, maps:get(<<"semantics">>, Origins)),
        ?assert(maps:is_key(<<"description">>, Origins)),
        ?assertEqual(
            [<<"default">>, <<"override">>],
            maps:get(<<"profile">>, OriginSections)
        ),
        ?assertEqual(
            [<<"default">>, <<"override">>],
            maps:get(<<"capabilities">>, OriginSections)
        ),
        ?assertEqual(
            [<<"default">>, <<"feature_override">>, <<"plugin_override">>],
            maps:get(<<"features">>, OriginSections)
        ),
        ?assertEqual(
            [<<"default">>, <<"override">>, <<"feature_overrides">>],
            maps:get(<<"plugins">>, OriginSections)
        ),
        ?assertEqual(
            [<<"disabled">>, <<"archived">>, <<"compliance_e2ee">>, <<"secure_e2ee">>],
            maps:get(<<"options">>, maps:get(<<"storage_mode">>, Capabilities))
        ),
        ?assertEqual(
            [<<"disabled">>, <<"optional">>, <<"compliance">>, <<"required">>],
            maps:get(<<"options">>, maps:get(<<"e2ee_mode">>, Capabilities))
        ),
        ?assertEqual(
            [<<"none">>, <<"metadata">>, <<"full">>],
            maps:get(<<"options">>, maps:get(<<"audit_mode">>, Capabilities))
        ),
        ?assertEqual(
            <<"metadata">>,
            maps:get(<<"audit_mode">>, maps:get(<<"capabilities">>, CommunityDefaults))
        ),
        ?assertEqual(
            true,
            maps:get(<<"channel">>, maps:get(<<"features">>, EnterpriseDefaults))
        ),
        ?assertEqual(
            [<<"channel">>, <<"channel_discover">>, <<"channel_invitation">>, <<"channel_order">>],
            maps:get(<<"feature_keys">>, ChannelPlugin)
        ),
        ?assert(lists:member(<<"core">>, maps:get(<<"standalone">>, Features))),
        ?assert(lists:member(<<"e2ee">>, maps:get(<<"standalone">>, Features))),
        ?assert(lists:member(<<"channel">>, maps:get(<<"plugin_managed">>, Features))),
        ?assertEqual([<<"channel">>], maps:get(<<"channel_discover">>, FeatureDependencies)),
        ?assertEqual(<<"boolean">>, maps:get(<<"type">>, maps:get(<<"core">>, FeatureCatalog))),
        ?assertEqual(
            #{
                <<"type">> => <<"boolean">>,
                <<"managed_by">> => <<"channel">>,
                <<"dependencies">> => [<<"channel">>]
            },
            maps:get(<<"channel_order">>, FeatureCatalog)
        ),
        ?assertEqual(
            #{
                <<"type">> => <<"boolean">>,
                <<"managed_by">> => <<"group_collab">>
            },
            maps:get(<<"group_vote">>, FeatureCatalog)
        ),
        ?assertEqual(
            false,
            maps:get(
                <<"message_search">>,
                maps:get(<<"secure_e2ee">>, maps:get(<<"storage_mode">>, CapabilityConstraints))
            )
        ),
        ?assertEqual(
            <<"metadata">>,
            maps:get(
                <<"audit_mode">>,
                maps:get(<<"required">>, maps:get(<<"e2ee_mode">>, CapabilityConstraints))
            )
        ),
        ?assertEqual(false, maps:is_key(<<"enabled">>, ChannelPlugin)),
        ?assertEqual(
            [<<"profile">>, <<"capabilities">>, <<"plugins">>, <<"features">>],
            maps:get(<<"sections">>, EditorOrder)
        ),
        ?assertEqual(
            [<<"standard">>, <<"audited">>, <<"overseas_baseline">>, <<"phase1_delivery">>],
            maps:get(<<"profiles">>, EditorOrder)
        ),
        ?assertEqual(
            [
                <<"storage_mode">>,
                <<"e2ee_mode">>,
                <<"message_search">>,
                <<"message_export">>,
                <<"audit_mode">>,
                <<"retention_policy">>
            ],
            maps:get(<<"capabilities">>, EditorOrder)
        ),
        ?assertEqual(
            [
                <<"core">>,
                <<"e2ee">>,
                <<"e2ee_collect">>,
                <<"channel">>,
                <<"location">>,
                <<"moment">>,
                <<"channel_discover">>,
                <<"channel_invitation">>,
                <<"channel_order">>,
                <<"group_vote">>,
                <<"group_schedule">>,
                <<"group_task">>,
                %% 平台内建（非插件）特性：来源 = src/lib/imboy_feature.erl 的
                %% Builtin 列表。此断言是**字面量契约**，不派生自实现
                %% （否则测试会用被测实现证明自己）。后续每新增一个内建键，
                %% 必须在此显式追加 —— 这正是这条契约要拦住的事。
                <<"bot_webhook">>,
                <<"appeal">>,
                <<"enterprise_business">>,
                <<"customer_service">>,
                %% GZAPP-02/G6：project 为 Builtin 末位（字面量契约，
                %% 与 src/lib/imboy_feature.erl 的 Builtin 同序）
                <<"project">>,
                %% 历史二期域目录（字面量契约，与 Builtin 后的
                %% Phase2Domains 同序）；RTC 群子能力单独声明。
                <<"rtc">>,
                <<"rtc_group">>,
                <<"live_room">>,
                <<"ai_assistant">>,
                <<"agent_hub">>,
                <<"mcp">>,
                <<"wallet">>
            ],
            maps:get(<<"features">>, EditorOrder)
        ),
        ?assertEqual(
            [<<"channel">>, <<"moment">>, <<"location">>, <<"group_collab">>],
            maps:get(<<"plugins">>, EditorOrder)
        ),
        ?assertEqual(true, maps:get(<<"plugins_translate_to_features">>, WriteContract)),
        ?assertEqual(true, maps:get(<<"feature_overrides_take_precedence">>, WriteContract)),
        ?assertEqual(true, maps:get(<<"null_clears_overrides">>, WriteContract)),
        ?assertEqual(
            [<<"profile">>, <<"capabilities">>, <<"plugins">>, <<"features">>],
            maps:get(<<"top_level_fields">>, RequestShape)
        ),
        ?assertEqual(
            <<"profile">>, maps:get(<<"canonical_key">>, maps:get(<<"profile">>, RequestShape))
        ),
        ?assertEqual(
            [<<"profile">>, <<"product_profile">>],
            maps:get(<<"accepted_keys">>, maps:get(<<"profile">>, RequestShape))
        ),
        ?assertEqual(true, maps:get(<<"nullable">>, maps:get(<<"profile">>, RequestShape))),
        ?assertEqual(
            [
                <<"storage_mode">>,
                <<"e2ee_mode">>,
                <<"message_search">>,
                <<"message_export">>,
                <<"audit_mode">>,
                <<"retention_policy">>
            ],
            maps:get(<<"fields">>, maps:get(<<"capabilities">>, RequestShape))
        ),
        ?assertEqual(
            [<<"boolean">>, <<"enabled_object">>],
            maps:get(<<"value_forms">>, maps:get(<<"features">>, RequestShape))
        ),
        ?assertEqual(
            true, maps:get(<<"null_clears_fields">>, maps:get(<<"features">>, RequestShape))
        ),
        ?assertEqual(
            [<<"channel">>, <<"moment">>, <<"location">>, <<"group_collab">>],
            maps:get(<<"fields">>, maps:get(<<"plugins">>, RequestShape))
        ),
        ?assertEqual(true, maps:get(<<"preview_available">>, WriteContract)),
        ?assertEqual(
            [<<"saved">>, <<"effective">>, <<"adjustments">>, <<"origins">>],
            maps:get(<<"preview_returns">>, WriteContract)
        ),
        ?assertEqual(true, maps:get(<<"bootstrap_available">>, WriteContract)),
        ?assertEqual(
            [<<"meta">>, <<"saved">>, <<"effective">>, <<"adjustments">>, <<"origins">>],
            maps:get(<<"bootstrap_returns">>, WriteContract)
        ),
        ?assertEqual(
            [<<"effective">>, <<"saved">>, <<"adjustments">>, <<"origins">>],
            maps:get(<<"save_returns">>, WriteContract)
        ),
        ?assertEqual(true, maps:get(<<"validation_error_details">>, WriteContract)),
        ?assertEqual(
            [<<"section">>, <<"field">>, <<"reason">>],
            maps:get(<<"validation_error_fields">>, WriteContract)
        ),
        ?assertEqual(
            [<<"profile">>, <<"capabilities">>, <<"plugins">>, <<"features">>],
            maps:get(<<"editable_sections">>, WriteContract)
        )
    end).

saved_view_returns_saved_overrides_and_compacts_complete_plugin_blocks_test_() ->
    ?WITH_MECKS(
        [
            {config_ds, [
                {'get', 2, fun
                    (<<"product_profile">>, _Default) ->
                        <<"enterprise">>;
                    (<<"capabilities">>, _Default) ->
                        #{
                            <<"message_export">> => false,
                            <<"audit_mode">> => <<"metadata">>
                        };
                    (<<"features">>, _Default) ->
                        #{
                            <<"channel">> => #{<<"enabled">> => true},
                            <<"channel_discover">> => #{<<"enabled">> => true},
                            <<"channel_invitation">> => #{<<"enabled">> => true},
                            <<"channel_order">> => #{<<"enabled">> => true},
                            <<"moment">> => #{<<"enabled">> => false},
                            <<"group_vote">> => #{<<"enabled">> => false},
                            <<"group_schedule">> => #{<<"enabled">> => false},
                            <<"group_task">> => #{<<"enabled">> => false}
                        };
                    (_Key, Default) ->
                        Default
                end}
            ]}
        ],
        fun() ->
            SavedView = imboy_policy:saved_view(),
            ?assertEqual(<<"audited">>, maps:get(<<"profile">>, SavedView)),
            ?assertEqual(
                #{<<"message_export">> => false, <<"audit_mode">> => <<"metadata">>},
                maps:get(<<"capabilities">>, SavedView)
            ),
            ?assertEqual(
                #{
                    <<"channel">> => true,
                    <<"moment">> => false,
                    <<"group_collab">> => false
                },
                maps:get(<<"plugins">>, SavedView)
            ),
            ?assertEqual(false, maps:is_key(<<"features">>, SavedView))
        end
    ).

saved_view_keeps_mixed_plugin_feature_overrides_under_features_test_() ->
    ?WITH_MECKS(
        [
            {config_ds, [
                {'get', 2, fun
                    (<<"product_profile">>, Default) ->
                        Default;
                    (<<"capabilities">>, Default) ->
                        Default;
                    (<<"features">>, _Default) ->
                        #{
                            <<"channel">> => #{<<"enabled">> => true},
                            <<"channel_discover">> => #{<<"enabled">> => true},
                            <<"channel_invitation">> => #{<<"enabled">> => true},
                            <<"channel_order">> => #{<<"enabled">> => false},
                            <<"location">> => #{<<"enabled">> => true}
                        };
                    (_Key, Default) ->
                        Default
                end}
            ]}
        ],
        fun() ->
            SavedView = imboy_policy:saved_view(),
            Plugins = maps:get(<<"plugins">>, SavedView),
            Features = maps:get(<<"features">>, SavedView),

            ?assertEqual(#{<<"location">> => true}, Plugins),
            ?assertEqual(false, maps:is_key(<<"channel">>, Plugins)),
            ?assertEqual(true, maps:get(<<"channel">>, Features)),
            ?assertEqual(true, maps:get(<<"channel_discover">>, Features)),
            ?assertEqual(true, maps:get(<<"channel_invitation">>, Features)),
            ?assertEqual(false, maps:get(<<"channel_order">>, Features))
        end
    ).

preview_config_returns_saved_and_effective_views_without_persisting_test_() ->
    ?WITH_MECKS(
        [
            %% 配置策略用例固定全功能编译条件；裁剪边界由 imboy_feature_tests 验证。
            {imboy_feature, [{'compiled', 1, fun(_) -> true end}]},
            {config_ds, [
                {'get', 2, fun(Key, Default) ->
                    case persistent_term:get({policy_config, Key}, undefined) of
                        undefined ->
                            Default;
                        Value ->
                            Value
                    end
                end},
                {'set', 2, fun(_Key, _Value) ->
                    erlang:error(should_not_be_called)
                end},
                {'env', 2, fun
                    (product_profile, standard) ->
                        community;
                    (capabilities, #{}) ->
                        #{message_export => true};
                    (features, undefined) ->
                        #{
                            moment => #{enabled => false},
                            location => #{enabled => true}
                        }
                end}
            ]}
        ],
        fun() ->
            persistent_term:put(
                {policy_config, <<"capabilities">>},
                #{
                    <<"message_search">> => true
                }
            ),
            persistent_term:put(
                {policy_config, <<"features">>},
                #{
                    <<"moment">> => #{<<"enabled">> => false},
                    <<"location">> => #{<<"enabled">> => true}
                }
            ),
            {ok, Preview} = preview_policy_config(#{
                <<"plugins">> => #{
                    <<"channel">> => true
                },
                <<"features">> => #{
                    <<"channel_order">> => false
                }
            }),
            Saved = maps:get(<<"saved">>, Preview),
            Effective = maps:get(<<"effective">>, Preview),
            Adjustments = maps:get(<<"adjustments">>, Preview),
            Origins = maps:get(<<"origins">>, Preview),
            SavedFeatures = maps:get(<<"features">>, Saved),
            SavedPlugins = maps:get(<<"plugins">>, Saved),

            ?assertEqual(0, meck:num_calls(config_ds, set, 2)),
            ?assertEqual(#{}, Adjustments),
            ?assertEqual(true, maps:get(<<"location">>, SavedPlugins)),
            ?assertEqual(false, maps:get(<<"moment">>, SavedPlugins)),
            ?assertEqual(false, maps:get(<<"channel_order">>, SavedFeatures)),
            ?assertEqual(true, maps:get(<<"channel">>, SavedFeatures)),
            ?assertEqual(true, maps:get(<<"channel_discover">>, SavedFeatures)),
            ?assertEqual(true, maps:get(<<"channel_invitation">>, SavedFeatures)),
            ?assertEqual(true, maps:get(<<"channel">>, maps:get(<<"features">>, Effective))),
            ?assertEqual(false, maps:get(<<"channel_order">>, maps:get(<<"features">>, Effective))),
            ?assertEqual(
                true,
                maps:get(<<"enabled">>, maps:get(<<"channel">>, maps:get(<<"plugins">>, Effective)))
            ),
            ?assertEqual(<<"default">>, maps:get(<<"profile">>, Origins)),
            ?assertEqual(
                <<"override">>,
                maps:get(<<"message_search">>, maps:get(<<"capabilities">>, Origins))
            ),
            ?assertEqual(
                <<"feature_override">>,
                maps:get(<<"channel_order">>, maps:get(<<"features">>, Origins))
            ),
            ?assertEqual(
                <<"plugin_override">>,
                maps:get(<<"moment">>, maps:get(<<"features">>, Origins))
            ),
            ?assertEqual(
                <<"override">>,
                maps:get(<<"moment">>, maps:get(<<"plugins">>, Origins))
            ),
            ?assertEqual(
                <<"feature_overrides">>,
                maps:get(<<"channel">>, maps:get(<<"plugins">>, Origins))
            )
        end
    ).

preview_config_reports_constraint_and_dependency_adjustments_test_() ->
    ?WITH_MECKS(
        [
            {config_ds, [
                {'get', 2, fun default_config_get/2},
                {'set', 2, fun(_Key, _Value) ->
                    erlang:error(should_not_be_called)
                end},
                {'env', 2, fun
                    (product_profile, standard) -> community;
                    (capabilities, #{}) -> #{};
                    (features, undefined) -> undefined
                end}
            ]}
        ],
        fun() ->
            {ok, Preview} = preview_policy_config(#{
                <<"capabilities">> => #{
                    <<"storage_mode">> => <<"secure_e2ee">>,
                    <<"message_search">> => true,
                    <<"message_export">> => true,
                    <<"audit_mode">> => <<"full">>
                },
                <<"features">> => #{
                    <<"channel">> => false,
                    <<"channel_order">> => true
                }
            }),
            Adjustments = maps:get(<<"adjustments">>, Preview),
            Origins = maps:get(<<"origins">>, Preview),
            CapabilityAdjustments = maps:get(<<"capabilities">>, Adjustments),
            FeatureAdjustments = maps:get(<<"features">>, Adjustments),

            ?assertEqual(
                #{
                    <<"saved">> => true,
                    <<"effective">> => false,
                    <<"reason">> => <<"constraint">>,
                    <<"caused_by">> => #{<<"storage_mode">> => <<"secure_e2ee">>}
                },
                maps:get(<<"message_search">>, CapabilityAdjustments)
            ),
            ?assertEqual(
                #{
                    <<"saved">> => true,
                    <<"effective">> => false,
                    <<"reason">> => <<"constraint">>,
                    <<"caused_by">> => #{<<"storage_mode">> => <<"secure_e2ee">>}
                },
                maps:get(<<"message_export">>, CapabilityAdjustments)
            ),
            ?assertEqual(
                #{
                    <<"saved">> => <<"full">>,
                    <<"effective">> => <<"metadata">>,
                    <<"reason">> => <<"constraint">>,
                    <<"caused_by">> => #{<<"storage_mode">> => <<"secure_e2ee">>}
                },
                maps:get(<<"audit_mode">>, CapabilityAdjustments)
            ),
            ?assertEqual(
                #{
                    <<"saved">> => true,
                    <<"effective">> => false,
                    <<"reason">> => <<"dependency">>,
                    <<"depends_on">> => [<<"channel">>]
                },
                maps:get(<<"channel_order">>, FeatureAdjustments)
            ),
            ?assertEqual(
                false,
                maps:get(
                    <<"message_search">>,
                    maps:get(<<"capabilities">>, maps:get(<<"effective">>, Preview))
                )
            ),
            ?assertEqual(
                false,
                maps:get(
                    <<"channel_order">>,
                    maps:get(<<"features">>, maps:get(<<"effective">>, Preview))
                )
            ),
            ?assertEqual(<<"default">>, maps:get(<<"profile">>, Origins)),
            ?assertEqual(
                <<"override">>,
                maps:get(<<"storage_mode">>, maps:get(<<"capabilities">>, Origins))
            ),
            ?assertEqual(
                <<"feature_override">>,
                maps:get(<<"channel">>, maps:get(<<"features">>, Origins))
            ),
            ?assertEqual(
                <<"feature_overrides">>,
                maps:get(<<"channel">>, maps:get(<<"plugins">>, Origins))
            )
        end
    ).

preview_config_returns_plugin_adjustments_when_manifest_dependency_blocks_plugin_test_() ->
    Registry = plugin_registry_dependency_fixture(),
    ?WITH_MECKS(
        [
            {config_ds, [
                {'get', 2, fun default_config_get/2},
                {'set', 2, fun(_Key, _Value) ->
                    erlang:error(should_not_be_called)
                end},
                {'env', 2, fun
                    (product_profile, standard) -> community;
                    (capabilities, #{}) -> #{};
                    (features, undefined) -> undefined
                end}
            ]},
            {imboy_plugin_registry, [
                {'manifests', 0, fun() -> Registry end},
                {'manifest', 1, fun(Name) -> plugin_registry_lookup(Registry, Name) end},
                {'plugin_names', 0, fun() -> maps:keys(Registry) end}
            ]}
        ],
        fun() ->
            {ok, Preview} = preview_policy_config(#{
                <<"plugins">> => #{
                    <<"moment">> => true,
                    %% 默认启用所有功能后 channel 默认开启，须显式关闭才能复现
                    %% "moment 依赖 channel、channel 未启用→moment 被阻断" 的场景
                    <<"channel">> => false
                }
            }),
            Adjustments = maps:get(<<"adjustments">>, Preview),
            Effective = maps:get(<<"effective">>, Preview),

            ?assertEqual(
                #{
                    <<"plugins">> => #{
                        <<"moment">> => #{
                            <<"saved">> => true,
                            <<"effective">> => false,
                            <<"reason">> => <<"dependency">>,
                            <<"depends_on_plugins">> => [<<"channel">>]
                        }
                    }
                },
                Adjustments
            ),
            ?assertEqual(false, maps:get(<<"moment">>, maps:get(<<"features">>, Effective))),
            ?assertEqual(
                false,
                maps:get(<<"enabled">>, maps:get(<<"moment">>, maps:get(<<"plugins">>, Effective)))
            )
        end
    ).

preview_config_rejects_empty_payload_without_editable_fields_test_() ->
    ?TEST_SIMPLE(fun() ->
        ?assertEqual(
            {error, <<"policy payload missing editable fields">>, #{
                <<"reason">> => <<"missing_editable_fields">>
            }},
            preview_policy_config(#{})
        )
    end).

preview_config_rejects_non_object_payload_test_() ->
    ?TEST_SIMPLE(fun() ->
        ?assertEqual(
            {error, <<"policy payload must be an object">>, #{
                <<"reason">> => <<"invalid_payload_type">>
            }},
            preview_policy_config(<<"invalid">>)
        )
    end).

preview_config_allows_clearing_overrides_with_null_without_persisting_test_() ->
    ?WITH_MECKS(
        [
            {config_ds, [
                {'get', 2, fun(Key, Default) ->
                    case persistent_term:get({policy_config, Key}, undefined) of
                        undefined ->
                            Default;
                        Value ->
                            Value
                    end
                end},
                {'set', 2, fun(_Key, _Value) ->
                    erlang:error(should_not_be_called)
                end},
                {'env', 2, fun
                    (product_profile, standard) -> enterprise;
                    (capabilities, #{}) -> #{message_export => true};
                    (features, undefined) -> undefined
                end}
            ]}
        ],
        fun() ->
            persistent_term:put({policy_config, <<"product_profile">>}, <<"community">>),
            persistent_term:put(
                {policy_config, <<"capabilities">>},
                #{
                    <<"message_export">> => false
                }
            ),
            persistent_term:put(
                {policy_config, <<"features">>},
                #{
                    <<"moment">> => #{<<"enabled">> => false}
                }
            ),
            {ok, Preview} = preview_policy_config(#{
                <<"profile">> => null,
                <<"capabilities">> => #{<<"message_export">> => null},
                <<"plugins">> => #{<<"moment">> => null}
            }),
            Saved = maps:get(<<"saved">>, Preview),
            Effective = maps:get(<<"effective">>, Preview),
            Origins = maps:get(<<"origins">>, Preview),

            ?assertEqual(0, meck:num_calls(config_ds, set, 2)),
            ?assertEqual(#{}, Saved),
            ?assertEqual(<<"audited">>, maps:get(<<"profile">>, Effective)),
            ?assertEqual(
                true, maps:get(<<"message_export">>, maps:get(<<"capabilities">>, Effective))
            ),
            ?assertEqual(
                %% 清除 moment override 后回落默认（默认启用所有功能），
                %% 且无 channel override→依赖满足→moment 生效为 true
                true,
                maps:get(<<"enabled">>, maps:get(<<"moment">>, maps:get(<<"plugins">>, Effective)))
            ),
            ?assertEqual(<<"default">>, maps:get(<<"profile">>, Origins)),
            ?assertEqual(
                <<"default">>,
                maps:get(<<"message_export">>, maps:get(<<"capabilities">>, Origins))
            ),
            ?assertEqual(
                <<"default">>,
                maps:get(<<"moment">>, maps:get(<<"plugins">>, Origins))
            )
        end
    ).

effective_policy_prefers_runtime_config_over_sys_config_test_() ->
    ?WITH_MECKS(
        [
            {config_ds, [
                {'get', 2, fun
                    (<<"product_profile">>, _Default) ->
                        <<"enterprise">>;
                    (<<"capabilities">>, _Default) ->
                        #{
                            <<"message_export">> => false,
                            <<"audit_mode">> => <<"full">>
                        };
                    (<<"features">>, _Default) ->
                        #{
                            <<"channel">> => #{<<"enabled">> => false},
                            <<"moment">> => #{<<"enabled">> => true}
                        }
                end},
                {'env', 2, fun
                    (product_profile, standard) ->
                        community;
                    (capabilities, #{}) ->
                        #{message_export => true, audit_mode => metadata};
                    (features, undefined) ->
                        #{
                            channel => #{enabled => true},
                            channel_invitation => #{enabled => true},
                            moment => #{enabled => false}
                        }
                end}
            ]}
        ],
        fun() ->
            Policy = imboy_policy:effective(),
            ?assertEqual(audited, maps:get(profile, Policy)),
            ?assertEqual(false, maps:get(message_export, maps:get(capabilities, Policy))),
            ?assertEqual(full, maps:get(audit_mode, maps:get(capabilities, Policy))),
            ?assertEqual(false, maps:get(channel, maps:get(features, Policy))),
            ?assertEqual(false, maps:get(channel_invitation, maps:get(features, Policy))),
            ?assertEqual(true, maps:get(moment, maps:get(features, Policy))),
            ?assertEqual(false, maps:get(enabled, maps:get(channel, maps:get(plugins, Policy)))),
            ?assertEqual(true, maps:get(enabled, maps:get(moment, maps:get(plugins, Policy))))
        end
    ).

save_config_persists_profile_capabilities_and_plugin_translated_features_test_() ->
    ?WITH_MECKS(
        [
            {config_ds, [
                {'get', 2, fun(Key, Default) ->
                    case persistent_term:get({policy_config, Key}, undefined) of
                        undefined ->
                            Default;
                        Value ->
                            Value
                    end
                end},
                {'set', 2, fun(Key, Value) ->
                    persistent_term:put({policy_config, Key}, Value),
                    ok
                end},
                {'env', 2, fun
                    (product_profile, standard) -> community;
                    (capabilities, #{}) -> #{};
                    (features, undefined) -> undefined
                end}
            ]}
        ],
        fun() ->
            persistent_term:erase({policy_config, <<"product_profile">>}),
            persistent_term:erase({policy_config, <<"capabilities">>}),
            persistent_term:erase({policy_config, <<"features">>}),
            {ok, PolicyView} = save_policy_config(#{
                <<"profile">> => <<"audited">>,
                <<"capabilities">> => #{
                    <<"message_export">> => false,
                    <<"audit_mode">> => <<"metadata">>
                },
                <<"features">> => #{
                    <<"moment">> => true
                },
                <<"plugins">> => #{
                    <<"channel">> => #{<<"enabled">> => true},
                    <<"group_collab">> => false
                }
            }),
            SavedView = maps:get(<<"saved">>, PolicyView),
            Adjustments = maps:get(<<"adjustments">>, PolicyView),
            Origins = maps:get(<<"origins">>, PolicyView),
            ?assertEqual(3, meck:num_calls(config_ds, set, 2)),
            ?assert(meck:called(config_ds, set, [<<"product_profile">>, <<"enterprise">>])),
            ?assertEqual(<<"audited">>, maps:get(<<"profile">>, PolicyView)),
            ?assertEqual(
                <<"metadata">>, maps:get(<<"audit_mode">>, maps:get(<<"capabilities">>, PolicyView))
            ),
            ?assertEqual(true, maps:get(<<"channel">>, maps:get(<<"features">>, PolicyView))),
            ?assertEqual(false, maps:get(<<"group_vote">>, maps:get(<<"features">>, PolicyView))),
            ?assertEqual(
                #{
                    <<"profile">> => <<"audited">>,
                    <<"capabilities">> => #{
                        <<"message_export">> => false,
                        <<"audit_mode">> => <<"metadata">>
                    },
                    <<"plugins">> => #{
                        <<"channel">> => true,
                        <<"group_collab">> => false,
                        <<"moment">> => true
                    }
                },
                SavedView
            ),
            ?assertEqual(#{}, Adjustments),
            ?assertEqual(<<"override">>, maps:get(<<"profile">>, Origins)),
            ?assertEqual(
                <<"override">>,
                maps:get(<<"message_export">>, maps:get(<<"capabilities">>, Origins))
            ),
            ?assertEqual(
                <<"plugin_override">>,
                maps:get(<<"channel">>, maps:get(<<"features">>, Origins))
            ),
            ?assertEqual(
                <<"plugin_override">>,
                maps:get(<<"group_vote">>, maps:get(<<"features">>, Origins))
            ),
            ?assertEqual(
                <<"override">>,
                maps:get(<<"moment">>, maps:get(<<"plugins">>, Origins))
            ),
            ?assertEqual(
                true,
                maps:get(
                    <<"enabled">>, maps:get(<<"channel">>, maps:get(<<"plugins">>, PolicyView))
                )
            ),
            ?assertEqual(
                false,
                maps:get(
                    <<"enabled">>, maps:get(<<"group_collab">>, maps:get(<<"plugins">>, PolicyView))
                )
            )
        end
    ).

save_config_rejects_empty_payload_without_editable_fields_test_() ->
    ?TEST_SIMPLE(fun() ->
        ?assertEqual(
            {error, <<"policy payload missing editable fields">>, #{
                <<"reason">> => <<"missing_editable_fields">>
            }},
            save_policy_config(#{})
        )
    end).

save_config_rejects_non_object_payload_test_() ->
    ?TEST_SIMPLE(fun() ->
        ?assertEqual(
            {error, <<"policy payload must be an object">>, #{
                <<"reason">> => <<"invalid_payload_type">>
            }},
            save_policy_config(<<"invalid">>)
        )
    end).

save_config_rejects_invalid_profile_test_() ->
    ?WITH_MECKS(
        [
            {config_ds, [
                {'set', 2, fun(_Key, _Value) -> erlang:error(should_not_be_called) end}
            ]}
        ],
        fun() ->
            ?assertEqual(
                {error, <<"invalid profile value">>, #{
                    <<"section">> => <<"profile">>,
                    <<"field">> => <<"profile">>,
                    <<"reason">> => <<"invalid_profile">>
                }},
                save_policy_config(#{<<"profile">> => <<"invalid">>})
            ),
            ?assertEqual(0, meck:num_calls(config_ds, set, 2))
        end
    ).

save_config_explicit_feature_override_beats_plugin_translation_test_() ->
    ?WITH_MECKS(
        [
            %% 配置策略用例固定全功能编译条件；裁剪边界由 imboy_feature_tests 验证。
            {imboy_feature, [{'compiled', 1, fun(_) -> true end}]},
            {config_ds, [
                {'get', 2, fun(Key, Default) ->
                    case persistent_term:get({policy_config, Key}, undefined) of
                        undefined ->
                            Default;
                        Value ->
                            Value
                    end
                end},
                {'set', 2, fun(Key, Value) ->
                    persistent_term:put({policy_config, Key}, Value),
                    ok
                end},
                {'env', 2, fun
                    (product_profile, standard) -> community;
                    (capabilities, #{}) -> #{};
                    (features, undefined) -> undefined
                end}
            ]}
        ],
        fun() ->
            persistent_term:erase({policy_config, <<"product_profile">>}),
            persistent_term:erase({policy_config, <<"capabilities">>}),
            persistent_term:erase({policy_config, <<"features">>}),
            {ok, PolicyView} = save_policy_config(#{
                <<"plugins">> => #{
                    <<"channel">> => true
                },
                <<"features">> => #{
                    <<"channel_order">> => false
                }
            }),
            SavedView = maps:get(<<"saved">>, PolicyView),
            Adjustments = maps:get(<<"adjustments">>, PolicyView),
            Origins = maps:get(<<"origins">>, PolicyView),
            AfterSaveView = imboy_policy:effective_view(),
            ?assertEqual(1, meck:num_calls(config_ds, set, 2)),
            ?assertEqual(
                #{
                    <<"features">> => #{
                        <<"channel">> => true,
                        <<"channel_discover">> => true,
                        <<"channel_invitation">> => true,
                        <<"channel_order">> => false
                    }
                },
                SavedView
            ),
            ?assertEqual(
                #{},
                Adjustments
            ),
            ?assertEqual(
                false,
                maps:get(<<"channel_order">>, maps:get(<<"features">>, AfterSaveView))
            ),
            ?assertEqual(
                true,
                maps:get(<<"channel">>, maps:get(<<"features">>, AfterSaveView))
            ),
            ?assertEqual(
                <<"feature_override">>,
                maps:get(<<"channel_order">>, maps:get(<<"features">>, Origins))
            ),
            ?assertEqual(
                <<"feature_overrides">>,
                maps:get(<<"channel">>, maps:get(<<"plugins">>, Origins))
            )
        end
    ).

save_config_merges_partial_updates_with_existing_runtime_overrides_test_() ->
    ?WITH_MECKS(
        [
            {config_ds, [
                {'get', 2, fun(Key, Default) ->
                    case persistent_term:get({policy_config, Key}, undefined) of
                        undefined ->
                            Default;
                        Value ->
                            Value
                    end
                end},
                {'set', 2, fun(Key, Value) ->
                    persistent_term:put({policy_config, Key}, Value),
                    ok
                end},
                {'env', 2, fun
                    (product_profile, standard) -> community;
                    (capabilities, #{}) -> #{};
                    (features, undefined) -> undefined
                end}
            ]}
        ],
        fun() ->
            persistent_term:put(
                {policy_config, <<"capabilities">>},
                #{
                    <<"message_search">> => true,
                    <<"audit_mode">> => <<"metadata">>
                }
            ),
            persistent_term:put(
                {policy_config, <<"features">>},
                #{
                    <<"moment">> => #{<<"enabled">> => true},
                    <<"location">> => #{<<"enabled">> => false}
                }
            ),
            {ok, PolicyView} = save_policy_config(#{
                <<"capabilities">> => #{
                    <<"message_export">> => false
                },
                <<"plugins">> => #{
                    <<"channel">> => true
                },
                <<"features">> => #{
                    <<"channel_order">> => false
                }
            }),
            ?assertEqual(2, meck:num_calls(config_ds, set, 2)),
            ?assertEqual(
                #{
                    <<"message_search">> => true,
                    <<"audit_mode">> => <<"metadata">>,
                    <<"message_export">> => false
                },
                persistent_term:get({policy_config, <<"capabilities">>})
            ),
            ?assertEqual(
                #{
                    <<"moment">> => #{<<"enabled">> => true},
                    <<"location">> => #{<<"enabled">> => false},
                    <<"channel">> => #{<<"enabled">> => true},
                    <<"channel_discover">> => #{<<"enabled">> => true},
                    <<"channel_invitation">> => #{<<"enabled">> => true},
                    <<"channel_order">> => #{<<"enabled">> => false}
                },
                persistent_term:get({policy_config, <<"features">>})
            ),
            ?assertEqual(
                false,
                maps:get(<<"message_export">>, maps:get(<<"capabilities">>, PolicyView))
            ),
            ?assertEqual(
                true,
                maps:get(<<"message_search">>, maps:get(<<"capabilities">>, PolicyView))
            ),
            ?assertEqual(
                true,
                maps:get(<<"moment">>, maps:get(<<"features">>, PolicyView))
            ),
            ?assertEqual(
                false,
                maps:get(<<"location">>, maps:get(<<"features">>, PolicyView))
            ),
            ?assertEqual(
                false,
                maps:get(<<"channel_order">>, maps:get(<<"features">>, PolicyView))
            )
        end
    ).

save_config_allows_clearing_profile_override_with_null_test_() ->
    ?WITH_MECKS(
        [
            {config_ds, [
                {'get', 2, fun(Key, Default) ->
                    case persistent_term:get({policy_config, Key}, undefined) of
                        undefined ->
                            Default;
                        Value ->
                            Value
                    end
                end},
                {'set', 2, fun(Key, Value) ->
                    persistent_term:put({policy_config, Key}, Value),
                    ok
                end},
                {'env', 2, fun
                    (product_profile, standard) -> enterprise;
                    (capabilities, #{}) -> #{};
                    (features, undefined) -> undefined
                end}
            ]}
        ],
        fun() ->
            persistent_term:erase({policy_config, <<"capabilities">>}),
            persistent_term:erase({policy_config, <<"features">>}),
            persistent_term:put({policy_config, <<"product_profile">>}, <<"community">>),
            {ok, PolicyView} = save_policy_config(#{<<"profile">> => null}),

            ?assertEqual(1, meck:num_calls(config_ds, set, 2)),
            ?assertEqual(null, persistent_term:get({policy_config, <<"product_profile">>})),
            ?assertEqual(<<"audited">>, maps:get(<<"profile">>, PolicyView)),
            ?assertEqual(#{}, maps:get(<<"saved">>, PolicyView)),
            ?assertEqual(#{}, maps:get(<<"adjustments">>, PolicyView)),
            ?assertEqual(
                <<"default">>, maps:get(<<"profile">>, maps:get(<<"origins">>, PolicyView))
            ),
            ?assertEqual(false, maps:is_key(<<"profile">>, imboy_policy:saved_view()))
        end
    ).

save_config_returns_capability_adjustments_when_constraints_apply_test_() ->
    ?WITH_MECKS(
        [
            {config_ds, [
                {'get', 2, fun(Key, Default) ->
                    case persistent_term:get({policy_config, Key}, undefined) of
                        undefined ->
                            Default;
                        Value ->
                            Value
                    end
                end},
                {'set', 2, fun(Key, Value) ->
                    persistent_term:put({policy_config, Key}, Value),
                    ok
                end},
                {'env', 2, fun
                    (product_profile, standard) -> community;
                    (capabilities, #{}) -> #{};
                    (features, undefined) -> undefined
                end}
            ]}
        ],
        fun() ->
            persistent_term:erase({policy_config, <<"product_profile">>}),
            persistent_term:erase({policy_config, <<"capabilities">>}),
            persistent_term:erase({policy_config, <<"features">>}),
            {ok, PolicyView} = save_policy_config(#{
                <<"capabilities">> => #{
                    <<"storage_mode">> => <<"secure_e2ee">>,
                    <<"message_search">> => true,
                    <<"message_export">> => true,
                    <<"audit_mode">> => <<"full">>
                }
            }),
            ?assertEqual(
                #{
                    <<"capabilities">> => #{
                        <<"message_search">> => #{
                            <<"saved">> => true,
                            <<"effective">> => false,
                            <<"reason">> => <<"constraint">>,
                            <<"caused_by">> => #{<<"storage_mode">> => <<"secure_e2ee">>}
                        },
                        <<"message_export">> => #{
                            <<"saved">> => true,
                            <<"effective">> => false,
                            <<"reason">> => <<"constraint">>,
                            <<"caused_by">> => #{<<"storage_mode">> => <<"secure_e2ee">>}
                        },
                        <<"audit_mode">> => #{
                            <<"saved">> => <<"full">>,
                            <<"effective">> => <<"metadata">>,
                            <<"reason">> => <<"constraint">>,
                            <<"caused_by">> => #{<<"storage_mode">> => <<"secure_e2ee">>}
                        }
                    }
                },
                maps:get(<<"adjustments">>, PolicyView)
            )
        end
    ).

save_config_returns_feature_dependency_adjustments_when_saved_override_is_incompatible_test_() ->
    ?WITH_MECKS(
        [
            {config_ds, [
                {'get', 2, fun(Key, Default) ->
                    case persistent_term:get({policy_config, Key}, undefined) of
                        undefined ->
                            Default;
                        Value ->
                            Value
                    end
                end},
                {'set', 2, fun(Key, Value) ->
                    persistent_term:put({policy_config, Key}, Value),
                    ok
                end},
                {'env', 2, fun
                    (product_profile, standard) -> community;
                    (capabilities, #{}) -> #{};
                    (features, undefined) -> undefined
                end}
            ]}
        ],
        fun() ->
            persistent_term:erase({policy_config, <<"product_profile">>}),
            persistent_term:erase({policy_config, <<"capabilities">>}),
            persistent_term:erase({policy_config, <<"features">>}),
            {ok, PolicyView} = save_policy_config(#{
                <<"features">> => #{
                    <<"channel">> => false,
                    <<"channel_order">> => true
                }
            }),
            ?assertEqual(
                #{
                    <<"features">> => #{
                        <<"channel_order">> => #{
                            <<"saved">> => true,
                            <<"effective">> => false,
                            <<"reason">> => <<"dependency">>,
                            <<"depends_on">> => [<<"channel">>]
                        }
                    }
                },
                maps:get(<<"adjustments">>, PolicyView)
            )
        end
    ).

save_config_returns_feature_capability_adjustments_when_manifest_requirement_blocks_plugin_test_() ->
    Registry = plugin_registry_capability_fixture(),
    ?WITH_MECKS(
        [
            {config_ds, [
                {'get', 2, fun(Key, Default) ->
                    case persistent_term:get({policy_config, Key}, undefined) of
                        undefined ->
                            Default;
                        Value ->
                            Value
                    end
                end},
                {'set', 2, fun(Key, Value) ->
                    persistent_term:put({policy_config, Key}, Value),
                    ok
                end},
                {'env', 2, fun
                    (product_profile, standard) -> community;
                    (capabilities, #{}) -> #{};
                    (features, undefined) -> undefined
                end}
            ]},
            {imboy_plugin_registry, [
                {'manifests', 0, fun() -> Registry end},
                {'manifest', 1, fun(Name) -> plugin_registry_lookup(Registry, Name) end},
                {'plugin_names', 0, fun() -> maps:keys(Registry) end}
            ]}
        ],
        fun() ->
            persistent_term:erase({policy_config, <<"product_profile">>}),
            persistent_term:erase({policy_config, <<"capabilities">>}),
            persistent_term:erase({policy_config, <<"features">>}),
            {ok, PolicyView} = save_policy_config(#{
                <<"features">> => #{
                    <<"channel">> => true
                }
            }),
            Adjustments = maps:get(<<"adjustments">>, PolicyView),

            ?assertEqual(
                #{
                    <<"features">> => #{
                        <<"channel">> => #{
                            <<"reason">> => <<"capability_constraint">>,
                            <<"saved">> => true,
                            <<"effective">> => false,
                            <<"requires_capabilities">> => #{
                                <<"message_search">> => true
                            }
                        }
                    }
                },
                Adjustments
            ),
            ?assertEqual(false, maps:get(<<"channel">>, maps:get(<<"features">>, PolicyView))),
            ?assertEqual(
                false,
                maps:get(
                    <<"enabled">>, maps:get(<<"channel">>, maps:get(<<"plugins">>, PolicyView))
                )
            )
        end
    ).

save_config_allows_clearing_capability_override_with_null_test_() ->
    ?WITH_MECKS(
        [
            {config_ds, [
                {'get', 2, fun(Key, Default) ->
                    case persistent_term:get({policy_config, Key}, undefined) of
                        undefined ->
                            Default;
                        Value ->
                            Value
                    end
                end},
                {'set', 2, fun(Key, Value) ->
                    persistent_term:put({policy_config, Key}, Value),
                    ok
                end},
                {'env', 2, fun
                    (product_profile, standard) -> enterprise;
                    (capabilities, #{}) -> #{};
                    (features, undefined) -> undefined
                end}
            ]}
        ],
        fun() ->
            persistent_term:put(
                {policy_config, <<"capabilities">>},
                #{
                    <<"message_export">> => false,
                    <<"audit_mode">> => <<"metadata">>
                }
            ),
            {ok, PolicyView} = save_policy_config(#{
                <<"capabilities">> => #{
                    <<"message_export">> => null
                }
            }),

            ?assertEqual(
                #{<<"audit_mode">> => <<"metadata">>},
                persistent_term:get({policy_config, <<"capabilities">>})
            ),
            ?assertEqual(
                true,
                maps:get(<<"message_export">>, maps:get(<<"capabilities">>, PolicyView))
            ),
            ?assertEqual(
                #{<<"audit_mode">> => <<"metadata">>},
                maps:get(<<"capabilities">>, imboy_policy:saved_view())
            )
        end
    ).

save_config_allows_clearing_plugin_override_with_null_test_() ->
    ?WITH_MECKS(
        [
            {config_ds, [
                {'get', 2, fun(Key, Default) ->
                    case persistent_term:get({policy_config, Key}, undefined) of
                        undefined ->
                            Default;
                        Value ->
                            Value
                    end
                end},
                {'set', 2, fun(Key, Value) ->
                    persistent_term:put({policy_config, Key}, Value),
                    ok
                end},
                {'env', 2, fun
                    (product_profile, standard) -> community;
                    (capabilities, #{}) -> #{};
                    (features, undefined) -> undefined
                end}
            ]}
        ],
        fun() ->
            persistent_term:put(
                {policy_config, <<"features">>},
                #{
                    <<"channel">> => #{<<"enabled">> => true},
                    <<"channel_discover">> => #{<<"enabled">> => true},
                    <<"channel_invitation">> => #{<<"enabled">> => true},
                    <<"channel_order">> => #{<<"enabled">> => true},
                    <<"moment">> => #{<<"enabled">> => true}
                }
            ),
            {ok, PolicyView} = save_policy_config(#{
                <<"plugins">> => #{
                    <<"channel">> => null
                }
            }),

            ?assertEqual(
                #{
                    <<"moment">> => #{<<"enabled">> => true}
                },
                persistent_term:get({policy_config, <<"features">>})
            ),
            ?assertEqual(
                %% 清除 channel 插件 override 后回落默认（默认启用所有功能）→ true
                true,
                maps:get(<<"channel">>, maps:get(<<"features">>, PolicyView))
            ),
            ?assertEqual(
                true,
                maps:get(<<"moment">>, maps:get(<<"features">>, PolicyView))
            ),
            ?assertEqual(
                #{<<"moment">> => true},
                maps:get(<<"plugins">>, imboy_policy:saved_view())
            )
        end
    ).

save_config_clearing_plugin_null_preserves_mixed_feature_overrides_test_() ->
    ?WITH_MECKS(
        [
            {config_ds, [
                {'get', 2, fun(Key, Default) ->
                    case persistent_term:get({policy_config, Key}, undefined) of
                        undefined ->
                            Default;
                        Value ->
                            Value
                    end
                end},
                {'set', 2, fun(Key, Value) ->
                    persistent_term:put({policy_config, Key}, Value),
                    ok
                end},
                {'env', 2, fun
                    (product_profile, standard) -> community;
                    (capabilities, #{}) -> #{};
                    (features, undefined) -> undefined
                end}
            ]}
        ],
        fun() ->
            ExistingFeatureConfig = #{
                <<"channel">> => #{<<"enabled">> => true},
                <<"channel_discover">> => #{<<"enabled">> => true},
                <<"channel_invitation">> => #{<<"enabled">> => true},
                <<"channel_order">> => #{<<"enabled">> => false},
                <<"moment">> => #{<<"enabled">> => true}
            },
            persistent_term:put({policy_config, <<"features">>}, ExistingFeatureConfig),
            {ok, PolicyView} = save_policy_config(#{
                <<"plugins">> => #{
                    <<"channel">> => null
                }
            }),

            ?assertEqual(
                ExistingFeatureConfig, persistent_term:get({policy_config, <<"features">>})
            ),
            ?assertEqual(
                #{<<"moment">> => true},
                maps:get(<<"plugins">>, maps:get(<<"saved">>, PolicyView))
            ),
            ?assertEqual(
                #{
                    <<"channel">> => true,
                    <<"channel_discover">> => true,
                    <<"channel_invitation">> => true,
                    <<"channel_order">> => false
                },
                maps:get(<<"features">>, maps:get(<<"saved">>, PolicyView))
            ),
            ?assertEqual(
                false,
                maps:get(<<"channel_order">>, maps:get(<<"features">>, PolicyView))
            ),
            ?assertEqual(
                true,
                maps:get(
                    <<"enabled">>, maps:get(<<"channel">>, maps:get(<<"plugins">>, PolicyView))
                )
            )
        end
    ).

save_config_rejects_invalid_capability_enum_input_test_() ->
    ?WITH_MECKS(
        [
            {config_ds, [
                {'set', 2, fun(_Key, _Value) -> erlang:error(should_not_be_called) end}
            ]}
        ],
        fun() ->
            ?assertEqual(
                {error, <<"invalid storage_mode value">>, #{
                    <<"section">> => <<"capabilities">>,
                    <<"field">> => <<"storage_mode">>,
                    <<"reason">> => <<"invalid_enum">>
                }},
                save_policy_config(#{
                    <<"capabilities">> => #{
                        <<"storage_mode">> => <<"invalid_mode">>
                    }
                })
            ),
            ?assertEqual(0, meck:num_calls(config_ds, set, 2))
        end
    ).

save_config_rejects_invalid_feature_boolean_input_test_() ->
    ?WITH_MECKS(
        [
            {config_ds, [
                {'set', 2, fun(_Key, _Value) -> erlang:error(should_not_be_called) end}
            ]}
        ],
        fun() ->
            ?assertEqual(
                {error, <<"invalid features payload">>, #{
                    <<"section">> => <<"features">>,
                    <<"field">> => <<"channel">>,
                    <<"reason">> => <<"invalid_boolean">>
                }},
                save_policy_config(#{
                    <<"features">> => #{
                        <<"channel">> => #{<<"enabled">> => <<"maybe">>}
                    }
                })
            ),
            ?assertEqual(0, meck:num_calls(config_ds, set, 2))
        end
    ).

save_config_rejects_invalid_plugin_boolean_input_test_() ->
    ?WITH_MECKS(
        [
            {config_ds, [
                {'set', 2, fun(_Key, _Value) -> erlang:error(should_not_be_called) end}
            ]}
        ],
        fun() ->
            ?assertEqual(
                {error, <<"invalid plugins payload">>, #{
                    <<"section">> => <<"plugins">>,
                    <<"field">> => <<"channel">>,
                    <<"reason">> => <<"invalid_boolean">>
                }},
                save_policy_config(#{
                    <<"plugins">> => #{
                        <<"channel">> => #{<<"enabled">> => <<"maybe">>}
                    }
                })
            ),
            ?assertEqual(0, meck:num_calls(config_ds, set, 2))
        end
    ).

message_encryption_required_when_storage_mode_secure_e2ee_test_() ->
    ?WITH_MECKS(
        [
            {config_ds, [
                {'get', 2, fun default_config_get/2},
                {'env', 2, fun
                    (product_profile, standard) -> community;
                    (capabilities, #{}) -> #{storage_mode => secure_e2ee}
                end}
            ]}
        ],
        fun() ->
            ?assertEqual(true, imboy_policy:message_encryption_required())
        end
    ).

message_encryption_required_when_e2ee_mode_required_test_() ->
    ?WITH_MECKS(
        [
            {config_ds, [
                {'get', 2, fun default_config_get/2},
                {'env', 2, fun
                    (product_profile, standard) -> community;
                    (capabilities, #{}) -> #{e2ee_mode => required}
                end}
            ]}
        ],
        fun() ->
            ?assertEqual(true, imboy_policy:message_encryption_required())
        end
    ).

message_encryption_not_required_for_default_archived_mode_test_() ->
    ?WITH_MECKS(
        [
            {config_ds, [
                {'get', 2, fun default_config_get/2},
                {'env', 2, fun
                    (product_profile, standard) -> community;
                    (capabilities, #{}) -> #{}
                end}
            ]}
        ],
        fun() ->
            ?assertEqual(false, imboy_policy:message_encryption_required())
        end
    ).

validate_message_write_allows_encrypted_c2c_content_test_() ->
    ?WITH_MECKS(
        [
            {config_ds, [
                {'get', 2, fun default_config_get/2},
                {'env', 2, fun
                    (product_profile, standard) -> community;
                    (capabilities, #{}) -> #{storage_mode => secure_e2ee}
                end}
            ]}
        ],
        fun() ->
            ?assertEqual(
                ok,
                imboy_policy:validate_message_write(
                    <<"C2C">>,
                    <<"e2ee">>,
                    <<>>,
                    #{<<"e2ee">> => true},
                    <<"encrypted.body">>
                )
            )
        end
    ).

validate_message_write_rejects_plaintext_c2c_content_when_encryption_required_test_() ->
    ?WITH_MECKS(
        [
            {config_ds, [
                {'get', 2, fun default_config_get/2},
                {'env', 2, fun
                    (product_profile, standard) -> community;
                    (capabilities, #{}) -> #{storage_mode => secure_e2ee}
                end}
            ]}
        ],
        fun() ->
            ?assertEqual(
                {error, <<"encrypted_message_required">>},
                imboy_policy:validate_message_write(
                    <<"C2C">>,
                    <<"text">>,
                    <<>>,
                    null,
                    #{<<"content">> => <<"hello">>}
                )
            )
        end
    ).

validate_message_write_allows_metadata_only_actions_when_encryption_required_test_() ->
    ?WITH_MECKS(
        [
            {config_ds, [
                {'get', 2, fun default_config_get/2},
                {'env', 2, fun
                    (product_profile, standard) -> community;
                    (capabilities, #{}) -> #{storage_mode => secure_e2ee}
                end}
            ]}
        ],
        fun() ->
            ?assertEqual(
                ok,
                imboy_policy:validate_message_write(
                    <<"C2C">>,
                    <<"custom">>,
                    <<"message_revoke_ack">>,
                    null,
                    #{<<"original_msg_id">> => <<"msg_1">>}
                )
            )
        end
    ).

save_policy_config(Payload) ->
    ok = ensure_policy_module_loaded(),
    ExportCandidates = [
        save_config, save_admin_config, save_policy_config, save_admin_policy_config
    ],
    case [Name || Name <- ExportCandidates, erlang:function_exported(imboy_policy, Name, 1)] of
        [Name | _] ->
            apply(imboy_policy, Name, [Payload]);
        [] ->
            erlang:error({missing_policy_save_export, ExportCandidates})
    end.

preview_policy_config(Payload) ->
    ok = ensure_policy_module_loaded(),
    ExportCandidates = [preview_admin_config, preview_config],
    case [Name || Name <- ExportCandidates, erlang:function_exported(imboy_policy, Name, 1)] of
        [Name | _] ->
            apply(imboy_policy, Name, [Payload]);
        [] ->
            erlang:error({missing_policy_preview_export, ExportCandidates})
    end.

ensure_policy_module_loaded() ->
    case code:ensure_loaded(imboy_policy) of
        {module, imboy_policy} ->
            ok;
        Error ->
            erlang:error({failed_to_load_policy_module, Error})
    end.

%% ===================================================================
%% encrypted_message_body/3 — PFv3 Olm fan-out 信封契约（2026-08-11 生产实证）
%% ===================================================================

%% Olm per-device fan-out 密文内容全在 e2ee.devices，payload 恒为空串；
%% strict 模式不得误拒（此前被判 encrypted_message_required 拒收）。
encrypted_message_body_accepts_olm_fanout_empty_payload_test() ->
    E2EE = #{
        <<"e2ee">> => true,
        <<"protocol">> => <<"olm">>,
        <<"fan_out">> => <<"per_device">>,
        <<"devices">> => #{<<"did-A">> => #{<<"ct">> => <<"abc">>}}
    },
    ?assertEqual(true, imboy_policy:encrypted_message_body(<<"text">>, E2EE, <<>>)).

encrypted_message_body_matrix_test() ->
    %% 明文（e2ee=null）必拒
    ?assertEqual(false, imboy_policy:encrypted_message_body(<<"text">>, null, <<"plain">>)),
    %% 空 e2ee map + 有 payload：拒（防空壳冒充）
    ?assertEqual(false, imboy_policy:encrypted_message_body(<<"text">>, #{}, <<"{\"x\":1}">>)),
    %% 空 devices 信封 + 空 payload：拒（无内容的空信封）
    ?assertEqual(
        false, imboy_policy:encrypted_message_body(<<"text">>, #{<<"devices">> => #{}}, <<>>)
    ),
    %% 非空 e2ee + 非空 payload：放行（Megolm/RSA 路径形态）
    ?assertEqual(
        true, imboy_policy:encrypted_message_body(<<"text">>, #{<<"e2ee">> => true}, <<"nonempty">>)
    ).

%% ===================================================================
%% E2EE 全局硬闸（storage_mode = disabled，语义 A）
%%
%% 产品语义：storage_mode=disabled 表示「本部署整体不使用 E2EE」。它是硬闸——
%% 出现该值时，一切"要求加密 / 开放密钥端点 / 群级加密"的判据都必须失效，
%% 防止"配置只写对一半"又回到"要求加密却拿不到密钥"的老死锁
%% （生产实测过：storage_mode=compliance_e2ee + e2ee_mode=disabled）。
%% ===================================================================

%% 矛盾组合：硬闸 + e2ee_mode=required 时，加密要求与密钥端点必须双双关闭
hard_off_storage_mode_dominates_e2ee_mode_test_() ->
    ?WITH_MECKS(
        [
            {config_ds, [
                {'get', 2, fun default_config_get/2},
                {'env', 2, fun
                    (product_profile, standard) -> community;
                    (capabilities, #{}) -> #{storage_mode => disabled, e2ee_mode => required};
                    (_Key, Default) -> Default
                end}
            ]}
        ],
        fun() ->
            ?assertEqual(true, imboy_policy:e2ee_disabled()),
            ?assertEqual(false, imboy_policy:message_encryption_required()),
            ?assertEqual(false, imboy_policy:e2ee_enabled())
        end
    ).

%% 对照组（防"把硬闸写成无条件关闭"）：非硬闸的加密档位维持原语义不变
hard_off_absent_keeps_encrypt_required_test_() ->
    ?WITH_MECKS(
        [
            {config_ds, [
                {'get', 2, fun default_config_get/2},
                {'env', 2, fun
                    (product_profile, standard) ->
                        community;
                    (capabilities, #{}) ->
                        #{storage_mode => compliance_e2ee, e2ee_mode => required};
                    (_Key, Default) ->
                        Default
                end}
            ]}
        ],
        fun() ->
            ?assertEqual(false, imboy_policy:e2ee_disabled()),
            ?assertEqual(true, imboy_policy:message_encryption_required()),
            ?assertEqual(true, imboy_policy:e2ee_enabled())
        end
    ).

%% 硬闸下 features.e2ee 被强制关掉：/api/v1/app/features 与 /api/v1/app/policy
%% 的 features 都读同一份结果，客户端据此隐藏 E2EE 入口（设备密钥/密钥管理/
%% 合规审计密钥）；路由级功能门也读它，故密钥端点是"端点开关 + 功能门"双层关闭。
hard_off_forces_e2ee_feature_off_in_view_test_() ->
    ?WITH_MECKS(
        [
            {config_ds, [
                {'get', 2, fun default_config_get/2},
                {'env', 2, fun
                    (product_profile, standard) -> community;
                    (capabilities, #{}) -> #{storage_mode => disabled, e2ee_mode => disabled};
                    (_Key, Default) -> Default
                end}
            ]}
        ],
        fun() ->
            Features = maps:get(<<"features">>, imboy_policy:effective_view()),
            ?assertEqual(false, maps:get(<<"e2ee">>, Features, undefined))
        end
    ).

%% 对照组：硬闸缺席时 e2ee 功能位保持预设值（true），证明上一条是硬闸生效
hard_off_absent_keeps_e2ee_feature_on_test_() ->
    ?WITH_MECKS(
        [
            %% 配置策略用例固定全功能编译条件；裁剪边界由 imboy_feature_tests 验证。
            {imboy_feature, [{'compiled', 1, fun(_) -> true end}]},
            {config_ds, [
                {'get', 2, fun default_config_get/2},
                {'env', 2, fun
                    (product_profile, standard) -> community;
                    (capabilities, #{}) -> #{storage_mode => archived, e2ee_mode => disabled};
                    (_Key, Default) -> Default
                end}
            ]}
        ],
        fun() ->
            Features = maps:get(<<"features">>, imboy_policy:effective_view()),
            ?assertEqual(true, maps:get(<<"e2ee">>, Features, undefined))
        end
    ).

%% 枚举三处必须一致接受 disabled：codec（真源）、normalize（展示/落库）、
%% 后台保存白名单。少一处就会出现"后台选不了 / 存进去被静默回退"的经典坑。
storage_mode_disabled_is_accepted_on_all_paths_test_() ->
    ?TEST_SIMPLE(fun() ->
        ?assertEqual({ok, disabled}, imboy_policy_codec:parse_storage_mode(disabled)),
        ?assertEqual({ok, disabled}, imboy_policy_codec:parse_storage_mode(<<"disabled">>)),
        ?assertEqual({ok, disabled}, imboy_policy_codec:parse_storage_mode("disabled")),
        ?assertEqual(disabled, imboy_policy_normalize:normalize_storage_mode(disabled, archived)),
        ?assertEqual(
            disabled, imboy_policy_normalize:normalize_storage_mode(<<"disabled">>, archived)
        ),
        ?assertEqual(disabled, imboy_policy_normalize:normalize_storage_mode("disabled", archived)),
        ?assertEqual(
            {ok, disabled},
            imboy_policy_normalize:normalize_capability_payload_value(storage_mode, <<"disabled">>)
        )
    end).

%% ===================================================================
%% Q02 一期交付 profile（phase1_delivery）：白名单 + 交付锁 + fail-closed
%% ===================================================================

%% AC03 服务端 oracle：远端全开/旧全开缓存（features 全 true 覆盖）不能
%% 把交付锁定的二期/排除域顶开；白名单域保持可用。
phase1_delivery_full_open_overrides_still_locked_test_() ->
    ?TEST_SIMPLE(fun() ->
        AllKeys = imboy_feature:feature_names(),
        AllTrue = maps:from_list([{K, true} || K <- AllKeys]),
        Policy = imboy_policy:effective_view_from_configs(
            phase1_delivery, #{}, AllTrue
        ),
        Features0 = maps:get(<<"features">>, Policy),
        %% public view 的 features 键为 binary。
        Features = #{binary_to_atom(K, utf8) => V || {K, V} <- maps:to_list(Features0)},

        %% 被锁域在"全开覆盖"下仍为 false。
        lists:foreach(
            fun(K) -> ?assertEqual(false, maps:get(K, Features)) end,
            [e2ee, rtc_group, live_room, bot_webhook, ai_assistant, agent_hub, mcp] ++
                [
                    wallet,
                    channel_discover,
                    channel_invitation,
                    channel_order,
                    project
                ]
        ),

        %% 一期白名单域可用。
        lists:foreach(
            fun(K) -> ?assertEqual(true, maps:get(K, Features)) end,
            [
                core,
                channel,
                appeal,
                enterprise_business,
                customer_service,
                rtc,
                moment,
                location,
                group_vote,
                group_schedule,
                group_task
            ]
        ),

        %% 交付 profile 生效（public view 的 profile 为 binary）。
        ?assertEqual(<<"phase1_delivery">>, maps:get(<<"profile">>, Policy))
    end).

%% 白名单缺省关闭：preset 未枚举的键（模拟未来新增 plugin 键）在
%% phase1_delivery 下默认 false，而不是 fail-open true。
phase1_delivery_unknown_keys_default_false_test_() ->
    ?TEST_SIMPLE(fun() ->
        %% 只覆盖一个白名单键，其余走 preset；合并结果对新键（此处用
        %% feature_names 全集模拟"键存在但配置未提"）缺省 false。
        Policy = imboy_policy:effective_view_from_configs(
            phase1_delivery, #{}, #{channel => true}
        ),
        Features0 = maps:get(<<"features">>, Policy),
        Features = #{binary_to_atom(K, utf8) => V || {K, V} <- maps:to_list(Features0)},
        ?assertEqual(true, maps:get(channel, Features)),
        ?assertEqual(true, maps:get(moment, Features)),
        ?assertEqual(true, maps:get(location, Features)),
        ?assertEqual(true, maps:get(rtc, Features)),
        ?assertEqual(false, maps:get(rtc_group, Features)),
        ?assertEqual(false, maps:get(project, Features)),
        ?assertEqual(false, maps:get(e2ee, Features))
    end).

%% 传统 profile 不受交付锁影响：全开覆盖在 community 下照常生效
%% （保持现有行为，交付锁只约束 delivery profile）。
community_full_open_overrides_respected_test_() ->
    ?TEST_SIMPLE(fun() ->
        AllKeys = imboy_feature:feature_names(),
        AllTrue = maps:from_list([{K, true} || K <- AllKeys]),
        Policy = imboy_policy:effective_view_from_configs(
            community, #{}, AllTrue
        ),
        Features0 = maps:get(<<"features">>, Policy),
        Features = #{binary_to_atom(K, utf8) => V || {K, V} <- maps:to_list(Features0)},
        ?assertEqual(true, maps:get(moment, Features)),
        ?assertEqual(true, maps:get(rtc, Features)),
        ?assertEqual(true, maps:get(mcp, Features))
    end).

phase1_delivery_rtc_explicit_off_is_respected_test_() ->
    ?TEST_SIMPLE(fun() ->
        Policy = imboy_policy:effective_view_from_configs(
            phase1_delivery, #{}, #{rtc => false, rtc_group => true}
        ),
        Features = maps:get(<<"features">>, Policy),
        ?assertEqual(false, maps:get(<<"rtc">>, Features)),
        ?assertEqual(false, maps:get(<<"rtc_group">>, Features))
    end).

rtc_group_parent_and_delivery_lock_test_() ->
    %% 模拟已编入群能力的组合包，证明拒绝来自父级/交付锁，
    %% 而不是当前一对一 manifest 恰好未编入 rtc_group。
    ?WITH_MECKS(
        [{imboy_feature, [{compiled, 1, fun(_) -> true end}]}],
        fun() ->
            GroupEnabled = imboy_policy:effective_view_from_configs(
                community, #{}, #{rtc => true, rtc_group => true}
            ),
            ParentDisabled = imboy_policy:effective_view_from_configs(
                community, #{}, #{rtc => false, rtc_group => true}
            ),
            DeliveryLocked = imboy_policy:effective_view_from_configs(
                phase1_delivery, #{}, #{rtc => true, rtc_group => true}
            ),
            ?assertEqual(true, maps:get(<<"rtc_group">>, maps:get(<<"features">>, GroupEnabled))),
            ?assertEqual(
                false, maps:get(<<"rtc_group">>, maps:get(<<"features">>, ParentDisabled))
            ),
            ?assertEqual(true, maps:get(<<"rtc">>, maps:get(<<"features">>, DeliveryLocked))),
            ?assertEqual(false, maps:get(<<"rtc_group">>, maps:get(<<"features">>, DeliveryLocked)))
        end
    ).
