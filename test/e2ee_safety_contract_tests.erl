-module(e2ee_safety_contract_tests).
%% E-01 E2EE 安全契约汇聚套件。
%% 验收条款：required 模式下明文到达 server logs / admin / push 任一面即测试失败。
%%
%% 三面分工（本套件只补此前无覆盖的缺口，其余面引用专项测试）：
%%   * 日志面（本套件核心增量）：明文哨兵 C2C/C2G 被真实 policy 门拒收后，
%%     lager 全量捕获无哨兵、staging/入队/投递零调用、S2C 错误回执不回显内容。
%%     判定链 effective_capabilities → message_encryption_required →
%%     encrypted_message_body 全程真实执行（仅桩 config_ds 部署配置边界）。
%%   * admin 面：audit 三态契约——metadata/none 置空 payload；full 返回落库
%%     payload 原样（required 下即密文），服务端不存在任何解密通道可喂给 admin。
%%   * push 面：push_notification_logic_tests 的
%%     e2ee_push_body_never_leaks_ciphertext / e2ee_v2_push_body_generic /
%%     e2ee_c2g_push_body_never_leaks 已覆盖（零知识不变量），此处不重复。
%% 已有 policy 真值表防误伤组见 msg_c2c_logic_tests / msg_c2g_logic_tests；
%% PFv3 Olm 信封形态（payload 空串 + e2ee.devices 非空）此前无真实判定覆盖，
%% 见 olm_envelope 用例。

-include_lib("eunit/include/eunit.hrl").
-include("eunit_setup.hrl").

-define(SENTINEL, <<"PLAINTEXT_SENTINEL_7f3a9c_绝密内容绝密内容"/utf8>>).
-define(CIPHERTEXT, <<"Q04xMjM0NTY3OGFiY2RlZg==.QWJjRGVmR2hpSmtMbU5vcFFyc1R1dnhZeg==">>).

%% ===================================================================
%% 桩
%% ===================================================================

%% 部署配置桩：配置读取与租约权威快照保持同档，避免借用全量 VM 的缓存。
%% 只桩 config_ds 配置边界，imboy_policy 判定链全程真实。
required_config_meck() ->
    encryption_config_meck(required).

encryption_config_meck(Mode) ->
    Capabilities = #{storage_mode => archived, e2ee_mode => Mode},
    Features = #{e2ee => true},
    {config_ds, [
        {'get', 2, fun(_Key, Default) -> Default end},
        {'env', 2, fun
            (product_profile, _) -> standard;
            (capabilities, _) -> Capabilities;
            (features, _) -> Features;
            (_Key, Default) -> Default
        end},
        {'cached_policy_values', 0, fun() ->
            {ok, #{
                <<"product_profile">> => standard,
                <<"capabilities">> => Capabilities,
                <<"features">> => Features
            }}
        end}
    ]}.

%% 不让全量 VM 的运行时覆写掩盖本用例对权威快照的断言；失败时也恢复。
without_capability_env(Fun) ->
    Saved = application:get_env(imboy, capabilities),
    ok = application:unset_env(imboy, capabilities),
    try
        Fun()
    after
        restore_capability_env(Saved)
    end.

restore_capability_env(Saved) ->
    ok =
        case Saved of
            undefined -> application:unset_env(imboy, capabilities);
            {ok, Value} -> application:set_env(imboy, capabilities, Value)
        end,
    ?assertEqual(Saved, application:get_env(imboy, capabilities)).

%% EUnit 超时可终止测试进程而跳过其 after；外层 fixture 清理再次恢复。
%% 复用 WITH_MECKS 的既有 boot/mock/cleanup，不让其它用例继承覆写。
with_capability_cleanup({setup, Setup, Cleanup, Test}) ->
    {setup,
        fun() -> {Setup(), application:get_env(imboy, capabilities)} end,
        fun({State, Saved}) ->
            try
                restore_capability_env(Saved)
            after
                Cleanup(State)
            end
        end,
        fun({State, _Saved}) -> Test(State) end}.

%% lager 捕获桩：所有级别日志收进 meck history，供全文哨兵扫描
lager_meck() ->
    {lager, [
        {'log', 3, fun(_Level, _Meta, _Msg) -> ok end}
    ]}.

%% 从 meck history 提取全部日志消息并拼成 binary
captured_log_text() ->
    Msgs = [Msg || {_P, {lager, log, [_L, _M, Msg]}, _R} <- meck:history(lager)],
    unicode:characters_to_binary(io_lib:format("~tp", [Msgs])).

%% ===================================================================
%% 用例
%% ===================================================================

%% 独立正例：只有权威快照确为 optional，旧 optional 租约才允许明文；
%% required 租约自身的声明在此部署下也不得被降级。
optional_lease_allows_plaintext_under_optional_policy_test_() ->
    with_capability_cleanup(?WITH_MECKS(
        [meck_helper:e2ee_compiled_mock(), encryption_config_meck(optional)],
        fun() ->
            without_capability_env(fun() ->
                ?assertEqual({ok, false}, imboy_policy:cached_configured_encryption_required()),
                ?assert(
                    imboy_policy:lease_allows_plaintext(
                        imboy_policy:lease_encryption_modes(standard, #{e2ee_mode => optional})
                    )
                ),
                ?assertNot(
                    imboy_policy:lease_allows_plaintext(
                        imboy_policy:lease_encryption_modes(standard, #{e2ee_mode => required})
                    )
                )
            end)
        end
    )).

%% 验收·日志面（C2C）：required 部署下明文哨兵消息被真实 policy 判定拒收，
%% 全程日志无哨兵、无落库、无投递，S2C 错误回执不回显内容。
%% WAL-only 受理链的拒绝点是租约/证明策略校验（plaintext_forbidden）；此处
%% 固定该拒绝并保留 imboy_policy 真值断言与日志扫描，生产租约路径由
%% msg_journal_auth_lease_tests 覆盖。
c2c_required_plaintext_never_reaches_logs_test_() ->
    with_capability_cleanup(?WITH_MECKS(
        [
            %% required 部署以 E2EE 已编译进构建为前提（本仓 CI 构建未编译 e2ee）
            meck_helper:e2ee_compiled_mock(),
            required_config_meck(),
            lager_meck(),
            {msg_rate_logic, [{'check_and_record', 1, fun(_) -> ok end}]},
            {imboy_journal, [
                {'partition_cutover', 2, fun
                    (<<"c2c:123:456">>, _) ->
                        {ok,
                            {ok, #{
                                cutover_epoch => 7, journal_start_seq => 1, conv_start_seq => 91
                            }},
                            leader};
                    (_, _) ->
                        {error, unavailable}
                end}
            ]},
            {msg_journal_c2c_lease_cache, [
                {'get', 3, fun(_, _, _) -> {error, plaintext_forbidden} end}
            ]},
            {msg_journal_writer, [
                {'append_context_with_lease', 4, fun(_, _, _, _) ->
                    error(unexpected_append)
                end}
            ]},
            {msg_journal_c2c_delivery, [
                {'after_append', 3, fun(_, _, _) -> error(unexpected_delivery) end}
            ]},
            {billing_meter, [
                {'meter', 2, fun(_, _) -> error(unexpected_billing) end}
            ]},
            {msg_store_ds, [
                {'stage_with_sequence', 13, fun(_, _, _, _, _, _, _, _, _, _, _, _, _) ->
                    {ok, new, 1}
                end},
                {'stage', 11, fun(_, _, _, _, _, _, _, _, _, _, _) -> {ok, new} end},
                {'enqueue', 3, fun(_, _, _) -> ok end}
            ]},
            {imboy_message_helper, [
                {'encode_and_send', 4, fun(_, _, _, _) -> ok end}
            ]}
        ],
        fun() ->
            without_capability_env(fun() ->
                ?assertEqual({ok, true}, imboy_policy:cached_configured_encryption_required()),
                ?assertNot(
                    imboy_policy:lease_allows_plaintext(
                        imboy_policy:lease_encryption_modes(standard, #{e2ee_mode => required})
                    )
                ),
                %% 旧的 optional 租约不得降低当前权威 required 策略。
                ?assertNot(
                    imboy_policy:lease_allows_plaintext(
                        imboy_policy:lease_encryption_modes(standard, #{e2ee_mode => optional})
                    )
                )
            end),
            Data = #{
                <<"to">> => <<"456">>,
                <<"payload">> => #{<<"content">> => ?SENTINEL},
                <<"created_at">> => 1708768700000,
                <<"msg_type">> => <<"text">>,
                <<"action">> => <<>>,
                <<"e2ee">> => null,
                <<"sender_did">> => <<"device-a">>
            },
            {reply, Reply} = msg_c2c_logic:c2c(
                <<"msg_e01_c2c_plain_001">>, 123, Data
            ),
            ?assertEqual(<<"S2C">>, maps:get(<<"type">>, Reply)),
            ?assertEqual(<<"policy_violation">>, maps:get(<<"action">>, Reply)),
            ?assertEqual(
                <<"encrypted_message_required">>,
                maps:get(<<"reason">>, maps:get(<<"payload">>, Reply))
            ),
            %% 错误回执不回显消息内容
            ?assertEqual(
                nomatch,
                binary:match(unicode:characters_to_binary(io_lib:format("~tp", [Reply])), [
                    ?SENTINEL
                ])
            ),
            %% 零落库、零入队、零投递、零追加
            ?assertEqual(0, meck:num_calls(msg_store_ds, stage_with_sequence, 13)),
            ?assertEqual(0, meck:num_calls(msg_store_ds, stage, 11)),
            ?assertEqual(0, meck:num_calls(msg_store_ds, enqueue, 3)),
            ?assertEqual(0, meck:num_calls(imboy_message_helper, encode_and_send, 4)),
            ?assertEqual(0, meck:num_calls(msg_journal_writer, append_context_with_lease, 4)),
            ?assertEqual(0, meck:num_calls(msg_journal_c2c_delivery, after_append, 3)),
            ?assertEqual(0, meck:num_calls(billing_meter, meter, 2)),
            %% 验收核心：日志系统全程未见过明文哨兵
            ?assertEqual(nomatch, binary:match(captured_log_text(), [?SENTINEL]))
        end
    )).

%% 验收·日志面（C2G）：同上，群聊路径（WAL proof 策略拒绝 plaintext_forbidden）。
c2g_required_plaintext_never_reaches_logs_test_() ->
    ?WITH_MECKS(
        [
            %% required 部署以 E2EE 已编译进构建为前提（本仓 CI 构建未编译 e2ee）
            meck_helper:e2ee_compiled_mock(),
            required_config_meck(),
            lager_meck(),
            {msg_rate_logic, [{'check_and_record', 1, fun(_) -> ok end}]},
            {imboy_journal, [
                {'partition_cutover', 2, fun
                    (<<"c2g:100">>, _) ->
                        {ok,
                            {ok, #{
                                cutover_epoch => 7, journal_start_seq => 1, conv_start_seq => 41
                            }},
                            leader};
                    (_, _) ->
                        {error, unavailable}
                end}
            ]},
            {msg_journal_ws_session, [
                {'group_text_proof', 1, fun(_) -> {error, plaintext_forbidden} end}
            ]},
            {msg_journal_writer, [
                {'append_group_text', 4, fun(_, _, _, _) -> error(unexpected_append) end}
            ]},
            {group_member_logic, [
                {'send_precheck', 2, fun(_, _) -> error(unexpected_precheck) end}
            ]},
            {msg_store_ds, [
                {'stage', 11, fun(_, _, _, _, _, _, _, _, _, _, _) -> {ok, new} end},
                {'enqueue', 3, fun(_, _, _) -> ok end}
            ]}
        ],
        fun() ->
            ?assertNot(
                imboy_policy:lease_allows_plaintext(
                    imboy_policy:lease_encryption_modes(standard, #{e2ee_mode => required})
                )
            ),
            Data = #{
                <<"to">> => <<"100">>,
                <<"payload">> => #{<<"content">> => ?SENTINEL},
                <<"created_at">> => 1708768700000,
                <<"msg_type">> => <<"text">>,
                <<"action">> => <<>>,
                <<"e2ee">> => null
            },
            {reply, Reply} = msg_c2g_logic:c2g(<<"msg_e01_c2g_plain_001">>, 1001, Data),
            ?assertEqual(<<"S2C">>, maps:get(<<"type">>, Reply)),
            ?assertEqual(<<"policy_violation">>, maps:get(<<"action">>, Reply)),
            ?assertEqual(
                <<"encrypted_message_required">>,
                maps:get(<<"reason">>, maps:get(<<"payload">>, Reply))
            ),
            ?assertEqual(0, meck:num_calls(msg_store_ds, stage, 11)),
            ?assertEqual(0, meck:num_calls(msg_store_ds, enqueue, 3)),
            ?assertEqual(0, meck:num_calls(msg_journal_writer, append_group_text, 4)),
            ?assertEqual(0, meck:num_calls(group_member_logic, send_precheck, 2)),
            ?assertEqual(nomatch, binary:match(captured_log_text(), [?SENTINEL]))
        end
    ).

%% PFv3 Olm 信封形态（payload 恒空串 + e2ee.devices 逐设备密文）在 WAL-only
%% 当前合同下 fail-closed（E-P0-2 / Issue #238 E2EE-in-WAL 延后项）：不得
%% 落库、不得投递、不得在日志出现明文哨兵。required 部署下加密信封的受理
%% 属于已记录的产品缺口，恢复由 E2EE-in-WAL 立项推进，测试不伪造放行。
c2c_required_olm_envelope_fails_closed_without_plaintext_leak_test_() ->
    ?WITH_MECKS(
        [
            %% required 部署以 E2EE 已编译进构建为前提（本仓 CI 构建未编译 e2ee）
            meck_helper:e2ee_compiled_mock(),
            required_config_meck(),
            lager_meck(),
            {msg_rate_logic, [{'check_and_record', 1, fun(_) -> ok end}]},
            {imboy_journal, [
                {'partition_cutover', 2, fun(_, _) ->
                    {ok,
                        {ok, #{
                            cutover_epoch => 7, journal_start_seq => 1, conv_start_seq => 91
                        }},
                        leader}
                end}
            ]},
            {msg_journal_c2c_lease_cache, [
                {'get', 3, fun(_, _, _) -> error(unexpected_lease) end}
            ]},
            {msg_journal_writer, [
                {'append_context_with_lease', 4, fun(_, _, _, _) ->
                    error(unexpected_append)
                end}
            ]},
            {msg_journal_c2c_delivery, [
                {'after_append', 3, fun(_, _, _) -> error(unexpected_delivery) end}
            ]},
            {billing_meter, [
                {'meter', 2, fun(_, _) -> error(unexpected_billing) end}
            ]},
            {msg_store_ds, [
                {'stage_with_sequence', 13, fun(_, _, _, _, _, _, _, _, _, _, _, _, _) ->
                    {ok, new, 1}
                end},
                {'enqueue', 3, fun(_, _, _) -> ok end}
            ]},
            {imboy_message_helper, [
                {'encode_and_send', 4, fun(_, _, _, _) -> ok end}
            ]}
        ],
        fun() ->
            Data = #{
                <<"to">> => <<"456">>,
                %% PFv3 fan-out：payload 空串，密文全在 e2ee.devices 信封
                <<"payload">> => <<>>,
                <<"created_at">> => 1708768700000,
                <<"msg_type">> => <<"text">>,
                <<"action">> => <<>>,
                <<"sender_did">> => <<"device-a">>,
                <<"e2ee">> => #{
                    <<"e2ee">> => true,
                    <<"e2ee_ver">> => 3,
                    <<"devices">> => #{
                        <<"deviceA">> => #{<<"ek">> => ?CIPHERTEXT}
                    }
                }
            },
            {reply, Reply} = msg_c2c_logic:c2c(<<"msg_e01_olm_001">>, 123, Data),
            ?assertEqual(<<"S2C">>, maps:get(<<"type">>, Reply)),
            ?assertEqual(<<"service_unavailable">>, maps:get(<<"action">>, Reply)),
            ?assertEqual(0, meck:num_calls(msg_store_ds, stage_with_sequence, 13)),
            ?assertEqual(0, meck:num_calls(imboy_message_helper, encode_and_send, 4)),
            ?assertEqual(0, meck:num_calls(msg_journal_writer, append_context_with_lease, 4)),
            ?assertEqual(0, meck:num_calls(msg_journal_c2c_delivery, after_append, 3)),
            ?assertEqual(0, meck:num_calls(billing_meter, meter, 2)),
            ?assertEqual(nomatch, binary:match(captured_log_text(), [?SENTINEL]))
        end
    ).

%% 验收·admin 面：audit 三态契约。metadata/none 一律置空 payload；
%% full 返回落库 payload 原样——required 部署下落库值即密文，因此
%% 即便 policy=full + 内容权限 + 工单门全开，admin 所见也只是密文，
%% 服务端不存在"解密后转发 admin"的通道。
admin_audit_mode_contract_test_() ->
    Row = #{
        scope => <<"c2c">>,
        msg_id => <<"msg_e01_admin_001">>,
        from_id => <<"123">>,
        to_id => <<"456">>,
        msg_type => <<"text">>,
        action => <<>>,
        payload => ?CIPHERTEXT,
        created_at => <<"2026-09-07T10:00:00Z">>,
        server_ts => 1708768800000
    },
    [
        ?_assertEqual(
            ?CIPHERTEXT,
            maps:get(payload, adm_message_handler:sanitize_row_by_audit_mode(Row, full))
        ),
        ?_assertEqual(
            <<>>, maps:get(payload, adm_message_handler:sanitize_row_by_audit_mode(Row, metadata))
        ),
        ?_assertEqual(
            <<>>, maps:get(payload, adm_message_handler:sanitize_row_by_audit_mode(Row, none))
        )
    ].
