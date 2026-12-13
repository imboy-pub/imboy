-module(msg_journal_backlog_delivery_tests).
-include_lib("eunit/include/eunit.hrl").
-include("eunit_setup.hrl").

%%%===================================================================
%%% PG30 残余收口（quote/burn 停库期 realtime 投递面）
%%% 两块脸：
%%%  1. msg_journal_backlog_delivery：meck 时间窗两脸（窗内不投 / 超窗在线投）
%%%     + 禁用 / 对端离线 / e2ee 排除脸；
%%%  2. msg_journal_c2c_delivery 形态放宽：reply / quote / burn 形态进 notify，
%%%     e2ee 与 action 仍拒（route_committed 三形态 decode 直调脸，真 meck
%%%     风格、不依赖 journal 节点）。
%%%===================================================================

%% ------------------------------------------------------------------
%% 时间窗脸一：窗内不投（正常路径 append→排水秒级完成且 after_append 已投）
%% ------------------------------------------------------------------
backlog_in_window_skips_test_() ->
    ?WITH_MECKS(
        [
            {msg_journal_c2c_delivery, [
                {'notify', 4, fun(_, _, _, _) -> {ok, {online_routes, 1}} end}
            ]}
        ],
        fun() ->
            with_env(
                [
                    {projected_delivery_backlog_secs, 30},
                    {journal_lease_tenant, {dedicated, <<"tests">>}}
                ],
                fun() ->
                    Row = staging_row(#{<<"accepted_at">> => rfc3339_ago(5000)}),
                    ?assertEqual({ok, skipped}, msg_journal_backlog_delivery:maybe_deliver(Row)),
                    ?assertEqual(
                        0, meck:num_calls(msg_journal_c2c_delivery, notify, 4)
                    ),
                    %% 旧行（accepted_at 缺失）无可信积压信号，同样跳过。
                    Old = staging_row(#{<<"accepted_at">> => null}),
                    ?assertEqual({ok, skipped}, msg_journal_backlog_delivery:maybe_deliver(Old)),
                    ?assertEqual(
                        0, meck:num_calls(msg_journal_c2c_delivery, notify, 4)
                    )
                end
            )
        end
    ).

%% ------------------------------------------------------------------
%% 时间窗脸二：超窗在线投（停库积压特征；信封与 notify 同款，
%% conv_seq 从排水行取，committed_seq 来自投递时观测）
%% ------------------------------------------------------------------
backlog_over_window_delivers_online_test_() ->
    ?WITH_MECKS(
        [
            {imboy_syn, [
                {'list_by_uid', 1, fun(1002) -> [{self(), {<<"desktop">>, <<"rx-did">>}}] end}
            ]},
            {message_ds, [
                {'offer_journal_c2c', 5, fun(_Pid, Tenant, Uid, Did, Frame) ->
                    self() ! {backlog_frame, Tenant, Uid, Did, Frame},
                    ok
                end}
            ]},
            {msg_journal_device_ack, [
                {'committed_for_partition', 2, fun(_, _) -> {ok, 44} end}
            ]}
        ],
        fun() ->
            with_env(
                [
                    {projected_delivery_backlog_secs, 30},
                    {journal_lease_tenant, {dedicated, <<"tests">>}}
                ],
                fun() ->
                    Row = staging_row(#{<<"accepted_at">> => rfc3339_ago(300000)}),
                    ?assertEqual(
                        {ok, {online_routes, 1}},
                        msg_journal_backlog_delivery:maybe_deliver(Row)
                    ),
                    Frame =
                        receive
                            {backlog_frame, <<"tests">>, 1002, <<"rx-did">>, Bin} -> Bin
                        after 500 -> error(no_backlog_route)
                        end,
                    ?assertMatch(
                        #{
                            <<"type">> := <<"C2C">>,
                            <<"id">> := <<"bm-1">>,
                            <<"conv_seq">> := 43,
                            <<"committed_seq">> := 44,
                            <<"from">> := <<"1001">>,
                            <<"to">> := <<"1002">>,
                            <<"sender_did">> := <<"did-1">>,
                            <<"payload">> := #{<<"content">> := <<"hello">>}
                        },
                        jsone:decode(Frame)
                    )
                end
            )
        end
    ).

%% ------------------------------------------------------------------
%% 配置 0 = 禁用；对端离线 = 只报不推；e2ee 行 = 排除不投
%% ------------------------------------------------------------------
backlog_disabled_when_zero_test_() ->
    ?WITH_MECKS(
        [
            {msg_journal_c2c_delivery, [
                {'notify', 4, fun(_, _, _, _) -> {ok, {online_routes, 1}} end}
            ]}
        ],
        fun() ->
            with_env(
                [
                    {projected_delivery_backlog_secs, 0},
                    {journal_lease_tenant, {dedicated, <<"tests">>}}
                ],
                fun() ->
                    Row = staging_row(#{<<"accepted_at">> => rfc3339_ago(300000)}),
                    ?assertEqual({ok, disabled}, msg_journal_backlog_delivery:maybe_deliver(Row)),
                    ?assertEqual(0, meck:num_calls(msg_journal_c2c_delivery, notify, 4))
                end
            )
        end
    ).

backlog_offline_peer_pushes_nothing_test_() ->
    ?WITH_MECKS(
        [{imboy_syn, [{'list_by_uid', 1, fun(_) -> [] end}]}],
        fun() ->
            with_env(
                [
                    {projected_delivery_backlog_secs, 30},
                    {journal_lease_tenant, {dedicated, <<"tests">>}}
                ],
                fun() ->
                    Row = staging_row(#{<<"accepted_at">> => rfc3339_ago(300000)}),
                    ?assertEqual(
                        {ok, {online_routes, 0}},
                        msg_journal_backlog_delivery:maybe_deliver(Row)
                    ),
                    no_frame()
                end
            )
        end
    ).

backlog_e2ee_row_excluded_test_() ->
    ?WITH_MECKS(
        [
            {imboy_syn, [
                {'list_by_uid', 1, fun(1002) -> [{self(), {<<"desktop">>, <<"rx-did">>}}] end}
            ]},
            {message_ds, [
                {'offer_journal_c2c', 5, fun(_, _, _, _, _) -> error(unexpected_offer) end}
            ]},
            {msg_journal_device_ack, [
                {'committed_for_partition', 2, fun(_, _) -> {ok, 44} end}
            ]}
        ],
        fun() ->
            with_env(
                [
                    {projected_delivery_backlog_secs, 30},
                    {journal_lease_tenant, {dedicated, <<"tests">>}}
                ],
                fun() ->
                    Row = staging_row(#{
                        <<"accepted_at">> => rfc3339_ago(300000),
                        <<"e2ee">> => #{<<"v">> => 3}
                    }),
                    ?assertEqual(
                        {error, unsupported_committed_delivery},
                        msg_journal_backlog_delivery:maybe_deliver(Row)
                    ),
                    no_frame()
                end
            )
        end
    ).

%% ------------------------------------------------------------------
%% msg_journal_c2c_delivery 形态放宽脸（route_committed 三形态 decode 直调）
%% ------------------------------------------------------------------
delivery_reply_shape_routes_to_notify_test_() ->
    delivery_shape_face(
        fun() ->
            Body = jsone:encode(#{
                <<"content">> => <<"hello">>,
                <<"reply_to">> => <<"older">>,
                <<"quote_msg">> => <<"orig">>
            }),
            stored_event(#{
                msg_id => <<"rm-reply">>,
                payload_json => Body,
                reply_to_msg_id => <<"older">>
            })
        end,
        #{<<"content">> => <<"hello">>}
    ).

delivery_quote_msg_type_routes_to_notify_test_() ->
    delivery_shape_face(
        fun() ->
            Body = jsone:encode(#{
                <<"quote_text">> => <<"q">>,
                <<"quote_msg">> => <<"orig">>
            }),
            stored_event(#{
                msg_id => <<"rm-quote">>,
                msg_type => <<"quote">>,
                payload_json => Body,
                reply_to_msg_id => <<"older">>
            })
        end,
        #{<<"quote_text">> => <<"q">>}
    ).

delivery_burn_shape_routes_to_notify_test_() ->
    delivery_shape_face(
        fun() ->
            stored_event(#{
                msg_id => <<"rm-burn">>,
                expire_at => <<"2026-12-05T01:00:00.123Z">>
            })
        end,
        #{<<"content">> => <<"hello">>}
    ).

delivery_e2ee_still_rejected_test_() ->
    rejected_shape_face(
        fun() -> stored_event(#{msg_id => <<"rm-e2ee">>, e2ee => #{}}) end
    ).

delivery_action_still_rejected_test_() ->
    rejected_shape_face(
        fun() ->
            stored_event(#{msg_id => <<"rm-edit">>, action => <<"message_edit">>})
        end
    ).

%% 受理面不变量镜像：expire_at 未严格晚于 accepted_at（零/负 TTL）不投。
delivery_degenerate_burn_rejected_test_() ->
    rejected_shape_face(
        fun() ->
            stored_event(#{
                msg_id => <<"rm-burn0">>,
                expire_at => <<"2026-12-05T00:00:00.123Z">>
            })
        end
    ).

%% reply 三键结构不完整（snippet 非合法形态）在 decode 层即拒。
delivery_malformed_reply_rejected_test_() ->
    rejected_shape_face(fun() -> malformed_reply_event() end).

%% ------------------------------------------------------------------
%% 共用骨架
%% ------------------------------------------------------------------

-define(SHAPE_DELIVERY_MECKS, [
    {imboy_syn, [
        {'list_by_uid', 1, fun(1002) -> [{self(), {<<"desktop">>, <<"rx-did">>}}] end}
    ]},
    {message_ds, [
        {'offer_journal_c2c', 5, fun(_Pid, Tenant, Uid, Did, Frame) ->
            self() ! {shape_frame, Tenant, Uid, Did, Frame},
            ok
        end}
    ]},
    {msg_journal_device_ack, [
        {'committed_for_partition', 2, fun(_, _) -> {ok, 44} end}
    ]}
]).

%% 三形态放宽脸：给一个可放行的 WAL 事件，期望进 notify 并在线投递。
delivery_shape_face(EventFun, ExpectedPayload) ->
    ?WITH_MECKS(
        ?SHAPE_DELIVERY_MECKS,
        fun() ->
            ?assertEqual(
                {ok, {online_routes, 1}},
                msg_journal_c2c_delivery:route_committed(<<"tests">>, EventFun(), 43)
            ),
            Frame =
                receive
                    {shape_frame, <<"tests">>, 1002, <<"rx-did">>, Bin} -> Bin
                after 500 -> error(no_shape_route)
                end,
            Decoded = jsone:decode(Frame),
            ?assertMatch(
                #{
                    <<"type">> := <<"C2C">>,
                    <<"conv_seq">> := 43,
                    <<"committed_seq">> := 44,
                    <<"from">> := <<"1001">>,
                    <<"to">> := <<"1002">>
                },
                Decoded
            ),
            %% payload 是子集断言（回声键可多不可少），不能用绑定了的 map
            %% 模式变量（那是整值相等语义）。
            #{<<"payload">> := ShapePayload} = Decoded,
            ?assertEqual(
                maps:with(maps:keys(ExpectedPayload), ShapePayload), ExpectedPayload
            )
        end
    ).

%% 仍拒脸：期望 unsupported_committed_delivery 且无帧。
rejected_shape_face(EventFun) ->
    ?WITH_MECKS(
        ?SHAPE_DELIVERY_MECKS,
        fun() ->
            ?assertEqual(
                {error, unsupported_committed_delivery},
                msg_journal_c2c_delivery:route_committed(<<"tests">>, EventFun(), 43)
            ),
            no_frame()
        end
    ).

%% 用受理面编码器构造 WAL 存储事件（schema v1），再补上读回后的
%% event_type/partition_seq 外壳——route_committed 的输入契约。
stored_event(Overrides) ->
    Stamp = <<"2026-12-05T00:00:00.123Z">>,
    Context = maps:merge(
        #{
            from_id => 1001,
            to_id => 1002,
            msg_id => <<"rm-1">>,
            sender_did => <<"sender">>,
            msg_type => <<"text">>,
            action => <<>>,
            payload_json => <<"{\"content\":\"hello\"}">>,
            created_at => Stamp,
            server_ts => Stamp,
            accepted_at => Stamp
        },
        Overrides
    ),
    {ok, Event} = msg_journal_c2c_event:encode(Context),
    Event#{event_type => <<"message.c2c.accepted">>, partition_seq => 1}.

%% 绕过受理面编码器（其校验会拒绝非法 reply 结构）手工构造越权形态，
%% 证明 decode 层结构门兜底：snippet 非 binary → decode 拒 → unsupported。
malformed_reply_event() ->
    Stamp = <<"2026-12-05T00:00:00.123Z">>,
    Payload = jsone:encode(#{
        <<"schema_version">> => 1,
        <<"from_id">> => 1001,
        <<"to_id">> => 1002,
        <<"msg_id">> => <<"rm-badsnippet">>,
        <<"msg_type">> => <<"text">>,
        <<"action">> => <<>>,
        <<"e2ee">> => null,
        <<"payload_json">> => <<"{\"content\":\"hello\"}">>,
        <<"sender_did">> => <<"sender">>,
        <<"created_at">> => Stamp,
        <<"server_ts">> => Stamp,
        <<"accepted_at">> => Stamp,
        <<"expire_at">> => null,
        <<"reply_to_msg_id">> => <<"older">>,
        <<"reply_to_from_id">> => null,
        <<"reply_snippet">> => 42
    }),
    #{
        schema_version => 1,
        payload => Payload,
        partition_key => msg_journal_writer:c2c_partition_key(1001, 1002),
        producer_id => <<"1001">>,
        event_id => <<"c2c:1001:6:sender:10:rm-badsnippet">>,
        idempotency_key => msg_journal_writer:c2c_idempotency_key(
            1001, <<"sender">>, <<"rm-badsnippet">>
        ),
        event_type => <<"message.c2c.accepted">>,
        partition_seq => 1
    }.

%% msg_store_staging claim 行形态（PG30 排水终点交付给钩子的行）。
staging_row(Overrides) ->
    Now = erlang:system_time(millisecond),
    maps:merge(
        #{
            <<"type">> => <<"c2c">>,
            <<"msg_id">> => <<"bm-1">>,
            <<"from_id">> => 1001,
            <<"to_id">> => 1002,
            <<"msg_type">> => <<"text">>,
            <<"action">> => <<>>,
            <<"e2ee">> => null,
            <<"sender_did">> => <<"did-1">>,
            <<"payload">> => <<"{\"content\":\"hello\"}">>,
            <<"created_at">> => elib_dt:to_rfc3339(Now, millisecond, "Z"),
            <<"server_ts">> => elib_dt:to_rfc3339(Now, millisecond, "Z"),
            <<"accepted_at">> => elib_dt:to_rfc3339(Now - 300000, millisecond, "Z"),
            <<"conv_seq">> => 43,
            <<"expire_at">> => null,
            <<"reply_to_msg_id">> => null,
            <<"reply_to_from_id">> => null,
            <<"reply_snippet">> => null
        },
        Overrides
    ).

rfc3339_ago(Ms) ->
    elib_dt:to_rfc3339(erlang:system_time(millisecond) - Ms, millisecond, "Z").

%% 环境注入：套件内设置、无论成败一律还原（unset），不污染同 VM 后续套件。
with_env(Envs, Fun) ->
    lists:foreach(
        fun({Key, Value}) -> application:set_env(imboy, Key, Value) end, Envs
    ),
    try
        Fun()
    after
        lists:foreach(
            fun({Key, _}) -> application:unset_env(imboy, Key) end, Envs
        )
    end.

no_frame() ->
    receive
        {backlog_frame, _, _, _, _} -> error(unexpected_backlog_frame);
        {shape_frame, _, _, _, _} -> error(unexpected_shape_frame)
    after 20 -> ok
    end.

backlog_filters_only_confirmed_device_test() ->
    Mods = [imboy_syn, message_ds, msg_journal_device_ack, imboy_journal],
    try
        ok = meck:new(Mods, [non_strict, no_link]),
        ok = meck:expect(imboy_syn, list_by_uid, fun(1002) ->
            [{self(), {mobile, <<"phone">>}}, {self(), {desktop, <<"desk">>}}]
        end),
        ok = meck:expect(msg_journal_device_ack, committed_for_partition, fun(_, _) -> {ok, 44} end),
        ok = meck:expect(message_ds, offline_envelope, fun(_, R) -> R end),
        ok = meck:expect(message_ds, offer_journal_c2c, fun(_, _, _, _, _) -> ok end),
        ok = meck:expect(
            imboy_journal,
            confirmed_c2c_devices,
            fun(<<"c2c:1001:5:did-1:4:bm-1">>, <<"test">>, 1002, [<<"desk">>, <<"phone">>], _) ->
                {ok, [<<"phone">>], leader}
            end
        ),
        Row = staging_row(#{<<"payload_json">> => <<"{\"content\":\"hello\"}">>}),
        Send = fun() -> msg_journal_c2c_delivery:notify(<<"test">>, 1002, Row, 43) end,
        ?assertEqual({ok, {online_routes, 1}}, Send()),
        ?assert(meck:called(message_ds, offer_journal_c2c, ['_', '_', 1002, <<"desk">>, '_'])),
        ?assertNot(meck:called(message_ds, offer_journal_c2c, ['_', '_', 1002, <<"phone">>, '_'])),
        ok = meck:expect(imboy_journal, confirmed_c2c_devices, fun(_, _, _, _, _) ->
            {timeout, node()}
        end),
        ?assertEqual({ok, {online_routes, 2}}, Send()),
        ok = meck:expect(imboy_journal, confirmed_c2c_devices, fun(_, _, _, _, _) ->
            exit(noproc)
        end),
        ?assertEqual({ok, {online_routes, 2}}, Send()),
        ?assertEqual(
            {ok, {online_routes, 2}},
            msg_journal_c2c_delivery:notify(
                <<"test">>, 1002, Row#{<<"sender_did">> => null}, 43
            )
        )
    after
        lists:foreach(fun meck:unload/1, Mods)
    end.
