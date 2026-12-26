-module(msg_journal_c2c_delivery_tests).
-include_lib("eunit/include/eunit.hrl").
-export([wal_drill/1]).

retained_wal_online_attempt_test_() ->
    {timeout, 45, fun() ->
        Paths = [filename:absname(P) || P <- code:get_path(), filelib:is_dir(P)],
        Opts = #{connection => standard_io, args => ["+S", "2", "-pa" | lists:reverse(Paths)]},
        Dir = filename:join(
            imboy_eunit_tmp:root(),
            "imboy-delivery-" ++ os:getpid() ++ "-" ++
                integer_to_list(erlang:unique_integer([positive]))
        ),
        ok = file:make_dir(Dir),
        try
            {ok, Peer, _} = peer:start_link(Opts),
            try
                ok = peer:call(Peer, ?MODULE, wal_drill, [Dir], 30000)
            after
                peer:stop(Peer)
            end
        after
            ok = file:del_dir_r(Dir)
        end
    end}.

wal_drill(Dir) ->
    ok = file:set_cwd(Dir),
    ok = application:load(imboy_journal),
    ok = application:set_env(imboy_journal, data_dir, filename:join(Dir, "journal")),
    ok = application:set_env(imboy_journal, required_consumers, [<<"inbox-test">>]),
    {ok, _} = application:ensure_all_started(imboy_journal),
    ok = imboy_syn:init(),
    To = 1002,
    Did = <<"receiver">>,
    Tenant = <<"tests">>,
    ok = imboy_syn:join(To, <<"desktop">>, self(), Did),
    Stamp = <<"2026-12-05T00:00:00.123Z">>,
    Context = #{
        from_id => 1001,
        to_id => To,
        msg_id => <<"client-1">>,
        sender_did => <<"sender">>,
        msg_type => <<"text">>,
        action => <<>>,
        payload_json => <<"{\"content\":\"hello\"}">>,
        created_at => Stamp,
        server_ts => Stamp,
        accepted_at => Stamp
    },
    {ok, Event} = msg_journal_c2c_event:encode(Context),
    ?assertMatch(
        {ok, #{<<"id">> := <<"client-1">>, <<"conv_seq">> := 43}},
        msg_journal_c2c_delivery:replay_read_source(1001, To, <<"client-1">>, Event, 43)
    ),
    ?assertEqual(
        {error, committed_delivery_mismatch},
        msg_journal_c2c_delivery:replay_read_source(1001, To, <<"different">>, Event, 43)
    ),
    ?assertEqual(
        {error, committed_delivery_mismatch},
        msg_journal_c2c_delivery:replay_read_source(To, 1001, <<"client-1">>, Event, 43)
    ),
    {ok, new, Partition, 1} = Fresh = msg_journal_writer:append(Event),
    Mapping = #{
        <<"partition_key">> => Partition,
        <<"cutover_epoch">> => 1001,
        <<"journal_start_seq">> => 1,
        <<"conv_start_seq">> => 43
    },
    ?assertEqual(
        {error, invalid_delivery_tenant},
        msg_journal_c2c_delivery:after_append(Fresh, Event, Mapping)
    ),
    ?assertEqual(
        {error, invalid_delivery_tenant},
        msg_journal_c2c_delivery:after_append(Fresh, Event, Mapping)
    ),
    ok = application:set_env(imboy, journal_lease_tenant, {dedicated, Tenant}),
    ?assertEqual(
        {error, invalid_delivery_mapping},
        msg_journal_c2c_delivery:after_append(
            Fresh, Event, Mapping#{<<"partition_key">> => <<"different">>}
        )
    ),
    ?assertEqual(
        {error, committed_delivery_mismatch},
        msg_journal_c2c_delivery:after_append(
            Fresh, Event#{producer_id => <<"other">>}, Mapping
        )
    ),
    ?assertEqual(
        {error, committed_delivery_mismatch},
        msg_journal_c2c_delivery:after_append(
            {ok, new, Partition, 99}, Event, Mapping
        )
    ),
    ?assertEqual(
        {error, journal_sequence_before_cutover},
        msg_journal_c2c_delivery:after_append(
            Fresh, Event, Mapping#{<<"journal_start_seq">> => 11}
        )
    ),
    ?assertEqual(
        skipped, msg_journal_c2c_delivery:after_append({error, outcome_unknown}, Event, Mapping)
    ),
    no_offer(),
    ?assertEqual(
        {ok, {online_routes, 1}}, msg_journal_c2c_delivery:after_append(Fresh, Event, Mapping)
    ),
    Frame =
        receive
            {journal_c2c_delivery, Tenant, To, Did, Bin} -> Bin
        after 1000 -> error(no_route)
        end,
    ?assertMatch(
        #{
            <<"type">> := <<"C2C">>,
            <<"id">> := <<"client-1">>,
            <<"conv_seq">> := 43,
            <<"from">> := <<"1001">>,
            <<"to">> := <<"1002">>,
            <<"sender_did">> := <<"sender">>,
            <<"payload">> := #{<<"content">> := <<"hello">>},
            <<"created_at">> := 1796428800123,
            <<"server_ts">> := 1796428800123
        },
        jsone:decode(Frame)
    ),
    NoGrant = #{current_uid => To, did => Did},
    ?assertEqual(
        {ok, NoGrant, hibernate},
        websocket_handler:websocket_info(
            {journal_c2c_delivery, Tenant, To, Did, Frame}, NoGrant
        )
    ),
    %% M04-B wiring: a lease-capable native recipient consumes the offer only
    %% after the signed session grant verifies and a fresh majority decision
    %% re-checks the session fences; the reply follows the connection framing.
    Granted = granted_recipient_state(Dir, To, Did, Tenant),
    ?assertEqual(
        {reply, {text, Frame}, Granted, hibernate},
        websocket_handler:websocket_info(
            {journal_c2c_delivery, Tenant, To, Did, Frame}, Granted
        )
    ),
    ?assertEqual(
        {reply, {text, Frame}, Granted#{journal_restricted => true}, hibernate},
        websocket_handler:websocket_info(
            {journal_c2c_delivery, Tenant, To, Did, Frame},
            Granted#{journal_restricted => true}
        )
    ),
    ?assertEqual(
        {ok, Granted, hibernate},
        websocket_handler:websocket_info(
            {journal_c2c_delivery, <<"other-tenant">>, To, Did, Frame}, Granted
        )
    ),
    Foreign = Granted#{session_epoch => maps:get(session_epoch, Granted) + 1},
    ?assertEqual(
        {ok, Foreign, hibernate},
        websocket_handler:websocket_info(
            {journal_c2c_delivery, Tenant, To, Did, Frame}, Foreign
        )
    ),
    meck:expect(
        imboy_journal,
        check_session_lease,
        2,
        {ok, {error, lease_fence_mismatch}, member}
    ),
    ?assertEqual(
        {ok, Granted, hibernate},
        websocket_handler:websocket_info(
            {journal_c2c_delivery, Tenant, To, Did, Frame}, Granted
        )
    ),
    ok = meck:unload(msg_journal_lease_repo),
    ok = meck:unload(imboy_journal),
    {ok, duplicate, Partition, 1} = Repeat = msg_journal_writer:append(Event),
    ?assertEqual(skipped, msg_journal_c2c_delivery:after_append(Repeat, Event, Mapping)),
    lists:foreach(
        fun({Suffix, Changes}) ->
            {ok, Other} = msg_journal_c2c_event:encode(
                maps:merge(Context#{msg_id => Suffix}, Changes)
            ),
            {ok, new, Partition, _} = R = msg_journal_writer:append(Other),
            ?assertEqual(
                {error, unsupported_committed_delivery},
                msg_journal_c2c_delivery:after_append(R, Other, Mapping)
            )
        end,
        [
            {<<"edit">>, #{action => <<"message_edit">>}},
            {<<"e2ee">>, #{e2ee => #{}}},
            %% PG30 残余收口后 burn 仍须严格晚于 accepted_at（受理面
            %% accepted_at + 正 TTL 的镜像不变量）；零 TTL 时戳保持拒绝。
            {<<"burn">>, #{expire_at => Stamp}},
            {<<"incomplete-forward">>, #{
                payload_json => jsone:encode(#{<<"text">> => <<"hello">>, <<"forwarded">> => true})
            }},
            {<<"nested">>, #{
                payload_json => jsone:encode(#{<<"text">> => <<"x">>, <<"action">> => <<"edit">>})
            }},
            {<<"bad-sender">>, #{
                payload_json => jsone:encode(#{
                    <<"text">> => <<"x">>, <<"sender_did">> => <<"other">>
                })
            }},
            {<<"bad-peer">>, #{
                payload_json => jsone:encode(#{<<"text">> => <<"x">>, <<"peer_id">> => <<"7">>})
            }},
            %% #325 卡片只认纯定位形态：带焚毁期限或带引用元数据键的卡片
            %% 在投递回放面必须拒脸（受理面同样拒绝——两侧镜像）。
            {<<"card-burn">>, #{
                msg_type => <<"talk_record_card">>,
                expire_at => <<"2026-12-05T01:00:00.123Z">>,
                payload_json => card_locator_json()
            }},
            {<<"card-reply-metadata">>, #{
                msg_type => <<"talk_record_card">>,
                payload_json =>
                    jsone:encode(maps:put(<<"reply_to">>, <<"m-1">>, card_locator()))
            }}
        ]
    ),
    %% PG30 残余收口（quote/burn realtime 投递面）：reply/quote 与 burn
    %% 形态放行进 notify——在线实时投递不再对停库期提交的富元数据缺席。
    DeliveryFaces = [
        {<<"forward">>, #{
            payload_json => jsone:encode(#{
                <<"text">> => <<"hello">>,
                <<"forwarded">> => true,
                <<"original_type">> => <<"c2c">>,
                <<"original_msg_id">> => <<"original">>
            })
        }},
        {<<"quote">>, #{reply_to_msg_id => <<"older">>}},
        {<<"quote-body">>, #{
            reply_to_msg_id => <<"older">>,
            payload_json =>
                jsone:encode(#{<<"content">> => <<"hello">>, <<"quote_msg">> => <<"orig">>})
        }},
        {<<"quote-type">>, #{
            msg_type => <<"quote">>,
            reply_to_msg_id => <<"older">>,
            payload_json => jsone:encode(#{<<"quote_text">> => <<"q">>})
        }},
        {<<"burn-fresh">>, #{expire_at => <<"2026-12-05T01:00:00.123Z">>}},
        %% #325 面聊记录卡片（纯定位形态）与 text 同链在线投递：信封无
        %% 引用三键/焚毁期限/E2EE，载荷逐键放行。
        {<<"card">>, #{msg_type => <<"talk_record_card">>, payload_json => card_locator_json()}}
    ],
    lists:foreach(
        fun({Suffix, Changes}) ->
            {ok, Other} = msg_journal_c2c_event:encode(
                maps:merge(Context#{msg_id => Suffix}, Changes)
            ),
            {ok, new, Partition, _} = R = msg_journal_writer:append(Other),
            no_offer(),
            ?assertEqual(
                {ok, {online_routes, 1}},
                msg_journal_c2c_delivery:after_append(R, Other, Mapping)
            ),
            %% Tenant/To/Did 为外层已绑定值：receive 模式按值复核路由目标。
            RelaxedFrame =
                receive
                    {journal_c2c_delivery, Tenant, To, Did, RelaxedBin} -> RelaxedBin
                after 1000 -> error(no_relaxed_route)
                end,
            ?assertMatch(
                #{
                    <<"type">> := <<"C2C">>,
                    <<"id">> := Suffix,
                    <<"conv_seq">> := _Seq
                },
                jsone:decode(RelaxedFrame)
            )
        end,
        DeliveryFaces
    ),
    no_offer(),
    {ok, {ok, checkpointed, 8}, _} = imboy_journal:checkpoint(<<"inbox-test">>, Partition, 8),
    ?assertEqual(
        {ok, {online_routes, 1}},
        msg_journal_c2c_delivery:after_append(Fresh, Event, Mapping)
    ),
    receive
        {journal_c2c_delivery, Tenant, To, Did, Frame} -> ok
    after 1000 -> error(no_retained_route)
    end,
    retained_offline_drill(Context, Tenant).

retained_offline_drill(Context, Tenant) ->
    From = 1011,
    To = 1012,
    Partition = <<"c2c:1011:1012">>,
    {ok, {ok, _}, _} = imboy_journal:activate_partition_cutover(
        Partition, Tenant, 1, 1, 80, 79, 5000
    ),
    Sender = proof(c2c_send, #{
        tenant => Tenant,
        actor => From,
        subject => To,
        device => <<"sender">>,
        session => <<"offline-1">>
    }),
    A = proof(session, #{
        tenant => Tenant, actor => To, device => <<"offline-a">>, session => <<"offline-a">>
    }),
    B = proof(session, #{
        tenant => Tenant, actor => To, device => <<"offline-b">>, session => <<"offline-b">>
    }),
    C = Context#{from_id := From, to_id := To},
    {ok, new, Partition, 1} = msg_journal_writer:append_context_with_lease(
        C#{msg_id := <<"first">>}, 1, Sender, 5000
    ),
    {ok, new, Partition, 2} = msg_journal_writer:append_context_with_lease(
        C#{msg_id := <<"second">>}, 1, Sender, 5000
    ),
    %% 已受理但投递面不受理的正文（嵌套 action）同样留在回放收件箱里。
    %% 此前它让该设备的整页补拉恒 503（真机停库窗实测），现在只跳过它自己。
    {ok, new, Partition, 3} = msg_journal_writer:append_context_with_lease(
        C#{
            msg_id := <<"undeliverable">>,
            payload_json => jsone:encode(#{<<"text">> => <<"x">>, <<"action">> => <<"edit">>})
        },
        1,
        Sender,
        5000
    ),
    {ok, {ok, checkpointed, 3}, _} = imboy_journal:checkpoint(<<"inbox-test">>, Partition, 3),
    ok = meck:new(msg_journal_ws_session, [passthrough, no_link]),
    try
        ok = meck:expect(msg_journal_ws_session, proof, fun(P) -> {ok, P} end),
        {ok, #{
            <<"list">> := [#{<<"id">> := <<"first">>, <<"conv_seq">> := 80}],
            <<"has_more">> := true,
            <<"next_cursor">> := Next
        }} =
            msg_journal_c2c_offline:page(A, <<"wal:start">>, 1),
        {ok, {ok, committed, _, _, _}, _} = imboy_journal:append_c2c_message_ack(
            <<"first">>, A, 5000
        ),
        {ok, {ok, duplicate, _, _, _}, _} = imboy_journal:append_c2c_message_ack(
            <<"first">>, A, 5000
        ),
        {ok, #{
            <<"list">> := [#{<<"id">> := <<"second">>, <<"conv_seq">> := 81}],
            <<"has_more">> := false
        }} = msg_journal_c2c_offline:page(A, Next, 10),
        {ok, #{<<"list">> := [#{<<"id">> := <<"second">>}]}} =
            msg_journal_c2c_offline:page(A, undefined, 10),
        {ok, #{<<"list">> := [#{<<"id">> := <<"first">>}, #{<<"id">> := <<"second">>}]}} =
            msg_journal_c2c_offline:page(B, <<"wal:start">>, 10),
        ok
    after
        meck:unload(msg_journal_ws_session)
    end.

proof(Audience, Identity) ->
    {ok, {ok, Versions}, _} = imboy_journal:ensure_lease_versions(Audience, Identity, 5000),
    Now = erlang:system_time(millisecond),
    Identity#{
        aud => Audience, versions => Versions, issued_at_ms => Now, expires_at_ms => Now + 60000
    }.

%% #325 卡片受控定位载荷（与客户端 talk_record_card_sender.dart 逐键一致）。
card_locator() ->
    #{
        <<"content">> => <<"面聊记录"/utf8>>,
        <<"title">> => <<"面聊记录"/utf8>>,
        <<"record_id">> => <<"9007199254740993">>
    }.

card_locator_json() ->
    jsone:encode(card_locator()).

no_offer() ->
    receive
        {journal_c2c_delivery, _, _, _, _} -> error(unexpected_delivery)
    after 20 -> ok
    end.

%% Issue a real session lease against the drill's journal (fence seeding and
%% the quorum check run for real); only the authoritative PG facts read is
%% mocked, because the drill has no PostgreSQL pool.
granted_recipient_state(_Dir, To, Did, _Tenant) ->
    ok = meck:new(msg_journal_lease_repo, [non_strict, no_link]),
    ok = meck:new(imboy_journal, [non_strict, no_link, passthrough]),
    ok = application:set_env(imboy, jwt_key, crypto:strong_rand_bytes(32)),
    meck:expect(msg_journal_lease_repo, read, 5, fun(_, _, _, _, _) ->
        {ok, #{now_ms => erlang:system_time(millisecond), profile => [], capabilities => []}}
    end),
    State = #{
        current_uid => To,
        auth_did => Did,
        token_type => <<"tk">>,
        session_epoch => 1,
        journal_session_id => binary:copy(<<"b">>, 64),
        token_expire_at => erlang:system_time(second) + 3600
    },
    {ok, Lease} = msg_journal_auth_lease:issue(State, ordinary_session, 300, 10000),
    State#{journal_session_lease => Lease}.

enterprise_human_replay_requires_committed_attribution_test() ->
    Stamp = <<"2026-12-12T00:00:00.123Z">>,
    Origin = #{
        <<"kind">> => <<"integration_system">>,
        <<"integration_system_id">> => 8,
        <<"sender_kind">> => <<"human">>,
        <<"sender_user_id">> => 17
    },
    Attribution = #{
        <<"organization_id">> => 5,
        <<"source_kind">> => <<"integration_system">>,
        <<"source_id">> => 8,
        <<"sender_kind">> => <<"human">>,
        <<"row_id">> => 61
    },
    Context = #{
        from_id => 17,
        to_id => 22,
        msg_id => <<"enterprise-human">>,
        sender_did => <<>>,
        msg_type => <<"text">>,
        action => <<>>,
        created_at => Stamp,
        accepted_at => Stamp,
        server_ts => Stamp,
        enterprise_attribution => Attribution,
        payload_json => jsone:encode(
            #{<<"text">> => <<"hello">>, <<"content">> => <<"hello">>, <<"origin">> => Origin}
        )
    },
    {ok, Event} = msg_journal_writer:encode_enterprise_c2c(Context),
    Admitted = Event#{enterprise_admitted => true},
    ?assertMatch(
        {ok, #{<<"id">> := <<"enterprise-human">>, <<"conv_seq">> := 43}},
        msg_journal_c2c_delivery:replay_envelope(22, Admitted, 43)
    ),
    ?assertEqual(
        {error, unsupported_committed_delivery},
        msg_journal_c2c_delivery:replay_envelope(22, Event, 43)
    ),
    ?assertEqual(
        {error, committed_delivery_mismatch},
        msg_journal_c2c_delivery:replay_envelope(23, Admitted, 43)
    ),
    {ok, WrongOrigin} = msg_journal_writer:encode_enterprise_c2c(
        Context#{enterprise_attribution := Attribution#{<<"source_id">> := 9}}
    ),
    ?assertEqual(
        {error, unsupported_committed_delivery},
        msg_journal_c2c_delivery:replay_envelope(22, WrongOrigin#{enterprise_admitted => true}, 43)
    ).

%% 应用代发与系统身份代发走同一条回放门：归属与正文 origin 逐键一致才放行。
enterprise_application_and_system_replay_test() ->
    Stamp = <<"2026-12-12T00:00:00.123Z">>,
    Principal = 31,
    Application = #{
        <<"organization_id">> => 5,
        <<"source_kind">> => <<"application">>,
        <<"source_id">> => 7,
        <<"sender_kind">> => <<"application">>,
        <<"row_id">> => 62
    },
    System = #{
        <<"organization_id">> => 5,
        <<"source_kind">> => <<"integration_system">>,
        <<"source_id">> => 8,
        <<"sender_kind">> => <<"system">>,
        <<"row_id">> => 63
    },
    ApplicationOrigin = #{
        <<"kind">> => <<"enterprise_application">>,
        <<"application_id">> => 7,
        <<"sender_kind">> => <<"application">>
    },
    SystemOrigin = #{
        <<"kind">> => <<"integration_system">>,
        <<"integration_system_id">> => 8,
        <<"sender_kind">> => <<"system">>,
        <<"system_display_name">> => <<"Ops Desk">>
    },
    Admitted =
        fun(Attribution, Id, Origin) ->
            Body = #{
                <<"text">> => <<"notice">>,
                <<"content">> => <<"notice">>,
                <<"origin">> => Origin
            },
            {ok, Event} = msg_journal_writer:encode_enterprise_c2c(#{
                from_id => Principal,
                to_id => 22,
                msg_id => Id,
                sender_did => <<>>,
                msg_type => <<"text">>,
                action => <<>>,
                created_at => Stamp,
                accepted_at => Stamp,
                server_ts => Stamp,
                enterprise_attribution => Attribution,
                payload_json => jsone:encode(Body)
            }),
            Event#{enterprise_admitted => true}
        end,
    ?assertMatch(
        {ok, #{
            <<"id">> := <<"enterprise-application">>,
            <<"conv_seq">> := 43,
            <<"payload">> := #{<<"origin">> := ApplicationOrigin}
        }},
        msg_journal_c2c_delivery:replay_envelope(
            22, Admitted(Application, <<"enterprise-application">>, ApplicationOrigin), 43
        )
    ),
    ?assertMatch(
        {ok, #{
            <<"id">> := <<"enterprise-system">>,
            <<"payload">> := #{<<"origin">> := SystemOrigin}
        }},
        msg_journal_c2c_delivery:replay_envelope(
            22, Admitted(System, <<"enterprise-system">>, SystemOrigin), 43
        )
    ),
    %% 归属与正文 origin 必须说同一个人：多一个键、换一种身份、换一个来源都拒绝。
    lists:foreach(
        fun({Attribution, Id, Origin}) ->
            ?assertEqual(
                {error, unsupported_committed_delivery},
                msg_journal_c2c_delivery:replay_envelope(22, Admitted(Attribution, Id, Origin), 43)
            )
        end,
        [
            {Application, <<"with-user">>, ApplicationOrigin#{<<"sender_user_id">> => Principal}},
            {System, <<"cross-kind">>, ApplicationOrigin},
            {Application, <<"cross-source">>, ApplicationOrigin#{<<"application_id">> => 9}},
            {System, <<"no-name">>, SystemOrigin#{<<"system_display_name">> => <<>>}}
        ]
    ).
