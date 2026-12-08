-module(msg_journal_c2c_delivery_tests).
-include_lib("eunit/include/eunit.hrl").
-export([wal_drill/1]).

retained_wal_online_attempt_test_() ->
    {timeout, 45, fun() ->
        Paths = [filename:absname(P) || P <- code:get_path(), filelib:is_dir(P)],
        Opts = #{connection => standard_io, args => ["+S", "2", "-pa" | lists:reverse(Paths)]},
        Dir = filename:join(
            "/tmp",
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
            }}
        ]
    ),
    %% PG30 残余收口（quote/burn realtime 投递面）：reply/quote 与 burn
    %% 形态放行进 notify——在线实时投递不再对停库期提交的富元数据缺席。
    DeliveryFaces = [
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
        {<<"burn-fresh">>, #{expire_at => <<"2026-12-05T01:00:00.123Z">>}}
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
    _ = imboy_journal:checkpoint(<<"inbox-test">>, Partition, 8),
    ?assertEqual(
        {error, {committed_delivery_unavailable, not_found}},
        msg_journal_c2c_delivery:after_append(Fresh, Event, Mapping)
    ),
    no_offer().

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
