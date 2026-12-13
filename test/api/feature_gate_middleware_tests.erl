-module(feature_gate_middleware_tests).

-include_lib("eunit/include/eunit.hrl").
-include("eunit_setup.hrl").

base_route_passes_without_feature_test() ->
    Req = #{request => base},
    Env = #{handler_opts => #{action => show}},
    ?assertEqual({ok, Req, Env}, feature_gate_middleware:execute(Req, Env)).

rtc_room_join_uses_authenticated_journal_authority_test_() ->
    ?WITH_MECKS(
        [{imboy_feature, [{ensure_enabled, 2, fun(_, rtc) -> {error, blocked_req} end}]}],
        fun() ->
            Req = #{method => <<"POST">>},
            Opts = #{action => join, jwt_purpose => rtc_native, required_feature => rtc},
            Env = #{handler => rtc_room_handler, handler_opts => Opts},
            Identity = #{
                current_uid => 1, auth_did => <<"device">>, journal_session_id => <<"session">>
            },
            Authenticated = Env#{handler_opts := Opts#{rtc_journal_identity => Identity}},
            ?assertEqual(
                {ok, Req, Authenticated}, feature_gate_middleware:execute(Req, Authenticated)
            ),
            ?assertEqual(0, meck:num_calls(imboy_feature, ensure_enabled, 2)),
            ?assertEqual({stop, blocked_req}, feature_gate_middleware:execute(Req, Env)),
            ?assertEqual(
                {stop, blocked_req},
                feature_gate_middleware:execute(Req, Authenticated#{handler := live_room_handler})
            )
        end
    ).

wal_channel_publish_uses_authenticated_authority_test() ->
    pure_mock_fixture:run(fun() ->
        pure_mock_fixture:with_mocks(
            [{imboy_feature, [{ensure_enabled, 2, fun(_, channel) -> {error, blocked_req} end}]}],
            fun() ->
                Req = #{method => <<"POST">>},
                Opts = #{action => publish_message, required_feature => channel},
                Env = #{handler => channel_handler, handler_opts => Opts},
                Device = #{
                    current_uid => 1, auth_did => <<"device">>, journal_session_id => <<"session">>
                },
                Bound = Env#{handler_opts := Opts#{journal_http_auth => Device}},
                ?assertEqual({ok, Req, Bound}, feature_gate_middleware:execute(Req, Bound)),
                ?assertEqual(0, meck:num_calls(imboy_feature, ensure_enabled, 2)),
                ?assertEqual({stop, blocked_req}, feature_gate_middleware:execute(Req, Env)),
                Different = Bound#{
                    handler_opts := Opts#{action := create, journal_http_auth => Device}
                },
                ?assertEqual({stop, blocked_req}, feature_gate_middleware:execute(Req, Different))
            end
        )
    end).

enabled_feature_passes_test_() ->
    ?WITH_MECKS(
        [
            {imboy_feature, [
                {ensure_enabled, 2, fun(_Req, channel) -> ok end}
            ]}
        ],
        fun() ->
            Req = #{request => channel},
            Env = #{handler_opts => #{required_feature => channel}},
            ?assertEqual({ok, Req, Env}, feature_gate_middleware:execute(Req, Env))
        end
    ).

disabled_feature_stops_test_() ->
    ?WITH_MECKS(
        [
            {imboy_feature, [
                {ensure_enabled, 2, fun(_Req, channel) -> {error, blocked_req} end}
            ]}
        ],
        fun() ->
            Env = #{handler_opts => #{required_feature => channel}},
            ?assertEqual({stop, blocked_req}, feature_gate_middleware:execute(#{}, Env))
        end
    ).

bot_send_uses_handler_authority_test_() ->
    ?WITH_MECKS(
        [{imboy_feature, [{ensure_enabled, 2, fun(_, bot_webhook) -> {error, blocked_req} end}]}],
        fun() ->
            Req = #{method => <<"POST">>},
            Opts = #{action => send_message, required_feature => bot_webhook},
            Env = #{handler => bot_handler, handler_opts => Opts},
            ?assertEqual({ok, Req, Env}, feature_gate_middleware:execute(Req, Env)),
            ?assertEqual(0, meck:num_calls(imboy_feature, ensure_enabled, 2)),
            Manage = Env#{handler_opts := Opts#{action := disable}},
            ?assertEqual({stop, blocked_req}, feature_gate_middleware:execute(Req, Manage))
        end
    ).

owned_cs_send_uses_only_committed_snapshot_test() ->
    pure_mock_fixture:run(fun() ->
        pure_mock_fixture:with_mocks(
            [
                {imboy_feature, [
                    {compiled, 1, fun(Feature) ->
                        lists:member(Feature, [enterprise_business, customer_service])
                    end},
                    {ensure_enabled, 2, fun(_, Feature) when
                        Feature =:= enterprise_business; Feature =:= customer_service
                    ->
                        {error, ordinary}
                    end}
                ]},
                {imboy_policy, [{cached_effective_features, 0, fun() -> get(cs_snapshot) end}]},
                {elib_response, [
                    {error, 3, fun(_, _, _) -> disabled end},
                    {error_with_status, 4, fun(_, 503, _, 503) -> retryable end}
                ]}
            ],
            fun() ->
                Req = #{method => <<"POST">>},
                Opts = #{
                    action => conversation_messages,
                    auth_context => enterprise_member,
                    required_feature => enterprise_business,
                    cs_owned_send => {{11, 22, 33}, #{}},
                    journal_http_auth => #{
                        current_uid => 44,
                        auth_did => <<"did">>,
                        journal_session_id => <<"sid">>
                    }
                },
                Env = #{handler => eb_tenant_handler, handler_opts => Opts},
                put(cs_snapshot, {ok, #{enterprise_business => true, customer_service => true}}),
                ?assertEqual({ok, Req, Env}, feature_gate_middleware:execute(Req, Env)),
                put(cs_snapshot, {ok, #{enterprise_business => true, customer_service => false}}),
                ?assertEqual({stop, disabled}, feature_gate_middleware:execute(Req, Env)),
                put(cs_snapshot, {error, policy_snapshot_unavailable}),
                ?assertEqual({stop, retryable}, feature_gate_middleware:execute(Req, Env)),
                ?assertEqual(0, meck:num_calls(imboy_feature, ensure_enabled, 2)),
                ?assertEqual(
                    {stop, ordinary},
                    feature_gate_middleware:execute(Req#{method := <<"GET">>}, Env)
                ),
                ?assertEqual(
                    {stop, ordinary},
                    feature_gate_middleware:execute(
                        Req,
                        Env#{handler_opts := maps:remove(journal_http_auth, Opts)}
                    )
                ),
                Widget = #{
                    handler => cs_widget_handler,
                    handler_opts => #{
                        action => widget_session_messages, required_feature => customer_service
                    }
                },
                ?assertEqual({stop, retryable}, feature_gate_middleware:execute(Req, Widget)),
                put(cs_snapshot, {ok, #{enterprise_business => true}}),
                ?assertEqual({stop, disabled}, feature_gate_middleware:execute(Req, Widget)),
                put(cs_snapshot, {ok, #{enterprise_business => true, customer_service => true}}),
                ?assertEqual({ok, Req, Widget}, feature_gate_middleware:execute(Req, Widget)),
                WidgetGet = Req#{method := <<"GET">>},
                ?assertEqual(
                    {ok, WidgetGet, Widget}, feature_gate_middleware:execute(WidgetGet, Widget)
                ),
                ?assertEqual(
                    {stop, ordinary},
                    feature_gate_middleware:execute(
                        WidgetGet,
                        Widget#{
                            handler_opts := #{
                                action => widget_session_events,
                                required_feature => customer_service
                            }
                        }
                    )
                ),
                ?assertEqual(
                    {stop, ordinary},
                    feature_gate_middleware:execute(Req#{method := <<"PATCH">>}, Widget)
                )
            end
        )
    end).
