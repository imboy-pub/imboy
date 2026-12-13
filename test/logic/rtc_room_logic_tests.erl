-module(rtc_room_logic_tests).

-include_lib("eunit/include/eunit.hrl").

-define(SECRET, <<"testsecret_at_least_32_chars_long_x">>).

journal_room_grant_test_() ->
    {foreach, fun setup/0, fun cleanup/1, [
        fun grant_claims/0,
        fun wrong_connection_rejected/0,
        fun revoked_peer_rejected/0,
        fun missing_livekit_config_rejected/0
    ]}.

setup() ->
    Previous = application:get_env(imboy, livekit),
    application:set_env(imboy, livekit, #{
        ws_url => <<"wss://test.example.com/livekit">>,
        api_key => <<"testkey">>,
        api_secret => ?SECRET
    }),
    Modules = [msg_journal_auth_lease, webrtc_journal_transition, imboy_journal],
    lists:foreach(fun(Module) -> meck:new(Module, [passthrough]) end, Modules),
    {Previous, Modules}.

cleanup({Previous, Modules}) ->
    lists:foreach(fun meck:unload/1, Modules),
    case Previous of
        {ok, Value} -> application:set_env(imboy, livekit, Value);
        undefined -> application:unset_env(imboy, livekit)
    end.

grant_claims() ->
    Expiry = install_call(valid, ok),
    {ok, #{<<"token">> := Token, <<"room_name">> := Room}} = join(),
    {ok, Claims} = imboy_jwt:verify(Token, ?SECRET),
    ?assertEqual(<<"rtc_call_test-call">>, Room),
    ?assertEqual(<<"testkey">>, maps:get(<<"iss">>, Claims)),
    ?assertEqual(<<"1_device-a">>, maps:get(<<"sub">>, Claims)),
    ?assertEqual(Expiry div 1000, maps:get(<<"exp">>, Claims)),
    ?assertMatch(
        #{
            <<"room">> := Room,
            <<"roomJoin">> := true,
            <<"canPublish">> := true,
            <<"canSubscribe">> := true,
            <<"canPublishData">> := true
        },
        maps:get(<<"video">>, Claims)
    ).

wrong_connection_rejected() ->
    install_call(wrong, ok),
    ?assertEqual({error, service_unavailable}, join()),
    ?assertEqual(0, meck:num_calls(imboy_journal, check_rtc_delivery_leases, 4)).

revoked_peer_rejected() ->
    install_call(valid, {error, denied}),
    ?assertEqual({error, service_unavailable}, join()).

missing_livekit_config_rejected() ->
    install_call(valid, ok),
    application:unset_env(imboy, livekit),
    ?assertEqual({error, <<"livekit_not_configured">>}, join()).

join() ->
    rtc_room_logic:join_journal_call(
        <<"call">>,
        {#{current_uid => 1, auth_did => <<"device-a">>}, lease_a},
        {#{current_uid => 2}, lease_b},
        1000
    ).

install_call(Connection, CheckResult) ->
    Now = erlang:system_time(millisecond),
    Expiry = Now + 120000,
    A = proof(1, <<"device-a">>, Expiry + 10000),
    B = proof(2, <<"device-b">>, Expiry + 20000),
    meck:expect(msg_journal_auth_lease, verify, fun
        (lease_a, #{current_uid := 1}, {webrtc, 2, <<"call">>}) -> {ok, A};
        (lease_b, #{current_uid := 2}, {webrtc, 1, <<"call">>}) -> {ok, B}
    end),
    meck:expect(webrtc_journal_transition, cursor, fun(<<"tenant">>, 1, 2, <<"call">>) ->
        #{call_key => <<"test-call">>}
    end),
    Binding =
        case Connection of
            valid -> imboy_journal:rtc_connection_key(B);
            wrong -> undefined
        end,
    meck:expect(webrtc_journal_transition, restore_call, fun(_, _) ->
        {ok, #{
            sequence => 9,
            call => #{phase => active, expires_at => Expiry},
            rtc_connections => #{1 => imboy_journal:rtc_connection_key(A), 2 => Binding}
        }}
    end),
    meck:expect(imboy_journal, check_rtc_delivery_leases, fun(Sender, Recipient, 9, _) when
        Sender =:= A, Recipient =:= B
    ->
        {ok, CheckResult, leader}
    end),
    Expiry.

proof(Actor, Did, Expiry) ->
    #{
        tenant => <<"tenant">>,
        actor => Actor,
        device => Did,
        session => <<"session">>,
        expires_at_ms => Expiry
    }.
