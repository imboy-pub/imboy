-module(webrtc_signal_tests).
-include_lib("eunit/include/eunit.hrl").

trusted_identity_and_retry_digest_test() ->
    Data = #{
        <<"id">> => <<"call-one">>,
        <<"type">> => <<"webrtc_track_state">>,
        <<"ts">> => 50000,
        <<"from">> => <<"untrusted">>,
        <<"to">> => <<"untrusted">>,
        <<"payload">> => #{<<"video">> => false}
    },
    {ok, #{digest := Digest, frame := Frame}} = webrtc_signal:normalize(10, 20, Data, 50002),
    ?assertMatch(
        #{<<"from">> := <<"10">>, <<"to">> := <<"20">>, <<"type">> := <<"WEBRTC_TRACK_STATE">>},
        Frame
    ),
    ?assertMatch({ok, #{digest := Digest}}, webrtc_signal:normalize(10, 20, Data, 50003)),
    {ok, #{digest := Later}} = webrtc_signal:normalize(10, 20, Data#{<<"ts">> := 50004}, 50005),
    ?assertNotEqual(Digest, Later).

legacy_timestamp_and_staleness_test() ->
    Data = #{
        <<"id">> => <<"call-one">>,
        <<"type">> => <<"WEBRTC_CANDIDATE">>,
        <<"created_at">> => 50000,
        <<"payload">> => #{}
    },
    ?assertMatch({ok, #{action := candidate}}, webrtc_signal:normalize(10, 20, Data, 51000)),
    ?assertEqual({error, stale_signal}, webrtc_signal:normalize(10, 20, Data, 80001)),
    ?assertEqual({error, stale_signal}, webrtc_signal:normalize(10, 20, Data, 44999)),
    ?assertEqual(
        {error, invalid_signal},
        webrtc_signal:normalize(10, 20, Data#{<<"type">> := <<"WEBRTC_UNKNOWN">>}, 50000)
    ).
