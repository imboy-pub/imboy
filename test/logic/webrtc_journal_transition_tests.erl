-module(webrtc_journal_transition_tests).
-include_lib("eunit/include/eunit.hrl").

commit_only_transition_metadata_test_() ->
    {timeout, 30, fun() -> pure_mock_fixture:run(fun commit_only_transition_metadata/0) end}.

commit_only_transition_metadata() ->
    Now = erlang:system_time(millisecond),
    P = <<"rtc:12">>,
    Mocks = [
        {msg_journal_auth_lease, [
            {verify, 3, fun(lease, #{current_uid := 10}, {webrtc, 20, <<"call">>}) ->
                {ok, #{
                    tenant => <<"test">>, actor => 10, subject => 20, expires_at_ms => Now + 30000
                }}
            end}
        ]},
        {imboy_journal, [
            {rtc_partition, 3, fun(<<"test">>, 10, 20) -> P end},
            {read_partition_page, 4, fun(P0, 5, 2, 5000) when P0 =:= P ->
                {ok, {ok, get(rtc_fixture_page)}, leader}
            end},
            {append_rtc_signal, 4, fun(
                #{payload := Payload, event_id := Id, partition_key := Partition} = Event,
                4,
                _,
                5000
            ) ->
                ?assertEqual(P, Partition),
                ?assertEqual(nomatch, binary:match(Payload, <<"fixture-media">>)),
                ?assertMatch(
                    #{<<"call_key">> := <<_:512>>, <<"action">> := <<"offer">>},
                    jsone:decode(Payload)
                ),
                ?assertNot(maps:is_key(<<"call_id">>, jsone:decode(Payload))),
                put(committed_rtc_fixture, Event),
                {ok, {ok, committed, Id, Partition, 5}, leader}
            end}
        ]}
    ],
    pure_mock_fixture:with_mocks(Mocks, fun() ->
        Socket = #{current_uid => 10},
        Data = #{
            <<"type">> => <<"WEBRTC_OFFER">>,
            <<"id">> => <<"call">>,
            <<"ts">> => Now,
            <<"payload">> => #{<<"sdp">> => <<"fixture-media">>}
        },
        Cursor = (webrtc_journal_transition:cursor(<<"test">>, 10, 20, <<"call">>))#{sequence := 4},
        {ok, 5, Next} = webrtc_journal_transition:commit(lease, Socket, 20, Data, Cursor, 5000),
        duplicate = webrtc_journal_transition:commit(
            lease, Socket, 20, Data, Cursor#{sequence := 5, call := Next}, 5000
        ),
        {error, service_unavailable} =
            webrtc_journal_transition:commit(
                lease, Socket, 20, Data, Cursor#{call_id := <<"other">>}, 5000
            ),
        ?assertEqual(1, meck:num_calls(imboy_journal, append_rtc_signal, 4)),
        Stored = (get(committed_rtc_fixture))#{partition_seq => 5},
        V = jsone:decode(maps:get(payload, Stored)),
        Ended = Stored#{
            partition_seq := 6,
            payload := jsone:encode(V#{
                <<"action">> := <<"bye">>, <<"digest">> := binary:encode_hex(<<7:256>>)
            })
        },
        ?assertMatch(
            {ok, #{sequence := 6, call := #{phase := ended}}},
            webrtc_journal_transition:replay(Cursor, [Stored, Ended])
        ),
        ?assertEqual(
            {error, partition_sequence_gap}, webrtc_journal_transition:replay(Cursor, [Ended])
        ),
        put(rtc_fixture_page, [Stored, Ended]),
        ?assertMatch(
            {ok, #{sequence := 6, call := #{phase := ended}}, 2},
            webrtc_journal_transition:read_page(Cursor, 2, 5000)
        ),
        ?assertEqual(
            {error, invalid_transition_event},
            webrtc_journal_transition:replay(Cursor, [Stored#{producer_id := <<"999">>}])
        ),
        DifferentPeer = Stored#{payload := jsone:encode(V#{<<"peer">> := 999})},
        ?assertEqual(
            {error, invalid_transition_event},
            webrtc_journal_transition:replay(Cursor, [DifferentPeer])
        ),
        OtherCall = Stored#{
            partition_seq := 6,
            payload := jsone:encode(V#{
                <<"call_key">> := binary:encode_hex(<<999:256>>)
            })
        },
        ?assertMatch(
            {ok, #{sequence := 7, call := #{phase := ended}}},
            webrtc_journal_transition:replay(Cursor, [Stored, OtherCall, Ended#{partition_seq := 7}])
        ),
        ?assertEqual(
            {error, invalid_transition_event},
            webrtc_journal_transition:replay(Cursor, [Stored, Ended, Stored#{partition_seq := 7}])
        )
    end).
