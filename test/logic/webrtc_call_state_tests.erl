-module(webrtc_call_state_tests).
-include_lib("eunit/include/eunit.hrl").

retries_and_terminal_state_test() ->
    Offer = digest(1),
    Call = webrtc_call_state:offer(10, 20, Offer, 1000, 60000),
    ?assertEqual(duplicate, webrtc_call_state:signal(Call, 10, offer, Offer, 1001)),
    ?assertEqual(
        {error, invalid_transition}, webrtc_call_state:signal(Call, 10, answer, digest(2), 1001)
    ),
    ?assertEqual({error, denied}, webrtc_call_state:signal(Call, 30, bye, digest(2), 1001)),
    ?assertEqual(
        {error, invalid_transition}, webrtc_call_state:signal(Call, 10, ringing, digest(6), 1001)
    ),
    {ok, Ringing} = webrtc_call_state:signal(Call, 20, ringing, digest(6), 1001),
    {ok, Active} = webrtc_call_state:signal(Ringing, 20, answer, digest(2), 1002),
    ?assertEqual(
        {error, invalid_transition}, webrtc_call_state:signal(Active, 20, ringing, digest(7), 1003)
    ),
    ?assertEqual(duplicate, webrtc_call_state:signal(Active, 20, answer, digest(2), 1003)),
    ?assertEqual(
        {error, invalid_transition}, webrtc_call_state:signal(Active, 20, answer, digest(3), 1003)
    ),
    {ok, Ended} = webrtc_call_state:signal(Active, 10, bye, digest(4), 1004),
    ?assertEqual(duplicate, webrtc_call_state:signal(Ended, 10, bye, digest(4), 1005)),
    ?assertEqual(
        {error, invalid_transition}, webrtc_call_state:signal(Ended, 20, candidate, digest(5), 1006)
    ),
    ?assertEqual({error, expired}, webrtc_call_state:signal(Ended, 10, offer, Offer, 60000)).

candidate_budget_does_not_block_answer_or_hangup_test() ->
    Call = webrtc_call_state:offer(10, 20, digest(0), 1000, 60000),
    Saturated = lists:foldl(
        fun(N, State) ->
            {ok, Next} = webrtc_call_state:signal(State, 10, candidate, digest(N), 1001),
            Next
        end,
        Call,
        lists:seq(1, 255)
    ),
    ?assertEqual(
        {error, capacity}, webrtc_call_state:signal(Saturated, 10, candidate, digest(256), 1002)
    ),
    {ok, #{phase := active} = Answered} = webrtc_call_state:signal(
        Saturated, 20, answer, digest(257), 1003
    ),
    ?assertMatch(
        {ok, #{phase := ended}}, webrtc_call_state:signal(Answered, 20, bye, digest(258), 1004)
    ).

digest(N) ->
    <<N:256>>.
