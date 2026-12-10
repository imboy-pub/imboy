-module(msg_journal_c2c_offline_tests).
-include_lib("eunit/include/eunit.hrl").

-define(P, <<"c2c:11:22">>).
-define(T, <<"pg30">>).

empty_filtered_page_advances_and_checks_live_lease_test_() ->
    ?_test(
        pure_mock_fixture:run(fun() ->
            Proof = #{actor => 22, tenant => ?T},
            Refs = [#{cursor => N, acknowledged => true} || N <- lists:seq(1, 64)],
            pure_mock_fixture:with_mocks(
                [
                    {msg_journal_ws_session, [
                        {proof, 1, fun(auth) -> {ok, Proof} end},
                        {same_authority, 2, fun(A, B) -> A =:= B end}
                    ]},
                    {imboy_journal, [
                        {c2c_replay_refs, 4, fun(P, 0, 64, _) when P =:= Proof ->
                            {ok, {ok, Refs, true}, leader}
                        end},
                        {check_session_lease, 2, fun(P, _) when P =:= Proof -> {ok, ok, leader} end}
                    ]}
                ],
                fun() ->
                    ?assertMatch(
                        {ok, #{
                            <<"list">> := [],
                            <<"has_more">> := true,
                            <<"next_cursor">> := <<"wal:64">>
                        }},
                        msg_journal_c2c_offline:page(auth, <<"wal:start">>, 1000)
                    ),
                    ?assertEqual(0, meck:num_calls(imboy_journal, get_event, 2))
                end
            )
        end)
    ).

continued_page_reads_exact_source_and_maps_sequence_test_() ->
    ?_test(
        pure_mock_fixture:run(fun() ->
            Proof = #{actor => 22, tenant => ?T},
            Ts = <<"2026-01-02T00:00:00.000Z">>,
            Body = jsone:encode(#{
                <<"peer_id">> => <<"22">>, <<"sender_did">> => <<"s">>, <<"text">> => <<"late">>
            }),
            {ok, #{event_id := Id} = Encoded} = msg_journal_c2c_event:encode(#{
                from_id => 11,
                to_id => 22,
                msg_id => <<"mid">>,
                sender_did => <<"s">>,
                msg_type => <<"text">>,
                action => <<>>,
                payload_json => Body,
                created_at => Ts,
                server_ts => Ts,
                accepted_at => Ts
            }),
            Event = Encoded#{event_type => <<"message.c2c.accepted">>, partition_seq => 3},
            Ref = #{
                cursor => 65,
                acknowledged => false,
                event_id => Id,
                partition_key => ?P,
                partition_seq => 3
            },
            pure_mock_fixture:with_mocks(
                [
                    {msg_journal_ws_session, [
                        {proof, 1, fun(auth) -> {ok, Proof} end},
                        {same_authority, 2, fun(A, B) -> A =:= B end}
                    ]},
                    {imboy_journal, [
                        {c2c_replay_refs, 4, fun(P, 64, 2, _) when P =:= Proof ->
                            {ok, {ok, [Ref], false}, leader}
                        end},
                        {get_event, 2, fun(EventId, _) when EventId =:= Id ->
                            {ok, {ok, Event}, leader}
                        end},
                        {partition_cutover, 2, fun(?P, _) ->
                            {ok,
                                {ok, #{tenant => ?T, journal_start_seq => 1, conv_start_seq => 100}},
                                leader}
                        end},
                        {check_session_lease, 2, fun(P, _) when P =:= Proof -> {ok, ok, leader} end}
                    ]}
                ],
                fun() ->
                    ?assertMatch(
                        {ok, #{
                            <<"list">> := [#{<<"id">> := <<"mid">>, <<"conv_seq">> := 102}],
                            <<"has_more">> := false,
                            <<"next_cursor">> := <<"wal:start">>
                        }},
                        msg_journal_c2c_offline:page(auth, <<"wal:64">>, 2)
                    )
                end
            )
        end)
    ).

http_offline_uses_wal_when_pg_unavailable_test_() ->
    ?_test(
        pure_mock_fixture:run(fun() ->
            Auth = #{current_uid => 22, auth_did => <<"dev">>},
            State = #{current_uid => 22, current_did => <<"dev">>, journal_http_auth => Auth},
            Page = #{<<"list">> => [#{<<"id">> => <<"mid">>}]},
            pure_mock_fixture:with_mocks(
                [
                    {cowboy_req, [
                        {parse_qs, 1, fun(_) ->
                            [
                                {<<"c2c_last_msg_at">>, <<"999999999999">>},
                                {<<"c2c_cursor">>, <<"wal:start">>}
                            ]
                        end}
                    ]},
                    {elib_param, [{int, 3, fun(limit, _, 1000) -> {ok, 1} end}]},
                    {elib_response, [{success, 2, fun(_, Payload) -> Payload end}]},
                    {msg_journal_c2c_offline, [
                        {page, 3, fun(A, <<"wal:start">>, 1) when A =:= Auth -> {ok, Page} end}
                    ]},
                    {msg_journal_c2g_offline, [
                        {page, 3, fun(A, <<>>, 1) when A =:= Auth -> {ok, #{}} end}
                    ]},
                    {healthz_handler, [{probe_db, 1, fun(_) -> false end}]},
                    {messaging_logic, []}
                ],
                fun() ->
                    ?assertEqual(
                        #{
                            <<"c2c">> => Page,
                            <<"c2g">> => #{},
                            <<"unavailable_types">> => [<<"s2c">>]
                        },
                        msg_handler:offline(#{}, State)
                    )
                end
            )
        end)
    ).
