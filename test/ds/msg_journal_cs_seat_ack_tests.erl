-module(msg_journal_cs_seat_ack_tests).
-include_lib("eunit/include/eunit.hrl").

current_owner_and_device_bind_the_exact_message_test() ->
    fixture(fun() ->
        ?assertEqual(
            {ok, #{
                accepted => true,
                delivery_only => true,
                ack_event_id => <<"ack">>,
                ack_partition_seq => 7
            }},
            ack(params())
        ),
        ?assertEqual(1, meck:num_calls(imboy_journal, append_cs_device_ack, 3))
    end).

invalid_target_device_or_recipient_cannot_write_test() ->
    fixture(fun() ->
        ?assertEqual(
            {error, {invalid_argument, wal_ack_target}}, ack((params())#{device_id := <<"other">>})
        ),
        ?assertEqual(
            {error, {invalid_argument, wal_ack_target}}, ack(maps:remove(target_event_id, params()))
        ),
        ?assertEqual(
            {error, cs_conversation_seat_mismatch},
            ack((params())#{recipient_ref := <<"identity:959">>})
        ),
        ?assertEqual(0, meck:num_calls(imboy_journal, append_cs_device_ack, 3))
    end).

retained_legacy_source_is_resubmitted_to_ra_test() ->
    fixture(fun() ->
        put(legacy_source_required, true),
        ?assertMatch({ok, #{accepted := true}}, ack(params())),
        ?assertEqual(2, meck:num_calls(imboy_journal, append_cs_device_ack, 3)),
        ?assertEqual(1, meck:num_calls(imboy_journal, read_partition_page, 4))
    end).

ack(Params) -> msg_journal_cs_seat_ack:ack({11, 22, 33}, #{auth_did => <<"device">>}, Params).

params() ->
    #{
        message_id => 99,
        target_event_id => <<"fenced-event:", (binary:copy(<<"A">>, 64))/binary>>,
        target_partition_seq => 19,
        device_id => <<"device">>,
        recipient_ref => <<"identity:55">>
    }.

fixture(Work) ->
    Scope = <<"cs-conversation:11:22:33">>,
    Proof = #{aud => session, actor => 44, tenant => <<"tenant">>, device => <<"device">>},
    Fences = [{Scope, 1, <<"fixture">>}],
    #{target_event_id := Event} = params(),
    Source = #{event_id => Event, partition_key => <<"origin">>, partition_seq => 19},
    pure_mock_fixture:run(fun() ->
        pure_mock_fixture:with_mocks(
            [
                {msg_journal_ws_session, [
                    {proof, 1, fun(#{auth_did := <<"device">>}) -> {ok, Proof} end}
                ]},
                {msg_journal_cs_send_authority, [
                    {resolve, 2, fun({11, 22, 33}, 44) ->
                        {ok, #{expected_revisions => Fences, session_id => 66, identity => 55}}
                    end}
                ]},
                {msg_journal_projector, [{timeout_ms, 0, fun() -> 500 end}]},
                {imboy_journal, [
                    {fenced_event_partition, 2, fun(<<"tenant">>, Key) when Key =:= Scope ->
                        <<"origin">>
                    end},
                    {read_partition_page, 4, fun(<<"origin">>, 19, 1, Remaining) when
                        Remaining > 0, Remaining =< 500
                    ->
                        {ok, {ok, [Source]}, leader}
                    end},
                    {append_cs_device_ack, 3, fun(
                        #{
                            scope := Key,
                            session_id := 66,
                            expected_revisions := Expected,
                            target_event_id := Id,
                            target_partition_seq := 19,
                            target_message_id := 99
                        } = Request,
                        P,
                        Remaining
                    ) when
                        Key =:= Scope,
                        Expected =:= Fences,
                        Id =:= Event,
                        P =:= Proof,
                        Remaining > 0,
                        Remaining =< 500
                    ->
                        case
                            {
                                get(legacy_source_required),
                                maps:get(legacy_target, Request, undefined)
                            }
                        of
                            {true, undefined} ->
                                {ok, {error, cs_ack_legacy_target_required}, leader};
                            {true, Source} ->
                                {ok, {ok, committed, <<"ack">>, <<"ack_partition">>, 7}, leader};
                            {undefined, undefined} ->
                                {ok, {ok, committed, <<"ack">>, <<"ack_partition">>, 7}, leader}
                        end
                    end}
                ]}
            ],
            fun() ->
                ok = application:set_env(imboy, journal_lease_tenant, {dedicated, <<"tenant">>}),
                Work()
            end
        )
    end).
