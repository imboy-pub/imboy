-module(msg_journal_cs_history_splice_tests).
-include_lib("eunit/include/eunit.hrl").

bounded_cursor_and_tombstones_test() ->
    fixture(fun() ->
        ?assertEqual(
            {ok, #{
                messages => [],
                tombstones => [
                    #{id => 94, partition_seq => 4, status => <<"expired">>},
                    #{id => 95, partition_seq => 5, status => <<"hidden">>}
                ],
                next_after_seq => 5,
                through_seq => 9,
                has_more => true
            }},
            read()
        ),
        ?assertEqual(2, meck:num_calls(imboy_journal, cs_widget_replay, 3)),
        ?assertEqual(1, meck:num_calls(cs_pg_journal_history, read, 6))
    end).

reject_old_proof_after_pg_read_test() ->
    fixture(fun() ->
        put(scenario, revoked),
        ?assertEqual({error, revision_precondition_failed}, read()),
        ?assertEqual(1, meck:num_calls(cs_pg_journal_history, read, 6))
    end).

no_query_without_gap_and_no_cursor_on_missing_test() ->
    fixture(fun() ->
        put(scenario, intact),
        ?assertEqual({error, cs_history_gap_unverified}, read()),
        ?assertEqual(0, meck:num_calls(cs_pg_journal_history, read, 6)),
        put(scenario, missing),
        ?assertEqual({error, {cs_pg_history_mapping_missing, 4}}, read())
    end).

retained_boundary_and_unavailable_pg_test() ->
    fixture(fun() ->
        put(scenario, partial),
        ?assertEqual(
            {ok, #{
                messages => [],
                tombstones => [
                    #{id => 94, partition_seq => 4, status => <<"expired">>}
                ],
                next_after_seq => 4,
                through_seq => 9,
                has_more => true
            }},
            read()
        ),
        put(scenario, pg_down),
        ?assertEqual({error, cs_pg_history_unavailable}, read())
    end).

read() ->
    msg_journal_cs_history_splice:read(
        {widget, 0, 77, 66, <<"fixture">>},
        #{after_seq => 3, through_seq => 9, limit => 2}
    ).

fixture(Work) ->
    Scope = <<"cs-conversation:11:22:33">>,
    Partition = <<"fenced:", (binary:copy(<<"A">>, 64))/binary>>,
    Event = <<"fenced-event:", (binary:copy(<<"B">>, 64))/binary>>,
    Proof = #{tenant => <<"tenant">>},
    Fence = [{Scope, 1, <<"fixture">>}],
    pure_mock_fixture:run(fun() ->
        pure_mock_fixture:with_mocks(
            [
                {imboy_policy, [
                    {cached_effective_features, 0, fun() ->
                        {ok, #{enterprise_business => true, customer_service => true}}
                    end}
                ]},
                {msg_journal_projector, [{timeout_ms, 0, fun() -> 5000 end}]},
                {msg_journal_cs_widget_authority, [
                    {owned_context, 4, fun(read, 77, 66, <<"fixture">>) ->
                        {ok, #{
                            scope => {11, 22, 33},
                            contact_id => 45,
                            proof => Proof,
                            expected_revisions => Fence
                        }}
                    end}
                ]},
                {imboy_journal, [
                    {fenced_event_partition, 2, fun(<<"tenant">>, Key) when Key =:= Scope ->
                        Partition
                    end},
                    {cs_widget_replay, 3, fun(
                        #{
                            scope := Key,
                            session_id := 66,
                            expected_revisions := F,
                            after_seq := 3,
                            through_seq := 9,
                            limit := 2
                        },
                        P,
                        Remaining
                    ) when
                        Key =:= Scope, F =:= Fence, P =:= Proof, Remaining > 0
                    ->
                        case {get(scenario), get(pg_read)} of
                            {revoked, true} -> {ok, {error, revision_precondition_failed}, leader};
                            {intact, _} -> {ok, {ok, #{}}, leader};
                            {partial, _} -> {ok, {error, {sequence_reclaimed, 4}}, leader};
                            _ -> {ok, {error, {sequence_reclaimed, 7}}, leader}
                        end
                    end}
                ]},
                {cs_pg_journal_history, [
                    {read, 6, fun({11, 22, 33}, 66, PartitionKey, 4, Last, Deadline) when
                        PartitionKey =:= Partition
                    ->
                        ?assert(imboy_dependency_guard:remaining_ms(Deadline) =< 1500),
                        put(pg_read, true),
                        case get(scenario) of
                            missing ->
                                {error, {cs_pg_history_mapping_missing, 4}};
                            pg_down ->
                                {error, cs_pg_history_unavailable};
                            _ ->
                                {ok,
                                    lists:sublist(
                                        [
                                            #{
                                                <<"seq">> => 4,
                                                <<"message_id">> => 94,
                                                <<"journal_event_id">> => Event,
                                                <<"status">> => <<"expired">>,
                                                <<"sender_type">> => <<"contact">>,
                                                <<"sender_contact_id">> => 45
                                            },
                                            #{
                                                <<"seq">> => 5,
                                                <<"message_id">> => 95,
                                                <<"journal_event_id">> => Event,
                                                <<"status">> => <<"hidden">>,
                                                <<"sender_type">> => <<"business_identity">>
                                            }
                                        ],
                                        Last - 3
                                    )}
                        end
                    end}
                ]}
            ],
            Work
        )
    end).
