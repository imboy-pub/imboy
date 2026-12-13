-module(msg_journal_cs_device_ack_projection_tests).
-include_lib("eunit/include/eunit.hrl").

verified_receipt_projects_exact_device_test() ->
    pure_mock_fixture:run(fun() ->
        Target = <<"fenced-event:", (binary:copy(<<"1">>, 64))/binary>>,
        Scope = <<"cs-conversation:11:22:33">>,
        Payload = term_to_binary(
            {cs_device_ack_v1, <<"tenant">>, Scope, 44, 55, <<"device">>, Target, 2, 66, 77}, [
                deterministic, {minor_version, 2}
            ]
        ),
        Id = <<"cs-device-ack:", (binary:copy(<<"2">>, 64))/binary>>,
        Partition = <<"csack:scope">>,
        Event = #{
            event_id => Id,
            idempotency_key => Id,
            partition_key => Partition,
            partition_seq => 1,
            event_type => <<"sync.cs_device_ack.v1">>,
            schema_version => 1,
            producer_id => <<"55">>,
            payload => Payload,
            accepted_at_ms => 123456
        },
        pure_mock_fixture:with_mocks(
            [
                {elib_pg, [{abort, 1, fun(Failure) -> meck:passthrough([Failure]) end}]},
                {imboy_journal, [
                    {fenced_event_partition, 2, fun(<<"tenant">>, ScopeArg) when
                        ScopeArg =:= Scope
                    ->
                        <<"fenced:scope">>
                    end},
                    {verify_cs_device_ack, 2, fun(Receipt, Timeout) when Timeout > 0 ->
                        case Receipt =:= Event of
                            true -> {ok, ok, leader};
                            false -> {ok, {error, provenance_mismatch}, leader}
                        end
                    end}
                ]},
                {eb_tsid, [{new_id, 1, fun(enterprise_message_delivery) -> 99 end}]},
                {eb_pg_store, [
                    {project_delivery_ack_in, 4, fun(
                        conn,
                        11,
                        22,
                        #{
                            id := 99,
                            conversation_id := 33,
                            message_id := 66,
                            recipient := {identity, 77},
                            device_id := <<"device">>,
                            accepted_at_ms := 123456
                        }
                    ) ->
                        ok
                    end}
                ]}
            ],
            fun() ->
                ok = application:set_env(imboy, journal_lease_tenant, {dedicated, <<"tenant">>}),
                ?assertEqual(
                    ok, msg_journal_cs_device_ack_projection:project(conn, Partition, 1, Event)
                ),
                ?assertThrow(
                    {rollback, {cs_device_ack_projection_failed, cs_ack_provenance_unverified}},
                    msg_journal_cs_device_ack_projection:project(conn, Partition, 1, Event#{
                        accepted_at_ms := 123457
                    })
                ),
                ?assertThrow(
                    {rollback, {cs_device_ack_projection_failed, invalid_cs_ack_payload}},
                    msg_journal_cs_device_ack_projection:project(conn, Partition, 1, Event#{
                        payload := <<Payload/binary, 0>>
                    })
                ),
                ?assertEqual(1, meck:num_calls(eb_pg_store, project_delivery_ack_in, 4))
            end
        )
    end).
