-module(msg_c2c_journal_ack_timestamp_tests).
-include_lib("eunit/include/eunit.hrl").
-include("msg_c2c_journal_fixture.hrl").

%% Same source server RFC3339 time yields identical wire/event timestamp; local
%% numeric ACK projection is not serialized into canonical event/idempotency.
valid_server_timestamp_keeps_canonical_event_test_() ->
    MsgId = <<"ack-ts-valid">>,
    timestamp_case(MsgId, fun() ->
        ?assertEqual(ok, msg_c2c_logic:c2c(MsgId, 123, c2c_wal_stamped())),
        Ack = receive_journal_ack(MsgId),
        assert_lease_checked(),
        Context = meck:capture(1, msg_journal_writer, append_context_with_lease, 4, 1),
        ServerTs = maps:get(server_ts, Context),
        ?assertEqual(elib_dt:rfc3339_to(ServerTs, millisecond), maps:get(<<"server_ts">>, Ack)),
        ?assertEqual(maps:get(server_ts_ms, Context), maps:get(<<"server_ts">>, Ack)),
        ?assertEqual(msg_journal_c2c_event:encode(maps:remove(server_ts_ms, Context)),
                     msg_journal_c2c_event:encode(Context))
    end).

%% The valid talk-record card uses the same local ACK time projection and
%% must retain its exact canonical event bytes and existing lease boundary.
valid_card_timestamp_keeps_canonical_event_test_() ->
    MsgId = <<"ack-ts-card">>,
    timestamp_case(MsgId, fun() ->
        Stamped = message_ds:stamp_sender_device(
            c2c_wal_card_data(), #{did => <<"server-device">>, dtype => <<"android">>}
        ),
        ?assertEqual(ok, msg_c2c_logic:c2c(MsgId, 123, Stamped)),
        Ack = receive_journal_ack(MsgId),
        assert_lease_checked(),
        Context = meck:capture(1, msg_journal_writer, append_context_with_lease, 4, 1),
        ?assertEqual(<<"talk_record_card">>, maps:get(msg_type, Context)),
        ServerTs = maps:get(server_ts, Context),
        ?assertEqual(elib_dt:rfc3339_to(ServerTs, millisecond), maps:get(<<"server_ts">>, Ack)),
        ?assertEqual(maps:get(server_ts_ms, Context), maps:get(<<"server_ts">>, Ack)),
        ?assertEqual(msg_journal_c2c_event:encode(maps:remove(server_ts_ms, Context)),
                     msg_journal_c2c_event:encode(Context))
    end).

%% The server clock formatter is internal. If it ever returns an invalid
%% timestamp, reject before durable append instead of emitting a noninteger ACK.
invalid_server_timestamp_no_accept_no_ack_test_() ->
    MsgId = <<"ack-ts-invalid">>,
    timestamp_case(MsgId, fun() ->
        Owner = self(),
        ok = meck:new(elib_dt, [passthrough, no_link]),
        try
            ok = meck:expect(elib_dt, now, fun() ->
                case self() =:= Owner of
                    true -> <<"invalid-server-time">>;
                    false -> meck:passthrough([])
                end
            end),
            assert_service_unavailable(MsgId, msg_c2c_logic:c2c(MsgId, 123, c2c_wal_stamped())),
            ?assertEqual(0, meck:num_calls(msg_journal_writer, append_context_with_lease, 4)),
            ?assertEqual(0, meck:num_calls(billing_meter, meter, 2)),
            ?assertEqual(0, meck:num_calls(msg_journal_c2c_delivery, after_append, 3))
        after
            meck:unload(elib_dt)
        end
    end).

%% Like msg_c2c_attachment_wake_tests, own a fresh peer and mock only the
%% established WAL transport/rate seams. No app/PG boot or swallowed real call.
timestamp_case(MsgId, Fun) ->
    pure_mock_fixture:isolated(fun() ->
        Partition = c2c_wal_partition(),
        Key = msg_journal_writer:c2c_idempotency_key(123, <<"server-device">>, MsgId),
        Base = c2c_journal_mecks(#{peer_checks => [], agent_reply => false}),
        {value, {_, Writer}, Rest} = lists:keytake(msg_journal_writer, 1, Base),
        Mocks = [
            {msg_journal_writer, [
                {c2c_idempotency_key, 3, fun(_, _, _) -> Key end},
                {c2c_partition_key, 2, fun(123, 456) -> Partition end} | Writer
            ]},
            {msg_rate_logic, [{check_and_record, 1, fun(_) -> ok end}]}
            | Rest
        ],
        pure_mock_fixture:with_mocks(Mocks, Fun)
    end).
