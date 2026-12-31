-module(msg_c2c_attachment_wake_tests).
-include_lib("eunit/include/eunit.hrl").
-include("msg_c2c_journal_fixture.hrl").

attachment_wake_test_() ->
    [{atom_to_list(Kind) ++ " " ++ binary_to_list(Type),
      pure_mock_fixture:isolated(fun() -> check(Kind, Type, Count) end)}
     || {Kind, Type, Count} <- [
        {new, <<"image">>, 1}, {new, <<"file">>, 1}, {new, <<"text">>, 0},
        {new, <<"talk_record_card">>, 0}, {failed, <<"image">>, 0},
        {duplicate, <<"image">>, 0}, {duplicate, <<"file">>, 0}
    ]].

check(Kind, Type, Count) ->
    Partition = c2c_wal_partition(),
    Id = <<"attachment-wake">>,
    Key = msg_journal_writer:c2c_idempotency_key(123, <<"server-device">>, Id),
    Result = case Kind of failed -> {error, outcome_unknown}; _ -> {ok, Kind, Partition, 1} end,
    Base = c2c_journal_mecks(#{append_result => Result, peer_checks => [], agent_reply => false}),
    {value, {_, Writer}, Rest} = lists:keytake(msg_journal_writer, 1, Base),
    Mocks = [
        {msg_journal_writer, [
            {c2c_idempotency_key, 3, fun(_, _, _) -> Key end},
            {c2c_partition_key, 2, fun(123, 456) -> Partition end} | Writer
        ]},
        {msg_rate_logic, [{check_and_record, 1, fun(_) -> ok end}]},
        {msg_c2c_image_logic, [{admit, 3, fun(_, _, _) -> true end}]},
        {msg_journal_projector, [{file_committed, 2, fun(_, _) -> ok end}]}
        | Rest
    ],
    pure_mock_fixture:with_mocks(Mocks, fun() ->
        Data = case Type of
            <<"talk_record_card">> -> message_ds:stamp_sender_device(
                c2c_wal_card_data(), #{did => <<"server-device">>, dtype => <<"android">>}
            );
            _ -> (c2c_wal_stamped())#{<<"msg_type">> => Type}
        end,
        Reply = msg_c2c_logic:c2c(Id, 123, Data),
        case Kind of
            failed -> assert_service_unavailable(Id, Reply);
            _ -> ?assertEqual(ok, Reply), receive_journal_ack(Id)
        end,
        assert_no_journal_ack(),
        assert_lease_checked(),
        ?assertEqual(1, meck:num_calls(msg_journal_writer, append_context_with_lease, 4)),
        ?assertEqual(Count, meck:num_calls(msg_journal_projector, file_committed, 2)),
        ?assertEqual(Count, meck:num_calls(msg_journal_projector, file_committed, [Partition, 1])),
        New = case Kind of new -> 1; _ -> 0 end,
        ?assertEqual(New, meck:num_calls(billing_meter, meter, 2)),
        ?assertEqual(New, meck:num_calls(msg_journal_c2c_delivery, after_append, 3))
    end).
