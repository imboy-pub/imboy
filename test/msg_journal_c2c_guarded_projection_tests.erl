-module(msg_journal_c2c_guarded_projection_tests).
-include_lib("eunit/include/eunit.hrl").

guarded_projection_test_() ->
    pure_mock_fixture:isolated(fun guarded_projection/0).

guarded_projection() ->
    ok = meck:new(imboy_journal, [non_strict, no_link]),
    ok = meck:new(c2c_action_receipt_repo, [non_strict, no_link]),
    Partition = <<"c2cmut:11:12">>,
    Timestamp = 100000000,
    Payload = term_to_binary({{<<"t">>, 1, 11, 12, edit, <<"target">>, <<"request">>}, <<"new">>}),
    Hash = <<0:256>>,
    EventId = <<"c2cmut:", (binary:encode_hex(Hash))/binary>>,
    Receipt = <<"c2m:", (base64:encode(Hash, #{mode => urlsafe, padding => false}))/binary>>,
    Event = #{
        event_id => EventId,
        partition_key => Partition,
        partition_seq => 1,
        payload => Payload,
        accepted_at_ms => Timestamp
    },
    Project = fun() ->
        msg_journal_c2c_action_revoke_edit_projection:apply_guarded_event_tx(
            <<"consumer">>, conn, Partition, 1, Event
        )
    end,
    try
        ok = meck:expect(c2c_action_receipt_repo, project_action_tx, fun(
            conn,
            Key,
            <<"target">>,
            11,
            12,
            <<"edit">>,
            #{window_ms := 0, judged_at := Stamp},
            <<"new">>
        ) when Stamp =:= Timestamp, Key =:= Receipt ->
            {ok, new, #{}}
        end),
        ok = meck:expect(imboy_journal, verify_c2c_mutation, fun(_, _) ->
            {ok, {error, untrusted_c2c_mutation}, leader}
        end),
        ?assertEqual(ok, Project()),
        ?assertEqual(0, meck:num_calls(c2c_action_receipt_repo, project_action_tx, 8)),
        ok = meck:expect(imboy_journal, verify_c2c_mutation, fun(_, _) -> {error, timeout} end),
        ?assertThrow({rollback, {c2c_mutation_verification_failed, {error, timeout}}}, Project()),
        ?assertEqual(0, meck:num_calls(c2c_action_receipt_repo, project_action_tx, 8)),
        ok = meck:expect(imboy_journal, verify_c2c_mutation, fun(_, _) -> {ok, ok, leader} end),
        ?assertEqual(ok, Project()),
        ?assertEqual(1, meck:num_calls(c2c_action_receipt_repo, project_action_tx, 8))
    after
        meck:unload(c2c_action_receipt_repo),
        meck:unload(imboy_journal)
    end.

guarded_read_projects_entire_batch_under_checkpoint_transaction_test_() ->
    pure_mock_fixture:isolated(
        fun guarded_read_projects_entire_batch_under_checkpoint_transaction/0
    ).

guarded_read_projects_entire_batch_under_checkpoint_transaction() ->
    Modules = [imboy_journal, msg_read_repo, msg_journal_enterprise_read_stage],
    lists:foreach(fun(M) -> meck:new(M, [non_strict, no_link]) end, Modules),
    Partition = <<"c2cmut:12:11">>,
    Timestamp = 100000000,
    Targets = [<<"msg-1">>, <<"msg-2">>],
    Body = term_to_binary({{<<"t">>, 1, 12, 11, read, Targets, <<"request">>}, <<"reader-phone">>}),
    Event = #{
        event_id => <<"c2cmut:read">>,
        partition_key => Partition,
        partition_seq => 1,
        payload => Body,
        accepted_at_ms => Timestamp
    },
    Stamp = elib_dt:to_rfc3339(Timestamp),
    try
        ok = meck:expect(imboy_journal, verify_c2c_mutation, fun(_, _) -> {ok, ok, leader} end),
        ok = meck:expect(msg_read_repo, save_read_batch_tx, fun(
            conn, Ids, 11, 12, <<"reader-phone">>, Time
        ) when
            Time =:= Stamp, Ids =:= Targets
        ->
            {error, unavailable}
        end),
        ?assertThrow(
            {rollback, {c2c_read_projection_failed, unavailable}},
            msg_journal_c2c_action_revoke_edit_projection:apply_guarded_event_tx(
                <<"consumer">>, conn, Partition, 1, Event
            )
        ),
        ?assertEqual(1, meck:num_calls(msg_read_repo, save_read_batch_tx, 6)),
        ok = meck:expect(msg_read_repo, save_read_batch_tx, fun(_, _, _, _, _, _) -> ok end),
        ok = meck:expect(msg_journal_enterprise_read_stage, stage_read_tx, fun(
            conn, <<"c2cmut:read">>, Ids, 11, 12, _
        ) when
            Ids =:= Targets
        ->
            {error, outbox_unavailable}
        end),
        ?assertThrow(
            {rollback, {c2c_read_webhook_stage_failed, outbox_unavailable}},
            msg_journal_c2c_action_revoke_edit_projection:apply_guarded_event_tx(
                <<"consumer">>, conn, Partition, 1, Event
            )
        )
    after
        lists:foreach(fun meck:unload/1, Modules)
    end.

group_role_control_batch_requires_dedicated_transaction_test_() ->
    pure_mock_fixture:isolated(fun group_role_control_batch_requires_dedicated_transaction/0).

group_role_control_batch_requires_dedicated_transaction() ->
    Partition = <<"c2gctl:10">>,
    Consumer = <<"postgres-projector-v1">>,
    Role = #{event_type => <<"group.member.role.changed">>},
    Mute = #{event_type => <<"group.member.mute.changed">>},
    pure_mock_fixture:with_mocks(
        [
            {elib_pg, [{with_tx, 1, fun(_) -> ok end}]},
            {elib_pg_journal_role, [
                {with_journal_role_projection_tx, 1, fun(_) -> {error, dedicated_pool} end}
            ]}
        ],
        fun() ->
            ?assertEqual(
                {error, dedicated_pool},
                msg_journal_c2c_projector_callback:project_batch(Consumer, Partition, [Mute, Role])
            ),
            ?assertEqual(
                ok,
                msg_journal_c2c_projector_callback:project_batch(Consumer, Partition, [Mute])
            ),
            ?assertEqual(
                {error, dedicated_pool},
                msg_journal_c2c_projector_callback:project_batch(Consumer, Partition, [Role, Mute])
            )
        end
    ).
