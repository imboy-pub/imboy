-module(channel_deleted_wal_tests).
-include_lib("eunit/include/eunit.hrl").

terminal_notice_test_() ->
    [
        ?_test(pure_mock_fixture:run(fun() -> verify(Mode) end))
     || Mode <- [committed, staging_unavailable, still_live]
    ].

verify(Mode) ->
    Action = <<"channel_deleted">>,
    Payload = #{<<"channel_id">> => 11},
    Result =
        case Mode of
            staging_unavailable -> {error, staging_unavailable};
            _ -> ok
        end,
    pure_mock_fixture:with_mocks(
        [
            {workspace_guard, [{ensure_writable_tx, 2, fun(tx, {channel, 11}) -> ok end}]},
            {workspace_journal_lifecycle, [
                {change_channel, 4, fun(11, delete, {source_first, Guard}, Work) ->
                    ok = Guard(tx),
                    try
                        Work(tx)
                    catch
                        throw:{abort_tx, Reason} -> {error, Reason}
                    end
                end}
            ]},
            {msg_journal_channel_cutover, [{prepare_status_change_tx, 2, fun(tx, 11) -> ok end}]},
            {channel_admin_revision, [
                {prepare_channel_delete_tx, 2, fun(tx, 11) ->
                    put(fenced, true),
                    ok
                end},
                {channel_live, 1, fun(11) -> {ok, Mode =:= still_live} end}
            ]},
            {channel_repo, [
                {delete_tx, 2, fun(tx, 11) ->
                    true = get(fenced),
                    {ok, 1}
                end}
            ]},
            {channel_subscription_repo, [
                {list_by_channel_tx, 2, fun(tx, 11) ->
                    {ok, [#{<<"user_id">> => 27}, #{<<"user_id">> => 27}]}
                end}
            ]},
            {msg_s2c_ds, [
                {send_tx, 6, fun(tx, 0, [27], A, P, <<"channel_deleted:11">>) when
                    A =:= Action, P =:= Payload
                ->
                    Result
                end}
            ]},
            {resource_create_receipt_repo, [
                {mark_deleted_by_resource_tx, 3, fun(tx, <<"create_channel">>, 11) ->
                    ok
                end}
            ]}
        ],
        fun() ->
            ?assert(msg_journal_s2c_notice:uses_wal(Action)),
            case Mode of
                staging_unavailable ->
                    ?assertEqual(Result, channel_ds:delete(11)),
                    ?assertEqual(
                        0,
                        meck:num_calls(resource_create_receipt_repo, mark_deleted_by_resource_tx, 3)
                    );
                _ ->
                    ?assertEqual({ok, 1}, channel_ds:delete(11)),
                    Expected =
                        case Mode of
                            committed -> {ok, Payload};
                            still_live -> {error, channel_delete_not_committed}
                        end,
                    ?assertEqual(
                        Expected, msg_journal_s2c_notice:delivery_payload(Action, Payload, 27)
                    )
            end
        end
    ).

message_removal_notice_is_in_source_transaction_test_() ->
    [
        ?_test(pure_mock_fixture:run(fun() -> verify_message_removal(Action, Mode) end))
     || Action <- [delete, revoke], Mode <- [committed, staging_unavailable, duplicate]
    ].

verify_message_removal(Kind, Mode) ->
    Stage =
        case Mode of
            staging_unavailable -> {error, staging_unavailable};
            _ -> ok
        end,
    Changed =
        case Mode of
            duplicate -> [];
            _ -> [11]
        end,
    {Action, Key, Details, Source, Apply} = message_removal(Kind, Changed),
    Body = Details#{<<"channel_id">> => 11, <<"message_id">> => 50},
    pure_mock_fixture:with_mocks(
        [
            {workspace_guard, [
                {write_tx, 2, fun({channel_message, 50}, Work) ->
                    try
                        Work(tx)
                    catch
                        throw:{abort_tx, Reason} -> {error, Reason}
                    end
                end}
            ]},
            {channel_message_repo, [Source]},
            {channel_subscription_repo, [
                {list_by_channel_tx, 2, fun(tx, 11) ->
                    {ok, [#{<<"user_id">> => 27}, #{<<"user_id">> => 27}]}
                end}
            ]},
            {msg_s2c_ds, [
                {send_tx, 6, fun(
                    tx, 0, [{27, #{<<"channel_delete_recipient">> := 27}}], A, P, SourceKey
                ) when A =:= Action, P =:= Body, SourceKey =:= Key ->
                    Stage
                end}
            ]}
        ],
        fun() ->
            Payload = Body#{<<"channel_delete_recipient">> => 27},
            ?assert(msg_journal_s2c_notice:uses_wal(Action, Payload)),
            ?assertNot(msg_journal_s2c_notice:uses_wal(Action, Body)),
            ?assertEqual({ok, Body}, msg_journal_s2c_notice:delivery_payload(Action, Payload, 27)),
            ?assertEqual({ok, false}, msg_journal_s2c_notice:delivery_payload(Action, Payload, 28)),
            case Mode of
                duplicate ->
                    ?assertEqual({ok, 0}, Apply()),
                    ?assertEqual(0, meck:num_calls(msg_s2c_ds, send_tx, '_'));
                staging_unavailable ->
                    ?assertEqual(Stage, Apply());
                committed ->
                    ?assertEqual({ok, 1}, Apply())
            end
        end
    ).

message_removal(delete, Changed) ->
    {<<"channel_message_deleted">>, <<"channel-message-delete:50">>, #{},
        {delete_tx, 2, fun(tx, 50) -> {ok, Changed} end}, fun() ->
            channel_message_ds:delete(50)
        end};
message_removal(revoke, Changed) ->
    At = <<"2026-12-11T02:00:00Z">>,
    {<<"channel_message_revoked">>, <<"channel-message-revoke:50">>,
        #{<<"revoked_by">> => 29, <<"revoked_at">> => At},
        {revoke_tx, 4, fun(tx, 50, 29, Time) when Time =:= At -> {ok, Changed} end}, fun() ->
            channel_message_ds:revoke(50, 29, At)
        end}.

message_edit_checks_recipient_generation_and_source_revision_test_() ->
    [
        ?_test(pure_mock_fixture:run(fun() -> verify_message_edit(Allowed) end))
     || Allowed <- [{ok, true}, {ok, false}, {error, service_unavailable}]
    ].

verify_message_edit(Allowed) ->
    Version = binary:copy(<<"a">>, 32),
    At = <<"2026-12-11T02:00:00Z">>,
    Action = <<"channel_message_edited">>,
    Edit = #{content => <<"new">>, moderation_version => Version, edited_at => At},
    Body = #{
        <<"channel_id">> => 11,
        <<"message_id">> => 50,
        <<"content">> => <<"new">>,
        <<"edited_at">> => At,
        <<"channel_edit_revision">> => Version
    },
    Recipient = #{<<"channel_edit_recipient">> => 27, <<"channel_edit_generation">> => 3},
    Key = <<"channel-message-edit:50:", Version/binary>>,
    pure_mock_fixture:with_mocks(
        [
            {workspace_guard, [{write_tx, 2, fun({channel_message, 50}, Work) -> Work(tx) end}]},
            {channel_message_repo, [
                {update_checked_tx, 4, fun(tx, 50, Data, #{}) when
                    Data =:= Edit
                ->
                    {ok, [11]}
                end}
            ]},
            {channel_subscription_repo, [
                {list_by_channel_tx, 2, fun(tx, 11) ->
                    {ok, [#{<<"user_id">> => 27, <<"activation_version">> => 3}]}
                end},
                {edit_recipient_current, 5, fun(11, 50, 27, 3, V) when V =:= Version -> Allowed end}
            ]},
            {msg_s2c_ds, [
                {send_tx, 6, fun(tx, 0, [{27, Fields}], A, P, K) when
                    A =:= Action, P =:= Body, Fields =:= Recipient, K =:= Key
                ->
                    ok
                end}
            ]}
        ],
        fun() ->
            ?assertEqual({ok, 1}, channel_message_ds:update_checked(50, Edit, #{})),
            Payload = maps:merge(Body, Recipient),
            ?assert(msg_journal_s2c_notice:uses_wal(Action, Payload)),
            ?assertEqual({ok, false}, msg_journal_s2c_notice:delivery_payload(Action, Payload, 28)),
            Expected =
                case Allowed of
                    {ok, true} -> {ok, maps:remove(<<"channel_edit_revision">>, Body)};
                    Other -> Other
                end,
            ?assertEqual(Expected, msg_journal_s2c_notice:delivery_payload(Action, Payload, 27)),
            ?assertEqual(1, meck:num_calls(channel_subscription_repo, edit_recipient_current, '_'))
        end
    ).
