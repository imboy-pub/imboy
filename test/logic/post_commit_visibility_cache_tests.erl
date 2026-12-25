-module(post_commit_visibility_cache_tests).
-include_lib("eunit/include/eunit.hrl").

channel_invalidation_order_and_redacted_warning_test() ->
    with_mocks([imboy_cache, elib_log], fun() ->
        meck:expect(imboy_cache, invalidate, fun
            ({channel_subs, 108}) -> record(subscribers, {error, sync_unavailable});
            ({channel, 108}) -> record(channel, ok)
        end),
        ?assertEqual(ok, channel_ds:flush_subscription_cache(108)),
        ?assertEqual(
            [subscribers, channel, {warning, refund_subscription_cache_sync_unavailable}],
            events()
        )
    end).

channel_ordinary_ok_has_no_retry_or_log_test() ->
    with_mocks([imboy_cache, elib_log], fun() ->
        meck:expect(imboy_cache, invalidate, fun({Kind, 108}) -> record(Kind, ok) end),
        ?assertEqual(ok, channel_ds:flush_subscription_cache(108)),
        ?assertEqual([channel_subs, channel], events())
    end).

channel_unexpected_cache_failure_preserves_exception_boundary_test() ->
    with_mocks([imboy_cache, elib_log], fun() ->
        meck:expect(imboy_cache, invalidate, fun({Kind, 108}) ->
            record(Kind, ok),
            erlang:error({synthetic_private_reason, 108})
        end),
        ?assertEqual(ok, channel_ds:flush_subscription_cache(108)),
        ?assertEqual(
            [channel_subs, {error, {refund_subscription_cache_flush_failed, error}}],
            events()
        )
    end).

conversation_ds_successful_write_precedes_invalidation_test() ->
    with_mocks([conversation_delete_repo, imboy_cache, elib_log], fun() ->
        mock_visibility_cache(),
        meck:expect(conversation_delete_repo, mark_deleted, fun(11, 22, <<"c2c">>, 0) ->
            record(mark_deleted, {ok, 1})
        end),
        meck:expect(conversation_delete_repo, restore, fun(11, 22, <<"c2c">>) ->
            record(restore, {ok, 1})
        end),
        ?assertEqual(ok, conversation_delete_ds:delete_conversation(11, 22, <<"c2c">>)),
        ?assertEqual(ok, conversation_delete_ds:restore_conversation(11, 22, <<"c2c">>)),
        Warning = {warning, conversation_visibility_cache_sync_unavailable},
        ?assertEqual([mark_deleted, invalidate, Warning, restore, invalidate, Warning], events())
    end).

conversation_ds_failed_write_does_not_invalidate_test() ->
    with_mocks([conversation_delete_repo, imboy_cache, elib_log], fun() ->
        mock_visibility_cache(),
        meck:expect(conversation_delete_repo, mark_deleted, fun(11, 22, <<"c2c">>, 0) ->
            record(mark_deleted, {error, synthetic_db_error})
        end),
        meck:expect(conversation_delete_repo, restore, fun(11, 22, <<"c2c">>) ->
            record(restore, {error, synthetic_db_error})
        end),
        ?assertEqual(
            {error, synthetic_db_error},
            conversation_delete_ds:delete_conversation(11, 22, <<"c2c">>)
        ),
        ?assertError(
            conversation_restore_failed,
            conversation_delete_ds:restore_conversation(11, 22, <<"c2c">>)
        ),
        ?assertEqual([mark_deleted, restore], events())
    end).

conversation_logic_commit_then_invalidate_then_notice_test() ->
    with_mocks([elib_pg, imboy_cache, msg_s2c_ds, elib_log], fun() ->
        mock_visibility_cache(),
        mock_notification(),
        meck:expect(elib_pg, with_tx, fun(_Tx) -> record(committed, {ok, changed}) end),
        ?assertEqual(ok, conversation_logic:delete(11, 22, <<"c2c">>)),
        ?assertEqual(ok, conversation_logic:restore(11, 22, <<"c2c">>)),
        Warning = {warning, conversation_visibility_cache_sync_unavailable},
        ?assertEqual(
            [
                committed,
                invalidate,
                Warning,
                <<"conversation_deleted">>,
                committed,
                invalidate,
                Warning,
                <<"conversation_restored">>
            ],
            events()
        )
    end).

conversation_logic_noop_or_failed_tx_has_no_side_effects_test() ->
    with_mocks([elib_pg, imboy_cache, msg_s2c_ds, elib_log], fun() ->
        mock_visibility_cache(),
        mock_notification(),
        meck:expect(elib_pg, with_tx, fun(_Tx) -> record(noop, {ok, noop}) end),
        ?assertEqual(ok, conversation_logic:delete(11, 22, <<"c2c">>)),
        ?assertEqual(ok, conversation_logic:restore(11, 22, <<"c2c">>)),
        meck:expect(elib_pg, with_tx, fun(_Tx) -> record(rolled_back, {error, synthetic_abort}) end),
        ?assertMatch({error, _}, conversation_logic:delete(11, 22, <<"c2c">>)),
        ?assertMatch({error, _}, conversation_logic:restore(11, 22, <<"c2c">>)),
        ?assertEqual([noop, noop, rolled_back, rolled_back], events())
    end).

mock_visibility_cache() ->
    meck:expect(imboy_cache, invalidate, fun({conv_deleted, 11, 22, <<"c2c">>}) ->
        record(invalidate, {error, sync_unavailable})
    end).

mock_notification() ->
    meck:expect(msg_s2c_ds, send, fun(11, [11], Action, <<>>, null, _Payload, no_save) ->
        record(Action, ok)
    end).

with_mocks(Modules, Test) ->
    put(?MODULE, []),
    meck:new(Modules, [non_strict]),
    try
        meck:expect(elib_log, internal_log, fun(Level, Msg, _, _) -> record({Level, Msg}, ok) end),
        Test()
    after
        meck:unload(Modules),
        erase(?MODULE)
    end.

record(Event, Result) ->
    put(?MODULE, [Event | get(?MODULE)]),
    Result.

events() ->
    lists:reverse(get(?MODULE)).
