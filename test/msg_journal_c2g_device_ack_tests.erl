-module(msg_journal_c2g_device_ack_tests).

-moduledoc """
Device receipts over both group lanes.

A device confirms a message and an action through the same command, so the target
may live in `c2g:` or in `c2gact:`. Only those two are confirmable facts: anything
else must be rejected rather than turned into a receipt.
""".

-include_lib("eunit/include/eunit.hrl").

-define(UID, 95001).
-define(GROUP, 61).
-define(EPOCH, 3).
-define(LEADER, {imboy_journal@localhost, node()}).

setup() ->
    meck:new(imboy_journal, [non_strict, no_link, passthrough]),
    meck:new(msg_journal_ws_session, [non_strict, no_link, passthrough]),
    ok.

cleanup(_) ->
    _ =
        (try
            meck:unload(msg_journal_ws_session)
        catch
            _:_ -> ok
        end),
    _ =
        (try
            meck:unload(imboy_journal)
        catch
            _:_ -> ok
        end),
    ok.

frame(TargetId) ->
    #{
        journal_auth_context => #{current_uid => ?UID, auth_did => <<"dev-1">>},
        <<"to">> => integer_to_binary(?GROUP),
        <<"payload">> => #{<<"journal_event_id">> => TargetId}
    }.

expect_ok(PartitionKey) ->
    meck:expect(
        msg_journal_ws_session,
        proof,
        1,
        meck:seq([
            {ok, #{issued_at_ms => 10, expires_at_ms => 20, versions => #{device => 1}}},
            {ok, #{issued_at_ms => 11, expires_at_ms => 21, versions => #{device => 1}}}
        ])
    ),
    meck:expect(imboy_journal, get_event, 2, fun(_Id, _T) ->
        {ok, {ok, #{partition_key => PartitionKey, partition_seq => 1}}, ?LEADER}
    end),
    meck:expect(imboy_journal, partition_cutover, 2, fun(_P, _T) ->
        {ok, {ok, #{cutover_epoch => ?EPOCH}}, ?LEADER}
    end),
    meck:expect(imboy_journal, append_group_device_ack, 5, fun(_G, _E, _T, _P, _D) ->
        {ok, {ok, committed, <<"group-device-ack:abc">>, <<"c2gack:61">>, 1}, ?LEADER}
    end).

receipt(Reply) ->
    maps:get(<<"receipt_event_id">>, maps:get(<<"payload">>, Reply)).

a_message_target_is_confirmable_test() ->
    setup(),
    expect_ok(<<"c2g:61">>),
    {reply, Reply} = msg_journal_c2g_device_ack:device_ack(<<"id-1">>, ?UID, frame(<<"m">>)),
    ?assertEqual(<<"group-device-ack:abc">>, receipt(Reply)),
    cleanup(ok).

an_action_target_is_confirmable_test() ->
    setup(),
    expect_ok(<<"c2gact:61">>),
    {reply, Reply} = msg_journal_c2g_device_ack:device_ack(<<"id-2">>, ?UID, frame(<<"a">>)),
    ?assertEqual(<<"group-device-ack:abc">>, receipt(Reply)),
    cleanup(ok).

a_foreign_partition_is_not_confirmable_test() ->
    setup(),
    expect_ok(<<"c2c:95001:95002">>),
    {reply, Reply} = msg_journal_c2g_device_ack:device_ack(<<"id-3">>, ?UID, frame(<<"x">>)),
    %% Fail closed with the same wire shape as any other unusable Journal.
    ?assertEqual(<<"service_unavailable">>, maps:get(<<"action">>, Reply)),
    cleanup(ok).

a_group_mismatch_is_not_confirmable_test() ->
    setup(),
    expect_ok(<<"c2gact:62">>),
    {reply, Reply} = msg_journal_c2g_device_ack:device_ack(<<"id-4">>, ?UID, frame(<<"a">>)),
    ?assertEqual(<<"service_unavailable">>, maps:get(<<"action">>, Reply)),
    cleanup(ok).

exact_action_http_batch_is_confirmable_test() ->
    setup(),
    try
        expect_ok(<<"c2gact:61">>),
        Id = <<"group-action:", (binary:copy(<<"A">>, 64))/binary>>,
        Auth = #{current_uid => ?UID, auth_did => <<"dev-1">>, journal_session_lease => #{}},
        ?assertEqual({ok, 1}, msg_journal_c2g_device_ack:batch_ack([Id, Id], Auth)),
        ?assert(meck:called(imboy_journal, get_event, [Id, '_']))
    after
        cleanup(ok)
    end.

malformed_action_http_batch_is_rejected_test() ->
    Id = <<"group-action:", (binary:copy(<<"G">>, 64))/binary>>,
    ?assertEqual(
        {error, invalid_batch},
        msg_journal_c2g_device_ack:batch_ack([Id], #{journal_session_lease => #{}})
    ).
