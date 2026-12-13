-module(msg_journal_c2g_action_tests).

-moduledoc """
C2G read/edit/revoke WAL entry-chain EUnit suite.

Runs without PostgreSQL and without a booted Ra: the Journal wire the entry
uses (`partition_cutover/2`, `append_group_action/5`, `get_event/2`) and the
session proof builder are mocked, so every assertion pins the frozen shapes —
the request handed to the machine field by field, the CONFIRM/REJECT
envelopes, the fail-closed session gate, and the split between retryable
(TRANSIENT) and permanent (INVALID) rejections.
""".

-include_lib("eunit/include/eunit.hrl").

-define(UID, 92001).
-define(DID, <<"c2g-act-device">>).
-define(GROUP, 7).
-define(LEADER, {imboy_journal@localhost, node()}).

setup() ->
    application:set_env(imboy, env, test),
    meck:new(imboy_journal, [non_strict, no_link, passthrough]),
    meck:new(msg_journal_ws_session, [non_strict, no_link, passthrough]),
    meck:expect(msg_journal_ws_session, group_text_proof, 1, fun(_) ->
        {ok, #{actor => ?UID, tenant => <<"t">>, device => ?DID, session => <<"s">>}}
    end),
    %% The fan-out runs in an async task; keep it away from a real Ra.
    meck:expect(imboy_journal, get_event, 2, fun(_Id, _Timeout) -> {error, not_found} end),
    meck:expect(imboy_journal, group_member_status, 5, fun(?GROUP, <<"t">>, 3, ?UID, _) ->
        {ok, {ok, active, 1}, ?LEADER}
    end),
    meck:expect(imboy_journal, partition_cutover, 2, fun(_P, _T) ->
        {ok, {ok, #{cutover_epoch => 3, journal_start_seq => 1, conv_start_seq => 10}}, ?LEADER}
    end),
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

auth_context() ->
    #{current_uid => ?UID, auth_did => ?DID, token_type => <<"app">>, surface => native}.

frame(Payload) ->
    #{
        <<"to">> => integer_to_binary(?GROUP),
        <<"payload">> => Payload,
        journal_auth_context => auth_context()
    }.

expect_append(Result) ->
    meck:expect(imboy_journal, append_group_action, 5, fun(_G, _E, _R, _P, _T) -> Result end).

captured_request() ->
    meck:capture(first, imboy_journal, append_group_action, ['_', '_', '_', '_', '_'], 3).

accepted() ->
    {ok, {ok, committed, <<"group-action:abc">>, <<"c2gact:7">>, 1}, ?LEADER}.

%% ===================================================================
%% Admission
%% ===================================================================

read_admits_the_cursor_target_test_() ->
    {setup, fun setup/0, fun cleanup/1, fun() ->
        expect_append(accepted()),
        {ok, {Module, Function}} =
            imboy_ws_action_registry:builtin_lookup(<<"c2g">>, <<"message_read">>),
        Data = frame(#{<<"msg_ids">> => [<<"m-1">>, <<"m-2">>]}),
        Reply = reply(Module:Function(<<"req-1">>, ?UID, Data#{<<"e2ee">> => <<>>})),
        ?assertEqual(<<"accepted">>, maps:get(<<"status">>, Reply)),
        %% The receipt name stays dispatchable; the verdict rides beside it.
        ?assertEqual(<<"journal_action_accepted">>, maps:get(<<"action">>, Reply)),
        ?assertEqual(<<"read">>, maps:get(<<"action_kind">>, Reply)),
        %% The cursor advances to the last id of the batch.
        ?assertEqual(<<"m-2">>, maps:get(<<"target_msg_id">>, Reply)),
        ?assertEqual(<<"c2gact:7">>, maps:get(<<"partition_key">>, Reply)),
        ?assertEqual(1, maps:get(<<"group_seq">>, Reply)),
        Request = captured_request(),
        ?assertEqual(read, maps:get(kind, Request)),
        ?assertEqual([<<"m-1">>, <<"m-2">>], maps:get(read_msg_ids, Request)),
        ?assertEqual(1, maps:get(member_version, Request)),
        ?assertEqual(0, maps:get(window_ms, Request)),
        ?assertEqual(<<>>, maps:get(content, Request)),
        %% The machine addresses the deterministic message event, not the id.
        ?assertEqual(
            msg_journal_c2g_device_ack:message_event_id(<<"m-2">>),
            maps:get(target, Request)
        )
    end}.

edit_carries_content_and_the_24h_window_test_() ->
    {setup, fun setup/0, fun cleanup/1, fun() ->
        expect_append(accepted()),
        Reply = reply(
            msg_journal_c2g_action:edit_action(
                <<"req-2">>,
                ?UID,
                frame(#{<<"original_msg_id">> => <<"m-9">>, <<"content">> => <<"new text">>})
            )
        ),
        ?assertEqual(<<"accepted">>, maps:get(<<"status">>, Reply)),
        ?assertEqual(<<"journal_action_accepted">>, maps:get(<<"action">>, Reply)),
        ?assertEqual(<<"edit">>, maps:get(<<"action_kind">>, Reply)),
        Request = captured_request(),
        ?assertEqual(edit, maps:get(kind, Request)),
        ?assertEqual(86400000, maps:get(window_ms, Request)),
        ?assertEqual(<<"new text">>, maps:get(content, Request)),
        ?assertEqual(<<"m-9">>, maps:get(target_msg_id, Request))
    end}.

revoke_uses_the_120s_window_test_() ->
    {setup, fun setup/0, fun cleanup/1, fun() ->
        expect_append(accepted()),
        _ = reply(
            msg_journal_c2g_action:revoke_action(
                <<"req-3">>, ?UID, frame(#{<<"original_msg_id">> => <<"m-4">>})
            )
        ),
        Request = captured_request(),
        ?assertEqual(revoke, maps:get(kind, Request)),
        ?assertEqual(120000, maps:get(window_ms, Request))
    end}.

%% ===================================================================
%% Fail closed
%% ===================================================================

missing_auth_context_is_transient_test_() ->
    {setup, fun setup/0, fun cleanup/1, fun() ->
        Reply = reply(
            msg_journal_c2g_action:read_action(
                <<"req-4">>,
                ?UID,
                #{<<"to">> => integer_to_binary(?GROUP), <<"payload">> => #{}}
            )
        ),
        ?assertEqual(<<"rejected">>, maps:get(<<"status">>, Reply)),
        ?assertEqual(<<"journal_action_rejected">>, maps:get(<<"action">>, Reply)),
        ?assertEqual(<<"read">>, maps:get(<<"action_kind">>, Reply)),
        ?assertEqual(<<"C2G_ACTION_REJECTED_TRANSIENT">>, maps:get(<<"code">>, Reply)),
        ?assertEqual(true, maps:get(<<"retryable">>, Reply))
    end}.

a_different_uid_in_the_stamp_is_transient_test_() ->
    {setup, fun setup/0, fun cleanup/1, fun() ->
        Data = frame(#{<<"original_msg_id">> => <<"m-1">>}),
        Reply = reply(msg_journal_c2g_action:revoke_action(<<"req-5">>, ?UID + 1, Data)),
        ?assertEqual(<<"auth_context_mismatch">>, maps:get(<<"reason">>, Reply)),
        ?assertEqual(true, maps:get(<<"retryable">>, Reply))
    end}.

missing_target_is_invalid_test_() ->
    {setup, fun setup/0, fun cleanup/1, fun() ->
        Reply = reply(msg_journal_c2g_action:revoke_action(<<"req-6">>, ?UID, frame(#{}))),
        ?assertEqual(<<"missing_target">>, maps:get(<<"reason">>, Reply)),
        ?assertEqual(<<"C2G_ACTION_REJECTED_INVALID">>, maps:get(<<"code">>, Reply)),
        ?assertEqual(false, maps:get(<<"retryable">>, Reply))
    end}.

empty_edit_content_is_invalid_test_() ->
    {setup, fun setup/0, fun cleanup/1, fun() ->
        Reply = reply(
            msg_journal_c2g_action:edit_action(
                <<"req-7">>,
                ?UID,
                frame(#{<<"original_msg_id">> => <<"m-1">>, <<"content">> => <<>>})
            )
        ),
        ?assertEqual(<<"invalid_edit_content">>, maps:get(<<"reason">>, Reply)),
        ?assertEqual(false, maps:get(<<"retryable">>, Reply))
    end}.

%% Encrypted edits stay on the legacy E2EE route; the WAL action lane carries
%% plaintext and must not silently accept ciphertext.
encrypted_edit_is_refused_test_() ->
    {setup, fun setup/0, fun cleanup/1, fun() ->
        Data = (frame(#{<<"original_msg_id">> => <<"m-1">>, <<"content">> => <<"ct">>}))#{
            <<"e2ee">> => #{<<"alg">> => <<"megolm">>}
        },
        Reply = reply(msg_journal_c2g_action:edit_action(<<"req-8">>, ?UID, Data)),
        ?assertEqual(<<"unsupported_encrypted_edit">>, maps:get(<<"reason">>, Reply)),
        ?assertEqual(false, maps:get(<<"retryable">>, Reply))
    end}.

%% A target whose trusted metadata the WAL no longer holds is refused
%% explicitly instead of being admitted on a client claim.
reclaimed_target_is_refused_without_retry_test_() ->
    {setup, fun setup/0, fun cleanup/1, fun() ->
        expect_append({ok, {error, group_action_target_unavailable}, ?LEADER}),
        Reply = reply(
            msg_journal_c2g_action:revoke_action(
                <<"req-9">>, ?UID, frame(#{<<"original_msg_id">> => <<"old">>})
            )
        ),
        ?assertEqual(<<"target_not_found">>, maps:get(<<"reason">>, Reply)),
        ?assertEqual(<<"C2G_ACTION_REJECTED_INVALID">>, maps:get(<<"code">>, Reply)),
        ?assertEqual(false, maps:get(<<"retryable">>, Reply))
    end}.

window_expired_is_refused_without_retry_test_() ->
    {setup, fun setup/0, fun cleanup/1, fun() ->
        expect_append({ok, {error, group_action_window_expired}, ?LEADER}),
        Reply = reply(
            msg_journal_c2g_action:edit_action(
                <<"req-10">>,
                ?UID,
                frame(#{<<"original_msg_id">> => <<"m-1">>, <<"content">> => <<"x">>})
            )
        ),
        ?assertEqual(<<"window_expired">>, maps:get(<<"reason">>, Reply)),
        ?assertEqual(false, maps:get(<<"retryable">>, Reply))
    end}.

journal_unavailable_is_retryable_test_() ->
    {setup, fun setup/0, fun cleanup/1, fun() ->
        expect_append({timeout, ?LEADER}),
        Reply = reply(
            msg_journal_c2g_action:read_action(
                <<"req-11">>, ?UID, frame(#{<<"original_msg_id">> => <<"m-1">>})
            )
        ),
        ?assertEqual(<<"journal_unavailable">>, maps:get(<<"reason">>, Reply)),
        ?assertEqual(true, maps:get(<<"retryable">>, Reply))
    end}.

duplicate_commit_is_an_accepted_receipt_test_() ->
    {setup, fun setup/0, fun cleanup/1, fun() ->
        expect_append({ok, {ok, duplicate, <<"group-action:abc">>, <<"c2gact:7">>, 1}, ?LEADER}),
        Reply = reply(
            msg_journal_c2g_action:read_action(
                <<"req-12">>, ?UID, frame(#{<<"original_msg_id">> => <<"m-1">>})
            )
        ),
        ?assertEqual(<<"accepted">>, maps:get(<<"status">>, Reply)),
        ?assertEqual(<<"group-action:abc">>, maps:get(<<"journal_event_id">>, Reply))
    end}.

%% ===================================================================
%% Decoding (delivery / projection contract)
%% ===================================================================

decode_event_roundtrip_test() ->
    Request = #{
        id => <<"req-d">>,
        target => <<"c2g:abc">>,
        target_msg_id => <<"m-77">>,
        kind => read,
        content => <<>>,
        window_ms => 0
    },
    %% The machine serialises the four-tuple body; `used` then reports how many
    %% bytes the term consumed so a padded body is rejected.
    Payload = term_to_binary({?GROUP, 3, ?UID, Request}),
    {ok, Frame} = msg_journal_c2g_action:decode_event(4, Payload),
    ?assertEqual(?GROUP, maps:get(group_id, Frame)),
    ?assertEqual(3, maps:get(epoch, Frame)),
    ?assertEqual(?UID, maps:get(actor, Frame)),
    ?assertEqual(read, maps:get(kind, Frame)),
    ?assertEqual(<<"m-77">>, maps:get(target_msg_id, Frame)),
    ?assertEqual(4, maps:get(partition_seq, Frame)),
    %% A padded body and a mismatched request shape are not accepted.
    ?assertMatch({error, _}, msg_journal_c2g_action:decode_event(4, <<Payload/binary, 0>>)),
    BadRequest = Request#{window_ms => 5},
    BadPayload = term_to_binary({?GROUP, 3, ?UID, BadRequest}),
    ?assertMatch({error, _}, msg_journal_c2g_action:decode_event(4, BadPayload)).

reply({reply, Map}) -> Map;
reply(Other) -> Other.
