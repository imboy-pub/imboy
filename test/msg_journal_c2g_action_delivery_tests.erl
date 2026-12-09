-module(msg_journal_c2g_action_delivery_tests).

-moduledoc """
C2G committed-action delivery framing.

The socket authorization comes from the ordered Journal, so these tests mock
`group_action_recipients/4` and the session proof and assert three properties:
a member of the generation gets the legacy wire shape, a non-member gets
nothing, and an expired lease gets nothing even when the membership is current.
""".

-include_lib("eunit/include/eunit.hrl").

-define(UID, 93001).
-define(OTHER, 93002).
-define(GROUP, 11).
-define(EPOCH, 2).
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

state(Uid) ->
    #{current_uid => Uid}.

proof_expiring_at(Ms) ->
    fun(_) -> {ok, #{expires_at_ms => Ms}} end.

request(Kind, Content) ->
    #{
        kind => Kind,
        id => <<"req-d">>,
        target => <<"c2g:abc">>,
        target_msg_id => <<"m-77">>,
        content => Content,
        window_ms =>
            case Kind of
                read -> 0;
                revoke -> 120000;
                edit -> 86400000
            end
    }.

event(Kind, Content, Seq) ->
    Payload = term_to_binary({?GROUP, ?EPOCH, ?UID, request(Kind, Content)}),
    #{payload => Payload, event_id => <<"group-action:x">>, partition_seq => Seq}.

with_recipients(Fun) ->
    meck:expect(imboy_journal, group_action_recipients, 4, fun(_G, _E, _P, _T) ->
        {ok, {ok, Fun}, ?LEADER}
    end).

edit_action_is_framed_as_the_legacy_edit_frame_test() ->
    setup(),
    meck:expect(
        msg_journal_ws_session, proof, 1, proof_expiring_at(erlang:system_time(millisecond) + 5000)
    ),
    with_recipients([?UID, ?OTHER]),
    {ok, Frame} = msg_journal_c2g_delivery:action_frame(
        ?GROUP, ?EPOCH, 3, event(edit, <<"new">>, 3), state(?UID)
    ),
    Decoded = jsone:decode(Frame),
    ?assertEqual(<<"message_edit">>, maps:get(<<"action">>, Decoded)),
    ?assertEqual(<<"m-77">>, maps:get(<<"original_msg_id">>, maps:get(<<"payload">>, Decoded))),
    ?assertEqual(<<"new">>, maps:get(<<"content">>, maps:get(<<"payload">>, Decoded))),
    ?assertEqual(<<"req-d">>, maps:get(<<"id">>, Decoded)),
    ?assertEqual(integer_to_binary(?UID), maps:get(<<"from">>, Decoded)),
    ?assertEqual(integer_to_binary(?GROUP), maps:get(<<"to">>, Decoded)),
    %% The action partition sequence is reported on its own key and never as a
    %% conversation sequence.
    ?assertEqual(3, maps:get(<<"action_seq">>, Decoded)),
    ?assertEqual(error, maps:find(<<"conv_seq">>, Decoded)),
    cleanup(ok).

read_action_carries_the_cursor_message_test() ->
    setup(),
    meck:expect(
        msg_journal_ws_session, proof, 1, proof_expiring_at(erlang:system_time(millisecond) + 5000)
    ),
    with_recipients([?UID]),
    {ok, Frame} = msg_journal_c2g_delivery:action_frame(
        ?GROUP, ?EPOCH, 1, event(read, <<>>, 1), state(?UID)
    ),
    Payload = maps:get(<<"payload">>, jsone:decode(Frame)),
    ?assertEqual(<<"c2g">>, maps:get(<<"conversation_type">>, Payload)),
    ?assertEqual([<<"m-77">>], maps:get(<<"msg_ids">>, Payload)),
    cleanup(ok).

a_non_member_gets_no_frame_test() ->
    setup(),
    meck:expect(
        msg_journal_ws_session, proof, 1, proof_expiring_at(erlang:system_time(millisecond) + 5000)
    ),
    with_recipients([?OTHER]),
    ?assertEqual(
        {error, unavailable},
        msg_journal_c2g_delivery:action_frame(
            ?GROUP, ?EPOCH, 1, event(revoke, <<>>, 1), state(?UID)
        )
    ),
    cleanup(ok).

an_expired_lease_gets_no_frame_test() ->
    setup(),
    meck:expect(
        msg_journal_ws_session, proof, 1, proof_expiring_at(erlang:system_time(millisecond) - 1)
    ),
    with_recipients([?UID]),
    ?assertEqual(
        {error, unavailable},
        msg_journal_c2g_delivery:action_frame(
            ?GROUP, ?EPOCH, 1, event(revoke, <<>>, 1), state(?UID)
        )
    ),
    cleanup(ok).
