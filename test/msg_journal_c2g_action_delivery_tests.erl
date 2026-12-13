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

offline_actions_carry_exact_ack_identity_and_authoritative_order_test() ->
    lists:foreach(
        fun({Kind, Marker, Value, WireAction}) ->
            Content =
                case Kind of
                    edit -> <<"example">>;
                    _ -> <<>>
                end,
            Source = event(Kind, Content, 3),
            #{event_id := Id, payload := Encoded} = Source,
            {ok, Frame} = msg_journal_c2g_action:decode_event(3, Encoded),
            Row = msg_journal_c2g_delivery:offline_action_envelope(
                Source#{conv_seq => 19, accepted_at_ms => 1000}, Frame
            ),
            ?assertMatch(
                #{
                    <<"msg_id">> := Id,
                    <<"id">> := Id,
                    <<"conv_seq">> := 19,
                    <<"created_at">> := 1000,
                    <<"action_seq">> := 3,
                    <<"action">> := WireAction
                },
                Row
            ),
            ?assertEqual(Value, maps:get(Marker, Row))
        end,
        [
            {read, <<"offline_group_read">>, true, <<"message_read_sync">>},
            {edit, <<"offline_edit">>, true, <<"message_edit_ack">>},
            {revoke, <<"offline_terminal">>, <<"revoke_action">>, <<"message_revoke_ack">>}
        ]
    ).

batch_read_frame_carries_full_list_for_authorized_device_test() ->
    setup(),
    Ids = [<<"m-76">>, <<"m-77">>],
    Request = (request(read, <<>>))#{
        read_msg_ids => Ids,
        member_version => 3,
        target => msg_journal_c2g_action:target_event_id(<<"m-77">>)
    },
    {ok, Event0} = imboy_journal_group_auth:action_event(?GROUP, ?EPOCH, Request, #{actor => ?UID}),
    Event = Event0#{partition_seq => 1},
    try
        meck:expect(
            msg_journal_ws_session,
            proof,
            1,
            proof_expiring_at(erlang:system_time(millisecond) + 5000)
        ),
        meck:expect(imboy_journal, check_group_action_replay, 5, fun(_, _, _, _, _) ->
            {ok, {error, group_delivery_denied}, ?LEADER}
        end),
        ?assertEqual(
            {error, unavailable},
            msg_journal_c2g_delivery:action_frame(?GROUP, ?EPOCH, 1, Event, state(?UID))
        ),
        meck:expect(imboy_journal, check_group_action_replay, 5, fun(_, _, _, _, _) ->
            {ok, {ok, pending, 1}, ?LEADER}
        end),
        {ok, Wire} = msg_journal_c2g_delivery:action_frame(?GROUP, ?EPOCH, 1, Event, state(?UID)),
        #{<<"payload">> := #{<<"msg_ids">> := Ids}} = jsone:decode(Wire)
    after
        cleanup(ok)
    end.
