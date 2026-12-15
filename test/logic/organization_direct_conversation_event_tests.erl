-module(organization_direct_conversation_event_tests).
-moduledoc """
Event contract and frame selection for organization direct conversations.

Personal events omit both conversation keys; organization direct events carry
`conversation_kind = <<"organization_direct">>` and a positive integer
`conversation_id` together. A malformed selection is rejected, never downgraded
to a personal message.
""".

-include_lib("eunit/include/eunit.hrl").

-define(KIND, <<"organization_direct">>).

personal_event_omits_conversation_keys_test() ->
    {ok, Event} = msg_journal_c2c_event:encode(context()),
    {ok, Payload} = msg_journal_c2c_event:decode(maps:get(payload, Event)),
    ?assertEqual(error, maps:find(<<"conversation_kind">>, Payload)),
    ?assertEqual(error, maps:find(<<"conversation_id">>, Payload)),
    ?assertEqual(nomatch, binary:match(maps:get(payload, Event), <<"conversation_">>)).

organization_event_roundtrip_test() ->
    Context = (context())#{conversation_kind => ?KIND, conversation_id => 42},
    {ok, Event} = msg_journal_c2c_event:encode(Context),
    {ok, Payload} = msg_journal_c2c_event:decode(maps:get(payload, Event)),
    ?assertEqual(?KIND, maps:get(<<"conversation_kind">>, Payload)),
    ?assertEqual(42, maps:get(<<"conversation_id">>, Payload)),
    ?assertEqual(<<"{\"ciphertext\":\"opaque\"}">>, maps:get(<<"payload_json">>, Payload)),
    ?assertEqual(#{<<"alg">> => <<"test">>}, maps:get(<<"e2ee">>, Payload)).

same_request_binds_conversation_keys_test() ->
    Context = (context())#{conversation_kind => ?KIND, conversation_id => 42},
    {ok, Event} = msg_journal_c2c_event:encode(Context),
    {ok, Same} = msg_journal_c2c_event:encode(Context#{
        server_ts => <<"2026-12-04T10:05:00.000Z">>,
        accepted_at => <<"2026-12-04T10:05:00.000Z">>
    }),
    {ok, OtherConv} = msg_journal_c2c_event:encode(Context#{conversation_id => 43}),
    ?assertEqual(
        true,
        msg_journal_c2c_event:same_request(maps:get(payload, Event), maps:get(payload, Same))
    ),
    ?assertEqual(
        false,
        msg_journal_c2c_event:same_request(
            maps:get(payload, Event), maps:get(payload, OtherConv)
        )
    ),
    ?assertMatch(
        {error, invalid_c2c_event_field},
        msg_journal_c2c_event:encode(Context#{conversation_kind => <<"personal">>})
    ).

half_or_invalid_conversation_keys_are_rejected_test() ->
    Base = context(),
    ?assertEqual(
        {error, invalid_c2c_event_field},
        msg_journal_c2c_event:encode(Base#{conversation_kind => ?KIND})
    ),
    ?assertEqual(
        {error, invalid_c2c_event_field},
        msg_journal_c2c_event:encode(Base#{conversation_id => 42})
    ),
    ?assertEqual(
        {error, invalid_c2c_event_field},
        msg_journal_c2c_event:encode(Base#{conversation_kind => ?KIND, conversation_id => 0})
    ),
    ?assertEqual(
        {error, invalid_c2c_event_field},
        msg_journal_c2c_event:encode(Base#{conversation_kind => ?KIND, conversation_id => -1})
    ),
    ?assertEqual(
        {error, invalid_c2c_event_field},
        msg_journal_c2c_event:encode(Base#{
            conversation_kind => ?KIND, conversation_id => <<"42">>
        })
    ).

decoded_payload_with_half_keys_is_rejected_test() ->
    Context = (context())#{conversation_kind => ?KIND, conversation_id => 42},
    {ok, Event} = msg_journal_c2c_event:encode(Context),
    {ok, Payload} = msg_journal_c2c_event:decode(maps:get(payload, Event)),
    Half = maps:remove(<<"conversation_id">>, Payload),
    ?assertEqual(
        {error, invalid_c2c_event_payload},
        msg_journal_c2c_event:decode(jsone:encode(Half))
    ),
    WrongKind = Payload#{<<"conversation_kind">> => <<"personal">>},
    ?assertEqual(
        {error, invalid_c2c_event_payload},
        msg_journal_c2c_event:decode(jsone:encode(WrongKind))
    ),
    BadId = Payload#{<<"conversation_id">> => <<"42">>},
    ?assertEqual(
        {error, invalid_c2c_event_payload},
        msg_journal_c2c_event:decode(jsone:encode(BadId))
    ).

owns_frame_and_selection_test() ->
    ?assertEqual(false, organization_direct_conversation_message_logic:owns_frame(#{})),
    ?assertEqual(
        false,
        organization_direct_conversation_message_logic:owns_frame(#{<<"to">> => <<"2">>})
    ),
    ?assertEqual(
        true,
        organization_direct_conversation_message_logic:owns_frame(#{
            <<"conversation_kind">> => ?KIND
        })
    ),
    ?assertEqual(
        true,
        organization_direct_conversation_message_logic:owns_frame(#{
            <<"conversation_id">> => 42
        })
    ),
    ?assertEqual(
        {ok, 42},
        organization_direct_conversation_message_logic:selection(#{
            <<"conversation_kind">> => ?KIND, <<"conversation_id">> => 42
        })
    ),
    ?assertEqual(
        {ok, 42},
        organization_direct_conversation_message_logic:selection(#{
            <<"conversation_kind">> => ?KIND, <<"conversation_id">> => <<"42">>
        })
    ),
    InvalidSelections = [
        #{},
        #{<<"conversation_kind">> => ?KIND},
        #{<<"conversation_id">> => 42},
        #{<<"conversation_kind">> => <<"personal">>, <<"conversation_id">> => 42},
        #{<<"conversation_kind">> => ?KIND, <<"conversation_id">> => 0},
        #{<<"conversation_kind">> => ?KIND, <<"conversation_id">> => -5},
        #{<<"conversation_kind">> => ?KIND, <<"conversation_id">> => <<"abc">>},
        #{<<"conversation_kind">> => ?KIND, <<"conversation_id">> => <<"0">>}
    ],
    lists:foreach(
        fun(Data) ->
            ?assertEqual(
                {error, invalid_conversation_selection},
                organization_direct_conversation_message_logic:selection(Data)
            )
        end,
        InvalidSelections
    ).

context() ->
    #{
        msg_id => <<"client-msg-1">>,
        from_id => 1001,
        to_id => 2002,
        msg_type => <<"text">>,
        action => <<"message">>,
        e2ee => #{<<"alg">> => <<"test">>},
        payload_json => <<"{\"ciphertext\":\"opaque\"}">>,
        sender_did => <<"device-A">>,
        created_at => <<"2026-12-04T09:59:59.000Z">>,
        server_ts => <<"2026-12-04T10:00:00.000Z">>,
        accepted_at => <<"2026-12-04T10:00:00.000Z">>,
        expire_at => null,
        reply_to_msg_id => <<"reply-1">>,
        reply_to_from_id => 2002,
        reply_snippet => <<"quoted text">>
    }.
