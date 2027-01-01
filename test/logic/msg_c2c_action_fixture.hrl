mock_commit_action(Request, Original, Actor, Peer, <<"edit">> = Action, Window, {Content, MsgType}) ->
    {ok, new, Result} = mock_commit_action(Request, Original, Actor, Peer, Action, Window, Content),
    {ok, new, Result#{ack_msg_type => MsgType}};
mock_commit_action(_Request, Original, 123, 456, Action, _Window, Content) ->
    {ActionKey, TimeKey} =
        case Action of
            <<"edit">> -> {<<"message_edit_ack">>, <<"edited_at">>};
            <<"revoke">> -> {<<"message_revoke_ack">>, <<"revoked_at">>}
        end,
    {ok, new, #{
        <<"action">> => ActionKey,
        TimeKey => elib_dt:millisecond(),
        <<"original_msg_id">> => Original,
        <<"content">> => Content
    }}.
