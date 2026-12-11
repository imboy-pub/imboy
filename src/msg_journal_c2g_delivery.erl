-module(msg_journal_c2g_delivery).
-moduledoc "Authorize and frame the exact committed group message on the receiving socket.".

-export([frame/4, action_frame/5, action_envelope/2, envelope/5]).

-spec frame(pos_integer(), pos_integer(), map(), map()) ->
    {ok, binary()} | {error, unavailable}.
frame(
    Group,
    Epoch,
    #{
        event_type := <<"message.c2g.accepted">>,
        schema_version := Version,
        payload := Payload,
        accepted_at_ms := Accepted,
        recipient_uids := Recipients,
        event_id := EventId
    } = Event,
    #{current_uid := Uid} = State
) ->
    try
        true = lists:member(Uid, Recipients),
        {ok, #{expires_at_ms := Expires} = Proof} = msg_journal_ws_session:proof(State),
        Timeout = min(timeout(), Expires - erlang:system_time(millisecond)),
        true = Timeout > 0,
        {ok, {ok, ConvSeq}, _Leader} = imboy_journal:check_group_delivery(
            Group, Epoch, Event, Proof, Timeout
        ),
        {ok, CurrentProof} = msg_journal_ws_session:proof(State),
        true = msg_journal_ws_session:same_authority(Proof, CurrentProof),
        {ok, Body} = msg_journal_c2g_event:decode(Version, Payload),
        {ok, imboy_message_helper:encode_json(envelope(Group, ConvSeq, Accepted, EventId, Body))}
    catch
        _:_ -> {error, unavailable}
    end;
frame(_, _, _, _) ->
    {error, unavailable}.

%% A committed action is delivered to every active member of its own
%% generation. The recipient list comes from the ordered Journal, so the socket
%% can be authorized while PostgreSQL is stopped; the lease proof still has to
%% be current, because a revoked device must not learn the action.
-spec action_frame(pos_integer(), pos_integer(), pos_integer(), map(), map()) ->
    {ok, binary()} | {error, unavailable}.
action_frame(Group, Epoch, Seq, Event, #{current_uid := Uid} = State) when
    is_integer(Group), is_integer(Epoch), is_integer(Seq), Seq > 0
->
    try
        #{payload := Payload, event_id := EventId} = Event,
        {ok, #{expires_at_ms := Expires} = Proof} = msg_journal_ws_session:proof(State),
        Timeout = min(timeout(), Expires - erlang:system_time(millisecond)),
        true = Timeout > 0,
        {ok, {ok, Recipients}, _Leader} = imboy_journal:group_action_recipients(
            Group, Epoch, Proof, Timeout
        ),
        true = lists:member(Uid, Recipients),
        {ok, Frame} = msg_journal_c2g_action:decode_event(Seq, Payload),
        {ok, imboy_message_helper:encode_json(action_envelope(EventId, Frame))}
    catch
        _:_ -> {error, unavailable}
    end;
action_frame(_, _, _, _, _) ->
    {error, unavailable}.

%% Wire shape stays the legacy C2G action frame so existing clients apply it
%% unchanged: read sync carries the cursor message, revoke/edit name the
%% original message. The action partition sequence is reported separately —
%% it is not a conversation sequence and must never be used as one.
action_envelope(EventId, #{
    group_id := Group,
    actor := Actor,
    kind := Kind,
    request_id := RequestId,
    target_msg_id := TargetMsgId,
    content := Content,
    partition_seq := Seq
}) ->
    Payload =
        case Kind of
            read ->
                #{
                    <<"conversation_type">> => <<"c2g">>,
                    <<"gid">> => Group,
                    <<"msg_ids">> => [TargetMsgId]
                };
            revoke ->
                #{<<"original_msg_id">> => TargetMsgId};
            edit ->
                #{<<"original_msg_id">> => TargetMsgId, <<"content">> => Content}
        end,
    #{
        <<"id">> => RequestId,
        <<"type">> => <<"C2G">>,
        <<"from">> => integer_to_binary(Actor),
        <<"to">> => integer_to_binary(Group),
        <<"msg_type">> => <<"custom">>,
        <<"action">> => action_name(Kind),
        <<"payload">> => Payload,
        <<"journal_event_id">> => EventId,
        <<"action_seq">> => Seq
    }.

action_name(read) -> <<"message_read_sync">>;
action_name(revoke) -> <<"message_revoke">>;
action_name(edit) -> <<"message_edit">>.

envelope(Group, Seq, Accepted, EventId, #{
    group_id := Group,
    from_id := Sender,
    msg_id := Id,
    sender_did := Device,
    created_at := Created,
    msg_type := Type,
    payload := Payload
}) ->
    Row = #{
        <<"id">> => Id,
        <<"from_id">> => Sender,
        <<"to_id">> => Group,
        <<"msg_type">> => Type,
        <<"payload">> => Payload,
        <<"sender_did">> => Device,
        <<"created_at">> => Created,
        <<"server_ts">> => Accepted
    },
    Frame = message_ds:offline_envelope(<<"C2G">>, Row),
    Frame#{<<"conv_seq">> => Seq, <<"journal_event_id">> => EventId}.

timeout() ->
    case application:get_env(imboy_journal, default_timeout, 5000) of
        Ms when is_integer(Ms), Ms > 0 -> Ms;
        _ -> 5000
    end.
