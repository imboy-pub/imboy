-module(msg_journal_c2g_delivery).
-moduledoc "Authorize and frame the exact committed group message on the receiving socket.".

-export([frame/4, envelope/5]).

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
        {ok, Proof} = msg_journal_ws_session:proof(State),
        {ok, Body} = msg_journal_c2g_event:decode(Version, Payload),
        {ok, imboy_message_helper:encode_json(envelope(Group, ConvSeq, Accepted, EventId, Body))}
    catch
        _:_ -> {error, unavailable}
    end;
frame(_, _, _, _) ->
    {error, unavailable}.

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
