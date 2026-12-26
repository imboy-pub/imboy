-module(msg_journal_c2g_delivery).
-moduledoc "Authorize and frame the exact committed group message on the receiving socket.".

-export([
    frame/4, action_frame/5, action_envelope/2, offline_action_envelope/2, envelope/6, unexpired/2
]).

-spec frame(pos_integer(), pos_integer(), map(), map()) ->
    {ok, binary()} | {error, expired | unavailable}.
frame(
    Group,
    Epoch,
    #{
        event_type := <<"message.c2g.accepted">>,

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
        {ok, {ok, pending, ConvSeq, MemberVersion}, _Leader} = msg_journal_route:request(
            {check_group_replay_tenure, Group, Epoch, Event, Proof, Timeout}
        ),
        {ok, CurrentProof} = msg_journal_ws_session:proof(State),
        true = msg_journal_ws_session:same_authority(Proof, CurrentProof),
        {ok, Body} = msg_journal_c2g_event:decode_event(Event),
        Frame = envelope(Group, ConvSeq, Accepted, EventId, Body, {Epoch, MemberVersion}),
        case unexpired(Frame, erlang:system_time(millisecond)) of
            true -> {ok, imboy_message_helper:encode_json(Frame)};
            false -> {error, expired}
        end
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
        ok = authorize_action_frame(Group, Epoch, Event, Proof, Uid, Timeout),
        {ok, Frame} = msg_journal_c2g_action:decode_event(Seq, Payload),
        {ok, imboy_message_helper:encode_json(action_envelope(EventId, Frame))}
    catch
        _:_ -> {error, unavailable}
    end;
action_frame(_, _, _, _, _) ->
    {error, unavailable}.

authorize_action_frame(Group, Epoch, #{schema_version := 2} = Event, Proof, _, Timeout) ->
    {ok, {ok, pending, _}, _} = msg_journal_route:request(check_group_action_replay, [
        Group, Epoch, Event, Proof, Timeout
    ]),
    ok;
authorize_action_frame(Group, Epoch, _, Proof, Uid, Timeout) ->
    {ok, {ok, Recipients}, _} = msg_journal_route:request(group_action_recipients, [
        Group, Epoch, Proof, Timeout
    ]),
    true = lists:member(Uid, Recipients),
    ok.

%% Wire shape stays the legacy C2G action frame so existing clients apply it
%% unchanged: read sync carries the cursor message, revoke/edit name the
%% original message. The action partition sequence is reported separately —
%% it is not a conversation sequence and must never be used as one.
action_envelope(
    EventId,
    #{
        group_id := Group,
        actor := Actor,
        kind := Kind,
        request_id := RequestId,
        target_msg_id := TargetMsgId,
        content := Content,
        partition_seq := Seq
    } = Frame
) ->
    Payload =
        case Kind of
            read ->
                #{
                    <<"conversation_type">> => <<"c2g">>,
                    <<"gid">> => Group,
                    <<"msg_ids">> => maps:get(read_msg_ids, Frame, [TargetMsgId])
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

%% Use the same durable offline edit/revoke contract as the client repository.
%% The applied conversation sequence and acceptance time must come from Ra.
-spec offline_action_envelope(map(), map()) -> map().
offline_action_envelope(
    #{event_id := Id, conv_seq := Seq, accepted_at_ms := Accepted},
    #{kind := Kind} = Frame
) when is_integer(Seq), Seq > 0, is_integer(Accepted), Accepted > 0 ->
    Wire = action_envelope(Id, Frame),
    #{<<"payload">> := Payload} = Wire,
    Base = Wire#{
        <<"id">> => Id,
        <<"msg_id">> => Id,
        <<"conv_seq">> => Seq,
        <<"created_at">> => Accepted
    },
    case Kind of
        read ->
            Base#{<<"offline_group_read">> => true};
        edit ->
            Base#{
                <<"action">> => <<"message_edit_ack">>,
                <<"offline_edit">> => true,
                <<"payload">> => Payload#{<<"edited_at">> => Accepted}
            };
        revoke ->
            Base#{
                <<"action">> => <<"message_revoke_ack">>,
                <<"offline_terminal">> => <<"revoke_action">>,
                <<"payload">> => Payload#{<<"content">> => <<>>, <<"revoked_at">> => Accepted}
            }
    end.

action_name(read) -> <<"message_read_sync">>;
action_name(revoke) -> <<"message_revoke">>;
action_name(edit) -> <<"message_edit">>.

envelope(
    Group,
    Seq,
    Accepted,
    EventId,
    #{
        group_id := Group,
        from_id := Sender,
        msg_id := Id,
        sender_did := Device,
        created_at := Created,
        msg_type := Type,
        payload := Payload
    } = Body,
    {Epoch, MemberVersion}
) ->
    Row = #{
        <<"id">> => Id,
        <<"from_id">> => Sender,
        <<"to_id">> => Group,
        <<"msg_type">> => Type,
        <<"payload">> => Payload,
        <<"e2ee">> => maps:get(e2ee, Body, null),
        <<"sender_did">> => Device,
        <<"created_at">> => Created,
        <<"server_ts">> => Accepted
    },
    Base = message_ds:offline_envelope(<<"C2G">>, Row),
    Frame = with_reference(Body, with_expiry(Body, Accepted, Base)),
    %% offline_envelope 的 encode_websocket_message/1 是键白名单，不含
    %% created_at——群内容帧此前缺该键，客户端把消息落成 epoch 0 并排到
    %% 会话列表最旧端（RC22 双真机实证，2026-12-23）。与 C2C 投递路径
    %% （msg_journal_c2c_delivery:build_personal_envelope/4）一致地补回；
    %% Created 由事件解码保证为正整数毫秒。在线投递与离线回放共用本函数。
    Frame#{
        <<"conv_seq">> => Seq,
        <<"created_at">> => Created,
        <<"journal_event_id">> => EventId,
        <<"journal_member_epoch">> => integer_to_binary(Epoch),
        <<"journal_member_version">> => integer_to_binary(MemberVersion)
    }.

%% D01: only a server-admitted top-level TTL counts. Never restart it at
%% delivery, or interpret the Flutter client's local read timer as a TTL.
with_expiry(#{expire_secs := Seconds}, Accepted, Frame) when
    is_integer(Accepted), Accepted > 0, is_integer(Seconds), Seconds > 0
->
    Frame#{<<"expire_at">> => Accepted + Seconds * 1000};
with_expiry(Body, _, Frame) when not is_map_key(expire_secs, Body) ->
    Frame.

%% Forward only the reference. A quoted body requires separate visibility checks.
with_reference(#{reply_to := #{msg_id := Id, from_id := From}}, Frame) ->
    Frame#{<<"reply_to">> => #{<<"msg_id">> => Id, <<"from_id">> => From}};
with_reference(_, Frame) ->
    Frame.

-spec unexpired(map(), integer()) -> boolean().
unexpired(#{<<"expire_at">> := Expiry}, Now) ->
    is_integer(Expiry) andalso Expiry > Now;
unexpired(_, _) ->
    true.

timeout() ->
    case application:get_env(imboy_journal, default_timeout, 5000) of
        Ms when is_integer(Ms), Ms > 0 -> Ms;
        _ -> 5000
    end.
