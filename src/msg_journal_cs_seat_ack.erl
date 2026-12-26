-module(msg_journal_cs_seat_ack).
-moduledoc "Durable native-seat delivery acknowledgement with current Journal authority.".
-export([ack/3]).

-define(ID(N), (is_integer(N) andalso N > 0 andalso N =< 16#7fffffffffffffff)).

-spec ack(msg_journal_cs_conversation_revision:scope(), map(), map()) ->
    {ok, map()} | {error, term()}.
ack(
    Scope,
    #{auth_did := Did} = Auth,
    #{
        message_id := Message,
        target_event_id := <<"fenced-event:", Hex:64/binary>> = Event,
        target_partition_seq := Seq,
        recipient_ref := Recipient
    } = Params
) when
    ?ID(Message), ?ID(Seq), is_binary(Did), byte_size(Did) > 0
->
    case maps:get(device_id, Params, Did) =:= Did andalso valid_hex(Hex) of
        true -> authorize(Scope, Auth, Did, Recipient, Event, Seq, Message);
        false -> {error, {invalid_argument, wal_ack_target}}
    end;
ack(_, _, _) ->
    {error, {invalid_argument, wal_ack_target}}.

authorize(Scope, Auth, Did, Recipient, Event, Seq, Message) ->
    case msg_journal_ws_session:proof(Auth) of
        {ok, #{aud := session, actor := Actor, tenant := Tenant, device := Did} = Proof} ->
            case application:get_env(imboy, journal_lease_tenant) of
                {ok, {dedicated, Tenant}} ->
                    submit(Scope, Actor, Recipient, Event, Seq, Message, Proof);
                _ ->
                    {error, cs_journal_tenant_mismatch}
            end;
        {error, _} = Error ->
            Error;
        _ ->
            {error, invalid_cs_session_proof}
    end.

submit(Scope, Actor, Recipient, Event, Seq, Message, Proof) ->
    case msg_journal_cs_send_authority:resolve(Scope, Actor) of
        {ok, #{session_id := Session, identity := Identity, expected_revisions := Fences}} ->
            case <<"identity:", (integer_to_binary(Identity))/binary>> of
                Recipient ->
                    Request = #{
                        scope => msg_journal_cs_conversation_revision:scope_key(Scope),
                        session_id => Session,
                        expected_revisions => Fences,
                        target_event_id => Event,
                        target_partition_seq => Seq,
                        target_message_id => Message
                    },
                    submit_ack(Request, Proof, msg_journal_projector:timeout_ms());
                _ ->
                    {error, cs_conversation_seat_mismatch}
            end;
        {error, _} = Error ->
            Error
    end.

submit_ack(Request, Proof, Timeout) ->
    Deadline = erlang:monotonic_time(millisecond) + Timeout,
    case msg_journal_route:request(append_cs_device_ack, [Request, Proof, Timeout]) of
        {ok, {error, cs_ack_legacy_target_required}, _} ->
            submit_retained_target(Request, Proof, Deadline);
        Reply ->
            result(Reply)
    end.

submit_retained_target(
    #{scope := Scope, target_event_id := Id, target_partition_seq := Seq} = Request,
    #{tenant := Tenant} = Proof,
    Deadline
) ->
    Partition = imboy_journal:fenced_event_partition(Tenant, Scope),
    case Deadline - erlang:monotonic_time(millisecond) of
        Time when Time > 0 ->
            case msg_journal_route:read_partition_page(Partition, Seq, 1, Time) of
                {ok,
                    {ok, [
                        #{event_id := Id, partition_key := Partition, partition_seq := Seq} = Source
                    ]},
                    _} ->
                    case Deadline - erlang:monotonic_time(millisecond) of
                        Remaining when Remaining > 0 ->
                            result(
                                msg_journal_route:request(append_cs_device_ack, [
                                    Request#{legacy_target => Source}, Proof, Remaining
                                ])
                            );
                        _ ->
                            {error, cs_journal_timeout}
                    end;
                {ok, {ok, _}, _} ->
                    {error, cs_ack_target_unavailable};
                Reply ->
                    result(Reply)
            end;
        _ ->
            {error, cs_journal_timeout}
    end.

result({ok, {ok, Status, AckId, _Partition, AckSeq}, _Leader}) when
    (Status =:= committed orelse Status =:= duplicate), is_binary(AckId), ?ID(AckSeq)
->
    {ok, #{
        accepted => true, delivery_only => true, ack_event_id => AckId, ack_partition_seq => AckSeq
    }};
result({ok, {error, Reason}, _}) ->
    {error, Reason};
result({error, _} = Error) ->
    Error;
result(_) ->
    {error, cs_journal_unavailable}.

valid_hex(Hex) ->
    try binary:decode_hex(Hex) of
        <<_:256>> -> true
    catch
        error:badarg -> false
    end.
