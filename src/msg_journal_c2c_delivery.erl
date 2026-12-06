-module(msg_journal_c2c_delivery).
-moduledoc """
Immediate online notification after an authorized ordinary C2C commit.
Only the producer's new receipt starts a delivery attempt. Read the immutable
event back from the WAL before routing. A route attempt is neither a device
receipt nor a durable consumer checkpoint.
""".

-export([after_append/3, authorized_recipient/4]).

%% Event is the canonical event submitted by the trusted producer. Mapping is
%% the active mapping used for this acceptance, never a value from the client.
after_append({ok, duplicate, _Partition, _Seq}, _Event, _Mapping) ->
    skipped;
after_append(
    {ok, new, Partition, Seq},
    #{event_id := EventId, partition_key := Partition} = Event,
    #{
        <<"partition_key">> := Partition,
        <<"cutover_epoch">> := Epoch,
        <<"journal_start_seq">> := JStart,
        <<"conv_start_seq">> := CStart
    }
) when
    is_integer(Epoch), Epoch > 0
->
    case application:get_env(imboy, journal_lease_tenant) of
        {ok, {dedicated, Tenant}} when is_binary(Tenant), byte_size(Tenant) > 0 ->
            case msg_journal_c2c_sequence:map(Seq, JStart, CStart) of
                {ok, ConvSeq} ->
                    try
                        read_and_route(Tenant, EventId, Event, Seq, ConvSeq)
                    catch
                        Class:Reason ->
                            logger:warning("Journal C2C delivery failed: ~p:~p", [Class, Reason]),
                            {error, journal_delivery_unavailable}
                    end;
                Error ->
                    Error
            end;
        _ ->
            {error, invalid_delivery_tenant}
    end;
after_append({ok, new, _, _}, _Event, _Mapping) ->
    {error, invalid_delivery_mapping};
after_append(_Unconfirmed, _Event, _Mapping) ->
    skipped.

read_and_route(Tenant, EventId, Event, Seq, ConvSeq) ->
    Expected = Event#{event_type => <<"message.c2c.accepted">>, partition_seq => Seq},
    case imboy_journal:get_event(EventId, timeout()) of
        {ok, {ok, Stored}, _Leader} when Stored =:= Expected ->
            route_committed(Tenant, Stored, ConvSeq);
        {ok, {ok, _Other}, _Leader} ->
            {error, committed_delivery_mismatch};
        {ok, {error, Reason}, _Leader} ->
            {error, {committed_delivery_unavailable, Reason}};
        _ ->
            {error, committed_delivery_unavailable}
    end.

route_committed(
    Tenant,
    #{
        schema_version := 1,
        payload := Payload,
        partition_key := Partition,
        producer_id := Producer,
        event_id := EventId,
        idempotency_key := Idem
    },
    ConvSeq
) ->
    case msg_journal_c2c_event:decode(Payload) of
        {ok,
            #{
                <<"from_id">> := From,
                <<"to_id">> := To,
                <<"msg_id">> := Id,
                <<"sender_did">> := Did,
                <<"msg_type">> := <<"text">>,
                <<"action">> := <<>>,
                <<"e2ee">> := null,
                <<"expire_at">> := null,
                <<"reply_to_msg_id">> := null,
                <<"reply_to_from_id">> := null,
                <<"reply_snippet">> := null
            } = Row} when
            byte_size(Did) > 0
        ->
            ExpectedEventId = iolist_to_binary([
                <<"c2c:">>,
                integer_to_binary(From),
                <<":">>,
                integer_to_binary(byte_size(Did)),
                <<":">>,
                Did,
                <<":">>,
                integer_to_binary(byte_size(Id)),
                <<":">>,
                Id
            ]),
            case
                Partition =:= msg_journal_writer:c2c_partition_key(From, To) andalso
                    Producer =:= integer_to_binary(From) andalso
                    Idem =:= msg_journal_writer:c2c_idempotency_key(From, Did, Id) andalso
                    EventId =:= ExpectedEventId
            of
                true -> notify(Tenant, To, Row, ConvSeq);
                false -> {error, committed_delivery_mismatch}
            end;
        _ ->
            {error, unsupported_committed_delivery}
    end;
route_committed(_, _, _) ->
    {error, unsupported_committed_delivery}.

notify(Tenant, To, Row, ConvSeq) ->
    Body = jsone:decode(maps:get(<<"payload_json">>, Row), [{object_format, map}]),
    %% Only ordinary plaintext is eligible. The producer already validated the
    %% normalized envelope; never reinterpret action/quote/encrypted metadata.
    case ordinary_text(Body, To, maps:get(<<"sender_did">>, Row)) of
        true ->
            %% GAP-4（M08 冻结稿 §2）：投递时观测 committed_seq（分区高水位经
            %% cutover 映射的 conv 域值，≤1s TTL 缓存；观测失败时以本事件自身的
            %% conv_seq 为下界——它刚刚持久提交，高水位至少等于它）。
            Partition = msg_journal_writer:c2c_partition_key(
                maps:get(<<"from_id">>, Row), To
            ),
            Committed = committed_observed(Partition, ConvSeq),
            Msg = message_ds:offline_envelope(<<"C2C">>, Row#{
                <<"id">> => maps:get(<<"msg_id">>, Row),
                <<"payload">> => Body,
                <<"conv_seq">> => ConvSeq,
                <<"committed_seq">> => Committed
            }),
            Created = elib_dt:rfc3339_to(maps:get(<<"created_at">>, Row), millisecond),
            Server = elib_dt:rfc3339_to(maps:get(<<"server_ts">>, Row), millisecond),
            case is_integer(Created) andalso is_integer(Server) of
                true ->
                    Frame = imboy_message_helper:encode_json(Msg#{
                        <<"created_at">> => Created, <<"server_ts">> => Server
                    }),
                    Members = imboy_syn:list_by_uid(To),
                    lists:foreach(
                        fun({Pid, {_Dtype, Did}}) ->
                            message_ds:offer_journal_c2c(Pid, Tenant, To, Did, Frame)
                        end,
                        Members
                    ),
                    {ok, {online_routes, length(Members)}};
                false ->
                    {error, invalid_delivery_timestamp}
            end;
        false ->
            {error, unsupported_committed_delivery}
    end.

%% Flutter carries the recipient in peer_id and websocket_handler stamps
%% sender_did/sender_dtype. A nested action, burn, quote or AI directive is
%% outside this narrowly admitted payload even if its outer msg_type is text.
ordinary_text(Body, To, Did) when is_map(Body) ->
    Text =
        case {maps:find(<<"text">>, Body), maps:find(<<"content">>, Body)} of
            {{ok, Value}, error} -> Value;
            {error, {ok, Value}} -> Value;
            _ -> undefined
        end,
    Allowed = [<<"text">>, <<"content">>, <<"peer_id">>, <<"sender_did">>, <<"sender_dtype">>],
    ToBinary = integer_to_binary(To),
    Peer = maps:get(<<"peer_id">>, Body, ToBinary),
    is_binary(Text) andalso byte_size(Text) > 0 andalso
        map_size(maps:without(Allowed, Body)) =:= 0 andalso
        (Peer =:= ToBinary orelse Peer =:= To) andalso
        maps:get(<<"sender_did">>, Body, Did) =:= Did andalso
        is_binary(maps:get(<<"sender_dtype">>, Body, <<>>));
ordinary_text(_, _, _) ->
    false.

%% This runs INSIDE the selected native Cowboy connection. The registered DID
%% is a routing hint; match it against the authenticated socket and the signed
%% session grant. No PostgreSQL or cached-authorization fallback.
authorized_recipient(
    Tenant,
    Uid,
    Did,
    #{current_uid := Uid, auth_did := Did, journal_session_lease := Lease} = State
) when
    is_integer(Uid), Uid > 0, is_binary(Did), byte_size(Did) > 0
->
    try
        native = maps:get(surface, State, native),
        {ok, {dedicated, Tenant}} = application:get_env(imboy, journal_lease_tenant),
        {ok,
            #{
                aud := session,
                actor := Uid,
                device := Did,
                tenant := Tenant,
                expires_at_ms := Expiry
            } = Proof} =
            msg_journal_auth_lease:verify(Lease, State, ordinary_session),
        Remaining = Expiry - erlang:system_time(millisecond),
        true = Remaining > 0,
        {ok, ok, _Leader} = imboy_journal:check_session_lease(Proof, min(Remaining, timeout())),
        %% Re-check both the signed wall-clock and recipient VM monotonic deadlines.
        {ok, Proof} = msg_journal_auth_lease:verify(Lease, State, ordinary_session),
        true
    catch
        Class:Reason ->
            logger:warning("Journal recipient authorization failed: ~p:~p", [Class, Reason]),
            false
    end;
authorized_recipient(_, _, _, _) ->
    false.

timeout() ->
    case application:get_env(imboy_journal, default_timeout, 5000) of
        N when is_integer(N), N > 0 -> N;
        _ -> 5000
    end.

%% Delivery-time committed observation (freeze §2): partition high water mapped
%% through the active cutover, cached <=1s. Never below the delivered event's
%% own conv_seq — that event just reached Ra quorum, so the high water is at
%% least it even when the cached observation is momentarily stale.
committed_observed(Partition, ConvSeq) ->
    case msg_journal_device_ack:committed_for_partition(Partition, timeout()) of
        {ok, Committed} when Committed >= ConvSeq -> Committed;
        _ -> ConvSeq
    end.
