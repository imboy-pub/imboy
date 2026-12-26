-module(webrtc_journal_transition).
-moduledoc "Commit call transitions without persisting media signaling payloads.".

-export([
    cursor/4, read_page/3, commit/6, replay/2, submit/5, restore_call/2, confirm_recovered_offer/5
]).

-spec cursor(binary(), pos_integer(), pos_integer(), binary()) -> map().
cursor(Tenant, Actor, Peer, CallId) ->
    #{
        tenant => Tenant,
        call_id => CallId,
        sequence => 0,
        call => undefined,
        participants => {Actor, Peer},
        call_key => call_key(Tenant, Actor, Peer, CallId),
        partition => imboy_journal:rtc_partition(Tenant, Actor, Peer)
    }.

call_key(Tenant, Actor, Peer, CallId) ->
    binary:encode_hex(
        crypto:hash(
            sha256,
            term_to_binary({Tenant, min(Actor, Peer), max(Actor, Peer), CallId}, [deterministic])
        )
    ).

%% Resolve the shard head server-side for a frame from an authenticated socket.
-spec submit(term(), map(), pos_integer(), map(), pos_integer()) ->
    {ok, binary(), pos_integer(), map()} | {duplicate, binary(), map()} | {error, term()}.
submit(Lease, #{current_uid := Actor} = Socket, Peer, Data, Timeout) when
    is_integer(Timeout), Timeout > 0
->
    Deadline = erlang:monotonic_time(millisecond) + Timeout,
    case webrtc_signal:normalize(Actor, Peer, Data, erlang:system_time(millisecond)) of
        {ok, #{call_id := CallId} = Signal} ->
            case msg_journal_c2c_lease_cache:verify_rtc(Lease, Socket, {webrtc, Peer, CallId}) of
                {ok, #{tenant := Tenant}} ->
                    Context = {Lease, Socket, Peer, Data, Signal},
                    submit_at_head(Context, cursor(Tenant, Actor, Peer, CallId), Deadline);
                _ ->
                    {error, service_unavailable}
            end;
        {error, _} = Error ->
            Error
    end;
submit(_, _, _, _, _) ->
    {error, invalid_transition}.

%% A resumed socket may acknowledge an existing offer. This path cannot
%% create an offer or redeliver it to a peer that has already moved on.
-spec confirm_recovered_offer(term(), map(), pos_integer(), map(), pos_integer()) ->
    ok | {error, unavailable}.
confirm_recovered_offer(Lease, #{current_uid := Actor} = Socket, Peer, Data, Timeout) ->
    Deadline = erlang:monotonic_time(millisecond) + Timeout,
    Now = erlang:system_time(millisecond),
    try
        {ok, #{call_id := CallId, action := offer, digest := Digest}} =
            webrtc_signal:normalize(Actor, Peer, Data, Now),
        Purpose = {webrtc, Peer, CallId},
        {ok, #{tenant := Tenant}} = msg_journal_c2c_lease_cache:verify_rtc(Lease, Socket, Purpose),
        Cursor = cursor(Tenant, Actor, Peer, CallId),
        {ok, Budget} = remaining(Deadline),
        {ok, #{
            call := #{phase := Phase} = Call,
            sequence := Head,
            call_key := CallKey,
            rtc_connections := Bindings
        }} = restore_call(Cursor, Budget),
        true = Phase =/= ended,
        true = maps:is_key(Actor, Bindings),
        duplicate = webrtc_call_state:signal(Call, Actor, offer, Digest, Now),
        {duplicate, _, _} = confirm_duplicate(
            event_id(CallKey, Actor, offer, Digest),
            Lease,
            Socket,
            Purpose,
            Bindings,
            Head,
            Deadline
        ),
        ok
    catch
        _:_ -> {error, unavailable}
    end.

submit_at_head(Context, Cursor, Deadline) ->
    case remaining(Deadline) of
        {ok, Timeout} ->
            case restore_call(Cursor, Timeout) of
                {ok, Next} -> submit_at_cursor(Context, Next, Deadline);
                {error, _} = Error -> Error
            end;
        {error, _} = Error ->
            Error
    end.

submit_at_cursor(
    {Lease, #{current_uid := Actor} = Socket, Peer, Data, #{
        call_id := CallId, action := Action, digest := Digest
    }} = Context,
    #{call_key := CallKey, sequence := Head} = Cursor,
    Deadline
) ->
    case remaining(Deadline) of
        {ok, Timeout} ->
            case commit(Lease, Socket, Peer, Data, Cursor, Timeout) of
                {ok, Seq, _} ->
                    case
                        msg_journal_c2c_lease_cache:verify_rtc(
                            Lease, Socket, {webrtc, Peer, CallId}
                        )
                    of
                        {ok, Proof} -> {ok, event_id(CallKey, Actor, Action, Digest), Seq, Proof};
                        _ -> {error, outcome_unknown}
                    end;
                {error, Reason} when
                    Reason =:= partition_sequence_mismatch; Reason =:= reload_required
                ->
                    submit_at_head(Context, Cursor, Deadline);
                duplicate ->
                    EventId = event_id(CallKey, Actor, Action, Digest),
                    Bindings = maps:get(rtc_connections, Cursor, #{}),
                    case
                        confirm_duplicate(
                            EventId, Lease, Socket, {webrtc, Peer, CallId}, Bindings, Head, Deadline
                        )
                    of
                        retry -> submit_at_head(Context, Cursor, Deadline);
                        Result -> Result
                    end;
                Other ->
                    Other
            end;
        {error, _} = Error ->
            Error
    end.

confirm_duplicate(EventId, Lease, Socket, Purpose, Bindings, Head, Deadline) ->
    case {msg_journal_c2c_lease_cache:verify_rtc(Lease, Socket, Purpose), remaining(Deadline)} of
        {{ok, #{actor := Actor} = Proof}, {ok, Timeout}} ->
            Key = imboy_journal:rtc_connection_key(Proof),
            case maps:get(Actor, Bindings, Key) =:= Key of
                true ->
                    case
                        msg_journal_route:request(check_rtc_sender_at_head, [Proof, Head, Timeout])
                    of
                        {ok, ok, _} -> {duplicate, EventId, Proof};
                        {ok, {error, partition_sequence_mismatch}, _} -> retry;
                        _ -> {error, service_unavailable}
                    end;
                false ->
                    {error, rtc_sender_mismatch}
            end;
        _ ->
            {error, service_unavailable}
    end.

remaining(Deadline) ->
    case Deadline - erlang:monotonic_time(millisecond) of
        Ms when Ms > 0 -> {ok, Ms};
        _ -> {error, service_unavailable}
    end.

-spec commit(term(), map(), pos_integer(), map(), map(), pos_integer()) ->
    {ok, pos_integer(), webrtc_call_state:call()} | duplicate | {error, term()}.
commit(
    Lease,
    #{current_uid := Actor} = Socket,
    Peer,
    Data,
    #{
        sequence := Expected,
        call := Call,
        tenant := CursorTenant,
        call_id := CursorId,
        call_key := CallKey,
        partition := Partition
    },
    Timeout
) when
    is_integer(Expected), Expected >= 0, is_integer(Timeout), Timeout > 0
->
    Now = erlang:system_time(millisecond),
    case webrtc_signal:normalize(Actor, Peer, Data, Now) of
        {ok, #{call_id := CallId} = Signal} ->
            case msg_journal_c2c_lease_cache:verify_rtc(Lease, Socket, {webrtc, Peer, CallId}) of
                {ok,
                    #{
                        tenant := Tenant,
                        actor := Actor,
                        subject := Peer,
                        expires_at_ms := Expires
                    } = Proof} when
                    Expires > Now, Tenant =:= CursorTenant, CallId =:= CursorId
                ->
                    case
                        CallKey =:= call_key(Tenant, Actor, Peer, CallId) andalso
                            Partition =:= imboy_journal:rtc_partition(Tenant, Actor, Peer)
                    of
                        true ->
                            Context = {Partition, CallKey, Actor, Peer},
                            commit_transition(Context, Signal, Call, Expected, Now, Proof, Timeout);
                        false ->
                            {error, invalid_transition}
                    end;
                _ ->
                    {error, service_unavailable}
            end;
        {error, _} = Error ->
            Error
    end;
commit(_, _, _, _, _, _) ->
    {error, invalid_transition}.

commit_transition(
    {Partition, CallKey, Actor, Peer},
    #{action := Action, digest := Digest},
    Call,
    Expected,
    Now,
    #{expires_at_ms := Expires} = Proof,
    Timeout
) ->
    case advance(Call, Actor, Peer, Action, Digest, Now, Expires) of
        {ok, Next} ->
            Key = event_id(CallKey, Actor, Action, Digest),
            Event = #{
                event_id => Key,
                idempotency_key => Key,
                partition_key => Partition,
                event_type => <<"rtc.signal.accepted">>,
                producer_id => integer_to_binary(Actor),
                schema_version => 1,
                payload => jsone:encode(#{
                    <<"call_key">> => CallKey,
                    <<"actor">> => Actor,
                    <<"peer">> => Peer,
                    <<"action">> => atom_to_binary(Action),
                    <<"digest">> => binary:encode_hex(Digest),
                    <<"transition_at">> => Now,
                    <<"call_expires_at">> => maps:get(expires_at, Next)
                })
            },
            case msg_journal_route:request(append_rtc_signal, [Event, Expected, Proof, Timeout]) of
                {ok, {ok, committed, Key, Partition, Seq}, _} -> {ok, Seq, Next};
                {ok, {ok, duplicate, Key, Partition, _}, _} -> {error, reload_required};
                {ok, {error, Reason}, _} -> {error, Reason};
                {error, _} = Error -> Error;
                {timeout, _} -> {error, outcome_unknown}
            end;
        Other ->
            Other
    end.

event_id(CallKey, Actor, Action, Digest) ->
    <<"rtc:",
        (binary:encode_hex(
            crypto:hash(
                sha256,
                term_to_binary({CallKey, Actor, Action, Digest}, [deterministic])
            )
        ))/binary>>.

-spec restore_call(map(), pos_integer()) -> {ok, map()} | {error, term()}.
restore_call(#{tenant := Tenant, participants := {Actor, Peer}, call_key := Key} = Cursor, Timeout) ->
    case msg_journal_route:request(read_rtc_call, [Tenant, {Actor, Peer, Key}, Timeout]) of
        {ok, {ok, Head, Entries}, _} when is_integer(Head), Head >= 0, is_list(Entries) ->
            try
                restore_entries(
                    Entries,
                    Head,
                    maps:without([rtc_connections], Cursor#{sequence := 0, call := undefined})
                )
            catch
                error:_ -> {error, invalid_transition_event}
            end;
        {ok, {error, Reason}, _} ->
            {error, Reason};
        _ ->
            {error, service_unavailable}
    end.

restore_entries([], Head, Cursor) ->
    {ok, Cursor#{sequence := Head}};
restore_entries(
    [
        #{
            event_type := <<"rtc.signal.accepted">>,
            schema_version := 1,
            partition_key := P,
            partition_seq := Seq,
            producer_id := Producer,
            event_id := Id,
            rtc_metadata := #{
                <<"call_key">> := Key,
                <<"actor">> := Actor,
                <<"action">> := Action,
                <<"digest">> := Hex
            } = Metadata
        } = Entry
        | Rest
    ],
    Head,
    #{sequence := Prev, partition := P, call_key := Key} = Cursor
) when
    is_integer(Seq), Seq > Prev, Seq =< Head
->
    Id = event_id(Key, Actor, binary_to_existing_atom(Action), binary:decode_hex(Hex)),
    case replay_transition(Cursor, Producer, Metadata) of
        {ok, Call} ->
            Next = record_connection(Action, Actor, Entry, Cursor#{sequence := Seq, call := Call}),
            restore_entries(Rest, Head, Next);
        _ ->
            {error, invalid_transition_event}
    end;
restore_entries(_, _, _) ->
    {error, invalid_transition_event}.

record_connection(Action, Actor, #{rtc_connection_key := Device}, Cursor) when
    (Action =:= <<"offer">> orelse Action =:= <<"answer">>) andalso
        is_binary(Device) andalso byte_size(Device) =:= 32
->
    Bindings = maps:get(rtc_connections, Cursor, #{}),
    Cursor#{rtc_connections => Bindings#{Actor => Device}};
record_connection(_, _, _, Cursor) ->
    Cursor.

-spec read_page(map(), pos_integer(), pos_integer()) ->
    {ok, map(), non_neg_integer()} | {error, term()}.
read_page(#{partition := Partition, sequence := Prev} = Cursor, Limit, Timeout) when
    is_integer(Limit), Limit > 0, Limit =< 256, is_integer(Timeout), Timeout > 0
->
    case msg_journal_route:read_partition_page(Partition, Prev + 1, Limit, Timeout) of
        {ok, {ok, Events}, _} when is_list(Events), length(Events) =< Limit ->
            case replay(Cursor, Events) of
                {ok, Next} -> {ok, Next, length(Events)};
                {error, _} = Error -> Error
            end;
        {ok, {error, Reason}, _} ->
            {error, Reason};
        {error, _} = Error ->
            Error;
        _ ->
            {error, service_unavailable}
    end;
read_page(_, _, _) ->
    {error, invalid_cursor_read}.

-spec replay(map(), [map()]) -> {ok, map()} | {error, term()}.
replay(Cursor, []) ->
    {ok, Cursor};
replay(
    #{sequence := Prev, partition := P, call_key := CallKey} = Cursor,
    [
        #{
            event_type := <<"rtc.signal.accepted">>,
            schema_version := 1,
            partition_key := P,
            partition_seq := Seq,
            producer_id := Producer,
            payload := Payload
        }
        | Tail
    ]
) when
    Seq =:= Prev + 1
->
    try jsone:decode(Payload) of
        #{<<"call_key">> := CallKey} = Event ->
            case replay_transition(Cursor, Producer, Event) of
                {ok, Next} -> replay(Cursor#{sequence := Seq, call := Next}, Tail);
                _ -> {error, invalid_transition_event}
            end;
        #{<<"call_key">> := Other} when is_binary(Other), byte_size(Other) =:= 64 ->
            replay(Cursor#{sequence := Seq}, Tail);
        _ ->
            {error, invalid_transition_event}
    catch
        error:_ -> {error, invalid_transition_event}
    end;
replay(_, _) ->
    {error, partition_sequence_gap}.

replay_transition(
    #{call := Call, tenant := Tenant, call_id := CallId, call_key := Key}, Producer, #{
        <<"actor">> := Actor,
        <<"peer">> := Peer,
        <<"action">> := Action,
        <<"digest">> := Hex,
        <<"transition_at">> := Now,
        <<"call_expires_at">> := Expires
    }
) when
    is_integer(Actor),
    Actor > 0,
    is_integer(Peer),
    Peer > 0,
    Actor =/= Peer,
    is_integer(Now),
    Now >= 0,
    is_integer(Expires),
    Now < Expires,
    is_binary(Action),
    is_binary(Hex),
    byte_size(Hex) =:= 64
->
    case
        Producer =:= integer_to_binary(Actor) andalso
            Key =:= call_key(Tenant, Actor, Peer, CallId) andalso
            (Call =:= undefined orelse maps:get(expires_at, Call) =:= Expires)
    of
        true ->
            advance(
                Call,
                Actor,
                Peer,
                binary_to_existing_atom(Action),
                binary:decode_hex(Hex),
                Now,
                Expires
            );
        false ->
            {error, invalid_transition_event}
    end;
replay_transition(_, _, _) ->
    {error, invalid_transition_event}.

advance(undefined, Actor, Peer, offer, Digest, Now, Expires) ->
    {ok, webrtc_call_state:offer(Actor, Peer, Digest, Now, Expires)};
advance(undefined, _, _, _, _, _, _) ->
    {error, invalid_transition};
advance(#{caller := Actor, callee := Peer} = Call, Actor, Peer, Action, Digest, Now, _) ->
    webrtc_call_state:signal(Call, Actor, Action, Digest, Now);
advance(#{caller := Peer, callee := Actor} = Call, Actor, Peer, Action, Digest, Now, _) ->
    webrtc_call_state:signal(Call, Actor, Action, Digest, Now);
advance(_, _, _, _, _, _, _) ->
    {error, denied}.
