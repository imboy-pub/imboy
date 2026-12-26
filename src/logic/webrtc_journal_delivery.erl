-module(webrtc_journal_delivery).
-moduledoc "Verify a committed RTC signal against both connections before framing it.".

-export([deliver/4, deliver_sibling/4, frame/4]).

-define(MAX_RECENT_DELIVERIES, 1024).

-spec deliver(binary(), map(), map(), map()) ->
    {ok, binary(), map()} | {skip, map()} | {overloaded, map()}.
deliver(EventId, Data, SenderProof, State) ->
    deliver_once(EventId, State, fun() -> frame(EventId, Data, SenderProof, State) end).

-spec deliver_sibling(binary(), map(), map(), map()) ->
    {ok, binary(), map()} | {skip, map()} | {overloaded, map()}.
deliver_sibling(EventId, Data, WinnerProof, State) ->
    deliver_once(EventId, State, fun() -> sibling_frame(EventId, Data, WinnerProof, State) end).

deliver_once(EventId, State, MakeFrame) ->
    Now = erlang:monotonic_time(millisecond),
    Recent = maps:filter(
        fun(_, Expires) -> Expires > Now end, maps:get(journal_rtc_delivered, State, #{})
    ),
    CurrentState = State#{journal_rtc_delivered => Recent},
    case maps:is_key(EventId, Recent) of
        true ->
            {skip, CurrentState};
        false ->
            case MakeFrame() of
                {ok, _} when map_size(Recent) >= ?MAX_RECENT_DELIVERIES ->
                    {overloaded, CurrentState};
                {ok, Frame} ->
                    Expiry =
                        erlang:monotonic_time(millisecond) + webrtc_signal:replay_window_ms() + 1,
                    {ok, Frame, CurrentState#{journal_rtc_delivered := Recent#{EventId => Expiry}}};
                {error, _} ->
                    {skip, CurrentState}
            end
    end.

%% The peer lease is server-owned state. The ephemeral frame is correlated
%% with a WAL digest so the caller cannot substitute SDP, ICE or identity.
-spec frame(binary(), map(), map(), map()) -> {ok, binary()} | {error, unavailable}.
frame(
    EventId,
    Data,
    #{tenant := Tenant, actor := Sender, subject := Recipient, expires_at_ms := SendExpiry} =
        SenderProof,
    #{current_uid := Recipient} = State
) ->
    try
        {ok, #{call_id := CallId, action := Action, digest := Digest, frame := Frame}} =
            webrtc_signal:normalize(Sender, Recipient, Data, erlang:system_time(millisecond)),
        Lease = receive_lease(Sender, CallId, State),
        SocketLease = {Lease, State, {webrtc, Sender, CallId}},
        {ok,
            #{
                tenant := Tenant,
                actor := Recipient,
                subject := Sender,
                expires_at_ms := ReceiveExpiry
            } = Proof} =
            verify_socket_lease(SocketLease),
        #{call_key := CallKey} = webrtc_journal_transition:cursor(
            Tenant, Sender, Recipient, CallId
        ),
        Deadline = erlang:monotonic_time(millisecond) + timeout(),
        Identity = {Tenant, Sender, Recipient, CallKey},
        Expected = {EventId, Action, binary:encode_hex(Digest)},
        Budget = {Deadline, SendExpiry, ReceiveExpiry},
        {ok, CallExpiry} = check_delivery(Identity, Expected, SenderProof, Proof, Budget),
        _ = remaining(Deadline, SendExpiry, min(ReceiveExpiry, CallExpiry)),
        encode_verified_frame(SocketLease, SenderProof, Data, Frame)
    catch
        _:_ -> {error, unavailable}
    end;
frame(_, _, _, _) ->
    {error, unavailable}.

sibling_frame(
    EventId,
    Data,
    #{
        tenant := Tenant,
        actor := Callee,
        subject := Caller,
        device := Winner,
        expires_at_ms := WinnerExpiry
    } = WinnerProof,
    #{current_uid := Callee, auth_did := Device} = State
) when
    Winner =/= Device
->
    try
        {ok, #{
            call_id := CallId, action := answer, digest := Digest, frame := #{<<"ts">> := Timestamp}
        }} =
            webrtc_signal:normalize(Callee, Caller, Data, erlang:system_time(millisecond)),
        Lease = receive_lease(Caller, CallId, State),
        SocketLease = {Lease, State, {webrtc, Caller, CallId}},
        {ok, #{tenant := Tenant, expires_at_ms := SiblingExpiry} = SiblingProof} =
            verify_socket_lease(SocketLease),
        #{call_key := CallKey} = webrtc_journal_transition:cursor(Tenant, Callee, Caller, CallId),
        Deadline = erlang:monotonic_time(millisecond) + timeout(),
        Identity = {Tenant, Callee, Caller, CallKey},
        Expected = {EventId, answer, binary:encode_hex(Digest)},
        {ok, CallExpiry} = check_sibling(
            Identity,
            Expected,
            WinnerProof,
            SiblingProof,
            {Deadline, WinnerExpiry, SiblingExpiry}
        ),
        _ = remaining(Deadline, WinnerExpiry, min(SiblingExpiry, CallExpiry)),
        Frame = #{
            <<"type">> => <<"WEBRTC_BYE">>,
            <<"id">> => CallId,
            <<"from">> => integer_to_binary(Caller),
            <<"to">> => integer_to_binary(Callee),
            <<"ts">> => Timestamp,
            <<"payload">> => #{<<"reason">> => <<"answered_elsewhere">>}
        },
        encode_verified_frame(SocketLease, WinnerProof, Data, Frame)
    catch
        _:_ -> {error, unavailable}
    end;
sibling_frame(_, _, _, _) ->
    {error, unavailable}.

receive_lease(Peer, Call, State) ->
    case maps:find({Peer, Call}, maps:get(journal_rtc_leases, State, #{})) of
        {ok, Lease} ->
            Lease;
        error ->
            {ok, Lease} = msg_journal_c2c_lease_cache:recover_rtc(State, Peer, Call),
            Lease
    end.

verify_socket_lease({Lease, State, Purpose}) ->
    msg_journal_c2c_lease_cache:verify_rtc(Lease, State, Purpose).

encode_verified_frame(SocketLease, #{actor := Sender, subject := Recipient}, Data, Frame) ->
    {ok, _} = verify_socket_lease(SocketLease),
    {ok, _} = webrtc_signal:normalize(Sender, Recipient, Data, erlang:system_time(millisecond)),
    {ok, jsone:encode(Frame)}.

read_call({Tenant, Actor, Peer, CallKey}, {Deadline, SendExpiry, ReceiveExpiry}) ->
    {ok, {ok, Head, Entries}, _} = msg_journal_route:request(read_rtc_call, [
        Tenant, {Actor, Peer, CallKey}, remaining(Deadline, SendExpiry, ReceiveExpiry)
    ]),
    {Head, Entries}.

check_sibling(
    Identity,
    Expected,
    Winner,
    Sibling,
    {Deadline, WinnerExpiry, SiblingExpiry} = Budget
) ->
    {Head, Entries} = read_call(Identity, Budget),
    {#{rtc_connection_key := WinningKey}, _, CallExpiry} = indexed_event(
        Identity, Expected, Entries
    ),
    WinningKey = imboy_journal:rtc_connection_key(Winner),
    case
        msg_journal_route:check_rtc_sibling_leases(
            Winner, Sibling, Head, remaining(Deadline, WinnerExpiry, min(SiblingExpiry, CallExpiry))
        )
    of
        {ok, ok, _} ->
            {ok, CallExpiry};
        {ok, {error, partition_sequence_mismatch}, _} ->
            check_sibling(Identity, Expected, Winner, Sibling, Budget);
        _ ->
            {error, unavailable}
    end.

%% A single call snapshot supplies the event and later transitions. Ra
%% verifies the observed shard head together with both leases before delivery.
check_delivery(
    {_, Actor, _, _} = Identity,
    Expected,
    Sender,
    Recipient,
    {Deadline, SendExpiry, ReceiveExpiry} = Budget
) ->
    {Head, Entries} = read_call(Identity, Budget),
    true = authorized_sender(Actor, Sender, Entries),
    CallExpiry = check_event(Identity, Expected, Entries),
    case
        msg_journal_route:request(check_rtc_delivery_leases, [
            Sender, Recipient, Head, remaining(Deadline, SendExpiry, min(ReceiveExpiry, CallExpiry))
        ])
    of
        {ok, ok, _} ->
            {ok, CallExpiry};
        {ok, {error, partition_sequence_mismatch}, _} ->
            check_delivery(Identity, Expected, Sender, Recipient, Budget);
        _ ->
            {error, unavailable}
    end.

authorized_sender(Actor, Proof, Entries) ->
    case
        lists:search(
            fun(#{rtc_metadata := #{<<"actor">> := Sender, <<"action">> := Action}}) ->
                Sender =:= Actor andalso (Action =:= <<"offer">> orelse Action =:= <<"answer">>)
            end,
            Entries
        )
    of
        {value, #{rtc_connection_key := Key}} -> Key =:= imboy_journal:rtc_connection_key(Proof);
        {value, _} -> false;
        false -> true
    end.

check_event(Identity, {_, Action, _} = Expected, Entries) ->
    {_, Later, Expiry} = indexed_event(Identity, Expected, Entries),
    false = lists:any(
        fun(#{rtc_metadata := #{<<"action">> := LaterAction}}) ->
            supersedes(Action, LaterAction)
        end,
        Later
    ),
    Expiry.

indexed_event({_Tenant, Actor, Peer, CallKey}, {EventId, Action, Digest}, Entries) ->
    [
        #{
            event_type := <<"rtc.signal.accepted">>,
            schema_version := 1,
            producer_id := Producer,
            rtc_metadata := #{
                <<"call_key">> := CallKey,
                <<"actor">> := Actor,
                <<"peer">> := Peer,
                <<"action">> := StoredAction,
                <<"digest">> := Digest,
                <<"call_expires_at">> := Expiry
            }
        } = Entry
        | Later
    ] =
        lists:dropwhile(fun(#{event_id := Id}) -> Id =/= EventId end, Entries),
    true = Producer =:= integer_to_binary(Actor) andalso StoredAction =:= atom_to_binary(Action),
    {Entry, Later, Expiry}.

supersedes(_, <<"bye">>) -> true;
supersedes(_, <<"busy">>) -> true;
supersedes(offer, <<"answer">>) -> true;
supersedes(ringing, <<"answer">>) -> true;
supersedes(_, _) -> false.

timeout() ->
    case application:get_env(imboy_journal, default_timeout, 5000) of
        Ms when is_integer(Ms), Ms > 0 -> Ms;
        _ -> 5000
    end.

remaining(Deadline, SendExpiry, ReceiveExpiry) ->
    Ms = min(
        Deadline - erlang:monotonic_time(millisecond),
        min(SendExpiry, ReceiveExpiry) - erlang:system_time(millisecond)
    ),
    true = Ms > 0,
    Ms.
