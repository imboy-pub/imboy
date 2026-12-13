-module(webrtc_room_session).
-moduledoc "Resolve a LiveKit room join from the authenticated Native socket sessions.".

-export([join/3, socket_grants/3]).

-define(SOCKET_LOOKUP_MS, 250).
-define(MAX_SOCKETS, 32).

%% Journal lease signatures and monotonic deadlines are local to one BEAM.
-spec join(map(), pos_integer(), pos_integer()) ->
    {ok, map()} | {error, unavailable | service_unavailable | binary()}.
join(#{current_uid := Uid, auth_did := Did, journal_session_id := Session}, Peer, Timeout) when
    is_integer(Uid),
    Uid > 0,
    is_integer(Peer),
    Peer > 0,
    Peer =/= Uid,
    is_integer(Timeout),
    Timeout > 0
->
    Deadline = erlang:monotonic_time(millisecond) + Timeout,
    Ref = make_ref(),
    try
        Own = member_sockets(Uid, Did),
        Remote = member_sockets(Peer, any),
        request(Own, Peer, {Did, Session}, Ref),
        request(Remote, Uid, any, Ref),
        LookupDeadline = min(Deadline, erlang:monotonic_time(millisecond) + ?SOCKET_LOOKUP_MS),
        Replies = collect(Ref, maps:from_keys(Own ++ Remote, true), LookupDeadline, #{}),
        OwnGrants = lists:usort(lists:append([maps:get(D, Replies) || D <- Own])),
        %% Missing unrelated peer replies cannot change the committed winner key.
        PeerGrants = lists:usort(lists:append([maps:get(D, Replies, []) || D <- Remote])),
        {CallId, Local, Opposite} = select_call(Uid, Peer, OwnGrants, PeerGrants, Deadline),
        rtc_room_logic:join_journal_call(CallId, Local, Opposite, remaining(Deadline))
    catch
        _:_ -> {error, unavailable}
    end;
join(_, _, _) ->
    {error, unavailable}.

member_sockets(Uid, Selector) ->
    Pids = lists:usort([
        Pid
     || {Pid, {_, Did}} <- imboy_syn:list_by_uid(Uid),
        (node(Pid) =/= node() orelse is_process_alive(Pid)),
        (Selector =:= any orelse Selector =:= Did)
    ]),
    true = Pids =/= [] andalso length(Pids) =< ?MAX_SOCKETS,
    Pids.

request(Pids, Peer, Selector, Ref) ->
    lists:foreach(
        fun(Pid) ->
            _ = erlang:send(
                Pid, {journal_rtc_room_grants, self(), Ref, Peer, Selector}, [nosuspend, noconnect]
            )
        end,
        Pids
    ).

collect(_Ref, Waiting, _Deadline, Replies) when map_size(Waiting) =:= 0 ->
    Replies;
collect(Ref, Waiting, Deadline, Replies) ->
    receive
        {journal_rtc_room_grants, Ref, Pid, Grants} when is_map_key(Pid, Waiting) ->
            Scoped = [
                {CallId, {Context#{rtc_lease_node => node(Pid)}, Lease}, Proof}
             || {CallId, {Context, Lease}, Proof} <- Grants
            ],
            collect(Ref, maps:remove(Pid, Waiting), Deadline, Replies#{Pid => Scoped})
    after max(0, Deadline - erlang:monotonic_time(millisecond)) ->
        Replies
    end.

%% No token bytes or pending client frames leave the socket process.
-spec socket_grants(pos_integer(), any | {binary(), binary()}, map()) -> list().
socket_grants(
    Peer,
    Selector,
    #{
        auth_did := Did,
        journal_session_id := Session,
        journal_rtc_leases := Leases
    } = Socket
) when
    Selector =:= any; Selector =:= {Did, Session}
->
    Context = maps:with(
        [
            current_uid,
            auth_did,
            journal_session_id,
            token_type,
            session_epoch,
            token_expire_at,
            surface
        ],
        Socket
    ),
    maps:fold(
        fun
            ({Subject, CallId}, Lease, Grants) when Subject =:= Peer ->
                case msg_journal_auth_lease:verify(Lease, Context, {webrtc, Peer, CallId}) of
                    {ok, Proof} -> [{CallId, {Context, Lease}, Proof} | Grants];
                    _ -> Grants
                end;
            (_, _, Grants) ->
                Grants
        end,
        [],
        Leases
    );
socket_grants(_, _, _) ->
    [].

select_call(Uid, Peer, Own, Other, Deadline) ->
    [Choice] = lists:filtermap(
        fun({Id, Local, #{tenant := Tenant} = Proof}) ->
            Cursor = webrtc_journal_transition:cursor(Tenant, Uid, Peer, Id),
            case webrtc_journal_transition:restore_call(Cursor, remaining(Deadline)) of
                {ok, #{call := #{phase := Phase}, rtc_connections := Bindings}} ->
                    select_peer(Id, Local, Proof, Peer, Other, Phase, Bindings);
                {ok, _} ->
                    false;
                {error, Reason} ->
                    error(Reason)
            end
        end,
        Own
    ),
    Choice.

select_peer(Id, Local, Proof, Peer, Grants, Phase, Bindings) when
    Phase =:= active; Phase =:= ringing
->
    LocalKey = imboy_journal:rtc_connection_key(Proof),
    LocalActor = maps:get(actor, Proof),
    LocalMatch = maps:get(LocalActor, Bindings, undefined),
    PeerKey = maps:get(Peer, Bindings, undefined),
    Candidates = [
        Context
     || {Call, Context, PeerProof} <- Grants,
        Call =:= Id,
        imboy_journal:rtc_connection_key(PeerProof) =:= PeerKey
    ],
    case {Phase, LocalMatch, Candidates} of
        {active, LocalKey, [Opposite]} -> {true, {Id, Local, Opposite}};
        {ringing, undefined, [Opposite]} -> {true, {Id, Local, Opposite}};
        _ -> false
    end;
select_peer(_, _, _, _, _, _, _) ->
    false.

remaining(Deadline) ->
    Time = Deadline - erlang:monotonic_time(millisecond),
    true = Time > 0,
    Time.
