-module(webrtc_call_state).
-moduledoc "Validate a bounded, short-lived WebRTC signaling exchange.".

-export([offer/5, signal/5]).

-define(MAX_SIGNALS, 256).

-type digest() :: <<_:256>>.
-type phase() :: ringing | active | ended.
-type call() :: #{
    caller := pos_integer(),
    callee := pos_integer(),
    started_at := non_neg_integer(),
    expires_at := pos_integer(),
    phase := phase(),
    seen := map()
}.
-export_type([call/0, digest/0]).

%% The caller stores this against an authenticated tenant and call ID. A
%% duplicate offer must be checked against that state instead of opening a call.
%% The digest includes the signal timestamp so repeated state toggles remain distinct.
-spec offer(pos_integer(), pos_integer(), digest(), non_neg_integer(), pos_integer()) -> call().
offer(Caller, Callee, <<_:256>> = Digest, Now, Expires) when
    is_integer(Caller),
    Caller > 0,
    is_integer(Callee),
    Callee > 0,
    Caller =/= Callee,
    is_integer(Now),
    Now >= 0,
    is_integer(Expires),
    Expires > Now
->
    #{
        caller => Caller,
        callee => Callee,
        started_at => Now,
        expires_at => Expires,
        phase => ringing,
        seen => #{{Caller, offer, Digest} => true}
    }.

-spec signal(call(), pos_integer(), atom(), digest(), non_neg_integer()) ->
    {ok, call()} | duplicate | {error, denied | expired | invalid_transition | capacity}.
signal(#{started_at := Started, expires_at := Expires}, _, _, _, Now) when
    Now < Started; Now >= Expires
->
    {error, expired};
signal(#{caller := Caller, callee := Callee}, Actor, _, _, _) when
    Actor =/= Caller, Actor =/= Callee
->
    {error, denied};
signal(
    #{callee := Callee, phase := Phase, seen := Seen} = Call, Actor, Action, <<_:256>> = Digest, _
) ->
    Key = {Actor, Action, Digest},
    case maps:is_key(Key, Seen) of
        true ->
            duplicate;
        false ->
            case next_phase(Phase, Action, Actor =:= Callee) of
                invalid ->
                    {error, invalid_transition};
                Next when map_size(Seen) < ?MAX_SIGNALS; Next =/= Phase ->
                    {ok, Call#{phase := Next, seen := Seen#{Key => true}}};
                _ ->
                    {error, capacity}
            end
    end.

next_phase(ringing, ringing, true) -> ringing;
next_phase(ringing, answer, true) -> active;
next_phase(ringing, busy, true) -> ended;
next_phase(ringing, bye, _) -> ended;
next_phase(active, bye, _) -> ended;
next_phase(ringing, candidate, _) -> ringing;
next_phase(active, candidate, _) -> active;
next_phase(active, track_state, _) -> active;
next_phase(_, _, _) -> invalid.
