-module(webrtc_signal).
-moduledoc "Normalize authenticated WebRTC signaling for call state and delivery.".

-export([normalize/4, replay_window_ms/0]).

-define(MAX_SKEW_MS, 5000).
-define(MAX_FRAME_AGE_MS, 30000).

-spec replay_window_ms() -> pos_integer().
replay_window_ms() ->
    ?MAX_FRAME_AGE_MS + ?MAX_SKEW_MS.

-spec normalize(pos_integer(), pos_integer(), map(), non_neg_integer()) ->
    {ok, map()} | {error, invalid_signal | stale_signal}.
normalize(
    Actor,
    Peer,
    #{
        <<"type">> := Type, <<"id">> := CallId, <<"payload">> := Payload
    } = Data,
    Now
) when
    is_integer(Actor),
    Actor > 0,
    is_integer(Peer),
    Peer > 0,
    Actor =/= Peer,
    is_binary(Type),
    is_binary(CallId),
    byte_size(CallId) > 0,
    byte_size(CallId) =< 128,
    is_map(Payload),
    is_integer(Now),
    Now >= 0
->
    Timestamp = maps:get(<<"ts">>, Data, maps:get(<<"created_at">>, Data, undefined)),
    case action(cowboy_bstr:to_lower(Type)) of
        invalid ->
            {error, invalid_signal};
        Action when
            is_integer(Timestamp),
            Timestamp > 0,
            Timestamp >= Now - ?MAX_FRAME_AGE_MS,
            Timestamp =< Now + ?MAX_SKEW_MS
        ->
            build(Actor, Peer, Action, CallId, Timestamp, Payload);
        _ ->
            {error, stale_signal}
    end;
normalize(_, _, _, _) ->
    {error, invalid_signal}.

build(Actor, Peer, Action, CallId, Timestamp, Payload) ->
    Type = <<"WEBRTC_", (string:uppercase(atom_to_binary(Action)))/binary>>,
    Frame = #{
        <<"type">> => Type,
        <<"id">> => CallId,
        <<"ts">> => Timestamp,
        <<"from">> => integer_to_binary(Actor),
        <<"to">> => integer_to_binary(Peer),
        <<"payload">> => Payload
    },
    Digest = crypto:hash(sha256, term_to_binary(Frame, [deterministic])),
    {ok, #{call_id => CallId, action => Action, digest => Digest, frame => Frame}}.

action(<<"webrtc_offer">>) -> offer;
action(<<"webrtc_answer">>) -> answer;
action(<<"webrtc_ringing">>) -> ringing;
action(<<"webrtc_candidate">>) -> candidate;
action(<<"webrtc_busy">>) -> busy;
action(<<"webrtc_bye">>) -> bye;
action(<<"webrtc_track_state">>) -> track_state;
action(_) -> invalid.
