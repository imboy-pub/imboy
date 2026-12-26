-module(msg_journal_c2c_action).
-moduledoc """
C2C read/ack action event channel entry (PG30-ACTIONS-24H freeze v1, T-B).

While the PG read model is down (short store-stop window), the authenticated
client submits C2C read cursors (`<<"read">>`, batched target msg_ids) and
delivery/operation confirmations (`<<"ack">>`) through the generic Journal
ingest surface: no lease proof, authentication is carried by the handler-side
session gate on the stamped `journal_auth_context` (same structure as
msg_journal_device_ack — the atom-keyed map websocket_handler attaches, never
copied from client JSON).

Server processing order:
  1. session gate — auth uid must equal the routed uid and carry a non-empty
     device id (fail closed TRANSIENT, wire-compatible with devack);
  2. target/conversation validation — the acting uid may only act on its own
     C2C conversation domain: the peer is taken either from an owned
     `c2c:{min}:{max}` cursor key or from an explicit decimal `<<"peer">>`,
     never from a client-claimed `act:` partition (the partition is stamped
     from the authenticated uid + validated peer, T04 §3 analogue);
  3. durable append to the Journal (Ra quorum) under a deterministic event id
     `act:{uid}:{peer}:{action}:{target}`; duplicate == same-shape CONFIRM
     (machine idempotency, devack §4 precedent);
  4. CONFIRM receipt `{accepted}` echoes the deterministic id — projection
     into the PG read model is an asynchronous fact (read cursor → msg_read,
     ack → per-device delivery mark, msg_journal_c2c_action_projection).

Fail-closed: any Journal unreachability/timeout answers
`c2c_action_rejected{reason:"ACT_REJECTED_TRANSIENT"}` so existing client
retry queues back off. Shape/authority violations answer
`c2c_action_rejected{reason:"ACT_REJECTED_INVALID"}` — retrying them can
never succeed, so they must not be mistaken for transient failures.
""".

-export([
    c2c_action/3,
    decode_event/1,
    action_partition_key/2,
    action_event_id/4
]).

-define(EVENT_TYPE, <<"message.c2c.action.v1">>).
-define(SCHEMA_VERSION, 1).
-define(PRODUCER_ID, <<"c2c_action_service">>).
-define(DEFAULT_ENV, <<"pro">>).
-define(ACTION_READ, <<"read">>).
-define(ACTION_ACK, <<"ack">>).
-define(REASON_TRANSIENT, <<"ACT_REJECTED_TRANSIENT">>).
-define(REASON_INVALID, <<"ACT_REJECTED_INVALID">>).
%% Freeze v1 caps the target batch: one request = one WAL event = one CONFIRM.
%% 200 mirrors the REST offline_ack batch ceiling; larger batches must be split
%% client-side so a single retry unit stays bounded.
-define(MAX_TARGETS, 200).

%% ===================================================================
%% WS entry (registered in imboy_ws_action_registry:
%%   {<<"c2c">>, <<"read_action">>, ?MODULE, c2c_action}
%%   {<<"c2c">>, <<"ack_action">>, ?MODULE, c2c_action})
%% ===================================================================

-spec c2c_action(binary(), integer(), map()) -> ok | {reply, map()}.
c2c_action(MsgId, CurrentUid, Data) when is_map(Data) ->
    Payload = maps:get(<<"payload">>, Data, #{}),
    %% journal_auth_context is an ATOM key (server-stamped, never client JSON).
    Auth = maps:get(journal_auth_context, Data, #{}),
    case session_gate(Auth, CurrentUid) of
        {ok, Uid, Did} ->
            handle_frame(MsgId, Uid, Did, Payload, session_proof(Auth));
        %% Gate failures keep the devack wire contract: TRANSIENT so existing
        %% client retry queues back off identically (internal reason logged).
        GateError ->
            {reply,
                transient_reject(MsgId, frame_partition_key(Payload), GateError, #{
                    correlation => <<>>
                })}
    end;
c2c_action(MsgId, _CurrentUid, _Data) ->
    {reply, invalid_reject(MsgId, <<"">>, invalid_frame_data)}.

%% The reject envelope may echo the client-supplied coordinate (devack
%% convention); it is informational only — never an authority.
frame_partition_key(Payload) when is_map(Payload) ->
    case maps:get(<<"partition_key">>, Payload, <<>>) of
        Key when is_binary(Key) -> Key;
        _ -> <<>>
    end;
frame_partition_key(_) ->
    <<>>.

%% The lease/session gate: route entry State already passed WS authentication;
%% the stamped journal_auth_context must agree with the routed uid and carry a
%% non-empty device id. Anything else fails closed (devack-identical shape).
session_gate(#{current_uid := AuthUid, auth_did := Did}, CurrentUid) when
    is_integer(AuthUid),
    AuthUid > 0,
    AuthUid =:= CurrentUid,
    is_binary(Did),
    byte_size(Did) > 0
->
    {ok, AuthUid, Did};
session_gate(#{}, _) ->
    {error, missing_auth_context};
session_gate(_, _) ->
    {error, auth_context_mismatch}.

handle_frame(MsgId, Uid, Did, Payload, Proof) when is_map(Payload) ->
    case parse_frame(Uid, Payload) of
        {ok, #{action := Action, peer := Peer, targets := Targets} = Frame} ->
            accept(MsgId, Uid, Did, Proof, Action, Peer, Targets, Frame);
        {error, Reason} ->
            {reply, invalid_reject(MsgId, <<"">>, Reason)}
    end;
handle_frame(MsgId, _Uid, _Did, Payload, _Proof) ->
    {reply, invalid_reject(MsgId, <<"">>, {invalid_frame_payload, Payload})}.

%% Best-effort session proof (same pattern as msg_journal_device_ack): local
%% routing ignores Proof, remote routing requires it (fail-closed by client).
session_proof(Auth) ->
    try msg_journal_ws_session:proof(Auth) of
        {ok, Proof} ->
            Proof;
        {error, Reason} ->
            logger:warning("c2c_action session proof unavailable reason=~p", [Reason]),
            undefined
    catch
        Class:_Reason ->
            logger:warning("c2c_action session proof crashed class=~p", [Class]),
            undefined
    end.

%% Frame validation. uid/did come from the connection context (never the frame);
%% the frame supplies the action, the conversation coordinate (cursor key or
%% explicit peer) and the target msg_ids.
parse_frame(Uid, Payload) ->
    case validate_action(maps:get(<<"action">>, Payload, undefined)) of
        {ok, Action} ->
            case validate_conversation(Uid, Payload) of
                {ok, Peer} -> validate_targets(Uid, Peer, Action, Payload);
                {error, _} = Error -> Error
            end;
        {error, _} = Error ->
            Error
    end.

validate_action(Action) when Action =:= ?ACTION_READ; Action =:= ?ACTION_ACK ->
    {ok, Action};
validate_action(_) ->
    {error, invalid_action}.

%% Conversation authority: the peer must land in the authenticated user's own
%% C2C conversation domain. Two accepted wire forms:
%%   - <<"partition_key">> = owned `c2c:{min}:{max}` cursor key (devack shape);
%%   - <<"peer">> = decimal peer uid.
%% A client-claimed `act:` partition is never trusted as a coordinate.
validate_conversation(Uid, Payload) ->
    case maps:get(<<"partition_key">>, Payload, undefined) of
        undefined ->
            case parse_decimal(maps:get(<<"peer">>, Payload, undefined)) of
                {ok, Peer} when Peer > 0, Peer =/= Uid -> {ok, Peer};
                _ -> {error, invalid_conversation}
            end;
        Key when is_binary(Key), byte_size(Key) > 0 ->
            case validate_cursor_key(Uid, Key) of
                {ok, Peer} -> {ok, Peer};
                {error, _} = Error -> Error
            end;
        _ ->
            {error, invalid_conversation}
    end.

validate_cursor_key(Uid, Key) ->
    case uids_from_cursor_key(Key) of
        {ok, [Min, Max]} when Min > 0, Max > 0, Min =/= Max ->
            %% Session gate: the user may only act on cursor keys of their own
            %% conversation domains (devack-identical ownership check).
            Peer =
                case Uid of
                    Min -> Max;
                    Max -> Min;
                    _ -> 0
                end,
            case Peer > 0 andalso msg_archive_ds:conv_key_c2c(Uid, Peer) =:= Key of
                true -> {ok, Peer};
                false -> {error, cursor_key_not_owned}
            end;
        _ ->
            {error, invalid_cursor_key}
    end.

uids_from_cursor_key(Key) ->
    case binary:split(Key, <<":">>, [global]) of
        [<<"c2c">>, MinBin, MaxBin] ->
            case {parse_decimal(MinBin), parse_decimal(MaxBin)} of
                {{ok, Min}, {ok, Max}} -> {ok, [Min, Max]};
                _ -> {error, invalid_cursor_key}
            end;
        _ ->
            {error, invalid_cursor_key}
    end.

validate_targets(Uid, Peer, Action, Payload) ->
    case normalize_targets(maps:get(<<"msg_ids">>, Payload, undefined)) of
        {ok, Targets} ->
            ReadAt = read_at(Payload),
            {ok, #{
                action => Action,
                peer => Peer,
                targets => Targets,
                read_at => ReadAt,
                correlation => maps:get(<<"correlation">>, Payload, <<>>),
                env => env(Payload)
            }};
        {error, Reason} ->
            {error, {invalid_targets, Reason, {uid, Uid, peer, Peer, action, Action}}}
    end.

%% Targets are decimal-string msg ids on the wire (64-bit-safe JSON); integer
%% forms are accepted leniently and normalized to binaries so the event payload
%% and the projector see one canonical shape.
normalize_targets([_ | _] = List) when length(List) =< ?MAX_TARGETS ->
    normalize_targets(List, []);
normalize_targets(List) when is_list(List) ->
    {error, {batch_size_exceeded, length(List)}};
normalize_targets(_) ->
    {error, not_a_list}.

normalize_targets([], Acc) ->
    {ok, lists:usort(lists:reverse(Acc))};
normalize_targets([Id | Rest], Acc) when is_binary(Id) ->
    case byte_size(Id) > 0 andalso byte_size(Id) =< 64 of
        true -> normalize_targets(Rest, [Id | Acc]);
        false -> {error, {invalid_msg_id, Id}}
    end;
normalize_targets([Id | Rest], Acc) when is_integer(Id), Id > 0 ->
    normalize_targets(Rest, [integer_to_binary(Id) | Acc]);
normalize_targets([Id | _], _) ->
    {error, {invalid_msg_id, Id}}.

%% Client-claimed read_at (ms) is honored when present; the server admission
%% time (judged_at) is always stamped so the projector can distinguish claims
%% from admission facts.
read_at(Payload) ->
    case parse_decimal(maps:get(<<"read_at">>, Payload, undefined)) of
        {ok, Ms} when Ms >= 0 -> Ms;
        _ -> admission_ms()
    end.

admission_ms() ->
    erlang:system_time(millisecond).

env(Payload) ->
    case maps:get(<<"env">>, Payload, ?DEFAULT_ENV) of
        Env when is_binary(Env), byte_size(Env) > 0 -> Env;
        _ -> ?DEFAULT_ENV
    end.

%% The freeze wire form is a decimal string (64-bit-safe JSON); an integer form
%% is accepted leniently (devack parse_decimal analogue).
parse_decimal(Value) when is_integer(Value) ->
    {ok, Value};
parse_decimal(Value) when is_binary(Value) ->
    try
        {ok, binary_to_integer(Value)}
    catch
        _:_ -> {error, invalid_frame_payload}
    end;
parse_decimal(_) ->
    {error, invalid_frame_payload}.

%% ===================================================================
%% Durable append (generic ingest surface; no lease proof)
%% ===================================================================

accept(MsgId, Uid, Did, Proof, Action, Peer, Targets, Frame) ->
    PartitionKey = action_partition_key(Uid, Peer),
    EventId = action_event_id(Uid, Peer, Action, Targets),
    PayloadMap = event_payload_map(Uid, Did, PartitionKey, Action, Targets, Frame),
    JournalEvent = #{
        event_id => EventId,
        idempotency_key => EventId,
        partition_key => PartitionKey,
        schema_version => ?SCHEMA_VERSION,
        event_type => ?EVENT_TYPE,
        producer_id => ?PRODUCER_ID,
        payload => jsone:encode(PayloadMap)
    },
    case
        msg_journal_route:request(append_c2c_action, [
            Proof, JournalEvent, PayloadMap, journal_timeout()
        ])
    of
        {ok, {ok, Outcome, EventId, _Partition, _Seq}, _Leader} when
            Outcome =:= committed; Outcome =:= duplicate
        ->
            {reply, confirm_reply(MsgId, Uid, Peer, Action, Targets, EventId, Frame)};
        {ok, {ok, duplicate, _OtherEventId, _Partition, _Seq}, _Leader} ->
            %% Same idempotency_key under a different event id cannot happen with
            %% deterministic ids; treat as an unhealthy journal state (fail closed).
            {reply, transient_reject(MsgId, PartitionKey, idempotency_conflict, Frame)};
        {timeout, _ServerId} ->
            {reply, transient_reject(MsgId, PartitionKey, journal_timeout, Frame)};
        {error, _Reason} ->
            {reply, transient_reject(MsgId, PartitionKey, journal_unavailable, Frame)};
        _Other ->
            {reply, transient_reject(MsgId, PartitionKey, journal_unavailable, Frame)}
    end.

event_payload_map(Uid, Did, PartitionKey, Action, Targets, Frame) ->
    #{
        <<"env">> => maps:get(env, Frame),
        <<"uid">> => Uid,
        <<"did">> => Did,
        <<"peer">> => maps:get(peer, Frame),
        <<"action">> => Action,
        <<"partition_key">> => PartitionKey,
        <<"msg_ids">> => Targets,
        <<"read_at">> => maps:get(read_at, Frame),
        <<"judged_at">> => admission_ms(),
        <<"correlation">> => maps:get(correlation, Frame)
    }.

journal_timeout() ->
    case application:get_env(imboy_journal, default_timeout, 5000) of
        N when is_integer(N), N > 0 -> N;
        _ -> 5000
    end.

%% ===================================================================
%% Reply envelopes (devack §6 convention; default FRAME_TYPE_MSG_S2C)
%% ===================================================================

confirm_reply(MsgId, Uid, Peer, Action, Targets, EventId, Frame) ->
    Base = message_ds:assemble_s2c(MsgId, <<"c2c_action_confirm">>, <<>>),
    %% <<"action">> stays the envelope name (client dispatch); the semantic
    %% action travels in <<"c2c_action">>.
    Base#{
        <<"partition_key">> => action_partition_key(Uid, Peer),
        <<"c2c_action">> => Action,
        <<"event_id">> => EventId,
        <<"msg_ids">> => Targets,
        <<"correlation">> => maps:get(correlation, Frame)
    }.

transient_reject(MsgId, PartitionKey, InternalReason, Frame) ->
    reject_reply(MsgId, PartitionKey, ?REASON_TRANSIENT, InternalReason, Frame).

invalid_reject(MsgId, PartitionKey, InternalReason) ->
    reject_reply(MsgId, PartitionKey, ?REASON_INVALID, InternalReason, #{
        correlation => <<>>
    }).

reject_reply(MsgId, PartitionKey, Reason, InternalReason, Frame) ->
    Base = message_ds:assemble_s2c(MsgId, <<"c2c_action_rejected">>, <<>>),
    Base#{
        <<"partition_key">> => PartitionKey,
        <<"reason">> => Reason,
        <<"correlation">> => maps:get(correlation, Frame, <<>>),
        <<"log">> => internal_reason(InternalReason)
    }.

internal_reason(Reason) when is_atom(Reason) -> atom_to_binary(Reason, utf8);
internal_reason(Reason) -> iolist_to_binary(io_lib:format("~0p", [Reason])).

%% ===================================================================
%% Journal event identity (freeze v1 §1)
%% ===================================================================

%% One actor-conversation one partition: `act:{uid}:{peer}` (freeze v1).
action_partition_key(Uid, Peer) when is_integer(Uid), Uid > 0, is_integer(Peer), Peer > 0 ->
    <<"act:", (integer_to_binary(Uid))/binary, ":", (integer_to_binary(Peer))/binary>>.

%% Deterministic id == idempotency_key (freeze v1):
%%   `act:{uid}:{peer}:{action}:{target}` where the target slot is the plain
%%   msg id for a single-target request and `batch:{sha256 hex}` over the
%%   sorted target set for multi-target requests (one request = one event =
%%   one CONFIRM; a retried identical request maps to the same id and the
%%   machine idempotency table dedupes it).
action_event_id(Uid, Peer, Action, Targets) when is_list(Targets), Targets =/= [] ->
    TargetKey = target_key(Targets),
    iolist_to_binary([
        <<"act:">>,
        integer_to_binary(Uid),
        <<":">>,
        integer_to_binary(Peer),
        <<":">>,
        Action,
        <<":">>,
        TargetKey
    ]).

target_key([Single]) when is_binary(Single) ->
    Single;
target_key(Targets) when is_list(Targets) ->
    %% Defensive normalization: the entry path already canonicalizes targets to
    %% binaries (normalize_targets); integer ids are tolerated for direct
    %% callers (tests/tools) so the digest always sees a valid iolist.
    Joined = lists:join(<<",">>, lists:sort([id_key(Id) || Id <- Targets])),
    <<"batch:", (binary:encode_hex(crypto:hash(sha256, Joined), lowercase))/binary>>.

id_key(Id) when is_binary(Id) -> Id;
id_key(Id) when is_integer(Id), Id > 0 -> integer_to_binary(Id).

%% ===================================================================
%% Event payload decode (shared with msg_journal_c2c_action_projection)
%% ===================================================================

%% Validate the frozen payload shape. Required typed fields; unknown extra
%% fields are tolerated for additive evolution. The partition_key must equal
%% the canonical `act:{uid}:{peer}` rendering of the embedded identity so a
%% partition/identity mismatch is caught at decode time, not at apply time.
decode_event(Binary) when is_binary(Binary) ->
    try jsone:decode(Binary, [{object_format, map}]) of
        Payload when is_map(Payload) -> validate_event_payload(Payload);
        _ -> {error, invalid_action_event_payload}
    catch
        _Class:_Reason -> {error, invalid_action_event_payload}
    end;
decode_event(_) ->
    {error, invalid_action_event_payload}.

validate_event_payload(Payload) ->
    Uid = maps:get(<<"uid">>, Payload, undefined),
    Peer = maps:get(<<"peer">>, Payload, undefined),
    Action = maps:get(<<"action">>, Payload, undefined),
    ReadAt = maps:get(<<"read_at">>, Payload, undefined),
    JudgedAt = maps:get(<<"judged_at">>, Payload, undefined),
    Targets = maps:get(<<"msg_ids">>, Payload, undefined),
    Scalars =
        is_integer(Uid) andalso Uid > 0 andalso
            is_integer(Peer) andalso Peer > 0 andalso Peer =/= Uid andalso
            is_integer(ReadAt) andalso ReadAt >= 0 andalso
            is_integer(JudgedAt) andalso JudgedAt >= 0 andalso
            (Action =:= ?ACTION_READ orelse Action =:= ?ACTION_ACK),
    Binaries = lists:all(
        fun(Key) ->
            Value = maps:get(Key, Payload, undefined),
            is_binary(Value)
        end,
        [<<"env">>, <<"did">>, <<"partition_key">>, <<"correlation">>]
    ),
    DidOk =
        case maps:get(<<"did">>, Payload, undefined) of
            Did when is_binary(Did) -> byte_size(Did) > 0;
            _ -> false
        end,
    TargetsOk =
        is_list(Targets) andalso
            Targets =/= [] andalso
            lists:all(
                fun(Id) -> is_binary(Id) andalso byte_size(Id) > 0 end,
                Targets
            ),
    PartitionOk =
        case {Scalars, is_binary(maps:get(<<"partition_key">>, Payload, undefined))} of
            {true, true} ->
                maps:get(<<"partition_key">>, Payload) =:= action_partition_key(Uid, Peer);
            _ ->
                false
        end,
    EnvOk =
        case maps:get(<<"env">>, Payload, undefined) of
            Env when is_binary(Env) -> byte_size(Env) > 0;
            _ -> false
        end,
    case
        Scalars andalso Binaries andalso DidOk andalso TargetsOk andalso PartitionOk andalso
            EnvOk
    of
        true -> {ok, Payload};
        false -> {error, invalid_action_event_payload}
    end.
