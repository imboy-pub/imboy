-module(msg_journal_c2c_action_revoke_edit).
-moduledoc """
C2C revoke/edit action channel over the Journal WAL (PG30-ACTIONS-24H T-C,
freeze v1).

Acceptance-time window judgment: the WS handler decides with the **server
clock** at acceptance time (`judged_at`), so the decision happens while BEAM is
running — even when PostgreSQL is down (short-stop probe). Before judging, the
handler verifies the target's birth time from the **journal record itself**
(bounded backward scan of the conversation's `c2c:` message partition for the
target msg_id; the window bounds the scan — a 120s revoke can only target
events newer than `judged_at - window`): the journal is the upstream authority
PG's `accepted_at` is projected FROM. A passing judgment is committed to the
Journal as `message.c2c.action.v1` and acknowledged with `{accepted,
judged_at}`. After recovery the projector (in
`msg_journal_c2c_action_revoke_edit_projection`) re-verifies the window with
the FUSED guard — `commit_action_tx/9` anchors the PG-side window at the
frozen `judged_at` against the PG-authoritative target time — so a forged
widened window is refused at the effect with no separate lookup, and the
action replays through the existing replay-safe PG action logic.

Contract (freeze v1):
  - event_type = `message.c2c.action.v1`;
  - partition = `act:{uid}:{peer}` (one conversation one partition);
  - event_id / idempotency_key deterministic:
    `act:{uid}:{peer}:{action}:{target_msg_id}` — a retried frame maps to the
    same event id and the machine dedupes it;
  - no lease proof: the generic ingest surface is used and the handler-side
    session gate carries authentication (devack-isomorphic);
  - windows: revoke `Now - target_created_at <= 120_000ms`,
    edit `<= 86_400_000ms`; boundary `==` stays inside (mirror of
    msg_c2c_logic:trusted_window_decision). Missing client
    `target_created_at` fails closed (rejected).

Time anchors (wedge-fix round 2 — the client claim is no longer trusted):
  1. journal birth verified → judged against the journal server timestamp;
  2. scan definitively covers the window bound without the target → rejected
     `target_not_found` at admission (forged fresh claim, ancient or
     nonexistent target — never enters the WAL);
  3. journal read unavailable / page cap hit → provisional judgment on the
     client claim (event marked `birth_source=client_claim`); the fused PG
     guard at projection is the anti-forgery backstop.

Unsupported classes fail closed: E2EE (ciphertext) frames and non-text edits
are rejected at acceptance (E2EE-in-WAL is an owner-marked TODO for a separate
effort).

Wire receipts (FRAME_TYPE_MSG_S2C shapes, devack-isomorphic):
  - accepted: `journal_action_accepted` with `status=accepted`, `judged_at`,
    `partition_key`, `correlation=event_id`;
  - rejected: `journal_action_rejected` with `status=rejected` and a
    SCREAMING_SNAKE `reason` (`WINDOW_EXPIRED`,
    `MISSING_TARGET_CREATED_AT`, `TARGET_NOT_FOUND`, `INVALID_FRAME`,
    `ACTION_JOURNAL_TRANSIENT`, `AUTH_CONTEXT_INVALID`). Journal
    unreachability answers TRANSIENT so the client's retry queue backs off;
    the deterministic id keeps retries idempotent.
""".

-export([
    revoke/3,
    edit/3,
    decode_event/1,
    partition_key/2,
    event_id/4,
    window_decision/3,
    window_ms/1,
    cache_clear/0
]).

-define(EVENT_TYPE, <<"message.c2c.action.v1">>).
-define(SCHEMA_VERSION, 1).
-define(PROTOCOL_VERSION, 1).
-define(PRODUCER_ID, <<"c2c_action_revoke_edit_service">>).
-define(DEFAULT_ENV, <<"pro">>).
-define(ACTION_REVOKE, <<"revoke">>).
-define(ACTION_EDIT, <<"edit">>).
%% freeze v1 §3: revoke 2 minutes, edit 24 hours (accepted-time basis).
-define(REVOKE_WINDOW_MS, 120000).
-define(EDIT_WINDOW_MS, 86400000).
%% Admission-time journal birth scan (wedge-fix round 2): the window bounds
%% the scan, a page-granular stop needs a skew margin (NTP between BEAM and
%% the Ra nodes), and the cap keeps a busy 24h edit scan bounded (cap hit =
%% unverifiable = provisional claim judgment; the fused PG guard backstops).
-define(BIRTH_SCAN_SKEW_MS, 10000).
-define(BIRTH_SCAN_MAX_PAGES, 10).
-define(BIRTH_SCAN_PAGE_SIZE, 200).
-define(C2C_MSG_EVENT_TYPE, <<"message.c2c.accepted">>).

%% ===================================================================
%% WS entries (registered in imboy_ws_action_registry:
%%   {<<"c2c">>, <<"journal_message_revoke">>, ?MODULE, revoke}
%%   {<<"c2c">>, <<"journal_message_edit">>, ?MODULE, edit})
%% ===================================================================

-spec revoke(binary(), integer(), map()) -> ok | {reply, map()}.
revoke(MsgId, CurrentUid, Data) ->
    action(?ACTION_REVOKE, MsgId, CurrentUid, Data).

-spec edit(binary(), integer(), map()) -> ok | {reply, map()}.
edit(MsgId, CurrentUid, Data) ->
    action(?ACTION_EDIT, MsgId, CurrentUid, Data).

action(Action, MsgId, CurrentUid, Data) when is_binary(Action), is_binary(MsgId), is_map(Data) ->
    Auth = maps:get(journal_auth_context, Data, #{}),
    To = maps:get(<<"to">>, Data, <<>>),
    case session_gate(Auth, CurrentUid) of
        {ok, Uid, Did} ->
            handle_frame(Action, MsgId, Uid, Did, To, Data);
        GateError ->
            {reply,
                reject_reply(
                    MsgId, To, Action, <<>>, auth_reject_reason(GateError), elib_dt:millisecond()
                )}
    end;
action(Action, MsgId, _CurrentUid, _Data) ->
    {reply, reject_reply(MsgId, <<>>, Action, <<>>, invalid_frame, elib_dt:millisecond())}.

%% The lease/session gate (devack-isomorphic copy; each action track keeps its
%% own helper so tracks merge without cross-references). Route entry State has
%% already passed WS authentication; the stamped journal_auth_context (never
%% copied from client JSON) must agree with the routed uid and carry a
%% non-empty device id. Anything else fails closed.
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

auth_reject_reason(missing_auth_context) -> auth_context_invalid;
auth_reject_reason(auth_context_mismatch) -> auth_context_invalid;
auth_reject_reason(_) -> auth_context_invalid.

handle_frame(Action, MsgId, Uid, Did, To, Data) when
    is_map(Data), is_binary(MsgId), byte_size(MsgId) > 0, byte_size(MsgId) =< 50
->
    Payload = maps:get(<<"payload">>, Data, #{}),
    case parse_frame(Action, Uid, To, Payload) of
        {ok, #{peer := PeerId, target := Target, claimed_created_at := Claimed} = Frame0} ->
            %% The frame id doubles as the PG action receipt request_id (legacy
            %% c2c_action_receipt wire shape); bounded by the varchar(50)
            %% receipt column.
            Frame = Frame0#{request_msg_id => MsgId},
            judge_and_append(Action, MsgId, Uid, Did, To, PeerId, Target, Claimed, Frame);
        {error, Reason} ->
            {reply, reject_reply(MsgId, To, Action, <<>>, frame_reject_reason(Reason), now_ms())}
    end;
handle_frame(Action, MsgId, _Uid, _Did, To, _Data) ->
    {reply, reject_reply(MsgId, To, Action, <<>>, invalid_frame, now_ms())}.

frame_reject_reason(missing_target_created_at) -> missing_target_created_at;
frame_reject_reason(invalid_frame_payload) -> invalid_frame;
frame_reject_reason(_) -> invalid_frame.

%% Frame validation. uid/did come from the connection context (never the
%% frame); the frame supplies the peer, the target msg id, the provisional
%% target_created_at and — for edits — the replacement text content.
parse_frame(Action, _Uid, To, Payload) when is_map(Payload), is_binary(To) ->
    case parse_peer(To) of
        {ok, PeerId} ->
            Target = maps:get(<<"original_msg_id">>, Payload, <<>>),
            case
                is_binary(Target) andalso byte_size(Target) > 0 andalso
                    plain_frame_ok(Action, Payload) =:= ok
            of
                true -> parse_target_created_at(Action, PeerId, Target, Payload);
                false -> {error, invalid_frame_payload}
            end;
        {error, Reason} ->
            {error, Reason}
    end;
parse_frame(_Action, _Uid, _To, _Payload) ->
    {error, invalid_frame_payload}.

%% v1 channel scope (freeze §2; E2EE-in-WAL is a separate TODO): plaintext
%% frames only. e2ee must be absent/null; edits carry a non-empty text
%% content; the legacy action/msg_type noise must not smuggle extra classes.
plain_frame_ok(Action, Payload) ->
    E2eeOk = maps:get(<<"e2ee">>, Payload, null) =:= null,
    ExtraKeys = maps:without(
        [<<"original_msg_id">>, <<"target_created_at">>, <<"content">>], Payload
    ),
    case {E2eeOk, map_size(ExtraKeys)} of
        {true, 0} ->
            Content = maps:get(<<"content">>, Payload, <<>>),
            case Action of
                ?ACTION_EDIT when is_binary(Content), byte_size(Content) > 0 -> ok;
                ?ACTION_EDIT -> content_required;
                ?ACTION_REVOKE -> ok;
                _ -> unsupported_action
            end;
        {false, _} ->
            e2ee_unsupported;
        _ ->
            unsupported_payload_keys
    end.

parse_target_created_at(Action, PeerId, Target, Payload) ->
    case parse_decimal(maps:get(<<"target_created_at">>, Payload, undefined)) of
        {ok, Ms} when Ms > 0 ->
            Content =
                case Action of
                    ?ACTION_EDIT -> maps:get(<<"content">>, Payload);
                    _ -> <<>>
                end,
            {ok, #{
                peer => PeerId,
                target => Target,
                claimed_created_at => Ms,
                content => Content
            }};
        %% fail-closed (freeze v1 §3): no claim, no provisional judgment.
        _ ->
            {error, missing_target_created_at}
    end.

parse_peer(To) when is_binary(To) ->
    case parse_decimal(To) of
        {ok, PeerId} when PeerId > 0 -> {ok, PeerId};
        _ -> {error, invalid_frame_payload}
    end;
parse_peer(_) ->
    {error, invalid_frame_payload}.

%% The freeze wire form for numeric fields is a decimal string (64-bit-safe
%% JSON); an integer form is accepted leniently. ec_cnv:to_integer crashes on
%% undefined/garbage, so the gate parses locally and fails closed instead.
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
%% Acceptance-time window judgment (freeze v1 §3)
%% ===================================================================

%% Pure decision core (exported for tests and projection parity). Basis is the
%% client-claimed target_created_at at acceptance, and the authoritative PG
%% created_at at projection — both compared against the same window with the
%% same boundary semantics (> window expires, == stays inside).
-spec window_decision(binary(), integer(), integer()) ->
    ok | {expired, NowMs :: integer()} | {error, invalid_created_at}.
window_decision(Action, NowMs, CreatedAtMs) when is_binary(Action), is_integer(NowMs) ->
    case {window_ms(Action), CreatedAtMs} of
        {WindowMs, Ms} when is_integer(WindowMs), WindowMs > 0, is_integer(Ms), Ms > 0 ->
            case NowMs - Ms > WindowMs of
                true -> {expired, NowMs};
                false -> ok
            end;
        _ ->
            {error, invalid_created_at}
    end;
window_decision(_Action, _NowMs, _CreatedAtMs) ->
    {error, invalid_created_at}.

-spec window_ms(binary()) -> pos_integer().
window_ms(?ACTION_REVOKE) -> ?REVOKE_WINDOW_MS;
window_ms(?ACTION_EDIT) -> ?EDIT_WINDOW_MS.

judge_and_append(Action, MsgId, Uid, Did, To, PeerId, Target, Claimed, Frame) ->
    Now = now_ms(),
    case journal_birth_verify(Action, Now, Uid, PeerId, Target) of
        {verified, BirthMs} ->
            judge_and_append(
                Action, MsgId, Uid, Did, To, PeerId, Target, Now, Frame, journal, BirthMs
            );
        definitive_not_found ->
            %% The authoritative scan covered the whole window bound without
            %% finding the target: forged fresh claim, ancient or nonexistent
            %% message — the action cannot be admitted and never enters the
            %% WAL (wedge prevention at the source).
            {reply, reject_reply(MsgId, To, Action, Target, target_not_found, Now)};
        unverifiable ->
            %% Journal read unavailable or scan cap hit: provisional judgment
            %% on the client claim (frozen v1 behavior); the event is marked
            %% and the fused PG guard at projection is the anti-forgery
            %% backstop.
            judge_and_append(
                Action, MsgId, Uid, Did, To, PeerId, Target, Now, Frame, client_claim, Claimed
            )
    end.

judge_and_append(Action, MsgId, Uid, Did, To, PeerId, Target, Now, Frame, BirthSource, BirthMs) ->
    case window_decision(Action, Now, BirthMs) of
        ok ->
            append_to_journal(
                Action, MsgId, Uid, Did, To, PeerId, Target, Now, Frame, BirthSource, BirthMs
            );
        {expired, _ExpiredAt} ->
            {reply, reject_reply(MsgId, To, Action, Target, window_expired, Now)};
        {error, invalid_created_at} ->
            %% window_decision re-guard: unreachable after parse_frame, kept
            %% fail-closed in case callers bypass the frame gate.
            {reply, reject_reply(MsgId, To, Action, Target, missing_target_created_at, Now)}
    end.

%% Steps: durable append to the Journal (Ra quorum). Machine idempotency —
%% deterministic event id — answers a duplicate with the same-shape accepted
%% receipt (freeze v1 §1/§3).
append_to_journal(
    Action, MsgId, Uid, Did, To, PeerId, Target, JudgedAt, Frame, BirthSource, BirthMs
) ->
    EventId = event_id(Uid, PeerId, Action, Target),
    Partition = partition_key(Uid, PeerId),
    JournalEvent = #{
        event_id => EventId,
        idempotency_key => EventId,
        partition_key => Partition,
        schema_version => ?SCHEMA_VERSION,
        event_type => ?EVENT_TYPE,
        producer_id => ?PRODUCER_ID,
        payload =>
            event_payload(Uid, Did, PeerId, Action, Target, JudgedAt, Frame, BirthSource, BirthMs)
    },
    Transient = fun(InternalReason) ->
        %% Internal detail stays in the log; the wire keeps the minimal shape.
        ok = logger:warning(
            "[msg_journal_c2c_action_revoke_edit] transient reject action=~ts target=~ts "
            "reason=~p",
            [Action, Target, InternalReason]
        ),
        {reply, reject_reply(MsgId, To, Action, Target, action_journal_transient, now_ms())}
    end,
    case imboy_journal:append(JournalEvent, journal_timeout()) of
        {ok, {ok, Outcome, EventId, _Partition, _Seq}, _Leader} when
            Outcome =:= committed; Outcome =:= duplicate
        ->
            {reply, accept_reply(MsgId, To, Action, Target, Partition, EventId, JudgedAt)};
        {ok, {ok, duplicate, _OtherEventId, _Partition, _Seq}, _Leader} ->
            %% Same idempotency_key under a different event id cannot happen
            %% with deterministic ids; treat as an unhealthy journal state.
            Transient(idempotency_conflict);
        {timeout, _ServerId} ->
            Transient(journal_timeout);
        {error, _Reason} ->
            Transient(journal_unavailable);
        _Other ->
            Transient(journal_unavailable)
    end.

event_payload(Uid, Did, PeerId, Action, Target, JudgedAt, Frame, BirthSource, BirthMs) ->
    jsone:encode(
        #{
            <<"env">> => ?DEFAULT_ENV,
            <<"uid">> => Uid,
            <<"did">> => Did,
            <<"peer">> => PeerId,
            <<"action">> => Action,
            <<"target_msg_id">> => Target,
            %% The client frame id doubles as the PG action receipt request_id
            %% (existing c2c_action_receipt wire shape, contract §7). The
            %% deterministic event id above stays the Journal identity only —
            %% the receipt column is varchar(50) and cannot hold two TSIDs.
            <<"request_msg_id">> => maps:get(request_msg_id, Frame),
            %% Provisional client claim; the projector's fused PG guard
            %% re-judges the window with this event's frozen judged_at and the
            %% PG-authoritative target time.
            <<"target_created_at">> => maps:get(claimed_created_at, Frame),
            %% Where the admission-time judgment basis came from:
            %% `journal` = the journal record's server timestamp (authoritative
            %% upstream of the PG accepted_at projection); `client_claim` =
            %% unverifiable at admission (journal read failed / page cap) and
            %% the fused PG guard is the only backstop.
            <<"birth_source">> =>
                case BirthSource of
                    journal -> <<"journal">>;
                    client_claim -> <<"client_claim">>
                end,
            <<"birth_ms">> => BirthMs,
            <<"content">> => maps:get(content, Frame, <<>>),
            <<"judged_at">> => JudgedAt,
            <<"protocol_version">> => ?PROTOCOL_VERSION
        },
        [native_utf8]
    ).

%% ===================================================================
%% Reply envelopes ({accepted, judged_at} receipt; never FRAME_TYPE 0x03)
%% ===================================================================

accept_reply(MsgId, To, Action, Target, Partition, EventId, JudgedAt) ->
    Base = message_ds:assemble_s2c(MsgId, <<"journal_action_accepted">>, To),
    Base#{
        <<"partition_key">> => Partition,
        <<"action">> => Action,
        <<"target_msg_id">> => Target,
        <<"status">> => <<"accepted">>,
        %% The acceptance-time server clock is the frozen judgment the
        %% projector re-verifies against the authoritative created_at.
        <<"judged_at">> => JudgedAt,
        <<"correlation">> => EventId
    }.

reject_reply(MsgId, To, Action, Target, Reason, NowMs) when is_atom(Reason) ->
    Base = message_ds:assemble_s2c(MsgId, <<"journal_action_rejected">>, To),
    Base#{
        %% Observability partition for the peer when parseable ("act:*:{peer}",
        %% the uid is not always known on early reject paths); accepted
        %% receipts always carry the exact partition.
        <<"partition_key">> => reject_partition(To),
        <<"action">> => Action,
        <<"target_msg_id">> => Target,
        <<"status">> => <<"rejected">>,
        <<"reason">> => atom_to_binary(Reason, utf8),
        <<"judged_at">> => NowMs,
        <<"correlation">> => <<>>
    }.

reject_partition(To) ->
    case parse_peer(To) of
        {ok, PeerId} -> <<"act:*:", (integer_to_binary(PeerId))/binary>>;
        _ -> <<>>
    end.

%% ===================================================================
%% Admission-time journal birth verification (wedge-fix round 2)
%% ===================================================================

%% Verify the target message's birth time from the journal record before the
%% window judgment: bounded backward scan of the conversation's `c2c:` message
%% partition (same builder the writer used) for the target msg_id. The window
%% itself bounds the scan — an in-window revoke can only target events newer
%% than `judged_at - window - skew`, so a forged fresh claim finds nothing in
%% that range and is rejected at admission, never entering the WAL.
%%
%% Verdicts:
%%   - {verified, BirthMs}: the journal record's server timestamp
%%     (accepted_at > server_ts > created_at — mirrors
%%     msg_store_repo:resolve_accepted_ms) — the authoritative basis;
%%   - definitive_not_found: the scan covered the whole window bound (or the
%%     partition never existed / reached seq 1) without the target — forged,
%%     ancient or nonexistent target, fail closed;
%%   - unverifiable: journal read failed or page cap hit before covering the
%%     bound — provisional claim judgment, fused PG guard backstops.
-spec journal_birth_verify(binary(), integer(), integer(), integer(), binary()) ->
    {verified, integer()} | definitive_not_found | unverifiable.
journal_birth_verify(Action, JudgedAt, Uid, PeerId, Target) ->
    Partition = msg_journal_writer:c2c_partition_key(Uid, PeerId),
    BoundMs = JudgedAt - window_ms(Action) - ?BIRTH_SCAN_SKEW_MS,
    case journal_partition_head(Partition) of
        {ok, Head} when is_integer(Head), Head > 0 ->
            scan_pages(Partition, Head, Target, BoundMs, ?BIRTH_SCAN_MAX_PAGES);
        {ok, 0} ->
            %% Partition never existed: no journal-mode message was ever
            %% appended for this conversation — a young in-window target is
            %% impossible (cutover long past), so the claim is false or the
            %% message is ancient. Either way fail closed.
            definitive_not_found;
        _ ->
            unverifiable
    end.

scan_pages(_Partition, _High, _Target, _BoundMs, PagesLeft) when PagesLeft =< 0 ->
    unverifiable;
scan_pages(Partition, High, Target, BoundMs, PagesLeft) ->
    Limit = ?BIRTH_SCAN_PAGE_SIZE,
    FromSeq = max(1, High - Limit + 1),
    case read_birth_page(Partition, FromSeq, Limit) of
        {ok, Events} ->
            case scan_events(Events, Target, undefined) of
                {match, BirthMs} when is_integer(BirthMs), BirthMs > 0 ->
                    {verified, BirthMs};
                {match, _Unparseable} ->
                    %% Found the target but its record carries no usable time:
                    %% cannot judge authoritatively — degrade, don't guess.
                    unverifiable;
                {none, Min} ->
                    case page_covered_bound(Min, BoundMs) of
                        true ->
                            %% The whole page is older than the window bound;
                            %% everything further back is older still.
                            definitive_not_found;
                        _ ->
                            case FromSeq of
                                1 ->
                                    definitive_not_found;
                                _ ->
                                    scan_pages(
                                        Partition, FromSeq - 1, Target, BoundMs, PagesLeft - 1
                                    )
                            end
                    end
            end;
        error ->
            unverifiable
    end.

page_covered_bound(MinMs, BoundMs) when is_integer(MinMs) -> MinMs < BoundMs;
page_covered_bound(_, _) -> false.

%% Walk one page: {match, BirthMsOrUndefined} stops the scan; none carries the
%% minimum parseable birth on the page for the page-granular bound stop.
scan_events([], _Target, Min) ->
    {none, Min};
scan_events([Event | Rest], Target, Min) ->
    case birth_from_event(Event, Target) of
        {match, Birth} ->
            {match, Birth};
        {no_match, Birth} ->
            scan_events(Rest, Target, min_birth_ms(Min, Birth))
    end.

birth_from_event(Event, Target) when is_map(Event) ->
    case maps:get(event_type, Event, undefined) =:= ?C2C_MSG_EVENT_TYPE of
        false ->
            {no_match, undefined};
        true ->
            try jsone:decode(maps:get(payload, Event, undefined), [{object_format, map}]) of
                #{<<"msg_id">> := MsgId} = Payload when is_binary(MsgId) ->
                    Birth = resolve_event_birth_ms(Payload),
                    case MsgId =:= Target of
                        true -> {match, Birth};
                        false -> {no_match, Birth}
                    end;
                _ ->
                    {no_match, undefined}
            catch
                _:_ ->
                    {no_match, undefined}
            end
    end;
birth_from_event(_, _) ->
    {no_match, undefined}.

%% Same trust hierarchy as msg_store_repo:resolve_accepted_ms — accepted_at is
%% the trusted server acceptance stamp, server_ts/created_at are low-trust
%% fallbacks; all arrive as RFC3339 binaries.
resolve_event_birth_ms(Payload) ->
    resolve_event_birth_ms([<<"accepted_at">>, <<"server_ts">>, <<"created_at">>], Payload).

resolve_event_birth_ms([], _Payload) ->
    undefined;
resolve_event_birth_ms([Key | Rest], Payload) ->
    case maps:get(Key, Payload, undefined) of
        Bin when is_binary(Bin) ->
            try elib_dt:rfc3339_to(Bin, millisecond) of
                Ms when is_integer(Ms), Ms > 0 -> Ms;
                _ -> resolve_event_birth_ms(Rest, Payload)
            catch
                _:_ -> resolve_event_birth_ms(Rest, Payload)
            end;
        _ ->
            resolve_event_birth_ms(Rest, Payload)
    end.

min_birth_ms(undefined, Birth) ->
    case is_integer(Birth) of
        true -> Birth;
        false -> undefined
    end;
min_birth_ms(Min, Birth) when is_integer(Min), is_integer(Birth) ->
    min(Min, Birth);
min_birth_ms(Min, _) ->
    Min.

read_birth_page(Partition, FromSeq, Limit) ->
    try imboy_journal:read_partition_page(Partition, FromSeq, Limit, journal_timeout()) of
        {ok, {ok, Events}, _Leader} when is_list(Events) -> {ok, Events};
        {ok, Events, _Leader} when is_list(Events) -> {ok, Events};
        _ -> error
    catch
        _:_ -> error
    end.

journal_partition_head(Partition) ->
    %% LIVE WIRE SHAPE (live-node verified 2026-12-08): the raw ra return is a
    %% 3-tuple {ok, {ClusterMeta, [{Partition, HighSeq}]}, Leader}; tolerate
    %% every wrapper arity so the scan never degrades on shape alone.
    try imboy_journal:list_partitions() of
        {ok, {_Meta, Partitions}, _Leader} when is_list(Partitions) ->
            head_from_listing(Partitions, Partition);
        {ok, {_, Partitions}} when is_list(Partitions) ->
            head_from_listing(Partitions, Partition);
        {ok, Partitions, _Leader} when is_list(Partitions) ->
            head_from_listing(Partitions, Partition);
        {ok, Partitions} when is_list(Partitions) ->
            head_from_listing(Partitions, Partition);
        _ ->
            error
    catch
        _:_ -> error
    end.

head_from_listing(Partitions, Partition) ->
    case lists:keyfind(Partition, 1, Partitions) of
        {Partition, HighSeq} when is_integer(HighSeq), HighSeq >= 0 ->
            {ok, HighSeq};
        {Partition, _Malformed} ->
            error;
        false ->
            {ok, 0}
    end.

%% ===================================================================
%% Journal event identity (freeze v1 §1)
%% ===================================================================

%% One conversation one partition: per-conversation action order equals
%% partition order (Ra single order per partition).
-spec partition_key(integer(), integer()) -> binary().
partition_key(Uid, PeerId) when is_integer(Uid), Uid > 0, is_integer(PeerId), PeerId > 0 ->
    <<"act:", (integer_to_binary(Uid))/binary, ":", (integer_to_binary(PeerId))/binary>>.

%% Deterministic id == idempotency_key: a retried same-action frame maps to
%% the same event id and the machine idempotency table dedupes it.
-spec event_id(integer(), integer(), binary(), binary()) -> binary().
event_id(Uid, PeerId, Action, TargetMsgId) when
    is_integer(Uid),
    Uid > 0,
    is_integer(PeerId),
    PeerId > 0,
    is_binary(Action),
    is_binary(TargetMsgId)
->
    iolist_to_binary([
        <<"act:">>,
        integer_to_binary(Uid),
        <<":">>,
        integer_to_binary(PeerId),
        <<":">>,
        Action,
        <<":">>,
        TargetMsgId
    ]).

%% ===================================================================
%% Event payload decode (consumed by
%% msg_journal_c2c_action_revoke_edit_projection)
%% ===================================================================

%% Validate the frozen §1 payload shape. Required typed fields; unknown extra
%% fields are tolerated for additive evolution.
-spec decode_event(binary() | map()) -> {ok, map()} | {error, term()}.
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
    Target = maps:get(<<"target_msg_id">>, Payload, undefined),
    Claimed = maps:get(<<"target_created_at">>, Payload, undefined),
    JudgedAt = maps:get(<<"judged_at">>, Payload, undefined),
    Content = maps:get(<<"content">>, Payload, undefined),
    RequestMsgId = maps:get(<<"request_msg_id">>, Payload, undefined),
    Scalars =
        is_integer(Uid) andalso Uid > 0 andalso
            is_integer(Peer) andalso Peer > 0 andalso
            is_integer(Claimed) andalso Claimed > 0 andalso
            is_integer(JudgedAt) andalso JudgedAt > 0 andalso
            is_binary(Content) andalso
            is_binary(Target) andalso byte_size(Target) > 0 andalso
            is_binary(RequestMsgId) andalso byte_size(RequestMsgId) > 0 andalso
            (Action =:= ?ACTION_REVOKE orelse Action =:= ?ACTION_EDIT) andalso
            maps:get(<<"protocol_version">>, Payload, undefined) =:= ?PROTOCOL_VERSION,
    Binaries = lists:all(
        fun(Key) ->
            Value = maps:get(Key, Payload, undefined),
            is_binary(Value)
        end,
        [<<"env">>, <<"did">>]
    ),
    DidOk =
        case maps:get(<<"did">>, Payload, undefined) of
            Did when is_binary(Did) -> byte_size(Did) > 0;
            _ -> false
        end,
    EnvOk =
        case maps:get(<<"env">>, Payload, undefined) of
            Env when is_binary(Env) -> byte_size(Env) > 0;
            _ -> false
        end,
    %% Revoke carries no content (redaction target); an edit must carry text.
    ContentOk =
        case Action of
            ?ACTION_EDIT -> byte_size(Content) > 0;
            ?ACTION_REVOKE -> Content =:= <<>>
        end,
    case Scalars andalso Binaries andalso DidOk andalso EnvOk andalso ContentOk of
        true -> {ok, Payload};
        false -> {error, invalid_action_event_payload}
    end.

%% ===================================================================
%% Shared trivial helpers
%% ===================================================================

journal_timeout() ->
    case application:get_env(imboy_journal, default_timeout, 5000) of
        N when is_integer(N), N > 0 -> N;
        _ -> 5000
    end.

now_ms() ->
    elib_dt:millisecond().

%% Kept for symmetry with msg_journal_device_ack (per-track helper copies);
%% the revoke/edit channel holds no persistent_term cache today.
cache_clear() ->
    ok.
