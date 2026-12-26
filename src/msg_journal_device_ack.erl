-module(msg_journal_device_ack).
-moduledoc """
Device ACK event channel entry (M08 / C-04 方案A 冻结稿 §1/§3/§4/§6).

The authenticated device reports `applied_seq` for one C2C cursor key
(`c2c:{min_uid}:{max_uid}`, ADR §7). The server persists it as an independent
`sync.device_ack.v1` Journal event in the per-device `devack:{uid}:{did}`
partition (zero journal code changes: the generic ingest surface accepts any
event type / dynamically created partition) and the PG projector folds it into
`device_sync_cursor` (migration 316) with a monotonic CAS UPSERT.

Server processing order (T04 §6, freeze §6):
  1. session gate — the WS route only reaches this module on an authenticated
     connection; `journal_auth_context` (stamped by websocket_handler, never
     copied from client JSON) must carry a consistent (current_uid, auth_did);
  2. uid/did stamping from the connection context — frame `uid`/`did` values
     are never trusted (T04 §3);
  3. committed query (Journal-side per freeze §2) + AHEAD check
     (`applied_seq <= committed`), else `ACK_REJECTED_AHEAD`;
  4. durable append to the Journal (Ra quorum); duplicate == same-shape CONFIRM
     (machine idempotency, freeze §4);
  5. CONFIRM with `acked_seq` == the accepted `applied_seq` (never the observed
     committed — projection convergence is an asynchronous fact).

Fail-closed: any Journal unreachability/timeout or un-establishable committed
watermark answers `device_ack_rejected{reason:"ACK_REJECTED_TRANSIENT"}` so the
client's existing retry queue backs off; `ACK_REJECTED_NON_MONOTONIC` is a
reserved wire value this backend never emits (authority lives in the projector
CAS, freeze §4).
""".

-export([
    validate_envelope/1,
    device_ack/3,
    decode_event/1,
    devack_partition_key/2,
    devack_event_id/4,
    committed_for_partition/2,
    cache_clear/0
]).

-define(EVENT_TYPE, <<"sync.device_ack.v1">>).
-define(SCHEMA_VERSION, 1).
-define(PROTOCOL_VERSION, 1).
-define(PRODUCER_ID, <<"device_ack_service">>).
-define(DEFAULT_ENV, <<"pro">>).
-define(REASON_AHEAD, <<"ACK_REJECTED_AHEAD">>).
-define(REASON_TRANSIENT, <<"ACK_REJECTED_TRANSIENT">>).
%% Honest observation window (freeze §2): the AHEAD check is a sanity gate,
%% not a security boundary; a <=1s stale committed watermark is acceptable.
-define(DEFAULT_COMMITTED_TTL_MS, 1000).

%% ===================================================================
%% WS entry (registered in imboy_ws_action_registry:
%% {<<"c2c">>, <<"device_ack">>, ?MODULE, device_ack})
%% ===================================================================

%% @doc device_ack 信封校验（message_ds:validate_message/1 的 C2C/C2G
%% device_ack 分派入口）。device_ack 是游标控制帧（注册表含 c2c/c2g
%% device_ack），App 原生信封不带聊天消息字段；身份权威在会话门
%% （journal_auth_context），不信任客户端 from/to。信封校验整体落在本
%% 领域模块；e2ee 外层信封形态走 message_e2ee_envelope 同一入口。
%% 自 message_ds 纯移入，逻辑与错误码逐字保留（invalid_msgid /
%% invalid_device_ack_payload / e2ee_*）。
-spec validate_envelope(map()) -> {ok, map()} | {error, binary()}.
validate_envelope(Msg) ->
    case byte_size(maps:get(<<"id">>, Msg)) =< 40 of
        false ->
            {error, <<"invalid_msgid">>};
        true ->
            case maps:get(<<"payload">>, Msg, undefined) of
                Payload when is_map(Payload) ->
                    case
                        message_e2ee_envelope:validate_e2ee_envelope(
                            maps:get(<<"e2ee">>, Msg, null)
                        )
                    of
                        ok -> {ok, Msg};
                        {error, _} = Err -> Err
                    end;
                _ ->
                    {error, <<"invalid_device_ack_payload">>}
            end
    end.

-spec device_ack(binary(), integer(), map()) -> ok | {reply, map()}.
device_ack(MsgId, CurrentUid, Data) ->
    Payload = maps:get(<<"payload">>, Data, #{}),
    Auth = maps:get(journal_auth_context, Data, #{}),
    case session_gate(Auth, CurrentUid) of
        {ok, Uid, Did} ->
            handle_frame(MsgId, Uid, Did, Payload, session_proof(Auth));
        GateError ->
            %% 拒绝帧只带 TRANSIENT；内部原因落日志（见 accept 的 Transient）。
            logger:warning("device_ack gate rejected internal=~p", [GateError]),
            {reply, transient_reject(MsgId, frame_partition_key(Payload), GateError)}
    end.

%% 尽力而为的会话 proof：local 分流不用它（facade append 本就不带 proof，
%% 行为不变）；remote 分流必须有（undefined 由 client fail-closed 拒绝）。
%% 绝不抛出——proof 失败在 local 下不得改变既有 ACK 行为；失败必须留日志，
%% 否则 remote 拒绝无从归因。
%% Best-effort session proof: the local dispatch ignores it (the facade append
%% carries no proof, behaviour unchanged); remote requires one (undefined is
%% refused fail-closed by the client). Never throws — a proof failure must not
%% change the existing ACK behaviour under local, and it must leave a log line,
%% or a remote rejection is unattributable.
session_proof(Auth) ->
    try msg_journal_ws_session:proof(Auth) of
        {ok, Proof} ->
            Proof;
        {error, Reason} ->
            logger:warning("device_ack session proof unavailable reason=~p", [Reason]),
            undefined
    catch
        Class:_Reason ->
            logger:warning("device_ack session proof crashed class=~p", [Class]),
            undefined
    end.

%% The lease/session gate: route entry State already passed WS authentication;
%% the stamped journal_auth_context must agree with the routed uid and carry a
%% non-empty device id. Anything else fails closed (TRANSIENT, wire-compatible).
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
    PartitionKey = frame_partition_key(Payload),
    case parse_frame(Uid, Payload) of
        {ok, #{applied_seq := AppliedSeq, last_event_id := LastEventId} = Frame} ->
            Timeout = journal_timeout(),
            case committed_for_partition(PartitionKey, AppliedSeq, Timeout) of
                {ok, Committed} when AppliedSeq > Committed ->
                    logger:warning(
                        "device_ack ahead rejected applied=~p committed=~p",
                        [AppliedSeq, Committed]
                    ),
                    {reply, ahead_reject(MsgId, PartitionKey, AppliedSeq, LastEventId, Committed)};
                {ok, Committed} ->
                    accept(
                        MsgId,
                        Uid,
                        Did,
                        PartitionKey,
                        Frame#{committed_observed => Committed},
                        Timeout,
                        Proof
                    );
                {error, _Reason} ->
                    {reply,
                        transient_reject(
                            MsgId,
                            PartitionKey,
                            ?REASON_TRANSIENT,
                            LastEventId,
                            #{log => committed_unavailable}
                        )}
            end;
        {error, Reason} ->
            logger:warning("device_ack frame rejected internal=~p", [Reason]),
            {reply, transient_reject(MsgId, PartitionKey, Reason)}
    end;
handle_frame(MsgId, _Uid, _Did, Payload, _Proof) ->
    {reply, transient_reject(MsgId, frame_partition_key(Payload), invalid_frame_payload)}.

frame_partition_key(Payload) when is_map(Payload) ->
    case maps:get(<<"partition_key">>, Payload, <<>>) of
        Key when is_binary(Key) -> Key;
        _ -> <<>>
    end;
frame_partition_key(_) ->
    <<>>.

%% Frame validation. uid/did come from the connection context (never the frame,
%% T04 §3); the frame only supplies the cursor key, the claimed applied_seq and
%% the correlation id.
parse_frame(Uid, Payload) ->
    case validate_cursor_key(Uid, maps:get(<<"partition_key">>, Payload, undefined)) of
        {ok, _PartitionKey} -> parse_applied(Payload);
        {error, _} = Error -> Error
    end.

validate_cursor_key(Uid, Key) when is_binary(Key), byte_size(Key) > 0 ->
    case uids_from_cursor_key(Key) of
        {ok, [Min, Max]} when Min > 0, Max > 0, Min =/= Max ->
            %% Session gate: the device may only ack cursor keys of the
            %% authenticated user's own conversation domains.
            Peer =
                case Uid of
                    Min -> Max;
                    Max -> Min;
                    _ -> 0
                end,
            case Peer > 0 andalso msg_archive_ds:conv_key_c2c(Uid, Peer) =:= Key of
                true -> {ok, Key};
                false -> {error, cursor_key_not_owned}
            end;
        _ ->
            {error, invalid_cursor_key}
    end;
validate_cursor_key(_, _) ->
    {error, invalid_cursor_key}.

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

parse_applied(Payload) ->
    case parse_decimal(maps:get(<<"applied_seq">>, Payload, undefined)) of
        {ok, AppliedSeq} when AppliedSeq >= 0 ->
            case
                parse_decimal(
                    maps:get(<<"protocol_version">>, Payload, ?PROTOCOL_VERSION)
                )
            of
                {ok, ?PROTOCOL_VERSION} ->
                    LastEventId = maps:get(<<"last_event_id">>, Payload, <<>>),
                    Env = maps:get(<<"env">>, Payload, ?DEFAULT_ENV),
                    case is_binary(LastEventId) andalso is_binary(Env) of
                        true ->
                            {ok, #{
                                applied_seq => AppliedSeq,
                                protocol_version => ?PROTOCOL_VERSION,
                                last_event_id => LastEventId,
                                env => Env
                            }};
                        false ->
                            {error, invalid_frame_payload}
                    end;
                _ ->
                    {error, invalid_frame_payload}
            end;
        _ ->
            {error, invalid_frame_payload}
    end.

%% The freeze wire form is a decimal string (64-bit-safe JSON); an integer form
%% is accepted leniently. ec_cnv:to_integer crashes on undefined/garbage, so the
%% frame gate parses locally and fails closed instead.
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

%% Steps 3+4: AHEAD passed — durably append the ack event. Machine idempotency
%% answers duplicate with the same-shape CONFIRM (freeze §4).
accept(MsgId, Uid, Did, PartitionKey, #{applied_seq := AppliedSeq} = Frame, Timeout, Proof) ->
    LastEventId = maps:get(last_event_id, Frame),
    EventId = devack_event_id(Uid, Did, PartitionKey, AppliedSeq),
    PayloadMap = event_payload_map(Uid, Did, PartitionKey, Frame),
    JournalEvent = #{
        event_id => EventId,
        idempotency_key => EventId,
        partition_key => devack_partition_key(Uid, Did),
        schema_version => ?SCHEMA_VERSION,
        event_type => ?EVENT_TYPE,
        producer_id => ?PRODUCER_ID,
        payload => jsone:encode(PayloadMap)
    },
    Transient = fun(InternalReason) ->
        %% 拒绝帧按 freeze 只带 TRANSIENT；内部原因必须落日志，否则线上
        %% 拒绝无从归因（本轮 remote e2e 即靠它定位）。
        %% The wire frame carries only TRANSIENT (freeze); the internal reason
        %% must reach the log or production rejections are unattributable.
        logger:warning("device_ack append rejected internal=~p", [InternalReason]),
        {reply,
            transient_reject(
                MsgId,
                PartitionKey,
                ?REASON_TRANSIENT,
                LastEventId,
                #{log => InternalReason}
            )}
    end,
    case msg_journal_route:append_device_ack(Proof, JournalEvent, PayloadMap, Timeout) of
        {ok, {ok, Outcome, EventId, _Partition, _Seq}, _Leader} when
            Outcome =:= committed; Outcome =:= duplicate
        ->
            {reply, confirm_reply(MsgId, PartitionKey, AppliedSeq, Frame)};
        {ok, {ok, duplicate, _OtherEventId, _Partition, _Seq}, _Leader} ->
            %% Same idempotency_key under a different event id cannot happen with
            %% deterministic ids; treat as an unhealthy journal state (fail closed).
            Transient(idempotency_conflict);
        {timeout, _ServerId} ->
            Transient(journal_timeout);
        {error, _Reason} ->
            Transient(journal_unavailable);
        _Other ->
            Transient(journal_unavailable)
    end.

%% 事件 payload 的 map 形态：local 直接编码进事件；remote 作为 wire 标量
%% 发送（Journal 端按 proof 身份重建出完全相同的事件）。
%% Map form of the event payload: local encodes it into the event; remote
%% sends it as the wire scalars (the Journal rebuilds the identical event
%% from the proof identity).
event_payload_map(Uid, Did, PartitionKey, #{applied_seq := AppliedSeq} = Frame) ->
    #{
        <<"env">> => env(Frame),
        <<"uid">> => Uid,
        <<"did">> => Did,
        <<"partition_key">> => PartitionKey,
        <<"applied_seq">> => AppliedSeq,
        <<"last_event_id">> => maps:get(last_event_id, Frame),
        <<"protocol_version">> => maps:get(protocol_version, Frame),
        %% Audit-only observation at admission time; never participates in the
        %% projector CAS (freeze §1).
        <<"committed_observed">> => maps:get(committed_observed, Frame, 0)
    }.

env(#{env := Env}) when is_binary(Env), byte_size(Env) > 0 -> Env;
env(_) -> ?DEFAULT_ENV.

%% ===================================================================
%% Reply envelopes (freeze §6; default FRAME_TYPE_MSG_S2C — never 0x03)
%% ===================================================================

confirm_reply(MsgId, PartitionKey, AppliedSeq, Frame) ->
    Base = message_ds:assemble_s2c(MsgId, <<"device_ack_confirm">>, <<>>),
    Base#{
        <<"partition_key">> => PartitionKey,
        %% CONFIRM.acked_seq is always the accepted applied_seq (decimal string,
        %% 64-bit wire-safe); projection convergence is asynchronous.
        <<"acked_seq">> => integer_to_binary(AppliedSeq),
        <<"correlation">> => maps:get(last_event_id, Frame)
    }.

ahead_reject(MsgId, PartitionKey, AppliedSeq, LastEventId, Committed) ->
    transient_reject(
        MsgId,
        PartitionKey,
        ?REASON_AHEAD,
        LastEventId,
        #{applied_seq => AppliedSeq, committed_observed => Committed}
    ).

transient_reject(MsgId, PartitionKey, InternalReason) ->
    transient_reject(MsgId, PartitionKey, ?REASON_TRANSIENT, <<>>, #{log => InternalReason}).

transient_reject(MsgId, PartitionKey, Reason, LastEventId, _Details) ->
    Base = message_ds:assemble_s2c(MsgId, <<"device_ack_rejected">>, <<>>),
    Base#{
        <<"partition_key">> => PartitionKey,
        <<"reason">> => Reason,
        <<"correlation">> => LastEventId
    }.

%% ===================================================================
%% Journal event identity (freeze §1)
%% ===================================================================

%% One device one partition: single writer per cursor, so per-cursor event order
%% equals partition order (Ra single order per partition).
devack_partition_key(Uid, Did) when is_integer(Uid), Uid > 0, is_binary(Did) ->
    <<"devack:", (integer_to_binary(Uid))/binary, ":", Did/binary>>.

%% Deterministic id == idempotency_key: a retried same-value ACK maps to the
%% same event id and the machine idempotency table dedupes it (freeze §1).
devack_event_id(Uid, Did, PartitionKey, AppliedSeq) ->
    iolist_to_binary([
        <<"devack:">>,
        integer_to_binary(Uid),
        <<":">>,
        integer_to_binary(byte_size(Did)),
        <<":">>,
        Did,
        <<":">>,
        PartitionKey,
        <<":">>,
        integer_to_binary(AppliedSeq)
    ]).

%% ===================================================================
%% Event payload decode (shared with msg_journal_c2c_projector_callback)
%% ===================================================================

%% Validate the frozen §1 payload shape. Required typed fields; unknown extra
%% fields are tolerated for additive evolution.
decode_event(Binary) when is_binary(Binary) ->
    try jsone:decode(Binary, [{object_format, map}]) of
        Payload when is_map(Payload) -> validate_event_payload(Payload);
        _ -> {error, invalid_devack_event_payload}
    catch
        _Class:_Reason -> {error, invalid_devack_event_payload}
    end;
decode_event(_) ->
    {error, invalid_devack_event_payload}.

validate_event_payload(Payload) ->
    Uid = maps:get(<<"uid">>, Payload, undefined),
    AppliedSeq = maps:get(<<"applied_seq">>, Payload, undefined),
    CommittedObserved = maps:get(<<"committed_observed">>, Payload, undefined),
    ProtocolVersion = maps:get(<<"protocol_version">>, Payload, undefined),
    Scalars =
        is_integer(Uid) andalso Uid > 0 andalso
            is_integer(AppliedSeq) andalso AppliedSeq >= 0 andalso
            is_integer(CommittedObserved) andalso CommittedObserved >= 0 andalso
            ProtocolVersion =:= ?PROTOCOL_VERSION,
    Binaries = lists:all(
        fun(Key) ->
            Value = maps:get(Key, Payload, undefined),
            is_binary(Value)
        end,
        [<<"env">>, <<"did">>, <<"partition_key">>, <<"last_event_id">>]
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
    case Scalars andalso Binaries andalso DidOk andalso EnvOk of
        true -> {ok, Payload};
        false -> {error, invalid_devack_event_payload}
    end.

%% ===================================================================
%% committed observation (freeze §2, Journal-side primary source)
%% ===================================================================

%% Partition high water mapped into the conv domain via the active cutover:
%%   conv = conv_start + (HighSeq - journal_start)
%% A partition present with no journal events yet (HighSeq = 0) commits up to
%% conv_start - 1 (the legacy high water bridged by the cutover origin).
%% Unowned / missing mapping / any journal failure = no establishable committed
%% watermark -> caller fails closed with ACK_REJECTED_TRANSIENT.
-spec committed_for_partition(binary(), pos_integer()) ->
    {ok, non_neg_integer()} | {error, term()}.
committed_for_partition(PartitionKey, Timeout) when is_binary(PartitionKey) ->
    committed_for_partition(PartitionKey, 0, Timeout).

committed_for_partition(PartitionKey, AppliedSeq, Timeout) ->
    case cache_lookup(PartitionKey) of
        {ok, Committed} when AppliedSeq =< Committed ->
            {ok, Committed};
        _ ->
            %% A valid ACK can overtake a cached observation. Read the WAL
            %% again before rejecting it as ahead of committed data.
            case journal_committed(PartitionKey, Timeout) of
                {ok, _} = Ok ->
                    cache_put(PartitionKey, Ok),
                    Ok;
                Error ->
                    Error
            end
    end.

journal_committed(PartitionKey, Timeout) ->
    case journal_query(msg_journal_route_ops:list_partitions()) of
        {ok, Partitions} when is_list(Partitions) ->
            HighSeq = high_water(Partitions, PartitionKey),
            %% wal_owner_command shape (same unwrap as msg_c2c_logic:journal_cutover_route/2):
            %% {ok, MachineResult, Leader}.
            case msg_journal_route_lease:partition_cutover(PartitionKey, Timeout) of
                {ok, {ok, #{journal_start_seq := JStart, conv_start_seq := CStart}}, _Leader} when
                    is_integer(JStart), JStart > 0, is_integer(CStart), CStart > 0
                ->
                    committed_from(HighSeq, JStart, CStart);
                {ok, {ok, unowned}, _Leader} ->
                    {error, cutover_unowned};
                {ok, {error, _Reason}, _Leader} ->
                    {error, cutover_unavailable};
                {timeout, _ServerId} ->
                    {error, cutover_unavailable};
                {error, _Reason} ->
                    {error, cutover_unavailable};
                _Other ->
                    {error, cutover_unavailable}
            end;
        {ok, _NotAList} ->
            {error, invalid_partition_listing};
        {error, _Reason} ->
            {error, journal_unavailable}
    end.

committed_from(HighSeq, JStart, CStart) when HighSeq >= JStart ->
    case msg_journal_c2c_sequence:map(HighSeq, JStart, CStart) of
        {ok, Committed} -> {ok, Committed};
        {error, _} -> {error, committed_unavailable}
    end;
committed_from(0, _JStart, CStart) ->
    {ok, CStart - 1};
committed_from(_BetweenCutover, _JStart, _CStart) ->
    {error, committed_unavailable}.

high_water([{Partition, HighSeq} | _Rest], PartitionKey) when
    Partition =:= PartitionKey, is_integer(HighSeq), HighSeq >= 0
->
    HighSeq;
high_water([_ | Rest], PartitionKey) ->
    high_water(Rest, PartitionKey);
high_water([], _PartitionKey) ->
    0.

%% Same unwrap shapes as msg_journal_projector:query_reply/1 plus the
%% wal_owner_command timeout/error forms used by msg_c2c_logic.
journal_query({ok, {{Index, Term}, Value}, _ServerId}) when is_integer(Index), is_integer(Term) ->
    {ok, Value};
journal_query({ok, Value, _ServerId}) ->
    {ok, Value};
journal_query({timeout, _ServerId}) ->
    {error, journal_timeout};
journal_query({error, Reason}) ->
    {error, Reason};
journal_query(Other) ->
    {error, {unexpected_journal_result, Other}}.

journal_timeout() ->
    case application:get_env(imboy_journal, default_timeout, 5000) of
        N when is_integer(N), N > 0 -> N;
        _ -> 5000
    end.

%% ===================================================================
%% Committed observation cache (persistent_term, TTL-bounded; freeze §2)
%% ===================================================================

cache_lookup(PartitionKey) ->
    Cache = persistent_term:get(cache_key(), #{}),
    case maps:find(PartitionKey, Cache) of
        {ok, {AtMs, {ok, Committed}}} ->
            Now = erlang:monotonic_time(millisecond),
            case Now - AtMs < committed_ttl_ms() of
                true -> {ok, Committed};
                false -> miss
            end;
        _ ->
            miss
    end.

cache_put(PartitionKey, {ok, _} = Ok) ->
    Cache = persistent_term:get(cache_key(), #{}),
    %% Bound the cache: one persistent_term entry (map) instead of per-key
    %% terms; drop expired entries on write so long-lived nodes stay bounded.
    Now = erlang:monotonic_time(millisecond),
    Fresh = maps:filter(
        fun(_K, {At, _}) -> Now - At < committed_ttl_ms() * 10 end,
        Cache
    ),
    persistent_term:put(cache_key(), Fresh#{PartitionKey => {Now, Ok}}),
    ok.

cache_clear() ->
    persistent_term:erase(cache_key()),
    ok.

cache_key() ->
    {?MODULE, committed_cache}.

committed_ttl_ms() ->
    case application:get_env(imboy, device_ack_committed_ttl_ms, ?DEFAULT_COMMITTED_TTL_MS) of
        N when is_integer(N), N >= 0 -> N;
        _ -> ?DEFAULT_COMMITTED_TTL_MS
    end.
