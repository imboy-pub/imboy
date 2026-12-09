-module(c2c_action_receipt_repo).

-export([
    accept/6,
    accept_tx/7,
    commit_action/7,
    commit_action_tx/8,
    project_action_tx/8,
    replay_action/6,
    consume/6,
    lock_original_tx/2,
    reconcile_consumed_tx/2,
    project_visible_rows/2
]).

-spec accept(binary(), binary(), integer(), integer(), binary(), binary() | null) ->
    {ok, new | duplicate} | {error, conflict | term()}.
accept(RequestId, OriginalMsgId, ActorUid, PeerUid, Action, ContentHash) ->
    tx_result(
        elib_pg:with_tx(fun(Conn) ->
            accept_tx(Conn, RequestId, OriginalMsgId, ActorUid, PeerUid, Action, ContentHash)
        end)
    ).

accept_tx(Conn, RequestId, OriginalMsgId, ActorUid, PeerUid, Action, ContentHash) ->
    ok = lock_original_tx(Conn, OriginalMsgId),
    %% BE-04 撤回终态守卫：该 original 已被撤回消费（权威终态）后，
    %% 任何新的编辑/撤回受理一律显式拒绝——正文不得复活。
    case consumed_revoke_exists(Conn, OriginalMsgId) of
        true ->
            {error, revoked};
        false ->
            Sql =
                <<"INSERT INTO public.c2c_action_receipt ",
                    "(request_id,original_msg_id,actor_uid,peer_uid,action,content_sha256) ",
                    "VALUES ($1,$2,$3,$4,$5,$6) ON CONFLICT (request_id) DO NOTHING">>,
            case
                elib_pg:execute_count(Conn, Sql, [
                    RequestId, OriginalMsgId, ActorUid, PeerUid, Action, ContentHash
                ])
            of
                {ok, 1} ->
                    finish_accept(
                        Conn, OriginalMsgId, ActorUid, PeerUid, Action, {ok, new}
                    );
                {ok, 0} ->
                    Duplicate = verify_duplicate(
                        Conn, RequestId, OriginalMsgId, ActorUid, PeerUid, Action, ContentHash
                    ),
                    finish_accept(
                        Conn, OriginalMsgId, ActorUid, PeerUid, Action, Duplicate
                    );
                {error, Reason} ->
                    throw({rollback, Reason})
            end
    end.

%% Authenticated plaintext edits and online revokes become authoritative before
%% either device sees success. A delivery ACK is not required to commit them.
-spec commit_action(
    binary(), binary(), integer(), integer(), binary(), integer(), binary() | {binary(), binary()}
) ->
    {ok, new | duplicate, map()} | {error, term()}.
commit_action(RequestId, Original, Actor, Peer, Action, WindowMs, Content) ->
    Result = elib_pg:with_tx(fun(Conn) ->
        commit_action_tx(Conn, RequestId, Original, Actor, Peer, Action, WindowMs, Content)
    end),
    tx_result(Result).

%% The caller may already hold the conversation allocation lock for an offline
%% control message. This function never allocates or opens a nested transaction.
-spec commit_action_tx(
    pid(),
    binary(),
    binary(),
    integer(),
    integer(),
    binary(),
    integer(),
    binary() | {binary(), binary()}
) ->
    {ok, new | duplicate, map()} | {error, term()}.
commit_action_tx(
    Conn, RequestId, Original, Actor, Peer, <<"edit">> = Action, WindowMs, {Content, MsgType}
) when
    is_binary(Content), is_binary(MsgType), MsgType =/= <<>>
->
    %% Live-path arity/8: the window guard anchors at the current clock (the
    %% live decision IS happening now).
    commit_action_locked(
        Conn,
        RequestId,
        Original,
        Actor,
        Peer,
        Action,
        WindowMs,
        Content,
        MsgType,
        elib_dt:millisecond()
    );
commit_action_tx(Conn, RequestId, Original, Actor, Peer, Action, WindowMs, Content) when
    (Action =:= <<"edit">> orelse Action =:= <<"revoke">>), is_binary(Content)
->
    commit_action_locked(
        Conn,
        RequestId,
        Original,
        Actor,
        Peer,
        Action,
        WindowMs,
        Content,
        <<"text">>,
        elib_dt:millisecond()
    );
commit_action_tx(_Conn, _RequestId, _Original, _Actor, _Peer, _Action, _WindowMs, _Content) ->
    {error, invalid_action}.

%% Journal projection: AnchorMs freezes the window judgment at the
%% acceptance-time server clock (judged_at) so a legitimately accepted action
%% is not spuriously expired by recovery lag, while the guard still reads the
%% PG-authoritative target time — a forged fresh target_created_at claim
%% cannot widen the window. The payload stamps (revoked_at/edited_at) stay on
%% the current clock regardless of the anchor.
-spec project_action_tx(
    pid(),
    binary(),
    binary(),
    integer(),
    integer(),
    binary(),
    #{window_ms := integer(), judged_at := pos_integer()},
    binary() | {binary(), binary()}
) ->
    {ok, new | duplicate, map()} | {error, term()}.
project_action_tx(
    Conn,
    RequestId,
    Original,
    Actor,
    Peer,
    <<"edit">> = Action,
    #{window_ms := WindowMs, judged_at := AnchorMs},
    {Content, MsgType}
) when
    is_binary(Content) andalso is_binary(MsgType) andalso MsgType =/= <<>> andalso
        is_integer(AnchorMs) andalso AnchorMs > 0
->
    commit_action_locked(
        Conn, RequestId, Original, Actor, Peer, Action, WindowMs, Content, MsgType, AnchorMs
    );
project_action_tx(
    Conn,
    RequestId,
    Original,
    Actor,
    Peer,
    Action,
    #{window_ms := WindowMs, judged_at := AnchorMs},
    Content
) when
    (Action =:= <<"edit">> orelse Action =:= <<"revoke">>) andalso
        is_binary(Content) andalso is_integer(AnchorMs) andalso AnchorMs > 0
->
    commit_action_locked(
        Conn, RequestId, Original, Actor, Peer, Action, WindowMs, Content, <<"text">>, AnchorMs
    );
project_action_tx(
    _Conn, _RequestId, _Original, _Actor, _Peer, _Action, _Timing, _Content
) ->
    {error, invalid_action}.

%% AnchorMs freezes the WINDOW judgment only; payload stamps below stay on the
%% current clock (see project_action_tx/8).
commit_action_locked(
    Conn, RequestId, Original, Actor, Peer, Action, WindowMs, Content, MsgType, AnchorMs
) ->
    Hash = action_hash(Action, Content),
    ok = lock_original_tx(Conn, Original),
    case lock_receipt(Conn, RequestId) of
        {ok, #{
            <<"original_msg_id">> := Original,
            <<"actor_uid">> := Actor,
            <<"peer_uid">> := Peer,
            <<"action">> := Action,
            <<"content_sha256">> := Hash,
            <<"consumed_at">> := At,
            <<"result_payload">> := Committed,
            <<"accepted_at">> := AcceptedAt
        }} when At =/= null ->
            {ok, duplicate, committed_payload(Action, Original, Committed, AcceptedAt)};
        {ok, #{
            <<"original_msg_id">> := Original,
            <<"actor_uid">> := Actor,
            <<"peer_uid">> := Peer,
            <<"action">> := Action,
            <<"content_sha256">> := Hash,
            <<"consumed_at">> := null
        }} ->
            commit_live_action(
                Conn, RequestId, Original, Actor, Peer, Action, WindowMs, Content, MsgType, AnchorMs
            );
        {ok, _} ->
            {error, conflict};
        {error, not_found} ->
            %% Refusal-before-write (wedge-fix round 2): the fused guard
            %% (window anchored at AnchorMs vs the PG-authoritative target
            %% time, ownership, ambiguity, expiry, terminal-state) is
            %% evaluated READ-ONLY via live_action_payload BEFORE accept_tx
            %% inserts the receipt row, so a refusal throws with NOTHING
            %% written — the journal projector folds refusals forward inside
            %% its own batch tx and must never commit partial receipt state.
            Payload = live_action_payload(
                Conn, Original, Actor, Peer, Action, WindowMs, Content, AnchorMs
            ),
            case accept_tx(Conn, RequestId, Original, Actor, Peer, Action, Hash) of
                {ok, _} ->
                    commit_live_action_payload(
                        Conn, RequestId, Original, Actor, Peer, Action, Payload, MsgType
                    );
                {error, Reason} ->
                    throw({rollback, Reason})
            end;
        {error, Reason} ->
            throw({rollback, Reason})
    end.

-spec replay_action(binary(), binary(), integer(), integer(), binary(), binary()) ->
    {ok, map()} | {error, term()}.
replay_action(RequestId, Original, Actor, Peer, Action, Content) when
    (Action =:= <<"edit">> orelse Action =:= <<"revoke">>), is_binary(Content)
->
    Hash = action_hash(Action, Content),
    Sql = <<
        "SELECT result_payload,accepted_at FROM public.c2c_action_receipt WHERE request_id=$1 "
        "AND original_msg_id=$2 AND actor_uid=$3 AND peer_uid=$4 AND action=$5 "
        "AND content_sha256 IS NOT DISTINCT FROM $6::char(64) AND consumed_at IS NOT NULL"
    >>,
    case elib_pg:query(Sql, [RequestId, Original, Actor, Peer, Action, Hash]) of
        {ok, [#{<<"result_payload">> := Result, <<"accepted_at">> := AcceptedAt}]} ->
            {ok, committed_payload(Action, Original, Result, AcceptedAt)};
        {ok, []} ->
            {error, not_found};
        {error, Reason} ->
            {error, Reason}
    end;
replay_action(_RequestId, _Original, _Actor, _Peer, _Action, _Content) ->
    {error, not_found}.

action_hash(<<"edit">>, Content) ->
    binary:encode_hex(crypto:hash(sha256, Content), lowercase);
action_hash(<<"revoke">>, _Content) ->
    null.

committed_payload(Action, Original, Raw, AcceptedAt) ->
    Payload = decode_action_payload(Raw),
    {TimeKey, ReplyAction, Content} =
        case Action of
            <<"edit">> ->
                {<<"edited_at">>, <<"message_edit_ack">>, maps:get(<<"content">>, Payload)};
            <<"revoke">> ->
                {<<"revoked_at">>, <<"message_revoke_ack">>, <<>>}
        end,
    {TrustedTime, MsgType} =
        case Payload of
            #{<<"server_action">> := true, TimeKey := Time} when
                is_integer(Time), not is_map_key(<<"ack_uid">>, Payload)
            ->
                {Time, stored_ack_msg_type(Payload)};
            _ ->
                {elib_dt:rfc3339_to(AcceptedAt), <<"text">>}
        end,
    Result = #{
        <<"action">> => ReplyAction,
        <<"original_msg_id">> => Original,
        <<"content">> => Content,
        TimeKey => TrustedTime
    },
    with_ack_msg_type(Action, Result, MsgType).

%% Only a committed server action can supply the first ACK type.
%% Old receipts used the default text ACK.
stored_ack_msg_type(#{<<"server_ack_msg_type">> := MsgType}) when
    is_binary(MsgType), MsgType =/= <<>>
->
    MsgType;
stored_ack_msg_type(_) ->
    <<"text">>.

with_ack_msg_type(<<"edit">>, Result, MsgType) ->
    Result#{ack_msg_type => MsgType};
with_ack_msg_type(<<"revoke">>, Result, _MsgType) ->
    Result.

decode_action_payload(Payload) when is_map(Payload) -> Payload;
decode_action_payload(Payload) -> jsone:decode(Payload, [{object_format, map}]).

commit_live_action(
    Conn, RequestId, Original, Actor, Peer, Action, WindowMs, Content, MsgType, AnchorMs
) ->
    Payload = live_action_payload(
        Conn, Original, Actor, Peer, Action, WindowMs, Content, AnchorMs
    ),
    commit_live_action_payload(Conn, RequestId, Original, Actor, Peer, Action, Payload, MsgType).

%% Guard has already fired (payload built); the receipt row exists (accept_tx
%% or a previous accepted-but-unconsumed call). Remaining refusals here
%% (consume-guard, replayed race) keep the pre-existing accepted-but-unconsumed
%% receipt semantics.
commit_live_action_payload(Conn, RequestId, Original, Actor, Peer, Action, Payload, MsgType) ->
    case edit_consume_guards(Conn, Action, Original, RequestId) of
        ok -> ok;
        {error, GuardError} -> throw({rollback, GuardError})
    end,
    Sql =
        <<
            "UPDATE public.c2c_action_receipt SET consumed_at=clock_timestamp(), "
            "result_payload=$1::jsonb WHERE request_id=$2 AND consumed_at IS NULL"
        >>,
    ReceiptPayload =
        case Action of
            <<"edit">> -> Payload#{<<"server_ack_msg_type">> => MsgType};
            <<"revoke">> -> Payload
        end,
    Stored = jsone:encode(ReceiptPayload#{<<"server_action">> => true}, [native_utf8]),
    case execute_count_or_rollback(Conn, Sql, [Stored, RequestId]) of
        1 ->
            ok = redact_live_staging(Conn, Original, Actor, Peer, Action, Payload),
            case reconcile_consumed_tx(Conn, Original) of
                ok ->
                    {ok, new, with_ack_msg_type(Action, Payload, MsgType)};
                {error, Reason} ->
                    throw({rollback, Reason})
            end;
        0 ->
            throw({rollback, replayed})
    end.

redact_live_staging(Conn, Original, Actor, Peer, <<"revoke">>, Payload) ->
    _ = execute_count_or_rollback(
        Conn,
        <<
            "UPDATE public.msg_store_staging SET payload=$1::jsonb,e2ee=NULL, "
            "server_ts=clock_timestamp() WHERE type='c2c' AND msg_id=$2 "
            "AND from_id=$3 AND to_id=$4 AND processed_at IS NULL"
        >>,
        [jsone:encode(Payload, [native_utf8]), Original, Actor, Peer]
    ),
    ok;
redact_live_staging(_Conn, _Original, _Actor, _Peer, _Action, _Payload) ->
    ok.

%% Window guard anchors at AnchorMs (live: current clock; journal projection:
%% the frozen judged_at); payload stamps stay on the current clock.
live_action_payload(Conn, Original, Actor, Peer, Action, WindowMs, Content, AnchorMs) ->
    case live_action_target(Conn, Original, Actor, Peer) of
        {ok, Target} ->
            Now = elib_dt:millisecond(),
            ok = action_time_allowed(Target, WindowMs, AnchorMs),
            action_payload(Action, Original, Content, Target, Now);
        {error, Reason} ->
            throw({rollback, Reason})
    end.

live_action_target(Conn, Original, Actor, Peer) ->
    Key = msg_archive_repo:conv_key(<<"c2c">>, Actor, Peer),
    Sql = <<
        "SELECT accepted_at,server_ts,created_at,e2ee,source_count,EXISTS("
        "SELECT 1 FROM public.c2c_action_receipt WHERE original_msg_id=$1 "
        "AND actor_uid=$2 AND peer_uid=$3 AND action='revoke') AS revoked, "
        "COALESCE((SELECT MAX((result_payload->>'edited_at')::bigint) "
        "FROM public.c2c_action_receipt WHERE original_msg_id=$1 AND actor_uid=$2 "
        "AND peer_uid=$3 AND action='edit' AND consumed_at IS NOT NULL "
        "AND result_payload->>'server_action'='true' AND NOT (result_payload ? 'ack_uid') "
        "AND result_payload->>'edited_at' ~ '^[0-9]{1,15}$'),0) AS previous_edit_ms FROM ("
        "SELECT *,count(*) OVER (PARTITION BY priority) AS source_count FROM ("
        "SELECT accepted_at,server_ts,created_at,expire_at,e2ee::text,0 AS priority"
        " FROM public.msg_store WHERE chat_type='c2c' AND conv_key=$4"
        " AND msg_id=$1 AND from_id=$2 AND to_id=$3"
        " UNION ALL SELECT accepted_at,server_ts,created_at,expire_at,e2ee::text,1"
        " FROM public.msg_c2c WHERE msg_id=$1 AND from_id=$2 AND to_id=$3"
        " UNION ALL SELECT accepted_at,server_ts,created_at,expire_at,e2ee::text,2"
        " FROM public.msg_store_staging WHERE type='c2c' AND msg_id=$1"
        " AND from_id=$2 AND to_id=$3 AND processed_at IS NULL"
        ") candidates ORDER BY priority LIMIT 1"
        ") target WHERE expire_at IS NULL OR expire_at > statement_timestamp()"
    >>,
    case elib_pg:query(Conn, Sql, [Original, Actor, Peer, Key]) of
        {ok, [#{<<"source_count">> := 1} = Target]} -> {ok, Target};
        {ok, [_]} -> {error, ambiguous_action_target};
        {ok, []} -> {error, not_found};
        {error, Reason} -> {error, Reason}
    end.

action_time_allowed(_Target, WindowMs, _Now) when WindowMs =< 0 ->
    ok;
action_time_allowed(Target, WindowMs, Now) ->
    case msg_store_repo:resolve_accepted_ms(Target) of
        {ok, Accepted, _} when Now - Accepted =< WindowMs -> ok;
        {ok, _, _} -> throw({rollback, {expired, Now}});
        {error, no_time_source} -> throw({rollback, no_time_source})
    end.

action_payload(<<"edit">>, _Original, _Content, #{<<"revoked">> := true}, _Now) ->
    throw({rollback, revoked});
action_payload(
    <<"edit">>, Original, Content, #{<<"e2ee">> := E2EE, <<"previous_edit_ms">> := Previous}, Now
) when
    E2EE =:= null; E2EE =:= <<>>; E2EE =:= <<"{}">>; E2EE =:= <<"null">>
->
    #{
        <<"action">> => <<"message_edit_ack">>,
        <<"original_msg_id">> => Original,
        <<"content">> => Content,
        <<"edited_at">> => max(Now, Previous + 1)
    };
action_payload(<<"edit">>, _Original, _Content, _Target, _Now) ->
    throw({rollback, encrypted_target});
action_payload(<<"revoke">>, Original, _Content, _Target, Now) ->
    #{
        <<"action">> => <<"message_revoke_ack">>,
        <<"original_msg_id">> => Original,
        <<"content">> => <<>>,
        <<"revoked_at">> => Now
    }.

-spec lock_original_tx(any(), binary()) -> ok.
lock_original_tx(Conn, OriginalMsgId) ->
    Lock = <<"c2c_forward_revoke:", OriginalMsgId/binary>>,
    case elib_pg:query(Conn, <<"SELECT pg_advisory_xact_lock(hashtextextended($1,0))">>, [Lock]) of
        {ok, _} -> ok;
        {error, Reason} -> throw({rollback, {revoke_lock_failed, Reason}})
    end.

finish_accept(Conn, Original, Actor, Peer, <<"revoke">>, {ok, _} = Accepted) ->
    case personal_history_repo:mark_revoked_tx(Conn, Actor, Peer, Original) of
        ok ->
            Accepted;
        {error, Reason} ->
            throw({rollback, {history_tombstone_failed, Reason}})
    end;
finish_accept(_Conn, _Original, _Actor, _Peer, _Action, Result) ->
    Result.

-spec consume(binary(), binary(), integer(), binary(), binary() | null, binary()) ->
    ok | {error, not_found | replayed | term()}.
consume(RequestId, OriginalMsgId, AckUid, Action, ContentHash, PayloadJson) ->
    Result = elib_pg:with_tx(fun(Conn) ->
        %% BE-04：与 accept 同键的 per-original 事务级 advisory lock——
        %% 受理序与消费序在库内全串行，终态守卫与 fence 判定无竞态。
        ok = lock_original_tx(Conn, OriginalMsgId),
        case lock_receipt(Conn, RequestId) of
            {ok, #{
                <<"original_msg_id">> := OriginalMsgId,
                <<"actor_uid">> := ActorUid,
                <<"peer_uid">> := PeerUid,
                <<"action">> := Action,
                <<"content_sha256">> := StoredHash,
                <<"consumed_at">> := null
            }} when PeerUid =:= AckUid, StoredHash =:= ContentHash ->
                case edit_consume_guards(Conn, Action, OriginalMsgId, RequestId) of
                    ok ->
                        consume_locked(
                            Conn, RequestId, OriginalMsgId, ActorUid, PeerUid, Action, PayloadJson
                        );
                    {error, _} = GuardError ->
                        GuardError
                end;
            {ok, #{<<"consumed_at">> := ConsumedAt}} when ConsumedAt =/= null ->
                {error, replayed};
            {ok, _} ->
                {error, not_found};
            {error, not_found} ->
                {error, not_found};
            {error, Reason} ->
                throw({rollback, Reason})
        end
    end),
    tx_result(Result).

-spec reconcile_consumed_tx(any(), binary()) -> ok | {error, term()}.
reconcile_consumed_tx(Conn, OriginalMsgId) ->
    Sql =
        <<
            "UPDATE public.msg_c2c m SET payload=CASE WHEN r.action='edit' "
            "AND r.result_payload->>'server_action'='true' "
            "AND NOT (r.result_payload ? 'ack_uid') THEN m.payload "
            "ELSE (r.result_payload - ARRAY['server_action','server_ack_msg_type'])::text END, ",
            "e2ee=CASE WHEN r.action='revoke' THEN NULL ELSE m.e2ee END, ",
            "server_ts=clock_timestamp(), action_version=r.action_version FROM (",
            "SELECT DISTINCT ON (actor_uid,peer_uid) actor_uid,peer_uid,action,result_payload, ",
            "count(*) OVER (PARTITION BY actor_uid,peer_uid) AS action_version ",
            "FROM public.c2c_action_receipt ",
            "WHERE original_msg_id=$1 AND consumed_at IS NOT NULL ",
            "ORDER BY actor_uid,peer_uid,consumed_at DESC,request_id DESC",
            ") r WHERE m.msg_id=$1 AND m.from_id=r.actor_uid AND m.to_id=r.peer_uid ",
            "AND m.action_version<=r.action_version"
        >>,
    case elib_pg:execute_count(Conn, Sql, [OriginalMsgId]) of
        {ok, _} -> ok;
        {error, Reason} -> {error, Reason}
    end.

verify_duplicate(Conn, RequestId, OriginalMsgId, ActorUid, PeerUid, Action, ContentHash) ->
    Sql =
        <<"SELECT original_msg_id,actor_uid,peer_uid,action,content_sha256 ",
            "FROM public.c2c_action_receipt WHERE request_id=$1 FOR UPDATE">>,
    case elib_pg:query(Conn, Sql, [RequestId]) of
        {ok, [
            #{
                <<"original_msg_id">> := OriginalMsgId,
                <<"actor_uid">> := ActorUid,
                <<"peer_uid">> := PeerUid,
                <<"action">> := Action,
                <<"content_sha256">> := ContentHash
            }
        ]} ->
            {ok, duplicate};
        {ok, [_]} ->
            {error, conflict};
        {ok, []} ->
            {error, conflict};
        {error, Reason} ->
            throw({rollback, Reason})
    end.

lock_receipt(Conn, RequestId) ->
    Sql =
        <<"SELECT original_msg_id,actor_uid,peer_uid,action,content_sha256,consumed_at,result_payload,accepted_at ",
            "FROM public.c2c_action_receipt WHERE request_id=$1 FOR UPDATE">>,
    case elib_pg:query(Conn, Sql, [RequestId]) of
        {ok, [Row]} -> {ok, Row};
        {ok, []} -> {error, not_found};
        {error, Reason} -> {error, Reason}
    end.

consume_locked(Conn, RequestId, OriginalMsgId, ActorUid, PeerUid, Action, PayloadJson) ->
    FormalSql =
        <<"UPDATE public.msg_c2c SET payload=$1,server_ts=clock_timestamp(),",
            "e2ee=CASE WHEN $5='revoke' THEN NULL ELSE e2ee END, ",
            "action_version=action_version+1 WHERE msg_id=$2 AND from_id=$3 AND to_id=$4">>,
    StagingSql =
        <<"UPDATE public.msg_store_staging SET payload=$1::jsonb,server_ts=clock_timestamp(), ",
            "e2ee=CASE WHEN $5='revoke' THEN NULL ELSE e2ee END ",
            "WHERE type='c2c' AND msg_id=$2 AND from_id=$3 AND to_id=$4 ",
            "AND processed_at IS NULL">>,
    %% The staging worker completes staging before it locks the formal row.
    StagingCount = execute_count_or_rollback(
        Conn, StagingSql, [PayloadJson, OriginalMsgId, ActorUid, PeerUid, Action]
    ),
    FormalCount = execute_count_or_rollback(
        Conn, FormalSql, [PayloadJson, OriginalMsgId, ActorUid, PeerUid, Action]
    ),
    case FormalCount + StagingCount of
        0 ->
            case live_action_target(Conn, OriginalMsgId, ActorUid, PeerUid) of
                {ok, _} -> mark_legacy_consumed(Conn, RequestId, PayloadJson);
                {error, not_found} -> {error, not_found};
                {error, Reason} -> throw({rollback, Reason})
            end;
        _ ->
            mark_legacy_consumed(Conn, RequestId, PayloadJson)
    end.

mark_legacy_consumed(Conn, RequestId, PayloadJson) ->
    Sql =
        <<"UPDATE public.c2c_action_receipt SET consumed_at=clock_timestamp(), ",
            "result_payload=($1::jsonb - ARRAY['server_action','server_ack_msg_type']) "
            "WHERE request_id=$2 AND consumed_at IS NULL">>,
    case elib_pg:execute_count(Conn, Sql, [PayloadJson, RequestId]) of
        {ok, 1} -> ok;
        {ok, 0} -> throw({rollback, replayed});
        {error, Reason} -> throw({rollback, Reason})
    end.

execute_count_or_rollback(Conn, Sql, Params) ->
    case elib_pg:execute_count(Conn, Sql, Params) of
        {ok, Count} -> Count;
        {error, Reason} -> throw({rollback, Reason})
    end.

%% BE-04 编辑消费守卫（仅 edit；revoke 是权威终态动作，不受 fence 约束）：
%% ① 撤回终态：已消费的撤回存在时，编辑消费一律 {error, revoked}（正文不复活）；
%% ② 受理序 fence：同 original 存在受理序更晚的动作时，更早受理的编辑 ACK
%%    视为过期 {error, stale}——权威最新状态 = 受理序最新动作，冲突显式返回
%%    不静默覆盖。两判定均在 per-original advisory lock 串行域内，无竞态。
edit_consume_guards(Conn, Action, OriginalMsgId, RequestId) ->
    case Action of
        <<"edit">> ->
            case consumed_revoke_exists(Conn, OriginalMsgId) of
                true ->
                    {error, revoked};
                false ->
                    FenceSql =
                        <<
                            "SELECT 1 FROM public.c2c_action_receipt "
                            "WHERE original_msg_id=$1 AND request_id<>$2 "
                            "AND (accepted_at, request_id) > "
                            "(SELECT accepted_at, request_id FROM public.c2c_action_receipt "
                            "WHERE request_id=$2) LIMIT 1"
                        >>,
                    case elib_pg:query(Conn, FenceSql, [OriginalMsgId, RequestId]) of
                        {ok, []} -> ok;
                        {ok, [_]} -> {error, stale};
                        {error, Reason} -> throw({rollback, Reason})
                    end
            end;
        _ ->
            ok
    end.

consumed_revoke_exists(Conn, OriginalMsgId) ->
    Sql =
        <<
            "SELECT 1 FROM public.c2c_action_receipt "
            "WHERE original_msg_id=$1 AND action='revoke' AND consumed_at IS NOT NULL LIMIT 1"
        >>,
    case elib_pg:query(Conn, Sql, [OriginalMsgId]) of
        {ok, []} -> false;
        {ok, [_]} -> true;
        {error, Reason} -> throw({rollback, Reason})
    end.

%% Only records selected by the caller's authorization and expiry checks reach
%% this read model. Both archive history and device delivery use the same facts.
-spec project_visible_rows(pid() | undefined, [map()]) -> [map()].
project_visible_rows(Conn, Rows) ->
    Targets = lists:usort([Key || Row <- Rows, Key <- visible_c2c_keys(Row)]),
    case Targets of
        [] ->
            Rows;
        _ ->
            Actions = load_c2c_projection_actions(Conn, Targets),
            [project_c2c_action_row(Row, Actions) || Row <- Rows]
    end.

visible_c2c_keys(#{<<"msg_id">> := Id, <<"from_id">> := From, <<"to_id">> := To} = Row) ->
    case maps:get(<<"chat_type">>, Row, <<"c2c">>) of
        <<"c2c">> when is_binary(Id), is_integer(From), is_integer(To) -> [{Id, From, To}];
        _ -> []
    end;
visible_c2c_keys(_) ->
    [].

load_c2c_projection_actions(Conn, Targets) ->
    {Ids, Actors, Peers} = lists:unzip3(Targets),
    Sql = <<
        "SELECT DISTINCT ON (a.original_msg_id,a.actor_uid,a.peer_uid) "
        "a.original_msg_id,a.actor_uid,a.peer_uid,a.action,a.result_payload,a.accepted_at "
        "FROM unnest($1::varchar[],$2::bigint[],$3::bigint[]) AS t(msg_id,actor,peer) "
        "JOIN public.c2c_action_receipt a ON a.original_msg_id=t.msg_id "
        "AND a.actor_uid=t.actor AND a.peer_uid=t.peer "
        "WHERE a.action='revoke' OR (a.action='edit' AND a.consumed_at IS NOT NULL) "
        "ORDER BY a.original_msg_id,a.actor_uid,a.peer_uid,(a.action='revoke') DESC, "
        "(a.result_payload->>'server_action'='true' "
        "AND NOT (a.result_payload ? 'ack_uid')) DESC NULLS LAST, "
        "CASE WHEN a.result_payload->>'server_action'='true' "
        "AND NOT (a.result_payload ? 'ack_uid') "
        "AND a.result_payload->>'edited_at' ~ '^[0-9]{1,15}$' "
        "THEN (a.result_payload->>'edited_at')::bigint END DESC NULLS LAST, "
        "a.accepted_at DESC,a.request_id DESC"
    >>,
    Args = [Ids, Actors, Peers],
    Query =
        case Conn of
            undefined -> elib_pg:query(Sql, Args);
            _ -> elib_pg:query(Conn, Sql, Args)
        end,
    Facts =
        case Query of
            {ok, Rows} -> Rows;
            {error, Reason} -> throw({rollback, Reason})
        end,
    maps:from_list([
        {{Id, Actor, Peer}, Fact}
     || #{<<"original_msg_id">> := Id, <<"actor_uid">> := Actor, <<"peer_uid">> := Peer} = Fact <-
            Facts
    ]).

project_c2c_action_row(Row, Actions) ->
    case visible_c2c_keys(Row) of
        [Key] -> project_c2c_fact(Row, maps:get(Key, Actions, undefined));
        [] -> Row
    end.

project_c2c_fact(Row, Fact) ->
    case Fact of
        #{<<"action">> := <<"revoke">>, <<"accepted_at">> := At} ->
            revoke_history_row(Row, At);
        #{<<"action">> := <<"edit">>, <<"result_payload">> := Result, <<"accepted_at">> := At} ->
            case decode_action_object(Result) of
                #{<<"server_action">> := true} = Committed when
                    not is_map_key(<<"ack_uid">>, Committed)
                ->
                    edit_history_row(Row, Committed);
                Legacy when is_map(Legacy) ->
                    edit_history_row(Row, Legacy#{<<"edited_at">> => elib_dt:rfc3339_to(At)});
                _ ->
                    Row
            end;
        undefined ->
            Row
    end.

revoke_history_row(#{<<"msg_id">> := Id} = Row, At) ->
    Action = <<"message_revoke_ack">>,
    Payload = #{
        <<"original_msg_id">> => Id,
        <<"content">> => <<>>,
        <<"revoked_at">> => elib_dt:rfc3339_to(At)
    },
    Tombstone =
        case maps:is_key(<<"chat_type">>, Row) of
            true ->
                #{
                    <<"id">> => Id,
                    <<"type">> => <<"C2C">>,
                    <<"action">> => Action,
                    <<"payload">> => Payload
                };
            false ->
                Payload#{<<"action">> => Action}
        end,
    Projected = Row#{
        <<"msg_type">> => <<"custom">>,
        <<"e2ee">> => null,
        <<"payload">> => jsone:encode(Tombstone, [native_utf8])
    },
    mark_history_action(Projected, revoke).

edit_history_row(
    #{<<"msg_id">> := Id, <<"payload">> := Original, <<"e2ee">> := E2EE} = Row,
    #{<<"content">> := Text, <<"edited_at">> := EditedAt}
) when
    is_binary(Text),
    (E2EE =:= null orelse E2EE =:= <<>> orelse E2EE =:= <<"{}">> orelse
        E2EE =:= <<"null">>)
->
    Body =
        case decode_action_object(Original) of
            #{<<"id">> := Id, <<"type">> := <<"C2C">>, <<"payload">> := Inner} = Envelope when
                is_map(Inner)
            ->
                Envelope#{<<"payload">> => Inner#{<<"text">> => Text, <<"edited_at">> => EditedAt}};
            Plain when is_map(Plain) ->
                Plain#{<<"text">> => Text, <<"edited_at">> => EditedAt};
            _ ->
                #{<<"text">> => Text, <<"edited_at">> => EditedAt}
        end,
    mark_history_action(Row#{<<"payload">> => jsone:encode(Body, [native_utf8])}, edit);
edit_history_row(Row, _Result) ->
    Row.

%% An internal atom key marks a server-projected archive row, never a wire
%% field or a value nested in the original untrusted payload.
mark_history_action(#{<<"chat_type">> := <<"c2c">>} = Row, Action) ->
    Row#{history_action => Action};
mark_history_action(Row, _Action) ->
    Row.

decode_action_object(Value) when is_map(Value) -> Value;
decode_action_object(Value) when is_binary(Value) ->
    try
        jsone:decode(Value, [{object_format, map}])
    catch
        error:badarg -> undefined
    end;
decode_action_object(_) ->
    undefined.

tx_result({rollback, Reason}) -> {error, Reason};
tx_result(Result) -> Result.
