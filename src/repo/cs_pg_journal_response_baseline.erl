-module(cs_pg_journal_response_baseline).
-moduledoc "Capture customer-service response facts under an enrolled conversation's cutover locks.".

-export([
    capture_tx/4,
    reconcile_tx/3,
    prepare_stage_tx/4,
    reconcile_stage/2,
    stage_fence/1,
    seed_request/2
]).
-export_type([baseline/0, handoff/0]).

-define(MAX_ID, 16#7fffffffffffffff).
-define(ID(N), (is_integer(N) andalso N > 0 andalso N =< ?MAX_ID)).
-define(SNAPSHOT, <<
    "SELECT c.journal_cs_enrollment_id AS cutover_id, c.journal_cs_inventory_count AS frozen_count,"
    " s.id AS session_id, s.response_measurement_version, s.first_visitor_message_id, s.first_human_reply_id,"
    " CASE WHEN s.first_visitor_message_at=date_trunc('second',s.first_visitor_message_at)"
    " THEN extract(epoch FROM s.first_visitor_message_at)::bigint END AS first_visitor_at,"
    " CASE WHEN s.first_human_reply_at=date_trunc('second',s.first_human_reply_at)"
    " THEN extract(epoch FROM s.first_human_reply_at)::bigint END AS first_human_at"
    " FROM public.enterprise_conversation c JOIN public.customer_service_session s"
    " ON (s.organization_id,s.workspace_id,s.conversation_id)=(c.organization_id,c.workspace_id,c.id)"
    " WHERE (c.organization_id,c.workspace_id,c.id)=($1,$2,$3)"
    " AND c.journal_cs_enrollment_id IS NOT NULL AND NOT c.journal_cs_owned"
    " AND c.journal_cs_enrollment_session_id=$4 AND s.id=$4 AND s.status='active'"
    " FOR UPDATE OF c,s NOWAIT"
>>).

-type baseline() :: #{
    head := 0,
    state :=
        measurement_disabled
        | completed
        | no_visitor
        | {awaiting_first_human, pos_integer(), pos_integer()}
}.
-type handoff() :: #{
    scope := msg_journal_cs_conversation_revision:scope(),
    cutover_id := binary(),
    session_id := pos_integer(),
    frozen_count := non_neg_integer(),
    closed_fence := {binary(), pos_integer(), <<_:16>>},
    nonce := binary(),
    baseline := baseline()
}.

%% A future activation caller must seed durable Ra response state in this
%% same transaction and keep ownership closed until the entire handover passes.
%% This function itself does not publish admission or grant ownership.
-spec capture_tx(pid(), msg_journal_cs_conversation_revision:scope(), pos_integer(), pos_integer()) ->
    {ok, handoff()} | {error, term()}.
capture_tx(Conn, {Org, Workspace, Conversation} = Scope, Session, Timeout) when
    ?ID(Org), ?ID(Workspace), ?ID(Conversation), ?ID(Session), is_integer(Timeout), Timeout > 0
->
    Begin = <<
        "SELECT pg_current_xact_id()::text AS transaction_id,"
        " current_setting('transaction_isolation') AS isolation"
    >>,
    case elib_pg:query(Conn, Begin, []) of
        {ok, [#{<<"transaction_id">> := Tx, <<"isolation">> := <<"read committed">>}]} when
            is_binary(Tx), byte_size(Tx) > 0
        ->
            capture_locked(Conn, Scope, Session, Tx, erlang:monotonic_time(millisecond) + Timeout);
        {error, _} = Error ->
            Error;
        _ ->
            {error, cs_response_requires_read_committed}
    end;
capture_tx(_, _, _, _) ->
    {error, invalid_cs_baseline_scope}.

capture_locked(Conn, {Org, Workspace, Conversation} = Scope, Session, Tx, Deadline) ->
    case msg_journal_cs_conversation_revision:lock_tx(Conn, Scope) of
        ok ->
            case elib_pg:query(Conn, ?SNAPSHOT, [Org, Workspace, Conversation, Session]) of
                {ok, [
                    #{
                        <<"session_id">> := Session,
                        <<"cutover_id">> := <<_:256>>,
                        <<"frozen_count">> := Count
                    } = Row
                ]} when is_integer(Count), Count >= 0, Count =< ?MAX_ID ->
                    ensure_same_transaction(Conn, Tx, Scope, Row, Deadline);
                {ok, _} ->
                    {error, cs_response_enrolled_session_unavailable};
                {error, _} = Error ->
                    Error
            end;
        {error, _} = Error ->
            Error
    end.

ensure_same_transaction(Conn, Tx, Scope, Row, Deadline) ->
    Check = <<"SELECT pg_current_xact_id_if_assigned()::text AS transaction_id">>,
    case elib_pg:query(Conn, Check, []) of
        {ok, [#{<<"transaction_id">> := Tx}]} ->
            case classify(Row) of
                {ok, State} -> check_wal(Scope, Row, State, Deadline);
                {error, _} = Error -> Error
            end;
        {ok, _} ->
            {error, cs_response_transaction_changed};
        {error, _} = Error ->
            Error
    end.

classify(#{<<"response_measurement_version">> := 0}) ->
    {ok, measurement_disabled};
classify(#{
    <<"response_measurement_version">> := 1,
    <<"first_visitor_message_id">> := null,
    <<"first_visitor_at">> := null,
    <<"first_human_reply_id">> := null,
    <<"first_human_at">> := null
}) ->
    {ok, no_visitor};
classify(#{
    <<"response_measurement_version">> := 1,
    <<"first_visitor_message_id">> := Visitor,
    <<"first_visitor_at">> := VisitorAt,
    <<"first_human_reply_id">> := null,
    <<"first_human_at">> := null
}) when
    ?ID(Visitor), ?ID(VisitorAt)
->
    {ok, {awaiting_first_human, Visitor, VisitorAt}};
classify(#{
    <<"response_measurement_version">> := 1,
    <<"first_visitor_message_id">> := Visitor,
    <<"first_visitor_at">> := VisitorAt,
    <<"first_human_reply_id">> := Human,
    <<"first_human_at">> := HumanAt
}) when
    ?ID(Visitor), ?ID(VisitorAt), ?ID(Human), ?ID(HumanAt), HumanAt >= VisitorAt, Human =/= Visitor
->
    {ok, completed};
classify(_) ->
    {error, invalid_cs_response_baseline}.

check_wal(
    Scope,
    #{
        <<"cutover_id">> := Cutover,
        <<"session_id">> := Session,
        <<"frozen_count">> := Count
    },
    State,
    Deadline
) ->
    case application:get_env(imboy, journal_lease_tenant) of
        {ok, {dedicated, Tenant}} when is_binary(Tenant), byte_size(Tenant) > 0 ->
            ScopeKey = msg_journal_cs_conversation_revision:scope_key(Scope),
            OwnerKey = msg_journal_cs_send_authority:ownership_key(Scope),
            case journal_revision_guard:read_states([ScopeKey, OwnerKey]) of
                {ok, #{ScopeKey := {resolved, Rev, <<1, 0>>}, OwnerKey := missing}} when ?ID(Rev) ->
                    Closed = {ScopeKey, Rev, <<1, 0>>},
                    open_handoff(Tenant, Scope, Closed, Cutover, Session, Count, State, Deadline);
                {ok, _} ->
                    {error, cs_response_closed_stage_unavailable};
                {error, _} = Error ->
                    Error
            end;
        _ ->
            {error, journal_tenant_unavailable}
    end.

open_handoff(Tenant, Scope, {ScopeKey, _, _} = Closed, Cutover, Session, Count, State, Deadline) ->
    case
        with_time(Deadline, fun(Time) ->
            msg_journal_route:request(cs_legacy_reservation, [Tenant, ScopeKey, status, Time])
        end)
    of
        {ok,
            #{
                phase := ready,
                cutover_id := Cutover,
                expected_count := Count,
                reserved_count := Count
            },
            _} ->
            Partition = imboy_journal:fenced_event_partition(Tenant, ScopeKey),
            Consumer = application:get_env(
                imboy, projector_consumer_id, <<"postgres-projector-v1">>
            ),
            Progress = with_time(Deadline, fun(Time) ->
                msg_journal_route:request(fenced_partition_progress, [Consumer, Partition, Time])
            end),
            check_progress(Progress, Scope, Closed, Cutover, Session, Count, State);
        {timeout, _} ->
            {error, cs_response_baseline_timeout};
        {error, _} = Error ->
            Error;
        _ ->
            {error, cs_response_frozen_inventory_mismatch}
    end.

with_time(Deadline, Run) ->
    case Deadline - erlang:monotonic_time(millisecond) of
        Remaining when Remaining > 0 -> Run(Remaining);
        _ -> {error, cs_response_baseline_timeout}
    end.

check_progress(
    {ok, #{head := 0, checkpoint := 0}, _}, Scope, Closed, Cutover, Session, Count, State
) ->
    Baseline = #{head => 0, state => State},
    Nonce = nonce(Scope, Closed, Cutover, Session, Count, Baseline),
    {ok, #{
        scope => Scope,
        cutover_id => Cutover,
        session_id => Session,
        frozen_count => Count,
        closed_fence => Closed,
        nonce => Nonce,
        baseline => Baseline
    }};
check_progress({ok, #{head := Head}, _}, _, _, _, _, _, _) when is_integer(Head), Head > 0 ->
    {error, cs_response_baseline_wal_not_empty};
check_progress({timeout, _}, _, _, _, _, _, _) ->
    {error, cs_response_baseline_timeout};
check_progress({error, _} = Error, _, _, _, _, _, _) ->
    Error;
check_progress(_, _, _, _, _, _, _) ->
    {error, cs_response_baseline_wal_unavailable}.

nonce(Scope, Closed, Cutover, Session, Count, Baseline) ->
    crypto:hash(
        sha256,
        term_to_binary(
            {cs_response_handoff_v1, Scope, Closed, Cutover, Session, Count, Baseline},
            [deterministic, {minor_version, 2}]
        )
    ).

%% After a crash or an ambiguous control response, re-read under the same
%% locks. A stale handoff is never resolved as a newer enrollment or session.
-spec reconcile_tx(pid(), handoff(), pos_integer()) -> {ok, handoff()} | {error, term()}.
reconcile_tx(Conn, #{scope := Scope, session_id := Session} = Expected, Timeout) ->
    case capture_tx(Conn, Scope, Session, Timeout) of
        {ok, Expected} -> {ok, Expected};
        {ok, _} -> {error, cs_response_handoff_mismatch};
        {error, _} = Error -> Error
    end;
reconcile_tx(_, _, _) ->
    {error, invalid_cs_response_handoff}.

%% Stage key precedes the conversation advisory in both prepare and
%% reconciliation. Call this before taking the conversation lock.
-spec prepare_stage_tx(
    pid(), msg_journal_cs_conversation_revision:scope(), pos_integer(), pos_integer()
) ->
    {ok, map()} | {error, term()}.
prepare_stage_tx(Conn, {Org, Workspace, Conversation} = Scope, Session, Timeout) when
    ?ID(Org), ?ID(Workspace), ?ID(Conversation), ?ID(Session), is_integer(Timeout), Timeout > 0
->
    Key = stage_key(Scope),
    case journal_revision_repo:lock_tx(Conn, Key) of
        ok ->
            case capture_tx(Conn, Scope, Session, Timeout) of
                {ok, Handoff} -> prepare_exact_stage(Conn, Handoff, Timeout);
                {error, _} = Error -> Error
            end;
        {error, _} = Error ->
            Error
    end;
prepare_stage_tx(_, _, _, _) ->
    {error, invalid_cs_response_handoff}.

prepare_exact_stage(Conn, Handoff, Timeout) ->
    {ok, {Key, Value}} = stage_fence(Handoff),
    case journal_revision_guard:read_states([Key]) of
        {ok, #{Key := missing}} ->
            try journal_revision_guard:prepare_tx(Conn, Key, stage_snapshot(Handoff, Timeout)) of
                Rev -> {ok, #{status => prepared, handoff => Handoff, revision => Rev}}
            catch
                throw:{abort_tx, Reason} -> {error, Reason}
            end;
        {ok, #{Key := {resolved, Rev, Value}}} ->
            {ok, #{status => resolved, handoff => Handoff, revision => Rev}};
        {ok, #{Key := {pending, Rev}}} ->
            {error, {cs_response_stage_pending, Rev}};
        {ok, _} ->
            {error, cs_response_stage_conflict};
        {error, _} = Error ->
            Error
    end.

%% The existing guard reads a committed snapshot only after taking the
%% Stage key's advisory lock. No caller may substitute a different nonce.
-spec reconcile_stage(handoff(), pos_integer()) ->
    {ok, {binary(), pos_integer(), binary()}} | {error, term()}.
reconcile_stage(Handoff, Timeout) when is_integer(Timeout), Timeout > 0 ->
    case stage_fence(Handoff) of
        {ok, {Key, Value}} ->
            try journal_revision_guard:reconcile(Key, stage_snapshot(Handoff, Timeout)) of
                ok -> checked_resolved_stage(Key, Value, Handoff, Timeout);
                {error, _} = Error -> Error;
                {rollback, Reason} -> {error, Reason}
            catch
                throw:{abort_tx, Reason} -> {error, Reason}
            end;
        {error, _} = Error ->
            Error
    end;
reconcile_stage(_, _) ->
    {error, invalid_cs_response_handoff}.

checked_resolved_stage(Key, Value, Handoff, Timeout) ->
    elib_pg:with_tx(fun(Conn) ->
        case journal_revision_repo:lock_tx(Conn, Key) of
            ok ->
                case reconcile_tx(Conn, Handoff, Timeout) of
                    {ok, Handoff} -> resolved_stage(Key, Value);
                    {error, _} = Error -> Error
                end;
            {error, _} = Error ->
                Error
        end
    end).

stage_snapshot(Handoff, Timeout) ->
    fun(Conn) ->
        case reconcile_tx(Conn, Handoff, Timeout) of
            {ok, Verified} ->
                {ok, {_, Value}} = stage_fence(Verified),
                {ok, Value};
            {error, _} = Error ->
                Error
        end
    end.

resolved_stage(Key, Value) ->
    case journal_revision_guard:read_states([Key]) of
        {ok, #{Key := {resolved, Revision, Value}}} when ?ID(Revision) ->
            {ok, {Key, Revision, Value}};
        {ok, _} ->
            {error, cs_response_stage_conflict};
        {error, _} = Error ->
            Error
    end.

%% Provides a compact versioned value for staging. A publishing caller must
%% first capture or reconcile inside the exact PostgreSQL transaction.
-spec stage_fence(handoff()) -> {ok, {binary(), binary()}} | {error, invalid_cs_response_handoff}.
stage_fence(#{
    scope := {Org, Workspace, Conversation} = Scope,
    closed_fence := {<<"cs-conversation:", _/binary>> = Key, Rev, <<1, 0>>} = Closed,
    cutover_id := <<_:256>> = Cutover,
    session_id := Session,
    frozen_count := Count,
    nonce := <<_:256>> = Nonce,
    baseline := #{head := 0, state := State} = Baseline
}) when
    ?ID(Org),
    ?ID(Workspace),
    ?ID(Conversation),
    ?ID(Rev),
    ?ID(Session),
    is_integer(Count),
    Count >= 0,
    Count =< ?MAX_ID
->
    case
        Key =:= msg_journal_cs_conversation_revision:scope_key(Scope) andalso
            Nonce =:= nonce(Scope, Closed, Cutover, Session, Count, Baseline)
    of
        true ->
            case encode_state(State) of
                {ok, Tag, Visitor, VisitorAt} ->
                    {ok, {
                        stage_key(Scope),
                        <<1, Cutover/binary, Session:64, Nonce/binary, Tag, Visitor:64,
                            VisitorAt:64>>
                    }};
                error ->
                    {error, invalid_cs_response_handoff}
            end;
        false ->
            {error, invalid_cs_response_handoff}
    end;
stage_fence(_) ->
    {error, invalid_cs_response_handoff}.

stage_key(Scope) ->
    <<"cs-conversation:", Suffix/binary>> = msg_journal_cs_conversation_revision:scope_key(Scope),
    <<"cs-response-enrollment:", Suffix/binary>>.

%% Build the privileged request, without issuing the Journal seed or
%% publishing any active authority.
-spec seed_request(handoff(), {binary(), pos_integer(), binary()}) ->
    {ok, map()} | {error, invalid_cs_response_handoff}.
seed_request(
    #{
        cutover_id := Cutover,
        session_id := Session,
        nonce := Nonce,
        closed_fence := Closed,
        baseline := #{state := State}
    } = Handoff,
    {Key, Revision, Value} = Stage
) when ?ID(Revision) ->
    case stage_fence(Handoff) of
        {ok, {Key, Value}} ->
            Consumer = application:get_env(
                imboy, projector_consumer_id, <<"postgres-projector-v1">>
            ),
            {ok, #{
                cutover_id => Cutover,
                session_id => Session,
                stage_nonce => Nonce,
                state => State,
                consumer => Consumer,
                expected_revisions => [Closed, Stage]
            }};
        _ ->
            {error, invalid_cs_response_handoff}
    end;
seed_request(_, _) ->
    {error, invalid_cs_response_handoff}.

encode_state(no_visitor) ->
    {ok, 0, 0, 0};
encode_state({awaiting_first_human, Visitor, VisitorAt}) when ?ID(Visitor), ?ID(VisitorAt) ->
    {ok, 1, Visitor, VisitorAt};
encode_state(completed) ->
    {ok, 2, 0, 0};
encode_state(measurement_disabled) ->
    {ok, 3, 0, 0};
encode_state(_) ->
    error.
