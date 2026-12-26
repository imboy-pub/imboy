-module(cs_pg_journal_authority).
-moduledoc "Join PostgreSQL seat assignment and Journal conversation fencing.".

-export([with_session_change_tx/5, finish_change/1, locked_ownership_tx/2, snapshot/2]).

-include("generated/imboy_product_features.hrl").

-ifdef(IMBOY_FEATURE_CUSTOMER_SERVICE).

-define(SESSION_SCOPE_SQL, <<
    "SELECT conversation_id FROM public.customer_service_session"
    " WHERE organization_id=$1 AND workspace_id=$2 AND id=$3"
>>).
-define(OWNERSHIP_SQL, <<
    "SELECT journal_cs_owned FROM public.enterprise_conversation"
    " WHERE organization_id=$1 AND workspace_id=$2 AND id=$3"
>>).
-define(OWNERSHIP_COLUMN_SQL, <<
    "SELECT EXISTS (SELECT 1 FROM pg_catalog.pg_attribute"
    " WHERE attrelid='public.enterprise_conversation'::regclass"
    " AND attname='journal_cs_owned' AND attnum>0 AND NOT attisdropped) AS installed"
>>).
-define(SNAPSHOT_SQL, <<
    "SELECT a.user_id AS actor, s.business_identity_id AS identity"
    " FROM public.customer_service_session s"
    " JOIN public.customer_service_seat seat ON seat.organization_id=s.organization_id"
    " AND seat.business_identity_id=s.business_identity_id AND seat.enabled"
    " JOIN public.organization_business_identity i ON i.organization_id=s.organization_id"
    " AND i.id=s.business_identity_id AND i.function_key='customer_service' AND i.status='active'"
    " JOIN public.organization_business_identity_assignment a ON a.organization_id=i.organization_id"
    " AND a.business_identity_id=i.id AND a.function_key=i.function_key"
    " AND a.status='active' AND a.ended_at IS NULL"
    " WHERE s.organization_id=$1 AND s.workspace_id=$2 AND s.conversation_id=$3 AND s.status='active'"
>>).

-spec with_session_change_tx(pid(), pos_integer(), pos_integer(), pos_integer(), fun(() -> T)) -> T.
with_session_change_tx(Conn, Org, Workspace, Session, Mutate) ->
    case elib_pg:query(Conn, ?SESSION_SCOPE_SQL, [Org, Workspace, Session]) of
        {ok, [#{<<"conversation_id">> := ScopeId}]} ->
            mutate_if_prepared(Conn, {Org, Workspace, ScopeId}, Session, Mutate);
        {ok, []} ->
            Mutate();
        {error, Reason} ->
            rollback(cs_pg_common:normalize_error(Reason))
    end.

-spec locked_ownership_tx(pid(), msg_journal_cs_conversation_revision:scope()) ->
    {ok, boolean()} | {error, term()}.
locked_ownership_tx(Conn, Scope) ->
    %% Cutover must hold this lock as well. Even before migration 361,
    %% the legacy transaction owns the same lock until commit.
    case msg_journal_cs_conversation_revision:lock_tx(Conn, Scope) of
        ok -> read_ownership_tx(Conn, Scope);
        {error, Reason} -> {error, cs_pg_common:normalize_error(Reason)}
    end.

read_ownership_tx(Conn, {Org, Workspace, Conversation}) ->
    case elib_pg:query(Conn, ?OWNERSHIP_COLUMN_SQL, []) of
        {ok, [#{<<"installed">> := false}]} ->
            {ok, false};
        {ok, [#{<<"installed">> := true}]} ->
            case elib_pg:query(Conn, ?OWNERSHIP_SQL, [Org, Workspace, Conversation]) of
                {ok, [#{<<"journal_cs_owned">> := Owned}]} when is_boolean(Owned) -> {ok, Owned};
                {ok, _} -> {error, cs_journal_ownership_unavailable};
                {error, Reason} -> {error, cs_pg_common:normalize_error(Reason)}
            end;
        {ok, _} ->
            {error, cs_journal_ownership_unavailable};
        {error, Reason} ->
            {error, cs_pg_common:normalize_error(Reason)}
    end.

mutate_if_prepared(Conn, Scope, Session, Mutate) ->
    case locked_ownership_tx(Conn, Scope) of
        {ok, false} ->
            Mutate();
        {ok, true} ->
            cs_pg_journal_widget_session:with_change_tx(
                Conn,
                Scope,
                Session,
                fun() -> mutate_owned(Conn, Scope, Mutate) end
            );
        {error, Reason} ->
            rollback(Reason)
    end.

mutate_owned(Conn, Scope, Mutate) ->
    try
        prepare_or_rollback(Conn, Scope),
        check_projection_or_rollback(Scope),
        record_preparation(Conn, Scope),
        case Mutate() of
            {error, _} = Error -> throw({rollback, Error});
            Result -> Result
        end
    catch
        throw:{rollback, {cs_journal_barrier, Scope, _}} = Barrier ->
            throw(Barrier);
        throw:{rollback, Reason} ->
            throw({rollback, {cs_journal_change, Scope, {return, Reason}}});
        Class:Exception:Stack ->
            throw({rollback, {cs_journal_change, Scope, {raise, Class, Exception, Stack}}})
    end.

%% Pending revision blocks new accepts before the same Ra query captures the
%% committed head and the committed PostgreSQL consumer watermark.
check_projection_or_rollback(Scope) ->
    case application:get_env(imboy, journal_lease_tenant) of
        {ok, {dedicated, Tenant}} ->
            Key = msg_journal_cs_conversation_revision:scope_key(Scope),
            Partition = imboy_journal:fenced_event_partition(Tenant, Key),
            Consumer = application:get_env(
                imboy, projector_consumer_id, <<"postgres-projector-v1">>
            ),
            Timeout = msg_journal_projector:timeout_ms(),
            check_progress(
                Scope,
                msg_journal_route:request(fenced_partition_progress, [Consumer, Partition, Timeout])
            );
        _ ->
            barrier_rollback(Scope, {cs_journal_projection_unavailable, journal_tenant_unavailable})
    end.

check_progress(_, {ok, #{head := Head, checkpoint := Head}, _}) when is_integer(Head), Head >= 0 ->
    ok;
check_progress(Scope, {ok, #{head := Head, checkpoint := Checkpoint}, _}) when
    is_integer(Head), is_integer(Checkpoint), Checkpoint >= 0, Head > Checkpoint
->
    barrier_rollback(Scope, {cs_journal_projection_lag, Head, Checkpoint});
check_progress(Scope, {ok, {error, Reason}, _}) ->
    barrier_rollback(Scope, {cs_journal_projection_unavailable, Reason});
check_progress(Scope, {error, Reason}) ->
    barrier_rollback(Scope, {cs_journal_projection_unavailable, Reason});
check_progress(Scope, {timeout, _}) ->
    barrier_rollback(Scope, {cs_journal_projection_unavailable, timeout});
check_progress(Scope, _) ->
    barrier_rollback(Scope, {cs_journal_projection_unavailable, invalid_progress_reply}).

barrier_rollback(Scope, Reason) ->
    throw({rollback, {cs_journal_barrier, Scope, Reason}}).

%% Invoked only after with_tx has rolled back and released PostgreSQL locks.
%% A failed reconciliation leaves a pending fence, so retries still fail closed.
-spec finish_change(term()) -> term().
finish_change({rollback, {cs_journal_widget_session_change, Scope, Session, Outcome}}) ->
    _ = cs_pg_journal_widget_session:reconcile(Scope, Session),
    finish_change({rollback, Outcome});
finish_change({rollback, {cs_journal_barrier, Scope, Reason}}) ->
    case reconcile_change(Scope) of
        ok -> {error, Reason};
        {error, Failure} -> {error, {cs_journal_authority_unavailable, Failure}}
    end;
finish_change({rollback, {cs_journal_change, Scope, Outcome}}) ->
    _ = reconcile_change(Scope),
    case Outcome of
        {return, Result} -> Result;
        {raise, Class, Exception, Stack} -> erlang:raise(Class, Exception, Stack)
    end;
finish_change({rollback, Reason}) ->
    Reason;
finish_change(Result) ->
    Result.

reconcile_change(Scope) ->
    try msg_journal_cs_conversation_revision:reconcile(Scope, fun snapshot/2) of
        ok -> ok;
        {error, _} = Error -> Error;
        {rollback, Failure} -> {error, Failure}
    catch
        throw:{abort_tx, Failure} -> {error, Failure}
    end.

prepare_or_rollback(Conn, Scope) ->
    try msg_journal_cs_conversation_revision:prepare_tx(Conn, Scope, fun snapshot/2) of
        Revision when is_integer(Revision), Revision > 0 -> ok
    catch
        throw:{abort_tx, Reason} -> rollback({cs_journal_authority_unavailable, Reason})
    end.

record_preparation(Conn, {Org, Workspace, Conversation}) ->
    ScopeId = iolist_to_binary(
        lists:join($:, lists:map(fun integer_to_binary/1, [Org, Workspace, Conversation]))
    ),
    case
        elib_pg:query(Conn, <<"SELECT set_config('imboy.cs_journal_prepared_scope',$1,true)">>, [
            ScopeId
        ])
    of
        {ok, [_]} -> ok;
        {error, Reason} -> rollback(cs_pg_common:normalize_error(Reason))
    end.

-spec snapshot(pid(), msg_journal_cs_conversation_revision:scope()) ->
    {ok, closed | {active, pos_integer(), pos_integer()}} | {error, term()}.
snapshot(Conn, {Org, Workspace, Conversation}) ->
    case elib_pg:query(Conn, ?SNAPSHOT_SQL, [Org, Workspace, Conversation]) of
        {ok, [#{<<"actor">> := Actor, <<"identity">> := Identity}]} when
            is_integer(Actor), Actor > 0, is_integer(Identity), Identity > 0
        ->
            {ok, {active, Actor, Identity}};
        {ok, []} ->
            {ok, closed};
        {ok, _} ->
            {error, invalid_cs_seat_snapshot};
        {error, Reason} ->
            {error, cs_pg_common:normalize_error(Reason)}
    end.

rollback(Reason) ->
    throw({rollback, {error, Reason}}).

-else.
with_session_change_tx(_, _, _, _, _) -> elib_pg:abort({rollback, {error, feature_disabled}}).
finish_change(_) -> {error, feature_disabled}.
locked_ownership_tx(_, _) -> {error, feature_disabled}.
snapshot(_, _) -> {error, feature_disabled}.
-endif.
