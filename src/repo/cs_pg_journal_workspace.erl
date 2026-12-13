-module(cs_pg_journal_workspace).
-moduledoc "Fence Journal customer-service sends against Workspace archive and restore.".

-export([
    prepare_change_tx/3,
    verified_tx/3,
    precondition/2,
    reconcile_after_failure/1,
    with_change_tx/1,
    track_widget_default/2
]).

-define(ROLLBACK_CONTEXT, cs_journal_workspace_rollback_context).

-define(COLUMN, <<
    "SELECT EXISTS (SELECT 1 FROM pg_catalog.pg_attribute"
    " WHERE attrelid='public.workspace'::regclass AND attname='journal_cs_policy_guarded'"
    " AND attnum>0 AND NOT attisdropped) AS installed"
>>).
-define(LOCK, <<
    "SELECT w.organization_id, w.status,"
    " w.journal_cs_policy_guarded OR EXISTS (SELECT 1 FROM public.enterprise_conversation c"
    " WHERE (c.organization_id,c.workspace_id)=(w.organization_id,w.id)"
    " AND (c.journal_cs_owned OR c.journal_cs_enrollment_id IS NOT NULL)) AS guarded"
    " FROM public.workspace w WHERE w.id=$1 FOR UPDATE OF w"
>>).
-define(STATUS, <<
    "SELECT status FROM public.workspace WHERE organization_id=$1 AND id=$2"
>>).

-type fence() :: {binary(), pos_integer(), binary()}.

-spec prepare_change_tx(pid(), pos_integer(), binary()) -> ok.
prepare_change_tx(Conn, Workspace, Target) when
    Target =:= <<"active">>; Target =:= <<"archived">>
->
    case elib_pg:query(Conn, ?COLUMN, []) of
        {ok, [#{<<"installed">> := false}]} ->
            ok;
        {ok, [#{<<"installed">> := true}]} ->
            case lock(Conn, Workspace) of
                {ok, #{<<"status">> := Target}} ->
                    ok;
                {ok, #{<<"guarded">> := Guarded, <<"organization_id">> := Org, <<"status">> := Old}} ->
                    ok = cs_pg_journal_widget_default:prepare_tx(
                        Conn,
                        Org,
                        Workspace,
                        Old,
                        Target,
                        fun(O) -> track_widget_default(Conn, O) end
                    ),
                    prepare_workspace_status(Guarded, Conn, Org, Workspace, Target);
                {error, workspace_not_found} ->
                    ok;
                {error, Reason} ->
                    abort(Reason);
                _ ->
                    abort(cs_workspace_status_unavailable)
            end;
        {ok, _} ->
            abort(cs_workspace_status_unavailable);
        {error, Reason} ->
            abort(Reason)
    end.

prepare_workspace_status(false, _, _, _, _) ->
    ok;
prepare_workspace_status(true, Conn, Org, Workspace, Target) when is_integer(Org), Org > 0 ->
    prepare_owned(Conn, Org, Workspace, Target);
prepare_workspace_status(_, _, _, _, _) ->
    abort(cs_workspace_status_unavailable).

prepare_owned(Conn, Org, Workspace, Target) ->
    track_preparation(Conn, Org, Workspace),
    _ = journal_revision_guard:prepare_tx(Conn, key(Org, Workspace), snapshot(Org, Workspace)),
    Scope = <<
        (integer_to_binary(Org))/binary,
        $:,
        (integer_to_binary(Workspace))/binary,
        $:,
        Target/binary
    >>,
    Sql = <<"SELECT set_config('imboy.cs_journal_workspace_prepared',$1,true)">>,
    case elib_pg:query(Conn, Sql, [Scope]) of
        {ok, [_]} -> ok;
        {ok, _} -> abort(cs_workspace_status_unavailable);
        {error, Reason} -> abort(Reason)
    end.

%% The surrounding operation may change many resources. Keep only the exact
%% guarded Workspace scopes whose Ra prepare was attempted in this connection.
-spec with_change_tx(fun((pid()) -> T)) -> T | {error, term()} | {rollback, term()}.
with_change_tx(Work) ->
    Previous = erase(?ROLLBACK_CONTEXT),
    try
        Result = elib_pg:with_tx(fun(Conn) ->
            put(?ROLLBACK_CONTEXT, {Conn, [], none}),
            try
                Work(Conn)
            catch
                Class:Reason:Stack ->
                    {Conn, Scopes, _} = get(?ROLLBACK_CONTEXT),
                    put(?ROLLBACK_CONTEXT, {Conn, Scopes, {Class, Reason}}),
                    erlang:raise(Class, Reason, Stack)
            end
        end),
        case get(?ROLLBACK_CONTEXT) of
            {_, Scopes, Failure} ->
                case confirmed_rollback(Failure, Result) of
                    true -> lists:foreach(fun reconcile_scope_after_rollback/1, Scopes);
                    false -> ok
                end;
            _ ->
                ok
        end,
        Result
    after
        case Previous of
            undefined -> erase(?ROLLBACK_CONTEXT);
            _ -> put(?ROLLBACK_CONTEXT, Previous)
        end
    end.

track_preparation(Conn, Org, Workspace) ->
    track_scope(Conn, {Org, Workspace}).

-spec track_widget_default(pid(), pos_integer()) -> ok.
track_widget_default(Conn, Org) ->
    track_scope(Conn, {widget_default, Org}).

track_scope(Conn, Scope) ->
    case get(?ROLLBACK_CONTEXT) of
        {Conn, Scopes, Failure} ->
            put(?ROLLBACK_CONTEXT, {Conn, ordsets:add_element(Scope, Scopes), Failure}),
            ok;
        _ ->
            ok
    end.

confirmed_rollback({throw, {abort_tx, Reason}}, {error, Reason}) ->
    true;
confirmed_rollback({throw, {rollback, Reason}}, {rollback, Reason}) ->
    true;
confirmed_rollback(
    {throw, {result_shape_mismatch, Details}}, {error, {result_shape_mismatch, Details}}
) ->
    true;
confirmed_rollback({Class, Reason}, {error, {db_exception, Class, Reason}}) ->
    true;
confirmed_rollback(_, _) ->
    false.

reconcile_scope_after_rollback({widget_default, Org}) ->
    try
        cs_pg_journal_widget_default:reconcile(Org)
    catch
        _:_ -> ok
    end;
reconcile_scope_after_rollback({Org, Workspace}) ->
    %% Reconciliation is best effort. Its error must never replace the
    %% transaction's original result.
    try reconcile_scope(Org, Workspace) of
        _ -> ok
    catch
        _:_ -> ok
    end.

%% The row lock order is the same as archive/restore. Cutover must arm the
%% workspace first and keep its transaction open until authority is published.
-spec verified_tx(pid(), pos_integer(), pos_integer()) -> {ok, fence()} | {error, term()}.
verified_tx(Conn, Org, Workspace) ->
    case lock(Conn, Workspace) of
        {ok, #{<<"guarded">> := true, <<"organization_id">> := Org, <<"status">> := <<"active">>}} ->
            Key = key(Org, Workspace),
            case journal_revision_guard:verified_revision_tx(Conn, Key, snapshot(Org, Workspace)) of
                {ok, Revision, <<"active">>} when is_integer(Revision), Revision > 0 ->
                    {ok, {Key, Revision, <<"active">>}};
                {error, _} = Error ->
                    Error;
                _ ->
                    {error, cs_workspace_status_unavailable}
            end;
        {ok, #{<<"organization_id">> := Org, <<"status">> := <<"archived">>}} ->
            {error, cs_workspace_archived};
        {ok, _} ->
            {error, cs_workspace_status_unavailable};
        {error, _} = Error ->
            Error
    end.

-spec precondition(pos_integer(), pos_integer()) -> {ok, fence()} | {error, term()}.
precondition(Org, Workspace) ->
    Key = key(Org, Workspace),
    case journal_revision_guard:read_states([Key]) of
        {ok, #{Key := {resolved, Revision, <<"active">>}}} when
            is_integer(Revision), Revision > 0
        ->
            {ok, {Key, Revision, <<"active">>}};
        {ok, #{Key := {resolved, _, <<"archived">>}}} ->
            {error, cs_workspace_archived};
        {error, _} = Error ->
            Error;
        _ ->
            {error, cs_workspace_status_unavailable}
    end.

%% Public lifecycle callers invoke this after their transaction has closed.
%% Pending authority remains fail-closed if the database or Ra is unavailable.
-spec reconcile_after_failure(pos_integer()) -> ok | {error, term()}.
reconcile_after_failure(Workspace) ->
    Sql = <<"SELECT organization_id FROM public.workspace WHERE id=$1">>,
    case elib_pg:query(Sql, [Workspace]) of
        {ok, [#{<<"organization_id">> := Org}]} when is_integer(Org), Org > 0 ->
            reconcile_scope(Org, Workspace);
        {ok, _} ->
            ok;
        {error, _} = Error ->
            Error
    end.

reconcile_scope(Org, Workspace) ->
    Key = key(Org, Workspace),
    case journal_revision_guard:read_states([Key]) of
        {ok, #{Key := {pending, _}}} -> reconcile_pending(Key, snapshot(Org, Workspace));
        {ok, _} -> ok;
        {error, _} = Error -> Error
    end.

reconcile_pending(Key, Snapshot) ->
    try journal_revision_guard:reconcile(Key, Snapshot) of
        {rollback, Reason} -> {error, Reason};
        Result -> Result
    catch
        throw:{abort_tx, Reason} -> {error, Reason}
    end.

snapshot(Org, Workspace) ->
    fun(Conn) ->
        case elib_pg:query(Conn, ?STATUS, [Org, Workspace]) of
            {ok, [#{<<"status">> := Status}]} when
                Status =:= <<"active">>; Status =:= <<"archived">>
            ->
                {ok, Status};
            {ok, _} ->
                {error, cs_workspace_status_unavailable};
            {error, _} = Error ->
                Error
        end
    end.

lock(Conn, Workspace) ->
    case elib_pg:query(Conn, ?LOCK, [Workspace]) of
        {ok, [Row]} -> {ok, Row};
        {ok, []} -> {error, workspace_not_found};
        {error, _} = Error -> Error
    end.

key(Org, Workspace) ->
    <<"cs-workspace:", (integer_to_binary(Org))/binary, $:, (integer_to_binary(Workspace))/binary>>.

-spec abort(term()) -> no_return().
abort(Reason) ->
    elib_pg:abort({abort_tx, Reason}).
