-module(msg_journal_cs_activation_stage).
-moduledoc "Prepare a fail-closed customer-service activation revision without changing ownership.".

-export([stage/2]).

%% This stage intentionally does not enable ingress. A committed ownership
%% transition must be implemented only after sender and receiver are ready.
-spec stage(msg_journal_cs_conversation_revision:scope(), pos_integer()) ->
    {ok, #{status := pending, revision := pos_integer()}} | {error, term()}.
stage(Scope, Timeout) ->
    msg_journal_cs_activation_preflight:with_checked_scope(
        Scope, Timeout, fun(Conn, Enrollment) -> stage_in(Conn, Scope, Enrollment) end
    ).

stage_in(_Conn, _Scope, #{owned := true}) ->
    {error, cs_activation_already_owned};
stage_in(Conn, Scope, #{owned := false}) ->
    try msg_journal_cs_conversation_revision:prepare_tx(Conn, Scope, fun snapshot/2) of
        Revision when is_integer(Revision), Revision > 0 ->
            {ok, #{status => pending, revision => Revision}}
    catch
        throw:{abort_tx, Reason} -> elib_pg:abort({rollback, {error, Reason}})
    end.

%% journal_revision_guard resolves this snapshot after PostgreSQL commits.
%% An unowned or rolled-back scope never publishes an active seat.
snapshot(Conn, Scope) ->
    case cs_pg_journal_authority:locked_ownership_tx(Conn, Scope) of
        {ok, false} -> {ok, closed};
        {ok, true} -> cs_pg_journal_authority:snapshot(Conn, Scope);
        {error, _} = Error -> Error
    end.
