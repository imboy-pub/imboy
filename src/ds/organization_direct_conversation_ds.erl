-module(organization_direct_conversation_ds).
-moduledoc "Authorize and create an organization direct conversation in one transaction.".

-export([ensure/3]).

-spec ensure(pos_integer(), pos_integer(), pos_integer()) ->
    {ok, pos_integer()} | {error, term()} | {rollback, term()}.
ensure(Org, First, Second) ->
    elib_pg:with_tx(fun(Conn) ->
        case organization_direct_conversation_repo:active_humans_tx(Conn, Org, First, Second) of
            {ok, true} ->
                organization_direct_conversation_repo:find_or_insert_tx(Conn, Org, First, Second);
            {ok, false} ->
                {error, organization_boundary_violation};
            {error, _} = Error ->
                Error
        end
    end).
