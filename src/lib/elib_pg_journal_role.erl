-module(elib_pg_journal_role).
-moduledoc "Run a transaction on the Journal role projection pool.".

-export([with_journal_role_projection_tx/1]).

%% Role-control projections commit through the Journal role's own pool. Inside a
%% retry-tx scope the replay body must use the connection it was given, so nesting
%% is refused, and without the role's credentials the pool is never opened.
-spec with_journal_role_projection_tx(fun((epgsql:connection()) -> term())) -> term().
with_journal_role_projection_tx(F) ->
    case {get(elib_pg_retry_tx_active), application:get_env(imboy, journal_role_pg_conf)} of
        {true, _} -> {error, nested_transaction_unsupported};
        {_, {ok, #{}}} -> elib_pg:with_tx_on_pool(pgsql_journal_role, F, [{reraise, true}], 0, 0);
        _ -> {error, journal_role_projection_credentials_unavailable}
    end.
