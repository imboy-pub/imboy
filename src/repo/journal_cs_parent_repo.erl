-module(journal_cs_parent_repo).
-moduledoc "Detect Journal-owned customer-service conversations under an existing parent lock.".

-export([owned_tx/3]).

-spec owned_tx(pid(), organization | workspace, pos_integer()) -> {ok, boolean()} | {error, term()}.
owned_tx(Conn, Parent, Id) ->
    Installed = <<
        "SELECT EXISTS (SELECT 1 FROM pg_catalog.pg_attribute"
        " WHERE attrelid=to_regclass('public.enterprise_conversation')"
        " AND attname='journal_cs_owned' AND attnum>0 AND NOT attisdropped) AS owned"
    >>,
    case query(Conn, Installed, []) of
        {ok, true} -> query(Conn, ownership_sql(Parent), [Id]);
        Other -> Other
    end.

ownership_sql(organization) ->
    <<
        "SELECT EXISTS (SELECT 1 FROM public.enterprise_conversation"
        " WHERE organization_id=$1 AND journal_cs_owned) AS owned"
    >>;
ownership_sql(workspace) ->
    <<
        "SELECT EXISTS (SELECT 1 FROM public.enterprise_conversation"
        " WHERE workspace_id=$1 AND journal_cs_owned) AS owned"
    >>.

query(Conn, Sql, Args) ->
    case elib_pg:query(Conn, Sql, Args) of
        {ok, [#{<<"owned">> := Owned}]} when is_boolean(Owned) -> {ok, Owned};
        {error, _} = Error -> Error;
        _ -> {error, invalid_cs_parent_ownership}
    end.
