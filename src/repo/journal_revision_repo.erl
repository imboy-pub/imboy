-module(journal_revision_repo).
-export([next_tx/1, lock_tx/2]).

-spec next_tx(pid()) -> {ok, pos_integer()} | {error, term()}.
next_tx(Conn) ->
    Sql = <<"SELECT nextval('public.channel_admin_notice_revision_seq') AS revision">>,
    case elib_pg:query(Conn, Sql, []) of
        {ok, [#{<<"revision">> := Revision}]} when is_integer(Revision), Revision > 0 ->
            {ok, Revision};
        {error, _} = Error ->
            Error;
        _ ->
            {error, invalid_journal_revision}
    end.

-spec lock_tx(pid(), binary()) -> ok | {error, term()}.
lock_tx(Conn, Key) ->
    case elib_pg:query(Conn, <<"SELECT pg_advisory_xact_lock(hashtextextended($1, 0))">>, [Key]) of
        {ok, _} -> ok;
        {error, _} = Error -> Error
    end.
