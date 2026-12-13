-module(cs_pg_journal_widget_default).
-moduledoc "Fence changes to the smallest active Widget workspace in an organization.".

-export([prepare_tx/6, reconcile/1, key/1, value/1]).

-define(MINIMUM, <<
    "SELECT min(id) AS workspace FROM public.workspace"
    " WHERE organization_id=$1 AND status='active'"
>>).
-define(INSTALLED, <<
    "SELECT EXISTS (SELECT 1 FROM pg_catalog.pg_attribute"
    " WHERE attrelid=to_regclass('public.customer_service_widget_installation')"
    " AND attname='journal_widget_workspace_id' AND attnum>0 AND NOT attisdropped) AS installed"
>>).
-define(OWNED, <<
    "SELECT EXISTS (SELECT 1 FROM public.customer_service_widget_installation i"
    " WHERE i.organization_id=$1 AND i.journal_widget_workspace_id IS NOT NULL) AS owned"
>>).

-spec prepare_tx(pid(), integer() | null, pos_integer(), binary(), binary(), fun(
    (pos_integer()) -> ok
)) -> ok.
prepare_tx(Conn, Org, Workspace, Old, Target, Track) when
    is_integer(Org),
    Org > 0,
    Old =/= Target,
    (Old =:= <<"active">> orelse Target =:= <<"active">>)
->
    case one(Conn, ?INSTALLED, []) of
        #{<<"installed">> := false} -> ok;
        #{<<"installed">> := true} -> prepare_installed(Conn, Org, Workspace, Old, Target, Track)
    end;
prepare_tx(_, _, _, _, _, _) ->
    ok.

prepare_installed(Conn, Org, Workspace, Old, Target, Track) ->
    ok = require(journal_revision_repo:lock_tx(Conn, key(Org))),
    case one(Conn, ?OWNED, [Org]) of
        #{<<"owned">> := true} ->
            #{<<"workspace">> := Current} = one(Conn, ?MINIMUM, [Org]),
            prepare_if_changed(Conn, Org, Workspace, Old, Target, Current, Track);
        #{<<"owned">> := false} ->
            ok
    end.

prepare_if_changed(Conn, Org, Workspace, Old, Target, Current, Track) ->
    case changes_minimum(Workspace, Old, Target, Current) of
        true ->
            ok = Track(Org),
            _ = journal_revision_guard:prepare_tx(Conn, key(Org), snapshot(Org)),
            Setting = <<"imboy.cs_widget_default_prepared_", (integer_to_binary(Org))/binary>>,
            _ = one(Conn, <<"SELECT set_config($1,'yes',true)">>, [Setting]),
            ok;
        false ->
            ok
    end.

changes_minimum(Workspace, <<"active">>, _, Workspace) ->
    true;
changes_minimum(_, _, <<"active">>, null) ->
    true;
changes_minimum(Workspace, _, <<"active">>, Current) when is_integer(Current) ->
    Workspace < Current;
changes_minimum(_, _, _, _) ->
    false.

-spec reconcile(pos_integer()) -> ok | {error, term()}.
reconcile(Org) ->
    journal_revision_guard:reconcile(key(Org), snapshot(Org)).

-spec key(pos_integer()) -> binary().
key(Org) when is_integer(Org), Org > 0 ->
    <<"cs-widget-default-workspace:", (integer_to_binary(Org))/binary>>.

-spec value(pos_integer() | null) -> binary().
value(null) ->
    <<1, 0>>;
value(Workspace) when is_integer(Workspace), Workspace > 0, Workspace =< 16#7fffffffffffffff ->
    <<1, 1, Workspace:64>>.

snapshot(Org) ->
    fun(Conn) ->
        case elib_pg:query(Conn, ?MINIMUM, [Org]) of
            {ok, [#{<<"workspace">> := Workspace}]} -> {ok, value(Workspace)};
            {error, _} = Error -> Error;
            _ -> {error, invalid_widget_default_workspace}
        end
    end.

one(Conn, Sql, Params) ->
    case require(elib_pg:query(Conn, Sql, Params)) of
        [Row] -> Row;
        _ -> elib_pg:abort({abort_tx, invalid_widget_default_workspace})
    end.

require(ok) -> ok;
require({ok, Value}) -> Value;
require({error, Reason}) -> elib_pg:abort({abort_tx, Reason}).

-ifdef(TEST).
-include_lib("eunit/include/eunit.hrl").

minimum_changes_only_test() ->
    ?assert(changes_minimum(10, <<"active">>, <<"archived">>, 10)),
    ?assert(changes_minimum(9, <<"archived">>, <<"active">>, 10)),
    ?assert(changes_minimum(8, <<"absent">>, <<"active">>, 10)),
    ?assert(changes_minimum(8, <<"absent">>, <<"active">>, null)),
    ?assertNot(changes_minimum(11, <<"active">>, <<"archived">>, 10)),
    ?assertNot(changes_minimum(12, <<"absent">>, <<"active">>, 10)),
    ?assertNot(changes_minimum(12, <<"absent">>, <<"archived">>, null)).

-endif.
