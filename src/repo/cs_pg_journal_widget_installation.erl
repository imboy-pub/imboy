-module(cs_pg_journal_widget_installation).
-moduledoc "Propagate a committed Widget installation revoke to its Journal fence.".

-export([revoke/4]).

-include("generated/imboy_product_features.hrl").

-ifdef(IMBOY_FEATURE_CUSTOMER_SERVICE).

-define(SNAPSHOT, <<
    "SELECT status, (to_jsonb(i)->>'journal_widget_workspace_id')::bigint AS owned_workspace"
    " FROM public.customer_service_widget_installation i WHERE organization_id=$1 AND id=$2"
>>).

-spec revoke(pos_integer(), pos_integer(), binary(), list()) -> ok | {error, term()}.
revoke(Org, Installation, Sql, Params) ->
    Scope = {Org, Installation},
    finish(elib_pg:with_tx(fun(Conn) -> revoke_tx(Conn, Scope, Sql, Params) end)).

finish({committed, _}) ->
    ok;
finish({already_revoked, Fence}) ->
    reconcile(Fence),
    ok;
finish({error, {after_commit_failed, {committed, Fence}, _}}) ->
    reconcile(Fence),
    ok;
finish({rollback, {widget_installation_revision, Fence, {error, _} = Error}}) ->
    reconcile(Fence),
    Error;
finish({rollback, {error, _} = Error}) ->
    Error;
finish({rollback, Reason}) ->
    {error, Reason};
finish(Result) ->
    Result.

revoke_tx(Conn, {Org, Installation} = Scope, Sql, Params) ->
    case elib_pg:query(Conn, <<?SNAPSHOT/binary, " FOR UPDATE">>, [Org, Installation]) of
        {ok, [#{<<"status">> := <<"active">>, <<"owned_workspace">> := null}]} ->
            update(Conn, Sql, Params);
        {ok, [#{<<"status">> := Status, <<"owned_workspace">> := Workspace}]} when
            is_integer(Workspace), Workspace > 0
        ->
            Key = msg_journal_cs_widget_authority:installation_key(Installation),
            revoke_owned(Status, Conn, {Key, Scope}, Sql, Params);
        {ok, _} ->
            {error, not_found};
        {error, Reason} ->
            {error, cs_pg_common:normalize_error(Reason)}
    end.

revoke_owned(<<"revoked">>, _, Fence, _, _) ->
    {already_revoked, Fence};
revoke_owned(<<"active">>, Conn, {Key, {Org, Installation} = Scope} = Fence, Sql, Params) ->
    try
        _ = journal_revision_guard:prepare_tx(Conn, Key, fun(C) -> snapshot(C, Scope) end),
        Marker = <<(integer_to_binary(Org))/binary, $:, (integer_to_binary(Installation))/binary>>,
        _ = query(Conn, <<"SELECT set_config('imboy.cs_widget_installation_prepared',$1,true)">>, [
            Marker
        ]),
        ok = update(Conn, Sql, Params),
        {committed, Fence}
    catch
        throw:{abort_tx, Reason} ->
            rollback(
                {widget_installation_revision, Fence,
                    {error, {cs_widget_authority_unavailable, Reason}}}
            );
        throw:{rollback, {error, _} = Error} ->
            rollback({widget_installation_revision, Fence, Error})
    end.

snapshot(Conn, {Org, Installation}) ->
    case elib_pg:query(Conn, ?SNAPSHOT, [Org, Installation]) of
        {ok, [#{<<"status">> := <<"active">>, <<"owned_workspace">> := Workspace}]} when
            is_integer(Workspace), Workspace > 0
        ->
            {ok, msg_journal_cs_widget_authority:installation_value(Org, Workspace)};
        {ok, _} ->
            {ok, <<"revoked">>};
        {error, _} = Error ->
            Error
    end.

reconcile({Key, Scope}) ->
    try journal_revision_guard:reconcile(Key, fun(Conn) -> snapshot(Conn, Scope) end) of
        ok -> ok;
        _ -> logger:warning("Widget installation revision reconciliation deferred")
    catch
        _:_ -> logger:warning("Widget installation revision reconciliation deferred")
    end.

query(Conn, Sql, Params) ->
    case elib_pg:query(Conn, Sql, Params) of
        {ok, [Row]} -> Row;
        {error, Reason} -> rollback({error, cs_pg_common:normalize_error(Reason)})
    end.

update(Conn, Sql, Params) ->
    case elib_pg:execute(Conn, Sql, Params) of
        {ok, 1} -> ok;
        {ok, 0} -> rollback({error, not_found});
        {error, Reason} -> rollback({error, cs_pg_common:normalize_error(Reason)})
    end.

-spec rollback(term()) -> no_return().
rollback(Reason) -> elib_pg:abort({rollback, Reason}).

-ifdef(TEST).
-include_lib("eunit/include/eunit.hrl").

owned_installation_revoke_resolves_exact_scope_test() ->
    pure_mock_fixture:run(fun() ->
        Key = msg_journal_cs_widget_authority:installation_key(100),
        Scope = {1, 100},
        pure_mock_fixture:with_mocks(
            [
                {elib_pg, [
                    {with_tx, 1, fun(Write) -> Write(self()) end},
                    {query, 3, fun
                        (_, <<"SELECT set_config(", _/binary>>, [<<"1:100">>]) ->
                            ?assertEqual(prepared, get(widget_installation_state)),
                            {ok, [#{}]};
                        (_, _, [1, 100]) ->
                            Status =
                                case get(widget_installation_state) of
                                    revoked -> <<"revoked">>;
                                    _ -> <<"active">>
                                end,
                            {ok, [#{<<"status">> => Status, <<"owned_workspace">> => 10}]}
                    end},
                    {execute, 3, fun(_, <<"revoke">>, [1, 100, 9]) ->
                        ?assertEqual(prepared, get(widget_installation_state)),
                        put(widget_installation_state, revoked),
                        {ok, 1}
                    end}
                ]},
                {journal_revision_guard, [
                    {prepare_tx, 3, fun(C, K, Snapshot) ->
                        ?assertEqual(Key, K),
                        ?assertEqual(
                            {ok, msg_journal_cs_widget_authority:installation_value(1, 10)},
                            Snapshot(C)
                        ),
                        put(widget_installation_state, prepared),
                        3
                    end},
                    {reconcile, 2, fun(K, Snapshot) ->
                        ?assertEqual(Key, K),
                        ?assertEqual({ok, <<"revoked">>}, Snapshot(self())),
                        ok
                    end}
                ]}
            ],
            fun() ->
                ?assertEqual(ok, revoke(1, 100, <<"revoke">>, [1, 100, 9])),
                ?assertEqual(ok, revoke(1, 100, <<"revoke">>, [1, 100, 9])),
                ?assertEqual(
                    ok, finish({error, {after_commit_failed, {committed, {Key, Scope}}, []}})
                ),
                ?assertEqual(1, meck:num_calls(elib_pg, execute, 3)),
                ?assertEqual(2, meck:num_calls(journal_revision_guard, reconcile, 2))
            end
        )
    end).

-endif.

-else.
revoke(_, _, _, _) -> {error, feature_disabled}.
-endif.
