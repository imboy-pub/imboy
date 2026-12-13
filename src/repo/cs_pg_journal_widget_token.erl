-module(cs_pg_journal_widget_token).
-moduledoc "Propagate a committed Widget token revocation to its exact Journal fence.".

-export([revoke/5]).

-include("generated/imboy_product_features.hrl").

-ifdef(IMBOY_FEATURE_CUSTOMER_SERVICE).

-define(SNAPSHOT, <<
    "SELECT organization_id, widget_installation_id, id, contact_id, token_digest,"
    " floor(extract(epoch FROM expires_at)*1000)::bigint AS expires_ms,"
    " revoked_at IS NOT NULL AS revoked,"
    " COALESCE(to_jsonb(t)->>'journal_widget_owned','false')='true' AS owned"
    " FROM public.customer_service_visit_token t WHERE organization_id=$1 AND id=$2"
    " AND ($3::bigint IS NULL OR widget_installation_id=$3)"
>>).

-spec revoke(pos_integer(), undefined | pos_integer(), pos_integer(), binary(), list()) ->
    ok | {error, term()}.
revoke(Org, Installation, Token, Sql, Params) ->
    Bound =
        case Installation of
            undefined -> null;
            _ -> Installation
        end,
    Scope = [Org, Token, Bound],
    finish(elib_pg:with_tx(fun(Conn) -> revoke_tx(Conn, Scope, Sql, Params) end)).

finish({committed, _}) ->
    ok;
finish({already_revoked, Fence}) ->
    reconcile(Fence),
    ok;
finish({error, {after_commit_failed, {committed, Fence}, _}}) ->
    %% PostgreSQL has already committed. Retrying the exact snapshot is
    %% safe, and a still-pending Ra fence denies the old credential.
    reconcile(Fence),
    ok;
finish({rollback, {widget_token_revision, Fence, {error, _} = Error}}) ->
    %% The outer wrapper confirms ROLLBACK before releasing the connection.
    reconcile(Fence),
    Error;
finish({rollback, {error, _} = Error}) ->
    Error;
finish({rollback, Reason}) ->
    {error, Reason};
finish(Result) ->
    Result.

revoke_tx(Conn, Scope, Sql, Params) ->
    case elib_pg:query(Conn, <<?SNAPSHOT/binary, " FOR UPDATE">>, Scope) of
        {ok, [#{<<"revoked">> := false, <<"owned">> := false}]} ->
            update(Conn, Sql, Params);
        {ok, [
            #{
                <<"owned">> := true,
                <<"revoked">> := Revoked,
                <<"organization_id">> := Org,
                <<"widget_installation_id">> := Installation,
                <<"id">> := Token,
                <<"token_digest">> := Digest
            }
        ]} ->
            Key = msg_journal_cs_widget_authority:token_key(Installation, Digest),
            Fence = {Key, [Org, Token, Installation]},
            revoke_owned(Revoked, Conn, Fence, Sql, Params);
        {ok, [_]} ->
            {error, not_found};
        {ok, []} ->
            {error, not_found};
        {error, Reason} ->
            {error, cs_pg_common:normalize_error(Reason)}
    end.

revoke_owned(true, _Conn, Fence, _Sql, _Params) ->
    {already_revoked, Fence};
revoke_owned(false, Conn, {Key, [Org, Token, Installation] = Scope} = Fence, Sql, Params) ->
    try
        ok = prepare(Conn, Key, Scope),
        ok = prepare_marker(Conn, Org, Installation, Token),
        ok = update(Conn, Sql, Params),
        {committed, Fence}
    catch
        throw:{rollback, {error, _} = Error} ->
            elib_pg:abort({rollback, {widget_token_revision, Fence, Error}})
    end.

reconcile({Key, Scope}) ->
    try journal_revision_guard:reconcile(Key, fun(Conn) -> snapshot(Conn, Scope) end) of
        ok -> ok;
        _ -> logger:warning("Widget token revision reconciliation deferred")
    catch
        _:_ -> logger:warning("Widget token revision reconciliation deferred")
    end.

prepare(Conn, Key, Scope) ->
    Snapshot = fun(C) -> snapshot(C, Scope) end,
    try journal_revision_guard:prepare_tx(Conn, Key, Snapshot) of
        Revision when is_integer(Revision), Revision > 0 -> ok
    catch
        throw:{abort_tx, Reason} -> rollback({cs_widget_authority_unavailable, Reason})
    end.

prepare_marker(Conn, Org, Installation, Token) ->
    Marker = iolist_to_binary(
        lists:join($:, lists:map(fun integer_to_binary/1, [Org, Installation, Token]))
    ),
    case
        elib_pg:query(Conn, <<"SELECT set_config('imboy.cs_widget_token_prepared',$1,true)">>, [
            Marker
        ])
    of
        {ok, [_]} -> ok;
        {error, Reason} -> rollback(cs_pg_common:normalize_error(Reason))
    end.

snapshot(Conn, Scope) ->
    case elib_pg:query(Conn, ?SNAPSHOT, Scope) of
        {ok, [
            #{
                <<"owned">> := true,
                <<"revoked">> := false,
                <<"organization_id">> := Org,
                <<"id">> := Token,
                <<"contact_id">> := Contact,
                <<"expires_ms">> := Expiry
            }
        ]} ->
            {ok, msg_journal_cs_widget_authority:token_value(Org, Token, Contact, Expiry)};
        {ok, _} ->
            {ok, <<"revoked">>};
        {error, _} = Error ->
            Error
    end.

update(Conn, Sql, Params) ->
    case elib_pg:execute(Conn, Sql, Params) of
        {ok, 1} -> ok;
        {ok, 0} -> rollback(not_found);
        {error, Reason} -> rollback(cs_pg_common:normalize_error(Reason))
    end.

-spec rollback(term()) -> no_return().
rollback(Reason) -> elib_pg:abort({rollback, {error, Reason}}).

-ifdef(TEST).
-include_lib("eunit/include/eunit.hrl").

owned_revoke_binds_exact_token_fence_test() ->
    pure_mock_fixture:run(fun() ->
        Digest = binary:copy(<<"A">>, 64),
        Key = msg_journal_cs_widget_authority:token_key(10, Digest),
        Token = #{
            <<"organization_id">> => 1,
            <<"widget_installation_id">> => 10,
            <<"id">> => 100,
            <<"contact_id">> => 200,
            <<"token_digest">> => Digest,
            <<"expires_ms">> => 9999,
            <<"owned">> => true
        },
        pure_mock_fixture:with_mocks(
            [
                {elib_pg, [
                    {with_tx, 1, fun(Write) ->
                        Result = Write(self()),
                        ?assertEqual(updated, get(test_widget_step)),
                        Snapshot = get(test_widget_snapshot),
                        ?assertEqual({ok, <<"revoked">>}, Snapshot(self())),
                        Result
                    end},
                    {query, 3, fun
                        (_, Sql, [1, 100, 10]) ->
                            case binary:match(Sql, <<" FOR UPDATE">>) of
                                nomatch ->
                                    {ok, [
                                        Token#{<<"revoked">> => get(test_widget_step) =:= updated}
                                    ]};
                                _ ->
                                    {ok, [Token#{<<"revoked">> => false}]}
                            end;
                        (_, <<"SELECT set_config(", _/binary>>, [<<"1:10:100">>]) ->
                            ?assertEqual(prepared, get(test_widget_step)),
                            put(test_widget_step, marker),
                            {ok, [#{}]}
                    end},
                    {execute, 3, fun(_, <<"test revoke">>, [1, 10, 100, 9]) ->
                        ?assertEqual(marker, get(test_widget_step)),
                        put(test_widget_step, updated),
                        {ok, 1}
                    end}
                ]},
                {journal_revision_guard, [
                    {prepare_tx, 3, fun(Conn, K, Snapshot) ->
                        ?assertEqual(Key, K),
                        ?assertEqual(
                            {ok, msg_journal_cs_widget_authority:token_value(1, 100, 200, 9999)},
                            Snapshot(Conn)
                        ),
                        put(test_widget_step, prepared),
                        put(test_widget_snapshot, Snapshot),
                        3
                    end}
                ]}
            ],
            fun() -> ?assertEqual(ok, revoke(1, 10, 100, <<"test revoke">>, [1, 10, 100, 9])) end
        )
    end).

committed_revoke_failure_and_exact_retry_reconcile_test() ->
    pure_mock_fixture:run(fun() ->
        Fence = {<<"exact-fence">>, [1, 100, 10]},
        pure_mock_fixture:with_mocks(
            [
                {journal_revision_guard, [
                    {reconcile, 2, fun(<<"exact-fence">>, _) ->
                        {error, journal_unavailable}
                    end}
                ]}
            ],
            fun() ->
                ?assertEqual(ok, finish({error, {after_commit_failed, {committed, Fence}, []}})),
                ?assertEqual(ok, finish({already_revoked, Fence})),
                ?assertEqual(
                    {error, not_found},
                    finish({rollback, {widget_token_revision, Fence, {error, not_found}}})
                ),
                ?assertEqual(
                    {error, {commit_not_confirmed, timeout}},
                    finish({error, {commit_not_confirmed, timeout}})
                ),
                ?assertEqual(3, meck:num_calls(journal_revision_guard, reconcile, 2))
            end
        )
    end).

-endif.

-else.
revoke(_, _, _, _, _) -> {error, feature_disabled}.
-endif.
