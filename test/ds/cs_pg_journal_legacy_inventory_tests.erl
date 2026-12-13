-module(cs_pg_journal_legacy_inventory_tests).
-include_lib("eunit/include/eunit.hrl").

-define(SCOPE, {11, 22, 33}).
-define(KEY, <<"cs-conversation:11:22:33">>).
-define(CUTOVER, <<1:256>>).
-define(FIRST, <<"cs-msg:", 3:256>>).
-define(SECOND, <<"cs-msg:", 4:256>>).

same_enrollment_does_not_recapture_test() ->
    pure_mock_fixture:run(fun() ->
        pure_mock_fixture:with_mocks(
            [
                {elib_pg, [
                    {with_tx, 1, fun(Work) -> Work(conn) end},
                    {query, 3, fun(conn, Sql, Params) -> existing(Sql, Params) end}
                ]},
                {cs_pg_journal_policy, [
                    {guard_workspace_tx, 3, fun(conn, 11, 22) ->
                        put(guarded, true),
                        ok
                    end}
                ]},
                {msg_journal_cs_conversation_revision, [
                    {lock_tx, 2, fun(conn, ?SCOPE) ->
                        ?assert(get(guarded)),
                        put(locked, true),
                        ok
                    end}
                ]}
            ],
            fun() ->
                ?assertEqual(
                    {ok, #{cutover_id => ?CUTOVER, session_id => 44, expected_count => 2}},
                    cs_pg_journal_legacy_inventory:begin_enrollment(?SCOPE, 44)
                ),
                ?assertEqual(2, meck:num_calls(elib_pg, query, 3))
            end
        )
    end).

existing(<<"SELECT current_setting", _/binary>>, []) ->
    {ok, [#{<<"isolation">> => <<"read committed">>}]};
existing(<<"SELECT journal_cs_enrollment_id", _/binary>>, [11, 22, 33]) ->
    ?assert(get(locked)),
    {ok, [#{<<"cutover_id">> => ?CUTOVER, <<"session_id">> => 44, <<"expected_count">> => 2}]}.

resume_pages_use_same_captured_namespace_test() ->
    pure_mock_fixture:run(fun() ->
        pure_mock_fixture:with_mocks(
            [
                {elib_pg, [
                    {query, 2, fun(<<"SELECT k.request_key", _/binary>>, Params) ->
                        page(Params)
                    end}
                ]},
                {imboy_journal, [
                    {cs_legacy_reservation, 4, fun(<<"tenant">>, ?KEY, Op, Time) when Time > 0 ->
                        reserve(Op)
                    end}
                ]}
            ],
            fun() ->
                ok = application:set_env(imboy, journal_lease_tenant, {dedicated, <<"tenant">>}),
                ?assertEqual(
                    {ok, {continue, ?SECOND}},
                    cs_pg_journal_legacy_inventory:seed_page(?SCOPE, ?CUTOVER, <<>>, 1500)
                ),
                ?assertEqual(
                    {ok, {continue, ?SECOND}},
                    cs_pg_journal_legacy_inventory:seed_page(?SCOPE, ?CUTOVER, <<>>, 1500)
                ),
                ?assertEqual(
                    {ok, ready},
                    cs_pg_journal_legacy_inventory:seed_page(?SCOPE, ?CUTOVER, ?SECOND, 1500)
                ),
                ?assertEqual(
                    {ok, ready},
                    cs_pg_journal_legacy_inventory:seed_page(?SCOPE, ?CUTOVER, <<>>, 1500)
                ),
                ?assertEqual(6, meck:num_calls(imboy_journal, cs_legacy_reservation, 4))
            end
        )
    end).

page([11, 22, 33, ?CUTOVER, <<>>, 128]) -> {ok, [page_row(?FIRST), page_row(?SECOND)]};
page([11, 22, 33, ?CUTOVER, ?SECOND, 128]) -> {ok, [page_row(null)]}.

page_row(Key) ->
    #{<<"request_key">> => Key, <<"session_id">> => 44, <<"expected_count">> => 2}.

reserve({begin_seed, ?CUTOVER, 2}) ->
    case get(seed_state) of
        undefined -> save(pending, 0);
        Current -> {ok, Current, leader}
    end;
reserve({reserve_batch, ?CUTOVER, [?FIRST, ?SECOND]}) ->
    save(pending, 2);
reserve({finish_seed, ?CUTOVER}) ->
    ?assertMatch(#{reserved_count := 2}, get(seed_state)),
    save(ready, 2).

save(Phase, Count) ->
    State = #{cutover_id => ?CUTOVER, phase => Phase, expected_count => 2, reserved_count => Count},
    put(seed_state, State),
    {ok, State, leader}.
