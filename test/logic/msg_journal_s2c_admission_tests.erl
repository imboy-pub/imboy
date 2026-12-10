-module(msg_journal_s2c_admission_tests).
-include_lib("eunit/include/eunit.hrl").

restricted_routes_only_registered_deletes_test() ->
    lists:foreach(
        fun(A) -> ?assert(message_router_logic:journal_allowed_action(<<"s2c">>, A)) end,
        [<<"C2C_DEL_EVERYONE">>, <<"C2G_DEL_EVERYONE">>, <<"C2G_DEL_FOR_ME">>]
    ),
    ?assertNot(message_router_logic:journal_allowed_action(<<"s2c">>, <<"e2ee_key_changed_ack">>)),
    ?assertNot(message_router_logic:journal_allowed_action(<<"c2c">>, <<"C2C_DEL_EVERYONE">>)).

restricted_lease_quorum_and_duplicate_test() ->
    mocks(fun() ->
        P = #{actor => 7},
        Expect = fun(<<"C2C_DEL_EVERYONE">>, 9, <<"old">>, 5, Proof, T) when T > 0 ->
            ?assertEqual(P, Proof),
            {ok,
                {ok,
                    case get(attempt) of
                        undefined ->
                            put(attempt, 1),
                            committed;
                        _ ->
                            duplicate
                    end,
                    <<"wal-id">>, <<"s2cdel:c2c:7:9">>, 4},
                node()}
        end,
        meck:expect(msg_journal_c2c_lease_cache, cached, fun(#{current_uid := 7}, 9) ->
            {ok, signed, P}
        end),
        meck:expect(imboy_journal, append_s2c_delete, Expect),
        Replies = [
            begin
                {reply, #{
                    <<"id">> := Id,
                    <<"from">> := 7,
                    <<"to">> := 9,
                    <<"payload">> := #{<<"wal">> := Receipt, <<"old_msg_id">> := <<"old">>}
                }} =
                    msg_s2c_logic:s2c(<<"C2C_DEL_EVERYONE">>, Id, 7, frame()),
                Receipt
            end
         || Id <- [<<"attempt-one">>, <<"attempt-two">>]
        ],
        [Same, Same] = Replies,
        ?assertMatch(#{<<"seq">> := 4, <<"event_id">> := <<"wal-id">>}, Same),
        ?assertNot(meck:called(msg_journal_c2c_lease_cache, get, '_')),
        ?assertEqual([], meck:history(elib_pg))
    end).

unproven_target_and_uncertain_commit_test() ->
    mocks(fun() ->
        meck:expect(msg_journal_c2c_lease_cache, cached, fun(_, _) -> {ok, lease, #{actor => 7}} end),
        Stage = fun(R) ->
            meck:expect(imboy_journal, append_s2c_delete, fun(_, _, _, _, _, _) -> R end)
        end,
        Stage({ok, {error, not_owner}, node()}),
        ?assertMatch({reply, #{<<"action">> := <<"permission_denied">>}}, request(frame())),
        Stage({timeout, node()}),
        ?assertMatch(
            {reply, #{
                <<"action">> := <<"service_unavailable">>,
                <<"payload">> := #{<<"outcome">> := <<"unknown">>}
            }},
            request(frame())
        ),
        NoAuth = maps:remove(journal_auth_context, frame()),
        ?assertMatch(
            {reply, #{<<"action">> := <<"permission_denied">>}},
            request(NoAuth#{<<"journal_auth_context">> => #{<<"current_uid">> => 7}})
        ),
        ?assertMatch(
            {reply, #{<<"action">> := <<"permission_denied">>}},
            request((frame())#{<<"to">> => <<"9bad">>})
        ),
        ?assertEqual(2, meck:num_calls(imboy_journal, append_s2c_delete, 6)),
        ?assertEqual([], meck:history(elib_pg))
    end).

frame() ->
    #{
        journal_only => true,
        journal_auth_context => #{current_uid => 7},
        <<"to">> => <<"9">>,
        <<"payload">> => #{<<"old_msg_id">> => <<"old">>}
    }.
request(F) -> msg_s2c_logic:s2c(<<"C2C_DEL_EVERYONE">>, <<"request">>, 7, F).
mocks(Run) ->
    Mods = [imboy_journal, msg_journal_c2c_lease_cache, elib_pg],
    [meck:new(M, [non_strict, no_link]) || M <- Mods],
    try
        meck:expect(
            imboy_journal,
            partition_cutover,
            fun(<<"c2c:7:9">>, _) -> {ok, {ok, #{cutover_epoch => 5}}, node()} end
        ),
        Run()
    after
        [meck:unload(M) || M <- Mods]
    end.
