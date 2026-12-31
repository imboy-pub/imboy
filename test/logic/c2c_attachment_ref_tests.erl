-module(c2c_attachment_ref_tests).
-include_lib("eunit/include/eunit.hrl").

access_test_() ->
    {setup,
        fun() ->
            meck:new(elib_pg, [non_strict, no_link]),
            meck:expect(elib_pg, query, fun query/2),
            meck:expect(elib_pg, query, fun(Conn, Sql, Args) when is_pid(Conn) ->
                query(Sql, Args)
            end)
        end,
        fun(_) -> meck:unload(elib_pg) end,
        [
            ?_assert(attach_logic:authorize(1, row(2))),
            ?_assert(attach_logic:authorize(2, row(1))),
            ?_assertNot(attach_logic:authorize(2, row(2))),
            ?_assertNot(attach_logic:authorize(3, row(1))),
            ?_assertNot(attach_logic:authorize(2, row(3))),
            ?_assert(attach_logic:authorize(2, row(4))),
            ?_test(check_tx())
        ]}.

row(Id) ->
    #{<<"id">> => Id, <<"creator_user_id">> => 1, <<"scope">> => <<"c2c">>,
        <<"scope_ref">> => <<"c2c:1:2">>, <<"path">> => integer_to_binary(Id),
        <<"status">> => 1, <<"lifecycle_state">> => <<"live">>}.

query(_, [3, 2]) -> {error, unavailable};
query(_, [Id, 2]) -> {ok, [#{<<"allowed">> => Id =:= 1}]};
query(_, [Key, _, _]) -> {ok, [#{<<"allowed">> => Key =:= <<"4">>}]}.

check_tx() ->
    Conn = self(),
    ?assert(attach_logic:authorize(2, (row(1))#{attachment_tx => Conn})),
    ?assertNot(attach_logic:authorize(2, (row(2))#{attachment_tx => Conn})),
    ?assert(attach_logic:authorize(2, (row(4))#{attachment_tx => Conn})),
    ?assertEqual(5, meck:num_calls(elib_pg, query, [Conn, '_', '_'])).

mint_test() ->
    Modules = [elib_pg, attachment_repo, elib_oss],
    ok = meck:new(Modules, [non_strict, no_link]),
    try
        meck:expect(elib_pg, query, fun query/2),
        meck:expect(attachment_repo, find_by_path, fun(Key) -> {ok, row(binary_to_integer(Key))} end),
        meck:expect(elib_oss, get_bucket, fun(<<"c2c">>) -> fixture end),
        meck:expect(elib_oss, presign_get_for_key, fun(fixture, Key, 120) -> {ok, Key} end),
        ?assertEqual({ok, <<"1">>}, attach_logic:view_url(2, <<"1">>)),
        ?assertEqual({error, forbidden}, attach_logic:view_url(2, <<"2">>)),
        ?assertEqual({ok, <<"4">>}, attach_logic:view_url(2, <<"4">>)),
        ?assertEqual(2, meck:num_calls(elib_oss, presign_get_for_key, 3))
    after
        meck:unload(Modules)
    end.
