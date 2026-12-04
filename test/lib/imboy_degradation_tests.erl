-module(imboy_degradation_tests).
-include_lib("eunit/include/eunit.hrl").

%% Exercise the real Cowboy handlers and JSON envelope. Only PostgreSQL I/O
%% is replaced, so normal empty and degraded empty cannot share a fake encoder.
discovery_wire_contract_test_() ->
    {timeout, 20, fun() -> pure_mock_fixture:run(fun discovery_wire_contract/0) end}.

discovery_wire_contract() ->
    Previous = application:get_env(imboy, degraded_features),
    ok = application:set_env(imboy, degraded_features, []),
    ok = meck:new(elib_pg, [passthrough, no_link]),
    ok = meck:expect(elib_pg, query, fun(_, _) -> {ok, []} end),
    {ok, _} = application:ensure_all_started(cowboy),
    {ok, _} = application:ensure_all_started(inets),
    Listener = {?MODULE, make_ref()},
    Routes = cowboy_router:compile([
        {'_', [
            {"/groups", group_discovery_handler, #{action => categories}},
            {"/channels", channel_discovery_handler, #{action => categories}}
        ]}
    ]),
    {ok, _} = cowboy:start_clear(
        Listener,
        #{socket_opts => [{ip, {127, 0, 0, 1}}, {port, 0}]},
        #{env => #{dispatch => Routes}}
    ),
    Port = ranch:get_port(Listener),
    try
        lists:foreach(
            fun(Path) ->
                Normal = get_json(Port, Path),
                ?assertEqual(0, maps:get(<<"code">>, Normal)),
                ?assertEqual(#{<<"list">> => []}, maps:get(<<"payload">>, Normal)),
                ?assertNot(maps:is_key(<<"meta">>, Normal))
            end,
            ["/groups", "/channels"]
        ),

        Calls = meck:num_calls(elib_pg, query, '_'),
        ok = application:set_env(
            imboy,
            degraded_features,
            [group_discovery, channel_discovery]
        ),
        lists:foreach(
            fun(Path) ->
                assert_fallback(get_json(Port, Path), <<"feature_disabled">>)
            end,
            ["/groups", "/channels"]
        ),
        ?assertEqual(Calls, meck:num_calls(elib_pg, query, '_')),
        %% Input validation still runs before the optional discovery switch.
        ?assertMatch({error, _}, group_discovery_logic:search(<<>>, 1, 20)),
        ?assertMatch({error, _}, channel_discovery_logic:search(<<>>, 1, 20)),

        ok = application:set_env(imboy, degraded_features, []),
        ok = meck:expect(
            elib_pg,
            query,
            fun(_, _) -> {error, {circuit_open, pgsql}} end
        ),
        lists:foreach(
            fun(Path) ->
                assert_fallback(get_json(Port, Path), <<"dependency_unavailable">>)
            end,
            ["/groups", "/channels"]
        ),

        %% Query bugs and malformed results are errors, not healthy empties.
        ok = meck:expect(elib_pg, query, fun(_, _) -> {error, bad_query} end),
        Error = get_json(Port, "/groups"),
        ?assertNotEqual(0, maps:get(<<"code">>, Error)),
        ?assertNot(maps:is_key(<<"meta">>, Error)),

        %% Failure while counting must not be converted to total=0 before a
        %% later successful rows query hides the dependency failure.
        ok = meck:expect(
            elib_pg,
            one,
            fun(_, _) -> {error, {dependency_timeout, pgsql}} end
        ),
        ?assertMatch(
            {degraded, _, #{<<"degraded">> := true}},
            group_discovery_logic:search(<<"test">>, 1, 20)
        ),
        ?assertMatch(
            {degraded, _, #{<<"degraded">> := true}},
            channel_discovery_logic:search(<<"test">>, 1, 20)
        )
    after
        cowboy:stop_listener(Listener),
        meck:unload(elib_pg),
        restore_env(Previous)
    end.

get_json(Port, Path) ->
    Url = "http://127.0.0.1:" ++ integer_to_list(Port) ++ Path,
    {ok, {{_, 200, _}, _, Body}} = httpc:request(
        get,
        {Url, []},
        [{timeout, 2000}],
        [{body_format, binary}]
    ),
    jsone:decode(Body).

assert_fallback(Envelope, Reason) ->
    ?assertEqual(0, maps:get(<<"code">>, Envelope)),
    ?assertEqual(#{<<"list">> => []}, maps:get(<<"payload">>, Envelope)),
    Meta = maps:get(<<"meta">>, Envelope),
    ?assertEqual(true, maps:get(<<"degraded">>, Meta)),
    ?assertEqual(Reason, maps:get(<<"reason">>, Meta)),
    ?assertEqual(<<"empty_fallback">>, maps:get(<<"source">>, Meta)),
    ?assert(maps:get(<<"retry_after_ms">>, Meta) > 0).

only_optional_features_can_be_disabled_test() ->
    Previous = application:get_env(imboy, degraded_features),
    try
        ok = application:set_env(imboy, degraded_features, [authentication]),
        ?assertError({invalid_config, degraded_features}, imboy_degradation:validate_config())
    after
        restore_env(Previous)
    end.

restore_env(undefined) -> application:unset_env(imboy, degraded_features);
restore_env({ok, Value}) -> application:set_env(imboy, degraded_features, Value).
