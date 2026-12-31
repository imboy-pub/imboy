-module(adm_enterprise_webhook_delivery_tests).

-include_lib("eunit/include/eunit.hrl").

-define(LOGIC, adm_enterprise_webhook_delivery_logic).

invalid_filters_test() ->
    lists:foreach(
        fun(Query) -> ?assertEqual({error, invalid_request}, ?LOGIC:list(Query)) end,
        [
            [{<<"source_id">>, <<"1">>}],
            [{<<"source_kind">>, <<"bot">>}],
            [{<<"organization_id">>, <<"9223372036854775808">>}],
            [{<<"status">>, <<"unknown">>}],
            [{<<"status">>, <<"dead">>}, {<<"status">>, <<"pending">>}],
            [{<<"page_size">>, <<"0">>}],
            [{<<"page_size">>, <<"51">>}],
            [{<<"page">>, <<"1">>}],
            [{<<"event_type">>, <<"a b">>}],
            [{<<"cursor">>, true}]
        ]
    ).

read_permission_test() ->
    ok = meck:new([cowboy_req, adm_acl], [non_strict, no_link]),
    try
        meck:expect(cowboy_req, method, fun(_) -> <<"GET">> end),
        meck:expect(
            adm_acl,
            ensure_permission,
            fun(#{}, <<"enterprise_business:read">>, req) -> {error, denied} end
        ),
        Handlers = [adm_enterprise_owner_claim_handler, adm_enterprise_webhook_delivery_handler],
        lists:foreach(
            fun(Handler) ->
                ?assertEqual({ok, denied, #{}}, Handler:init(req, #{action => list}))
            end,
            Handlers
        ),
        meck:expect(cowboy_req, method, fun(_) -> <<"POST">> end),
        meck:expect(cowboy_req, reply, fun(405, _, _, req) -> method_not_allowed end),
        lists:foreach(
            fun(Handler) ->
                ?assertEqual({ok, method_not_allowed, #{}}, Handler:init(req, #{action => list}))
            end,
            Handlers
        )
    after
        meck:unload([cowboy_req, adm_acl])
    end.

delivery_rfc3339_test() ->
    Modules = [cowboy_req, adm_acl, elib_pg, config_ds],
    ok = meck:new(Modules, [non_strict, no_link]),
    try
        meck:expect(cowboy_req, method, fun(_) -> <<"GET">> end),
        meck:expect(cowboy_req, parse_qs, fun(req) -> [] end),
        meck:expect(cowboy_req, reply, fun(200, _, Body, req) -> jsone:decode(Body) end),
        meck:expect(adm_acl, ensure_permission, fun(#{}, <<"enterprise_business:read">>, req) ->
            ok
        end),
        meck:expect(config_ds, env, fun(sql_driver) -> pgsql end),
        Created = <<"2026-10-01T00:00:00.000123Z">>,
        Retry = <<"2026-10-01T00:01:00.654321Z">>,
        Row = #{
            <<"source_kind">> => <<"application">>,
            <<"source_id">> => 17,
            <<"delivery_id">> => <<"ewd-2-0011223344556677">>,
            <<"created_at">> => Created,
            <<"next_retry_at">> => Retry,
            <<"status">> => <<"retry">>,
            <<"attempt_count">> => 1,
            <<"event_type">> => <<"file.confirmed">>,
            <<"endpoint_generation">> => 0,
            <<"webhook_host">> => <<"example.test">>,
            <<"replay_of">> => null
        },
        meck:expect(elib_pg, query, fun(_, _) -> {ok, [Row]} end),
        ?assertMatch(
            {ok,
                #{
                    <<"code">> := 0,
                    <<"payload">> := #{
                        <<"items">> := [
                            #{
                                <<"created_at">> := Created,
                                <<"next_retry_at">> := Retry,
                                <<"replay_of">> := null,
                                <<"endpoint_generation">> := 0
                            }
                        ],
                        <<"has_more">> := false,
                        <<"next_cursor">> := null
                    }
                },
                #{}},
            adm_enterprise_webhook_delivery_handler:init(req, #{action => list})
        )
    after
        meck:unload(Modules)
    end.

signed_paging_test() ->
    ok = meck:new([config_ds, elib_pg], [non_strict, no_link]),
    try
        Key = crypto:strong_rand_bytes(32),
        meck:expect(config_ds, env, fun(sql_driver) -> pgsql end),
        meck:expect(
            config_ds,
            env,
            fun(imboy, enterprise_internal_cursor_signing_key, undefined) -> Key end
        ),
        meck:expect(elib_pg, query, fun query/2),
        check_page()
    after
        meck:unload([config_ds, elib_pg])
    end.

check_page() ->
    Filter = [
        {<<"source_kind">>, <<"integration_system">>},
        {<<"source_id">>, <<"21">>},
        {<<"organization_id">>, <<"12">>},
        {<<"page_size">>, <<"1">>}
    ],
    {ok, #{<<"has_more">> := true, <<"items">> := [Item], <<"next_cursor">> := Cursor}} =
        ?LOGIC:list(Filter),
    ?assertMatch(
        #{
            <<"source">> := #{<<"kind">> := <<"integration_system">>, <<"id">> := 21},
            <<"delivery_id">> := <<"ewd-2-aa">>
        },
        Item
    ),
    ?assertNot(maps:is_key(<<"payload">>, Item)),
    ?assertNot(maps:is_key(<<"webhook_url">>, Item)),
    Next = {<<"cursor">>, Cursor},
    ?assertEqual({error, invalid_request}, ?LOGIC:list([Next | tl(Filter)])),
    ?assertEqual(
        {error, invalid_request}, ?LOGIC:list([Next, {<<"status">>, <<"dead">>} | Filter])
    ),
    ?assertMatch(
        {ok, #{
            <<"has_more">> := false,
            <<"next_cursor">> := null,
            <<"items">> := [#{<<"delivery_id">> := <<"ewd-1-aa">>}]
        }},
        ?LOGIC:list([Next | Filter])
    ).

query(_Sql, [12, <<"integration_system">>, 21, null, null, At, Id, 2]) ->
    Created = <<"2026-10-01T00:00:00.000000Z">>,
    Row = #{
        <<"source_kind">> => <<"integration_system">>,
        <<"source_id">> => 21,
        <<"created_at">> => Created,
        <<"payload">> => #{},
        <<"webhook_url">> => <<>>
    },
    Last = Row#{<<"delivery_id">> => <<"ewd-1-aa">>},
    case {At, Id} of
        {null, null} -> {ok, [Row#{<<"delivery_id">> => <<"ewd-2-aa">>}, Last]};
        {Created, <<"ewd-2-aa">>} -> {ok, [Last]}
    end.
