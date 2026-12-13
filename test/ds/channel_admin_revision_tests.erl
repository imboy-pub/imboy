-module(channel_admin_revision_tests).
-include_lib("eunit/include/eunit.hrl").

snapshot_test_() ->
    [
        ?_test(pure_mock_fixture:run(fun() -> check(Seen, Result, Expected) end))
     || {Seen, Result, Expected} <- [
            {{resolved, 12, <<0>>}, {error, should_not_read_pg}, {ok, 12, 0}},
            {
                {resolved, 10, <<2>>},
                {error, should_not_read_pg},
                {error, channel_role_snapshot_unavailable}
            },
            {{pending, 12}, {error, pg_unavailable}, {error, pg_unavailable}},
            {{pending, 12}, ok, {ok, 12, 0}},
            {missing, {error, should_not_read_pg}, {error, channel_role_snapshot_unavailable}}
        ]
    ].

check(Seen, Result, Expected) ->
    App = imboy,
    Setting = journal_lease_tenant,
    Previous = application:get_env(App, Setting),
    ok = application:set_env(App, Setting, {dedicated, <<"tenant">>}),
    try
        pure_mock_fixture:with_mocks(
            [
                {elib_pg, [
                    {with_tx, 1, fun(_Work) ->
                        put(reconciled, true),
                        Result
                    end}
                ]},
                {imboy_journal, [
                    {revision_fence, 3, fun(<<"tenant">>, {read, <<"channel-admin:11:17">>}, 2000) ->
                        State =
                            case get(reconciled) of
                                true -> {resolved, 12, <<0>>};
                                _ -> Seen
                            end,
                        {ok, State, leader}
                    end}
                ]}
            ],
            fun() ->
                ?assertEqual(Expected, channel_admin_revision:read(11, 17, 11)),
                ?assertEqual(pending_calls(Seen), meck:num_calls(elib_pg, with_tx, 1))
            end
        )
    after
        erase(reconciled),
        case Previous of
            {ok, Value} -> application:set_env(App, Setting, Value);
            undefined -> application:unset_env(App, Setting)
        end
    end.

pending_calls({pending, _}) -> 1;
pending_calls(_) -> 0.

delivery_snapshot_test_() ->
    [
        ?_test(pure_mock_fixture:run(fun() -> delivery(Live, Expected) end))
     || {Live, Expected} <- [
            {
                {ok, true},
                {ok, #{
                    <<"channel_id">> => 11,
                    <<"role_revision">> => <<"10">>,
                    <<"role">> => 2,
                    <<"current_role">> => 0,
                    <<"current_role_revision">> => <<"12">>
                }}
            },
            {{ok, false}, {ok, false}},
            {{error, channel_lifecycle_unavailable}, {error, channel_lifecycle_unavailable}}
        ]
    ].

delivery(Live, Expected) ->
    pure_mock_fixture:with_mocks(
        [
            {channel_admin_revision, [
                {read_live_role, 3, fun(11, 17, 10) ->
                    case Live of
                        {ok, true} -> {ok, 12, 0};
                        Other -> Other
                    end
                end}
            ]}
        ],
        fun() ->
            Payload = #{<<"channel_id">> => 11, <<"role_revision">> => <<"10">>, <<"role">> => 2},
            ?assertEqual(
                Expected,
                msg_journal_s2c_notice:delivery_payload(<<"channel_admin_added">>, Payload, 17)
            )
        end
    ).

atomic_role_snapshot_test() ->
    Role = <<"channel-admin:11:17">>,
    Life = <<"channel-lifecycle:11">>,
    pure_mock_fixture:run(fun() ->
        pure_mock_fixture:with_mocks(
            [
                {journal_revision_guard, [
                    {read_many, 1, fun([{R, _}, {L, _}]) when
                        R =:= Role, L =:= Life
                    ->
                        {ok, #{Role => {resolved, 12, <<2>>}, Life => {resolved, 13, <<0>>}}}
                    end}
                ]}
            ],
            fun() ->
                ?assertEqual({ok, false}, channel_admin_revision:read_live_role(11, 17, 11)),
                ?assertEqual(1, meck:num_calls(journal_revision_guard, read_many, 1))
            end
        )
    end).

posting_precondition_test_() ->
    [
        ?_test(
            pure_mock_fixture:run(fun() ->
                Key = <<"channel-admin:11:17">>,
                pure_mock_fixture:with_mocks(
                    [
                        {journal_revision_guard, [{read, 2, fun(K, _) when K =:= Key -> Seen end}]}
                    ],
                    fun() ->
                        ?assertEqual(Expected, channel_admin_revision:posting_precondition(11, 17))
                    end
                )
            end)
        )
     || {Seen, Expected} <- [
            {{resolved, 4, <<1>>}, {ok, {<<"channel-admin:11:17">>, 4, <<1>>}}},
            {{resolved, 5, <<0>>}, {error, channel_publish_forbidden}},
            {missing, {error, channel_role_snapshot_unavailable}},
            {{error, revision_guard_pending}, {error, revision_guard_pending}}
        ]
    ].
