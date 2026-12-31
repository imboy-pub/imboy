-module(msg_journal_channel_cutover_tests).
-include_lib("eunit/include/eunit.hrl").

prepare_and_retry_test_() ->
    Key = <<"channel-feed-owner:11">>,
    Status = <<"channel-feed-status:11">>,
    Audience = <<"channel-feed-audience:11">>,
    Info = <<"channel-feed-publication-info:11">>,
    pure_mock_fixture:isolated(fun() ->
        pure_mock_fixture:with_mocks(
            [
                {channel_repo, [
                    {lock_feed_parent_tx, 2, fun(tx, 11) -> {ok, []} end},
                    {feed_owner_tx, 3, fun(tx, 11, _) ->
                        {ok, [#{<<"journal_feed_owned">> => get(channel_owned) =:= true}]}
                    end},
                    {feed_status_tx, 2, fun(tx, 11) ->
                        {ok, [
                            #{
                                <<"status">> => 1,
                                <<"scope">> => <<"personal">>,
                                <<"visibility">> => 0,
                                <<"access_type">> => 0
                            }
                        ]}
                    end},
                    {find_by_id_tx, 3, fun(tx, 11, _) ->
                        #{<<"name">> => <<"fixture">>, <<"creator_uid">> => 3}
                    end},
                    {mark_feed_owned_tx, 2, fun(tx, 11) ->
                        ?assertEqual(pending, get(ownership_fence)),
                        ?assertEqual(true, get(baseline_prepared)),
                        put(channel_owned, true),
                        {ok, 1}
                    end}
                ]},
                {channel_admin_revision, [
                    {prepare_posting_baseline_tx, 2, fun(tx, 11) ->
                        ?assertEqual(pending, get(ownership_fence)),
                        put(baseline_prepared, true),
                        ok
                    end}
                ]},
                {msg_journal_workspace_member_revision, [
                    {prepare_channel_baseline_tx, 2, fun(tx, 11) -> ok end}
                ]},
                {elib_pg, [
                    {after_commit, 3, fun(tx, {journal_revision_guard, K}, Work) when K =:= Key ->
                        put(retry_after_commit, Work),
                        ok
                    end}
                ]},
                {journal_revision_guard, [
                    {reconcile, 2, fun(K, Snapshot) when K =:= Key ->
                        ?assertEqual({ok, <<"owned">>}, Snapshot(tx)),
                        put(resolution, ready),
                        ok
                    end},
                    {prepare_tx, 3, fun
                        (tx, K, Snapshot) when K =:= Key ->
                            ?assertEqual({ok, <<"unowned">>}, Snapshot(tx)),
                            put(ownership_fence, pending),
                            7;
                        (tx, K, Snapshot) when K =:= Status ->
                            ?assertEqual({ok, <<"active:personal:public">>}, Snapshot(tx)),
                            8;
                        (tx, K, Snapshot) when K =:= Info ->
                            ?assertEqual({ok, <<3:64, "fixture">>}, Snapshot(tx)),
                            10
                    end},
                    {prepare_tx, 4, fun(tx, K, _, After) when
                        K =:= Audience, is_function(After, 0)
                    ->
                        9
                    end},
                    {read, 2, fun(K, Snapshot) when K =:= Key ->
                        case get(resolution) of
                            pending ->
                                {error, revision_guard_pending};
                            ready ->
                                {ok, Value} = Snapshot(tx),
                                {resolved, 7, Value}
                        end
                    end}
                ]}
            ],
            fun() ->
                ok = msg_journal_channel_cutover:prepare_tx(tx, 11),
                ok = msg_journal_channel_cutover:prepare_tx(tx, 11),
                put(resolution, pending),
                ?assertEqual(
                    {error, revision_guard_pending},
                    msg_journal_channel_cutover:ownership_precondition(11)
                ),
                Recovery = get(retry_after_commit),
                ok = Recovery(),
                ?assertEqual(
                    {ok, {Key, 7, <<"owned">>}},
                    msg_journal_channel_cutover:ownership_precondition(11)
                ),
                ?assertEqual(5, meck:num_calls(journal_revision_guard, prepare_tx, 3)),
                ?assertEqual(2, meck:num_calls(journal_revision_guard, prepare_tx, 4)),
                ?assertEqual(1, meck:num_calls(channel_repo, mark_feed_owned_tx, 2))
            end
        )
    end).

workspace_status_prepares_every_owned_channel_test_() ->
    pure_mock_fixture:isolated(fun() ->
        pure_mock_fixture:with_mocks(
            [
                {channel_repo, [
                    {workspace_owned_feeds_tx, 2, fun(tx, 51) ->
                        {ok, [#{<<"id">> => 11}, #{<<"id">> => 12}]}
                    end},
                    {set_workspace_feed_status_context_tx, 2, fun(tx, 51) ->
                        ?assertEqual(
                            [<<"channel-feed-status:12">>, <<"channel-feed-status:11">>],
                            get(prepared)
                        ),
                        ok
                    end}
                ]},
                {journal_revision_guard, [
                    {prepare_tx, 3, fun(tx, Key, _) ->
                        put(prepared, [Key | get(prepared)]),
                        7
                    end}
                ]}
            ],
            fun() ->
                put(prepared, []),
                ?assertEqual(ok, msg_journal_channel_cutover:prepare_workspace_status_tx(tx, 51))
            end
        )
    end).

audience_rejects_previous_activation_generation_test_() ->
    First = #{<<"user_id">> => 17, <<"activation_version">> => 4, <<"valid_until_ms">> => 12345},
    Second = #{<<"user_id">> => 29, <<"activation_version">> => 1, <<"valid_until_ms">> => null},
    Key = <<"channel-feed-audience:11">>,
    pure_mock_fixture:isolated(fun() ->
        pure_mock_fixture:with_mocks(
            [
                {channel_subscription_repo, [
                    {active_generations_tx, 2, fun(tx, 11) ->
                        {ok, [First, Second]}
                    end}
                ]},
                {journal_revision_guard, [
                    {read, 2, fun(K, Snapshot) when K =:= Key ->
                        {ok, Digest} = Snapshot(tx),
                        {resolved, 9, Digest}
                    end}
                ]}
            ],
            fun() ->
                ?assertMatch(
                    {ok, {Key, 9, _}},
                    msg_journal_channel_cutover:audience_precondition(11, [Second, First])
                ),
                ?assertEqual(
                    {error, channel_feed_audience_changed},
                    msg_journal_channel_cutover:audience_precondition(11, [
                        First#{<<"activation_version">> := 3}, Second
                    ])
                ),
                ?assertEqual(
                    {error, channel_feed_audience_changed},
                    msg_journal_channel_cutover:audience_precondition(11, [
                        First#{<<"valid_until_ms">> := 23456}, Second
                    ])
                ),
                ?assertEqual(
                    {error, invalid_channel_feed_audience},
                    msg_journal_channel_cutover:audience_precondition(11, [First, First])
                )
            end
        )
    end).

audience_mutation_prepares_only_once_per_transaction_test_() ->
    Key = <<"channel-feed-audience:11">>,
    pure_mock_fixture:isolated(fun() ->
        Tenant = <<"audience-mutation">>,
        application:set_env(imboy, journal_lease_tenant, {dedicated, Tenant}),
        Rows = [
            #{<<"user_id">> => 42, <<"activation_version">> => 9, <<"valid_until_ms">> => null}
        ],
        Digest = crypto:hash(
            sha256, term_to_binary([{42, 9, null}], [deterministic, {minor_version, 2}])
        ),
        pure_mock_fixture:with_mocks(
            [
                {channel_repo, [
                    {feed_owner_tx, 3, fun(tx, 11, lock) ->
                        {ok, [#{<<"journal_feed_owned">> => true}]}
                    end}
                ]},
                {channel_subscription_repo, [
                    {audience_context_present_tx, 2, fun(tx, 11) ->
                        {ok, get(audience_prepared) =:= true}
                    end},
                    {set_audience_context_tx, 2, fun(tx, 11) ->
                        put(audience_prepared, true),
                        ok
                    end}
                ]},
                {journal_revision_guard, [
                    {prepare_tx, 4, fun(tx, K, _, After) when K =:= Key ->
                        put(audience_after_resolve, After),
                        7
                    end},
                    {read, 2, fun
                        (<<"channel-feed-owner:11">>, _) -> {resolved, 1, <<"owned">>};
                        (K, _) when K =:= Key -> {resolved, 7, Digest}
                    end}
                ]},
                {imboy_cache, [{get, 1, {ok, Rows}}]},
                {imboy_journal, [
                    {channel_audience, 3, fun(T, {put, 11, 7, Current}, _) when
                        T =:= Tenant, Current =:= Rows
                    ->
                        {ok, ok, leader}
                    end}
                ]}
            ],
            fun() ->
                ok = msg_journal_channel_cutover:prepare_audience_change_tx(tx, 11),
                ok = msg_journal_channel_cutover:prepare_audience_change_tx(tx, 11),
                ?assertEqual(0, meck:num_calls(imboy_journal, channel_audience, 3)),
                AfterResolve = erase(audience_after_resolve),
                ok = AfterResolve(),
                ?assertEqual(1, meck:num_calls(imboy_journal, channel_audience, 3)),
                ?assertEqual(1, meck:num_calls(journal_revision_guard, prepare_tx, 4))
            end
        )
    end).

audience_cache_revalidated_before_use_test_() ->
    Cache = {local_cache, journal_channel_audience, 11},
    Key = <<"channel-feed-audience:11">>,
    Current = #{<<"user_id">> => 42, <<"activation_version">> => 8, <<"valid_until_ms">> => null},
    Old = Current#{<<"activation_version">> := 7},
    pure_mock_fixture:isolated(fun() ->
        pure_mock_fixture:with_mocks(
            [
                {imboy_cache, [
                    {get, 1, fun(K) when K =:= Cache -> {ok, get(cached_audience)} end},
                    {set, 3, fun(K, Rows, _) when K =:= Cache ->
                        put(cached_audience, Rows),
                        ok
                    end}
                ]},
                {elib_pg, [{with_tx, 1, fun(Work) -> Work(tx) end}]},
                {channel_subscription_repo, [
                    {active_generations_tx, 2, fun(tx, 11) -> {ok, [Current]} end}
                ]},
                {journal_revision_guard, [
                    {read, 2, fun(K, _) when K =:= Key ->
                        Digest = crypto:hash(
                            sha256,
                            term_to_binary([{42, 8, null}], [deterministic, {minor_version, 2}])
                        ),
                        {resolved, 5, Digest}
                    end}
                ]}
            ],
            fun() ->
                put(cached_audience, [Old]),
                ?assertMatch(
                    {ok, {Key, 5, _}, [Current]}, msg_journal_channel_cutover:audience_for_write(11)
                ),
                ?assertMatch(
                    {ok, {Key, 5, _}, [Current]}, msg_journal_channel_cutover:audience_for_write(11)
                ),
                ?assertEqual(1, meck:num_calls(elib_pg, with_tx, 1)),
                ?assertEqual(1, meck:num_calls(imboy_cache, set, 3))
            end
        )
    end).

personal_moderation_requires_explicit_visibility_test_() ->
    Key = <<"channel-feed-status:11">>,
    pure_mock_fixture:isolated(fun() ->
        pure_mock_fixture:with_mocks(
            [
                {journal_revision_guard, [
                    {read, 2, fun(K, _) when K =:= Key ->
                        {resolved, 8, get(scope)}
                    end}
                ]}
            ],
            fun() ->
                put(scope, <<"active:personal">>),
                ?assertEqual(
                    {error, channel_moderation_scope_unavailable},
                    msg_journal_channel_cutover:personal_moderation_precondition(11)
                ),
                put(scope, <<"active:personal:public">>),
                ?assertEqual(
                    {ok, true, {Key, 8, <<"active:personal:public">>}},
                    msg_journal_channel_cutover:personal_moderation_precondition(11)
                ),
                put(scope, <<"active:personal:restricted">>),
                ?assertEqual(
                    {ok, false, {Key, 8, <<"active:personal:restricted">>}},
                    msg_journal_channel_cutover:personal_moderation_precondition(11)
                )
            end
        )
    end).

standalone_workspace_replay_requires_known_parent_scope_test_() ->
    Key = <<"channel-feed-status:11">>,
    pure_mock_fixture:isolated(fun() ->
        pure_mock_fixture:with_mocks(
            [
                {journal_revision_guard, [
                    {read, 2, fun(K, _) when K =:= Key ->
                        {resolved, 8, get(scope)}
                    end}
                ]}
            ],
            fun() ->
                put(scope, <<"active">>),
                ?assertEqual(
                    {error, channel_parent_authority_required},
                    msg_journal_channel_cutover:replay_status_precondition(11)
                ),
                ?assertEqual(
                    {error, channel_parent_authority_required},
                    msg_journal_channel_cutover:publish_moderation_precondition(11)
                ),
                put(scope, <<"active:workspace:standalone">>),
                ?assertEqual(
                    {ok, {Key, 8, <<"active:workspace:standalone">>}},
                    msg_journal_channel_cutover:replay_status_precondition(11)
                ),
                ?assertEqual(
                    {error, channel_parent_authority_required},
                    msg_journal_channel_cutover:personal_status_precondition(11)
                ),
                ?assertEqual(
                    {ok, false, {Key, 8, <<"active:workspace:standalone">>}},
                    msg_journal_channel_cutover:publish_moderation_precondition(11)
                ),
                Scope = <<"active:workspace:standalone:", 51:64/unsigned>>,
                put(scope, Scope),
                ?assertEqual(
                    {ok, {Key, 8, Scope}},
                    msg_journal_channel_cutover:mutation_status_precondition(11)
                ),
                put(scope, <<"inactive">>),
                ?assertEqual(
                    {error, channel_feed_inactive},
                    msg_journal_channel_cutover:replay_status_precondition(11)
                )
            end
        )
    end).

organization_human_publish_only_test_() ->
    Key = <<"channel-feed-status:11">>,
    OwnerKey = <<"channel-feed-owner:11">>,
    Scope = <<"active:workspace:organization:", 51:64/unsigned, 52:64/unsigned>>,
    Fence = {Key, 8, Scope},
    Parent = [
        {<<"organization-lifecycle:51">>, 2, <<"active">>},
        {<<"organization-member:51:17">>, 3, <<"member">>},
        {<<"workspace-member:52:17">>, 4, <<"member">>}
    ],
    pure_mock_fixture:isolated(fun() ->
        pure_mock_fixture:with_mocks(
            [
                {journal_revision_guard, [
                    {read, 2, fun
                        (K, _) when K =:= Key -> {resolved, 8, Scope};
                        (K, _) when K =:= OwnerKey -> {resolved, 7, <<"owned">>}
                    end}
                ]},
                {msg_journal_organization_member_revision, [
                    {workspace_preconditions, 3, fun
                        (51, 52, 17) -> {ok, Parent};
                        (51, 52, 18) -> {error, organization_membership_revoked};
                        (51, 52, 19) -> {ok, Parent}
                    end}
                ]},
                {channel_admin_revision, [
                    {posting_precondition, 2, fun
                        (11, 19) -> {error, channel_publish_forbidden};
                        (11, _) -> {ok, {<<"channel-admin">>, 1, <<"member">>}}
                    end}
                ]}
            ],
            fun() ->
                ?assertEqual(
                    {ok, false, Fence},
                    msg_journal_channel_cutover:publish_moderation_precondition(11)
                ),
                ?assertEqual(
                    {error, channel_parent_authority_required},
                    msg_journal_channel_cutover:replay_status_precondition(11)
                ),
                ?assertEqual(
                    {error, channel_parent_authority_required},
                    msg_journal_channel_cutover:mutation_status_precondition(11)
                ),
                ?assertEqual(
                    {ok, Parent},
                    msg_journal_channel_cutover:publish_parent_preconditions(Fence, 17)
                ),
                ?assertEqual(ok, msg_journal_channel_cutover:verify_publish_receipt(11, 17)),
                ?assertEqual(
                    {error, organization_membership_revoked},
                    msg_journal_channel_cutover:verify_publish_receipt(11, 18)
                ),
                ?assertEqual(
                    {error, channel_publish_forbidden},
                    msg_journal_channel_cutover:verify_publish_receipt(11, 19)
                )
            end
        )
    end).

cold_channel_audience_recovers_from_ra_without_pg_test_() ->
    pure_mock_fixture:isolated(fun() ->
        Tenant = <<"replicated-fixture">>,
        application:set_env(imboy, journal_lease_tenant, {dedicated, Tenant}),
        Rows = [
            #{<<"user_id">> => 42, <<"activation_version">> => 8, <<"valid_until_ms">> => null}
        ],
        Fence = {<<"channel-feed-audience:11">>, 7, <<0:256>>},
        Cache = {local_cache, journal_channel_audience, 11},
        pure_mock_fixture:with_mocks(
            [
                {imboy_cache, [
                    {get, 1, undefined},
                    {set, 3, fun(K, R, _) when K =:= Cache, R =:= Rows -> ok end}
                ]},
                {elib_pg, [{with_tx, 1, fun(_) -> error(unexpected_pg) end}]},
                {imboy_journal, [
                    {channel_audience, 3, fun(T, {read, 11}, _) when T =:= Tenant ->
                        {ok, {ok, Fence, Rows}, leader}
                    end}
                ]}
            ],
            fun() ->
                ?assertEqual({ok, Fence, Rows}, msg_journal_channel_cutover:audience_for_write(11)),
                ?assertEqual(0, meck:num_calls(elib_pg, with_tx, 1))
            end
        )
    end).
