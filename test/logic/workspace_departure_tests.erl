-module(workspace_departure_tests).
-include_lib("eunit/include/eunit.hrl").
-include("eunit_setup.hrl").

member_removed_observes_cache_failures_test_() ->
    pure_mock_fixture:isolated(fun() ->
        Leaves = [{leave, 7, 10}, {leave, 7, 11}],
        Event = {publish, [{member_removed, 10, 7}, {member_removed, 11, 7}]},
        Sub21 = {invalidate, {channel_subs, 21}},
        Ch21 = {invalidate, {channel, 21}},
        Sub22 = {invalidate, {channel_subs, 22}},
        Ch22 = {invalidate, {channel, 22}},
        Cases = [
            {[], Leaves ++ [Sub21, Ch21, Sub22, Ch22, Event]},
            {
                [{channel_subs, 21}, {channel, 22}],
                Leaves ++
                    [
                        Sub21,
                        {warn, channel_subs},
                        Ch21,
                        Sub22,
                        Ch22,
                        {warn, channel},
                        Event
                    ]
            }
        ],
        lists:foreach(
            fun({Unavailable, Expected}) ->
                check_member_removed_cache_observation(Unavailable, Expected)
            end,
            Cases
        )
    end).

check_member_removed_cache_observation(Unavailable, Expected) ->
    TraceKey = {?MODULE, member_removed_cache_trace},
    put(TraceKey, []),
    Record = fun(Event) -> put(TraceKey, [Event | get(TraceKey)]) end,
    Result = #{
        user_id => 7,
        affected_groups => [#{group_id => 10}, #{group_id => 11}],
        affected_channels => [#{channel_id => 21}, #{channel_id => 22}]
    },
    try
        pure_mock_fixture:with_mocks(
            [
                {group_ds, [
                    {leave, 2, fun(Uid, Gid) ->
                        Record({leave, Uid, Gid}),
                        ok
                    end}
                ]},
                {imboy_cache, [
                    {invalidate, 1, fun(Key) ->
                        Record({invalidate, Key}),
                        case lists:member(Key, Unavailable) of
                            true -> {error, sync_unavailable};
                            false -> ok
                        end
                    end}
                ]},
                {imboy_domain_event, [
                    {publish, 1, fun(Events) ->
                        Record({publish, Events}),
                        ok
                    end}
                ]},
                {elib_log, [
                    {internal_log, 4, fun(
                        warning,
                        {workspace_removed_channel_cache_invalidation_unavailable, Namespace},
                        workspace_ds,
                        _Line
                    ) ->
                        Record({warn, Namespace}),
                        ok
                    end}
                ]}
            ],
            fun() ->
                ?assertEqual(ok, workspace_ds:member_removed(Result)),
                ?assertEqual(Expected, lists:reverse(get(TraceKey)))
            end
        )
    after
        erase(TraceKey)
    end.

channel_removal_test_() ->
    [
        removal_case(success),
        removal_case(channel_error),
        removal_case(parent_error),
        removal_case(notice_error),
        removal_case(channel_owner),
        removal_case(pending_intent),
        removal_case(pending_lookup_error)
    ].

removal_case(Mode) ->
    ?WITH_MECKS(
        [
            {workspace_journal_departure_repo, [
                {reserve_tx, 4, fun(_, _, _, _) -> {ok, no_journal_groups} end}
            ]},
            {workspace_ds, [
                {find_by_id, 1, fun(_) -> #{<<"owner_id">> => 1} end},
                {find_by_id, 2, fun(_, _) -> #{<<"status">> => <<"active">>} end}
            ]},
            {workspace_member_repo, [
                {find, 3, fun(_, _, _) ->
                    #{<<"role">> => <<"owner">>, <<"status">> => <<"active">>}
                end},
                {owned_projects_of_user, 3, fun(_, _, _) -> {ok, []} end},
                {unfinished_tasks_of_user, 3, fun(_, _, _) -> {ok, []} end},
                {owned_groups_of_user, 3, fun(_, _, _) -> {ok, []} end},
                {list_active_workspace_groups_of_user, 3, fun(_, _, _) -> {ok, []} end},
                {lock_departure_channel_roles_tx, 3, fun(_, _, _) ->
                    {ok, [#{<<"channel_id">> => 20}]}
                end},
                {remove_channels_tx, 3, fun(conn, 10, 2) -> remove_channels(Mode) end},
                {remove_tx, 3, fun(conn, 10, 2) ->
                    true = get(revocation_staged),
                    put(parent_removed, true),
                    case Mode of
                        parent_error -> {error, disconnected};
                        _ -> ok
                    end
                end}
            ]},
            {channel_admin_revision, [{prepare_tx, 3, fun(conn, 20, 2) -> 91 end}]},
            {channel_admin_ds, [
                {stage_removal_tx, 4, fun(conn, 20, 2, 91) ->
                    case Mode of
                        notice_error ->
                            throw({abort_tx, journal_staging_unavailable});
                        _ ->
                            put(revocation_staged, true),
                            ok
                    end
                end}
            ]},
            {elib_pg, [
                {with_tx, 1, fun(F) ->
                    try
                        F(conn)
                    catch
                        throw:{abort_tx, Reason} -> {error, Reason};
                        Class:Reason -> {error, {Class, Reason}}
                    end
                end},
                %% workspace_journal_lifecycle:change/3 locks the workspace row
                %% before the removal; no cut-over group belongs to it.
                {query, 3, fun
                    (conn, <<"SELECT status FROM public.workspace WHERE id=$1 FOR UPDATE">>, _) ->
                        {ok, [#{<<"status">> => <<"active">>}]};
                    (conn, <<"SELECT EXISTS(SELECT 1 FROM public.enterprise_group_system_mutation_intent",
        " i WHERE i.settled_at IS NULL AND workspace_id=$1 AND EXISTS (",
        "SELECT 1 FROM public.enterprise_group_system_mutation_target t ",
        "WHERE t.operation_id=i.operation_id AND t.user_id=$2)) AS pending">>, [10, 2]) ->
                        put(pending_scope, {10, 2}),
                        case Mode of
                            pending_intent -> {ok, [#{<<"pending">> => true}]};
                            pending_lookup_error -> {error, unavailable};
                            _ -> {ok, [#{<<"pending">> => false}]}
                        end;
                    (conn, _Sql, _Params) ->
                        {ok, []}
                end}
            ]},
            {imboy_cache, [
                {invalidate, 1, fun(Key) ->
                    put(flushed, [
                        Key
                        | case get(flushed) of
                            undefined -> [];
                            X -> X
                        end
                    ]),
                    ok
                end}
            ]},
            {imboy_domain_event, [
                {publish, 1, fun(_) ->
                    put(published, true),
                    ok
                end}
            ]}
        ],
        fun() -> verify_removal(Mode) end
    ).

remove_channels(channel_error) ->
    {error, disconnected};
remove_channels(channel_owner) ->
    throw({abort_tx, {membership_conflict, #{owned_channels => [#{<<"id">> => 20}]}}});
remove_channels(_) ->
    put(channels_removed, true),
    {ok, [
        #{<<"channel_id">> => 20, <<"admin_removed">> => true},
        #{<<"channel_id">> => 21, <<"admin_removed">> => false}
    ]}.

verify_removal(success) ->
    ?assertMatch(
        {ok, #{affected_channels := [#{channel_id := 20}, #{channel_id := 21}]}},
        workspace_logic:remove_member(1, 10, 2)
    ),
    ?assertEqual(true, erase(channels_removed)),
    ?assertEqual(true, erase(revocation_staged)),
    ?assertEqual(true, erase(parent_removed)),
    ?assertEqual(
        lists:sort([{channel_subs, 20}, {channel, 20}, {channel_subs, 21}, {channel, 21}]),
        lists:sort(erase(flushed))
    ),
    ?assertEqual(true, erase(published)),
    ?assertEqual({10, 2}, erase(pending_scope));
verify_removal(Mode) ->
    Code =
        case Mode of
            channel_owner -> 409;
            _ -> 500
        end,
    ?assertMatch({error, {Code, _}}, workspace_logic:remove_member(1, 10, 2)),
    ?assertEqual(undefined, erase(flushed)),
    ?assertEqual(undefined, erase(published)),
    ExpectedParent =
        case Mode of
            parent_error -> true;
            _ -> undefined
        end,
    ?assertEqual(ExpectedParent, erase(parent_removed)),
    ?assertEqual({10, 2}, erase(pending_scope)),
    case Mode of
        Pending when Pending =:= pending_intent; Pending =:= pending_lookup_error ->
            ?assertEqual(undefined, erase(channels_removed)),
            ?assertEqual(undefined, erase(revocation_staged)),
            ?assertEqual(0, meck:num_calls(workspace_member_repo, remove_channels_tx, '_'));
        _ -> ok
    end.
