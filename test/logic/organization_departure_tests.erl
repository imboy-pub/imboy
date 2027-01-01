-module(organization_departure_tests).
-include_lib("eunit/include/eunit.hrl").
-include("eunit_setup.hrl").

departure_test_() ->
    [
        departure_case(Mode)
     || Mode <- [
            member,
            admin,
            suspended,
            archived,
            owner,
            workspace_owner,
            group_owner,
            resource_error,
            parent_error,
            admin_removal,
            non_member,
            talk_record_owner,
            responsibility_error,
            projection_error,
            pending_intent,
            pending_lookup_error
        ]
    ].

departure_case(Mode) ->
    ?WITH_MECKS(mocks(Mode), fun() -> verify(Mode) end).

mocks(Mode) ->
    [
        {elib_pg, [
            {with_tx, 1, fun(F) ->
                put(committed, false),
                try F(conn) of
                    R ->
                        put(committed, true),
                        R
                catch
                    throw:{abort_tx, Reason} -> {error, Reason}
                end
            end},
            {execute, 3, fun(conn, _, _) -> {ok, 1} end},
            {query, 3, fun(conn, Sql, Args) -> departure_query(Mode, Sql, Args) end}
        ]},
        {msg_journal_organization_member_revision, [
            {prepare_change_tx, 3, fun(conn, 10, 2) -> ok end}
        ]},
        {organization_member_repo, [
            {find_organization_for_no_key_update_tx, 3, fun(conn, 10, _) ->
                Status =
                    case Mode of
                        archived -> <<"archived">>;
                        _ -> <<"active">>
                    end,
                {ok, #{<<"status">> => Status, <<"owner_id">> => 1}}
            end},
            {find_active_for_share_tx, 4, fun(conn, 10, 1, _) ->
                {ok, #{<<"role">> => <<"owner">>}}
            end},
            {find_for_update_tx, 4, fun(conn, 10, 2, _) -> member(Mode) end},
            {remove_tx, 3, fun(conn, 10, 2) ->
                ?assertEqual([21, 20], get(workspace_writes)),
                case Mode of
                    parent_error -> {error, unavailable};
                    _ -> ok
                end
            end}
        ]},
        {workspace_member_repo, [
            {lock_channel_membership_scope_tx, 2, fun(conn, WsId) when WsId =:= 20; WsId =:= 21 ->
                {ok, false}
            end},
            {lock_organization_memberships_tx, 3, fun(conn, 10, 2) ->
                Owner =
                    case Mode of
                        workspace_owner -> 2;
                        _ -> 1
                    end,
                {ok, [
                    #{<<"workspace_id">> => 20, <<"owner_id">> => Owner},
                    #{<<"workspace_id">> => 21, <<"owner_id">> => 1}
                ]}
            end},
            {owned_projects_of_user, 3, fun(conn, _, 2) -> {ok, []} end},
            {unfinished_tasks_of_user, 3, fun(conn, _, 2) -> {ok, []} end},
            {owned_groups_of_user, 3, fun(conn, _, 2) ->
                case Mode of
                    group_owner -> {ok, [#{<<"id">> => 30}]};
                    _ -> {ok, []}
                end
            end},
            {list_active_workspace_groups_of_user, 3, fun(conn, _, 2) -> {ok, []} end},
            {lock_departure_channel_roles_tx, 3, fun(_, _, _) -> {ok, []} end},
            {remove_channels_tx, 3, fun(conn, WsId, 2) ->
                case {Mode, WsId} of
                    {resource_error, 21} -> {error, unavailable};
                    _ -> {ok, []}
                end
            end},
            {remove_tx, 3, fun(conn, WsId, 2) ->
                put(workspace_writes, [
                    WsId
                    | case get(workspace_writes) of
                        undefined -> [];
                        X -> X
                    end
                ]),
                ok
            end}
        ]},
        {workspace_ds, [
            {member_removed, 1, fun(#{workspace_id := WsId}) ->
                ?assertEqual(true, get(committed)),
                put(notified, [
                    WsId
                    | case get(notified) of
                        undefined -> [];
                        X -> X
                    end
                ]),
                ok
            end}
        ]}
    ].

%% Exact durable system-member intent guard; this is a real repository query.
departure_query(
    Mode,
    <<"SELECT EXISTS(SELECT 1 FROM public.enterprise_group_system_mutation_intent",
        " i WHERE i.settled_at IS NULL AND workspace_id=$1 AND EXISTS (",
        "SELECT 1 FROM public.enterprise_group_system_mutation_target t ",
        "WHERE t.operation_id=i.operation_id AND t.user_id=$2)) AS pending">>,
    [Workspace, 2]
) when Workspace =:= 20; Workspace =:= 21 ->
    put(pending_scope, {Workspace, 2}),
    case Mode of
        pending_intent -> {ok, [#{<<"pending">> => true}]};
        pending_lookup_error -> {error, unavailable};
        _ -> {ok, [#{<<"pending">> => false}]}
    end;
departure_query(
    _,
    <<"SELECT c.id FROM public.channel c JOIN public.channel_subscription ", _/binary>>,
    [Workspace, 2]
) when Workspace =:= 20; Workspace =:= 21 ->
    {ok, []};
departure_query(_, Sql, [Id, 10, _, _, _, _, _, _, _]) ->
    ?assertEqual(enterprise_audit_event_repo:insert_sql(), Sql),
    {ok, [#{<<"id">> => Id}]};
departure_query(_, <<"SAVEPOINT orgdm_audit">>, []) ->
    {ok, []};
departure_query(_, <<"RELEASE SAVEPOINT orgdm_audit">>, []) ->
    {ok, []};
%% Existing member tenure, no pending departure and no cutover groups.
departure_query(
    Mode, <<"SELECT COALESCE(joined_at,created_at)::text AS joined_at,", _/binary>>, [10, 2]
) ->
    {ok, #{<<"status">> := Status}} = member(Mode),
    {ok, [#{<<"joined_at">> => <<"2026-01-01T00:00:00+00:00">>, <<"status">> => Status}]};
departure_query(
    _,
    <<"SELECT operation_token,targets::text AS targets,completed ", _/binary>>,
    [10, 2, <<"2026-01-01T00:00:00+00:00">>]
) ->
    {ok, []};
departure_query(_, <<"SELECT gm.group_id,c.cutover_epoch,", _/binary>>, [10, 2]) ->
    {ok, []};
departure_query(Mode, Sql, [2, 10]) ->
    case iolist_to_binary(Sql) of
        <<"SELECT id FROM talk_record", _/binary>> ->
            put(responsibility_checks, 1),
            case Mode of
                talk_record_owner -> {ok, [#{<<"id">> => 90001}]};
                responsibility_error -> {error, responsibility_unavailable};
                _ -> {ok, []}
            end;
        <<"UPDATE talk_record", _/binary>> ->
            put(custody_projections, 1),
            case Mode of
                projection_error -> {error, custody_projection_unavailable};
                _ -> {ok, []}
            end
    end.

member(non_member) ->
    {error, not_found};
member(Mode) ->
    Role =
        case Mode of
            owner -> <<"owner">>;
            admin -> <<"admin">>;
            _ -> <<"member">>
        end,
    Status =
        case Mode of
            suspended -> <<"suspended">>;
            _ -> <<"active">>
        end,
    {ok, #{<<"role">> => Role, <<"status">> => Status}}.

verify(Mode) ->
    Result =
        case Mode of
            admin_removal -> organization_member_logic:remove(1, 10, 2);
            _ -> organization_member_logic:leave(2, 10)
        end,
    case Mode of
        owner ->
            blocked(Result, 409);
        workspace_owner ->
            blocked(Result, 409);
        group_owner ->
            blocked(Result, 409);
        resource_error ->
            blocked(Result, 500);
        parent_error ->
            blocked(Result, 500);
        non_member ->
            blocked(Result, 403);
        talk_record_owner ->
            blocked(Result, 409);
        responsibility_error ->
            blocked(Result, 500);
        projection_error ->
            blocked(Result, 500);
        Pending when Pending =:= pending_intent; Pending =:= pending_lookup_error ->
            blocked(Result, 500),
            ?assertEqual({20, 2}, get(pending_scope)),
            ?assertEqual(undefined, get(workspace_writes)),
            ?assertEqual(0, meck:num_calls(workspace_member_repo, remove_channels_tx, '_')),
            ?assertEqual(0, meck:num_calls(organization_member_repo, remove_tx, '_'));
        _ ->
            ?assertMatch({ok, #{status := <<"removed">>, affected_workspaces := [_, _]}}, Result),
            ?assertEqual([21, 20], erase(notified)),
            ?assertEqual(true, erase(committed))
    end,
    ExpectedChecks =
        case Mode of
            owner -> 0;
            non_member -> 0;
            admin_removal -> 0;
            _ -> 1
        end,
    ExpectedProjections =
        case Mode of
            member -> 1;
            admin -> 1;
            suspended -> 1;
            archived -> 1;
            admin_removal -> 1;
            projection_error -> 1;
            _ -> 0
        end,
    ?assertEqual(ExpectedChecks, counter(responsibility_checks)),
    ?assertEqual(ExpectedProjections, counter(custody_projections)),
    ?assertEqual(
        ExpectedChecks + ExpectedProjections,
        meck:num_calls(elib_pg, query, [conn, '_', [2, 10]])
    ),
    erase(pending_scope).

counter(Key) ->
    case erase(Key) of
        undefined -> 0;
        N -> N
    end.

blocked(Result, Code) ->
    ?assertMatch({error, {Code, _}}, Result),
    ?assertEqual(false, erase(committed)),
    ?assertEqual(undefined, erase(notified)).
