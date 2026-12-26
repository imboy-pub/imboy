-module(workspace_journal_lifecycle).
-moduledoc "Keep workspace lifecycle changes and child-group Ra authority ordered.".

-export([
    change/3,
    change_organization/4,
    change_organization_member/5,
    change_channel/4,
    recover_abandoned_page/2
]).

-define(ABANDONED_AGE_SECONDS, 60).

change(Workspace, Action, Mutate) when Action =:= archive; Action =:= restore ->
    try change(Workspace, Action, atom_to_binary(Action), Mutate) of
        {error, _} = Error ->
            _ = cs_pg_journal_workspace:reconcile_after_failure(Workspace),
            Error;
        {rollback, _} = Rollback ->
            _ = cs_pg_journal_workspace:reconcile_after_failure(Workspace),
            Rollback;
        Result ->
            Result
    catch
        Class:Reason:Stack ->
            _ = cs_pg_journal_workspace:reconcile_after_failure(Workspace),
            erlang:raise(Class, Reason, Stack)
    end;
change(Workspace, {members, Key}, Mutate) ->
    <<Fingerprint:16/binary, _/binary>> = crypto:hash(sha256, term_to_binary(Key, [deterministic])),
    change(Workspace, members, <<"members:", (binary:encode_hex(Fingerprint))/binary>>, Mutate).

change_organization(Org, Key, Preflight, Mutate) ->
    change_organization_member(Org, 0, Key, Preflight, fun(Conn) ->
        ok = msg_journal_organization_lifecycle_revision:prepare_change_tx(Conn, Org),
        Mutate(Conn)
    end).

change_organization_member(Org, Target, Key, Preflight, Mutate) ->
    <<Fingerprint:8/binary, _/binary>> = crypto:hash(sha256, term_to_binary(Key, [deterministic])),
    Name =
        <<"org:", (integer_to_binary(Org))/binary, ":", (integer_to_binary(Target))/binary, ":",
            (binary:encode_hex(Fingerprint))/binary>>,
    change({organization, Org, Target}, {organization, Preflight}, Name, Mutate).

change_channel(Channel, Key, Preflight, Mutate) ->
    <<Fingerprint:8/binary, _/binary>> = crypto:hash(sha256, term_to_binary(Key, [deterministic])),
    Name =
        <<"channel:", (integer_to_binary(Channel))/binary, ":",
            (binary:encode_hex(Fingerprint))/binary>>,
    change({channel, Channel}, {channel, Preflight}, Name, Mutate).

change(Workspace, Action, Name, Mutate) ->
    Timeout = msg_journal_projector:timeout_ms(),
    case
        lifecycle_tx(Action, fun(Conn) ->
            prepare(Conn, Workspace, Action, Name, Mutate, Timeout)
        end)
    of
        {workspace_journal_lifecycle, Tenant, Token, Scope} ->
            Deadline = erlang:monotonic_time(millisecond) + Timeout,
            case hold(Scope, Tenant, Token, Deadline, []) of
                {ok, Held} ->
                    finish(Workspace, Scope, Held, Token, Action, Mutate);
                {error, _} ->
                    {error, workspace_journal_lifecycle_pending}
            end;
        Result ->
            Result
    end.

prepare(Conn, Workspace, Action, Name, Mutate, Timeout) ->
    case lock_workspace(Conn, Workspace, Action) of
        ok ->
            case scope(Conn, Workspace) of
                {ok, []} -> Mutate(Conn);
                {ok, Rows} -> reserve(Conn, Rows, Name, Timeout);
                {error, Reason} -> abort(Reason)
            end;
        {ok, unchanged} ->
            Mutate(Conn);
        {error, Reason} ->
            abort(Reason)
    end.

lock_workspace(Conn, {organization, Org, _}, {organization, {source_first, Preflight}}) ->
    ok = require_ok(Preflight(Conn)),
    lock_parent_row(Conn, {organization, Org, 0});
lock_workspace(Conn, {organization, Org, _}, {organization, Preflight}) ->
    case lock_parent_row(Conn, {organization, Org, 0}) of
        ok -> Preflight(Conn);
        {error, organization_not_found} -> Preflight(Conn);
        {error, _} = Error -> Error
    end;
lock_workspace(Conn, {channel, _} = Channel, {channel, {source_first, Preflight}}) ->
    ok = require_ok(Preflight(Conn)),
    lock_parent_row(Conn, Channel);
lock_workspace(Conn, {channel, _} = Channel, {channel, Preflight}) ->
    case lock_parent_row(Conn, Channel) of
        ok -> Preflight(Conn);
        {error, _} = Error -> Error
    end;
lock_workspace(Conn, Workspace, Action) ->
    case
        elib_pg:query(Conn, <<"SELECT status FROM public.workspace WHERE id=$1 FOR UPDATE">>, [
            Workspace
        ])
    of
        {ok, [#{<<"status">> := <<"active">>}]} when Action =:= archive -> ok;
        {ok, [#{<<"status">> := <<"archived">>}]} when Action =:= restore -> ok;
        {ok, [_]} when Action =:= members ->
            workspace_guard:ensure_writable_tx(Conn, {workspace, Workspace});
        {ok, []} when Action =:= members -> {error, workspace_not_found};
        {ok, _} when Action =:= archive -> {error, already_archived};
        {ok, _} when Action =:= restore -> {error, not_archived};
        {error, _} = Error ->
            Error
    end.

scope(Conn, {organization, Org, 0}) ->
    scope_query(
        Conn,
        <<"JOIN public.workspace w ON w.id=g.workspace_id ",
            "WHERE w.organization_id=$1 AND g.scope='workspace'">>,
        [Org]
    );
scope(Conn, {organization, Org, Target}) ->
    scope_query(
        Conn,
        <<"JOIN public.workspace w ON w.id=g.workspace_id WHERE w.organization_id=$1 AND g.scope='workspace' ",
            "AND EXISTS (SELECT 1 FROM public.group_member gm WHERE gm.group_id=g.id AND gm.user_id=$2 AND gm.status=1)">>,
        [Org, Target]
    );
scope(Conn, {channel, Channel}) ->
    scope_query(
        Conn, <<"JOIN public.channel cch ON cch.discussion_group_id=g.id WHERE cch.id=$1">>, [
            Channel
        ]
    );
scope(Conn, Workspace) ->
    scope_query(Conn, <<"WHERE g.workspace_id=$1 AND g.scope='workspace'">>, [Workspace]).

scope_query(Conn, Filter, Params) ->
    Sql =
        <<"SELECT g.id AS group_id,c.cutover_epoch,i.state,i.token,i.tenant ",
            "FROM public.\"group\" g JOIN public.msg_journal_c2g_cutover c ON c.group_id=g.id ",
            "JOIN LATERAL (SELECT state,token,tenant FROM public.msg_journal_c2g_parent_authority_intent ",
            "WHERE group_id=g.id AND cutover_epoch=c.cutover_epoch ORDER BY revision DESC LIMIT 1) i ON true ",
            Filter/binary, " ORDER BY g.id">>,
    elib_pg:query(Conn, Sql, Params).

reserve(Conn, Rows, Name, Timeout) ->
    case msg_journal_route_group_read:supports_read_only_group_parent(Timeout) of
        {ok, ok, _} ->
            Tenant = lists:usort([maps:get(<<"tenant">>, Row) || Row <- Rows]),
            reserve_for_tenant(Conn, Tenant, Rows, Name);
        _ ->
            abort(workspace_journal_lifecycle_pending)
    end.

reserve_for_tenant(Conn, [Tenant], Rows, Name) ->
    Prefix = <<"workspace-lifecycle:", Name/binary, ":">>,
    Pending = lists:usort([
        maps:get(<<"token">>, Row)
     || Row <- Rows,
        maps:get(<<"state">>, Row) =/= <<"published">>
    ]),
    Token = choose_token(Prefix, Pending),
    Coords = coordinates(Rows),
    lists:foreach(
        fun({Group, Epoch}) ->
            case group_parent_authority_intent_repo:reserve_tx(Conn, Tenant, Group, Epoch, Token) of
                {ok, _, State} when State =:= <<"reserved">>; State =:= <<"held">> -> ok;
                _ -> abort(workspace_journal_lifecycle_pending)
            end
        end,
        Coords
    ),
    {workspace_journal_lifecycle, Tenant, Token, Coords};
reserve_for_tenant(_, _, _, _) ->
    abort(workspace_journal_lifecycle_pending).

choose_token(Prefix, []) ->
    <<Prefix/binary, (binary:encode_hex(crypto:strong_rand_bytes(16)))/binary>>;
choose_token(Prefix, [Token]) ->
    Size = byte_size(Prefix),
    case Token of
        <<Prefix:Size/binary, _/binary>> -> Token;
        _ -> abort(workspace_journal_lifecycle_pending)
    end;
choose_token(_, _) ->
    abort(workspace_journal_lifecycle_pending).

coordinates(Rows) ->
    [{Group, Epoch} || #{<<"group_id">> := Group, <<"cutover_epoch">> := Epoch} <- Rows].

hold([], _, _, _, Held) ->
    {ok, lists:reverse(Held)};
hold([{Group, Epoch} | Rest], Tenant, Token, Deadline, Held) ->
    case Deadline - erlang:monotonic_time(millisecond) of
        Time when Time > 0 ->
            case group_parent_authority_logic:hold(Tenant, Group, Epoch, Token, Time) of
                {ok, held, Revision} ->
                    hold(Rest, Tenant, Token, Deadline, [{Group, Epoch, Revision} | Held]);
                _ ->
                    {error, workspace_journal_lifecycle_pending}
            end;
        _ ->
            {error, timeout}
    end.

finish(Workspace, Scope, Held, Token, Action, Mutate) ->
    Result = lifecycle_tx(Action, fun(Conn) ->
        ok = before_finish(Conn, Action),
        ok = require_ok(lock_parent_row(Conn, Workspace)),
        {ok, Rows} = scope(Conn, Workspace),
        lists:foreach(
            fun({Group, Epoch, Revision}) ->
                ok = require_ok(
                    group_parent_authority_intent_repo:lock_reservation_tx(
                        Conn, Group, Epoch, Revision, Token
                    )
                )
            end,
            Held
        ),
        Outcome =
            case coordinates(Rows) of
                Scope ->
                    ok = require_ok(
                        workspace_journal_departure_repo:bind_operation_tx(Conn, Token)
                    ),
                    mutate_at_savepoint(Conn, Mutate);
                _ ->
                    {error, workspace_journal_lifecycle_pending}
            end,
        lists:foreach(
            fun({Group, Epoch, Revision}) ->
                ok = require_ok(stage_parent(Workspace, Conn, Group, Epoch, Revision, Token))
            end,
            Held
        ),
        {workspace_journal_lifecycle_result, Outcome}
    end),
    case Result of
        {workspace_journal_lifecycle_result, Outcome} -> Outcome;
        Other -> Other
    end.

lifecycle_tx(Action, Work) when Action =:= archive; Action =:= restore ->
    cs_pg_journal_workspace:with_change_tx(Work);
lifecycle_tx(_, Work) ->
    elib_pg:with_tx(Work).

before_finish(Conn, {organization, {source_first, Preflight}}) -> require_ok(Preflight(Conn));
before_finish(Conn, {channel, {source_first, Preflight}}) -> require_ok(Preflight(Conn));
before_finish(_, _) -> ok.

stage_parent({channel, _}, Conn, Group, Epoch, Revision, Token) ->
    group_parent_authority_logic:stage_channel_tx(Conn, Group, Epoch, Revision, Token);
stage_parent(_, Conn, Group, Epoch, Revision, Token) ->
    group_parent_authority_logic:stage_workspace_tx(Conn, Group, Epoch, Revision, Token).

lock_parent_row(Conn, {organization, Org, _}) ->
    lock_parent_row(
        Conn,
        <<"SELECT id FROM public.organization WHERE id=$1 FOR UPDATE">>,
        Org,
        organization_not_found
    );
lock_parent_row(Conn, {channel, Channel}) ->
    lock_parent_row(
        Conn, <<"SELECT id FROM public.channel WHERE id=$1 FOR UPDATE">>, Channel, channel_not_found
    );
lock_parent_row(Conn, Workspace) ->
    lock_parent_row(
        Conn,
        <<"SELECT id FROM public.workspace WHERE id=$1 FOR UPDATE">>,
        Workspace,
        workspace_not_found
    ).

lock_parent_row(Conn, Sql, Id, Missing) ->
    case elib_pg:query(Conn, Sql, [Id]) of
        {ok, [_]} -> ok;
        {ok, []} -> {error, Missing};
        {error, _} = Error -> Error
    end.

mutate_at_savepoint(Conn, Mutate) ->
    ok = command(Conn, <<"SAVEPOINT workspace_lifecycle_change">>),
    Result =
        try
            Mutate(Conn)
        catch
            throw:{abort_tx, Reason} -> {error, Reason};
            throw:{rollback, Reason} -> {rollback, Reason}
        end,
    case Result of
        {error, _} -> ok = command(Conn, <<"ROLLBACK TO SAVEPOINT workspace_lifecycle_change">>);
        {rollback, _} -> ok = command(Conn, <<"ROLLBACK TO SAVEPOINT workspace_lifecycle_change">>);
        ok -> ok;
        noop -> ok;
        changed -> ok;
        {ok, _} -> ok;
        {ok, _, _} -> ok;
        {ok, _, _, _} -> ok
    end,
    ok = command(Conn, <<"RELEASE SAVEPOINT workspace_lifecycle_change">>),
    Result.

command(Conn, Sql) ->
    case elib_pg:query(Conn, Sql, []) of
        {ok, _} -> ok;
        {error, Reason} -> abort(Reason)
    end.

require_ok(ok) -> ok;
require_ok({error, Reason}) -> abort(Reason).

abort(Reason) -> throw({abort_tx, Reason}).

%% The original business action is never replayed by recovery. Releasing an
%% abandoned hold republishes the authority implied by the committed PG state.
recover_abandoned_page(Cursor, Timeout) ->
    Sql =
        <<"SELECT COALESCE(g.workspace_id,ch.id) AS scope_id,i.tenant,i.token ",
            "FROM public.msg_journal_c2g_parent_authority_intent i ",
            "JOIN public.\"group\" g ON g.id=i.group_id ",
            "JOIN public.msg_journal_c2g_cutover c ON c.group_id=g.id AND c.cutover_epoch=i.cutover_epoch ",
            "LEFT JOIN public.channel ch ON ch.discussion_group_id=g.id ",
            "WHERE COALESCE(g.workspace_id,ch.id)>$1 ",
            "AND i.state IN ('reserved','held') AND i.token LIKE 'workspace-lifecycle:%' ",
            "GROUP BY COALESCE(g.workspace_id,ch.id),i.tenant,i.token ",
            "HAVING max(i.reserved_at)<statement_timestamp()-($2::integer*interval '1 second') ",
            "ORDER BY scope_id LIMIT 1">>,
    case elib_pg:query(Sql, [Cursor, ?ABANDONED_AGE_SECONDS]) of
        {ok, []} ->
            {ok, 0};
        {ok, [#{<<"scope_id">> := Workspace, <<"tenant">> := Tenant, <<"token">> := Token}]} ->
            Scope = recovery_scope(Token, Workspace),
            case recover_abandoned(Scope, Tenant, Token, Timeout) of
                ok -> {ok, Workspace};
                {error, Reason} -> {deferred, Workspace, Reason}
            end;
        {error, _} = Error ->
            Error
    end.

recovery_scope(<<"workspace-lifecycle:org:", Rest/binary>>, _) ->
    [Org, Target | _] = binary:split(Rest, <<":">>, [global]),
    {organization, binary_to_integer(Org), binary_to_integer(Target)};
recovery_scope(<<"workspace-lifecycle:channel:", Rest/binary>>, _) ->
    [Channel, _] = binary:split(Rest, <<":">>),
    {channel, binary_to_integer(Channel)};
recovery_scope(_, Workspace) ->
    Workspace.

recover_abandoned(Workspace, Tenant, Token, Timeout) ->
    Scope = elib_pg:with_tx(fun(Conn) ->
        case scope(Conn, Workspace) of
            {ok, Rows} ->
                {ok,
                    coordinates([
                        Row
                     || Row <- Rows,
                        maps:get(<<"tenant">>, Row) =:= Tenant,
                        maps:get(<<"token">>, Row) =:= Token,
                        is_unfinished(maps:get(<<"state">>, Row))
                    ])};
            Error ->
                Error
        end
    end),
    case Scope of
        {ok, []} ->
            ok;
        {ok, Coords} ->
            Deadline = erlang:monotonic_time(millisecond) + Timeout,
            case hold(Coords, Tenant, Token, Deadline, []) of
                {ok, Held} ->
                    case
                        finish(Workspace, Coords, Held, Token, recovery, fun(_) ->
                            {ok, recovered}
                        end)
                    of
                        {ok, recovered} -> ok;
                        {error, _} = Error -> Error
                    end;
                {error, _} = Error ->
                    Error
            end;
        {error, _} = Error ->
            Error
    end.

is_unfinished(<<"reserved">>) -> true;
is_unfinished(<<"held">>) -> true;
is_unfinished(_) -> false.
