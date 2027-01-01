-module(msg_journal_workspace_member_revision).
-moduledoc "Bind direct Workspace membership to a Journal revision independently of posting roles.".

-export([
    prepare_tx/3,
    prepare_change_tx/3,
    prepare_channel_baseline_tx/2,
    precondition/2,
    upsert_active_tx/5
]).

-define(READ_BATCH_SIZE, 16).

-spec prepare_tx(pid(), pos_integer(), pos_integer()) -> pos_integer().
prepare_tx(Conn, Workspace, User) ->
    journal_revision_guard:prepare_tx(Conn, key(Workspace, User), snapshot(Workspace, User)).

-spec prepare_channel_baseline_tx(pid(), pos_integer()) -> ok.
prepare_channel_baseline_tx(Conn, Channel) ->
    case workspace_member_repo:list_channel_workspace_members_tx(Conn, Channel) of
        {ok, Members} -> prepare_member_batches(Conn, Members);
        {error, Reason} -> elib_pg:abort({abort_tx, Reason})
    end.

prepare_member_batches(_, []) ->
    ok;
prepare_member_batches(Conn, Members) ->
    {Batch, Rest} = take_batch(?READ_BATCH_SIZE, Members, []),
    Snapshots = [
        {key(Workspace, User), snapshot(Workspace, User)}
     || #{<<"workspace_id">> := Workspace, <<"user_id">> := User} <- Batch
    ],
    case journal_revision_guard:read_states([Key || {Key, _} <- Snapshots]) of
        {ok, States} ->
            lists:foreach(
                fun({Key, Snapshot}) ->
                    case maps:get(Key, States) of
                        {resolved, _, <<1>>} -> ok;
                        _ -> _ = journal_revision_guard:prepare_tx(Conn, Key, Snapshot)
                    end
                end,
                Snapshots
            ),
            prepare_member_batches(Conn, Rest);
        {error, Reason} ->
            elib_pg:abort({abort_tx, Reason})
    end.

take_batch(0, Rest, Acc) -> {lists:reverse(Acc), Rest};
take_batch(_, [], Acc) -> {lists:reverse(Acc), []};
take_batch(Count, [Member | Rest], Acc) -> take_batch(Count - 1, Rest, [Member | Acc]).

-spec upsert_active_tx(pid(), pos_integer(), pos_integer(), binary(), pos_integer() | null) ->
    {ok, changed | unchanged | role_conflict, map()} | {error, term()}.
upsert_active_tx(Conn, Workspace, User, Role, InvitedBy) ->
    ok = prepare_change_tx(Conn, Workspace, User),
    workspace_member_repo:upsert_active_tx(Conn, Workspace, User, Role, InvitedBy).

-spec prepare_change_tx(pid(), pos_integer(), pos_integer()) -> ok.
prepare_change_tx(Conn, Workspace, User) ->
    %% Workspace lock precedes pending check; no active-target mutation
    %% while J effect is committed but the same PG projection is pending.
    %% The trusted typed projector calls real prepare_tx directly only for
    %% exact immutable backfill targets, through its restricted SQL function.
    case workspace_member_repo:lock_channel_membership_scope_tx(Conn, Workspace) of
        {ok,Owned} ->
            case enterprise_group_system_mutation_repo:pending_workspace_user_tx(Conn,Workspace,User) of
                {ok,false} when Owned->prepare_member_change_tx(Conn,Workspace,User);
                {ok,false}->ok;
                _->elib_pg:abort({abort_tx,security_gate_closed})
            end;
        {error, Reason} -> elib_pg:abort({abort_tx,Reason})
    end.

prepare_member_change_tx(Conn, Workspace, User) ->
    _ = prepare_tx(Conn, Workspace, User),
    Context = <<
        (integer_to_binary(Workspace))/binary, $:, (integer_to_binary(User))/binary
    >>,
    case elib_pg:query(
        Conn, <<"SELECT set_config('imboy.workspace_member_revision', $1, true)">>, [Context]
    ) of
        {ok, [_]} -> ok;
        {error, Reason} -> elib_pg:abort({abort_tx, Reason})
    end.

-spec precondition(pos_integer(), pos_integer()) ->
    {ok, {binary(), pos_integer(), binary()}} | {error, term()}.
precondition(Workspace, User) ->
    Key = key(Workspace, User),
    case journal_revision_guard:read(Key, snapshot(Workspace, User)) of
        {resolved, Revision, <<1>>} -> {ok, {Key, Revision, <<1>>}};
        {resolved, _, <<0>>} -> {error, workspace_membership_revoked};
        {error, _} = Error -> Error;
        _ -> {error, workspace_membership_unavailable}
    end.

key(Workspace, User) ->
    <<"workspace-member:", (integer_to_binary(Workspace))/binary, $:,
        (integer_to_binary(User))/binary>>.

snapshot(Workspace, User) ->
    fun(Conn) ->
        case workspace_member_repo:direct_active_tx(Conn, Workspace, User) of
            {ok, true} -> {ok, <<1>>};
            {ok, false} -> {ok, <<0>>};
            {error, _} = Error -> Error
        end
    end.
