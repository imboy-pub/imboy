-module(msg_journal_organization_lifecycle_revision).
-moduledoc "Bind Organization lifecycle to Journal channel and enterprise admission and replay.".

-export([prepare_tx/2, prepare_change_tx/2, precondition/1, verified_tx/2, key/1]).

-spec prepare_tx(pid(), pos_integer()) -> pos_integer().
prepare_tx(Conn, Organization) ->
    journal_revision_guard:prepare_tx(Conn, key(Organization), snapshot(Organization)).

-spec prepare_change_tx(pid(), pos_integer()) -> ok.
prepare_change_tx(Conn, Organization) ->
    case organization_member_repo:has_owned_workspace_channels_tx(Conn, Organization) of
        {ok, OwnedChannels} ->
            case enterprise_group_system_mutation_repo:pending_org_tx(Conn,Organization) of
                {ok,false}->prepare_enterprise_change(Conn,Organization,OwnedChannels);
                _->elib_pg:abort({abort_tx,security_gate_closed})
            end;
        {error, Reason} -> elib_pg:abort({abort_tx, Reason})
    end.

prepare_enterprise_change(Conn, Organization, OwnedChannels) ->
    case enterprise_internal_signature_repo:authority_for_revocation_tx(Conn) of
        {ok, pg} when OwnedChannels -> prepare_change_fence(Conn, Organization);
        {ok, pg} -> ok;
        {ok, {ra, Epoch}} ->
            Timeout = application:get_env(imboy_journal, default_timeout, 5000),
            case msg_journal_enterprise_nonce:check_ready_epoch(Epoch, Timeout) of
                ok ->
                    _ = enterprise_application_directory_revision:prepare_org_availability_tx(Conn),
                    prepare_change_fence(Conn, Organization);
                {error, Reason} ->
                    elib_pg:abort({abort_tx, Reason})
            end;
        {error, Reason} ->
            elib_pg:abort({abort_tx, Reason})
    end.

prepare_change_fence(Conn, Organization) ->
    _ = prepare_tx(Conn, Organization),
    case
        elib_pg:query(
            Conn,
            <<"SELECT set_config('imboy.organization_lifecycle_revision', $1, true)">>,
            [integer_to_binary(Organization)]
        )
    of
        {ok, [_]} -> ok;
        {error, Reason} -> elib_pg:abort({abort_tx, Reason})
    end.

-spec verified_tx(pid(), pos_integer()) -> {ok, pos_integer()} | {error, term()}.
verified_tx(Conn, Organization) ->
    case
        journal_revision_guard:verified_revision_tx(Conn, key(Organization), snapshot(Organization))
    of
        {ok, Revision, <<"active">>} -> {ok, Revision};
        {ok, _, _} -> {error, organization_inactive};
        Error -> Error
    end.

-spec precondition(pos_integer()) -> {ok, {binary(), pos_integer(), binary()}} | {error, term()}.
precondition(Organization) ->
    Key = key(Organization),
    case journal_revision_guard:read(Key, snapshot(Organization)) of
        {resolved, Revision, <<"active">>} -> {ok, {Key, Revision, <<"active">>}};
        {resolved, _, <<"inactive">>} -> {error, organization_inactive};
        {error, _} = Error -> Error;
        _ -> {error, organization_lifecycle_unavailable}
    end.

key(Organization) ->
    <<"organization-lifecycle:", (integer_to_binary(Organization))/binary>>.

snapshot(Organization) ->
    fun(Conn) -> organization_repo:status_snapshot_tx(Conn, Organization) end.
