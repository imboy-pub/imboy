-module(msg_journal_organization_member_revision).
-moduledoc "Journal revision for active Organization members and their inherited roles.".

-export([
    prepare_tx/3, prepare_change_tx/3, verified_tx/3, precondition/2, workspace_preconditions/3
]).

-spec prepare_tx(pid(), pos_integer(), pos_integer()) -> pos_integer().
prepare_tx(Conn, Organization, User) ->
    journal_revision_guard:prepare_tx(Conn, key(Organization, User), snapshot(Organization, User)).

-spec prepare_change_tx(pid(), pos_integer(), pos_integer()) -> ok.
prepare_change_tx(Conn, Organization, User) ->
    %% has_owned_workspace_channels_tx obtains the canonical Organization
    %% row lock before this fresh pending lookup. No check-then-reserve gap.
    case organization_member_repo:has_owned_workspace_channels_tx(Conn, Organization) of
        {ok,Owned} ->
            case enterprise_group_system_mutation_repo:pending_org_user_tx(Conn,Organization,User) of
                {ok,false} when Owned -> prepare_once_tx(Conn,Organization,User);
                {ok,false}->prepare_enterprise_change_tx(Conn,Organization,User);
                _->elib_pg:abort({abort_tx,security_gate_closed})
            end;
        {error, Reason} -> elib_pg:abort({abort_tx, Reason})
    end.

prepare_enterprise_change_tx(Conn, Organization, User) ->
    case enterprise_internal_signature_repo:authority_for_revocation_tx(Conn) of
        {ok, pg} ->
            %% The internal API may use PG while organization DMs already
            %% read these revisions from the dedicated Journal tenant.
            case application:get_env(imboy, journal_lease_tenant) of
                {ok, {dedicated, _}} -> prepare_once_tx(Conn, Organization, User);
                _ -> ok
            end;
        {ok, {ra, Epoch}} ->
            Timeout = application:get_env(imboy_journal, default_timeout, 5000),
            case msg_journal_enterprise_nonce:check_ready_epoch(Epoch, Timeout) of
                ok -> prepare_once_tx(Conn, Organization, User);
                {error, Reason} -> elib_pg:abort({abort_tx, Reason})
            end;
        {error, Reason} ->
            elib_pg:abort({abort_tx, Reason})
    end.

prepare_once_tx(Conn, Organization, User) ->
    Setting =
        <<"imboy.organization_member_revision_", (integer_to_binary(Organization))/binary, $_,
            (integer_to_binary(User))/binary>>,
    case elib_pg:query(Conn, <<"SELECT current_setting($1,true) AS prepared">>, [Setting]) of
        {ok, [#{<<"prepared">> := <<"yes">>}]} ->
            ok;
        {ok, [_]} ->
            _ = prepare_tx(Conn, Organization, User),
            case elib_pg:query(Conn, <<"SELECT set_config($1,'yes',true)">>, [Setting]) of
                {ok, [_]} -> ok;
                {error, Reason} -> elib_pg:abort({abort_tx, Reason})
            end;
        {error, Reason} ->
            elib_pg:abort({abort_tx, Reason})
    end.

-spec verified_tx(pid(), pos_integer(), pos_integer()) ->
    {ok, {binary(), pos_integer(), binary()}} | {error, term()}.
verified_tx(Conn, Organization, User) ->
    Key = key(Organization, User),
    case journal_revision_guard:verified_revision_tx(Conn, Key, snapshot(Organization, User)) of
        {ok, Revision, Role} when
            Role =:= <<"owner">>; Role =:= <<"admin">>; Role =:= <<"member">>
        ->
            {ok, {Key, Revision, Role}};
        {ok, _, _} ->
            {error, organization_membership_revoked};
        {error, _} = Error ->
            Error
    end.

-spec precondition(pos_integer(), pos_integer()) ->
    {ok, {binary(), pos_integer(), binary()}} | {error, term()}.
precondition(Organization, User) ->
    Key = key(Organization, User),
    case journal_revision_guard:read(Key, snapshot(Organization, User)) of
        {resolved, Revision, Role} when
            Role =:= <<"owner">>; Role =:= <<"admin">>; Role =:= <<"member">>
        ->
            {ok, {Key, Revision, Role}};
        {resolved, _, <<"inactive">>} ->
            {error, organization_membership_revoked};
        {error, _} = Error ->
            Error;
        _ ->
            {error, organization_membership_unavailable}
    end.

-spec workspace_preconditions(pos_integer(), pos_integer(), pos_integer()) ->
    {ok, [{binary(), pos_integer(), binary()}]} | {error, term()}.
workspace_preconditions(Organization, Workspace, User) ->
    case msg_journal_organization_lifecycle_revision:precondition(Organization) of
        {ok, Lifecycle} ->
            case precondition(Organization, User) of
                {ok, {_, _, <<"member">>} = Role} ->
                    case msg_journal_workspace_member_revision:precondition(Workspace, User) of
                        {ok, Membership} -> {ok, [Lifecycle, Role, Membership]};
                        {error, _} = Error -> Error
                    end;
                {ok, Role} ->
                    {ok, [Lifecycle, Role]};
                {error, _} = Error ->
                    Error
            end;
        {error, _} = Error ->
            Error
    end.

key(Organization, User) ->
    <<"organization-member:", (integer_to_binary(Organization))/binary, $:,
        (integer_to_binary(User))/binary>>.

snapshot(Organization, User) ->
    fun(Conn) ->
        case organization_member_repo:find_active_tx(Conn, Organization, User, <<"role">>) of
            {ok, #{<<"role">> := Role}} -> {ok, Role};
            {error, not_found} -> {ok, <<"inactive">>};
            {error, _} = Error -> Error
        end
    end.
