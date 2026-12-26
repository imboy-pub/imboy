-module(enterprise_application_directory_revision).
-moduledoc "Fence application organization directory changes before the PostgreSQL commit.".

-export([
    prepare_tx/2,
    verified_tx/2,
    key/1,
    prepare_org_availability_tx/1,
    availability_key/0
]).

-spec prepare_tx(epgsql:connection(), pos_integer()) -> ok | {error, security_gate_closed}.
prepare_tx(Conn, AppId) ->
    case enterprise_internal_signature_repo:authority_for_revocation_tx(Conn) of
        {ok, pg} ->
            ok;
        {ok, {ra, Epoch}} ->
            Timeout = application:get_env(imboy_journal, default_timeout, 5000),
            case msg_journal_enterprise_nonce:check_ready_epoch(Epoch, Timeout) of
                ok -> prepare_revision(Conn, AppId);
                Error -> Error
            end;
        _ ->
            {error, security_gate_closed}
    end.

prepare_revision(Conn, AppId) ->
    try
        _ = journal_revision_guard:prepare_tx(Conn, key(AppId), fun revision_value/1),
        case
            elib_pg:query(
                Conn,
                <<"SELECT set_config('imboy.enterprise_application_directory_revision',$1,true)">>,
                [integer_to_binary(AppId)]
            )
        of
            {ok, [_]} -> ok;
            _ -> {error, security_gate_closed}
        end
    catch
        throw:{abort_tx, _} -> {error, security_gate_closed}
    end.

%% Caller uses the same PG transaction for authorization and this read. The
%% marker only supplies a revision, never evidence of organization access.
-spec verified_tx(epgsql:connection(), pos_integer()) -> {ok, pos_integer()} | {error, term()}.
verified_tx(Conn, AppId) ->
    case journal_revision_guard:verified_revision_tx(Conn, key(AppId), fun revision_value/1) of
        {ok, Revision, <<"mapping-v1">>} -> {ok, Revision};
        {error, _} = Error -> Error;
        _ -> {error, security_gate_closed}
    end.

-spec key(pos_integer()) -> binary().
key(AppId) when is_integer(AppId), AppId > 0 ->
    <<"enterprise-application-directory:", (integer_to_binary(AppId))/binary>>.

revision_value(_) -> {ok, <<"mapping-v1">>}.

-spec prepare_org_availability_tx(epgsql:connection()) -> pos_integer().
prepare_org_availability_tx(Conn) ->
    journal_revision_guard:prepare_tx(Conn, availability_key(), fun availability_value/1).

-spec availability_key() -> binary().
availability_key() -> <<"enterprise-directory-organization-availability">>.

availability_value(_) -> {ok, <<"organization-availability-v1">>}.
