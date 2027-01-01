-module(enterprise_credential_revision).
-moduledoc "Fence enterprise credential revocation before the PostgreSQL transaction commits.".

-export([prepare_revoke_tx/3, key/2, snapshot_tx/3]).

-type domain() :: application | integration_system.

%% Call only after locking the credential and verifying its ownership and status.
-spec prepare_revoke_tx(epgsql:connection(), domain(), pos_integer()) ->
    ok | {error, security_gate_closed}.
prepare_revoke_tx(Conn, Domain, CredentialId) ->
    case enterprise_internal_signature_repo:authority_for_revocation_tx(Conn) of
        {ok, pg} when Domain =:= integration_system ->
            %% A pending typed OA operation can commit in dedicated Journal
            %% before the enterprise HTTP nonce cutover. Fence that exact
            %% credential, without changing unrelated PG-only revocations.
            case enterprise_group_system_mutation_repo:pending_credential_tx(Conn, CredentialId) of
                {ok, true} -> prepare_ra_revoke_tx(Conn, Domain, CredentialId);
                {ok, false} -> ok;
                _ -> {error, security_gate_closed}
            end;
        {ok, pg} ->
            ok;
        {ok, {ra, Epoch}} ->
            Timeout = application:get_env(imboy_journal, default_timeout, 5000),
            case msg_journal_enterprise_nonce:check_ready_epoch(Epoch, Timeout) of
                ok -> prepare_ra_revoke_tx(Conn, Domain, CredentialId);
                {error, security_gate_closed} = Error -> Error
            end;
        {error, _} ->
            {error, security_gate_closed}
    end.

prepare_ra_revoke_tx(Conn, Domain, CredentialId) ->
    Snapshot = fun(C) -> snapshot_tx(C, Domain, CredentialId) end,
    try
        _ = journal_revision_guard:prepare_tx(Conn, key(Domain, CredentialId), Snapshot),
        ok
    catch
        throw:{abort_tx, _} -> {error, security_gate_closed}
    end.

-spec key(domain(), pos_integer()) -> binary().
key(Domain, CredentialId) when
    (Domain =:= application orelse Domain =:= integration_system),
    is_integer(CredentialId),
    CredentialId > 0
->
    <<"enterprise-credential-authority:", (atom_to_binary(Domain, utf8))/binary, $:,
        (integer_to_binary(CredentialId))/binary>>.

%% A grant can use only a resolved <<1>> recorded at the same revision.
%% Missing, pending, and revoked state confer no authority.
-spec snapshot_tx(epgsql:connection(), domain(), pos_integer()) ->
    {ok, <<_:8>>} | {error, security_gate_closed}.
snapshot_tx(Conn, Domain, CredentialId) ->
    case find_credential(Conn, Domain, CredentialId) of
        {ok, #{<<"status">> := <<"active">>}} -> {ok, <<1>>};
        {ok, #{<<"status">> := _}} -> {ok, <<0>>};
        {error, not_found} -> {ok, <<0>>};
        _ -> {error, security_gate_closed}
    end.

find_credential(Conn, application, CredentialId) ->
    enterprise_application_credential_repo:find_by_id_tx(Conn, CredentialId);
find_credential(Conn, integration_system, CredentialId) ->
    enterprise_integration_access_key_repo:find_by_id_tx(Conn, CredentialId).
