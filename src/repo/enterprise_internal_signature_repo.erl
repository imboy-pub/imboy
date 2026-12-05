-module(enterprise_internal_signature_repo).
-moduledoc "Cross-node, atomic single-use request nonces. No process-local replay cache.".
-export([reserve_tx/5]).

%% BE03 (ADR-01 §1.3): the anti-replay slot scope is the
%% (credential_domain, credential_id, nonce) triple. Domain-dispatched
%% reservations keep the two credential domains' id spaces provably disjoint
%% (migration 00000300 swaps the App-only FK for a domain guard trigger).
reserve_tx(Conn, CredentialDomain, CredentialId, Nonce, Seconds) when
    CredentialDomain =:= application orelse CredentialDomain =:= integration_system
->
    %% Bound cleanup work; a nonce is retained beyond the full acceptance window.
    %% The uniqueness constraint serializes concurrent copies across all nodes.
    Cleanup = <<
        "DELETE FROM enterprise_internal_request_nonce WHERE ctid IN "
        "(SELECT ctid FROM enterprise_internal_request_nonce "
        "WHERE expires_at<clock_timestamp() LIMIT 1000)"
    >>,
    case elib_pg:execute(Conn, Cleanup, []) of
        {ok, _} ->
            reserve_current_tx(Conn, CredentialDomain, CredentialId, Nonce, Seconds);
        {error, _} ->
            {error, security_gate_closed}
    end.

reserve_current_tx(Conn, CredentialDomain, CredentialId, Nonce, Seconds) ->
    Sql = <<
        "INSERT INTO enterprise_internal_request_nonce"
        "(credential_domain,credential_id,nonce,expires_at) "
        "SELECT $1,$2,$3,to_timestamp($4::bigint+301) "
        "WHERE abs(extract(epoch FROM clock_timestamp())-$4::bigint)<=300 "
        "ON CONFLICT DO NOTHING RETURNING credential_id"
    >>,
    case
        elib_pg:query(Conn, Sql, [
            atom_to_binary(CredentialDomain, utf8), CredentialId, Nonce, Seconds
        ])
    of
        {ok, [_]} -> ok;
        {ok, []} -> {error, invalid_credential};
        {error, _} -> {error, security_gate_closed}
    end.
