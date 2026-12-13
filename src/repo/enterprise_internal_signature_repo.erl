-module(enterprise_internal_signature_repo).
-moduledoc "Cross-node, atomic single-use request nonces. No process-local replay cache.".
-export([
    reserve_tx/5,
    authority_tx/1,
    authority_for_revocation_tx/1,
    fence_pg_tx/1,
    snapshot_state_tx/1,
    snapshot_page_tx/4
]).

-define(MAX_SNAPSHOT_PAGE, 512).

-type cutover() :: #{epoch := pos_integer(), total := non_neg_integer()}.
-type domain() :: application | integration_system.
-type snapshot_cursor() :: start | {domain(), pos_integer(), binary()}.
-type snapshot_row() :: {domain(), pos_integer(), binary(), pos_integer()}.

%% The caller uses a cutover-operator connection and must commit the fence
%% before importing any pages. PG writes never reopen once it commits.
-spec fence_pg_tx(epgsql:connection()) -> {ok, cutover()} | {error, security_gate_closed}.
fence_pg_tx(Conn) ->
    case
        epgsql:equery(
            Conn, <<"SELECT epoch, total FROM public.fn_fence_enterprise_nonce_pg()">>, []
        )
    of
        {ok, _, [{Epoch, Total}]} when
            is_integer(Epoch), Epoch > 0, is_integer(Total), Total >= 0
        ->
            {ok, #{epoch => Epoch, total => Total}};
        _ ->
            {error, security_gate_closed}
    end.

-spec snapshot_state_tx(epgsql:connection()) ->
    {ok, pg | cutover()} | {error, security_gate_closed}.
snapshot_state_tx(Conn) ->
    %% The caller must not import a fence it can still roll back.
    Sql = <<
        "SELECT epoch, total, NOT pg_is_in_recovery() AND "
        "epoch IS DISTINCT FROM txid_current_if_assigned() "
        "FROM public.enterprise_nonce_wal_cutover WHERE singleton"
    >>,
    case epgsql:equery(Conn, Sql, []) of
        {ok, _, [{null, null, _}]} ->
            {ok, pg};
        {ok, _, [{Epoch, Total, true}]} when
            is_integer(Epoch),
            Epoch > 0,
            is_integer(Total),
            Total >= 0
        ->
            {ok, #{epoch => Epoch, total => Total}};
        _ ->
            {error, security_gate_closed}
    end.

%% Export the same frozen cohort even when entries expire mid-import. The
%% caller advances the cursor from the last row, and validates the final total.
%% Use epgsql directly to keep nonce values and the cursor out of SQL logs.
-spec snapshot_page_tx(epgsql:connection(), pos_integer(), snapshot_cursor(), pos_integer()) ->
    {ok, [snapshot_row()]} | {error, security_gate_closed}.
snapshot_page_tx(Conn, Epoch, Cursor, Limit) when
    is_integer(Epoch), Epoch > 0, is_integer(Limit), Limit > 0, Limit =< ?MAX_SNAPSHOT_PAGE
->
    case snapshot_state_tx(Conn) of
        {ok, #{epoch := Epoch}} -> snapshot_page_at(Conn, Epoch, Cursor, Limit);
        _ -> {error, security_gate_closed}
    end;
snapshot_page_tx(_, _, _, _) ->
    {error, security_gate_closed}.

snapshot_page_at(Conn, Epoch, start, Limit) ->
    export_page(Conn, <<>>, <<"LIMIT $2">>, [Epoch, Limit]);
snapshot_page_at(Conn, Epoch, {Domain, Id, Nonce}, Limit) when
    (Domain =:= application orelse Domain =:= integration_system),
    is_integer(Id),
    Id > 0,
    is_binary(Nonce),
    byte_size(Nonce) > 0,
    byte_size(Nonce) =< 128
->
    After = <<" AND (n.credential_domain,n.credential_id,n.nonce) > ($2,$3,$4)">>,
    export_page(Conn, After, <<"LIMIT $5">>, [Epoch, atom_to_binary(Domain, utf8), Id, Nonce, Limit]);
snapshot_page_at(_, _, _, _) ->
    {error, security_gate_closed}.

export_page(Conn, After, Limit, Params) ->
    Sql = <<
        "SELECT n.credential_domain,n.credential_id,n.nonce,"
        "floor(extract(epoch FROM n.expires_at)*1000)::bigint "
        "FROM public.enterprise_nonce_wal_cutover c JOIN public.enterprise_internal_request_nonce n "
        "ON n.expires_at >= c.frozen_at WHERE c.singleton AND c.epoch=$1",
        After/binary,
        " ORDER BY n.credential_domain,n.credential_id,n.nonce ",
        Limit/binary
    >>,
    case epgsql:equery(Conn, Sql, Params) of
        {ok, _, Rows} -> decode_snapshot(Rows, []);
        _ -> {error, security_gate_closed}
    end.

decode_snapshot([{Domain, Id, Nonce, ExpiresAtMs} | Rest], Acc) when
    (Domain =:= <<"application">> orelse Domain =:= <<"integration_system">>),
    is_integer(Id),
    Id > 0,
    is_binary(Nonce),
    byte_size(Nonce) >= 16,
    byte_size(Nonce) =< 128,
    is_integer(ExpiresAtMs),
    ExpiresAtMs > 0
->
    %% The domain guard above admits exactly the two frozen schema values.
    decode_snapshot(Rest, [{binary_to_existing_atom(Domain, utf8), Id, Nonce, ExpiresAtMs} | Acc]);
decode_snapshot([], Acc) ->
    {ok, lists:reverse(Acc)};
decode_snapshot(_, _) ->
    {error, security_gate_closed}.

%% BE03 (ADR-01 §1.3): the anti-replay slot scope is the
%% (credential_domain, credential_id, nonce) triple. Domain-dispatched
%% reservations keep the two credential domains' id spaces provably disjoint
%% (migration 00000300 swaps the App-only FK for a domain guard trigger).
reserve_tx(Conn, CredentialDomain, CredentialId, Nonce, Seconds) when
    CredentialDomain =:= application orelse CredentialDomain =:= integration_system
->
    case authority_tx(Conn) of
        {ok, pg} ->
            reserve_pg_tx(Conn, CredentialDomain, CredentialId, Nonce, Seconds);
        {ok, {ra, Epoch}} ->
            reserve_ra(Epoch, CredentialDomain, CredentialId, Nonce, Seconds);
        Error ->
            Error
    end.

-spec authority_tx(epgsql:connection()) ->
    {ok, pg | {ra, pos_integer()}}
    | {error, security_gate_closed}.
authority_tx(Conn) ->
    read_authority(Conn, <<"SELECT public.fn_enterprise_nonce_authority()">>).

%% Hold the selected authority stable until the credential transaction ends.
-spec authority_for_revocation_tx(epgsql:connection()) ->
    {ok, pg | {ra, pos_integer()}}
    | {error, security_gate_closed}.
authority_for_revocation_tx(Conn) ->
    read_authority(Conn, <<"SELECT public.fn_enterprise_nonce_authority_for_revocation()">>).

read_authority(Conn, Sql) ->
    case epgsql:equery(Conn, Sql, []) of
        {ok, _, [{0}]} -> {ok, pg};
        {ok, _, [{Epoch}]} when is_integer(Epoch), Epoch > 0 -> {ok, {ra, Epoch}};
        _ -> {error, security_gate_closed}
    end.

reserve_pg_tx(Conn, CredentialDomain, CredentialId, Nonce, Seconds) ->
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

reserve_ra(Epoch, Domain, Id, Nonce, Seconds) ->
    case application:get_env(imboy_journal, default_timeout, 5000) of
        Timeout when is_integer(Timeout), Timeout > 0 ->
            Deadline = erlang:monotonic_time(millisecond) + Timeout,
            case msg_journal_enterprise_nonce:check_ready_epoch(Epoch, Timeout) of
                ok -> reserve_ready_ra(Deadline, Domain, Id, Nonce, Seconds);
                Error -> Error
            end;
        _ ->
            {error, security_gate_closed}
    end.

reserve_ready_ra(Deadline, Domain, Id, Nonce, Seconds) ->
    case Deadline - erlang:monotonic_time(millisecond) of
        Left when Left > 0 ->
            map_ra_result(msg_journal_enterprise_nonce:reserve(Domain, Id, Nonce, Seconds, Left));
        _ ->
            {error, security_gate_closed}
    end.

map_ra_result(ok) -> ok;
map_ra_result({error, nonce_replayed}) -> {error, invalid_credential};
map_ra_result({error, invalid_credential} = Error) -> Error;
map_ra_result(_) -> {error, security_gate_closed}.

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
