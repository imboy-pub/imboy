-module(msg_journal_enterprise_nonce).
-moduledoc """
Reserve a verified enterprise request nonce once across all Backend nodes.

Tenant is the deployment's Journal tenant. Organization routing must not
change the namespace of a credential's nonce.
""".

-export([nonce_key/3, reserve/5, check_ready_epoch/2, resume_from_frozen_pg/2]).

-define(WINDOW_MS, 300000).
-define(MAX_ID, 16#7fffffffffffffff).
-define(IMPORT_BATCH, 128).

-spec reserve(
    application | integration_system,
    pos_integer(),
    binary(),
    non_neg_integer(),
    pos_integer()
) ->
    ok | {error, invalid_credential | nonce_replayed | security_gate_closed}.
reserve(Domain, CredentialId, Nonce, Seconds, Timeout) when
    (Domain =:= application orelse Domain =:= integration_system),
    is_integer(CredentialId),
    CredentialId > 0,
    CredentialId =< ?MAX_ID,
    is_binary(Nonce),
    byte_size(Nonce) >= 16,
    byte_size(Nonce) =< 128,
    is_integer(Seconds),
    Seconds >= 0,
    is_integer(Timeout),
    Timeout > 0
->
    SignedAt = Seconds * 1000,
    case abs(erlang:system_time(millisecond) - SignedAt) =< ?WINDOW_MS of
        true ->
            Key = nonce_key(Domain, CredentialId, Nonce),
            case configured_tenant() of
                {ok, Tenant} ->
                    reserve_once(Tenant, Key, SignedAt, Timeout);
                Error ->
                    Error
            end;
        false ->
            {error, invalid_credential}
    end;
reserve(_, _, _, _, _) ->
    {error, invalid_credential}.

-spec check_ready_epoch(pos_integer(), pos_integer()) -> ok | {error, security_gate_closed}.
check_ready_epoch(Epoch, Timeout) when
    is_integer(Epoch), Epoch > 0, is_integer(Timeout), Timeout > 0
->
    case configured_tenant() of
        {ok, Tenant} ->
            try msg_journal_route:request(enterprise_nonce_cutover, [Tenant, status, Timeout]) of
                {ok, {ready, Epoch}, _} -> ok;
                _ -> {error, security_gate_closed}
            catch
                error:undef -> {error, security_gate_closed}
            end;
        Error ->
            Error
    end;
check_ready_epoch(_, _) ->
    {error, security_gate_closed}.

%% Invoked only by a cutover operator after confirming a committed PG fence.
%% Reading an unfenced snapshot never causes a write to either store.
-spec resume_from_frozen_pg(epgsql:connection(), pos_integer()) ->
    ok | {error, pg_nonce_not_frozen | security_gate_closed}.
resume_from_frozen_pg(Conn, Timeout) when is_integer(Timeout), Timeout > 0 ->
    case {configured_tenant(), enterprise_internal_signature_repo:snapshot_state_tx(Conn)} of
        {{ok, Tenant}, {ok, #{epoch := Epoch, total := Total}}} ->
            Deadline = erlang:monotonic_time(millisecond) + Timeout,
            resume_cutover(Conn, Tenant, Epoch, Total, Deadline);
        {{ok, _}, {ok, pg}} ->
            {error, pg_nonce_not_frozen};
        _ ->
            {error, security_gate_closed}
    end;
resume_from_frozen_pg(_, _) ->
    {error, security_gate_closed}.

resume_cutover(Conn, Tenant, Epoch, Total, Deadline) ->
    try
        case cutover(Tenant, status, Deadline) of
            {ready, Epoch} ->
                ok;
            missing ->
                ok = cutover_ok(Tenant, {begin_import, Epoch, Total}, Deadline),
                copy_pages(Conn, Tenant, Epoch, Total, 0, 0, start, Deadline);
            {importing, Epoch, Total, Next} when is_integer(Next), Next >= 0, Next =< Total ->
                copy_pages(Conn, Tenant, Epoch, Total, Next, 0, start, Deadline);
            _ ->
                {error, security_gate_closed}
        end
    catch
        throw:security_gate_closed -> {error, security_gate_closed}
    end.

copy_pages(Conn, Tenant, Epoch, Total, _ResumeAt, Total, Cursor, Deadline) ->
    case enterprise_internal_signature_repo:snapshot_page_tx(Conn, Epoch, Cursor, 1) of
        {ok, []} -> cutover_ok(Tenant, {ready, Epoch}, Deadline);
        _ -> throw(security_gate_closed)
    end;
copy_pages(Conn, Tenant, Epoch, Total, ResumeAt, Offset, Cursor, Deadline) ->
    End =
        case Offset < ResumeAt of
            true -> ResumeAt;
            false -> Total
        end,
    Limit = min(?IMPORT_BATCH, End - Offset),
    case enterprise_internal_signature_repo:snapshot_page_tx(Conn, Epoch, Cursor, Limit) of
        {ok, Rows} when is_list(Rows), Rows =/= [], length(Rows) =< Limit ->
            NextCursor = import_page(Tenant, Epoch, ResumeAt, Offset, Rows, Deadline),
            copy_pages(
                Conn,
                Tenant,
                Epoch,
                Total,
                ResumeAt,
                Offset + length(Rows),
                NextCursor,
                Deadline
            );
        _ ->
            throw(security_gate_closed)
    end.

import_page(Tenant, Epoch, ResumeAt, Offset, Rows, Deadline) ->
    Batch = lists:map(
        fun({Domain, Id, Nonce, Expires}) ->
            {nonce_key(Domain, Id, Nonce), Expires}
        end,
        Rows
    ),
    case Offset >= ResumeAt of
        true -> ok = cutover_ok(Tenant, {import, Epoch, Offset, Batch}, Deadline);
        false -> ok
    end,
    {Domain, Id, Nonce, _Expires} = lists:last(Rows),
    {Domain, Id, Nonce}.

cutover_ok(Tenant, Operation, Deadline) ->
    case cutover(Tenant, Operation, Deadline) of
        ok -> ok;
        _ -> throw(security_gate_closed)
    end.

cutover(Tenant, Operation, Deadline) ->
    case Deadline - erlang:monotonic_time(millisecond) of
        Left when Left > 0 ->
            case msg_journal_route:request(enterprise_nonce_cutover, [Tenant, Operation, Left]) of
                {ok, Reply, _} -> Reply;
                _ -> throw(security_gate_closed)
            end;
        _ ->
            throw(security_gate_closed)
    end.

configured_tenant() ->
    case application:get_env(imboy, journal_lease_tenant) of
        {ok, {dedicated, Tenant}} when
            is_binary(Tenant),
            byte_size(Tenant) > 0,
            byte_size(Tenant) =< 128
        ->
            {ok, Tenant};
        _ ->
            {error, security_gate_closed}
    end.

nonce_key(Domain, CredentialId, Nonce) ->
    Scope = term_to_binary({Domain, CredentialId, Nonce}, [deterministic, {minor_version, 2}]),
    <<"enterprise-nonce:v1:", (crypto:hash(sha256, Scope))/binary>>.

reserve_once(Tenant, Key, SignedAt, Timeout) ->
    try msg_journal_route:request(reserve_enterprise_nonce, [Tenant, Key, SignedAt, Timeout]) of
        {ok, ok, _} ->
            %% Do not admit a request whose window has closed during Ra wait.
            case abs(erlang:system_time(millisecond) - SignedAt) =< ?WINDOW_MS of
                true -> ok;
                false -> {error, invalid_credential}
            end;
        {ok, {error, nonce_replayed}, _} ->
            {error, nonce_replayed};
        {ok, {error, invalid_credential}, _} ->
            {error, invalid_credential};
        _ ->
            {error, security_gate_closed}
    catch
        error:undef -> {error, security_gate_closed}
    end.
