-module(msg_journal_enterprise_external_receipt).
-moduledoc """
Bridge a non-message PG receipt to the shared Ra admission key.
Admission runs inside the top-level PG transaction. Settlement runs on the
same authoritative deployment after the transaction, including crash recovery.
""".

-export([admit_tx/4, settle/3]).

-spec admit_tx(epgsql:connection(), pos_integer(), map(), pos_integer()) ->
    {ok, claimed, map()} | {ok, existing, pos_integer()} | {error, atom()}.
admit_tx(Conn, Epoch, Scope, Timeout) when is_integer(Timeout), Timeout > 0 ->
    Deadline = erlang:monotonic_time(millisecond) + Timeout,
    case msg_journal_enterprise_idempotency:external_request(Scope) of
        {ok, Request} ->
            case enterprise_receipt_transaction_repo:claim_origin(Conn, Epoch) of
                {ok, Origin} ->
                    admit_with_recovery(Conn, Epoch, Scope, Request, Origin, Deadline);
                Error ->
                    Error
            end;
        Error ->
            Error
    end;
admit_tx(_, _, _, _) ->
    {error, security_gate_closed}.

admit_with_recovery(Conn, Epoch, Scope, Request, Origin, Deadline) ->
    Admit = fun(Tenant, Left) -> admit_claim(Conn, Tenant, Epoch, Scope, Request, Origin, Left) end,
    case with_journal(Deadline, Admit) of
        {pending, Previous} ->
            case settle(Conn, Previous, Deadline - erlang:monotonic_time(millisecond)) of
                ok ->
                    case with_journal(Deadline, Admit) of
                        {pending, _} -> {error, receipt_pending};
                        Result -> Result
                    end;
                _ ->
                    {error, receipt_pending}
            end;
        Result ->
            Result
    end.

admit_claim(
    Conn,
    Tenant,
    Epoch,
    Scope,
    Request,
    #{primary := Primary, transaction_id := Tx} = Origin,
    Timeout
) ->
    Payload = Request#{primary => Primary, transaction_id => Tx},
    case
        msg_journal_route_enterprise:claim_external_enterprise_receipt(
            Tenant, Epoch, Payload, Timeout
        )
    of
        {ok, {ok, pending, Generation, Tx, Primary}, _} when
            is_integer(Generation), Generation > 0
        ->
            Claim = (maps:merge(Scope, Origin))#{generation => Generation},
            case enterprise_receipt_transaction_repo:authorize_tx(Conn, Claim) of
                ok -> {ok, claimed, Claim};
                Error -> Error
            end;
        {ok, {ok, pending, Generation, OwnerTx, OwnerPrimary}, _} ->
            {pending, Scope#{
                epoch => Epoch,
                primary => OwnerPrimary,
                transaction_id => OwnerTx,
                generation => Generation
            }};
        {ok, {ok, existing, Expires}, _} when is_integer(Expires), Expires > 0 ->
            {ok, existing, Expires};
        {ok, {error, idempotency_conflict}, _} ->
            {error, idempotency_conflict};
        _ ->
            {error, security_gate_closed}
    end.

%% A committed xid without the exact durable row remains pending. A
%% durable completion row also resolves commits whose xid status is pruned.
-spec settle(epgsql:connection(), map(), pos_integer()) -> ok | pending | {error, atom()}.
settle(
    Conn,
    #{
        epoch := Epoch,
        primary := Primary,
        transaction_id := Tx,
        generation := Generation
    } = Claim,
    Timeout
) when
    is_integer(Timeout), Timeout > 0
->
    Deadline = erlang:monotonic_time(millisecond) + Timeout,
    case msg_journal_enterprise_idempotency:external_request(Claim) of
        {ok, #{key := Key, digest := Digest}} ->
            case resolve_outcome(Conn, Claim) of
                pending ->
                    pending;
                Outcome ->
                    Payload = #{
                        key => Key,
                        digest => Digest,
                        primary => Primary,
                        transaction_id => Tx,
                        generation => Generation,
                        outcome => Outcome
                    },
                    with_journal(Deadline, fun(Tenant, Left) ->
                        submit_settlement(Tenant, Epoch, Payload, Left)
                    end)
            end;
        Error ->
            Error
    end;
settle(_, _, _) ->
    {error, security_gate_closed}.

resolve_outcome(Conn, Claim) ->
    case enterprise_receipt_transaction_repo:committed_expiry(Conn, Claim) of
        {ok, Expiry} ->
            {committed, Expiry};
        {error, security_gate_closed} ->
            case enterprise_receipt_transaction_repo:transaction_state(Conn, Claim) of
                {ok, rolled_back} -> rolled_back;
                _ -> pending
            end
    end.

submit_settlement(Tenant, Epoch, Payload, Timeout) ->
    case
        msg_journal_route_enterprise:settle_external_enterprise_receipt(
            Tenant, Epoch, Payload, Timeout
        )
    of
        {ok, ok, _} -> ok;
        {ok, {error, receipt_generation_conflict}, _} -> {error, receipt_generation_conflict};
        _ -> {error, security_gate_closed}
    end.

with_journal(Deadline, Run) ->
    Left = Deadline - erlang:monotonic_time(millisecond),
    case application:get_env(imboy, journal_lease_tenant) of
        {ok, {dedicated, Tenant}} when
            is_binary(Tenant),
            byte_size(Tenant) > 0,
            byte_size(Tenant) =< 128,
            Left > 0
        ->
            try
                Run(Tenant, Left)
            catch
                error:undef -> {error, security_gate_closed}
            end;
        _ ->
            {error, security_gate_closed}
    end.
