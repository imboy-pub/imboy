-module(enterprise_receipt_transaction_repo).
-moduledoc "Check PG transaction state against the receipt cutover's original primary identity.".

-export([
    claim_origin/2, transaction_state/2, record_commit_tx/2, committed_expiry/2, authorize_tx/2
]).
-export_type([origin/0]).

-type origin() :: #{
    epoch := pos_integer(), primary := binary(), transaction_id := pos_integer(), term() => term()
}.

%% Call inside the PG business transaction. Allocating an xid here lets a
%% separate resolver distinguish an open transaction from a rolled back one.
-spec claim_origin(epgsql:connection(), pos_integer()) ->
    {ok, origin()} | {error, security_gate_closed}.
claim_origin(Conn, Epoch) when is_integer(Epoch), Epoch > 0 ->
    Sql = <<
        "SELECT public.fn_enterprise_receipt_primary_identity($1) AS primary_identity,"
        " pg_current_xact_id()::text::bigint AS transaction_id"
    >>,
    case elib_pg:query(Conn, Sql, [Epoch]) of
        {ok, [#{<<"primary_identity">> := Primary, <<"transaction_id">> := Tx}]} when
            is_binary(Primary),
            byte_size(Primary) > 0,
            byte_size(Primary) =< 128,
            is_integer(Tx),
            Tx > Epoch
        ->
            {ok, #{epoch => Epoch, primary => Primary, transaction_id => Tx}};
        _ ->
            {error, security_gate_closed}
    end;
claim_origin(_, _) ->
    {error, security_gate_closed}.

%% Committed is only a transaction result. A settlement also requires the
%% completed PG receipt for the same scope and claim generation.
-spec transaction_state(epgsql:connection(), origin()) ->
    {ok, in_progress | committed | rolled_back} | {error, security_gate_closed}.
transaction_state(Conn, #{epoch := Epoch, primary := Primary, transaction_id := Tx}) when
    is_integer(Epoch),
    Epoch > 0,
    is_binary(Primary),
    byte_size(Primary) > 0,
    byte_size(Primary) =< 128,
    is_integer(Tx),
    Tx > Epoch
->
    Sql = <<"SELECT public.fn_enterprise_receipt_transaction_state($1,$2,$3) AS state">>,
    case elib_pg:query(Conn, Sql, [Epoch, Primary, Tx]) of
        {ok, [#{<<"state">> := <<"in progress">>}]} -> {ok, in_progress};
        {ok, [#{<<"state">> := <<"committed">>}]} -> {ok, committed};
        {ok, [#{<<"state">> := <<"aborted">>}]} -> {ok, rolled_back};
        _ -> {error, security_gate_closed}
    end;
transaction_state(_, _) ->
    {error, security_gate_closed}.

%% Called only by the trusted bridge after Ra granted this exact xid.
-spec authorize_tx(epgsql:connection(), map()) -> ok | {error, security_gate_closed}.
authorize_tx(Conn, Claim) ->
    Sql = <<
        "SELECT public.fn_admit_external_enterprise_receipt_tx("
        "$1,$2,$3,$4,$5,$6,$7,$8,$9) AS admitted"
    >>,
    case query_claim(Conn, Sql, Claim) of
        {ok, [#{<<"admitted">> := true}]} -> ok;
        _ -> {error, security_gate_closed}
    end.

%% Records evidence inside the same PG transaction as the completed receipt.
%% A successful call is not a committed outcome until the transaction commits.
-spec record_commit_tx(epgsql:connection(), map()) -> ok | {error, security_gate_closed}.
record_commit_tx(Conn, Claim) ->
    Sql = <<
        "SELECT public.fn_record_external_enterprise_receipt_outcome("
        "$1,$2,$3,$4,$5,$6,$7,$8,$9) AS recorded"
    >>,
    case query_claim(Conn, Sql, Claim) of
        {ok, [#{<<"recorded">> := true}]} -> ok;
        _ -> {error, security_gate_closed}
    end.

-spec committed_expiry(epgsql:connection(), map()) ->
    {ok, pos_integer()} | {error, security_gate_closed}.
committed_expiry(Conn, Claim) ->
    Sql = <<
        "SELECT public.fn_external_enterprise_receipt_committed_expiry("
        "$1,$2,$3,$4,$5,$6,$7,$8,$9) AS expires_at_ms"
    >>,
    case query_claim(Conn, Sql, Claim) of
        {ok, [#{<<"expires_at_ms">> := Expiry}]} when is_integer(Expiry), Expiry > 0 ->
            {ok, Expiry};
        _ ->
            {error, security_gate_closed}
    end.

query_claim(Conn, Sql, #{
    epoch := Epoch,
    primary := Primary,
    generation := Generation,
    transaction_id := Tx,
    organization_id := Org,
    source_kind := Domain,
    source_id := Source,
    idempotency_key := Key,
    digest := <<_:32/binary>> = Digest
}) when
    is_integer(Epoch),
    Epoch > 0,
    is_binary(Primary),
    byte_size(Primary) > 0,
    byte_size(Primary) =< 128,
    is_integer(Generation),
    Generation > 0,
    is_integer(Tx),
    Tx > Epoch,
    is_integer(Org),
    Org > 0,
    is_integer(Source),
    Source > 0,
    (Domain =:= application orelse Domain =:= integration_system),
    is_binary(Key),
    byte_size(Key) > 0,
    byte_size(Key) =< 128
->
    elib_pg:query(Conn, Sql, [
        Epoch,
        Primary,
        Generation,
        Tx,
        Org,
        atom_to_binary(Domain, utf8),
        Source,
        Key,
        binary:encode_hex(Digest, lowercase)
    ]);
query_claim(_, _, _) ->
    {error, security_gate_closed}.
