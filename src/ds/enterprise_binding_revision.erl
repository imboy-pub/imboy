-module(enterprise_binding_revision).
-moduledoc "Fence Integration System organization binding mutations before their PG commit.".

-export([prepare_tx/3, verified_tx/3, key/2, snapshot_tx/3]).

-spec prepare_tx(epgsql:connection(), pos_integer(), binary()) ->
    ok | {error, security_gate_closed}.
prepare_tx(Conn, System, External) ->
    case enterprise_internal_signature_repo:authority_for_revocation_tx(Conn) of
        {ok, pg} ->
            case enterprise_group_system_mutation_repo:pending_binding_tx(
                Conn, key(System, External)
            ) of
                {ok, true} -> prepare_revision(Conn, System, External);
                {ok, false} -> ok;
                _ -> {error, security_gate_closed}
            end;
        {ok, {ra, Epoch}} ->
            Timeout = application:get_env(imboy_journal, default_timeout, 5000),
            case msg_journal_enterprise_nonce:check_ready_epoch(Epoch, Timeout) of
                ok -> prepare_revision(Conn, System, External);
                Error -> Error
            end;
        _ ->
            {error, security_gate_closed}
    end.

prepare_revision(Conn, System, External) ->
    try
        Snapshot = fun(C) -> snapshot_tx(C, System, External) end,
        _ = journal_revision_guard:prepare_tx(Conn, key(System, External), Snapshot),
        ok
    catch
        throw:{abort_tx, _} -> {error, security_gate_closed}
    end.

-spec verified_tx(epgsql:connection(), pos_integer(), binary()) ->
    {ok, {binary(), pos_integer(), binary()}, pos_integer(), pos_integer() | null}
    | {error, security_gate_closed}.
verified_tx(Conn, System, External) ->
    Key = key(System, External),
    Snapshot = fun(C) -> snapshot_tx(C, System, External) end,
    case journal_revision_guard:verified_revision_tx(Conn, Key, Snapshot) of
        {ok, Revision, <<1, Org:64, _Expiry:64>> = Value} when Org > 0 ->
            %% Second-round contract: authorization_expires_at no longer gates
            %% Root access; the mapping value keeps the legacy 64-bit slot
            %% (always 0 now) so existing Journal grant encodings stay readable
            %% and stale grants refresh once through PostgreSQL.
            {ok, {Key, Revision, Value}, Org, null};
        _ ->
            {error, security_gate_closed}
    end.

-spec key(pos_integer(), binary()) -> binary().
key(System, External) when is_integer(System), System > 0, is_binary(External) ->
    %% Journal/PG revision locks pass this key as text parameters; hex keeps
    %% arbitrary external-organization byte sequences UTF-8 safe.
    Digest = binary:encode_hex(crypto:hash(sha256, External), lowercase),
    <<"enterprise-organization-binding:", (integer_to_binary(System))/binary, $:, Digest/binary>>.

%% The legacy absolute-expiry slot is retained in the revision value shape as
%% zero; authorization_expires_at is no longer an access gate. Only the
%% identifier mapping (system, external org -> pinned org) participates;
%% enabled/revoked/authorization-expires are not Root gates.
-spec snapshot_tx(epgsql:connection(), pos_integer(), binary()) ->
    {ok, binary()} | {error, security_gate_closed}.
snapshot_tx(Conn, System, External) ->
    Sql = <<
        "SELECT organization_id "
        "FROM public.enterprise_integration_org_binding "
        "WHERE system_id=$1 AND external_organization_id=$2"
    >>,
    case elib_pg:query(Conn, Sql, [System, External]) of
        {ok, [#{<<"organization_id">> := Org}]} when
            is_integer(Org),
            Org > 0,
            Org =< 16#7fffffffffffffff
        ->
            {ok, <<1, Org:64, 0:64>>};
        {ok, []} ->
            {ok, <<0>>};
        {ok, [#{<<"organization_id">> := null}]} ->
            {ok, <<0>>};
        _ ->
            {error, security_gate_closed}
    end.
