-module(enterprise_binding_revision).
-moduledoc "Fence Integration System organization binding mutations before their PG commit.".

-export([prepare_tx/3, verified_tx/3, key/2, snapshot_tx/3]).

-spec prepare_tx(epgsql:connection(), pos_integer(), binary()) ->
    ok | {error, security_gate_closed}.
prepare_tx(Conn, System, External) ->
    case enterprise_internal_signature_repo:authority_for_revocation_tx(Conn) of
        {ok, pg} ->
            ok;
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
        {ok, Revision, <<1, Org:64, Expiry:64>> = Value} when Org > 0 ->
            case Expiry of
                0 ->
                    {ok, {Key, Revision, Value}, Org, null};
                _ ->
                    case Expiry >= erlang:system_time(millisecond) of
                        true -> {ok, {Key, Revision, Value}, Org, Expiry};
                        false -> {error, security_gate_closed}
                    end
            end;
        _ ->
            {error, security_gate_closed}
    end.

-spec key(pos_integer(), binary()) -> binary().
key(System, External) when is_integer(System), System > 0, is_binary(External) ->
    Digest = crypto:hash(sha256, External),
    <<"enterprise-organization-binding:", (integer_to_binary(System))/binary, $:, Digest/binary>>.

%% Keep the committed absolute expiry in the immutable revision value.
%% The verifier then checks elapsed time without relying on an expiry write.
-spec snapshot_tx(epgsql:connection(), pos_integer(), binary()) ->
    {ok, binary()} | {error, security_gate_closed}.
snapshot_tx(Conn, System, External) ->
    Sql = <<
        "SELECT organization_id, CASE WHEN authorization_expires_at IS NULL THEN NULL "
        "WHEN isfinite(authorization_expires_at) THEN floor(extract(epoch FROM authorization_expires_at)*1000)::bigint "
        "ELSE -1 END AS expiry_ms "
        "FROM public.enterprise_integration_org_binding "
        "WHERE system_id=$1 AND external_organization_id=$2 AND enabled AND revoked_at IS NULL"
    >>,
    case elib_pg:query(Conn, Sql, [System, External]) of
        {ok, [#{<<"organization_id">> := Org, <<"expiry_ms">> := Expiry}]} when
            is_integer(Org),
            Org > 0,
            Org =< 16#7fffffffffffffff,
            is_integer(Expiry),
            Expiry > 0,
            Expiry =< 16#7fffffffffffffff
        ->
            {ok, <<1, Org:64, Expiry:64>>};
        {ok, [#{<<"organization_id">> := Org, <<"expiry_ms">> := null}]} when
            is_integer(Org), Org > 0, Org =< 16#7fffffffffffffff
        ->
            {ok, <<1, Org:64, 0:64>>};
        {ok, [#{<<"expiry_ms">> := Expiry}]} when is_integer(Expiry), Expiry =< 0 ->
            {ok, <<0>>};
        {ok, []} ->
            {ok, <<0>>};
        {ok, [#{<<"organization_id">> := null}]} ->
            {ok, <<0>>};
        _ ->
            {error, security_gate_closed}
    end.
