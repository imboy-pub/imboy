-module(enterprise_source_revision).
-moduledoc "Fence signed enterprise source status changes ahead of the PostgreSQL commit.".

-export([prepare_tx/3, key/2, snapshot_tx/3]).

-type domain() :: application | integration_system.

%% The caller must already hold the source row lock and validate the expected version.
-spec prepare_tx(epgsql:connection(), domain(), pos_integer()) ->
    ok | {error, security_gate_closed}.
prepare_tx(Conn, Domain, SourceId) ->
    case enterprise_internal_signature_repo:authority_for_revocation_tx(Conn) of
        {ok, pg} when Domain =:= integration_system ->
            case enterprise_group_system_mutation_repo:pending_source_tx(Conn, SourceId) of
                {ok, true} -> prepare_ra_tx(Conn, Domain, SourceId);
                {ok, false} -> ok;
                _ -> {error, security_gate_closed}
            end;
        {ok, pg} ->
            ok;
        {ok, {ra, Epoch}} ->
            Timeout = application:get_env(imboy_journal, default_timeout, 5000),
            case msg_journal_enterprise_nonce:check_ready_epoch(Epoch, Timeout) of
                ok -> prepare_ra_tx(Conn, Domain, SourceId);
                {error, security_gate_closed} = Error -> Error
            end;
        {error, _} ->
            {error, security_gate_closed}
    end.

prepare_ra_tx(Conn, Domain, SourceId) ->
    Snapshot = fun(C) -> snapshot_tx(C, Domain, SourceId) end,
    try
        _ = journal_revision_guard:prepare_tx(Conn, key(Domain, SourceId), Snapshot),
        ok
    catch
        throw:{abort_tx, _} -> {error, security_gate_closed}
    end.

-spec key(domain(), pos_integer()) -> binary().
key(Domain, SourceId) when
    (Domain =:= application orelse Domain =:= integration_system),
    is_integer(SourceId),
    SourceId > 0
->
    <<"enterprise-source-authority:", (atom_to_binary(Domain, utf8))/binary, $:,
        (integer_to_binary(SourceId))/binary>>.

%% Read the committed source without taking its row lock while holding a revision lock.
-spec snapshot_tx(epgsql:connection(), domain(), pos_integer()) ->
    {ok, <<_:8>>} | {error, security_gate_closed}.
snapshot_tx(Conn, Domain, SourceId) ->
    case find_source(Conn, Domain, SourceId) of
        {ok, #{<<"status">> := <<"active">>}} -> {ok, <<1>>};
        {ok, #{<<"status">> := _}} -> {ok, <<0>>};
        {error, not_found} -> {ok, <<0>>};
        _ -> {error, security_gate_closed}
    end.

find_source(Conn, application, SourceId) ->
    enterprise_application_repo:find_by_id_tx(Conn, SourceId);
find_source(Conn, integration_system, SourceId) ->
    enterprise_integration_system_repo:find_by_id_tx(Conn, SourceId).
