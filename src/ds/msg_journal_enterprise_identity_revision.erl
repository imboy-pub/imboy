-module(msg_journal_enterprise_identity_revision).
-moduledoc "Journal revision for external identities within one organization and credential source.".

-export([prepare_change_tx/4, verified_tx/4]).

-define(VALUE, <<"external-identity-bindings-v1">>).

-spec prepare_change_tx(
    epgsql:connection(), pos_integer(), application | integration_system, pos_integer()
) -> ok.
prepare_change_tx(Conn, Org, Domain, Source) ->
    case enterprise_internal_signature_repo:authority_for_revocation_tx(Conn) of
        {ok, pg} when Domain =:= integration_system ->
            case enterprise_group_system_mutation_repo:pending_mapping_tx(Conn, Org, Source) of
                {ok, true} -> prepare_once_tx(Conn, Org, Domain, Source);
                {ok, false} -> ok;
                {error, Reason} -> elib_pg:abort({abort_tx, Reason})
            end;
        {ok, pg} ->
            ok;
        {ok, {ra, Epoch}} ->
            Timeout = application:get_env(imboy_journal, default_timeout, 5000),
            case msg_journal_enterprise_nonce:check_ready_epoch(Epoch, Timeout) of
                ok ->
                    prepare_once_tx(Conn, Org, Domain, Source);
                {error, Reason} ->
                    elib_pg:abort({abort_tx, Reason})
            end;
        {error, Reason} ->
            elib_pg:abort({abort_tx, Reason})
    end.

prepare_once_tx(Conn, Org, Domain, Source) ->
    Setting =
        <<"imboy.external_identity_", (integer_to_binary(Org))/binary, $_,
            (atom_to_binary(Domain, utf8))/binary, $_, (integer_to_binary(Source))/binary>>,
    case elib_pg:query(Conn, <<"SELECT current_setting($1,true) AS prepared">>, [Setting]) of
        {ok, [#{<<"prepared">> := <<"yes">>}]} ->
            ok;
        {ok, [_]} ->
            _ = journal_revision_guard:prepare_tx(Conn, key(Org, Domain, Source), fun snapshot/1),
            case elib_pg:query(Conn, <<"SELECT set_config($1,'yes',true)">>, [Setting]) of
                {ok, [_]} -> ok;
                {error, Reason} -> elib_pg:abort({abort_tx, Reason})
            end;
        {error, Reason} ->
            elib_pg:abort({abort_tx, Reason})
    end.

%% Hold the resulting advisory lock while reading the mapping and issuing its grant.
-spec verified_tx(
    epgsql:connection(), pos_integer(), application | integration_system, pos_integer()
) ->
    {ok, {binary(), pos_integer(), binary()}} | {error, term()}.
verified_tx(Conn, Org, Domain, Source) ->
    Key = key(Org, Domain, Source),
    case journal_revision_guard:verified_revision_tx(Conn, Key, fun snapshot/1) of
        {ok, Revision, ?VALUE} -> {ok, {Key, Revision, ?VALUE}};
        {error, _} = Error -> Error
    end.

key(Org, Domain, Source) ->
    <<"enterprise-external-identities:", (integer_to_binary(Org))/binary, $:,
        (atom_to_binary(Domain, utf8))/binary, $:, (integer_to_binary(Source))/binary>>.

snapshot(_) -> {ok, ?VALUE}.
