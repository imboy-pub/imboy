%% Test-only fixture for historical application credential rows.
%% R10 retired the product issuance path (ib_int_); this helper lets legacy
%% suites seed a datastore row directly so rejection/retirement assertions can
%% still exercise real credential rows. Never used by product code.
-module(legacy_app_credential_fixture).

-export([issue_tx/4, issue_tx/5, issue/4, rotate_row_tx/3, revoke_row_tx/3]).

issue_tx(Conn, OrgId, AppId, Secret) ->
    issue_tx(Conn, OrgId, AppId, Secret, undefined).

issue_tx(Conn, OrgId, AppId, Secret, ExpiresAt) ->
    PreId = enterprise_application_credential_repo:next_id(),
    Prefix = <<"ib_int_", (integer_to_binary(PreId))/binary>>,
    case
        enterprise_application_credential_repo:create_tx(
            Conn, OrgId, AppId, Prefix, Secret, ExpiresAt
        )
    of
        {ok, Row} ->
            {ok, #{
                credential_id => maps:get(<<"id">>, Row),
                credential => <<Prefix/binary, ".", Secret/binary>>,
                expires_at => ExpiresAt
            }};
        {error, Reason} ->
            {error, Reason}
    end.

issue(OrgId, AppId, Secret, ExpiresAt) ->
    case elib_pg:with_tx(fun(C) -> issue_tx(C, OrgId, AppId, Secret, ExpiresAt) end) of
        {rollback, Reason} -> {error, Reason};
        Result -> Result
    end.

rotate_row_tx(Conn, OrgId, OldCredId) ->
    {ok, _} = enterprise_application_credential_repo:lock_tx(Conn, OrgId, OldCredId),
    case enterprise_application_credential_repo:find_by_id_tx(Conn, OldCredId) of
        {ok, Row} ->
            AppId = maps:get(<<"application_id">>, Row),
            CredOrg = maps:get(<<"organization_id">>, Row),
            case enterprise_credential_revision:prepare_revoke_tx(Conn, application, OldCredId) of
                ok ->
                    NewSecret = binary:encode_hex(crypto:strong_rand_bytes(32), lowercase),
                    case issue_tx(Conn, OrgId, AppId, NewSecret, undefined) of
                        {ok, _} = Ok ->
                            case
                                enterprise_application_credential_repo:revoke_tx(
                                    Conn, CredOrg, OldCredId
                                )
                            of
                                ok -> Ok;
                                {error, Reason} -> throw({rollback, Reason})
                            end;
                        Error ->
                            Error
                    end;
                {error, Reason} ->
                    throw({rollback, Reason})
            end;
        {error, Reason} ->
            {error, Reason}
    end.

revoke_row_tx(Conn, OrgId, CredId) ->
    {ok, _} = enterprise_application_credential_repo:lock_tx(Conn, OrgId, CredId),
    case enterprise_application_credential_repo:find_by_id_tx(Conn, CredId) of
        {ok, Row} ->
            case enterprise_credential_revision:prepare_revoke_tx(Conn, application, CredId) of
                ok ->
                    enterprise_application_credential_repo:revoke_tx(
                        Conn, maps:get(<<"organization_id">>, Row), CredId
                    );
                {error, _} = Error ->
                    Error
            end;
        {error, Reason} ->
            {error, Reason}
    end.
