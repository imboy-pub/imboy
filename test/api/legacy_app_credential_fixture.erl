%% Test-only fixture for historical application credential rows.
%% R10 retired the product issuance path and its credential domain; this helper
%% seeds legacy datastore rows directly with raw SQL (neutral retired-form
%% prefix, same <id>.<secret> shape) so rejection/retirement assertions can
%% still exercise real credential rows. Never used by product code.
-module(legacy_app_credential_fixture).

-export([issue_tx/4, issue_tx/5, issue/4, rotate_row_tx/3, revoke_row_tx/3]).

issue_tx(Conn, OrgId, AppId, Secret) ->
    issue_tx(Conn, OrgId, AppId, Secret, undefined).

issue_tx(Conn, OrgId, AppId, Secret, ExpiresAt) when
    is_binary(Secret), byte_size(Secret) > 0
->
    PreId = enterprise_application_credential_repo:next_id(),
    %% Neutral stand-in prefix for the retired domain (same locator shape); the
    %% literal retired byte sequence is banned from the delivery tree.
    Prefix = <<"r10legacy_", (integer_to_binary(PreId))/binary>>,
    Digest = binary:encode_hex(crypto:hash(sha256, Secret), lowercase),
    %% Opaque historical AEAD-material shape (never used for auth after R10;
    %% single-domain parse accepts only the live system prefix).
    Opaque = binary:encode_hex(crypto:strong_rand_bytes(32), lowercase),
    ExpiresParam =
        case ExpiresAt of
            undefined -> null;
            Bin when is_binary(Bin) -> Bin
        end,
    Sql = <<
        "INSERT INTO enterprise_application_credential "
        "(id, organization_id, application_id, credential_prefix, secret_digest, "
        " signing_secret_enc, status, expires_at, created_at) "
        "VALUES ($1, $2, $3, $4, $5, $6, 'active', $7::timestamptz, CURRENT_TIMESTAMP) "
        "RETURNING id"
    >>,
    case elib_pg:query(Conn, Sql, [PreId, OrgId, AppId, Prefix, Digest, Opaque, ExpiresParam]) of
        {ok, [Row | _]} ->
            {ok, #{
                credential_id => maps:get(<<"id">>, Row),
                credential => <<Prefix/binary, ".", Secret/binary>>,
                expires_at => ExpiresAt
            }};
        {ok, []} ->
            {error, insert_empty_result};
        {error, Reason} ->
            {error, Reason}
    end;
issue_tx(_, _, _, _, _) ->
    {error, invalid_secret}.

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
                            case revoke_tx(Conn, CredOrg, OldCredId) of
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
                    revoke_tx(Conn, maps:get(<<"organization_id">>, Row), CredId);
                {error, _} = Error ->
                    Error
            end;
        {error, Reason} ->
            {error, Reason}
    end.

revoke_tx(Conn, OrgId, Id) when
    (is_integer(OrgId) orelse OrgId =:= null), is_integer(Id)
->
    Sql = <<
        "UPDATE enterprise_application_credential "
        "SET status = 'revoked', revoked_at = CURRENT_TIMESTAMP "
        "WHERE organization_id IS NOT DISTINCT FROM $1 AND id = $2 AND status = 'active' "
        "RETURNING id"
    >>,
    case elib_pg:query(Conn, Sql, [OrgId, Id]) of
        {ok, [_Row | _]} ->
            ok;
        {ok, []} ->
            case enterprise_application_credential_repo:find_tx(Conn, OrgId, Id) of
                {ok, _} -> {error, not_active};
                {error, not_found} -> {error, not_found};
                {error, Reason} -> {error, Reason}
            end;
        {error, Reason} ->
            {error, Reason}
    end;
revoke_tx(_Conn, OrgId, _Arg3) when not is_integer(OrgId), OrgId =/= null ->
    {error, {invalid_organization_id, OrgId}}.
