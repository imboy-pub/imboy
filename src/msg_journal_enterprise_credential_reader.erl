-module(msg_journal_enterprise_credential_reader).
-moduledoc """
Verify the credential for a signed enterprise message without PostgreSQL.
Resource authorization and rate admission still apply. The WAL commit
command reserves the nonce and checks the revisions. A business retry
uses a fresh signature and nonce with the same idempotency key.

credential_grant_missing and credential_grant_stale name the two states a
current Journal cannot decide: no live grant, or a grant pinned to
revisions that have since moved. msg_journal_enterprise_credential_warm
re-verifies both against PostgreSQL and republishes. Every other failure
stays a closed gate and never reaches PostgreSQL.
""".

-export([read_verified/2]).

-spec read_verified(map(), pos_integer()) ->
    {ok, map()}
    | {error,
        invalid_credential
        | security_gate_closed
        | credential_grant_missing
        | credential_grant_stale}.
read_verified(
    #{
        method := <<"POST">> = Method,
        path := Path,
        query := Query,
        body := Body,
        headers := Headers
    } = Request,
    Timeout
) when
    is_binary(Path),
    is_binary(Query),
    is_binary(Body),
    is_map(Headers),
    is_integer(Timeout),
    Timeout > 0
->
    case
        {
            enterprise_internal_routes:match(Method, Path),
            enterprise_internal_signature:parse(Headers, erlang:system_time(second))
        }
    of
        {{ok, #{id := RouteId}}, {ok, Signed}} when
            RouteId =:= <<"INT-09">>; RouteId =:= <<"INT-10">>; RouteId =:= <<"INT-50">>
        ->
            verify_scoped_authority(Request, Signed#{headers => Headers}, Timeout);
        _ ->
            {error, invalid_credential}
    end;
read_verified(_, _) ->
    {error, invalid_credential}.

verify_scoped_authority(Request, #{credential_domain := integration_system} = Signed, Timeout) ->
    case enterprise_internal_auth:organization_target(Signed) of
        {ok, _} -> verify_authority(Request, Signed, Timeout);
        _ -> {error, invalid_credential}
    end.

verify_authority(Request, Signed, Timeout) ->
    Deadline = erlang:monotonic_time(millisecond) + Timeout,
    try
        Tenant = configured_tenant(),
        {ok, Key} = require_key(msg_journal_enterprise_credential:wire_key(Signed)),
        case msg_journal_route:expiring_grant(Tenant, {read, Key}, remaining(Deadline)) of
            {ok, {grant, Expires, Value}, _} ->
                verify_grant(Tenant, Key, Request, Signed, Expires, Value, Deadline);
            {ok, missing, _} ->
                {error, credential_grant_missing};
            _ ->
                {error, security_gate_closed}
        end
    catch
        throw:security_gate_closed -> {error, security_gate_closed};
        error:undef -> {error, security_gate_closed}
    end.

verify_grant(
    Tenant,
    Key,
    Request,
    Signed,
    Expires,
    Value,
    Deadline
) ->
    case Value of
        <<7, _/binary>> ->
            %% Pre-Root wire grants (v7) are not trusted: force one PostgreSQL
            %% re-admission so retired keys cannot be resurrected from the
            %% Journal cache; keys still valid refresh to v8.
            {error, credential_grant_stale};
        _ ->
            verify_grant_v8(
                Tenant, Key, Request, Signed, Expires, Value, Deadline
            )
    end.

verify_grant_v8(
    Tenant,
    Key,
    #{method := Method, path := Path, query := Query, body := Body} = Request,
    Signed,
    Expires,
    Value,
    Deadline
) ->
    case
        msg_journal_enterprise_credential:open_wire(
            Signed, Expires, Value, erlang:system_time(millisecond)
        )
    of
        {ok, Binding, #{signing_secret := Secret} = Grant, Epoch, Revision, SourceRevision,
            OrgRevision, OrgFence, Selection} ->
            case enterprise_internal_signature:verify(Secret, Method, Path, Query, Body, Signed) of
                true ->
                    Canonical = enterprise_internal_signature:canonical(
                        Method, Path, Query, Body, Signed
                    ),
                    Digest = crypto:hash(sha256, Canonical),
                    Fingerprint =
                        case enterprise_internal_request:signed_message_fingerprint(Request) of
                            {ok, FingerprintValue} -> FingerprintValue;
                            _ -> throw(security_gate_closed)
                        end,
                    Evidence = #{
                        nonce_epoch => Epoch,
                        grant_key => Key,
                        message_fingerprint => Fingerprint,
                        grant_digest => crypto:hash(sha256, Value),
                        canonical_request_sha256 => Digest
                    },
                    current_authority(
                        Tenant,
                        Binding,
                        Grant,
                        Signed,
                        {Revision, SourceRevision, OrgRevision, OrgFence, Selection},
                        Evidence,
                        Deadline
                    );
                false ->
                    {error, invalid_credential}
            end;
        {error, security_gate_closed} = Error ->
            Error;
        {error, _} ->
            {error, invalid_credential}
    end.

current_authority(
    Tenant,
    #{credential_domain := Domain, credential_id := Id, organization_id := Org} = Binding,
    #{expires_at_ms := Expires, source_id := Source} = Grant,
    #{headers := Headers, nonce := Nonce, seconds := Seconds},
    {Revision, SourceRevision, OrgRevision, OrgFence, Selection},
    #{nonce_epoch := Epoch} = Evidence,
    Deadline
) ->
    case msg_journal_enterprise_nonce:check_ready_epoch(Epoch, remaining(Deadline)) of
        ok ->
            Key = enterprise_credential_revision:key(Domain, Id),
            SourceKey = enterprise_source_revision:key(Domain, Source),
            OrgKey = msg_journal_organization_lifecycle_revision:key(Org),
            {SelectionMode, SelectionRules} = selection_rules(Selection),
            Rules =
                [
                    {Key, Revision, <<1>>},
                    {SourceKey, SourceRevision, <<1>>},
                    {OrgKey, OrgRevision, <<"active">>}
                    | organization_revisions(Domain, Source, Org, Headers, OrgFence)
                ] ++ SelectionRules,
            case check_revisions(Tenant, Rules, Deadline) of
                ok ->
                    Witness = Evidence#{
                        credential_domain => Domain,
                        organization_id => Org,
                        organization_selection => SelectionMode,
                        nonce_key => msg_journal_enterprise_nonce:nonce_key(Domain, Id, Nonce),
                        signed_at_ms => Seconds * 1000
                    },
                    current_witness(Headers, Binding, Grant, Rules, Expires, Witness);
                Error ->
                    Error
            end;
        Error ->
            Error
    end.

selection_rules(0) ->
    {explicit, []};
selection_rules(Revision) ->
    {implicit, [
        {
            enterprise_application_directory_revision:availability_key(),
            Revision,
            <<"organization-availability-v1">>
        }
    ]}.

organization_revisions(integration_system, Source, Org, Headers, {Revision, Expiry}) ->
    External = maps:get(<<"x-imboy-organization">>, Headers),
    [{enterprise_binding_revision:key(Source, External), Revision, <<1, Org:64, Expiry:64>>}].

check_revisions(Tenant, Rules, Deadline) ->
    Keys = [Key || {Key, _, _} <- Rules],
    case
        msg_journal_route:request(revision_fence, [Tenant, {read_many, Keys}, remaining(Deadline)])
    of
        {ok, {ok, Values}, _} -> match_revisions(Rules, Values);
        _ -> {error, security_gate_closed}
    end.

match_revisions([], _) ->
    ok;
match_revisions([{Key, Revision, Value} | Rest], Values) ->
    case maps:get(Key, Values, missing) of
        {resolved, Revision, Value} -> match_revisions(Rest, Values);
        %% The grant pins a revision that has since moved (credential, source,
        %% organization, directory or availability). Only PostgreSQL knows
        %% whether the credential is still entitled: hand the decision back.
        {resolved, _, _} -> {error, credential_grant_stale};
        _ -> {error, security_gate_closed}
    end.

current_witness(Headers, Binding, Grant, Revisions, Expires, Evidence) ->
    Now = erlang:system_time(millisecond),
    case {Now < Expires, enterprise_internal_signature:parse(Headers, Now div 1000)} of
        {true, {ok, _}} ->
            {ok, Evidence#{
                binding => Binding,
                grant => maps:remove(signing_secret, Grant),
                authority_revisions => Revisions
            }};
        _ ->
            {error, invalid_credential}
    end.

configured_tenant() ->
    case application:get_env(imboy, journal_lease_tenant) of
        {ok, {dedicated, Tenant}} when
            is_binary(Tenant),
            byte_size(Tenant) > 0,
            byte_size(Tenant) =< 128
        ->
            Tenant;
        _ ->
            throw(security_gate_closed)
    end.

require_key({ok, _} = Key) -> Key;
require_key(_) -> throw(security_gate_closed).

remaining(Deadline) ->
    case Deadline - erlang:monotonic_time(millisecond) of
        Left when Left > 0 -> Left;
        _ -> throw(security_gate_closed)
    end.
