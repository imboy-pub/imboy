-module(msg_journal_enterprise_credential).
-moduledoc """
Encode PG-verified enterprise signing material for a bounded Journal grant.
Callers must verify current authority before sealing or using a grant.
The codec only authenticates the stored material and its binding.
""".

-export([key/1, seal/3, open/4, wire_key/1, seal_wire/8, open_wire/4]).

-define(MAX_INT, 16#7fffffffffffffff).
-define(MAX_TTL_MS, 36000000).
-define(MAX_VALUE_SIZE, 256).
-define(KEY_PURPOSE, <<"imboy:enterprise-credential:journal-aead:v1">>).

-type domain() :: application | integration_system.
-type binding() :: #{
    credential_domain := domain(),
    credential_id := pos_integer(),
    organization_id := pos_integer()
}.
-type grant() :: #{
    source_id := pos_integer(),
    principal_user_id := pos_integer() | null,
    application_organization_id => pos_integer(),
    signing_secret := binary(),
    expires_at_ms := pos_integer()
}.
-type error_reason() :: invalid_grant | expired | security_gate_closed.
-type wire() :: #{
    credential_domain := domain(), prefix := binary(), headers := map(), term() => term()
}.

-spec key(binding()) -> {ok, binary()} | {error, error_reason()}.
key(Binding) ->
    case scope(Binding) of
        {ok, Scope} ->
            {ok, <<"enterprise-credential:v1:", (crypto:hash(sha256, Scope))/binary>>};
        Error ->
            Error
    end.

-spec seal(binding(), grant(), non_neg_integer()) -> {ok, binary()} | {error, error_reason()}.
seal(#{credential_domain := Domain} = Binding, #{expires_at_ms := Expires} = Grant, Now) ->
    seal_bound(Binding, Domain, Expires, Grant, Now);
seal(_, _, _) ->
    {error, invalid_grant}.

seal_bound(Binding, Domain, Expires, Grant, Now) ->
    case {deadline(Expires, Now), encode(Domain, Grant)} of
        {ok, {ok, Plain}} ->
            with_key(postgre_aes_key, Binding, Expires, fun(Key) ->
                case elib_cipher:aes_gcm_encrypt(Plain, Key) of
                    {ok, Value} when byte_size(Value) =< ?MAX_VALUE_SIZE -> {ok, Value};
                    _ -> {error, security_gate_closed}
                end
            end);
        {{error, _} = Error, _} ->
            Error;
        _ ->
            {error, invalid_grant}
    end.

-spec open(binding(), pos_integer(), binary(), non_neg_integer()) ->
    {ok, grant()} | {error, error_reason()}.
open(#{credential_domain := Domain} = Binding, Expires, Value, Now) when
    is_binary(Value), byte_size(Value) > 0, byte_size(Value) =< ?MAX_VALUE_SIZE
->
    open_bound(Binding, Domain, Expires, Value, Now);
open(_, _, _, _) ->
    {error, invalid_grant}.

open_bound(Binding, Domain, Expires, Value, Now) ->
    case deadline(Expires, Now) of
        ok ->
            with_key(postgre_aes_key, Binding, Expires, fun(Key) ->
                case elib_cipher:aes_gcm_decrypt(Value, Key) of
                    {ok, Plain} -> decode(Domain, Expires, Plain);
                    _ -> open_previous(Binding, Domain, Expires, Value)
                end
            end);
        Error ->
            Error
    end.

%% A locator identifies the original wire credential and organization, not
%% the independently allocated database identifiers in the verified context.
-spec wire_key(wire()) -> {ok, binary()} | {error, error_reason()}.
wire_key(Signed) ->
    case {wire_locator(Signed), tenant()} of
        {{ok, Locator}, {ok, Tenant}} ->
            Key = crypto:hash(sha256, term_to_binary({Tenant, Locator}, [deterministic])),
            {ok, <<"enterprise-credential-wire:v1:", Key/binary>>};
        {{error, _} = Error, _} ->
            Error;
        {_, Error} ->
            Error
    end.

%% Ctx and Secret come only from the trusted PG authority callback.
-spec seal_wire(
    wire(),
    map(),
    binary(),
    pos_integer(),
    non_neg_integer(),
    pos_integer(),
    pos_integer(),
    pos_integer()
) ->
    {ok, binary()} | {error, error_reason()}.
seal_wire(
    Signed,
    #{
        authentication := hmac,
        source_kind := Domain,
        source_id := Source,
        credential_id := Credential,
        organization_id := Organization,
        principal_user_id := Principal,
        organization_revision := OrgRevision
    } = Ctx,
    Secret,
    Expires,
    Now,
    Epoch,
    Revision,
    SourceRevision
) when
    is_integer(OrgRevision),
    OrgRevision > 0,
    OrgRevision =< ?MAX_INT,
    is_integer(Epoch),
    Epoch > 0,
    Epoch =< ?MAX_INT,
    is_integer(Revision),
    Revision > 0,
    Revision =< ?MAX_INT,
    is_integer(SourceRevision),
    SourceRevision > 0,
    SourceRevision =< ?MAX_INT
->
    case {wire_locator(Signed), wire_org_revision(Domain, Ctx, Expires)} of
        {
            {ok, {wire_v1, Domain, _, _} = Locator},
            {ok, {BindingRevision, BindingExpiry} = OrgFence}
        } ->
            Binding = #{
                credential_domain => Domain,
                credential_id => Credential,
                organization_id => Organization
            },
            Grant = maps:merge(maps:with([application_organization_id], Ctx), #{
                source_id => Source,
                principal_user_id => Principal,
                signing_secret => Secret,
                expires_at_ms => Expires
            }),
            Selection = maps:get(organization_selection_revision, Ctx, 0),
            case valid_selection(Domain, Locator, Grant, Selection) of
                true ->
                    Scope = {
                        {Locator, Epoch, Revision, SourceRevision, OrgRevision, OrgFence,
                            Selection},
                        Binding
                    },
                    case seal_bound(Scope, Domain, Expires, Grant, Now) of
                        {ok, Cipher} ->
                            Header =
                                <<8, Credential:64, Organization:64, Epoch:64, Revision:64,
                                    SourceRevision:64, OrgRevision:64, BindingRevision:64,
                                    BindingExpiry:64, Selection:64>>,
                            wire_envelope(Header, base64:decode(Cipher));
                        Error ->
                            Error
                    end;
                false ->
                    {error, invalid_grant}
            end;
        _ ->
            {error, invalid_grant}
    end;
seal_wire(_, _, _, _, _, _, _, _) ->
    {error, invalid_grant}.

wire_org_revision(Domain, #{organization_binding := {Revision, Expiry}}, Expires) ->
    validate_org_revision(Domain, Revision, Expiry, Expires);
wire_org_revision(_, _, _) ->
    {error, invalid_grant}.

valid_selection(
    application,
    {wire_v1, application, _, absent},
    #{application_organization_id := null},
    Selection
) ->
    is_integer(Selection) andalso Selection > 0 andalso Selection =< ?MAX_INT;
valid_selection(_, _, _, Selection) ->
    Selection =:= 0.

validate_org_revision(Domain, Revision, Expiry, Expires) when
    (Domain =:= application orelse Domain =:= integration_system),
    is_integer(Revision),
    Revision > 0,
    Revision =< ?MAX_INT,
    is_integer(Expiry),
    Expiry >= 0,
    Expiry =< ?MAX_INT,
    (Expiry =:= 0 orelse Expires =< Expiry)
->
    {ok, {Revision, Expiry}};
validate_org_revision(_, _, _, _) ->
    {error, invalid_grant}.

wire_envelope(Header, Cipher) when byte_size(Header) + byte_size(Cipher) =< ?MAX_VALUE_SIZE ->
    {ok, <<Header/binary, Cipher/binary>>};
wire_envelope(_, _) ->
    {error, security_gate_closed}.

%% The outer identifiers become authoritative only after AEAD verification.
-spec open_wire(wire(), pos_integer(), binary(), non_neg_integer()) ->
    {ok, binding(), grant(), pos_integer(), pos_integer(), pos_integer(), pos_integer(),
        {non_neg_integer(), non_neg_integer()}, non_neg_integer()}
    | {error, error_reason()}.
open_wire(
    Signed,
    Expires,
    <<8, Credential:64, Organization:64, Epoch:64, Revision:64, SourceRevision:64, OrgRevision:64,
        BindingRevision:64, BindingExpiry:64, Selection:64, Cipher/binary>> = Value,
    Now
) when
    byte_size(Cipher) > 0,
    byte_size(Value) =< ?MAX_VALUE_SIZE,
    Epoch > 0,
    Epoch =< ?MAX_INT,
    Revision > 0,
    Revision =< ?MAX_INT,
    SourceRevision > 0,
    SourceRevision =< ?MAX_INT,
    OrgRevision > 0,
    OrgRevision =< ?MAX_INT
->
    case wire_locator(Signed) of
        {ok, {wire_v1, Domain, _, _} = Locator} ->
            case validate_org_revision(Domain, BindingRevision, BindingExpiry, Expires) of
                {ok, OrgFence} ->
                    Binding = #{
                        credential_domain => Domain,
                        credential_id => Credential,
                        organization_id => Organization
                    },
                    Scope = {
                        {Locator, Epoch, Revision, SourceRevision, OrgRevision, OrgFence,
                            Selection},
                        Binding
                    },
                    case open_bound(Scope, Domain, Expires, base64:encode(Cipher), Now) of
                        {ok, Grant} ->
                            case valid_selection(Domain, Locator, Grant, Selection) of
                                true ->
                                    {ok, Binding, Grant, Epoch, Revision, SourceRevision,
                                        OrgRevision, OrgFence, Selection};
                                false ->
                                    {error, invalid_grant}
                            end;
                        Error ->
                            Error
                    end;
                Error ->
                    Error
            end;
        Error ->
            Error
    end;
open_wire(_, _, _, _) ->
    {error, invalid_grant}.

wire_locator(#{credential_domain := Domain, prefix := Prefix, headers := Headers}) when
    is_map(Headers)
->
    case {prefix_digits(Domain, Prefix), maps:find(<<"x-imboy-organization">>, Headers)} of
        {true, error} ->
            {ok, {wire_v1, Domain, Prefix, absent}};
        {true, {ok, Organization}} when is_binary(Organization), byte_size(Organization) =< 255 ->
            {ok, {wire_v1, Domain, Prefix, {present, Organization}}};
        _ ->
            {error, invalid_grant}
    end;
wire_locator(_) ->
    {error, invalid_grant}.

prefix_digits(application, <<"ib_int_", Digits/binary>>) -> digits(Digits);
prefix_digits(integration_system, <<"ibs_", Digits/binary>>) -> digits(Digits);
prefix_digits(_, _) -> false.

digits(Digits) when byte_size(Digits) > 0, byte_size(Digits) =< 24 ->
    lists:all(fun(Byte) -> Byte >= $0 andalso Byte =< $9 end, binary_to_list(Digits));
digits(_) ->
    false.

scope({Locator, Binding}) ->
    case scope(Binding) of
        {ok, Scope} -> {ok, term_to_binary({Locator, Scope}, [deterministic])};
        Error -> Error
    end;
scope(#{credential_domain := Domain, credential_id := Credential, organization_id := Organization}) when
    (Domain =:= application orelse Domain =:= integration_system),
    is_integer(Credential),
    Credential > 0,
    Credential =< ?MAX_INT,
    is_integer(Organization),
    Organization > 0,
    Organization =< ?MAX_INT
->
    case tenant() of
        {ok, Tenant} ->
            {ok, term_to_binary({Tenant, Domain, Credential, Organization}, [deterministic])};
        Error ->
            Error
    end;
scope(_) ->
    {error, invalid_grant}.

tenant() ->
    case application:get_env(imboy, journal_lease_tenant) of
        {ok, {dedicated, Tenant}} when
            is_binary(Tenant), byte_size(Tenant) > 0, byte_size(Tenant) =< 128
        ->
            {ok, Tenant};
        _ ->
            {error, security_gate_closed}
    end.

open_previous(Binding, Domain, Expires, Value) ->
    case
        with_key(postgre_aes_key_old, Binding, Expires, fun(Key) ->
            case elib_cipher:aes_gcm_decrypt(Value, Key) of
                {ok, Plain} -> decode(Domain, Expires, Plain);
                _ -> {error, invalid_grant}
            end
        end)
    of
        {ok, _} = Result -> Result;
        _ -> {error, invalid_grant}
    end.

with_key(KeyName, Binding, Expires, Use) ->
    case {scope(Binding), root_key(config_ds:env(KeyName, <<>>))} of
        {{ok, Scope}, {ok, Root}} ->
            DomainKey = crypto:mac(hmac, sha256, Root, ?KEY_PURPOSE),
            Use(crypto:mac(hmac, sha256, DomainKey, <<Expires:64, Scope/binary>>));
        {{error, _} = Error, _} ->
            Error;
        _ ->
            {error, security_gate_closed}
    end.

root_key(Key) when is_binary(Key), byte_size(Key) >= 32 -> {ok, Key};
root_key(Key) when is_list(Key) ->
    try
        root_key(iolist_to_binary(Key))
    catch
        error:badarg -> error
    end;
root_key(_) ->
    error.

deadline(Expires, Now) when
    is_integer(Expires),
    Expires > 0,
    Expires =< ?MAX_INT,
    is_integer(Now),
    Now >= 0,
    Now =< ?MAX_INT
->
    if
        Now >= Expires -> {error, expired};
        Expires - Now > ?MAX_TTL_MS -> {error, invalid_grant};
        true -> ok
    end;
deadline(_, _) ->
    {error, invalid_grant}.

encode(
    Domain, #{source_id := Source, principal_user_id := Principal, signing_secret := Secret} = Grant
) when
    is_integer(Source),
    Source > 0,
    Source =< ?MAX_INT,
    is_binary(Secret),
    byte_size(Secret) >= 32,
    byte_size(Secret) =< 96
->
    case {Domain, Principal, maps:get(application_organization_id, Grant, undefined)} of
        {application, null, null} ->
            {ok, <<1, Source:64, 0:64, 0:64, Secret/binary>>};
        {application, null, Home} when is_integer(Home), Home > 0, Home =< ?MAX_INT ->
            {ok, <<1, Source:64, 0:64, Home:64, Secret/binary>>};
        {application, User, Home} when
            is_integer(User),
            User > 0,
            User =< ?MAX_INT,
            is_integer(Home),
            Home > 0,
            Home =< ?MAX_INT
        ->
            {ok, <<1, Source:64, User:64, Home:64, Secret/binary>>};
        {integration_system, null, undefined} ->
            {ok, <<1, Source:64, 0:64, 0:64, Secret/binary>>};
        _ ->
            {error, invalid_grant}
    end;
encode(_, _) ->
    {error, invalid_grant}.

decode(Domain, Expires, <<1, Source:64, Principal:64, Home:64, Secret/binary>>) ->
    Grant = #{
        source_id => Source,
        principal_user_id =>
            case Principal of
                0 -> null;
                _ -> Principal
            end,
        signing_secret => Secret,
        expires_at_ms => Expires
    },
    Decoded =
        case Domain of
            application when Home =:= 0 -> Grant#{application_organization_id => null};
            application -> Grant#{application_organization_id => Home};
            integration_system when Home =:= 0 -> Grant;
            _ -> #{}
        end,
    case encode(Domain, Decoded) of
        {ok, _} -> {ok, Decoded};
        Error -> Error
    end;
decode(_, _, _) ->
    {error, invalid_grant}.
