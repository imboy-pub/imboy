-module(enterprise_integration_binding_logic).
-moduledoc "Internal initiation and Admin-governed organization binding lifecycle.".

-export([request/4, list/5, change/5]).

-define(REPO, enterprise_integration_org_binding_repo).
-define(PATH, <<"/api/internal/v1/integration/bindings">>).

request(Ctx, Header, Params, Key) ->
    tx(fun(C) -> request_tx(C, Ctx, Header, Params, Key) end).

request_tx(
    C,
    #{
        authentication := hmac,
        source_kind := integration_system,
        source_id := SystemId,
        credential_id := CredentialId,
        correlation_id := CorrelationId
    } = Ctx,
    Header,
    #{<<"external_organization_id">> := Header} = Params,
    Key
) when
    map_size(Params) =:= 1,
    is_integer(SystemId),
    SystemId > 0,
    is_integer(CredentialId),
    CredentialId > 0,
    is_binary(CorrelationId),
    byte_size(CorrelationId) > 0
->
    case valid_external_id(Header) andalso enterprise_internal_idempotency:valid_key(Key) of
        true ->
            Digest = must(
                enterprise_internal_idempotency:request_digest(<<"POST">>, ?PATH, Params)
            ),
            request_replay(C, Ctx, Header, Key, Digest);
        false ->
            throw({rollback, invalid_request})
    end;
request_tx(_, _, _, _, _) ->
    throw({rollback, invalid_request}).

request_replay(
    C,
    #{
        source_id := SystemId,
        credential_id := CredentialId,
        correlation_id := CorrelationId
    },
    ExternalId,
    Key,
    Digest
) ->
    ok = must(?REPO:lock_live_credential_tx(C, SystemId, CredentialId)),
    case must(?REPO:reserve_replay_tx(C, SystemId, Key, Digest)) of
        {replay, Body} ->
            {ok, replay, Body};
        fresh ->
            {Kind, Row} = must(?REPO:request_tx(C, SystemId, ExternalId)),
            ensure_pending(Row),
            audit_request(C, SystemId, ExternalId, Kind, CorrelationId),
            Binding = #{
                <<"system_id">> => integer_to_binary(SystemId),
                <<"external_organization_id">> => ExternalId,
                <<"binding_state">> => <<"pending">>,
                <<"requested_at">> => maps:get(<<"created_at">>, Row)
            },
            Body = jsone:encode(#{<<"binding">> => Binding}),
            _ = must(?REPO:finish_replay_tx(C, SystemId, Key, Body)),
            {ok, fresh, Body}
    end.

ensure_pending(#{<<"revoked_at">> := null, <<"confirmed_at">> := null}) -> ok;
ensure_pending(_) -> throw({rollback, resource_conflict}).

audit_request(C, SystemId, ExternalId, inserted, CorrelationId) ->
    audit(
        C,
        null,
        SystemId,
        ExternalId,
        <<"integration_binding_requested">>,
        <<"enterprise_integration_system">>,
        null,
        #{},
        #{<<"binding_state">> => <<"pending">>},
        CorrelationId
    );
audit_request(_, _, _, existing, _) ->
    ok.

list(SystemId, OrgId, State, Page, Size) when
    is_integer(Page), Page >= 1, Page =< 1000, is_integer(Size), Size >= 1, Size =< 100
->
    case valid_list(SystemId, OrgId, State) of
        true ->
            tx(fun(C) ->
                Result = must(?REPO:list_tx(C, SystemId, OrgId, State, Page, Size)),
                Items = [project(Row) || Row <- maps:get(<<"items">>, Result)],
                {ok, Result#{<<"items">> => Items}}
            end);
        false ->
            {error, invalid_request}
    end;
list(_, _, _, _, _) ->
    {error, invalid_request}.

valid_list(SystemId, OrgId, State) ->
    (valid_id(SystemId) orelse SystemId =:= null) andalso
        (valid_id(OrgId) orelse OrgId =:= null) andalso
        (valid_id(SystemId) orelse valid_id(OrgId)) andalso
        lists:member(State, [null, <<"pending">>, <<"confirmed">>, <<"disabled">>, <<"revoked">>]).

change(SystemId, ExternalId, Action, Input, AdmId) ->
    tx(fun(C) -> change_tx(C, SystemId, ExternalId, Action, Input, AdmId) end).

change_tx(C, SystemId, ExternalId, Action, Input, AdmId) ->
    case valid_id(SystemId) andalso valid_id(AdmId) andalso valid_external_id(ExternalId) of
        true -> change_valid(C, SystemId, ExternalId, Action, Input, AdmId);
        false -> throw({rollback, invalid_request})
    end.

change_valid(C, SystemId, ExternalId, Action, Input, AdmId) ->
    validate_action(C, Action, Input),
    Before = must(?REPO:lock_tx(C, SystemId, ExternalId)),
    case {Action, state(Before)} of
        {revoke, <<"revoked">>} ->
            {ok, unchanged};
        {_, S} ->
            check_change(Action, S, Input, Before),
            ok = must(enterprise_binding_revision:prepare_tx(C, SystemId, ExternalId)),
            {Name, After} = apply_change(C, SystemId, ExternalId, Action, Input, AdmId, S),
            OrgId = maps:get(<<"organization_id">>, After),
            case OrgId of
                null ->
                    ok;
                _ ->
                    ok = must(
                        enterprise_directory_source_repo:sync_binding_projection_tx(
                            C, SystemId, ExternalId, OrgId, AdmId
                        )
                    )
            end,
            %% D-05：「来源停用=撤本源 grant」。绑定 disable/revoke 后该来源
            %% 授予的 admin 必须立即失效（撤销 containment 动作要真正 containment）。
            ok = maybe_revoke_source_roles(C, SystemId, Action, Input, After),
            audit(
                C,
                maps:get(<<"organization_id">>, After),
                SystemId,
                ExternalId,
                Name,
                <<"platform_admin">>,
                AdmId,
                audit_state(Before),
                audit_state(After),
                binary:encode_hex(crypto:strong_rand_bytes(16), lowercase)
            ),
            {ok, changed}
    end.

validate_action(C, confirm, #{organization_id := OrgId, owner_user_id := OwnerId}) when
    is_integer(OrgId),
    OrgId > 0,
    OrgId =< 9223372036854775807,
    is_integer(OwnerId),
    OwnerId > 0,
    OwnerId =< 9223372036854775807
->
    verify_owner(C, OrgId, OwnerId);
validate_action(_, enable, #{enabled := Enabled}) when is_boolean(Enabled) -> ok;
validate_action(_, expires, #{authorization_expires_at := Expiry}) ->
    case valid_expiry(Expiry) of
        true -> ok;
        false -> throw({rollback, invalid_request})
    end;
validate_action(_, revoke, #{}) ->
    ok;
validate_action(_, _, _) ->
    throw({rollback, invalid_request}).

verify_owner(C, OrgId, OwnerId) ->
    %% SHARE stabilizes ownership and status while remaining compatible with
    %% the audit FK's KEY SHARE in concurrent binding-state transitions.
    case organization_member_repo:find_organization_for_share_tx(C, OrgId, <<"owner_id,status">>) of
        {ok, #{<<"owner_id">> := OwnerId, <<"status">> := <<"active">>}} ->
            case organization_member_repo:find_active_for_share_tx(C, OrgId, OwnerId, <<"role">>) of
                {ok, #{<<"role">> := <<"owner">>}} -> ok;
                {error, Reason} when Reason =/= not_found -> throw({rollback, Reason});
                _ -> throw({rollback, owner_verification_failed})
            end;
        {error, Reason} when Reason =/= not_found -> throw({rollback, Reason});
        _ ->
            throw({rollback, owner_verification_failed})
    end.

check_change(revoke, _, _, _) ->
    ok;
check_change(Action, State, Input, Row) ->
    Version = maps:get(expected_version, Input, undefined),
    case maps:get(<<"configuration_version">>, Row) of
        Version -> check_state(Action, State);
        _ when is_integer(Version), Version > 0 -> throw({rollback, version_conflict});
        _ -> throw({rollback, invalid_request})
    end.

check_state(confirm, <<"pending">>) ->
    ok;
check_state(Action, <<"pending">>) when Action =/= confirm ->
    throw({rollback, invalid_request});
check_state(Action, State) when
    Action =/= confirm,
    State =:= <<"confirmed">> orelse State =:= <<"disabled">>
->
    ok;
check_state(_, _) ->
    throw({rollback, binding_conflict}).

apply_change(C, Sys, Ext, confirm, Input, AdmId, _) ->
    Org = maps:get(organization_id, Input),
    Owner = maps:get(owner_user_id, Input),
    {<<"integration_binding_confirmed">>, must(?REPO:confirm_tx(C, Sys, Ext, AdmId, Org, Owner))};
apply_change(C, Sys, Ext, enable, #{enabled := Enabled}, AdmId, _) ->
    Action =
        case Enabled of
            true -> <<"integration_binding_enabled">>;
            false -> <<"integration_binding_disabled">>
        end,
    {Action, must(?REPO:set_enabled_tx(C, Sys, Ext, AdmId, Enabled))};
apply_change(C, Sys, Ext, expires, #{authorization_expires_at := Expiry}, AdmId, _) ->
    {<<"integration_binding_expired_set">>, must(?REPO:set_expires_tx(C, Sys, Ext, AdmId, Expiry))};
apply_change(C, Sys, Ext, revoke, _, AdmId, State) ->
    Name =
        case State of
            <<"pending">> -> <<"integration_binding_rejected">>;
            _ -> <<"integration_binding_revoked">>
        end,
    {Name, must(?REPO:revoke_tx(C, Sys, Ext, AdmId))}.

state(#{<<"revoked_at">> := Revoked}) when Revoked =/= null -> <<"revoked">>;
state(#{<<"confirmed_at">> := null}) -> <<"pending">>;
state(#{<<"enabled">> := false}) -> <<"disabled">>;
state(_) -> <<"confirmed">>.

%% 绑定 disable/revoke 时撤销该来源在本组织的全部活跃 grant（D-05）。
maybe_revoke_source_roles(C, SystemId, revoke, _Input, After) ->
    revoke_source_roles(C, SystemId, maps:get(<<"organization_id">>, After), <<"binding_revoked">>);
maybe_revoke_source_roles(C, SystemId, enable, #{enabled := false}, After) ->
    revoke_source_roles(
        C, SystemId, maps:get(<<"organization_id">>, After), <<"binding_disabled">>
    );
maybe_revoke_source_roles(_C, _SystemId, _Action, _Input, _After) ->
    ok.

revoke_source_roles(_C, _SystemId, null, _Reason) ->
    ok;
revoke_source_roles(C, SystemId, OrgId, Reason) ->
    _ = must(
        organization_member_role_repo:revoke_source_tx(
            C, OrgId, <<"integration_system">>, SystemId, Reason
        )
    ),
    ok.

audit_state(Row) ->
    (maps:with([<<"enabled">>, <<"authorization_expires_at">>], Row))#{
        <<"binding_state">> => state(Row)
    }.

audit(C, OrgId, SystemId, ExternalId, Action, ActorRole, AdmId, Before, After, CorrelationId) ->
    _ = must(
        enterprise_audit_event_repo:append_tx(C, OrgId, #{
            resource_type => <<"enterprise_integration_org_binding">>,
            resource_id => SystemId,
            action => Action,
            actor_role => ActorRole,
            detail => #{
                <<"source_kind">> => <<"integration_system">>,
                <<"source_id">> => SystemId,
                <<"correlation_id">> => CorrelationId,
                <<"adm_user_id">> => id(AdmId),
                <<"external_organization_id">> => ExternalId,
                <<"before">> => Before,
                <<"after">> => After
            }
        })
    ),
    ok.

project(Row) ->
    Row#{
        <<"system_id">> := id(maps:get(<<"system_id">>, Row)),
        <<"organization_id">> := id(maps:get(<<"organization_id">>, Row))
    }.

id(null) -> null;
id(Id) when is_integer(Id) -> integer_to_binary(Id).

valid_expiry(null) ->
    true;
valid_expiry(Value) when is_binary(Value), byte_size(Value) =< 64 ->
    try calendar:rfc3339_to_system_time(binary_to_list(Value)) of
        _ -> true
    catch
        error:_ -> false
    end;
valid_expiry(_) ->
    false.

valid_id(Id) -> is_integer(Id) andalso Id > 0 andalso Id =< 9223372036854775807.

valid_external_id(Id) when is_binary(Id), byte_size(Id) > 0, byte_size(Id) =< 255 ->
    re:run(Id, <<"[[:cntrl:]]">>, [unicode, {capture, none}]) =:= nomatch;
valid_external_id(_) ->
    false.

must(ok) -> ok;
must({ok, Value}) -> Value;
must({error, Reason}) -> throw({rollback, Reason}).

tx(Fun) ->
    case elib_pg:with_tx(Fun) of
        {rollback, Reason} -> {error, Reason};
        Result -> Result
    end.
