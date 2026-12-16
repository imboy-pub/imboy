-module(enterprise_oa_login_logic).
-moduledoc "OA inbound login: verified source tickets, PKCE and explicit account association.".
-export([issue/2, exchange/1, link/4, register/1, validate_issue/1, pkce/1]).

issue(Ctx, P) ->
    case validate_issue(P) of
        ok ->
            transaction(fun(C) ->
                case source(Ctx) of
                    {application, App} ->
                        Cred = maps:get(credential_id, Ctx),
                        _ = must(authority(C, Ctx)),
                        Ticket = random_token(),
                        _ = must(
                            enterprise_oa_login_repo:issue_tx(
                                C,
                                digest(Ticket),
                                App,
                                Cred,
                                maps:get(<<"external_user_id">>, P),
                                {maps:get(<<"intent">>, P), maps:get(<<"code_challenge">>, P)}
                            )
                        ),
                        audit(C, App, <<"oa.login_ticket_issued">>, #{}),
                        _ = must(authority(C, Ctx)),
                        {ok, #{<<"ticket">> => Ticket, <<"expires_in">> => 60}};
                    {integration_system, SysId} ->
                        %% IMBOY_Internal_API_ROOT R05b/R07：INT-44 系统臂——
                        %% binding 决议 org 在签发时冻结进票据行；审计按
                        %% audit_source 双键（BE12）。
                        KeyId = maps:get(credential_id, Ctx),
                        Org = maps:get(organization_id, Ctx),
                        _ = must(authority(C, Ctx)),
                        Ticket = random_token(),
                        _ = must(
                            enterprise_oa_login_repo:issue_system_tx(
                                C,
                                digest(Ticket),
                                SysId,
                                KeyId,
                                Org,
                                {
                                    maps:get(<<"external_user_id">>, P),
                                    maps:get(<<"intent">>, P),
                                    maps:get(<<"code_challenge">>, P)
                                }
                            )
                        ),
                        _ = must(
                            enterprise_audit_event_repo:append_tx(C, Org, #{
                                resource_type => <<"enterprise_integration_system">>,
                                resource_id => SysId,
                                action => <<"oa.login_ticket_issued">>,
                                actor_role => <<"enterprise_integration_system">>,
                                detail =>
                                    (enterprise_internal_auth:audit_detail(Ctx))#{
                                        <<"correlation_id">> =>
                                            maps:get(correlation_id, Ctx, null)
                                    }
                            })
                        ),
                        _ = must(authority(C, Ctx)),
                        {ok, #{<<"ticket">> => Ticket, <<"expires_in">> => 60}}
                end
            end);
        Error ->
            Error
    end.

%% IMBOY_Internal_API_ROOT R05b/R07：认证源唯一读点（audit_source 单点）。
source(Ctx) when is_map(Ctx) ->
    case maps:get(source_kind, Ctx, application) of
        application -> {application, maps:get(application_id, Ctx)};
        integration_system -> {integration_system, maps:get(source_id, Ctx)}
    end.

exchange(P) ->
    transaction(fun(C) ->
        {Row, Digest, Did} = verified_ticket(C, P, <<"issued">>, <<"ticket">>),
        Person = must(person_for(C, Row, maps:get(<<"external_user_id">>, Row))),
        case {maps:get(<<"intent">>, Row), Person} of
            {<<"login">>, [
                #{
                    <<"user_id">> := Uid,
                    <<"status">> := <<"active">>,
                    <<"binding_retired">> := false
                }
            ]} when is_integer(Uid) ->
                Projection = claim(C, Row, Uid),
                complete(C, Row, Digest, Uid, Did, P#{projection_pending => Projection});
            {_, []} ->
                pending(C, Row, Digest, Did);
            {_, [#{<<"status">> := <<"active">>, <<"binding_retired">> := false}]} ->
                pending(C, Row, Digest, Did);
            _ ->
                fail(identity_conflict)
        end
    end).

%% UID/DID/epoch originate only from the authenticated Human token, never JSON.
link(Uid, AuthDid, {Epoch, Expiry}, P) ->
    transaction(fun(C) ->
        {Row, Digest, Did} = verified_ticket(C, P, <<"pending">>, <<"pending_token">>),
        require(
            Did =:= AuthDid andalso is_integer(Epoch) andalso
                is_integer(Expiry) andalso Expiry > erlang:system_time(second)
        ),
        _ = must(enterprise_oa_login_repo:human_tx(C, Uid)),
        #{<<"epoch">> := Current} = must(enterprise_oa_login_repo:epoch_tx(C, Uid)),
        require(Epoch =:= Current),
        {ok, [_]} = require_device(C, Uid, Did),
        Projection = claim(C, Row, Uid),
        require(Expiry > erlang:system_time(second)),
        complete(C, Row, Digest, Uid, Did, P#{projection_pending => Projection})
    end).

register(P) ->
    case maps:get(<<"confirm_create">>, P, false) of
        true ->
            %% Validate before spending allocator resources. Allocation borrows a
            %% separate connection; the create transaction repeats every check.
            case
                transaction(fun(C) ->
                    _ = registration_ticket_tx(C, P),
                    {ok, ready}
                end)
            of
                {ok, ready} ->
                    register_account(P, account_ds:allocate());
                Error ->
                    Error
            end;
        _ ->
            {error, explicit_confirmation_required}
    end.

register_account(_P, {error, Reason}) ->
    {error, Reason};
register_account(P, Account) when is_integer(Account) ->
    transaction(fun(C) ->
        {Row, Digest, Did} = registration_ticket_tx(C, P),
        Uid = must(
            user_repo:create_tx(C, #{
                account => Account,
                nickname => <<>>,
                source => <<"oa_login">>,
                reg_ip => <<>>,
                reg_cosv => <<"oa_login">>,
                password => elib_password:generate(random_token())
            })
        ),
        Projection = claim(C, Row, Uid),
        complete(C, Row, Digest, Uid, Did, P#{projection_pending => Projection})
    end).

registration_ticket_tx(C, P) ->
    {Row, Digest, Did} = verified_ticket(C, P, <<"pending">>, <<"pending_token">>),
    require(maps:get(<<"intent">>, Row) =:= <<"login">>),
    %% Serialize absent identities too; both claim paths take the same App lock.
    _ = lock_source(C, Row),
    Existing = must(person_for(C, Row, maps:get(<<"external_user_id">>, Row))),
    case Existing of
        [] ->
            ok;
        [
            #{
                <<"user_id">> := null,
                <<"binding_retired">> := false,
                <<"status">> := <<"active">>
            }
        ] ->
            ok;
        _ ->
            fail(identity_conflict)
    end,
    {Row, Digest, Did}.

claim(C, Row, Uid) ->
    Person = must(
        enterprise_directory_sync_logic:claim_login_tx(
            C,
            context(Row),
            maps:get(<<"external_user_id">>, Row),
            Uid
        )
    ),
    audit_source(C, Row, <<"oa.identity_linked">>, #{<<"user_id">> => Uid}),
    maps:get(<<"projection_pending">>, Person).

lock_source(C, Row) ->
    must(
        authority(C, context(Row))
    ).

%% IMBOY_Internal_API_ROOT R05b/R07：ticket 行源感知 person 解析。
person_for(C, Row, External) ->
    case maps:get(<<"integration_system_id">>, Row, null) of
        null ->
            enterprise_oa_login_repo:person_tx(
                C, maps:get(<<"application_id">>, Row), External
            );
        SysId ->
            enterprise_oa_login_repo:person_system_tx(C, SysId, External)
    end.

%% IMBOY_Internal_API_ROOT R05b/R07：审计源分派（BE12 audit_source）。
%% App 臂逐字保留；系统臂按 source 双键落 enterprise_integration_system。
audit_source(C, Row, Action, Detail) ->
    case maps:get(<<"integration_system_id">>, Row, null) of
        null ->
            audit(C, maps:get(<<"application_id">>, Row), Action, Detail);
        SysId ->
            _ = must(
                enterprise_audit_event_repo:append_tx(
                    C, maps:get(<<"organization_id">>, Row), #{
                        resource_type => <<"enterprise_integration_system">>,
                        resource_id => SysId,
                        action => Action,
                        actor_role => <<"enterprise_integration_system">>,
                        detail => Detail#{<<"integration_system_id">> => SysId}
                    }
                )
            ),
            ok
    end.
context(Row) ->
    %% IMBOY_Internal_API_ROOT R05b/R07：票据行携带签发源（生成列
    %% source_kind 旁的原始双列）；系统臂凭 (system, key, org) 重校。
    case maps:get(<<"integration_system_id">>, Row, null) of
        null ->
            #{
                application_id => maps:get(<<"application_id">>, Row),
                credential_id => maps:get(<<"credential_id">>, Row),
                authentication => hmac
            };
        SysId ->
            #{
                source_kind => integration_system,
                source_id => SysId,
                credential_id => maps:get(<<"integration_key_id">>, Row),
                organization_id => maps:get(<<"organization_id">>, Row),
                authentication => hmac
            }
    end.

authority(C, #{application_id := App, credential_id := Cred}) ->
    enterprise_oa_login_repo:authority_tx(C, App, Cred);
authority(C, #{source_kind := integration_system, source_id := SysId} = Ctx) ->
    enterprise_oa_login_repo:authority_system_tx(
        C, SysId, maps:get(credential_id, Ctx), maps:get(organization_id, Ctx)
    ).

pending(C, Row, Digest, Did) ->
    Token = random_token(),
    _ = must(enterprise_oa_login_repo:pending_tx(C, Digest, digest(Token), Did)),
    audit_source(C, Row, <<"oa.login_pending">>, #{}),
    _ = lock_source(C, Row),
    {ok, #{
        <<"pending_token">> => Token, <<"requires_account_choice">> => true, <<"expires_in">> => 300
    }}.

verified_ticket(C, P, Stage, Field) ->
    Token = maps:get(Field, P, <<>>),
    Verifier = maps:get(<<"code_verifier">>, P, <<>>),
    Did = maps:get(<<"did">>, P, <<>>),
    require(
        valid_token(Token, 43, 43) andalso valid_token(Verifier, 43, 128) andalso
            is_binary(Did) andalso byte_size(Did) > 0 andalso byte_size(Did) =< 40
    ),
    Digest = digest(Token),
    Row = must(enterprise_oa_login_repo:lock_tx(C, Digest, Stage)),
    require(pkce(Verifier) =:= maps:get(<<"challenge">>, Row)),
    require(Stage =:= <<"issued">> orelse Did =:= maps:get(<<"device_id">>, Row)),
    Authority = must(
        authority(C, context(Row))
    ),
    require(
        maps:get(<<"application_key">>, P, undefined) =:=
            maps:get(<<"application_key">>, Authority, undefined)
    ),
    {Row, Digest, Did}.

complete(C, Row, Digest, Uid, Did, P) ->
    User = must(enterprise_oa_login_repo:human_tx(C, Uid)),
    #{<<"id">> := DeviceRowId} = session_device_leg(C, Uid, Did, P),
    #{<<"epoch">> := Epoch} = must(enterprise_oa_login_repo:epoch_tx(C, Uid)),
    audit_source(C, Row, <<"oa.login_completed">>, #{<<"user_id">> => Uid}),
    _ = must(
        authority(C, context(Row))
    ),
    _ = must(enterprise_oa_login_repo:consume_tx(C, Digest)),
    %% The payload is returned only after the encompassing transaction commits.
    {ok,
        maps:merge(
            User#{
                <<"uid">> => Uid,
                <<"user_id">> => Uid,
                <<"projection_pending">> => maps:get(projection_pending, P, false)
            },
            session_tokens(Uid, Did, Epoch, DeviceRowId, P)
        )}.

%% FIND-FL08-3：会话形态与调用面同源。exchange/register 负载的 `cos` 由
%% 客户端设备信息固定携带（Web Human=<<"web">>，native=平台值），与设备行
%% device_type 同源落库。Web Human 的数据面是 `/api/v1/web/*` 别名
%% （jwt_purpose=web_human，auth_ds:verify_web_token 只收 dsid 绑定且设备行
%% web 活跃的 web 形态 token）——native 形态 token（无 dsid）在 web 面恒
%% 706/401，即工作台数据腿全 401 的根因（W16.6）。故 cos=web 时设备腿走
%% web_device_tx（device_type 服务端钉死 web、既有行仅在本就是活跃 web 行时
%% 收敛，否则 invalid_session fail-closed 不烧票）并签发 web 形态会话；
%% 其余调用面沿 native 设备腿与 native 形态（native 面签名门 + verify_token
%% 语义零变化；web 面校验未放宽，两侧门语义均保持 fail-closed）。
session_device_leg(C, Uid, Did, #{<<"cos">> := <<"web">>} = P) ->
    must(enterprise_oa_login_repo:web_device_tx(C, Uid, Did, P));
session_device_leg(C, Uid, Did, P) ->
    must(enterprise_oa_login_repo:device_tx(C, Uid, Did, P)).

-spec session_tokens(integer(), binary(), integer(), integer(), map()) -> map().
session_tokens(Uid, Did, Epoch, DeviceRowId, #{<<"cos">> := <<"web">>}) when
    is_integer(Uid),
    Uid > 0,
    is_binary(Did),
    byte_size(Did) > 0,
    is_integer(Epoch),
    Epoch > 0,
    is_integer(DeviceRowId),
    DeviceRowId > 0
->
    token_ds:issue_web_session(Uid, Did, Epoch, DeviceRowId);
session_tokens(Uid, Did, Epoch, _DeviceRowId, _P) ->
    token_ds:issue_device_session(Uid, Did, Epoch).

require_device(C, Uid, Did) ->
    Result = elib_pg:query(
        C,
        <<
            "SELECT id FROM user_device WHERE user_id=$1 AND device_id=$2 "
            "AND status=1 FOR SHARE"
        >>,
        [Uid, Did]
    ),
    case Result of
        {ok, [_]} -> Result;
        _ -> fail(invalid_session)
    end.

audit(C, App, Action, Detail) ->
    _ = must(
        enterprise_audit_event_repo:append_tx(C, null, #{
            resource_type => <<"enterprise_application">>,
            resource_id => App,
            action => Action,
            actor_role => <<"application">>,
            detail => Detail#{<<"application_id">> => App}
        })
    ),
    ok.

validate_issue(P) when is_map(P) ->
    Ext = maps:get(<<"external_user_id">>, P, <<>>),
    Intent = maps:get(<<"intent">>, P, <<>>),
    Challenge = maps:get(<<"code_challenge">>, P, <<>>),
    case
        is_binary(Ext) andalso byte_size(Ext) > 0 andalso byte_size(Ext) =< 256 andalso
            lists:member(Intent, [<<"login">>, <<"link">>]) andalso
            maps:get(<<"code_challenge_method">>, P, <<>>) =:= <<"S256">> andalso
            valid_token(Challenge, 43, 43)
    of
        true -> ok;
        false -> {error, invalid_request}
    end;
validate_issue(_) ->
    {error, invalid_request}.

valid_token(V, Min, Max) when is_binary(V), byte_size(V) >= Min, byte_size(V) =< Max ->
    re:run(V, <<"^[A-Za-z0-9_-]+$">>, [{capture, none}]) =:= match;
valid_token(_, _, _) ->
    false.
pkce(V) -> b64(crypto:hash(sha256, V)).
digest(V) -> crypto:hash(sha256, V).
random_token() -> b64(crypto:strong_rand_bytes(32)).
b64(B) ->
    binary:replace(
        binary:replace(
            binary:replace(base64:encode(B), <<"+">>, <<"-">>, [global]),
            <<"/">>,
            <<"_">>,
            [global]
        ),
        <<"=">>,
        <<>>,
        [global]
    ).
require(true) -> ok;
require(false) -> fail(invalid_request).
must({ok, V}) -> V;
must({error, R}) -> fail(R).
fail(R) -> throw({abort_tx, R}).
transaction(F) ->
    case elib_pg:with_tx(F) of
        {rollback, R} -> {error, R};
        Result -> Result
    end.
