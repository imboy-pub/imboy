%%% @doc 企业通知（SEC-10b / SEC-13）：关联成功、存量账号 admin 授予、可选 C 待确认。
%%% 通知是审计的补充，不替代 grant 账本/enterprise_audit_event。
-module(enterprise_user_notice_logic).

-export([
    notify_linked_tx/3,
    existing_admin_granted_tx/5,
    admin_approval_required_tx/5,
    admin_requires_local_approval/2,
    attach/2
]).

-include("log.hrl").

%% @doc pending-link 消费成功后：给本人写一条“已通过 X 企业关联”。
-spec notify_linked_tx(any(), integer(), integer()) -> ok | {error, term()}.
notify_linked_tx(Conn, UserId, OrgId) ->
    case org_info(Conn, OrgId) of
        {ok, Name, _OwnerId} ->
            Title = <<"企业关联成功"/utf8>>,
            Body = iolist_to_binary([
                <<"你已通过 "/utf8>>, Name, <<" 的企业身份关联加入该企业。"/utf8>>
            ]),
            enterprise_user_notice_repo:insert_tx(
                Conn, UserId, OrgId, <<"enterprise_linked">>, Title, Body, #{
                    <<"organization_id">> => OrgId
                }
            );
        {error, _} ->
            ok
    end.

%% @doc OA 给**存量账号**授予 admin：本人 + Owner 通知、审计、监控。
-spec existing_admin_granted_tx(any(), integer(), integer(), binary(), integer()) ->
    ok | {error, term()}.
existing_admin_granted_tx(Conn, OrgId, UserId, Kind, SourceId) ->
    case {existing_account(Conn, UserId), org_info(Conn, OrgId)} of
        {true, {ok, Name, OwnerId}} ->
            admin_granted_records(Conn, OrgId, UserId, Kind, SourceId, Name, OwnerId);
        _ ->
            ok
    end.

admin_granted_records(Conn, OrgId, UserId, Kind, SourceId, Name, OwnerId) ->
    UserTitle = <<"企业管理员权限已授予"/utf8>>,
    UserBody = iolist_to_binary([
        <<"你已被 "/utf8>>,
        Name,
        <<" 通过 OA 授予管理员权限。如非预期，请联系企业管理员。"/utf8>>
    ]),
    case
        enterprise_user_notice_repo:insert_tx(
            Conn, UserId, OrgId, <<"existing_account_admin_granted">>, UserTitle, UserBody, #{
                <<"source_kind">> => Kind, <<"source_id">> => SourceId
            }
        )
    of
        ok -> admin_granted_owner_notice(Conn, OrgId, UserId, Kind, SourceId, Name, OwnerId);
        {error, _} = Error -> Error
    end.

admin_granted_owner_notice(Conn, OrgId, UserId, Kind, SourceId, Name, OwnerId) ->
    OwnerTitle = <<"存量账号被授予 OA 管理员"/utf8>>,
    OwnerBody = iolist_to_binary([
        <<"组织 "/utf8>>,
        Name,
        <<" 的成员 user_id="/utf8>>,
        integer_to_binary(UserId),
        <<" 已被 OA 授予管理员权限，请复核。"/utf8>>
    ]),
    case
        maybe_owner_notice(
            Conn,
            OwnerId,
            UserId,
            OrgId,
            <<"existing_account_admin_granted">>,
            OwnerTitle,
            OwnerBody,
            Kind,
            SourceId
        )
    of
        ok -> admin_granted_audit(Conn, OrgId, UserId, Kind, SourceId, Name);
        {error, _} = Error -> Error
    end.

admin_granted_audit(Conn, OrgId, UserId, Kind, SourceId, Name) ->
    case
        audit(
            Conn,
            OrgId,
            UserId,
            Kind,
            SourceId,
            <<"directory.existing_account_admin_granted">>,
            Name
        )
    of
        ok ->
            _ = enterprise_security_monitor:existing_admin_granted(
                Conn, OrgId, UserId, Kind, SourceId
            ),
            ok;
        {error, _} = Error ->
            Error
    end.

%% @doc 可选策略 C：存量账号 admin 需本地确认；只通知 Owner + 审计，不写 grant。
-spec admin_approval_required_tx(any(), integer(), integer(), binary(), integer()) ->
    ok | {error, term()}.
admin_approval_required_tx(Conn, OrgId, UserId, Kind, SourceId) ->
    case org_info(Conn, OrgId) of
        {ok, Name, OwnerId} ->
            Title = <<"存量账号管理员授权待确认"/utf8>>,
            Body = iolist_to_binary([
                <<"OA 请求把组织 "/utf8>>,
                Name,
                <<" 的成员 user_id="/utf8>>,
                integer_to_binary(UserId),
                <<" 提升为管理员；当前策略要求本地确认。"/utf8>>
            ]),
            case
                maybe_owner_notice(
                    Conn,
                    OwnerId,
                    UserId,
                    OrgId,
                    <<"admin_approval_required">>,
                    Title,
                    Body,
                    Kind,
                    SourceId
                )
            of
                ok ->
                    case
                        audit(
                            Conn,
                            OrgId,
                            UserId,
                            Kind,
                            SourceId,
                            <<"directory.existing_account_admin_approval_required">>,
                            Name
                        )
                    of
                        ok ->
                            _ = enterprise_security_monitor:admin_approval_required(
                                OrgId, UserId, Kind, SourceId
                            ),
                            ok;
                        {error, _} = Error ->
                            Error
                    end;
                {error, _} = Error ->
                    Error
            end;
        {error, _} ->
            ok
    end.

%% @doc 可选 C 配置 + 存量账号判定（默认关闭）。
-spec admin_requires_local_approval(any(), integer()) -> boolean().
admin_requires_local_approval(Conn, UserId) ->
    case application:get_env(imboy, enterprise_existing_account_admin_requires_approval, false) of
        true -> existing_account(Conn, UserId);
        _ -> false
    end.

%% @doc 登录成功后投递未读通知；任何失败都原样返回 Data（不阻塞登录）。
-spec attach(integer(), map()) -> map().
attach(UserId, Data) ->
    try
        case
            elib_pg:with_tx(fun(Conn) ->
                enterprise_user_notice_repo:take_unseen_tx(Conn, UserId, 20)
            end)
        of
            {ok, []} -> Data;
            {ok, Notices} -> Data#{<<"enterprise_notices">> => Notices};
            _ -> Data
        end
    catch
        _Class:Reason ->
            ?WARN_LOG({enterprise_notice_attach_failed, UserId, Reason}),
            Data
    end.

existing_account(Conn, UserId) ->
    case elib_pg:query(Conn, <<"SELECT source FROM \"user\" WHERE id=$1">>, [UserId]) of
        {ok, [#{<<"source">> := <<"directory_provision">>}]} -> false;
        {ok, [_]} -> true;
        _ -> false
    end.

org_info(Conn, OrgId) ->
    case
        elib_pg:query(
            Conn,
            <<"SELECT name, owner_id FROM organization WHERE id=$1">>,
            [OrgId]
        )
    of
        {ok, [Row]} ->
            {ok, maps:get(<<"name">>, Row), maps:get(<<"owner_id">>, Row)};
        _ ->
            {error, not_found}
    end.

maybe_owner_notice(_Conn, null, _UserId, _OrgId, _Kind, _Title, _Body, _SK, _SId) ->
    ok;
maybe_owner_notice(_Conn, OwnerId, UserId, _OrgId, _Kind, _Title, _Body, _SK, _SId) when
    OwnerId =:= UserId
->
    ok;
maybe_owner_notice(Conn, OwnerId, UserId, OrgId, Kind, Title, Body, SourceKind, SourceId) when
    is_integer(OwnerId)
->
    enterprise_user_notice_repo:insert_tx(
        Conn, OwnerId, OrgId, Kind, Title, Body, #{
            <<"source_kind">> => SourceKind,
            <<"source_id">> => SourceId,
            <<"subject_user_id">> => UserId
        }
    );
maybe_owner_notice(_Conn, _OwnerId, _UserId, _OrgId, _Kind, _Title, _Body, _SK, _SId) ->
    ok.

audit(Conn, OrgId, UserId, Kind, SourceId, Action, OrgName) ->
    case
        enterprise_audit_event_repo:append_tx(Conn, OrgId, #{
            resource_type => <<"organization_member">>,
            resource_id => OrgId,
            action => Action,
            actor_role => <<"directory_source">>,
            detail => #{
                <<"user_id">> => UserId,
                <<"source_kind">> => Kind,
                <<"source_id">> => SourceId,
                <<"organization_name">> => OrgName
            }
        })
    of
        {ok, _} -> ok;
        {error, Reason} -> {error, Reason}
    end.
