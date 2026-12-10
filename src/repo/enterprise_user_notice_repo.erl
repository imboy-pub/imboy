%%% @doc 企业通知存储与通知侧数据编排（SEC-10b / SEC-13）。
%%% 说明：Repo 层不调用 Logic；存量 admin 判定/通知/审计/告警都在本层完成，
%%% 以维持既有 Repo→Logic=0 的架构门。纯策略（可选 C）由 app env 控制。
-module(enterprise_user_notice_repo).

-export([
    insert_tx/7,
    take_unseen_tx/3,
    notify_linked_tx/3,
    existing_admin_granted_tx/5,
    admin_approval_required_tx/5,
    admin_requires_local_approval/2
]).

-spec insert_tx(any(), integer(), integer() | null, binary(), binary(), binary(), map()) ->
    ok | {error, term()}.
insert_tx(Conn, UserId, OrgId, Kind, Title, Body, Detail) ->
    Sql = <<
        "INSERT INTO enterprise_user_notice"
        " (user_id, organization_id, kind, title, body, detail)"
        " VALUES ($1, $2, $3, $4, $5, $6)"
    >>,
    case elib_pg:execute(Conn, Sql, [UserId, OrgId, Kind, Title, Body, jsone:encode(Detail)]) of
        {ok, _} -> ok;
        {error, Reason} -> {error, Reason}
    end.

%% @doc 取未读通知并置 seen（登录后独立短事务；调用方失败忽略）。
-spec take_unseen_tx(any(), integer(), pos_integer()) -> {ok, [map()]} | {error, term()}.
take_unseen_tx(Conn, UserId, Limit) ->
    Sql = <<
        "SELECT id, organization_id, kind, title, body"
        " FROM enterprise_user_notice"
        " WHERE user_id=$1 AND seen_at IS NULL"
        " ORDER BY id LIMIT $2 FOR UPDATE SKIP LOCKED"
    >>,
    case elib_pg:query(Conn, Sql, [UserId, Limit]) of
        {ok, Rows} ->
            Ids = [maps:get(<<"id">>, Row) || Row <- Rows],
            ok = mark_seen(Conn, Ids),
            {ok, [view(Row) || Row <- Rows]};
        {error, Reason} ->
            {error, Reason}
    end.

%% @doc pending-link 消费成功后：给本人写一条“已通过 X 企业关联”。
-spec notify_linked_tx(any(), integer(), integer()) -> ok | {error, term()}.
notify_linked_tx(Conn, UserId, OrgId) ->
    case org_info(Conn, OrgId) of
        {ok, Name, _OwnerId} ->
            Title = <<"企业关联成功"/utf8>>,
            Body = iolist_to_binary([
                <<"你已通过 "/utf8>>, Name, <<" 的企业身份关联加入该企业。"/utf8>>
            ]),
            insert_tx(Conn, UserId, OrgId, <<"enterprise_linked">>, Title, Body, #{
                <<"organization_id">> => OrgId
            });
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
        insert_tx(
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

mark_seen(_Conn, []) ->
    ok;
mark_seen(Conn, Ids) ->
    lists:foreach(
        fun(Id) ->
            {ok, _} = elib_pg:execute(
                Conn,
                <<"UPDATE enterprise_user_notice SET seen_at=clock_timestamp() WHERE id=$1 AND seen_at IS NULL">>,
                [Id]
            )
        end,
        Ids
    ),
    ok.

view(Row) ->
    #{
        <<"id">> => maps:get(<<"id">>, Row),
        <<"organization_id">> => maps:get(<<"organization_id">>, Row),
        <<"kind">> => maps:get(<<"kind">>, Row),
        <<"title">> => maps:get(<<"title">>, Row),
        <<"body">> => maps:get(<<"body">>, Row)
    }.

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
    insert_tx(Conn, OwnerId, OrgId, Kind, Title, Body, #{
        <<"source_kind">> => SourceKind,
        <<"source_id">> => SourceId,
        <<"subject_user_id">> => UserId
    });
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
