-module(enterprise_announcement_target_scope_repo).

-moduledoc "按组织锁定并校验公告群、频道和全员目标。".

-export([validate_tx/3, available_tx/3, lock_binding_tx/3]).

-type target() :: {group | channel | organization, pos_integer()}.

%% Binding availability mirrors the ibs_ organization gate, without requiring
%% a signing key to configure a system through the Admin surface.
-spec lock_binding_tx(any(), pos_integer(), pos_integer()) -> ok | {error, term()}.
lock_binding_tx(Conn, SystemId, OrgId) ->
    Sql = <<
        "SELECT organization_id FROM enterprise_integration_org_binding"
        " WHERE system_id=$1 AND organization_id=$2 AND enabled AND revoked_at IS NULL"
        " AND (authorization_expires_at IS NULL OR authorization_expires_at > clock_timestamp())"
        " FOR SHARE"
    >>,
    case elib_pg:query(Conn, Sql, [SystemId, OrgId]) of
        {ok, [_]} -> ok;
        {ok, []} -> {error, not_found};
        {error, _} = Error -> Error
    end.

-spec validate_tx(any(), pos_integer(), [target()]) -> {ok, [map()]} | {error, term()}.
validate_tx(Conn, OrgId, Targets) ->
    case available_tx(Conn, OrgId, Targets) of
        {ok, Rows} when length(Targets) =:= length(Rows) -> {ok, Rows};
        {ok, _} -> {error, invalid_request};
        {error, _} = Error -> Error
    end.

-spec available_tx(any(), pos_integer(), [target()]) -> {ok, [map()]} | {error, term()}.
available_tx(Conn, OrgId, Targets) ->
    Groups = [Id || {group, Id} <- Targets],
    Channels = [Id || {channel, Id} <- Targets],
    case
        elib_pg:query(
            Conn,
            <<"SELECT name AS label FROM organization WHERE id=$1 AND status='active' FOR SHARE">>,
            [OrgId]
        )
    of
        {ok, [#{<<"label">> := Label}]} ->
            validate_resources(Conn, OrgId, Targets, Groups, Channels, Label);
        {ok, []} ->
            {error, resource_not_found};
        {error, _} = Error ->
            Error
    end.

validate_resources(Conn, OrgId, Targets, Groups, Channels, Label) ->
    case lock_workspaces(Conn, OrgId, Groups, Channels) of
        {ok, Workspaces} ->
            case visible_channels(Conn, Workspaces, Channels) of
                {ok, ChannelRows} ->
                    case visible_groups(Conn, Workspaces, Groups) of
                        {ok, GroupRows} ->
                            OrgRows = [
                                row(organization, OrgId, Label)
                             || {organization, Id} <- Targets, Id =:= OrgId
                            ],
                            {ok, OrgRows ++ ChannelRows ++ GroupRows};
                        {error, _} = Error ->
                            Error
                    end;
                {error, _} = Error ->
                    Error
            end;
        {error, _} = Error ->
            Error
    end.

lock_workspaces(_, _, [], []) ->
    {ok, []};
lock_workspaces(Conn, OrgId, Groups, Channels) ->
    Sql = <<
        "SELECT id FROM workspace WHERE organization_id=$1 AND status='active'"
        " AND id IN (SELECT workspace_id FROM \"group\" WHERE id=ANY($2::bigint[])"
        " UNION SELECT workspace_id FROM channel WHERE id=ANY($3::bigint[]))"
        " ORDER BY id FOR SHARE"
    >>,
    case elib_pg:query(Conn, Sql, [OrgId, Groups, Channels]) of
        {ok, Rows} -> {ok, [Id || #{<<"id">> := Id} <- Rows]};
        {error, _} = Error -> Error
    end.

visible_channels(Conn, Workspaces, Ids) ->
    visible(
        Conn,
        channel,
        Workspaces,
        Ids,
        <<
            "SELECT id,name AS label FROM channel WHERE status=1 AND scope='workspace'"
            " AND workspace_id=ANY($1::bigint[]) AND id=ANY($2::bigint[]) ORDER BY id FOR SHARE"
        >>
    ).

visible_groups(Conn, Workspaces, Ids) ->
    visible(
        Conn,
        group,
        Workspaces,
        Ids,
        <<
            "SELECT id,title AS label FROM \"group\" WHERE status=1 AND scope='workspace'"
            " AND workspace_id=ANY($1::bigint[]) AND id=ANY($2::bigint[]) ORDER BY id FOR SHARE"
        >>
    ).

visible(_, _, _, [], _) ->
    {ok, []};
visible(Conn, Type, Workspaces, Ids, Sql) ->
    case elib_pg:query(Conn, Sql, [Workspaces, Ids]) of
        {ok, Rows} ->
            {ok, [row(Type, Id, Label) || #{<<"id">> := Id, <<"label">> := Label} <- Rows]};
        {error, _} = Error ->
            Error
    end.

row(Type, Id, Label) ->
    #{
        <<"type">> => atom_to_binary(Type),
        <<"id">> => Id,
        <<"label">> => Label,
        <<"available">> => true
    }.
