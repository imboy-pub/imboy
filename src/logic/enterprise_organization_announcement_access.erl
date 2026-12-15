-module(enterprise_organization_announcement_access).

-moduledoc "组织全员公告读取只依赖当前组织成员权限。".

-export([authorize_tx/3, find_message_tx/4, page_messages_tx/5]).

-spec find_message_tx(any(), pos_integer(), pos_integer(), pos_integer()) ->
    {ok, map()} | {error, term()}.
find_message_tx(Conn, OrganizationId, UserId, MessageId) ->
    case authorize_tx(Conn, OrganizationId, UserId) of
        ok ->
            enterprise_announcement_delivery_repo:find_organization_message_tx(
                Conn, OrganizationId, MessageId
            );
        {error, _} = Error ->
            Error
    end.

-spec page_messages_tx(
    any(), pos_integer(), pos_integer(), pos_integer(), first | {binary(), pos_integer()}
) ->
    {ok, [map()]} | {error, term()}.
page_messages_tx(Conn, OrganizationId, UserId, Limit, Cursor) ->
    case authorize_tx(Conn, OrganizationId, UserId) of
        ok ->
            enterprise_announcement_delivery_repo:page_organization_messages_tx(
                Conn, OrganizationId, Limit, Cursor
            );
        {error, _} = Error ->
            Error
    end.

%% Caller must authenticate a human user and read the projection in this
%% transaction. Workspace and channel membership are independent permissions.
-spec authorize_tx(any(), pos_integer(), pos_integer()) -> ok | {error, term()}.
authorize_tx(Conn, OrganizationId, UserId) ->
    case
        organization_member_repo:find_organization_for_share_tx(Conn, OrganizationId, <<"status">>)
    of
        {ok, #{<<"status">> := <<"active">>}} ->
            active_member(Conn, OrganizationId, UserId);
        {ok, _} ->
            {error, not_found};
        {error, _} = Error ->
            Error
    end.

active_member(Conn, OrganizationId, UserId) ->
    case
        organization_member_repo:find_active_for_share_tx(
            Conn, OrganizationId, UserId, <<"user_id">>
        )
    of
        {ok, _} -> active_human(Conn, OrganizationId, UserId);
        {error, _} = Error -> Error
    end.

active_human(Conn, OrganizationId, UserId) ->
    case enterprise_org_member_repo:find_membership_with_user_tx(Conn, OrganizationId, UserId) of
        {ok, #{
            <<"member_status">> := <<"active">>,
            <<"account_type">> := 0,
            <<"user_status">> := 1
        }} ->
            ok;
        {ok, _} ->
            {error, not_found};
        {error, _} = Error ->
            Error
    end.
