-module(enterprise_announcement_send_scope).
-moduledoc "系统公告投递在消息事务内复核来源、绑定、目标及白名单。".
-export([authorize_tx/4]).

-spec authorize_tx(any(), map(), group | channel | organization, pos_integer()) ->
    ok | {error, denied | term()}.
authorize_tx(
    Conn,
    #{
        authentication := hmac,
        source_kind := integration_system,
        source_id := System,
        organization_id := Org
    } = Ctx,
    Type,
    Target
) ->
    case enterprise_internal_access_repo:organization_tx(Conn, Ctx) of
        ok -> live_target(Conn, System, Org, Type, Target);
        {error, organization_boundary_violation} -> {error, denied};
        {error, _} = Error -> Error
    end;
authorize_tx(_, _, _, _) ->
    {error, denied}.

live_target(Conn, System, Org, Type, Target) ->
    case enterprise_announcement_target_scope_repo:validate_send_tx(Conn, Org, {Type, Target}) of
        {ok, [_]} ->
            case
                enterprise_announcement_target_grant_repo:allowed_tx(
                    Conn, System, Org, Type, Target
                )
            of
                {ok, true} -> ok;
                {ok, false} -> {error, denied};
                {error, _} = Error -> Error
            end;
        {error, invalid_request} ->
            {error, denied};
        {error, resource_not_found} ->
            {error, denied};
        {error, _} = Error ->
            Error
    end.
