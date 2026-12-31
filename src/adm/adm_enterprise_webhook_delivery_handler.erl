-module(adm_enterprise_webhook_delivery_handler).

-export([init/2]).

-spec init(cowboy_req:req(), map()) -> {ok, cowboy_req:req(), map()}.
init(Req, #{action := list} = State0) ->
    State = maps:remove(action, State0),
    Reply =
        case cowboy_req:method(Req) of
            <<"GET">> ->
                case adm_acl:ensure_permission(State, <<"enterprise_business:read">>, Req) of
                    {error, Denied} -> Denied;
                    ok -> list(Req)
                end;
            _ ->
                cowboy_req:reply(405, #{}, <<"Method Not Allowed">>, Req)
        end,
    {ok, Reply, State}.

list(Req) ->
    Query =
        try
            cowboy_req:parse_qs(Req)
        catch
            exit:{request_error, _, _} -> invalid
        end,
    case adm_enterprise_webhook_delivery_logic:list(Query) of
        {ok, Page} -> elib_response:success_rfc3339(Req, Page);
        {error, invalid_request} -> elib_response:error(Req, <<"invalid_request">>, 400);
        {error, key_unavailable} -> elib_response:error(Req, <<"security_gate_closed">>, 503);
        _ -> elib_response:error(Req, <<"internal_error">>, 500)
    end.
