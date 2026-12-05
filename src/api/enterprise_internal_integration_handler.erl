-module(enterprise_internal_integration_handler).
-moduledoc "INT-51 initiates a pending organization binding for the authenticated system.".

-export([init/2]).

init(Req, State) ->
    Reply =
        case cowboy_req:method(Req) of
            <<"POST">> -> request(Req, maps:get(enterprise_internal, State, #{}));
            _ -> cowboy_req:reply(405, #{}, <<>>, Req)
        end,
    {ok, Reply, State}.

request(Req, Ctx) ->
    Org = cowboy_req:header(<<"x-imboy-organization">>, Req),
    Key = cowboy_req:header(<<"idempotency-key">>, Req),
    Params = enterprise_internal_request:params(Req),
    case enterprise_integration_binding_logic:request(Ctx, Org, Params, Key) of
        {ok, fresh, Body} ->
            reply(Req, #{}, Body);
        {ok, replay, Body} ->
            {Name, Value} = enterprise_internal_idempotency:replay_header(),
            reply(Req, #{Name => Value}, Body);
        {error, invalid_request} ->
            enterprise_internal_error:reply(Req, <<"invalid_request">>);
        {error, invalid_credential} ->
            enterprise_internal_error:reply(Req, <<"invalid_credential">>);
        {error, resource_conflict} ->
            enterprise_internal_error:reply(Req, <<"resource_conflict">>);
        {error, idempotency_conflict} ->
            enterprise_internal_error:reply(Req, <<"idempotency_conflict">>);
        {error, _} ->
            enterprise_internal_error:reply(Req, <<"internal_error">>)
    end.

reply(Req, Headers, Body) ->
    cowboy_req:reply(200, Headers#{<<"content-type">> => <<"application/json">>}, Body, Req).
