-module(enterprise_organization_announcement_handler).

-moduledoc "App 普通 JWT 组织全员公告读取。".

-export([init/2]).

init(#{method := <<"GET">>} = Req, State) when not is_map_key(action, State) ->
    User = auth_ds:current_uid(State),
    Response = respond(Req, read(Req, User, positive(cowboy_req:binding(organization_id, Req)))),
    {ok, Response, State};
init(#{method := <<"POST">>} = Req, #{action := mark_read} = State) ->
    User = auth_ds:current_uid(State),
    Org = positive(cowboy_req:binding(organization_id, Req)),
    Id = positive(cowboy_req:binding(message_id, Req)),
    {ok, respond(Req, mark_read(Org, User, Id)), State};
init(Req, State) ->
    Allow =
        case maps:get(action, State, undefined) of
            mark_read -> <<"POST">>;
            _ -> <<"GET">>
        end,
    {ok, cowboy_req:reply(405, #{<<"allow">> => Allow}, Req), State}.

mark_read(_, User, _) when not is_integer(User); User =< 0 ->
    {error, not_authenticated};
mark_read(error, _, _) ->
    {error, invalid_request};
mark_read(_, _, error) ->
    {error, invalid_request};
mark_read(Org, User, Id) ->
    enterprise_organization_announcement_read:mark_read(Org, User, Id).

read(_, User, _) when not is_integer(User); User =< 0 ->
    {error, not_authenticated};
read(_, _, error) ->
    {error, invalid_request};
read(Req, User, Org) ->
    case cowboy_req:binding(message_id, Req) of
        undefined ->
            #{limit := Limit, cursor := Cursor} =
                cowboy_req:match_qs([{limit, [], <<"20">>}, {cursor, [], undefined}], Req),
            enterprise_organization_announcement_read:list(Org, User, positive(Limit), Cursor);
        Id0 ->
            case positive(Id0) of
                error -> {error, invalid_request};
                Id -> enterprise_organization_announcement_read:detail(Org, User, Id)
            end
    end.

respond(Req, {ok, Result}) ->
    elib_response:success(Req, Result, "success.");
respond(Req, {error, not_authenticated}) ->
    elib_response:error_with_status(Req, 401, <<"unauthorized">>, 401);
respond(Req, {error, not_found}) ->
    elib_response:error_with_status(Req, 404, <<"resource_not_found">>, 404);
respond(Req, {error, invalid_request}) ->
    elib_response:error_with_status(Req, 400, <<"invalid_request">>, 400);
respond(Req, _) ->
    elib_response:error_with_status(Req, 500, <<"internal_error">>, 500).

positive(Value) when is_binary(Value), byte_size(Value) =< 19 ->
    try
        Id = binary_to_integer(Value),
        Value = integer_to_binary(Id),
        true = Id > 0 andalso Id =< 9223372036854775807,
        Id
    catch
        error:_ -> error
    end;
positive(_) ->
    error.
