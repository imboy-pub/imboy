-module(group_member_eligibility_handler).

-moduledoc "App 企业群批量选人资格查询。".

-export([init/2, parse_request/1]).

-define(MAX_BATCH_SIZE, 200).
-define(MAX_BIGINT, 9223372036854775807).

init(#{method := <<"POST">>} = Req, State) ->
    Actor = auth_ds:current_uid(State),
    Response =
        case parse_request(elib_param:post(Req)) of
            {ok, WsId, Gid, Uids} ->
                respond(Req, group_member_eligibility_logic:evaluate(Actor, WsId, Gid, Uids));
            error ->
                elib_response:error_with_status(Req, 400, <<"invalid_request">>, 400)
        end,
    {ok, Response, State};
init(Req, State) ->
    {ok, cowboy_req:reply(405, #{<<"allow">> => <<"POST">>}, Req), State}.

parse_request(#{<<"workspace_id">> := Workspace, <<"user_ids">> := Users} = Input) when
    is_list(Users), Users =/= [], length(Users) =< ?MAX_BATCH_SIZE
->
    Group = maps:get(<<"group_id">>, Input, undefined),
    case {positive_id(Workspace), optional_id(Group), lists:map(fun positive_id/1, Users)} of
        {WsId, Gid, Uids} when is_integer(WsId), Gid =/= error ->
            case lists:member(error, Uids) of
                true -> error;
                false -> {ok, WsId, Gid, lists:uniq(Uids)}
            end;
        _ ->
            error
    end;
parse_request(_) ->
    error.

optional_id(undefined) -> undefined;
optional_id(Value) -> positive_id(Value).

positive_id(Value) when is_integer(Value), Value > 0, Value =< ?MAX_BIGINT ->
    Value;
positive_id(Value) when is_binary(Value), byte_size(Value) > 0, byte_size(Value) =< 19 ->
    try
        positive_id(binary_to_integer(Value))
    catch
        error:badarg -> error
    end;
positive_id(_) ->
    error.

respond(Req, {ok, Items}) ->
    elib_response:success(Req, #{<<"items">> => Items}, "success.");
respond(Req, {error, forbidden}) ->
    elib_response:error_with_status(Req, 403, <<"forbidden">>, 403);
respond(Req, {error, {403, _}}) ->
    elib_response:error_with_status(Req, 403, <<"forbidden">>, 403);
respond(Req, {error, {invalid_request, _}}) ->
    elib_response:error_with_status(Req, 400, <<"invalid_request">>, 400);
respond(Req, {error, {workspace_archived, _}}) ->
    elib_response:error_with_status(Req, 409, <<"workspace_archived">>, 980);
respond(Req, {error, {workspace_not_found, _}}) ->
    elib_response:error_with_status(Req, 403, <<"forbidden">>, 403);
respond(Req, {error, {group_not_found, _}}) ->
    elib_response:error_with_status(Req, 403, <<"forbidden">>, 403);
respond(Req, {error, {980, _}}) ->
    elib_response:error_with_status(Req, 409, <<"workspace_archived">>, 980);
respond(Req, {error, _}) ->
    elib_response:error_with_status(Req, 500, <<"internal_error">>, 500).
