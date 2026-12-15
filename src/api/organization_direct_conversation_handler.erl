-module(organization_direct_conversation_handler).
-moduledoc "Human JWT endpoint for create-or-return and listing of organization direct conversations.".

-export([init/2]).

-spec init(cowboy_req:req(), map()) -> {ok, cowboy_req:req(), map()}.
init(Req0, State) ->
    Req =
        case cowboy_req:method(Req0) of
            <<"POST">> -> ensure(Req0, auth_ds:current_uid(State));
            <<"GET">> -> list(Req0, auth_ds:current_uid(State));
            _ -> cowboy_req:reply(405, #{<<"allow">> => <<"GET, POST">>}, Req0)
        end,
    {ok, Req, State}.

ensure(Req, Actor) ->
    Org = elib_cnv:safe_to_integer(cowboy_req:binding(organization_id, Req)),
    Peer = maps:get(<<"peer_user_id">>, elib_param:post(Req), undefined),
    case {Org, Actor, Peer} of
        {O, A, P} when is_integer(O), is_integer(A), is_integer(P) ->
            respond(Req, organization_direct_conversation_logic:ensure(O, A, P));
        _ ->
            respond(Req, {error, 400, <<"invalid_request">>})
    end.

list(Req, Actor) ->
    Org = elib_cnv:safe_to_integer(cowboy_req:binding(organization_id, Req)),
    Query = {qs_int(Req, <<"cursor">>, 0), qs_int(Req, <<"limit">>, 50)},
    case {Org, Actor, Query} of
        {O, A, {Before, Limit}} when
            is_integer(O), is_integer(A), is_integer(Before), is_integer(Limit)
        ->
            respond(Req, organization_direct_conversation_logic:list(O, A, Before, Limit));
        _ ->
            respond(Req, {error, 400, <<"invalid_request">>})
    end.

%% @doc Non-negative integer query parameter. A malformed value is `invalid`.
qs_int(Req, Key, Default) ->
    case lists:keyfind(Key, 1, cowboy_req:parse_qs(Req)) of
        {Key, Value} when is_binary(Value) ->
            case re:run(Value, <<"^[0-9]{1,19}$">>, [{capture, none}]) of
                match -> binary_to_integer(Value);
                nomatch -> invalid
            end;
        _ ->
            Default
    end.

respond(Req, {ok, Payload}) ->
    elib_response:success(Req, Payload);
respond(Req, {error, Status, Message}) ->
    elib_response:error_with_status(Req, Status, Message, Status).
