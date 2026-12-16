-module(organization_direct_conversation_handler).
-moduledoc "Human JWT endpoint for create-or-return and listing of organization direct conversations.".

-export([init/2]).

-spec init(cowboy_req:req(), map()) -> {ok, cowboy_req:req(), map()}.
init(Req0, State) ->
    Req =
        case cowboy_req:method(Req0) of
            <<"POST">> ->
                case maps:get(action, State, undefined) of
                    read ->
                        read(
                            Req0,
                            auth_ds:current_uid(State),
                            auth_ds:current_did(State)
                        );
                    _ ->
                        ensure(Req0, auth_ds:current_uid(State))
                end;
            <<"GET">> ->
                list(Req0, auth_ds:current_uid(State));
            _ ->
                cowboy_req:reply(405, #{<<"allow">> => <<"GET, POST">>}, Req0)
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

read(Req, Actor, Did0) ->
    Did =
        case Did0 of
            Bound when is_binary(Bound), byte_size(Bound) > 0 -> Bound;
            _ -> cowboy_req:header(<<"did">>, Req, <<>>)
        end,
    Org = positive_id(cowboy_req:binding(organization_id, Req)),
    Conv = positive_id(cowboy_req:binding(conversation_id, Req)),
    Body = elib_param:post(Req),
    MsgIds = body_msg_ids(Body),
    case {Org, Conv, Actor, Did, MsgIds} of
        {O, C, A, D, Ids} when
            is_integer(O),
            is_integer(C),
            is_integer(A),
            is_binary(D),
            byte_size(D) > 0,
            is_list(Ids),
            Ids =/= []
        ->
            respond(Req, organization_direct_conversation_logic:mark_read(O, A, C, D, Ids));
        _ ->
            respond(Req, {error, 400, <<"invalid_request">>})
    end.

body_msg_ids(#{<<"msg_ids">> := Ids}) when is_list(Ids), length(Ids) =< 64, Ids =/= [] ->
    case
        lists:all(
            fun(Id) ->
                is_binary(Id) andalso byte_size(Id) > 0 andalso byte_size(Id) =< 80
            end,
            Ids
        )
    of
        true -> lists:usort(Ids);
        false -> invalid
    end;
body_msg_ids(_) ->
    invalid.

positive_id(Value) when is_binary(Value), byte_size(Value) > 0, byte_size(Value) =< 19 ->
    case re:run(Value, <<"^[0-9]{1,19}$">>, [{capture, none}]) of
        match ->
            Id = binary_to_integer(Value),
            case Id > 0 andalso Id =< 16#7fffffffffffffff of
                true -> Id;
                false -> invalid
            end;
        nomatch ->
            invalid
    end;
positive_id(_) ->
    invalid.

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
