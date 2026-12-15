-module(organization_direct_conversation_message_action_handler).
-moduledoc """
Human JWT endpoints for revoking/deleting one organization direct message.

The action comes from the route state (`revoke` or `delete`); the body only
carries `msg_id`. Membership, conversation participation, sender ownership and
the organization-domain tombstone are enforced by the logic/repository layer.
""".

-export([init/2]).

-define(MAX_ID, 16#7fffffffffffffff).

-spec init(cowboy_req:req(), map()) -> {ok, cowboy_req:req(), map()}.
init(Req0, State) ->
    Req =
        case cowboy_req:method(Req0) of
            <<"POST">> ->
                dispatch(maps:get(action, State, undefined), Req0, auth_ds:current_uid(State));
            _ ->
                cowboy_req:reply(405, #{<<"allow">> => <<"POST">>}, Req0)
        end,
    {ok, Req, State}.

dispatch(Action, Req, Actor) when Action =:= revoke; Action =:= delete ->
    Org = positive_id(cowboy_req:binding(organization_id, Req)),
    Conv = positive_id(cowboy_req:binding(conversation_id, Req)),
    MsgId = body_msg_id(elib_param:post(Req)),
    case {Org, Conv, Actor, MsgId} of
        {O, C, A, Id} when
            is_integer(O),
            is_integer(C),
            is_integer(A),
            A > 0,
            is_binary(Id)
        ->
            Result =
                case Action of
                    revoke -> organization_direct_conversation_logic:revoke_message(O, A, C, Id);
                    delete -> organization_direct_conversation_logic:delete_message(O, A, C, Id)
                end,
            respond(Req, Result);
        _ ->
            respond(Req, {error, 400, <<"invalid_request">>})
    end;
dispatch(_, Req, _Actor) ->
    respond(Req, {error, 400, <<"invalid_request">>}).

body_msg_id(#{<<"msg_id">> := Id}) when
    is_binary(Id), byte_size(Id) > 0, byte_size(Id) =< 128
->
    Id;
body_msg_id(_) ->
    invalid.

positive_id(Value) when is_binary(Value), byte_size(Value) > 0, byte_size(Value) =< 19 ->
    case re:run(Value, <<"^[0-9]{1,19}$">>, [{capture, none}]) of
        match ->
            Id = binary_to_integer(Value),
            case Id > 0 andalso Id =< ?MAX_ID of
                true -> Id;
                false -> invalid
            end;
        nomatch ->
            invalid
    end;
positive_id(_) ->
    invalid.

respond(Req, {ok, Payload}) ->
    elib_response:success(Req, Payload);
respond(Req, {error, Status, Message}) ->
    elib_response:error_with_status(Req, Status, Message, Status).
