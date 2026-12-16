-module(organization_direct_conversation_history_handler).
-moduledoc """
Human JWT endpoints for one organization direct conversation's history and
plaintext search. Membership and the visibility start are checked for every
request; the conversation must belong to the path organization and the caller.
""".

-export([init/2]).

-define(MAX_ID, 16#7fffffffffffffff).

-spec init(cowboy_req:req(), map()) -> {ok, cowboy_req:req(), map()}.
init(Req0, State) ->
    Actor = auth_ds:current_uid(State),
    Req =
        case cowboy_req:method(Req0) of
            <<"GET">> ->
                dispatch(maps:get(action, State, messages), Req0, Actor);
            _ ->
                cowboy_req:reply(405, #{<<"allow">> => <<"GET">>}, Req0)
        end,
    {ok, Req, State}.

dispatch(messages, Req, Actor) ->
    messages(Req, Actor);
dispatch(search, Req, Actor) ->
    search(Req, Actor);
dispatch(_, Req, _Actor) ->
    respond(Req, {error, 400, <<"invalid_request">>}).

messages(Req, Actor) ->
    Org = positive_id(cowboy_req:binding(organization_id, Req)),
    Conv = positive_id(cowboy_req:binding(conversation_id, Req)),
    AfterSeq = qs_int(Req, <<"after_seq">>, 0),
    Limit = qs_int(Req, <<"limit">>, 50),
    case {Org, Conv, Actor, AfterSeq, Limit} of
        {O, C, A, After, L} when
            is_integer(O),
            is_integer(C),
            is_integer(A),
            is_integer(After),
            is_integer(L),
            L > 0,
            L =< 100
        ->
            respond(
                Req, organization_direct_conversation_logic:history(O, A, C, After, L)
            );
        _ ->
            respond(Req, {error, 400, <<"invalid_request">>})
    end.

search(Req, Actor) ->
    Org = positive_id(cowboy_req:binding(organization_id, Req)),
    Conv = positive_id(cowboy_req:binding(conversation_id, Req)),
    Keyword = qs_val(Req, <<"keyword">>, invalid),
    Limit = qs_int(Req, <<"limit">>, 20),
    Offset = qs_int(Req, <<"offset">>, 0),
    case {Org, Conv, Actor, Keyword, Limit, Offset} of
        {O, C, A, K, L, Off} when
            is_integer(O),
            is_integer(C),
            is_integer(A),
            is_binary(K),
            byte_size(K) > 0,
            byte_size(K) =< 200,
            is_integer(L),
            L > 0,
            L =< 100,
            is_integer(Off),
            Off >= 0
        ->
            respond(
                Req, organization_direct_conversation_logic:search(O, A, C, K, L, Off)
            );
        _ ->
            respond(Req, {error, 400, <<"invalid_request">>})
    end.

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

qs_val(Req, Key, Default) ->
    case lists:keyfind(Key, 1, cowboy_req:parse_qs(Req)) of
        {Key, Value} when is_binary(Value) -> Value;
        _ -> Default
    end.

qs_int(Req, Key, Default) ->
    case lists:keyfind(Key, 1, cowboy_req:parse_qs(Req)) of
        {Key, Value} when is_binary(Value) ->
            case re:run(Value, <<"^[0-9]{1,19}$">>, [{capture, none}]) of
                match ->
                    N = binary_to_integer(Value),
                    case N =< ?MAX_ID of
                        true -> N;
                        false -> invalid
                    end;
                nomatch ->
                    invalid
            end;
        _ ->
            Default
    end.

respond(Req, {ok, Payload}) ->
    elib_response:success(Req, Payload);
respond(Req, {error, Status, Message}) ->
    elib_response:error_with_status(Req, Status, Message, Status).
