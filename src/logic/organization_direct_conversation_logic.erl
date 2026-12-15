-module(organization_direct_conversation_logic).
-moduledoc "User-facing organization direct conversation use cases.".

-export([ensure/3, list/4]).

-define(MAX_ID, 16#7fffffffffffffff).
-define(PAGE_MAX, 100).

-spec ensure(integer(), integer(), integer()) -> {ok, map()} | {error, pos_integer(), binary()}.
ensure(Org, Actor, Peer) when
    Org > 0, Org =< ?MAX_ID, Actor > 0, Actor =< ?MAX_ID, Peer > 0, Peer =< ?MAX_ID, Actor =/= Peer
->
    First = min(Actor, Peer),
    Second = max(Actor, Peer),
    case organization_direct_conversation_ds:ensure(Org, First, Second) of
        {ok, Id} ->
            {ok, #{<<"id">> => Id, <<"organization_id">> => Org, <<"peer_user_id">> => Peer}};
        {error, organization_boundary_violation} ->
            {error, 403, <<"organization_boundary_violation">>};
        _ ->
            unavailable()
    end;
ensure(_, _, _) ->
    {error, 400, <<"invalid_request">>}.

%% @doc Conversations of the caller in one organization, newest first.
%% Membership is read again on every call, so a removed member sees nothing.
-spec list(integer(), integer(), integer(), integer()) ->
    {ok, map()} | {error, pos_integer(), binary()}.
list(Org, Actor, Before, Limit0) when
    Org > 0,
    Org =< ?MAX_ID,
    Actor > 0,
    Actor =< ?MAX_ID,
    Before >= 0,
    Before =< ?MAX_ID,
    Limit0 > 0
->
    Limit = min(?PAGE_MAX, Limit0),
    case organization_direct_conversation_repo:actor_eligible(Org, Actor) of
        {ok, true} ->
            case organization_direct_conversation_repo:list_for(Org, Actor, Before, Limit + 1) of
                {ok, Rows} -> {ok, page(lists:sublist(Rows, Limit), length(Rows) > Limit)};
                {error, _} -> unavailable()
            end;
        {ok, false} ->
            {error, 403, <<"organization_boundary_violation">>};
        {error, _} ->
            unavailable()
    end;
list(_, _, _, _) ->
    {error, 400, <<"invalid_request">>}.

page([], _More) ->
    #{<<"list">> => [], <<"has_more">> => false, <<"cursor">> => 0};
page(Rows, More) ->
    #{
        <<"list">> => Rows,
        <<"has_more">> => More,
        <<"cursor">> => maps:get(<<"id">>, lists:last(Rows))
    }.

unavailable() ->
    {error, 503, <<"direct_conversation_unavailable">>}.
