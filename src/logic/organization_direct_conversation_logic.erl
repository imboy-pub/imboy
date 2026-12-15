-module(organization_direct_conversation_logic).
-moduledoc "User-facing organization direct conversation use cases.".

-export([ensure/3]).

-define(MAX_ID, 16#7fffffffffffffff).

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
            {error, 503, <<"direct_conversation_unavailable">>}
    end;
ensure(_, _, _) ->
    {error, 400, <<"invalid_request">>}.
